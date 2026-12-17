%%%-------------------------------------------------------------------
%%% File    : ejabberd_access_permissions.erl
%%% Author  : Paweł Chmielowski <pawel@process-one.net>
%%% Purpose : Administrative functions and commands
%%% Created :  7 Sep 2016 by Paweł Chmielowski <pawel@process-one.net>
%%%
%%%
%%% ejabberd, Copyright (C) 2002-2026   ProcessOne
%%%
%%% This program is free software; you can redistribute it and/or
%%% modify it under the terms of the GNU General Public License as
%%% published by the Free Software Foundation; either version 2 of the
%%% License, or (at your option) any later version.
%%%
%%% This program is distributed in the hope that it will be useful,
%%% but WITHOUT ANY WARRANTY; without even the implied warranty of
%%% MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
%%% General Public License for more details.
%%%
%%% You should have received a copy of the GNU General Public License along
%%% with this program; if not, write to the Free Software Foundation, Inc.,
%%% 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.
%%%
%%%-------------------------------------------------------------------
-module(ejabberd_access_permissions).
-author("pawel@process-one.net").

-include("ejabberd_commands.hrl").
-include("logger.hrl").

-behaviour(gen_server).

%% API
-export([start_link/0,
	 can_access/2,
	 can_access/3,
	 can_access/5,
	 invalidate/0,
	 validator/0,
	 show_current_definitions/0]).

%% gen_server callbacks
-export([init/1,
	 handle_call/3,
	 handle_cast/2,
	 handle_info/2,
	 terminate/2,
	 code_change/3]).

-ifdef(TEST).
-export([get_vhost_argument/1,
         prepare_arguments/2,
         sort_arguments_relevance/1]).
-endif.

-define(SERVER, ?MODULE).
-define(CACHE_TAB, access_permissions_cache).

-record(state,
	{definitions = none :: none | [definition()]}).

-type state() :: #state{}.
-type rule() :: {access, acl:access()} |
		{acl, all | none | acl:acl_rule()}.
-type what() :: all | none | [atom() | {tag, atom()}].
-type who() :: rule() | {oauth, {[binary()], [rule()]}}.
-type from() :: atom().
-type where() :: {binary(), any()}.
-type permission() :: {binary(), {[from()], [who()], {what(), what()}, [where()]}}.
-type definition() :: {binary(), {[from()], [who()], [atom()] | all, [where()]}}.
-type caller_info() :: #{caller_module => module(),
			 caller_host => global | binary(),
			 tag => binary() | none,
			 extra_permissions => [definition()],
			 atom() => term()}.

-export_type([permission/0]).

%%%===================================================================
%%% API
%%%===================================================================

prepare_arguments(ArgsFormat, Arguments) ->
    AAzip = zip_arguments(ArgsFormat, Arguments),
    sort_arguments_relevance(AAzip).

zip_arguments(ArgsFormat, Arguments) ->
    lists:zipwith(fun({Name, _}, Value) ->
                          {Name, Value}
                  end,
                  ArgsFormat,
                  Arguments).

sort_arguments_relevance(AAzip) ->
    lists:sort(fun ({service, _}, _) ->
                       true;
                   (_, {service, _}) ->
                       false;
                   ({grouphost, _}, _) ->
                       true;
                   (_, {grouphost, _}) ->
                       false;
                   ({localhost, _}, _) ->
                       true;
                   (_, {localhost, _}) ->
                       false;
                   ({host, _}, _) ->
                       true;
                   (_, {host, _}) ->
                       false;
                   (_, _) ->
                       false
               end,
               AAzip).

get_vhost_argument([]) ->
    no_host_argument;
get_vhost_argument([{service, <<"global">>} | _Tail]) ->
    %% Commands: muc_online_rooms* and rooms_*
    global_scope;
get_vhost_argument([{service, Service} | _Tail]) ->
    mod_muc_admin:get_room_serverhost(Service);
get_vhost_argument([{grouphost, GroupHost} | _Tail]) ->
    %% Commands: srg_user_add and srg_user_del
    GroupHost;
get_vhost_argument([{localhost, LocalHost} | _Tail]) ->
    %% Commands: add_rosteritem and delete_rosteritem
    LocalHost;
get_vhost_argument([{host, Host} | _Tail]) ->
    Host;
get_vhost_argument([_ | Tail]) ->
    get_vhost_argument(Tail).

-spec can_access(atom(), caller_info(), integer(), list(), list()) -> allow | deny.
can_access(Cmd, CallerInfo, ApiVersion, Arguments, ArgsFormat) ->
    ArgsNameValue = prepare_arguments(ArgsFormat, Arguments),
    Vhost = get_vhost_argument(ArgsNameValue),
    CallerHost = case Vhost of
                      B when is_binary(B) -> B;
                      S when is_list(S) -> list_to_binary(S);
                      global_scope -> global;
                      no_host_argument -> global
                  end,
    can_access(Cmd, CallerInfo#{caller_host => CallerHost}, ApiVersion, ArgsNameValue).

-spec can_access(atom(), caller_info()) -> allow | deny.
can_access(Cmd, CallerInfo) ->
    can_access(Cmd, CallerInfo, ?DEFAULT_API_VERSION, check_where_existence).

-spec can_access(atom(), caller_info(), integer()) -> allow | deny.
can_access(Cmd, CallerInfo, ApiVersion) ->
    can_access(Cmd, CallerInfo, ApiVersion, check_where_existence).

-spec can_access(atom(), caller_info(), integer(), [where()] | check_where_existence) -> allow | deny.
can_access(echo, _CallerInfo, _ApiVersion, _ArgsNameValue) ->
    allow;
can_access(echo3, _CallerInfo, _ApiVersion, _ArgsNameValue) ->
    allow;
can_access(registered_vhosts, #{caller_module := ejabberd_web_admin}, _ApiVersion, _ArgsNameValue) ->
    allow;
can_access(Cmd, CallerInfo, ApiVersion, ArgsNameValue) ->
    Defs0 = show_current_definitions(),
    CallerModule = maps:get(caller_module, CallerInfo, none),
    Host = maps:get(caller_host, CallerInfo, global),
    Tag = maps:get(tag, CallerInfo, none),
    Defs = maps:get(extra_permissions, CallerInfo, []) ++ Defs0,
    Res = lists:foldl(
	fun({Name, _} = Def, none) ->
	    case matches_definition(Def, Cmd, CallerModule, Tag, Host, CallerInfo, ArgsNameValue, ApiVersion) of
		true ->
		    ?DEBUG("Command '~p' execution allowed by rule "
			   "'~ts'~n (CallerInfo=~p)", [Cmd, Name, CallerInfo]),
		    allow;
		_ ->
		    none
	    end;
	   (_, Val) ->
	       Val
	end, none, Defs),
    case Res of
	allow -> allow;
	_ ->
	    ?DEBUG("Command '~p' execution denied~n "
		   "(CallerInfo=~p)", [Cmd, CallerInfo]),
	    deny
    end.

-spec invalidate() -> ok.
invalidate() ->
    gen_server:cast(?MODULE, invalidate),
    ets_cache:delete(?CACHE_TAB, definitions).

-spec show_current_definitions() -> [definition()].
show_current_definitions() ->
    ets_cache:lookup(?CACHE_TAB, definitions,
		     fun() ->
			 {cache, gen_server:call(?MODULE, show_current_definitions)}
		     end).
start_link() ->
    ets_cache:new(?CACHE_TAB, [{max_size, 2}]),
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

%%%===================================================================
%%% gen_server callbacks
%%%===================================================================
-spec init([]) -> {ok, state()}.
init([]) ->
    ejabberd_hooks:add(config_reloaded, ?MODULE, invalidate, 90),
    ets_cache:new(access_permissions),
    {ok, #state{}}.

-spec handle_call(show_current_definitions | term(),
		  term(), state()) -> {reply, term(), state()}.
handle_call(show_current_definitions, _From, State) ->
    {State2, Defs} = get_definitions(State),
    {reply, Defs, State2};
handle_call(Request, From, State) ->
    ?WARNING_MSG("Unexpected call from ~p: ~p", [From, Request]),
    {noreply, State}.

-spec handle_cast(invalidate | term(), state()) -> {noreply, state()}.
handle_cast(invalidate, State) ->
    {noreply, State#state{definitions = none}};
handle_cast(Msg, State) ->
    ?WARNING_MSG("Unexpected cast: ~p", [Msg]),
    {noreply, State}.

handle_info(Info, State) ->
    ?WARNING_MSG("Unexpected info: ~p", [Info]),
    {noreply, State}.

terminate(_Reason, _State) ->
    ejabberd_hooks:delete(config_reloaded, ?MODULE, invalidate, 90).

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%%===================================================================
%%% Internal functions
%%%===================================================================
-spec get_definitions(state()) -> {state(), [definition()]}.
get_definitions(#state{definitions = Defs} = State) when Defs /= none ->
    {State, Defs};
get_definitions(#state{definitions = none} = State) ->
    ApiPerms = ejabberd_option:api_permissions(),
    AllCommands = ejabberd_commands:get_commands_definition(),
    NDefs0 = lists:map(
	       fun({Name, {From, Who, {Add, Del}, Where}}) ->
		       Cmds = filter_commands_with_permissions(AllCommands, Add, Del),
		       {Name, {From, Who, Cmds, Where}}
	       end, ApiPerms),
    NDefs = case lists:keyfind(<<"console commands">>, 1, NDefs0) of
		false ->
		    [{<<"console commands">>,
		      {[ejabberd_ctl],
		       [{acl, all}],
		       filter_commands_with_permissions(AllCommands, all, none),
		       []}} | NDefs0];
		_ ->
		    NDefs0
	    end,
    {State#state{definitions = NDefs}, NDefs}.

%% @format-begin
-spec matches_definition(definition(),
                         atom(),
                         module(),
                         atom(),
                         global | binary(),
                         caller_info(),
                         [where()] | check_where_existence,
                         integer()) ->
                            boolean().
matches_definition({_Name, {From, Who, What, Where}},
                   Cmd,
                   Module,
                   Tag,
                   Host,
                   CallerInfo,
                   Arguments,
                   ApiVersion) ->
    maybe
        %% Check WHAT
        true ?= What == all orelse lists:member(Cmd, What),
        %% Check FROM
        {Tags, Modules} =
            lists:partition(fun ({tag, _}) ->
                                    true;
                                (_) ->
                                    false
                            end,
                            From),
        true ?= Modules == [] orelse lists:member(Module, Modules),
        true ?= Tags == [] orelse lists:member({tag, Tag}, Tags),
        %% Check WHO
        true ?=
            case maps:get(oauth_scope, CallerInfo, none) of
                none ->
                    check_acl_access(Who, Host, CallerInfo);
                Scope ->
                    lists:any(fun ({oauth, {Scopes, List}}) when Scope /= none ->
                                      case ejabberd_oauth:scope_in_scope_list(Scope, Scopes) of
                                          true ->
                                              check_acl_access(List, Host, CallerInfo);
                                          _ ->
                                              false
                                      end;
                                  (_) ->
                                      false
                              end,
                              Who)
            end,
        %% Check WHERE
        {CallerUser, CallerHost, _CallerResource} =
            case maps:get(usr, CallerInfo, global) of
                global ->
                    {<<"">>, <<"">>, <<"">>};
                Tuple when is_tuple(Tuple) ->
                    Tuple
            end,
        Where2 =
            [{WhereName,
              ejabberd_config:replace_keywords(global,
                                               WhereValue,
                                               [{<<"CALLER_USER">>, CallerUser},
                                                {<<"CALLER_HOST">>, CallerHost}])}
             || {WhereName, WhereValue} <- Where],
        Where3 =
            lists:map(fun ({[$? | WhereName], WhereValue}) ->
                              {WhereName, WhereValue, true};
                          ({WhereName, WhereValue}) ->
                              {WhereName, WhereValue, false}
                      end,
                      Where2),
        true ?=
            case Arguments of
                check_where_existence ->
                    {ArgsFormat, _Rename, _Result} =
                        ejabberd_commands:get_command_format(Cmd, ApiVersion),
                    check_where_values(Where3, ArgsFormat, true);
                _ ->
                    check_where_values(Where3, Arguments, false)
            end,
        true
    else
        _ ->
            false
    end.

check_acl_access(List, Host, CallerInfo) ->
    lists:any(fun ({access, Access}) ->
                      acl:match_rule(Host, Access, CallerInfo) == allow;
                  ({acl, Name} = Acl) when is_atom(Name) ->
                      acl:match_acl(Host, Acl, CallerInfo);
                  ({acl, Acl}) ->
                      acl:match_acl(Host, Acl, CallerInfo);
                  (_) ->
                      false
              end,
              List).

check_where_values(Where3, Arguments, OnlyCheckExistence) ->
    lists:all(fun({WhereNameString, WhereValue, Optional}) ->
                 WhereNameAtom = list_to_existing_atom(WhereNameString),
                 case {proplists:get_value(WhereNameAtom, Arguments, argument_undefined), Optional}
                 of
                     {argument_undefined, true} ->
                         true;
                     {argument_undefined, false} ->
                         false;
                     _ when OnlyCheckExistence == true ->
                         true;
                     %% "arg" in yaml config is converted to binary,
                     %% but some arguments may be declared of type string instead of binary
                     {ArgumentValue, _} when is_list(ArgumentValue) ->
                         list_to_binary(ArgumentValue) == WhereValue;
                     {ArgumentValue, _} ->
                         ArgumentValue == WhereValue
                 end
              end,
              Where3).
%% @format-end

-spec filter_commands_with_permissions([#ejabberd_commands{}], what(), what()) -> [atom()].
filter_commands_with_permissions(AllCommands, Add, Del) ->
    CommandsAdd = filter_commands_with_patterns(AllCommands, Add, []),
    CommandsDel = filter_commands_with_patterns(CommandsAdd, Del, []),
    lists:map(fun(#ejabberd_commands{name = N}) -> N end,
	      CommandsAdd -- CommandsDel).

-spec filter_commands_with_patterns([#ejabberd_commands{}], what(),
				    [#ejabberd_commands{}]) -> [#ejabberd_commands{}].
filter_commands_with_patterns([], _Patterns, Acc) ->
    Acc;
filter_commands_with_patterns([C | CRest], Patterns, Acc) ->
    case command_matches_patterns(C, Patterns) of
	true ->
	    filter_commands_with_patterns(CRest, Patterns, [C | Acc]);
	_ ->
	    filter_commands_with_patterns(CRest, Patterns, Acc)
    end.

-spec command_matches_patterns(#ejabberd_commands{}, what()) -> boolean().
command_matches_patterns(_, all) ->
    true;
command_matches_patterns(_, none) ->
    false;
command_matches_patterns(_, []) ->
    false;
command_matches_patterns(#ejabberd_commands{tags = Tags} = C, [{tag, Tag} | Tail]) ->
    case lists:member(Tag, Tags) of
	true ->
	    true;
	_ ->
	    command_matches_patterns(C, Tail)
    end;
command_matches_patterns(#ejabberd_commands{name = Name}, [Name | _Tail]) ->
    true;
command_matches_patterns(C, [_ | Tail]) ->
    command_matches_patterns(C, Tail).

%%%===================================================================
%%% Validators
%%%===================================================================
-spec parse_what([binary()]) -> {what(), what()}.
parse_what(Defs) ->
    {A, D} =
	lists:foldl(
	  fun(Def, {Add, Del}) ->
		  case parse_single_what(Def) of
		      {error, Err} ->
			  econf:fail({invalid_syntax, [Err, ": ", Def]});
		      all ->
			  {case Add of none -> none; _ -> all end, Del};
		      {neg, all} ->
			  {none, all};
		      {neg, Value} ->
			  {Add, case Del of L when is_list(L) -> [Value | L]; L2 -> L2 end};
		      Value ->
			  {case Add of L when is_list(L) -> [Value | L]; L2 -> L2 end, Del}
		  end
	  end, {[], []}, Defs),
    case {A, D} of
	{[], _} ->
	    {none, all};
	{A2, []} ->
	    {A2, none};
	V ->
	    V
    end.

-spec parse_single_what(binary()) -> atom() | {neg, atom()} | {tag, atom()} | {error, string()}.
parse_single_what(<<"*">>) ->
    all;
parse_single_what(<<"!*">>) ->
    {neg, all};
parse_single_what(<<"!", Rest/binary>>) ->
    case parse_single_what(Rest) of
	{neg, _} ->
	    {error, "double negation"};
	{error, _} = Err ->
	    Err;
	V ->
	    {neg, V}
    end;
parse_single_what(<<"[tag:", Rest/binary>>) ->
    case binary:split(Rest, <<"]">>) of
	[TagName, <<"">>] ->
	    case parse_single_what(TagName) of
		{error, _} = Err ->
		    Err;
		V when is_atom(V) ->
		    {tag, V};
		_ ->
		    {error, "invalid tag"}
	    end;
	_ ->
	    {error, "invalid tag"}
    end;
parse_single_what(B) ->
    case re:run(B, "^[a-z0-9_\\-]*$") of
	nomatch -> {error, "invalid command"};
	_ -> binary_to_atom(B, latin1)
    end.

validator(Map, Opts) ->
    econf:and_then(
      fun(L) when is_list(L) ->
              lists:map(
                fun({K, V}) -> {(econf:atom())(K), V};
                   (A) -> {acl, (econf:atom())(A)}
                end, lists:flatten(L));
         (A) ->
              [{acl, (econf:atom())(A)}]
      end,
      econf:and_then(
	econf:options(maps:merge(acl:validators(), Map), Opts),
	fun(Rules) ->
		lists:flatmap(
		  fun({Type, Rs}) when is_list(Rs) ->
			  case maps:is_key(Type, acl:validators()) of
			      true -> [{acl, {Type, R}} || R <- Rs];
			      false -> [{Type, Rs}]
			  end;
		     (Other) ->
			  [Other]
		  end, Rules)
	end)).

validator(from) ->
    fun(L) when is_list(L) ->
	    lists:map(
	      fun({K, V}) -> {(econf:enum([tag]))(K), (econf:binary())(V)};
		 (A) -> (econf:enum([ejabberd_ctl,
                                     ejabberd_web_admin,
                                     ejabberd_xmlrpc,
                                     mod_adhoc_api,
                                     mod_cron,
                                     mod_http_api]))(A)
	      end, lists:flatten(L));
       (A) ->
	    [(econf:enum([ejabberd_ctl,
                          ejabberd_web_admin,
                          ejabberd_xmlrpc,
                          mod_adhoc_api,
                          mod_cron,
                          mod_http_api]))(A)]
    end;
validator(what) ->
    econf:and_then(
      econf:list_or_single(econf:non_empty(econf:binary())),
      fun parse_what/1);
validator(where) ->
    econf:map(econf:string(), econf:any());
validator(who) ->
    validator(#{access => econf:acl(), oauth => validator(oauth)}, []);
validator(oauth) ->
    econf:and_then(
      validator(#{access => econf:acl(),
		  scope => econf:non_empty(
			     econf:list_or_single(econf:binary()))},
		[{required, [scope]}]),
      fun(Os) ->
	      {[Scopes], Rest} = proplists:split(Os, [scope]),
	      {lists:flatten([S || {_, S} <- Scopes]), Rest}
      end).

validator() ->
    econf:map(
      econf:binary(),
      econf:and_then(
	econf:options(
	  #{from => validator(from),
	    who => validator(who),
	    what => validator(what),
	    where => validator(where)}),
	fun(Os) ->
		{proplists:get_value(from, Os, []),
		 proplists:get_value(who, Os, none),
		 proplists:get_value(what, Os, {none, none}),
		 proplists:get_value(where, Os, [])}
	end),
      [unique]).
