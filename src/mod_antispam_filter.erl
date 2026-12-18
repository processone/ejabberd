%%%----------------------------------------------------------------------
%%% File    : mod_antispam_filter.erl
%%% Author  : Holger Weiss <holger@zedat.fu-berlin.de>
%%% Author  : Stefan Strigler <stefan@strigler.de>
%%% Purpose : Filter C2S and S2S stanzas
%%% Created : 31 Mar 2019 by Holger Weiss <holger@zedat.fu-berlin.de>
%%%
%%%
%%% ejabberd, Copyright (C) 2019-2026 ProcessOne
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
%%%----------------------------------------------------------------------

%%| Definitions
%% @format-begin

-module(mod_antispam_filter).

-author('holger@zedat.fu-berlin.de').
-author('stefan@strigler.de').

-export([init_filtering/1, terminate_filtering/1]).
%% ejabberd_hooks callbacks
-export([s2s_in_handle_info/2, s2s_receive_packet/1, sm_receive_packet/1]).

-import(mod_antispam, [cache_tab/1]).

-include("logger.hrl").
-include("mod_antispam.hrl").

-include_lib("xmpp/include/xmpp.hrl").

-type s2s_in_state() :: ejabberd_s2s_in:state().

-define(HTTPC_TIMEOUT, timer:seconds(3)).
-define(MAX_REDIRECTS, 20).

%%--------------------------------------------------------------------
%%| Exported

init_filtering(Host) ->
    ejabberd_hooks:add(s2s_in_handle_info, Host, ?MODULE, s2s_in_handle_info, 90),
    ejabberd_hooks:add(s2s_receive_packet, Host, ?MODULE, s2s_receive_packet, 50),
    ejabberd_hooks:add(sm_receive_packet, Host, ?MODULE, sm_receive_packet, 50).

terminate_filtering(Host) ->
    ejabberd_hooks:delete(s2s_receive_packet, Host, ?MODULE, s2s_receive_packet, 50),
    ejabberd_hooks:delete(sm_receive_packet, Host, ?MODULE, sm_receive_packet, 50),
    ejabberd_hooks:delete(s2s_in_handle_info, Host, ?MODULE, s2s_in_handle_info, 90).

%%--------------------------------------------------------------------
%%| Hook callbacks

-spec s2s_receive_packet({stanza() | drop, s2s_in_state()}) ->
                            {stanza() | drop, s2s_in_state()} | {stop, {drop, s2s_in_state()}}.
s2s_receive_packet({Acc, #{server_host := ServerHost} = State}) ->
    case handle_receive_packet(Acc, ServerHost) of
        {stop, drop} ->
            {stop, {drop, State}};
        Result ->
            {Result, State}
    end.

-spec sm_receive_packet(stanza() | drop) -> stanza() | drop | {stop, drop}.
sm_receive_packet(drop = Acc) ->
    Acc;
sm_receive_packet(Stanza) ->
    #jid{lserver = LServer} = xmpp:get_to(Stanza),
    handle_receive_packet(Stanza, LServer).

-spec handle_receive_packet(stanza() | drop, binary()) -> stanza() | drop | {stop, drop}.
handle_receive_packet(#message{from = From,
                               to = To,
                               type = Type} =
                          Msg,
                      Host)
    when Type /= error ->
    do_check(From, To, Host, Msg);
handle_receive_packet(#presence{from = From,
                                to = To,
                                type = subscribe} =
                          Presence,
                      Host) ->
    do_check(From, To, Host, Presence);
handle_receive_packet(Acc, _Host) ->
    Acc.

%%--------------------------------------------------------------------
%%| Filtering deciding

do_check(From, To, Host, Stanza) ->
    case needs_checking(Host, From, To) of
        true ->
            case check_from(Host, From) of
                ham ->
                    case check_stanza(Host, From, Stanza) of
                        ham ->
                            Stanza;
                        spam ->
                            ejabberd_hooks:run(spam_found, Host, [{jid, From}]),
                            reject(Stanza),
                            {stop, drop}
                    end;
                spam ->
                    ejabberd_hooks:run(spam_found, Host, [{jid, From}]),
                    reject(Stanza),
                    {stop, drop}
            end;
        false ->
            Stanza
    end.

check_stanza(Host, From, #message{body = Body}) ->
    check_body(Host, From, xmpp:get_text(Body));
check_stanza(_, _, _) ->
    ham.

-spec s2s_in_handle_info(s2s_in_state(), any()) ->
                            s2s_in_state() | {stop, s2s_in_state()}.
s2s_in_handle_info(State, {_Ref, {spam_filter, _}}) ->
    ?DEBUG("Dropping expired spam filter result", []),
    {stop, State};
s2s_in_handle_info(State, _) ->
    State.

-spec needs_checking(binary(), jid(), jid()) -> boolean().
needs_checking(Host, #jid{lserver = FromHost} = From, To) ->
    maybe
        true ?= gen_mod:is_loaded(Host, ?MODULE_ANTISPAM),
        Access = gen_mod:get_module_opt(Host, ?MODULE_ANTISPAM, access_spam),
        true ?= acl:match_rule(Host, Access, To) == deny,
        not mod_roster:is_subscribed(From, To)
        andalso not
                    %% likely a gateway or user allowed whole domain?
                    mod_roster:is_subscribed(
                        jid:make(<<>>, FromHost), To)
        andalso not is_room_affiliated(From, To)
    end.

-spec check_from(binary(), jid()) -> ham | spam.
check_from(Host, From) ->
    LFrom =
        jid:remove_resource(
            jid:tolower(From)),
    maybe
        false ?= mod_antispam:is_blocked_domain(Host, From#jid.lserver),
        error ?= ets_cache:lookup(cache_tab(blocked_jids), {Host, LFrom}),
        error ?= ets_cache:lookup(cache_tab(jids_cache), {Host, LFrom}),
        ham
    else
        _ ->
            spam
    end.

-spec check_body(binary(), jid(), binary()) -> ham | spam.
check_body(Host, From, Body) ->
    case {extract_urls(Body, cache_tab(blocked_urls), Host), extract_jids(Body)} of
        {none, none} ->
            ?DEBUG("No JIDs/URLs found in message", []),
            ham;
        {URLs, JIDs} ->
            LFrom =
                jid:remove_resource(
                    jid:tolower(From)),
            maybe
                ham ?= filter_body(URLs, cache_tab(blocked_urls), LFrom, Host),
                filter_body(JIDs, cache_tab(blocked_jids), LFrom, Host)
            end
    end.

filter_body({_, Addrs} = URLsOrJids, Tab, From, Host) ->
    case is_filter_body_match(URLsOrJids, Tab, Host) of
        true ->
            ?DEBUG("Spam addresses found: ~p", [Addrs]),
            ets_cache:insert(cache_tab(jids_cache),
                             {Host, From},
                             #{source => filter_body},
                             ejabberd_cluster:get_nodes()),
            spam;
        false ->
            ?DEBUG("Addresses not listed: ~p", [Addrs]),
            ham
    end;
filter_body(none, _Set, _From, _Host) ->
    ham.

is_filter_body_match({urls, URLs}, Tab, Host) ->
    BlockedURLs = get_blocked_urls(Tab, Host),
    lists:any(
           fun(URL) ->
                   is_url_blocked(URL, BlockedURLs)
           end,
      URLs);
is_filter_body_match({jids, JIDs}, Tab, Host) ->
    lists:any(fun(Addr) -> ets_cache:lookup(Tab, {Host, Addr}) =/= error end, JIDs).

get_blocked_urls(Tab, Host) ->
    ets:select(Tab, [{{{Host, '$1'}, '_', '_'}, [], ['$1']}]).

is_url_blocked(URL, BlockedURLs) ->
    lists:any(fun(Blocked) -> re:run(URL, Blocked) =/= nomatch end, BlockedURLs).

%%--------------------------------------------------------------------
%%| Auxiliary

-spec extract_urls(binary(), atom(), binary()) -> {urls, [url()]} | none.
extract_urls(Body, Tab, Host) ->
    RE = <<"https?://\\S+">>,
    Options = [global, {capture, all, binary}],
    case re:run(Body, RE, Options) of
        {match, Captured} when is_list(Captured) ->
            URLs =
                case mod_antispam_opt:follow_redirect_in_message_urls(Host) of
                    true ->
                        resolve_redirects(lists:flatten(Captured), Tab, Host);
                    false ->
                        lists:flatten(Captured)
                end,
            {urls, URLs};
        nomatch ->
            none
    end.

-spec resolve_redirects([url()], atom(), binary()) -> [url()].
resolve_redirects(URLs, Tab, Host) ->
    BlockedURLs = get_blocked_urls(Tab, Host),
    lists:flatmap(
      fun(URL) ->
              Redirects = do_resolve_redirect(URL, BlockedURLs, {0, []}),
              maybe
                  true ?= lists:any(
                            fun(Redirect) ->
                                    is_url_blocked(Redirect, BlockedURLs)
                            end, Redirects),
                  lists:foreach(
                    fun(Redirect) ->
                            ets_cache:insert(Tab, {Host, re_escape(Redirect)}, #{source => resolve_redirects})
                    end, Redirects)
              end,
              Redirects
      end, URLs).

re_escape(Binary) ->
    list_to_binary([maybe_escape_char(X) || <<X:1/binary>> <= Binary]).

-define(escape(X), <<"\\", X/binary>>).

maybe_escape_char(X = <<".">>) ->
    ?escape(X);
maybe_escape_char(X = <<"*">>) ->
    ?escape(X);
maybe_escape_char(X = <<"+">>) ->
    ?escape(X);
maybe_escape_char(X = <<"?">>) ->
    ?escape(X);
maybe_escape_char(X = <<"^">>) ->
    ?escape(X);
maybe_escape_char(X = <<"$">>) ->
    ?escape(X);
maybe_escape_char(X = <<"|">>) ->
    ?escape(X);
maybe_escape_char(X = <<"(">>) ->
    ?escape(X);
maybe_escape_char(X = <<")">>) ->
    ?escape(X);
maybe_escape_char(X = <<"[">>) ->
    ?escape(X);
maybe_escape_char(X = <<"]">>) ->
    ?escape(X);
maybe_escape_char(X = <<"{">>) ->
    ?escape(X);
maybe_escape_char(X = <<"}">>) ->
    ?escape(X);
maybe_escape_char(X = <<"\\">>) ->
    ?escape(X);
maybe_escape_char(X) ->
    X.

-spec do_resolve_redirect(url(), [url()], {non_neg_integer(), [url()]}) -> [url()].
do_resolve_redirect(_URL, _, {?MAX_REDIRECTS, URLs}) ->
    ?INFO_MSG("~p: Max redirects reached for ~p", [?MODULE, URLs]),
    URLs;
do_resolve_redirect(URL, BlockedURLs, {Count, URLs}) ->
    case is_url_blocked(URL, BlockedURLs) of
        true ->
            ?DEBUG("URL already blocked: ~s", [URL]),
            [URL | URLs];
        false ->
            try httpc:request(get,
                              {URL, [{"user-agent", "mozilla/8.7.1"}]},
                              [{autoredirect, false}, {timeout, ?HTTPC_TIMEOUT}],
                              [])
            of
                {ok, {{_, StatusCode, _}, Headers, _Body}} when StatusCode >= 300, StatusCode < 400 ->
                    Location = list_to_binary(proplists:get_value("location", Headers, "")),
                    case Location == <<>> orelse lists:member(Location, URLs) of
                        true ->
                            [URL | URLs];
                        false ->
                            ?DEBUG("resolving redirect: ~p ~p", [URL, Location]),
                            do_resolve_redirect(Location, BlockedURLs, {Count + 1, [URL | URLs]})
                    end;
                _Res ->
                    [URL | URLs]
            catch
                exit:{timeout, _} ->
                    ?WARNING_MSG("Timeout while resolving redirects: ~p", [URLs]),
                    [URL | URLs]
            end
    end.

-spec extract_jids(binary()) -> {jids, [ljid()]} | none.
extract_jids(Body) ->
    RE = <<"\\S+@\\S+">>,
    Options = [global, {capture, all, binary}],
    case re:run(Body, RE, Options) of
        {match, Captured} when is_list(Captured) ->
            {jids, lists:filtermap(fun try_decode_jid/1, lists:flatten(Captured))};
        nomatch ->
            none
    end.

-spec try_decode_jid(binary()) -> {true, ljid()} | false.
try_decode_jid(S) ->
    try jid:decode(S) of
        #jid{} = JID ->
            {true,
             jid:remove_resource(
                 jid:tolower(JID))}
    catch
        _:{bad_jid, _} ->
            false
    end.

-spec reject(stanza()) -> ok.
reject(#message{from = From,
                to = To,
                type = Type,
                lang = Lang} =
           Msg)
    when Type /= groupchat, Type /= error ->
    ?INFO_MSG("Rejecting unsolicited message from ~s to ~s",
              [jid:encode(From), jid:encode(To)]),
    Txt = <<"Your message is unsolicited">>,
    Err = xmpp:err_policy_violation(Txt, Lang),
    ejabberd_hooks:run(spam_stanza_rejected, To#jid.lserver, [Msg]),
    ejabberd_router:route_error(Msg, Err);
reject(#presence{from = From,
                 to = To,
                 lang = Lang} =
           Presence) ->
    ?INFO_MSG("Rejecting unsolicited presence from ~s to ~s",
              [jid:encode(From), jid:encode(To)]),
    Txt = <<"Your traffic is unsolicited">>,
    Err = xmpp:err_policy_violation(Txt, Lang),
    ejabberd_router:route_error(Presence, Err);
reject(_) ->
    ok.

is_room_affiliated(From, #jid{luser = RoomName, lserver = MucHost}) ->
    try mod_muc:find_online_room(RoomName, MucHost) of
        {ok, Pid} ->
            {ok, Room} = mod_muc_room:get_state(Pid),
            mod_muc_room:get_affiliation(
                jid:tolower(From), Room)
            =/= none;
        error ->
            false
    catch
        _:{unregistered_route, _Route} ->
            false
    end.

%%--------------------------------------------------------------------

%%| vim: set foldmethod=marker foldmarker=%%|,%%-:
