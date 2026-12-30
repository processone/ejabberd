%%%-------------------------------------------------------------------
%%% Author  : Pawel Chmielowski <pawel@process-one.net>
%%% Created : 23 Mar 2020 by Pawel Chmielowski <pawel@process-one.net>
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
-module(webadmin_tests).

%% API
-compile(export_all).
-import(suite, [disconnect/1, is_feature_advertised/3, upload_jid/1,
my_jid/1, wait_for_slave/1, wait_for_master/1,
send_recv/2, put_event/2, get_event/1]).

-include("suite.hrl").
-include_lib("stdlib/include/assert.hrl").
-include("mod_invites.hrl").
-include("mod_roster.hrl").
-include("mod_offline.hrl").

%%%===================================================================
%%% API
%%%===================================================================
%%%===================================================================
%%% Single user tests
%%%===================================================================
single_cases() ->
    {webadmin_single, [sequence],
     [single_test(login_page),
      single_test(welcome_page),
      single_test(user_page),
      single_test(user_roster_page),
      single_test(adduser),
      single_test(changepassword),
      single_test(removeuser),
      single_test(user_parse_query_csrf),
      single_test(invites),
      single_test(register_web)]}.

login_page(Config) ->
    Headers = ?match({ok, {{"HTTP/1.1", 401, _}, Headers, _}},
		     httpc:request(get, {page(Config, ""), []}, [],
				   [{body_format, binary}]),
		     Headers),
    ?match("basic realm=\"ejabberd\"", proplists:get_value("www-authenticate", Headers, none)).

welcome_page(Config) ->
    Body = ?match({ok, {{"HTTP/1.1", 200, _}, _, Body}},
		     httpc:request(get, {page(Config, ""), [basic_auth_header(Config)]}, [],
				   [{body_format, binary}]),
		     Body),
    ?match({_, _}, binary:match(Body, <<"ejabberd Web Admin">>)).

user_page(Config) ->
    Server = ?config(server, Config),
    URL = "server/" ++ binary_to_list(Server) ++ "/user/admin/",
    Body = ?match({ok, {{"HTTP/1.1", 200, _}, _, Body}},
		  httpc:request(get, {page(Config, URL), [basic_auth_header(Config)]}, [],
				[{body_format, binary}]),
		  Body),
    ?match({_, _}, binary:match(Body, <<"<title>ejabberd Web Admin">>)).

user_roster_page(Config) ->
    Server = ?config(server, Config),
    User = ?config(user, Config),
    LJID = {<<"admin">>, Server, <<>>},
    mod_roster:set_roster(#roster{usj = {User, Server, LJID}, us = {User, Server}, jid = LJID}),
    URL = "server/" ++ binary_to_list(Server) ++ "/user/" ++ binary_to_list(misc:url_encode(User)) ++ "/roster/",
    Body = ?match({ok, {{"HTTP/1.1", 200, _}, _, Body}},
		  httpc:request(get, {page(Config, URL), [basic_auth_header(Config)]}, [],
				[{body_format, binary}]),
		  Body),
    ?match({_, _}, binary:match(Body, <<"<title>ejabberd Web Admin">>)),
    mod_roster:del_roster(User, Server, LJID),
    ?match([], mod_roster:get_roster(User, Server)).

adduser(Config) ->
    User = <<"userwebadmin-", (?config(user, Config))/binary>>,
    Server = ?config(server, Config),
    Password = ?config(password, Config),
    Body = make_query(
	     Config,
	     "server/" ++ binary_to_list(Server) ++ "/users/",
	     <<"register/user=", (mue(User))/binary, "&register/password=",
	       (mue(Password))/binary, "&register=Register">>),
    ?match(Password, ejabberd_auth:get_password_s(User, Server)),
    ?match({_, _}, binary:match(Body, <<"User ", User/binary, "@", Server/binary,
                                        " successfully registered">>)).

changepassword(Config) ->
    User = <<"userwebadmin-", (?config(user, Config))/binary>>,
    Server = ?config(server, Config),
    Password = <<"newpassword-", (?config(password, Config))/binary>>,
    Body = make_query(
	     Config,
	     "server/" ++ binary_to_list(Server)
	     ++ "/user/" ++ binary_to_list(mue(User)) ++ "/",
	     <<"change_password/newpass=", (mue(Password))/binary,
	       "&change_password=Change+Password">>),
    ?match(Password, ejabberd_auth:get_password_s(User, Server)),
    ?match({_, _}, binary:match(Body, <<"<div class='result'><code>ok</code></div>">>)).

removeuser(Config) ->
    User = <<"userwebadmin-", (?config(user, Config))/binary>>,
    Server = ?config(server, Config),
    Body = make_query(
	     Config,
	     "server/" ++ binary_to_list(Server)
	     ++ "/user/" ++ binary_to_list(mue(User)) ++ "/",
	     <<"&unregister=Unregister">>),
    false = ejabberd_auth:user_exists(User, Server),
    ?match(nomatch, binary:match(Body, <<"<h3>Last Activity</h3>20">>)).

%% A request authenticated only with HTTP Basic, without the CSRF cookie
%% and token (as a cross-site request would be), must not run the
%% removealloffline action of the user page.
user_parse_query_csrf(Config) ->
    Server = ?config(server, Config),
    User = <<"webadmin-csrf-", (?config(user, Config))/binary>>,
    _ = ejabberd_auth:try_register(User, Server, ?config(password, Config)),
    URL = "server/" ++ binary_to_list(Server)
        ++ "/user/" ++ binary_to_list(mue(User)) ++ "/",
    LogInitial = ejabberd_logger:get(),
    commands_tests:setup(Config),
    ejabberd_logger:set(info),
    gen_mod:start_module(Server, mod_example, #{}, 25),
    %% Cross-site GET, e.g. from an <img> tag
    ?match({ok, {{"HTTP/1.1", 200, _}, _, _}},
           httpc:request(get, {page(Config, URL ++ "?changeloglevelwarning=1"),
                               [basic_auth_header(Config)]}, [],
                         [{body_format, binary}])),
    %% Cross-site POST, e.g. from an auto-submitted form
    ?match({ok, {{"HTTP/1.1", 200, _}, _, _}},
           httpc:request(post, {page(Config, URL),
                                [basic_auth_header(Config)],
                                "application/x-www-form-urlencoded",
                                <<"changeloglevelwarning=1">>}, [],
                         [{body_format, binary}])),
    ?match(info, ejabberd_logger:get()),
    ejabberd_logger:set(LogInitial),
    commands_tests:clean(Config),
    ejabberd_auth:remove_user(User, Server).

invites(Config) ->
    Server = ?config(server, Config),
    URL = "server/" ++ binary_to_list(Server) ++ "/invites/",
    Body = ?match({ok, {{"HTTP/1.1", 200, _}, _, Body}},
		  httpc:request(get, {page(Config, URL), [basic_auth_header(Config)]}, [],
				[{body_format, binary}]),
		  Body),
    ?match({_, _}, binary:match(Body, <<"<title>ejabberd Web Admin">>)),
    #invite_token{token = Token} = mod_invites:create_account_invite(Server, {<<"foo">>, Server}, <<>>, false),
    _PBody = make_query(
	     Config,
	     "server/" ++ binary_to_list(Server)
	     ++ "/invites/",
	     <<"&expire_invite_by_token=", (mue(<<"Expire Invite By Token">>))/binary, "&token=", Token/binary>>),
    ?match(true,
           mod_invites:is_expired(mod_invites:get_invite(Server, Token))),
    ok.

register_web(Config) ->
    Server = ?config(server_host, Config),
    Port = ct:get_config(web_port, 5280),
    Url = "http://" ++ Server ++ ":" ++ integer_to_list(Port) ++ "/register/new/",
    Body = ?match({ok, {{_, 200, _}, _, Body}}, httpc:request(get, {Url, []}, [], [{body_format, binary}]), Body),
    case binary:match(Body, <<"<img ">>) of
        nomatch ->
            % No captcha on page
            captcha_not_offered;
        _ ->
            Host = ?config(server, Config),
	        Query = [{"username", "bad_user"}, {"host", Host}, {"password", "pass"}, {"password2", "pass"}],
            Data = iolist_to_binary(uri_string:compose_query(Query)),
            ?match({ok, {{_, 404, _}, _, _}},
                httpc:request(post, {Url, [], "application/x-www-form-urlencoded", Data},
                 [], [{body_format, binary}])),
            ?match(false, ejabberd_auth:user_exists(<<"bad_user">>, Host))
    end.

%%%===================================================================
%%% Internal functions
%%%===================================================================
single_test(T) ->
    list_to_atom("webadmin_" ++ atom_to_list(T)).

basic_auth_header(Config) ->
    User = <<"admin">>,
    Server = ?config(server, Config),
    Password = ?config(password, Config),
    ejabberd_auth:try_register(User, Server, Password),
    basic_auth_header(User, Server, Password).

basic_auth_header(Username, Server, Password) ->
    JidBin = <<Username/binary, "@", Server/binary, ":", Password/binary>>,
    {"authorization", "Basic " ++ base64:encode_to_string(JidBin)}.

page(Config, Tail) ->
    Server = ?config(server_host, Config),
    Port = ct:get_config(web_port, 5280),
    Url = "http://" ++ Server ++ ":" ++ integer_to_list(Port) ++ "/admin/" ++ Tail,
    %% This bypasses a bug introduced in Erlang OTP R21 and fixed in 23.2:
    case catch uri_string:normalize("/%2525") of
	"/%25" ->
	    string:replace(Url, "%25", "%2525", all);
	_ ->
	    Url
    end.

mue(Binary) ->
    misc:url_encode(Binary).

make_query(Config, URL, BodyQ) ->
    case inets:start(httpc, [{profile, csrf}]) of
        {ok, _} ->
            httpc:set_options([{cookies, enabled}], csrf);
        _ ->
            ok
    end,
    Page = ?match({ok, {{"HTTP/1.1", 200, _}, _Headers, Page}},
		     httpc:request(get, {page(Config, URL), [basic_auth_header(Config)]}, [],
				   [{body_format, binary}], csrf),
		     Page),
    {match, [CsrfToken]} = re:run(Page, <<"name='csrf_token' value='(.*?)'">>, [{capture, [1], binary}]),
    Q = iolist_to_binary(uri_string:compose_query([{"csrf_token", CsrfToken}])),
    ?match({ok, {{"HTTP/1.1", 200, _}, _, Body}},
	   httpc:request(post, {page(Config, URL),
				[basic_auth_header(Config)],
				"application/x-www-form-urlencoded",
				<<BodyQ/binary, "&", Q/binary>>}, [],
			 [{body_format, binary}], csrf),
	   Body).

%%%===================================================================
%%% EUnit
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").
-include("ejabberd_http.hrl").

%% Regression test for processone/ejabberd#4597.
%% When the get_last command is unavailable, make_command_raw_value/3
%% returns {xmlcdata, <<>>}. Wrapping that fallback node with ?C/1
%% produced {xmlcdata, xmlcdata}, which makes fxml:element_to_binary/1
%% crash and leaves the WebAdmin users page empty.
list_users_last_fallback_test() ->
    R = #request{us = {<<"admin">>, <<"localhost">>}},
    Args = [{<<"user">>, <<"user">>}, {<<"host">>, <<"localhost">>}],
    %% get_last is not registered outside a running node, so the command
    %% helper returns its {xmlcdata, _} fallback.
    ?assertEqual({xmlcdata, <<>>}, ejabberd_web_admin:make_command_raw_value(get_last, R, Args)),
    Expected = [{xmlcdata, <<>>}, {xmlcdata, <<>>}],
    ?assertEqual(Expected,
                 ejabberd_web_admin:list_users_element(true, row, last, {R, <<"user">>, <<"localhost">>})).

%%%==================================
