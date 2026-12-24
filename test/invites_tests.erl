%%%-------------------------------------------------------------------
%%% Author  : Stefan Strigler <stefan@strigler.de>
%%% Created : 16 September 2025 by Stefan Strigler
%%%
%%%
%%% ejabberd, Copyright (C) 2026   ProcessOne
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
-module(invites_tests).

-compile(export_all).

-import(suite, [auth/1, bind/1, disconnect/1, get_features/2, init_stream/1, open_session/1,
                recv_presence/1, recv_message/1, recv_iq/1, self_presence/2, send_recv/2, send/2,
                set_opt/3, set_opts/2]).

-include("suite.hrl").
-include("mod_invites.hrl").
-include("mod_roster.hrl").

-include_lib("eunit/include/eunit.hrl").

%% killme
-record(ejabberd_module,
        {module_host = {undefined, <<"">>} :: {atom(), binary()},
         opts = [] :: any(),
         registrations = [] :: [any()],
         order = 0 :: integer()}).

%% @format-begin

find_invites_tree_root_t_test_() ->
    {setup,
     fun() ->
        meck:new(db, [non_strict]),
        meck:expect(db,
                    get_invite_by_invitee_t,
                    fun (_, {<<"4">>, <<"host">>}) ->
                            #invite_token{inviter = {<<"3">>, <<"host">>}};
                        (_, {<<"3">>, <<"host">>}) ->
                            #invite_token{inviter = {<<"2">>, <<"host">>}};
                        (_, {<<"2">>, <<"host">>}) ->
                            #invite_token{inviter = {<<"1">>, <<"host">>}};
                        (_, _) ->
                            {error, not_found}
                    end),
        meck:new(gen_mod, [passthrough]),
        meck:expect(gen_mod, db_mod, 2, db),
        meck:new(calendar, [unstick, passthrough]),
        meck:expect(calendar, now_to_datetime, 1, then),
        meck:expect(calendar, datetime_to_gregorian_seconds, fun(then) -> 1 end),
        [db, gen_mod, calendar]
     end,
     fun meck:unload/1,
     fun(_) ->
        [%% lvl not reached
         ?_assertMatch({<<"1">>, <<"host">>},
                       mod_invites:find_invites_tree_root_t(2, host, {<<"3">>, <<"host">>}, 0)),
         %% lvl reached
         ?_assertThrow(speedy_goat,
                       mod_invites:find_invites_tree_root_t(2, host, {<<"4">>, <<"host">>}, 0)),
         %% lvl reached but later
         ?_assertMatch({<<"1">>, <<"host">>},
                       mod_invites:find_invites_tree_root_t(?SPEEDY_GOAT_SECONDS + 1,
                                                            host,
                                                            {<<"4">>, <<"host">>},
                                                            0)),
         ?_assert(meck:validate(db))]
     end}.

get_invites_tree_as_root_t_test_() ->
    {setup,
     fun() ->
        meck:new(db, [non_strict]),
        meck:expect(db,
                    get_invites_t,
                    fun (_, {<<"1">>, _}) ->
                            [#invite_token{invitee = <<"2@host">>, type = account_only},
                             #invite_token{invitee = <<"rosterinvite@forcecrash">>}];
                        (_, {<<"2">>, _}) ->
                            [#invite_token{invitee = <<"3@host">>, type = account_only},
                             #invite_token{invitee = <<"4@host">>, type = account_only}];
                        (_, {<<"3">>, _}) ->
                            [#invite_token{invitee = <<"5@host">>, type = account_subscription},
                             #invite_token{invitee = <<"6@host">>, account_name = <<"6">>},
                             #invite_token{type = account_only}];
                        (_, {_, <<"host">>}) ->
                            []
                    end),
        meck:new(gen_mod, [passthrough]),
        meck:expect(gen_mod, db_mod, 2, db),
        meck:expect(jid,
                    decode,
                    fun(Str) ->
                       [LUser, LServer] =
                           [list_to_binary(T) || T <- string:tokens(binary_to_list(Str), "@")],
                       #jid{luser = LUser, lserver = LServer}
                    end),
        [db, gen_mod, jid]
     end,
     fun meck:unload/1,
     fun(_) ->
        [?_assertMatch(6,
                       length(mod_invites:get_invites_tree_as_root_t(<<"host">>,
                                                                     {<<"1">>, <<"host">>})))]
     end}.

%%%===================================================================
%%% API
%%%===================================================================
%%%===================================================================
%%% Single tests
%%%===================================================================

single_cases() ->
    {invites_single,
     [sequence],
     [single_test(gen_invite),
      single_test(expire_and_delete),
      single_test(cleanup_expired),
      single_test(adhoc_items),
      single_test(adhoc_command_invite),
      single_test(adhoc_command_create_account),
      single_test(token_valid),
      single_test(remove_user),
      single_test(expire_tokens),
      single_test(max_invites),
      single_test(overuse),
      single_test(presence_with_preauth_token),
      single_test(is_reserved),
      single_test(stream_feature),
      single_test(ibr),
      single_test(ibr_roster_invite_not_allowed),
      single_test(ibr_roster_invite_max_invites),
      single_test(ibr_reserved),
      single_test(ibr_subscription),
      single_test(ibr_conflict),
      single_test(ibr_captcha),
      single_test(ibr_captcha_if_inviter_invited),
      single_test(http),
      single_test(create_invite_page),
      single_test(reset_token)]}.

%%%===================================================================

gen_invite(Config) ->
    _ = mod_invites:cleanup_expired(), %% clean from old runs
    Server = ?config(server, Config),
    User = ?config(user, Config),
    {TokenURI, _LandingPage} = mod_invites:gen_invite(<<"foo">>, Server),
    ?match(<<"xmpp:foo@", Server:(size(Server))/binary, "?register;preauth=", _/binary>>,
           TokenURI),
    Token = token_from_uri(TokenURI),
    #invite_token{inviter = {<<>>, Server},
                  type = account_only,
                  account_name = <<"foo">>} =
        mod_invites:get_invite(Server, Token),
    {TokenURI2, _LP2} = mod_invites:gen_invite(Server),
    ?match(<<"xmpp:", _/binary>>, TokenURI2),
    Token2 = token_from_uri(TokenURI2),
    #invite_token{inviter = {<<>>, Server},
                  type = account_only,
                  account_name = <<>>} =
        mod_invites:get_invite(Server, Token2),
    ?match({error, user_exists}, mod_invites:gen_invite(User, Server)),
    ?match({error, account_name_invalid},
           mod_invites:gen_invite(<<"@bad_acccount_name">>, Server)),
    ?match({error, host_unknown}, mod_invites:gen_invite(<<"bar">>, <<"non.existant.host">>)),

    ?match(2, length(mod_invites:list_invites(Server))),
    %% TooLongHostname = list_to_binary([$a || _ <- lists:seq(1, 1024)]),
    %% ?match({error, hostname_invalid}, mod_invites:gen_invite(<<"foo">>, TooLongHostname)),
    mod_invites:expire_invites(<<>>, Server),
    ?match(2, mod_invites:cleanup_expired()),
    disconnect(Config).

expire_and_delete(Config) ->
    Server = ?config(server, Config),
    #invite_token{token = Token} = create_account_invite(Server, {<<"foo">>, Server}),
    ?match(ok, mod_invites:expire_invite_by_token(Server, Token)),
    ?match(true,
           mod_invites:is_expired(
               mod_invites:get_invite(Server, Token))),
    ?match(ok, mod_invites:delete_invite_by_token(Server, Token)),
    ?match({error, not_found}, mod_invites:delete_invite_by_token(Server, Token)),
    disconnect(Config).

cleanup_expired(Config) ->
    Server = ?config(server, Config),
    create_account_invite(Server, {<<"foo">>, Server}),
    mod_invites:expire_invites(<<"foo">>, Server),
    Token = token_from_uri(element(1, mod_invites:gen_invite(<<"foobar">>, Server))),
    ?match(1, mod_invites:cleanup_expired()),
    ?match(#invite_token{}, mod_invites:get_invite(Server, Token)),
    ?match(0, mod_invites:cleanup_expired()),
    mod_invites:expire_invites(<<>>, Server),
    ?match(1, mod_invites:cleanup_expired()),
    disconnect(Config).

adhoc_items(Config) ->
    Server = ?config(server, Config),
    ServerJID = jid:from_string(Server),
    User = ?config(user, Config),
    UserJID = jid:from_string(User),

    ?match(deny,
           acl:match_rule(Server,
                          gen_mod:get_module_opt(Server, mod_invites, access_create_account),
                          UserJID)),

    DiscoCommands = #disco_items{node = ?NS_COMMANDS},
    #iq{type = result, sub_els = [#disco_items{node = ?NS_COMMANDS, items = Items}]} =
        send_recv(Config,
                  #iq{type = get,
                      to = ServerJID,
                      sub_els = [DiscoCommands]}),
    ?match(true, [I || I = #disco_item{node = ?NS_INVITE_INVITE} <- Items] /= []),
    #iq{type = result,
        sub_els =
            [#disco_info{node = ?NS_INVITE_INVITE,
                         identities =
                             [#identity{category = <<"automation">>, type = <<"command-node">>}],
                         features = [?NS_COMMANDS]}]} =
        send_recv(Config,
                  #iq{type = get,
                      to = ServerJID,
                      sub_els = [#disco_info{node = ?NS_INVITE_INVITE}]}),
    #iq{type = error} =
        send_recv(Config,
                  #iq{type = get,
                      to = ServerJID,
                      sub_els = [#disco_info{node = ?NS_INVITE_CREATE_ACCOUNT}]}),

    OldOpts = gen_mod:get_module_opts(Server, mod_invites),
    NewOpts = gen_mod:set_opt(access_create_account, account_invite, OldOpts),
    update_module_opts(Server, mod_invites, NewOpts),
    ?match(allow,
           acl:match_rule(Server,
                          gen_mod:get_module_opt(Server, mod_invites, access_create_account),
                          UserJID)),
    #iq{type = result, sub_els = [#disco_items{node = ?NS_COMMANDS, items = NewItems}]} =
        send_recv(Config,
                  #iq{type = get,
                      to = ServerJID,
                      sub_els = [DiscoCommands]}),
    ?match(true, [I || I = #disco_item{node = ?NS_INVITE_INVITE} <- NewItems] /= []),
    ?match(true, [I || I = #disco_item{node = ?NS_INVITE_CREATE_ACCOUNT} <- NewItems] /= []),

    #iq{type = result,
        sub_els =
            [#disco_info{node = ?NS_INVITE_INVITE,
                         identities =
                             [#identity{category = <<"automation">>, type = <<"command-node">>}],
                         features = [?NS_COMMANDS]}]} =
        send_recv(Config,
                  #iq{type = get,
                      to = ServerJID,
                      sub_els = [#disco_info{node = ?NS_INVITE_INVITE}]}),
    #iq{type = result,
        sub_els =
            [#disco_info{node = ?NS_INVITE_CREATE_ACCOUNT,
                         identities =
                             [#identity{category = <<"automation">>, type = <<"command-node">>}],
                         features = [?NS_COMMANDS]}]} =
        send_recv(Config,
                  #iq{type = get,
                      to = ServerJID,
                      sub_els = [#disco_info{node = ?NS_INVITE_CREATE_ACCOUNT}]}),

    update_module_opts(Server, mod_invites, OldOpts),
    ?match(deny,
           acl:match_rule(Server,
                          gen_mod:get_module_opt(Server, mod_invites, access_create_account),
                          UserJID)),
    disconnect(Config).

adhoc_command_invite(Config) ->
    Server = ?config(server, Config),
    ServerJID = jid:from_string(Server),
    User = ?config(user, Config),
    Command = #adhoc_command{node = ?NS_INVITE_INVITE},
    #iq{type = result,
        sub_els =
            [#adhoc_command{status = completed,
                            xdata = #xdata{type = result, fields = XdataFields}}]} =
        send_recv(Config,
                  #iq{type = set,
                      to = ServerJID,
                      sub_els = [Command]}),
    ?match(?NS_INVITE_INVITATION, xdata_field(<<"FORM_TYPE">>, XdataFields)),
    Uri = xdata_field(<<"uri">>, XdataFields),
    ?match({match, [_, _]},
           re:run(Uri,
                  <<"xmpp:",
                    (re_escape(User))/binary,
                    "@",
                    Server/binary,
                    "\\?roster;preauth=(.+)">>)),
    ?match(true, xdata_field(<<"expire">>, XdataFields) /= undefined),
    Token = token_from_uri(Uri),
    ?match(true, mod_invites:is_token_valid(Server, Token, {User, Server})),
    mod_invites:remove_user(User, Server),
    disconnect(Config).

adhoc_command_create_account(Config) ->
    Server = ?config(server, Config),
    ServerJID = jid:from_string(Server),
    Command = #adhoc_command{node = ?NS_INVITE_CREATE_ACCOUNT},
    ResForbidden =
        send_recv(Config,
                  #iq{type = set,
                      to = ServerJID,
                      sub_els = [Command]}),
    ?match(#iq{type = error}, ResForbidden),
    #iq{sub_els = ForbiddenSubEls} = ResForbidden,
    ?match(true,
           [ok || #stanza_error{type = auth, reason = forbidden} <- ForbiddenSubEls] /= []),
    OldOpts = gen_mod:get_module_opts(Server, mod_invites),
    NewOpts = gen_mod:set_opt(access_create_account, account_invite, OldOpts),
    update_module_opts(Server, mod_invites, NewOpts),
    ResultXDataFields1 = test_create_account(Config, <<>>, <<"0">>),
    ?match(?NS_INVITE_INVITATION, xdata_field(<<"FORM_TYPE">>, ResultXDataFields1)),
    ?match({match, [_, _]},
           re:run(xdata_field(<<"uri">>, ResultXDataFields1),
                  <<"xmpp:", Server/binary, "\\?register;preauth=(.+)">>)),
    ResultXDataFields2 = test_create_account(Config, <<"foobar">>, <<"0">>),
    ?match({match, [_, _]},
           re:run(xdata_field(<<"uri">>, ResultXDataFields2),
                  <<"xmpp:foobar@", Server/binary, "\\?register;preauth=(.+)">>)),
    ResultXDataFields3 = test_create_account(Config, <<>>, <<"1">>),
    ?match({match, _},
           re:run(xdata_field(<<"uri">>, ResultXDataFields3),
                  <<"xmpp:", Server/binary, "\\?register;preauth=([a-zA-Z0-9]+)">>,
                  [{capture, all_but_first, binary}])),
    Token3 = token_from_uri(xdata_field(<<"uri">>, ResultXDataFields3, <<>>)),
    #invite_token{account_name = <<>>, type = account_subscription} =
        mod_invites:get_invite(Server, Token3),
    ResultXDataFields4 = test_create_account(Config, <<"foobar_with_sub">>, <<"1">>),
    ?match({match, _},
           re:run(xdata_field(<<"uri">>, ResultXDataFields4),
                  <<"xmpp:foobar_with_sub@", Server/binary, "\\?register;preauth=([a-zA-Z0-9]+)">>,
                  [{capture, all_but_first, binary}])),
    Token4 = token_from_uri(xdata_field(<<"uri">>, ResultXDataFields4, <<>>)),
    #invite_token{account_name = <<"foobar_with_sub">>, type = account_subscription} =
        mod_invites:get_invite(Server, Token4),
    update_module_opts(Server, mod_invites, OldOpts),
    User = jid:nodeprep(?config(user, Config)),
    mod_invites:remove_user(User, Server),
    disconnect(Config).

token_valid(Config) ->
    Server = ?config(server, Config),
    User = ?config(user, Config),
    {TokenURI, _LandingPage} = mod_invites:gen_invite(<<"foobar">>, Server),
    Token = token_from_uri(TokenURI),
    ?match(true, mod_invites:is_token_valid(Server, Token)),
    Inviter = {<<"foo">>, Server},
    #invite_token{token = AccountToken} = create_account_invite(Server, Inviter),
    ?match(true, mod_invites:is_token_valid(Server, AccountToken, Inviter)),
    try mod_invites:is_token_valid(Server, <<"madeUptoken">>) of
        break ->
            broken
    catch
        _:E ->
            ?match(not_found, E)
    end,
    ?match(false,
           mod_invites:is_token_valid(Server, AccountToken, {<<"someoneElse">>, Server})),
    mod_invites:expire_invites(<<"foo">>, Server),
    ?match(false, mod_invites:is_token_valid(Server, AccountToken, Inviter)),
    mod_invites:cleanup_expired(),
    mod_invites:remove_user(User, Server),
    mod_invites:expire_invites(<<>>, Server),
    ?match(1, mod_invites:cleanup_expired()),
    disconnect(Config).

remove_user(Config) ->
    Server = ?config(server, Config),
    User = ?config(user, Config),
    Inviter = {User, Server},
    #invite_token{} = create_account_invite(Server, Inviter),
    ?match(1, length(mod_invites:get_invites(Server, Inviter))),
    mod_invites:remove_user(User, Server),
    ?match(0, length(mod_invites:get_invites(Server, Inviter))),
    disconnect(Config).

expire_tokens(Config) ->
    Server = ?config(server, Config),
    User = ?config(user, Config),
    Inviter = {User, Server},
    #invite_token{token = RosterToken} = mod_invites:create_roster_invite(Server, Inviter),
    #invite_token{token = AccountToken} = create_account_invite(Server, Inviter),
    ?match(true, mod_invites:is_token_valid(Server, RosterToken, Inviter)),
    ?match(1, mod_invites:expire_invites(User, Server)),
    ?match(true, mod_invites:is_token_valid(Server, RosterToken, Inviter)),
    ?match(false, mod_invites:is_token_valid(Server, AccountToken, Inviter)),
    ?match(0, mod_invites:expire_invites(User, Server)),
    mod_invites:cleanup_expired(),
    mod_invites:remove_user(User, Server),
    disconnect(Config).

max_invites(Config0) ->
    Server = ?config(server, Config0),
    User = ?config(user, Config0),
    Inviter = {User, Server},
    OldOpts = gen_mod:get_module_opts(Server, mod_invites),
    NewOpts =
        gen_mod_set_opts(OldOpts, [{max_invites, 3}, {access_create_account, account_invite}]),
    update_module_opts(Server, mod_invites, NewOpts),

    Config = reconnect(Config0),

    #invite_token{} = create_account_invite(Server, Inviter),
    #invite_token{} = create_account_invite(Server, Inviter),
    #invite_token{} = create_account_invite(Server, Inviter),
    ?match({error, num_invites_exceeded}, create_account_invite(Server, Inviter)),
    #invite_token{token = RosterInviteToken} =
        mod_invites:create_roster_invite(Server, Inviter),
    ?match(#iq{type = error}, send_pars(Config, RosterInviteToken)),

    %% we can create more than 3 as an "admin" user
    ?match(0,
           length([error
                   || _ <- lists:seq(1, 4), element(1, mod_invites:gen_invite(Server)) == error])),

    update_module_opts(Server, mod_invites, OldOpts),
    #invite_token{} = create_account_invite(Server, Inviter),
    mod_invites:remove_user(User, Server),
    mod_invites:expire_invites(<<>>, Server),
    ?match(4, mod_invites:cleanup_expired()),
    disconnect(Config).

overuse(Config0) ->
    Server = ?config(server, Config0),
    User = ?config(user, Config0),
    Inviter = {User, Server},
    InviteeJID = jid:make(User, Server),
    OldOpts = gen_mod:get_module_opts(Server, mod_invites),
    NewOpts =
        gen_mod_set_opts(OldOpts, [{max_invites, 10}, {access_create_account, account_invite}]),
    update_module_opts(Server, mod_invites, NewOpts),

    %% make sure we don't crash with a reset token for this user in the system
    #invite_token{} = mod_invites:create_roster_invite(Server, Inviter),
    #invite_token{token = ResetToken} = mod_invites:create_reset_token(User, Server),
    mod_invites:set_invitee(Server, ResetToken, InviteeJID),
    #invite_token{token = AccountToken} = create_account_invite(Server, {<<>>, Server}),
    mod_invites:set_invitee(Server, AccountToken, InviteeJID),

    #invite_token{} = create_account_invite(Server, Inviter),

    mod_invites:remove_user(User, Server),

    meck:new(mod_invites, [passthrough]),
    meck:expect(mod_invites, overuse_limit, 0, 11), % must be higher than max_invites

    OveruseLimit = mod_invites:overuse_limit(),

    ?match([],
           [error
            || _ <- lists:seq(1, OveruseLimit + 1),
               element(1, create_account_invite(Server, {<<>>, Server})) == error]),
    mod_invites:expire_invites(<<>>, Server),
    OverusePlus3 = OveruseLimit + 2,
    ExpiredNum = mod_invites:cleanup_expired(),
    ct:pal("~p ~p", [OverusePlus3, ExpiredNum]),
    ?match(OverusePlus3, ExpiredNum),

    ?match([],
           [error
            || _ <- lists:seq(1, OveruseLimit + 1),
               element(1, create_account_invite(Server, {<<"admin">>, Server})) == error]),
    mod_invites:remove_user(<<"admin">>, Server),

    %% We don't test for actual overuse of account invites, that's part of a unit test instead
    ?match([error],
           [error
            || _ <- lists:seq(1, OveruseLimit + 1),
               element(1, create_roster_invite(Server, {<<"overuser">>, Server})) == error]),
    mod_invites:remove_user(<<"overuser">>, Server),

    %% Make sure we don't crash in the process of using those tokens (set_invitee)
    #invite_token{token = AToken} = create_account_invite(Server, {<<>>, Server}),
    mod_invites:set_invitee(Server, AToken, InviteeJID),

    mod_invites:expire_invites(<<>>, Server),
    ?match(1, mod_invites:cleanup_expired()),

    #invite_token{token = RToken} = create_roster_invite(Server, {<<"foo">>, Server}),
    mod_invites:set_invitee(Server, RToken, InviteeJID),

    #invite_token{token = RToken2} =
        mod_invites:create_roster_invite(Server, {<<"foo">>, Server}),

    Config1 = reconnect(Config0),
    update_module_opts(Server,
                       mod_invites,
                       gen_mod_set_opts(OldOpts, [{access_create_account, account_invite}])),
    ?match(#iq{type = result}, send_pars(Config1, RToken2)),
    ?match(#iq{type = result}, send_iq_register(Config1, <<"overuser">>)),

    _Config2 =
        open_session(bind(auth(set_opt(password,
                                       <<"mySecret">>,
                                       set_opt(user, <<"overuser">>, Config1))))),

    #invite_token{token = RToken3} =
        mod_invites:create_roster_invite(Server, {<<"foo">>, Server}),
    mod_invites:set_invitee(Server, RToken3, jid:make(<<"overuser">>, Server)),
    mod_invites:remove_user(<<"foo">>, Server),

    #invite_token{} = create_account_invite(Server, {<<"overuser">>, Server}),
    ejabberd_auth:remove_user(<<"overuser">>, Server),
    update_module_opts(Server, mod_invites, OldOpts),
    meck:unload([mod_invites]).

presence_with_preauth_token(Config) ->
    Server = ?config(server, Config),
    User = ?config(user, Config),
    self_presence(Config, available),
    Inviter = {<<"inviter">>, Server},
    InviterJID = jid:make(<<"inviter">>, Server),
    ok = ejabberd_auth:try_register(<<"inviter">>, Server, <<"topSecret">>),
    #invite_token{token = RosterToken} = mod_invites:create_roster_invite(Server, Inviter),
    send(Config,
         #presence{type = subscribe,
                   to = InviterJID,
                   sub_els = [#preauth{token = RosterToken}]}),
    _Res =
        ?recv5(#iq{type = set,
                   sub_els =
                       [#roster_query{items =
                                          [#roster_item{ask = subscribe, subscription = none}]}]},
               #iq{type = set,
                   sub_els = [#roster_query{items = [#roster_item{subscription = to}]}]},
               %% I don't understand why we get two of these
               #iq{type = set, sub_els = [#roster_query{items = [#roster_item{}]}]},
               #presence{type = subscribe},
               #presence{type = subscribed}),
    %ct:fail("~p", [Res]),
    ?match(false, mod_invites:is_token_valid(Server, RosterToken, Inviter)),

    SomeoneJID = jid:make(<<"someone_else">>, Server),
    ok = ejabberd_auth:try_register(<<"someone_else">>, Server, <<"topSecret">>),
    %% This would result in error in error.log if not handled correctly and then tests would fail.
    send(Config,
         #presence{type = subscribe,
                   to = SomeoneJID,
                   sub_els = [#preauth{token = <<"madeupToken">>}]}),

    #iq{type = set} = recv_iq(Config),

    %% cleanup the mess
    mod_roster:del_roster(User, Server, jid:tolower(InviterJID)),
    mod_roster:del_roster(User, Server, jid:tolower(SomeoneJID)),
    ejabberd_auth:remove_user(<<"inviter">>, Server),
    ejabberd_auth:remove_user(<<"someone_else">>, Server),
    disconnect(Config).

is_reserved(Config) ->
    Server = ?config(server, Config),
    Inviter = {<<"inviter">>, Server},
    mod_invites:expire_invites(<<"inviter">>, Server),
    mod_invites:cleanup_expired(),
    #invite_token{token = Token} =
        mod_invites:create_account_invite(Server, Inviter, <<"reserved_user">>, false),
    #invite_token{token = TokenLoud} =
        mod_invites:create_account_invite(Server, Inviter, <<"LOUD_reserved_user">>, false),
    ?match({error, reserved},
           mod_invites:create_account_invite(Server, Inviter, <<"reserved_user">>, false)),
    ?match({error, reserved},
           mod_invites:create_account_invite(Server, Inviter, <<"RESERVED_USER">>, false)),
    ?match(false, mod_invites:is_reserved(Server, Token, <<"some_other_username">>)),
    ?match(false, mod_invites:is_reserved(Server, Token, <<"reserved_user">>)),
    ?match(true, mod_invites:is_reserved(Server, Token, <<"loud_reserved_user">>)),
    ?match(false, mod_invites:is_reserved(Server, TokenLoud, <<"loud_reserved_user">>)),
    ?match(true,
           mod_invites:is_reserved(Server, <<"some_other_token">>, <<"reserved_user">>)),
    ?match(true,
           mod_invites:is_reserved(Server, <<"some_other_token">>, <<"RESERVED_USER">>)),
    %% "use" token to create account under different name, then it should not be reserved anymore
    mod_invites:set_invitee(Server, Token, jid:make(<<"some_other_username">>, Server)),
    ?match(false,
           mod_invites:is_reserved(Server, <<"some_other_token">>, <<"reserved_user">>)),
    #invite_token{token = OtherToken} =
        mod_invites:create_account_invite(Server, Inviter, <<"reserved_user">>, false),
    ?match(true, OtherToken /= Token),
    mod_invites:remove_user(<<"inviter">>, Server),
    disconnect(Config).

stream_feature(Config0) ->
    Server = ?config(server, Config0),
    OldOpts = gen_mod:get_module_opts(Server, mod_invites),
    Config1 = reconnect(Config0),
    ?match(true, ?config(register, Config1)),
    ?match(false, ?config(register_ibr_token, Config1)),
    NewOpts = gen_mod:set_opt(access_create_account, account_invite, OldOpts),
    update_module_opts(Server, mod_invites, NewOpts),
    Config2 = reconnect(Config1),
    ?match(true, ?config(register, Config2)),
    ?match(true, ?config(register_ibr_token, Config2)),
    update_module_opts(Server, mod_invites, OldOpts),
    disconnect(Config2).

ibr(Config0) ->
    Server = ?config(server, Config0),
    User = ?config(user, Config0),
    AccountName = <<"new_user">>,
    ok = ejabberd_auth:try_register(<<"inviter">>, Server, <<"topSecret">>),
    OldRegisterOpts = gen_mod:get_module_opts(Server, mod_register),
    NewRegisterOpts = gen_mod:set_opt(allow_modules, [mod_invites], OldRegisterOpts),
    update_module_opts(Server, mod_register, NewRegisterOpts),

    gen_mod:update_module(Server,
                          mod_invites,
                          #{access_create_account => account_invite, max_invites => 3}),
    Config1 = reconnect(Config0),

    ?match(#iq{type = error}, send_iq_register(Config1, AccountName)),

    ?match(#iq{type = error}, send_pars(Config1, <<"bad_token">>)),

    #invite_token{token = RosterToken} =
        mod_invites:create_roster_invite(Server, {<<"inviter">>, Server}),
    ?match(#iq{type = result}, send_pars(Config1, RosterToken)),
    ?match(#iq{type = result}, send_iq_register(Config1, <<"roster_invite_user">>)),
    %% roster tokens should still be valid because they will be used for roster pars later by the
    %% client
    ?match(true, mod_invites:is_token_valid(Server, RosterToken)),

    Config =
        open_session(bind(auth(set_opt(password,
                                       <<"mySecret">>,
                                       set_opt(user, <<"roster_invite_user">>, Config1))))),
    self_presence(Config, available),
    %% our welcome message
    #message{} = recv_message(Config),

    send(Config,
         #presence{type = subscribe,
                   to = jid:make(<<"inviter">>, Server),
                   sub_els = [#preauth{token = RosterToken}]}),
    _Res =
        ?recv5(#iq{type = set,
                   sub_els =
                       [#roster_query{items =
                                          [#roster_item{ask = subscribe, subscription = none}]}]},
               #iq{type = set,
                   sub_els = [#roster_query{items = [#roster_item{subscription = to}]}]},
               %% I don't understand why we get two of these
               #iq{type = set, sub_els = [#roster_query{items = [#roster_item{}]}]},
               #presence{type = subscribe},
               #presence{type = subscribed}),
    %ct:fail("~p", [Res]),
    ?match(false, mod_invites:is_token_valid(Server, RosterToken)),

    lists:foreach(fun(_I) ->
                     #invite_token{} = create_account_invite(Server, {<<"inviter">>, Server})
                  end,
                  lists:seq(1, 3 - 1)),
    {error, num_invites_exceeded} = create_account_invite(Server, {<<"inviter">>, Server}),

    Config11 = reconnect(Config),

    #invite_token{token = Token} =
        mod_invites:create_account_invite(Server, {<<>>, Server}, AccountName, false),
    ?match(#iq{type = result}, send_pars(Config11, Token)),
    ?match(#iq{type = result, sub_els = [#register{username = AccountName}]},
           send_get_iq_register(Config11)),
    ?match(#iq{type = result}, send_iq_register(Config11, AccountName)),

    Config2 = reconnect(Config11),
    ?match(#iq{type = error}, send_pars(Config2, Token)),

    #invite_token{token = Token2} =
        mod_invites:create_account_invite(Server,
                                          {<<>>, Server},
                                          <<"some_unfavorable_name">>,
                                          false),
    ?match(#iq{type = result}, send_pars(Config2, Token2)),
    ?match(#iq{type = result, sub_els = [#register{username = <<"some_unfavorable_name">>}]},
           send_get_iq_register(Config2)),
    ?match(#iq{type = error}, send_iq_register(Config2, User)),
    ?match(#iq{type = error}, send_iq_register(Config2, <<"@invalid_user">>)),
    ?match(#iq{type = result}, send_iq_register(Config2, <<"some_much_better_name">>)),
    ?match(#iq{type = error}, send_iq_register(Config2, <<"one_more_try">>)),

    Config3 = reconnect(Config2),
    #invite_token{token = Token3} = create_account_invite(Server, {<<>>, Server}),
    ?match(#iq{type = result}, send_pars(Config3, Token3)),
    ?match(#iq{type = result, sub_els = [#register{username = <<>>}]},
           send_get_iq_register(Config3)),
    ?match(#iq{type = result}, send_iq_register(Config3, <<"some_self_chosen_name">>)),

    RedirectUrl = <<"http://localhost">>,
    NewRegisterOpts2 = gen_mod:set_opt(redirect_url, RedirectUrl, NewRegisterOpts),
    update_module_opts(Server, mod_register, NewRegisterOpts2),
    Config4 = reconnect(Config3),
    %% check redirect_url works
    #iq{type = result, sub_els = [#register{sub_els = [SubEl]}]} =
        send_get_iq_register(Config4),
    ?match(#oob_x{url = RedirectUrl}, xmpp:decode(SubEl)),
    #invite_token{token = Token4} = create_account_invite(Server, {<<>>, Server}),
    ?match(#iq{type = result}, send_pars(Config4, Token4)),
    #iq{type = result, sub_els = [#register{sub_els = SubEls}]} =
        send_get_iq_register(Config4),
    %% check for absence of redirect_url
    ?match([],
           lists:filter(fun(El) ->
                           Decoded = xmpp:decode(El),
                           case Decoded of
                               #oob_x{url = RedirectUrl} ->
                                   true;
                               _ ->
                                   false
                           end
                        end,
                        SubEls)),
    ?match(#iq{type = result}, send_iq_register(Config4, <<"yet_another_self_chosen_name">>)),

    ejabberd_auth:remove_user(<<"roster_invite_user">>, Server),
    ejabberd_auth:remove_user(AccountName, Server),
    ejabberd_auth:remove_user(<<"yet_another_self_chosen_name">>, Server),
    ejabberd_auth:remove_user(<<"some_self_chosen_name">>, Server),
    ejabberd_auth:remove_user(<<"some_much_better_name">>, Server),
    update_module_opts(Server, mod_register, OldRegisterOpts),
    ejabberd_auth:remove_user(<<"inviter">>, Server),
    disconnect(Config4).

ibr_roster_invite_not_allowed(Config0) ->
    Server = ?config(server, Config0),

    gen_mod:update_module(Server, mod_invites, #{access_create_account => none}),

    Config1 = reconnect(Config0),
    #invite_token{token = RosterToken} =
        mod_invites:create_roster_invite(Server, {<<"inviter">>, Server}),
    ?match(#iq{type = error}, send_pars(Config1, RosterToken)),

    mod_invites:remove_user(<<"inviter">>, Server),
    disconnect(Config1).

ibr_roster_invite_max_invites(Config0) ->
    Server = ?config(server, Config0),

    gen_mod:update_module(Server,
                          mod_invites,
                          #{access_create_account => account_invite, max_invites => 3}),

    #invite_token{token = RosterToken} =
        mod_invites:create_roster_invite(Server, {<<"inviter">>, Server}),

    lists:foreach(fun(_I) ->
                     #invite_token{} = create_account_invite(Server, {<<"inviter">>, Server})
                  end,
                  lists:seq(1, 3)),

    Config1 = reconnect(Config0),
    ?match(#iq{type = error}, send_pars(Config1, RosterToken)),

    mod_invites:remove_user(<<"inviter">>, Server),
    disconnect(Config1).

ibr_reserved(Config0) ->
    Server = ?config(server, Config0),
    Config1 = reconnect(Config0),
    #invite_token{token = _ReservedToken} =
        mod_invites:create_account_invite(Server, {<<>>, Server}, <<"reserved">>, false),
    #invite_token{token = OtherToken} =
        mod_invites:create_account_invite(Server, {<<>>, Server}, <<"some_other">>, false),
    ?match(#iq{type = result}, send_iq_register(Config1, <<"check_registration_works">>)),
    Config2 = reconnect(Config1),
    ?match(#iq{type = error}, send_iq_register(Config2, <<"reserved">>)),
    ?match(#iq{type = result}, send_pars(Config2, OtherToken)),
    ejabberd_auth:remove_user(<<"check_registration_works">>, Server),
    mod_invites:expire_invites(<<>>, Server),
    ?match(2, mod_invites:cleanup_expired()),
    disconnect(Config2).

ibr_subscription(Config0) ->
    Server = ?config(server, Config0),
    ServerJID = jid:from_string(Server),
    User = ?config(user, Config0),
    UserJID = jid:make(User, Server),
    NewAccount = <<"new_friend">>,
    NewAccountJID = jid:make(NewAccount, Server),
    gen_mod:stop_module_keep_config(Server, mod_vcard_xupdate),
    OldOpts = gen_mod:get_module_opts(Server, mod_invites),
    NewOpts = gen_mod:set_opt(access_create_account, account_invite, OldOpts),
    update_module_opts(Server, mod_invites, NewOpts),

    self_presence(Config0, available),

    #invite_token{token = Token} =
        mod_invites:create_account_invite(Server, {User, Server}, NewAccount, true),

    Config1 =
        set_opts([{user, NewAccount},
                  {password, <<"mySecret">>},
                  {resource, <<"invite_tests">>},
                  {receiver, undefined}],
                 Config0),
    Config = connect(Config1),

    ?match(#iq{type = result}, send_pars(Config, Token)),
    ?match(#iq{type = result}, send_iq_register(Config, NewAccount)),

    open_session(bind(auth(Config))),

    _ = ?recv3(#iq{type = set,
                   sub_els =
                       [#roster_query{items =
                                          [#roster_item{jid = NewAccountJID,
                                                        subscription = from}]}]},
               #iq{type = set,
                   sub_els =
                       [#roster_query{items =
                                          [#roster_item{jid = NewAccountJID,
                                                        subscription = both}]}]},
               #presence{from = NewAccountJID, type = subscribed}),

    ?match(true,
           [Friend
            || Friend = #roster{jid = {RUser, RServer, <<>>}, subscription = both}
                   <- mod_roster:get_roster(User, Server),
               {RUser, RServer} == {NewAccount, Server}]
           /= []),
    ?match(true,
           [Friend
            || Friend = #roster{jid = {RUser, RServer, <<>>}, subscription = both}
                   <- mod_roster:get_roster(NewAccount, Server),
               {RUser, RServer} == {User, Server}]
           /= []),
    UserFullJID = jid:make(User, Server, ?config(resource, Config0)),
    NewAccountFullJID = jid:make(NewAccount, Server, ?config(resource, Config)),
    send(Config, #presence{}),

    receive_subscription_stanzas(ServerJID, UserFullJID, NewAccountFullJID),

    mod_roster:del_roster(User, Server, jid:tolower(NewAccountJID)),
    mod_roster:del_roster(NewAccount, Server, jid:tolower(UserJID)),

    update_module_opts(Server, mod_invites, OldOpts),
    disconnect(Config0),
    disconnect(Config),
    ejabberd_auth:remove_user(NewAccount, Server),
    mod_invites:remove_user(User, Server),
    ok.

receive_subscription_stanzas(ServerJID, UserFullJID, NewAccountFullJID) ->
    Stanzas = [pres1, pres2, pres3, msg],
    receive_subscription_stanzas(length(Stanzas),
                                 Stanzas,
                                 ServerJID,
                                 UserFullJID,
                                 NewAccountFullJID).

receive_subscription_stanzas(_, {timeout, ElementsLeft}, _, _, _) ->
    {error, {timeout, ElementsLeft}};
receive_subscription_stanzas(0, [], _, _, _) ->
    done;
receive_subscription_stanzas(0, NotEmpty, _, _, _) ->
    {error, {elements_left, NotEmpty}};
receive_subscription_stanzas(Count,
                             Elements,
                             ServerJID,
                             UserFullJID,
                             NewAccountFullJID) ->
    Res = receive
              #presence{from = UserFullJID, to = NewAccountFullJID} ->
                  lists:delete(pres1, Elements);
              #presence{from = NewAccountFullJID, to = UserFullJID} ->
                  lists:delete(pres2, Elements);
              #presence{from = NewAccountFullJID, to = NewAccountFullJID} ->
                  lists:delete(pres3, Elements);
              #message{from = ServerJID} ->
                  lists:delete(msg, Elements)
          after 100 ->
              {timeout, Elements}
          end,
    receive_subscription_stanzas(Count - 1, Res, ServerJID, UserFullJID, NewAccountFullJID).

%% With captcha_protected, a valid token stands for the CAPTCHA: the
%% register form is the plain one and the plain submit registers. A token
%% that went bad between the preauth and the submit does not.
ibr_captcha(Config0) ->
    Server = ?config(server, Config0),
    OldRegisterOpts = gen_mod:get_module_opts(Server, mod_register),
    NewRegisterOpts = gen_mod:set_opt(captcha_protected, true, OldRegisterOpts),
    update_module_opts(Server, mod_register, NewRegisterOpts),
    Config1 = reconnect(Config0),
    ?match(#iq{type = error}, send_iq_register(Config1, <<"ibr_captcha_0">>)),
    ?match(false, ejabberd_auth:user_exists(<<"ibr_captcha_0">>, Server)),

    #invite_token{token = Token} = create_account_invite(Server, {<<>>, Server}),
    ?match(#iq{type = result}, send_pars(Config1, Token)),
    ?match(#iq{type = result, sub_els = [#register{username = <<>>, xdata = undefined}]},
           send_get_iq_register(Config1)),
    ?match(#iq{type = result}, send_iq_register(Config1, <<"ibr_captcha_1">>)),
    ?match(true, ejabberd_auth:user_exists(<<"ibr_captcha_1">>, Server)),

    Config2 = reconnect(Config1),
    #invite_token{token = Token2} = create_account_invite(Server, {<<>>, Server}),
    ?match(#iq{type = result}, send_pars(Config2, Token2)),
    mod_invites:expire_invite_by_token(Server, Token2),
    ?match(#iq{type = error}, send_iq_register(Config2, <<"ibr_captcha_2">>)),
    ?match(false, ejabberd_auth:user_exists(<<"ibr_captcha_2">>, Server)),

    ejabberd_auth:remove_user(<<"ibr_captcha_1">>, Server),
    update_module_opts(Server, mod_register, OldRegisterOpts),
    mod_invites:expire_invites(<<>>, Server),
    mod_invites:cleanup_expired(),
    disconnect(Config2).

%% With captcha_if_inviter_invited, an invitation stands for the CAPTCHA only
%% if its inviter didn't register with an invitation.
ibr_captcha_if_inviter_invited(Config0) ->
    Server = ?config(server, Config0),
    OldRegisterOpts = gen_mod:get_module_opts(Server, mod_register),
    OldInvitesOpts = gen_mod:get_module_opts(Server, mod_invites),
    update_module_opts(Server,
                       mod_register,
                       gen_mod:set_opt(captcha_protected, true, OldRegisterOpts)),
    InvitesOpts =
        gen_mod:set_opt(access_create_account, all, OldInvitesOpts),
    update_module_opts(Server, mod_invites, InvitesOpts),
    Direct = <<"ibr_captcha_direct">>,
    Invited = <<"ibr_captcha_invited">>,
    ok = ejabberd_auth:try_register(Direct, Server, <<"mySecret">>),
    Register =
        fun(C0, #invite_token{token = Token}, Username) ->
           C = reconnect(C0),
           ?match(#iq{type = result}, send_pars(C, Token)),
           #iq{type = Type} = send_iq_register(C, Username),
           ?match(Type,
                  case ejabberd_auth:user_exists(Username, Server) of
                      true ->
                          result;
                      false ->
                          error
                  end),
           {C, Type}
        end,
    {Config1, result} =
        Register(Config0, create_account_invite(Server, {<<>>, Server}), Invited),

    %% Disabled by default: who the inviter is doesn't matter
    {Config2, result} =
        Register(Config1, create_account_invite(Server, {Invited, Server}), <<"ibr_captcha_a">>),

    update_module_opts(Server,
                       mod_invites,
                       gen_mod:set_opt(captcha_if_inviter_invited, true, InvitesOpts)),
    {Config3, error} =
        Register(Config2, create_account_invite(Server, {Invited, Server}), <<"ibr_captcha_b">>),
    ?match(#iq{type = result, sub_els = [#register{xdata = #xdata{}}]},
           send_get_iq_register(Config3)),
    {Config4, error} =
        Register(Config3,
                 mod_invites:create_roster_invite(Server, {Invited, Server}),
                 <<"ibr_captcha_c">>),
    {Config5, result} =
        Register(Config4, create_account_invite(Server, {<<>>, Server}), <<"ibr_captcha_d">>),
    {Config6, result} =
        Register(Config5, create_account_invite(Server, {Direct, Server}), <<"ibr_captcha_e">>),
    {Config7, result} =
        Register(Config6,
                 mod_invites:create_roster_invite(Server, {Direct, Server}),
                 <<"ibr_captcha_f">>),
    %% The account made with a roster invitation is an invited one too
    {Config8, error} =
        Register(Config7,
                 create_account_invite(Server, {<<"ibr_captcha_f">>, Server}),
                 <<"ibr_captcha_g">>),

    [ejabberd_auth:remove_user(U, Server)
     || U
            <- [Direct,
                Invited,
                <<"ibr_captcha_a">>,
                <<"ibr_captcha_d">>,
                <<"ibr_captcha_e">>,
                <<"ibr_captcha_f">>]],
    update_module_opts(Server, mod_invites, OldInvitesOpts),
    update_module_opts(Server, mod_register, OldRegisterOpts),
    mod_invites:expire_invites(<<>>, Server),
    mod_invites:cleanup_expired(),
    disconnect(Config8).

ibr_conflict(Config0) ->
    Server = ?config(server, Config0),

    OldRegisterOpts = gen_mod:get_module_opts(Server, mod_register),
    NewRegisterOpts = gen_mod:set_opt(allow_modules, [mod_invites], OldRegisterOpts),
    update_module_opts(Server, mod_register, NewRegisterOpts),
    gen_mod:update_module(Server, mod_invites, #{access_create_account => account_invite}),

    Config1 = reconnect(Config0),

    #invite_token{token = Token} =
        mod_invites:create_account_invite(Server, {<<>>, Server}, <<>>, false),
    ?match(#iq{type = result}, send_pars(Config1, Token)),
    Parent = self(),
    Pid = spawn(fun() ->
                   Config11 = connect(lists:keydelete(receiver, 1, Config1)),
                   #iq{type = result} = send_pars(Config11, Token),
                   #iq{type = Type} = send_iq_register(Config11, <<"ibr_conflict_1">>),
                   Parent ! {self(), Type},
                   disconnect(Config11)
                end),
    receive
        {Pid, Result} ->
            ?match(result, Result)
    after 1000 ->
        ct:fail(timeout)
    end,

    ?match(#iq{type = result}, send_get_iq_register(Config1)),
    ?match(#iq{type = error}, send_iq_register(Config1, <<"ibr_conflict_2">>)),
    ?match(false, ejabberd_auth:user_exists(<<"ibr_conflict_2">>, Server)),
    ?match(false, mod_invites:is_token_valid(Server, Token)),

    Config2 = reconnect(Config1),

    #invite_token{token = RosterToken} =
        mod_invites:create_roster_invite(Server, {<<"inviter">>, Server}),
    ?match(#iq{type = result}, send_pars(Config2, RosterToken)),

    Pid2 =
        spawn(fun() ->
                 Config21 = connect(lists:keydelete(receiver, 1, Config2)),
                 #iq{type = result} = send_pars(Config21, RosterToken),
                 #iq{type = Type} = send_iq_register(Config21, <<"ibr_conflict_3">>),
                 Parent ! {self(), Type},
                 disconnect(Config21)
              end),
    receive
        {Pid2, Result2} ->
            ?match(result, Result2)
    after 1000 ->
        ct:fail(timeout)
    end,

    ?match(#iq{type = result}, send_get_iq_register(Config2)),
    ?match(#iq{type = error}, send_iq_register(Config2, <<"ibr_conflict_4">>)),
    ?match(false, ejabberd_auth:user_exists(<<"ibr_conflict_4">>, Server)),
    ?match(true, mod_invites:is_token_valid(Server, RosterToken)),

    mod_invites:remove_user(<<"inviter">>, Server),
    mod_invites:expire_invites(<<>>, Server),
    ?match(1, mod_invites:cleanup_expired()),
    disconnect(Config2),
    ok.

http(Config) ->
    Server = ?config(server, Config),
    User = ?config(user, Config),
    httpc:set_options([{cookies, enabled}]),
    {TokenURI, LandingPage} = mod_invites:gen_invite(Server),
    Token = token_from_uri(TokenURI),
    {ok, {{_, 200, _}, Headers, Body}} = httpc:request(LandingPage),
    {match, [TokenURI]} =
        re:run(
            proplists:get_value("link", Headers), "<(.+)>", [{capture, [1], binary}]),
    {match, RegistrationURLs} =
        re:run(Body,
               <<"href=\"", Token/binary, "([a-zA-Z0-9\/\-]+)\"">>,
               [global, {capture, [1], binary}]),
    Apps =
        mod_invites_http:apps_json(Server, <<"en">>, [{static, <<"/static">>}, {uri, <<>>}]),
    ?match(true, length(RegistrationURLs) == length(Apps) + 1),
    BaseURL = mod_invites_http:landing_page(Server, mod_invites:get_invite(Server, Token)),
    lists:foreach(fun([URL]) ->
                     FullURL = <<BaseURL/binary, "/", URL/binary>>,
                     ct:pal("Checking url ~p", [FullURL]),
                     ?match({ok, {{_, 200, _}, _, _}}, httpc:request(FullURL))
                  end,
                  RegistrationURLs),

    {ok, {{_, 404, _}, _, _}} = httpc:request(<<BaseURL/binary, "/UnkonwnApp">>),
    {ok, {{_, 404, _}, _, _}} = httpc:request(<<BaseURL/binary, "/UnkonwnApp/registration">>),
    {ok, {{_, 404, _}, _, _}} = httpc:request(<<BaseURL/binary, "/Dino/unknownpath">>),

    [Last] = hd(lists:reverse(RegistrationURLs)),
    RegURL = <<BaseURL/binary, Last/binary>>,
    CSRFToken = get_csrf_token(RegURL),

    {ok, {{_, 400, _}, _, _}} = post(RegURL, <<"badtoken">>, CSRFToken, <<"foo">>, <<"bar">>),
    {ok, {{_, 400, _}, _, _}} = post(RegURL, Token, CSRFToken, User, <<"bar">>),
    {ok, {{_, 400, _}, _, _}} = post(RegURL, Token, CSRFToken, <<"@invalidUser">>, <<"bar">>),
    {ok, {{_, 400, _}, _, _}} = post(RegURL, Token, <<"foo">>, <<"bar">>),
    {ok, {{_, 400, _}, _, _}} =
        post(RegURL,
             Token,
             <<"guLRkZZFv+CGI7UbCnyija0KwPFmob71RGvGa7dQ5G4=">>,
             <<"foo">>,
             <<"bar">>),
    {ok, {{_, 400, _}, _, _}} = post(RegURL, Token, <<"nohashtoken">>, <<"foo">>, <<"bar">>),
    {ok, {{_, 200, _}, _, _}} = post(RegURL, Token, CSRFToken, <<"foo">>, <<"bar">>),
    {ok, {{_, 404, _}, _, _}} = post(RegURL, Token, CSRFToken, <<"foo">>, <<"bar">>),
    {ok, {{_, 404, _}, _, _}} = httpc:request(LandingPage),
    lists:foreach(fun([URL]) ->
                     FullURL = <<BaseURL/binary, "/", URL/binary>>,
                     ct:pal("Checking url ~p", [FullURL]),
                     ?match({ok, {{_, 404, _}, _, _}}, httpc:request(FullURL))
                  end,
                  RegistrationURLs),
    RosterInvite =
        #invite_token{token = RosterToken} =
            mod_invites:create_roster_invite(Server, {<<"inviter">>, Server}),
    RosterURL = mod_invites_http:landing_page(Server, RosterInvite),
    {ok, {{_, 200, _}, _, _}} = httpc:request(RosterURL),
    FakeRegURL = <<RosterURL/binary, "/registration">>,
    {ok, {{_, 404, _}, _, _}} =
        post(FakeRegURL, RosterToken, CSRFToken, <<"baz">>, <<"bar">>),
    ejabberd_auth:remove_user(<<"foo">>, Server),
    mod_invites:remove_user(<<"inviter">>, Server),
    disconnect(Config).

create_invite_page(Config) ->
    Server = ?config(server, Config),
    User = ?config(user, Config),
    Password = ?config(password, Config),

    gen_mod:update_module(Server, mod_invites, #{access_create_account => none}),

    AutoURL = ejabberd_http:get_auto_url(any, mod_invites),
    BaseURL = misc:expand_keyword(<<"@HOST@">>, AutoURL, Server),

    httpc:set_options([{cookies, disabled}]),

    ?match({ok, {{_, 400, _}, _, _}}, post(BaseURL, [], <<>>)),
    ?match({ok, {{_, 400, _}, _, _}},
           post(BaseURL,
                [],
                to_qs([{user, User}, {password, Password}, {csrf_token, <<"some_nonsense">>}]))),

    CSRFToken = get_csrf_token(BaseURL),
    %% still not working because no cookie
    ?match({ok, {{_, 400, _}, _, _}},
           post(BaseURL, [], to_qs([{user, User}, {password, Password}, {csrf_token, CSRFToken}]))),

    httpc:set_options([{cookies, enabled}]),

    NewCSRFToken = get_csrf_token(BaseURL),

    %% user not allowed to create invites
    ?match({ok, {{_, 400, _}, _, _}},
           post(BaseURL,
                [],
                to_qs([{user, User}, {password, Password}, {csrf_token, NewCSRFToken}]))),

    OldOpts = gen_mod:get_module_opts(Server, mod_invites),
    NewOpts = gen_mod:set_opt(access_create_account, account_invite, OldOpts),
    update_module_opts(Server, mod_invites, NewOpts),

    ?match({ok, {{_, 200, _}, _, _}},
           post(BaseURL,
                [],
                to_qs([{user, User}, {password, Password}, {csrf_token, NewCSRFToken}]))),
    ?match({ok, {{_, 400, _}, _, _}},
           post(BaseURL,
                [],
                to_qs([{user, User}, {password, <<"bad_password">>}, {csrf_token, NewCSRFToken}]))),
    ?match({ok, {{_, 400, _}, _, _}},
           post(BaseURL,
                [],
                to_qs([{user, User},
                       {password, Password},
                       {csrf_token, NewCSRFToken},
                       {account_name, User}]))),
    ?match({ok, {{_, 200, _}, _, _}},
           post(BaseURL,
                [],
                to_qs([{user, User},
                       {password, Password},
                       {csrf_token, NewCSRFToken},
                       {account_name, <<"some_free_account_name">>}]))),
    %% now it's reserved
    ?match({ok, {{_, 400, _}, _, _}},
           post(BaseURL,
                [],
                to_qs([{user, User},
                       {password, Password},
                       {csrf_token, NewCSRFToken},
                       {account_name, <<"some_free_account_name">>}]))),

    mod_invites:remove_user(User, Server),
    update_module_opts(Server, mod_invites, OldOpts),
    disconnect(Config).

reset_token(Config0) ->
    Server = ?config(server, Config0),
    User = ?config(user, Config0),
    Password = ?config(password, Config0),

    httpc:set_options([{cookies, enabled}]),

    OldRegisterOpts = gen_mod:get_module_opts(Server, mod_register),
    NewRegisterOpts = gen_mod:set_opt(allow_modules, [mod_invites], OldRegisterOpts),
    update_module_opts(Server, mod_register, NewRegisterOpts),

    Config1 = reconnect(Config0),

    #invite_token{token = Token} = mod_invites:create_reset_token(User, Server),

    BaseURL = mod_invites_http:landing_page(Server, mod_invites:get_invite(Server, Token)),
    CSRFToken = get_csrf_token(BaseURL),

    ?match(true, ejabberd_auth:check_password(User, <<>>, Server, Password)),

    ?match(#iq{type = error}, send_iq_register(Config1, User, <<"newPassword">>)),
    ?match(#iq{type = result}, send_pars(Config1, Token)),
    ?match(#iq{type = error}, send_iq_register(Config1, <<"wrong_user">>, <<"newPassword">>)),
    ?match(#iq{type = result}, send_iq_register(Config1, User, <<"newPassword">>)),

    ?match(true, ejabberd_auth:check_password(User, <<>>, Server, <<"newPassword">>)),
    ?match(false, ejabberd_auth:check_password(User, <<>>, Server, Password)),

    ?match(false, mod_invites:is_token_valid(Server, Token)),

    {ok, {{_, 404, _}, _, _}} = post(BaseURL, Token, CSRFToken, User, <<"anotherPassword">>),

    #invite_token{token = Token2} = mod_invites:create_reset_token(User, Server),
    BaseURL2 = mod_invites_http:landing_page(Server, mod_invites:get_invite(Server, Token2)),
    CSRFToken2 = get_csrf_token(BaseURL2),

    {ok, {{_, 400, _}, _, _}} =
        post(BaseURL2, Token2, CSRFToken, User, <<"anotherPassword">>),
    {ok, {{_, 400, _}, _, _}} =
        post(BaseURL2, Token2, CSRFToken2, <<"wronguser">>, <<"anotherPassword">>),
    {ok, {{_, 200, _}, _, _}} =
        post(BaseURL2, Token2, CSRFToken2, User, <<"anotherPassword">>),
    ?match(true, ejabberd_auth:check_password(User, <<>>, Server, <<"anotherPassword">>)),

    ok = mod_register:try_set_password(User, Server, Password),
    update_module_opts(Server, mod_register, OldRegisterOpts),
    mod_invites:expire_invites(<<>>, Server),
    ?match(2, mod_invites:cleanup_expired()),
    disconnect(Config1).

%%%===================================================================
%%% Internal functions
%%%===================================================================
single_test(T) ->
    list_to_atom("invites_" ++ atom_to_list(T)).

token_from_uri(Uri) ->
    {match, [Token]} =
        re:run(Uri, ".+preauth=([a-zA-z0-9]+)", [{capture, all_but_first, binary}]),
    Token.

create_account_invite(Server, Inviter) ->
    mod_invites:create_account_invite(Server, Inviter, <<>>, false).

create_roster_invite(Server, Inviter) ->
    mod_invites:create_roster_invite(Server, Inviter).

update_module_opts(Host, Module, Opts) ->
    [EjabMod] = ets:lookup(ejabberd_modules, {Module, Host}),
    ets:insert(ejabberd_modules, EjabMod#ejabberd_module{opts = Opts}).

xdata_field(Var, Fields) ->
    xdata_field(Var, Fields, undefined).

xdata_field(_Var, [], Default) ->
    Default;
xdata_field(Var, [#xdata_field{var = Var, values = [<<>> | _]} | _], Default) ->
    Default;
xdata_field(Var, [#xdata_field{var = Var, values = [Result | _]} | _], _Default) ->
    Result;
xdata_field(Var, [_NoMatch | Fields], Default) ->
    xdata_field(Var, Fields, Default).

xdata_field_set(Var, Val, Fields) ->
    xdata_field_set(Var, Val, Fields, []).

xdata_field_set(Var, _Val, [], _Result) ->
    throw({error, {not_found, Var}});
xdata_field_set(Var, Val, [#xdata_field{var = Var} = Field | Fields], Result) ->
    Result ++ [Field#xdata_field{values = [Val]} | Fields];
xdata_field_set(Var, Val, [Field | Tail], Result) ->
    xdata_field_set(Var, Val, Tail, Result ++ [Field]).

test_create_account(Config, Username, Subscription) ->
    Server = ?config(server, Config),
    ServerJID = jid:from_string(Server),
    Command = #adhoc_command{node = ?NS_INVITE_CREATE_ACCOUNT},
    #iq{type = result,
        sub_els =
            [#adhoc_command{status = executing,
                            sid = SID,
                            node = ?NS_INVITE_CREATE_ACCOUNT,
                            actions = #adhoc_actions{execute = complete, complete = true},
                            xdata = #xdata{type = form, fields = XdataFields0}}]} =
        send_recv(Config,
                  #iq{type = set,
                      to = ServerJID,
                      sub_els = [Command]}),
    XdataFields =
        xdata_field_set(<<"username">>,
                        Username,
                        xdata_field_set(<<"roster-subscription">>, Subscription, XdataFields0)),
    #iq{type = result,
        sub_els =
            [#adhoc_command{status = completed,
                            sid = SID,
                            node = ?NS_INVITE_CREATE_ACCOUNT,
                            xdata = #xdata{type = result, fields = ResultXDataFields}}]} =
        send_recv(Config,
                  #iq{type = set,
                      to = ServerJID,
                      sub_els =
                          [Command#adhoc_command{sid = SID,
                                                 xdata =
                                                     #xdata{type = submit,
                                                            fields = XdataFields}}]}),
    ResultXDataFields.

connect(Config) ->
    process_stream_features(init_stream(Config)).

reconnect(Config) ->
    connect(disconnect(Config)).

process_stream_features(Config) ->
    receive
        #stream_features{sub_els = Fs} ->
            ct:pal("stream features: ~p", [Fs]),
            lists:foldl(fun (#feature_register{}, Acc) ->
                                set_opt(register, true, Acc);
                            (#feature_register_ibr_token{}, Acc) ->
                                set_opt(register_ibr_token, true, Acc);
                            (_, Acc) ->
                                Acc
                        end,
                        set_opt(register, false, set_opt(register_ibr_token, false, Config)),
                        Fs)
    end.

send_get_iq_register(Config) ->
    ServerJID = jid:from_string(?config(server, Config)),
    send_recv(Config,
              #iq{type = get,
                  to = ServerJID,
                  sub_els = [#register{}]}).

send_iq_register(Config, Username) ->
    send_iq_register(Config, Username, <<"mySecret">>).

send_iq_register(Config, Username, Password) ->
    ServerJID = jid:from_string(?config(server, Config)),
    send_recv(Config,
              #iq{type = set,
                  to = ServerJID,
                  sub_els = [#register{username = Username, password = Password}]}).

send_pars(Config, Token) ->
    ServerJID = jid:from_string(?config(server, Config)),
    send_recv(Config,
              #iq{type = set,
                  to = ServerJID,
                  sub_els = [#preauth{token = Token}]}).

post(URL, Token, User, Password) ->
    Data = to_qs([{token, Token}, {user, User}, {password, Password}]),
    post(URL, [], Data).

post(URL, Token, CSRFToken, User, Password) ->
    Data =
        to_qs([{token, Token}, {user, User}, {password, Password}, {csrf_token, CSRFToken}]),
    post(URL, [], Data).

post(URL, Headers, Data) ->
    httpc:request(post, {URL, Headers, "application/x-www-form-urlencoded", Data}, [], []).

to_qs(List) ->
    lists:foldl(fun ({K, V}, <<>>) ->
                        <<(atom_to_binary(K))/binary, "=", (uri_string:quote(V))/binary>>;
                    ({K, V}, QS) ->
                        <<QS/binary,
                          "&",
                          (atom_to_binary(K))/binary,
                          "=",
                          (uri_string:quote(V))/binary>>
                end,
                <<>>,
                List).

get_csrf_token(URL) ->
    {ok, {{_, 200, _}, _, Body}} = httpc:request(URL),
    {match, [[CSRFToken]]} =
        re:run(Body,
               <<"<input.+name=\"csrf_token\" value=\"(.+)\"">>,
               [global, {capture, [1], binary}]),
    ct:pal("extracted csrf token: ~p", [CSRFToken]),
    CSRFToken.

gen_mod_set_opts(OldOpts, NewOpts) ->
    lists:foldl(fun({Opt, Val}, Opts) -> gen_mod:set_opt(Opt, Val, Opts) end,
                OldOpts,
                NewOpts).

re_escape(Str) ->
    re_escape(Str, <<>>).

re_escape(<<>>, Escaped) ->
    ct:pal("escaped: ~p", [Escaped]),
    Escaped;
re_escape(<<C:1/binary, Tail/binary>>, Acc) ->
    case lists:member(C,
                      [<<".">>,
                       <<"*">>,
                       <<"+">>,
                       <<"?">>,
                       <<"^">>,
                       <<"$">>,
                       <<"(">>,
                       <<")">>,
                       <<"[">>,
                       <<"]">>,
                       <<"{">>,
                       <<"}">>,
                       <<"|">>,
                       <<";">>,
                       <<"!">>,
                       <<"`">>,
                       <<"#">>,
                       <<"~">>,
                       <<"!">>,
                       <<"_">>,
                       <<"-">>,
                       <<"=">>,
                       <<"\\">>])
    of
        true ->
            re_escape(Tail, <<Acc/binary, <<"\\", C/binary>>/binary>>);
        false ->
            re_escape(Tail, <<Acc/binary, C/binary>>)
    end.
