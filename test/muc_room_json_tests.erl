-module(muc_room_json_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("xmpp/include/xmpp.hrl").
-include("mod_muc_room.hrl").
-include("ejabberd_db_serialize.hrl").

room_affiliations_test() ->
    Affs = [{{<<"alice">>, <<"example.org">>, <<>>},
             #affiliation{affiliation = owner, reason = <<"creator">>}},
            {{<<"bob">>, <<"example.org">>, <<>>}, member},
            {{<<"eve">>, <<"example.org">>, <<>>}, {outcast, <<"spam">>}}],
    Opts = room_options_to_json({affiliations, Affs}),
    ?assertEqual([entry(<<"alice@example.org">>, <<"owner">>, <<"creator">>),
                  entry(<<"bob@example.org">>, <<"member">>, <<>>),
                  entry(<<"eve@example.org">>, <<"outcast">>, <<"spam">>)],
                 maps:get(<<"affiliatons">>, Opts)).

room_roles_test() ->
    Roles = [{{<<"alice">>, <<"example.org">>, <<>>}, moderator},
             {{<<"bob">>, <<"example.org">>, <<>>}, {visitor, <<"muted">>}}],
    Opts = room_options_to_json({roles, Roles}),
    ?assertEqual([entry(<<"alice@example.org">>, <<"moderator">>, <<>>),
                  entry(<<"bob@example.org">>, <<"visitor">>, <<"muted">>)],
                 maps:get(<<"roles">>, Opts)).

room_options_to_json(Option) ->
    Room = #serialize_muc_room_v1{serverhost = <<"example.org">>, name = <<"test">>,
                                  host = <<"conference.example.org">>, options = [Option]},
    #{<<"options">> := Opts} = misc:json_decode(ejabberd_db_serialize:to_json(Room)),
    Opts.

entry(Jid, Type, Msg) ->
    #{<<"jid">> => Jid, <<"type">> => Type, <<"msg">> => Msg}.
