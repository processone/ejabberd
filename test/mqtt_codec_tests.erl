-module(mqtt_codec_tests).

-include_lib("eunit/include/eunit.hrl").

subscribe_subscription_identifier_test() ->
    ?assertMatch({ok, _, _}, decode_subscribe(1)),
    ?assertEqual({error, {bad_property, subscribe, subscription_identifier}},
                 decode_subscribe(0)).

publish_subscription_identifier_test() ->
    ?assertMatch({ok, _, _}, decode_publish(1)),
    ?assertEqual({error, {bad_property, publish, subscription_identifier}},
                 decode_publish(0)).

decode_subscribe(ID) ->
    decode(16#82, <<1:16, 2, 16#0B, ID, 3:16, "a/b", 1>>).

decode_publish(ID) ->
    decode(16#30, <<3:16, "a/b", 2, 16#0B, ID>>).

decode(Type, Body) ->
    mqtt_codec:decode(mqtt_codec:new(65536, 5),
                      <<Type, (byte_size(Body)), Body/binary>>).
