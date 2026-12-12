-module(captcha_pow_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("xmpp/include/xmpp.hrl").
-include("ejabberd_http.hrl").

%% Fixed vector, computed with sha256sum: the lowercase hex digest of
%% "example.com0" ends with "e56d2", so it is a valid proof for that label.
-define(PREFIX, <<"example.com">>).
-define(SOLUTION, <<"example.com0">>).
-define(LABEL, <<"e56d2">>).

pow_label_shape_test() ->
    L = ejabberd_captcha:pow_label(5),
    ?assertEqual(5, byte_size(L)),
    <<First, _/binary>> = L,
    ?assert((First >= $8 andalso First =< $9)
	    orelse (First >= $a andalso First =< $f)),
    ?assert(lists:all(fun(C) ->
			      (C >= $0 andalso C =< $9)
				  orelse (C >= $a andalso C =< $f)
		      end, binary_to_list(L))).

verify_pow_test() ->
    ?assert(ejabberd_captcha:verify_pow(?SOLUTION, ?PREFIX, ?LABEL)),
    ?assertNot(ejabberd_captcha:verify_pow(?SOLUTION, ?PREFIX, <<"12345">>)),
    ?assertNot(ejabberd_captcha:verify_pow(?SOLUTION, <<"evil.com">>, ?LABEL)),
    ?assertNot(ejabberd_captcha:verify_pow(<<"garbage">>, ?PREFIX, ?LABEL)),
    Big = <<?PREFIX/binary, (binary:copy(<<"a">>, 300))/binary>>,
    ?assertNot(ejabberd_captcha:verify_pow(Big, ?PREFIX, ?LABEL)).

process_reply_roundtrip_test() ->
    Id = <<"pow-test-id">>,
    ok = ejabberd_captcha:insert_pow_challenge(Id, ?PREFIX, ?LABEL),
    ?assertEqual(ok, ejabberd_captcha:process_reply(reply_form(Id, ?SOLUTION))),
    %% single-use
    ?assertEqual({error, not_found},
		 ejabberd_captcha:process_reply(reply_form(Id, ?SOLUTION))),
    %% a wrong solution (fails the prefix bind) is a bad match
    ok = ejabberd_captcha:insert_pow_challenge(Id, ?PREFIX, ?LABEL),
    ?assertEqual({error, bad_match},
		 ejabberd_captcha:process_reply(
		   reply_form(Id, <<"notprefix-", ?SOLUTION/binary>>))).

reply_form(Id, Solution) ->
    Fields = captcha_form:encode(
	       [{challenge, Id}, {'SHA-256', Solution}], <<"en">>, [challenge]),
    #xcaptcha{xdata = #xdata{type = submit, fields = Fields}}.

%% The web page's answer (check_captcha_counter/2): the counter alone, the
%% challenge's prefix put in front of it by the server; single-use.
web_counter_test() ->
    Id = <<"pow-web-id">>,
    ok = ejabberd_captcha:insert_pow_challenge(Id, ?PREFIX, ?LABEL),
    ?assertEqual(captcha_non_valid, ejabberd_captcha:check_captcha_counter(Id, <<"1">>)),
    ?assertEqual(captcha_not_found, ejabberd_captcha:check_captcha_counter(Id, <<"0">>)),
    ok = ejabberd_captcha:insert_pow_challenge(Id, ?PREFIX, ?LABEL),
    ?assertEqual(captcha_valid, ejabberd_captcha:check_captcha_counter(Id, <<"0">>)),
    ?assertEqual(captcha_not_found, ejabberd_captcha:check_captcha_counter(Id, <<"0">>)),
    ?assertEqual(captcha_not_found, ejabberd_captcha:check_captcha_counter(<<"none">>, <<"0">>)).

%% The page: the challenge's prefix and label for its script, the script
%% in place and allowed by its hash, nothing else.
web_page_test() ->
    _ = (catch ets:new(translations, [named_table, public])),
    Id = <<"pow-web-page">>,
    ok = ejabberd_captcha:insert_pow_challenge(Id, ?PREFIX, ?LABEL),
    {ok, Els} = ejabberd_captcha:build_pow_html(Id, <<"en">>),
    {200, Headers, Html} = ejabberd_captcha:html_output(200, [], ejabberd_web:make_xhtml(Els)),
    ?assertEqual(<<"text/html; charset=utf-8">>, proplists:get_value(<<"Content-Type">>, Headers)),
    CSP = proplists:get_value(<<"Content-Security-Policy">>, Headers),
    [_, Rest] = binary:split(Html, <<"<script>">>),
    [Script, _] = binary:split(Rest, <<"</script>">>),
    Hash = base64:encode(crypto:hash(sha256, Script)),
    ?assertNotEqual(nomatch, binary:match(CSP, <<"script-src 'sha256-", Hash/binary, "'">>)),
    ?assertNotEqual(nomatch, binary:match(CSP, <<"default-src 'none'">>)),
    ?assertEqual(nomatch, binary:match(CSP, <<"unsafe-eval">>)),
    ?assertNotEqual(nomatch, binary:match(Script, <<"crypto.subtle">>)),
    ?assertNotEqual(nomatch, binary:match(Html, <<"data-prefix='", ?PREFIX/binary, "'">>)),
    ?assertNotEqual(nomatch, binary:match(Html, <<"data-label='", ?LABEL/binary, "'">>)),
    ?assertNotEqual(nomatch, binary:match(Html, <<"name='counter'">>)),
    ?assertEqual(captcha_not_found, ejabberd_captcha:build_pow_html(<<"none">>, <<"en">>)),
    Plain = ejabberd_web:make_xhtml([]),
    ?assertEqual({200, [], Plain}, ejabberd_captcha:html_output(200, [], Plain)).

%% The challenge's own page (captcha_url/<id>): the answer shown, to be
%% entered in the client's field; no button sending it for a challenge that
%% calls nothing back (the registration form's).
web_challenge_page_test() ->
    _ = (catch ets:new(translations, [named_table, public])),
    Id = <<"pow-web-own-page">>,
    ok = ejabberd_captcha:insert_pow_challenge(Id, ?PREFIX, ?LABEL),
    {200, _, Html} = ejabberd_captcha:process([], #request{method = 'GET', lang = <<"en">>,
							     path = [<<"captcha">>, Id]}),
    ?assertNotEqual(nomatch, binary:match(Html, <<"data-submit='show'">>)),
    ?assertNotEqual(nomatch, binary:match(Html, <<"id='pow-answer'">>)),
    ?assertEqual(nomatch, binary:match(Html, <<"id='pow-send'">>)),
    ?assertEqual(nomatch, binary:match(Html, <<"<img">>)).
