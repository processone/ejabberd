%%%-------------------------------------------------------------------
%%% File    : ejabberd_captcha.erl
%%% Author  : Evgeniy Khramtsov <xramtsov@gmail.com>
%%% Purpose : CAPTCHA processing.
%%% Created : 26 Apr 2008 by Evgeniy Khramtsov <xramtsov@gmail.com>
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

-module(ejabberd_captcha).

-protocol({xep, 158, '1.0.1', '2.1.0', "complete", ""}).
-protocol({xep, 231, '1.1', '2.1.0', "complete", ""}).

-behaviour(gen_server).

%% API
-export([start_link/0]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2,
	 handle_info/2, terminate/2, code_change/3]).

-export([create_captcha/6, build_captcha_html/2,
	 check_captcha/2, process_reply/1, process/2,
	 is_feature_available/0, create_captcha_x/5,
	 host_up/1, host_down/1,
	 config_reloaded/0, process_iq/1]).
-export([build_pow_html/2, check_captcha_counter/2, html_output/3]).

-ifdef(TEST).
-export([verify_pow/3, pow_label/1, insert_pow_challenge/3]).
-endif.

-include_lib("xmpp/include/xmpp.hrl").
-include("logger.hrl").
-include("ejabberd_http.hrl").
-include("translate.hrl").

-define(CAPTCHA_LIFETIME, 120000).
-define(LIMIT_PERIOD, 60*1000*1000).
%% The script element build_pow_html/2 leaves in a page; html_output/3
%% puts the solver in its place.
-define(POW_MARK, <<"/*pow*/">>).

-type image_error() :: efbig | enodata | limit | malformed_image | timeout.
-type priority() :: neg_integer().
-type callback() :: fun((captcha_succeed | captcha_failed) -> any()).

-record(state, {limits = treap:empty() :: treap:treap(),
		enabled = false :: boolean()}).

-record(captcha, {id :: binary(),
                  pid :: pid() | undefined,
                  key :: binary() | undefined,
                  tref :: reference(),
                  args :: any(),
                  pow :: {binary(), binary()} | undefined}).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [],
			  []).

-spec captcha_text(binary()) -> binary().
captcha_text(Lang) ->
    translate:translate(Lang, ?T("Enter the text you see")).

-spec mk_ocr_field(binary(), binary(), binary()) -> xdata_field().
mk_ocr_field(Lang, CID, Type) ->
    URI = #media_uri{type = Type, uri = <<"cid:", CID/binary>>},
    [_, F] = captcha_form:encode([{ocr, <<>>}], Lang, [ocr]),
    xmpp:set_els(F, [#media{uri = [URI]}]).

-spec mk_pow_field(binary(), binary()) -> xdata_field().
mk_pow_field(Lang, Label) ->
    [_, F] = captcha_form:encode([{'SHA-256', <<>>}], Lang, ['SHA-256']),
    F#xdata_field{label = Label}.

update_captcha_key(_Id, Key, Key) ->
    ok;
update_captcha_key(Id, _Key, Key2) ->
    true = ets:update_element(captcha, Id, [{4, Key2}]).

-spec create_captcha(binary(), jid(), jid(),
                     binary(), any(),
		     callback() | term()) -> {error, image_error()} |
					     {ok, binary(), [text()], [xmpp_element()]}.
create_captcha(SID, From, To, Lang, Limiter, Args) ->
    Id = misc:strong_alphanum_token(),
    ImageRes = maybe_create_image(Limiter),
    Pow = ejabberd_option:captcha_pow(),
    case build_challenge_fields(Id, To, Lang, ImageRes, Pow) of
	{ok, ChallengeFields, ExtraEls, Key, PowState} ->
	    JID = jid:encode(From),
	    Fs = captcha_form:encode(
		   [{from, To}, {challenge, Id}, {sid, SID} | ChallengeFields],
		   Lang, [challenge]),
	    PowInstr = case Pow of
			   N when is_integer(N), N >= 1 -> pow_instructions(Id, Lang, [pow]);
			   _ -> []
		       end,
	    X = #xdata{type = form, fields = Fs, instructions = PowInstr},
	    Captcha = #xcaptcha{xdata = X},
	    {BodyString, OOB} =
		case {Key, pow_page_url(Id)} of
		    {undefined, undefined} ->
			{{?T("Your subscription request and/or messages to ~s have been blocked. "
			     "To unblock your subscription request, solve the proof of work "
			     "in this message"), [JID]},
			 []};
		    {undefined, URL} ->
			{{?T("Your subscription request and/or messages to ~s have been blocked. "
			     "To unblock your subscription request, visit ~s"), [JID, URL]},
			 [#oob_x{url = URL}]};
		    _ ->
			{{?T("Your subscription request and/or messages to ~s have been blocked. "
			     "To unblock your subscription request, visit ~s"), [JID, get_url(Id)]},
			 [#oob_x{url = get_url(Id)}]}
		end,
	    Body = xmpp:mk_text(BodyString, Lang),
	    Hint = #hint{type = 'no-store'},
	    Tref = erlang:send_after(?CAPTCHA_LIFETIME, ?MODULE, {remove_id, Id}),
	    ets:insert(captcha,
		       #captcha{id = Id, pid = self(), key = Key, tref = Tref,
				args = Args, pow = PowState}),
	    {ok, Id, Body, [Hint | OOB] ++ [Captcha | ExtraEls]};
	{error, _} = Err ->
	    Err
    end.

-spec create_captcha_x(binary(), jid(), binary(), any(), xdata()) ->
			      {ok, [xmpp_element()]} | {error, image_error()}.
create_captcha_x(SID, To, Lang, Limiter, #xdata{fields = Fs} = X) ->
    Id = misc:strong_alphanum_token(),
    ImageRes = maybe_create_image(Limiter),
    Pow = ejabberd_option:captcha_pow(),
    case build_challenge_fields(Id, To, Lang, ImageRes, Pow) of
	{ok, ChallengeFields, ExtraEls, Key, PowState} ->
	    [H | T] = captcha_form:encode(
			[{from, To}, {challenge, Id}, {sid, SID} | ChallengeFields],
			Lang, [challenge]),
	    PowInstr = case PowState of
			   undefined -> [];
			   _ -> pow_instructions(Id, Lang, [pow])
		       end,
	    Captcha = X#xdata{type = form, fields = [H | Fs ++ T],
			      instructions = X#xdata.instructions ++ PowInstr},
	    Tref = erlang:send_after(?CAPTCHA_LIFETIME, ?MODULE, {remove_id, Id}),
	    ets:insert(captcha, #captcha{id = Id, key = Key, tref = Tref, pow = PowState}),
	    {ok, [Captcha | ExtraEls]};
	{error, _} = Err ->
	    Err
    end.

maybe_create_image(Limiter) ->
    case captcha_cmd_configured() of
	true -> create_image(Limiter);
	false -> false
    end.

build_challenge_fields(Id, To, Lang, ImageRes, Pow) ->
    {ImgFields, ImgEls, Key} =
	case ImageRes of
	    {ok, Type, K, Image} ->
		CID = <<"sha1+", (str:sha(Image))/binary, "@bob.xmpp.org">>,
		Data = #bob_data{cid = CID, 'max-age' = 0, type = Type, data = Image},
		HelpTxt = translate:translate(
			    Lang, ?T("If you don't see the CAPTCHA image here, visit the web page.")),
		Imageurl = get_url(<<Id/binary, "/image">>),
		{[{'captcha-fallback-text', HelpTxt},
		  {'captcha-fallback-url', Imageurl},
		  mk_ocr_field(Lang, CID, Type)],
		 [Data], K};
	    _ ->
		{[], [], undefined}
	end,
    {PowFields, PowState} =
	case Pow of
	    N when is_integer(N), N >= 1 ->
		Label = pow_label(N),
		{[mk_pow_field(Lang, Label)], {jid:encode(To), Label}};
	    _ ->
		{[], undefined}
	end,
    case {ImgFields, PowFields} of
	{[], []} ->
	    case ImageRes of
		{error, Reason} -> {error, Reason};
		_ -> {error, enodata}
	    end;
	_ ->
	    {ok, ImgFields ++ PowFields, ImgEls, Key, PowState}
    end.

-spec build_captcha_html(binary(), binary()) -> captcha_not_found |
                                                {xmlel(),
                                                 {xmlel(), cdata(),
                                                  xmlel(), xmlel()}}.

build_captcha_html(Id, Lang) ->
    case lookup_captcha(Id) of
      {ok, _} ->
	  ImgEl = #xmlel{name = <<"img">>,
			 attrs =
			     [{<<"src">>, get_url(<<Id/binary, "/image">>)}],
			 children = []},
	  Text = {xmlcdata, captcha_text(Lang)},
	  IdEl = #xmlel{name = <<"input">>,
			attrs =
			    [{<<"type">>, <<"hidden">>}, {<<"name">>, <<"id">>},
			     {<<"value">>, Id}],
			children = []},
	  KeyEl = #xmlel{name = <<"input">>,
			 attrs =
			     [{<<"type">>, <<"text">>}, {<<"name">>, <<"key">>},
			      {<<"size">>, <<"10">>}],
			 children = []},
	  FormEl = #xmlel{name = <<"form">>,
			  attrs =
			      [{<<"action">>, get_url(Id)},
			       {<<"name">>, <<"captcha">>},
			       {<<"method">>, <<"POST">>}],
			  children =
			      [ImgEl,
			       #xmlel{name = <<"br">>, attrs = [],
				      children = []},
			       Text,
			       #xmlel{name = <<"br">>, attrs = [],
				      children = []},
			       IdEl, KeyEl,
			       #xmlel{name = <<"br">>, attrs = [],
				      children = []},
			       #xmlel{name = <<"input">>,
				      attrs =
					  [{<<"type">>, <<"submit">>},
					   {<<"name">>, <<"enter">>},
					   {<<"value">>, ?T("OK")}],
				      children = []}]},
	  {FormEl, {ImgEl, Text, IdEl, KeyEl}};
      _ -> captcha_not_found
    end.

%% The proof of work of a challenge solved in a web browser: the elements
%% of a form (to be sent by html_output/3), whose script finds the counter
%% the in-band answer would carry, hex(sha256(Prefix ++ Counter)) ending
%% with the label, and fills the form's field "counter" with it; the form
%% is sent when the user submits it (and only once the counter is found).
-spec build_pow_html(binary(), binary()) -> captcha_not_found | {ok, [xmlel()]}.
build_pow_html(Id, Lang) ->
    case lookup_captcha(Id) of
	{ok, #captcha{pow = {Prefix, Label}}} ->
	    {ok, pow_els(Id, Prefix, Label, Lang, <<"wait">>, false)};
	_ ->
	    captcha_not_found
    end.

pow_els(Id, Prefix, Label, Lang, Submit, Send) ->
    T = fun(Text) -> translate:translate(Lang, Text) end,
    Input = fun(Attrs) ->
		    #xmlel{name = <<"input">>,
			   attrs = [{<<"type">>, <<"hidden">>} | Attrs]}
	    end,
    P = fun(Attrs, Text) ->
		#xmlel{name = <<"p">>, attrs = Attrs, children = [{xmlcdata, Text}]}
	end,
    %% A challenge's page shows the answer, to be entered in the field the
    %% client shows for it (the client answers then, and its join goes on
    %% as it expects); a challenge that calls something back can be
    %% answered from the page too, for a client that shows no field.
    Show = case Submit of
	       <<"show">> ->
		   Help = case Send of
			      true ->
				  ?T("Enter the answer in the field your client shows for "
				     "this challenge, or, if it shows none, send it from here.");
			      false ->
				  ?T("Enter the answer in the field your client shows for "
				     "this challenge.")
			  end,
		   [P([], T(Help)),
		    #xmlel{name = <<"input">>,
			   attrs = [{<<"type">>, <<"text">>}, {<<"id">>, <<"pow-answer">>},
				    {<<"readonly">>, <<"readonly">>}, {<<"hidden">>, <<"hidden">>},
				    {<<"size">>, <<"40">>}, {<<"value">>, <<>>}]},
		    #xmlel{name = <<"button">>,
			   attrs = [{<<"type">>, <<"button">>}, {<<"id">>, <<"pow-copy">>},
				    {<<"hidden">>, <<"hidden">>}],
			   children = [{xmlcdata, T(?T("Copy"))}]}
		    | [#xmlel{name = <<"input">>,
			      attrs = [{<<"type">>, <<"submit">>}, {<<"id">>, <<"pow-send">>},
				       {<<"disabled">>, <<"disabled">>},
				       {<<"value">>, T(?T("Send"))}]} || Send]];
	       _ ->
		   []
	   end,
    [#xmlel{name = <<"div">>,
	    attrs = [{<<"id">>, <<"pow">>},
		     {<<"data-prefix">>, Prefix},
		     {<<"data-label">>, Label},
		     {<<"data-submit">>, Submit},
		     {<<"data-working">>,
		      T(?T("Your browser is solving a proof of work. Keep this page open."))},
		     {<<"data-wait">>,
		      T(?T("The form is sent once the proof of work is solved."))},
		     {<<"data-solved">>, T(?T("The proof of work is solved."))},
		     {<<"data-copied">>, T(?T("The answer is copied."))},
		     {<<"data-failed">>,
		      T(?T("This browser cannot solve the proof of work."))}],
	    children =
		[P([{<<"id">>, <<"pow-status">>}],
		   T(?T("This page needs JavaScript to solve the proof of work."))),
		 #xmlel{name = <<"progress">>, attrs = [{<<"id">>, <<"pow-progress">>}],
			children = [{xmlcdata, <<>>}]}
		 | Show] ++
		[Input([{<<"name">>, <<"id">>}, {<<"value">>, Id}]),
		 Input([{<<"name">>, <<"counter">>}, {<<"id">>, <<"pow-counter">>},
			{<<"value">>, <<>>}])]},
     #xmlel{name = <<"script">>, children = [{xmlcdata, ?POW_MARK}]}].

pow_page(Id, Prefix, Label, Lang, ImgEls, Send) ->
    Form = #xmlel{name = <<"form">>,
		  attrs = [{<<"action">>, Id}, {<<"name">>, <<"pow">>},
			   {<<"method">>, <<"POST">>}],
		  children = pow_els(Id, Prefix, Label, Lang, <<"show">>, Send)},
    Head = [#xmlel{name = <<"meta">>,
		   attrs = [{<<"name">>, <<"viewport">>},
			    {<<"content">>, <<"width=device-width, initial-scale=1">>}]},
	    #xmlel{name = <<"title">>,
		   children = [{xmlcdata, translate:translate(Lang, ?T("CAPTCHA"))}]}],
    Div = #xmlel{name = <<"div">>, attrs = [{<<"align">>, <<"center">>}],
		 children = ImgEls ++ [Form]},
    html_output(200, [], ejabberd_web:make_xhtml(Head, [Div])).

%% An HTTP answer of an XHTML page; one holding build_pow_html/2's form gets
%% the solver in its script element and is sent as text/html with a
%% Content-Security-Policy that lets nothing else run: no other script, no
%% eval, nothing loaded but the CAPTCHA's own image, forms sent nowhere but
%% to this server.
-spec html_output(integer(), [{binary(), binary()}], xmlel()) ->
			 {integer(), [{binary(), binary()}], xmlel() | binary()}.
html_output(Status, Headers, XHTML) ->
    Html = fxml:element_to_binary(XHTML),
    case binary:split(Html, <<"<script>", ?POW_MARK/binary, "</script>">>) of
	[Before, After] ->
	    Script = pow_script(),
	    Hash = base64:encode(crypto:hash(sha256, Script)),
	    Origin = case web_origin() of
			 undefined -> <<>>;
			 O -> <<" ", O/binary>>
		     end,
	    CSP = <<"default-src 'none'; script-src 'sha256-", Hash/binary, "'; "
		    "style-src 'self' 'unsafe-inline'; img-src 'self'", Origin/binary, "; "
		    "form-action 'self'", Origin/binary, "; base-uri 'none'; "
		    "frame-ancestors 'none'">>,
	    {Status,
	     [{<<"Content-Type">>, <<"text/html; charset=utf-8">>},
	      {<<"Content-Security-Policy">>, CSP},
	      {<<"Cache-Control">>, <<"no-store">>},
	      {<<"Referrer-Policy">>, <<"no-referrer">>},
	      {<<"X-Content-Type-Options">>, <<"nosniff">>}
	      | [H || {N, _} = H <- Headers, N /= <<"Content-Type">>]],
	     <<"<!DOCTYPE html>\n", Before/binary, "<script>", Script/binary, "</script>",
	       After/binary>>};
	[_] ->
	    {Status, Headers, XHTML}
    end.

%% The scheme, host and port of the CAPTCHA's URL, when they are known.
web_origin() ->
    try uri_string:parse(get_url(<<>>)) of
	#{scheme := Scheme, host := Host} = U ->
	    Port = case U of
		       #{port := P} -> <<":", (integer_to_binary(P))/binary>>;
		       _ -> <<>>
		   end,
	    <<Scheme/binary, "://", Host/binary, Port/binary>>;
	_ ->
	    undefined
    catch _:_ ->
	    undefined
    end.

%% The form's instructions naming the challenge's page, for a client that
%% shows the form (its fields, the proof of work's as a text field) but can
%% neither solve it nor shows the message's body or OOB.
-spec pow_instructions(binary(), binary(), list()) -> [binary()].
pow_instructions(_Id, _Lang, []) ->
    [];
pow_instructions(Id, Lang, _PowFields) ->
    case pow_page_url(Id) of
	undefined ->
	    [];
	URL ->
	    [str:translate_and_format(
	       Lang, ?T("If your client cannot solve the proof of work, open ~s "
			"and enter the answer it shows."), [URL])]
    end.

%% The URL of a challenge's web page, when a challenge with the proof of
%% work alone can send the user to one: captcha_url names it, or (auto) a
%% listener serves ejabberd_captcha.
-spec pow_page_url(binary()) -> binary() | undefined.
pow_page_url(Id) ->
    case ejabberd_option:captcha_url() of
	auto ->
	    case get_url() of
		undefined -> undefined;
		_ -> get_url(Id)
	    end;
	undefined ->
	    undefined;
	_ ->
	    get_url(Id)
    end.

-spec process_reply(xmpp_element()) -> ok | {error, bad_match | not_found | malformed}.

process_reply(#xdata{fields = Fields} = X) ->
    case field_has_value(<<"SHA-256">>, Fields) of
	true -> process_pow_reply(X);
	false -> process_ocr_reply(X)
    end;
process_reply(#xcaptcha{xdata = #xdata{} = X}) ->
    process_reply(X);
process_reply(_) ->
    {error, malformed}.

process_ocr_reply(#xdata{} = X) ->
    Required = [<<"challenge">>, <<"ocr">>],
    Fs = lists:filter(
	   fun(#xdata_field{var = Var}) ->
		   lists:member(Var, [<<"FORM_TYPE">>|Required])
	   end, X#xdata.fields),
    try captcha_form:decode(Fs, [?NS_CAPTCHA], Required) of
	Props ->
	    Id = proplists:get_value(challenge, Props),
	    OCR = proplists:get_value(ocr, Props),
	    result_to_reply(check_captcha(Id, OCR))
    catch _:{captcha_form, Why} ->
	    ?WARNING_MSG("Malformed CAPTCHA form: ~ts",
			 [captcha_form:format_error(Why)]),
	    {error, malformed}
    end.

process_pow_reply(#xdata{} = X) ->
    Required = [<<"challenge">>, <<"SHA-256">>],
    Fs = lists:filter(
	   fun(#xdata_field{var = Var}) ->
		   lists:member(Var, [<<"FORM_TYPE">>|Required])
	   end, X#xdata.fields),
    try captcha_form:decode(Fs, [?NS_CAPTCHA], Required) of
	Props ->
	    Id = proplists:get_value(challenge, Props),
	    Solution = proplists:get_value('SHA-256', Props),
	    result_to_reply(check_captcha_pow(Id, Solution))
    catch _:{captcha_form, Why} ->
	    ?WARNING_MSG("Malformed CAPTCHA form: ~ts",
			 [captcha_form:format_error(Why)]),
	    {error, malformed}
    end.

result_to_reply(captcha_valid) -> ok;
result_to_reply(captcha_non_valid) -> {error, bad_match};
result_to_reply(captcha_not_found) -> {error, not_found}.

field_has_value(Var, Fields) ->
    case lists:keyfind(Var, #xdata_field.var, Fields) of
	#xdata_field{values = [_|_]} -> true;
	_ -> false
    end.

-spec process_iq(iq()) -> iq().
process_iq(#iq{type = set, lang = Lang, sub_els = [#xcaptcha{} = El]} = IQ) ->
    case process_reply(El) of
	ok ->
	    xmpp:make_iq_result(IQ);
	{error, malformed} ->
	    Txt = ?T("Incorrect CAPTCHA submit"),
	    xmpp:make_error(IQ, xmpp:err_bad_request(Txt, Lang));
	{error, _} ->
	    Txt = ?T("The CAPTCHA verification has failed"),
	    xmpp:make_error(IQ, xmpp:err_not_allowed(Txt, Lang))
    end;
process_iq(#iq{type = get, lang = Lang} = IQ) ->
    Txt = ?T("Value 'get' of 'type' attribute is not allowed"),
    xmpp:make_error(IQ, xmpp:err_not_allowed(Txt, Lang));
process_iq(#iq{lang = Lang} = IQ) ->
    Txt = ?T("No module is handling this query"),
    xmpp:make_error(IQ, xmpp:err_service_unavailable(Txt, Lang)).

process(_Handlers,
	#request{method = 'GET', lang = Lang,
		 path = [_, Id]}) ->
    case lookup_captcha(Id) of
      {ok, #captcha{key = Key, pow = {Prefix, Label}, pid = Pid, args = Args}} ->
	  ImgEls = case Key /= undefined andalso build_captcha_html(Id, Lang) of
		       {ImgForm, _} -> [ImgForm];
		       _ -> []
		   end,
	  pow_page(Id, Prefix, Label, Lang, ImgEls, is_pid(Pid) orelse is_function(Args));
      _ ->
	  case build_captcha_html(Id, Lang) of
	    {FormEl, _} ->
		Form = #xmlel{name = <<"div">>,
			      attrs = [{<<"align">>, <<"center">>}],
			      children = [FormEl]},
		ejabberd_web:make_xhtml([Form]);
	    captcha_not_found -> ejabberd_web:error(not_found)
	  end
    end;
process(_Handlers,
	#request{method = 'GET', path = [_, Id, <<"image">>],
		 ip = IP}) ->
    {Addr, _Port} = IP,
    case lookup_captcha(Id) of
      {ok, #captcha{key = Key}} when Key /= undefined ->
	  case create_image(Addr, Key) of
	    {ok, Type, Key2, Img} ->
		update_captcha_key(Id, Key, Key2),
		{200,
		 [{<<"Content-Type">>, Type},
		  {<<"Cache-Control">>, <<"no-cache">>},
		  {<<"Last-Modified">>, list_to_binary(httpd_util:rfc1123_date())}],
		 Img};
	    {error, limit} -> ejabberd_web:error(not_allowed);
	    _ -> ejabberd_web:error(not_found)
	  end;
      _ -> ejabberd_web:error(not_found)
    end;
process(_Handlers,
	#request{method = 'POST', q = Q, lang = Lang,
		 path = [_, Id]}) ->
    Result = case lists:keyfind(<<"counter">>, 1, Q) of
		 {_, Counter} ->
		     check_captcha_counter(Id, Counter);
		 false ->
		     ProvidedKey = proplists:get_value(<<"key">>, Q, none),
		     check_captcha(Id, ProvidedKey)
	     end,
    case Result of
      captcha_valid ->
	  Form = #xmlel{name = <<"p">>, attrs = [],
			children =
			    [{xmlcdata,
			      translate:translate(Lang,
						  ?T("The CAPTCHA is valid."))}]},
	  ejabberd_web:make_xhtml([Form]);
      captcha_non_valid -> ejabberd_web:error(not_allowed);
      captcha_not_found -> ejabberd_web:error(not_found)
    end;
process(_Handlers, _Request) ->
    ejabberd_web:error(not_found).

host_up(Host) ->
    gen_iq_handler:add_iq_handler(ejabberd_sm, Host, ?NS_CAPTCHA,
				  ?MODULE, process_iq).

host_down(Host) ->
    gen_iq_handler:remove_iq_handler(ejabberd_sm, Host, ?NS_CAPTCHA).

config_reloaded() ->
    gen_server:call(?MODULE, config_reloaded, timer:minutes(1)).

init([]) ->
    _ = mnesia:delete_table(captcha),
    _ = ets:new(captcha, [named_table, public, {keypos, #captcha.id}]),
    case check_captcha_setup() of
	true ->
	    register_handlers(),
	    ejabberd_hooks:add(config_reloaded, ?MODULE, config_reloaded, 70),
	    {ok, #state{enabled = true}};
	false ->
	    {ok, #state{enabled = false}};
	{error, Reason} ->
	    {stop, Reason}
    end.

handle_call({is_limited, Limiter, RateLimit}, _From,
	    State) ->
    NowPriority = now_priority(),
    CleanPriority = NowPriority + (?LIMIT_PERIOD),
    Limits = clean_treap(State#state.limits, CleanPriority),
    case treap:lookup(Limiter, Limits) of
      {ok, _, Rate} when Rate >= RateLimit ->
	  {reply, true, State#state{limits = Limits}};
      {ok, Priority, Rate} ->
	  NewLimits = treap:insert(Limiter, Priority, Rate + 1,
				   Limits),
	  {reply, false, State#state{limits = NewLimits}};
      _ ->
	  NewLimits = treap:insert(Limiter, NowPriority, 1,
				   Limits),
	  {reply, false, State#state{limits = NewLimits}}
    end;
handle_call(config_reloaded, _From, #state{enabled = Enabled} = State) ->
    State1 = case is_feature_available() of
		 true when not Enabled ->
		     case check_captcha_setup() of
			 true ->
			     register_handlers(),
			     State#state{enabled = true};
			 _ ->
			     State
		     end;
		 false when Enabled ->
		     unregister_handlers(),
		     State#state{enabled = false};
		 _ ->
		     State
	     end,
    {reply, ok, State1};
handle_call(Request, From, State) ->
    ?WARNING_MSG("Unexpected call from ~p: ~p", [From, Request]),
    {noreply, State}.

handle_cast(Msg, State) ->
    ?WARNING_MSG("Unexpected cast: ~p", [Msg]),
    {noreply, State}.

handle_info({remove_id, Id}, State) ->
    ?DEBUG("CAPTCHA ~p timed out", [Id]),
    case ets:lookup(captcha, Id) of
	[#captcha{args = Args, pid = Pid}] ->
	    callback(captcha_failed, Pid, Args),
	    ets:delete(captcha, Id);
	_ -> ok
    end,
    {noreply, State};
handle_info(Info, State) ->
    ?WARNING_MSG("Unexpected info: ~p", [Info]),
    {noreply, State}.

terminate(_Reason, #state{enabled = Enabled}) ->
    if Enabled -> unregister_handlers();
       true -> ok
    end,
    ejabberd_hooks:delete(config_reloaded, ?MODULE, config_reloaded, 70).

register_handlers() ->
    ejabberd_hooks:add(host_up, ?MODULE, host_up, 50),
    ejabberd_hooks:add(host_down, ?MODULE, host_down, 50),
    lists:foreach(fun host_up/1, ejabberd_option:hosts()).

unregister_handlers() ->
    ejabberd_hooks:delete(host_up, ?MODULE, host_up, 50),
    ejabberd_hooks:delete(host_down, ?MODULE, host_down, 50),
    lists:foreach(fun host_down/1, ejabberd_option:hosts()).

code_change(_OldVsn, State, _Extra) -> {ok, State}.

-spec create_image() -> {ok, binary(), binary(), binary()} |
			{error, image_error()}.
create_image() ->
    create_image(undefined).

-spec create_image(term()) -> {ok, binary(), binary(), binary()} |
			      {error, image_error()}.
create_image(Limiter) ->
    Key = str:substr(p1_rand:get_string(), 1, 6),
    create_image(Limiter, Key).

-spec create_image(term(), binary()) -> {ok, binary(), binary(), binary()} |
					{error, image_error()}.
create_image(Limiter, Key) ->
    case is_limited(Limiter) of
	true -> {error, limit};
	false -> do_create_image(Key)
    end.

-spec do_create_image(binary()) -> {ok, binary(), binary(), binary()} |
				   {error, image_error()}.
do_create_image(Key) ->
    FileName = get_prog_name(),
    case length(binary:split(FileName, <<"/">>)) == 1 of
        true ->
            do_create_image(Key, misc:binary_to_atom(FileName));
        false ->
            do_create_image(Key, FileName)
    end.

do_create_image(Key, Module) when is_atom(Module) ->
    Function = create_image,
    erlang:apply(Module, Function, [Key]);

do_create_image(Key, FileName) when is_binary(FileName) ->
    Cmd = lists:flatten(io_lib:format("~ts ~ts", [FileName, Key])),
    case cmd(Cmd) of
      {ok,
       <<137, $P, $N, $G, $\r, $\n, 26, $\n, _/binary>> =
	   Img} ->
	  {ok, <<"image/png">>, Key, Img};
      {ok, <<255, 216, _/binary>> = Img} ->
	  {ok, <<"image/jpeg">>, Key, Img};
      {ok, <<$G, $I, $F, $8, X, $a, _/binary>> = Img}
	  when X == $7; X == $9 ->
	  {ok, <<"image/gif">>, Key, Img};
      {error, enodata = Reason} ->
	  ?ERROR_MSG("Failed to process output from \"~ts\". "
		     "Maybe ImageMagick's Convert program "
		     "is not installed.",
		     [Cmd]),
	  {error, Reason};
      {error, Reason} ->
	  ?ERROR_MSG("Failed to process an output from \"~ts\": ~p",
		     [Cmd, Reason]),
	  {error, Reason};
      _ ->
	  Reason = malformed_image,
	  ?ERROR_MSG("Failed to process an output from \"~ts\": ~p",
		     [Cmd, Reason]),
	  {error, Reason}
    end.

captcha_cmd_configured() ->
    ejabberd_option:captcha_cmd() /= undefined.

pow_configured() ->
    case ejabberd_option:captcha_pow() of
	N when is_integer(N), N >= 1 -> true;
	_ -> false
    end.

get_prog_name() ->
    case ejabberd_option:captcha_cmd() of
        undefined ->
            ?WARNING_MSG("The option captcha_cmd is not configured, "
                   "but some module wants to use the CAPTCHA "
                   "feature.",
                   []),
            false;
        FileName ->
            maybe_warning_norequesthandler(),
            FileName
    end.

maybe_warning_norequesthandler() ->
    AutoURL = get_url(),
    ManualURL = ejabberd_option:captcha_url(),
    case (AutoURL == undefined) and not is_binary(ManualURL) of
        true ->
            ?CRITICAL_MSG("The option captcha_cmd is configured "
                   "and captcha_url is set to auto, "
                   "but I couldn't find a request_handler in listen option "
                   "configured with ejabberd_captcha and integer port. "
                   "Please setup the URL with option captcha_url, see "
                   "https://docs.ejabberd.im/admin/configuration/basic/#captcha",
                   []);
        _ ->
            ok
    end.

-spec get_url(binary()) -> binary().
get_url(Str) ->
    case ejabberd_option:captcha_url() of
	auto ->
            URL = get_url(),
            <<(str:strip(URL, right, $/))/binary, $/, Str/binary>>;
	undefined ->
	    URL = parse_captcha_host(),
	    <<URL/binary, "/captcha/", Str/binary>>;
	URL ->
	    <<URL/binary, $/, Str/binary>>
    end.

get_url() ->
    case ejabberd_http:get_auto_urls(any, ?MODULE) of
        [] ->
            undefined;
        [{_ThisTls, Url} | _] ->
            Host = ejabberd_config:get_myname(),
            misc:expand_keyword(<<"@HOST@">>, Url, Host)
    end.

-spec parse_captcha_host() -> binary().
parse_captcha_host() ->
    CaptchaHost = ejabberd_option:captcha_host(),
    case str:tokens(CaptchaHost, <<":">>) of
	[Host] ->
	    <<"http://", Host/binary>>;
	[<<"http", _/binary>> = TransferProt, Host] ->
	    <<TransferProt/binary, ":", Host/binary>>;
	[Host, PortString] ->
	    TransferProt = atom_to_binary(get_transfer_protocol(PortString), latin1),
	    <<TransferProt/binary, "://", Host/binary, ":", PortString/binary>>;
	[TransferProt, Host, PortString] ->
	    <<TransferProt/binary, ":", Host/binary, ":", PortString/binary>>;
      _ ->
	    <<"http://", (ejabberd_config:get_myname())/binary>>
    end.

get_transfer_protocol(PortString) ->
    PortNumber = binary_to_integer(PortString),
    PortListeners = get_port_listeners(PortNumber),
    get_captcha_transfer_protocol(PortListeners).

get_port_listeners(PortNumber) ->
    AllListeners = ejabberd_option:listen(),
    lists:filter(
      fun({{Port, _IP, _Transport}, _Module, _Opts}) ->
	      Port == PortNumber
      end, AllListeners).

get_captcha_transfer_protocol([]) ->
    throw(<<"The port number mentioned in captcha_host "
	    "is not a ejabberd_http listener with "
	    "'captcha' option. Change the port number "
	    "or specify http:// in that option.">>);
get_captcha_transfer_protocol([{_, ejabberd_http, Opts} | Listeners]) ->
    Handlers = maps:get(request_handlers, Opts, []),
    case lists:any(
	   fun({_, ?MODULE}) -> true;
	      ({_, _}) -> false
	   end, Handlers) of
	true ->
	    case maps:get(tls, Opts) of
		true -> https;
		false -> http
	    end;
	false ->
	    get_captcha_transfer_protocol(Listeners)
    end;
get_captcha_transfer_protocol([_ | Listeners]) ->
    get_captcha_transfer_protocol(Listeners).

is_limited(undefined) -> false;
is_limited(Limiter) ->
    case ejabberd_option:captcha_limit() of
      infinity -> false;
      Int ->
	  case catch gen_server:call(?MODULE,
				     {is_limited, Limiter, Int}, 5000)
	      of
	    true -> true;
	    false -> false;
	    Err -> ?ERROR_MSG("Call failed: ~p", [Err]), false
	  end
    end.

-define(CMD_TIMEOUT, 5000).

-define(MAX_FILE_SIZE, 64 * 1024).

-spec cmd(string()) -> {ok, binary()} | {error, image_error()}.
cmd(Cmd) ->
    Port = open_port({spawn, Cmd}, [stream, eof, binary]),
    TRef = erlang:start_timer(?CMD_TIMEOUT, self(),
			      timeout),
    recv_data(Port, TRef, <<>>).

-spec recv_data(port(), reference(), binary()) -> {ok, binary()} | {error, image_error()}.
recv_data(Port, TRef, Buf) ->
    receive
      {Port, {data, Bytes}} ->
	  NewBuf = <<Buf/binary, Bytes/binary>>,
	  if byte_size(NewBuf) > (?MAX_FILE_SIZE) ->
		 return(Port, TRef, {error, efbig});
	     true -> recv_data(Port, TRef, NewBuf)
	  end;
      {Port, {data, _}} -> return(Port, TRef, {error, efbig});
      {Port, eof} when Buf /= <<>> ->
	  return(Port, TRef, {ok, Buf});
      {Port, eof} -> return(Port, TRef, {error, enodata});
      {timeout, TRef, _} ->
	  return(Port, TRef, {error, timeout})
    end.

-spec return(port(), reference(), {ok, binary()} | {error, image_error()}) ->
		    {ok, binary()} | {error, image_error()}.
return(Port, TRef, Result) ->
    misc:cancel_timer(TRef),
    catch port_close(Port),
    Result.

is_feature_available() ->
    case pow_configured() andalso not captcha_cmd_configured() of
      true -> true;
      false ->
	    case get_prog_name() of
	      PathOrModule when is_binary(PathOrModule) -> true;
	      false -> false
	    end
    end.

check_captcha_setup() ->
    case is_feature_available() andalso captcha_cmd_configured() of
	true ->
	    case create_image() of
		{ok, _, _, _} ->
		    true;
		Err ->
		    ?CRITICAL_MSG("Captcha is enabled in the option captcha_cmd, "
				  "but it can't generate images.",
				  []),
		    Err
	    end;
	false ->
	    pow_configured()
    end.

-spec lookup_captcha(binary()) -> {ok, #captcha{}} | {error, enoent}.
lookup_captcha(Id) ->
    case ets:lookup(captcha, Id) of
	[C] -> {ok, C};
	[] -> {error, enoent}
    end.

-spec check_captcha(binary(), binary()) -> captcha_not_found |
                                           captcha_valid |
                                           captcha_non_valid.

check_captcha(Id, ProvidedKey) ->
    case lookup_captcha(Id) of
	{ok, #captcha{pid = Pid, args = Args, key = ValidKey, tref = Tref}} ->
	    ets:delete(captcha, Id),
	    misc:cancel_timer(Tref),
	    if ValidKey == ProvidedKey ->
		    callback(captcha_succeed, Pid, Args),
		    captcha_valid;
	       true ->
		    callback(captcha_failed, Pid, Args),
		    captcha_non_valid
	    end;
	{error, _} ->
	    captcha_not_found
    end.

%% The counter a web page found (build_pow_html/2): the answer is the
%% challenge's prefix and the counter, as in band (process_pow_reply/1).
-spec check_captcha_counter(binary(), binary()) -> captcha_not_found |
						 captcha_valid |
						 captcha_non_valid.
check_captcha_counter(Id, Counter) when is_binary(Id), is_binary(Counter) ->
    case lookup_captcha(Id) of
	{ok, #captcha{pow = {Prefix, _}}} ->
	    check_captcha_pow(Id, <<Prefix/binary, Counter/binary>>);
	_ ->
	    captcha_not_found
    end;
check_captcha_counter(_, _) ->
    captcha_not_found.

check_captcha_pow(Id, Solution) when is_binary(Id), is_binary(Solution) ->
    case lookup_captcha(Id) of
	{ok, #captcha{pow = {Prefix, Label}, pid = Pid, args = Args, tref = Tref}} ->
	    ets:delete(captcha, Id),
	    misc:cancel_timer(Tref),
	    case verify_pow(Solution, Prefix, Label) of
		true ->
		    callback(captcha_succeed, Pid, Args),
		    captcha_valid;
		false ->
		    callback(captcha_failed, Pid, Args),
		    captcha_non_valid
	    end;
	_ ->
	    captcha_not_found
    end;
check_captcha_pow(_, _) ->
    captcha_not_found.

-spec verify_pow(binary(), binary(), binary()) -> boolean().
verify_pow(Solution, Prefix, Label) ->
    byte_size(Solution) =< 256
	andalso has_prefix(Solution, Prefix)
	andalso ends_with(str:to_hexlist(crypto:hash(sha256, Solution)), Label).

has_prefix(Bin, Prefix) ->
    PS = byte_size(Prefix),
    byte_size(Bin) >= PS andalso binary:part(Bin, 0, PS) == Prefix.

ends_with(Bin, Suffix) ->
    SS = byte_size(Suffix),
    BS = byte_size(Bin),
    BS >= SS andalso binary:part(Bin, BS - SS, SS) == Suffix.

-spec pow_label(pos_integer()) -> binary().
pow_label(N) ->
    <<B0, Rest/binary>> = crypto:strong_rand_bytes((N + 1) div 2),
    Hex = str:to_hexlist(<<(B0 bor 16#80), Rest/binary>>),
    binary:part(Hex, 0, N).

-spec clean_treap(treap:treap(), priority()) -> treap:treap().
clean_treap(Treap, CleanPriority) ->
    case treap:is_empty(Treap) of
      true -> Treap;
      false ->
	  {_Key, Priority, _Value} = treap:get_root(Treap),
	  if Priority > CleanPriority ->
		 clean_treap(treap:delete_root(Treap), CleanPriority);
	     true -> Treap
	  end
    end.

-spec callback(captcha_succeed | captcha_failed,
	       pid() | undefined,
	       callback() | term()) -> any().
callback(Result, _Pid, F) when is_function(F) ->
    F(Result);
callback(Result, Pid, Args) when is_pid(Pid) ->
    Pid ! {Result, Args};
callback(_, _, _) ->
    ok.

-spec now_priority() -> priority().
now_priority() ->
    -erlang:system_time(microsecond).

%% The solver build_pow_html/2's pages run (html_output/3): SHA-256 in
%% plain JavaScript, a midstate for the prefix's whole blocks, in slices that
%% leave the page responsive; the counter it finds is checked once more with
%% WebCrypto where the page has it (a secure context) before it is sent.
pow_script() ->
    <<
      "(function () {\n"
      "  'use strict';\n"
      "  var K = [0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,\n"
      "           0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,\n"
      "           0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,\n"
      "           0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,\n"
      "           0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,\n"
      "           0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,\n"
      "           0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,\n"
      "           0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2];\n"
      "  var W = new Int32Array(64);\n"
      "  var IV = [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19];\n"
      "\n"
      "  // One SHA-256 compression of the 64 bytes of buf at off into h.\n"
      "  function block(h, buf, off) {\n"
      "    var i, t1, t2, x, y;\n"
      "    for (i = 0; i !== 16; i++) {\n"
      "      x = off + i * 4;\n"
      "      W[i] = (buf[x] << 24) | (buf[x + 1] << 16) | (buf[x + 2] << 8) | buf[x + 3];\n"
      "    }\n"
      "    for (i = 16; i !== 64; i++) {\n"
      "      x = W[i - 15]; y = W[i - 2];\n"
      "      W[i] = ((((x >>> 7) | (x << 25)) ^ ((x >>> 18) | (x << 14)) ^ (x >>> 3)) + W[i - 16] +\n"
      "              (((y >>> 17) | (y << 15)) ^ ((y >>> 19) | (y << 13)) ^ (y >>> 10)) + W[i - 7]) | 0;\n"
      "    }\n"
      "    var a = h[0], b = h[1], c = h[2], d = h[3], e = h[4], f = h[5], g = h[6], k = h[7];\n"
      "    for (i = 0; i !== 64; i++) {\n"
      "      t1 = (k + (((e >>> 6) | (e << 26)) ^ ((e >>> 11) | (e << 21)) ^ ((e >>> 25) | (e << 7))) +\n"
      "            (g ^ (e & (f ^ g))) + K[i] + W[i]) | 0;\n"
      "      t2 = ((((a >>> 2) | (a << 30)) ^ ((a >>> 13) | (a << 19)) ^ ((a >>> 22) | (a << 10))) +\n"
      "            ((a & b) | (c & (a | b)))) | 0;\n"
      "      k = g; g = f; f = e; e = (d + t1) | 0; d = c; c = b; b = a; a = (t1 + t2) | 0;\n"
      "    }\n"
      "    h[0] = (h[0] + a) | 0; h[1] = (h[1] + b) | 0; h[2] = (h[2] + c) | 0; h[3] = (h[3] + d) | 0;\n"
      "    h[4] = (h[4] + e) | 0; h[5] = (h[5] + f) | 0; h[6] = (h[6] + g) | 0; h[7] = (h[7] + k) | 0;\n"
      "  }\n"
      "\n"
      "  function hex(bytes) {\n"
      "    var s = '', i;\n"
      "    for (i = 0; i !== bytes.length; i++) s += (bytes[i] + 256).toString(16).slice(1);\n"
      "    return s;\n"
      "  }\n"
      "\n"
      "  function start() {\n"
      "    var out = document.getElementById('pow-counter');\n"
      "    var box = document.getElementById('pow');\n"
      "    if (!out || !box) return;\n"
      "    var form = out.form;\n"
      "    var status = document.getElementById('pow-status');\n"
      "    var bar = document.getElementById('pow-progress');\n"
      "    var text = box.getAttribute('data-prefix');\n"
      "    var label = box.getAttribute('data-label').toLowerCase();\n"
      "    // data-submit: 'wait', the form is sent once solved (mod_register_web's);\n"
      "    // 'show', the answer is shown to be copied into the client's own field\n"
      "    // and the form waits for its button (a challenge's page).\n"
      "    var show = box.getAttribute('data-submit') === 'show';\n"
      "    var answer = document.getElementById('pow-answer');\n"
      "    var copy = document.getElementById('pow-copy');\n"
      "    var send = document.getElementById('pow-send');\n"
      "    var say = function (what) { status.textContent = box.getAttribute(what); };\n"
      "    if (!/^[0-9a-f]{1,64}$/.test(label) || typeof TextEncoder === 'undefined') { say('data-failed'); return; }\n"
      "    var prefix = new TextEncoder().encode(text);\n"
      "    // The 64-byte blocks of the prefix alone are hashed once (the midstate);\n"
      "    // each try hashes the rest of the prefix, the counter's digits and the padding.\n"
      "    var full = prefix.length - prefix.length % 64;\n"
      "    var mid = new Int32Array(IV);\n"
      "    for (var o = 0; o !== full; o += 64) block(mid, prefix, o);\n"
      "    var tail = prefix.subarray(full);\n"
      "    var buf = new Uint8Array(128);\n"
      "    var h = new Int32Array(8);\n"
      "    // The label as the trailing nibbles of h[7], h[6], ...\n"
      "    var words = [];\n"
      "    for (var n = label.length, w = 7; n > 0; n -= 8, w--) {\n"
      "      var take = Math.min(8, n);\n"
      "      words.push([w, take === 8 ? -1 : (1 << (take * 4)) - 1,\n"
      "                  parseInt(label.slice(n - take, n), 16) | 0]);\n"
      "    }\n"
      "    var expected = Math.pow(16, label.length);\n"
      "    if (bar) bar.max = expected;\n"
      "    var counter = 0, solved = null, wanted = false, slice = 4096;\n"
      "\n"
      "    function tries(c) {\n"
      "      var digits = String(c), len = tail.length, i, total;\n"
      "      buf.fill(0);\n"
      "      buf.set(tail);\n"
      "      for (i = 0; i !== digits.length; i++) buf[len++] = digits.charCodeAt(i);\n"
      "      buf[len] = 0x80;\n"
      "      total = len + 9 > 64 ? 128 : 64;\n"
      "      var bits = (full + len) * 8;\n"
      "      buf[total - 4] = bits >>> 24; buf[total - 3] = bits >>> 16;\n"
      "      buf[total - 2] = bits >>> 8; buf[total - 1] = bits;\n"
      "      h.set(mid);\n"
      "      for (i = 0; i !== total; i += 64) block(h, buf, i);\n"
      "      for (i = 0; i !== words.length; i++) {\n"
      "        var t = words[i];\n"
      "        if ((h[t[0]] & t[1]) !== t[2]) return false;\n"
      "      }\n"
      "      return true;\n"
      "    }\n"
      "\n"
      "    function done(c) {\n"
      "      solved = String(c);\n"
      "      out.value = solved;\n"
      "      if (bar) bar.value = bar.max;\n"
      "      say('data-solved');\n"
      "      if (show) {\n"
      "        answer.value = text + solved;\n"
      "        answer.hidden = false;\n"
      "        copy.hidden = false;\n"
      "        if (send) send.disabled = false;\n"
      "        answer.focus();\n"
      "        answer.select();\n"
      "      } else if (wanted) {\n"
      "        form.submit();\n"
      "      }\n"
      "    }\n"
      "\n"
      "    // The solution is checked once more by the browser's own SHA-256 where it\n"
      "    // has one (WebCrypto, in a secure context) before it is sent.\n"
      "    function found(c) {\n"
      "      var subtle = window.crypto && window.crypto.subtle;\n"
      "      if (!subtle) { done(c); return; }\n"
      "      var all = new TextEncoder().encode(text + String(c));\n"
      "      subtle.digest('SHA-256', all).then(function (d) {\n"
      "        var x = hex(new Uint8Array(d));\n"
      "        if (x.slice(x.length - label.length) === label) done(c); else say('data-failed');\n"
      "      }, function () { done(c); });\n"
      "    }\n"
      "\n"
      "    // Slices of about 50 ms, yielding through a message port (a timer is\n"
      "    // slowed down in a tab in the background).\n"
      "    var chan = new MessageChannel();\n"
      "    chan.port1.onmessage = function () {\n"
      "      var t0 = Date.now(), end = counter + slice;\n"
      "      for (; counter !== end; counter++) {\n"
      "        if (tries(counter)) { found(counter); return; }\n"
      "      }\n"
      "      var dt = Date.now() - t0;\n"
      "      if (dt < 25) slice *= 2; else if (dt > 100 && slice > 1024) slice /= 2;\n"
      "      if (bar) bar.value = Math.min(counter, expected * 0.99);\n"
      "      chan.port2.postMessage(0);\n"
      "    };\n"
      "    if (copy) copy.addEventListener('click', function () {\n"
      "      answer.select();\n"
      "      var ok = function () { say('data-copied'); };\n"
      "      if (navigator.clipboard && window.isSecureContext) {\n"
      "        navigator.clipboard.writeText(answer.value).then(ok, function () {\n"
      "          if (document.execCommand('copy')) ok();\n"
      "        });\n"
      "      } else if (document.execCommand('copy')) {\n"
      "        ok();\n"
      "      }\n"
      "    });\n"
      "    form.addEventListener('submit', function (ev) {\n"
      "      if (solved === null) { ev.preventDefault(); wanted = true; say('data-wait'); }\n"
      "    });\n"
      "    say('data-working');\n"
      "    chan.port2.postMessage(0);\n"
      "  }\n"
      "\n"
      "  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start);\n"
      "  else start();\n"
      "})();\n"
    >>.

-ifdef(TEST).
insert_pow_challenge(Id, Prefix, Label) ->
    _ = (catch ets:new(captcha, [named_table, public, {keypos, #captcha.id}])),
    Tref = erlang:send_after(?CAPTCHA_LIFETIME, self(), {remove_id, Id}),
    ets:insert(captcha, #captcha{id = Id, tref = Tref, pow = {Prefix, Label}}),
    ok.
-endif.
