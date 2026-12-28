%%%-------------------------------------------------------------------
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
-module(listener_reload_tests).
-behaviour(supervisor).

-export([init/1]).

-include_lib("eunit/include/eunit.hrl").

%% At a reload the port of a new or changed listener is still in use for a
%% moment, as it is when the socket of the old one isn't closed yet
port_in_use_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(State) -> {timeout, 30, ?_test(port_in_use(State))} end}.

setup() ->
    {ok, Socket} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, Port} = inet:port(Socket),
    EndPoint = {Port, {127, 0, 0, 1}, tcp},
    Opts = #{ip => {127, 0, 0, 1}, backlog => 5, send_timeout => 15000,
	     accept_interval => 0, use_proxy_protocol => false,
	     supervisor => false, tls => false},
    ets:new(ejabberd_options, [named_table, public]),
    ets:insert(ejabberd_options, {{listen, global}, [{EndPoint, ejabberd_http, Opts}]}),
    ets:new(ejabberd_listener, [named_table, public]),
    {ok, Sup} = supervisor:start_link({local, ejabberd_listener}, ?MODULE, []),
    {Sup, Socket, EndPoint}.

cleanup({Sup, _, _}) ->
    unlink(Sup),
    Ref = monitor(process, Sup),
    exit(Sup, shutdown),
    receive {'DOWN', Ref, process, Sup, _} -> ok end,
    ets:delete(ejabberd_listener),
    ets:delete(ejabberd_options).

%% the supervisor of the listeners, without any
init(_) ->
    {ok, {{one_for_one, 10, 1}, []}}.

port_in_use({_, Socket, EndPoint}) ->
    {Pid, Ref} = spawn_monitor(fun ejabberd_listener:config_reloaded/0),
    timer:sleep(300),
    ?assertEqual([], ets:lookup(ejabberd_listener, EndPoint)),
    ok = gen_tcp:close(Socket),
    receive {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason) end,
    ?assertMatch([{EndPoint, ejabberd_http, _}], ets:lookup(ejabberd_listener, EndPoint)).
