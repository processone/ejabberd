%%%-------------------------------------------------------------------
%%% Author  : Jerome Sautret <jsautret@process-one.net>
%%% Created : 29 Oct 2026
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
-module(mod_fail2ban_tests).

-include_lib("eunit/include/eunit.hrl").

-define(HOST, <<"fail2ban.test">>).
-define(ADDR, {203, 0, 113, 5}).
-define(LIFETIME, 3600000).   %% timer:hours(1), the shipped default

%%%===================================================================
%%% Fixtures
%%%===================================================================
%% mod_fail2ban:c2s_auth_result/3 reads its options through
%% mod_fail2ban_opt, which looks them up in the ejabberd_modules table that
%% gen_mod normally fills when the module starts. We seed that table
%% directly so the real option path runs. That lookup is a lock-free ETS
%% read, which matters for the concurrency test below: it must not add a
%% serialization point that would hide the race under test
seed_opts(MaxFailures) ->
    %% The table gen_mod owns, create it only if no running gen_mod already
    %% has, so the fixture is safe either way
    ensure_table(ejabberd_modules, [{keypos, 2}, {read_concurrency, true}]),
    Opts = #{access => none,
             c2s_auth_ban_lifetime => ?LIFETIME,
             c2s_max_auth_failures => MaxFailures},
    ets:insert(ejabberd_modules,
               {ejabberd_module, {mod_fail2ban, ?HOST}, Opts, [], 0}),
    %% The table mod_fail2ban:start/2 creates, with the same options.
    ensure_table(failed_auth, [set]),
    ets:delete(failed_auth, ?ADDR),
    ok.

ensure_table(Name, Opts) ->
    case ets:info(Name, name) of
        undefined -> ets:new(Name, [named_table, public | Opts]);
        _ -> Name
    end.

%% Only remove the rows this fixture added, leave the tables alone in case a
%% running gen_mod owns them
clear_tables(_) ->
    try ets:delete(failed_auth, ?ADDR) catch _:_ -> ok end,
    try ets:delete(ejabberd_modules, {mod_fail2ban, ?HOST}) catch _:_ -> ok end,
    ok.

state() ->
    %% The keys c2s_auth_result/3 and log_and_disconnect/3 read on this path.
    #{ip => {?ADDR, 51234}, lserver => ?HOST, lang => <<"en">>}.

fail_once() ->
    mod_fail2ban:c2s_auth_result(state(), {false, <<"not-authorized">>},
                                 <<"victim">>).

counter() ->
    case ets:lookup(failed_auth, ?ADDR) of
        [{_, N, _, _}] -> N;
        [] -> 0
    end.

%%%===================================================================
%%% Tests
%%%===================================================================

%% Regression test for race condition: concurrent failed
%% authentications from one address must each be counted
concurrent_count_test_() ->
    {timeout, 120,
     {foreach, fun() -> seed_opts(1000000) end, fun clear_tables/1,
      [{"a burst of concurrent failures loses no increment",
        fun() ->
            Burst = erlang:system_info(schedulers_online) * 250,
            lists:foreach(
              fun(_) ->
                  ets:delete_all_objects(failed_auth),
                  ok = run_burst(Burst),
                  ?assertEqual(Burst, counter())
              end, lists:seq(1, 10))
        end}]}}.

%% Sequential failures are counted one by one and the ban fires exactly on
%% the configured attempt, not before or after. The ban branch runs here, so
%% ejabberd_c2s:send/2 (which would touch a socket) is stubbed, misc and
%% xmpp are used for real. There is no concurrency, so the stub adds no
%% serialization that could matter
sequential_ban_test_() ->
    {setup,
     fun() ->
         seed_opts(20),
         meck:new(ejabberd_c2s, [non_strict]),
         meck:expect(ejabberd_c2s, send, fun(St, _Err) -> St end)
     end,
     fun(_) -> meck:unload(ejabberd_c2s), clear_tables(ok) end,
     fun(_) ->
         Results = [fail_once() || _ <- lists:seq(1, 20)],
         {Below, [AtThreshold]} = lists:split(19, Results),
         [?_assertEqual(20, counter()),
          %% the first 19 let the connection proceed
          ?_assert(lists:all(fun(R) -> not is_stop(R) end, Below)),
          %% the 20th reaches the threshold and disconnects
          ?_assert(is_stop(AtThreshold))]
     end}.

%% A successful authentication clears the address's failure record
success_resets_test_() ->
    {setup,
     fun() -> seed_opts(20) end,
     fun clear_tables/1,
     fun(_) ->
         [fail_once() || _ <- lists:seq(1, 5)],
         Before = counter(),
         mod_fail2ban:c2s_auth_result(state(), true, <<"victim">>),
         [?_assertEqual(5, Before),
          ?_assertEqual(0, counter()),
          ?_assertEqual([], ets:lookup(failed_auth, ?ADDR))]
     end}.

is_stop({stop, _}) -> true;
is_stop(_) -> false.

%%%===================================================================
%%% Concurrency barrier: every worker is brought to the call site, then
%%% all are released at once, as overlapping connection processes would be
%%%===================================================================
run_burst(N) ->
    Go = atomics:new(1, []),
    Ready = counters:new(1, []),
    Parent = self(),
    Pids = [spawn(fun() ->
                      counters:add(Ready, 1, 1),
                      spin_until(Go),
                      try fail_once() catch _:_ -> ok end,
                      Parent ! {self(), done}
                  end) || _ <- lists:seq(1, N)],
    wait_ready(Ready, N),
    atomics:put(Go, 1, 1),   %% release every worker together
    [receive {Pid, done} -> ok after 60000 -> error(worker_timeout) end
     || Pid <- Pids],
    ok.

spin_until(Go) ->
    case atomics:get(Go, 1) of
        1 -> ok;
        _ -> spin_until(Go)
    end.

wait_ready(Ready, N) ->
    case counters:get(Ready, 1) of
        N -> ok;
        _ -> erlang:yield(), wait_ready(Ready, N)
    end.
