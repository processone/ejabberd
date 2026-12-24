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
-module(ejabberd_listener_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH, <<"/run/ejabberd/ctl.sock">>).

%% In Base64 the name has a "/" with the first cookie, not with the second
provisional_udsocket_filename_test_() ->
    [?_test(check_filename(Cookie)) || Cookie <- [cookie7, cookie1]].

check_filename(Cookie) ->
    Filename = ejabberd_listener:provisional_udsocket_filename(Cookie, ?PATH),
    ?assertEqual(Filename, filename:basename(Filename)),
    Provisional = filename:join(filename:dirname(?PATH), Filename),
    ?assertEqual(?PATH, ejabberd_listener:get_definitive_udsocket_path(Provisional)).
