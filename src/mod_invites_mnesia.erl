%%%----------------------------------------------------------------------
%%% File    : mod_invites_mnesia.erl
%%% Author  : Stefan Strigler <stefan@strigler.de>
%%% Created : Mon Sep 15 2025 by Stefan Strigler <stefan@strigler.de>
%%%
%%%
%%% ejabberd, Copyright (C) 2026 ProcessOne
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
-module(mod_invites_mnesia).

-author('stefan@strigler.de').

-behaviour(mod_invites).

-export([cleanup_expired/1, create_invite_t/1, delete_invite_by_token/2, expire_invite_by_token/2,
         expire_tokens/2, get_invite/2, get_invites_t/2, get_invite_by_invitee_t/2, init/2,
         is_reserved/3, is_token_valid/3, list_invites/1, remove_user/2, set_invitee/5, transaction/2]).

-include("mod_invites.hrl").

%% @format-begin

%%--------------------------------------------------------------------
%%| mod_invite callbacks

cleanup_expired(_Host) ->
    lists:foldl(fun(Token, Count) ->
                   [Invite] = mnesia:dirty_read(invite_token, Token),
                   case mod_invites:is_expired(Invite) of
                       true ->
                           ok = mnesia:dirty_delete(invite_token, Token),
                           Count + 1;
                       false ->
                           Count
                   end
                end,
                0,
                mnesia:dirty_all_keys(invite_token)).

create_invite_t(Invite) ->
    ok = mnesia:write(Invite),
    Invite.

delete_invite_by_token(_Host, Token) ->
    case mnesia:dirty_read(invite_token, Token) of
        [_Invite] ->
            mnesia:dirty_delete(invite_token, Token);
        [] ->
            {error, not_found}
    end.

expire_invite_by_token(_Host, Token) ->
    case mnesia:dirty_read(invite_token, Token) of
        [#invite_token{} = Invite] ->
            mnesia:dirty_write(Invite#invite_token{expires = {{1970, 1, 1}, {0, 0, 1}}});
        [] ->
            {error, not_found}
    end.

expire_tokens(User, Server) ->
    length([mnesia:dirty_write(I#invite_token{expires = {{1970, 1, 1}, {0, 0, 1}}})
            || #invite_token{} = I
                   <- mnesia:dirty_index_read(invite_token, {User, Server}, #invite_token.inviter),
               not mod_invites:is_expired(I),
               I#invite_token.type /= roster_only]).

get_invite(_Host, Token) ->
    case mnesia:dirty_read(invite_token, Token) of
        [Invite] ->
            Invite;
        [] ->
            {error, not_found}
    end.

get_invite_by_invitee_t(_Host, {User, Host}) ->
    Invitee =
        jid:encode(
            jid:make(User, Host)),
    Invites = mnesia:index_read(invite_token, Invitee, #invite_token.invitee),
    case [I
          || I = #invite_token{type = Type, account_name = AccountName} <- Invites,
             (Type =/= roster_only orelse AccountName == User) andalso Type =/= reset_token]
    of
        [Invite] ->
            Invite;
        [] ->
            %% It might be a roster_only invite was used to create account but invitee has not been
            %% set
            case [I
                  || I = #invite_token{type = roster_only, inviter = {_, IHost}}
                         <- mnesia:index_read(invite_token, User, #invite_token.account_name),
                     IHost == Host]
            of
                [#invite_token{type = Type} = Invite] when Type == roster_only ->
                    Invite;
                _ ->
                    {error, not_found}
            end
    end.

get_invites_t(_Host, Inviter) ->
    mnesia:index_read(invite_token, Inviter, #invite_token.inviter).

init(_Host, _Opts) ->
    ejabberd_mnesia:create(?MODULE,
                           invite_token,
                           [{disc_copies, [node()]},
                            {attributes, record_info(fields, invite_token)},
                            {index, [inviter, invitee, account_name]}]).

is_reserved(_Host, Token, AccountName) ->
    lists:filter(fun(T) ->
                    #invite_token{} = I = hd(mnesia:dirty_read(invite_token, T)),
                    not mod_invites:is_expired(I)
                    andalso I#invite_token.token /= Token
                    andalso I#invite_token.invitee == <<>>
                    andalso I#invite_token.account_name == AccountName
                 end,
                 mnesia:dirty_all_keys(invite_token))
    =/= [].

is_token_valid(Host, Token, Scope) ->
    case mnesia:dirty_read(invite_token, Token) of
        [Invite = #invite_token{invitee = <<>>, inviter = {_, Host} = Inviter}]
            when Scope == Inviter; Scope == {<<>>, Host} ->
            not mod_invites:is_expired(Invite);
        [#invite_token{}] ->
            false;
        [] ->
            throw(not_found)
    end.

list_invites(Host) ->
    lists:filtermap(fun(Token) ->
                       #invite_token{} = Invite = hd(mnesia:dirty_read(invite_token, Token)),
                       case element(2, Invite#invite_token.inviter) of
                           Host ->
                               {true, Invite};
                           _ ->
                               false
                       end
                    end,
                    mnesia:dirty_all_keys(invite_token)).

remove_user(User, Server) ->
    Inviter = {User, Server},
    [ok = mnesia:dirty_delete(invite_token, Token)
     || #invite_token{token = Token}
            <- mnesia:dirty_index_read(invite_token, Inviter, #invite_token.inviter)],
    F = fun() -> get_invite_by_invitee_t(Server, Inviter) end,
    {atomic, Res} = transaction(Server, F),
    case Res of
        {error, not_found} ->
            ok;
        #invite_token{token = Token} ->
            ok = mnesia:dirty_delete(invite_token, Token)
    end.

-spec set_invitee(fun(() -> OkOrError), binary(), binary(), binary(), binary()) ->
                     OkOrError | {error, conflict}
    when OkOrError :: ok | {error, term()}.
set_invitee(F, _Host, Token, Invitee, AccountName) ->
    Transaction =
        fun() ->
           case hd(mnesia:read(invite_token, Token)) of
               #invite_token{type = Type,
                             invitee = OInvitee,
                             account_name = OAccountName}
                   when OInvitee =/= <<>>
                        orelse Type == roster_only
                               andalso OAccountName =/= <<>>
                               andalso AccountName =/= <<>> ->
                   {error, conflict};
               #invite_token{} = Invite ->
                   case F() of
                       ok ->
                           case AccountName of
                               <<>> ->
                                   ok = mnesia:write(Invite#invite_token{invitee = Invitee});
                               _ ->
                                   ok =
                                       mnesia:write(Invite#invite_token{invitee = Invitee,
                                                                        account_name = AccountName})
                           end;
                       {error, _Res} = Error ->
                           Error
                   end
           end
        end,
    {atomic, Res} = mnesia:transaction(Transaction),
    Res.

transaction(_Host, Fun) ->
    mnesia:transaction(Fun).
