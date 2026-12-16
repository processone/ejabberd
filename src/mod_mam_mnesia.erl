%%%-------------------------------------------------------------------
%%% File    : mod_mam_mnesia.erl
%%% Author  : Evgeny Khramtsov <ekhramtsov@process-one.net>
%%% Created : 15 Apr 2016 by Evgeny Khramtsov <ekhramtsov@process-one.net>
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
%%%----------------------------------------------------------------------

-module(mod_mam_mnesia).

-behaviour(mod_mam).
-behaviour(ejabberd_db_serialize).

%% API
-export([init/2, remove_user/2, remove_room/3, delete_old_messages/3,
         additional_namespaces/1,
	 extended_fields/1, store/10, write_prefs/4, get_prefs/2, select/6, select/7,
         remove_from_archive/3, remove_from_room_archive/5,
	 is_empty_for_user/2, is_empty_for_room/3, delete_old_messages_batch/5,
         get_metadata/2,
         transform/1]).
-export([serialize/3, deserialize_start/1, deserialize/2]).

-include_lib("stdlib/include/ms_transform.hrl").
-include_lib("xmpp/include/xmpp.hrl").

-include("logger.hrl").
-include("mod_mam.hrl").
-include("ejabberd_db_serialize.hrl").

-define(BIN_GREATER_THAN(A, B),
	((A > B andalso byte_size(A) == byte_size(B))
	 orelse byte_size(A) > byte_size(B))).
-define(BIN_LESS_THAN(A, B),
	((A < B andalso byte_size(A) == byte_size(B))
	 orelse byte_size(A) < byte_size(B))).

-define(TABLE_SIZE_LIMIT, 2000000000). % A bit less than 2 GiB.

%%%===================================================================
%%% API
%%%===================================================================
init(_Host, _Opts) ->
    try
	{atomic, _} = ejabberd_mnesia:create(
			?MODULE, archive_msg,
			[{disc_only_copies, [node()]},
			 {type, bag},
			 {attributes, record_info(fields, archive_msg)}]),
	{atomic, _} = ejabberd_mnesia:create(
			?MODULE, archive_prefs,
			[{disc_only_copies, [node()]},
			 {attributes, record_info(fields, archive_prefs)}]),
	ok
    catch _:{badmatch, _} ->
	    {error, db_failure}
    end.

remove_user(LUser, LServer) ->
    US = {LUser, LServer},
    F = fun () ->
		mnesia:delete({archive_msg, US}),
		mnesia:delete({archive_prefs, US})
	end,
    mnesia:transaction(F).

remove_room(_LServer, LName, LHost) ->
    remove_user(LName, LHost).

remove_from_archive(LUser, LHost, Key) when is_binary(LUser) ->
    remove_from_archive({LUser, LHost}, LHost, Key);
remove_from_archive(US, _LServer, none) ->
    case mnesia:transaction(fun () -> mnesia:delete({archive_msg, US}) end) of
	{atomic, _} -> ok;
	{aborted, Reason} -> {error, Reason}
    end;
remove_from_archive(US, _LServer, #jid{} = WithJid) ->
    Peer = jid:remove_resource(jid:split(WithJid)),
    F = fun () ->
	    Msgs = mnesia:select(
		     archive_msg,
		     ets:fun2ms(
		       fun(#archive_msg{us = US1, bare_peer = Peer1} = Msg)
			  when US1 == US, Peer1 == Peer -> Msg
		       end)),
	    lists:foreach(fun mnesia:delete_object/1, Msgs)
	end,
    case mnesia:transaction(F) of
	{atomic, _} -> ok;
	{aborted, Reason} -> {error, Reason}
    end;
remove_from_archive(US, _LServer, StanzaId) ->
    Timestamp = misc:usec_to_now(StanzaId),
    F = fun () ->
	Msgs = mnesia:select(
	    archive_msg,
	    ets:fun2ms(
		fun(#archive_msg{us = US1, timestamp = Timestamp1} = Msg)
		       when US1 == US, Timestamp1 == Timestamp -> Msg
		end)),
	lists:foreach(fun mnesia:delete_object/1, Msgs)
	end,
    case mnesia:transaction(F) of
	{atomic, _} -> ok;
	{aborted, Reason} -> {error, Reason}
    end.

remove_from_room_archive(_LServer, LName, LHost, Peer, TimeRange) ->
    BarePeer = case Peer of
		   none -> none;
		   #jid{} -> jid:tolower(Peer)
	       end,
    F = fun() ->
		lists:foldl(
		  fun(#archive_msg{bare_peer = BarePeer1, timestamp = TS} = Msg, N)
			when BarePeer == none orelse BarePeer == BarePeer1 ->
			  case in_time_range(TS, TimeRange) of
			      true ->
				  mnesia:delete_object(Msg),
				  N + 1;
			      false ->
				  N
			  end;
		     (_, N) ->
			  N
		  end, 0, mnesia:wread({archive_msg, {LName, LHost}}))
	end,
    case mnesia:transaction(F) of
	{atomic, Count} -> {ok, Count};
	{aborted, Reason} -> {error, Reason}
    end.

in_time_range(_TS, none) ->
    true;
in_time_range(TS, {Start, End}) ->
    USec = misc:now_to_usec(TS),
    USec >= Start andalso USec =< End.

delete_old_messages(global, TimeStamp, Type) ->
    mnesia:change_table_copy_type(archive_msg, node(), disc_copies),
    Result = delete_old_user_messages(mnesia:dirty_first(archive_msg), TimeStamp, Type),
    mnesia:change_table_copy_type(archive_msg, node(), disc_only_copies),
    Result.

delete_old_user_messages('$end_of_table', _TimeStamp, _Type) ->
    ok;
delete_old_user_messages(User, TimeStamp, Type) ->
    F = fun() ->
		Msgs = mnesia:read(archive_msg, User),
		Keep = lists:filter(
			 fun(#archive_msg{timestamp = MsgTS,
					  type = MsgType}) ->
				 MsgTS >= TimeStamp orelse (Type /= all andalso
							    Type /= MsgType)
			 end, Msgs),
		if length(Keep) < length(Msgs) ->
			mnesia:delete({archive_msg, User}),
			lists:foreach(fun(Msg) -> mnesia:write(Msg) end, Keep);
		   true ->
			ok
		end
	end,
    NextRecord = mnesia:dirty_next(archive_msg, User),
    case mnesia:transaction(F) of
	{atomic, ok} ->
	    delete_old_user_messages(NextRecord, TimeStamp, Type);
	{aborted, Err} ->
	    ?ERROR_MSG("Cannot delete old MAM messages: ~ts", [Err]),
	    Err
    end.

delete_batch('$end_of_table', _LServer, _TS, _Type, Num) ->
    {Num, '$end_of_table'};
delete_batch(LastUS, _LServer, _TS, _Type, 0) ->
    {0, LastUS};
delete_batch(none, LServer, TS, Type, Num) ->
    delete_batch(mnesia:first(archive_msg), LServer, TS, Type, Num);
delete_batch({_, LServer2} = LastUS, LServer, TS, Type, Num) when LServer /= LServer2 ->
    delete_batch(mnesia:next(archive_msg, LastUS), LServer, TS, Type, Num);
delete_batch(LastUS, LServer, TS, Type, Num) ->
    Left =
    lists:foldl(
	fun(_, 0) ->
	    0;
	   (#archive_msg{timestamp = TS2, type = Type2} = O, Num2) when TS2 < TS, (Type == all orelse Type == Type2) ->
	       mnesia:delete_object(O),
	       Num2 - 1;
	   (_, Num2) ->
	       Num2
	end, Num, mnesia:wread({archive_msg, LastUS})),
    case Left of
	0 -> {0, LastUS};
	_ -> delete_batch(mnesia:next(archive_msg, LastUS), LServer, TS, Type, Left)
    end.

delete_old_messages_batch(LServer, TimeStamp, Type, Batch, LastUS) ->
    R = mnesia:transaction(
	fun() ->
	    {Num, NextUS} = delete_batch(LastUS, LServer, TimeStamp, Type, Batch),
	    {Batch - Num, NextUS}
	end),
    case R of
	{atomic, {Num, State}} ->
	    {ok, State, Num};
	{aborted, Err} ->
	    {error, Err}
    end.

additional_namespaces(_) ->
    [].

extended_fields(_) ->
    [].

store(Pkt, _, {LUser, LServer}, Type, Peer, Nick, Dir, TS,
      OriginID, Retract) ->
    case Retract of
        {true, RID} ->
            mnesia:transaction(
              fun () ->
                      {PUser, PServer, _} = jid:tolower(Peer),
                      Msgs = mnesia:select(
                               archive_msg,
                               ets:fun2ms(
                                 fun(#archive_msg{
                                        us = US1,
                                        bare_peer = Peer1,
                                        origin_id = OriginID1} = Msg)
                                       when US1 == {LUser, LServer},
                                            Peer1 == {PUser, PServer, <<>>},
                                            OriginID1 == RID -> Msg
                                 end)),
                      Msgs1 = case Type of
                                  chat ->
                                      [M || #archive_msg{packet = P} = M <- Msgs,
                                            mod_mam:is_retraction_author(
                                              P, Dir, {LUser, LServer}, Peer)];
                                  groupchat ->
                                      Msgs
                              end,
                      lists:foreach(fun mnesia:delete_object/1, Msgs1)
              end);
        false -> ok
    end,
    TableSize = case mnesia:table_info(archive_msg, storage_type) of
		    disc_only_copies ->
			%% DETS size queries flush pending writes; stat the file instead.
			case dets:info(archive_msg, filename) of
			    File when is_list(File); is_binary(File) ->
				filelib:file_size(File);
			    _ -> 0
			end;
		    _ -> 0
		end,
    case TableSize > ?TABLE_SIZE_LIMIT of
	true ->
	    ?ERROR_MSG("MAM archives too large, won't store message for ~ts@~ts",
		       [LUser, LServer]),
	    {error, overflow};
	false ->
	    LPeer = {PUser, PServer, _} = jid:tolower(Peer),
	    F = fun() ->
			mnesia:write(
			  #archive_msg{us = {LUser, LServer},
				       id = integer_to_binary(TS),
				       timestamp = misc:usec_to_now(TS),
				       peer = LPeer,
				       bare_peer = {PUser, PServer, <<>>},
				       type = Type,
				       nick = Nick,
				       packet = Pkt,
                                       origin_id = OriginID})
		end,
	    case mnesia:transaction(F) of
		{atomic, ok} ->
		    ok;
		{aborted, Err} ->
		    ?ERROR_MSG("Cannot add message to MAM archive of ~ts@~ts: ~ts",
			       [LUser, LServer, Err]),
		    Err
	    end
    end.

write_prefs(_LUser, _LServer, Prefs, _ServerHost) ->
    mnesia:dirty_write(Prefs).

get_prefs(LUser, LServer) ->
    case mnesia:dirty_read(archive_prefs, {LUser, LServer}) of
	[Prefs] ->
	    {ok, Prefs};
	_ ->
	    error
    end.

select(LServer, JidRequestor, JidArchive, Query, RSM, MsgType) ->
    select(LServer, JidRequestor, JidArchive, Query, RSM, MsgType, all).

select(_LServer, JidRequestor,
       #jid{luser = LUser, lserver = LServer} = JidArchive,
       Query, RSM, MsgType, Flags) ->
    Start0 = proplists:get_value(start, Query),
    End0 = proplists:get_value('end', Query),
    AfterID = proplists:get_value('after-id', Query),
    BeforeID = proplists:get_value('before-id', Query),
    Start = adjust_timestamp(Start0, LUser, LServer, AfterID, fun older/2, fun add_one/1),
    End = adjust_timestamp(End0, LUser, LServer, BeforeID, fun younger/2, fun rem_one/1),
    With = proplists:get_value(with, Query),
    LWith = if With /= undefined -> jid:tolower(With);
	       true -> undefined
	    end,
    IDs = proplists:get_value(ids, Query, []),
    _= [get_timestamp_by_id(LUser, LServer, ID) || ID <- IDs],
    MS = make_matchspec(LUser, LServer, IDs, Start, End, LWith),
    {Msgs, IsComplete, Count} = select_messages(MS, RSM, Flags),
    Result = {lists:flatmap(
		fun(Msg) ->
			case mod_mam:msg_to_el(
			       Msg, MsgType, JidRequestor, JidArchive) of
			    {ok, El} ->
				[{Msg#archive_msg.id,
				  binary_to_integer(Msg#archive_msg.id),
				  El}];
			    {error, _} ->
				[]
			end
		end, Msgs), IsComplete, Count},
    erlang:garbage_collect(),
    Result.

adjust_timestamp(Ts, _LUser, _LServer, undefined, _Cmp, _AdjustF) ->
    Ts;
adjust_timestamp(Ts, LUser, LServer, ID, Cmp, AdjustF) ->
    Timestamp = get_timestamp_by_id(LUser, LServer, ID),
    case Cmp(Ts, Timestamp) of
        true ->
            AdjustF(Timestamp);
        false ->
            Ts
    end.

older(TS1, TS2) -> TS1 =< TS2.

younger(undefined, _TS2) -> true;
younger(TS1, TS2) -> TS1 >= TS2.

add_one(TS) ->
    ts_rochade(TS, fun(I) -> I + 1 end).

rem_one(TS) ->
    ts_rochade(TS, fun(I) -> I - 1 end).

ts_rochade(TS, F) ->
    misc:usec_to_now(F(misc:now_to_usec(TS))).

get_timestamp_by_id(LUser, LServer, ID) ->
    case
        mnesia:dirty_select(archive_msg,
                            make_matchspec(LUser, LServer, [ID], undefined, [], undefined))
    of
        [] -> throw({error, not_found});
        [{Timestamp, _ID}] ->
            Timestamp
    end.



is_empty_for_user(LUser, LServer) ->
    mnesia:dirty_read(archive_msg, {LUser, LServer}) == [].

is_empty_for_room(_LServer, LName, LHost) ->
    is_empty_for_user(LName, LHost).

%%%===================================================================
%%% Internal functions
%%%===================================================================
select_messages(MS, _RSM, only_count) ->
    CountMS = [{Head, Guards, [true]} || {Head, Guards, _} <- MS],
    {[], true, length(mnesia:dirty_select(archive_msg, CountMS))};
select_messages(MS, RSM, _Flags) ->
    case RSM of
	undefined ->
	    select_all_messages(MS, RSM);
	#rsm_set{max = undefined} ->
	    select_all_messages(MS, RSM);
	_ ->
	    Metadata = mnesia:dirty_select(archive_msg, MS),
	    Count = length(Metadata),
	    Sorted = lists:keysort(1, Metadata),
	    {Page, IsComplete} = filter_by_rsm(Sorted, RSM, 2),
	    {select_page_messages(MS, Page, RSM), IsComplete, Count}
    end.

select_all_messages(MS, RSM) ->
    FullMS = [{Head, Guards, ['$_']} || {Head, Guards, _} <- MS],
    Msgs = mnesia:dirty_select(archive_msg, FullMS),
    Sorted = lists:keysort(#archive_msg.timestamp, Msgs),
    {Filtered, IsComplete} = filter_by_rsm(Sorted, RSM, #archive_msg.id),
    {Filtered, IsComplete, length(Msgs)}.

select_page_messages(_MS, [], _RSM) ->
    [];
select_page_messages(MS, Page, RSM) ->
    Keys = maps:from_list([{Key, true} || Key <- Page]),
    PageMS = [{Head,
	       Guards ++ [{is_map_key, {{TS, ID}}, {const, Keys}}],
	       ['$_']} || {Head, Guards, [{{TS, ID}}]} <- MS],
    Msgs = mnesia:dirty_select(archive_msg, PageMS),
    Sorted = lists:keysort(#archive_msg.timestamp, Msgs),
    {Filtered, _} = filter_by_rsm(Sorted, RSM, #archive_msg.id),
    Filtered.

%% A bound archive key makes DETS load the whole bag before projection.
make_matchspec(LUser, LServer, [], Start, End, With) ->
    make_matchspec(LUser, LServer, undefined, Start, End, With);
make_matchspec(LUser, LServer, IDs, Start, End, With) when is_list(IDs) ->
    lists:flatten([make_matchspec(LUser, LServer, ID, Start, End, With) || ID <- IDs]);
make_matchspec(LUser, LServer, ID, Start, undefined, With) ->
    %% List is always greater than a tuple
    make_matchspec(LUser, LServer, ID, Start, [], With);
make_matchspec(LUser, LServer, ID, Start, End, {_, _, <<>>} = With) ->
    ets:fun2ms(
      fun(#archive_msg{id = ID0,
                       timestamp = TS,
		       us = US,
		       bare_peer = BPeer})
	    when Start =< TS, End >= TS,
		 US == {LUser, LServer},
		 BPeer == With,
                 (ID == undefined orelse ID0 == ID) ->
	      {TS, ID0}
      end);
make_matchspec(LUser, LServer, ID, Start, End, {_, _, _} = With) ->
    ets:fun2ms(
      fun(#archive_msg{id = ID0,
                       timestamp = TS,
		       us = US,
		       peer = Peer})
	    when Start =< TS, End >= TS,
		 US == {LUser, LServer},
		 Peer == With,
                 (ID == undefined orelse ID0 == ID) ->
	      {TS, ID0}
      end);
make_matchspec(LUser, LServer, ID, Start, End, undefined) ->
    ets:fun2ms(
      fun(#archive_msg{id = ID0,
                       timestamp = TS,
		       us = US})
	    when Start =< TS, End >= TS,
		 US == {LUser, LServer},
                 (ID == undefined orelse ID0 == ID) ->
	      {TS, ID0}
      end).

filter_by_rsm(Msgs, undefined, _IDPos) ->
    {Msgs, true};
filter_by_rsm(_Msgs, #rsm_set{max = Max}, _IDPos) when Max < 0 ->
    {[], true};
filter_by_rsm(Msgs, #rsm_set{max = Max, before = Before, 'after' = After}, IDPos) ->
    NewMsgs = if is_binary(After), After /= <<"">> ->
		      lists:filter(
			fun(Msg) ->
				I = element(IDPos, Msg),
				?BIN_GREATER_THAN(I, After)
			end, Msgs);
		 is_binary(Before), Before /= <<"">> ->
		      lists:foldl(
			fun(Msg, Acc)
				when ?BIN_LESS_THAN(element(IDPos, Msg), Before) ->
				[Msg|Acc];
			   (_, Acc) ->
				Acc
			end, [], Msgs);
		 is_binary(Before), Before == <<"">> ->
		      lists:reverse(Msgs);
		 true ->
		      Msgs
	      end,
    filter_by_max(NewMsgs, Max).

filter_by_max(Msgs, undefined) ->
    {Msgs, true};
filter_by_max(Msgs, Len) when is_integer(Len), Len >= 0 ->
    {lists:sublist(Msgs, Len), length(Msgs) =< Len};
filter_by_max(_Msgs, _Junk) ->
    {[], true}.

transform({archive_msg, US, ID, Timestamp, Peer, BarePeer,
           Packet, Nick, Type}) ->
    #archive_msg{
       us = US,
       id = ID,
       timestamp = Timestamp,
       peer = Peer,
       bare_peer = BarePeer,
       packet = Packet,
       nick = Nick,
       type = Type,
       origin_id = <<"">>};
transform(Other) ->
    Other.


serialize(LServer, BatchSize, undefined) ->
    ArchiveConv =
        fun([]) -> skip;
           ([#archive_msg{us = {U, S}, timestamp = TS, peer = Peer, packet = Xml, nick = Nick, type = Type, origin_id = OriginId}])
              when S == LServer ->
                {ok, #serialize_mam_v1{
                       serverhost = LServer,
                       username = U,
                       timestamp = misc:now_to_usec(TS),
                       peer = jid:encode(Peer),
                       type = Type,
                       nick = Nick,
                       origin_id = OriginId,
                       packet = fxml:element_to_binary(Xml)
                      }};
           (_) -> skip
        end,
    PrefsConv =
        fun([]) -> skip;
           ([#archive_prefs{us = {U, S}, default = Default, always = Always, never = Never}]) when S == LServer ->
                {ok, #serialize_mam_prefs_v1{
                       serverhost = LServer,
                       username = U,
                       default = Default,
                       always = Always,
                       never = Never
                      }};
           (_) -> skip
        end,
    ejabberd_db_serialize:iter_records([ejabberd_db_serialize:mnesia_iter(archive_msg, ArchiveConv),
                                        ejabberd_db_serialize:mnesia_iter(archive_prefs, PrefsConv)],
                                       [],
                                       BatchSize);
serialize(_LServer, BatchSize, Key) ->
    ejabberd_db_serialize:iter_records(Key, [], BatchSize).


deserialize_start(LServer) ->
    mnesia:transaction(
	fun() ->
	    ArchiveKeys = mnesia:select(archive_msg,
					ets:fun2ms(
					    fun(#archive_msg{us = US}) when element(2, US) == LServer -> US end)),
	    PrefsKeys = mnesia:select(archive_prefs,
				      ets:fun2ms(
					  fun(#archive_prefs{us = US}) when element(2, US) == LServer -> US end)),
	    lists:foreach(fun(Key) -> mnesia:delete(archive_msg, Key, write) end, ArchiveKeys),
	    lists:foreach(fun(Key) -> mnesia:delete(archive_prefs, Key, write) end, PrefsKeys)
	end),
    ok.


deserialize(LServer, Batch) ->
    F = fun() ->
	lists:foldl(
	    fun(_, {error, _} = Err) ->
		Err;
	       (#serialize_mam_v1{
		   username = LUser,
		   timestamp = TS,
		   peer = Peer,
		   type = Type,
		   nick = Nick,
		   origin_id = OriginId,
		   packet = Xml
	       }, _) ->
		   {PUser, PServer, _} = PeerJ = jid:tolower(jid:decode(Peer)),
		   mnesia:write(
		       #archive_msg{
			   us = {LUser, LServer},
			   id = integer_to_binary(
			       TS),
			   timestamp = misc:usec_to_now(
			       TS),
			   peer = PeerJ,
			   bare_peer = {PUser, PServer, <<>>},
			   type = Type,
			   nick = Nick,
			   packet = fxml_stream:parse_element(Xml),
			   origin_id = OriginId
		       });
	       (#serialize_mam_prefs_v1{
		   username = U,
		   default = Default,
		   always = Always,
		   never = Never
	       },
		_) ->
		   mnesia:write(
		       #archive_prefs{us = {U, LServer}, default = Default, always = Always, never = Never})
	    end,
	    ok,
	    Batch)
	end,
    case mnesia:transaction(F) of
	{atomic, _} -> ok;
	{aborted, Reason} ->
	    {error, iolist_to_binary(io_lib:format("Error when writing archive data: ~p", [Reason]))}
    end.

get_metadata(LUser, LServer) ->
    Msgs = mnesia:dirty_read(archive_msg, {LUser, LServer}),
    SortedMsgs = lists:keysort(#archive_msg.timestamp, Msgs),
    case SortedMsgs of
        [] -> {error, not_found};
        _ ->
            Start = hd(SortedMsgs),
            End = lists:last(SortedMsgs),
            {ok, {{Start#archive_msg.id, Start#archive_msg.timestamp},
            {End#archive_msg.id, End#archive_msg.timestamp}}}
    end.
