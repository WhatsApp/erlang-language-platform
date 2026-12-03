%%% Copyright (c) Meta Platforms, Inc. and affiliates.
%%%
%%% This source code is licensed under both the MIT license found in the
%%% LICENSE-MIT file in the root directory of this source tree and the Apache
%%% License, Version 2.0 found in the LICENSE-APACHE file in the root directory
%%% of this source tree.
%%% % @format
%%==============================================================================
%% The server responsible for co-ordinating work
%%==============================================================================
-module(erlang_service_server).

-export([path_open/4]).

%%==============================================================================
%% Behaviours
%%==============================================================================
-behaviour(gen_server).

%%==============================================================================
%% Exports
%%==============================================================================

-export([start_link/0]).

%% gen_server callbacks
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2
]).

%% API
-export_type([id/0, file_id/0, file_text/0]).

%%==============================================================================
%% Includes
%%==============================================================================

%%==============================================================================
%% Macros
%%==============================================================================
-define(SERVER, ?MODULE).
%% ASCII DLE (Data Link Escape), the escape byte ELP uses on Windows.
-define(DLE, 16#10).

%%==============================================================================
%% Type Definitions
%%==============================================================================
-type state() :: #{
    io := port(),
    requests := [request_entry()],
    own_requests := [own_request_entry()],
    input := input()
}.
%% Escaped input: bytes not yet unescaped (an incomplete escape sequence)
%% and unescaped bytes not yet forming a complete message.
-type input() :: {binary(), binary()}.
-type request_entry() :: {pid(), id(), reference() | infinity}.
-type own_request_entry() :: {id(), gen_server:from()}.
-type result() :: {result, id(), [segment()]}.
-type exception() :: {exception, id(), any()}.
-type id() :: integer().
-type file_id() :: integer().
-type file_text() :: string().
-type include_type() :: normal | lib | doc.
-type segment() :: {string(), binary()}.

%%==============================================================================
%% API
%%==============================================================================
-spec start_link() -> {ok, pid()}.
start_link() ->
    {ok, _Pid} = gen_server:start_link({local, ?SERVER}, ?MODULE, noargs, []).

-define(RECURSIVE_CALLBACK_TIMEOUT, infinity).

-spec path_open(id(), string(), file_id(), include_type()) ->
    {ok, pid(), string(), file_id()} | {error, any()}.
path_open(ReqId, Name, FileId, IncludeType) ->
    case
        gen_server:call(
            ?SERVER,
            {request, ReqId, [unicode:characters_to_binary(add_include_type(Name, FileId, IncludeType))]},
            ?RECURSIVE_CALLBACK_TIMEOUT
        )
    of
        {ok, <<SzPath:32, Paths:SzPath/binary, NewFileId:32, Sz:32, FileText:Sz/binary>>} ->
            Pid = elp_io_string:new(FileText),
            {ok, Pid, unicode:characters_to_list(Paths), NewFileId};
        X ->
            X
    end.

%%==============================================================================
%% gen_server callbacks
%%==============================================================================
-spec init(noargs) -> {ok, state()}.
init(noargs) ->
    %% Open stdin/out as a port, requires node to be started with -noinput
    %% We do this to avoid the overhead of the normal Erlang stdout/in stack
    %% which is very significant for raw binary data, mostly because it's prepared
    %% to work with unicode input and does multiple encoding/decoding rounds for raw bytes
    Port = open_port({fd, 0, 1}, [
        eof,
        binary,
        case escaped_stdin() of
            true -> stream;
            false -> {packet, 4}
        end,
        %% Disable busy limits.
        %% Experience shows that if they are enabled they can cause
        %% the entire process to hang, on the send to the device, when
        %%  the machine is under load.
        {busy_limits_port, disabled},
        {busy_limits_msgq, disabled}
    ]),
    State = #{io => Port, requests => [], own_requests => [], input => {<<>>, <<>>}},
    {ok, State}.

%% On Windows, OTP releases before 30 turn every `\r` that a port reads from
%% stdin into `\n` (erlang/otp#10258), so ELP escapes `\r` in the messages it
%% sends and the messages carry their own length prefix.
-spec escaped_stdin() -> boolean().
escaped_stdin() ->
    case os:type() of
        {win32, _} -> true;
        _ -> false
    end.

-spec handle_call({request, id(), any()}, gen_server:from(), state()) ->
    {noreply, state()} | {stop | reply, any(), state()}.
handle_call(
    {request, ReqId, Data},
    From,
    #{io := IO, requests := Requests, own_requests := OwnRequests} = State
) ->
    case lists:keytake(ReqId, 2, Requests) of
        {value, {_Pid, Id, _}, _NewRequests} ->
            request(Id, Data, IO),
            {noreply, State#{own_requests => [{Id, From} | OwnRequests]}};
        _ ->
            {reply, failed, State}
    end;
handle_call(Req, _From, State) ->
    {stop, {unexpected_request, Req}, State}.

-spec handle_cast(result() | exception(), state()) -> {noreply, state()}.
handle_cast({result, Id, Result}, #{io := IO, requests := Requests} = State) ->
    case lists:keytake(Id, 2, Requests) of
        {value, {_Pid, _Id, infinity}, NewRequests} ->
            reply(Id, Result, IO),
            {noreply, State#{requests => NewRequests}};
        {value, {_Pid, _Id, Timer}, NewRequests} ->
            erlang:cancel_timer(Timer),
            reply(Id, Result, IO),
            {noreply, State#{requests => NewRequests}};
        _ ->
            {noreply, State}
    end;
handle_cast({exception, Id, ExceptionData}, #{io := IO, requests := Requests} = State) ->
    case lists:keytake(Id, 2, Requests) of
        {value, {_Pid, _Id, infinity}, NewRequests} ->
            reply_exception(Id, ExceptionData, IO),
            {noreply, State#{requests => NewRequests}};
        {value, {_Pid, _Id, Timer}, NewRequests} ->
            erlang:cancel_timer(Timer),
            reply_exception(Id, ExceptionData, IO),
            {noreply, State#{requests => NewRequests}};
        _ ->
            {noreply, State}
    end.

-spec handle_info(any(), state()) -> {noreply, state()}.
handle_info({IO, {data, Data}}, #{io := IO, input := {Pending, Unescaped}} = State) when is_binary(Data) ->
    case escaped_stdin() of
        true ->
            {More, NewPending} = unescape(<<Pending/binary, Data/binary>>),
            handle_messages(<<Unescaped/binary, More/binary>>, State#{input => {NewPending, <<>>}});
        false ->
            handle_request(Data, State)
    end;
handle_info({IO, eof}, #{io := IO} = State) ->
    %% stdin closed, we're done
    reply(-1, <<"EXT">>, IO),
    erlang:halt(0),
    {noreply, State};
handle_info({timeout, Pid}, #{io := IO, requests := Requests} = State) ->
    case lists:keytake(Pid, 1, Requests) of
        {value, {Pid, Id, _Timer}, NewRequests} ->
            unlink(Pid),
            exit(Pid, kill),
            reply_exception(Id, <<"Timeout">>, IO),
            {noreply, State#{requests => NewRequests}};
        _ ->
            {noreply, State}
    end.

%%==============================================================================
%% Internal Functions
%%==============================================================================
reply(Id, Data, Device) ->
    send([<<Id:64/big, 0>> | Data], Device).

reply_exception(Id, Data, Device) ->
    send([<<Id:64/big, 1>> | Data], Device).

request(Id, Data, Device) ->
    send([<<Id:64/big, 2>> | Data], Device).

-spec send(iodata(), port()) -> ok.
send(Message, Device) ->
    Command =
        case escaped_stdin() of
            true -> [<<(iolist_size(Message)):32/big>> | Message];
            false -> Message
        end,
    Device ! {self(), {command, Command}},
    ok.

-doc """
Undoes the escaping of `\r` and of the escape byte itself, each sent as the
escape byte followed by the original byte XOR 16#20. Returns the unescaped
bytes and a trailing escape byte whose escaped byte has not arrived yet.
""".
-spec unescape(binary()) -> {binary(), binary()}.
unescape(Bin) ->
    unescape(Bin, []).

-spec unescape(binary(), [binary() | byte()]) -> {binary(), binary()}.
unescape(<<>>, Acc) ->
    {iolist_to_binary(lists:reverse(Acc)), <<>>};
unescape(<<?DLE>>, Acc) ->
    {iolist_to_binary(lists:reverse(Acc)), <<?DLE>>};
unescape(<<?DLE, Byte, Rest/binary>>, Acc) ->
    unescape(Rest, [Byte bxor 16#20 | Acc]);
unescape(Bin, Acc) ->
    case binary:match(Bin, <<?DLE>>) of
        nomatch ->
            unescape(<<>>, [Bin | Acc]);
        {Pos, 1} ->
            <<Plain:Pos/binary, Rest/binary>> = Bin,
            unescape(Rest, [Plain | Acc])
    end.

-spec handle_messages(binary(), state()) -> {noreply, state()}.
handle_messages(<<Size:32/big, Message:Size/binary, Rest/binary>>, State) ->
    {noreply, NewState} = handle_request(Message, State),
    handle_messages(Rest, NewState);
handle_messages(Incomplete, #{input := {Pending, <<>>}} = State) ->
    {noreply, State#{input => {Pending, Incomplete}}}.

-spec process_request_async(atom(), id(), binary(), [any()]) -> pid().
process_request_async(Module, Id, Data, AdditionalParams) ->
    spawn_link(
        fun() ->
            try
                Params = binary_to_term(Data),
                case Module:run(Id, Params ++ AdditionalParams) of
                    {ok, Result} ->
                        gen_server:cast(?SERVER, {result, Id, encode_segments(Result)});
                    {error, Error} ->
                        gen_server:cast(?SERVER, {exception, Id, Error})
                end
            catch
                Class:Reason:StackTrace ->
                    Formatted = erl_error:format_exception(Class, Reason, StackTrace),
                    ExceptionData = unicode:characters_to_binary(Formatted),
                    gen_server:cast(?SERVER, {exception, Id, ExceptionData})
            end
        end
    ).

-spec handle_request(binary(), state()) -> {noreply, state()}.
%% erlfmt:ignore @fb-only
handle_request(<<"ACP", _:64/big, Data/binary>>, State) ->
    Paths = collect_paths(Data),
    code:add_pathsa(Paths),
    {noreply, State};
handle_request(<<"COM", Id:64/big, Sz:32, FileText:Sz/binary, Data/binary>>, State) ->
    PostProcess = fun(Forms, _FileName) -> encode_ast(Forms) end,
    request(erlang_service_lint, Id, Data, [FileText, PostProcess, true], infinity, State);
handle_request(<<"TXT", Id:64/big, Sz:32, FileText:Sz/binary, Data/binary>>, State) ->
    PostProcess =
        fun(Forms, _) ->
            unicode:characters_to_binary([io_lib:format("~p.~n", [Form]) || Form <- Forms])
        end,
    request(erlang_service_lint, Id, Data, [FileText, PostProcess, true], infinity, State);
handle_request(<<"TOK", Id:64/big, Sz:32, FileText:Sz/binary, Data/binary>>, State) ->
    request(erlang_service_epp, Id, Data, [FileText, true], infinity, State);
handle_request(<<"DCP", Id:64/big, Data/binary>>, State) ->
    request(erlang_service_edoc, Id, Data, [], infinity, State);
handle_request(<<"CTI", Id:64/big, Sz:32, AstBinary:Sz/binary, Data/binary>>, State) ->
    request(erlang_service_ct, Id, Data, [AstBinary], 10_000, State);
% @fb-only: handle_request(<<"CAF", Id:64/big, Sz:32, Content:Sz/binary, Data/binary>>, State) ->
    % @fb-only: request(erlang_service_caf, Id, Data, [Content], 10_000, State);
%% Start of callback responses
handle_request(
    <<"REP", OrigId:64/big, Status:8, Data/binary>>,
    #{own_requests := OwnRequests} = State
) ->
    case lists:keytake(OrigId, 1, OwnRequests) of
        {value, {OrigId, ReplyFrom}, NewOwnRequests} ->
            case Status of
                0 -> gen_server:reply(ReplyFrom, {ok, Data});
                _ -> gen_server:reply(ReplyFrom, {error, Data})
            end,
            {noreply, State#{own_requests => NewOwnRequests}};
        _ ->
            {noreply, State}
    end.

-spec request(module(), id(), binary(), [any()], timeout(), state()) -> {noreply, state()}.
request(Module, Id, Data, AdditionalParams, Timeout, #{requests := Requests} = State) ->
    Pid = process_request_async(Module, Id, Data, AdditionalParams),
    Timer =
        case Timeout of
            infinity ->
                infinity;
            Timeout ->
                erlang:send_after(Timeout, ?SERVER, {timeout, Pid})
        end,
    {noreply, State#{requests => [{Pid, Id, Timer} | Requests]}}.

-spec collect_paths(binary()) -> [file:filename()].
collect_paths(<<>>) -> [];
collect_paths(<<Size:32/big, Data:Size/binary, Rest/binary>>) -> [binary_to_list(Data) | collect_paths(Rest)].

-spec encode_ast([elp_parse:abstract_form()]) -> binary().
encode_ast(Forms) ->
    Utf8Forms = [
        case Form of
            {attribute, Location, file, {Name, Line}} ->
                Utf8Name = binary_to_list(unicode:characters_to_binary(Name)),
                {attribute, Location, file, {Utf8Name, Line}};
            _ ->
                Form
        end
     || Form <- Forms
    ],
    term_to_binary({ok, Utf8Forms, []}).

-spec encode_segments([segment()]) -> iodata().
encode_segments(Segments) ->
    %% collapse to iovec for efficiently sending between processes
    erlang:iolist_to_iovec([encode_segment(Segment) || Segment <- Segments]).

-spec encode_segment(segment()) -> [iodata()].
encode_segment({Tag, Data}) when byte_size(Tag) =:= 3 ->
    [Tag, <<(byte_size(Data)):32/big>> | Data].

-spec add_include_type(string(), file_id(), include_type()) -> io_lib:chars().
add_include_type(Path, FileId, IncludeType) ->
    case IncludeType of
        normal -> io_lib:format("~p:N:~ts", [FileId, Path]);
        lib -> io_lib:format("~p:L:~ts", [FileId, Path]);
        doc -> io_lib:format("~p:D:~ts", [FileId, Path])
    end.
