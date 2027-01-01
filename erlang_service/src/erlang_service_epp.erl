%%% Copyright (c) Meta Platforms, Inc. and affiliates.
%%%
%%% This source code is licensed under both the MIT license found in the
%%% LICENSE-MIT file in the root directory of this source tree and the Apache
%%% License, Version 2.0 found in the LICENSE-APACHE file in the root directory
%%% of this source tree.
%%% % @format
-module(erlang_service_epp).

-export([run/2]).

run(Id, [FileNameUtf8, FileId, Options0, FileText, Deterministic]) ->
    FileName = unicode:characters_to_list(list_to_binary(FileNameUtf8)),
    Options = [{deterministic, Deterministic} | proplists:delete(deterministic, Options0)],
    case elp_epp:scan_file(Id, FileName, FileId, FileText, Options) of
        {ok, Items} ->
            {ok, [{<<"TOK">>, term_to_binary(normalize_items(Items))}]};
        {ok, Items, _Extra} ->
            {ok, [{<<"TOK">>, term_to_binary(normalize_items(Items))}]};
        {error, Reason} ->
            {error, format_reason(Reason)}
    end.

normalize_items(Items) ->
    [normalize_item(Item) || Item <- Items].

normalize_item({error, {_Location, Module, Reason}}) ->
    {error, atom_to_binary(Module), format_reason(Reason)};
normalize_item({warning, {_Location, Module, Reason}}) ->
    {warning, atom_to_binary(Module), format_reason(Reason)};
normalize_item({eof, _Location}) ->
    eof;
normalize_item(Tokens) when is_list(Tokens) ->
    {tokens, [normalize_token(Token) || Token <- Tokens]}.

normalize_token({Category, _Location}) ->
    {atom_to_binary(Category), none};
normalize_token({Category, _Location, Symbol}) ->
    {atom_to_binary(Category), normalize_symbol(Symbol)}.

normalize_symbol(Symbol) when is_atom(Symbol) ->
    {atom, atom_to_binary(Symbol)};
normalize_symbol(Symbol) when is_integer(Symbol) ->
    {integer, integer_to_binary(Symbol)};
normalize_symbol(Symbol) when is_float(Symbol) ->
    {float, float_to_binary(Symbol, [short])};
normalize_symbol(Symbol) when is_list(Symbol) ->
    {string, unicode:characters_to_binary(Symbol)}.

format_reason(Reason) ->
    unicode:characters_to_binary(io_lib:format("~tp", [Reason])).
