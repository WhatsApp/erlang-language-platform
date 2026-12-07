-module(expanded_lint).
-export([check/3, argument/0, collect/0]).
-define(LEVEL, 1 + 2).
-define(ADD(B, C), B + C).
-define(RATE(T, I), round(T * I)).

-if(?LEVEL * 3 =:= 7).
check(A, B, C) ->
    A * ?ADD(B, C).
-else.
check(A, B, C) -> {A, B, C}.
-endif.

argument() -> ?RATE(_T = 30, 60).

collect() -> erlang:garbage_collect().
