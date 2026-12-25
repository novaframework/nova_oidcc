-module(nova_oidcc_test_session).
-behaviour(nova_session).

-export([get_value/2, set_value/3, delete_value/1, delete_value/2]).

get_value(_SessionId, Key) ->
    case get({session, Key}) of
        undefined -> {error, not_found};
        Value -> {ok, Value}
    end.

set_value(_SessionId, Key, Value) ->
    put({session, Key}, Value),
    ok.

delete_value(_SessionId) ->
    ok.

delete_value(_SessionId, Key) ->
    erase({session, Key}),
    ok.
