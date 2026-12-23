-module(nova_oidcc_plugin_tests).

-include_lib("eunit/include/eunit.hrl").

redirect_default_test() ->
    Req = req(),
    ?assertEqual(
        {stop, {redirect, ~"/auth/google/login"}, Req, st},
        nova_oidcc_plugin:pre_request(Req, #{}, #{}, st)
    ).

redirect_option_test() ->
    Req = req(),
    Opts = #{on_unauthorized => {redirect, ~"/login"}},
    ?assertEqual(
        {stop, {redirect, ~"/login"}, Req, st},
        nova_oidcc_plugin:pre_request(Req, #{}, Opts, st)
    ).

status_option_test() ->
    Req = req(),
    Opts = #{on_unauthorized => {status, 401}},
    ?assertEqual(
        {stop, {status, 401}, Req, st},
        nova_oidcc_plugin:pre_request(Req, #{}, Opts, st)
    ).

post_request_test() ->
    Req = req(),
    ?assertEqual({ok, Req, st}, nova_oidcc_plugin:post_request(Req, #{}, #{}, st)).

req() ->
    #{headers => #{}}.
