-module(nova_oidcc_tests).

-include_lib("eunit/include/eunit.hrl").

redirect_uri_default_test() ->
    with_env([{base_url, ~"https://app.test"}], fun() ->
        ?assertEqual(~"https://app.test/auth/google/callback", nova_oidcc:redirect_uri(google))
    end).

redirect_uri_prefix_test() ->
    with_env([{base_url, ~"https://app.test"}, {auth_path_prefix, ~"/sso"}], fun() ->
        ?assertEqual(~"https://app.test/sso/google/callback", nova_oidcc:redirect_uri(google))
    end).

config_prefix_test() ->
    with_env([], fun() ->
        ?assertMatch(#{auth_path_prefix := ~"/auth"}, nova_oidcc:config())
    end).

with_env(Env, Fun) ->
    [application:set_env(nova_oidcc, K, V) || {K, V} <- Env],
    try
        Fun()
    after
        [application:unset_env(nova_oidcc, K) || {K, _} <- Env]
    end.
