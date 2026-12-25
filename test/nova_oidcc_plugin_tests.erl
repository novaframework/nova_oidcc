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

session_user_test() ->
    with_session(term_to_binary(#{~"sub" => ~"alice"}), fun() ->
        Req = session_req(),
        ?assertEqual(
            {ok, Req#{oidcc_user => #{~"sub" => ~"alice"}}, st},
            nova_oidcc_plugin:pre_request(Req, #{}, #{}, st)
        )
    end).

unknown_atom_session_test() ->
    Name = ~"nova_oidcc_plugin_tests_never_an_atom",
    Bin = <<131, 119, (byte_size(Name)), Name/binary>>,
    with_session(Bin, fun() ->
        Req = session_req(),
        ?assertEqual(
            {stop, {status, 401}, Req, st},
            nova_oidcc_plugin:pre_request(Req, #{}, #{on_unauthorized => {status, 401}}, st)
        ),
        ?assertError(badarg, binary_to_existing_atom(Name))
    end).

garbage_session_test() ->
    with_session(~"not a term", fun() ->
        Req = session_req(),
        ?assertEqual(
            {stop, {status, 401}, Req, st},
            nova_oidcc_plugin:pre_request(Req, #{}, #{on_unauthorized => {status, 401}}, st)
        )
    end).

post_request_test() ->
    Req = req(),
    ?assertEqual({ok, Req, st}, nova_oidcc_plugin:post_request(Req, #{}, #{}, st)).

req() ->
    #{headers => #{}}.

session_req() ->
    #{headers => #{}, nova_session_id => ~"sid"}.

with_session(Value, Fun) ->
    application:set_env(nova, session_manager, nova_oidcc_test_session),
    put({session, ~"oidcc_user"}, Value),
    try
        Fun()
    after
        erase({session, ~"oidcc_user"}),
        application:unset_env(nova, session_manager)
    end.
