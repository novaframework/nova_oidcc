-module(nova_oidcc_plugin).
-moduledoc """
Nova plugin that protects routes by checking for an authenticated OIDC user.

## Usage

Add to route group plugins:

```erlang
#{
    prefix => "/protected",
    plugins => [
        {pre_request, [{nova_oidcc_plugin, #{
            on_unauthorized => {redirect, <<"/auth/google/login">>}
        }}]}
    ],
    routes => [...]
}
```

## Options

- `on_unauthorized` — action when no user session exists:
  - `{redirect, Url}` — redirect to login (default: `{redirect, <<"/auth/google/login">>}`)
  - `{status, Code}` — return HTTP status (e.g., `{status, 401}`)
- `session_key` — session key for user data (default: `<<"oidcc_user">>`)
""".

-behaviour(nova_plugin).

-export([pre_request/4, post_request/4, plugin_info/0]).

-doc """
Let the request through when the session holds a user under `session_key`,
decoding it and setting it as `oidcc_user` on the request. The stored value
is decoded with `binary_to_term/2` in `safe` mode; a value that does not
decode is treated as no session.

Otherwise stop the request with the `on_unauthorized` action, either
`{redirect, Url}` or `{status, Code}`. The default is
`{redirect, <<"/auth/google/login">>}`.
""".
-spec pre_request(cowboy_req:req(), term(), map(), term()) ->
    {ok, cowboy_req:req(), term()}
    | {stop, {redirect, term()} | {status, term()}, cowboy_req:req(), term()}.
pre_request(Req, _Env, Options, State) ->
    SessionKey = maps:get(session_key, Options, <<"oidcc_user">>),
    case session_user(Req, SessionKey) of
        {ok, User} ->
            {ok, Req#{oidcc_user => User}, State};
        error ->
            OnUnauth = maps:get(on_unauthorized, Options, {redirect, <<"/auth/google/login">>}),
            case OnUnauth of
                {redirect, Url} ->
                    {stop, {redirect, Url}, Req, State};
                {status, Code} ->
                    {stop, {status, Code}, Req, State}
            end
    end.

-doc "No-op; returns the request unchanged.".
-spec post_request(cowboy_req:req(), term(), map(), term()) -> {ok, cowboy_req:req(), term()}.
post_request(Req, _Env, _Options, State) ->
    {ok, Req, State}.

-doc "Return the plugin metadata Nova shows for this plugin.".
-spec plugin_info() -> map().
plugin_info() ->
    #{
        title => <<"Nova OIDC Plugin">>,
        version => <<"0.1.0">>,
        url => <<"https://github.com/novaframework/nova_oidcc">>,
        authors => [<<"Nova Team">>],
        description => <<"Protects routes by requiring OIDC authentication">>,
        options => [
            {on_unauthorized, <<"Action when unauthenticated: {redirect, Url} | {status, Code}">>},
            {session_key, <<"Session key for user data (default: oidcc_user)">>}
        ]
    }.

session_user(Req, SessionKey) ->
    case nova_session:get(Req, SessionKey) of
        {ok, UserBin} ->
            try
                {ok, binary_to_term(UserBin, [safe])}
            catch
                error:badarg -> error
            end;
        {error, _} ->
            error
    end.
