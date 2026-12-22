# erf - A design-first Erlang REST Framework
[![erf ci](https://github.com/nomasystems/erf/actions/workflows/ci.yml/badge.svg)](https://github.com/nomasystems/erf/actions/workflows/ci.yml)
[![erf docs](https://github.com/nomasystems/erf/actions/workflows/docs.yml/badge.svg)](https://nomasystems.github.io/erf)

`erf` is a design-first Erlang REST framework. It provides an interface to spawn specification-driven HTTP servers with several automated features that aim to ease the development, operation and maintenance of design-first RESTful services. Its HTTP protocol features are provided as a wrapper of the [elli](https://github.com/elli-lib/elli) HTTP 1.1 server.

Requires Erlang/OTP 27 or later.

## What is design-first?

When following a code-first approach to develop APIs, the interface is produced as a result of the implementation and, therefore, client-side code, integration tests and other parts of the system that depend on the API behaviour, need to wait until the server-side work is done.

Design-first is an approach to API development that prioritises the design of the API before its implementation. The explicit contract produced in this design, which should be the result of an agreement between the stakeholders of the API, aims to reduce bottlenecks in the development process.

## How does `erf` help developing design-first RESTful services?

`erf` is an HTTP server framework that, taking an API design in the form of an specification file and a callback module as input, starts a server and dynamically generates code to efficiently type-check and route requests to callback functions. Its main goal is to provide a tool to REST API development in Erlang that reduces the development time by automating the implementation of boilerplate code that can be inferred from the API specification.

## Quickstart

1. Design your API using OpenAPI 3.0. For example: [users.openapi.json](examples/users/priv/users.openapi.json).

2. Add `erf` as a dependency in your `rebar3` project.
```erl
{deps, [
    {erf, {git, "git@github.com:nomasystems/erf.git", {branch, "main"}}}
]}.
```

3. Implement a callback module for your API. A hypothetical example for [users.openapi.json](examples/users/priv/users.openapi.json) would be [users_callback.erl](examples/users/src/users_callback.erl).
```erl
%% An <code>erf</code> callback for the users REST API.
-module(users_callback).

%%% EXTERNAL EXPORTS
-export([
    create_user/1,
    get_user/1,
    delete_user/1
]).

%%%-------------------------------------------------------
%%% EXTERNAL EXPORTS
%%%-------------------------------------------------------
create_user(#{body := Body} = _Request) ->
    Id = base64:encode(crypto:strong_rand_bytes(16)),
    ets:insert(users, {Id, Body#{<<"id">> => Id}}),
    {201, [], Body#{<<"id">> => Id}}.

get_user(#{path_parameters := PathParameters} = _Request) ->
    Id = proplists:get_value(<<"userId">>, PathParameters),
    case ets:lookup(users, Id) of
        [] ->
            {404, [], #{
                <<"message">> =>
                    <<"User ", Id/binary, " not found">>
            }};
        [{Id, User}] ->
            {200, [], User}
    end.

delete_user(#{path_parameters := PathParameters} = _Request) ->
    Id = proplists:get_value(<<"userId">>, PathParameters),
    case ets:lookup(users, Id) of
        [] ->
            {404, [], #{
                <<"message">> =>
                    <<"User ", Id/binary, " not found">>
            }};
        [_User] ->
            ets:delete(users, Id),
            {204, [], #{<<"id">> => Id}}
    end.
```

4. Start an `erf` instance using the [`erf:start_link/1`](https://nomasystems.github.io/erf/erf.html#start_link/1) function under the supervisor of your application. For example:
```erl
-module(users_sup).

%%% BEHAVIOURS
-behaviour(supervisor).

%%% START/STOP EXPORTS
-export([start_link/0]).

%%% INTERNAL EXPORTS
-export([init/1]).

%%%-------------------------------------------------------
%%% START/STOP EXPORTS
%%%-------------------------------------------------------
start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

%%%-------------------------------------------------------
%%% INTERNAL EXPORTS
%%%-------------------------------------------------------
init([]) ->
    % Users storage
    ets:new(users, [public, named_table]),
    UsersAPIConf = #{
        spec_path => <<"priv/users.openapi.json">>,
        callback => users_callback,
        preprocess_middlewares => [users_preprocess],
        postprocess_middlewares => [users_postprocess],
        error_formatter => problem_json,
        port => 8080
    },
    UsersChildSpec = {
        public_api_server,
        {erf, start_link, [UsersAPIConf]},
        permanent,
        5000,
        worker,
        [erf]
    },
    {ok, {{one_for_one, 5, 10}, [UsersChildSpec]}}.
```
Notice the configured preprocess and postprocess middlewares. They implement a basic authorization mechanism, short-circuiting the request and returning a 403 HTTP error code if the `X-API-KEY: api-key` header is missing, and they print in console the time in microseconds that authorized requests take to complete.

5. Start requesting your service.
```sh
$ curl -vvv 'localhost:8080/users' -H 'Content-Type: application/json' -H 'X-API-KEY: api-key' -d '{"username": "foo", "password": "foobar"}'
*   Trying 127.0.0.1:8080...
* Connected to localhost (127.0.0.1) port 8080 (#0)
> POST /users HTTP/1.1
> Host: localhost:8080
> User-Agent: curl/8.0.1
> Accept: */*
> Content-Type: application/json
> Content-Length: 44
>
< HTTP/1.1 201 Created
< connection: Keep-Alive
< content-length: 73
< content-type: application/json
<
* Connection #0 to host localhost left intact
{"id":"b7R7bJSbaTmoiWwecy2IwA==","password":"foobar","username":"foo"}
```

## `erf` configuration

`erf`'s main entry point (i.e., the `start_link/1` function) receives an API specification, a callback module and a set of optional values that enable its configuration.

The configuration is provided as map with the following type spec:
```erl
%%% erf.erl
-type conf() :: #{
    spec_path => path(),
    callback => module(),
    mounts => [mount()],
    port => inet:port_number(),
    name => atom(),
    spec_parser => module(),
    preprocess_middlewares => [module()],
    postprocess_middlewares => [module()],
    ssl => boolean(),
    certfile => binary(),
    keyfile => binary(),
    static_routes => [static_route()],
    swagger_ui => boolean(),
    error_formatter => undefined | false | problem_json | erf_error_formatter:t(),
    min_acceptors => pos_integer(),
    accept_timeout => pos_integer(),
    request_timeout => pos_integer(),
    header_timeout => pos_integer(),
    body_timeout => pos_integer(),
    max_body_size => pos_integer(),
    log_level => logger:level()
}.
```

A detailed description of each parameter can be found in the following list:
- `spec_path` : Path to API specification file.
- `callback`: Name of the callback module.
- `mounts`: List of API specifications to serve, each under its own base path. Takes precedence over `spec_path` and `callback` when not empty. Defaults to `[]`.
- `port`: Port the server will listen to. Defaults to `8080`.
- `name`: Name under which the server is registered. Defaults to `erf`.
- `spec_parser`: Name of the specification parser module. Defaults to `erf_parser_oas_3_0`.
- `preprocess_middlewares`: List of names of middlewares to be invoked before the request is forwarded to the callback. Defaults to `[]`.
- `postprocess_middlewares`: List of names of middlewares to be invoked after the response is returned by the callback. Defaults to `[]`.
- `ssl`: Boolean flag that enables/disables SSL. Defaults to `false`.
- `certfile`: Path to the SSL certificate file. Defaults to `undefined`.
- `keyfile`: Path to the SSL key file. Defaults to `undefined`.
- `static_routes`: List of routes that serve static files. Defaults to `[]`.
- `swagger_ui`: Boolean flag that enables/disables the Swagger UI. Defaults to `false`.
- `error_formatter`: How error responses are formatted: `undefined` (deprecated) for the behaviour `erf` had before this option existed, `false` for empty bodies, `problem_json` for [RFC 9457 bodies](#error-responses), or the name of a module implementing the `erf_error_formatter` behaviour. Defaults to `undefined`, which is deprecated and will be removed in a later version.
- `min_acceptors`: Minimum number of acceptor processes. Defaults to `20`.
- `accept_timeout`: Timeout in ms for accepting an incoming request. Defaults to `10000`.
- `request_timeout`: Timeout in ms for receiving more packets when waiting for the request line. Defaults to `60000`.
- `header_timeout`: Timeout in ms for receiving more packets when waiting for the headers. Defaults to `10000`.
- `body_timeout`: Timeout in ms for receiving more packets when waiting for the body. Defaults to `30000`.
- `max_body_size`: Maximum size in bytes for the body of allowed received messages. Defaults to `1024000`.
- `log_level`: Severity associated to logged messages. Defaults to `error`.

## Mounts

A single `erf` instance can serve several API specifications, each under its own base path. The type spec for a mount is the following:
```erl
%%% erf.erl
-type path() :: binary().
-type mount() :: #{
    base_path := path(),
    spec_path := path(),
    callback := module(),
    spec_parser => module(),
    error_formatter => undefined | false | problem_json | erf_error_formatter:t()
}.
```

- `base_path`: Path prefix the mount is served under. `<<>>` serves it from the root.
- `spec_path`: Path to the mount's API specification file.
- `callback`: Name of the mount's callback module.
- `spec_parser`: Name of the specification parser module. Defaults to the instance's `spec_parser`.
- `error_formatter`: How the mount formats its error responses. Defaults to the instance's `error_formatter`.

For example, [shop_sup.erl](examples/shop/src/shop_sup.erl) serves [orders.openapi.json](examples/shop/priv/orders.openapi.json) from the root and [catalog.openapi.json](examples/shop/priv/catalog.openapi.json) from `/catalog`:
```erl
ShopAPIConf = #{
    mounts => [
        #{
            base_path => <<>>,
            spec_path => <<"priv/orders.openapi.json">>,
            callback => shop_orders_callback
        },
        #{
            base_path => <<"/catalog">>,
            spec_path => <<"priv/catalog.openapi.json">>,
            callback => shop_catalog_callback
        }
    ],
    swagger_ui => true,
    error_formatter => problem_json,
    port => 8081,
    name => shop_api
}.
```

A `GET /catalog/products/42` request is validated against the `/products/{productId}` route of `catalog.openapi.json` and dispatched to `shop_catalog_callback`. The prefix is not stripped, so `path` and `route` keep describing the real URL. Mounts repeating a base path, or serving routes that can match the same request, are rejected when the instance starts.

Try it out by running `rebar3 as examples shell` from the root of this project.

## Callback modules & middlewares

`erf` dynamically generates a router that type check the received requests against the API specification. If the request passes the validation, it is deconstructed and passed to the middleware and callback modules. But, how do those middleware and callback modules must look like?

- **Preprocess middlewares** receive a request, do something with it (such as adding an entry to an access log) and return it for the next middleware or callback module to process it. This allows each preprocess middleware to modify the content of the request, updating any of its fields such as the `context` field, specifically dedicated to store contextual information middlewares might want to provide. Preprocess middlewares can short-circuit the processing flow, returning `{stop, Response}` or `{stop, Response, Request}` instead of just `Request`. The first of those alternatives prevents the following preprocess middlewares to execute, as well as the callback module, skipping directly to the postprocess middlewares. The second alternative response format does the same but allows to modify the request information.

- **Callback module**.
The router expects your callback module to export one function per operation defined in your API specification. It also expects each operation to include an `operationId` that, after being transformed to _snake_case_, will identify the function that is going to be called. Such function receives an `erf:request()` and must return an `erf:response()`.

- **Postprocess middlewares** can also update the request, like the preprocess middlewares, by returning a `{erf:response(), erf:request()}` tuple or just return a `erf:response()` and leave the received request intact. This middlewares cannot short-circuit the processing flow.

An example of an API specification and a supported callback can be seen in [Quickstart](#quickstart). Files `users_preprocess.erl` and `users_postprocess.erl` under `examples/users` exemplify how to use `erf` middlewares. Try out the example by running `rebar3 as examples shell` from the root of this project.

## Hot-configuration reloading

The design principles behind `erf` allow its instances to be reconfigured in runtime with no needed downtime. While not every configuration key is updatable once the server is started (e.g., the port), some interesting features of the framework can be updated on-the-fly.

The following type spec corresponds to the runtime configuration of an `erf` instance. At the same time, is the type spec of the second argument for the `erf:reload_conf/2` function.
```erl
%%% erf_conf.erl
-type t() :: #{
    callback => module(),
    log_level => logger:level(),
    mounts => [erf:mount()],
    preprocess_middlewares => [module()],
    postprocess_middlewares => [module()],
    route_patterns => erf:route_patterns(), % not manually updatable
    router => erl_syntax:syntaxTree(), % not manually updatable
    router_mod => module(), % not manually updatable
    spec_path => erf:path(),
    spec_parser => module(),
    static_routes => [erf:static_route()],
    swagger_ui => boolean(),
    error_formatter => undefined | false | problem_json | erf_error_formatter:t(),
    error_formatters => #{erf:path() => undefined | false | erf_error_formatter:t()} % not manually updatable
}.
```
> __NOTE:__ the `route_patterns`, `router`, `router_mod` and `error_formatters` keys are not updatable as they are automatically computed when new configuration is provided.

A reload with `spec_path` and `callback` replaces the [mounts](#mounts) of an instance, and one with `mounts` replaces them too. When both come in the same reload, `mounts` takes precedence. `spec_path` and `callback` must be given together.

## Static routes

As shown in [`erf` configuration](#erf-configuration), the server supports routes that serve static files. The type spec for static routes is the following:
```erl
%%% erf.erl
-type static_dir() :: {dir, binary()}.
-type static_file() :: {file, binary()}.
-type static_route() :: {Path :: path(), Resource :: static_file() | static_dir()}.
```

This feature enables `erf` to serve a [Swagger UI](https://github.com/swagger-api/swagger-ui) version with your API specification. Just set the `swagger_ui` flag to `true` and open your web browser in the server host under the `/swagger` path. Each [mount](#mounts) gets its own UI under its base path.

## Error responses

The error responses `erf` produces on its own are the `400` of a request that fails schema validation or whose body cannot be read, the `404` of an unknown route and the `405` of a method the specification does not define. The `error_formatter` option chooses what those responses carry. Whatever the option, a `405` always carries an `allow` header with the methods the specification defines for that path, as [RFC 9110](https://www.rfc-editor.org/rfc/rfc9110#name-405-method-not-allowed) requires. If a formatter answers the `405` with its own headers, `erf` adds `allow` unless the formatter already set it; if the formatter changes the status, `erf` leaves its response as is.

With `error_formatter => undefined`, the default, `erf` keeps the behaviour it had before this option existed, apart from the `allow` header: they have an empty body, except the `400` of a body that cannot be read, which has the content type `application/json` and the body `{"title":"Bad Request","status":400,"detail":"Failed to read request"}`. With `error_formatter => false`, all of them have an empty body. `undefined` is deprecated and will be removed in a later version, so set `error_formatter` explicitly. While the instance-level value is `undefined`, `erf` logs a warning at startup and on each `reload_conf/2`.

With `error_formatter => problem_json`, they have the content type `application/problem+json`, in the format [RFC 9457](https://www.rfc-editor.org/rfc/rfc9457) defines:

```json
{
  "type": "about:blank",
  "title": "Bad Request",
  "status": 400,
  "detail": "Query parameter \"page\" failed schema validation"
}
```

For a failed validation the `detail` names the part of the request that failed: the body, or a path, query or header parameter. It never holds a value the caller sent.

With `error_formatter => Module`, the responses are whatever that module returns. The module implements the `erf_error_formatter` behaviour:

```erl
%%% erf_error_formatter.erl
-type error() ::
    {validation_failed, Reason :: term(), Source :: source() | undefined}
    | unreadable_body
    | route_not_found
    | {method_not_allowed, Methods :: [erf:method()]}.
-type source() :: body | {erf_parser:parameter_type(), Name :: binary()}.

-callback format(Error) -> Result when
    Error :: error(),
    Result :: erf:response() | default.
```

Returning `default` leaves that error to `erf`, which answers it with an empty body, so a formatter only has to handle the errors it cares about.

Each [mount](#mounts) can set its own `error_formatter`, which covers the errors of its own routes, including the `400` of a body that cannot be read. The `404` of an unknown route happens before any mount is picked, so it uses the instance-level one.

`erf` checks at startup and on `reload_conf/2` that every formatter is a loadable module exporting `format/1`, and fails with `{error, {invalid_error_formatter, Module}}` otherwise. If a formatter crashes while formatting an error, `erf` logs it and answers that error with an empty body and its usual status.

For `validation_failed`, `Source` is the part of the request the failing condition covers, or `undefined` when `erf` cannot tell which one it was, and `Reason` the term `ndto_validation:'andalso'/1` returned, for a formatter that wants more detail than the source. `erf_error_formatter_problem_json` implements the behaviour and is what `problem_json` selects.

## Troubleshooting

Diagnosing the cause of a `400 Bad Request error` for a specific request can become challenging due to the automated generation of the router's source code. To simplify the process of analyzing this generated code, `erf` provides the `get_router/1` function. This function offers the router's source code in binary form, allowing you to conveniently manipulate it using the most suitable handler for your particular use case, whether it's printing the code to a file or using `io` operations.

## Specification constraints

### OAS 3.0
- Path parameters MUST be of type `string`. You can use the `pattern` keyword to refine your type spec.
- Query parameters MAY be of type `string`, `integer`, `number`, or `array`. If the type is `array`, it MUST use `style:form` and `explode:true`.

## Contributing

We :heart: contributions! Please feel free to submit issues, create pull requests or just spread the word about `erf` in the open-source community. Don't forget to check out our [contribution guidelines](CONTRIBUTING.md) to ensure smooth collaboration! :rocket:

## Support

If you need help or have any questions, please don't hesitate to open an issue or contact the maintainers directly.

## License

`erf` is released under the Apache 2.0 License. For more information, please see the [LICENSE](LICENSE) file.

### Additional Licenses

This project uses OpenAPI specification (OAS) schemas and examples, which are licensed under the Apache 2.0 license. See the associated [LICENSE](priv/oas/LICENSE) file for more information.

Additionally, it allows for `swagger-ui` hosting, which is licensed under the Apache 2.0 license. For more details, please refer to the associated [LICENSE](priv/swagger-ui/LICENSE) file.
