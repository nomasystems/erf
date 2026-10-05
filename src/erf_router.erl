%%% Copyright 2023 Nomasystems, S.L. http://www.nomasystems.com
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License

%% <code>erf</code>'s router module.
-module(erf_router).

%%% INCLUDE FILES
-include("erf_generator.hrl").
-include_lib("kernel/include/logger.hrl").

%%% EXTERNAL EXPORTS
-export([
    generate/2,
    load/1,
    handle/2,
    error_response/2,
    validation_error_response/3
]).

-ignore_xref([
    error_response/2,
    validation_error_response/3
]).

%%% TYPES
-type t() :: erl_syntax:syntaxTree().
-type callback() :: module().
-type callback_spec() :: callback() | #{erf:path() => callback()}.
-type generator_opts() :: #{
    callback := callback_spec(),
    static_routes := [erf:static_route()],
    error_formatter => undefined | false | erf_error_formatter:t(),
    error_formatters => #{erf:path() => undefined | false | erf_error_formatter:t()}
}.

%%%-----------------------------------------------------------------------------
%%% EXTERNAL EXPORTS
%%%-----------------------------------------------------------------------------
-spec generate(API, Opts) -> Result when
    API :: erf:api(),
    Opts :: generator_opts(),
    Result :: {Mod, Router},
    Mod :: module(),
    Router :: t().
%% @doc Generates an Erlang Syntax Tree of a router module from an API AST.
generate(API, Opts) ->
    ModuleName = erlang:binary_to_atom(
        erf_util:to_snake_case(
            <<(maps:get(name, API))/binary, "_router">>
        )
    ),
    ModuleHeader = erl_syntax:comment(?COPYRIGHT ++ [?NOTE]),
    ModuleAttr = erl_syntax:attribute(erl_syntax:atom(module), [erl_syntax:atom(ModuleName)]),
    ExportHeader = erl_syntax:comment([?EXPORTS_HEADER]),
    ExportAttr = erl_syntax:attribute(erl_syntax:atom(export), [
        erl_syntax:list([
            erl_syntax:arity_qualifier(erl_syntax:atom(handle), erl_syntax:integer(1))
        ])
    ]),
    ExportHeader2 = erl_syntax:comment([?CLINE, ?EXPORTS_HEADER, ?CLINE]),

    HandleFun = handle_ast(API, Opts),

    Router = erl_syntax:form_list(
        lists:append([
            [
                erl_syntax:set_precomments(
                    ModuleAttr,
                    [ModuleHeader]
                ),
                erl_syntax:set_precomments(
                    ExportAttr,
                    [ExportHeader]
                ),
                erl_syntax:set_precomments(
                    HandleFun,
                    [ExportHeader2]
                )
            ]
        ])
    ),
    {ModuleName, Router}.

-spec load(Router) -> Result when
    Router :: t(),
    Result :: ok | {ok, Warnings} | error | {error, {Errors, Warnings}},
    Errors :: [term()],
    Warnings :: [term()].
%% @doc Loads a router module into the Erlang Runtime System.
load(Router) ->
    Forms = erl_syntax:revert_forms(Router),
    case compile:forms(Forms, []) of
        {ok, ModuleName, Bin} when is_atom(ModuleName) andalso is_binary(Bin) ->
            case load_binary(ModuleName, Bin) of
                ok ->
                    ok;
                {error, What} ->
                    {error, {[What], []}}
            end;
        {ok, ModuleName, Bin, Warnings} when is_atom(ModuleName) andalso is_binary(Bin) ->
            case load_binary(ModuleName, Bin) of
                ok ->
                    {ok, Warnings};
                {error, What} ->
                    {error, {[What], Warnings}}
            end;
        {error, Errors, Warnings} ->
            {error, {Errors, Warnings}};
        error ->
            error
    end.

-spec handle(Name, Request) -> Result when
    Name :: atom(),
    Request :: erf:request(),
    Result :: erf:response().
%% @doc Handles an HTTP request.
handle(Name, RawRequest) ->
    {ok, PreProcessMiddlewares} = erf_conf:preprocess_middlewares(Name),
    {ok, RouterMod} = erf_conf:router_mod(Name),
    {ok, PostProcessMiddlewares} = erf_conf:postprocess_middlewares(Name),
    {InitialResponse, InitialRequest} =
        case preprocess(RawRequest) of
            {ok, Request} ->
                case apply_preprocess_middlewares(Request, PreProcessMiddlewares) of
                    {stop, PreprocessResponse, PreprocessRequest} ->
                        {PreprocessResponse, PreprocessRequest};
                    PreprocessRequest ->
                        {RouterMod:handle(PreprocessRequest), PreprocessRequest}
                end;
            {error, _Reason} ->
                {ok, ErrorFormatter} = erf_conf:error_formatter(
                    Name, maps:get(path, RawRequest, [])
                ),
                {error_response(ErrorFormatter, unreadable_body), RawRequest}
        end,
    Response = apply_postprocess_middlewares(
        InitialRequest, InitialResponse, PostProcessMiddlewares
    ),
    postprocess(InitialRequest, Response).

-spec error_response(ErrorFormatter, Error) -> Response when
    ErrorFormatter :: undefined | false | erf_error_formatter:t(),
    Error :: erf_error_formatter:error(),
    Response :: erf:response().
%% @doc Builds the response for an error, asking the configured formatter and falling back to
%% an empty body when there is none, it returns <code>default</code> or it crashes.
error_response(undefined, unreadable_body) ->
    ErrorBody = #{
        <<"title">> => <<"Bad Request">>,
        <<"status">> => 400,
        <<"detail">> => <<"Failed to read request">>
    },
    {400, [{<<"content-type">>, <<"application/json">>}], ErrorBody};
error_response(ErrorFormatter, Error) when
    ErrorFormatter =:= undefined; ErrorFormatter =:= false
->
    {status(Error), headers(Error), undefined};
error_response(ErrorFormatter, Error) ->
    Status = status(Error),
    EmptyResponse = {Status, headers(Error), undefined},
    try ErrorFormatter:format(Error) of
        default ->
            EmptyResponse;
        Response ->
            IsValidResponse =
                case Response of
                    {ResponseStatus, Headers, _Body} when
                        is_integer(ResponseStatus),
                        ResponseStatus >= 100,
                        ResponseStatus =< 599,
                        is_list(Headers)
                    ->
                        lists:all(fun is_header/1, Headers);
                    _InvalidResponse ->
                        false
                end,
            case {IsValidResponse, Response} of
                {true, {Status, ResponseHeaders, Body}} ->
                    MissingHeaders = [
                        {Name, Value}
                     || {Name, Value} <- headers(Error),
                        not lists:any(
                            fun({ResponseName, _ResponseValue}) ->
                                string:casefold(ResponseName) =:= Name
                            end,
                            ResponseHeaders
                        )
                    ],
                    {Status, ResponseHeaders ++ MissingHeaders, Body};
                {true, _OtherStatusResponse} ->
                    Response;
                {false, _Response} ->
                    ?LOG_ERROR(
                        "[erf] Error formatter ~p returned an invalid response: ~p",
                        [ErrorFormatter, Response]
                    ),
                    EmptyResponse
            end
    catch
        Class:Reason:Stacktrace ->
            ?LOG_ERROR(
                "[erf] Error formatter ~p crashed: ~p:~p~n~p",
                [ErrorFormatter, Class, Reason, Stacktrace]
            ),
            EmptyResponse
    end.

-spec validation_error_response(ErrorFormatter, Reason, Sources) -> Response when
    ErrorFormatter :: undefined | false | erf_error_formatter:t(),
    Reason :: term(),
    Sources :: tuple(),
    Response :: erf:response().
%% @doc Builds the response for a failed validation, resolving which part of the request the
%% failing condition covers before handing the error to the formatter.
validation_error_response(ErrorFormatter, Reason, Sources) ->
    error_response(ErrorFormatter, {validation_failed, Reason, source(Reason, Sources)}).

%%%-----------------------------------------------------------------------------
%%% INTERNAL FUNCTIONS
%%%-----------------------------------------------------------------------------

-spec apply_preprocess_middlewares(Request, Middlewares) -> Result when
    Request :: erf:request(),
    Middlewares :: [erf_preprocess_middleware:t()],
    Result :: erf:request() | {stop, erf:response(), erf:request()} | {stop, erf:response()}.
apply_preprocess_middlewares(Request, []) ->
    Request;
apply_preprocess_middlewares(RawRequest, [Middleware | Rest]) ->
    case Middleware:preprocess(RawRequest) of
        {stop, Response} ->
            {stop, Response, RawRequest};
        {stop, Response, Request} ->
            {stop, Response, Request};
        Request ->
            apply_preprocess_middlewares(Request, Rest)
    end.

-spec apply_postprocess_middlewares(Request, Response, Middlewares) -> Result when
    Request :: erf:request(),
    Response :: erf:response(),
    Middlewares :: [erf_postprocess_middleware:t()],
    Result :: erf:response().
apply_postprocess_middlewares(_Request, Response, []) ->
    Response;
apply_postprocess_middlewares(Request, RawResponse, [Middleware | Rest]) ->
    case Middleware:postprocess(Request, RawResponse) of
        {Response, NewRequest} ->
            apply_postprocess_middlewares(NewRequest, Response, Rest);
        Response ->
            apply_postprocess_middlewares(Request, Response, Rest)
    end.

-spec headers(Error) -> Headers when
    Error :: erf_error_formatter:error(),
    Headers :: [erf:header()].
headers({method_not_allowed, Methods}) ->
    Allow = lists:join(<<", ">>, [string:uppercase(erlang:atom_to_binary(M)) || M <- Methods]),
    [{<<"allow">>, erlang:iolist_to_binary(Allow)}];
headers(_Error) ->
    [].

-spec status(Error) -> Status when
    Error :: erf_error_formatter:error(),
    Status :: pos_integer().
status({validation_failed, _Reason, _Source}) ->
    400;
status(unreadable_body) ->
    400;
status(route_not_found) ->
    404;
status({method_not_allowed, _Methods}) ->
    405.

-spec is_header(Header) -> Result when
    Header :: term(),
    Result :: boolean().
is_header({Name, Value}) when is_binary(Name), is_binary(Value) ->
    true;
is_header(_Header) ->
    false.

-spec source(Reason, Sources) -> Source when
    Reason :: term(),
    Sources :: tuple(),
    Source :: erf_error_formatter:source() | undefined.
source({_RawReason, Index}, Sources) when is_integer(Index), is_tuple(Sources) ->
    source_at(erlang:tuple_size(Sources) - Index, Sources);
source(_Reason, _Sources) ->
    undefined.

-spec source_at(Position, Sources) -> Source when
    Position :: integer(),
    Sources :: tuple(),
    Source :: erf_error_formatter:source() | undefined.
source_at(Position, Sources) when Position >= 1, Position =< tuple_size(Sources) ->
    erlang:element(Position, Sources);
source_at(_Position, _Sources) ->
    undefined.

-spec handle_ast(API, Opts) -> Result when
    API :: erf:api(),
    Opts :: generator_opts(),
    Result :: t().
handle_ast(API, #{callback := Callback} = Opts) ->
    RESTClauses = lists:flatmap(
        fun(Endpoint) ->
            RawPath = lists:filter(
                fun
                    (<<>>) ->
                        false;
                    (_Part) ->
                        true
                end,
                binary:split(maps:get(path, Endpoint), [<<"/">>], [global])
            ),
            Path = erl_syntax:list(
                lists:map(
                    fun
                        (<<${, Rest/binary>>) ->
                            ParameterName = erf_util:to_pascal_case(
                                string:trim(Rest, trailing, [$}])
                            ),
                            erl_syntax:variable(erlang:binary_to_atom(ParameterName));
                        (Segment) ->
                            erl_syntax:binary([
                                erl_syntax:binary_field(
                                    erl_syntax:string(erlang:binary_to_list(Segment))
                                )
                            ])
                    end,
                    RawPath
                )
            ),
            EndpointParameters = maps:get(parameters, Endpoint),
            EndpointCallback = resolve_callback(
                Callback, maps:get(base_path, Endpoint, <<>>)
            ),
            EndpointErrorFormatter = resolve_error_formatter(Opts, Endpoint),
            AllowedMethods = lists:map(
                fun(Operation) ->
                    Method = erl_syntax:atom(
                        maps:get(method, Operation)
                    ),
                    OperationParameters = maps:get(parameters, Operation),
                    Parameters = EndpointParameters ++ OperationParameters,
                    PathParameters = lists:filter(
                        fun(Parameter) ->
                            maps:get(type, Parameter) =:= path
                        end,
                        Parameters
                    ),
                    Request = maps:get(request, Operation),

                    PathParametersAST = erl_syntax:list(
                        lists:map(
                            fun(Parameter) ->
                                ParameterName = maps:get(name, Parameter),
                                erl_syntax:tuple([
                                    erl_syntax:binary([
                                        erl_syntax:binary_field(
                                            erl_syntax:string(erlang:binary_to_list(ParameterName))
                                        )
                                    ]),
                                    erl_syntax:variable(
                                        erlang:binary_to_atom(
                                            erf_util:to_pascal_case(ParameterName)
                                        )
                                    )
                                ])
                            end,
                            PathParameters
                        )
                    ),
                    {IsValidRequestAST, SourcesAST} = is_valid_request(
                        Parameters,
                        Request
                    ),

                    erl_syntax:clause(
                        [
                            erl_syntax:match_expr(
                                erl_syntax:variable('Request'),
                                erl_syntax:map_expr(
                                    none,
                                    [
                                        erl_syntax:map_field_exact(
                                            erl_syntax:atom(path),
                                            Path
                                        ),
                                        erl_syntax:map_field_exact(
                                            erl_syntax:atom(method),
                                            Method
                                        ),
                                        erl_syntax:map_field_exact(
                                            erl_syntax:atom(query_parameters),
                                            erl_syntax:variable('QueryParameters')
                                        ),
                                        erl_syntax:map_field_exact(
                                            erl_syntax:atom(body),
                                            erl_syntax:variable('Body')
                                        ),
                                        erl_syntax:map_field_exact(
                                            erl_syntax:atom(headers),
                                            erl_syntax:variable('Headers')
                                        )
                                    ]
                                )
                            )
                        ],
                        none,
                        [
                            erl_syntax:match_expr(
                                erl_syntax:variable('PathParameters'),
                                PathParametersAST
                            ),
                            erl_syntax:match_expr(
                                erl_syntax:variable('IsValidRequest'),
                                IsValidRequestAST
                            ),
                            erl_syntax:case_expr(
                                erl_syntax:variable('IsValidRequest'),
                                [
                                    erl_syntax:clause(
                                        [erl_syntax:atom(true)],
                                        none,
                                        [
                                            erl_syntax:application(
                                                erl_syntax:atom(EndpointCallback),
                                                erl_syntax:atom(
                                                    erlang:binary_to_atom(
                                                        erf_util:to_snake_case(
                                                            maps:get(id, Operation)
                                                        ),
                                                        utf8
                                                    )
                                                ),
                                                [
                                                    erl_syntax:map_expr(
                                                        erl_syntax:variable('Request'),
                                                        [
                                                            erl_syntax:map_field_assoc(
                                                                erl_syntax:atom('path_parameters'),
                                                                erl_syntax:variable(
                                                                    'PathParameters'
                                                                )
                                                            )
                                                        ]
                                                    )
                                                ]
                                            )
                                        ]
                                    ),
                                    bad_request_clause(EndpointErrorFormatter, SourcesAST)
                                ]
                            )
                        ]
                    )
                end,
                maps:get(operations, Endpoint, [])
            ),
            NotAllowedMethod =
                erl_syntax:clause(
                    [
                        erl_syntax:match_expr(
                            erl_syntax:variable('Request'),
                            erl_syntax:map_expr(
                                none,
                                [
                                    erl_syntax:map_field_exact(
                                        erl_syntax:atom(path),
                                        Path
                                    ),
                                    erl_syntax:map_field_exact(
                                        erl_syntax:atom(method),
                                        erl_syntax:variable('_Method')
                                    )
                                ]
                            )
                        )
                    ],
                    none,
                    [
                        error_response_ast(
                            EndpointErrorFormatter,
                            {method_not_allowed, [
                                maps:get(method, Operation)
                             || Operation <- maps:get(operations, Endpoint, [])
                            ]}
                        )
                    ]
                ),

            AllowedMethods ++ [NotAllowedMethod]
        end,
        maps:get(endpoints, API, [])
    ),
    StaticRoutes = maps:get(static_routes, Opts, []),
    StaticClauses =
        lists:map(
            fun({Path, Resource}) ->
                PathSegments = lists:filter(
                    fun
                        (<<>>) ->
                            false;
                        (_Part) ->
                            true
                    end,
                    binary:split(Path, [<<"/">>], [global])
                ),
                {PatternPathAST, FilePathAST} =
                    case Resource of
                        {file, File} ->
                            PatternPath =
                                erl_syntax:list(
                                    lists:map(
                                        fun(Segment) ->
                                            erl_syntax:binary([
                                                erl_syntax:binary_field(
                                                    erl_syntax:string(
                                                        erlang:binary_to_list(Segment)
                                                    )
                                                )
                                            ])
                                        end,
                                        PathSegments
                                    )
                                ),
                            FilePath =
                                erl_syntax:binary([
                                    erl_syntax:binary_field(
                                        erl_syntax:string(erlang:binary_to_list(File))
                                    )
                                ]),
                            {PatternPath, FilePath};
                        {dir, Dir} ->
                            PatternPath =
                                erl_syntax:list(
                                    lists:map(
                                        fun(Segment) ->
                                            erl_syntax:binary([
                                                erl_syntax:binary_field(
                                                    erl_syntax:string(
                                                        erlang:binary_to_list(Segment)
                                                    )
                                                )
                                            ])
                                        end,
                                        PathSegments
                                    ),
                                    erl_syntax:variable('Resource')
                                ),
                            GetFile =
                                erl_syntax:application(
                                    erl_syntax:atom(filename),
                                    erl_syntax:atom(join),
                                    [
                                        erl_syntax:list(
                                            [
                                                erl_syntax:binary([
                                                    erl_syntax:binary_field(
                                                        erl_syntax:string(
                                                            erlang:binary_to_list(Dir)
                                                        )
                                                    )
                                                ])
                                            ],
                                            erl_syntax:variable('Resource')
                                        )
                                    ]
                                ),
                            {PatternPath, GetFile}
                    end,
                erl_syntax:clause(
                    [
                        erl_syntax:map_expr(
                            none,
                            [
                                erl_syntax:map_field_exact(
                                    erl_syntax:atom(path),
                                    PatternPathAST
                                ),
                                erl_syntax:map_field_exact(
                                    erl_syntax:atom(method),
                                    erl_syntax:atom(get)
                                ),
                                erl_syntax:map_field_exact(
                                    erl_syntax:atom(query_parameters),
                                    erl_syntax:variable('_QueryParameters')
                                ),
                                erl_syntax:map_field_exact(
                                    erl_syntax:atom(headers),
                                    erl_syntax:variable('_Headers')
                                ),
                                erl_syntax:map_field_exact(
                                    erl_syntax:atom(body),
                                    erl_syntax:variable('_Body')
                                ),
                                erl_syntax:map_field_exact(
                                    erl_syntax:atom(peer),
                                    erl_syntax:variable('_Peer')
                                )
                            ]
                        )
                    ],
                    none,
                    [
                        erl_syntax:match_expr(
                            erl_syntax:variable('File'),
                            FilePathAST
                        ),
                        erl_syntax:tuple([
                            erl_syntax:integer(200),
                            erl_syntax:list([
                                erl_syntax:tuple([
                                    erl_syntax:binary([
                                        erl_syntax:binary_field(
                                            erl_syntax:string("content-type")
                                        )
                                    ]),
                                    erl_syntax:application(
                                        erl_syntax:atom(erf_static),
                                        erl_syntax:atom(mime_type),
                                        [
                                            erl_syntax:application(
                                                erl_syntax:atom(filename),
                                                erl_syntax:atom(extension),
                                                [erl_syntax:variable('File')]
                                            )
                                        ]
                                    )
                                ])
                            ]),
                            erl_syntax:tuple([erl_syntax:atom(file), erl_syntax:variable('File')])
                        ])
                    ]
                )
            end,
            StaticRoutes
        ),
    NotFoundClause =
        erl_syntax:clause(
            [
                erl_syntax:variable('_Req')
            ],
            none,
            [
                error_response_ast(maps:get(error_formatter, Opts, undefined), route_not_found)
            ]
        ),
    erl_syntax:function(
        erl_syntax:atom(handle),
        RESTClauses ++ StaticClauses ++ [NotFoundClause]
    ).

-spec resolve_callback(CallbackSpec, BasePath) -> Callback when
    CallbackSpec :: callback_spec(),
    BasePath :: erf:path(),
    Callback :: callback().
resolve_callback(Callback, _BasePath) when is_atom(Callback) ->
    Callback;
resolve_callback(CallbacksByBasePath, BasePath) when is_map(CallbacksByBasePath) ->
    maps:get(BasePath, CallbacksByBasePath).

-spec resolve_error_formatter(Opts, Endpoint) -> ErrorFormatter when
    Opts :: generator_opts(),
    Endpoint :: erf_parser:endpoint(),
    ErrorFormatter :: undefined | false | erf_error_formatter:t().
resolve_error_formatter(Opts, Endpoint) ->
    ErrorFormatters = maps:get(error_formatters, Opts, #{}),
    BasePath = maps:get(base_path, Endpoint, <<>>),
    maps:get(BasePath, ErrorFormatters, maps:get(error_formatter, Opts, undefined)).

-spec bad_request_clause(ErrorFormatter, Sources) -> Clause when
    ErrorFormatter :: undefined | false | erf_error_formatter:t(),
    Sources :: erl_syntax:syntaxTree(),
    Clause :: erl_syntax:syntaxTree().
bad_request_clause(ErrorFormatter, _Sources) when
    ErrorFormatter =:= undefined; ErrorFormatter =:= false
->
    erl_syntax:clause(
        [erl_syntax:tuple([erl_syntax:atom(false), erl_syntax:variable('_Reason')])],
        none,
        [empty_response_ast(400)]
    );
bad_request_clause(ErrorFormatter, Sources) ->
    erl_syntax:clause(
        [erl_syntax:tuple([erl_syntax:atom(false), erl_syntax:variable('Reason')])],
        none,
        [
            erl_syntax:application(
                erl_syntax:atom(?MODULE),
                erl_syntax:atom(validation_error_response),
                [erl_syntax:atom(ErrorFormatter), erl_syntax:variable('Reason'), Sources]
            )
        ]
    ).

-spec error_response_ast(ErrorFormatter, Error) -> ResponseAST when
    ErrorFormatter :: undefined | false | erf_error_formatter:t(),
    Error :: erf_error_formatter:error(),
    ResponseAST :: erl_syntax:syntaxTree().
error_response_ast(ErrorFormatter, Error) when
    ErrorFormatter =:= undefined; ErrorFormatter =:= false
->
    abstract(error_response(ErrorFormatter, Error));
error_response_ast(ErrorFormatter, Error) ->
    erl_syntax:application(
        erl_syntax:atom(?MODULE),
        erl_syntax:atom(error_response),
        [erl_syntax:atom(ErrorFormatter), abstract(Error)]
    ).

-spec abstract(Term) -> AST when
    Term :: term(),
    AST :: erl_syntax:syntaxTree().
abstract(Binary) when is_binary(Binary) ->
    erl_syntax:binary([
        erl_syntax:binary_field(erl_syntax:string(erlang:binary_to_list(Binary)))
    ]);
abstract(Tuple) when is_tuple(Tuple) ->
    erl_syntax:tuple([abstract(Element) || Element <- erlang:tuple_to_list(Tuple)]);
abstract([_ | _] = List) ->
    erl_syntax:list([abstract(Element) || Element <- List]);
abstract(Term) ->
    erl_syntax:abstract(Term).

-spec empty_response_ast(Status) -> ResponseAST when
    Status :: pos_integer(),
    ResponseAST :: erl_syntax:syntaxTree().
empty_response_ast(Status) ->
    erl_syntax:tuple([
        erl_syntax:integer(Status), erl_syntax:list([]), erl_syntax:atom(undefined)
    ]).

-spec is_valid_request(Parameters, Request) -> Result when
    Parameters :: [erf_parser:parameter()],
    Request :: erf_parser:request(),
    Result :: {IsValidRequest, Sources},
    IsValidRequest :: erl_syntax:syntaxTree(),
    Sources :: erl_syntax:syntaxTree().
is_valid_request(RawParameters, Request) ->
    RawRequestBody = maps:get(body, Request),
    RequestBodyRef = maps:get(ref, RawRequestBody),
    RequestBodyModule =
        erlang:binary_to_atom(erf_util:to_snake_case(RequestBodyRef)),
    RequestBodyIsValid =
        erl_syntax:application(
            erl_syntax:atom(RequestBodyModule),
            erl_syntax:atom(is_valid),
            [erl_syntax:variable('Body')]
        ),
    RequestBody =
        case maps:get(required, RawRequestBody) of
            true ->
                RequestBodyIsValid;
            false ->
                erl_syntax:infix_expr(
                    erl_syntax:infix_expr(
                        erl_syntax:variable('Body'),
                        erl_syntax:operator('=:='),
                        erl_syntax:atom(undefined)
                    ),
                    erl_syntax:operator('orelse'),
                    RequestBodyIsValid
                )
        end,
    FilteredParameters =
        lists:filtermap(
            fun(Parameter) ->
                ParameterModule = erlang:binary_to_atom(maps:get(ref, Parameter)),
                ParameterName = maps:get(name, Parameter),
                ParameterType = maps:get(type, Parameter),
                ParameterSchema = maps:get(schema, Parameter, undefined),
                case ParameterType of
                    header ->
                        GetParameter =
                            erl_syntax:application(
                                erl_syntax:atom(proplists),
                                erl_syntax:atom(get_value),
                                [
                                    erl_syntax:binary([
                                        erl_syntax:binary_field(
                                            erl_syntax:string(
                                                erlang:binary_to_list(ParameterName)
                                            )
                                        )
                                    ]),
                                    erl_syntax:variable('Headers')
                                ]
                            ),
                        ParameterRequired = maps:get(required, Parameter),
                        {true, #{
                            module => ParameterModule,
                            get => GetParameter,
                            required => ParameterRequired,
                            source => {header, ParameterName}
                        }};
                    cookie ->
                        %% TODO: implement
                        false;
                    path ->
                        GetParameter =
                            erl_syntax:variable(
                                erlang:binary_to_atom(
                                    erf_util:to_pascal_case(ParameterName)
                                )
                            ),
                        {true, #{
                            module => ParameterModule,
                            get => GetParameter,
                            required => true,
                            source => {path, ParameterName}
                        }};
                    query ->
                        ParameterSchemaType =
                            case ParameterSchema of
                                undefined ->
                                    <<"string">>;
                                _ ->
                                    maps:get(<<"type">>, ParameterSchema, <<"string">>)
                            end,
                        ParameterNameAST = erl_syntax:binary([
                            erl_syntax:binary_field(
                                erl_syntax:string(erlang:binary_to_list(ParameterName))
                            )
                        ]),
                        {GetParameter, ParameterValue} =
                            case ParameterSchemaType of
                                <<"array">> ->
                                    ItemsType = maps:get(
                                        <<"type">>,
                                        maps:get(<<"items">>, ParameterSchema, #{}),
                                        <<"string">>
                                    ),
                                    RawValues = erl_syntax:application(
                                        erl_syntax:atom(proplists),
                                        erl_syntax:atom(get_all_values),
                                        [ParameterNameAST, erl_syntax:variable('QueryParameters')]
                                    ),
                                    RawItem = erl_syntax:variable('X'),
                                    Values =
                                        case query_param_value(ItemsType, RawItem) of
                                            RawItem ->
                                                RawValues;
                                            ConvertedItem ->
                                                erl_syntax:list_comp(ConvertedItem, [
                                                    erl_syntax:generator(RawItem, RawValues)
                                                ])
                                        end,
                                    {RawValues, Values};
                                _ ->
                                    RawValue = erl_syntax:application(
                                        erl_syntax:atom(proplists),
                                        erl_syntax:atom(get_value),
                                        [ParameterNameAST, erl_syntax:variable('QueryParameters')]
                                    ),
                                    {RawValue, query_param_value(ParameterSchemaType, RawValue)}
                            end,
                        ParameterRequired = maps:get(required, Parameter),
                        {true, #{
                            module => ParameterModule,
                            get => GetParameter,
                            value => ParameterValue,
                            required => ParameterRequired,
                            source => {query, ParameterName}
                        }}
                end
            end,
            RawParameters
        ),
    Parameters =
        lists:map(
            fun(
                #{
                    module := ParameterModule,
                    get := GetParameter,
                    required := ParameterRequired
                } = Parameter
            ) ->
                ParameterValue = maps:get(value, Parameter, GetParameter),
                IsValidParameter =
                    erl_syntax:application(
                        erl_syntax:atom(ParameterModule),
                        erl_syntax:atom(is_valid),
                        [ParameterValue]
                    ),
                OptionalParameter =
                    erl_syntax:infix_expr(
                        GetParameter,
                        erl_syntax:operator('=:='),
                        erl_syntax:atom(undefined)
                    ),
                case ParameterRequired of
                    true ->
                        IsValidParameter;
                    false ->
                        erl_syntax:infix_expr(
                            OptionalParameter,
                            erl_syntax:operator('orelse'),
                            IsValidParameter
                        )
                end
            end,
            FilteredParameters
        ),
    IsValidRequest =
        erl_syntax:application(
            erl_syntax:atom('ndto_validation'),
            erl_syntax:atom('andalso'),
            [
                erl_syntax:list([
                    erl_syntax:tuple([
                        erl_syntax:fun_expr([
                            erl_syntax:clause(
                                none,
                                [Condition]
                            )
                        ]),
                        erl_syntax:list([])
                    ])
                 || Condition <- [RequestBody | Parameters]
                ])
            ]
        ),
    Sources = abstract(
        erlang:list_to_tuple([body | [maps:get(source, P) || P <- FilteredParameters]])
    ),
    {IsValidRequest, Sources}.

-spec query_param_value(Type, Value) -> ParamValue when
    Type :: binary(),
    Value :: erl_syntax:syntaxTree(),
    ParamValue :: erl_syntax:syntaxTree().
query_param_value(<<"boolean">>, Value) ->
    erl_syntax:application(erl_syntax:atom(erlang), erl_syntax:atom(binary_to_atom), [Value]);
query_param_value(<<"integer">>, Value) ->
    erl_syntax:application(
        erl_syntax:atom(erf_util), erl_syntax:atom(safe_binary_to_integer), [Value]
    );
query_param_value(<<"number">>, Value) ->
    erl_syntax:application(
        erl_syntax:atom(erf_util), erl_syntax:atom(safe_binary_to_number), [Value]
    );
query_param_value(_Type, Value) ->
    Value.

-spec load_binary(ModuleName, Bin) -> Result when
    ModuleName :: atom(),
    Bin :: binary(),
    Result :: ok | {error, Reason},
    Reason :: term().
load_binary(ModuleName, Bin) ->
    case
        code:load_binary(
            ModuleName, erlang:atom_to_list(ModuleName) ++ ".erl", Bin
        )
    of
        {module, ModuleName} ->
            ok;
        {error, Reason} ->
            {error, Reason}
    end.

-spec postprocess(Request, RawResponse) -> Response when
    Request :: erf:request(),
    RawResponse :: erf:response(),
    Response :: erf:response().
postprocess(_Request, {_Status, _Headers, {file, _Path}} = Response) ->
    Response;
postprocess(_Request, {_Status, _Headers, {stream, _Producer}} = Response) ->
    Response;
postprocess(_Request, {Status, RawHeaders, RawBody}) ->
    ContentTypeHeader = string:casefold(<<"content-type">>),
    case proplists:get_value(ContentTypeHeader, RawHeaders, undefined) of
        undefined ->
            case RawBody of
                undefined ->
                    {Status, RawHeaders, undefined};
                _RawBody ->
                    try iolist_to_binary(json:encode(RawBody)) of
                        EncodedBody ->
                            Headers = [{ContentTypeHeader, <<"application/json">>} | RawHeaders],
                            {Status, Headers, EncodedBody}
                    catch
                        error:_ ->
                            {Status, [{ContentTypeHeader, <<"text/plain">>} | RawHeaders], RawBody}
                    end
            end;
        <<"application/json">> ->
            try iolist_to_binary(json:encode(RawBody)) of
                EncodedBody ->
                    {Status, RawHeaders, EncodedBody}
            catch
                error:_ ->
                    % TODO: handle error
                    {500, [{ContentTypeHeader, <<"text/plain">>}], <<"Internal Server Error">>}
            end;
        _Otherwise ->
            {Status, RawHeaders, RawBody}
    end.

-spec preprocess(RawRequest) -> Result when
    RawRequest :: erf:request(),
    Result :: {ok, Request} | {error, Reason},
    Request :: erf:request(),
    Reason :: term().
preprocess(RawRequest) ->
    Headers = maps:get(headers, RawRequest, []),
    ContentTypeHeader = string:casefold(<<"content-type">>),
    RawBody = maps:get(body, RawRequest, undefined),
    case content_type(proplists:get_value(ContentTypeHeader, Headers, undefined)) of
        <<"application/json">> ->
            case RawBody of
                NonEmptyBinary when is_binary(NonEmptyBinary), byte_size(NonEmptyBinary) > 0 ->
                    try json:decode(RawBody) of
                        Body ->
                            {ok, RawRequest#{body => Body}}
                    catch
                        error:Reason ->
                            {error, {cannot_decode_body, Reason}}
                    end;
                _EmptyBody ->
                    {ok, RawRequest#{body => undefined}}
            end;
        _ContentType ->
            {ok, RawRequest}
    end.

-spec content_type(ContentType) -> MediaType when
    ContentType :: binary() | undefined,
    MediaType :: binary() | undefined.
content_type(undefined) ->
    undefined;
content_type(ContentType) ->
    [MediaType | _Parameters] = binary:split(ContentType, <<";">>),
    string:trim(MediaType).
