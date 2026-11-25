%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Utilities of the unit tests of the REST API layer. A request is made in
%%% REST terms and enters at rest_handler:handle_request/4: the production
%%% routes match it, the middleware and the handler serve it. What the REST
%%% handler does around that call stays out: the authentication of the
%%% client, the decoding of the input and the translation of an error into
%%% a response.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_test_utils).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

%% Routes
-export([routes/0, handler_of/1, routed_handlers/0]).
-export([routes_of/1, handlers_of/1, endpoints_of/2, endpoints/2, with_bindings/2]).
%% Fixture
-export([setup/1, teardown/1, reset/1, accept_every_handler/0]).
%% Cluster type
-export([in_cluster/1, in_each_cluster/1]).
%% Requests
-export([get/2, post/3, put/3, patch/3, delete/2, request/4, request/3]).
-export([member/0, member/1, json_body/1, json/1]).
%% Mocked process/1 of a handler
-export([mock_process/2, input_given_to_process/1]).
%% Mocked modules
-export([calls/1, calls_of/2, requests_to_onezone/0, services_are_down/0, markers_set/1]).
-export([unannounced/1]).
%% Tests shared by the areas
-export([every_endpoint_needs_healthy/3]).
%% Titles and logs
-export([title/1, title/2, without_logging/1]).

%% Where unannounced/1 leaves the reason of a call that the test didn't
%% announce, in the process that made the request.
-define(UNANNOUNCED_CALL, middleware_test_unannounced_call).

-type result() :: ok | {ok, #rest_resp{}} | errors:error().
-type route() :: {onedata:cluster_type(), rest_handler:method(), Path :: binary()}.
-type endpoint() :: {rest_handler:method(), Path :: binary()}.
%% The routes of an area: by the type of their GRI, or by the modules that
%% list them.
-type selector() :: {gri_type, atom()} | {route_modules, [module()]}.
-type test() :: {Title :: string(), fun(() -> term())}.

-export_type([route/0, endpoint/0]).


%%%===================================================================
%%% Routes
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Returns every REST route of both cluster types, in the order the listener
%% gives them. A route served in both appears twice.
%% @end
%%--------------------------------------------------------------------
-spec routes() -> [{route(), #rest_req{}}].
routes() ->
    [{{ClusterType, Method, Path}, RestReq}
        || ClusterType <- ?CLUSTER_TYPES,
           {Path, RestReq = #rest_req{method = Method}} <- https_listener:rest_routes(ClusterType)].


%%--------------------------------------------------------------------
%% @doc
%% Returns the handler that the router gives for a route. The router matches
%% no value that a path binding supplies, so none is needed.
%% @end
%%--------------------------------------------------------------------
-spec handler_of(#rest_req{}) -> middleware_handler_behaviour:t() | undefined.
handler_of(RestReq) ->
    #onp_req_ctx{operation = Operation, gri = Gri} =
        rest_handler:build_req_ctx(RestReq, #{}, ?GUEST_CLIENT),
    case middleware_router:resolve_handler(Operation, Gri) of
        {true, Handler} -> Handler;
        false -> undefined
    end.


-spec routed_handlers() -> [middleware_handler_behaviour:t()].
routed_handlers() ->
    lists:usort([Handler || {_Route, RestReq} <- routes(),
        (Handler = handler_of(RestReq)) /= undefined]).


%%--------------------------------------------------------------------
%% @doc
%% Returns the routes of an area, in the order of routes/0.
%% @end
%%--------------------------------------------------------------------
-spec routes_of(selector()) -> [{route(), #rest_req{}}].
routes_of({gri_type, Type}) ->
    [Route || Route = {_, #rest_req{b_gri = #b_gri{type = RouteType}}} <- routes(),
        RouteType == Type];
routes_of({route_modules, Modules}) ->
    Listed = lists:flatmap(fun(Module) -> Module:routes() end, Modules),
    [Route || Route = {{_ClusterType, _Method, Path}, RestReq} <- routes(),
        lists:member({Path, RestReq}, Listed)].


-spec handlers_of([{route(), #rest_req{}}]) -> [middleware_handler_behaviour:t()].
handlers_of(Routes) ->
    lists:usort([handler_of(RestReq) || {_Route, RestReq} <- Routes]).


%%--------------------------------------------------------------------
%% @doc
%% Returns the routes as they are requested: with a value in place of each
%% binding of the path (see with_bindings/2).
%% @end
%%--------------------------------------------------------------------
-spec endpoints_of([{route(), #rest_req{}}], #{Name :: binary() => Value :: binary()}) ->
    [route()].
endpoints_of(Routes, Bindings) ->
    [{ClusterType, Method, with_bindings(Path, Bindings)}
        || {{ClusterType, Method, Path}, _RestReq} <- Routes].


%%--------------------------------------------------------------------
%% @doc
%% Returns the endpoints of an area's routes as an area's module tests them:
%% the method and the path, with a value in place of each binding, in the
%% cluster type of the test.
%% @end
%%--------------------------------------------------------------------
-spec endpoints(selector(), #{Name :: binary() => Value :: binary()}) -> [endpoint()].
endpoints(Selector, Bindings) ->
    [{Method, Path} || {_ClusterType, Method, Path} <- endpoints_of(routes_of(Selector), Bindings)].


%%--------------------------------------------------------------------
%% @doc
%% Puts in place of each binding of a path the value given under its name,
%% or else the name itself:
%% "/provider/spaces/:id/auto-cleaning/reports/:report_id" with
%% #{<<"id">> => <<"space1">>} gives
%% "/provider/spaces/space1/auto-cleaning/reports/report_id".
%% @end
%%--------------------------------------------------------------------
-spec with_bindings(Path :: binary(), #{Name :: binary() => Value :: binary()}) -> binary().
with_bindings(Path, Bindings) ->
    str_utils:join_binary(lists:map(fun
        (<<":", Name/binary>>) -> maps:get(Name, Bindings, Name);
        (Segment) -> Segment
    end, binary:split(Path, <<"/">>, [global])), <<"/">>).


%%%===================================================================
%%% Fixture
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Mocks what the tests of a module reach below the middleware: the
%% handlers, the service executor and the helper through which a handler
%% calls it (middleware_test_executor sets what they answer). To be called
%% once for the module: creating the mocks is what takes time.
%% @end
%%--------------------------------------------------------------------
-spec setup([middleware_handler_behaviour:t()]) -> ok.
setup(Handlers) ->
    onepanel_env:set(rest_api_prefix, ?REST_API_PREFIX),
    meck:new([service, middleware_handler_utils | Handlers], [passthrough, no_link]),
    ok.


-spec teardown(term()) -> ok.
teardown(_) ->
    meck:unload(),
    ok.


%%--------------------------------------------------------------------
%% @doc
%% Brings back the state each test starts from: a Oneprovider cluster with
%% healthy services on "host1", unless the test's module describes their
%% hosts after this call; the history of every mock forgotten; the
%% handlers' own process/1 running unless the test sets its result
%% (mock_process/2); and an executor that fails each action until the test
%% says what it answers (middleware_test_executor).
%% @end
%%--------------------------------------------------------------------
-spec reset([middleware_handler_behaviour:t()]) -> ok.
reset(Handlers) ->
    onepanel_env:set(cluster_type, oneprovider),
    erase(?UNANNOUNCED_CALL),
    % a step's record reads it for a default of its own
    onepanel_env:set(service_step_retry_delay, 0),
    meck:reset(meck:mocked()),
    meck:expect(service, is_healthy, fun(_Service) -> true end),
    meck:expect(service, all_healthy_ignoring_ones3, fun() -> true end),
    meck:expect(service, get_hosts, fun(_Service) -> ["host1"] end),
    middleware_test_executor:fails_unannounced(),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end)
    end, Handlers),
    ok.


%%--------------------------------------------------------------------
%% @doc
%% Sets up every routed handler, once, so that only what comes before its
%% validate/1 can refuse a request: the services are healthy, and validate/1
%% and process/1 of every handler accept. The teardown is teardown/1.
%% @end
%%--------------------------------------------------------------------
-spec accept_every_handler() -> ok.
accept_every_handler() ->
    Handlers = routed_handlers(),
    setup(Handlers),
    reset(Handlers),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, validate, fun(_State) -> ok end),
        meck:expect(Handler, process, fun(_State) -> ok end)
    end, Handlers),
    % the one handler with init_state/2 reads its storage before the client is authorized
    meck:new([op_worker_storage, storage_middleware_handler_utils], [passthrough, no_link]),
    meck:expect(op_worker_storage, exists, fun(_StorageId) -> true end),
    meck:expect(storage_middleware_handler_utils, get_storage, fun(_StorageId) -> {ok, #{}} end).


%%%===================================================================
%%% Cluster type
%%%===================================================================


-spec in_cluster(onedata:cluster_type()) -> ok.
in_cluster(ClusterType) ->
    onepanel_env:set(cluster_type, ClusterType).


%%--------------------------------------------------------------------
%% @doc
%% Runs each test in each cluster type, titled with its name and the type.
%% A test is given with its name by ?TEST(Name).
%% @end
%%--------------------------------------------------------------------
-spec in_each_cluster([{Name :: string(), fun(() -> term())}]) -> [test()].
in_each_cluster(Tests) ->
    [{title(Name, ClusterType), fun() ->
        in_cluster(ClusterType),
        Test()
    end} || {Name, Test} <- Tests, ClusterType <- ?CLUSTER_TYPES].


%%%===================================================================
%%% Requests
%%%===================================================================


-spec get(binary(), middleware:client()) -> result().
get(Path, Client) ->
    request('GET', Path, Client, #{}).


-spec post(binary(), middleware:client(), json_utils:json_map()) -> result().
post(Path, Client, Body) ->
    request('POST', Path, Client, Body).


-spec put(binary(), middleware:client(), json_utils:json_map()) -> result().
put(Path, Client, Body) ->
    request('PUT', Path, Client, Body).


-spec patch(binary(), middleware:client(), json_utils:json_map()) -> result().
patch(Path, Client, Body) ->
    request('PATCH', Path, Client, Body).


-spec delete(binary(), middleware:client()) -> result().
delete(Path, Client) ->
    request('DELETE', Path, Client, #{}).


%%--------------------------------------------------------------------
%% @doc
%% Makes a request to a path of the REST API (given without the API prefix)
%% in the current cluster type. Input is the decoded body together with the
%% query string parameters. A call that the test didn't announce, made while
%% the request is served (unannounced/1), fails the test whatever the request
%% answers.
%% @end
%%--------------------------------------------------------------------
-spec request(rest_handler:method(), binary(), middleware:client(), json_utils:json_map()) ->
    result().
request(Method, Path, Client, Input) ->
    {RestReq, Bindings} = find_route(Method, Path),
    answered(rest_handler:handle_request(RestReq, Bindings, Client, Input)).


%%--------------------------------------------------------------------
%% @doc
%% Makes a request with an input that the route's spec accepts, for a test of
%% something other than the input. As request/4, a call that the test didn't
%% announce fails the test.
%% @end
%%--------------------------------------------------------------------
-spec request(rest_handler:method(), binary(), middleware:client()) -> result().
request(Method, Path, Client) ->
    {RestReq = #rest_req{data_spec = BodySpec}, Bindings} = find_route(Method, Path),
    answered(rest_handler:handle_request(
        RestReq, Bindings, Client, middleware_test_bodies:valid(BodySpec)
    )).


%%--------------------------------------------------------------------
%% @doc
%% A member of the cluster with every privilege of a cluster: which of them
%% an endpoint asks for is the matter of the table of who may call it.
%% @end
%%--------------------------------------------------------------------
-spec member() -> middleware:client().
member() ->
    member(privileges:cluster_admin()).


%%--------------------------------------------------------------------
%% @doc
%% A member of the cluster as the panel of the current cluster type
%% authenticates one: with the user's details from Onezone and with what
%% the panel takes to Onezone for it. It reads the cluster type, so a test
%% calls it after in_cluster/1.
%% @end
%%--------------------------------------------------------------------
-spec member([privileges:cluster_privilege()]) -> middleware:client().
member(Privileges) ->
    (?MEMBER_CLIENT(Privileges))#client{
        user = #user_details{
            id = ?MEMBER_ID, full_name = ?MEMBER_FULL_NAME, username = ?MEMBER_USERNAME
        },
        zone_credentials = case onepanel_env:get_cluster_type() of
            oneprovider -> {rest, ?REST_AUTH};
            onezone -> {rpc, ?RPC_AUTH}
        end
    }.


%%--------------------------------------------------------------------
%% @doc
%% Returns the body of a successful answer as its client reads it.
%% @end
%%--------------------------------------------------------------------
-spec json_body({ok, #rest_resp{}}) -> json_utils:json_term().
json_body({ok, #rest_resp{code = ?HTTP_200_OK, body = Body}}) ->
    json(Body).


%%--------------------------------------------------------------------
%% @doc
%% Returns a term as a client reads it after its encoding to JSON.
%% @end
%%--------------------------------------------------------------------
-spec json(json_utils:json_term()) -> json_utils:json_term().
json(Term) ->
    json_utils:decode(json_utils:encode(Term)).


%%%===================================================================
%%% Mocked process/1 of a handler
%%%===================================================================


-spec mock_process(middleware_handler_behaviour:t(), ok | {ok, term()} | errors:error()) -> ok.
mock_process(Handler, Result) ->
    meck:expect(Handler, process, fun(_State) -> Result end).


%%--------------------------------------------------------------------
%% @doc
%% Returns the sanitized input that the only call of the handler's process/1
%% received.
%% @end
%%--------------------------------------------------------------------
-spec input_given_to_process(middleware_handler_behaviour:t()) ->
    middleware_handler_behaviour:handler_input().
input_given_to_process(Handler) ->
    [#onp_req_state{input = Input}] = [State
        || {_Pid, {_Module, process, [State]}, _Result} <- meck:history(Handler)],
    Input.


%%%===================================================================
%%% Mocked modules
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Returns the calls of a mocked module, in order, those that failed too.
%% @end
%%--------------------------------------------------------------------
-spec calls(module()) -> [{Function :: atom(), Args :: [term()]}].
calls(Module) ->
    lists:map(fun
        ({_Pid, {_Module, Function, Args}, _Result}) -> {Function, Args};
        ({_Pid, {_Module, Function, Args}, _Class, _Reason, _Stacktrace}) -> {Function, Args}
    end, meck:history(Module)).


%%--------------------------------------------------------------------
%% @doc
%% Returns the arguments of the calls of a mocked function, in order.
%% @end
%%--------------------------------------------------------------------
-spec calls_of(module(), Function :: atom()) -> [Args :: [term()]].
calls_of(Module, Function) ->
    [Args || {Called, Args} <- calls(Module), Called == Function].


%%--------------------------------------------------------------------
%% @doc
%% Returns the arguments of the REST requests made to the mocked Onezone
%% (oz_endpoint), in order. The panel's rpc to the worker of a Onezone
%% (oz_worker_rpc) isn't among them.
%% @end
%%--------------------------------------------------------------------
-spec requests_to_onezone() -> [Args :: [term()]].
requests_to_onezone() ->
    calls_of(oz_endpoint, request).


-spec services_are_down() -> ok.
services_are_down() ->
    meck:expect(service, is_healthy, fun(_Service) -> false end),
    meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end).


%%--------------------------------------------------------------------
%% @doc
%% Makes the given markers of the deployment's progress the only ones set.
%% The test's module mocks onepanel_deployment.
%% @end
%%--------------------------------------------------------------------
-spec markers_set([onepanel_deployment:marker()]) -> ok.
markers_set(Markers) ->
    meck:expect(onepanel_deployment, is_set, fun(Marker) -> lists:member(Marker, Markers) end).


%%--------------------------------------------------------------------
%% @doc
%% Raises in place of a call that the test didn't announce, from a mock's
%% expectation. The middleware catches what a handler raises and answers an
%% internal server error, which a test that expects only a failure would take
%% for its refusal; so the reason is left for request/3,4 too, which fails
%% the test with it.
%% @end
%%--------------------------------------------------------------------
-spec unannounced(term()) -> no_return().
unannounced(Reason) ->
    put(?UNANNOUNCED_CALL, Reason),
    error(Reason).


%%%===================================================================
%%% Tests shared by the areas
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Returns a test for each endpoint: while the requirement fails, a request
%% to it is refused as unavailable. An endpoint is requested in the cluster
%% type of its route, or else in the one of the options (a Oneprovider by
%% default), by the client that the fun of the options returns (root by
%% default). The fun runs inside the test, after the cluster type is set.
%% @end
%%--------------------------------------------------------------------
-spec every_endpoint_needs_healthy(
    middleware_handler_behaviour:availability_level(),
    [endpoint() | route()],
    #{cluster_type => onedata:cluster_type(), client => fun(() -> middleware:client())}
) ->
    [test()].
every_endpoint_needs_healthy(Requirement, Endpoints, Options) ->
    Client = maps:get(client, Options, fun() -> ?ROOT_CLIENT end),
    [{title(failure_of(Requirement), Endpoint), fun() ->
        {ClusterType, Method, Path} = route_of(Endpoint, Options),
        in_cluster(ClusterType),
        fail(Requirement),
        ?assertEqual(?ERR_SERVICE_UNAVAILABLE, request(Method, Path, Client()))
    end} || Endpoint <- Endpoints].


%%%===================================================================
%%% Titles and logs
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Returns the title of a test of an endpoint or a route: "GET /path" or
%% "oneprovider GET /path".
%% @end
%%--------------------------------------------------------------------
-spec title(endpoint() | route()) -> string().
title({Method, Path}) ->
    format("~ts ~ts", [Method, Path]);
title({ClusterType, Method, Path}) ->
    format("~ts ~ts ~ts", [ClusterType, Method, Path]).


%%--------------------------------------------------------------------
%% @doc
%% Returns the title of a test of what it checks on what: "What: GET /path",
%% "What: GET /path (oneprovider)" or "What: Detail".
%% @end
%%--------------------------------------------------------------------
-spec title(What, endpoint() | route() | What) -> string() when
    What :: io_lib:chars() | atom() | binary().
title(What, {Method, Path}) ->
    format("~ts: ~ts ~ts", [What, Method, Path]);
title(What, {ClusterType, Method, Path}) ->
    format("~ts: ~ts ~ts (~ts)", [What, Method, Path, ClusterType]);
title(What, Detail) ->
    format("~ts: ~ts", [What, Detail]).


%%--------------------------------------------------------------------
%% @doc
%% Makes a request whose failure the panel logs, without the log's entry
%% among the results of the tests.
%% @end
%%--------------------------------------------------------------------
-spec without_logging(fun(() -> Result)) -> Result.
without_logging(Request) ->
    #{level := Level} = logger:get_primary_config(),
    logger:set_primary_config(level, none),
    try
        Request()
    after
        logger:set_primary_config(level, Level)
    end.


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
%% The answer to a request, or a failure of the test when a call that it
%% didn't announce was made while the request was served.
-spec answered(result()) -> result() | no_return().
answered(Answer) ->
    case erase(?UNANNOUNCED_CALL) of
        undefined -> Answer;
        Reason -> error({unannounced_call, Reason, {answer, Answer}})
    end.


%% @private
-spec find_route(rest_handler:method(), binary()) ->
    {#rest_req{}, cowboy_router:bindings()} | no_return().
find_route(Method, Path) ->
    ClusterType = onepanel_env:get_cluster_type(),
    Dispatch = dispatch(ClusterType),
    Request = #{host => <<"localhost">>, path => <<?REST_API_PREFIX, Path/binary>>},
    try cowboy_router:execute(Request, #{dispatch => Dispatch}) of
        {ok, #{bindings := Bindings}, #{handler_opts := #{Method := RestReq}}} ->
            {RestReq, Bindings};
        _ ->
            error({no_such_route, ClusterType, Method, Path})
    catch _:_ ->
        % the router tries to reply to a request that matches no path
        error({no_such_route, ClusterType, Method, Path})
    end.


%% @private
%% The production routes of a cluster type as the cowboy router matches them,
%% compiled once.
-spec dispatch(onedata:cluster_type()) -> cowboy_router:dispatch_rules().
dispatch(ClusterType) ->
    Key = {?MODULE, dispatch, ClusterType},
    case persistent_term:get(Key, undefined) of
        undefined ->
            Dispatch = cowboy_router:compile([{'_', https_listener:cowboy_routes(ClusterType)}]),
            persistent_term:put(Key, Dispatch),
            Dispatch;
        Dispatch ->
            Dispatch
    end.


%% @private
-spec route_of(endpoint() | route(), #{cluster_type => onedata:cluster_type()}) -> route().
route_of({_ClusterType, _Method, _Path} = Route, _Options) ->
    Route;
route_of({Method, Path}, Options) ->
    {maps:get(cluster_type, Options, oneprovider), Method, Path}.


%% @private
-spec failure_of(middleware_handler_behaviour:availability_level()) -> string().
failure_of(all_healthy_ignoring_ones3) ->
    "another service down";
failure_of(Service) ->
    atom_to_list(Service) ++ " down".


%% @private
%% Makes the requirement fail. Of the services only the one required is
%% answered: a request that asks about another fails, but not as unavailable.
-spec fail(middleware_handler_behaviour:availability_level()) -> ok.
fail(all_healthy_ignoring_ones3) ->
    meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end);
fail(Service) ->
    meck:expect(service, is_healthy, fun(Asked) when Asked == Service -> false end).


%% @private
-spec format(io:format(), [term()]) -> string().
format(Format, Args) ->
    lists:flatten(io_lib:format(Format, Args)).
