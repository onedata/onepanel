%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Utilities of the unit tests of the REST API layer: a request is made in
%%% REST terms and passes through everything behind the HTTP server, down to
%%% the mocked process/1 of its handler.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_test_utils).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

%% Routes
-export([routes/0, handler_of/1, routed_handlers/0]).
%% Fixture
-export([setup/1, teardown/1, reset/1]).
%% Requests
-export([get/2, post/3, put/3, patch/3, delete/2, request/4, request/3]).
%% Mocked process/1 of a handler
-export([mock_process/2, input_given_to_process/1]).

-type result() :: ok | {ok, #rest_resp{}} | errors:error().
-type route() :: {onedata:cluster_type(), rest_handler:method(), Path :: binary()}.

-export_type([route/0]).

-define(CLUSTER_TYPES, [oneprovider, onezone]).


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


%%%===================================================================
%%% Fixture
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Mocks what the tests of a module reach below the middleware. To be called
%% once for the module: creating the mocks is what takes time.
%% @end
%%--------------------------------------------------------------------
-spec setup([middleware_handler_behaviour:t()]) -> ok.
setup(Handlers) ->
    onepanel_env:set(rest_api_prefix, ?REST_API_PREFIX),
    meck:new([service | Handlers], [passthrough, no_link]),
    ok.


-spec teardown(term()) -> ok.
teardown(_) ->
    meck:unload(),
    ok.


%%--------------------------------------------------------------------
%% @doc
%% Brings back the state each test starts from: a Oneprovider cluster with
%% healthy services, and no process/1 mocked.
%% @end
%%--------------------------------------------------------------------
-spec reset([middleware_handler_behaviour:t()]) -> ok.
reset(Handlers) ->
    onepanel_env:set(cluster_type, oneprovider),
    meck:reset([service | Handlers]),
    meck:expect(service, is_healthy, fun(_Service) -> true end),
    meck:expect(service, all_healthy_ignoring_ones3, fun() -> true end),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(_State) -> error(process_not_mocked) end)
    end, Handlers),
    ok.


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
%% query string parameters.
%% @end
%%--------------------------------------------------------------------
-spec request(rest_handler:method(), binary(), middleware:client(), json_utils:json_map()) ->
    result().
request(Method, Path, Client, Input) ->
    {RestReq, Bindings} = find_route(Method, Path),
    rest_handler:handle_request(RestReq, Bindings, Client, Input).


%%--------------------------------------------------------------------
%% @doc
%% Makes a request with an input that the route's spec accepts, for a test of
%% something other than the input.
%% @end
%%--------------------------------------------------------------------
-spec request(rest_handler:method(), binary(), middleware:client()) -> result().
request(Method, Path, Client) ->
    {RestReq = #rest_req{data_spec = BodySpec}, Bindings} = find_route(Method, Path),
    rest_handler:handle_request(RestReq, Bindings, Client, middleware_test_bodies:valid(BodySpec)).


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
%%% Internal functions
%%%===================================================================


%% @private
-spec find_route(rest_handler:method(), binary()) ->
    {#rest_req{}, cowboy_router:bindings()} | no_return().
find_route(Method, Path) ->
    ClusterType = onepanel_env:get_cluster_type(),
    Request = #{host => <<"localhost">>, path => <<?REST_API_PREFIX, Path/binary>>},
    try cowboy_router:execute(Request, #{dispatch => dispatch(ClusterType)}) of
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
