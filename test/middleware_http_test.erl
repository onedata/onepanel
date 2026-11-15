%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST API over HTTP: the routes of both cluster types
%%% served by a local listener with the production REST handler. Every route
%%% is requested once; a few more requests show what the handler makes of
%%% a query string, a body and an answer of the middleware.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_http_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-define(CLUSTER_TYPES, [oneprovider, onezone]).

%% What stands for a path binding in a request.
-define(BOUND_VALUE, "someId").

-define(METHODS_WITH_BODY, ['POST', 'PUT', 'PATCH']).

-define(SUPPORT_HANDLER, space_support_create_middleware_handler).
-define(SPACE_ID, <<"space1">>).


%%%===================================================================
%%% Tests
%%%===================================================================


http_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {"every route answers", every_route_reaches_its_handler()},
        fun path_bindings_reach_the_handler/0,
        fun query_string_and_json_body_make_one_input/0,
        fun yaml_body_is_read/0,
        fun output_of_the_handler_becomes_the_response/0,
        fun error_becomes_its_http_code_and_json/0,
        fun malformed_body_is_refused/0,
        fun method_without_a_route_is_not_allowed/0,
        fun unknown_path_is_not_found/0
    ]}.


%% @private
every_route_reaches_its_handler() ->
    [{title(Route), fun() ->
        Handler = middleware_test_utils:handler_of(RestReq),
        meck:reset(Handler),
        HasBody = lists:member(Method, ?METHODS_WITH_BODY),
        Input = middleware_test_bodies:valid(BodySpec),
        Answer = case HasBody of
            true ->
                request(ClusterType, Method, with_bound_values(Path), {json, Input});
            false ->
                PathAndQuery = with_bound_values(Path) ++ query_string(Input),
                request(ClusterType, Method, PathAndQuery, none)
        end,
        ?assertMatch({?HTTP_204_NO_CONTENT, _Headers, <<>>}, Answer),
        ?assert(meck:called(Handler, process, '_'))
    end} || {Route = {ClusterType, Method, Path}, RestReq = #rest_req{data_spec = BodySpec}}
        <- middleware_test_utils:routes()].


path_bindings_reach_the_handler() ->
    Handler = space_auto_cleaning_report_get_middleware_handler,
    meck:reset(Handler),
    request(oneprovider, 'GET', "/provider/spaces/space1/auto-cleaning/reports/report7", none),
    [State] = [State || {_Pid, {_Module, process, [State]}, _Result} <- meck:history(Handler)],
    ?assertEqual(
        #gri{
            type = onp_space, id = <<"space1">>,
            aspect = {auto_cleaning_report, <<"report7">>}, scope = private
        },
        State#onp_req_state.ctx#onp_req_ctx.gri
    ).


query_string_and_json_body_make_one_input() ->
    meck:reset(?SUPPORT_HANDLER),
    ?assertMatch(
        {?HTTP_204_NO_CONTENT, _, _},
        request(oneprovider, 'POST', "/provider/spaces?size=1024", {json, #{
            <<"token">> => <<"supportToken">>,
            <<"storageId">> => <<"storage1">>
        }})
    ),
    ?assertEqual(
        #{token => <<"supportToken">>, size => 1024, storageId => <<"storage1">>},
        middleware_test_utils:input_given_to_process(?SUPPORT_HANDLER)
    ).


yaml_body_is_read() ->
    meck:reset(?SUPPORT_HANDLER),
    ?assertMatch(
        {?HTTP_204_NO_CONTENT, _, _},
        request(oneprovider, 'POST', "/provider/spaces", {yaml,
            <<"token: supportToken\nsize: 1024\nstorageId: storage1\n">>
        })
    ),
    ?assertEqual(
        #{token => <<"supportToken">>, size => 1024, storageId => <<"storage1">>},
        middleware_test_utils:input_given_to_process(?SUPPORT_HANDLER)
    ).


output_of_the_handler_becomes_the_response() ->
    middleware_test_utils:mock_process(?SUPPORT_HANDLER, {ok, ?SPACE_ID}),
    {Code, Headers, Body} = request(oneprovider, 'POST', "/provider/spaces", {json, #{
        <<"token">> => <<"supportToken">>,
        <<"size">> => 1024,
        <<"storageId">> => <<"storage1">>
    }}),
    middleware_test_utils:mock_process(?SUPPORT_HANDLER, ok),

    ?assertEqual(?HTTP_201_CREATED, Code),
    ?assertEqual(
        "/api/v3/onepanel/provider/spaces/space1",
        proplists:get_value("location", Headers)
    ),
    ?assertEqual(#{<<"id">> => ?SPACE_ID}, json_utils:decode(Body)).


error_becomes_its_http_code_and_json() ->
    {Code, _Headers, Body} = request(oneprovider, 'POST', "/provider/spaces", {json, #{
        <<"size">> => 1024,
        <<"storageId">> => <<"storage1">>
    }}),
    ?assertEqual(?HTTP_400_BAD_REQUEST, Code),
    ?assertMatch(
        #{<<"error">> := #{
            <<"id">> := <<"missingRequiredValue">>,
            <<"details">> := #{<<"key">> := <<"token">>}
        }},
        json_utils:decode(Body)
    ).


malformed_body_is_refused() ->
    {Code, _Headers, Body} = request(oneprovider, 'POST', "/provider/spaces", {json_text,
        <<"{\"token\": ">>
    }),
    ?assertEqual(?HTTP_400_BAD_REQUEST, Code),
    ?assertMatch(#{<<"error">> := #{<<"id">> := <<"malformedData">>}}, json_utils:decode(Body)).


method_without_a_route_is_not_allowed() ->
    ?assertMatch(
        {?HTTP_405_METHOD_NOT_ALLOWED, _Headers, _Body},
        request(oneprovider, 'PUT', "/provider/spaces", none)
    ).


unknown_path_is_not_found() ->
    ?assertMatch(
        {?HTTP_404_NOT_FOUND, _Headers, _Body},
        request(oneprovider, 'GET', "/no_such_path", none)
    ).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
%% A listener for each cluster type, as the cowboy router and the REST handler
%% serve the routes in production, but over plain HTTP on a free port. Every
%% client is root, and validate/1 and process/1 of every handler accept, so
%% that a request with a valid input gets through.
setup() ->
    lists:foreach(fun(App) ->
        {ok, _} = application:ensure_all_started(App)
    end, [cowboy, yamerl, inets]),

    Handlers = middleware_test_utils:routed_handlers(),
    middleware_test_utils:setup(Handlers),
    middleware_test_utils:reset(Handlers),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, validate, fun(_State) -> ok end),
        meck:expect(Handler, process, fun(_State) -> ok end)
    end, Handlers),
    meck:new(
        [rest_auth, op_worker_storage, storage_middleware_handler_utils],
        [passthrough, no_link]
    ),
    meck:expect(rest_auth, authenticate, fun(Req) -> {{true, ?ROOT_CLIENT}, Req} end),
    % the one handler with init_state/2 reads its storage before it gets to process/1
    meck:expect(op_worker_storage, exists, fun(_StorageId) -> true end),
    meck:expect(storage_middleware_handler_utils, get_storage, fun(_StorageId) -> {ok, #{}} end),

    lists:foreach(fun(ClusterType) ->
        Dispatch = cowboy_router:compile([{'_', https_listener:cowboy_routes(ClusterType)}]),
        {ok, _} = cowboy:start_clear(listener(ClusterType), [{port, 0}], #{
            env => #{dispatch => Dispatch}
        })
    end, ?CLUSTER_TYPES).


%% @private
teardown(_) ->
    lists:foreach(fun(ClusterType) ->
        ok = cowboy:stop_listener(listener(ClusterType))
    end, ?CLUSTER_TYPES),
    meck:unload().


%% @private
listener(ClusterType) ->
    {?MODULE, ClusterType}.


%% @private
-spec request(
    onedata:cluster_type(),
    rest_handler:method(),
    PathAndQuery :: string(),
    none | {json, json_utils:json_map()} | {json_text | yaml, binary()}
) ->
    {Code :: integer(), Headers :: [{string(), string()}], Body :: binary()}.
request(ClusterType, Method, PathAndQuery, Content) ->
    onepanel_env:set(cluster_type, ClusterType),
    Url = lists:flatten(io_lib:format("http://127.0.0.1:~B~ts~ts", [
        ranch:get_port(listener(ClusterType)), ?REST_API_PREFIX, PathAndQuery
    ])),
    HttpcMethod = list_to_atom(string:lowercase(atom_to_list(Method))),
    Request = case Content of
        none ->
            case lists:member(Method, ?METHODS_WITH_BODY) of
                true -> {Url, [], "application/json", <<>>};
                false -> {Url, []}
            end;
        {json, Json} -> {Url, [], "application/json", json_utils:encode(Json)};
        {json_text, Text} -> {Url, [], "application/json", Text};
        {yaml, Text} -> {Url, [], "application/x-yaml", Text}
    end,
    {ok, {{_Version, Code, _Reason}, Headers, Body}} =
        httpc:request(HttpcMethod, Request, [], [{body_format, binary}]),
    {Code, Headers, Body}.


%% @private
%% "/provider/spaces/:id" -> "/provider/spaces/someId"
with_bound_values(Path) ->
    lists:flatten(lists:join("/", [case Segment of
        <<":", _/binary>> -> ?BOUND_VALUE;
        _ -> binary_to_list(Segment)
    end || Segment <- binary:split(Path, <<"/">>, [global])])).


%% @private
%% The input of a method that takes no body, as a query string.
query_string(Input) when map_size(Input) == 0 ->
    "";
query_string(Input) ->
    "?" ++ lists:flatten(lists:join("&", [
        io_lib:format("~ts=~ts", [Name, str_utils:to_binary(Value)])
        || {Name, Value} <- maps:to_list(Input)
    ])).


%% @private
title({ClusterType, Method, Path}) ->
    lists:flatten(io_lib:format("~ts ~ts ~ts", [ClusterType, Method, Path])).
