%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a space's storage import, down to the
%%% mocked calls of op-worker: the handlers' process/1 and the steps of
%%% service_oneprovider run, the service executor doesn't.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_storage_import_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

%% The routes of storage import, as middleware_test_utils:routes_of/1 selects them.
-define(ROUTES, {route_modules, [storage_import_rest_routes]}).

-define(MOCKED_WITH_PASSTHROUGH, [middleware_handler_utils, nodes]).

-define(WORKER_NODE, 'op_worker@host1').

-define(SPACE_ID, <<"space1">>).

-define(STORAGE_IMPORT, "/provider/spaces/space1/storage-import").
-define(STATS_PATH, <<?STORAGE_IMPORT, "/auto/stats">>).

%% What op-worker says of the space's import, under its names.
-define(INFO, #{
    status => completed, totalScans => 1, start => 1795520000, stop => 1795520060,
    createdFiles => 10, modifiedFiles => 2, deletedFiles => 1, unmodifiedFiles => 3,
    failedFiles => 0
}).
-define(STATS, #{
    <<"queueLength">> => #{lastValueDate => <<"2026-11-24T10:00:00Z">>, values => [0, 1, 2]},
    <<"createdFiles">> => #{lastValueDate => <<"2026-11-24T10:00:00Z">>, values => [3, 4, 5]}
}).
-define(EXAMPLE_CURL, <<"curl -X POST https://op.example.com/api/v3/oneprovider/data/register">>).


%%%===================================================================
%%% Tests
%%%===================================================================


storage_import_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun info_of_the_auto_import_is_read_through_the_worker/0,
        fun stats_of_the_auto_import_are_read_through_the_worker/0,
        fun stats_of_an_unknown_period_are_refused/0,
        fun stats_of_an_unknown_metric_are_refused/0,
        fun stats_need_a_period_and_metrics/0,
        fun trailing_comma_of_the_metrics_is_dropped/0,
        fun scan_is_started/0,
        fun scan_is_not_started_while_another_runs/0,
        fun scan_is_stopped/0,
        fun stopping_when_no_scan_runs_is_refused/0,
        fun example_of_a_manual_import_is_read_through_the_worker/0
    ]
    ++ middleware_test_utils:every_endpoint_needs_healthy(?SERVICE_OPW, endpoints(), #{})
    ++ middleware_test_utils:every_endpoint_needs_healthy(
        all_healthy_ignoring_ones3, endpoints(), #{}
    )
    }}.


info_of_the_auto_import_is_read_through_the_worker() ->
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = ?INFO}},
        middleware_test_utils:get(<<?STORAGE_IMPORT, "/auto/info">>, ?MEMBER_CLIENT([]))
    ).


stats_of_the_auto_import_are_read_through_the_worker() ->
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = ?STATS}},
        get_stats(<<"hour">>, <<"queueLength,createdFiles">>)
    ),
    ?assertEqual(
        [[?WORKER_NODE, ?SPACE_ID, [<<"queueLength">>, <<"createdFiles">>], hour]],
        middleware_test_utils:calls_of(op_worker_rpc, storage_import_get_stats)
    ).


stats_of_an_unknown_period_are_refused() ->
    ?assertEqual(
        ?ERR_BAD_VALUE_LIST_NOT_ALLOWED(<<"period">>, [<<"minute">>, <<"hour">>, <<"day">>]),
        get_stats(<<"week">>, <<"queueLength">>)
    ).


stats_of_an_unknown_metric_are_refused() ->
    ?assertEqual(
        ?ERR_BAD_VALUE_LIST_NOT_ALLOWED(<<"metrics">>, [
            <<"queueLength">>, <<"createdFiles">>, <<"modifiedFiles">>, <<"deletedFiles">>
        ]),
        get_stats(<<"hour">>, <<"importedFiles,queueLength">>)
    ).


stats_need_a_period_and_metrics() ->
    ?assertEqual(
        ?ERR_MISSING_REQUIRED_VALUE(<<"period">>),
        middleware_test_utils:request('GET', ?STATS_PATH, ?MEMBER_CLIENT([]), #{
            <<"metrics">> => <<"queueLength">>
        })
    ),
    ?assertEqual(
        ?ERR_MISSING_REQUIRED_VALUE(<<"metrics">>),
        middleware_test_utils:request('GET', ?STATS_PATH, ?MEMBER_CLIENT([]), #{
            <<"period">> => <<"hour">>
        })
    ).


%% The metrics' rule takes a list that ends in a comma, so op-worker is asked
%% for the metrics without an empty one after the comma.
trailing_comma_of_the_metrics_is_dropped() ->
    ?assertMatch({ok, #rest_resp{code = ?HTTP_200_OK}}, get_stats(<<"hour">>, <<"queueLength,">>)),
    ?assertEqual(
        [[?WORKER_NODE, ?SPACE_ID, [<<"queueLength">>], hour]],
        middleware_test_utils:calls_of(op_worker_rpc, storage_import_get_stats)
    ).


scan_is_started() ->
    ?assertEqual(ok, start_scan()),
    ?assertEqual(
        [[?WORKER_NODE, ?SPACE_ID]],
        middleware_test_utils:calls_of(op_worker_rpc, storage_import_start_scan)
    ).


scan_is_not_started_while_another_runs() ->
    meck:expect(op_worker_rpc, storage_import_start_scan, fun(?WORKER_NODE, ?SPACE_ID) ->
        {error, already_started}
    end),
    ?assertEqual(?ERR_ON_NODES(?ERROR_ALREADY_EXISTS, [<<"host1">>]), start_scan()).


scan_is_stopped() ->
    ?assertEqual(ok, stop_scan()),
    ?assertEqual(
        [[?WORKER_NODE, ?SPACE_ID]],
        middleware_test_utils:calls_of(op_worker_rpc, storage_import_stop_scan)
    ).


stopping_when_no_scan_runs_is_refused() ->
    meck:expect(op_worker_rpc, storage_import_stop_scan, fun(?WORKER_NODE, ?SPACE_ID) ->
        {error, not_found}
    end),
    ?assertEqual(?ERR_ON_NODES(?ERROR_NOT_FOUND, [<<"host1">>]), stop_scan()).


example_of_a_manual_import_is_read_through_the_worker() ->
    ?assertEqual(
        #{<<"curl">> => ?EXAMPLE_CURL},
        middleware_test_utils:json_body(
            middleware_test_utils:get(<<?STORAGE_IMPORT, "/manual/example">>, ?MEMBER_CLIENT([]))
        )
    ).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(?MOCKED_WITH_PASSTHROUGH, [passthrough, no_link]),
    meck:new(op_worker_rpc, [no_link]).


%% @private
%% Before each test op-worker answers each read of the space's import and
%% runs each scan asked for; an action other than the five of storage import
%% fails.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset([op_worker_rpc | ?MOCKED_WITH_PASSTHROUGH]),
    middleware_test_utils:process_runs(Handlers),

    middleware_test_executor:fails_unannounced(),
    middleware_test_executor:runs_steps_in_place([{?SERVICE_OP, Action} || Action <- [
        get_auto_storage_import_info, get_auto_storage_import_stats,
        force_start_auto_storage_import_scan, force_stop_auto_storage_import_scan,
        get_manual_storage_import_example
    ]]),

    meck:expect(nodes, any, fun(?SERVICE_OPW) -> {ok, ?WORKER_NODE} end),
    worker_reads_the_import(),
    worker_runs_scans().


%% @private
worker_reads_the_import() ->
    meck:expect(op_worker_rpc, storage_import_get_info, fun(?WORKER_NODE, ?SPACE_ID) ->
        {ok, ?INFO}
    end),
    meck:expect(op_worker_rpc, storage_import_get_stats, fun
        (?WORKER_NODE, ?SPACE_ID, _Metrics, _Period) -> {ok, ?STATS}
    end),
    meck:expect(op_worker_rpc, storage_import_get_manual_example, fun(?WORKER_NODE, ?SPACE_ID) ->
        {ok, ?EXAMPLE_CURL}
    end).


%% @private
worker_runs_scans() ->
    meck:expect(op_worker_rpc, storage_import_start_scan, fun(_Node, _SpaceId) -> ok end),
    meck:expect(op_worker_rpc, storage_import_stop_scan, fun(_Node, _SpaceId) -> ok end).


%% @private
%% The parameters of a GET come in its query string.
get_stats(Period, Metrics) ->
    middleware_test_utils:request('GET', ?STATS_PATH, ?MEMBER_CLIENT([]), #{
        <<"period">> => Period, <<"metrics">> => Metrics
    }).


%% @private
start_scan() ->
    middleware_test_utils:post(
        <<?STORAGE_IMPORT, "/auto/force-start">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
    ).


%% @private
stop_scan() ->
    middleware_test_utils:post(
        <<?STORAGE_IMPORT, "/auto/force-stop">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
    ).


%% @private
handlers() ->
    middleware_test_utils:handlers_of(middleware_test_utils:routes_of(?ROUTES)).


%% @private
%% Every endpoint of storage import, with the space in place of the binding
%% of its path.
endpoints() ->
    [{Method, Path} || {_ClusterType, Method, Path} <- middleware_test_utils:endpoints_of(
        middleware_test_utils:routes_of(?ROUTES), #{<<"id">> => ?SPACE_ID}
    )].
