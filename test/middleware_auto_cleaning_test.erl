%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a space's auto-cleaning, down to the
%%% mocked calls of op-worker: the handlers' process/1 and the steps of
%%% service_oneprovider run, the service executor doesn't.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_auto_cleaning_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

%% The routes of auto-cleaning, as middleware_test_utils:routes_of/1 selects them.
-define(ROUTES, {route_modules, [auto_cleaning_rest_routes]}).

-define(MOCKED_WITH_PASSTHROUGH, [middleware_handler_utils, nodes]).

-define(WORKER_NODE, 'op_worker@host1').

-define(SPACE_ID, <<"space1">>).
-define(REPORT_ID, <<"report1">>).

-define(AUTO_CLEANING, "/provider/spaces/space1/auto-cleaning").

%% What op-worker says of the space's auto-cleaning, under its names.
-define(CONFIGURATION, #{enabled => true, target => 100, threshold => 200}).
-define(STATUS, #{lastRunStatus => <<"completed">>, spaceOccupancy => 1024}).
-define(REPORT, #{
    id => ?REPORT_ID, index => <<"index1">>, started_at => <<"2026-11-24T10:00:00Z">>,
    stopped_at => null, status => <<"active">>, released_bytes => 100,
    bytes_to_release => 300, files_number => 2
}).


%%%===================================================================
%%% Tests
%%%===================================================================


auto_cleaning_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun configuration_is_read_through_the_worker/0,
        fun auto_cleaning_is_configured/0,
        fun auto_cleaning_is_configured_partially/0,
        fun empty_configuration_asks_the_worker_nothing/0,
        fun status_is_read_through_the_worker/0,
        fun cleaning_begun_by_op_worker_is_answered_with_its_report/0,
        fun cleaning_with_nothing_to_clean_is_answered_without_a_report/0,
        fun cleaning_while_another_runs_is_answered_without_a_report/0,
        fun cleaning_is_cancelled/0,
        fun reports_are_listed/0,
        fun reports_are_listed_from_the_first_one_by_default/0,
        fun report_is_read_through_the_worker/0
    ]
    ++ middleware_test_utils:every_endpoint_needs_healthy(?SERVICE_OPW, endpoints(), #{})
    ++ middleware_test_utils:every_endpoint_needs_healthy(
        all_healthy_ignoring_ones3, endpoints(), #{}
    )
    }}.


configuration_is_read_through_the_worker() ->
    ?assertEqual(
        #{<<"enabled">> => true, <<"target">> => 100, <<"threshold">> => 200},
        middleware_test_utils:json_body(
            middleware_test_utils:get(<<?AUTO_CLEANING, "/configuration">>, ?MEMBER_CLIENT([]))
        )
    ).


%% Each value differs and the flags alternate, so a setting passed under
%% another key or read from another one shows.
auto_cleaning_is_configured() ->
    Setting = fun(Enabled, Value) -> #{<<"enabled">> => Enabled, <<"value">> => Value} end,
    ?assertEqual(ok, configure(#{
        <<"enabled">> => true,
        <<"target">> => 100,
        <<"threshold">> => 200,
        <<"rules">> => #{
            <<"enabled">> => false,
            <<"maxOpenCount">> => Setting(true, 1),
            <<"minHoursSinceLastOpen">> => Setting(false, 2),
            <<"minFileSize">> => Setting(true, 3),
            <<"maxFileSize">> => Setting(false, 4),
            <<"maxHourlyMovingAverage">> => Setting(true, 5),
            <<"maxDailyMovingAverage">> => Setting(false, 6),
            <<"maxMonthlyMovingAverage">> => Setting(true, 7)
        }
    })),
    WorkerSetting = fun(Enabled, Value) -> #{enabled => Enabled, value => Value} end,
    ?assertEqual(
        [[?WORKER_NODE, ?SPACE_ID, #{
            enabled => true,
            target => 100,
            threshold => 200,
            rules => #{
                enabled => false,
                max_open_count => WorkerSetting(true, 1),
                min_hours_since_last_open => WorkerSetting(false, 2),
                min_file_size => WorkerSetting(true, 3),
                max_file_size => WorkerSetting(false, 4),
                max_hourly_moving_average => WorkerSetting(true, 5),
                max_daily_moving_average => WorkerSetting(false, 6),
                max_monthly_moving_average => WorkerSetting(true, 7)
            }
        }]],
        middleware_test_utils:calls_of(op_worker_rpc, autocleaning_configure)
    ).


%% Op-worker keeps each setting that a change leaves out, so the change
%% carries only the settings the request gives.
auto_cleaning_is_configured_partially() ->
    ?assertEqual(ok, configure(#{
        <<"threshold">> => 300, <<"rules">> => #{<<"maxFileSize">> => #{<<"value">> => 10}}
    })),
    ?assertEqual(
        [[?WORKER_NODE, ?SPACE_ID, #{
            threshold => 300, rules => #{max_file_size => #{value => 10}}
        }]],
        middleware_test_utils:calls_of(op_worker_rpc, autocleaning_configure)
    ).


empty_configuration_asks_the_worker_nothing() ->
    ?assertEqual(ok, configure(#{})),
    ?assertEqual([], middleware_test_utils:calls(op_worker_rpc)).


status_is_read_through_the_worker() ->
    ?assertEqual(
        #{<<"lastRunStatus">> => <<"completed">>, <<"spaceOccupancy">> => 1024},
        middleware_test_utils:json_body(
            middleware_test_utils:get(<<?AUTO_CLEANING, "/status">>, ?MEMBER_CLIENT([]))
        )
    ).


cleaning_begun_by_op_worker_is_answered_with_its_report() ->
    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_202_ACCEPTED,
            headers = #{<<"location">> =>
                <<?REST_API_PREFIX, ?AUTO_CLEANING, "/reports/report1">>},
            body = #{<<"reportId">> => ?REPORT_ID}
        }},
        start_cleaning()
    ),
    ?assertEqual(
        [[?SPACE_ID]], middleware_test_utils:calls_of(op_worker_rpc, autocleaning_force_run)
    ).


%% Op-worker finds a cleaning needless when there is nothing to clean or one
%% already runs: no report begins.
cleaning_with_nothing_to_clean_is_answered_without_a_report() ->
    meck:expect(op_worker_rpc, autocleaning_force_run, fun(?SPACE_ID) ->
        {error, nothing_to_clean}
    end),
    ?assertEqual(ok, start_cleaning()).


cleaning_while_another_runs_is_answered_without_a_report() ->
    meck:expect(op_worker_rpc, autocleaning_force_run, fun(?SPACE_ID) ->
        {error, {already_started, <<"report0">>}}
    end),
    ?assertEqual(ok, start_cleaning()).


cleaning_is_cancelled() ->
    ?assertEqual(ok, middleware_test_utils:post(
        <<?AUTO_CLEANING, "/cancel">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
    )),
    ?assertEqual(
        [[?SPACE_ID]], middleware_test_utils:calls_of(op_worker_rpc, autocleaning_cancel_run)
    ).


reports_are_listed() ->
    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_200_OK, body = #{<<"ids">> => [?REPORT_ID, <<"report2">>]}
        }},
        % the parameters of a GET come in its query string, so as strings
        middleware_test_utils:request('GET', <<?AUTO_CLEANING, "/reports">>, ?MEMBER_CLIENT([]), #{
            <<"offset">> => <<"5">>, <<"limit">> => <<"10">>, <<"index">> => <<"report0">>
        })
    ),
    ?assertEqual(
        [[?SPACE_ID, <<"report0">>, 5, 10]],
        middleware_test_utils:calls_of(op_worker_rpc, autocleaning_list_reports)
    ).


reports_are_listed_from_the_first_one_by_default() ->
    ?assertMatch(
        {ok, #rest_resp{code = ?HTTP_200_OK}},
        middleware_test_utils:get(<<?AUTO_CLEANING, "/reports">>, ?MEMBER_CLIENT([]))
    ),
    ?assertEqual(
        [[?SPACE_ID, undefined, 0, all]],
        middleware_test_utils:calls_of(op_worker_rpc, autocleaning_list_reports)
    ).


report_is_read_through_the_worker() ->
    ?assertEqual(
        #{
            <<"id">> => ?REPORT_ID,
            <<"index">> => <<"index1">>,
            <<"startedAt">> => <<"2026-11-24T10:00:00Z">>,
            <<"stoppedAt">> => null,
            <<"status">> => <<"active">>,
            <<"releasedBytes">> => 100,
            <<"bytesToRelease">> => 300,
            <<"filesNumber">> => 2
        },
        middleware_test_utils:json_body(middleware_test_utils:get(
            <<?AUTO_CLEANING, "/reports/report1">>, ?MEMBER_CLIENT([])
        ))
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
%% Before each test op-worker answers each read of the space's auto-cleaning,
%% takes each change, and begins a cleaning when asked; an action other than
%% the seven of auto-cleaning fails.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset([op_worker_rpc | ?MOCKED_WITH_PASSTHROUGH]),
    middleware_test_utils:process_runs(Handlers),

    middleware_test_executor:fails_unannounced(),
    middleware_test_executor:runs_steps_in_place([{?SERVICE_OP, Action} || Action <- [
        get_auto_cleaning_configuration, configure_auto_cleaning, get_auto_cleaning_status,
        start_auto_cleaning, cancel_auto_cleaning, get_auto_cleaning_reports,
        get_auto_cleaning_report
    ]]),

    meck:expect(nodes, any, fun(?SERVICE_OPW) -> {ok, ?WORKER_NODE} end),
    worker_reads_the_auto_cleaning(),
    worker_takes_changes().


%% @private
worker_reads_the_auto_cleaning() ->
    meck:expect(op_worker_rpc, autocleaning_get_configuration, fun(?WORKER_NODE, ?SPACE_ID) ->
        ?CONFIGURATION
    end),
    meck:expect(op_worker_rpc, autocleaning_status, fun(?SPACE_ID) -> ?STATUS end),
    meck:expect(op_worker_rpc, autocleaning_list_reports, fun(?SPACE_ID, _Index, _Offset, _Limit) ->
        {ok, [?REPORT_ID, <<"report2">>]}
    end),
    meck:expect(op_worker_rpc, autocleaning_get_run_report, fun(?REPORT_ID) -> {ok, ?REPORT} end).


%% @private
worker_takes_changes() ->
    meck:expect(op_worker_rpc, autocleaning_configure, fun(_Node, _SpaceId, _Configuration) ->
        ok
    end),
    meck:expect(op_worker_rpc, autocleaning_force_run, fun(_SpaceId) -> {ok, ?REPORT_ID} end),
    meck:expect(op_worker_rpc, autocleaning_cancel_run, fun(_SpaceId) -> ok end).


%% @private
configure(Request) ->
    middleware_test_utils:patch(
        <<?AUTO_CLEANING, "/configuration">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), Request
    ).


%% @private
start_cleaning() ->
    middleware_test_utils:post(
        <<?AUTO_CLEANING, "/start">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
    ).


%% @private
handlers() ->
    middleware_test_utils:handlers_of(middleware_test_utils:routes_of(?ROUTES)).


%% @private
%% Every endpoint of auto-cleaning, with the space and the report in place of
%% the bindings of its path.
endpoints() ->
    [{Method, Path} || {_ClusterType, Method, Path} <- middleware_test_utils:endpoints_of(
        middleware_test_utils:routes_of(?ROUTES),
        #{<<"id">> => ?SPACE_ID, <<"report_id">> => ?REPORT_ID}
    )].
