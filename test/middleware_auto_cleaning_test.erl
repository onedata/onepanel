%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a space's auto-cleaning, down to the
%%% mocked process/1 of their handlers; the start of a cleaning, whose
%%% answer depends on what its step returns, down to the mocked executor.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_auto_cleaning_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include("names.hrl").
-include("service.hrl").

-define(CONFIGURATION_HANDLER, space_auto_cleaning_configuration_get_middleware_handler).
-define(CONFIGURE_HANDLER, space_auto_cleaning_configuration_update_middleware_handler).
-define(STATUS_HANDLER, space_auto_cleaning_status_get_middleware_handler).
-define(START_HANDLER, space_start_auto_cleaning_create_middleware_handler).
-define(CANCEL_HANDLER, space_cancel_auto_cleaning_create_middleware_handler).
-define(REPORTS_HANDLER, space_auto_cleaning_reports_list_get_middleware_handler).
-define(REPORT_HANDLER, space_auto_cleaning_report_get_middleware_handler).
-define(HANDLERS, [
    ?CONFIGURATION_HANDLER, ?CONFIGURE_HANDLER, ?STATUS_HANDLER, ?START_HANDLER, ?CANCEL_HANDLER,
    ?REPORTS_HANDLER, ?REPORT_HANDLER
]).

-define(AUTO_CLEANING, "/provider/spaces/space1/auto-cleaning").
-define(ENDPOINTS, [
    {'GET', <<?AUTO_CLEANING, "/configuration">>},
    {'PATCH', <<?AUTO_CLEANING, "/configuration">>},
    {'GET', <<?AUTO_CLEANING, "/status">>},
    {'POST', <<?AUTO_CLEANING, "/start">>},
    {'POST', <<?AUTO_CLEANING, "/cancel">>},
    {'GET', <<?AUTO_CLEANING, "/reports">>},
    {'GET', <<?AUTO_CLEANING, "/reports/report1">>}
]).


%%%===================================================================
%%% Tests
%%%===================================================================


auto_cleaning_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun configuration_is_returned/0,
        fun auto_cleaning_is_configured/0,
        fun status_is_returned/0,
        fun started_cleaning_is_answered_with_its_report/0,
        fun cleaning_begun_by_op_worker_is_answered_with_its_report/0,
        fun cleaning_needless_to_op_worker_is_answered_without_a_report/0,
        fun cleaning_is_cancelled/0,
        fun reports_are_listed/0,
        fun reports_are_listed_from_the_first_one_by_default/0,
        fun report_is_returned/0
    ]
    ++ every_endpoint_needs_op_worker_healthy()
    ++ every_endpoint_needs_the_other_services_healthy()
    }}.


configuration_is_returned() ->
    Configuration = #{<<"enabled">> => true, <<"target">> => 100, <<"threshold">> => 200},
    middleware_test_utils:mock_process(?CONFIGURATION_HANDLER, {ok, Configuration}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Configuration}},
        middleware_test_utils:get(<<?AUTO_CLEANING, "/configuration">>, ?MEMBER_CLIENT([]))
    ).


auto_cleaning_is_configured() ->
    middleware_test_utils:mock_process(?CONFIGURE_HANDLER, ok),

    ?assertEqual(ok, middleware_test_utils:patch(
        <<?AUTO_CLEANING, "/configuration">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
            <<"enabled">> => true,
            <<"target">> => 100,
            <<"threshold">> => 200,
            <<"rules">> => #{
                <<"enabled">> => true,
                <<"maxOpenCount">> => #{<<"enabled">> => true, <<"value">> => 5},
                <<"minFileSize">> => #{<<"enabled">> => false}
            }
        }
    )),
    ?assertEqual(
        #{
            enabled => true,
            target => 100,
            threshold => 200,
            rules => #{
                enabled => true,
                maxOpenCount => #{enabled => true, value => 5},
                minFileSize => #{enabled => false}
            }
        },
        middleware_test_utils:input_given_to_process(?CONFIGURE_HANDLER)
    ).


status_is_returned() ->
    Status = #{<<"spaceOccupancy">> => 1024, <<"lastRunStatus">> => <<"completed">>},
    middleware_test_utils:mock_process(?STATUS_HANDLER, {ok, Status}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Status}},
        middleware_test_utils:get(<<?AUTO_CLEANING, "/status">>, ?MEMBER_CLIENT([]))
    ).


started_cleaning_is_answered_with_its_report() ->
    middleware_test_utils:mock_process(?START_HANDLER, {ok, <<"report1">>}),
    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_202_ACCEPTED,
            headers = #{<<"location">> =>
                <<?REST_API_PREFIX, ?AUTO_CLEANING, "/reports/report1">>},
            body = #{<<"reportId">> => <<"report1">>}
        }},
        middleware_test_utils:post(
            <<?AUTO_CLEANING, "/start">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
        )
    ).


cleaning_begun_by_op_worker_is_answered_with_its_report() ->
    process_runs(?START_HANDLER),
    executor_answers_the_start_with({ok, <<"report1">>}),
    ?assertMatch(
        {ok, #rest_resp{code = ?HTTP_202_ACCEPTED, body = #{<<"reportId">> := <<"report1">>}}},
        start_cleaning()
    ),
    ?assertMatch(
        #{space_id := <<"space1">>},
        meck:capture(first, service, apply_sync, [?SERVICE_OP, start_auto_cleaning, '_'], 3)
    ).


%% Op-worker finds a cleaning needless when there is nothing to clean or one
%% already runs: no report begins.
cleaning_needless_to_op_worker_is_answered_without_a_report() ->
    process_runs(?START_HANDLER),
    executor_answers_the_start_with(no_need),
    ?assertEqual(ok, start_cleaning()).


cleaning_is_cancelled() ->
    middleware_test_utils:mock_process(?CANCEL_HANDLER, ok),
    ?assertEqual(ok, middleware_test_utils:post(
        <<?AUTO_CLEANING, "/cancel">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
    )).


reports_are_listed() ->
    middleware_test_utils:mock_process(?REPORTS_HANDLER, {ok, [<<"report1">>, <<"report2">>]}),

    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_200_OK, body = #{<<"ids">> => [<<"report1">>, <<"report2">>]}
        }},
        % the parameters of a GET come in its query string, so as strings
        middleware_test_utils:request('GET', <<?AUTO_CLEANING, "/reports">>, ?MEMBER_CLIENT([]), #{
            <<"offset">> => <<"5">>, <<"limit">> => <<"10">>, <<"index">> => <<"report0">>
        })
    ),
    ?assertEqual(
        #{offset => 5, limit => 10, index => <<"report0">>},
        middleware_test_utils:input_given_to_process(?REPORTS_HANDLER)
    ).


reports_are_listed_from_the_first_one_by_default() ->
    middleware_test_utils:mock_process(?REPORTS_HANDLER, {ok, []}),
    middleware_test_utils:get(<<?AUTO_CLEANING, "/reports">>, ?MEMBER_CLIENT([])),
    ?assertEqual(#{offset => 0}, middleware_test_utils:input_given_to_process(?REPORTS_HANDLER)).


report_is_returned() ->
    Report = #{<<"id">> => <<"report1">>, <<"status">> => <<"completed">>},
    middleware_test_utils:mock_process(?REPORT_HANDLER, {ok, Report}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Report}},
        middleware_test_utils:get(<<?AUTO_CLEANING, "/reports/report1">>, ?MEMBER_CLIENT([]))
    ).


%% @private
every_endpoint_needs_op_worker_healthy() ->
    [{title("op-worker down", Endpoint), fun() ->
        meck:expect(service, is_healthy, fun(?SERVICE_OPW) -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS].


%% @private
every_endpoint_needs_the_other_services_healthy() ->
    [{title("another service down", Endpoint), fun() ->
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(?HANDLERS).


%% @private
reset() ->
    middleware_test_utils:reset(?HANDLERS).


%% @private
start_cleaning() ->
    middleware_test_utils:post(
        <<?AUTO_CLEANING, "/start">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
    ).


%% @private
%% Lets the handler's own process/1 run in place of the mock that reset/0 sets.
process_runs(Handler) ->
    meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end).


%% @private
%% What the executor returns for the start of a cleaning whose one step gave
%% the result on the host of the test.
executor_answers_the_start_with(Result) ->
    meck:expect(service, apply_sync, fun(?SERVICE_OP, start_auto_cleaning, _Ctx) -> [
        #step_begin{module = service_oneprovider, function = start_auto_cleaning},
        #step_end{
            module = service_oneprovider, function = start_auto_cleaning,
            good_bad_results = {[{'onepanel@host1', Result}], []}
        },
        #action_end{service = ?SERVICE_OP, action = start_auto_cleaning, result = ok}
    ] end).


%% @private
title(Condition, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [Condition, Method, Path])).
