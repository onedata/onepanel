%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a space's storage import, down to
%%% the mocked process/1 of their handlers.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_storage_import_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-define(INFO_HANDLER, space_auto_storage_import_info_get_middleware_handler).
-define(STATS_HANDLER, space_auto_storage_import_stats_get_middleware_handler).
-define(START_HANDLER, space_force_start_auto_storage_import_scan_create_middleware_handler).
-define(STOP_HANDLER, space_force_stop_auto_storage_import_scan_create_middleware_handler).
-define(EXAMPLE_HANDLER, space_manual_storage_import_example_get_middleware_handler).
-define(HANDLERS, [
    ?INFO_HANDLER, ?STATS_HANDLER, ?START_HANDLER, ?STOP_HANDLER, ?EXAMPLE_HANDLER
]).

-define(STORAGE_IMPORT, "/provider/spaces/space1/storage-import").
-define(STATS_PATH, <<?STORAGE_IMPORT, "/auto/stats">>).
-define(ENDPOINTS, [
    {'GET', <<?STORAGE_IMPORT, "/auto/info">>},
    {'GET', ?STATS_PATH},
    {'POST', <<?STORAGE_IMPORT, "/auto/force-start">>},
    {'POST', <<?STORAGE_IMPORT, "/auto/force-stop">>},
    {'GET', <<?STORAGE_IMPORT, "/manual/example">>}
]).


%%%===================================================================
%%% Tests
%%%===================================================================


storage_import_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun info_of_the_auto_import_is_returned/0,
        fun stats_of_the_auto_import_are_returned/0,
        fun stats_of_an_unknown_period_are_refused/0,
        fun stats_of_an_unknown_metric_are_refused/0,
        fun stats_need_a_period_and_metrics/0,
        fun scan_is_started/0,
        fun scan_is_stopped/0,
        fun example_of_a_manual_import_is_returned/0
    ]
    ++ every_endpoint_needs_op_worker_healthy()
    ++ every_endpoint_needs_the_other_services_healthy()
    }}.


info_of_the_auto_import_is_returned() ->
    Info = #{<<"status">> => <<"completed">>, <<"createdFiles">> => 10},
    middleware_test_utils:mock_process(?INFO_HANDLER, {ok, Info}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Info}},
        middleware_test_utils:get(<<?STORAGE_IMPORT, "/auto/info">>, ?MEMBER_CLIENT([]))
    ).


stats_of_the_auto_import_are_returned() ->
    Stats = #{<<"queueLength">> => #{<<"values">> => [0, 1, 2]}},
    middleware_test_utils:mock_process(?STATS_HANDLER, {ok, Stats}),

    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Stats}},
        get_stats(<<"hour">>, <<"queueLength,createdFiles">>)
    ),
    ?assertEqual(
        #{period => <<"hour">>, metrics => <<"queueLength,createdFiles">>},
        middleware_test_utils:input_given_to_process(?STATS_HANDLER)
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


scan_is_started() ->
    middleware_test_utils:mock_process(?START_HANDLER, ok),
    ?assertEqual(ok, middleware_test_utils:post(
        <<?STORAGE_IMPORT, "/auto/force-start">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
    )).


scan_is_stopped() ->
    middleware_test_utils:mock_process(?STOP_HANDLER, ok),
    ?assertEqual(ok, middleware_test_utils:post(
        <<?STORAGE_IMPORT, "/auto/force-stop">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{}
    )).


example_of_a_manual_import_is_returned() ->
    Example = #{<<"curl">> => <<"curl -X POST ...">>},
    middleware_test_utils:mock_process(?EXAMPLE_HANDLER, {ok, Example}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Example}},
        middleware_test_utils:get(<<?STORAGE_IMPORT, "/manual/example">>, ?MEMBER_CLIENT([]))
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
%% The parameters of a GET come in its query string.
get_stats(Period, Metrics) ->
    middleware_test_utils:request('GET', ?STATS_PATH, ?MEMBER_CLIENT([]), #{
        <<"period">> => Period, <<"metrics">> => Metrics
    }).


%% @private
title(Condition, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [Condition, Method, Path])).
