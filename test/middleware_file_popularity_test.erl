%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a space's file popularity. The
%%% handlers' process/1 run; a read goes down to the mocked calls of op-worker
%%% through the step of service_oneprovider, and a change stops at the mocked
%%% service executor, which starts it as a task.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_file_popularity_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

%% The routes of file popularity, as middleware_test_utils:routes_of/1 selects them.
-define(ROUTES, {route_modules, [file_popularity_rest_routes]}).

-define(MOCKED_WITH_PASSTHROUGH, [middleware_handler_utils, nodes]).

-define(WORKER_NODE, 'op_worker@host1').

-define(SPACE_ID, <<"space1">>).

-define(CONFIGURATION_PATH, <<"/provider/spaces/space1/file-popularity/configuration">>).

-define(EXAMPLE_QUERY, <<"curl https://op.example.com/popularity/space1">>).


%%%===================================================================
%%% Tests
%%%===================================================================


file_popularity_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun configuration_is_read_through_the_worker/0,
        fun configuration_the_worker_cannot_read_fails_the_request/0,
        fun configuration_change_is_answered_with_its_task/0,
        fun configuration_change_carries_only_the_values_given/0
    ]
    ++ middleware_test_utils:every_endpoint_needs_healthy(?SERVICE_OPW, endpoints(), #{})
    ++ middleware_test_utils:every_endpoint_needs_healthy(
        all_healthy_ignoring_ones3, endpoints(), #{}
    )
    }}.


configuration_is_read_through_the_worker() ->
    ?assertEqual(
        #{
            <<"enabled">> => true,
            <<"exampleQuery">> => ?EXAMPLE_QUERY,
            <<"lastOpenHourWeight">> => 1.5,
            <<"avgOpenCountPerDayWeight">> => 2.5,
            <<"maxAvgOpenCountPerDay">> => 30.0
        },
        middleware_test_utils:json_body(
            middleware_test_utils:get(?CONFIGURATION_PATH, ?MEMBER_CLIENT([]))
        )
    ).


%% Op-worker fails to read the configuration only on an error of its
%% datastore, which the panel doesn't handle: the step crashes.
configuration_the_worker_cannot_read_fails_the_request() ->
    meck:expect(op_worker_rpc, file_popularity_api_get_configuration, fun
        (?WORKER_NODE, ?SPACE_ID) -> {error, timeout}
    end),
    ?assertEqual(
        ?ERR_ON_NODES(?ERR_INTERNAL_SERVER_ERROR(undefined), [<<"host1">>]),
        % the panel logs the crash, which stays out of the tests' output
        middleware_test_utils:without_logging(fun() ->
            middleware_test_utils:get(?CONFIGURATION_PATH, ?MEMBER_CLIENT([]))
        end)
    ).


%% Each value differs, so a value passed under another key shows.
configuration_change_is_answered_with_its_task() ->
    middleware_test_executor:starts_task(),
    ?assertEqual(?TASK_STARTED, configure(#{
        <<"enabled">> => true,
        <<"lastOpenHourWeight">> => 1.5,
        <<"avgOpenCountPerDayWeight">> => 2.5,
        <<"maxAvgOpenCountPerDay">> => 30.0
    })),
    ?assertEqual(
        [?SERVICE_OP, configure_file_popularity, #{
            space_id => ?SPACE_ID,
            enabled => true,
            last_open_hour_weight => 1.5,
            avg_open_count_per_day_weight => 2.5,
            max_avg_open_count_per_day => 30.0
        }],
        middleware_test_executor:started_action()
    ).


%% Op-worker keeps each value that a change leaves out, so the change
%% carries only the values the request gives.
configuration_change_carries_only_the_values_given() ->
    middleware_test_executor:starts_task(),
    ?assertEqual(?TASK_STARTED, configure(#{<<"lastOpenHourWeight">> => 3.0})),
    ?assertEqual(
        [?SERVICE_OP, configure_file_popularity, #{
            space_id => ?SPACE_ID, last_open_hour_weight => 3.0
        }],
        middleware_test_executor:started_action()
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
%% Before each test op-worker answers the read of the space's configuration
%% of file popularity; an action other than that read fails, and so does a
%% change until the test lets the executor start it.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset([op_worker_rpc | ?MOCKED_WITH_PASSTHROUGH]),
    middleware_test_utils:process_runs(Handlers),

    middleware_test_executor:fails_unannounced(),
    middleware_test_executor:runs_steps_in_place([
        {?SERVICE_OP, get_file_popularity_configuration}
    ]),

    meck:expect(nodes, any, fun(?SERVICE_OPW) -> {ok, ?WORKER_NODE} end),
    meck:expect(op_worker_rpc, file_popularity_api_get_configuration, fun
        (?WORKER_NODE, ?SPACE_ID) ->
            {ok, #{
                enabled => true,
                example_query => ?EXAMPLE_QUERY,
                last_open_hour_weight => 1.5,
                avg_open_count_per_day_weight => 2.5,
                max_avg_open_count_per_day => 30.0
            }}
    end).


%% @private
configure(Request) ->
    middleware_test_utils:patch(?CONFIGURATION_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), Request).


%% @private
handlers() ->
    middleware_test_utils:handlers_of(middleware_test_utils:routes_of(?ROUTES)).


%% @private
%% Every endpoint of file popularity, with the space in place of the binding
%% of its path.
endpoints() ->
    [{Method, Path} || {_ClusterType, Method, Path} <- middleware_test_utils:endpoints_of(
        middleware_test_utils:routes_of(?ROUTES), #{<<"id">> => ?SPACE_ID}
    )].
