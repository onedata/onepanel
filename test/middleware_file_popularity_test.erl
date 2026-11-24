%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a space's file popularity, down to
%%% the mocked process/1 of their handlers.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_file_popularity_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-define(CONFIGURATION_HANDLER, space_file_popularity_configuration_get_middleware_handler).
-define(CONFIGURE_HANDLER, space_file_popularity_configuration_update_middleware_handler).
-define(HANDLERS, [?CONFIGURATION_HANDLER, ?CONFIGURE_HANDLER]).

-define(CONFIGURATION_PATH, <<"/provider/spaces/space1/file-popularity/configuration">>).
-define(ENDPOINTS, [{'GET', ?CONFIGURATION_PATH}, {'PATCH', ?CONFIGURATION_PATH}]).


%%%===================================================================
%%% Tests
%%%===================================================================


file_popularity_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun configuration_is_returned/0,
        fun configuration_change_is_answered_with_its_task/0
    ]
    ++ middleware_test_utils:every_endpoint_needs_healthy(?SERVICE_OPW, ?ENDPOINTS, #{})
    ++ middleware_test_utils:every_endpoint_needs_healthy(
        all_healthy_ignoring_ones3, ?ENDPOINTS, #{}
    )
    }}.


configuration_is_returned() ->
    Configuration = #{<<"enabled">> => true, <<"lastOpenHourWeight">> => 1.0},
    middleware_test_utils:mock_process(?CONFIGURATION_HANDLER, {ok, Configuration}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Configuration}},
        middleware_test_utils:get(?CONFIGURATION_PATH, ?MEMBER_CLIENT([]))
    ).


configuration_change_is_answered_with_its_task() ->
    middleware_test_utils:mock_process(?CONFIGURE_HANDLER, {ok, <<"task1">>}),

    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_202_ACCEPTED,
            headers = #{<<"location">> => <<?REST_API_PREFIX, "/tasks/task1">>},
            body = #{<<"taskId">> => <<"task1">>}
        }},
        middleware_test_utils:patch(?CONFIGURATION_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
            <<"enabled">> => true,
            <<"lastOpenHourWeight">> => 1.5,
            <<"avgOpenCountPerDayWeight">> => 2.5,
            <<"maxAvgOpenCountPerDay">> => 30.0
        })
    ),
    ?assertEqual(
        #{
            enabled => true,
            lastOpenHourWeight => 1.5,
            avgOpenCountPerDayWeight => 2.5,
            maxAvgOpenCountPerDay => 30.0
        },
        middleware_test_utils:input_given_to_process(?CONFIGURE_HANDLER)
    ).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(?HANDLERS).


%% @private
reset() ->
    middleware_test_utils:reset(?HANDLERS).
