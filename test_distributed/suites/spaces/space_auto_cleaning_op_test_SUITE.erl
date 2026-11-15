%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of a space's auto-cleaning in a Oneprovider and of the file
%%% popularity that it needs: what configuring them, starting a cleaning and
%%% reading its state do in the provider, and what they refuse.
%%% @end
%%%-------------------------------------------------------------------
-module(space_auto_cleaning_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, groups/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    file_popularity_is_disabled_by_default/1,
    file_popularity_is_configured/1,

    new_space_has_no_auto_cleaning_configuration/1,
    auto_cleaning_is_configured/1,
    auto_cleaning_is_configured_partially/1,
    auto_cleaning_is_not_configured_without_file_popularity/1,
    target_above_the_threshold_is_refused/1,
    threshold_above_the_support_size_is_refused/1,
    negative_target_is_refused/1,
    negative_value_of_a_rule_is_refused/1,
    disabling_file_popularity_disables_auto_cleaning/1,
    status_of_a_space_never_cleaned_is_returned/1,
    cleaning_with_nothing_to_clean_starts_no_run/1,
    cleaning_is_not_started_while_disabled/1,
    cleaning_is_not_started_without_file_popularity/1,
    cancelling_without_a_run_changes_nothing/1,
    space_never_cleaned_has_no_reports/1,
    unknown_report_is_not_returned/1
]).

all() -> [
    {group, file_popularity},
    {group, auto_cleaning}
].

groups() -> [
    {file_popularity, [], [
        file_popularity_is_disabled_by_default,
        file_popularity_is_configured
    ]},
    {auto_cleaning, [], [
        new_space_has_no_auto_cleaning_configuration,
        auto_cleaning_is_configured,
        auto_cleaning_is_configured_partially,
        auto_cleaning_is_not_configured_without_file_popularity,
        target_above_the_threshold_is_refused,
        threshold_above_the_support_size_is_refused,
        negative_target_is_refused,
        negative_value_of_a_rule_is_refused,
        disabling_file_popularity_disables_auto_cleaning,
        status_of_a_space_never_cleaned_is_returned,
        cleaning_with_nothing_to_clean_starts_no_run,
        cleaning_is_not_started_while_disabled,
        cleaning_is_not_started_without_file_popularity,
        cancelling_without_a_run_changes_nothing,
        space_never_cleaned_has_no_reports,
        unknown_report_is_not_returned
    ]}
].

-define(PROVIDER_SELECTOR, krakow).
-define(STORAGE_NAME, <<"posix">>).
-define(SUPPORT_SIZE, 300000000).

-define(ATTEMPTS, 60).


%%%===================================================================
%%% File popularity
%%%===================================================================


file_popularity_is_disabled_by_default(_Config) ->
    SpaceId = create_and_support_space(),
    ?assertMatch({ok, ?HTTP_200_OK, _, #{<<"enabled">> := false}}, get_file_popularity(SpaceId)).


file_popularity_is_configured(_Config) ->
    SpaceId = create_and_support_space(),

    ?assertMatch(
        {ok, ?HTTP_202_ACCEPTED, _, #{<<"taskId">> := _}},
        configure_file_popularity(SpaceId, #{
            <<"enabled">> => true,
            <<"lastOpenHourWeight">> => 1.5,
            <<"avgOpenCountPerDayWeight">> => 2.5,
            <<"maxAvgOpenCountPerDay">> => 30.5
        })
    ),

    % the change is applied by the task that the request started
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{
            <<"enabled">> := true,
            <<"lastOpenHourWeight">> := 1.5,
            <<"avgOpenCountPerDayWeight">> := 2.5,
            <<"maxAvgOpenCountPerDay">> := 30.5
        }},
        get_file_popularity(SpaceId),
        ?ATTEMPTS
    ).


%%%===================================================================
%%% Auto-cleaning
%%%===================================================================


new_space_has_no_auto_cleaning_configuration(_Config) ->
    SpaceId = create_and_support_space(),
    ?assertEqual({ok, #{}}, configuration_of(SpaceId)).


auto_cleaning_is_configured(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),
    Configuration = full_configuration(),

    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, configure_auto_cleaning(SpaceId, Configuration)),

    ?assertEqual({ok, Configuration}, configuration_of(SpaceId)).


auto_cleaning_is_configured_partially(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),
    Configuration = #{<<"rules">> := Rules} = full_configuration(),
    {ok, ?HTTP_204_NO_CONTENT, _, _} = configure_auto_cleaning(SpaceId, Configuration),

    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, configure_auto_cleaning(SpaceId, #{
        <<"threshold">> => 3000,
        <<"rules">> => #{<<"maxOpenCount">> => #{<<"value">> => 11}}
    })),

    ?assertEqual(
        {ok, Configuration#{
            <<"threshold">> => 3000,
            <<"rules">> => Rules#{<<"maxOpenCount">> => #{<<"enabled">> => true, <<"value">> => 11}}
        }},
        configuration_of(SpaceId)
    ).


auto_cleaning_is_not_configured_without_file_popularity(_Config) ->
    SpaceId = create_and_support_space(),

    assert_refused(
        ?ERR_ON_NODES(?ERR_FILE_POPULARITY_DISABLED, provider_hostnames()),
        configure_auto_cleaning(SpaceId, full_configuration())
    ),
    ?assertEqual({ok, #{}}, configuration_of(SpaceId)).


target_above_the_threshold_is_refused(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),

    assert_refused(
        ?ERR_ON_NODES(?ERR_BAD_VALUE_TOO_HIGH(<<"target">>, 2000), provider_hostnames()),
        configure_auto_cleaning(SpaceId, #{
            <<"enabled">> => true, <<"target">> => 2001, <<"threshold">> => 2000
        })
    ),
    ?assertEqual({ok, #{}}, configuration_of(SpaceId)).


threshold_above_the_support_size_is_refused(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),

    assert_refused(
        ?ERR_ON_NODES(
            ?ERR_BAD_VALUE_TOO_HIGH(<<"threshold">>, ?SUPPORT_SIZE), provider_hostnames()
        ),
        configure_auto_cleaning(SpaceId, #{
            <<"enabled">> => true, <<"target">> => 1000, <<"threshold">> => ?SUPPORT_SIZE + 1
        })
    ),
    ?assertEqual({ok, #{}}, configuration_of(SpaceId)).


negative_target_is_refused(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),

    assert_refused(
        ?ERR_ON_NODES(?ERR_BAD_VALUE_TOO_LOW(<<"target">>, 0), provider_hostnames()),
        configure_auto_cleaning(SpaceId, #{
            <<"enabled">> => true, <<"target">> => -1, <<"threshold">> => 2000
        })
    ),
    ?assertEqual({ok, #{}}, configuration_of(SpaceId)).


negative_value_of_a_rule_is_refused(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),

    ?assertMatch(
        {ok, ?HTTP_400_BAD_REQUEST, _, #{<<"error">> := #{
            <<"id">> := <<"errorOnNodes">>,
            <<"details">> := #{<<"error">> := #{<<"id">> := <<"badValueTooLow">>}}
        }}},
        configure_auto_cleaning(SpaceId, #{
            <<"enabled">> => true, <<"target">> => 1000, <<"threshold">> => 2000,
            <<"rules">> => #{<<"maxOpenCount">> => #{<<"enabled">> => true, <<"value">> => -1}}
        })
    ),
    ?assertEqual({ok, #{}}, configuration_of(SpaceId)).


disabling_file_popularity_disables_auto_cleaning(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),
    Configuration = full_configuration(),
    {ok, ?HTTP_204_NO_CONTENT, _, _} = configure_auto_cleaning(SpaceId, Configuration),

    ?assertMatch(
        {ok, ?HTTP_202_ACCEPTED, _, _},
        configure_file_popularity(SpaceId, #{<<"enabled">> => false})
    ),

    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{<<"enabled">> := false}}, get_file_popularity(SpaceId), ?ATTEMPTS
    ),
    ?assertEqual(
        {ok, Configuration#{<<"enabled">> => false}}, configuration_of(SpaceId), ?ATTEMPTS
    ).


status_of_a_space_never_cleaned_is_returned(_Config) ->
    SpaceId = create_and_support_space(),
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{<<"lastRunStatus">> := null, <<"spaceOccupancy">> := 0}},
        get_status(SpaceId)
    ).


cleaning_with_nothing_to_clean_starts_no_run(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),
    {ok, ?HTTP_204_NO_CONTENT, _, _} = configure_auto_cleaning(SpaceId, full_configuration()),

    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, start_cleaning(SpaceId)),

    ?assertMatch({ok, ?HTTP_200_OK, _, #{<<"ids">> := []}}, list_reports(SpaceId)).


cleaning_is_not_started_while_disabled(_Config) ->
    SpaceId = create_and_support_space(),
    enable_file_popularity(SpaceId),

    assert_refused(
        ?ERR_ON_NODES(?ERR_AUTO_CLEANING_DISABLED, provider_hostnames()),
        start_cleaning(SpaceId)
    ).


cleaning_is_not_started_without_file_popularity(_Config) ->
    SpaceId = create_and_support_space(),

    assert_refused(
        ?ERR_ON_NODES(?ERR_FILE_POPULARITY_DISABLED, provider_hostnames()),
        start_cleaning(SpaceId)
    ).


cancelling_without_a_run_changes_nothing(_Config) ->
    SpaceId = create_and_support_space(),
    {ok, ?HTTP_200_OK, _, StatusBefore} = get_status(SpaceId),

    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, cancel_cleaning(SpaceId)),

    ?assertEqual({ok, ?HTTP_200_OK, StatusBefore}, begin
        {ok, Code, _, Status} = get_status(SpaceId),
        {ok, Code, Status}
    end).


space_never_cleaned_has_no_reports(_Config) ->
    SpaceId = create_and_support_space(),
    ?assertMatch({ok, ?HTTP_200_OK, _, #{<<"ids">> := []}}, list_reports(SpaceId)).


unknown_report_is_not_returned(_Config) ->
    SpaceId = create_and_support_space(),
    assert_refused(
        ?ERR_ON_NODES(?ERROR_NOT_FOUND, provider_hostnames()),
        get_report(SpaceId, <<"unknownReport">>)
    ).



%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{onenv_scenario = "1op"}).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


%%%===================================================================
%%% Requests
%%%===================================================================


%% @private
get_file_popularity(SpaceId) ->
    get(SpaceId, <<"file-popularity/configuration">>).


%% @private
configure_file_popularity(SpaceId, Body) ->
    patch(SpaceId, <<"file-popularity/configuration">>, Body).


%% @private
get_auto_cleaning(SpaceId) ->
    get(SpaceId, <<"auto-cleaning/configuration">>).


%% @private
configure_auto_cleaning(SpaceId, Body) ->
    patch(SpaceId, <<"auto-cleaning/configuration">>, Body).


%% @private
get_status(SpaceId) ->
    get(SpaceId, <<"auto-cleaning/status">>).


%% @private
start_cleaning(SpaceId) ->
    post(SpaceId, <<"auto-cleaning/start">>).


%% @private
cancel_cleaning(SpaceId) ->
    post(SpaceId, <<"auto-cleaning/cancel">>).


%% @private
list_reports(SpaceId) ->
    get(SpaceId, <<"auto-cleaning/reports">>).


%% @private
get_report(SpaceId, ReportId) ->
    get(SpaceId, <<"auto-cleaning/reports/", ReportId/binary>>).


%% @private
get(SpaceId, SubPath) ->
    panel_test_rest:get(?PROVIDER_SELECTOR, path(SpaceId, SubPath), #{auth => root}).


%% @private
patch(SpaceId, SubPath, Body) ->
    panel_test_rest:patch(
        ?PROVIDER_SELECTOR, path(SpaceId, SubPath), #{auth => root, json => Body}
    ).


%% @private
post(SpaceId, SubPath) ->
    panel_test_rest:post(?PROVIDER_SELECTOR, path(SpaceId, SubPath), #{auth => root}).


%% @private
path(SpaceId, SubPath) ->
    <<"/provider/spaces/", SpaceId/binary, "/", SubPath/binary>>.


%% @private
assert_refused(ExpError, {ok, Code, _Headers, Body}) ->
    ?assertEqual({errors:to_http_code(ExpError), ?REST_ERROR(ExpError)}, {Code, Body}).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
%% Every setting of the auto-cleaning, each with a value other than its default.
full_configuration() ->
    Rule = fun(Value) -> #{<<"enabled">> => true, <<"value">> => Value} end,
    #{
        <<"enabled">> => true,
        <<"target">> => 1000,
        <<"threshold">> => 2000,
        <<"rules">> => #{
            <<"enabled">> => true,
            <<"maxOpenCount">> => Rule(1),
            <<"minHoursSinceLastOpen">> => Rule(2),
            <<"minFileSize">> => Rule(3),
            <<"maxFileSize">> => Rule(4),
            <<"maxHourlyMovingAverage">> => Rule(5),
            <<"maxDailyMovingAverage">> => Rule(6),
            <<"maxMonthlyMovingAverage">> => Rule(7)
        }
    }.


%% @private
configuration_of(SpaceId) ->
    {ok, ?HTTP_200_OK, _, Configuration} = get_auto_cleaning(SpaceId),
    {ok, Configuration}.


%% @private
enable_file_popularity(SpaceId) ->
    {ok, ?HTTP_202_ACCEPTED, _, _} = configure_file_popularity(SpaceId, #{<<"enabled">> => true}),
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{<<"enabled">> := true}}, get_file_popularity(SpaceId), ?ATTEMPTS
    ).


%% @private
provider_hostnames() ->
    api_test_utils:to_hostnames(oct_background:get_provider_nodes(?PROVIDER_SELECTOR)).


%% @private
-spec create_and_support_space() -> SpaceId :: binary().
create_and_support_space() ->
    UserId = ozw_test_rpc:create_user(),
    SpaceId = ozw_test_rpc:create_space(UserId, str_utils:rand_hex(12)),
    Token = ozw_test_rpc:create_space_support_token(UserId, SpaceId),
    StorageId = api_test_utils:get_storage_id_by_name(?PROVIDER_SELECTOR, ?STORAGE_NAME),
    SpaceId = panel_test_rpc:support_space(?PROVIDER_SELECTOR, StorageId, Token, ?SUPPORT_SIZE),
    ?assertEqual(
        true, lists:member(SpaceId, opw_test_rpc:get_spaces(?PROVIDER_SELECTOR)), ?ATTEMPTS
    ),
    SpaceId.
