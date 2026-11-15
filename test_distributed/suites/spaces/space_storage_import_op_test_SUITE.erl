%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of a space's storage import in a Oneprovider: what the panel tells
%%% about the scans of an auto import, how it starts and stops them, and the
%%% example it gives for a manual import.
%%% @end
%%%-------------------------------------------------------------------
-module(space_storage_import_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include("onepanel_test_utils.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    info_of_the_auto_import_is_returned/1,
    stats_of_the_auto_import_are_returned/1,
    scan_is_started_on_demand/1,
    stopping_when_no_scan_runs_is_refused/1,
    space_with_a_manual_import_has_no_auto_import_info/1,
    example_of_a_manual_import_is_returned/1
]).

all() -> [
    info_of_the_auto_import_is_returned,
    stats_of_the_auto_import_are_returned,
    scan_is_started_on_demand,
    stopping_when_no_scan_runs_is_refused,
    space_with_a_manual_import_has_no_auto_import_info,
    example_of_a_manual_import_is_returned
].

-define(PROVIDER_SELECTOR, krakow).
-define(SUPPORT_SIZE, 300000000).

-define(ATTEMPTS, 60).


%%%===================================================================
%%% Tests
%%%===================================================================


info_of_the_auto_import_is_returned(_Config) ->
    {SpaceId, _StorageId} = support_space_with_import(<<"auto">>),

    % the first scan starts with the support; the storage's directory is empty
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{
            <<"status">> := <<"completed">>,
            <<"totalScans">> := 1,
            <<"start">> := _,
            <<"stop">> := _,
            <<"createdFiles">> := 0,
            <<"modifiedFiles">> := 0,
            <<"deletedFiles">> := 0,
            <<"failedFiles">> := 0,
            <<"unmodifiedFiles">> := 1
        }},
        get_info(SpaceId),
        ?ATTEMPTS
    ).


stats_of_the_auto_import_are_returned(_Config) ->
    {SpaceId, _StorageId} = support_space_with_import(<<"auto">>),

    {ok, ?HTTP_200_OK, _, Stats} = get_stats(SpaceId, <<"minute">>, <<"queueLength,createdFiles">>),

    ?assertEqual([<<"createdFiles">>, <<"queueLength">>], lists:sort(maps:keys(Stats))),
    ?assertMatch(
        #{<<"lastValueDate">> := _, <<"values">> := [_ | _]}, maps:get(<<"queueLength">>, Stats)
    ).


scan_is_started_on_demand(_Config) ->
    {SpaceId, _StorageId} = support_space_with_import(<<"auto">>),
    await_scans(SpaceId, 1),

    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, start_scan(SpaceId)),

    await_scans(SpaceId, 2).


stopping_when_no_scan_runs_is_refused(_Config) ->
    {SpaceId, _StorageId} = support_space_with_import(<<"auto">>),
    await_scans(SpaceId, 1),

    assert_refused(?ERR_ON_NODES(?ERROR_NOT_FOUND, provider_hostnames()), stop_scan(SpaceId)).


space_with_a_manual_import_has_no_auto_import_info(_Config) ->
    {SpaceId, _StorageId} = support_space_with_import(<<"manual">>),
    assert_refused(?ERR_ON_NODES(?ERROR_NOT_FOUND, provider_hostnames()), get_info(SpaceId)).


example_of_a_manual_import_is_returned(_Config) ->
    {SpaceId, StorageId} = support_space_with_import(<<"manual">>),

    {ok, ?HTTP_200_OK, _, #{<<"curl">> := Curl}} = get_example(SpaceId),

    % the command registers a file of this storage in this space
    ?assertMatch({_, _}, binary:match(Curl, <<"/data/register">>)),
    ?assertMatch({_, _}, binary:match(Curl, SpaceId)),
    ?assertMatch({_, _}, binary:match(Curl, StorageId)).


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
get_info(SpaceId) ->
    get(SpaceId, <<"auto/info">>).


%% @private
get_stats(SpaceId, Period, Metrics) ->
    get(SpaceId, <<"auto/stats?period=", Period/binary, "&metrics=", Metrics/binary>>).


%% @private
start_scan(SpaceId) ->
    post(SpaceId, <<"auto/force-start">>).


%% @private
stop_scan(SpaceId) ->
    post(SpaceId, <<"auto/force-stop">>).


%% @private
get_example(SpaceId) ->
    get(SpaceId, <<"manual/example">>).


%% @private
get(SpaceId, SubPath) ->
    panel_test_rest:get(?PROVIDER_SELECTOR, path(SpaceId, SubPath), #{auth => root}).


%% @private
post(SpaceId, SubPath) ->
    panel_test_rest:post(?PROVIDER_SELECTOR, path(SpaceId, SubPath), #{auth => root}).


%% @private
path(SpaceId, SubPath) ->
    <<"/provider/spaces/", SpaceId/binary, "/storage-import/", SubPath/binary>>.


%% @private
assert_refused(ExpError, {ok, Code, _Headers, Body}) ->
    ?assertEqual({errors:to_http_code(ExpError), ?REST_ERROR(ExpError)}, {Code, Body}).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
await_scans(SpaceId, Count) ->
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{<<"status">> := <<"completed">>, <<"totalScans">> := Count}},
        get_info(SpaceId),
        ?ATTEMPTS
    ).


%% @private
provider_hostnames() ->
    api_test_utils:to_hostnames(oct_background:get_provider_nodes(?PROVIDER_SELECTOR)).


%% @private
%% Supports a new space with an imported storage of its own, empty directory.
-spec support_space_with_import(Mode :: binary()) -> {SpaceId :: binary(), StorageId :: binary()}.
support_space_with_import(Mode) ->
    StorageId = add_imported_storage(),
    UserId = ozw_test_rpc:create_user(),
    SpaceId = ozw_test_rpc:create_space(UserId, str_utils:rand_hex(12)),
    {ok, ?HTTP_201_CREATED, _, _} = panel_test_rest:post(
        ?PROVIDER_SELECTOR, <<"/provider/spaces">>, #{auth => root, json => #{
            <<"token">> => ozw_test_rpc:create_space_support_token(UserId, SpaceId),
            <<"size">> => ?SUPPORT_SIZE,
            <<"storageId">> => StorageId,
            <<"storageImport">> => #{<<"mode">> => Mode}
        }}
    ),
    ?assertEqual(
        true, lists:member(SpaceId, opw_test_rpc:get_spaces(?PROVIDER_SELECTOR)), ?ATTEMPTS
    ),
    {SpaceId, StorageId}.


%% @private
add_imported_storage() ->
    Name = str_utils:rand_hex(8),
    MountPoint = filename:join(?POSIX_MOUNTPOINT, Name),
    ok = ?rpc(?PROVIDER_SELECTOR, filelib:ensure_path(MountPoint)),
    panel_test_rpc:add_storage(?PROVIDER_SELECTOR, #{Name => #{
        <<"type">> => <<"posix">>, <<"mountPoint">> => MountPoint, <<"importedStorage">> => true
    }}).
