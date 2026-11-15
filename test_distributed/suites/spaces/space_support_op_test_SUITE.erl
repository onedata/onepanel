%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of space support in a Oneprovider: what supporting a space,
%%% modifying the support and revoking it do in the provider and in Onezone,
%%% and what they refuse.
%%% @end
%%%-------------------------------------------------------------------
-module(space_support_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include("onepanel_test_utils.hrl").
-include_lib("ctool/include/space_support/support_parameters.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1, init_per_testcase/2, end_per_testcase/2]).

%% tests
-export([
    supported_spaces_are_listed/1,
    details_of_a_supported_space_are_returned/1,
    details_of_an_unknown_space_are_not_returned/1,

    space_is_supported/1,
    space_is_supported_with_accounting/1,
    space_is_supported_without_directory_statistics/1,
    space_is_supported_with_auto_import/1,
    space_is_supported_with_manual_import/1,
    support_smaller_than_the_minimum_of_onezone_is_refused/1,
    support_on_an_unknown_storage_is_refused/1,
    accounting_without_directory_statistics_is_refused/1,
    support_with_a_malformed_token_is_refused/1,
    support_with_a_token_of_another_kind_is_refused/1,
    support_of_an_already_supported_space_is_refused/1,

    support_is_modified/1,
    support_is_shrunk/1,
    directory_statistics_are_disabled/1,
    auto_import_is_reconfigured/1,
    support_is_not_shrunk_below_the_minimum_of_onezone/1,
    support_is_not_shrunk_below_the_occupancy_of_the_space/1,
    accounting_is_not_enabled_without_directory_statistics/1,
    directory_statistics_are_not_disabled_while_accounting_is_enabled/1,
    support_of_an_unknown_space_is_not_modified/1,

    support_is_revoked/1,
    support_of_an_unknown_space_is_not_revoked/1
]).

all() -> [
    supported_spaces_are_listed,
    details_of_a_supported_space_are_returned,
    details_of_an_unknown_space_are_not_returned,

    space_is_supported,
    space_is_supported_with_accounting,
    space_is_supported_without_directory_statistics,
    space_is_supported_with_auto_import,
    space_is_supported_with_manual_import,
    support_smaller_than_the_minimum_of_onezone_is_refused,
    support_on_an_unknown_storage_is_refused,
    accounting_without_directory_statistics_is_refused,
    support_with_a_malformed_token_is_refused,
    support_with_a_token_of_another_kind_is_refused,
    support_of_an_already_supported_space_is_refused,

    support_is_modified,
    support_is_shrunk,
    directory_statistics_are_disabled,
    auto_import_is_reconfigured,
    support_is_not_shrunk_below_the_minimum_of_onezone,
    support_is_not_shrunk_below_the_occupancy_of_the_space,
    accounting_is_not_enabled_without_directory_statistics,
    directory_statistics_are_not_disabled_while_accounting_is_enabled,
    support_of_an_unknown_space_is_not_modified,

    support_is_revoked,
    support_of_an_unknown_space_is_not_revoked
].

-define(PROVIDER_SELECTOR, krakow).
-define(STORAGE_NAME, <<"posix">>).

-define(MIN_SUPPORT_SIZE, 10000000).
-define(SUPPORT_SIZE, 300000000).

-define(ATTEMPTS, 60).

-define(ERROR_DIR_STATS_DISABLED_WHEN_ACCOUNTING_ENABLED, ?ERR_BAD_DATA(
    <<"dirStatsServiceEnabled">>,
    <<"Dir stats service must be enabled if accounting is enabled">>
)).


%%%===================================================================
%%% Tests
%%%===================================================================


supported_spaces_are_listed(_Config) ->
    ?assertEqual([], list_spaces()),

    SpaceIds = [create_and_support_space() || _ <- lists:seq(1, 3)],

    ?assertEqual(lists:sort(SpaceIds), list_spaces()).


details_of_a_supported_space_are_returned(_Config) ->
    SpaceName = str_utils:rand_hex(12),
    {SpaceId, Token} = create_space_and_support_token(SpaceName),
    StorageId = storage_id(),
    panel_test_rpc:support_space(?PROVIDER_SELECTOR, StorageId, Token, ?SUPPORT_SIZE),

    {ok, ?HTTP_200_OK, _, Details} = get_space(SpaceId),

    ?assertEqual(
        (expected_details(SpaceId, SpaceName, StorageId, ?SUPPORT_SIZE, false, true))#{
            <<"dirStatsServiceStatus">> => <<"enabled">>
        },
        Details
    ).


details_of_an_unknown_space_are_not_returned(_Config) ->
    assert_refused(
        ?ERR_ON_NODES(?ERROR_NOT_FOUND, provider_hostnames()),
        get_space(<<"unknownSpace">>)
    ).


space_is_supported(_Config) ->
    SpaceName = str_utils:rand_hex(12),
    {SpaceId, Token} = create_space_and_support_token(SpaceName),
    StorageId = storage_id(),

    ?assertMatch(
        {ok, ?HTTP_201_CREATED, _, #{<<"id">> := SpaceId}},
        support_space(#{
            <<"token">> => Token, <<"size">> => ?SUPPORT_SIZE, <<"storageId">> => StorageId
        })
    ),

    ?assertEqual(
        expected_details(SpaceId, SpaceName, StorageId, ?SUPPORT_SIZE, false, true),
        details_in_the_provider(SpaceId)
    ).


space_is_supported_with_accounting(_Config) ->
    SpaceName = str_utils:rand_hex(12),
    {SpaceId, Token} = create_space_and_support_token(SpaceName),
    StorageId = storage_id(),

    ?assertMatch({ok, ?HTTP_201_CREATED, _, _}, support_space(#{
        <<"token">> => Token, <<"size">> => ?SUPPORT_SIZE, <<"storageId">> => StorageId,
        <<"accountingEnabled">> => true, <<"dirStatsServiceEnabled">> => true
    })),

    ?assertEqual(
        expected_details(SpaceId, SpaceName, StorageId, ?SUPPORT_SIZE, true, true),
        details_in_the_provider(SpaceId)
    ).


space_is_supported_without_directory_statistics(_Config) ->
    SpaceName = str_utils:rand_hex(12),
    {SpaceId, Token} = create_space_and_support_token(SpaceName),
    StorageId = storage_id(),

    ?assertMatch({ok, ?HTTP_201_CREATED, _, _}, support_space(#{
        <<"token">> => Token, <<"size">> => ?SUPPORT_SIZE, <<"storageId">> => StorageId,
        <<"dirStatsServiceEnabled">> => false
    })),

    ?assertEqual(
        expected_details(SpaceId, SpaceName, StorageId, ?SUPPORT_SIZE, false, false),
        details_in_the_provider(SpaceId)
    ).


space_is_supported_with_auto_import(_Config) ->
    {SpaceId, Token} = create_space_and_support_token(str_utils:rand_hex(12)),
    StorageImport = #{<<"mode">> => <<"auto">>, <<"autoStorageImportConfig">> => #{
        <<"maxDepth">> => 3,
        <<"syncAcl">> => true,
        <<"continuousScan">> => true,
        <<"scanInterval">> => 3600,
        <<"detectModifications">> => false,
        <<"detectDeletions">> => false
    }},

    ?assertMatch({ok, ?HTTP_201_CREATED, _, _}, support_space(#{
        <<"token">> => Token, <<"size">> => ?SUPPORT_SIZE,
        <<"storageId">> => add_imported_storage(),
        <<"storageImport">> => StorageImport
    })),

    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{
            <<"importedStorage">> := true, <<"storageImport">> := StorageImport
        }},
        get_space(SpaceId)
    ).


space_is_supported_with_manual_import(_Config) ->
    {SpaceId, Token} = create_space_and_support_token(str_utils:rand_hex(12)),
    StorageImport = #{<<"mode">> => <<"manual">>},

    ?assertMatch({ok, ?HTTP_201_CREATED, _, _}, support_space(#{
        <<"token">> => Token, <<"size">> => ?SUPPORT_SIZE,
        <<"storageId">> => add_imported_storage(),
        <<"storageImport">> => StorageImport
    })),

    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{
            <<"importedStorage">> := true, <<"storageImport">> := StorageImport
        }},
        get_space(SpaceId)
    ).


support_smaller_than_the_minimum_of_onezone_is_refused(_Config) ->
    {SpaceId, Token} = create_space_and_support_token(str_utils:rand_hex(12)),

    assert_refused(
        ?ERR_ON_NODES(?ERR_BAD_VALUE_TOO_LOW(<<"size">>, ?MIN_SUPPORT_SIZE), provider_hostnames()),
        support_space(#{
            <<"token">> => Token,
            <<"size">> => ?MIN_SUPPORT_SIZE - 1,
            <<"storageId">> => storage_id()
        })
    ),
    ?assertNot(is_supported(SpaceId)).


support_on_an_unknown_storage_is_refused(_Config) ->
    {SpaceId, Token} = create_space_and_support_token(str_utils:rand_hex(12)),

    assert_refused(
        ?ERR_ON_NODES(?ERR_BAD_VALUE_ID_NOT_FOUND(<<"storageId">>), provider_hostnames()),
        support_space(#{
            <<"token">> => Token,
            <<"size">> => ?SUPPORT_SIZE,
            <<"storageId">> => <<"unknownStorage">>
        })
    ),
    ?assertNot(is_supported(SpaceId)).


accounting_without_directory_statistics_is_refused(_Config) ->
    {SpaceId, Token} = create_space_and_support_token(str_utils:rand_hex(12)),

    assert_refused(
        ?ERR_ON_NODES(?ERROR_DIR_STATS_DISABLED_WHEN_ACCOUNTING_ENABLED, provider_hostnames()),
        support_space(#{
            <<"token">> => Token, <<"size">> => ?SUPPORT_SIZE, <<"storageId">> => storage_id(),
            <<"accountingEnabled">> => true, <<"dirStatsServiceEnabled">> => false
        })
    ),
    ?assertNot(is_supported(SpaceId)).


support_with_a_malformed_token_is_refused(_Config) ->
    assert_refused(
        ?ERR_ON_NODES(?ERR_BAD_VALUE_TOKEN(<<"token">>, ?ERR_BAD_TOKEN), provider_hostnames()),
        support_space(#{
            <<"token">> => <<"notAToken">>,
            <<"size">> => ?SUPPORT_SIZE,
            <<"storageId">> => storage_id()
        })
    ).


support_with_a_token_of_another_kind_is_refused(_Config) ->
    AccessToken = tokens_test_utils:create_access_token(ozw_test_rpc:create_user()),

    assert_refused(
        ?ERR_ON_NODES(
            ?ERR_BAD_VALUE_TOKEN(
                <<"token">>, ?ERR_NOT_AN_INVITE_TOKEN(?SUPPORT_SPACE, ?ACCESS_TOKEN)
            ),
            provider_hostnames()
        ),
        support_space(#{
            <<"token">> => AccessToken,
            <<"size">> => ?SUPPORT_SIZE,
            <<"storageId">> => storage_id()
        })
    ).


support_of_an_already_supported_space_is_refused(_Config) ->
    UserId = ozw_test_rpc:create_user(),
    SpaceId = ozw_test_rpc:create_space(UserId, str_utils:rand_hex(12)),
    StorageId = storage_id(),
    FirstToken = ozw_test_rpc:create_space_support_token(UserId, SpaceId),
    panel_test_rpc:support_space(?PROVIDER_SELECTOR, StorageId, FirstToken, ?SUPPORT_SIZE),
    ?assertEqual(true, is_supported(SpaceId), ?ATTEMPTS),
    DetailsBefore = details_in_the_provider(SpaceId),

    assert_refused(
        ?ERR_ON_NODES(
            ?ERR_RELATION_ALREADY_EXISTS(
                od_space, SpaceId, od_provider, oct_background:get_provider_id(?PROVIDER_SELECTOR)
            ),
            provider_hostnames()
        ),
        support_space(#{
            <<"token">> => ozw_test_rpc:create_space_support_token(UserId, SpaceId),
            <<"size">> => 2 * ?SUPPORT_SIZE,
            <<"storageId">> => StorageId
        })
    ),
    ?assertEqual(DetailsBefore, details_in_the_provider(SpaceId)).


support_is_modified(_Config) ->
    SpaceName = str_utils:rand_hex(12),
    SpaceId = create_and_support_space(SpaceName),

    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, modify_support(SpaceId, #{
        <<"size">> => 2 * ?SUPPORT_SIZE,
        <<"accountingEnabled">> => true, <<"dirStatsServiceEnabled">> => true
    })),

    % Onezone computes the supporting providers asynchronously (VFS-6780)
    ?assertEqual(
        expected_details(SpaceId, SpaceName, storage_id(), 2 * ?SUPPORT_SIZE, true, true),
        catch details_in_the_provider(SpaceId),
        ?ATTEMPTS
    ).


support_is_shrunk(_Config) ->
    SpaceName = str_utils:rand_hex(12),
    SpaceId = create_and_support_space(SpaceName),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        modify_support(SpaceId, #{<<"size">> => ?SUPPORT_SIZE div 2})
    ),

    ?assertEqual(
        expected_details(SpaceId, SpaceName, storage_id(), ?SUPPORT_SIZE div 2, false, true),
        catch details_in_the_provider(SpaceId),
        ?ATTEMPTS
    ).


directory_statistics_are_disabled(_Config) ->
    SpaceName = str_utils:rand_hex(12),
    SpaceId = create_and_support_space(SpaceName),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        modify_support(SpaceId, #{<<"dirStatsServiceEnabled">> => false})
    ),

    ?assertEqual(
        expected_details(SpaceId, SpaceName, storage_id(), ?SUPPORT_SIZE, false, false),
        catch details_in_the_provider(SpaceId),
        ?ATTEMPTS
    ).


auto_import_is_reconfigured(_Config) ->
    {SpaceId, Token} = create_space_and_support_token(str_utils:rand_hex(12)),
    {ok, ?HTTP_201_CREATED, _, _} = support_space(#{
        <<"token">> => Token, <<"size">> => ?SUPPORT_SIZE,
        <<"storageId">> => add_imported_storage(),
        <<"storageImport">> => #{<<"mode">> => <<"auto">>}
    }),
    NewConfig = #{
        <<"maxDepth">> => 7,
        <<"syncAcl">> => true,
        <<"continuousScan">> => true,
        <<"scanInterval">> => 7200,
        <<"detectModifications">> => false,
        <<"detectDeletions">> => false
    },

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        modify_support(SpaceId, #{<<"autoStorageImportConfig">> => NewConfig})
    ),

    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{<<"storageImport">> := #{
            <<"mode">> := <<"auto">>, <<"autoStorageImportConfig">> := NewConfig
        }}},
        get_space(SpaceId)
    ).


support_is_not_shrunk_below_the_minimum_of_onezone(_Config) ->
    SpaceId = create_and_support_space(),
    DetailsBefore = details_in_the_provider(SpaceId),

    assert_refused(
        ?ERR_ON_NODES(?ERR_BAD_VALUE_TOO_LOW(<<"size">>, ?MIN_SUPPORT_SIZE), provider_hostnames()),
        modify_support(SpaceId, #{<<"size">> => ?MIN_SUPPORT_SIZE - 1})
    ),
    ?assertEqual(DetailsBefore, details_in_the_provider(SpaceId)).


support_is_not_shrunk_below_the_occupancy_of_the_space(_Config) ->
    SpaceId = create_and_support_space(),
    DetailsBefore = details_in_the_provider(SpaceId),

    % a new space occupies nothing, so only a negative size is below its occupancy
    assert_refused(
        ?ERR_ON_NODES(?ERR_BAD_VALUE_TOO_LOW(<<"size">>, 0), provider_hostnames()),
        modify_support(SpaceId, #{<<"size">> => -1})
    ),
    ?assertEqual(DetailsBefore, details_in_the_provider(SpaceId)).


accounting_is_not_enabled_without_directory_statistics(_Config) ->
    SpaceId = create_and_support_space(),
    DetailsBefore = details_in_the_provider(SpaceId),

    assert_refused(
        ?ERR_ON_NODES(?ERROR_DIR_STATS_DISABLED_WHEN_ACCOUNTING_ENABLED, provider_hostnames()),
        modify_support(SpaceId, #{
            <<"accountingEnabled">> => true, <<"dirStatsServiceEnabled">> => false
        })
    ),
    ?assertEqual(DetailsBefore, details_in_the_provider(SpaceId)).


directory_statistics_are_not_disabled_while_accounting_is_enabled(_Config) ->
    {SpaceId, Token} = create_space_and_support_token(str_utils:rand_hex(12)),
    {ok, ?HTTP_201_CREATED, _, _} = support_space(#{
        <<"token">> => Token, <<"size">> => ?SUPPORT_SIZE, <<"storageId">> => storage_id(),
        <<"accountingEnabled">> => true, <<"dirStatsServiceEnabled">> => true
    }),
    DetailsBefore = details_in_the_provider(SpaceId),

    assert_refused(
        ?ERR_ON_NODES(?ERROR_DIR_STATS_DISABLED_WHEN_ACCOUNTING_ENABLED, provider_hostnames()),
        modify_support(SpaceId, #{<<"dirStatsServiceEnabled">> => false})
    ),
    ?assertEqual(DetailsBefore, details_in_the_provider(SpaceId)).


support_of_an_unknown_space_is_not_modified(_Config) ->
    assert_refused(
        ?ERR_ON_NODES(?ERROR_NOT_FOUND, provider_hostnames()),
        modify_support(<<"unknownSpace">>, #{<<"size">> => ?SUPPORT_SIZE})
    ).


support_is_revoked(_Config) ->
    SpaceId = create_and_support_space(),

    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, revoke_support(SpaceId)),

    ?assertEqual(false, is_supported(SpaceId), ?ATTEMPTS),
    ?assertNot(lists:member(SpaceId, list_spaces())).


support_of_an_unknown_space_is_not_revoked(_Config) ->
    assert_refused(
        ?ERR_ON_NODES(?ERROR_NOT_FOUND, provider_hostnames()),
        revoke_support(<<"unknownSpace">>)
    ).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{
        envs = [
            {oz_worker, oz_worker, [{minimum_space_support_size, ?MIN_SUPPORT_SIZE}]}
        ],
        onenv_scenario = "1op"
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


init_per_testcase(supported_spaces_are_listed, Config) ->
    lists:foreach(fun(SpaceId) ->
        opw_test_rpc:revoke_space_support(?PROVIDER_SELECTOR, SpaceId)
    end, opw_test_rpc:get_spaces(?PROVIDER_SELECTOR)),
    ?assertEqual([], opw_test_rpc:get_spaces(?PROVIDER_SELECTOR), ?ATTEMPTS),
    Config;

init_per_testcase(_Case, Config) ->
    Config.


end_per_testcase(_Case, Config) ->
    Config.


%%%===================================================================
%%% Requests
%%%===================================================================


%% @private
list_spaces() ->
    {ok, ?HTTP_200_OK, _, #{<<"ids">> := SpaceIds}} =
        panel_test_rest:get(?PROVIDER_SELECTOR, <<"/provider/spaces">>, #{auth => root}),
    lists:sort(SpaceIds).


%% @private
get_space(SpaceId) ->
    panel_test_rest:get(
        ?PROVIDER_SELECTOR, <<"/provider/spaces/", SpaceId/binary>>, #{auth => root}
    ).


%% @private
support_space(Body) ->
    panel_test_rest:post(?PROVIDER_SELECTOR, <<"/provider/spaces">>, #{auth => root, json => Body}).


%% @private
modify_support(SpaceId, Body) ->
    panel_test_rest:patch(
        ?PROVIDER_SELECTOR, <<"/provider/spaces/", SpaceId/binary>>, #{auth => root, json => Body}
    ).


%% @private
revoke_support(SpaceId) ->
    panel_test_rest:delete(
        ?PROVIDER_SELECTOR, <<"/provider/spaces/", SpaceId/binary>>, #{auth => root}
    ).


%% @private
assert_refused(ExpError, {ok, Code, _Headers, Body}) ->
    ?assertEqual({errors:to_http_code(ExpError), ?REST_ERROR(ExpError)}, {Code, Body}).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
storage_id() ->
    api_test_utils:get_storage_id_by_name(?PROVIDER_SELECTOR, ?STORAGE_NAME).


%% @private
%% An imported storage with a directory of its own: an auto import scans
%% whatever the mount point holds.
add_imported_storage() ->
    Name = str_utils:rand_hex(8),
    MountPoint = filename:join(?POSIX_MOUNTPOINT, Name),
    ok = ?rpc(?PROVIDER_SELECTOR, filelib:ensure_path(MountPoint)),
    panel_test_rpc:add_storage(?PROVIDER_SELECTOR, #{Name => #{
        <<"type">> => <<"posix">>, <<"mountPoint">> => MountPoint, <<"importedStorage">> => true
    }}).


%% @private
provider_hostnames() ->
    api_test_utils:to_hostnames(oct_background:get_provider_nodes(?PROVIDER_SELECTOR)).


%% @private
-spec create_space_and_support_token(binary()) -> {SpaceId :: binary(), Token :: binary()}.
create_space_and_support_token(SpaceName) ->
    UserId = ozw_test_rpc:create_user(),
    SpaceId = ozw_test_rpc:create_space(UserId, SpaceName),
    {SpaceId, ozw_test_rpc:create_space_support_token(UserId, SpaceId)}.


%% @private
create_and_support_space() ->
    create_and_support_space(str_utils:rand_hex(12)).


%% @private
-spec create_and_support_space(binary()) -> SpaceId :: binary().
create_and_support_space(SpaceName) ->
    {SpaceId, Token} = create_space_and_support_token(SpaceName),
    SpaceId = panel_test_rpc:support_space(?PROVIDER_SELECTOR, storage_id(), Token, ?SUPPORT_SIZE),
    ?assertEqual(true, is_supported(SpaceId), ?ATTEMPTS),
    SpaceId.


%% @private
is_supported(SpaceId) ->
    lists:member(SpaceId, opw_test_rpc:get_spaces(?PROVIDER_SELECTOR)).


%% @private
%% The details of a space as the provider's op-worker holds them.
-spec details_in_the_provider(binary()) -> json_utils:json_map().
details_in_the_provider(SpaceId) ->
    SpaceDoc = opw_test_rpc:get_space_details(?PROVIDER_SELECTOR, SpaceId),
    [StorageId] = opw_test_rpc:get_space_local_storages(?PROVIDER_SELECTOR, SpaceId),
    SupportParameters = opw_test_rpc:get_space_support_parameters(?PROVIDER_SELECTOR, SpaceId),
    AutocleaningStatus = opw_test_rpc:get_autocleaning_status(?PROVIDER_SELECTOR, SpaceId),

    #{
        <<"id">> => SpaceId,
        <<"name">> => maps:get(name, SpaceDoc),
        <<"storageId">> => StorageId,
        <<"localStorages">> => [StorageId],
        <<"supportingProviders">> => maps:get(providers, SpaceDoc),
        <<"importedStorage">> => opw_test_rpc:is_storage_imported(?PROVIDER_SELECTOR, StorageId),
        <<"spaceOccupancy">> => maps:get(spaceOccupancy, AutocleaningStatus),
        <<"accountingEnabled">> => SupportParameters#support_parameters.accounting_enabled,
        <<"dirStatsServiceEnabled">> =>
            SupportParameters#support_parameters.dir_stats_service_enabled
    }.


%% @private
-spec expected_details(binary(), binary(), binary(), integer(), boolean(), boolean()) ->
    json_utils:json_map().
expected_details(SpaceId, SpaceName, StorageId, SupportSize, AccountingEnabled, DirStatsEnabled) ->
    #{
        <<"id">> => SpaceId,
        <<"name">> => SpaceName,
        <<"storageId">> => StorageId,
        <<"localStorages">> => [StorageId],
        <<"supportingProviders">> => #{
            oct_background:get_provider_id(?PROVIDER_SELECTOR) => SupportSize
        },
        <<"importedStorage">> => false,
        <<"spaceOccupancy">> => 0,
        <<"accountingEnabled">> => AccountingEnabled,
        <<"dirStatsServiceEnabled">> => DirStatsEnabled
    }.
