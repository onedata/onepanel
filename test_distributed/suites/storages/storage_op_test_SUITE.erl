%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of a Oneprovider's storages that need no storage backend of their
%%% own: what holds for a storage of any type, the posix, null device and
%%% HTTP storages, and a storage's LUMA.
%%% @end
%%%-------------------------------------------------------------------
-module(storage_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").

%% exported for CT
-export([all/0, groups/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    storages_are_listed/1,
    storages_added_together_are_answered_each_on_its_own/1,
    unknown_storage_is_not_found/1,
    modification_that_changes_nothing_passes_verification/1,
    name_that_onezone_refuses_is_not_given/1,
    storage_with_an_external_luma_feed_and_no_url_is_not_added/1,
    storage_with_an_external_luma_feed_and_an_empty_url_is_not_added/1,
    storage_is_not_switched_to_an_external_luma_feed_with_an_empty_url/1,
    storage_that_supports_a_space_is_not_removed/1,
    luma_feed_of_a_storage_is_changed/1,
    storage_is_made_imported_and_readonly/1,
    storage_that_is_not_imported_is_not_made_readonly/1,
    storage_that_supports_a_space_is_not_made_imported/1,
    readonly_storage_that_is_not_imported_is_not_added/1,

    posix_storage_is_added/1,
    posix_storage_with_optional_parameters_is_added/1,
    posix_storage_on_a_missing_mount_point_is_not_added/1,
    details_of_a_posix_storage_are_returned/1,
    posix_storage_is_modified/1,
    posix_storage_moved_to_a_missing_mount_point_stays_as_it_was/1,
    posix_storage_is_removed/1,

    null_device_is_added/1,
    null_device_with_optional_parameters_is_added/1,
    details_of_a_null_device_are_returned/1,
    null_device_is_modified/1,
    null_device_is_removed/1,

    http_storage_is_added/1,
    http_storage_with_credentials_is_added/1,
    http_storage_that_is_not_readonly_is_not_added/1,
    http_storage_with_a_credentials_type_and_no_credentials_is_not_added/1,
    details_of_an_http_storage_are_returned/1,
    http_storage_is_modified/1,
    http_storage_is_given_credentials/1,
    http_storage_is_not_given_a_credentials_type_without_credentials/1,
    http_storage_is_removed/1,

    luma_configuration_is_returned/1,
    user_mapping_is_added/1,
    user_mapping_without_a_display_uid_displays_the_uid_of_its_credentials/1,
    user_mapping_is_added_to_a_null_device/1,
    user_mapping_is_not_added_twice/1,
    user_mapping_with_credentials_of_another_type_is_not_added/1,
    user_mapping_with_posix_credentials_is_not_added_to_a_null_device/1,
    user_mapping_is_modified/1,
    unknown_user_mapping_is_not_modified/1,
    user_mapping_is_removed/1,
    credentials_of_a_space_are_set/1,
    credentials_of_a_space_are_removed/1,
    mappings_of_an_imported_storage_are_set/1,
    mappings_of_an_imported_storage_are_removed/1,
    mappings_of_an_imported_storage_need_the_storage_imported/1,
    uid_that_is_not_an_integer_is_refused/1,
    local_feed_of_a_storage_with_another_feed_is_not_found/1,
    luma_db_is_cleared/1
]).

all() -> [
    {group, any_type},
    {group, posix},
    {group, null_device},
    {group, http},
    {group, luma}
].

groups() -> [
    {any_type, [], [
        storages_are_listed,
        storages_added_together_are_answered_each_on_its_own,
        unknown_storage_is_not_found,
        modification_that_changes_nothing_passes_verification,
        name_that_onezone_refuses_is_not_given,
        storage_with_an_external_luma_feed_and_no_url_is_not_added,
        storage_with_an_external_luma_feed_and_an_empty_url_is_not_added,
        storage_is_not_switched_to_an_external_luma_feed_with_an_empty_url,
        storage_that_supports_a_space_is_not_removed,
        luma_feed_of_a_storage_is_changed,
        storage_is_made_imported_and_readonly,
        storage_that_is_not_imported_is_not_made_readonly,
        storage_that_supports_a_space_is_not_made_imported,
        readonly_storage_that_is_not_imported_is_not_added
    ]},
    {posix, [parallel], [
        posix_storage_is_added,
        posix_storage_with_optional_parameters_is_added,
        posix_storage_on_a_missing_mount_point_is_not_added,
        details_of_a_posix_storage_are_returned,
        posix_storage_is_modified,
        posix_storage_moved_to_a_missing_mount_point_stays_as_it_was,
        posix_storage_is_removed
    ]},
    {null_device, [parallel], [
        null_device_is_added,
        null_device_with_optional_parameters_is_added,
        details_of_a_null_device_are_returned,
        null_device_is_modified,
        null_device_is_removed
    ]},
    {http, [parallel], [
        http_storage_is_added,
        http_storage_with_credentials_is_added,
        http_storage_that_is_not_readonly_is_not_added,
        http_storage_with_a_credentials_type_and_no_credentials_is_not_added,
        details_of_an_http_storage_are_returned,
        http_storage_is_modified,
        http_storage_is_given_credentials,
        http_storage_is_not_given_a_credentials_type_without_credentials,
        http_storage_is_removed
    ]},
    {luma, [parallel], [
        luma_configuration_is_returned,
        user_mapping_is_added,
        user_mapping_without_a_display_uid_displays_the_uid_of_its_credentials,
        user_mapping_is_added_to_a_null_device,
        user_mapping_is_not_added_twice,
        user_mapping_with_credentials_of_another_type_is_not_added,
        user_mapping_with_posix_credentials_is_not_added_to_a_null_device,
        user_mapping_is_modified,
        unknown_user_mapping_is_not_modified,
        user_mapping_is_removed,
        credentials_of_a_space_are_set,
        credentials_of_a_space_are_removed,
        mappings_of_an_imported_storage_are_set,
        mappings_of_an_imported_storage_are_removed,
        mappings_of_an_imported_storage_need_the_storage_imported,
        uid_that_is_not_an_integer_is_refused,
        local_feed_of_a_storage_with_another_feed_is_not_found,
        luma_db_is_cleared
    ]}
].

-define(PROVIDER_SELECTOR, krakow).
-define(SUPPORT_SIZE, 10000000).

-define(POSIX, #{<<"type">> => <<"posix">>, <<"mountPoint">> => ?POSIX_MOUNTPOINT}).
-define(NULL_DEVICE, #{<<"type">> => <<"nulldevice">>}).
%% An HTTP storage can't be written to, and a readonly storage must be
%% imported. No test of the storage runs for HTTP, so it needs no server.
-define(HTTP(CredentialsType), #{
    <<"type">> => <<"http">>,
    <<"endpoint">> => <<"https://example.com">>,
    <<"credentialsType">> => CredentialsType,
    <<"readonly">> => true,
    <<"importedStorage">> => true
}).
-define(HTTP_DEFAULT_CONNECTION_POOL_SIZE, 150).
-define(HTTP_DEFAULT_MAX_EMULATED_RANGE_READ_FILE_SIZE, 67108864).

-define(MISSING_MOUNT_POINT, <<"/volumes/wrong/path">>).
-define(UNKNOWN_STORAGE_ID, <<"unknownStorageId">>).


%%%===================================================================
%%% Tests of a storage of any type
%%%===================================================================


storages_are_listed(_Config) ->
    {StorageId, _Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),

    {ok, ?HTTP_200_OK, _, #{<<"ids">> := Ids}} = storage_test_utils:list(?PROVIDER_SELECTOR),

    ?assert(lists:member(StorageId, Ids)),
    ?assertEqual(lists:sort(opw_test_rpc:get_storages(?PROVIDER_SELECTOR)), lists:sort(Ids)).


storages_added_together_are_answered_each_on_its_own(_Config) ->
    Added = str_utils:rand_hex(10),
    NotAdded = str_utils:rand_hex(10),

    {ok, Code, _, Body} = storage_test_utils:add(?PROVIDER_SELECTOR, #{
        Added => ?POSIX,
        NotAdded => ?POSIX#{<<"mountPoint">> => ?MISSING_MOUNT_POINT}
    }),

    [StorageId] = storage_test_utils:ids_named(?PROVIDER_SELECTOR, Added),
    ?assertEqual(
        {?HTTP_400_BAD_REQUEST, #{
            Added => #{<<"id">> => StorageId},
            NotAdded => ?REST_ERROR(?ERR_STORAGE_TEST_FAILED(access))
        }},
        {Code, Body}
    ),
    ?assertEqual([], storage_test_utils:ids_named(?PROVIDER_SELECTOR, NotAdded)).


unknown_storage_is_not_found(_Config) ->
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND, storage_test_utils:get(?PROVIDER_SELECTOR, ?UNKNOWN_STORAGE_ID)
    ),
    panel_test_rest:assert_refused(?ERROR_NOT_FOUND, storage_test_utils:modify(
        ?PROVIDER_SELECTOR, ?UNKNOWN_STORAGE_ID, <<"name">>, ?NULL_DEVICE
    )),
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND, storage_test_utils:remove(?PROVIDER_SELECTOR, ?UNKNOWN_STORAGE_ID)
    ).


modification_that_changes_nothing_passes_verification(_Config) ->
    {StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?POSIX),
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{<<"id">> := StorageId, <<"verificationPassed">> := true}},
        storage_test_utils:modify(?PROVIDER_SELECTOR, StorageId, Name, ?POSIX)
    ).


%% Onezone refuses the name; the answer is its refusal, not a failed
%% verification of the storage.
name_that_onezone_refuses_is_not_given(_Config) ->
    {StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
    panel_test_rest:assert_refused(?ERR_BAD_VALUE_NAME(undefined), storage_test_utils:modify(
        ?PROVIDER_SELECTOR, StorageId, Name, ?NULL_DEVICE#{<<"name">> => <<"a">>}
    )),
    ?assertMatch(#{<<"name">> := Name}, storage_test_utils:describe(?PROVIDER_SELECTOR, StorageId)).


%% The REST model has the feed's URL optional; a storage with an external feed
%% and no URL could resolve none of its users' mappings.
storage_with_an_external_luma_feed_and_no_url_is_not_added(_Config) ->
    storage_test_utils:check_not_added(
        ?PROVIDER_SELECTOR,
        ?POSIX#{<<"lumaFeed">> => <<"external">>},
        ?ERR_MISSING_REQUIRED_VALUE(<<"url">>)
    ).


storage_with_an_external_luma_feed_and_an_empty_url_is_not_added(_Config) ->
    storage_test_utils:check_not_added(
        ?PROVIDER_SELECTOR,
        ?POSIX#{<<"lumaFeed">> => <<"external">>, <<"lumaFeedUrl">> => <<"">>},
        ?ERR_BAD_VALUE_EMPTY(<<"url">>)
    ).


storage_is_not_switched_to_an_external_luma_feed_with_an_empty_url(_Config) ->
    {StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?POSIX),
    Details = storage_test_utils:describe(?PROVIDER_SELECTOR, StorageId),

    panel_test_rest:assert_refused(?ERR_BAD_VALUE_EMPTY(<<"url">>), storage_test_utils:modify(
        ?PROVIDER_SELECTOR, StorageId, Name,
        ?POSIX#{<<"lumaFeed">> => <<"external">>, <<"lumaFeedUrl">> => <<"">>}
    )),

    ?assertEqual(Details, storage_test_utils:describe(?PROVIDER_SELECTOR, StorageId)).


storage_that_supports_a_space_is_not_removed(_Config) ->
    {StorageId, _Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
    space_test_utils:create_and_support_space(?PROVIDER_SELECTOR, StorageId, ?SUPPORT_SIZE),

    panel_test_rest:assert_refused(
        ?ERR_STORAGE_IN_USE, storage_test_utils:remove(?PROVIDER_SELECTOR, StorageId)
    ),

    ?assert(lists:member(StorageId, opw_test_rpc:get_storages(?PROVIDER_SELECTOR))).


%% On a null device, where no I/O is checked: a new user's I/O doesn't pass
%% on a storage switched to the local feed.
luma_feed_of_a_storage_is_changed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
    storage_test_utils:check_modified(
        ?PROVIDER_SELECTOR, Storage, #{<<"lumaFeed">> => <<"local">>}
    ),

    {StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?POSIX),
    ExternalFeed = #{
        <<"lumaFeed">> => <<"external">>, <<"lumaFeedUrl">> => <<"http://luma.example.com">>
    },
    {ok, Code, _, Body} = storage_test_utils:modify(
        ?PROVIDER_SELECTOR, StorageId, Name, maps:merge(?POSIX, ExternalFeed)
    ),
    ?assertEqual(
        {?HTTP_200_OK, ExternalFeed#{<<"verificationPassed">> => true}},
        {Code, maps:with([<<"lumaFeed">>, <<"lumaFeedUrl">>, <<"verificationPassed">>], Body)}
    ),
    ?assertEqual(ExternalFeed, maps:with(
        maps:keys(ExternalFeed), storage_test_utils:describe(?PROVIDER_SELECTOR, StorageId)
    )).


storage_is_made_imported_and_readonly(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, Change)
    end, [
        #{<<"importedStorage">> => true},
        #{<<"importedStorage">> => true, <<"readonly">> => true}
    ]).


storage_that_is_not_imported_is_not_made_readonly(_Config) ->
    {StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
    Details = storage_test_utils:describe(?PROVIDER_SELECTOR, StorageId),

    panel_test_rest:assert_refused(
        ?ERR_REQUIRES_IMPORTED_STORAGE(StorageId),
        storage_test_utils:modify(
            ?PROVIDER_SELECTOR, StorageId, Name, ?NULL_DEVICE#{<<"readonly">> => true}
        )
    ),

    ?assertEqual(Details, storage_test_utils:describe(?PROVIDER_SELECTOR, StorageId)).


%% An imported storage supports one space at most, so a storage that already
%% supports a space isn't made imported.
storage_that_supports_a_space_is_not_made_imported(_Config) ->
    {StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
    space_test_utils:create_and_support_space(?PROVIDER_SELECTOR, StorageId, ?SUPPORT_SIZE),

    panel_test_rest:assert_refused(
        ?ERR_STORAGE_IN_USE,
        storage_test_utils:modify(
            ?PROVIDER_SELECTOR, StorageId, Name, ?NULL_DEVICE#{<<"importedStorage">> => true}
        )
    ),

    ?assertMatch(
        #{<<"importedStorage">> := false},
        storage_test_utils:describe(?PROVIDER_SELECTOR, StorageId)
    ).


%% The storage has no id yet, so the refusal names it by its name.
readonly_storage_that_is_not_imported_is_not_added(_Config) ->
    Name = str_utils:rand_hex(10),
    {ok, Code, _, Body} = storage_test_utils:add(
        ?PROVIDER_SELECTOR, Name, maps:remove(<<"importedStorage">>, ?HTTP(<<"none">>))
    ),
    ?assertEqual(
        {?HTTP_400_BAD_REQUEST, #{Name => ?REST_ERROR(?ERR_REQUIRES_IMPORTED_STORAGE(Name))}},
        {Code, Body}
    ),
    ?assertEqual([], storage_test_utils:ids_named(?PROVIDER_SELECTOR, Name)).


%%%===================================================================
%%% Tests of a posix storage
%%%===================================================================


posix_storage_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?POSIX).


posix_storage_with_optional_parameters_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?POSIX#{
        <<"timeout">> => 20000,
        <<"qosParameters">> => #{<<"key">> => <<"value">>},
        %% TODO VFS-7621 add the flat path type
        <<"storagePathType">> => <<"canonical">>
    }),
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?POSIX#{<<"timeout">> => 10000}).


posix_storage_on_a_missing_mount_point_is_not_added(_Config) ->
    storage_test_utils:check_not_added(
        ?PROVIDER_SELECTOR,
        ?POSIX#{<<"mountPoint">> => ?MISSING_MOUNT_POINT},
        ?ERR_STORAGE_TEST_FAILED(access)
    ).


details_of_a_posix_storage_are_returned(_Config) ->
    storage_test_utils:check_details(?PROVIDER_SELECTOR, ?POSIX, #{
        <<"storagePathType">> => <<"canonical">>,
        <<"rootUid">> => 0,
        <<"rootGid">> => 0
    }).


posix_storage_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?POSIX),
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, Change)
    end, [
        #{<<"name">> => str_utils:rand_hex(10)},
        #{<<"mountPoint">> => <<"/tmp">>},
        #{<<"timeout">> => 20000},
        #{<<"timeout">> => 10000},
        #{<<"qosParameters">> => #{<<"key">> => <<"value1">>}},
        #{
            <<"name">> => str_utils:rand_hex(10),
            <<"mountPoint">> => <<"/tmp">>,
            <<"timeout">> => 10000,
            <<"qosParameters">> => #{<<"key">> => <<"value2">>}
        }
    ]),

    % a storage may be given the name and the mount point that it has
    Storage = {_StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?POSIX),
    storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, #{
        <<"name">> => Name, <<"mountPoint">> => ?POSIX_MOUNTPOINT
    }).


posix_storage_moved_to_a_missing_mount_point_stays_as_it_was(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?POSIX),
    storage_test_utils:check_unverified_modification_changes_nothing(
        ?PROVIDER_SELECTOR, Storage, #{<<"mountPoint">> => ?MISSING_MOUNT_POINT}
    ).


posix_storage_is_removed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?POSIX),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


%%%===================================================================
%%% Tests of a null device storage
%%%===================================================================


null_device_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?NULL_DEVICE).


null_device_with_optional_parameters_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?NULL_DEVICE#{
        <<"timeout">> => 20000,
        <<"qosParameters">> => #{<<"key">> => <<"value">>},
        <<"storagePathType">> => <<"canonical">>,
        <<"latencyMin">> => 25,
        <<"latencyMax">> => 75,
        <<"timeoutProbability">> => 0.0,
        <<"filter">> => <<"*">>,
        <<"simulatedFilesystemParameters">> => <<>>,
        <<"simulatedFilesystemGrowSpeed">> => 0.0,
        <<"enableDataVerification">> => true
    }),
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?NULL_DEVICE#{
        <<"timeout">> => 10000,
        <<"storagePathType">> => <<"flat">>,
        <<"enableDataVerification">> => false
    }).


details_of_a_null_device_are_returned(_Config) ->
    storage_test_utils:check_details(?PROVIDER_SELECTOR, ?NULL_DEVICE, #{
        <<"storagePathType">> => <<"canonical">>,
        <<"uid">> => 0,
        <<"gid">> => 0
    }).


null_device_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, Change)
    end, [
        #{<<"name">> => str_utils:rand_hex(10)},
        #{<<"timeout">> => 20000},
        #{<<"timeout">> => 10000},
        #{<<"qosParameters">> => #{<<"key">> => <<"value1">>}},
        #{<<"latencyMin">> => 5},
        #{<<"latencyMax">> => 55},
        #{<<"timeoutProbability">> => 0.5},
        #{<<"filter">> => <<"*">>},
        #{<<"simulatedFilesystemParameters">> => <<>>},
        #{<<"simulatedFilesystemGrowSpeed">> => 0.1},
        #{<<"enableDataVerification">> => true},
        #{<<"enableDataVerification">> => false},
        #{
            <<"name">> => str_utils:rand_hex(10),
            <<"timeout">> => 10000,
            <<"qosParameters">> => #{<<"key">> => <<"value2">>},
            <<"latencyMin">> => 5,
            <<"latencyMax">> => 55,
            <<"timeoutProbability">> => 0.5,
            <<"filter">> => <<"*">>,
            <<"simulatedFilesystemParameters">> => <<>>,
            <<"simulatedFilesystemGrowSpeed">> => 0.1,
            <<"enableDataVerification">> => true
        }
    ]),

    % a storage may be given the name that it has
    Storage = {_StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
    storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, #{<<"name">> => Name}).


null_device_is_removed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?NULL_DEVICE),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


%%%===================================================================
%%% Tests of an HTTP storage
%%%===================================================================


http_storage_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?HTTP(<<"none">>)).


http_storage_with_credentials_is_added(_Config) ->
    storage_test_utils:check_added(
        ?PROVIDER_SELECTOR,
        (?HTTP(<<"basic">>))#{
            <<"credentials">> => <<"user:password">>,
            <<"verifyServerCertificate">> => false,
            <<"timeout">> => 20000,
            <<"qosParameters">> => #{<<"key">> => <<"value">>}
        },
        #{<<"credentials">> => <<"*****">>}
    ).


http_storage_that_is_not_readonly_is_not_added(_Config) ->
    storage_test_utils:check_not_added(
        ?PROVIDER_SELECTOR,
        maps:without([<<"readonly">>, <<"importedStorage">>], ?HTTP(<<"none">>)),
        ?ERR_REQUIRES_READONLY_STORAGE(<<"http">>)
    ).


%% The REST model has the credentials optional, while every use of an HTTP
%% storage needs them unless its credentials type is none.
http_storage_with_a_credentials_type_and_no_credentials_is_not_added(_Config) ->
    storage_test_utils:check_not_added(
        ?PROVIDER_SELECTOR, ?HTTP(<<"basic">>), ?ERR_MISSING_REQUIRED_VALUE(<<"credentials">>)
    ).


details_of_an_http_storage_are_returned(_Config) ->
    storage_test_utils:check_details(?PROVIDER_SELECTOR, ?HTTP(<<"none">>), #{
        <<"verifyServerCertificate">> => true,
        <<"authorizationHeader">> => <<"Authorization: Bearer {}">>,
        <<"connectionPoolSize">> => ?HTTP_DEFAULT_CONNECTION_POOL_SIZE,
        <<"maxRequestsPerSession">> => 0,
        <<"maxEmulatedRangeReadFileSize">> => ?HTTP_DEFAULT_MAX_EMULATED_RANGE_READ_FILE_SIZE,
        <<"storagePathType">> => <<"canonical">>
    }).


http_storage_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?HTTP(<<"none">>)),
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, Change)
    end, [
        #{<<"name">> => str_utils:rand_hex(10)},
        #{<<"endpoint">> => <<"https://other.example.com">>},
        #{<<"verifyServerCertificate">> => false},
        #{<<"timeout">> => 10000},
        #{<<"qosParameters">> => #{<<"key">> => <<"value">>}}
    ]).


http_storage_is_given_credentials(_Config) ->
    {StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?HTTP(<<"none">>)),

    {ok, Code, _, Body} = storage_test_utils:modify(?PROVIDER_SELECTOR, StorageId, Name, #{
        <<"type">> => <<"http">>,
        <<"credentialsType">> => <<"basic">>,
        <<"credentials">> => <<"user:password">>
    }),

    ?assertEqual(
        {?HTTP_200_OK, #{
            <<"credentialsType">> => <<"basic">>,
            <<"credentials">> => <<"*****">>,
            <<"verificationPassed">> => true
        }},
        {Code, maps:with(
            [<<"credentialsType">>, <<"credentials">>, <<"verificationPassed">>], Body
        )}
    ).


http_storage_is_not_given_a_credentials_type_without_credentials(_Config) ->
    Storage = {StorageId, Name} = storage_test_utils:create(?PROVIDER_SELECTOR, ?HTTP(<<"none">>)),

    panel_test_rest:assert_refused(
        ?ERR_MISSING_REQUIRED_VALUE(<<"credentials">>),
        storage_test_utils:modify(?PROVIDER_SELECTOR, StorageId, Name, #{
            <<"type">> => <<"http">>, <<"credentialsType">> => <<"basic">>
        })
    ),

    ?assertMatch(
        #{<<"credentialsType">> := <<"none">>},
        storage_test_utils:describe(?PROVIDER_SELECTOR, StorageId)
    ),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


http_storage_is_removed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?HTTP(<<"none">>)),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


%%%===================================================================
%%% Tests of a storage's LUMA (their code: storage_luma_test_base)
%%%===================================================================


-define(RUN_LUMA_TEST(), storage_luma_test_base:?FUNCTION_NAME(?PROVIDER_SELECTOR)).


luma_configuration_is_returned(_Config) ->
    ?RUN_LUMA_TEST().


user_mapping_is_added(_Config) ->
    ?RUN_LUMA_TEST().


user_mapping_without_a_display_uid_displays_the_uid_of_its_credentials(_Config) ->
    ?RUN_LUMA_TEST().


user_mapping_is_added_to_a_null_device(_Config) ->
    ?RUN_LUMA_TEST().


user_mapping_is_not_added_twice(_Config) ->
    ?RUN_LUMA_TEST().


user_mapping_with_credentials_of_another_type_is_not_added(_Config) ->
    ?RUN_LUMA_TEST().


user_mapping_with_posix_credentials_is_not_added_to_a_null_device(_Config) ->
    ?RUN_LUMA_TEST().


user_mapping_is_modified(_Config) ->
    ?RUN_LUMA_TEST().


unknown_user_mapping_is_not_modified(_Config) ->
    ?RUN_LUMA_TEST().


user_mapping_is_removed(_Config) ->
    ?RUN_LUMA_TEST().


credentials_of_a_space_are_set(_Config) ->
    ?RUN_LUMA_TEST().


credentials_of_a_space_are_removed(_Config) ->
    ?RUN_LUMA_TEST().


mappings_of_an_imported_storage_are_set(_Config) ->
    ?RUN_LUMA_TEST().


mappings_of_an_imported_storage_are_removed(_Config) ->
    ?RUN_LUMA_TEST().


mappings_of_an_imported_storage_need_the_storage_imported(_Config) ->
    ?RUN_LUMA_TEST().


uid_that_is_not_an_integer_is_refused(_Config) ->
    ?RUN_LUMA_TEST().


local_feed_of_a_storage_with_another_feed_is_not_found(_Config) ->
    ?RUN_LUMA_TEST().


luma_db_is_cleared(_Config) ->
    ?RUN_LUMA_TEST().


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{onenv_scenario = "1op"}).


end_per_suite(_Config) ->
    oct_background:end_per_suite().
