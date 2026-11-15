%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of the Swift storages of a Oneprovider, against a Swift server.
%%% @end
%%%-------------------------------------------------------------------
-module(storage_swift_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").

%% exported for CT
-export([all/0, groups/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    swift_storage_is_added/1,
    swift_storage_with_optional_parameters_is_added/1,
    swift_storage_of_a_missing_project_is_not_added/1,
    details_of_a_swift_storage_are_returned/1,
    swift_storage_is_modified/1,
    swift_storage_pointed_at_what_is_not_there_stays_as_it_was/1,
    swift_storage_is_removed/1
]).

all() -> [
    {group, swift}
].

groups() -> [
    % in sequence: the Swift server of the deployment is too slow to verify
    % several storages at once
    {swift, [], [
        swift_storage_is_added,
        swift_storage_with_optional_parameters_is_added,
        swift_storage_of_a_missing_project_is_not_added,
        details_of_a_swift_storage_are_returned,
        swift_storage_is_modified,
        swift_storage_pointed_at_what_is_not_there_stays_as_it_was,
        swift_storage_is_removed
    ]}
].

-define(PROVIDER_SELECTOR, krakow).

-define(SWIFT, #{
    <<"type">> => <<"swift">>,
    <<"authUrl">> => ?SWIFT_AUTH_URL,
    <<"projectName">> => ?SWIFT_PROJECT_NAME,
    <<"username">> => ?SWIFT_USERNAME,
    <<"password">> => ?SWIFT_PASSWORD,
    <<"containerName">> => ?SWIFT_CONTAINER_NAME
}).
%% How the details show what a Swift storage was added with.
-define(SHOWN_OTHERWISE, #{<<"password">> => <<"*****">>}).


%%%===================================================================
%%% Tests
%%%===================================================================


swift_storage_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?SWIFT, ?SHOWN_OTHERWISE).


swift_storage_with_optional_parameters_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?SWIFT#{
        <<"userDomainName">> => ?SWIFT_USER_DOMAIN_NAME,
        <<"projectDomainName">> => ?SWIFT_PROJECT_DOMAIN_NAME,
        <<"blockSize">> => 1024,
        <<"timeout">> => 20000,
        <<"qosParameters">> => #{<<"key">> => <<"value">>},
        <<"storagePathType">> => <<"flat">>
    }, ?SHOWN_OTHERWISE),
    storage_test_utils:check_added(
        ?PROVIDER_SELECTOR, ?SWIFT#{<<"timeout">> => 10000}, ?SHOWN_OTHERWISE
    ).


swift_storage_of_a_missing_project_is_not_added(_Config) ->
    storage_test_utils:check_not_added(
        ?PROVIDER_SELECTOR,
        #{
            <<"type">> => <<"swift">>,
            <<"authUrl">> => <<"nonexistent.host">>,
            <<"projectName">> => <<"nonexistent_project_name">>,
            <<"username">> => <<"invalid_user">>,
            <<"password">> => <<"invalid_password">>,
            <<"containerName">> => <<"nonexistent_container">>
        },
        ?ERR_STORAGE_TEST_FAILED(access)
    ).


details_of_a_swift_storage_are_returned(_Config) ->
    storage_test_utils:check_details(?PROVIDER_SELECTOR, ?SWIFT, #{
        <<"password">> => <<"*****">>,
        <<"userDomainName">> => ?SWIFT_USER_DOMAIN_NAME,
        <<"projectDomainName">> => ?SWIFT_PROJECT_DOMAIN_NAME,
        <<"blockSize">> => ?SWIFT_DEFAULT_BLOCK_SIZE,
        <<"storagePathType">> => <<"flat">>
    }).


swift_storage_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?SWIFT),
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, Change)
    end, [
        #{<<"name">> => str_utils:rand_hex(10)},
        #{<<"timeout">> => 20000},
        #{<<"timeout">> => 10000},
        #{<<"qosParameters">> => #{<<"key">> => <<"value">>}},
        #{
            <<"name">> => str_utils:rand_hex(10),
            <<"timeout">> => 10000,
            <<"qosParameters">> => #{<<"key">> => <<"value">>}
        }
    ]).


swift_storage_pointed_at_what_is_not_there_stays_as_it_was(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?SWIFT),
        storage_test_utils:check_unverified_modification_changes_nothing(
            ?PROVIDER_SELECTOR, Storage, Change
        )
    end, [
        #{<<"authUrl">> => <<"nonexistent.host">>},
        #{<<"projectName">> => <<"nonexistent_project_name">>},
        #{<<"username">> => <<"invalid_user">>},
        #{<<"password">> => <<"invalid_password">>},
        #{<<"containerName">> => <<"nonexistent_container">>},
        #{<<"userDomainName">> => <<"invalid_user_domain_name">>},
        #{<<"projectDomainName">> => <<"nonexistent_project_domain_name">>}
    ]).


swift_storage_is_removed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?SWIFT),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{onenv_scenario = "1op_swift"}).


end_per_suite(_Config) ->
    oct_background:end_per_suite().
