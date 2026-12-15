%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of the S3 storages of a Oneprovider, against an S3 server.
%%% @end
%%%-------------------------------------------------------------------
-module(storage_s3_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").

%% exported for CT
-export([all/0, groups/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    s3_storage_is_added/1,
    s3_storage_with_optional_parameters_is_added/1,
    s3_storage_in_a_missing_bucket_is_not_added/1,
    details_of_an_s3_storage_are_returned/1,
    s3_storage_is_modified/1,
    s3_storage_pointed_at_what_is_not_there_stays_as_it_was/1,
    s3_storage_is_removed/1
]).

all() -> [
    {group, s3},
    % Alone, after the group. Its check of an unreachable server holds a thread
    % of op-worker's S3 helpers until the request gives up. A check of another
    % storage queued on that thread times out meanwhile.
    s3_storage_pointed_at_what_is_not_there_stays_as_it_was
].

groups() -> [
    {s3, [parallel], [
        s3_storage_is_added,
        s3_storage_with_optional_parameters_is_added,
        s3_storage_in_a_missing_bucket_is_not_added,
        details_of_an_s3_storage_are_returned,
        s3_storage_is_modified,
        s3_storage_is_removed
    ]}
].

-define(PROVIDER_SELECTOR, krakow).

%% The REST model has the credentials optional; the S3 server of the
%% deployment takes no request without them.
-define(S3, #{
    <<"type">> => <<"s3">>,
    <<"hostname">> => ?S3_HOSTNAME,
    <<"bucketName">> => ?S3_BUCKET_NAME,
    <<"accessKey">> => ?S3_KEY_ID,
    <<"secretKey">> => ?S3_ACCESS_KEY
}).
-define(S3_HOSTNAME_WITH_SCHEME, <<"http://", (?S3_HOSTNAME)/binary>>).
%% How the details show what an S3 storage was added with.
-define(SHOWN_OTHERWISE, #{
    <<"hostname">> => ?S3_HOSTNAME_WITH_SCHEME, <<"secretKey">> => <<"*****">>
}).


%%%===================================================================
%%% Tests
%%%===================================================================


s3_storage_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?S3, ?SHOWN_OTHERWISE).


s3_storage_with_optional_parameters_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?S3#{
        % the hostname is taken with its scheme as well as without it
        <<"hostname">> => ?S3_HOSTNAME_WITH_SCHEME,
        <<"timeout">> => 20000,
        <<"qosParameters">> => #{<<"key">> => <<"value">>},
        <<"storagePathType">> => <<"canonical">>,
        <<"signatureVersion">> => 4,
        <<"blockSize">> => 10000
    }, ?SHOWN_OTHERWISE),
    storage_test_utils:check_added(
        ?PROVIDER_SELECTOR, ?S3#{<<"storagePathType">> => <<"flat">>}, ?SHOWN_OTHERWISE
    ).


s3_storage_in_a_missing_bucket_is_not_added(_Config) ->
    storage_test_utils:check_not_added(
        ?PROVIDER_SELECTOR,
        ?S3#{<<"bucketName">> => <<"nonexistent_bucket">>},
        ?ERR_STORAGE_TEST_FAILED(access)
    ).


details_of_an_s3_storage_are_returned(_Config) ->
    storage_test_utils:check_details(?PROVIDER_SELECTOR, ?S3, #{
        <<"hostname">> => ?S3_HOSTNAME_WITH_SCHEME,
        <<"secretKey">> => <<"*****">>,
        <<"signatureVersion">> => ?S3_DEFAULT_SIGNATURE_VERSIONS,
        <<"blockSize">> => ?S3_DEFAULT_BLOCK_SIZE,
        <<"storagePathType">> => <<"flat">>,
        <<"fileMode">> => <<"0664">>,
        <<"dirMode">> => <<"0775">>
    }).


s3_storage_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?S3),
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


s3_storage_pointed_at_what_is_not_there_stays_as_it_was(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?S3),
        storage_test_utils:check_unverified_modification_changes_nothing(
            ?PROVIDER_SELECTOR, Storage, Change
        )
    end, [
        #{<<"hostname">> => <<"http://0.0.0.0:9000">>},
        #{<<"bucketName">> => <<"dummyBucket">>},
        #{<<"accessKey">> => <<"dummyAccessKey">>},
        #{<<"secretKey">> => <<"dummySecretKey">>}
    ]).


s3_storage_is_removed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?S3),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{onenv_scenario = "1op_s3"}).


end_per_suite(_Config) ->
    oct_background:end_per_suite().
