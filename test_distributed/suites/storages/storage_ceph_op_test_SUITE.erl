%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of the Ceph storages of a Oneprovider, against a Ceph cluster:
%%% those of the cephrados type, and those of the deprecated ceph type, which
%%% the panel adds no more but still serves.
%%% @end
%%%-------------------------------------------------------------------
-module(storage_ceph_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").

%% exported for CT
-export([all/0, groups/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    cephrados_storage_is_added/1,
    cephrados_storage_with_optional_parameters_is_added/1,
    cephrados_storage_of_a_missing_cluster_is_not_added/1,
    details_of_a_cephrados_storage_are_returned/1,
    cephrados_storage_is_modified/1,
    cephrados_storage_pointed_at_what_is_not_there_stays_as_it_was/1,
    cephrados_storage_is_removed/1,

    ceph_storage_is_not_added/1,
    details_of_a_ceph_storage_are_returned/1,
    ceph_storage_is_modified/1,
    ceph_storage_pointed_at_what_is_not_there_stays_as_it_was/1,
    ceph_storage_is_removed/1
]).

all() -> [
    {group, cephrados},
    {group, ceph}
].

groups() -> [
    {cephrados, [parallel], [
        cephrados_storage_is_added,
        cephrados_storage_with_optional_parameters_is_added,
        cephrados_storage_of_a_missing_cluster_is_not_added,
        details_of_a_cephrados_storage_are_returned,
        cephrados_storage_is_modified,
        cephrados_storage_pointed_at_what_is_not_there_stays_as_it_was,
        cephrados_storage_is_removed
    ]},
    {ceph, [parallel], [
        ceph_storage_is_not_added,
        details_of_a_ceph_storage_are_returned,
        ceph_storage_is_modified,
        ceph_storage_pointed_at_what_is_not_there_stays_as_it_was,
        ceph_storage_is_removed
    ]}
].

-define(PROVIDER_SELECTOR, krakow).

-define(CEPH(Type), #{
    <<"type">> => Type,
    <<"monitorHostname">> => ?CEPH_MONITOR_HOSTNAME,
    <<"clusterName">> => ?CEPH_CLUSTER_NAME,
    <<"poolName">> => ?CEPH_POOL_NAME,
    <<"username">> => ?CEPH_USERNAME,
    <<"key">> => ?CEPH_KEY
}).
-define(CEPHRADOS, ?CEPH(<<"cephrados">>)).
-define(CEPHRADOS_DEFAULT_BLOCK_SIZE, 4194304).
%% How the details show what a Ceph storage was added with.
-define(SHOWN_OTHERWISE, #{<<"key">> => <<"*****">>}).

%% What sends a storage to a pool, a user or a key that the cluster hasn't.
-define(CHANGES_TO_WHAT_IS_NOT_THERE, [
    #{<<"poolName">> => <<"dummy">>},
    #{<<"username">> => <<"dummy">>},
    #{<<"key">> => <<"dummy">>}
]).
%% TODO VFS-13152 a change of clusterName passes with dummy data but takes ~14
%% minutes, and a change of monitorHostname always times out
-define(CHANGES, [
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

%% The types that a storage can be added with.
-define(ADDED_STORAGE_TYPES, [
    <<"cephrados">>, <<"glusterfs">>, <<"http">>, <<"nfs">>, <<"nulldevice">>,
    <<"posix">>, <<"s3">>, <<"swift">>, <<"webdav">>, <<"xrootd">>
]).


%%%===================================================================
%%% Tests of a cephrados storage
%%%===================================================================


cephrados_storage_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?CEPHRADOS, ?SHOWN_OTHERWISE).


cephrados_storage_with_optional_parameters_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?CEPHRADOS#{
        <<"timeout">> => 20000,
        <<"qosParameters">> => #{<<"key">> => <<"value">>},
        <<"storagePathType">> => <<"flat">>,
        <<"blockSize">> => 1024
    }, ?SHOWN_OTHERWISE),
    storage_test_utils:check_added(
        ?PROVIDER_SELECTOR, ?CEPHRADOS#{<<"timeout">> => 10000}, ?SHOWN_OTHERWISE
    ).


cephrados_storage_of_a_missing_cluster_is_not_added(_Config) ->
    storage_test_utils:check_not_added(
        ?PROVIDER_SELECTOR,
        #{
            <<"type">> => <<"cephrados">>,
            <<"monitorHostname">> => <<"incorrect-monitor-hostname">>,
            <<"clusterName">> => <<"incorrect-cluster0name">>,
            <<"poolName">> => <<"incorrect-pool-name">>,
            <<"username">> => <<"incorrect-username">>,
            <<"key">> => <<"incorrect-key">>
        },
        ?ERR_STORAGE_TEST_FAILED(access)
    ).


details_of_a_cephrados_storage_are_returned(_Config) ->
    storage_test_utils:check_details(?PROVIDER_SELECTOR, ?CEPHRADOS, #{
        <<"key">> => <<"*****">>,
        <<"storagePathType">> => <<"flat">>,
        <<"blockSize">> => ?CEPHRADOS_DEFAULT_BLOCK_SIZE
    }).


cephrados_storage_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?CEPHRADOS),
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, Change)
    end, ?CHANGES).


cephrados_storage_pointed_at_what_is_not_there_stays_as_it_was(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?CEPHRADOS),
        storage_test_utils:check_unverified_modification_changes_nothing(
            ?PROVIDER_SELECTOR, Storage, Change
        )
    end, ?CHANGES_TO_WHAT_IS_NOT_THERE).


cephrados_storage_is_removed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?CEPHRADOS),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


%%%===================================================================
%%% Tests of a storage of the deprecated ceph type
%%%===================================================================


ceph_storage_is_not_added(_Config) ->
    Name = str_utils:rand_hex(10),
    panel_test_rest:assert_refused(
        ?ERR_BAD_VALUE_NOT_ALLOWED(<<Name/binary, ".type">>, ?ADDED_STORAGE_TYPES),
        storage_test_utils:add(?PROVIDER_SELECTOR, Name, ?CEPH(<<"ceph">>))
    ).


details_of_a_ceph_storage_are_returned(_Config) ->
    storage_test_utils:check_details(
        ?PROVIDER_SELECTOR, create_ceph_storage(), ?CEPH(<<"ceph">>), #{
            <<"key">> => <<"*****">>,
            <<"storagePathType">> => <<"flat">>
        }
    ).


ceph_storage_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, create_ceph_storage(), Change)
    end, ?CHANGES).


ceph_storage_pointed_at_what_is_not_there_stays_as_it_was(_Config) ->
    lists:foreach(fun(Change) ->
        storage_test_utils:check_unverified_modification_changes_nothing(
            ?PROVIDER_SELECTOR, create_ceph_storage(), Change
        )
    end, ?CHANGES_TO_WHAT_IS_NOT_THERE).


ceph_storage_is_removed(_Config) ->
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, create_ceph_storage()).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{onenv_scenario = "1op_ceph"}).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
%% Adds a storage of the ceph type below the REST API, which refuses the type.
-spec create_ceph_storage() -> storage_test_utils:storage().
create_ceph_storage() ->
    Name = str_utils:rand_hex(10),
    {Name, {ok, StorageId}} = panel_test_rpc:call(?PROVIDER_SELECTOR, op_worker_storage, add, [#{
        name => Name,
        params => #{
            type => <<"ceph">>,
            monitorHostname => ?CEPH_MONITOR_HOSTNAME,
            clusterName => ?CEPH_CLUSTER_NAME,
            poolName => ?CEPH_POOL_NAME,
            username => ?CEPH_USERNAME,
            key => ?CEPH_KEY,
            storagePathType => <<"flat">>,
            qosParameters => #{},
            lumaFeed => <<"auto">>
        }
    }]),
    {StorageId, Name}.
