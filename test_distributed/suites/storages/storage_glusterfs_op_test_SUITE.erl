%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of the GlusterFS storages of a Oneprovider, against a GlusterFS
%%% server.
%%% @end
%%%-------------------------------------------------------------------
-module(storage_glusterfs_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").

%% exported for CT
-export([all/0, groups/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    glusterfs_storage_is_added/1,
    glusterfs_storage_with_optional_parameters_is_added/1,
    glusterfs_storage_of_a_missing_volume_is_not_added/1,
    details_of_a_glusterfs_storage_are_returned/1,
    glusterfs_storage_is_modified/1,
    glusterfs_storage_pointed_at_what_is_not_there_stays_as_it_was/1,
    glusterfs_storage_is_removed/1
]).

all() -> [
    {group, glusterfs}
].

groups() -> [
    {glusterfs, [], [
        glusterfs_storage_is_added,
        glusterfs_storage_with_optional_parameters_is_added,
        glusterfs_storage_of_a_missing_volume_is_not_added,
        details_of_a_glusterfs_storage_are_returned,
        glusterfs_storage_is_modified,
        glusterfs_storage_pointed_at_what_is_not_there_stays_as_it_was,
        glusterfs_storage_is_removed
    ]}
].

-define(PROVIDER_SELECTOR, krakow).

-define(GLUSTERFS, #{
    <<"type">> => <<"glusterfs">>,
    <<"volume">> => ?GLUSTERFS_VOLUME,
    <<"hostname">> => ?GLUSTERFS_HOSTNAME
}).
-define(MISSING_GLUSTERFS, #{
    <<"type">> => <<"glusterfs">>,
    <<"volume">> => <<"bad-volume">>,
    <<"hostname">> => <<"bad-hostname">>
}).
-define(GLUSTERFS_DEFAULT_PORT, 24007).


%%%===================================================================
%%% Tests
%%%===================================================================


glusterfs_storage_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?GLUSTERFS).


glusterfs_storage_with_optional_parameters_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?GLUSTERFS#{
        <<"port">> => ?GLUSTERFS_PORT,
        <<"transport">> => <<"tcp">>,
        <<"mountPoint">> => <<"">>,
        <<"xlatorOptions">> => <<"TRANSLATOR1.OPTION1=VALUE1">>,
        <<"timeout">> => 20000,
        <<"qosParameters">> => #{<<"key">> => <<"value">>},
        <<"storagePathType">> => <<"canonical">>
    }),
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?GLUSTERFS#{
        <<"transport">> => <<"rdma">>, <<"timeout">> => 10000
    }),
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?GLUSTERFS#{
        <<"transport">> => <<"socket">>
    }).


glusterfs_storage_of_a_missing_volume_is_not_added(_Config) ->
    lists:foreach(fun(Spec) ->
        storage_test_utils:check_not_added(
            ?PROVIDER_SELECTOR, Spec, ?ERR_STORAGE_TEST_FAILED(access)
        )
    end, [
        ?MISSING_GLUSTERFS,
        ?MISSING_GLUSTERFS#{<<"mountPoint">> => <<"/bad/mountpoint">>}
    ]).


details_of_a_glusterfs_storage_are_returned(_Config) ->
    storage_test_utils:check_details(?PROVIDER_SELECTOR, ?GLUSTERFS, #{
        <<"port">> => ?GLUSTERFS_DEFAULT_PORT,
        <<"storagePathType">> => <<"canonical">>,
        <<"uid">> => 0,
        <<"gid">> => 0
    }).


glusterfs_storage_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?GLUSTERFS),
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, Change)
    end, [
        #{<<"transport">> => <<"rdma">>},
        #{<<"transport">> => <<"socket">>},
        #{<<"xlatorOptions">> => <<"TRANSLATOR1.OPTION1=VALUE1">>},
        #{<<"timeout">> => 20000},
        #{<<"timeout">> => 10000},
        #{<<"qosParameters">> => #{<<"key">> => <<"value">>}},
        #{
            <<"transport">> => <<"rdma">>,
            <<"xlatorOptions">> => <<"TRANSLATOR1.OPTION1=VALUE1">>,
            <<"timeout">> => 10000,
            <<"qosParameters">> => #{<<"key">> => <<"value">>}
        }
    ]).


glusterfs_storage_pointed_at_what_is_not_there_stays_as_it_was(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?GLUSTERFS),
        storage_test_utils:check_unverified_modification_changes_nothing(
            ?PROVIDER_SELECTOR, Storage, Change
        )
    end, [
        #{<<"volume">> => <<"bad-volume">>},
        #{<<"hostname">> => <<"bad-hostname">>},
        #{<<"port">> => 9999},
        #{<<"mountPoint">> => <<"/bad/mountpoint">>}
    ]).


glusterfs_storage_is_removed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?GLUSTERFS),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{onenv_scenario = "1op_gluster"}).


end_per_suite(_Config) ->
    oct_background:end_per_suite().
