%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of the WebDAV storages of a Oneprovider, against a WebDAV server.
%%% @end
%%%-------------------------------------------------------------------
-module(storage_webdav_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").

%% exported for CT
-export([all/0, groups/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    webdav_storage_is_added/1,
    webdav_storage_with_optional_parameters_is_added/1,
    webdav_storage_of_a_missing_endpoint_is_not_added/1,
    details_of_a_webdav_storage_are_returned/1,
    webdav_storage_is_modified/1,
    webdav_storage_pointed_at_what_is_not_there_stays_as_it_was/1,
    webdav_storage_is_removed/1
]).

all() -> [
    {group, webdav}
].

groups() -> [
    {webdav, [parallel], [
        webdav_storage_is_added,
        webdav_storage_with_optional_parameters_is_added,
        webdav_storage_of_a_missing_endpoint_is_not_added,
        details_of_a_webdav_storage_are_returned,
        webdav_storage_is_modified,
        webdav_storage_pointed_at_what_is_not_there_stays_as_it_was,
        webdav_storage_is_removed
    ]}
].

-define(PROVIDER_SELECTOR, krakow).

%% The REST model has the credentials optional; the WebDAV server of the
%% deployment takes no request without them, and none that writes a part of
%% a file unless it is made the SabreDAV way.
-define(WEBDAV, #{
    <<"type">> => <<"webdav">>,
    <<"endpoint">> => ?WEBDAV_ENDPOINT,
    <<"rangeWriteSupport">> => <<"sabredav">>,
    <<"credentialsType">> => <<"basic">>,
    <<"credentials">> => ?WEBDAV_BASIC_CREDENTIALS
}).
-define(MISSING_WEBDAV, ?WEBDAV#{<<"endpoint">> => <<"http://incorrect.endpoint">>}).
%% How the details show what a WebDAV storage was added with.
-define(SHOWN_OTHERWISE, #{<<"credentials">> => <<"*****">>}).
-define(WEBDAV_DEFAULT_CONNECTION_POOL_SIZE, 25).


%%%===================================================================
%%% Tests
%%%===================================================================


webdav_storage_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?WEBDAV, ?SHOWN_OTHERWISE).


webdav_storage_with_optional_parameters_is_added(_Config) ->
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?WEBDAV#{
        <<"storagePathType">> => <<"canonical">>,
        <<"verifyServerCertificate">> => true,
        <<"connectionPoolSize">> => 1,
        <<"maximumUploadSize">> => 0,
        <<"timeout">> => 20000,
        <<"qosParameters">> => #{<<"key">> => <<"value">>}
    }, ?SHOWN_OTHERWISE),
    storage_test_utils:check_added(?PROVIDER_SELECTOR, ?WEBDAV#{
        <<"verifyServerCertificate">> => false,
        <<"connectionPoolSize">> => 10,
        <<"maximumUploadSize">> => 1024
    }, ?SHOWN_OTHERWISE),
    storage_test_utils:check_added(
        ?PROVIDER_SELECTOR, ?WEBDAV#{<<"connectionPoolSize">> => 100}, ?SHOWN_OTHERWISE
    ).


webdav_storage_of_a_missing_endpoint_is_not_added(_Config) ->
    lists:foreach(fun(Spec) ->
        storage_test_utils:check_not_added(
            ?PROVIDER_SELECTOR, Spec, ?ERR_STORAGE_TEST_FAILED(access)
        )
    end, [
        ?MISSING_WEBDAV,
        ?MISSING_WEBDAV#{<<"rangeWriteSupport">> => <<"none">>},
        ?MISSING_WEBDAV#{<<"rangeWriteSupport">> => <<"moddav">>}
    ]).


details_of_a_webdav_storage_are_returned(_Config) ->
    storage_test_utils:check_details(?PROVIDER_SELECTOR, ?WEBDAV, #{
        <<"credentials">> => <<"*****">>,
        <<"authorizationHeader">> => <<"Authorization: Bearer {}">>,
        <<"verifyServerCertificate">> => true,
        <<"connectionPoolSize">> => ?WEBDAV_DEFAULT_CONNECTION_POOL_SIZE,
        <<"maximumUploadSize">> => 0,
        <<"storagePathType">> => <<"canonical">>,
        <<"fileMode">> => <<"0664">>,
        <<"dirMode">> => <<"0775">>
    }).


webdav_storage_is_modified(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?WEBDAV),
        storage_test_utils:check_modified(?PROVIDER_SELECTOR, Storage, Change)
    end, [
        #{<<"name">> => str_utils:rand_hex(10)},
        #{<<"timeout">> => 20000},
        #{<<"timeout">> => 10000},
        #{<<"qosParameters">> => #{<<"key">> => <<"value">>}},
        #{<<"verifyServerCertificate">> => true},
        #{<<"verifyServerCertificate">> => false},
        #{<<"connectionPoolSize">> => 40},
        #{<<"maximumUploadSize">> => 512},
        #{
            <<"name">> => str_utils:rand_hex(10),
            <<"timeout">> => 10000,
            <<"qosParameters">> => #{<<"key">> => <<"value">>},
            <<"verifyServerCertificate">> => false,
            <<"connectionPoolSize">> => 40,
            <<"maximumUploadSize">> => 512
        }
    ]).


webdav_storage_pointed_at_what_is_not_there_stays_as_it_was(_Config) ->
    lists:foreach(fun(Change) ->
        Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?WEBDAV),
        storage_test_utils:check_unverified_modification_changes_nothing(
            ?PROVIDER_SELECTOR, Storage, Change
        )
    end, [
        #{<<"endpoint">> => <<"http://0.0.0.0">>},
        #{<<"credentials">> => <<"dummy:dummy">>},
        #{<<"rangeWriteSupport">> => <<"moddav">>}
    ]).


webdav_storage_is_removed(_Config) ->
    Storage = storage_test_utils:create(?PROVIDER_SELECTOR, ?WEBDAV),
    storage_test_utils:check_removed(?PROVIDER_SELECTOR, Storage).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{onenv_scenario = "1op_webdav"}).


end_per_suite(_Config) ->
    oct_background:end_per_suite().
