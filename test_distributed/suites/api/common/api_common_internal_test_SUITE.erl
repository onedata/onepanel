%%%-------------------------------------------------------------------
%%% @author Piotr Duleba
%%% @copyright (C) 2021 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This file provides tests concerning onepanel internal API endpoints (REST).
%%% @end
%%%-------------------------------------------------------------------
-module(api_common_internal_test_SUITE).
-author("Piotr Duleba").

-include("api_test_runner.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% API
-export([
    groups/0,
    all/0,

    init_per_suite/1,
    end_per_suite/1
]).

-export([
    get_krakow_details_from_paris_test/1,
    get_krakow_details_from_zone_test/1,
    get_krakow_details_from_krakow_test/1
]).

groups() -> [
    {all_tests, [parallel], [
        get_krakow_details_from_paris_test,
        get_krakow_details_from_zone_test,
        get_krakow_details_from_krakow_test
    ]}
].

all() -> [
    {group, all_tests}
].


%%%===================================================================
%%% API
%%%===================================================================


get_krakow_details_from_paris_test(_Config) ->
    get_remote_op_details_test_base(paris, krakow).


get_krakow_details_from_zone_test(_Config) ->
    get_remote_op_details_test_base(zone, krakow).


get_krakow_details_from_krakow_test(_Config) ->
    get_remote_op_details_test_base(krakow, krakow).


%% @private
-spec get_remote_op_details_test_base(oct_background:entity_selector(), oct_background:entity_selector()) ->
    boolean().
get_remote_op_details_test_base(TargetEntitySelector, RemoteProviderSelector) ->
    RemoteProviderId = oct_background:get_provider_id(RemoteProviderSelector),

    ?assert(api_test_runner:run_tests([
        #scenario_spec{
            name = <<"Get remote provider details using /providers/{id} rest endpoint">>,
            type = rest,
            target_nodes = panel_test_utils:get_panel_nodes(TargetEntitySelector),
            client_spec = api_test_utils:build_only_member_allowed_client_spec(TargetEntitySelector),
            data_spec = build_get_remote_op_details_data_spec(),
            prepare_args_fun = build_get_remote_op_details_prepare_args_fun(RemoteProviderId),

            validate_result_fun = api_test_validate:http_200_ok(fun(RespBody) ->
                ExpDetails = get_expected_provider_details(RemoteProviderSelector),
                ?assertEqual(ExpDetails, RespBody)
            end)
        }
    ])).


%% @private
-spec build_get_remote_op_details_data_spec() -> api_test_runner:data_spec().
build_get_remote_op_details_data_spec() ->
    #data_spec{
        bad_values = [
            {bad_id, <<"inexistentProviderId">>, ?ERROR_NOT_FOUND}
        ]
    }.


%% @private
-spec build_get_remote_op_details_prepare_args_fun(binary()) -> api_test_runner:prepare_args_fun().
build_get_remote_op_details_prepare_args_fun(RemoteProviderId) ->
    fun(#api_test_ctx{data = Data}) ->
        {Id, _} = api_test_utils:maybe_substitute_bad_id(RemoteProviderId, Data),
        #rest_args{
            method = get,
            path = <<"providers/", Id/binary>>
        }
    end.


%% @private
-spec get_expected_provider_details(atom() | binary()) -> map().
get_expected_provider_details(Provider) ->
    ProviderId = oct_background:get_provider_id(Provider),
    OpDomain = oct_background:get_provider_domain(Provider),
    OpName = oct_background:get_provider_name(Provider),
    Localization = case oct_background:to_entity_placeholder(Provider) of
        krakow -> #{
            <<"geoLatitude">> => ?PROVIDER_KRAKOW_GEO_LATITUDE,
            <<"geoLongitude">> => ?PROVIDER_KRAKOW_GEO_LONGITUDE
        };
        paris -> #{
            <<"geoLatitude">> => ?PROVIDER_PARIS_GEO_LATITUDE,
            <<"geoLongitude">> => ?PROVIDER_PARIS_GEO_LONGITUDE
        }
    end,

    maps:merge(Localization, #{
        <<"name">> => OpName,
        <<"domain">> => OpDomain,
        <<"id">> => ProviderId,
        <<"cluster">> => ProviderId,
        <<"online">> => true
    }).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{
        onenv_scenario = "2op"
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().
