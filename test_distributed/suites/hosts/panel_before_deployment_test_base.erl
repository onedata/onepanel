%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel of a Oneprovider tells about itself before any
%%% service of its cluster is deployed. Each test takes a panel node that has
%%% an emergency passphrase; a suite of a scenario with nothing deployed calls
%%% them.
%%% @end
%%%-------------------------------------------------------------------
-module(panel_before_deployment_test_base).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").

%% tests
-export([
    configuration_tells_that_the_cluster_is_not_deployed/1,
    progress_has_no_marker_set/1,
    dns_is_not_checked/1,
    web_certificate_is_not_described/1
]).

-define(ONES3_KEYS, [<<"oneS3Enabled">>, <<"oneS3Domain">>, <<"oneS3Port">>]).
-define(KNOWN_MARKERS, [
    <<"clusterNodes">>, <<"clusterIps">>, <<"webCertificate">>, <<"dnsCheck">>, <<"isRegistered">>
]).


%%%===================================================================
%%% Tests
%%%===================================================================


%% The keys about OneS3 aren't asserted: the API's description requires them,
%% the panel of a Oneprovider that isn't registered leaves them out.
-spec configuration_tells_that_the_cluster_is_not_deployed(node()) -> ok.
configuration_tells_that_the_cluster_is_not_deployed(PanelNode) ->
    {Build, Version} = panel_test_rpc:call(PanelNode, onepanel, get_build_and_version, []),
    {ok, Code, _, Configuration} = panel_test_rest:get(PanelNode, <<"/configuration">>, #{}),

    ?assertEqual(
        {?HTTP_200_OK, #{
            <<"serviceType">> => <<"oneprovider">>,
            <<"build">> => Build,
            <<"version">> => Version,
            <<"deployed">> => false,
            <<"isRegistered">> => false,
            <<"clusterId">> => null,
            <<"providerId">> => null,
            <<"providerName">> => null,
            <<"providerDomain">> => null,
            <<"zoneDomain">> => null
        }},
        {Code, maps:without(?ONES3_KEYS, Configuration)}
    ).


%% The marker of the storages isn't asserted: the API's description names it
%% "storageSetup", the panel answers "storagesSetup".
-spec progress_has_no_marker_set(node()) -> ok.
progress_has_no_marker_set(PanelNode) ->
    {ok, Code, _, Progress} = panel_test_rest:get(PanelNode, <<"/progress">>, #{auth => root}),

    ?assertEqual(
        {?HTTP_200_OK, maps:from_keys(?KNOWN_MARKERS, false)},
        {Code, maps:with(?KNOWN_MARKERS, Progress)}
    ).


-spec dns_is_not_checked(node()) -> ok.
dns_is_not_checked(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND, panel_test_rest:get(PanelNode, <<"/dns_check">>, #{auth => root})
    ).


-spec web_certificate_is_not_described(node()) -> ok.
web_certificate_is_not_described(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND, panel_test_rest:get(PanelNode, <<"/web_cert">>, #{auth => root})
    ).
