%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel answers about its Oneprovider before any service
%%% of the cluster is deployed. Each test takes a panel node that has an
%%% emergency passphrase; a suite of a scenario with nothing deployed calls
%%% them.
%%% @end
%%%-------------------------------------------------------------------
-module(provider_before_deployment_test_base).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").

%% tests
-export([
    cluster_configuration_is_not_returned/1,
    provider_details_are_not_changed_before_its_services_run/1,
    provider_is_not_unregistered_before_its_services_run/1,
    provider_is_not_registered_before_its_services_run/1
]).

-define(DETAILS_PATH, <<"/provider">>).


%%%===================================================================
%%% Tests
%%%===================================================================


-spec cluster_configuration_is_not_returned(node()) -> ok.
cluster_configuration_is_not_returned(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND,
        panel_test_rest:get(PanelNode, <<"/provider/configuration">>, #{auth => root})
    ).


-spec provider_details_are_not_changed_before_its_services_run(node()) -> ok.
provider_details_are_not_changed_before_its_services_run(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERR_SERVICE_UNAVAILABLE,
        panel_test_rest:patch(PanelNode, ?DETAILS_PATH, #{
            auth => root, json => #{<<"name">> => <<"another-name">>}
        })
    ).


-spec provider_is_not_unregistered_before_its_services_run(node()) -> ok.
provider_is_not_unregistered_before_its_services_run(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERR_SERVICE_UNAVAILABLE, panel_test_rest:delete(PanelNode, ?DETAILS_PATH, #{auth => root})
    ).


-spec provider_is_not_registered_before_its_services_run(node()) -> ok.
provider_is_not_registered_before_its_services_run(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERR_SERVICE_UNAVAILABLE,
        panel_test_rest:post(PanelNode, ?DETAILS_PATH, #{auth => root, json => #{
            <<"name">> => <<"a-name">>,
            <<"adminEmail">> => <<"admin@example.com">>,
            <<"subdomainDelegation">> => false,
            <<"domain">> => <<"provider.example.com">>,
            <<"token">> => <<"a token that is never read">>
        }})
    ).
