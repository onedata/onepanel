%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel of a Oneprovider answers about a Onezone before
%%% the provider is registered, when only a registration token can tell
%%% which Onezone it is. Each test takes a panel node that has an emergency
%%% passphrase; a suite of a scenario with nothing deployed calls them.
%%% @end
%%%-------------------------------------------------------------------
-module(zone_before_deployment_test_base).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% tests
-export([
    onezone_is_not_described_without_a_token/1,
    onezone_of_the_registration_token_is_described/1
]).

-define(ONEZONE_INFO_PATH, <<"/provider/onezone_info">>).


%%%===================================================================
%%% Tests
%%%===================================================================


-spec onezone_is_not_described_without_a_token(node()) -> ok.
onezone_is_not_described_without_a_token(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERR_MISSING_REQUIRED_VALUE(<<"token">>),
        panel_test_rest:get(PanelNode, ?ONEZONE_INFO_PATH, #{auth => root})
    ).


-spec onezone_of_the_registration_token_is_described(node()) -> ok.
onezone_of_the_registration_token_is_described(PanelNode) ->
    Token = tokens_test_utils:create_provider_registration_token(
        oct_background:get_user_id(admin)
    ),
    Expected = #{
        <<"domain">> => oct_background:get_zone_domain(),
        <<"name">> => ozw_test_rpc:call(oz_worker, get_name, []),
        <<"version">> => ozw_test_rpc:call(oz_worker, get_release_version, []),
        <<"online">> => true,
        <<"compatible">> => true,
        <<"subdomainDelegationSupported">> =>
            ozw_test_rpc:get_env(subdomain_delegation_supported)
    },

    {ok, Code, _, Body} = panel_test_rest:get(
        PanelNode, <<?ONEZONE_INFO_PATH/binary, "?token=", Token/binary>>, #{auth => root}
    ),
    ?assertEqual({?HTTP_200_OK, Expected}, {Code, Body}).
