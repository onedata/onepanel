%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel tells about a deployed and registered Oneprovider
%%% (its details, the configuration of its cluster, its transfers mock, the
%%% details of a provider asked by id) and of the changes it takes: of the
%%% details and of the transfers mock. A registration, a deployment and an
%%% unregistration are tested in the cluster suites, a change of the domain in
%%% the dns suites.
%%% @end
%%%-------------------------------------------------------------------
-module(provider_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1, init_per_testcase/2, end_per_testcase/2]).

%% tests
-export([
    provider_details_are_returned/1,
    provider_details_are_changed/1,
    details_that_onezone_refuses_are_not_changed/1,
    registered_provider_is_not_registered_again/1,
    cluster_configuration_is_returned/1,
    deployed_cluster_is_not_deployed_again/1,
    transfers_mock_is_switched/1,
    provider_is_described_to_a_member_of_its_cluster/1,
    another_provider_is_described_to_a_member_of_both_clusters/1,
    provider_is_not_described_to_root/1,
    unknown_provider_is_not_found/1
]).

%% The cases run in this order: one changes the name of the provider, which
%% the later ones read.
all() -> [
    provider_details_are_returned,
    provider_details_are_changed,
    details_that_onezone_refuses_are_not_changed,
    registered_provider_is_not_registered_again,
    cluster_configuration_is_returned,
    deployed_cluster_is_not_deployed_again,
    transfers_mock_is_switched,
    provider_is_described_to_a_member_of_its_cluster,
    another_provider_is_described_to_a_member_of_both_clusters,
    provider_is_not_described_to_root,
    unknown_provider_is_not_found
].

-define(PROVIDER_SELECTOR, krakow).
-define(OTHER_PROVIDER_SELECTOR, paris).
-define(PANELS, [krakow, paris, zone]).

-define(DETAILS_PATH, <<"/provider">>).
-define(CONFIGURATION_PATH, <<"/provider/configuration">>).
-define(TRANSFERS_MOCK_PATH, <<"/provider/debug/transfers_mock">>).

%% The email of the admin that the chart of a deployment registers a provider with.
-define(ADMIN_EMAIL, <<"getting-started@onedata.org">>).
%% The port that the panel tells for OneS3 when none is set; the scenario
%% deploys no OneS3.
-define(DEFAULT_ONES3_PORT, 4443).

-define(CHANGED_DETAILS, #{
    <<"name">> => <<"another-name">>,
    <<"geoLatitude">> => 12.5,
    <<"geoLongitude">> => -45.25,
    <<"adminEmail">> => <<"another-admin@example.com">>
}).
-define(CASES_THAT_CHANGE_DETAILS, [
    provider_details_are_changed, details_that_onezone_refuses_are_not_changed
]).

%% The provider learns of a change of its details from Onezone, so a read
%% right after the change may still give the old ones.
-define(ATTEMPTS, 10).


%%%===================================================================
%%% Tests
%%%===================================================================


provider_details_are_returned(_Config) ->
    ?assertEqual(
        {?HTTP_200_OK, details_of_the_deployment()},
        code_and_body(get(?PROVIDER_SELECTOR, ?DETAILS_PATH))
    ).


provider_details_are_changed(_Config) ->
    Details = details_of_the_deployment(),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _}, patch(?PROVIDER_SELECTOR, ?DETAILS_PATH, ?CHANGED_DETAILS)
    ),
    ?assertEqual(maps:merge(Details, ?CHANGED_DETAILS), details(), ?ATTEMPTS),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        patch(?PROVIDER_SELECTOR, ?DETAILS_PATH, maps:with(maps:keys(?CHANGED_DETAILS), Details))
    ),
    ?assertEqual(Details, details(), ?ATTEMPTS).


%% Onezone decides what a name, a location and an email may be; the panel
%% passes its refusal on as the error of the provider's nodes.
details_that_onezone_refuses_are_not_changed(_Config) ->
    Hosts = space_test_utils:provider_hostnames(?PROVIDER_SELECTOR),

    lists:foreach(fun({Change, Refusal}) ->
        panel_test_rest:assert_refused(
            ?ERR_ON_NODES(Refusal, Hosts), patch(?PROVIDER_SELECTOR, ?DETAILS_PATH, Change)
        )
    end, [
        {#{<<"name">> => <<"0">>}, ?ERR_BAD_VALUE_NAME(undefined)},
        {
            #{<<"geoLatitude">> => 91},
            ?ERR_BAD_VALUE_NOT_IN_RANGE(<<"latitude">>, -90, 90)
        },
        {
            #{<<"geoLongitude">> => 191},
            ?ERR_BAD_VALUE_NOT_IN_RANGE(<<"longitude">>, -180, 180)
        },
        {#{<<"adminEmail">> => <<"not an email">>}, ?ERR_BAD_VALUE_EMAIL}
    ]),
    ?assertEqual(details_of_the_deployment(), details()).


registered_provider_is_not_registered_again(_Config) ->
    panel_test_rest:assert_refused(
        ?ERROR_ALREADY_EXISTS,
        post(?PROVIDER_SELECTOR, ?DETAILS_PATH, #{
            <<"name">> => <<"another-name">>,
            <<"adminEmail">> => <<"another-admin@example.com">>,
            <<"subdomainDelegation">> => false,
            <<"domain">> => <<"another.example.com">>,
            <<"token">> => <<"a token that is never read">>
        })
    ),
    ?assertEqual(details_of_the_deployment(), details()).


cluster_configuration_is_returned(_Config) ->
    [Host] = Hosts = space_test_utils:provider_hostnames(?PROVIDER_SELECTOR),

    ?assertEqual(
        {?HTTP_200_OK, #{
            <<"cluster">> => #{
                <<"master">> => Host,
                <<"hosts">> => Hosts,
                <<"databases">> => #{<<"hosts">> => Hosts},
                <<"managers">> => #{<<"mainHost">> => Host, <<"hosts">> => Hosts},
                <<"workers">> => #{<<"hosts">> => Hosts},
                <<"oneS3">> => #{<<"hosts">> => [], <<"port">> => ?DEFAULT_ONES3_PORT}
            },
            <<"oneprovider">> => #{
                <<"name">> => oct_background:get_provider_name(?PROVIDER_SELECTOR),
                <<"configured">> => true
            }
        }},
        code_and_body(get(?PROVIDER_SELECTOR, ?CONFIGURATION_PATH))
    ).


deployed_cluster_is_not_deployed_again(_Config) ->
    Configuration = code_and_body(get(?PROVIDER_SELECTOR, ?CONFIGURATION_PATH)),

    panel_test_rest:assert_refused(
        ?ERROR_ALREADY_EXISTS,
        post(?PROVIDER_SELECTOR, ?CONFIGURATION_PATH, #{
            <<"cluster">> => #{
                <<"nodes">> => #{<<"node1">> => #{<<"hostname">> => <<"another-host">>}},
                <<"databases">> => #{<<"nodes">> => [<<"node1">>]},
                <<"managers">> => #{<<"mainNode">> => <<"node1">>, <<"nodes">> => [<<"node1">>]},
                <<"workers">> => #{<<"nodes">> => [<<"node1">>]}
            }
        })
    ),
    ?assertEqual(Configuration, code_and_body(get(?PROVIDER_SELECTOR, ?CONFIGURATION_PATH))).


transfers_mock_is_switched(_Config) ->
    Enabled = is_transfers_mock_enabled(),

    try
        ?assertMatch(
            {ok, ?HTTP_204_NO_CONTENT, _, _},
            patch(?PROVIDER_SELECTOR, ?TRANSFERS_MOCK_PATH, #{<<"transfersMock">> => not Enabled})
        ),
        ?assertEqual(not Enabled, is_transfers_mock_enabled())
    after
        patch(?PROVIDER_SELECTOR, ?TRANSFERS_MOCK_PATH, #{<<"transfersMock">> => Enabled})
    end,
    ?assertEqual(Enabled, is_transfers_mock_enabled()).


%% The panel of a Oneprovider asks its Onezone with the credentials of the
%% member, the panel of the Onezone asks its own worker.
provider_is_described_to_a_member_of_its_cluster(_Config) ->
    ProviderId = oct_background:get_provider_id(?PROVIDER_SELECTOR),
    Member = member_of_the_clusters(?PANELS),
    Expected = #{
        <<"id">> => ProviderId,
        <<"cluster">> => ProviderId,
        <<"name">> => oct_background:get_provider_name(?PROVIDER_SELECTOR),
        <<"domain">> => oct_background:get_provider_domain(?PROVIDER_SELECTOR),
        <<"geoLatitude">> => ?PROVIDER_KRAKOW_GEO_LATITUDE,
        <<"geoLongitude">> => ?PROVIDER_KRAKOW_GEO_LONGITUDE,
        <<"online">> => true
    },

    lists:foreach(fun(Panel) ->
        ?assertEqual(
            {Panel, {?HTTP_200_OK, Expected}},
            {Panel, code_and_body(describe(Panel, ProviderId, Member))}
        )
    end, ?PANELS).


another_provider_is_described_to_a_member_of_both_clusters(_Config) ->
    OtherProviderId = oct_background:get_provider_id(?OTHER_PROVIDER_SELECTOR),
    Member = member_of_the_clusters([?PROVIDER_SELECTOR, ?OTHER_PROVIDER_SELECTOR]),

    ?assertEqual(
        {?HTTP_200_OK, #{
            <<"id">> => OtherProviderId,
            <<"cluster">> => OtherProviderId,
            <<"name">> => oct_background:get_provider_name(?OTHER_PROVIDER_SELECTOR),
            <<"domain">> => oct_background:get_provider_domain(?OTHER_PROVIDER_SELECTOR),
            <<"geoLatitude">> => ?PROVIDER_PARIS_GEO_LATITUDE,
            <<"geoLongitude">> => ?PROVIDER_PARIS_GEO_LONGITUDE,
            <<"online">> => true
        }},
        code_and_body(describe(?PROVIDER_SELECTOR, OtherProviderId, Member))
    ).


%% Pins PRV-7 (VFS-13075): root should be described the provider; the fix
%% turns this case red.
provider_is_not_described_to_root(_Config) ->
    ProviderId = oct_background:get_provider_id(?PROVIDER_SELECTOR),

    lists:foreach(fun(Panel) ->
        panel_test_rest:assert_refused(?ERROR_NOT_FOUND, describe(Panel, ProviderId, root))
    end, ?PANELS).


unknown_provider_is_not_found(_Config) ->
    Member = member_of_the_clusters(?PANELS),

    lists:foreach(fun(Panel) ->
        panel_test_rest:assert_refused(
            ?ERROR_NOT_FOUND, describe(Panel, <<"unknown-provider">>, Member)
        )
    end, ?PANELS).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite([{?LOAD_MODULES, [?MODULE]} | Config], #onenv_test_config{
        onenv_scenario = "2op"
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


init_per_testcase(_Case, Config) ->
    Config.


%% Should a case fail between its change of the details and its own restoring
%% of them, they are put back here.
end_per_testcase(Case, _Config) ->
    case lists:member(Case, ?CASES_THAT_CHANGE_DETAILS) of
        true ->
            Restored = maps:with(maps:keys(?CHANGED_DETAILS), details_of_the_deployment()),
            patch(?PROVIDER_SELECTOR, ?DETAILS_PATH, Restored),
            ok;
        false ->
            ok
    end.


%%%===================================================================
%%% Requests
%%%===================================================================


%% @private
get(Panel, Path) ->
    panel_test_rest:get(Panel, Path, #{auth => root}).


%% @private
patch(Panel, Path, Body) ->
    panel_test_rest:patch(Panel, Path, #{auth => root, json => Body}).


%% @private
post(Panel, Path, Body) ->
    panel_test_rest:post(Panel, Path, #{auth => root, json => Body}).


%% @private
describe(Panel, ProviderId, Auth) ->
    panel_test_rest:get(Panel, <<"/providers/", ProviderId/binary>>, #{auth => Auth}).


%% @private
details() ->
    {ok, ?HTTP_200_OK, _, Details} = get(?PROVIDER_SELECTOR, ?DETAILS_PATH),
    Details.


%% @private
is_transfers_mock_enabled() ->
    {ok, ?HTTP_200_OK, _, #{<<"transfersMock">> := Enabled}} =
        get(?PROVIDER_SELECTOR, ?TRANSFERS_MOCK_PATH),
    Enabled.


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
code_and_body({ok, Code, _Headers, Body}) ->
    {Code, Body}.


%% @private
%% The details that the chart of the deployment gives the provider.
details_of_the_deployment() ->
    #{
        <<"id">> => oct_background:get_provider_id(?PROVIDER_SELECTOR),
        <<"name">> => oct_background:get_provider_name(?PROVIDER_SELECTOR),
        <<"domain">> => oct_background:get_provider_domain(?PROVIDER_SELECTOR),
        <<"onezoneDomainName">> => oct_background:get_zone_domain(),
        <<"geoLatitude">> => ?PROVIDER_KRAKOW_GEO_LATITUDE,
        <<"geoLongitude">> => ?PROVIDER_KRAKOW_GEO_LONGITUDE,
        <<"adminEmail">> => ?ADMIN_EMAIL,
        <<"subdomainDelegation">> => false
    }.


%% @private
%% The credentials of a new user of Onezone who is a member, with no
%% privileges, of the cluster of each of the panels.
member_of_the_clusters(Panels) ->
    UserId = ozw_test_rpc:create_user(),
    lists:foreach(fun(Panel) ->
        [PanelNode | _] = panel_test_utils:get_panel_nodes(Panel),
        ClusterId = panel_test_rpc:get_cluster_id(PanelNode),
        ozw_test_rpc:add_user_to_cluster(ClusterId, UserId, [])
    end, Panels),
    {token, tokens_test_utils:create_access_token(UserId)}.
