%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of the panel of a Oneprovider before a deployment, on two nodes
%%% with no services deployed: of a node that joins the cluster of another
%%% panel and is removed from it (the group hosts_join, whose cases depend on
%%% their order and leave the nodes as they found them), and of what the
%%% panel tells about itself, its Oneprovider, its cluster and a Onezone
%%% (the cases of the *_before_deployment_test_base modules beside it). What
%%% the panel of a Onezone refuses before its deployment is tested in
%%% cl_deploy_oz_batch_test_SUITE.
%%% @end
%%%-------------------------------------------------------------------
-module(pre_deployment_op_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include("names.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, groups/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    free_node_is_not_joined_with_a_token_that_is_not_an_invitation/1,
    free_node_joins_the_cluster_of_the_invitation/1,
    host_without_services_is_removed/1,

    configuration_tells_that_the_cluster_is_not_deployed/1,
    progress_has_no_marker_set/1,
    dns_is_not_checked/1,
    web_certificate_is_not_described/1,

    cluster_configuration_is_not_returned/1,
    provider_details_are_not_changed_before_its_services_run/1,
    provider_is_not_unregistered_before_its_services_run/1,
    provider_is_not_registered_before_its_services_run/1,

    cluster_is_not_described_before_the_registration/1,
    members_are_not_counted_before_the_registration/1,
    user_is_not_invited_before_the_registration/1,

    onezone_is_not_described_without_a_token/1,
    onezone_of_the_registration_token_is_described/1
]).

all() -> [
    {group, hosts_join},
    {group, panel_before_deployment},
    {group, provider_before_deployment},
    {group, cluster_before_deployment},
    {group, zone_before_deployment}
].

groups() -> [
    {hosts_join, [], [
        free_node_is_not_joined_with_a_token_that_is_not_an_invitation,
        free_node_joins_the_cluster_of_the_invitation,
        host_without_services_is_removed
    ]},
    {panel_before_deployment, [parallel], [
        configuration_tells_that_the_cluster_is_not_deployed,
        progress_has_no_marker_set,
        dns_is_not_checked,
        web_certificate_is_not_described
    ]},
    {provider_before_deployment, [parallel], [
        cluster_configuration_is_not_returned,
        provider_details_are_not_changed_before_its_services_run,
        provider_is_not_unregistered_before_its_services_run,
        provider_is_not_registered_before_its_services_run
    ]},
    {cluster_before_deployment, [parallel], [
        cluster_is_not_described_before_the_registration,
        members_are_not_counted_before_the_registration,
        user_is_not_invited_before_the_registration
    ]},
    {zone_before_deployment, [parallel], [
        onezone_is_not_described_without_a_token,
        onezone_of_the_registration_token_is_described
    ]}
].


%%%===================================================================
%%% Tests
%%%===================================================================


free_node_is_not_joined_with_a_token_that_is_not_an_invitation(Config) ->
    {_ClusterNode, FreeNode} = panel_nodes(Config),

    panel_test_rest:assert_refused(
        ?ERR_TOKEN_INVALID, join_cluster(FreeNode, #{<<"inviteToken">> => <<"not-an-invitation">>})
    ).


free_node_joins_the_cluster_of_the_invitation(Config) ->
    {ClusterNode, FreeNode} = panel_nodes(Config),
    ?assertEqual(
        panel_test_utils:to_hostnames([ClusterNode]),
        cluster_management_test_utils:get_all_hosts(ClusterNode)
    ),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _}, join_cluster(FreeNode, invitation(ClusterNode))
    ),

    ?assertEqual(
        lists:sort(panel_test_utils:to_hostnames([ClusterNode, FreeNode])),
        cluster_management_test_utils:get_all_hosts(ClusterNode)
    ).


host_without_services_is_removed(Config) ->
    {ClusterNode, JoinedNode} = panel_nodes(Config),
    [JoinedHost] = panel_test_utils:to_hostnames([JoinedNode]),
    ?assert(lists:member(JoinedHost, cluster_management_test_utils:get_all_hosts(ClusterNode))),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        panel_test_rest:delete(ClusterNode, <<"/hosts/", JoinedHost/binary>>, #{auth => root})
    ),

    ?assertEqual(
        panel_test_utils:to_hostnames([ClusterNode]),
        cluster_management_test_utils:get_all_hosts(ClusterNode)
    ).


%%%===================================================================
%%% Tests of the panel, of its Oneprovider, of its cluster and of what it
%%% tells about a Onezone before a deployment (their code:
%%% panel_before_deployment_test_base, provider_before_deployment_test_base,
%%% cluster_before_deployment_test_base, zone_before_deployment_test_base)
%%%===================================================================


-define(RUN_PANEL_TEST(Config),
    panel_before_deployment_test_base:?FUNCTION_NAME(element(1, panel_nodes(Config)))
).
-define(RUN_PROVIDER_TEST(Config),
    provider_before_deployment_test_base:?FUNCTION_NAME(element(1, panel_nodes(Config)))
).
-define(RUN_CLUSTER_TEST(Config),
    cluster_before_deployment_test_base:?FUNCTION_NAME(element(1, panel_nodes(Config)))
).
-define(RUN_ZONE_TEST(Config),
    zone_before_deployment_test_base:?FUNCTION_NAME(element(1, panel_nodes(Config)))
).


configuration_tells_that_the_cluster_is_not_deployed(Config) ->
    ?RUN_PANEL_TEST(Config).


progress_has_no_marker_set(Config) ->
    ?RUN_PANEL_TEST(Config).


dns_is_not_checked(Config) ->
    ?RUN_PANEL_TEST(Config).


web_certificate_is_not_described(Config) ->
    ?RUN_PANEL_TEST(Config).


cluster_configuration_is_not_returned(Config) ->
    ?RUN_PROVIDER_TEST(Config).


provider_details_are_not_changed_before_its_services_run(Config) ->
    ?RUN_PROVIDER_TEST(Config).


provider_is_not_unregistered_before_its_services_run(Config) ->
    ?RUN_PROVIDER_TEST(Config).


provider_is_not_registered_before_its_services_run(Config) ->
    ?RUN_PROVIDER_TEST(Config).


cluster_is_not_described_before_the_registration(Config) ->
    ?RUN_CLUSTER_TEST(Config).


members_are_not_counted_before_the_registration(Config) ->
    ?RUN_CLUSTER_TEST(Config).


user_is_not_invited_before_the_registration(Config) ->
    ?RUN_CLUSTER_TEST(Config).


onezone_is_not_described_without_a_token(Config) ->
    ?RUN_ZONE_TEST(Config).


onezone_of_the_registration_token_is_described(Config) ->
    ?RUN_ZONE_TEST(Config).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


%% As in cl_resize_op_test_SUITE: a request goes to a node by its IP, so
%% without the check of the certificate. The first node gets the emergency
%% passphrase, which makes it a cluster that others can only be invited to.
init_per_suite(Config) ->
    ModulesToLoad = [?MODULE, ip_test_utils],
    oct_background:init_per_suite([{?LOAD_MODULES, ModulesToLoad} | Config], #onenv_test_config{
        onenv_scenario = "1op_2nodes_not_deployed_pebble",
        envs = [
            {op_panel, ctool, [
                {force_insecure_connections, true}
            ]}
        ],
        posthook = fun(NewConfig) ->
            panel_test_rest:set_host_address_infer_policy(ip),
            panel_test_rest:set_insecure_flag(),

            {ClusterNode, _FreeNode} = panel_nodes(NewConfig),
            panel_test_rpc:set_emergency_passphrase(ClusterNode, ?ONENV_EMERGENCY_PASSPHRASE),
            NewConfig
        end
    }).


%% Puts the testmaster back as init_per_suite found it, for a suite that the
%% same CT run starts next.
end_per_suite(_Config) ->
    oct_background:end_per_suite(),
    panel_test_rest:set_host_address_infer_policy(domain),
    panel_test_rest:unset_insecure_flag().


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
panel_nodes(Config) ->
    [ClusterNode, OtherNode] = ?config(op_panel_nodes, Config),
    {ClusterNode, OtherNode}.


%% @private
invitation(ClusterNode) ->
    {ok, ?HTTP_200_OK, _, Invitation = #{<<"inviteToken">> := _}} = panel_test_rest:post(
        ClusterNode, <<"/invite_tokens">>, #{auth => root}
    ),
    Invitation.


%% @private
%% A node outside a cluster has nobody to authenticate, so the request
%% carries no credentials.
join_cluster(Node, Invitation) ->
    panel_test_rest:post(Node, <<"/join_cluster">>, #{json => Invitation}).
