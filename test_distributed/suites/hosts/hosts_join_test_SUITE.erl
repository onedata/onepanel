%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of a node that joins the cluster of another panel and is removed
%%% from it, on two nodes with no services deployed. The cases depend on
%%% their order, and leave the nodes as they found them.
%%% @end
%%%-------------------------------------------------------------------
-module(hosts_join_test_SUITE).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include("names.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    free_node_is_not_joined_with_a_token_that_is_not_an_invitation/1,
    free_node_joins_the_cluster_of_the_invitation/1,
    host_without_services_is_removed/1
]).

all() -> [
    free_node_is_not_joined_with_a_token_that_is_not_an_invitation,
    free_node_joins_the_cluster_of_the_invitation,
    host_without_services_is_removed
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
    ?assertEqual([hostname(ClusterNode)], hosts_listed(ClusterNode)),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _}, join_cluster(FreeNode, invitation(ClusterNode))
    ),

    ?assertEqual(
        lists:sort([hostname(ClusterNode), hostname(FreeNode)]), hosts_listed(ClusterNode)
    ).


host_without_services_is_removed(Config) ->
    {ClusterNode, JoinedNode} = panel_nodes(Config),
    JoinedHost = hostname(JoinedNode),
    ?assert(lists:member(JoinedHost, hosts_listed(ClusterNode))),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        panel_test_rest:delete(ClusterNode, <<"/hosts/", JoinedHost/binary>>, #{auth => root})
    ),

    ?assertEqual([hostname(ClusterNode)], hosts_listed(ClusterNode)).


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


end_per_suite(_Config) ->
    oct_background:end_per_suite().


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
panel_nodes(Config) ->
    [ClusterNode, OtherNode] = ?config(op_panel_nodes, Config),
    {ClusterNode, OtherNode}.


%% @private
hostname(Node) ->
    dns_test_utils:get_hostname(Node).


%% @private
hosts_listed(Node) ->
    {ok, ?HTTP_200_OK, _, Hosts} = panel_test_rest:get(Node, <<"/hosts">>, #{auth => root}),
    lists:sort(Hosts).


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
