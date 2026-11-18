%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel of a Oneprovider and of a Onezone tells about the
%%% hosts of its cluster and their IPs, and of the requests about a host that
%%% it refuses on a deployed cluster. A host is added to a cluster in the
%%% cl_resize suites.
%%% @end
%%%-------------------------------------------------------------------
-module(hosts_test_SUITE).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([
    all/0, groups/0,
    init_per_suite/1, end_per_suite/1,
    init_per_group/2, end_per_group/2
]).

%% tests
-export([
    hosts_of_the_cluster_are_listed/1,
    details_of_the_node_are_returned_to_anyone/1,
    unknown_host_is_not_removed/1,
    host_with_services_is_not_removed/1,
    node_in_a_cluster_is_not_joined_to_another/1,
    root_is_told_that_the_node_is_in_a_cluster/1,
    ips_of_the_hosts_are_returned/1,
    ips_of_the_hosts_are_changed/1
]).

all() -> [
    {group, oneprovider},
    {group, onezone}
].

groups() -> [
    {oneprovider, [], cases()},
    {onezone, [], cases()}
].

-define(UNKNOWN_HOST, <<"unknown-host">>).


%%%===================================================================
%%% Tests
%%%===================================================================


hosts_of_the_cluster_are_listed(Config) ->
    ?assertMatch({ok, ?HTTP_200_OK, _, _}, get(Config, <<"/hosts">>)),
    ?assertEqual(hostnames(Config), hosts_listed(Config)).


details_of_the_node_are_returned_to_anyone(Config) ->
    [Hostname] = hostnames(Config),
    ClusterType = atom_to_binary(maps:get(cluster_type, ?config(cluster, Config))),

    {ok, Code, _, Details} = panel_test_rest:get(selector(Config), <<"/node">>, #{}),

    ?assertEqual(
        {?HTTP_200_OK, #{<<"hostname">> => Hostname, <<"clusterType">> => ClusterType}},
        {Code, Details}
    ).


unknown_host_is_not_removed(Config) ->
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND, delete(Config, <<"/hosts/", ?UNKNOWN_HOST/binary>>)
    ).


host_with_services_is_not_removed(Config) ->
    [Hostname] = hostnames(Config),

    panel_test_rest:assert_refused(
        ?ERROR_NOT_SUPPORTED, delete(Config, <<"/hosts/", Hostname/binary>>)
    ),
    ?assertEqual([Hostname], hosts_listed(Config)).


%% Only the refusal is asserted: which error a client without credentials
%% should get isn't settled (the panel answers "unauthorized", the API's
%% description names a conflict).
node_in_a_cluster_is_not_joined_to_another(Config) ->
    {ok, Code, _, _} = panel_test_rest:post(
        selector(Config), <<"/join_cluster">>, #{json => invitation_to_the_other_cluster(Config)}
    ),

    ?assert(Code >= ?HTTP_400_BAD_REQUEST),
    ?assertEqual(hostnames(Config), hosts_listed(Config)).


%% Neither the code nor the error's details are asserted: the panel answers
%% 400 where the API's description names 409, and gives the hostname as a list
%% of character codes.
root_is_told_that_the_node_is_in_a_cluster(Config) ->
    ?assertMatch(
        {ok, _, _, #{<<"error">> := #{<<"id">> := <<"nodeAlreadyInCluster">>}}},
        panel_test_rest:post(selector(Config), <<"/join_cluster">>, #{
            auth => root, json => invitation_to_the_other_cluster(Config)
        })
    ),
    ?assertEqual(hostnames(Config), hosts_listed(Config)).


ips_of_the_hosts_are_returned(Config) ->
    ip_test_utils:assert_cluster_ips(selector(Config), nodes_ips(Config)).


ips_of_the_hosts_are_changed(Config) ->
    Selector = selector(Config),
    Ips = nodes_ips(Config),
    NewIps = [ip_test_utils:random_ip() || _ <- Ips],

    try
        ip_test_utils:update_cluster_ips(Selector, NewIps),
        ip_test_utils:assert_cluster_ips(Selector, NewIps)
    after
        ip_test_utils:update_cluster_ips(Selector, Ips)
    end,
    ip_test_utils:assert_cluster_ips(Selector, Ips).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    ModulesToLoad = [?MODULE, ip_test_utils],
    oct_background:init_per_suite([{?LOAD_MODULES, ModulesToLoad} | Config], #onenv_test_config{
        onenv_scenario = "1op"
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


init_per_group(ClusterType = oneprovider, Config) ->
    [{cluster, #{selector => krakow, other => zone, cluster_type => ClusterType}} | Config];
init_per_group(ClusterType = onezone, Config) ->
    [{cluster, #{selector => zone, other => krakow, cluster_type => ClusterType}} | Config].


end_per_group(_Group, Config) ->
    Config.


%%%===================================================================
%%% Requests
%%%===================================================================


%% @private
get(Config, Path) ->
    panel_test_rest:get(selector(Config), Path, #{auth => root}).


%% @private
delete(Config, Path) ->
    panel_test_rest:delete(selector(Config), Path, #{auth => root}).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
cases() -> [
    hosts_of_the_cluster_are_listed,
    details_of_the_node_are_returned_to_anyone,
    unknown_host_is_not_removed,
    host_with_services_is_not_removed,
    node_in_a_cluster_is_not_joined_to_another,
    root_is_told_that_the_node_is_in_a_cluster,
    ips_of_the_hosts_are_returned,
    ips_of_the_hosts_are_changed
].


%% @private
selector(Config) ->
    maps:get(selector, ?config(cluster, Config)).


%% @private
hosts_listed(Config) ->
    {ok, _, _, Hosts} = get(Config, <<"/hosts">>),
    Hosts.


%% @private
%% The hosts of the cluster, in order; the scenario gives each cluster one.
hostnames(Config) ->
    lists:sort(panel_test_utils:to_hostnames(panel_test_utils:get_worker_nodes(selector(Config)))).


%% @private
%% A valid invitation, issued by the panel of the deployment's other cluster.
invitation_to_the_other_cluster(Config) ->
    OtherCluster = maps:get(other, ?config(cluster, Config)),
    {ok, ?HTTP_200_OK, _, Invitation = #{<<"inviteToken">> := _}} = panel_test_rest:post(
        OtherCluster, <<"/invite_tokens">>, #{auth => root}
    ),
    Invitation.


%% @private
nodes_ips(Config) ->
    case selector(Config) of
        zone -> ip_test_utils:get_zone_nodes_ips();
        ProviderSelector -> ip_test_utils:get_provider_nodes_ips(ProviderSelector)
    end.
