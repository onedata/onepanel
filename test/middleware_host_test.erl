%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a cluster's hosts, down to the mocked
%%% service executor and the mocked state of the panel's own cluster: the
%%% handlers' process/1 runs, no step of a service does.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_host_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

%% Each cluster type with its main service and the path of its hosts' IPs.
-define(CLUSTERS, [
    {oneprovider, ?SERVICE_OP, <<"/provider/cluster_ips">>},
    {onezone, ?SERVICE_OZ, <<"/zone/cluster_ips">>}
]).

%% The hosts of the panel's cluster before a test; the first serves the
%% requests.
-define(HOSTS, ["host1", "host2"]).

-define(JOIN_TOKEN, <<"token1">>).
-define(CLUSTER_IPS, #{
    isConfigured => true,
    hosts => #{<<"host1">> => <<"10.0.0.1">>, <<"host2">> => <<"10.0.0.2">>}
}).


%%%===================================================================
%%% Tests
%%%===================================================================


hosts_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0,
        hosts_are_listed_in_order()
        ++ details_of_the_node_are_returned_to_anyone()
        ++ host_is_added()
        ++ [fun failed_addition_is_reported_with_its_host/0]
        ++ [fun addition_answered_in_ok_is_returned_as_it_is/0]
        ++ host_is_removed()
        ++ unknown_host_is_not_removed()
        ++ host_with_services_is_not_removed()
        ++ guest_joins_a_free_node_to_the_cluster_of_the_token()
        ++ node_in_a_cluster_is_not_joined_to_another()
        ++ root_is_told_that_the_node_is_in_a_cluster()
        ++ [fun invalid_invite_token_is_refused/0]
        ++ ips_of_the_hosts_are_returned()
        ++ ips_of_the_hosts_are_set()
        ++ setting_the_ips_needs_the_services_healthy()
        ++ every_other_endpoint_is_served_while_the_services_are_down()
    }}.


%% @private
hosts_are_listed_in_order() ->
    [{middleware_test_utils:title("hosts listed", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        meck:expect(service_onepanel, get_hosts, fun() -> ["host2", "host1"] end),
        ?assertEqual(
            {ok, #rest_resp{code = ?HTTP_200_OK, body = [<<"host1">>, <<"host2">>]}},
            middleware_test_utils:get(<<"/hosts">>, ?MEMBER)
        )
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


%% @private
details_of_the_node_are_returned_to_anyone() ->
    [{middleware_test_utils:title("details of the node", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        ?assertEqual(
            {ok, #rest_resp{code = ?HTTP_200_OK, body = #{
                <<"hostname">> => <<"host1">>, <<"clusterType">> => ClusterType
            }}},
            middleware_test_utils:get(<<"/node">>, ?GUEST_CLIENT)
        )
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


%% @private
host_is_added() ->
    [{middleware_test_utils:title("host added", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        Added = #{hostname => <<"host3">>},
        middleware_test_executor:returns(middleware_test_executor:step_done(
            ?SERVICE_PANEL, extend_cluster, [{"host1", Added}]
        )),
        ?assertEqual(
            {ok, #rest_resp{code = ?HTTP_200_OK, body = Added}},
            add_host(<<"host3.example.com">>)
        ),
        ?assertEqual(
            [?SERVICE_PANEL, extend_cluster, #{address => <<"host3.example.com">>}],
            middleware_test_executor:executed_action()
        )
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


failed_addition_is_reported_with_its_host() ->
    middleware_test_executor:returns(middleware_test_executor:step_failed(
        ?SERVICE_PANEL, extend_cluster, [{"host1", ?ERROR_TIMEOUT}]
    )),
    ?assertEqual(
        ?ERR_ON_NODES(?ERROR_TIMEOUT, [<<"host1">>]), add_host(<<"host3.example.com">>)
    ).


%% A step's result in {ok, _} reaches the handler as it is, not wrapped
%% again (middleware_handler_utils:service_call/5). The modules whose steps
%% run in place answer through the executor's double, which reads the
%% records with service_utils as the helper does and copies only the
%% helper's last clause, this one; so this test is where that clause of the
%% helper itself is read.
addition_answered_in_ok_is_returned_as_it_is() ->
    Added = #{hostname => <<"host3">>},
    middleware_test_executor:returns(middleware_test_executor:step_done(
        ?SERVICE_PANEL, extend_cluster, [{"host1", {ok, Added}}]
    )),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Added}}, add_host(<<"host3.example.com">>)
    ).


%% @private
host_is_removed() ->
    [{middleware_test_utils:title("host removed", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        middleware_test_executor:returns(middleware_test_executor:step_done(
            ?SERVICE_PANEL, leave_cluster, [{"host2", ok}]
        )),
        ?assertEqual(ok, middleware_test_utils:delete(<<"/hosts/host2">>, ?ADMIN)),
        ?assertEqual(
            [?SERVICE_PANEL, leave_cluster, #{hosts => ["host2"]}],
            middleware_test_executor:executed_action()
        )
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


%% @private
unknown_host_is_not_removed() ->
    [{middleware_test_utils:title("unknown host not removed", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        ?assertEqual(
            ?ERROR_NOT_FOUND, middleware_test_utils:delete(<<"/hosts/host9">>, ?ADMIN)
        )
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


%% @private
host_with_services_is_not_removed() ->
    [{middleware_test_utils:title("host with services not removed", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        meck:expect(service_onepanel, is_host_used, fun("host2") -> true end),
        ?assertEqual(
            ?ERROR_NOT_SUPPORTED, middleware_test_utils:delete(<<"/hosts/host2">>, ?ADMIN)
        )
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


%% @private
guest_joins_a_free_node_to_the_cluster_of_the_token() ->
    [{middleware_test_utils:title("free node joined", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        node_is_free(),
        middleware_test_executor:returns(middleware_test_executor:step_done(
            ?SERVICE_PANEL, join_cluster, [{"host1", ok}]
        )),
        ?assertEqual(ok, join_cluster(?GUEST_CLIENT)),
        ?assertEqual(
            [?SERVICE_PANEL, join_cluster, #{
                invite_token => ?JOIN_TOKEN, cluster_host => "host5"
            }],
            middleware_test_executor:executed_action()
        )
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


%% @private
%% Only the refusal is asserted: which error a guest should get isn't settled
%% (the code answers "unauthorized", the API's description names a conflict).
node_in_a_cluster_is_not_joined_to_another() ->
    [{middleware_test_utils:title("node in a cluster not joined", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        ?assertMatch({error, _}, join_cluster(?GUEST_CLIENT)),
        ?assertEqual(0, meck:num_calls(service, apply_sync, '_'))
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


%% @private
%% The error's hostname isn't asserted: in what form it should travel isn't
%% settled (the handler gives it as a list of characters).
root_is_told_that_the_node_is_in_a_cluster() ->
    [{middleware_test_utils:title("root's join of a node in a cluster", ClusterType), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        ?assertMatch(?ERR_NODE_ALREADY_IN_CLUSTER(_), join_cluster(?ROOT_CLIENT))
    end} || {ClusterType, _MainService, _IpsPath} <- ?CLUSTERS].


invalid_invite_token_is_refused() ->
    node_is_free(),
    meck:expect(invite_tokens, get_cluster_host, fun(Token) -> meck:passthrough([Token]) end),
    ?assertEqual(?ERR_TOKEN_INVALID, join_cluster(?GUEST_CLIENT)).


%% @private
ips_of_the_hosts_are_returned() ->
    [{middleware_test_utils:title("IPs of the hosts", IpsPath), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        middleware_test_executor:returns(middleware_test_executor:step_done(
            MainService, format_cluster_ips, [{"host1", ?CLUSTER_IPS}]
        )),
        ?assertEqual(
            {ok, #rest_resp{code = ?HTTP_200_OK, body = ?CLUSTER_IPS}},
            middleware_test_utils:get(IpsPath, ?MEMBER)
        ),
        ?assertEqual(
            [MainService, format_cluster_ips, #{}], middleware_test_executor:executed_action()
        )
    end} || {ClusterType, MainService, IpsPath} <- ?CLUSTERS].


%% @private
ips_of_the_hosts_are_set() ->
    [{middleware_test_utils:title("IPs of the hosts set", IpsPath), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        middleware_test_executor:returns(middleware_test_executor:step_done(
            MainService, set_cluster_ips, [{"host1", ok}]
        )),
        ?assertEqual(
            ok,
            middleware_test_utils:patch(IpsPath, ?ADMIN, #{<<"hosts">> => #{
                <<"host1">> => <<"10.0.0.1">>, <<"host2">> => <<"10.0.0.2">>
            }})
        ),
        ?assertEqual(
            [MainService, set_cluster_ips, #{cluster_ips => #{
                "host1" => <<"10.0.0.1">>, "host2" => <<"10.0.0.2">>
            }}],
            middleware_test_executor:executed_action()
        )
    end} || {ClusterType, MainService, IpsPath} <- ?CLUSTERS].


%% @private
setting_the_ips_needs_the_services_healthy() ->
    middleware_test_utils:every_endpoint_needs_healthy(all_healthy_ignoring_ones3, [
        {ClusterType, 'PATCH', IpsPath} || {ClusterType, _MainService, IpsPath} <- ?CLUSTERS
    ], #{}).


%% @private
every_other_endpoint_is_served_while_the_services_are_down() ->
    [{title("services down", Method, Path), fun() ->
        middleware_test_utils:in_cluster(ClusterType),
        node_is_free(),
        middleware_test_utils:services_are_down(),
        executor_answers_every_action(),
        ?assertNotMatch(
            {error, _}, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || {ClusterType, Method, Path} <- endpoints(), not is_setting_of_the_ips(Method, Path)].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new([service_onepanel, invite_tokens, hosts], [passthrough, no_link]).


%% @private
%% Before each test the node is "host1" of a cluster of two hosts with no
%% services on them, a token invites to the cluster of "host5", and an action
%% that the test doesn't announce fails.
reset() ->
    middleware_test_utils:reset(handlers()),
    meck:expect(hosts, self, fun() -> "host1" end),
    meck:expect(service_onepanel, get_hosts, fun() -> ?HOSTS end),
    meck:expect(service_onepanel, is_host_used, fun(_Host) -> false end),
    meck:expect(service_onepanel, available_for_clustering, fun() -> false end),
    meck:expect(invite_tokens, get_cluster_host, fun(_Token) -> "host5" end).


%% @private
node_is_free() ->
    meck:expect(service_onepanel, available_for_clustering, fun() -> true end).


%% @private
executor_answers_every_action() ->
    meck:expect(service, apply_sync, fun
        (Service, extend_cluster, _Ctx) ->
            middleware_test_executor:step_done(
                Service, extend_cluster, [{"host1", #{hostname => <<"host3">>}}]
            );
        (Service, format_cluster_ips, _Ctx) ->
            middleware_test_executor:step_done(
                Service, format_cluster_ips, [{"host1", ?CLUSTER_IPS}]
            );
        (Service, Action, _Ctx) ->
            middleware_test_executor:step_done(Service, Action, [{"host1", ok}])
    end).


%% @private
add_host(Address) ->
    middleware_test_utils:post(<<"/hosts">>, ?ADMIN, #{<<"address">> => Address}).


%% @private
join_cluster(Client) ->
    middleware_test_utils:post(
        <<"/join_cluster">>, Client, #{<<"inviteToken">> => ?JOIN_TOKEN}
    ).


%% @private
handlers() ->
    middleware_test_utils:handlers_of(routes()).


%% @private
%% Every endpoint of the hosts, with a host of the cluster in place of the
%% binding of its path.
endpoints() ->
    middleware_test_utils:endpoints_of(routes(), #{<<"host">> => <<"host2">>}).


%% @private
routes() ->
    middleware_test_utils:routes_of({gri_type, onp_host}).


%% @private
is_setting_of_the_ips(Method, Path) ->
    Method == 'PATCH' andalso lists:keymember(Path, 3, ?CLUSTERS).


%% @private
title(What, Method, Path) ->
    middleware_test_utils:title(What, {Method, Path}).
