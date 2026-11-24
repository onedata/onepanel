%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2023 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This file provides tests concerning db_disk_usage_monitor.
%%% @end
%%%-------------------------------------------------------------------
-module(db_disk_usage_monitor_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include("names.hrl").
-include_lib("ctool/include/http/codes.hrl").
-include_lib("ctool/include/test/test_utils.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% API
-export([all/0]).
-export([init_per_suite/1, init_per_testcase/2, end_per_testcase/2, end_per_suite/1]).

-export([
    db_disk_usage_periodic_check_test/1,
    panel_rest_block_test/1,
    worker_rest_block_test/1,
    reliability_of_service_circuit_breaker_state_variable_setting_test/1
]).

all() -> [
    db_disk_usage_periodic_check_test,
    panel_rest_block_test,
    worker_rest_block_test,
    reliability_of_service_circuit_breaker_state_variable_setting_test
].

-define(rpc(__PANEL_SELECTOR, __EXPRESSION), panel_test_rpc:call(__PANEL_SELECTOR, fun() ->
    __EXPRESSION
end)).

-define(ATTEMPTS, 10).


%%%===================================================================
%%% API
%%%===================================================================


db_disk_usage_periodic_check_test(_Config) ->
    db_disk_usage_periodic_check_test_base(?SERVICE_OZW),
    db_disk_usage_periodic_check_test_base(?SERVICE_OPW).


panel_rest_block_test(_Config) ->
    panel_rest_block_test_base(?SERVICE_OZW),
    panel_rest_block_test_base(?SERVICE_OPW).


worker_rest_block_test(_Config) ->
    worker_rest_block_test_base(?SERVICE_OZW),
    worker_rest_block_test_base(?SERVICE_OPW).


reliability_of_service_circuit_breaker_state_variable_setting_test(_Config) ->
    reliability_of_service_circuit_breaker_state_variable_setting_test_base(?SERVICE_OZW),
    reliability_of_service_circuit_breaker_state_variable_setting_test_base(?SERVICE_OPW).


%% @private
-spec db_disk_usage_periodic_check_test_base(oct_background:node()) -> ok.
db_disk_usage_periodic_check_test_base(Service) ->
    ct:pal("Starting test for service ~tp", [Service]),
    TargetPanelNodes = get_panel_nodes(Service),
    TargetPanelNode = ?RAND_ELEMENT(TargetPanelNodes),

    set_panel_env(TargetPanelNodes, db_disk_usage_check_interval_seconds, 1),
    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 1.0),

    ?rpc(TargetPanelNode, db_disk_usage_monitor:restart_periodic_check()),
    assert_cluster_wide_circuit_breaker_state(closed, Service),

    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 0.00001),
    assert_cluster_wide_circuit_breaker_state(open, Service),

    % set low warning threshold to trigger WARNING logs
    set_panel_env(TargetPanelNodes, db_disk_usage_warning_threshold, 0.00001),
    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 1.0),
    assert_cluster_wide_circuit_breaker_state(closed, Service).


%% @private
-spec panel_rest_block_test_base(oct_background:node()) -> ok.
panel_rest_block_test_base(Service) ->
    ct:pal("Starting test for service ~tp", [Service]),
    TargetPanelNodes = get_panel_nodes(Service),
    TargetPanelNode = ?RAND_ELEMENT(TargetPanelNodes),

    set_panel_env(TargetPanelNodes, db_disk_usage_check_interval_seconds, 1),
    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 0.00001),

    ?rpc(TargetPanelNode, db_disk_usage_monitor:restart_periodic_check()),
    assert_cluster_wide_circuit_breaker_state(open, Service),

    lists:foreach(fun({Way, Response}) ->
        panel_test_rest:assert_refused(Way, ?ERR_SERVICE_UNAVAILABLE, Response)
    end, get_test_image_in_every_way(TargetPanelNodes)),

    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 1.0),
    assert_cluster_wide_circuit_breaker_state(closed, Service),

    lists:foreach(fun({Way, Response}) ->
        ?assertMatch({Way, {ok, ?HTTP_200_OK, _, _}}, {Way, Response})
    end, get_test_image_in_every_way(TargetPanelNodes)).


%% @private
-spec worker_rest_block_test_base(oct_background:node()) -> ok.
worker_rest_block_test_base(Service) ->
    ct:pal("Starting test for service ~tp", [Service]),
    TargetPanelNodes = get_panel_nodes(Service),
    TargetPanelNode = ?RAND_ELEMENT(TargetPanelNodes),

    Url = str_utils:format_bin(
        "https://~ts/api/v3/~ts/configuration",
        [get_worker_domain(Service), get_worker_name(Service)]
    ),
    CaCerts = panel_test_rpc:get_cert_chain_ders(TargetPanelNode),
    Opts = [{ssl_options, [{cacerts, CaCerts}]}, {recv_timeout, 60000}],

    set_panel_env(TargetPanelNodes, db_disk_usage_check_interval_seconds, 1),
    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 0.00001),

    ?rpc(TargetPanelNode, db_disk_usage_monitor:restart_periodic_check()),
    assert_cluster_wide_circuit_breaker_state(open, Service),

    ?assertMatch({ok, ?HTTP_503_SERVICE_UNAVAILABLE, _, _},  http_client:get(Url, #{}, <<>>, Opts)),

    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 1.0),
    assert_cluster_wide_circuit_breaker_state(closed, Service),

    ?assertMatch({ok, ?HTTP_200_OK, _, _}, http_client:get(Url, #{}, <<>>, Opts)).


%% @private
-spec reliability_of_service_circuit_breaker_state_variable_setting_test_base(oct_background:node()) -> ok.
reliability_of_service_circuit_breaker_state_variable_setting_test_base(Service) ->
    ct:pal("Starting test for service ~tp", [Service]),
    TargetPanelNodes = get_panel_nodes(Service),
    TargetPanelNode = ?RAND_ELEMENT(TargetPanelNodes),

    set_panel_env(TargetPanelNodes, db_disk_usage_check_interval_seconds, 1),
    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 1.0),

    ?rpc(TargetPanelNode, db_disk_usage_monitor:restart_periodic_check()),
    assert_cluster_wide_circuit_breaker_state(closed, Service),

    mock_expect_circuit_breaker_toggle_simulate_error(Service, TargetPanelNodes),
    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 0.00001),

    assert_panel_service_circuit_breaker_state(open, Service),
    assert_worker_service_circuit_breaker_state(closed, Service),
    timer:sleep(2000),
    assert_panel_service_circuit_breaker_state(open, Service),
    assert_worker_service_circuit_breaker_state(closed, Service),
    unmock_circuit_breaker_toggle(TargetPanelNodes),

    assert_cluster_wide_circuit_breaker_state(open, Service),

    %% Simulate that Onepanel was unable to set the circuit breaker state as open at worker nodes
    %%(e.g. temporary connectivity problems) so it's still closed. The next healthcheck should fix that.
    set_worker_env(TargetPanelNodes, service_circuit_breaker_state, closed, Service),
    assert_cluster_wide_circuit_breaker_state(open, Service),

    mock_expect_circuit_breaker_toggle_simulate_error(Service, TargetPanelNodes),
    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 1.0),

    assert_panel_service_circuit_breaker_state(closed, Service),
    assert_worker_service_circuit_breaker_state(open, Service),
    timer:sleep(2000),
    assert_panel_service_circuit_breaker_state(closed, Service),
    assert_worker_service_circuit_breaker_state(open, Service),
    unmock_circuit_breaker_toggle(TargetPanelNodes),

    set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 1.0),
    assert_cluster_wide_circuit_breaker_state(closed, Service),

    %% Simulate that Onepanel was unable to set the circuit breaker state as closed at worker nodes
    %%(e.g. temporary connectivity problems) so it's still open. The next healthcheck should fix that.
    set_worker_env(TargetPanelNodes, service_circuit_breaker_state, open, Service),
    assert_cluster_wide_circuit_breaker_state(closed, Service).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{
        onenv_scenario = "1oz_2nodes_1op_2nodes",
        envs = [
            {oz_panel, onepanel, [
                {db_disk_monitor_verbose_logs, true}
            ]},
            {op_panel, onepanel, [
                {db_disk_monitor_verbose_logs, true}
            ]}
        ]
    }).


init_per_testcase(_Case, Config) ->
    Config.


end_per_testcase(reliability_of_service_circuit_breaker_state_variable_setting_test, Config) ->
    Nodes = get_panel_nodes(?SERVICE_OZW) ++ get_panel_nodes(?SERVICE_OPW),
    unmock_circuit_breaker_toggle(Nodes),
    Config;

end_per_testcase(_Case, Config) ->
    lists:foreach(fun(Service) ->
        TargetPanelNodes = get_panel_nodes(Service),
        set_panel_env(TargetPanelNodes, db_disk_usage_check_interval_seconds, 300),
        set_panel_env(TargetPanelNodes, db_disk_usage_circuit_breaker_activation_threshold, 0.9),
        set_panel_env(TargetPanelNodes, db_disk_usage_warning_threshold, 0.45)
    end, [?SERVICE_OPW, ?SERVICE_OZW]),

    Config.


end_per_suite(_Config) ->
    oct_background:end_per_suite().


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
get_panel_nodes(?SERVICE_OZW) -> oct_background:get_zone_panels();
get_panel_nodes(?SERVICE_OPW) -> oct_background:get_provider_panels(krakow).


%% @private
get_worker_nodes(?SERVICE_OZW) -> oct_background:get_zone_nodes();
get_worker_nodes(?SERVICE_OPW) -> oct_background:get_provider_nodes(krakow).


%% @private
get_worker_domain(?SERVICE_OZW) -> oct_background:get_zone_domain();
get_worker_domain(?SERVICE_OPW) -> oct_background:get_provider_domain(krakow).


%% @private
get_worker_name(?SERVICE_OZW) -> ?SERVICE_OZ;
get_worker_name(?SERVICE_OPW) -> ?SERVICE_OP.


%%--------------------------------------------------------------------
%% @private
%% @doc
%% Asks each panel node for the test image, an endpoint open to anyone:
%% without credentials and as root, straight and through the worker's proxy.
%% The circuit breaker refuses a request before it is authenticated, so the
%% client makes no difference to it. Each answer comes with the way it was
%% asked for.
%% @end
%%--------------------------------------------------------------------
-spec get_test_image_in_every_way([node()]) ->
    [{{node(), none | root, Proxy :: boolean()}, panel_test_rest:response()}].
get_test_image_in_every_way(PanelNodes) ->
    [
        {
            {PanelNode, Auth, Proxy},
            panel_test_rest:get(PanelNode, <<"/test_image">>, #{auth => Auth, proxy => Proxy})
        }
        || PanelNode <- PanelNodes, Auth <- [none, root], Proxy <- [false, true]
    ].


%% @private
assert_cluster_wide_circuit_breaker_state(ExpState, Service) ->
    assert_panel_service_circuit_breaker_state(ExpState, Service),
    assert_worker_service_circuit_breaker_state(ExpState, Service).


%% @private
assert_panel_service_circuit_breaker_state(ExpState, Service) ->
    lists:foreach(fun(Node) ->
        ?assertEqual(ExpState, get_panel_env(Node, service_circuit_breaker_state, unknown), ?ATTEMPTS)
    end, get_panel_nodes(Service)).


%% @private
assert_worker_service_circuit_breaker_state(ExpState, Service) ->
    lists:foreach(fun(Worker) ->
        ?assertEqual(ExpState, get_worker_env(Worker, service_circuit_breaker_state, Service, unknown), ?ATTEMPTS)
    end, get_worker_nodes(Service)).


%% @private
get_panel_env(Node, Env, Default) ->
    ?rpc(Node, onepanel_env:get(Env, ?APP_NAME, Default)).


%% @private
set_panel_env(Nodes, Env, Value) ->
    ?rpc(?RAND_ELEMENT(Nodes), onepanel_env:set(Nodes, Env, Value, ?APP_NAME)).


%% @private
get_worker_env(Nodes, Env, Service, Default) ->
    ?rpc(?RAND_ELEMENT(get_panel_nodes(Service)), onepanel_env:get_remote(Nodes, [Env], Service, Default)).


%% @private
set_worker_env(Nodes, Env, Value, Service) ->
    lists:foreach(fun(Worker) ->
        ?assertEqual(ok, ?rpc(Worker, onepanel_env:set_remote(Nodes, [Env], Value, Service)))
    end, get_panel_nodes(Service)).


%% @private
mock_expect_circuit_breaker_toggle_simulate_error(Service, TargetPanelNodes) ->
    Module = case Service of
        op_worker -> op_worker_rpc;
        oz_worker -> oz_worker_rpc
    end,
    ok = test_utils:mock_expect(
        TargetPanelNodes, Module, circuit_breaker_toggle,
        fun(_, _) -> throw(error({badrpc, nodedown})) end
    ).


%% @private
unmock_circuit_breaker_toggle(TargetPanelNodes) ->
    ok = test_utils:mock_unload(TargetPanelNodes).

