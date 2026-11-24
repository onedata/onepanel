%%%--------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc
%%% This module contains cluster management utility functions for use in tests.
%%% @end
%%%--------------------------------------------------------------------
-module(cluster_management_test_utils).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include("names.hrl").
-include("cluster_deployment_test_utils.hrl").
-include_lib("ctool/include/http/codes.hrl").
-include_lib("ctool/include/test/assertions.hrl").

%% API
-export([
    refresh_oct/1,

    assert_onedata_service_id/2,
    assert_onedata_service_domain/2,

    infer_node_details/1,

    get_all_hosts/1,
    get_service_hosts/3,

    get_ones3_port/1,
    get_ones3_config/1,

    get_ones3_status_cluster_wide/1,

    get_service_status_cluster_wide/3,
    get_service_status_on_host/4,

    toggle_ones3_cluster_wide/2,
    try_toggle_ones3_cluster_wide/2,
    toggle_ones3_on_host/3,

    toggle_service_cluster_wide/4,
    try_toggle_service_cluster_wide/4,
    toggle_service_on_host/5,

    await_task_status/3,
    await_task_status/4
]).

-type service() :: worker | manager | database | ones3.
-type node_details() :: #node_details{}.

-export_type([service/0, node_details/0]).

-define(ATTEMPTS, 60).


%%%===================================================================
%%% API
%%%===================================================================


-spec refresh_oct(test_utils:config()) -> test_utils:config().
refresh_oct(Config) ->
    NewConfig1 = oct_nodes:refresh_config(Config),
    NewConfig2 = oct_nodes:connect_with_nodes(NewConfig1),
    oct_background:update_environment(NewConfig2).


-spec assert_onedata_service_id([node()] | oct_background:entity_selector(), binary()) ->
    ok | no_return().
assert_onedata_service_id(NodesOrEntitySelector, ExpDomain) ->
    assert_onedata_service_env(NodesOrEntitySelector, onedata_service_id, ExpDomain).


-spec assert_onedata_service_domain([node()] | oct_background:entity_selector(), binary()) ->
    ok | no_return().
assert_onedata_service_domain(NodesOrEntitySelector, ExpDomain) ->
    assert_onedata_service_env(NodesOrEntitySelector, onedata_service_domain, ExpDomain).


-spec infer_node_details(node()) -> node_details().
infer_node_details(Node) ->
    #node_details{
        node = Node,
        hostname = dns_test_utils:get_hostname(Node),
        ip = ip_test_utils:get_node_ip(Node)
    }.


-spec get_all_hosts(oct_background:node_selector()) -> [binary()].
get_all_hosts(PanelNode) ->
    {ok, _, _, Resp} = ?assertMatch(
        {ok, ?HTTP_200_OK, _, _},
        panel_test_rest:get(PanelNode, <<"/hosts">>, #{auth => root})
    ),
    Resp.


-spec get_service_hosts(node(), onedata:product(), service()) -> [binary()].
get_service_hosts(PanelNode, Product, Service) ->
    maps:keys(get_service_status_cluster_wide(PanelNode, Product, Service)).


-spec get_ones3_port(node()) -> non_neg_integer().
get_ones3_port(PanelNode) ->
    panel_test_rpc:call(PanelNode, onepanel_env, get, [ones3_http_port, ?APP_NAME]).


%% Returns options written by Onepanel to the OneS3 config file on the given (OneS3) node.
-spec get_ones3_config(node()) -> #{binary() => binary()}.
get_ones3_config(PanelNode) ->
    ConfigPath = panel_test_rpc:call(PanelNode, onepanel_env, get, [ones3_config_path, ?APP_NAME]),
    {ok, Content} = panel_test_rpc:call(PanelNode, file, read_file, [ConfigPath]),

    maps:from_list(lists:map(fun(Line) ->
        [Option, Value] = binary:split(Line, <<"=">>),
        {Option, Value}
    end, binary:split(Content, <<"\n">>, [global, trim_all]))).


-spec get_ones3_status_cluster_wide(node()) -> map().
get_ones3_status_cluster_wide(PanelNode) ->
    get_service_status_cluster_wide(PanelNode, ?ONEPROVIDER, ones3).


-spec get_service_status_cluster_wide(node(), onedata:product(), service()) -> map().
get_service_status_cluster_wide(PanelNode, Product, Service) ->
    {ok, _, _, Resp} = ?assertMatch(
        {ok, ?HTTP_200_OK, _, _},
        panel_test_rest:get(PanelNode, service_rest_path(Product, Service), #{auth => root})
    ),
    Resp.


-spec get_service_status_on_host(node(), onedata:product(), service(), binary()) -> binary().
get_service_status_on_host(PanelNode, Product, Service, Hostname) ->
    Path = str_utils:format_bin("~ts/~ts", [service_rest_path(Product, Service), Hostname]),

    {ok, _, _, Resp} = ?assertMatch(
        {ok, ?HTTP_200_OK, _, _}, panel_test_rest:get(PanelNode, Path, #{auth => root})
    ),
    Resp.


-spec toggle_ones3_cluster_wide(node(), stop | start) -> ok.
toggle_ones3_cluster_wide(PanelNode, Action) ->
    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        try_toggle_ones3_cluster_wide(PanelNode, Action)
    ),
    ok.


-spec try_toggle_ones3_cluster_wide(node(), stop | start) -> panel_test_rest:response().
try_toggle_ones3_cluster_wide(PanelNode, Action) ->
    Started = case Action of
        stop -> <<"false">>;
        start -> <<"true">>
    end,

    panel_test_rest:patch(PanelNode, <<"/provider/ones3?started=", Started/binary>>, #{auth => root}).


-spec toggle_ones3_on_host(node(), binary(), stop | start) -> ok.
toggle_ones3_on_host(PanelNode, Hostname, Action) ->
    Started = case Action of
        stop -> <<"false">>;
        start -> <<"true">>
    end,
    Qs = <<"?started=", Started/binary>>,
    Url = <<"/provider/ones3/", Hostname/binary, Qs/binary>>,

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        panel_test_rest:patch(PanelNode, Url, #{auth => root})
    ),
    ok.


-spec toggle_service_cluster_wide(node(), onedata:product(), service(), stop | start) -> ok.
toggle_service_cluster_wide(PanelNode, Product, Service, Action) ->
    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        try_toggle_service_cluster_wide(PanelNode, Product, Service, Action)
    ),
    ok.


-spec try_toggle_service_cluster_wide(node(), onedata:product(), service(), stop | start) ->
    panel_test_rest:response().
try_toggle_service_cluster_wide(PanelNode, Product, Service, Action) ->
    Started = case Action of
        stop -> <<"false">>;
        start -> <<"true">>
    end,
    Url = str_utils:format_bin("~ts?started=~ts", [service_rest_path(Product, Service), Started]),

    panel_test_rest:patch(PanelNode, Url, #{auth => root}).


-spec toggle_service_on_host(node(), onedata:product(), service(), binary(), stop | start) ->
    ok.
toggle_service_on_host(PanelNode, Product, Service, Hostname, Action) ->
    Started = case Action of
        stop -> <<"false">>;
        start -> <<"true">>
    end,
    Url = str_utils:format_bin("~ts/~ts?started=~ts", [
        service_rest_path(Product, Service),
        Hostname,
        Started
    ]),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        panel_test_rest:patch(PanelNode, Url, #{auth => root})
    ),
    ok.


-spec await_task_status(node(), binary(), binary()) -> ok.
await_task_status(Node, TaskId, ExpStatus) ->
    await_task_status(Node, TaskId, ExpStatus, ?ATTEMPTS).


-spec await_task_status(node(), binary(), binary(), non_neg_integer()) -> ok.
await_task_status(Node, TaskId, ExpStatus, Attempts) ->
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{<<"status">> := ExpStatus}},
        panel_test_rest:get(Node, <<"/tasks/", TaskId/binary>>, #{auth => root}),
        Attempts
    ),
    ok.


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
-spec service_rest_path(onedata:product(), service()) -> binary().
service_rest_path(?ONEZONE, worker) -> <<"/zone/workers">>;
service_rest_path(?ONEPROVIDER, worker) -> <<"/provider/workers">>;
service_rest_path(?ONEZONE, manager) -> <<"/zone/managers">>;
service_rest_path(?ONEPROVIDER, manager) -> <<"/provider/managers">>;
service_rest_path(?ONEZONE, database) -> <<"/zone/databases">>;
service_rest_path(?ONEPROVIDER, database) -> <<"/provider/databases">>;
service_rest_path(?ONEPROVIDER, ones3) -> <<"/provider/ones3">>.


%% @private
assert_onedata_service_env(Nodes, Key, ExpValue) when is_list(Nodes) ->
    lists:foreach(fun(Node) ->
        ?assertEqual(
            {Node, ExpValue},
            {Node, catch erpc:call(Node, ctool, get_env, [Key])}
        )
    end, lists:flatten(Nodes));

assert_onedata_service_env(EntitySelector, Key, ExpValue) ->
    Nodes = lists:flatten([
        panel_test_utils:get_panel_nodes(EntitySelector),
        panel_test_utils:get_worker_nodes(EntitySelector)
    ]),
    assert_onedata_service_env(Nodes, Key, ExpValue).
