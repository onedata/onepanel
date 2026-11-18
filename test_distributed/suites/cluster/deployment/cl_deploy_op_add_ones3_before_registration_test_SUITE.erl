%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Integration tests of Oneprovider deployment with adding ones3 before
%%% registration in oz.
%%% @end
%%%-------------------------------------------------------------------
-module(cl_deploy_op_add_ones3_before_registration_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include("cert_test_utils.hrl").
-include("cluster_deployment_test_utils.hrl").
-include("onepanel_test_utils.hrl").
-include_lib("ctool/include/test/assertions.hrl").
-include_lib("ctool/include/test/test_utils.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% API
-export([all/0]).

-export([
    init_per_suite/1,
    end_per_suite/1
]).

-export([
    deploy_test/1
]).

all() -> [
    deploy_test
].

-define(ATTEMPTS, 60).


%%%===================================================================
%%% Tests
%%%===================================================================


deploy_test(Config) ->
    [Node1, Node2] = ?config(op_panel_nodes, Config),
    Node1Ip = ip_test_utils:get_node_ip(Node1),
    Node2Details = cluster_management_test_utils:infer_node_details(Node2),
    Node2Host = Node2Details#node_details.hostname,
    Node2Ip = Node2Details#node_details.ip,

    panel_test_rpc:set_emergency_passphrase(Node1, ?ONENV_EMERGENCY_PASSPHRASE),

    DefaultOneS3Port = ?rpc(Node1, onepanel_env:get(ones3_http_port, ?APP_NAME)),
    OneS3PortToSet = ?RAND_ELEMENT([undefined, 16666, 17777, 18888, 19999]),
    ExpOneS3Port = utils:ensure_defined(OneS3PortToSet, DefaultOneS3Port),

    ProviderName = <<"krakow">>,
    OpClusterConfig = #op_cluster_config{
        nodes = #{
            1 => cluster_management_test_utils:infer_node_details(Node1),
            2 => Node2Details
        },
        managers = [1, 2],
        main_manager = 1,
        workers = [1],
        databases = [1],
        name = ProviderName,
        register = true,
        registration_token = op_cluster_deployment_test_utils:get_registration_token(),
        subdomain_delegation = true,
        subdomain = ProviderName,
        lets_encrypt = true
    },

    % Cluster deployed without OneS3 should have no host with OneS3
    op_cluster_deployment_test_utils:deploy_all_services(OpClusterConfig),
    ?assertEqual(#{}, cluster_management_test_utils:get_ones3_status_cluster_wide(Node1)),
    ExpOnedataTestCertDetails = #{
        <<"issuer">> => ?ONEDATA_TEST_CERT_ISSUER,
        % Domain status cannot be validated for not registered providers
        % resulting in status unknown
        <<"status">> => <<"unknown">>
    },
    cert_test_utils:assert_cert_details(Node1, ExpOnedataTestCertDetails),

    % Deploying OneS3 on proper host before provider registration enables the
    % service on selected host but DOES NOT start it!
    % Also, no changes to certificates are made
    op_cluster_deployment_test_utils:deploy_ones3_service(OpClusterConfig#op_cluster_config{
        ones3_nodes = [2],
        ones3_port = OneS3PortToSet
    }),
    ?assertEqual(
        #{Node2Host => <<"stopped">>},
        cluster_management_test_utils:get_ones3_status_cluster_wide(Node1)
    ),
    ?assertMatch({error, econnrefused}, gen_tcp:connect(Node1Ip, ExpOneS3Port, [], 10), ?ATTEMPTS),
    ?assertMatch({error, econnrefused}, gen_tcp:connect(Node2Ip, ExpOneS3Port, [], 10), ?ATTEMPTS),

    cert_test_utils:assert_cert_details(Node1, ExpOnedataTestCertDetails),

    % Assert it is not possible to start ones3 when oneprovider is still not registered
    ExpError = #{<<"error">> => errors:to_json(?ERR_UNREGISTERED_ONEPROVIDER)},
    ?assertMatch(
        {ok, ?HTTP_503_SERVICE_UNAVAILABLE, _, ExpError},
        cluster_management_test_utils:try_toggle_ones3_cluster_wide(Node1, start)
    ),

    % Enabled OneS3 are started right after provider is registered in oz.
    % But still, no changes to certificates are made.
    op_cluster_deployment_test_utils:register_provider(OpClusterConfig),
    ?assertEqual(
        #{Node2Host => <<"healthy">>},
        cluster_management_test_utils:get_ones3_status_cluster_wide(Node1),
        ?ATTEMPTS
    ),
    ?assertMatch({error, econnrefused}, gen_tcp:connect(Node1Ip, ExpOneS3Port, [], 10), ?ATTEMPTS),
    ?assertMatch({ok, _}, gen_tcp:connect(Node2Ip, ExpOneS3Port, [], 10), ?ATTEMPTS),

    cert_test_utils:assert_cert_details(Node1, ExpOnedataTestCertDetails#{
        <<"status">> => <<"domain_mismatch">>
    }),

    op_cluster_deployment_test_utils:configure_dns(OpClusterConfig),

    % Enabling Lets Encrypt should result in new certificates for op domain and s3 subdomain
    op_cluster_deployment_test_utils:configure_web_cert(OpClusterConfig),
    OzDomain = oct_background:get_zone_domain(),
    ProviderDomain = <<ProviderName/binary, ".", OzDomain/binary>>,
    OneS3Domain = <<"s3.", ProviderDomain/binary>>,
    ExpPebbleCertDetails = #{
        <<"status">> => <<"valid">>,
        <<"letsEncrypt">> => true,
        <<"domain">> => ProviderDomain,
        <<"dnsNames">> => lists:sort([ProviderDomain, OneS3Domain])
    },
    AllPebbleCertDetails = cert_test_utils:assert_cert_details(Node1, ExpPebbleCertDetails),
    cert_test_utils:assert_newly_issued_pebble_cert(AllPebbleCertDetails),

    ?assertMatch({error, econnrefused}, gen_tcp:connect(Node1Ip, ExpOneS3Port, [], 10), ?ATTEMPTS),
    ?assertMatch({ok, _}, gen_tcp:connect(Node2Ip, ExpOneS3Port, [], 10), ?ATTEMPTS),
    ok.


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    ModulesToLoad = [?MODULE, ip_test_utils],
    oct_background:init_per_suite([{?LOAD_MODULES, ModulesToLoad} | Config], #onenv_test_config{
        onenv_scenario = "1op_2nodes_not_deployed_pebble",
        envs = [
            {op_panel, ctool, [
                % Allow Oneprovider panel to connect with Pebble server
                {force_insecure_connections, true}
            ]},
            {op_panel, onepanel, [
                {ones3_log_level, 3}
            ]}
        ],
        posthook = fun(NewConfig) ->
            % Requests should be made without cert verification as provider
            % domain is set/changed during deployment
            panel_test_rest:set_insecure_flag(),

            dns_test_utils:update_zone_subdomain_delegation(true),
            NewConfig
        end
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().
