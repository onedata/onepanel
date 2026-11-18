%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a Oneprovider (its deployment,
%%% cluster configuration, registration, details, transfers mock and the
%%% details of another provider), down to the mocked calls of the workers
%%% and of Onezone: the handlers' process/1 and the panel's code under it
%%% run. A deployment and a registration stop at the mocked service executor.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_provider_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include("deployment_progress.hrl").
-include("modules/errors.hrl").
-include("modules/models.hrl").
-include("names.hrl").
-include("service.hrl").

-define(CLUSTER_TYPES, [oneprovider, onezone]).

%% A test that in_each_cluster/1 runs, with its name for the title.
-define(TEST(Name), {??Name, fun Name/0}).

-define(MEMBER, ?MEMBER_CLIENT([])).
-define(ADMIN, ?MEMBER_CLIENT([?CLUSTER_UPDATE])).
-define(REST_AUTH, {token, <<"access token of the member">>}).
-define(RPC_AUTH, {user, <<"member1">>}).

-define(MOCKED_WITH_PASSTHROUGH, [
    dns_check, hosts, middleware_handler_utils, onepanel_db, onepanel_deployment, onepanel_env,
    service_cluster_worker, service_ones3, utils
]).
-define(MOCKED_WHOLE, [op_worker_rpc, oz_endpoint, oz_worker_rpc]).
%% The calls of the workers that fail unless a test announces them.
-define(CALLS_TO_ANNOUNCE, [
    {op_worker_rpc, is_subdomain_delegated, 1},
    {op_worker_rpc, update_domain_config, 2},
    {op_worker_rpc, provider_logic_update, 1},
    {op_worker_rpc, on_deregister, 0},
    {oz_worker_rpc, get_protected_provider_data, 2}
]).

-define(PANEL_NODES, ['onepanel@host1', 'onepanel@host2', 'onepanel@host3']).
-define(PANEL_NODES_OF_THE_WORKERS, ['onepanel@host1', 'onepanel@host2']).
-define(WORKER_NODE, 'op_worker@host1').
-define(WORKER_NODES, ['op_worker@host1', 'op_worker@host2']).

-define(ZONE_DOMAIN, <<"zone.example.com">>).
-define(PROVIDER_ID, <<"provider1">>).
-define(PROVIDER_NAME, <<"Provider">>).
-define(PROVIDER_DOMAIN, <<"provider.example.com">>).
-define(ADMIN_EMAIL, <<"admin@example.com">>).
-define(SUBDOMAIN, <<"provider">>).
-define(ONES3_PORT, 8443).

%% What the store of services holds before each test: the hosts and the
%% context of each service of a deployed Oneprovider without OneS3.
-define(PROVIDER_CTX, #{
    master_host => "host1", onezone_domain => ?ZONE_DOMAIN, registered => true
}).
-define(SERVICES, #{
    ?SERVICE_CB => {["host3"], #{}},
    ?SERVICE_CM => {["host2", "host3"], #{main_host => "host3"}},
    ?SERVICE_OPW => {["host1", "host2"], #{}},
    ?SERVICE_OP => {[], ?PROVIDER_CTX}
}).
-define(SERVICES_WITH_ONES3, (?SERVICES)#{?SERVICE_ONES3 => {["host3"], #{}}}).
-define(WORKER_IPS, [{"host1", {10, 0, 0, 1}}, {"host2", {10, 0, 0, 2}}]).
-define(ONES3_IPS, [{"host3", {10, 0, 0, 3}}]).

%% The details of the provider as op-worker gives them.
-define(DETAILS_OF_THE_WORKER, #{
    id => ?PROVIDER_ID, name => ?PROVIDER_NAME, admin_email => ?ADMIN_EMAIL,
    subdomain_delegation => false, domain => ?PROVIDER_DOMAIN, subdomain => undefined,
    latitude => 50, longitude => 19.5
}).
-define(DETAILS, #{
    <<"id">> => ?PROVIDER_ID,
    <<"name">> => ?PROVIDER_NAME,
    <<"adminEmail">> => ?ADMIN_EMAIL,
    <<"subdomainDelegation">> => false,
    <<"domain">> => ?PROVIDER_DOMAIN,
    <<"geoLatitude">> => 50.0,
    <<"geoLongitude">> => 19.5,
    <<"onezoneDomainName">> => ?ZONE_DOMAIN
}).
%% What Onezone's REST API tells a provider about itself: no e-mail there.
-define(DETAILS_OF_ONEZONE, #{
    <<"providerId">> => ?PROVIDER_ID, <<"name">> => ?PROVIDER_NAME,
    <<"domain">> => ?PROVIDER_DOMAIN, <<"latitude">> => 50.0, <<"longitude">> => 19.5
}).
-define(DETAILS_WITHOUT_EMAIL, maps:remove(<<"adminEmail">>, ?DETAILS)).

-define(DETAILS_PATH, <<"/provider">>).
-define(CONFIGURATION_PATH, <<"/provider/configuration">>).
-define(MOCK_PATH, <<"/provider/debug/transfers_mock">>).
-define(REMOTE_PROVIDER_PATH, <<"/providers/provider2">>).
-define(REMOTE_PROVIDER_ID, <<"provider2">>).

%% Another provider as Onezone's REST API describes it, and as the panel
%% does.
-define(REMOTE_PROVIDER_OF_ONEZONE, #{
    <<"providerId">> => ?REMOTE_PROVIDER_ID, <<"clusterId">> => ?REMOTE_PROVIDER_ID,
    <<"name">> => <<"Other">>, <<"domain">> => <<"other.example.com">>,
    <<"latitude">> => 48.5, <<"longitude">> => 2.25, <<"online">> => true,
    <<"creationTime">> => 1700000000
}).
-define(REMOTE_PROVIDER, #{
    <<"id">> => ?REMOTE_PROVIDER_ID, <<"cluster">> => ?REMOTE_PROVIDER_ID,
    <<"name">> => <<"Other">>, <<"domain">> => <<"other.example.com">>,
    <<"geoLatitude">> => 48.5, <<"geoLongitude">> => 2.25, <<"online">> => true
}).

-define(TASK_ID, <<"task1">>).
-define(TASK_STARTED, {ok, #rest_resp{
    code = ?HTTP_202_ACCEPTED,
    headers = #{<<"location">> => <<?REST_API_PREFIX, "/tasks/task1">>},
    body = #{<<"taskId">> => ?TASK_ID}
}}).

%% The nodes of a deployment's request: some have an external IP.
-define(NODES, #{
    <<"n1">> => #{<<"hostname">> => <<"node1">>, <<"externalIp">> => <<"10.0.0.1">>},
    <<"n2">> => #{<<"hostname">> => <<"node2">>}
}).
-define(SEVEN_NODES, (?NODES)#{
    <<"n3">> => #{<<"hostname">> => <<"node3">>},
    <<"n4">> => #{<<"hostname">> => <<"node4">>, <<"externalIp">> => <<"10.0.0.4">>},
    <<"n5">> => #{<<"hostname">> => <<"node5">>},
    <<"n6">> => #{<<"hostname">> => <<"node6">>},
    <<"n7">> => #{<<"hostname">> => <<"node7">>}
}).
-define(MINIMAL_DEPLOYMENT, #{<<"cluster">> => #{
    <<"nodes">> => ?NODES,
    <<"databases">> => #{<<"nodes">> => [<<"n1">>]},
    <<"managers">> => #{<<"mainNode">> => <<"n1">>, <<"nodes">> => [<<"n1">>]},
    <<"workers">> => #{<<"nodes">> => [<<"n1">>]}
}}).

-define(REGISTRATION, #{
    <<"name">> => ?PROVIDER_NAME,
    <<"subdomainDelegation">> => false,
    <<"adminEmail">> => ?ADMIN_EMAIL
}).

%% The endpoints that change the provider through its worker.
-define(CHANGES, [
    {'POST', ?DETAILS_PATH}, {'PATCH', ?DETAILS_PATH}, {'DELETE', ?DETAILS_PATH},
    {'PATCH', ?MOCK_PATH}
]).
-define(DETAILS_ENDPOINTS, [
    {'GET', ?DETAILS_PATH}, {'PATCH', ?DETAILS_PATH}, {'DELETE', ?DETAILS_PATH}
]).


%%%===================================================================
%%% Tests
%%%===================================================================


provider_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0,
        [
            fun deployment_is_started_with_the_whole_configuration/0,
            fun deployment_of_the_least_configuration_gets_the_defaults/0,
            fun storages_of_a_deployment_go_with_the_hosts_of_the_workers/0,
            fun deployment_with_an_unknown_node_is_refused/0,
            fun deployed_cluster_is_not_deployed_again/0,

            fun cluster_configuration_is_returned/0,
            fun cluster_configuration_of_an_unregistered_provider_has_no_name/0,
            fun cluster_configuration_has_no_name_when_onezone_does_not_tell_it/0,
            fun cluster_configuration_tells_about_ones3/0,
            fun cluster_configuration_tells_that_the_deployment_is_not_finished/0,
            fun cluster_configuration_is_not_returned_before_the_cluster_is_deployed/0,

            fun registration_is_started_with_the_whole_request/0,
            fun registration_gets_only_what_the_request_has/0,
            fun registered_provider_is_not_registered_again/0,
            fun failed_registration_is_reported_with_its_host/0,
            fun provider_without_workers_is_not_registered/0,
            fun registration_is_remembered_when_the_worker_does_not_answer/0,

            fun details_are_read_through_the_worker/0,
            fun details_of_a_delegated_subdomain_include_it/0,
            fun details_read_through_the_worker_are_remembered/0,
            fun details_are_read_from_onezone_when_the_worker_is_not_connected/0,
            fun details_read_from_onezone_include_a_delegated_subdomain/0,
            fun remembered_details_are_returned_when_they_cannot_be_read/0,
            fun details_neither_read_nor_remembered_fail/0,

            fun details_are_changed_through_the_worker/0,
            fun only_the_details_given_are_changed/0,
            fun empty_change_asks_the_worker_nothing/0,
            fun subdomain_is_delegated/0,
            fun delegated_subdomain_goes_with_the_addresses_of_ones3/0,
            fun subdomain_already_delegated_is_left_alone/0,
            fun domain_is_set_when_the_delegation_is_switched_off/0,
            fun domain_goes_without_the_port_of_ones3_when_none_is_set/0,
            fun changed_domain_is_told_to_the_services_and_to_the_dns_check/0,
            fun details_refused_by_the_worker_are_not_changed/0,
            fun domain_refused_by_the_worker_stops_the_change/0,

            fun provider_is_unregistered/0,

            fun transfers_mock_is_told/0,
            fun transfers_mock_that_the_worker_does_not_tell_is_off/0,
            fun transfers_mock_is_switched/0,
            fun transfers_mock_is_stored_when_the_worker_is_down/0,

            fun remote_provider_is_described_by_onezone/0,
            fun remote_provider_is_described_by_the_worker_of_a_onezone/0,
            fun unknown_remote_provider_is_not_found/0,
            fun remote_provider_unknown_to_the_worker_of_a_onezone_is_not_found/0,
            fun remote_provider_needs_a_connection_to_onezone/0,
            fun remote_provider_needs_the_services_of_a_onezone_healthy/0
        ]
        ++ in_each_cluster([
            ?TEST(remote_provider_is_not_described_to_root)
        ])
        ++ transfers_mock_needs_a_worker()
        ++ details_need_a_registered_provider()
        ++ changes_need_op_worker_healthy()
        ++ changes_need_the_other_services_healthy()
        ++ every_other_endpoint_is_served_while_the_services_are_down()
    }}.


%% Each service gets a node that no other has, and another number of nodes,
%% so that hosts given to a wrong service show; the registration and the
%% delegation of a subdomain differ, so that one flag taken for the other shows.
deployment_is_started_with_the_whole_configuration() ->
    cluster_is_not_deployed(),
    task_is_started(),
    ?assertEqual(
        ?TASK_STARTED,
        middleware_test_utils:post(?CONFIGURATION_PATH, ?ADMIN, #{
            <<"cluster">> => #{
                <<"domainName">> => <<"example.com">>,
                <<"nodes">> => ?SEVEN_NODES,
                <<"databases">> => #{
                    <<"nodes">> => [<<"n1">>], <<"serverQuota">> => 4096, <<"bucketQuota">> => 1024
                },
                <<"managers">> => #{
                    <<"mainNode">> => <<"n3">>, <<"nodes">> => [<<"n2">>, <<"n3">>]
                },
                <<"workers">> => #{<<"nodes">> => [<<"n5">>, <<"n4">>, <<"n7">>]},
                <<"oneS3">> => #{<<"nodes">> => [<<"n6">>], <<"port">> => ?ONES3_PORT}
            },
            <<"oneprovider">> => #{
                <<"register">> => true,
                <<"tokenProvisionMethod">> => <<"fromFile">>,
                <<"token">> => <<"token1">>,
                <<"tokenFile">> => <<"/tmp/token">>,
                <<"name">> => ?PROVIDER_NAME,
                <<"subdomainDelegation">> => false,
                <<"subdomain">> => ?SUBDOMAIN,
                <<"domain">> => ?PROVIDER_DOMAIN,
                <<"letsEncryptEnabled">> => true,
                <<"adminEmail">> => ?ADMIN_EMAIL,
                <<"geoLatitude">> => 50.0,
                <<"geoLongitude">> => 19.5
            },
            <<"onepanel">> => #{<<"interactiveDeployment">> => false, <<"guiDebugMode">> => true}
        })
    ),
    Databases = ["node1.example.com"],
    Managers = ["node2.example.com", "node3.example.com"],
    Workers = ["node5.example.com", "node4.example.com", "node7.example.com"],
    Everyone = [
        "node1.example.com", "node2.example.com", "node3.example.com", "node4.example.com",
        "node5.example.com", "node6.example.com", "node7.example.com"
    ],
    ?assertEqual(
        [?SERVICE_OP, deploy, #{
            cluster => #{
                ?SERVICE_PANEL => #{
                    hosts => Everyone, interactive_deployment => false, gui_debug_mode => true,
                    % the request's own keys stay beside the ones made of them
                    interactiveDeployment => false, guiDebugMode => true
                },
                ?SERVICE_CB => #{
                    hosts => Databases,
                    couchbase_server_quota => 4096, couchbase_bucket_quota => 1024
                },
                ?SERVICE_CM => #{
                    main_host => "node3.example.com", hosts => Managers, worker_num => 3
                },
                ?SERVICE_OPW => #{
                    hosts => Workers, db_hosts => Databases, cm_hosts => Managers,
                    main_cm_host => "node3.example.com", mark_cluster_ips_configured => true
                },
                ?SERVICE_LE => #{hosts => Everyone, letsencrypt_enabled => true},
                ?SERVICE_ONES3 => #{hosts => ["node6.example.com"], port => ?ONES3_PORT},
                storages => #{hosts => Workers}
            },
            ?SERVICE_OP => #{
                hosts => Workers,
                cluster_ips => #{
                    "node1.example.com" => <<"10.0.0.1">>, "node4.example.com" => <<"10.0.0.4">>
                },
                deploy_ones3 => true,
                oneprovider_register => true,
                oneprovider_token_provision_method => <<"fromFile">>,
                oneprovider_token => <<"token1">>,
                oneprovider_token_file => <<"/tmp/token">>,
                oneprovider_name => ?PROVIDER_NAME,
                oneprovider_subdomain_delegation => false,
                oneprovider_subdomain => ?SUBDOMAIN,
                oneprovider_domain => ?PROVIDER_DOMAIN,
                oneprovider_admin_email => ?ADMIN_EMAIL,
                oneprovider_geo_latitude => 50.0,
                oneprovider_geo_longitude => 19.5
            }
        }],
        started_action()
    ).


deployment_of_the_least_configuration_gets_the_defaults() ->
    cluster_is_not_deployed(),
    task_is_started(),
    ?assertEqual(
        ?TASK_STARTED, middleware_test_utils:post(?CONFIGURATION_PATH, ?ADMIN, ?MINIMAL_DEPLOYMENT)
    ),
    ?assertEqual(
        [?SERVICE_OP, deploy, #{
            cluster => #{
                ?SERVICE_PANEL => #{hosts => ["node1"], interactive_deployment => true},
                ?SERVICE_CB => #{hosts => ["node1"]},
                ?SERVICE_CM => #{main_host => "node1", hosts => ["node1"], worker_num => 1},
                ?SERVICE_OPW => #{
                    hosts => ["node1"], db_hosts => ["node1"], cm_hosts => ["node1"],
                    main_cm_host => "node1", mark_cluster_ips_configured => false
                },
                ?SERVICE_LE => #{hosts => ["node1"]},
                ?SERVICE_ONES3 => #{hosts => []},
                storages => #{hosts => ["node1"]}
            },
            ?SERVICE_OP => #{
                hosts => ["node1"],
                cluster_ips => #{"node1" => <<"10.0.0.1">>},
                deploy_ones3 => false
            }
        }],
        started_action()
    ).


storages_of_a_deployment_go_with_the_hosts_of_the_workers() ->
    cluster_is_not_deployed(),
    task_is_started(),
    #{<<"cluster">> := Cluster} = ?MINIMAL_DEPLOYMENT,
    middleware_test_utils:post(?CONFIGURATION_PATH, ?ADMIN, #{<<"cluster">> => Cluster#{
        <<"storages">> => #{
            <<"storage1">> => #{<<"type">> => <<"posix">>, <<"mountPoint">> => <<"/mnt/st1">>}
        }
    }}),
    [_Service, _Action, #{cluster := #{storages := Storages}}] = started_action(),
    ?assertMatch(
        #{
            hosts := ["node1"],
            storages := #{<<"storage1">> := #{type := <<"posix">>, mountPoint := <<"/mnt/st1">>}}
        },
        Storages
    ),
    ?assertEqual([hosts, storages], lists:sort(maps:keys(Storages))).


deployment_with_an_unknown_node_is_refused() ->
    cluster_is_not_deployed(),
    task_is_started(),
    #{<<"cluster">> := Cluster} = ?MINIMAL_DEPLOYMENT,
    ?assertEqual(
        ?ERR_BAD_VALUE_LIST_NOT_ALLOWED(<<"cluster.workers.nodes">>, [<<"n1">>, <<"n2">>]),
        middleware_test_utils:post(?CONFIGURATION_PATH, ?ADMIN, #{<<"cluster">> => Cluster#{
            <<"workers">> => #{<<"nodes">> => [<<"n1">>, <<"n3">>]}
        }})
    ),
    ?assertEqual(0, meck:num_calls(service, apply_async, '_')).


deployed_cluster_is_not_deployed_again() ->
    task_is_started(),
    ?assertEqual(
        ?ERROR_ALREADY_EXISTS,
        middleware_test_utils:post(?CONFIGURATION_PATH, ?ADMIN, ?MINIMAL_DEPLOYMENT)
    ),
    ?assertEqual(0, meck:num_calls(service, apply_async, '_')).


cluster_configuration_is_returned() ->
    onezone_answers(#{{get, "/provider"} => {?HTTP_200_OK, ?DETAILS_OF_ONEZONE}}),
    ?assertEqual(
        #{
            <<"cluster">> => #{
                <<"master">> => <<"host1">>,
                <<"hosts">> => [<<"host1">>, <<"host2">>, <<"host3">>],
                <<"databases">> => #{<<"hosts">> => [<<"host3">>]},
                <<"managers">> => #{
                    <<"mainHost">> => <<"host3">>, <<"hosts">> => [<<"host2">>, <<"host3">>]
                },
                <<"workers">> => #{<<"hosts">> => [<<"host1">>, <<"host2">>]},
                <<"oneS3">> => #{<<"hosts">> => [], <<"port">> => ?ONES3_PORT}
            },
            <<"oneprovider">> => #{<<"name">> => ?PROVIDER_NAME, <<"configured">> => true}
        },
        cluster_configuration()
    ),
    ?assertEqual([[provider, "/provider", get]], requests_to_onezone()).


cluster_configuration_of_an_unregistered_provider_has_no_name() ->
    provider_is_not_registered(),
    ?assertEqual(
        #{<<"name">> => null, <<"configured">> => true},
        maps:get(<<"oneprovider">>, cluster_configuration())
    ),
    ?assertEqual([], requests_to_onezone()).


cluster_configuration_has_no_name_when_onezone_does_not_tell_it() ->
    onezone_answers(#{{get, "/provider"} => {?HTTP_503_SERVICE_UNAVAILABLE, #{}}}),
    ?assertEqual(
        #{<<"name">> => null, <<"configured">> => true},
        maps:get(<<"oneprovider">>, cluster_configuration())
    ).


cluster_configuration_tells_about_ones3() ->
    onezone_answers(#{{get, "/provider"} => {?HTTP_200_OK, ?DETAILS_OF_ONEZONE}}),
    services_are(?SERVICES_WITH_ONES3),
    #{<<"cluster">> := #{<<"oneS3">> := OneS3}} = cluster_configuration(),
    ?assertEqual(#{<<"hosts">> => [<<"host3">>], <<"port">> => ?ONES3_PORT}, OneS3).


cluster_configuration_tells_that_the_deployment_is_not_finished() ->
    onezone_answers(#{{get, "/provider"} => {?HTTP_200_OK, ?DETAILS_OF_ONEZONE}}),
    markers_set([?PROGRESS_CLUSTER]),
    ?assertEqual(
        #{<<"name">> => ?PROVIDER_NAME, <<"configured">> => false},
        maps:get(<<"oneprovider">>, cluster_configuration())
    ).


cluster_configuration_is_not_returned_before_the_cluster_is_deployed() ->
    markers_set([]),
    ?assertEqual(
        ?ERROR_NOT_FOUND, middleware_test_utils:get(?CONFIGURATION_PATH, ?MEMBER)
    ),
    ?assertEqual(0, meck:num_calls(service, get, '_')).


registration_is_started_with_the_whole_request() ->
    provider_is_not_registered(),
    executor_returns(action_done(?SERVICE_OP, register)),
    ?assertEqual(
        ok,
        middleware_test_utils:post(?DETAILS_PATH, ?ROOT_CLIENT, #{
            <<"tokenProvisionMethod">> => <<"fromFile">>,
            <<"token">> => <<"token1">>,
            <<"tokenFile">> => <<"/tmp/token">>,
            <<"name">> => ?PROVIDER_NAME,
            <<"subdomainDelegation">> => true,
            <<"subdomain">> => ?SUBDOMAIN,
            <<"domain">> => ?PROVIDER_DOMAIN,
            <<"adminEmail">> => ?ADMIN_EMAIL,
            <<"geoLatitude">> => 50.0,
            <<"geoLongitude">> => 19.5
        })
    ),
    ?assertEqual(
        [?SERVICE_OP, register, #{
            oneprovider_token_provision_method => <<"fromFile">>,
            oneprovider_token => <<"token1">>,
            oneprovider_token_file => <<"/tmp/token">>,
            oneprovider_name => ?PROVIDER_NAME,
            oneprovider_subdomain_delegation => true,
            oneprovider_subdomain => ?SUBDOMAIN,
            oneprovider_domain => ?PROVIDER_DOMAIN,
            oneprovider_admin_email => ?ADMIN_EMAIL,
            oneprovider_geo_latitude => 50.0,
            oneprovider_geo_longitude => 19.5
        }],
        executed_action()
    ).


%% The way the token is given has a default, so the action always gets it.
registration_gets_only_what_the_request_has() ->
    provider_is_not_registered(),
    executor_returns(action_done(?SERVICE_OP, register)),
    ?assertEqual(ok, middleware_test_utils:post(?DETAILS_PATH, ?ROOT_CLIENT, ?REGISTRATION)),
    ?assertEqual(
        [?SERVICE_OP, register, #{
            oneprovider_token_provision_method => <<"inline">>,
            oneprovider_name => ?PROVIDER_NAME,
            oneprovider_subdomain_delegation => false,
            oneprovider_admin_email => ?ADMIN_EMAIL
        }],
        executed_action()
    ).


registered_provider_is_not_registered_again() ->
    ?assertEqual(
        ?ERROR_ALREADY_EXISTS,
        middleware_test_utils:post(?DETAILS_PATH, ?ROOT_CLIENT, ?REGISTRATION)
    ),
    ?assertEqual(0, meck:num_calls(service, apply_sync, '_')).


failed_registration_is_reported_with_its_host() ->
    provider_is_not_registered(),
    executor_returns(step_failed(
        ?SERVICE_OP, register, service_oneprovider, register, ?ERROR_TIMEOUT
    )),
    ?assertEqual(
        ?ERR_ON_NODES(?ERROR_TIMEOUT, [<<"host1">>]),
        middleware_test_utils:post(?DETAILS_PATH, ?ROOT_CLIENT, ?REGISTRATION)
    ).


provider_without_workers_is_not_registered() ->
    services_are(maps:remove(?SERVICE_OPW, ?SERVICES)),
    executor_returns(action_done(?SERVICE_OP, register)),
    ?assertEqual(ok, middleware_test_utils:post(?DETAILS_PATH, ?ROOT_CLIENT, ?REGISTRATION)),
    ?assertEqual(0, meck:num_calls(op_worker_rpc, is_registered, '_')).


registration_is_remembered_when_the_worker_does_not_answer() ->
    meck:expect(op_worker_rpc, is_registered, fun(?WORKER_NODE) -> {badrpc, nodedown} end),
    ?assertEqual(
        ?ERROR_ALREADY_EXISTS,
        middleware_test_utils:post(?DETAILS_PATH, ?ROOT_CLIENT, ?REGISTRATION)
    ),

    services_are((?SERVICES)#{?SERVICE_OP => {[], maps:remove(registered, ?PROVIDER_CTX)}}),
    executor_returns(action_done(?SERVICE_OP, register)),
    ?assertEqual(ok, middleware_test_utils:post(?DETAILS_PATH, ?ROOT_CLIENT, ?REGISTRATION)).


details_are_read_through_the_worker() ->
    ?assertEqual(?DETAILS, details()),
    ?assertEqual([], requests_to_onezone()).


details_of_a_delegated_subdomain_include_it() ->
    worker_gives_details((?DETAILS_OF_THE_WORKER)#{
        subdomain_delegation => true, subdomain => ?SUBDOMAIN
    }),
    ?assertEqual(
        (?DETAILS)#{<<"subdomainDelegation">> => true, <<"subdomain">> => ?SUBDOMAIN},
        details()
    ).


details_read_through_the_worker_are_remembered() ->
    details(),
    ?assertEqual(?DETAILS, json(maps:get(provider_details, stored_ctx(?SERVICE_OP)))).


details_are_read_from_onezone_when_the_worker_is_not_connected() ->
    worker_is_not_connected_to_onezone(),
    onezone_answers(#{
        {get, "/provider"} => {?HTTP_200_OK, ?DETAILS_OF_ONEZONE},
        {get, "/provider/domain_config"} => {?HTTP_200_OK, #{
            <<"subdomainDelegation">> => false, <<"domain">> => ?PROVIDER_DOMAIN,
            <<"subdomain">> => null
        }}
    }),
    ?assertEqual(?DETAILS_WITHOUT_EMAIL, details()),
    ?assertEqual(0, meck:num_calls(op_worker_rpc, get_provider_details, '_')).


details_read_from_onezone_include_a_delegated_subdomain() ->
    worker_is_not_connected_to_onezone(),
    onezone_answers(#{
        {get, "/provider"} => {?HTTP_200_OK, ?DETAILS_OF_ONEZONE},
        {get, "/provider/domain_config"} => {?HTTP_200_OK, #{
            <<"subdomainDelegation">> => true, <<"domain">> => ?PROVIDER_DOMAIN,
            <<"subdomain">> => ?SUBDOMAIN
        }}
    }),
    ?assertEqual(
        (?DETAILS_WITHOUT_EMAIL)#{
            <<"subdomainDelegation">> => true, <<"subdomain">> => ?SUBDOMAIN
        },
        details()
    ).


remembered_details_are_returned_when_they_cannot_be_read() ->
    Remembered = #{id => ?PROVIDER_ID, name => <<"Remembered">>},
    services_are((?SERVICES)#{
        ?SERVICE_OP => {[], (?PROVIDER_CTX)#{provider_details => Remembered}}
    }),

    worker_gives_details(?ERROR_TIMEOUT),
    ?assertEqual(json(Remembered), details()),

    worker_is_not_connected_to_onezone(),
    onezone_answers(#{{get, "/provider"} => {?HTTP_503_SERVICE_UNAVAILABLE, #{}}}),
    ?assertEqual(json(Remembered), details()).


details_neither_read_nor_remembered_fail() ->
    worker_gives_details(?ERROR_TIMEOUT),
    ?assertMatch({error, _}, middleware_test_utils:get(?DETAILS_PATH, ?MEMBER)).


details_are_changed_through_the_worker() ->
    worker_takes_changes(),
    ?assertEqual(
        ok,
        middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{
            <<"name">> => <<"Renamed">>,
            <<"geoLatitude">> => 48.5,
            <<"geoLongitude">> => 2.25,
            <<"adminEmail">> => <<"other@example.com">>
        })
    ),
    ?assertEqual(
        [[#{
            <<"name">> => <<"Renamed">>,
            <<"latitude">> => 48.5,
            <<"longitude">> => 2.25,
            <<"adminEmail">> => <<"other@example.com">>
        }]],
        calls_of(op_worker_rpc, provider_logic_update)
    ),
    ?assertEqual([], calls_of(op_worker_rpc, update_domain_config)).


only_the_details_given_are_changed() ->
    worker_takes_changes(),
    ?assertEqual(
        ok, middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{<<"geoLatitude">> => 48.5})
    ),
    ?assertEqual([[#{<<"latitude">> => 48.5}]], calls_of(op_worker_rpc, provider_logic_update)).


empty_change_asks_the_worker_nothing() ->
    worker_takes_changes(),
    ?assertEqual(ok, middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{})),
    ?assertEqual(
        {[], []},
        {
            calls_of(op_worker_rpc, provider_logic_update),
            calls_of(op_worker_rpc, update_domain_config)
        }
    ).


%% A request with a subdomain or a domain and without the flag of the
%% delegation isn't tested: the panel answers 204 and changes nothing, and
%% the API's description promises to ignore only the one that doesn't fit the
%% flag. Neither is a request with the flag and without the name it needs:
%% the description requires the name, the panel fails on its lack.
subdomain_is_delegated() ->
    worker_takes_changes(),
    meck:expect(op_worker_rpc, is_subdomain_delegated, fun(?WORKER_NODE) -> false end),
    ?assertEqual(
        ok,
        middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{
            <<"subdomainDelegation">> => true, <<"subdomain">> => <<"ProVider">>
        })
    ),
    ?assertEqual(
        [[?WORKER_NODE, #{
            <<"subdomainDelegation">> => true,
            <<"subdomain">> => ?SUBDOMAIN,
            <<"opWorkerIpAddresses">> => [<<"10.0.0.1">>, <<"10.0.0.2">>]
        }]],
        calls_of(op_worker_rpc, update_domain_config)
    ),
    ?assertEqual([], calls_of(op_worker_rpc, provider_logic_update)).


delegated_subdomain_goes_with_the_addresses_of_ones3() ->
    worker_takes_changes(),
    services_are(?SERVICES_WITH_ONES3),
    meck:expect(op_worker_rpc, is_subdomain_delegated, fun(?WORKER_NODE) ->
        {true, <<"another">>}
    end),
    middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{
        <<"subdomainDelegation">> => true, <<"subdomain">> => ?SUBDOMAIN
    }),
    ?assertEqual(
        [[?WORKER_NODE, #{
            <<"subdomainDelegation">> => true,
            <<"subdomain">> => ?SUBDOMAIN,
            <<"opWorkerIpAddresses">> => [<<"10.0.0.1">>, <<"10.0.0.2">>],
            <<"oneS3IpAddresses">> => [<<"10.0.0.3">>],
            <<"oneS3Port">> => ?ONES3_PORT
        }]],
        calls_of(op_worker_rpc, update_domain_config)
    ).


subdomain_already_delegated_is_left_alone() ->
    worker_takes_changes(),
    meck:expect(op_worker_rpc, is_subdomain_delegated, fun(?WORKER_NODE) ->
        {true, ?SUBDOMAIN}
    end),
    ?assertEqual(
        ok,
        middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{
            <<"subdomainDelegation">> => true, <<"subdomain">> => ?SUBDOMAIN
        })
    ),
    ?assertEqual([], calls_of(op_worker_rpc, update_domain_config)).


domain_is_set_when_the_delegation_is_switched_off() ->
    worker_takes_changes(),
    ?assertEqual(
        ok,
        middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{
            <<"subdomainDelegation">> => false, <<"domain">> => <<"Other.Example.COM">>
        })
    ),
    ?assertEqual(
        [[?WORKER_NODE, #{
            <<"subdomainDelegation">> => false,
            <<"domain">> => <<"other.example.com">>,
            <<"oneS3Port">> => ?ONES3_PORT
        }]],
        calls_of(op_worker_rpc, update_domain_config)
    ).


domain_goes_without_the_port_of_ones3_when_none_is_set() ->
    worker_takes_changes(),
    meck:expect(service_ones3, get_port, fun() -> undefined end),
    middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{
        <<"subdomainDelegation">> => false, <<"domain">> => ?PROVIDER_DOMAIN
    }),
    ?assertEqual(
        [[?WORKER_NODE, #{<<"subdomainDelegation">> => false, <<"domain">> => ?PROVIDER_DOMAIN}]],
        calls_of(op_worker_rpc, update_domain_config)
    ).


%% The domain told is the one that the worker gives after the change.
changed_domain_is_told_to_the_services_and_to_the_dns_check() ->
    worker_takes_changes(),
    middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{
        <<"subdomainDelegation">> => false, <<"domain">> => ?PROVIDER_DOMAIN
    }),
    ?assertEqual(
        [
            [?PANEL_NODES, onedata_service_domain, ?PROVIDER_DOMAIN, ctool],
            [?WORKER_NODES, onedata_service_domain, ?PROVIDER_DOMAIN, ctool]
        ],
        calls_of(onepanel_env, set_remote)
    ),
    ?assertEqual([[?SERVICE_OPW]], calls_of(dns_check, invalidate_cache)).


details_refused_by_the_worker_are_not_changed() ->
    meck:expect(op_worker_rpc, provider_logic_update, fun(_Changes) ->
        ?ERR_BAD_VALUE_NAME(undefined)
    end),
    ?assertMatch(
        {error, _},
        middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{<<"name">> => <<"0">>})
    ),
    ?assertEqual([[#{<<"name">> => <<"0">>}]], calls_of(op_worker_rpc, provider_logic_update)).


domain_refused_by_the_worker_stops_the_change() ->
    worker_takes_changes(),
    meck:expect(op_worker_rpc, update_domain_config, fun(?WORKER_NODE, _Data) ->
        ?ERR_BAD_VALUE_DOMAIN
    end),
    ?assertMatch(
        {error, _},
        middleware_test_utils:patch(?DETAILS_PATH, ?ADMIN, #{
            <<"subdomainDelegation">> => false, <<"domain">> => <<"not a domain">>,
            <<"name">> => <<"Renamed">>
        })
    ),
    ?assertEqual(
        {[], [], []},
        {
            calls_of(op_worker_rpc, provider_logic_update),
            calls_of(onepanel_env, set_remote),
            calls_of(dns_check, invalidate_cache)
        }
    ).


%% What the panel does when Onezone doesn't remove the provider isn't
%% tested: it forgets the registration all the same.
provider_is_unregistered() ->
    onezone_answers(#{{delete, "/provider"} => {?HTTP_204_NO_CONTENT, #{}}}),
    meck:expect(op_worker_rpc, on_deregister, fun() -> ok end),
    services_are((?SERVICES)#{?SERVICE_OP => {[], (?PROVIDER_CTX)#{
        cluster => #{id => <<"cluster1">>},
        oneprovider_token => <<"token1">>,
        provider_details => #{id => ?PROVIDER_ID}
    }}}),

    ?assertEqual(
        ok, middleware_test_utils:delete(?DETAILS_PATH, ?MEMBER_CLIENT([?CLUSTER_DELETE]))
    ),

    ?assertEqual([[provider, "/provider", delete]], requests_to_onezone()),
    ?assertEqual(
        [[?PANEL_NODES, onepanel_cron, remove_job, [?OP_DEREGISTRATION_MONITORING_JOB_NAME]]],
        calls_of(utils, rpc_multicall)
    ),
    ?assertEqual(1, meck:num_calls(op_worker_rpc, on_deregister, '_')),
    ?assertEqual(
        [
            [?PANEL_NODES, onedata_service_id, undefined, ctool],
            [?WORKER_NODES, onedata_service_id, undefined, ctool],
            [?PANEL_NODES, onedata_service_domain, undefined, ctool],
            [?WORKER_NODES, onedata_service_domain, undefined, ctool]
        ],
        calls_of(onepanel_env, set_remote)
    ),
    ?assertEqual(
        [
            [?PANEL_NODES, [ctool, onedata_service_id], undefined, ?SERVICE_PANEL],
            [?PANEL_NODES_OF_THE_WORKERS, [ctool, onedata_service_id], undefined, ?SERVICE_OPW],
            [?PANEL_NODES, [ctool, onedata_service_domain], undefined, ?SERVICE_PANEL],
            [?PANEL_NODES_OF_THE_WORKERS, [ctool, onedata_service_domain], undefined, ?SERVICE_OPW]
        ],
        calls_of(onepanel_env, write)
    ),
    ?assertEqual(
        [[?PROGRESS_LETSENCRYPT_CONFIG]], calls_of(onepanel_deployment, unset_marker)
    ),
    ?assertEqual(#{master_host => "host1", registered => false}, stored_ctx(?SERVICE_OP)).


transfers_mock_is_told() ->
    ?assertEqual(#{<<"transfersMock">> => false}, transfers_mock()),
    worker_has_transfers_mock(true),
    ?assertEqual(#{<<"transfersMock">> => true}, transfers_mock()).


transfers_mock_that_the_worker_does_not_tell_is_off() ->
    worker_has_transfers_mock(undefined),
    ?assertEqual(#{<<"transfersMock">> => false}, transfers_mock()).


%% A request without the setting isn't tested: the API's description and the
%% model leave it optional, the panel fails on its lack.
transfers_mock_is_switched() ->
    lists:foreach(fun(Enabled) ->
        meck:reset(onepanel_env),
        ?assertEqual(
            ok,
            middleware_test_utils:patch(?MOCK_PATH, ?ADMIN, #{<<"transfersMock">> => Enabled})
        ),
        ?assertEqual(
            [[[?SERVICE_OPW, rtransfer_mock], Enabled, ?SERVICE_OPW]],
            calls_of(onepanel_env, write)
        ),
        ?assertEqual(
            [[nodes:local(?SERVICE_OPW), rtransfer_mock, Enabled, ?SERVICE_OPW]],
            calls_of(onepanel_env, set_remote)
        )
    end, [true, false]).


transfers_mock_is_stored_when_the_worker_is_down() ->
    meck:expect(onepanel_env, set_remote, fun(_Node, _Key, _Value, _App) ->
        error({badrpc, nodedown})
    end),
    ?assertEqual(
        ok, middleware_test_utils:patch(?MOCK_PATH, ?ADMIN, #{<<"transfersMock">> => true})
    ),
    ?assertEqual(
        [[[?SERVICE_OPW, rtransfer_mock], true, ?SERVICE_OPW]], calls_of(onepanel_env, write)
    ).


%% @private
%% Which refusal it is isn't asserted: the API's description names 404 for a
%% provider that isn't registered, the panel answers 400 for a worker that
%% isn't deployed.
transfers_mock_needs_a_worker() ->
    [{title("no worker", {Method, ?MOCK_PATH}), fun() ->
        services_are(maps:remove(?SERVICE_OPW, ?SERVICES)),
        Answer = middleware_test_utils:request(Method, ?MOCK_PATH, ?ADMIN, Input),
        ?assertMatch({error, _}, Answer),
        ?assertNotMatch(?ERR_INTERNAL_SERVER_ERROR(_), Answer),
        ?assertEqual(
            {[], [], []},
            {
                calls_of(onepanel_env, get_remote),
                calls_of(onepanel_env, write),
                calls_of(onepanel_env, set_remote)
            }
        )
    end} || {Method, Input} <- [{'GET', #{}}, {'PATCH', #{<<"transfersMock">> => true}}]].


%% Onezone's refusal (403) isn't tested: the panel doesn't recognize the
%% error in the answer and reports a failure of its own. Neither is any
%% other code of Onezone, for which the panel has no answer, nor the refusal
%% of the worker of a Onezone, which its panel passes on as 403: the API's
%% description names 404 for a client outside the provider's cluster.
remote_provider_is_described_by_onezone() ->
    onezone_answers(#{
        {get, "/providers/provider2"} => {?HTTP_200_OK, ?REMOTE_PROVIDER_OF_ONEZONE}
    }),
    ?assertEqual(?REMOTE_PROVIDER, remote_provider()),
    ?assertEqual([[?REST_AUTH, "/providers/provider2", get]], requests_to_onezone()).


remote_provider_is_described_by_the_worker_of_a_onezone() ->
    in_cluster(onezone),
    meck:expect(oz_worker_rpc, get_protected_provider_data, fun(?RPC_AUTH, ?REMOTE_PROVIDER_ID) ->
        {ok, maps:without([<<"providerId">>, <<"clusterId">>], ?REMOTE_PROVIDER_OF_ONEZONE)}
    end),
    ?assertEqual(?REMOTE_PROVIDER, remote_provider()).


unknown_remote_provider_is_not_found() ->
    onezone_answers(#{{get, "/providers/provider2"} => {?HTTP_404_NOT_FOUND, #{}}}),
    ?assertEqual(?ERROR_NOT_FOUND, get_remote_provider(member())).


remote_provider_unknown_to_the_worker_of_a_onezone_is_not_found() ->
    in_cluster(onezone),
    meck:expect(oz_worker_rpc, get_protected_provider_data, fun(_Auth, _ProviderId) ->
        ?ERROR_NOT_FOUND
    end),
    ?assertEqual(?ERROR_NOT_FOUND, get_remote_provider(member())).


remote_provider_needs_a_connection_to_onezone() ->
    meck:expect(oz_endpoint, request, fun(_Auth, _Urn, get) -> {error, econnrefused} end),
    ?assertEqual(
        ?ERR_NO_CONNECTION_TO_ONEZONE(binary_to_list(?ZONE_DOMAIN)), get_remote_provider(member())
    ).


remote_provider_needs_the_services_of_a_onezone_healthy() ->
    in_cluster(onezone),
    meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
    ?assertEqual(?ERR_SERVICE_UNAVAILABLE, get_remote_provider(member())).


remote_provider_is_not_described_to_root() ->
    ?assertEqual(?ERROR_NOT_FOUND, get_remote_provider(?ROOT_CLIENT)),
    ?assertEqual(
        {[], 0},
        {requests_to_onezone(), meck:num_calls(oz_worker_rpc, get_protected_provider_data, '_')}
    ).


%% @private
details_need_a_registered_provider() ->
    [{title("unregistered", Endpoint), fun() ->
        provider_is_not_registered(),
        ?assertEqual(
            ?ERR_UNREGISTERED_ONEPROVIDER,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        ),
        ?assertEqual(
            [is_registered], lists:usort([Asked || {Asked, _Args} <- calls(op_worker_rpc)])
        )
    end} || Endpoint = {Method, Path} <- ?DETAILS_ENDPOINTS].


%% @private
changes_need_op_worker_healthy() ->
    [{title("op-worker down", Endpoint), fun() ->
        meck:expect(service, is_healthy, fun(?SERVICE_OPW) -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?CHANGES].


%% @private
changes_need_the_other_services_healthy() ->
    [{title("another service down", Endpoint), fun() ->
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?CHANGES].


%% @private
every_other_endpoint_is_served_while_the_services_are_down() ->
    [{title("services down", Endpoint), fun() ->
        meck:expect(service, is_healthy, fun(_Service) -> false end),
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        onezone_answers(#{{get, "/provider"} => {?HTTP_200_OK, ?DETAILS_OF_ONEZONE}}),
        ?assertNotMatch(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- endpoints_of_a_oneprovider() -- ?CHANGES].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(?MOCKED_WITH_PASSTHROUGH, [passthrough, no_link]),
    meck:new(?MOCKED_WHOLE, [no_link]).


%% @private
%% Before each test the panel is "host1" of a deployed cluster of two nodes
%% whose Oneprovider is registered, connected to Onezone and has no OneS3;
%% Onezone answers no request, the worker takes no change, and an action that
%% the test doesn't announce fails.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset(?MOCKED_WITH_PASSTHROUGH ++ ?MOCKED_WHOLE),
    lists:foreach(fun({Module, Function, Arity}) ->
        meck:expect(Module, Function, Arity, meck:raise(error, call_not_announced))
    end, ?CALLS_TO_ANNOUNCE),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end)
    end, Handlers),

    meck:expect(service, apply_sync, fun(_, _, _) -> error(action_not_announced) end),
    meck:expect(service, apply_async, fun(_, _, _) -> error(action_not_announced) end),
    run_steps_in_place_of_the_executor(),

    services_are(?SERVICES),
    markers_set([?PROGRESS_CLUSTER, ?PROGRESS_READY]),
    meck:expect(onepanel_deployment, unset_marker, fun(_Marker) -> ok end),
    meck:expect(hosts, self, fun() -> "host1" end),
    meck:expect(onepanel_db, get_nodes, fun() -> ?PANEL_NODES end),
    meck:expect(utils, rpc_multicall, fun(Nodes, _Module, _Function, _Args) ->
        {[ok || _ <- Nodes], []}
    end),
    meck:expect(service_ones3, get_port, fun() -> ?ONES3_PORT end),
    meck:expect(service_ones3, get_hosts_ips, fun() -> ?ONES3_IPS end),
    meck:expect(service_cluster_worker, get_hosts_ips, fun(#{name := ?SERVICE_OPW}) ->
        ?WORKER_IPS
    end),
    meck:expect(dns_check, invalidate_cache, fun(_Service) -> ok end),
    meck:expect(onepanel_env, write, fun(_Keys, _Value, _Service) -> ok end),
    meck:expect(onepanel_env, write, fun(_Nodes, _Keys, _Value, _Service) -> ok end),
    meck:expect(onepanel_env, set_remote, fun(_Nodes, _Keys, _Value, _App) -> ok end),
    worker_has_transfers_mock(false),

    meck:expect(op_worker_rpc, is_registered, fun(?WORKER_NODE) -> true end),
    meck:expect(op_worker_rpc, is_connected_to_oz, fun(?WORKER_NODE) -> true end),
    worker_gives_details(?DETAILS_OF_THE_WORKER),
    meck:expect(oz_endpoint, request, fun(_Auth, _Urn, _Method) ->
        error(request_not_announced)
    end).


%% @private
%% Makes the actions of one step run their step function at once: reading
%% and changing the details, unregistering, and switching the transfers
%% mock. The executor delivers the failure of a step in its own way, so of a
%% request that a step refuses the tests check only that it fails and what
%% was asked. Any other action goes to the executor.
run_steps_in_place_of_the_executor() ->
    meck:expect(middleware_handler_utils, service_call, fun(?SERVICE_OP, get_details) ->
        {ok, service_oneprovider:get_details()}
    end),
    meck:expect(middleware_handler_utils, service_exec, fun
        (?SERVICE_OP, modify_details, Ctx) ->
            service_oneprovider:modify_details(Ctx),
            ok;
        (?SERVICE_OP, unregister, _Ctx) ->
            service_oneprovider:unregister(),
            ok;
        (?SERVICE_OPW, set_transfers_mock, Ctx) ->
            service_op_worker:set_transfers_mock(Ctx),
            ok;
        (Service, Action, Ctx) ->
            meck:passthrough([Service, Action, Ctx])
    end).


%% @private
in_each_cluster(Tests) ->
    [{title(Name, ClusterType), fun() ->
        in_cluster(ClusterType),
        Test()
    end} || {Name, Test} <- Tests, ClusterType <- ?CLUSTER_TYPES].


%% @private
in_cluster(ClusterType) ->
    onepanel_env:set(cluster_type, ClusterType).


%% @private
%% Makes the store of services hold the given ones: the hosts and the
%% context of each, by its name. A change of a service isn't kept; see
%% stored_ctx/1.
services_are(Services) ->
    meck:expect(service, get, fun(Name) ->
        case Services of
            #{Name := {Hosts, Ctx}} -> {ok, #service{name = Name, hosts = Hosts, ctx = Ctx}};
            #{} -> ?ONP_ERR_DOC_NOT_FOUND
        end
    end),
    meck:expect(service, exists, fun(Name) -> maps:is_key(Name, Services) end),
    meck:expect(service, update, fun(Name, Diff) ->
        {ok, Service} = service:get(Name),
        {ok, Diff(Service)}
    end).


%% @private
%% The context of a service as its last change left it.
stored_ctx(Name) ->
    #service{ctx = Ctx} = lists:last([Service
        || {_Pid, {service, update, [Changed, _Diff]}, {ok, Service}} <- meck:history(service),
        Changed == Name]),
    Ctx.


%% @private
markers_set(Markers) ->
    meck:expect(onepanel_deployment, is_set, fun(Marker) -> lists:member(Marker, Markers) end).


%% @private
cluster_is_not_deployed() ->
    markers_set([]).


%% @private
provider_is_not_registered() ->
    meck:expect(op_worker_rpc, is_registered, fun(?WORKER_NODE) -> false end).


%% @private
worker_is_not_connected_to_onezone() ->
    meck:expect(op_worker_rpc, is_connected_to_oz, fun(?WORKER_NODE) -> false end).


%% @private
worker_gives_details({error, _} = Error) ->
    meck:expect(op_worker_rpc, get_provider_details, fun() -> Error end);
worker_gives_details(Details) ->
    meck:expect(op_worker_rpc, get_provider_details, fun() -> {ok, Details} end).


%% @private
worker_takes_changes() ->
    meck:expect(op_worker_rpc, provider_logic_update, fun(_Changes) -> ok end),
    meck:expect(op_worker_rpc, update_domain_config, fun(?WORKER_NODE, _Data) -> ok end).


%% @private
worker_has_transfers_mock(Value) ->
    meck:expect(onepanel_env, get_remote, fun(?WORKER_NODE, rtransfer_mock, ?SERVICE_OPW) ->
        Value
    end).


%% @private
%% Makes Onezone's REST API answer the given requests, each with a code and
%% a body; any other request fails.
onezone_answers(Answers) ->
    meck:expect(oz_endpoint, request, fun(_Auth, Urn, Method) ->
        {Code, Body} = maps:get({Method, Urn}, Answers),
        {ok, Code, #{}, json_utils:encode(Body)}
    end).


%% @private
requests_to_onezone() ->
    calls_of(oz_endpoint, request).


%% @private
%% The arguments of the calls of a mocked function, in order.
calls_of(Module, Function) ->
    [Args || {Called, Args} <- calls(Module), Called == Function].


%% @private
%% The calls of a mocked module, in order, those that failed too.
calls(Module) ->
    lists:map(fun
        ({_Pid, {_Module, Function, Args}, _Result}) -> {Function, Args};
        ({_Pid, {_Module, Function, Args}, _Class, _Reason, _Stacktrace}) -> {Function, Args}
    end, meck:history(Module)).


%% @private
task_is_started() ->
    meck:expect(service, apply_async, fun(_Service, _Action, _Ctx) -> ?TASK_ID end).


%% @private
started_action() ->
    [meck:capture(first, service, apply_async, ['_', '_', '_'], N) || N <- [1, 2, 3]].


%% @private
executor_returns(Results) ->
    meck:expect(service, apply_sync, fun(_Service, _Action, _Ctx) -> Results end).


%% @private
executed_action() ->
    [meck:capture(first, service, apply_sync, ['_', '_', '_'], N) || N <- [1, 2, 3]].


%% @private
action_done(Service, Action) ->
    [#action_end{service = Service, action = Action, result = ok}].


%% @private
%% What the executor returns for an action whose step failed on the host of
%% the test.
step_failed(Service, Action, Module, Function, Error) ->
    BadResults = {[], [{'onepanel@host1', Error}]},
    [
        #step_begin{module = Module, function = Function},
        #step_end{module = Module, function = Function, good_bad_results = BadResults},
        #action_end{
            service = Service, action = Action, result = {error, {Module, Function, BadResults}}
        }
    ].


%% @private
%% A member of the cluster with the credentials that the panel of the test's
%% cluster type takes to Onezone.
member() ->
    Credentials = case onepanel_env:get_cluster_type() of
        oneprovider -> {rest, ?REST_AUTH};
        onezone -> {rpc, ?RPC_AUTH}
    end,
    (?MEMBER)#client{zone_credentials = Credentials}.


%% @private
cluster_configuration() ->
    json_body(middleware_test_utils:get(?CONFIGURATION_PATH, ?MEMBER)).


%% @private
details() ->
    json_body(middleware_test_utils:get(?DETAILS_PATH, ?MEMBER)).


%% @private
transfers_mock() ->
    json_body(middleware_test_utils:get(?MOCK_PATH, ?MEMBER)).


%% @private
get_remote_provider(Client) ->
    middleware_test_utils:get(?REMOTE_PROVIDER_PATH, Client).


%% @private
remote_provider() ->
    json_body(get_remote_provider(member())).


%% @private
%% The body of a successful answer as its client reads it.
json_body({ok, #rest_resp{code = ?HTTP_200_OK, body = Body}}) ->
    json(Body).


%% @private
json(Term) ->
    json_utils:decode(json_utils:encode(Term)).


%% @private
handlers() ->
    lists:usort([middleware_test_utils:handler_of(RestReq) || {_Route, RestReq} <- routes()]).


%% @private
%% Every endpoint of the area in a Oneprovider, with the remote provider of
%% the tests in place of the binding of its path.
endpoints_of_a_oneprovider() ->
    [{Method, binary:replace(Path, <<":id">>, ?REMOTE_PROVIDER_ID)}
        || {{oneprovider, Method, Path}, _RestReq} <- routes()].


%% @private
routes() ->
    [Route || Route = {_, #rest_req{b_gri = #b_gri{type = onp_provider}}}
        <- middleware_test_utils:routes()].


%% @private
title(What, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [What, Method, Path]));
title(What, Detail) ->
    lists:flatten(io_lib:format("~ts: ~ts", [What, Detail])).
