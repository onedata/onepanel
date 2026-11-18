%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a Onezone as its panel serves it (the
%%% deployment and the configuration of its cluster, its policies, its GUI
%%% messages) and of the Onezone as the panel of a Oneprovider describes it,
%%% down to the panel's boundary: the worker's variables and its rpc, the
%%% store of services, the HTTP request to Onezone and the compatibility
%%% registry. The handlers' process/1 and the panel's code under it run; an
%%% action of one step runs its step in place of the executor, and a
%%% deployment ends at the mocked executor.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_zone_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include("deployment_progress.hrl").
-include("modules/errors.hrl").
-include("modules/models.hrl").
-include("names.hrl").
-include("service.hrl").
-include_lib("ctool/include/onedata.hrl").

-define(MOCKED_WITH_PASSTHROUGH, [
    cert_utils, hosts, http_client, middleware_handler_utils, nodes, onepanel_db,
    onepanel_deployment, onepanel_env, service_oneprovider, service_op_worker, service_oz_worker
]).
-define(MOCKED_WHOLE, [compatibility, oz_worker_rpc]).

-define(PANEL_NODES, ['onepanel@host1', 'onepanel@host2', 'onepanel@host3']).
-define(WORKER_NODE, 'oz_worker@host1').

-define(ZONE_DOMAIN, <<"zone.example.com">>).
-define(ZONE_NAME, <<"Zone">>).
-define(ZONE_VERSION, <<"25.2">>).
-define(PROVIDER_VERSION, <<"25.1">>).

%% What the store of services holds before each test: the hosts and the
%% context of each service of a deployed Onezone.
-define(SERVICES, #{
    ?SERVICE_CB => {["host3"], #{}},
    ?SERVICE_CM => {["host2", "host3"], #{main_host => "host3"}},
    ?SERVICE_OZW => {["host1", "host2"], #{}},
    ?SERVICE_OZ => {[], #{master_host => "host1", name => ?ZONE_NAME}}
}).

-define(CONFIGURATION_PATH, <<"/zone/configuration">>).
-define(POLICIES_PATH, <<"/zone/policies">>).
-define(MESSAGE_ID, <<"privacy_policy">>).
-define(MESSAGE_PATH, <<"/zone/gui_messages/privacy_policy">>).
-define(ZONE_INFO_PATH, <<"/provider/onezone_info">>).

%% The endpoints that read and change the worker of a Onezone.
-define(POLICIES_ENDPOINTS, [{'GET', ?POLICIES_PATH}, {'PATCH', ?POLICIES_PATH}]).
-define(MESSAGE_ENDPOINTS, [{'GET', ?MESSAGE_PATH}, {'PATCH', ?MESSAGE_PATH}]).

%% Each policy of the API with the variable of the worker that holds it and a
%% value as the API and as the worker have it.
-define(POLICIES, [
    {<<"oneproviderRegistration">>, provider_registration_policy, <<"restricted">>, restricted},
    {<<"subdomainDelegation">>, subdomain_delegation_supported, true, true},
    {<<"guiPackageVerification">>, gui_package_verification, false, false},
    {<<"harvesterGuiPackageVerification">>, harvester_gui_package_verification, true, true}
]).

%% A GUI message as the worker gives it.
-define(MESSAGE_OF_THE_WORKER, #{enabled => true, body => <<"<p>Privacy</p>">>}).

-define(TASK_ID, <<"task1">>).
-define(TASK_STARTED, {ok, #rest_resp{
    code = ?HTTP_202_ACCEPTED,
    headers = #{<<"location">> => <<?REST_API_PREFIX, "/tasks/task1">>},
    body = #{<<"taskId">> => ?TASK_ID}
}}).

%% The nodes of a deployment's request; some have an external IP.
-define(NODES, #{
    <<"n1">> => #{<<"hostname">> => <<"node1">>, <<"externalIp">> => <<"10.0.0.1">>},
    <<"n2">> => #{<<"hostname">> => <<"node2">>}
}).
-define(FIVE_NODES, (?NODES)#{
    <<"n3">> => #{<<"hostname">> => <<"node3">>},
    <<"n4">> => #{<<"hostname">> => <<"node4">>, <<"externalIp">> => <<"10.0.0.4">>},
    <<"n5">> => #{<<"hostname">> => <<"node5">>}
}).
-define(LEAST_CLUSTER, #{
    <<"nodes">> => ?NODES,
    <<"databases">> => #{<<"nodes">> => [<<"n1">>]},
    <<"managers">> => #{<<"mainNode">> => <<"n1">>, <<"nodes">> => [<<"n1">>]},
    <<"workers">> => #{<<"nodes">> => [<<"n1">>]}
}).
-define(LEAST_DEPLOYMENT, #{
    <<"cluster">> => ?LEAST_CLUSTER,
    <<"onezone">> => #{<<"name">> => ?ZONE_NAME, <<"domainName">> => ?ZONE_DOMAIN}
}).

-define(CACERTS_DIR, "/etc/op_panel/cacerts").
-define(CA_CERTS, [<<"der of a trusted certificate">>]).
-define(CONFIGURATION_URL, <<"https://zone.example.com/api/v3/onezone/configuration">>).
-define(REGISTRY_URL, <<"https://zone.example.com/compatibility.json">>).
-define(LOCAL_REVISION, 2025010100).

%% What a Onezone tells about itself to anyone who asks. It doesn't list the
%% version of the provider as compatible; the panel's registry lists the
%% version of the Onezone.
-define(CONFIGURATION_OF_ONEZONE, #{
    <<"name">> => ?ZONE_NAME,
    <<"version">> => ?ZONE_VERSION,
    <<"build">> => <<"1-gabcdef0">>,
    <<"domain">> => ?ZONE_DOMAIN,
    <<"subdomainDelegationSupported">> => true,
    <<"compatibleOneproviderVersions">> => [<<"24.0">>],
    <<"compatibilityRegistryRevision">> => ?LOCAL_REVISION
}).
-define(ZONE_INFO, #{
    <<"domain">> => ?ZONE_DOMAIN,
    <<"name">> => ?ZONE_NAME,
    <<"version">> => ?ZONE_VERSION,
    <<"subdomainDelegationSupported">> => true,
    <<"online">> => true,
    <<"compatible">> => true
}).


%%%===================================================================
%%% Tests
%%%===================================================================


zone_test_() ->
    {setup, fun setup/0, fun teardown/1, {foreach, fun reset/0,
        [
            fun policies_are_read_from_the_worker/0,
            fun policies_are_written_for_the_worker_and_set_in_it/0,
            fun only_the_policy_given_is_written/0,
            fun empty_change_of_the_policies_writes_nothing/0,
            fun policies_are_written_when_the_worker_does_not_take_them/0,
            fun policies_are_set_on_every_host_of_the_worker/0,

            fun gui_message_is_read_from_the_worker/0,
            fun gui_message_is_changed_in_the_worker_as_its_root/0,
            fun only_the_part_of_a_gui_message_given_is_changed/0,
            fun gui_message_that_the_worker_does_not_give_fails_the_request/0,
            fun gui_message_that_the_worker_does_not_take_fails_the_request/0,

            fun configuration_of_the_onezone_is_returned/0,
            fun configuration_tells_that_the_deployment_is_not_finished/0,

            fun deployment_is_started_with_the_whole_configuration/0,
            fun deployment_of_the_least_configuration_gets_the_defaults/0,
            fun deployment_passes_each_policy_on_under_its_own_name/0,
            fun deployment_with_an_unknown_node_is_refused/0,
            fun deployed_onezone_is_not_deployed_again/0,
            fun deployment_without_the_onezone_is_refused/0,

            fun onezone_of_a_registered_provider_is_described/0,
            fun onezone_is_compatible_when_it_lists_the_version_of_the_provider/0,
            fun onezone_is_not_compatible_when_neither_lists_the_other/0,
            fun newer_registry_of_the_onezone_is_taken/0,
            fun registry_of_the_onezone_that_is_not_newer_is_left/0,
            fun registry_of_the_onezone_is_taken_when_the_panel_reads_none/0,
            fun onezone_that_tells_no_revision_of_its_registry_is_described/0,
            fun onezone_that_does_not_answer_is_described_as_offline/0,
            fun unregistered_provider_asks_the_onezone_of_its_token/0,
            fun unregistered_provider_needs_a_token/0,
            fun token_that_cannot_be_read_is_refused/0
        ]
        ++ unknown_gui_message_is_not_found()
        ++ gui_messages_need_the_deployment_finished()
        ++ gui_messages_need_a_host_of_the_worker()
        ++ cluster_must_be_deployed()
        ++ worker_of_the_onezone_must_be_healthy()
        ++ other_services_of_the_onezone_must_be_healthy()
        ++ [
            fun configuration_is_returned_while_the_services_are_down/0,
            fun deployment_is_started_while_the_services_are_down/0,
            fun onezone_is_described_while_the_services_are_down/0
        ]
    }}.


%% The two sets of values differ in each pair of the three flags, so that
%% one flag taken for another shows.
policies_are_read_from_the_worker() ->
    in_cluster(onezone),
    lists:foreach(fun({Registration, Delegation, Gui, HarvesterGui}) ->
        meck:reset(onepanel_env),
        worker_has_policies(#{
            provider_registration_policy => Registration,
            subdomain_delegation_supported => Delegation,
            gui_package_verification => Gui,
            harvester_gui_package_verification => HarvesterGui
        }),
        ?assertEqual(
            #{
                <<"oneproviderRegistration">> => atom_to_binary(Registration),
                <<"subdomainDelegation">> => Delegation,
                <<"guiPackageVerification">> => Gui,
                <<"harvesterGuiPackageVerification">> => HarvesterGui
            },
            json_body(middleware_test_utils:get(?POLICIES_PATH, member()))
        ),
        ?assertEqual(
            lists:sort([
                [?WORKER_NODE, Variable, ?SERVICE_OZW] || {_, Variable, _, _} <- ?POLICIES
            ]),
            lists:sort(calls_of(onepanel_env, get_remote))
        )
    end, [{open, true, false, false}, {restricted, false, true, false}]).


%% A policy goes to the worker's configuration file and into the worker that
%% runs on the host.
policies_are_written_for_the_worker_and_set_in_it() ->
    in_cluster(onezone),
    ?assertEqual(ok, change_policies(every_policy())),
    ?assertEqual(
        lists:sort([
            [[?SERVICE_OZW, Variable], Written, ?SERVICE_OZW]
            || {_, Variable, _, Written} <- ?POLICIES
        ]),
        lists:sort(calls_of(onepanel_env, write))
    ),
    ?assertEqual(
        lists:sort([
            [?WORKER_NODE, Variable, Written, ?SERVICE_OZW]
            || {_, Variable, _, Written} <- ?POLICIES
        ]),
        lists:sort(calls_of(onepanel_env, set_remote))
    ).


only_the_policy_given_is_written() ->
    in_cluster(onezone),
    lists:foreach(fun({Key, Variable, Given, Written}) ->
        meck:reset(onepanel_env),
        ?assertEqual(ok, change_policies(#{Key => Given})),
        ?assertEqual(
            {Key, [[[?SERVICE_OZW, Variable], Written, ?SERVICE_OZW]]},
            {Key, calls_of(onepanel_env, write)}
        ),
        ?assertEqual(
            {Key, [[?WORKER_NODE, Variable, Written, ?SERVICE_OZW]]},
            {Key, calls_of(onepanel_env, set_remote)}
        )
    end, ?POLICIES).


empty_change_of_the_policies_writes_nothing() ->
    in_cluster(onezone),
    ?assertEqual(ok, change_policies(#{})),
    ?assertEqual({[], []}, {calls_of(onepanel_env, write), calls_of(onepanel_env, set_remote)}).


policies_are_written_when_the_worker_does_not_take_them() ->
    in_cluster(onezone),
    meck:expect(onepanel_env, set_remote, fun(_Node, _Variable, _Value, _App) ->
        error({badrpc, nodedown})
    end),
    ?assertEqual(ok, change_policies(#{<<"subdomainDelegation">> => true})),
    ?assertEqual(
        [[[?SERVICE_OZW, subdomain_delegation_supported], true, ?SERVICE_OZW]],
        calls_of(onepanel_env, write)
    ).


%% The executor is what runs a step on the hosts it selects; the tests of
%% this module run the step once.
policies_are_set_on_every_host_of_the_worker() ->
    ?assertMatch(
        [#step{function = set_policies, selection = all}],
        service_oz_worker:get_steps(set_policies, #{})
    ).


gui_message_is_read_from_the_worker() ->
    in_cluster(onezone),
    ?assertEqual(
        #{<<"enabled">> => true, <<"body">> => <<"<p>Privacy</p>">>},
        json_body(middleware_test_utils:get(?MESSAGE_PATH, member()))
    ),
    ?assertEqual([[?MESSAGE_ID]], calls_of(oz_worker_rpc, get_gui_message_as_map)).


%% The panel asks the worker as the root of Onezone, whoever its client is.
gui_message_is_changed_in_the_worker_as_its_root() ->
    in_cluster(onezone),
    ?assertEqual(ok, change_message(#{<<"enabled">> => false, <<"body">> => <<"New">>})),
    ?assertEqual(
        [[?ROOT, ?MESSAGE_ID, #{<<"enabled">> => false, <<"body">> => <<"New">>}]],
        calls_of(oz_worker_rpc, update_gui_message)
    ).


only_the_part_of_a_gui_message_given_is_changed() ->
    in_cluster(onezone),
    lists:foreach(fun(Change) ->
        meck:reset(oz_worker_rpc),
        ?assertEqual(ok, change_message(Change)),
        ?assertEqual([[?ROOT, ?MESSAGE_ID, Change]], calls_of(oz_worker_rpc, update_gui_message))
    end, [#{<<"enabled">> => false}, #{<<"body">> => <<"New">>}, #{}]).


%% How the request fails isn't checked: the step doesn't expect the worker
%% to refuse.
gui_message_that_the_worker_does_not_give_fails_the_request() ->
    in_cluster(onezone),
    meck:expect(oz_worker_rpc, get_gui_message_as_map, fun(_Id) -> ?ERROR_NOT_FOUND end),
    ?assertMatch({error, _}, middleware_test_utils:get(?MESSAGE_PATH, member())).


gui_message_that_the_worker_does_not_take_fails_the_request() ->
    in_cluster(onezone),
    meck:expect(oz_worker_rpc, update_gui_message, fun(_Auth, _Id, _Diff) ->
        ?ERR_FORBIDDEN
    end),
    ?assertMatch({error, _}, change_message(#{<<"enabled">> => false})).


%% A context of the Onezone without its name or the host of its master isn't
%% tested: what stands under those keys then isn't what the API's description
%% names.
configuration_of_the_onezone_is_returned() ->
    in_cluster(onezone),
    ?assertEqual(
        #{
            <<"cluster">> => #{
                <<"master">> => <<"host1">>,
                <<"hosts">> => [<<"host1">>, <<"host2">>, <<"host3">>],
                <<"databases">> => #{<<"hosts">> => [<<"host3">>]},
                <<"managers">> => #{
                    <<"mainHost">> => <<"host3">>, <<"hosts">> => [<<"host2">>, <<"host3">>]
                },
                <<"workers">> => #{<<"hosts">> => [<<"host1">>, <<"host2">>]}
            },
            <<"onezone">> => #{
                <<"name">> => ?ZONE_NAME, <<"domainName">> => ?ZONE_DOMAIN, <<"configured">> => true
            }
        },
        configuration()
    ).


configuration_tells_that_the_deployment_is_not_finished() ->
    in_cluster(onezone),
    markers_set([?PROGRESS_CLUSTER]),
    ?assertEqual(
        #{<<"name">> => ?ZONE_NAME, <<"domainName">> => ?ZONE_DOMAIN, <<"configured">> => false},
        maps:get(<<"onezone">>, configuration())
    ).


%% Each service gets a node that no other has, and another number of nodes,
%% so that hosts given to a wrong service show; one node hosts two services.
%% Whether a deployment may start while another runs isn't tested.
deployment_is_started_with_the_whole_configuration() ->
    in_cluster(onezone),
    cluster_is_not_deployed(),
    task_is_started(),
    ?assertEqual(
        ?TASK_STARTED,
        deploy(#{
            <<"cluster">> => #{
                <<"domainName">> => <<"example.com">>,
                <<"nodes">> => ?FIVE_NODES,
                <<"databases">> => #{
                    <<"nodes">> => [<<"n1">>], <<"serverQuota">> => 4096, <<"bucketQuota">> => 1024
                },
                <<"managers">> => #{
                    <<"mainNode">> => <<"n3">>, <<"nodes">> => [<<"n2">>, <<"n3">>]
                },
                <<"workers">> => #{<<"nodes">> => [<<"n5">>, <<"n4">>, <<"n2">>]}
            },
            <<"onezone">> => #{
                <<"name">> => ?ZONE_NAME,
                <<"domainName">> => ?ZONE_DOMAIN,
                <<"letsEncryptEnabled">> => true,
                <<"builtInDnsServer">> => false,
                <<"policies">> => every_policy(),
                <<"users">> => [#{
                    <<"username">> => <<"admin1">>, <<"password">> => <<"password1">>,
                    <<"groups">> => [<<"admins">>]
                }]
            },
            <<"onepanel">> => #{<<"interactiveDeployment">> => false, <<"guiDebugMode">> => true}
        })
    ),
    Databases = ["node1.example.com"],
    Managers = ["node2.example.com", "node3.example.com"],
    Workers = ["node5.example.com", "node4.example.com", "node2.example.com"],
    Everyone = [
        "node1.example.com", "node2.example.com", "node3.example.com", "node4.example.com",
        "node5.example.com"
    ],
    ?assertEqual(
        [?SERVICE_OZ, deploy, #{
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
                ?SERVICE_OZW => #{
                    hosts => Workers, db_hosts => Databases, cm_hosts => Managers,
                    main_cm_host => "node3.example.com",
                    cluster_ips => #{
                        "node1.example.com" => <<"10.0.0.1">>,
                        "node4.example.com" => <<"10.0.0.4">>
                    },
                    onezone_name => ?ZONE_NAME,
                    onezone_domain => ?ZONE_DOMAIN,
                    onezone_users => [#{
                        username => <<"admin1">>, password => <<"password1">>,
                        groups => [<<"admins">>]
                    }],
                    gui_debug_mode => true,
                    policies => #{
                        oneprovider_registration => <<"restricted">>,
                        subdomain_delegation => true,
                        gui_package_verification => false,
                        harvester_gui_package_verification => true
                    }
                },
                ?SERVICE_LE => #{hosts => Everyone, letsencrypt_enabled => true}
            },
            onezone => #{
                name => ?ZONE_NAME, domain => ?ZONE_DOMAIN,
                dns_check_config => #{built_in_dns_server => false}
            }
        }],
        started_action()
    ).


deployment_of_the_least_configuration_gets_the_defaults() ->
    in_cluster(onezone),
    cluster_is_not_deployed(),
    task_is_started(),
    ?assertEqual(?TASK_STARTED, deploy(?LEAST_DEPLOYMENT)),
    ?assertEqual(
        [?SERVICE_OZ, deploy, #{
            cluster => #{
                ?SERVICE_PANEL => #{hosts => ["node1"], interactive_deployment => true},
                ?SERVICE_CB => #{hosts => ["node1"]},
                ?SERVICE_CM => #{main_host => "node1", hosts => ["node1"], worker_num => 1},
                ?SERVICE_OZW => #{
                    hosts => ["node1"], db_hosts => ["node1"], cm_hosts => ["node1"],
                    main_cm_host => "node1", cluster_ips => #{"node1" => <<"10.0.0.1">>},
                    onezone_name => ?ZONE_NAME, onezone_domain => ?ZONE_DOMAIN,
                    onezone_users => []
                },
                ?SERVICE_LE => #{hosts => ["node1"]}
            },
            onezone => #{name => ?ZONE_NAME, domain => ?ZONE_DOMAIN}
        }],
        started_action()
    ).


%% The whole configuration above gives the delegation of subdomains and the
%% verification of the harvesters' GUI one value; here they differ, so that
%% each pair of the three flags differs in one of the two deployments.
deployment_passes_each_policy_on_under_its_own_name() ->
    in_cluster(onezone),
    cluster_is_not_deployed(),
    task_is_started(),
    ?assertEqual(?TASK_STARTED, deploy(?LEAST_DEPLOYMENT#{
        <<"onezone">> => #{
            <<"name">> => ?ZONE_NAME,
            <<"domainName">> => ?ZONE_DOMAIN,
            <<"policies">> => #{
                <<"oneproviderRegistration">> => <<"open">>,
                <<"subdomainDelegation">> => false,
                <<"guiPackageVerification">> => false,
                <<"harvesterGuiPackageVerification">> => true
            }
        }
    })),
    [?SERVICE_OZ, deploy, #{cluster := #{?SERVICE_OZW := WorkerCtx}}] = started_action(),
    ?assertEqual(
        #{
            oneprovider_registration => <<"open">>,
            subdomain_delegation => false,
            gui_package_verification => false,
            harvester_gui_package_verification => true
        },
        maps:get(policies, WorkerCtx)
    ).


deployment_with_an_unknown_node_is_refused() ->
    in_cluster(onezone),
    cluster_is_not_deployed(),
    task_is_started(),
    ?assertEqual(
        ?ERR_BAD_VALUE_LIST_NOT_ALLOWED(<<"cluster.workers.nodes">>, [<<"n1">>, <<"n2">>]),
        deploy(?LEAST_DEPLOYMENT#{<<"cluster">> => ?LEAST_CLUSTER#{
            <<"workers">> => #{<<"nodes">> => [<<"n1">>, <<"n3">>]}
        }})
    ).


deployed_onezone_is_not_deployed_again() ->
    in_cluster(onezone),
    task_is_started(),
    ?assertEqual(?ERROR_ALREADY_EXISTS, deploy(?LEAST_DEPLOYMENT)).


deployment_without_the_onezone_is_refused() ->
    in_cluster(onezone),
    cluster_is_not_deployed(),
    task_is_started(),
    ?assertEqual(
        ?ERR_MISSING_REQUIRED_VALUE(<<"onezone">>), deploy(#{<<"cluster">> => ?LEAST_CLUSTER})
    ).


%% The panel asks the Onezone that the provider is registered in, with the
%% certificates of the panel as the trusted ones, and takes three things of
%% the answer. A request of a registered provider that carries a token isn't
%% tested: the panel then asks the Onezone of the token, and the API's
%% description names the Onezone of the registration.
onezone_of_a_registered_provider_is_described() ->
    ?assertEqual(?ZONE_INFO, zone_info()),
    ?assertEqual(
        [[?CONFIGURATION_URL, #{}, <<>>, [{ssl_options, [{cacerts, ?CA_CERTS}]}]]],
        calls_of(http_client, get)
    ),
    ?assertEqual(
        [[{resolver, ?PANEL_NODES, ?CA_CERTS}, ?ONEPROVIDER, ?PROVIDER_VERSION, ?ONEZONE]],
        calls_of(compatibility, get_compatible_versions)
    ).


onezone_is_compatible_when_it_lists_the_version_of_the_provider() ->
    registry_lists_as_compatible([<<"24.0">>]),
    onezone_tells(?CONFIGURATION_OF_ONEZONE#{
        <<"compatibleOneproviderVersions">> => [<<"24.0">>, ?PROVIDER_VERSION]
    }),
    ?assertEqual(?ZONE_INFO, zone_info()).


onezone_is_not_compatible_when_neither_lists_the_other() ->
    registry_lists_as_compatible([<<"24.0">>]),
    ?assertEqual(?ZONE_INFO#{<<"compatible">> => false}, zone_info()).


%% The Onezone is the one that the provider is registered in.
newer_registry_of_the_onezone_is_taken() ->
    onezone_tells(?CONFIGURATION_OF_ONEZONE#{
        <<"compatibilityRegistryRevision">> => ?LOCAL_REVISION + 1
    }),
    ?assertEqual(?ZONE_INFO, zone_info()),
    ?assertEqual(
        [[{resolver, ?PANEL_NODES, ?CA_CERTS}, [?REGISTRY_URL]]],
        calls_of(compatibility, check_for_updates)
    ).


registry_of_the_onezone_that_is_not_newer_is_left() ->
    ?assertEqual(?ZONE_INFO, zone_info()),
    ?assertEqual([], calls_of(compatibility, check_for_updates)).


registry_of_the_onezone_is_taken_when_the_panel_reads_none() ->
    meck:expect(compatibility, peek_current_registry_revision, fun(_Resolver) ->
        {error, cannot_parse_registry}
    end),
    ?assertEqual(?ZONE_INFO, zone_info()),
    ?assertEqual(
        [[{resolver, ?PANEL_NODES, ?CA_CERTS}, [?REGISTRY_URL]]],
        calls_of(compatibility, check_for_updates)
    ).


%% The panel logs a warning then, which stays out of the tests' output.
onezone_that_tells_no_revision_of_its_registry_is_described() ->
    onezone_tells(maps:remove(<<"compatibilityRegistryRevision">>, ?CONFIGURATION_OF_ONEZONE)),
    ?assertEqual(?ZONE_INFO, without_logging(fun zone_info/0)),
    ?assertEqual([], calls_of(compatibility, check_for_updates)).


onezone_that_does_not_answer_is_described_as_offline() ->
    lists:foreach(fun(Answer) ->
        meck:expect(http_client, get, fun(_Url, _Headers, _Body, _Opts) -> Answer end),
        ?assertEqual(#{<<"domain">> => ?ZONE_DOMAIN, <<"online">> => false}, zone_info())
    end, [{error, econnrefused}, {ok, ?HTTP_503_SERVICE_UNAVAILABLE, #{}, <<>>}]).


%% The registry of that Onezone is as new as the panel's: whether the panel
%% may take the registry of a Onezone that the provider isn't registered in
%% isn't tested.
unregistered_provider_asks_the_onezone_of_its_token() ->
    provider_is_not_registered(),
    Token = registration_token(<<"another-zone.example.com">>),
    ?assertEqual(
        ?ZONE_INFO#{<<"domain">> => <<"another-zone.example.com">>},
        json_body(middleware_test_utils:request('GET', ?ZONE_INFO_PATH, member(), #{
            <<"token">> => Token
        }))
    ),
    ?assertMatch(
        [[<<"https://another-zone.example.com/api/v3/onezone/configuration">> | _]],
        calls_of(http_client, get)
    ).


unregistered_provider_needs_a_token() ->
    provider_is_not_registered(),
    ?assertEqual(
        ?ERR_MISSING_REQUIRED_VALUE(<<"token">>),
        middleware_test_utils:get(?ZONE_INFO_PATH, member())
    ).


token_that_cannot_be_read_is_refused() ->
    provider_is_not_registered(),
    ?assertMatch(
        ?ERR_BAD_VALUE_TOKEN(<<"token">>, _),
        middleware_test_utils:request('GET', ?ZONE_INFO_PATH, member(), #{
            <<"token">> => <<"not a token">>
        })
    ).


%% @private
unknown_gui_message_is_not_found() ->
    [{title("unknown message", Endpoint), fun() ->
        in_cluster(onezone),
        meck:expect(oz_worker_rpc, gui_message_exists, fun(_Id) -> false end),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:request(Method, Path, member())),
        ?assertEqual([{gui_message_exists, [?MESSAGE_ID]}], calls(oz_worker_rpc))
    end} || Endpoint = {Method, Path} <- ?MESSAGE_ENDPOINTS].


%% @private
gui_messages_need_the_deployment_finished() ->
    [{title("deployment not finished", Endpoint), fun() ->
        in_cluster(onezone),
        markers_set([?PROGRESS_CLUSTER]),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:request(Method, Path, member())),
        ?assertEqual([], calls(oz_worker_rpc))
    end} || Endpoint = {Method, Path} <- ?MESSAGE_ENDPOINTS].


%% @private
gui_messages_need_a_host_of_the_worker() ->
    [{title("no host of the worker", Endpoint), fun() ->
        in_cluster(onezone),
        services_are(maps:remove(?SERVICE_OZW, ?SERVICES)),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:request(Method, Path, member())),
        ?assertEqual([], calls(oz_worker_rpc))
    end} || Endpoint = {Method, Path} <- ?MESSAGE_ENDPOINTS].


%% @private
cluster_must_be_deployed() ->
    [{title("cluster not deployed", Endpoint), fun() ->
        in_cluster(onezone),
        cluster_is_not_deployed(),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:request(Method, Path, member()))
    end} || Endpoint = {Method, Path} <- [{'GET', ?CONFIGURATION_PATH} | ?POLICIES_ENDPOINTS]].


%% @private
worker_of_the_onezone_must_be_healthy() ->
    [{title("oz-worker down", Endpoint), fun() ->
        in_cluster(onezone),
        meck:expect(service, is_healthy, fun(?SERVICE_OZW) -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- ?POLICIES_ENDPOINTS ++ ?MESSAGE_ENDPOINTS].


%% @private
other_services_of_the_onezone_must_be_healthy() ->
    [{title("another service down", Endpoint), fun() ->
        in_cluster(onezone),
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- ?POLICIES_ENDPOINTS ++ ?MESSAGE_ENDPOINTS].


configuration_is_returned_while_the_services_are_down() ->
    in_cluster(onezone),
    services_are_down(),
    ?assertMatch(#{<<"cluster">> := _}, configuration()).


deployment_is_started_while_the_services_are_down() ->
    in_cluster(onezone),
    cluster_is_not_deployed(),
    task_is_started(),
    services_are_down(),
    ?assertEqual(?TASK_STARTED, deploy(?LEAST_DEPLOYMENT)).


onezone_is_described_while_the_services_are_down() ->
    services_are_down(),
    ?assertEqual(?ZONE_INFO, zone_info()).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    node_cache:init(),
    middleware_test_utils:setup(handlers()),
    meck:new(?MOCKED_WITH_PASSTHROUGH, [passthrough, no_link]),
    meck:new(?MOCKED_WHOLE, [no_link]).


%% @private
teardown(State) ->
    middleware_test_utils:teardown(State),
    node_cache:destroy().


%% @private
%% Before each test the panel is "host1" of a deployed cluster (of a
%% Onezone, once a test changes the cluster type; of a Oneprovider that is
%% registered, otherwise). The worker of the Onezone has its policies and one
%% GUI message, and takes every change. The Onezone tells its configuration
%% to who asks, with a compatibility registry as new as the panel's, which
%% lists the Onezone's version as compatible with the provider's.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset(?MOCKED_WITH_PASSTHROUGH ++ ?MOCKED_WHOLE),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end)
    end, Handlers),
    meck:expect(service, apply_sync, fun(_, _, _) -> error(action_not_announced) end),
    meck:expect(service, apply_async, fun(_, _, _) -> error(action_not_announced) end),
    run_steps_in_place_of_the_executor(),

    onepanel_env:set(onezone_configuration_urn, "/api/v3/onezone/configuration"),
    onepanel_env:set(onezone_compatibility_registry_urn, "/compatibility.json"),
    onepanel_env:set(cacerts_dir, ?CACERTS_DIR),
    % a step's record reads it for a default of its own
    onepanel_env:set(service_step_retry_delay, 0),

    services_are(?SERVICES),
    markers_set([?PROGRESS_CLUSTER, ?PROGRESS_READY]),
    meck:expect(hosts, self, fun() -> "host1" end),
    meck:expect(nodes, local, fun(?SERVICE_OZW) -> ?WORKER_NODE end),
    meck:expect(onepanel_db, get_nodes, fun() -> ?PANEL_NODES end),
    meck:expect(service_oz_worker, get_details, fun(_Ctx) ->
        #{name => ?ZONE_NAME, domain => ?ZONE_DOMAIN}
    end),
    worker_has_policies(#{
        provider_registration_policy => open,
        subdomain_delegation_supported => false,
        gui_package_verification => true,
        harvester_gui_package_verification => true
    }),
    meck:expect(onepanel_env, write, fun(_Keys, _Value, _Service) -> ok end),
    meck:expect(onepanel_env, set_remote, fun(_Node, _Variable, _Value, _App) -> ok end),
    meck:expect(oz_worker_rpc, gui_message_exists, fun(_Id) -> true end),
    meck:expect(oz_worker_rpc, get_gui_message_as_map, fun(_Id) ->
        {ok, ?MESSAGE_OF_THE_WORKER}
    end),
    meck:expect(oz_worker_rpc, update_gui_message, fun(_Auth, _Id, _Diff) -> ok end),

    meck:expect(service_oneprovider, is_registered, fun() -> true end),
    meck:expect(service_oneprovider, get_oz_domain, fun() -> binary_to_list(?ZONE_DOMAIN) end),
    meck:expect(service_op_worker, get_version, fun() -> ?PROVIDER_VERSION end),
    meck:expect(cert_utils, load_ders_in_dir, fun(?CACERTS_DIR) -> ?CA_CERTS end),
    onezone_tells(?CONFIGURATION_OF_ONEZONE),
    meck:expect(compatibility, build_resolver, fun(Nodes, CaCerts) ->
        {resolver, Nodes, CaCerts}
    end),
    meck:expect(compatibility, peek_current_registry_revision, fun(_Resolver) ->
        {ok, ?LOCAL_REVISION}
    end),
    meck:expect(compatibility, check_for_updates, fun(_Resolver, _Mirrors) -> ok end),
    registry_lists_as_compatible([?ZONE_VERSION]).


%% @private
%% Makes the four actions of one step run their step function at once:
%% reading and changing the policies and a GUI message. The executor
%% delivers the failure of a step in its own way, so of a request that a
%% step fails the tests check only that it fails.
run_steps_in_place_of_the_executor() ->
    meck:expect(middleware_handler_utils, service_call, fun(?SERVICE_OZW, get_policies) ->
        {ok, service_oz_worker:get_policies()}
    end),
    meck:expect(middleware_handler_utils, service_call, fun
        (?SERVICE_OZ, get_gui_message, Ctx) ->
            step(fun() -> {ok, service_onezone:get_gui_message(Ctx)} end)
    end),
    meck:expect(middleware_handler_utils, service_exec, fun
        (?SERVICE_OZW, set_policies, Ctx) ->
            service_oz_worker:set_policies(Ctx);
        (?SERVICE_OZ, update_gui_message, Ctx) ->
            case step(fun() -> service_onezone:update_gui_message(Ctx) end) of
                {error, _} = Error -> throw(Error);
                ok -> ok
            end
    end).


%% @private
%% Runs a step as the executor would: an error that the step throws, or that
%% it fails to match as a success, is the failure of its action.
step(Step) ->
    try
        Step()
    catch
        throw:{error, _} = Error -> Error;
        error:{badmatch, {error, _} = Error} -> Error
    end.


%% @private
in_cluster(ClusterType) ->
    onepanel_env:set(cluster_type, ClusterType).


%% @private
%% Makes the store of services hold the given ones: the hosts and the
%% context of each, by its name.
services_are(Services) ->
    meck:expect(service, get, fun(Name) ->
        case Services of
            #{Name := {Hosts, Ctx}} -> {ok, #service{name = Name, hosts = Hosts, ctx = Ctx}};
            #{} -> ?ONP_ERR_DOC_NOT_FOUND
        end
    end),
    meck:expect(service, exists, fun(Name) -> maps:is_key(Name, Services) end).


%% @private
services_are_down() ->
    meck:expect(service, is_healthy, fun(_Service) -> false end),
    meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end).


%% @private
markers_set(Markers) ->
    meck:expect(onepanel_deployment, is_set, fun(Marker) -> lists:member(Marker, Markers) end).


%% @private
cluster_is_not_deployed() ->
    markers_set([]).


%% @private
provider_is_not_registered() ->
    meck:expect(service_oneprovider, is_registered, fun() -> false end),
    meck:expect(service_oneprovider, get_oz_domain, fun() -> error(not_registered) end).


%% @private
%% Makes the worker of the Onezone hold the given values of its variables.
worker_has_policies(Variables) ->
    meck:expect(onepanel_env, get_remote, fun(_Node, Variable, _App) ->
        maps:get(Variable, Variables)
    end).


%% @private
onezone_tells(Configuration) ->
    meck:expect(http_client, get, fun(_Url, _Headers, _Body, _Opts) ->
        {ok, ?HTTP_200_OK, #{}, json_utils:encode(Configuration)}
    end).


%% @private
%% Makes the compatibility registry of the panel list the given versions of
%% Onezone as compatible with the provider's.
registry_lists_as_compatible(ZoneVersions) ->
    meck:expect(compatibility, get_compatible_versions, fun(_Resolver, _, _, _) ->
        {ok, ZoneVersions}
    end).


%% @private
%% A registration token as a Onezone of the given domain issues it.
registration_token(Domain) ->
    {ok, Serialized} = tokens:serialize(tokens:construct(#token{
        onezone_domain = Domain,
        id = <<"token1">>,
        subject = ?SUB(user, <<"user1">>),
        type = ?INVITE_TOKEN(?REGISTER_ONEPROVIDER, <<"user1">>),
        persistence = named
    }, <<"secret">>, [])),
    Serialized.


%% @private
%% Makes a request whose handling the panel logs, without the log's entry in
%% the tests' output.
without_logging(Request) ->
    #{level := Level} = logger:get_primary_config(),
    logger:set_primary_config(level, none),
    try
        Request()
    after
        logger:set_primary_config(level, Level)
    end.


%% @private
task_is_started() ->
    meck:expect(service, apply_async, fun(_Service, _Action, _Ctx) -> ?TASK_ID end).


%% @private
started_action() ->
    [meck:capture(first, service, apply_async, ['_', '_', '_'], N) || N <- [1, 2, 3]].


%% @private
%% A member of the cluster with every privilege of a cluster: which of them
%% an endpoint asks for is the matter of the table of who may call it.
member() ->
    ?MEMBER_CLIENT(privileges:cluster_admin()).


%% @private
every_policy() ->
    maps:from_list([{Key, Given} || {Key, _Variable, Given, _Written} <- ?POLICIES]).


%% @private
%% Asks for a deployment. The handler logs the request it got, which stays
%% out of the tests' output.
deploy(Configuration) ->
    without_logging(fun() ->
        middleware_test_utils:post(?CONFIGURATION_PATH, member(), Configuration)
    end).


%% @private
configuration() ->
    json_body(middleware_test_utils:get(?CONFIGURATION_PATH, member())).


%% @private
change_policies(Change) ->
    middleware_test_utils:patch(?POLICIES_PATH, member(), Change).


%% @private
change_message(Change) ->
    middleware_test_utils:patch(?MESSAGE_PATH, member(), Change).


%% @private
zone_info() ->
    json_body(middleware_test_utils:get(?ZONE_INFO_PATH, member())).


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
%% The body of a successful answer as its client reads it.
json_body({ok, #rest_resp{code = ?HTTP_200_OK, body = Body}}) ->
    json_utils:decode(json_utils:encode(Body)).


%% @private
handlers() ->
    lists:usort([middleware_test_utils:handler_of(RestReq)
        || {_Route, RestReq = #rest_req{b_gri = #b_gri{type = onp_zone}}}
            <- middleware_test_utils:routes()]).


%% @private
title(What, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [What, Method, Path])).
