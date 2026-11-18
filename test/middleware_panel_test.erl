%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of the panel itself (its configuration,
%%% cookie, health, emergency passphrase, invite tokens, deployment progress,
%%% tasks, DNS check and web certificate), down to the mocked service
%%% executor, the mocked store of the panel and the mocked services: the
%%% handlers' process/1 and the panel's code under it run.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_panel_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include("deployment_progress.hrl").
-include("modules/errors.hrl").
-include("modules/kv_keys.hrl").
-include("modules/onepanel_dns.hrl").
-include("service.hrl").

-define(CLUSTER_TYPES, [oneprovider, onezone]).

%% A test that in_each_cluster/1 runs, with its name for the title.
-define(TEST(Name), {??Name, fun Name/0}).

-define(MEMBER, ?MEMBER_CLIENT([])).
-define(ADMIN, ?MEMBER_CLIENT([?CLUSTER_UPDATE])).

-define(MOCKED_MODULES, [
    authorization_nonce, hosts, nodes, onepanel, onepanel_deployment, onepanel_kv, onepanel_rpc,
    service_oneprovider, service_ones3, service_oz_worker
]).

-define(PANEL_NODES, ['onepanel@host1', 'onepanel@host2']).
-define(LISTENERS, [http_listener, https_listener]).

-define(VERSION, <<"25.2">>).
-define(BUILD, <<"build1">>).
-define(PROVIDER_ID, <<"provider1">>).
-define(PROVIDER_NAME, <<"Provider">>).
-define(PROVIDER_DOMAIN, <<"provider.example.com">>).
-define(ZONE_NAME, <<"Zone">>).
-define(ZONE_DOMAIN, <<"zone.example.com">>).
-define(ONES3_DOMAIN, <<"s3.provider.example.com">>).
-define(ONES3_PORT, 8443).

%% What every cluster tells about itself, and what a Oneprovider adds when it
%% can't tell more.
-define(COMMON_CONFIGURATION, #{
    <<"version">> => ?VERSION, <<"build">> => ?BUILD, <<"deployed">> => true
}).
-define(CONFIGURATION_WITHOUT_ONES3, #{
    <<"oneS3Enabled">> => false, <<"oneS3Port">> => null, <<"oneS3Domain">> => null
}).

-define(PASSPHRASE, <<"passphrase of the panel">>).
-define(NEW_PASSPHRASE, <<"another passphrase">>).
-define(SHORT_PASSPHRASE, <<"short">>).
-define(PASSPHRASE_PATH, <<"/emergency_passphrase">>).
%% Where setup/0 keeps the hash of ?PASSPHRASE, computed once.
-define(PASSPHRASE_HASH_KEY, {?MODULE, passphrase_hash}).

-define(NONCE, <<"nonce1">>).

%% The markers of the deployment's progress that both cluster types have, by
%% their names in the API.
-define(MARKERS, [
    {<<"clusterNodes">>, ?PROGRESS_CLUSTER},
    {<<"clusterIps">>, ?PROGRESS_CLUSTER_IPS},
    {<<"webCertificate">>, ?PROGRESS_LETSENCRYPT_CONFIG},
    {<<"dnsCheck">>, ?DNS_CHECK_ACKNOWLEDGED}
]).
-define(ALL_MARKERS, [?PROGRESS_READY, ?PROGRESS_STORAGE_SETUP | [M || {_, M} <- ?MARKERS]]).

-define(TASK_ID, <<"task1">>).
-define(TASK_PATH, <<"/tasks/task1">>).

-define(DNS_CHECK_RESULT, #{
    timestamp => 1700000000,
    domain => #dns_check{
        summary = ok, expected = [{10, 0, 0, 1}], got = [{10, 0, 0, 1}],
        bind_records = [<<"example.com. IN A 10.0.0.1">>]
    },
    dnsZone => #dns_check{
        summary = unresolvable, expected = ["ns1.example.com"], got = [],
        bind_records = [<<"example.com. IN NS ns1.example.com">>]
    }
}).
-define(DNS_CHECK_JSON, #{
    <<"timestamp">> => <<"2023-11-14T22:13:20Z">>,
    <<"domain">> => #{
        <<"summary">> => <<"ok">>,
        <<"expected">> => [<<"10.0.0.1">>], <<"got">> => [<<"10.0.0.1">>],
        <<"recommended">> => [<<"example.com. IN A 10.0.0.1">>]
    },
    <<"dnsZone">> => #{
        <<"summary">> => <<"unresolvable">>,
        <<"expected">> => [<<"ns1.example.com">>], <<"got">> => [],
        <<"recommended">> => [<<"example.com. IN NS ns1.example.com">>]
    }
}).
-define(DNS_CONFIGURATION, #{
    builtInDnsServer => true, dnsCheckAcknowledged => false, dnsServers => [<<"8.8.8.8">>]
}).
-define(DNS_CONFIGURATION_PATH, <<"/dns_check/configuration">>).

-define(WEB_CERT, #{
    letsEncrypt => true, domain => <<"panel.example.com">>, status => valid,
    lastRenewalFailure => null
}).


%%%===================================================================
%%% Tests
%%%===================================================================


panel_test_() ->
    {setup, fun setup/0, fun teardown/1, {foreach, fun reset/0,
        [
            fun configuration_of_a_oneprovider_is_returned_to_anyone/0,
            fun configuration_tells_about_the_ones3_of_a_oneprovider/0,
            fun configuration_of_an_unregistered_oneprovider_has_no_details/0,
            fun configuration_of_a_oneprovider_without_its_worker_has_the_domain_of_the_zone/0,
            fun configuration_is_returned_when_reading_it_fails/0,
            fun configuration_of_a_onezone_is_returned_to_anyone/0,
            fun configuration_of_a_onezone_without_its_worker_has_no_details/0,
            fun progress_of_a_oneprovider_tells_whether_it_is_registered/0,
            fun progress_of_a_oneprovider_has_the_marker_of_its_storages/0,
            fun progress_of_a_onezone_has_the_common_markers_only/0
        ]
        ++ in_each_cluster([
            ?TEST(configuration_tells_that_the_cluster_is_not_deployed),
            ?TEST(cookie_of_the_node_is_returned),
            ?TEST(panel_is_healthy_when_every_node_serves_both_listeners),
            ?TEST(passphrase_status_is_returned_to_anyone),
            ?TEST(guest_sets_the_first_passphrase),
            ?TEST(guest_does_not_change_a_passphrase_that_is_set),
            ?TEST(members_and_peers_never_set_the_passphrase),
            ?TEST(root_changes_the_passphrase_with_the_current_one),
            ?TEST(root_needs_the_current_passphrase),
            ?TEST(wrong_current_passphrase_is_refused),
            ?TEST(too_short_passphrase_is_refused),
            ?TEST(invite_token_carries_a_nonce_and_the_host_that_issued_it),
            ?TEST(progress_markers_are_set_and_unset),
            ?TEST(only_the_markers_given_are_changed),
            ?TEST(markers_that_are_not_modifiable_are_left_alone),
            ?TEST(dns_check_is_returned_as_json),
            ?TEST(dns_check_is_forced_on_request),
            ?TEST(dns_is_not_checked_before_the_cluster_is_deployed),
            ?TEST(failed_dns_check_is_reported_with_its_host),
            ?TEST(dns_check_configuration_is_returned),
            ?TEST(dns_check_configuration_is_changed),
            ?TEST(only_the_dns_settings_given_are_changed),
            ?TEST(web_certificate_is_described),
            ?TEST(web_certificate_is_not_described_without_its_service),
            ?TEST(lets_encrypt_is_switched),
            ?TEST(switching_lets_encrypt_needs_the_services_healthy),
            ?TEST(unknown_task_is_not_found),
            ?TEST(finished_task_lists_its_steps),
            ?TEST(running_task_lists_the_steps_done),
            ?TEST(failed_task_tells_its_error),
            ?TEST(task_tells_the_error_of_the_client_before_that_of_the_server),
            ?TEST(action_failed_before_its_first_step_tells_its_error),
            ?TEST(task_gone_before_it_is_read_is_not_found),
            ?TEST(test_image_is_a_png_of_one_pixel)
        ])
        ++ panel_is_not_healthy_when_a_listener_fails()
        ++ progress_tells_each_marker_apart()
        ++ every_other_endpoint_is_served_while_the_services_are_down()
    }}.


configuration_of_a_oneprovider_is_returned_to_anyone() ->
    ?assertEqual(
        maps:merge(?COMMON_CONFIGURATION, ?CONFIGURATION_WITHOUT_ONES3#{
            <<"serviceType">> => <<"oneprovider">>,
            <<"clusterId">> => ?PROVIDER_ID,
            <<"isRegistered">> => true,
            <<"providerId">> => ?PROVIDER_ID,
            <<"providerName">> => ?PROVIDER_NAME,
            <<"providerDomain">> => ?PROVIDER_DOMAIN,
            <<"zoneDomain">> => ?ZONE_DOMAIN
        }),
        configuration()
    ).


configuration_tells_about_the_ones3_of_a_oneprovider() ->
    meck:expect(service_ones3, exists, fun() -> true end),
    meck:expect(service_ones3, get_port, fun() -> ?ONES3_PORT end),
    meck:expect(service_ones3, get_domain, fun() -> ?ONES3_DOMAIN end),
    ?assertEqual(
        #{
            <<"oneS3Enabled">> => true,
            <<"oneS3Port">> => ?ONES3_PORT,
            <<"oneS3Domain">> => ?ONES3_DOMAIN
        },
        maps:with(maps:keys(?CONFIGURATION_WITHOUT_ONES3), configuration())
    ).


%% The keys about OneS3 aren't asserted: the API's description requires them,
%% the panel leaves them out.
configuration_of_an_unregistered_oneprovider_has_no_details() ->
    meck:expect(service_oneprovider, is_registered, fun() -> false end),
    meck:expect(service_oneprovider, get_id, fun() -> error(not_registered) end),
    ?assertEqual(
        ?COMMON_CONFIGURATION#{
            <<"serviceType">> => <<"oneprovider">>,
            <<"clusterId">> => null,
            <<"isRegistered">> => false,
            <<"providerId">> => null,
            <<"providerName">> => null,
            <<"providerDomain">> => null,
            <<"zoneDomain">> => null
        },
        maps:without(maps:keys(?CONFIGURATION_WITHOUT_ONES3), configuration())
    ).


configuration_of_a_oneprovider_without_its_worker_has_the_domain_of_the_zone() ->
    meck:expect(service_oneprovider, get_details, fun() -> error(worker_down) end),
    ?assertEqual(
        maps:merge(?COMMON_CONFIGURATION, ?CONFIGURATION_WITHOUT_ONES3#{
            <<"serviceType">> => <<"oneprovider">>,
            <<"clusterId">> => ?PROVIDER_ID,
            <<"isRegistered">> => true,
            <<"providerId">> => null,
            <<"providerName">> => null,
            <<"providerDomain">> => null,
            <<"zoneDomain">> => ?ZONE_DOMAIN
        }),
        configuration()
    ).


%% Only what every cluster tells is asserted: the API's description requires
%% the type of the service too, which the panel leaves out then.
configuration_is_returned_when_reading_it_fails() ->
    meck:expect(service_oneprovider, is_registered, fun() -> error(crashed) end),
    ?assertEqual(
        ?COMMON_CONFIGURATION,
        maps:with(maps:keys(?COMMON_CONFIGURATION), configuration())
    ).


configuration_of_a_onezone_is_returned_to_anyone() ->
    in_cluster(onezone),
    ?assertEqual(
        ?COMMON_CONFIGURATION#{
            <<"serviceType">> => <<"onezone">>,
            <<"clusterId">> => <<"onezone">>,
            <<"zoneName">> => ?ZONE_NAME,
            <<"zoneDomain">> => ?ZONE_DOMAIN
        },
        configuration()
    ).


configuration_of_a_onezone_without_its_worker_has_no_details() ->
    in_cluster(onezone),
    meck:expect(service_oz_worker, get_details, fun(_Ctx) -> error(worker_down) end),
    ?assertEqual(
        ?COMMON_CONFIGURATION#{
            <<"serviceType">> => <<"onezone">>,
            <<"clusterId">> => <<"onezone">>,
            <<"zoneName">> => null,
            <<"zoneDomain">> => null
        },
        configuration()
    ).


configuration_tells_that_the_cluster_is_not_deployed() ->
    markers_set(?ALL_MARKERS -- [?PROGRESS_READY]),
    ?assertEqual(false, maps:get(<<"deployed">>, configuration())).


cookie_of_the_node_is_returned() ->
    Cookie = atom_to_binary(erlang:get_cookie(), utf8),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Cookie}},
        middleware_test_utils:get(<<"/cookie">>, ?PEER_CLIENT)
    ).


panel_is_healthy_when_every_node_serves_both_listeners() ->
    ?assertEqual(
        #{<<"status">> => <<"healthy">>},
        json_body(middleware_test_utils:get(<<"/health">>, ?GUEST_CLIENT))
    ),
    ?assertEqual(?LISTENERS, lists:sort(listeners_checked())).


%% @private
panel_is_not_healthy_when_a_listener_fails() ->
    [{title("not healthy without", Listener), fun() ->
        meck:expect(onepanel_rpc, call_all, fun
            (?PANEL_NODES, Checked, healthcheck, []) when Checked == Listener ->
                throw(server_not_responding);
            (?PANEL_NODES, _Checked, healthcheck, []) ->
                [{Node, ok} || Node <- ?PANEL_NODES]
        end),
        ?assertMatch(
            ?ERR_INTERNAL_SERVER_ERROR(_), middleware_test_utils:get(<<"/health">>, ?GUEST_CLIENT)
        )
    end} || Listener <- ?LISTENERS].


passphrase_status_is_returned_to_anyone() ->
    ?assertEqual(#{<<"isSet">> => true}, passphrase_status()),
    passphrase_is_not_set(),
    ?assertEqual(#{<<"isSet">> => false}, passphrase_status()).


guest_sets_the_first_passphrase() ->
    passphrase_is_not_set(),
    ?assertEqual(
        ok, set_passphrase(?GUEST_CLIENT, #{<<"newPassphrase">> => ?NEW_PASSPHRASE})
    ),
    ?assert(onedata_passwords:verify(?NEW_PASSPHRASE, stored_hash())).


guest_does_not_change_a_passphrase_that_is_set() ->
    ?assertEqual(
        ?ERR_UNAUTHORIZED(undefined),
        set_passphrase(?GUEST_CLIENT, #{
            <<"newPassphrase">> => ?NEW_PASSPHRASE, <<"currentPassphrase">> => ?PASSPHRASE
        })
    ),
    ?assertNot(is_passphrase_stored()).


members_and_peers_never_set_the_passphrase() ->
    Request = #{<<"newPassphrase">> => ?NEW_PASSPHRASE, <<"currentPassphrase">> => ?PASSPHRASE},
    lists:foreach(fun(Client) ->
        ?assertEqual(?ERR_FORBIDDEN, set_passphrase(Client, Request)),
        passphrase_is_not_set(),
        ?assertEqual(?ERR_FORBIDDEN, set_passphrase(Client, Request)),
        passphrase_is(?PASSPHRASE)
    end, [?MEMBER_CLIENT(privileges:cluster_admin()), ?PEER_CLIENT]),
    ?assertNot(is_passphrase_stored()).


root_changes_the_passphrase_with_the_current_one() ->
    ?assertEqual(
        ok,
        set_passphrase(?ROOT_CLIENT, #{
            <<"newPassphrase">> => ?NEW_PASSPHRASE, <<"currentPassphrase">> => ?PASSPHRASE
        })
    ),
    ?assert(onedata_passwords:verify(?NEW_PASSPHRASE, stored_hash())).


root_needs_the_current_passphrase() ->
    ?assertEqual(
        ?ERR_MISSING_REQUIRED_VALUE(<<"currentPassphrase">>),
        set_passphrase(?ROOT_CLIENT, #{<<"newPassphrase">> => ?NEW_PASSPHRASE})
    ),
    ?assertNot(is_passphrase_stored()).


wrong_current_passphrase_is_refused() ->
    ?assertEqual(
        ?ERR_UNAUTHORIZED(?ERR_BAD_BASIC_CREDENTIALS),
        set_passphrase(?ROOT_CLIENT, #{
            <<"newPassphrase">> => ?NEW_PASSPHRASE,
            <<"currentPassphrase">> => <<"not the passphrase">>
        })
    ),
    ?assertNot(is_passphrase_stored()).


too_short_passphrase_is_refused() ->
    ?assertEqual(
        ?ERR_BAD_VALUE_PASSWORD,
        set_passphrase(?ROOT_CLIENT, #{
            <<"newPassphrase">> => ?SHORT_PASSPHRASE, <<"currentPassphrase">> => ?PASSPHRASE
        })
    ),
    passphrase_is_not_set(),
    ?assertEqual(
        ?ERR_BAD_VALUE_PASSWORD,
        set_passphrase(?GUEST_CLIENT, #{<<"newPassphrase">> => ?SHORT_PASSPHRASE})
    ),
    ?assertNot(is_passphrase_stored()).


invite_token_carries_a_nonce_and_the_host_that_issued_it() ->
    {ok, #rest_resp{code = ?HTTP_200_OK, body = #{<<"inviteToken">> := Token}}} =
        middleware_test_utils:post(<<"/invite_tokens">>, ?ADMIN, #{}),
    [_Prefix, Payload] = binary:split(Token, <<":">>),
    ?assertEqual(
        #{<<"nonce">> => ?NONCE, <<"clusterHost">> => <<"host1">>},
        json_utils:decode(base64:decode(Payload))
    ).


%% @private
progress_tells_each_marker_apart() ->
    [{title(Name, ClusterType), fun() ->
        in_cluster(ClusterType),
        markers_set([Marker]),
        Progress = progress(),
        ?assertEqual([Name], [Key || {Key, _} <- ?MARKERS, maps:get(Key, Progress)])
    end} || ClusterType <- ?CLUSTER_TYPES, {Name, Marker} <- ?MARKERS].


progress_of_a_oneprovider_tells_whether_it_is_registered() ->
    ?assertEqual(true, maps:get(<<"isRegistered">>, progress())),
    meck:expect(service_oneprovider, is_registered, fun() -> false end),
    ?assertEqual(false, maps:get(<<"isRegistered">>, progress())).


%% The marker's name isn't asserted: the API's description says
%% "storageSetup", the panel answers "storagesSetup".
progress_of_a_oneprovider_has_the_marker_of_its_storages() ->
    KnownKeys = [<<"isRegistered">> | [Name || {Name, _} <- ?MARKERS]],
    markers_set([?PROGRESS_STORAGE_SETUP]),
    ?assertEqual([true], maps:values(maps:without(KnownKeys, progress()))),
    markers_set([]),
    ?assertEqual([false], maps:values(maps:without(KnownKeys, progress()))).


progress_of_a_onezone_has_the_common_markers_only() ->
    in_cluster(onezone),
    ?assertEqual(lists:sort([Name || {Name, _} <- ?MARKERS]), lists:sort(maps:keys(progress()))).


progress_markers_are_set_and_unset() ->
    ?assertEqual(
        ok,
        middleware_test_utils:patch(<<"/progress">>, ?ADMIN, #{
            <<"clusterIps">> => true, <<"webCertificate">> => false, <<"dnsCheck">> => true
        })
    ),
    ?assertEqual(
        {[?PROGRESS_CLUSTER_IPS, ?DNS_CHECK_ACKNOWLEDGED], [?PROGRESS_LETSENCRYPT_CONFIG]},
        {lists:sort(markers_changed(set_marker)), markers_changed(unset_marker)}
    ).


only_the_markers_given_are_changed() ->
    ?assertEqual(
        ok, middleware_test_utils:patch(<<"/progress">>, ?ADMIN, #{<<"dnsCheck">> => false})
    ),
    ?assertEqual(
        {[], [?DNS_CHECK_ACKNOWLEDGED]},
        {markers_changed(set_marker), markers_changed(unset_marker)}
    ).


markers_that_are_not_modifiable_are_left_alone() ->
    middleware_test_utils:patch(<<"/progress">>, ?ADMIN, #{
        <<"clusterNodes">> => false, <<"storagesSetup">> => false, <<"isRegistered">> => false
    }),
    ?assertEqual({[], []}, {markers_changed(set_marker), markers_changed(unset_marker)}).


dns_check_is_returned_as_json() ->
    executor_returns(step_done(worker(), dns_check, dns_check, get, ?DNS_CHECK_RESULT)),
    ?assertEqual(
        ?DNS_CHECK_JSON, json_body(middleware_test_utils:get(<<"/dns_check">>, ?MEMBER))
    ),
    ?assertEqual([worker(), dns_check, #{force_check => false}], executed_action()).


dns_check_is_forced_on_request() ->
    executor_returns(step_done(worker(), dns_check, dns_check, get, ?DNS_CHECK_RESULT)),
    ?assertMatch(
        {ok, #rest_resp{code = ?HTTP_200_OK}},
        middleware_test_utils:request(
            'GET', <<"/dns_check">>, ?MEMBER, #{<<"forceCheck">> => <<"true">>}
        )
    ),
    ?assertEqual([worker(), dns_check, #{force_check => true}], executed_action()).


dns_is_not_checked_before_the_cluster_is_deployed() ->
    markers_set(?ALL_MARKERS -- [?PROGRESS_CLUSTER]),
    ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:get(<<"/dns_check">>, ?MEMBER)),
    ?assertEqual(0, meck:num_calls(service, apply_sync, '_')).


failed_dns_check_is_reported_with_its_host() ->
    executor_returns(step_failed(worker(), dns_check, dns_check, get, ?ERROR_TIMEOUT)),
    ?assertEqual(
        ?ERR_ON_NODES(?ERROR_TIMEOUT, [<<"host1">>]),
        middleware_test_utils:get(<<"/dns_check">>, ?MEMBER)
    ).


dns_check_configuration_is_returned() ->
    executor_returns(step_done(
        worker(), get_dns_check_configuration, dns_check, get_configuration, ?DNS_CONFIGURATION
    )),
    ?assertEqual(
        #{
            <<"builtInDnsServer">> => true,
            <<"dnsCheckAcknowledged">> => false,
            <<"dnsServers">> => [<<"8.8.8.8">>]
        },
        json_body(middleware_test_utils:get(?DNS_CONFIGURATION_PATH, ?MEMBER))
    ),
    ?assertEqual([worker(), get_dns_check_configuration, #{}], executed_action()).


%% The built-in DNS server is switched in a Onezone only: the API's
%% description gives the setting to Onezone alone, and the panel of a
%% Oneprovider takes it too.
dns_check_configuration_is_changed() ->
    {Body, Ctx} = case onepanel_env:get_cluster_type() of
        onezone ->
            {#{<<"builtInDnsServer">> => false}, #{built_in_dns_server => false}};
        oneprovider ->
            {#{}, #{}}
    end,
    executor_returns(step_done(worker(), configure_dns_check, ok)),
    ?assertEqual(
        ok,
        middleware_test_utils:patch(?DNS_CONFIGURATION_PATH, ?ADMIN, Body#{
            <<"dnsServers">> => [<<"8.8.8.8">>, <<"8.8.4.4">>],
            <<"dnsCheckAcknowledged">> => true
        })
    ),
    ?assertEqual(
        [worker(), configure_dns_check, Ctx#{
            dns_servers => [{8, 8, 8, 8}, {8, 8, 4, 4}], dns_check_acknowledged => true
        }],
        executed_action()
    ).


only_the_dns_settings_given_are_changed() ->
    executor_returns(step_done(worker(), configure_dns_check, ok)),
    ?assertEqual(
        ok,
        middleware_test_utils:patch(?DNS_CONFIGURATION_PATH, ?ADMIN, #{
            <<"dnsCheckAcknowledged">> => false
        })
    ),
    ?assertEqual(
        [worker(), configure_dns_check, #{dns_check_acknowledged => false}], executed_action()
    ).


web_certificate_is_described() ->
    executor_returns(step_done(?SERVICE_LE, get_details, ?WEB_CERT)),
    ?assertEqual(
        #{
            <<"letsEncrypt">> => true,
            <<"domain">> => <<"panel.example.com">>,
            <<"status">> => <<"valid">>,
            <<"lastRenewalFailure">> => null
        },
        json_body(middleware_test_utils:get(<<"/web_cert">>, ?MEMBER))
    ),
    ?assertEqual([?SERVICE_LE, get_details, #{}], executed_action()).


web_certificate_is_not_described_without_its_service() ->
    meck:expect(service, exists, fun(?SERVICE_LE) -> false end),
    ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:get(<<"/web_cert">>, ?MEMBER)),
    ?assertEqual(0, meck:num_calls(service, apply_sync, '_')).


lets_encrypt_is_switched() ->
    lists:foreach(fun(Enabled) ->
        executor_returns(step_done(?SERVICE_LE, update, ok)),
        ?assertEqual(
            ok,
            middleware_test_utils:patch(<<"/web_cert">>, ?ADMIN, #{<<"letsEncrypt">> => Enabled})
        ),
        ?assertEqual(
            [?SERVICE_LE, update, #{letsencrypt_enabled => Enabled}], executed_action()
        ),
        meck:reset(service)
    end, [true, false]).


switching_lets_encrypt_needs_the_services_healthy() ->
    meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
    ?assertEqual(
        ?ERR_SERVICE_UNAVAILABLE,
        middleware_test_utils:request('PATCH', <<"/web_cert">>, ?ROOT_CLIENT)
    ).


%% @private
every_other_endpoint_is_served_while_the_services_are_down() ->
    [{title(Method, Path, ClusterType), fun() ->
        in_cluster(ClusterType),
        meck:expect(service, is_healthy, fun(_Service) -> false end),
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        executor_answers_every_action(),
        task_has([#action_end{service = ?SERVICE_PANEL, action = deploy, result = ok}], 0),
        ?assertNotMatch(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || {ClusterType, Method, Path} <- endpoints(),
        {Method, Path} /= {'PATCH', <<"/web_cert">>}].


unknown_task_is_not_found() ->
    ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:get(?TASK_PATH, ?MEMBER)).


finished_task_lists_its_steps() ->
    task_has(
        step(module1, function1) ++ step(module2, function2) ++ [
            #action_end{service = ?SERVICE_PANEL, action = deploy, result = ok}
        ],
        2
    ),
    ?assertEqual(
        #{
            <<"status">> => <<"ok">>,
            <<"steps">> => [<<"module1:function1">>, <<"module2:function2">>],
            <<"totalSteps">> => 2
        },
        json_body(middleware_test_utils:get(?TASK_PATH, ?MEMBER))
    ).


running_task_lists_the_steps_done() ->
    task_has(step(module1, function1), 2),
    ?assertEqual(
        #{
            <<"status">> => <<"running">>,
            <<"steps">> => [<<"module1:function1">>],
            <<"totalSteps">> => 2
        },
        json_body(middleware_test_utils:get(?TASK_PATH, ?MEMBER))
    ).


%% The steps aren't asserted: the API's description lists those executed
%% successfully, the panel those begun.
failed_task_tells_its_error() ->
    task_has(
        step(module1, function1)
        ++ step_failed(?SERVICE_PANEL, deploy, module2, function2, ?ERROR_TIMEOUT),
        2
    ),
    ?assertMatch(
        #{
            <<"status">> := <<"error">>,
            <<"error">> := #{
                <<"id">> := <<"errorOnNodes">>,
                <<"details">> := #{<<"hostnames">> := [<<"host1">>]}
            }
        },
        json_body(middleware_test_utils:get(?TASK_PATH, ?MEMBER))
    ).


%% Of the errors that the hosts of a failed step give, the task tells one that
%% the client caused (4xx) before one of the server (5xx), with the hosts that
%% gave it.
task_tells_the_error_of_the_client_before_that_of_the_server() ->
    task_has(
        step_failed_on_hosts(?SERVICE_PANEL, deploy, module1, function1, [
            {'onepanel@host1', ?ERR_INTERNAL_SERVER_ERROR(undefined)},
            {'onepanel@host2', ?ERR_MALFORMED_DATA}
        ]),
        1
    ),
    ?assertMatch(
        #{
            <<"status">> := <<"error">>,
            <<"error">> := #{
                <<"id">> := <<"errorOnNodes">>,
                <<"details">> := #{
                    <<"hostnames">> := [<<"host2">>],
                    <<"error">> := #{<<"id">> := <<"malformedData">>}
                }
            }
        },
        json_body(middleware_test_utils:get(?TASK_PATH, ?MEMBER))
    ).


%% An action may fail before its first step (when its hosts can't be verified),
%% and the executor may fail to count its steps. Only the status and the error
%% are asserted: the answer then lacks `steps` and `totalSteps`, which the API
%% requires.
action_failed_before_its_first_step_tells_its_error() ->
    task_has(
        [#action_end{service = ?SERVICE_PANEL, action = deploy, result = ?ERROR_TIMEOUT}],
        {error, steps_not_counted}
    ),
    ?assertMatch(
        #{<<"status">> := <<"error">>, <<"error">> := #{<<"id">> := <<"timeout">>}},
        json_body(middleware_test_utils:get(?TASK_PATH, ?MEMBER))
    ).


task_gone_before_it_is_read_is_not_found() ->
    task_has(?ONP_ERR_DOC_NOT_FOUND, ?ONP_ERR_DOC_NOT_FOUND),
    ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:get(?TASK_PATH, ?MEMBER)).


test_image_is_a_png_of_one_pixel() ->
    {ok, #rest_resp{code = ?HTTP_200_OK, body = {binary, Image}}} =
        middleware_test_utils:get(<<"/test_image">>, ?GUEST_CLIENT),
    ?assertMatch(<<137, "PNG", 13, 10, 26, 10, _:32, "IHDR", 1:32, 1:32, _/binary>>, Image).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(?MOCKED_MODULES, [passthrough, no_link]),
    persistent_term:put(?PASSPHRASE_HASH_KEY, onedata_passwords:create_hash(?PASSPHRASE)).


%% @private
teardown(Fixture) ->
    persistent_term:erase(?PASSPHRASE_HASH_KEY),
    middleware_test_utils:teardown(Fixture).


%% @private
%% Before each test the panel is "host1" of a deployed cluster of two nodes,
%% with the emergency passphrase set; the Oneprovider is registered and has
%% no OneS3; no task exists, and an action that the test doesn't announce
%% fails.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset(?MOCKED_MODULES),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end)
    end, Handlers),

    meck:expect(service, apply_sync, fun(_, _, _) -> error(action_not_announced) end),
    meck:expect(service, exists, fun(?SERVICE_LE) -> true end),
    meck:expect(service, exists_task, fun(_TaskId) -> false end),
    meck:expect(service, get_results, fun(_TaskId) -> error(task_not_announced) end),

    meck:expect(hosts, self, fun() -> "host1" end),
    meck:expect(nodes, all, fun(?SERVICE_PANEL) -> ?PANEL_NODES end),
    meck:expect(onepanel_rpc, call_all, fun(?PANEL_NODES, _Listener, healthcheck, []) ->
        [{Node, ok} || Node <- ?PANEL_NODES]
    end),
    meck:expect(authorization_nonce, create, fun() -> {ok, ?NONCE} end),
    meck:expect(onepanel, get_build_and_version, fun() -> {?BUILD, ?VERSION} end),

    markers_set(?ALL_MARKERS),
    meck:expect(onepanel_deployment, set_marker, fun(_Marker) -> ok end),
    meck:expect(onepanel_deployment, unset_marker, fun(_Marker) -> ok end),
    passphrase_is(?PASSPHRASE),

    meck:expect(service_oneprovider, is_registered, fun() -> true end),
    meck:expect(service_oneprovider, get_id, fun() -> ?PROVIDER_ID end),
    meck:expect(service_oneprovider, get_oz_domain, fun() -> binary_to_list(?ZONE_DOMAIN) end),
    meck:expect(service_oneprovider, get_details, fun() -> #{
        id => ?PROVIDER_ID, name => ?PROVIDER_NAME, domain => ?PROVIDER_DOMAIN,
        onezoneDomainName => ?ZONE_DOMAIN
    } end),
    meck:expect(service_ones3, exists, fun() -> false end),
    meck:expect(service_oz_worker, get_details, fun(_Ctx) ->
        #{name => ?ZONE_NAME, domain => ?ZONE_DOMAIN}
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
%% The service of the worker in the cluster type of the test.
worker() ->
    case onepanel_env:get_cluster_type() of
        oneprovider -> ?SERVICE_OPW;
        onezone -> ?SERVICE_OZW
    end.


%% @private
markers_set(Markers) ->
    meck:expect(onepanel_deployment, is_set, fun(Marker) -> lists:member(Marker, Markers) end).


%% @private
%% The markers that the handlers changed with the given function of
%% onepanel_deployment, in order.
markers_changed(Function) ->
    [Marker || {_Pid, {onepanel_deployment, Called, [Marker]}, _Result}
        <- meck:history(onepanel_deployment), Called == Function].


%% @private
passphrase_is(Passphrase) ->
    Hash = case Passphrase of
        ?PASSPHRASE -> persistent_term:get(?PASSPHRASE_HASH_KEY);
        undefined -> undefined
    end,
    meck:expect(onepanel_kv, exists, fun(?KV_EMERGENCY_PASSPHRASE) -> Hash /= undefined end),
    meck:expect(onepanel_kv, find, fun
        (?KV_EMERGENCY_PASSPHRASE) when Hash == undefined -> ?ONP_ERR_DOC_NOT_FOUND;
        (?KV_EMERGENCY_PASSPHRASE) -> {ok, Hash}
    end),
    meck:expect(onepanel_kv, set, fun(?KV_EMERGENCY_PASSPHRASE, _NewHash) -> ok end).


%% @private
passphrase_is_not_set() ->
    passphrase_is(undefined).


%% @private
is_passphrase_stored() ->
    meck:num_calls(onepanel_kv, set, '_') > 0.


%% @private
%% The hash that the only change of the passphrase stored.
stored_hash() ->
    [Hash] = [Stored || {_Pid, {onepanel_kv, set, [?KV_EMERGENCY_PASSPHRASE, Stored]}, _Result}
        <- meck:history(onepanel_kv)],
    Hash.


%% @private
passphrase_status() ->
    json_body(middleware_test_utils:get(?PASSPHRASE_PATH, ?GUEST_CLIENT)).


%% @private
set_passphrase(Client, Body) ->
    middleware_test_utils:put(?PASSPHRASE_PATH, Client, Body).


%% @private
configuration() ->
    json_body(middleware_test_utils:get(<<"/configuration">>, ?GUEST_CLIENT)).


%% @private
progress() ->
    json_body(middleware_test_utils:get(<<"/progress">>, ?MEMBER)).


%% @private
%% The body of a successful answer as its client reads it.
json_body({ok, #rest_resp{code = ?HTTP_200_OK, body = Body}}) ->
    json_utils:decode(json_utils:encode(Body)).


%% @private
listeners_checked() ->
    [Listener || {_Pid, {onepanel_rpc, call_all, [?PANEL_NODES, Listener, healthcheck, []]}, _}
        <- meck:history(onepanel_rpc)].


%% @private
task_has(Results, StepsCount) ->
    meck:expect(service, exists_task, fun(?TASK_ID) -> true end),
    meck:expect(service, get_results, fun(?TASK_ID) -> {Results, StepsCount} end).


%% @private
executor_returns(Results) ->
    meck:expect(service, apply_sync, fun(_Service, _Action, _Ctx) -> Results end).


%% @private
executor_answers_every_action() ->
    meck:expect(service, apply_sync, fun
        (Service, dns_check, _Ctx) ->
            step_done(Service, dns_check, dns_check, get, ?DNS_CHECK_RESULT);
        (Service, get_dns_check_configuration = Action, _Ctx) ->
            step_done(Service, Action, dns_check, get_configuration, ?DNS_CONFIGURATION);
        (Service, get_details, _Ctx) ->
            step_done(Service, get_details, ?WEB_CERT);
        (Service, Action, _Ctx) ->
            step_done(Service, Action, ok)
    end).


%% @private
executed_action() ->
    [meck:capture(first, service, apply_sync, ['_', '_', '_'], N) || N <- [1, 2, 3]].


%% @private
%% What the executor returns for an action of one step, named as the action
%% and run in the main module of the service: the result of the step on the
%% host of the test.
step_done(Service, Action, Result) ->
    step_done(Service, Action, service:get_module(Service), Action, Result).


%% @private
step_done(Service, Action, Module, Function, Result) ->
    step(Module, Function, {[{'onepanel@host1', Result}], []})
    ++ [#action_end{service = Service, action = Action, result = ok}].


%% @private
%% As step_done/5, for a step that failed on the host of the test.
step_failed(Service, Action, Module, Function, Error) ->
    step_failed_on_hosts(Service, Action, Module, Function, [{'onepanel@host1', Error}]).


%% @private
%% As step_failed/5, for a step that failed on each of the nodes with its error.
step_failed_on_hosts(Service, Action, Module, Function, NodesErrors) ->
    BadResults = {[], NodesErrors},
    step(Module, Function, BadResults) ++ [#action_end{
        service = Service, action = Action, result = {error, {Module, Function, BadResults}}
    }].


%% @private
step(Module, Function) ->
    step(Module, Function, {[{'onepanel@host1', ok}], []}).


%% @private
step(Module, Function, GoodBadResults) ->
    [
        #step_begin{module = Module, function = Function},
        #step_end{module = Module, function = Function, good_bad_results = GoodBadResults}
    ].


%% @private
handlers() ->
    lists:usort([middleware_test_utils:handler_of(RestReq) || {_Route, RestReq} <- routes()]).


%% @private
%% Every endpoint of the panel, with the task of the tests in place of the
%% binding of its path.
endpoints() ->
    [{ClusterType, Method, binary:replace(Path, <<":id">>, ?TASK_ID)}
        || {{ClusterType, Method, Path}, _RestReq} <- routes()].


%% @private
routes() ->
    [Route || Route = {_, #rest_req{b_gri = #b_gri{type = onp_panel}}}
        <- middleware_test_utils:routes()].


%% @private
title(What, Detail) ->
    lists:flatten(io_lib:format("~ts: ~ts", [What, Detail])).


%% @private
title(Method, Path, ClusterType) ->
    lists:flatten(io_lib:format("services down: ~ts ~ts (~ts)", [Method, Path, ClusterType])).
