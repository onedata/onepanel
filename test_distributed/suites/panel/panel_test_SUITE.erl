%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel of a deployed Oneprovider and of a deployed
%%% Onezone tells about itself (configuration, cookie, health, deployment
%%% progress, DNS check, tasks) and of the changes it takes: of the progress
%%% markers, of the DNS check configuration and of the emergency passphrase.
%%% The results of a DNS check are tested in the dns suites, the web
%%% certificate in the le suites, the panel before a deployment in
%%% pre_deployment_op_test_SUITE.
%%% @end
%%%-------------------------------------------------------------------
-module(panel_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("ctool/include/http/headers.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([
    all/0, groups/0,
    init_per_suite/1, end_per_suite/1,
    init_per_group/2, end_per_group/2,
    init_per_testcase/2, end_per_testcase/2
]).

%% tests
-export([
    configuration_is_returned_to_anyone/1,
    cookie_of_the_cluster_is_returned/1,
    panel_is_healthy/1,
    test_image_is_served_to_anyone/1,
    progress_of_a_deployed_cluster_is_returned/1,
    progress_markers_are_changed/1,
    markers_that_are_not_modifiable_are_left_alone/1,
    dns_check_configuration_is_changed/1,
    dns_is_checked/1,
    dns_is_checked_anew_only_on_request/1,
    unknown_task_is_not_found/1,
    passphrase_status_is_returned_to_anyone/1,
    root_changes_the_passphrase/1,
    passphrase_is_not_changed_without_the_current_one/1,
    only_root_changes_a_passphrase_that_is_set/1,
    too_short_passphrase_is_refused/1,
    first_passphrase_is_set_without_credentials/1
]).

all() -> [
    {group, oneprovider},
    {group, onezone}
].

groups() -> [
    {oneprovider, [], cases()},
    {onezone, [], cases()}
].

-define(PROGRESS_PATH, <<"/progress">>).
-define(MODIFIABLE_MARKERS, [<<"clusterIps">>, <<"webCertificate">>, <<"dnsCheck">>]).
%% The markers that the API only reports, by their names in the panel's store.
-define(REPORTED_MARKERS, [service_nodes, storage_setup]).

-define(DNS_CONFIGURATION_PATH, <<"/dns_check/configuration">>).
-define(DNS_CHECK_PATH, <<"/dns_check">>).
%% The time of a DNS check is told in whole seconds.
-define(DNS_CHECK_TIME_RESOLUTION, timer:seconds(1)).
-define(POLICIES_PATH, <<"/zone/policies">>).

-define(PASSPHRASE_PATH, <<"/emergency_passphrase">>).
-define(NEW_PASSPHRASE, <<"another passphrase">>).
-define(SHORT_PASSPHRASE, <<"short">>).
%% After each of them end_per_testcase/2 puts the passphrase of the
%% deployment back: a case may leave none, or fail halfway.
-define(PASSPHRASE_CASES, [
    root_changes_the_passphrase,
    passphrase_is_not_changed_without_the_current_one,
    only_root_changes_a_passphrase_that_is_set,
    too_short_passphrase_is_refused,
    first_passphrase_is_set_without_credentials
]).


%%%===================================================================
%%% Tests
%%%===================================================================


configuration_is_returned_to_anyone(Config) ->
    Selector = selector(Config),
    {Build, Version} = panel_test_rpc:call(Selector, onepanel, get_build_and_version, []),
    Expected = (configuration_of_the_service(Config))#{
        <<"build">> => Build, <<"version">> => Version, <<"deployed">> => true
    },

    ?assertEqual(
        {?HTTP_200_OK, Expected},
        panel_test_rest:code_and_body(panel_test_rest:get(Selector, <<"/configuration">>, #{}))
    ).


cookie_of_the_cluster_is_returned(Config) ->
    Cookie = atom_to_binary(panel_test_rpc:call(selector(Config), erlang, get_cookie, [])),

    ?assertEqual({?HTTP_200_OK, Cookie}, panel_test_rest:code_and_body(get(Config, <<"/cookie">>))).


panel_is_healthy(Config) ->
    ?assertEqual(
        {?HTTP_200_OK, #{<<"status">> => <<"healthy">>}},
        panel_test_rest:code_and_body(panel_test_rest:get(selector(Config), <<"/health">>, #{}))
    ).


test_image_is_served_to_anyone(Config) ->
    {ok, Code, Headers, Image} = panel_test_rest:get(selector(Config), <<"/test_image">>, #{}),

    ?assertEqual({?HTTP_200_OK, <<"image/png">>}, {Code, maps:get(?HDR_CONTENT_TYPE, Headers)}),
    % a PNG of one pixel, whole: its signature and header, and its closing chunk
    ?assertMatch(<<137, "PNG", 13, 10, 26, 10, _:32, "IHDR", 1:32, 1:32, _/binary>>, Image),
    ?assertEqual(<<0:32, "IEND", 174, 66, 96, 130>>, binary:part(Image, byte_size(Image), -12)).


%% The marker of a Oneprovider's storages isn't asserted: the API's
%% description names it "storageSetup", the panel answers "storagesSetup".
progress_of_a_deployed_cluster_is_returned(Config) ->
    Markers = maps:from_keys([<<"clusterNodes">> | ?MODIFIABLE_MARKERS], true),
    Expected = case cluster_type(Config) of
        oneprovider -> Markers#{<<"isRegistered">> => true};
        onezone -> Markers
    end,

    ?assertMatch({ok, ?HTTP_200_OK, _, _}, get(Config, ?PROGRESS_PATH)),
    ?assertEqual(Expected, maps:with(maps:keys(Expected), progress(Config))).


progress_markers_are_changed(Config) ->
    try
        lists:foreach(fun(Marker) ->
            ?assertMatch(
                {ok, ?HTTP_204_NO_CONTENT, _, _},
                patch(Config, ?PROGRESS_PATH, #{Marker => false})
            ),
            ?assertEqual([Marker], markers_not_set(Config)),

            ?assertMatch(
                {ok, ?HTTP_204_NO_CONTENT, _, _},
                patch(Config, ?PROGRESS_PATH, #{Marker => true})
            ),
            ?assertEqual([], markers_not_set(Config))
        end, ?MODIFIABLE_MARKERS)
    after
        patch(Config, ?PROGRESS_PATH, maps:from_keys(?MODIFIABLE_MARKERS, true))
    end.


markers_that_are_not_modifiable_are_left_alone(Config) ->
    Selector = selector(Config),
    Progress = progress(Config),
    MarkersSet = [Marker || Marker <- ?REPORTED_MARKERS,
        panel_test_rpc:call(Selector, onepanel_deployment, is_set, [Marker])],

    try
        patch(Config, ?PROGRESS_PATH, #{
            <<"clusterNodes">> => false, <<"storagesSetup">> => false, <<"isRegistered">> => false
        }),
        ?assertEqual(Progress, progress(Config))
    after
        lists:foreach(fun(Marker) ->
            panel_test_rpc:call(Selector, onepanel_deployment, set_marker, [Marker])
        end, MarkersSet)
    end.


%% The built-in DNS server is switched in a Onezone only: the API's
%% description gives the setting to Onezone alone.
dns_check_configuration_is_changed(Config) ->
    Configuration = dns_check_configuration(Config),
    Policies = policies(Config),
    Change = maps:merge(
        #{
            <<"dnsServers">> => [<<"8.8.8.8">>, <<"8.8.4.4">>],
            <<"dnsCheckAcknowledged">> => not maps:get(<<"dnsCheckAcknowledged">>, Configuration)
        },
        case cluster_type(Config) of
            onezone ->
                #{<<"builtInDnsServer">> => not maps:get(<<"builtInDnsServer">>, Configuration)};
            oneprovider ->
                #{}
        end
    ),

    try
        ?assertMatch(
            {ok, ?HTTP_204_NO_CONTENT, _, _}, patch(Config, ?DNS_CONFIGURATION_PATH, Change)
        ),
        ?assertEqual(maps:merge(Configuration, Change), dns_check_configuration(Config))
    after
        patch(Config, ?DNS_CONFIGURATION_PATH, maps:with(maps:keys(Change), Configuration)),
        restore_policies(Config, Policies)
    end,
    ?assertEqual(Configuration, dns_check_configuration(Config)).


dns_is_checked(Config) ->
    {ok, Code, _, Check} = get(Config, ?DNS_CHECK_PATH),

    ?assertEqual(?HTTP_200_OK, Code),
    ?assertMatch(#{<<"timestamp">> := _, <<"domain">> := #{<<"summary">> := <<"ok">>}}, Check).


%% A check answered from the cache carries the time of the check it repeats.
dns_is_checked_anew_only_on_request(Config) ->
    Checked = time_of_dns_check(Config, ?DNS_CHECK_PATH),

    timer:sleep(?DNS_CHECK_TIME_RESOLUTION),
    ?assertEqual(Checked, time_of_dns_check(Config, ?DNS_CHECK_PATH)),
    ?assertNotEqual(
        Checked, time_of_dns_check(Config, <<?DNS_CHECK_PATH/binary, "?forceCheck=true">>)
    ).


unknown_task_is_not_found(Config) ->
    panel_test_rest:assert_refused(?ERROR_NOT_FOUND, get(Config, <<"/tasks/unknown-task">>)).


passphrase_status_is_returned_to_anyone(Config) ->
    ?assertEqual({?HTTP_200_OK, #{<<"isSet">> => true}}, passphrase_status(Config)).


root_changes_the_passphrase(Config) ->
    NewRoot = {basic, ?LOCAL_USERNAME, ?NEW_PASSPHRASE},

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        set_passphrase(Config, root, #{
            <<"newPassphrase">> => ?NEW_PASSPHRASE,
            <<"currentPassphrase">> => ?ONENV_EMERGENCY_PASSPHRASE
        })
    ),
    ?assertEqual({true, false}, {
        is_passphrase(Config, ?NEW_PASSPHRASE), is_passphrase(Config, ?ONENV_EMERGENCY_PASSPHRASE)
    }),
    ?assertMatch({ok, ?HTTP_401_UNAUTHORIZED, _, _}, get(Config, ?PROGRESS_PATH)),
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, _},
        panel_test_rest:get(selector(Config), ?PROGRESS_PATH, #{auth => NewRoot})
    ),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        set_passphrase(Config, NewRoot, #{
            <<"newPassphrase">> => ?ONENV_EMERGENCY_PASSPHRASE,
            <<"currentPassphrase">> => ?NEW_PASSPHRASE
        })
    ),
    ?assert(is_passphrase(Config, ?ONENV_EMERGENCY_PASSPHRASE)).


passphrase_is_not_changed_without_the_current_one(Config) ->
    panel_test_rest:assert_refused(
        ?ERR_MISSING_REQUIRED_VALUE(<<"currentPassphrase">>),
        set_passphrase(Config, root, #{<<"newPassphrase">> => ?NEW_PASSPHRASE})
    ),
    % pins PNL-3 (VFS-13075): a wrong current passphrase should be a bad value,
    % not a failed authentication; the fix turns this assertion red
    panel_test_rest:assert_refused(
        ?ERR_UNAUTHORIZED(?ERR_BAD_BASIC_CREDENTIALS),
        set_passphrase(Config, root, #{
            <<"newPassphrase">> => ?NEW_PASSPHRASE,
            <<"currentPassphrase">> => <<"not the passphrase">>
        })
    ),
    ?assert(is_passphrase(Config, ?ONENV_EMERGENCY_PASSPHRASE)).


only_root_changes_a_passphrase_that_is_set(Config) ->
    Request = #{
        <<"newPassphrase">> => ?NEW_PASSPHRASE,
        <<"currentPassphrase">> => ?ONENV_EMERGENCY_PASSPHRASE
    },

    panel_test_rest:assert_refused(
        ?ERR_UNAUTHORIZED(undefined), set_passphrase(Config, none, Request)
    ),
    panel_test_rest:assert_refused(?ERR_FORBIDDEN, set_passphrase(Config, peer(Config), Request)),
    ?assert(is_passphrase(Config, ?ONENV_EMERGENCY_PASSPHRASE)).


too_short_passphrase_is_refused(Config) ->
    panel_test_rest:assert_refused(
        ?ERR_BAD_VALUE_PASSWORD,
        set_passphrase(Config, root, #{
            <<"newPassphrase">> => ?SHORT_PASSPHRASE,
            <<"currentPassphrase">> => ?ONENV_EMERGENCY_PASSPHRASE
        })
    ),
    ?assert(is_passphrase(Config, ?ONENV_EMERGENCY_PASSPHRASE)),

    ok = panel_test_rpc:unset_emergency_passphrase(selector(Config)),
    panel_test_rest:assert_refused(
        ?ERR_BAD_VALUE_PASSWORD,
        set_passphrase(Config, none, #{<<"newPassphrase">> => ?SHORT_PASSPHRASE})
    ),
    ?assertEqual({?HTTP_200_OK, #{<<"isSet">> => false}}, passphrase_status(Config)).


%% The passphrase is removed behind the panel's back, since the API has no
%% way to remove it; a deployed panel has one from its start.
first_passphrase_is_set_without_credentials(Config) ->
    Peer = peer(Config),
    Request = #{<<"newPassphrase">> => ?ONENV_EMERGENCY_PASSPHRASE},
    ok = panel_test_rpc:unset_emergency_passphrase(selector(Config)),

    ?assertEqual({?HTTP_200_OK, #{<<"isSet">> => false}}, passphrase_status(Config)),
    panel_test_rest:assert_refused(?ERR_FORBIDDEN, set_passphrase(Config, Peer, Request)),
    ?assertEqual({?HTTP_200_OK, #{<<"isSet">> => false}}, passphrase_status(Config)),

    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, set_passphrase(Config, none, Request)),
    ?assertEqual({?HTTP_200_OK, #{<<"isSet">> => true}}, passphrase_status(Config)),
    ?assert(is_passphrase(Config, ?ONENV_EMERGENCY_PASSPHRASE)).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite([{?LOAD_MODULES, [?MODULE]} | Config], #onenv_test_config{
        onenv_scenario = "1op"
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


init_per_group(ClusterType = oneprovider, Config) ->
    [{cluster, #{selector => krakow, cluster_type => ClusterType}} | Config];
init_per_group(ClusterType = onezone, Config) ->
    [{cluster, #{selector => zone, cluster_type => ClusterType}} | Config].


end_per_group(_Group, Config) ->
    Config.


init_per_testcase(_Case, Config) ->
    Config.


end_per_testcase(Case, Config) ->
    case lists:member(Case, ?PASSPHRASE_CASES) of
        true ->
            panel_test_rpc:set_emergency_passphrase(
                selector(Config), ?ONENV_EMERGENCY_PASSPHRASE
            );
        false ->
            ok
    end.


%%%===================================================================
%%% Requests
%%%===================================================================


%% @private
get(Config, Path) ->
    panel_test_rest:get(selector(Config), Path, #{auth => root}).


%% @private
patch(Config, Path, Body) ->
    panel_test_rest:patch(selector(Config), Path, #{auth => root, json => Body}).


%% @private
set_passphrase(Config, Auth, Body) ->
    panel_test_rest:request(selector(Config), #{
        method => put, path => ?PASSPHRASE_PATH, auth => Auth, json => Body
    }).


%% @private
passphrase_status(Config) ->
    panel_test_rest:code_and_body(panel_test_rest:get(selector(Config), ?PASSPHRASE_PATH, #{})).


%% @private
progress(Config) ->
    {ok, ?HTTP_200_OK, _, Progress} = get(Config, ?PROGRESS_PATH),
    Progress.


%% @private
time_of_dns_check(Config, Path) ->
    {ok, ?HTTP_200_OK, _, #{<<"timestamp">> := Time}} = get(Config, Path),
    Time.


%% @private
dns_check_configuration(Config) ->
    {ok, ?HTTP_200_OK, _, Configuration} = get(Config, ?DNS_CONFIGURATION_PATH),
    Configuration.


%% @private
%% The policies of the Onezone of the deployment, which switching the
%% built-in DNS server off changes too.
policies(_Config) ->
    {ok, ?HTTP_200_OK, _, Policies} =
        panel_test_rest:get(zone, ?POLICIES_PATH, #{auth => root}),
    Policies.


%% @private
restore_policies(Config, Policies) ->
    case policies(Config) of
        Policies ->
            ok;
        _Changed ->
            panel_test_rest:patch(zone, ?POLICIES_PATH, #{auth => root, json => Policies})
    end.


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
cases() -> [
    configuration_is_returned_to_anyone,
    cookie_of_the_cluster_is_returned,
    panel_is_healthy,
    test_image_is_served_to_anyone,
    progress_of_a_deployed_cluster_is_returned,
    progress_markers_are_changed,
    markers_that_are_not_modifiable_are_left_alone,
    dns_check_configuration_is_changed,
    dns_is_checked,
    dns_is_checked_anew_only_on_request,
    unknown_task_is_not_found,
    passphrase_status_is_returned_to_anyone
    | ?PASSPHRASE_CASES
].


%% @private
selector(Config) ->
    maps:get(selector, ?config(cluster, Config)).


%% @private
cluster_type(Config) ->
    maps:get(cluster_type, ?config(cluster, Config)).


%% @private
%% What the configuration tells about the service of the cluster; the "1op"
%% scenario deploys no OneS3.
configuration_of_the_service(Config) ->
    case cluster_type(Config) of
        oneprovider ->
            ProviderId = oct_background:get_provider_id(krakow),
            #{
                <<"serviceType">> => <<"oneprovider">>,
                <<"clusterId">> => ProviderId,
                <<"isRegistered">> => true,
                <<"providerId">> => ProviderId,
                <<"providerName">> => oct_background:get_provider_name(krakow),
                <<"providerDomain">> => oct_background:get_provider_domain(krakow),
                <<"zoneDomain">> => oct_background:get_zone_domain(),
                <<"oneS3Enabled">> => false,
                <<"oneS3Domain">> => null,
                <<"oneS3Port">> => null
            };
        onezone ->
            #{
                <<"serviceType">> => <<"onezone">>,
                <<"clusterId">> => <<"onezone">>,
                <<"zoneName">> => <<"dev-onezone">>,
                <<"zoneDomain">> => oct_background:get_zone_domain()
            }
    end.


%% @private
%% The markers that the progress tells as not set, in order.
markers_not_set(Config) ->
    lists:sort([Marker || {Marker, false} <- maps:to_list(progress(Config))]).


%% @private
is_passphrase(Config, Passphrase) ->
    panel_test_rpc:verify_emergency_passphrase(selector(Config), Passphrase).


%% @private
%% The credentials of another node of the panel: an invite token.
peer(Config) ->
    [PanelNode | _] = oct_background:get_service_panels(selector(Config)),
    {token, panel_test_rpc:create_invite_token(PanelNode)}.
