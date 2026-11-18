%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel of a deployed Onezone tells and changes of it
%%% (the configuration of its cluster, its policies, the messages of its GUI)
%%% and of what the panel of a registered Oneprovider tells about its
%%% Onezone. The cases that change a policy or a message read it first and
%%% write it back. A deployment of a Onezone is tested in the cluster suites.
%%% @end
%%%-------------------------------------------------------------------
-module(zone_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("ctool/include/privileges.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    cluster_configuration_is_returned/1,
    deployed_cluster_is_not_deployed_again/1,
    policies_are_returned/1,
    policies_are_changed/1,
    gui_messages_are_returned/1,
    gui_message_is_changed/1,
    unknown_gui_message_is_not_found/1,
    onezone_of_the_provider_is_described/1
]).

%% The cases run in this order: those that change a policy or a message put
%% it back, and the last one reads a policy.
all() -> [
    cluster_configuration_is_returned,
    deployed_cluster_is_not_deployed_again,
    policies_are_returned,
    policies_are_changed,
    gui_messages_are_returned,
    gui_message_is_changed,
    unknown_gui_message_is_not_found,
    onezone_of_the_provider_is_described
].

-define(PROVIDER_SELECTOR, krakow).

-define(CONFIGURATION_PATH, <<"/zone/configuration">>).
-define(POLICIES_PATH, <<"/zone/policies">>).
-define(GUI_MESSAGE_PATH(Id), <<"/zone/gui_messages/", (Id)/binary>>).
-define(ONEZONE_INFO_PATH, <<"/provider/onezone_info">>).

-define(GUI_MESSAGES, [
    <<"cookie_consent_notification">>, <<"privacy_policy">>, <<"terms_of_use">>,
    <<"signin_notification">>
]).
-define(CHANGED_GUI_MESSAGE, <<"privacy_policy">>).


%%%===================================================================
%%% Tests
%%%===================================================================


cluster_configuration_is_returned(_Config) ->
    [Host] = Hosts = hostnames_of_the_worker(),
    Expected = #{
        <<"cluster">> => #{
            <<"master">> => Host,
            <<"hosts">> => Hosts,
            <<"databases">> => #{<<"hosts">> => Hosts},
            <<"managers">> => #{<<"mainHost">> => Host, <<"hosts">> => Hosts},
            <<"workers">> => #{<<"hosts">> => Hosts}
        },
        <<"onezone">> => #{
            <<"name">> => name_of_the_onezone(),
            <<"domainName">> => oct_background:get_zone_domain(),
            <<"configured">> => true
        }
    },

    lists:foreach(fun(Auth) ->
        ?assertEqual(
            {?HTTP_200_OK, Expected}, code_and_body(get(zone, ?CONFIGURATION_PATH, Auth))
        )
    end, [root, member_of_the_clusters([zone], [])]).


deployed_cluster_is_not_deployed_again(_Config) ->
    Configuration = code_and_body(get(zone, ?CONFIGURATION_PATH, root)),

    panel_test_rest:assert_refused(
        ?ERROR_ALREADY_EXISTS,
        panel_test_rest:post(zone, ?CONFIGURATION_PATH, #{auth => root, json => #{
            <<"cluster">> => #{
                <<"nodes">> => #{<<"node1">> => #{<<"hostname">> => <<"another-host">>}},
                <<"databases">> => #{<<"nodes">> => [<<"node1">>]},
                <<"managers">> => #{<<"mainNode">> => <<"node1">>, <<"nodes">> => [<<"node1">>]},
                <<"workers">> => #{<<"nodes">> => [<<"node1">>]}
            },
            <<"onezone">> => #{
                <<"name">> => <<"another-name">>, <<"domainName">> => <<"another.example.com">>
            }
        }})
    ),
    ?assertEqual(Configuration, code_and_body(get(zone, ?CONFIGURATION_PATH, root))).


policies_are_returned(_Config) ->
    lists:foreach(fun(Auth) ->
        ?assertEqual(
            {?HTTP_200_OK, policies_in_onezone()}, code_and_body(get(zone, ?POLICIES_PATH, Auth))
        )
    end, [root, member_of_the_clusters([zone], [])]).


%% One policy is changed alone, which leaves the others; then all four are.
policies_are_changed(_Config) ->
    Policies = policies_in_onezone(),
    Changed = #{
        <<"oneproviderRegistration">> => case maps:get(<<"oneproviderRegistration">>, Policies) of
            <<"open">> -> <<"restricted">>;
            <<"restricted">> -> <<"open">>
        end,
        <<"subdomainDelegation">> => not maps:get(<<"subdomainDelegation">>, Policies),
        <<"guiPackageVerification">> => not maps:get(<<"guiPackageVerification">>, Policies),
        <<"harvesterGuiPackageVerification">> =>
            not maps:get(<<"harvesterGuiPackageVerification">>, Policies)
    },
    One = maps:with([<<"harvesterGuiPackageVerification">>], Changed),

    try
        ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, set_policies(root, One)),
        ?assertEqual(maps:merge(Policies, One), policies_in_onezone()),

        ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, set_policies(updater(), Changed)),
        ?assertEqual(Changed, policies_in_onezone()),
        ?assertEqual({?HTTP_200_OK, Changed}, code_and_body(get(zone, ?POLICIES_PATH, root)))
    after
        set_policies(root, Policies)
    end,
    ?assertEqual(Policies, policies_in_onezone()).


gui_messages_are_returned(_Config) ->
    lists:foreach(fun(Auth) ->
        lists:foreach(fun(Id) ->
            {Code, Body} = code_and_body(get(zone, ?GUI_MESSAGE_PATH(Id), Auth)),
            ?assertEqual({Id, ?HTTP_200_OK, gui_message_in_onezone(Id)}, {Id, Code, Body})
        end, ?GUI_MESSAGES)
    end, [root, member_of_the_clusters([zone], [])]).


%% The body of a message is changed alone, which leaves it enabled or not as
%% it was; then both are changed.
gui_message_is_changed(_Config) ->
    Message = #{<<"enabled">> := Enabled} = gui_message_in_onezone(?CHANGED_GUI_MESSAGE),
    Others = [{Id, gui_message_in_onezone(Id)} || Id <- ?GUI_MESSAGES -- [?CHANGED_GUI_MESSAGE]],
    Changed = #{<<"enabled">> => not Enabled, <<"body">> => <<"another body">>},

    try
        ?assertMatch(
            {ok, ?HTTP_204_NO_CONTENT, _, _},
            set_gui_message(root, #{<<"body">> => <<"a body of the tests">>})
        ),
        ?assertEqual(
            Message#{<<"body">> => <<"a body of the tests">>},
            gui_message_in_onezone(?CHANGED_GUI_MESSAGE)
        ),

        ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, set_gui_message(updater(), Changed)),
        ?assertEqual(Changed, gui_message_in_onezone(?CHANGED_GUI_MESSAGE)),
        ?assertEqual(
            {?HTTP_200_OK, Changed},
            code_and_body(get(zone, ?GUI_MESSAGE_PATH(?CHANGED_GUI_MESSAGE), root))
        )
    after
        set_gui_message(root, Message)
    end,
    ?assertEqual(Message, gui_message_in_onezone(?CHANGED_GUI_MESSAGE)),
    ?assertEqual(Others, [{Id, gui_message_in_onezone(Id)} || {Id, _} <- Others]).


unknown_gui_message_is_not_found(_Config) ->
    Path = ?GUI_MESSAGE_PATH(<<"unknown_message">>),

    panel_test_rest:assert_refused(?ERROR_NOT_FOUND, get(zone, Path, root)),
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND,
        panel_test_rest:patch(zone, Path, #{auth => root, json => #{<<"enabled">> => true}})
    ).


onezone_of_the_provider_is_described(_Config) ->
    Expected = #{
        <<"domain">> => oct_background:get_zone_domain(),
        <<"name">> => name_of_the_onezone(),
        <<"version">> => ozw_test_rpc:call(oz_worker, get_release_version, []),
        <<"online">> => true,
        <<"compatible">> => true,
        <<"subdomainDelegationSupported">> =>
            maps:get(<<"subdomainDelegation">>, policies_in_onezone())
    },

    lists:foreach(fun(Auth) ->
        ?assertEqual(
            {?HTTP_200_OK, Expected},
            code_and_body(get(?PROVIDER_SELECTOR, ?ONEZONE_INFO_PATH, Auth))
        )
    end, [root, member_of_the_clusters([?PROVIDER_SELECTOR], [])]).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite([{?LOAD_MODULES, [?MODULE]} | Config], #onenv_test_config{
        onenv_scenario = "1op"
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


%%%===================================================================
%%% Requests
%%%===================================================================


%% @private
get(Panel, Path, Auth) ->
    panel_test_rest:get(Panel, Path, #{auth => Auth}).


%% @private
set_policies(Auth, Policies) ->
    panel_test_rest:patch(zone, ?POLICIES_PATH, #{auth => Auth, json => Policies}).


%% @private
set_gui_message(Auth, Message) ->
    panel_test_rest:patch(zone, ?GUI_MESSAGE_PATH(?CHANGED_GUI_MESSAGE), #{
        auth => Auth, json => Message
    }).


%% @private
code_and_body({ok, Code, _Headers, Body}) ->
    {Code, Body}.


%%%===================================================================
%%% The Onezone as its worker has it
%%%===================================================================


%% @private
hostnames_of_the_worker() ->
    [list_to_binary(utils:get_host(Node)) || Node <- oct_background:get_zone_nodes()].


%% @private
name_of_the_onezone() ->
    ozw_test_rpc:call(oz_worker, get_name, []).


%% @private
%% The policies as the variables of the worker hold them.
policies_in_onezone() ->
    #{
        <<"oneproviderRegistration">> =>
            atom_to_binary(ozw_test_rpc:get_env(provider_registration_policy)),
        <<"subdomainDelegation">> => ozw_test_rpc:get_env(subdomain_delegation_supported),
        <<"guiPackageVerification">> => ozw_test_rpc:get_env(gui_package_verification),
        <<"harvesterGuiPackageVerification">> =>
            ozw_test_rpc:get_env(harvester_gui_package_verification)
    }.


%% @private
gui_message_in_onezone(Id) ->
    {ok, #{enabled := Enabled, body := Body}} = ozw_test_rpc:call(
        zone_logic, get_gui_message_as_map, [Id]
    ),
    #{<<"enabled">> => Enabled, <<"body">> => Body}.


%% @private
%% The credentials of a new member of the Onezone's cluster who may change it.
updater() ->
    member_of_the_clusters([zone], [?CLUSTER_UPDATE]).


%% @private
%% The credentials of a new user of Onezone who is a member, with the given
%% privileges, of the cluster of each of the panels.
member_of_the_clusters(Panels, Privileges) ->
    UserId = ozw_test_rpc:create_user(),
    lists:foreach(fun(Panel) ->
        [PanelNode | _] = panel_test_utils:get_panel_nodes(Panel),
        ozw_test_rpc:add_user_to_cluster(
            panel_test_rpc:get_cluster_id(PanelNode), UserId, Privileges
        )
    end, Panels),
    {token, tokens_test_utils:create_access_token(UserId)}.
