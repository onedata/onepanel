%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel of a Onezone and the panel of a Oneprovider tell
%%% about a cluster as Onezone knows it (its details, the summary of its
%%% members, the details of a cluster asked by id) and of the token that
%%% invites a user of Onezone to the cluster. The panel of a Oneprovider asks
%%% its Onezone, the panel of the Onezone asks its own worker. What the panel
%%% of a Oneprovider tells about its cluster before the registration is tested
%%% in pre_deployment_op_test_SUITE.
%%% @end
%%%-------------------------------------------------------------------
-module(cluster_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include("onepanel_test_utils.hrl").
-include_lib("ctool/include/privileges.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    cluster_details_are_returned/1,
    cluster_asked_by_id_is_described_to_its_member/1,
    cluster_asked_by_id_is_not_described_to_root/1,
    unknown_cluster_is_not_found/1,
    members_summary_is_returned/1,
    invite_token_lets_one_user_join_the_cluster/1
]).

all() -> [
    cluster_details_are_returned,
    cluster_asked_by_id_is_described_to_its_member,
    cluster_asked_by_id_is_not_described_to_root,
    unknown_cluster_is_not_found,
    members_summary_is_returned,
    invite_token_lets_one_user_join_the_cluster
].

-define(PROVIDER_SELECTOR, krakow).
-define(PANELS, [zone, ?PROVIDER_SELECTOR]).

-define(CLUSTER_PATH, <<"/cluster">>).
-define(MEMBERS_SUMMARY_PATH, <<"/cluster/members_summary">>).
-define(INVITE_USER_TOKEN_PATH, <<"/cluster/invite_user_token">>).
-define(CLUSTER_BY_ID_PATH(ClusterId), <<"/user/clusters/", (ClusterId)/binary>>).


%%%===================================================================
%%% Tests
%%%===================================================================


cluster_details_are_returned(_Config) ->
    lists:foreach(fun(Panel) ->
        Expected = details_of_the_cluster(Panel),

        lists:foreach(fun(Auth) ->
            Label = {Panel, panel_test_rest:auth_label(Auth)},
            ?assertEqual(
                {Label, {?HTTP_200_OK, Expected}},
                {Label, code_and_tested_details(get(Panel, ?CLUSTER_PATH, Auth))}
            )
        end, [root, panel_test_utils:create_cluster_member([Panel], [])])
    end, ?PANELS).


cluster_asked_by_id_is_described_to_its_member(_Config) ->
    Member = panel_test_utils:create_cluster_member(?PANELS, []),

    lists:foreach(fun({Panel, Asked}) ->
        ?assertEqual(
            {Panel, Asked, {?HTTP_200_OK, details_of_the_cluster(Asked)}},
            {Panel, Asked, code_and_tested_details(
                get(Panel, ?CLUSTER_BY_ID_PATH(panel_test_rpc:get_cluster_id(Asked)), Member)
            )}
        )
    end, [{Panel, Asked} || Panel <- ?PANELS, Asked <- ?PANELS]).


cluster_asked_by_id_is_not_described_to_root(_Config) ->
    lists:foreach(fun({Panel, Asked}) ->
        panel_test_rest:assert_refused(
            {Panel, Asked},
            ?ERROR_NOT_FOUND,
            get(Panel, ?CLUSTER_BY_ID_PATH(panel_test_rpc:get_cluster_id(Asked)), root)
        )
    end, [{Panel, Asked} || Panel <- ?PANELS, Asked <- ?PANELS]).


unknown_cluster_is_not_found(_Config) ->
    Member = panel_test_utils:create_cluster_member(?PANELS, []),

    lists:foreach(fun(Panel) ->
        panel_test_rest:assert_refused(
            Panel, ?ERROR_NOT_FOUND, get(Panel, ?CLUSTER_BY_ID_PATH(<<"unknown-cluster">>), Member)
        )
    end, ?PANELS).


%% The cluster gets two direct users, a group with a user and, in that group,
%% a subgroup with a user. With the member that the deployment gives it, each
%% of the four numbers of the summary is another one, also when the case runs
%% alone.
members_summary_is_returned(_Config) ->
    lists:foreach(fun(Panel) ->
        Viewer = panel_test_utils:create_cluster_member([Panel], [?CLUSTER_VIEW]),
        panel_test_utils:create_cluster_member([Panel], []),
        add_group_with_a_subgroup(panel_test_rpc:get_cluster_id(Panel)),
        Expected = members_summary_in_onezone(Panel),
        ?assertEqual({Panel, 4}, {Panel, length(lists:usort(maps:values(Expected)))}),

        lists:foreach(fun(Auth) ->
            Label = {Panel, panel_test_rest:auth_label(Auth)},
            ?assertEqual(
                {Label, {?HTTP_200_OK, Expected}},
                {Label, panel_test_rest:code_and_body(get(Panel, ?MEMBERS_SUMMARY_PATH, Auth))}
            )
        end, [root, Viewer])
    end, ?PANELS).


invite_token_lets_one_user_join_the_cluster(_Config) ->
    lists:foreach(fun(Panel) ->
        ClusterId = panel_test_rpc:get_cluster_id(Panel),

        lists:foreach(fun(Auth) ->
            Label = {Panel, panel_test_rest:auth_label(Auth)},
            {Label, {ok, _, _, Body}} = ?assertMatch(
                {Label, {ok, ?HTTP_200_OK, _, #{<<"token">> := _}}},
                {Label, panel_test_rest:post(Panel, ?INVITE_USER_TOKEN_PATH, #{auth => Auth})}
            ),
            Token = maps:get(<<"token">>, Body),

            Invited = ozw_test_rpc:create_user(),
            ?assertEqual({Label, {ok, ClusterId}}, {Label, join_cluster(Invited, Token)}),
            ?assertEqual(
                {Label, true}, {Label, lists:member(Invited, users_of_the_cluster(ClusterId))}
            ),

            Another = ozw_test_rpc:create_user(),
            ?assertMatch(
                {Label, ?ERR_INVITE_TOKEN_USAGE_LIMIT_REACHED(_)},
                {Label, join_cluster(Another, Token)}
            ),
            ?assertEqual(
                {Label, false}, {Label, lists:member(Another, users_of_the_cluster(ClusterId))}
            )
        end, [root, panel_test_utils:create_cluster_member([Panel], privileges:cluster_admin())])
    end, ?PANELS).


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
code_and_tested_details({ok, Code, _Headers, Body}) ->
    %% TODO VFS-13055 add creationTime and creator to zone cluster info and test it
    {Code, maps:without([<<"creationTime">>, <<"creator">>], Body)}.


%%%===================================================================
%%% The clusters as the deployment and Onezone have them
%%%===================================================================


%% @private
%% The details of the cluster of a panel, read from the nodes of its services.
details_of_the_cluster(Panel) ->
    [PanelNode | _] = panel_test_utils:get_panel_nodes(Panel),
    [WorkerNode | _] = panel_test_utils:get_worker_nodes(Panel),
    ClusterId = panel_test_rpc:get_cluster_id(Panel),

    #{
        <<"id">> => ClusterId,
        <<"serviceId">> => ClusterId,
        <<"type">> => case Panel of
            zone -> <<"onezone">>;
            _ -> <<"oneprovider">>
        end,
        <<"workerVersion">> => version_of_the_service(WorkerNode, case Panel of
            zone -> ozw_test_rpc:get_env(ozw_gui_package_path);
            _ -> opw_test_rpc:get_env(WorkerNode, gui_package_path)
        end),
        <<"onepanelVersion">> => version_of_the_service(
            PanelNode, ?rpc(PanelNode, onepanel_env:get(gui_package_path))
        ),
        <<"onepanelProxy">> => true
    }.


%% @private
version_of_the_service(Node, GuiPackagePath) ->
    {ok, Release} = ?rpc(Node, application:get_env(ctool, onedata_service_release_version)),
    {ok, GuiHash} = ?rpc(Node, gui:package_hash(GuiPackagePath)),

    #{
        <<"release">> => Release,
        <<"build">> => case ?rpc(Node, application:get_env(ctool, onedata_service_build_version)) of
            {ok, <<>>} -> <<"unknown">>;
            {ok, Build} -> Build
        end,
        <<"gui">> => GuiHash
    }.


%% @private
%% The summary that the lists of members of the cluster in Onezone give.
members_summary_in_onezone(Panel) ->
    ClusterId = panel_test_rpc:get_cluster_id(Panel),
    ozw_test_rpc:call(entity_graph, ensure_up_to_date, []),

    maps:map(fun(_Key, Function) ->
        {ok, Ids} = ozw_test_rpc:call(cluster_logic, Function, [aai:root_auth(), ClusterId]),
        length(Ids)
    end, #{
        <<"usersCount">> => get_users,
        <<"effectiveUsersCount">> => get_eff_users,
        <<"groupsCount">> => get_groups,
        <<"effectiveGroupsCount">> => get_eff_groups
    }).


%% @private
add_group_with_a_subgroup(ClusterId) ->
    Root = aai:root_auth(),
    Group = ozw_test_rpc:create_group(<<"a group of the cluster">>),
    Subgroup = ozw_test_rpc:create_group(<<"a subgroup of that group">>),

    lists:foreach(fun({Module, Function, Args}) ->
        ?assertMatch({ok, _}, ozw_test_rpc:call(Module, Function, [Root | Args]))
    end, [
        {group_logic, add_user, [Group, ozw_test_rpc:create_user()]},
        {group_logic, add_user, [Subgroup, ozw_test_rpc:create_user()]},
        {group_logic, add_group, [Group, Subgroup]},
        {cluster_logic, add_group, [ClusterId, Group]}
    ]).


%% @private
users_of_the_cluster(ClusterId) ->
    {ok, UserIds} = ozw_test_rpc:call(cluster_logic, get_users, [aai:root_auth(), ClusterId]),
    UserIds.


%% @private
join_cluster(UserId, Token) ->
    ozw_test_rpc:call(user_logic, join_cluster, [aai:user_auth(UserId), UserId, Token]).
