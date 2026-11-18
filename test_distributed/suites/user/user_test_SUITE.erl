%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panels tell a user of Onezone about themself (their
%%% details and their clusters), and of the users of Onezone that its panel
%%% lists, describes and creates, and whose passwords it sets. Onezone
%%% decides what a name and a password may be; its panel passes the refusal
%%% on as the error of the worker's nodes.
%%% @end
%%%-------------------------------------------------------------------
-module(user_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("ctool/include/privileges.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    current_user_is_described/1,
    current_user_is_not_described_to_root/1,
    clusters_of_the_current_user_are_listed/1,
    clusters_of_the_current_user_are_not_listed_to_root/1,

    users_of_onezone_are_listed/1,
    user_is_created/1,
    user_is_created_with_a_name_and_a_password_alone/1,
    user_that_onezone_refuses_is_not_created/1,
    user_is_described/1,
    unknown_user_is_not_found/1,
    password_of_a_user_is_set/1,
    password_that_onezone_refuses_is_not_set/1
]).

all() -> [
    current_user_is_described,
    current_user_is_not_described_to_root,
    clusters_of_the_current_user_are_listed,
    clusters_of_the_current_user_are_not_listed_to_root,

    users_of_onezone_are_listed,
    user_is_created,
    user_is_created_with_a_name_and_a_password_alone,
    user_that_onezone_refuses_is_not_created,
    user_is_described,
    unknown_user_is_not_found,
    password_of_a_user_is_set,
    password_that_onezone_refuses_is_not_set
].

-define(PROVIDER_SELECTOR, krakow).
-define(PANELS, [zone, ?PROVIDER_SELECTOR]).

-define(CURRENT_USER_PATH, <<"/user">>).
-define(CLUSTERS_PATH, <<"/user/clusters">>).
-define(USERS_PATH, <<"/zone/users">>).
-define(USER_PATH(UserId), <<"/zone/users/", (UserId)/binary>>).

%% The full name that Onezone gives a user created without one.
-define(DEFAULT_FULL_NAME, <<"Unnamed User">>).
-define(PASSWORD, <<"a password of the tests">>).
-define(TOO_SHORT_PASSWORD, <<"abcdefg">>).


%%%===================================================================
%%% Tests of the current user
%%%===================================================================


%% The details call the full name of the user their username.
current_user_is_described(_Config) ->
    Privileges = [?CLUSTER_UPDATE, ?CLUSTER_VIEW],
    UserId = ozw_test_rpc:create_user(#{<<"fullName">> => <<"Full Name">>}),
    Member = member_of_the_clusters(UserId, ?PANELS, Privileges),

    lists:foreach(fun(Panel) ->
        {ok, Code, _, Body} = get(Panel, ?CURRENT_USER_PATH, Member),
        ?assertEqual(
            {Panel, ?HTTP_200_OK, #{
                <<"userId">> => UserId,
                <<"username">> => <<"Full Name">>,
                <<"clusterPrivileges">> => lists:sort([atom_to_binary(P) || P <- Privileges])
            }},
            {Panel, Code, maps:update_with(<<"clusterPrivileges">>, fun lists:sort/1, Body)}
        )
    end, ?PANELS).


current_user_is_not_described_to_root(_Config) ->
    lists:foreach(fun(Panel) ->
        panel_test_rest:assert_refused(?ERROR_NOT_FOUND, get(Panel, ?CURRENT_USER_PATH, root))
    end, ?PANELS).


clusters_of_the_current_user_are_listed(_Config) ->
    Member = member_of_the_clusters(ozw_test_rpc:create_user(), ?PANELS, []),
    ClusterIds = lists:sort([cluster_id(Panel) || Panel <- ?PANELS]),

    lists:foreach(fun(Panel) ->
        Response = get(Panel, ?CLUSTERS_PATH, Member),
        ?assertEqual({Panel, ?HTTP_200_OK, ClusterIds}, {Panel, code(Response), ids(Response)})
    end, ?PANELS),

    MemberOfOne = member_of_the_clusters(ozw_test_rpc:create_user(), [?PROVIDER_SELECTOR], []),
    ?assertEqual(
        [cluster_id(?PROVIDER_SELECTOR)], ids(get(?PROVIDER_SELECTOR, ?CLUSTERS_PATH, MemberOfOne))
    ).


clusters_of_the_current_user_are_not_listed_to_root(_Config) ->
    lists:foreach(fun(Panel) ->
        panel_test_rest:assert_refused(?ERROR_NOT_FOUND, get(Panel, ?CLUSTERS_PATH, root))
    end, ?PANELS).


%%%===================================================================
%%% Tests of the users of Onezone
%%%===================================================================


users_of_onezone_are_listed(_Config) ->
    lists:foreach(fun(Auth) ->
        Response = get(zone, ?USERS_PATH, Auth),
        ?assertEqual(
            {?HTTP_200_OK, lists:sort(ozw_test_rpc:list_users())}, {code(Response), ids(Response)}
        )
    end, [root, member_of_the_clusters(ozw_test_rpc:create_user(), [zone], [])]).


user_is_created(_Config) ->
    GroupIds = [ozw_test_rpc:create_group(<<"a group">>), ozw_test_rpc:create_group(<<"another">>)],

    lists:foreach(fun(Auth) ->
        Username = new_username(),
        UserId = created_user(post(zone, ?USERS_PATH, Auth, #{
            <<"username">> => Username,
            <<"password">> => ?PASSWORD,
            <<"fullName">> => <<"Full Name">>,
            <<"groups">> => GroupIds
        })),

        ?assertEqual(
            {Username, <<"Full Name">>},
            username_and_full_name(ozw_test_rpc:get_user_protected_data(UserId))
        ),
        ?assertEqual(GroupIds, groups_with_the_user(UserId, GroupIds)),
        ?assert(ozw_test_rpc:are_basic_credentials_valid(Username, ?PASSWORD))
    end, [root, updater()]).


user_is_created_with_a_name_and_a_password_alone(_Config) ->
    GroupId = ozw_test_rpc:create_group(<<"a group that nobody is added to">>),
    Username = new_username(),

    UserId = created_user(post(zone, ?USERS_PATH, root, #{
        <<"username">> => Username, <<"password">> => ?PASSWORD
    })),

    ?assertEqual(
        {Username, ?DEFAULT_FULL_NAME},
        username_and_full_name(ozw_test_rpc:get_user_protected_data(UserId))
    ),
    ?assertEqual([], groups_with_the_user(UserId, [GroupId])),
    ?assert(ozw_test_rpc:are_basic_credentials_valid(Username, ?PASSWORD)).


%% What a refused request with an unknown group leaves behind isn't checked.
user_that_onezone_refuses_is_not_created(_Config) ->
    Hosts = hostnames_of_the_worker(),

    lists:foreach(fun({Change, Refusal}) ->
        Users = lists:sort(ozw_test_rpc:list_users()),
        panel_test_rest:assert_refused(
            ?ERR_ON_NODES(Refusal, Hosts),
            post(zone, ?USERS_PATH, root, maps:merge(#{
                <<"username">> => new_username(), <<"password">> => ?PASSWORD
            }, Change))
        ),
        ?assertEqual(Users, lists:sort(ozw_test_rpc:list_users()))
    end, [
        {#{<<"password">> => <<>>}, ?ERR_BAD_VALUE_PASSWORD},
        {#{<<"password">> => ?TOO_SHORT_PASSWORD}, ?ERR_BAD_VALUE_PASSWORD},
        {#{<<"fullName">> => <<>>}, ?ERR_BAD_VALUE_FULL_NAME},
        {#{<<"fullName">> => <<"a">>}, ?ERR_BAD_VALUE_FULL_NAME},
        {#{<<"fullName">> => ?TOO_LONG_NAME}, ?ERR_BAD_VALUE_FULL_NAME}
    ]),

    lists:foreach(fun(Groups) ->
        panel_test_rest:assert_refused(
            ?ERR_ON_NODES(?ERROR_NOT_FOUND, Hosts),
            post(zone, ?USERS_PATH, root, #{
                <<"username">> => new_username(), <<"password">> => ?PASSWORD,
                <<"groups">> => Groups
            })
        )
    end, [[<<>>], [<<"unknown-group">>]]).


user_is_described(_Config) ->
    Username = new_username(),
    UserId = ozw_test_rpc:create_user(#{
        <<"username">> => Username, <<"fullName">> => <<"Full Name">>, <<"password">> => ?PASSWORD
    }),

    lists:foreach(fun(Auth) ->
        {ok, Code, _, Body} = get(zone, ?USER_PATH(UserId), Auth),
        ?assertEqual(
            {?HTTP_200_OK, #{
                <<"userId">> => UserId,
                <<"username">> => Username,
                <<"fullName">> => <<"Full Name">>
            }},
            {Code, Body}
        )
    end, [root, member_of_the_clusters(ozw_test_rpc:create_user(), [zone], [])]).


unknown_user_is_not_found(_Config) ->
    panel_test_rest:assert_refused(
        ?ERR_ON_NODES(?ERROR_NOT_FOUND, hostnames_of_the_worker()),
        get(zone, ?USER_PATH(<<"unknown-user">>), root)
    ).


password_of_a_user_is_set(_Config) ->
    lists:foreach(fun(Auth) ->
        Username = new_username(),
        UserId = ozw_test_rpc:create_user(#{
            <<"username">> => Username, <<"password">> => ?PASSWORD
        }),
        NewPassword = <<"another password">>,

        ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, set_password(UserId, Auth, NewPassword)),
        ?assertEqual({true, false}, {
            ozw_test_rpc:are_basic_credentials_valid(Username, NewPassword),
            ozw_test_rpc:are_basic_credentials_valid(Username, ?PASSWORD)
        }),

        ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, set_password(UserId, Auth, NewPassword)),
        ?assert(ozw_test_rpc:are_basic_credentials_valid(Username, NewPassword))
    end, [root, updater()]).


password_that_onezone_refuses_is_not_set(_Config) ->
    Hosts = hostnames_of_the_worker(),
    Username = new_username(),
    UserId = ozw_test_rpc:create_user(#{<<"username">> => Username, <<"password">> => ?PASSWORD}),

    lists:foreach(fun(RefusedPassword) ->
        panel_test_rest:assert_refused(
            ?ERR_ON_NODES(?ERR_BAD_VALUE_PASSWORD, Hosts),
            set_password(UserId, root, RefusedPassword)
        ),
        ?assertEqual({true, false}, {
            ozw_test_rpc:are_basic_credentials_valid(Username, ?PASSWORD),
            ozw_test_rpc:are_basic_credentials_valid(Username, RefusedPassword)
        })
    end, [<<>>, ?TOO_SHORT_PASSWORD]),

    panel_test_rest:assert_refused(
        ?ERR_ON_NODES(?ERROR_NOT_FOUND, Hosts),
        set_password(<<"unknown-user">>, root, <<"another password">>)
    ).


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
post(Panel, Path, Auth, Body) ->
    panel_test_rest:post(Panel, Path, #{auth => Auth, json => Body}).


%% @private
set_password(UserId, Auth, NewPassword) ->
    panel_test_rest:patch(zone, ?USER_PATH(UserId), #{
        auth => Auth, json => #{<<"newPassword">> => NewPassword}
    }).


%% @private
code({ok, Code, _Headers, _Body}) ->
    Code.


%% @private
ids({ok, _Code, _Headers, #{<<"ids">> := Ids} = Body}) when map_size(Body) == 1 ->
    lists:sort(Ids).


%% @private
%% The id of the user that a request created: the answer names it in its
%% body and at the end of its location.
created_user(Response) ->
    {ok, _, #{?HDR_LOCATION := Location}, #{<<"id">> := UserId}} = ?assertMatch(
        {ok, ?HTTP_201_CREATED, #{?HDR_LOCATION := _}, #{<<"id">> := _}}, Response
    ),
    Path = <<?REST_PATH_PREFIX, "zone/users/", UserId/binary>>,
    ?assertEqual(byte_size(Path), binary:longest_common_suffix([Location, Path])),
    UserId.


%%%===================================================================
%%% The users and the clusters as Onezone has them
%%%===================================================================


%% @private
cluster_id(Panel) ->
    [PanelNode | _] = panel_test_utils:get_panel_nodes(Panel),
    panel_test_rpc:get_cluster_id(PanelNode).


%% @private
hostnames_of_the_worker() ->
    [list_to_binary(utils:get_host(Node)) || Node <- oct_background:get_zone_nodes()].


%% @private
new_username() ->
    <<"user", (str_utils:rand_hex(6))/binary>>.


%% @private
username_and_full_name(#{<<"username">> := Username, <<"fullName">> := FullName}) ->
    {Username, FullName}.


%% @private
groups_with_the_user(UserId, GroupIds) ->
    [GroupId || GroupId <- GroupIds, lists:member(UserId, ozw_test_rpc:get_group_users(GroupId))].


%% @private
%% The credentials of a new member of the Onezone's cluster who may change it.
updater() ->
    member_of_the_clusters(ozw_test_rpc:create_user(), [zone], [?CLUSTER_UPDATE]).


%% @private
%% The credentials of a user of Onezone made a member, with the given
%% privileges, of the cluster of each of the panels.
member_of_the_clusters(UserId, Panels, Privileges) ->
    lists:foreach(fun(Panel) ->
        ozw_test_rpc:add_user_to_cluster(cluster_id(Panel), UserId, Privileges)
    end, Panels),
    {token, tokens_test_utils:create_access_token(UserId)}.
