%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the REST API needs a deployment for: who a request is taken
%%% for by its credentials, on the panel's own listener and through the proxy
%%% of the worker. Each case runs against the Onezone and the Oneprovider panel.
%%% @end
%%%-------------------------------------------------------------------
-module(api_authentication_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("ctool/include/privileges.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    root_authenticates_with_the_emergency_passphrase/1,
    wrong_basic_credentials_are_refused/1,
    cluster_member_authenticates_with_an_onezone_token/1,
    privileges_of_a_cluster_member_are_honoured/1,
    user_outside_the_cluster_is_refused/1,
    invalid_token_is_refused/1,
    request_without_credentials_is_taken_for_a_guest/1,
    peer_authenticates_with_an_invite_token/1,
    request_through_the_proxy_of_the_worker_reaches_the_panel/1
]).

all() -> [
    root_authenticates_with_the_emergency_passphrase,
    wrong_basic_credentials_are_refused,
    cluster_member_authenticates_with_an_onezone_token,
    privileges_of_a_cluster_member_are_honoured,
    user_outside_the_cluster_is_refused,
    invalid_token_is_refused,
    request_without_credentials_is_taken_for_a_guest,
    peer_authenticates_with_an_invite_token,
    request_through_the_proxy_of_the_worker_reaches_the_panel
].

-define(PANELS, [zone, krakow]).

%% An endpoint for any member of the cluster, answered by the panel alone.
-define(MEMBER_ENDPOINT, <<"/hosts">>).
%% An endpoint for anyone.
-define(PUBLIC_ENDPOINT, <<"/configuration">>).
%% An endpoint for a peer node or a member.
-define(PEER_ENDPOINT, <<"/cookie">>).
%% An endpoint that needs the update privilege and changes nothing of the cluster.
-define(INVITE_TOKENS_ENDPOINT, <<"/invite_tokens">>).


%%%===================================================================
%%% Tests
%%%===================================================================


root_authenticates_with_the_emergency_passphrase(_Config) ->
    foreach_panel(fun(Panel) ->
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, _},
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => root})
        )
    end).


wrong_basic_credentials_are_refused(_Config) ->
    foreach_panel(fun(Panel) ->
        lists:foreach(fun(Auth) ->
            assert_refused(
                ?ERR_UNAUTHORIZED(?ERR_BAD_BASIC_CREDENTIALS),
                panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => Auth})
            )
        end, [
            {basic, ?LOCAL_USERNAME, <<"badPassphrase">>},
            {basic, <<"badUsername">>, ?ONENV_EMERGENCY_PASSPHRASE}
        ])
    end).


cluster_member_authenticates_with_an_onezone_token(_Config) ->
    foreach_panel(fun(Panel) ->
        Token = create_cluster_member(Panel, []),
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, _},
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => {token, Token}})
        )
    end).


privileges_of_a_cluster_member_are_honoured(_Config) ->
    foreach_panel(fun(Panel) ->
        Privileged = create_cluster_member(Panel, [?CLUSTER_UPDATE]),
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, #{<<"inviteToken">> := _}},
            panel_test_rest:post(Panel, ?INVITE_TOKENS_ENDPOINT, #{auth => {token, Privileged}})
        ),

        OtherPrivileges = privileges:cluster_admin() -- [?CLUSTER_UPDATE],
        Unprivileged = create_cluster_member(Panel, OtherPrivileges),
        assert_refused(
            ?ERR_FORBIDDEN,
            panel_test_rest:post(Panel, ?INVITE_TOKENS_ENDPOINT, #{auth => {token, Unprivileged}})
        )
    end).


user_outside_the_cluster_is_refused(_Config) ->
    foreach_panel(fun(Panel) ->
        Token = tokens_test_utils:create_access_token(ozw_test_rpc:create_user()),
        assert_refused(
            ?ERR_UNAUTHORIZED(?ERR_TOKEN_SERVICE_FORBIDDEN(service_of(Panel))),
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => {token, Token}})
        )
    end).


invalid_token_is_refused(_Config) ->
    foreach_panel(fun(Panel) ->
        assert_refused(
            ?ERR_UNAUTHORIZED(?ERR_BAD_TOKEN),
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => {token, <<"badToken">>}})
        )
    end).


request_without_credentials_is_taken_for_a_guest(_Config) ->
    foreach_panel(fun(Panel) ->
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, _},
            panel_test_rest:get(Panel, ?PUBLIC_ENDPOINT, #{auth => none})
        ),
        ?assertMatch(
            {ok, ?HTTP_401_UNAUTHORIZED, _, _},
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => none})
        )
    end).


peer_authenticates_with_an_invite_token(_Config) ->
    foreach_panel(fun(Panel) ->
        InviteToken = panel_test_rpc:create_invite_token(panel_node(Panel)),
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, _},
            panel_test_rest:get(Panel, ?PEER_ENDPOINT, #{auth => {token, InviteToken}})
        )
    end).


request_through_the_proxy_of_the_worker_reaches_the_panel(_Config) ->
    foreach_panel(fun(Panel) ->
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, _},
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => root, proxy => true})
        )
    end).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{
        onenv_scenario = "1op"
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
foreach_panel(Fun) ->
    lists:foreach(Fun, ?PANELS).


%% @private
panel_node(Panel) ->
    hd(panel_test_utils:get_panel_nodes(Panel)).


%% @private
%% Creates a user of Onezone, makes it a member of the panel's cluster with the
%% privileges and returns its access token.
-spec create_cluster_member(oct_background:entity_selector(), [privileges:cluster_privilege()]) ->
    tokens:serialized().
create_cluster_member(Panel, Privileges) ->
    UserId = ozw_test_rpc:create_user(),
    ClusterId = panel_test_rpc:get_cluster_id(panel_node(Panel)),
    ozw_test_rpc:add_user_to_cluster(ClusterId, UserId, Privileges),
    tokens_test_utils:create_access_token(UserId).


%% @private
service_of(Panel) ->
    case oct_background:to_entity_id(Panel) of
        <<"onezone">> = EntityId -> ?SERVICE(?OZ_PANEL, EntityId);
        EntityId -> ?SERVICE(?OP_PANEL, EntityId)
    end.


%% @private
assert_refused(ExpError, {ok, Code, _Headers, Body}) ->
    ?assertEqual({errors:to_http_code(ExpError), ?REST_ERROR(ExpError)}, {Code, Body}).
