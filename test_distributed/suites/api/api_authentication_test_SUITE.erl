%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the REST API needs a deployment for: who a request is taken
%%% for by its credentials, on the panel's own listener, and what the proxy of
%%% the worker passes on to the panel with root's passphrase: the method, the
%%% query string, the body and the answer. One case, without credentials,
%%% shows that a request sent through the proxy goes to the worker's port.
%%% Each case runs against the Onezone and the Oneprovider panel, but for
%%% the query with a token that can't be read, which is sent to the
%%% Oneprovider's panel alone.
%%% @end
%%%-------------------------------------------------------------------
-module(api_authentication_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include("http/gui_paths.hrl").
-include_lib("ctool/include/aai/caveats.hrl").
-include_lib("ctool/include/graph_sync/gri.hrl").
-include_lib("ctool/include/privileges.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").

%% exported for CT
-export([all/0, init_per_suite/1, end_per_suite/1]).

%% tests
-export([
    root_authenticates_with_the_emergency_passphrase/1,
    root_authenticates_with_the_token_of_its_gui_session/1,
    forged_token_of_a_gui_session_is_refused/1,
    wrong_basic_credentials_are_refused/1,
    cluster_member_authenticates_with_an_onezone_token/1,
    privileges_of_a_cluster_member_are_honoured/1,
    api_caveat_of_a_token_limits_what_it_authorizes/1,
    user_outside_the_cluster_is_refused/1,
    invalid_token_is_refused/1,
    request_without_credentials_is_taken_for_a_guest/1,
    peer_authenticates_with_an_invite_token/1,
    request_through_the_proxy_goes_to_the_worker/1,
    request_through_the_proxy_of_the_worker_reaches_the_panel/1,
    change_through_the_proxy_of_the_worker_reaches_the_panel/1,
    query_through_the_proxy_of_the_worker_reaches_the_panel/1
]).

all() -> [
    root_authenticates_with_the_emergency_passphrase,
    root_authenticates_with_the_token_of_its_gui_session,
    forged_token_of_a_gui_session_is_refused,
    wrong_basic_credentials_are_refused,
    cluster_member_authenticates_with_an_onezone_token,
    privileges_of_a_cluster_member_are_honoured,
    api_caveat_of_a_token_limits_what_it_authorizes,
    user_outside_the_cluster_is_refused,
    invalid_token_is_refused,
    request_without_credentials_is_taken_for_a_guest,
    peer_authenticates_with_an_invite_token,
    request_through_the_proxy_goes_to_the_worker,
    request_through_the_proxy_of_the_worker_reaches_the_panel,
    change_through_the_proxy_of_the_worker_reaches_the_panel,
    query_through_the_proxy_of_the_worker_reaches_the_panel
].

-define(PROVIDER_SELECTOR, krakow).
-define(PANELS, [zone, ?PROVIDER_SELECTOR]).

%% An endpoint for any member of the cluster, answered by the panel alone.
-define(MEMBER_ENDPOINT, <<"/hosts">>).
%% An endpoint for anyone.
-define(PUBLIC_ENDPOINT, <<"/configuration">>).
%% An endpoint for a peer node or a member.
-define(PEER_ENDPOINT, <<"/cookie">>).
%% An endpoint that needs the update privilege and changes nothing of the cluster.
-define(INVITE_TOKENS_ENDPOINT, <<"/invite_tokens">>).
%% The markers of the deployment's progress, which root may change.
-define(PROGRESS_PATH, <<"/progress">>).
%% A DNS check, answered from a cache unless the query asks for a new one.
-define(DNS_CHECK_PATH, <<"/dns_check">>).
%% The time of a DNS check is given to the second.
-define(DNS_CHECK_TIME_RESOLUTION, timer:seconds(1)).
%% The Onezone of a Oneprovider, or the one that a registration token names.
-define(ONEZONE_INFO_PATH, <<"/provider/onezone_info">>).


%%%===================================================================
%%% Tests
%%%===================================================================


root_authenticates_with_the_emergency_passphrase(_Config) ->
    foreach_panel(fun(Panel) ->
        ?assertMatch(
            {Panel, {ok, ?HTTP_200_OK, _, _}},
            {Panel, panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => root})}
        )
    end).


%% The GUI logs in with the passphrase and authorizes its requests with the
%% token of its session.
root_authenticates_with_the_token_of_its_gui_session(_Config) ->
    foreach_panel(fun(Panel) ->
        Token = log_in_to_the_gui_as_root(Panel),
        ?assertMatch(
            {Panel, {ok, ?HTTP_200_OK, _, _}},
            {Panel, panel_test_rest:get(
                panel_node(Panel), ?MEMBER_ENDPOINT, #{auth => {token, Token}}
            )}
        )
    end).


%% A token names its session and is one of the tokens issued for it.
forged_token_of_a_gui_session_is_refused(_Config) ->
    foreach_panel(fun(Panel) ->
        [Prefix, SessionId, _Issued] = binary:split(
            log_in_to_the_gui_as_root(Panel), <<?ONEPANEL_TOKEN_SEPARATOR>>, [global]
        ),
        Forged = str_utils:join_binary(
            [Prefix, SessionId, <<"forged">>], <<?ONEPANEL_TOKEN_SEPARATOR>>
        ),
        panel_test_rest:assert_refused(
            Panel,
            ?ERR_UNAUTHORIZED(?ERR_TOKEN_INVALID),
            panel_test_rest:get(panel_node(Panel), ?MEMBER_ENDPOINT, #{auth => {token, Forged}})
        )
    end).


wrong_basic_credentials_are_refused(_Config) ->
    foreach_panel(fun(Panel) ->
        lists:foreach(fun(Auth) ->
            panel_test_rest:assert_refused(
                {Panel, panel_test_rest:auth_label(Auth)},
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
        Member = panel_test_utils:create_cluster_member([Panel], []),
        ?assertMatch(
            {Panel, {ok, ?HTTP_200_OK, _, _}},
            {Panel, panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => Member})}
        )
    end).


privileges_of_a_cluster_member_are_honoured(_Config) ->
    foreach_panel(fun(Panel) ->
        Privileged = panel_test_utils:create_cluster_member([Panel], [?CLUSTER_UPDATE]),
        ?assertMatch(
            {Panel, {ok, ?HTTP_200_OK, _, #{<<"inviteToken">> := _}}},
            {Panel, panel_test_rest:post(Panel, ?INVITE_TOKENS_ENDPOINT, #{auth => Privileged})}
        ),

        OtherPrivileges = privileges:cluster_admin() -- [?CLUSTER_UPDATE],
        Unprivileged = panel_test_utils:create_cluster_member([Panel], OtherPrivileges),
        panel_test_rest:assert_refused(
            Panel,
            ?ERR_FORBIDDEN,
            panel_test_rest:post(Panel, ?INVITE_TOKENS_ENDPOINT, #{auth => Unprivileged})
        )
    end).


%% The token's own limits, which Onezone hands over with its subject, apply
%% to the panel's endpoints: an API caveat lets through only what it lists.
%% The panel reads the user's details from Onezone with the token itself, so
%% the caveat lets that through too.
api_caveat_of_a_token_limits_what_it_authorizes(_Config) ->
    foreach_panel(fun(Panel) ->
        Caveat = #cv_api{whitelist = [
            {service_type_of(Panel), get, ?GRI_PATTERN(onp_panel, <<"*">>, <<"cookie">>)},
            {?OZ_WORKER, get, ?GRI_PATTERN(od_user, <<"*">>, <<"*">>, '*')}
        ]},
        Member = panel_test_utils:add_cluster_member(
            ozw_test_rpc:create_user(), [Panel], [], [Caveat]
        ),
        ?assertMatch(
            {Panel, {ok, ?HTTP_200_OK, _, _}},
            {Panel, panel_test_rest:get(Panel, ?PEER_ENDPOINT, #{auth => Member})}
        ),
        panel_test_rest:assert_refused(
            Panel,
            ?ERR_UNAUTHORIZED(?ERR_TOKEN_CAVEAT_UNVERIFIED(Caveat)),
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => Member})
        )
    end).


user_outside_the_cluster_is_refused(_Config) ->
    foreach_panel(fun(Panel) ->
        Token = tokens_test_utils:create_access_token(ozw_test_rpc:create_user()),
        panel_test_rest:assert_refused(
            Panel,
            ?ERR_UNAUTHORIZED(?ERR_TOKEN_SERVICE_FORBIDDEN(service_of(Panel))),
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => {token, Token}})
        )
    end).


invalid_token_is_refused(_Config) ->
    foreach_panel(fun(Panel) ->
        panel_test_rest:assert_refused(
            Panel,
            ?ERR_UNAUTHORIZED(?ERR_BAD_TOKEN),
            panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => {token, <<"badToken">>}})
        )
    end).


request_without_credentials_is_taken_for_a_guest(_Config) ->
    foreach_panel(fun(Panel) ->
        ?assertMatch(
            {Panel, {ok, ?HTTP_200_OK, _, _}},
            {Panel, panel_test_rest:get(Panel, ?PUBLIC_ENDPOINT, #{auth => none})}
        ),
        ?assertMatch(
            {Panel, {ok, ?HTTP_401_UNAUTHORIZED, _, _}},
            {Panel, panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => none})}
        )
    end).


peer_authenticates_with_an_invite_token(_Config) ->
    foreach_panel(fun(Panel) ->
        InviteToken = panel_test_rpc:create_invite_token(panel_node(Panel)),
        ?assertMatch(
            {Panel, {ok, ?HTTP_200_OK, _, _}},
            {Panel, panel_test_rest:get(Panel, ?PEER_ENDPOINT, #{auth => {token, InviteToken}})}
        )
    end).


%% A request sent with proxy => true goes to the worker's port: the worker's
%% own configuration comes back, which the panel's listener doesn't give.
%% Without this case, the cases through the proxy below would pass as well if
%% their requests went straight to the panel.
request_through_the_proxy_goes_to_the_worker(_Config) ->
    foreach_panel(fun(Panel) ->
        {Path, Key} = configuration_of_the_worker(Panel),
        ?assertMatch(
            {Panel, {?HTTP_200_OK, #{Key := _}}},
            {Panel, panel_test_rest:code_and_body(
                panel_test_rest:get(Panel, Path, #{proxy => true, rest_prefix => false})
            )}
        ),
        ?assertNotMatch(
            {Panel, {_, #{Key := _}}},
            {Panel, panel_test_rest:code_and_body(
                panel_test_rest:get(Panel, Path, #{rest_prefix => false})
            )}
        )
    end).


%% The worker passes the panel's answer back whole: its code and its body.
request_through_the_proxy_of_the_worker_reaches_the_panel(_Config) ->
    foreach_panel(fun(Panel) ->
        Proxied = panel_test_rest:get(Panel, ?MEMBER_ENDPOINT, #{auth => root, proxy => true}),
        ?assertEqual(
            {Panel, {?HTTP_200_OK, cluster_management_test_utils:get_all_hosts(Panel)}},
            {Panel, panel_test_rest:code_and_body(Proxied)}
        )
    end).


%% A write through the proxy reaches the panel with its method and its body;
%% the change is read and undone on the panel's own listener.
change_through_the_proxy_of_the_worker_reaches_the_panel(_Config) ->
    foreach_panel(fun(Panel) ->
        Progress = #{<<"dnsCheck">> := Checked} = progress(Panel),
        try
            ?assertMatch(
                {Panel, {ok, ?HTTP_204_NO_CONTENT, _, _}},
                {Panel, panel_test_rest:patch(Panel, ?PROGRESS_PATH, #{
                    auth => root, proxy => true, json => #{<<"dnsCheck">> => not Checked}
                })}
            ),
            ?assertEqual(
                {Panel, Progress#{<<"dnsCheck">> => not Checked}}, {Panel, progress(Panel)}
            )
        after
            panel_test_rest:patch(Panel, ?PROGRESS_PATH, #{
                auth => root, json => #{<<"dnsCheck">> => Checked}
            })
        end,
        ?assertEqual({Panel, Progress}, {Panel, progress(Panel)})
    end).


%% A query string through the proxy reaches the panel's input. A token that
%% can't be read is refused; without the query, the registered Oneprovider
%% would describe its Onezone. A forced DNS check is a new one; without the
%% query, the cached one would come back.
query_through_the_proxy_of_the_worker_reaches_the_panel(_Config) ->
    panel_test_rest:assert_refused(
        ?ERR_BAD_VALUE_TOKEN(<<"token">>, ?ERR_BAD_TOKEN),
        panel_test_rest:get(
            ?PROVIDER_SELECTOR, <<?ONEZONE_INFO_PATH/binary, "?token=notAToken">>,
            #{auth => root, proxy => true}
        )
    ),

    foreach_panel(fun(Panel) ->
        Cached = time_of_dns_check(Panel, ?DNS_CHECK_PATH, false),
        timer:sleep(?DNS_CHECK_TIME_RESOLUTION),
        Forced = time_of_dns_check(Panel, <<?DNS_CHECK_PATH/binary, "?forceCheck=true">>, true),
        ?assertNotEqual({Panel, Cached}, {Panel, Forced})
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
%% The path of the worker's configuration in the panel's cluster, and a key
%% that only the worker's configuration has.
configuration_of_the_worker(zone) ->
    {<<"/api/v3/onezone/configuration">>, <<"compatibleOneproviderVersions">>};
configuration_of_the_worker(?PROVIDER_SELECTOR) ->
    {<<"/api/v3/oneprovider/configuration">>, <<"compatibleOnezoneVersions">>}.


%% @private
panel_node(Panel) ->
    hd(panel_test_utils:get_panel_nodes(Panel)).


%% @private
%% The markers of the deployment's progress, read on the panel's own listener.
progress(Panel) ->
    {ok, ?HTTP_200_OK, _, Progress} = panel_test_rest:get(Panel, ?PROGRESS_PATH, #{auth => root}),
    Progress.


%% @private
time_of_dns_check(Panel, Path, Proxy) ->
    {Panel, {ok, _, _, #{<<"timestamp">> := Time}}} = ?assertMatch(
        {Panel, {ok, ?HTTP_200_OK, _, #{<<"timestamp">> := _}}},
        {Panel, panel_test_rest:get(Panel, Path, #{auth => root, proxy => Proxy})}
    ),
    Time.


%% @private
%% Logs in to the GUI of the panel with the emergency passphrase, as the GUI
%% does, and returns the token of the session. Both requests go to one node,
%% which keeps the session.
-spec log_in_to_the_gui_as_root(oct_background:entity_selector()) -> binary().
log_in_to_the_gui_as_root(Panel) ->
    Node = panel_node(Panel),
    {ok, ?HTTP_204_NO_CONTENT, #{?HDR_SET_COOKIE := SetCookie}, _} = panel_test_rest:post(
        Node, <<?LOGIN_PATH>>, #{auth => root, rest_prefix => false}
    ),
    CookieKey = panel_test_rpc:call(Node, gui_session_plugin, session_cookie_key, []),
    {CookieKey, SessionId} = proplists:lookup(CookieKey, hackney_cookie:parse_cookie(SetCookie)),
    {ok, ?HTTP_200_OK, _, #{<<"token">> := Token}} = panel_test_rest:post(
        Node, <<?GUI_PREAUTHORIZE_PATH>>, #{
            rest_prefix => false,
            headers => #{?HDR_COOKIE => <<CookieKey/binary, "=", SessionId/binary>>}
        }
    ),
    Token.


%% @private
service_of(Panel) ->
    ?SERVICE(service_type_of(Panel), oct_background:to_entity_id(Panel)).


%% @private
service_type_of(Panel) ->
    case oct_background:to_entity_id(Panel) of
        <<"onezone">> -> ?OZ_PANEL;
        _ -> ?OP_PANEL
    end.
