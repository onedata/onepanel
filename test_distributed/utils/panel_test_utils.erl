%%%--------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2024 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc
%%% Utilities of the suites for the cluster under test, the one a selector
%%% names: the nodes of its panels and workers, their hosts, and its members.
%%% @end
%%%--------------------------------------------------------------------
-module(panel_test_utils).
-author("Bartosz Walkowicz").

-include("cert_test_utils.hrl").
-include("names.hrl").
-include_lib("ctool/include/http/codes.hrl").
-include_lib("ctool/include/test/test_utils.hrl").
-include_lib("kernel/src/inet_dns.hrl").


%% API
-export([
    get_panel_nodes/1,
    get_worker_nodes/1,
    to_hostnames/1,
    hostnames/1,
    create_cluster_member/2,
    add_cluster_member/4
]).


%%%===================================================================
%%% API
%%%===================================================================


-spec get_panel_nodes(oct_background:entity_selector()) -> [node()].
get_panel_nodes(zone) -> oct_background:get_zone_panels();
get_panel_nodes(ProviderSelector) -> oct_background:get_provider_panels(ProviderSelector).


-spec get_worker_nodes(oct_background:entity_selector()) -> [node()].
get_worker_nodes(zone) -> oct_background:get_zone_nodes();
get_worker_nodes(ProviderSelector) -> oct_background:get_provider_nodes(ProviderSelector).


-spec to_hostnames([node()]) -> [binary()].
to_hostnames(Nodes) ->
    [list_to_binary(utils:get_host(Node)) || Node <- Nodes].


%%--------------------------------------------------------------------
%% @doc
%% Returns the hosts of the cluster's workers, sorted. An action that the
%% panel runs on one node of the cluster names only that node's host when it
%% fails (errorOnNodes), so the refusal names all these hosts only on a
%% cluster of one node.
%% @end
%%--------------------------------------------------------------------
-spec hostnames(oct_background:entity_selector()) -> [binary()].
hostnames(Selector) ->
    lists:sort(to_hostnames(get_worker_nodes(Selector))).


%%--------------------------------------------------------------------
%% @doc
%% Creates a user of Onezone, makes it a member, with the privileges, of
%% each cluster that a selector names, and returns its credentials.
%% @end
%%--------------------------------------------------------------------
-spec create_cluster_member(
    [oct_background:entity_selector()], [privileges:cluster_privilege()]
) ->
    panel_test_rest:request_auth().
create_cluster_member(Selectors, Privileges) ->
    add_cluster_member(ozw_test_rpc:create_user(), Selectors, Privileges, []).


%%--------------------------------------------------------------------
%% @doc
%% As create_cluster_member/2, for a given user, with a token that carries
%% the caveats.
%% @end
%%--------------------------------------------------------------------
-spec add_cluster_member(
    od_user:id(), [oct_background:entity_selector()], [privileges:cluster_privilege()],
    [caveats:caveat()]
) ->
    panel_test_rest:request_auth().
add_cluster_member(UserId, Selectors, Privileges, Caveats) ->
    lists:foreach(fun(Selector) ->
        ClusterId = panel_test_rpc:get_cluster_id(Selector),
        ozw_test_rpc:add_user_to_cluster(ClusterId, UserId, Privileges)
    end, Selectors),
    {token, tokens_test_utils:create_access_token(UserId, Caveats)}.
