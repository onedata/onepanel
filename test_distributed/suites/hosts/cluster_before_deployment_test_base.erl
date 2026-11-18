%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel of a Oneprovider answers about its cluster before
%%% the provider is registered, when Onezone knows no such cluster. Each test
%%% takes a panel node that has an emergency passphrase; a suite of a scenario
%%% with nothing deployed calls them.
%%% @end
%%%-------------------------------------------------------------------
-module(cluster_before_deployment_test_base).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").

%% tests
-export([
    cluster_is_not_described_before_the_registration/1,
    members_are_not_counted_before_the_registration/1,
    user_is_not_invited_before_the_registration/1
]).


%%%===================================================================
%%% Tests
%%%===================================================================


-spec cluster_is_not_described_before_the_registration(node()) -> ok.
cluster_is_not_described_before_the_registration(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND, panel_test_rest:get(PanelNode, <<"/cluster">>, #{auth => root})
    ).


-spec members_are_not_counted_before_the_registration(node()) -> ok.
members_are_not_counted_before_the_registration(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND,
        panel_test_rest:get(PanelNode, <<"/cluster/members_summary">>, #{auth => root})
    ).


-spec user_is_not_invited_before_the_registration(node()) -> ok.
user_is_not_invited_before_the_registration(PanelNode) ->
    panel_test_rest:assert_refused(
        ?ERROR_NOT_FOUND,
        panel_test_rest:post(PanelNode, <<"/cluster/invite_user_token">>, #{auth => root})
    ).
