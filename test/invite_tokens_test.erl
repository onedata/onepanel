%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of invite_tokens on the node's own database: each token carries
%%% a nonce of its own, and the panel knows the nonces that it issued.
%%% @end
%%%-------------------------------------------------------------------
-module(invite_tokens_test).
-author("Bartosz Walkowicz").

-include_lib("eunit/include/eunit.hrl").


%%%===================================================================
%%% Tests
%%%===================================================================


invite_tokens_test_() ->
    {foreach, fun start/0, fun stop/1, [{timeout, 30, Test} || Test <- [
        fun each_token_carries_a_nonce_of_its_own/0,
        fun nonce_of_a_token_is_known_to_the_panel/0
    ]]}.


each_token_carries_a_nonce_of_its_own() ->
    {ok, Token1} = invite_tokens:create(),
    {ok, Token2} = invite_tokens:create(),
    ?assertNotEqual(invite_tokens:get_nonce(Token1), invite_tokens:get_nonce(Token2)).


nonce_of_a_token_is_known_to_the_panel() ->
    {ok, Token} = invite_tokens:create(),
    ?assert(authorization_nonce:verify(invite_tokens:get_nonce(Token))),
    ?assertNot(authorization_nonce:verify(<<"nonceOfAnotherPanel">>)).


%%%===================================================================
%%% Setup and teardown
%%%===================================================================


start() ->
    error_logger:tty(false),
    onepanel_env:set(rpc_timeout, 1000),
    onepanel_env:set(create_tables_timeout, 10000),
    ?assertEqual(ok, service_onepanel:init_cluster(#{})).


stop(_) ->
    ?assertEqual(ok, service_onepanel:reset_node(#{})).
