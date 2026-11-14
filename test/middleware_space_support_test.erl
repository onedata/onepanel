%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of space support, down to the mocked
%%% process/1 of their handlers.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_space_support_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-define(HANDLERS, [
    space_support_create_middleware_handler
]).

-define(SPACE_ID, <<"space1">>).


%%%===================================================================
%%% Tests
%%%===================================================================


space_support_test_() ->
    {setup,
        fun() -> middleware_test_utils:setup(?HANDLERS) end,
        fun middleware_test_utils:teardown/1,
        {foreach, fun() -> middleware_test_utils:reset(?HANDLERS) end, [
            fun space_is_supported/0
        ]}
    }.


space_is_supported() ->
    middleware_test_utils:mock_process(space_support_create_middleware_handler, {ok, ?SPACE_ID}),

    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_201_CREATED,
            headers = #{<<"location">> => <<"/api/v3/onepanel/provider/spaces/space1">>},
            body = #{<<"id">> => ?SPACE_ID}
        }},
        middleware_test_utils:post(<<"/provider/spaces">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
            <<"token">> => <<"supportToken">>,
            <<"size">> => 1073741824,
            <<"storageId">> => <<"storage1">>
        })
    ),
    ?assertEqual(
        #{token => <<"supportToken">>, size => 1073741824, storageId => <<"storage1">>},
        middleware_test_utils:input_given_to_process(space_support_create_middleware_handler)
    ).
