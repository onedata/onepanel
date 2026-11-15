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

-define(LIST_HANDLER, space_list_get_middleware_handler).
-define(DETAILS_HANDLER, space_instance_get_middleware_handler).
-define(SUPPORT_HANDLER, space_support_create_middleware_handler).
-define(MODIFY_HANDLER, space_support_update_middleware_handler).
-define(REVOKE_HANDLER, space_support_delete_middleware_handler).
-define(HANDLERS, [
    ?LIST_HANDLER, ?DETAILS_HANDLER, ?SUPPORT_HANDLER, ?MODIFY_HANDLER, ?REVOKE_HANDLER
]).

-define(ENDPOINTS, [
    {'GET', <<"/provider/spaces">>},
    {'POST', <<"/provider/spaces">>},
    {'GET', <<"/provider/spaces/space1">>},
    {'PATCH', <<"/provider/spaces/space1">>},
    {'DELETE', <<"/provider/spaces/space1">>}
]).
%% GET refuses an unsupported space too, but in process/1, which is mocked here.
-define(ENDPOINTS_VALIDATING_THE_SPACE_SUPPORT, [
    {'PATCH', <<"/provider/spaces/space1">>},
    {'DELETE', <<"/provider/spaces/space1">>}
]).


%%%===================================================================
%%% Tests
%%%===================================================================


space_support_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun spaces_are_listed/0,
        fun details_of_a_space_are_returned/0,
        fun space_is_supported/0,
        fun support_of_a_space_is_modified/0,
        fun support_of_a_space_is_revoked/0
    ]
    ++ modifying_and_revoking_need_the_space_to_be_supported()
    ++ every_endpoint_needs_op_worker_healthy()
    ++ every_endpoint_needs_the_other_services_healthy()
    }}.


spaces_are_listed() ->
    middleware_test_utils:mock_process(?LIST_HANDLER, {ok, [<<"space1">>, <<"space2">>]}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = #{<<"ids">> => [<<"space1">>, <<"space2">>]}}},
        middleware_test_utils:get(<<"/provider/spaces">>, ?MEMBER_CLIENT([]))
    ).


details_of_a_space_are_returned() ->
    Details = #{<<"id">> => <<"space1">>, <<"name">> => <<"Space One">>},
    middleware_test_utils:mock_process(?DETAILS_HANDLER, {ok, Details}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Details}},
        middleware_test_utils:get(<<"/provider/spaces/space1">>, ?MEMBER_CLIENT([]))
    ).


space_is_supported() ->
    middleware_test_utils:mock_process(?SUPPORT_HANDLER, {ok, <<"space1">>}),

    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_201_CREATED,
            headers = #{<<"location">> => <<"/api/v3/onepanel/provider/spaces/space1">>},
            body = #{<<"id">> => <<"space1">>}
        }},
        middleware_test_utils:post(<<"/provider/spaces">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
            <<"token">> => <<"supportToken">>,
            <<"size">> => 1073741824,
            <<"storageId">> => <<"storage1">>
        })
    ),
    ?assertEqual(
        #{token => <<"supportToken">>, size => 1073741824, storageId => <<"storage1">>},
        middleware_test_utils:input_given_to_process(?SUPPORT_HANDLER)
    ).


support_of_a_space_is_modified() ->
    middleware_test_utils:mock_process(?MODIFY_HANDLER, ok),

    ?assertEqual(ok, middleware_test_utils:patch(
        <<"/provider/spaces/space1">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
            <<"size">> => 2147483648,
            <<"autoStorageImportConfig">> => #{
                <<"continuousScan">> => true,
                <<"scanInterval">> => 60
            }
        }
    )),
    ?assertEqual(
        #{
            size => 2147483648,
            autoStorageImportConfig => #{continuousScan => true, scanInterval => 60}
        },
        middleware_test_utils:input_given_to_process(?MODIFY_HANDLER)
    ).


support_of_a_space_is_revoked() ->
    middleware_test_utils:mock_process(?REVOKE_HANDLER, ok),
    ?assertEqual(ok, middleware_test_utils:delete(
        <<"/provider/spaces/space1">>, ?MEMBER_CLIENT([?CLUSTER_UPDATE])
    )).


%% @private
modifying_and_revoking_need_the_space_to_be_supported() ->
    [{title("unsupported space", Endpoint), fun() ->
        Error = ?ERR_ON_NODES(?ERROR_NOT_FOUND, [<<"host1">>]),
        meck:expect(middleware_handler_utils, service_exec,
            fun(?SERVICE_OP, get_space_details, #{id := <<"space1">>}) -> throw(Error) end),
        ?assertEqual(Error, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT))
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS_VALIDATING_THE_SPACE_SUPPORT].


%% @private
every_endpoint_needs_op_worker_healthy() ->
    [{title("op-worker down", Endpoint), fun() ->
        meck:expect(service, is_healthy, fun(?SERVICE_OPW) -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS].


%% @private
every_endpoint_needs_the_other_services_healthy() ->
    [{title("another service down", Endpoint), fun() ->
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(?HANDLERS),
    meck:new(middleware_handler_utils, [passthrough, no_link]).


%% @private
%% Before each test the space is supported and no process/1 is mocked.
reset() ->
    middleware_test_utils:reset(?HANDLERS),
    meck:reset(middleware_handler_utils),
    meck:expect(middleware_handler_utils, service_exec,
        fun(?SERVICE_OP, get_space_details, _Ctx) -> ok end).


%% @private
title(Condition, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [Condition, Method, Path])).
