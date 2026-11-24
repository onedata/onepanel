%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of what the middleware itself decides, whatever the endpoint:
%%% the order of its stages, whom it asks for authorization, and what it
%%% answers when a handler is missing, refuses or fails.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include_lib("ctool/include/aai/caveats.hrl").

-define(SUPPORT_HANDLER, space_support_create_middleware_handler).
-define(STORAGE_UPDATE_HANDLER, storage_instance_update_middleware_handler).
-define(HANDLERS, [?SUPPORT_HANDLER, ?STORAGE_UPDATE_HANDLER]).

-define(SUPPORT_REQUEST, #{
    <<"token">> => <<"supportToken">>,
    <<"size">> => 1073741824,
    <<"storageId">> => <<"storage1">>
}).

-define(ANY_SPACE_GRI, ?GRI_PATTERN(onp_space, <<"*">>, <<"*">>, '*')).

%% A member of the cluster who may support a space, authenticated with
%% a token that carries the caveats.
-define(MEMBER_CLIENT_WITH_TOKEN(Caveats), #client{
    role = member,
    privileges = [?CLUSTER_UPDATE],
    auth = #auth{subject = ?SUB(user, <<"user1">>), caveats = Caveats}
}).


%%%===================================================================
%%% Tests
%%%===================================================================


middleware_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun input_is_sanitized_before_the_client_is_authorized/0,
        fun root_is_not_asked_for_authorization/0,
        fun client_is_refused_when_preauthorize_crashes/0,
        fun token_limited_to_other_operations_is_refused/0,
        fun token_limited_to_the_operation_is_let_through/0,
        fun error_of_init_state_is_returned/0,
        fun request_that_no_handler_serves_is_not_supported/0,
        fun request_in_a_cluster_type_that_the_handler_refuses_is_not_supported/0
    ]}}.


input_is_sanitized_before_the_client_is_authorized() ->
    ?assertEqual(
        ?ERR_MISSING_REQUIRED_VALUE(<<"token">>),
        support_space(?GUEST_CLIENT, maps:remove(<<"token">>, ?SUPPORT_REQUEST))
    ).


root_is_not_asked_for_authorization() ->
    meck:expect(?SUPPORT_HANDLER, preauthorize, fun(_State) -> false end),
    ?assertEqual(ok, support_space(?ROOT_CLIENT, ?SUPPORT_REQUEST)),
    ?assertNot(meck:called(api_auth, check_authorization, '_')).


client_is_refused_when_preauthorize_crashes() ->
    meck:expect(?SUPPORT_HANDLER, preauthorize, fun(_State) -> error(crashed) end),
    ?assertEqual(
        ?ERR_FORBIDDEN,
        support_space(?MEMBER_CLIENT([?CLUSTER_UPDATE]), ?SUPPORT_REQUEST)
    ),
    ?assertEqual(
        ?ERR_UNAUTHORIZED(undefined),
        support_space(?GUEST_CLIENT, ?SUPPORT_REQUEST)
    ).


token_limited_to_other_operations_is_refused() ->
    Caveat = #cv_api{whitelist = [{?OP_PANEL, get, ?ANY_SPACE_GRI}]},
    ?assertEqual(
        ?ERR_UNAUTHORIZED(?ERR_TOKEN_CAVEAT_UNVERIFIED(Caveat)),
        support_space(?MEMBER_CLIENT_WITH_TOKEN([Caveat]), ?SUPPORT_REQUEST)
    ).


token_limited_to_the_operation_is_let_through() ->
    Caveat = #cv_api{whitelist = [{?OP_PANEL, create, ?ANY_SPACE_GRI}]},
    ?assertEqual(ok, support_space(?MEMBER_CLIENT_WITH_TOKEN([Caveat]), ?SUPPORT_REQUEST)).


error_of_init_state_is_returned() ->
    meck:expect(op_worker_storage, exists, fun(_StorageId) -> false end),
    ?assertEqual(
        ?ERROR_NOT_FOUND,
        middleware_test_utils:patch(<<"/provider/storages/storage1">>, ?ROOT_CLIENT, #{
            <<"storage1">> => #{<<"type">> => <<"posix">>}
        })
    ),
    ?assertNot(meck:called(?STORAGE_UPDATE_HANDLER, process, '_')).


request_that_no_handler_serves_is_not_supported() ->
    ?assertEqual(?ERROR_NOT_SUPPORTED, middleware:handle(#onp_req_ctx{
        interface = rest,
        operation = get,
        client = ?ROOT_CLIENT,
        gri = #gri{type = onp_space, id = undefined, aspect = no_such_aspect}
    }, #{}, #{})).


request_in_a_cluster_type_that_the_handler_refuses_is_not_supported() ->
    middleware_test_utils:in_cluster(onezone),
    ?assertEqual(?ERROR_NOT_SUPPORTED, middleware:handle(#onp_req_ctx{
        interface = rest,
        operation = create,
        client = ?ROOT_CLIENT,
        gri = #gri{type = onp_space, id = undefined, aspect = support}
    }, ?SUPPORT_REQUEST, rest_model:space_support_request_model())).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(?HANDLERS),
    meck:new([api_auth, op_worker_storage], [passthrough, no_link]).


%% @private
reset() ->
    middleware_test_utils:reset(?HANDLERS),
    meck:reset([api_auth, op_worker_storage]),
    meck:expect(?SUPPORT_HANDLER, preauthorize, fun(State) -> meck:passthrough([State]) end),
    middleware_test_utils:mock_process(?SUPPORT_HANDLER, ok).


%% @private
support_space(Client, Body) ->
    middleware_test_utils:post(<<"/provider/spaces">>, Client, Body).
