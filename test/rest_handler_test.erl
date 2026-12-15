%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of what rest_handler makes of a route, its path bindings,
%%% a client and an input: the request context, and the call of the middleware.
%%% @end
%%%-------------------------------------------------------------------
-module(rest_handler_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-define(CLIENT, ?MEMBER_CLIENT([?CLUSTER_VIEW])).


%%%===================================================================
%%% Tests of build_req_ctx/3
%%%===================================================================


path_binding_becomes_the_id_of_the_gri_test() ->
    Route = #rest_req{method = 'GET', b_gri = #b_gri{
        type = onp_space, id = ?BINDING(id), aspect = instance
    }},
    ?assertEqual(
        #gri{type = onp_space, id = <<"space1">>, aspect = instance, scope = private},
        gri_of(rest_handler:build_req_ctx(Route, #{id => <<"space1">>}, ?CLIENT))
    ).


binding_inside_the_aspect_is_resolved_test() ->
    Route = #rest_req{method = 'GET', b_gri = #b_gri{
        type = onp_space, id = ?BINDING(id), aspect = {auto_cleaning_report, ?BINDING(report_id)}
    }},
    Bindings = #{id => <<"space1">>, report_id => <<"report1">>},
    ?assertEqual(
        #gri{
            type = onp_space, id = <<"space1">>,
            aspect = {auto_cleaning_report, <<"report1">>}, scope = private
        },
        gri_of(rest_handler:build_req_ctx(Route, Bindings, ?CLIENT))
    ).


gri_without_bindings_is_taken_as_declared_test() ->
    Route = #rest_req{method = 'GET', b_gri = #b_gri{
        type = onp_panel, id = undefined, aspect = health, scope = public
    }},
    ?assertEqual(
        #gri{type = onp_panel, id = undefined, aspect = health, scope = public},
        gri_of(rest_handler:build_req_ctx(Route, #{}, ?CLIENT))
    ).


method_decides_the_operation_test_() ->
    [{atom_to_list(Method), ?_assertEqual(ExpOperation, operation_of(rest_handler:build_req_ctx(
        #rest_req{method = Method, b_gri = #b_gri{type = onp_provider, aspect = instance}},
        #{}, ?CLIENT
    )))} || {Method, ExpOperation} <- [
        {'POST', create}, {'PUT', create}, {'GET', get}, {'PATCH', update}, {'DELETE', delete}
    ]].


context_carries_the_client_and_the_rest_interface_test() ->
    Route = #rest_req{method = 'GET', b_gri = #b_gri{type = onp_provider, aspect = instance}},
    ?assertMatch(
        #onp_req_ctx{interface = rest, client = ?CLIENT},
        rest_handler:build_req_ctx(Route, #{}, ?CLIENT)
    ).


%%%===================================================================
%%% Tests of handle_request/4
%%%===================================================================


handle_request_test_() ->
    {setup,
        fun() -> meck:new(middleware, [no_link]) end,
        fun(_) -> meck:unload(middleware) end,
        [
            fun middleware_gets_the_context_the_input_and_the_body_spec/0,
            fun answer_of_the_middleware_is_returned/0
        ]
    }.


middleware_gets_the_context_the_input_and_the_body_spec() ->
    meck:expect(middleware, handle, fun(_Ctx, _Input, _BodySpec) -> ok end),
    BodySpec = #{name => string},
    Input = #{<<"name">> => <<"provider1">>},
    Route = #rest_req{
        method = 'PATCH', b_gri = #b_gri{type = onp_provider, aspect = instance},
        data_spec = BodySpec
    },

    rest_handler:handle_request(Route, #{}, ?CLIENT, Input),

    ?assert(meck:called(middleware, handle, [
        rest_handler:build_req_ctx(Route, #{}, ?CLIENT), Input, BodySpec
    ])).


answer_of_the_middleware_is_returned() ->
    Answer = {ok, #rest_resp{code = ?HTTP_200_OK, body = #{<<"name">> => <<"provider1">>}}},
    meck:expect(middleware, handle, fun(_Ctx, _Input, _BodySpec) -> Answer end),
    Route = #rest_req{method = 'GET', b_gri = #b_gri{type = onp_provider, aspect = instance}},
    ?assertEqual(Answer, rest_handler:handle_request(Route, #{}, ?CLIENT, #{})).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
gri_of(#onp_req_ctx{gri = Gri}) ->
    Gri.


%% @private
operation_of(#onp_req_ctx{operation = Operation}) ->
    Operation.
