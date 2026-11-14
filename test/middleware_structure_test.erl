%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Checks that the REST routes, the router, the handlers and their aggregated
%%% types fit together, where neither the compiler nor dialyzer checks it.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_structure_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-define(HANDLER_BEHAVIOUR, middleware_handler_behaviour).
-define(HANDLER_NAME_SUFFIX, "_middleware_handler").
-define(MANDATORY_CALLBACKS, [
    {supported_interfaces, 1},
    {service_availability_requirements, 1},
    {preauthorize, 1},
    {validate, 1},
    {process, 1}
]).
-define(AGGREGATED_TYPES, [t, input, state, output]).


%%%===================================================================
%%% Tests
%%%===================================================================


every_route_has_a_handler_test() ->
    ?assertEqual([], [Route || {Route, _RestReq, undefined} <- routes_with_handlers()]).


every_handler_is_reached_by_a_route_test() ->
    ?assertEqual([], handlers() -- middleware_test_utils:routed_handlers()).


every_routed_handler_declares_the_behaviour_test() ->
    ?assertEqual([], middleware_test_utils:routed_handlers() -- handlers()).


handlers_and_only_handlers_are_named_as_handlers_test() ->
    NamedAsHandlers = [Module || Module <- onepanel_modules(),
        lists:suffix(?HANDLER_NAME_SUFFIX, atom_to_list(Module))],
    ?assertEqual(handlers(), NamedAsHandlers).


no_two_routes_share_a_method_and_a_path_test() ->
    Routes = [Route || {Route, _RestReq} <- middleware_test_utils:routes()],
    ?assertEqual([], Routes -- lists:usort(Routes)).


every_binding_of_a_route_has_its_segment_in_the_path_test() ->
    ?assertEqual([], [{Route, Binding}
        || {Route = {_ClusterType, _Method, Path}, #rest_req{b_gri = BoundGri}}
            <- middleware_test_utils:routes(),
           Binding <- bindings(BoundGri),
           not lists:member(<<":", (atom_to_binary(Binding))/binary>>, filename:split(Path))]).


handler_routed_in_one_cluster_type_refuses_the_other_test_() ->
    [{"in " ++ atom_to_list(OtherType), fun() ->
        onepanel_env:set(cluster_type, OtherType),
        ?assertEqual([], [Handler || {Handler, RestReq} <- routed_only_in(ClusterType, OtherType),
            Handler:supported_interfaces(any_req_ctx(RestReq)) /= false])
    end} || {ClusterType, OtherType} <- [{oneprovider, onezone}, {onezone, oneprovider}]].


handler_takes_an_input_exactly_when_its_route_has_a_body_spec_test() ->
    ?assertEqual([], [{Route, Handler}
        || {Route, #rest_req{data_spec = BodySpec}, Handler} <- routes_with_handlers(),
           Handler /= undefined, declares_no(input, Handler) /= (BodySpec == #{})]).


handler_translates_an_output_exactly_when_it_declares_one_test() ->
    ?assertEqual([], [Handler || Handler <- handlers(),
        declares_no(output, Handler) == exports(Handler, {translate_output, 2})]).


handler_types_aggregate_exactly_the_handlers_test_() ->
    [{atom_to_list(Type), ?_assertEqual(handlers(), aggregated_in(Type))}
        || Type <- ?AGGREGATED_TYPES].


every_handler_exports_the_mandatory_callbacks_test() ->
    ?assertEqual([], [{Handler, Callback}
        || Handler <- handlers(), Callback <- ?MANDATORY_CALLBACKS,
           not exports(Handler, Callback)]).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
routes_with_handlers() ->
    [{Route, RestReq, middleware_test_utils:handler_of(RestReq)}
        || {Route, RestReq} <- middleware_test_utils:routes()].


%% @private
%% The handlers that have a route in one cluster type and none in the other,
%% each with one of its routes.
routed_only_in(ClusterType, OtherType) ->
    RoutedIn = fun(Type) ->
        [{Handler, RestReq} || {{T, _Method, _Path}, RestReq, Handler} <- routes_with_handlers(),
            T == Type, Handler /= undefined]
    end,
    maps:to_list(maps:without(
        [Handler || {Handler, _RestReq} <- RoutedIn(OtherType)],
        maps:from_list(RoutedIn(ClusterType))
    )).


%% @private
%% The names of the path bindings that a route's GRI takes its id and the
%% value of its aspect from.
bindings(#b_gri{id = Id, aspect = Aspect}) ->
    [Name || ?BINDING(Name) <- [Id | case Aspect of
        {_AspectName, Value} -> [Value];
        _ -> []
    end]].


%% @private
%% A context for a callback that reads neither the bindings nor the client.
any_req_ctx(RestReq) ->
    rest_handler:build_req_ctx(RestReq, #{}, ?GUEST_CLIENT).


%% @private
%% The modules that implement the handler behaviour, sorted.
handlers() ->
    [Module || Module <- onepanel_modules(), lists:member(?HANDLER_BEHAVIOUR, behaviours(Module))].


%% @private
%% Read from the application's directory: under cover, which the project
%% enables, code:which/1 doesn't answer with a path.
onepanel_modules() ->
    Beams = filelib:wildcard(filename:join([code:lib_dir(onepanel), "ebin", "*.beam"])),
    lists:sort([list_to_atom(filename:basename(Beam, ".beam")) || Beam <- Beams]).


%% @private
beam(Module) ->
    filename:join([code:lib_dir(onepanel), "ebin", atom_to_list(Module) ++ ".beam"]).


%% @private
behaviours(Module) ->
    {ok, {Module, [{attributes, Attributes}]}} = beam_lib:chunks(beam(Module), [attributes]),
    proplists:get_value(behaviour, Attributes, []) ++ proplists:get_value(behavior, Attributes, []).


%% @private
exports(Module, Function) ->
    lists:member(Function, Module:module_info(exports)).


%% @private
%% Whether the module declares the type as `undefined', as a handler does for
%% an input or an output that it doesn't have.
declares_no(TypeName, Module) ->
    case type_definition(TypeName, Module) of
        {atom, _, undefined} -> true;
        _ -> false
    end.


%% @private
%% The handlers whose types the union `middleware_handler_types:Type()' lists, sorted.
aggregated_in(TypeName) ->
    Members = case type_definition(TypeName, middleware_handler_types) of
        {type, _, union, Types} -> Types;
        Type -> [Type]
    end,
    lists:sort([Module || {remote_type, _, [{atom, _, Module}, {atom, _, Name}, []]} <- Members,
        Name == TypeName]).


%% @private
%% Types don't survive into module_info/1, so they are read from the abstract
%% code of the beam.
type_definition(TypeName, Module) ->
    {ok, {Module, [{abstract_code, {raw_abstract_v1, Forms}}]}} =
        beam_lib:chunks(beam(Module), [abstract_code]),
    [Definition] = [Type || {attribute, _, type, {Name, Type, _Args}} <- Forms, Name == TypeName],
    Definition.
