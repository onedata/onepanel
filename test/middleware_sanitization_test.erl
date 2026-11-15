%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the sanitization of request bodies: for every REST route
%%% with a body spec, a body built from the spec is accepted, and the same
%%% body broken in one place is refused with the error that names the place.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_sanitization_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").


%%%===================================================================
%%% Tests
%%%===================================================================


sanitization_test_() ->
    [{title(Method, Path), fun() -> assert_sanitized_as_specified(BodySpec) end}
        || {Method, Path, BodySpec} <- routes_with_body_spec()].


%% @private
assert_sanitized_as_specified(BodySpec) ->
    lists:foreach(fun({Body, BrokenBodies}) ->
        ?assertMatch(#{}, sanitize(Body, BodySpec)),
        ?assertEqual([], [{BrokenBody, {expected, ExpError}, {got, sanitize(BrokenBody, BodySpec)}}
            || {BrokenBody, ExpError} <- BrokenBodies, sanitize(BrokenBody, BodySpec) /= ExpError])
    end, middleware_test_bodies:valid_and_broken(BodySpec)).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
routes_with_body_spec() ->
    lists:usort([{Method, Path, BodySpec}
        || {{_ClusterType, Method, Path}, #rest_req{data_spec = BodySpec}}
            <- middleware_test_utils:routes(),
           BodySpec /= #{}]).


%% @private
title(Method, Path) ->
    lists:flatten(io_lib:format("~ts ~ts", [Method, Path])).


%% @private
sanitize(Body, BodySpec) ->
    try
        onepanel_parser:parse(Body, BodySpec)
    catch throw:Error ->
        eunit_utils:erase_ctx_if_error(Error)
    end.
