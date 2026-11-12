%%%--------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc
%%% Unit tests for clusters module.
%%% @end
%%%--------------------------------------------------------------------
-module(clusters_test).
-author("Bartosz Walkowicz").

-ifdef(TEST).

-include("modules/errors.hrl").
-include_lib("ctool/include/http/codes.hrl").
-include_lib("eunit/include/eunit.hrl").

-define(PROVIDER_ID, <<"provider-id">>).


fetch_remote_provider_info_test_() ->
    {foreach,
        fun start/0,
        fun stop/1,
        [
            {"error of a 403 is read under its key", fun error_of_403_is_read_under_its_key/0},
            {"error of another code is read too", fun error_of_another_code_is_read_too/0},
            {"404 stays not found", fun not_found_stays_not_found/0}
        ]
    }.


error_of_403_is_read_under_its_key() ->
    mock_onezone_answer(?HTTP_403_FORBIDDEN, ?ERR_FORBIDDEN),
    ?assertThrow(?ERR_FORBIDDEN, fetch()).


error_of_another_code_is_read_too() ->
    % such as a token that expired since the request began
    mock_onezone_answer(?HTTP_401_UNAUTHORIZED, ?ERR_UNAUTHORIZED(undefined)),
    ?assertThrow(?ERR_UNAUTHORIZED(undefined), fetch()).


not_found_stays_not_found() ->
    mock_onezone_answer(?HTTP_404_NOT_FOUND, ?ERROR_NOT_FOUND),
    ?assertThrow(?ERROR_NOT_FOUND, fetch()).


%%%===================================================================
%%% Internal functions
%%%===================================================================


start() ->
    meck:new(oz_endpoint, [non_strict]).


stop(_) ->
    ?assert(meck:validate(oz_endpoint)),
    meck:unload().


mock_onezone_answer(Code, Error) ->
    % Onezone sends its error under the key "error" (rest_handler:send_error_response/2)
    Body = json_utils:encode(#{<<"error">> => errors:to_json(Error)}),
    meck:expect(oz_endpoint, request, fun(_, _, get) -> {ok, Code, #{}, Body} end).


fetch() ->
    clusters:fetch_remote_provider_info({rest, rest_auth}, ?PROVIDER_ID).

-endif.
