%%%--------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc
%%% Unit tests for clusters module: how it reads Onezone's answers.
%%% @end
%%%--------------------------------------------------------------------
-module(clusters_test).
-author("Bartosz Walkowicz").

-ifdef(TEST).

-include("modules/errors.hrl").
-include_lib("ctool/include/http/codes.hrl").
-include_lib("eunit/include/eunit.hrl").

-define(PROVIDER_ID, <<"provider-id">>).
-define(CLUSTER_ID, <<"cluster-id">>).
-define(ZONE_DOMAIN, <<"zone.example.com">>).
-define(PROXY_PAGE, <<"<html><body>Proxy error</body></html>">>).

% fetch_remote_provider_info/2 throws the error, and get_details/2 returns it, the
% way the module's other calls through zone_rest/5 do
-define(READERS, [fetch_remote_provider_info, get_details]).


error_answer_test_() ->
    {foreach,
        fun start/0,
        fun stop/1,
        [
            {lists:flatten(io_lib:format("~ts: ~ts", [Reader, Description])), fun() ->
                onezone_answers(Code, Body),
                assert_error(Expected, error_of(Reader))
            end}
            || {Description, Code, Body, Expected} <- error_answers(), Reader <- ?READERS
        ]
    }.


error_answers() ->
    [
        {"Onezone's error of a 403", ?HTTP_403_FORBIDDEN, error_json(?ERR_FORBIDDEN), ?ERR_FORBIDDEN},
        % such as a token that expired since the request began
        {"Onezone's error of a 401", ?HTTP_401_UNAUTHORIZED,
            error_json(?ERR_UNAUTHORIZED(undefined)), ?ERR_UNAUTHORIZED(undefined)},
        {"Onezone's error of a 503", ?HTTP_503_SERVICE_UNAVAILABLE,
            error_json(?ERR_SERVICE_UNAVAILABLE), ?ERR_SERVICE_UNAVAILABLE},
        % Onezone answers its own crash so
        {"a bare 500", ?HTTP_500_INTERNAL_SERVER_ERROR, <<>>, internal_server_error}
    ] ++ [
        {lists:flatten(io_lib:format("a proxy's page of a ~B", [Code])), Code, ?PROXY_PAGE,
            ?ERR_NO_CONNECTION_TO_ONEZONE(?ZONE_DOMAIN)}
        || Code <- [?HTTP_502_BAD_GATEWAY, ?HTTP_503_SERVICE_UNAVAILABLE, ?HTTP_504_GATEWAY_TIMEOUT]
    ].


other_answers_test_() ->
    {foreach,
        fun start/0,
        fun stop/1,
        [
            fun cluster_details_are_read/0,
            fun not_found_of_a_provider_is_not_found/0,
            fun answer_without_an_error_is_logged_with_its_code/0,
            fun answer_with_a_tilde_is_logged_as_it_is/0,
            fun long_answer_is_logged_truncated/0
        ]
    }.


cluster_details_are_read() ->
    onezone_answers(?HTTP_200_OK, json_utils:encode(#{<<"type">> => <<"oneprovider">>})),
    ?assertEqual(
        {ok, #{type => <<"oneprovider">>, id => ?CLUSTER_ID, serviceId => ?CLUSTER_ID}},
        clusters:get_details({rest, rest_auth}, ?CLUSTER_ID)
    ).


not_found_of_a_provider_is_not_found() ->
    onezone_answers(?HTTP_404_NOT_FOUND, error_json(?ERROR_NOT_FOUND)),
    ?assertEqual(?ERROR_NOT_FOUND, error_of(fetch_remote_provider_info)).


answer_without_an_error_is_logged_with_its_code() ->
    onezone_answers(?HTTP_500_INTERNAL_SERVER_ERROR, <<>>),
    capture_logs(),
    error_of(fetch_remote_provider_info),
    assert_logged("Onezone answered 500").


answer_with_a_tilde_is_logged_as_it_is() ->
    onezone_answers(?HTTP_500_INTERNAL_SERVER_ERROR, <<"<p>~bob's page</p>">>),
    capture_logs(),
    ?assertMatch(?ERR_INTERNAL_SERVER_ERROR(_), error_of(fetch_remote_provider_info)),
    assert_logged("<p>~bob's page</p>").


long_answer_is_logged_truncated() ->
    onezone_answers(?HTTP_500_INTERNAL_SERVER_ERROR,
        <<"<html>", (binary:copy(<<"x">>, 2000))/binary, "</html>">>),
    capture_logs(),
    error_of(fetch_remote_provider_info),
    Log = logged(),
    ?assertNotEqual(nomatch, string:find(Log, "[truncated]")),
    ?assertEqual(nomatch, string:find(Log, "</html>")).


%%%===================================================================
%%% Internal functions
%%%===================================================================


start() ->
    meck:new(oz_endpoint, [non_strict]),
    meck:new(service_oneprovider, [non_strict]),
    meck:expect(service_oneprovider, get_oz_domain, fun() -> ?ZONE_DOMAIN end).


stop(_) ->
    ?assert(meck:validate(oz_endpoint)),
    meck:unload().


onezone_answers(Code, Body) ->
    Answer = {ok, Code, #{}, Body},
    meck:expect(oz_endpoint, request, fun(_Auth, _Urn, get) -> Answer end),
    meck:expect(oz_endpoint, request, fun(_Auth, _Urn, get, _Body) -> Answer end).


error_json(Error) ->
    % Onezone sends its error under the key "error" (rest_handler:send_error_response/2)
    json_utils:encode(#{<<"error">> => errors:to_json(Error)}).


error_of(fetch_remote_provider_info) ->
    try clusters:fetch_remote_provider_info({rest, rest_auth}, ?PROVIDER_ID) of
        Info -> {no_error, Info}
    catch throw:Error ->
        Error
    end;
error_of(get_details) ->
    clusters:get_details({rest, rest_auth}, ?CLUSTER_ID).


assert_error(internal_server_error, Error) ->
    ?assertMatch(?ERR_INTERNAL_SERVER_ERROR(_), Error);
assert_error(Expected, Error) ->
    % where the error was raised doesn't matter here
    ?assertEqual(without_ctx(Expected), without_ctx(Error)).


without_ctx({error, #od_error{} = OdError}) -> {error, OdError#od_error{ctx = undefined}};
without_ctx(Other) -> Other.


capture_logs() ->
    meck:new(onedata_logger, [passthrough, no_link]),
    meck:expect(onedata_logger, should_log, fun(_Loglevel) -> true end),
    % the decoding of a page that isn't JSON logs at debug first
    meck:expect(onedata_logger, log, fun
        (error, _Metadata, Log) -> self() ! {logged, lists:flatten(Log)}, ok;
        (_Loglevel, _Metadata, _Log) -> ok
    end).


logged() ->
    receive {logged, Log} -> Log after 0 -> "" end.


assert_logged(Text) ->
    ?assertNotEqual(nomatch, string:find(logged(), Text)).

-endif.
