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
-define(CLUSTER_ID, <<"cluster-id">>).


fetch_remote_provider_info_test_() ->
    {foreach,
        fun start/0,
        fun stop/1,
        [
            {"error of a 403 is read under its key", fun error_of_403_is_read_under_its_key/0},
            {"error of another code is read too", fun error_of_another_code_is_read_too/0},
            {"404 stays not found", fun not_found_stays_not_found/0},
            {"500 without an error is reported with its code",
                fun answer_without_an_error_is_reported_with_its_code/0},
            {"answer with a tilde is logged as it is", fun answer_with_a_tilde_is_logged_as_it_is/0},
            {"long answer is logged truncated", fun long_answer_is_logged_truncated/0},
            {"proxy's page of 502, 503 or 504 is no connection to Onezone",
                fun proxy_page_is_no_connection_to_onezone/0},
            {"503 with Onezone's error is that error",
                fun service_unavailable_with_an_error_is_that_error/0}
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


answer_without_an_error_is_reported_with_its_code() ->
    % Onezone answers its own crash with a bare 500
    mock_onezone_body(?HTTP_500_INTERNAL_SERVER_ERROR, <<>>),
    capture_logs(),
    ?assertThrow(?ERR_INTERNAL_SERVER_ERROR(_), fetch()),
    ?assertNotEqual(nomatch, string:find(logged(), "Onezone answered 500")).


answer_with_a_tilde_is_logged_as_it_is() ->
    mock_onezone_body(?HTTP_500_INTERNAL_SERVER_ERROR, <<"<p>~bob's page</p>">>),
    capture_logs(),
    ?assertThrow(?ERR_INTERNAL_SERVER_ERROR(_), fetch()),
    ?assertNotEqual(nomatch, string:find(logged(), "<p>~bob's page</p>")).


long_answer_is_logged_truncated() ->
    Page = <<"<html>", (binary:copy(<<"x">>, 2000))/binary, "</html>">>,
    mock_onezone_body(?HTTP_500_INTERNAL_SERVER_ERROR, Page),
    capture_logs(),
    ?assertThrow(?ERR_INTERNAL_SERVER_ERROR(_), fetch()),
    Log = logged(),
    ?assertNotEqual(nomatch, string:find(Log, "[truncated]")),
    ?assertEqual(nomatch, string:find(Log, "</html>")).


proxy_page_is_no_connection_to_onezone() ->
    meck:new(service_oneprovider, [non_strict]),
    meck:expect(service_oneprovider, get_oz_domain, fun() -> <<"zone.example.com">> end),
    lists:foreach(fun(Code) ->
        mock_onezone_body(Code, <<"<html><body>Proxy error</body></html>">>),
        ?assertThrow(?ERR_NO_CONNECTION_TO_ONEZONE(<<"zone.example.com">>), fetch())
    end, [?HTTP_502_BAD_GATEWAY, ?HTTP_503_SERVICE_UNAVAILABLE, ?HTTP_504_GATEWAY_TIMEOUT]).


service_unavailable_with_an_error_is_that_error() ->
    mock_onezone_answer(?HTTP_503_SERVICE_UNAVAILABLE, ?ERR_SERVICE_UNAVAILABLE),
    ?assertThrow(?ERR_SERVICE_UNAVAILABLE, fetch()).


% get_details/2 stands for the calls that go through zone_rest/5
get_details_test_() ->
    {foreach,
        fun start/0,
        fun stop/1,
        [
            {"cluster's details are read", fun details_are_read/0},
            {"error of a 403 is returned", fun details_return_the_error_of_a_403/0},
            {"500 without an error is no cluster", fun details_of_a_500_without_an_error_are_no_cluster/0},
            {"proxy's page is no connection to Onezone",
                fun details_behind_a_proxy_page_are_no_connection_to_onezone/0}
        ]
    }.


details_are_read() ->
    mock_zone_rest_body(?HTTP_200_OK, json_utils:encode(#{<<"type">> => <<"oneprovider">>})),
    ?assertEqual(
        {ok, #{type => <<"oneprovider">>, id => ?CLUSTER_ID, serviceId => ?CLUSTER_ID}},
        get_details()
    ).


details_return_the_error_of_a_403() ->
    mock_zone_rest_body(?HTTP_403_FORBIDDEN, error_body(?ERR_FORBIDDEN)),
    ?assertMatch(?ERR_FORBIDDEN, get_details()).


details_of_a_500_without_an_error_are_no_cluster() ->
    mock_zone_rest_body(?HTTP_500_INTERNAL_SERVER_ERROR, <<>>),
    ?assertMatch(?ERR_INTERNAL_SERVER_ERROR(_), get_details()).


details_behind_a_proxy_page_are_no_connection_to_onezone() ->
    mock_zone_rest_body(?HTTP_502_BAD_GATEWAY, <<"<html><body>Bad Gateway</body></html>">>),
    meck:new(service_oneprovider, [non_strict]),
    meck:expect(service_oneprovider, get_oz_domain, fun() -> <<"zone.example.com">> end),
    ?assertMatch(?ERR_NO_CONNECTION_TO_ONEZONE(<<"zone.example.com">>), get_details()).


%%%===================================================================
%%% Internal functions
%%%===================================================================


start() ->
    meck:new(oz_endpoint, [non_strict]).


stop(_) ->
    ?assert(meck:validate(oz_endpoint)),
    meck:unload().


mock_onezone_answer(Code, Error) ->
    mock_onezone_body(Code, error_body(Error)).


capture_logs() ->
    meck:new(onedata_logger, [passthrough, no_link]),
    meck:expect(onedata_logger, should_log, fun(_Loglevel) -> true end),
    % the decoding of a page that isn't JSON logs at debug first
    meck:expect(onedata_logger, log, fun
        (error, _Metadata, Log) -> self() ! {logged, lists:flatten(Log)}, ok;
        (_Loglevel, _Metadata, _Log) -> ok
    end).


logged() ->
    receive {logged, Logged} -> Logged after 0 -> no_log end.


error_body(Error) ->
    % Onezone sends its error under the key "error" (rest_handler:send_error_response/2)
    json_utils:encode(#{<<"error">> => errors:to_json(Error)}).


mock_onezone_body(Code, Body) ->
    meck:expect(oz_endpoint, request, fun(_, _, get) -> {ok, Code, #{}, Body} end).


mock_zone_rest_body(Code, Body) ->
    meck:expect(oz_endpoint, request, fun(_, _, get, _) -> {ok, Code, #{}, Body} end).


fetch() ->
    clusters:fetch_remote_provider_info({rest, rest_auth}, ?PROVIDER_ID).


get_details() ->
    clusters:get_details({rest, rest_auth}, ?CLUSTER_ID).

-endif.
