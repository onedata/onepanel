%%%--------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2024 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc
%%% This module contains utility functions for REST tests.
%%% @end
%%%--------------------------------------------------------------------
-module(panel_test_rest).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include("names.hrl").
-include_lib("ctool/include/http/headers.hrl").
-include_lib("ctool/include/test/test_utils.hrl").


%% API
-export([
    set_host_address_infer_policy/1,
    get_host_address_infer_policy/0,

    set_insecure_flag/0,
    unset_insecure_flag/0,

    get/3,
    patch/3,
    post/3,
    delete/3,

    request/2,

    assert_refused/2, assert_refused/3,
    code_and_body/1,
    auth_label/1
]).

-type request_auth() ::
    root |
    {basic, Username :: binary(), Password :: binary()} |
    {token, Token :: binary()} |
    none.

-type request_args() :: #{
    method => http_client:method(),
    hostname => binary(),
    path => binary(),
    % false for a path outside the REST API, such as the GUI's login
    rest_prefix => boolean(),

    proxy => boolean(),
    recv_timeout => integer(),

    auth => request_auth(),
    insecure => boolean(),
    headers => http_client:headers(),

    json => json_utils:json_term(),
    body => http_client:request_body()
}.

-type response() ::
    {ok, http_client:code(), http_client:headers(), binary() | json_utils:json_term()} |
    {error, Reason :: term()}.


-export_type([request_auth/0, request_args/0, response/0]).


%%%===================================================================
%%% API
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Set global policy for resolving node host before making REST calls.
%% While in general 'domain' is preferred, in case of not fully deployed
%% services (various multi-node deployment tests) 'ip' policy may be crucial
%% to ensure requests are directed into concrete node.
%% @end
%%--------------------------------------------------------------------
-spec set_host_address_infer_policy(ip | domain) -> ok.
set_host_address_infer_policy(Policy) ->
    node_cache:put({?MODULE, host_address_infer_policy}, Policy).


-spec get_host_address_infer_policy() -> ip | domain.
get_host_address_infer_policy() ->
    node_cache:get({?MODULE, host_address_infer_policy}, domain).


-spec set_insecure_flag() -> ok.
set_insecure_flag() ->
    % This is set in test code to allow tests to connect to a panel with
    % invalid or frequently changing certificates.
    application:set_env(ctool, force_insecure_connections, true).


-spec unset_insecure_flag() -> ok.
unset_insecure_flag() ->
    application:set_env(ctool, force_insecure_connections, false).


-spec get(oct_background:node_selector(), binary(), request_args()) -> response().
get(PanelNodeSelector, Path, RequestArgs) ->
    request(PanelNodeSelector, RequestArgs#{method => get, path => Path}).


-spec patch(oct_background:node_selector(), binary(), request_args()) -> response().
patch(PanelNodeSelector, Path, RequestArgs) ->
    request(PanelNodeSelector, RequestArgs#{method => patch, path => Path}).


-spec post(oct_background:node_selector(), binary(), request_args()) -> response().
post(PanelNodeSelector, Path, RequestArgs) ->
    request(PanelNodeSelector, RequestArgs#{method => post, path => Path}).


-spec delete(oct_background:node_selector(), binary(), request_args()) -> response().
delete(PanelNodeSelector, Path, RequestArgs) ->
    request(PanelNodeSelector, RequestArgs#{method => delete, path => Path}).


-spec request(oct_background:node_selector(), request_args()) -> response().
request(PanelNodeSelector, RequestArgs) ->
    PanelNode = select_node(PanelNodeSelector),

    Method = maps:get(method, RequestArgs),
    Url = build_url(PanelNode, RequestArgs),
    Headers = build_headers(RequestArgs),
    Body = build_body(RequestArgs),
    Opts = build_opts(PanelNode, RequestArgs),

    case http_client:request(Method, Url, Headers, Body, Opts) of
        {ok, RespCode, RespHeaders, RespBody} ->
            case maps:get(?HDR_CONTENT_TYPE, RespHeaders, undefined) of
                <<"application/json">> ->
                    {ok, RespCode, RespHeaders, json_utils:decode(RespBody)};
                _ ->
                    {ok, RespCode, RespHeaders, RespBody}
            end;
        {error, _} = Error ->
            Error
    end.


%%--------------------------------------------------------------------
%% @doc
%% Asserts that a response is the refusal that the error stands for: its HTTP
%% code and its JSON form.
%% @end
%%--------------------------------------------------------------------
-spec assert_refused(errors:error(), response()) -> ok.
assert_refused(ExpError, {ok, Code, _Headers, Body}) ->
    ?assertEqual({errors:to_http_code(ExpError), ?REST_ERROR(ExpError)}, {Code, Body}),
    ok.


%%--------------------------------------------------------------------
%% @doc
%% As assert_refused/2, for a request that a term names (a panel, a node,
%% the label of the credentials): a failure prints the term beside the code
%% and the body.
%% @end
%%--------------------------------------------------------------------
-spec assert_refused(What :: term(), errors:error(), response()) -> ok.
assert_refused(What, ExpError, {ok, Code, _Headers, Body}) ->
    ?assertEqual(
        {What, errors:to_http_code(ExpError), ?REST_ERROR(ExpError)}, {What, Code, Body}
    ),
    ok.


-spec code_and_body(response()) -> {http_client:code(), binary() | json_utils:json_term()}.
code_and_body({ok, Code, _Headers, Body}) ->
    {Code, Body}.


%% @doc The credentials as a failure's report may name them: no token, no password.
-spec auth_label(request_auth()) -> root | none | token | {basic, Username :: binary()}.
auth_label({token, _}) -> token;
auth_label({basic, Username, _Password}) -> {basic, Username};
auth_label(Auth) -> Auth.


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
-spec select_node(oct_background:node_selector()) -> node().
select_node(NodeSelector) ->
    case is_known_node(NodeSelector) of
        true -> NodeSelector;
        false -> ?RAND_ELEMENT(oct_background:get_service_panels(NodeSelector))
    end.


%% @private
-spec is_known_node(oct_background:node_selector()) -> boolean().
is_known_node(NodeSelector) ->
    lists:member(NodeSelector, nodes(known)).


%% @private
-spec build_url(node(), request_args()) -> binary().
build_url(Node, RequestArgs) ->
    Host = case maps:get(hostname, RequestArgs, undefined) of
        undefined -> get_host_address(Node);
        Hostname -> Hostname
    end,
    RestPrefix = case maps:get(rest_prefix, RequestArgs, true) of
        true ->
            {ok, Prefix} = test_utils:get_env(Node, ?APP_NAME, rest_api_prefix),
            Prefix;
        false ->
            ""
    end,
    Path = maps:get(path, RequestArgs),

    PortBin = case maps:get(proxy, RequestArgs, false) of
        true ->
            <<>>;
        false ->
            Port = panel_test_rpc:call(Node, https_listener, port, []),
            str_utils:format_bin(":~B", [Port])
    end,

    str_utils:format_bin("https://~ts~ts~ts~ts", [Host, PortBin, RestPrefix, Path]).


%% @private
-spec get_host_address(node()) -> binary().
get_host_address(Node) ->
    case get_host_address_infer_policy() of
        ip -> ip_test_utils:encode_ip(ip_test_utils:get_node_ip(Node));
        domain -> dns_test_utils:get_k8s_service_domain(Node)
    end.


%% @private
-spec build_headers(request_args()) -> http_client:headers().
build_headers(RequestArgs) ->
    BasicHeaders = maps:get(headers, RequestArgs, #{}),

    Headers = case maps:is_key(json, RequestArgs) of
        true -> BasicHeaders#{?HDR_CONTENT_TYPE => <<"application/json">>};
        false -> BasicHeaders
    end,

    add_auth_header(Headers, maps:get(auth, RequestArgs, none)).


%% @private
-spec add_auth_header(http_client:headers(), request_auth()) ->
    http_client:headers().
add_auth_header(Headers, none) ->
    Headers;

add_auth_header(Headers, root) ->
    Username = ?LOCAL_USERNAME,
    Password = ?ONENV_EMERGENCY_PASSPHRASE,
    add_auth_header(Headers, {basic, Username, Password});

add_auth_header(Headers, {basic, Username, Password}) ->
    Hash = base64:encode(<<Username/binary, ":", Password/binary>>),
    Headers#{?HDR_AUTHORIZATION => <<"Basic ", Hash/binary>>};

add_auth_header(Headers, {token, AuthToken}) ->
    Headers#{?HDR_X_AUTH_TOKEN => AuthToken}.


%% @private
-spec build_body(request_args()) -> http_client:request_body().
build_body(RequestArgs) ->
    case maps:get(json, RequestArgs, undefined) of
        undefined ->
            maps:get(body, RequestArgs, <<>>);
        JsonTerm ->
            json_utils:encode(JsonTerm)
    end.


%% @private
-spec build_opts(node(), request_args()) -> [http_client:opt()].
build_opts(PanelNode, RequestArgs) ->
    [
        {ssl_options, build_ssl_opts(PanelNode, RequestArgs)},
        {recv_timeout, maps:get(recv_timeout, RequestArgs, timer:minutes(1))}
    ].


%% @private
-spec build_ssl_opts(node(), request_args()) -> [http_client:ssl_opt()].
build_ssl_opts(PanelNode, RequestArgs) ->
    CaCerts = panel_test_rpc:get_cert_chain_ders(PanelNode),
    Opts = [{cacerts, CaCerts}],

    case maps:get(insecure, RequestArgs, undefined) of
        undefined -> Opts;
        Insecure -> [{secure, not Insecure} | Opts]
    end.
