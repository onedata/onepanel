%%%--------------------------------------------------------------------
%%% @author Krzysztof Trzepla
%%% @copyright (C) 2016 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc This module is responsible for REST listener starting and stopping.
%%% @end
%%%--------------------------------------------------------------------
-module(https_listener).
-author("Krzysztof Trzepla").

-behaviour(listener_behaviour).

-include("http/gui_paths.hrl").
-include("http/rest.hrl").
-include("middleware/middleware.hrl").
-include("names.hrl").
-include_lib("ctool/include/logging.hrl").
-include_lib("ctool/include/http/headers.hrl").
-include_lib("gui/include/gui.hrl").

-define(PORT, application:get_env(onepanel, rest_port, 443)).
-define(ACCEPTORS_NUM, application:get_env(onepanel, rest_https_acceptors, 100)).
-define(REQUEST_TIMEOUT, application:get_env(onepanel, rest_https_request_timeout, timer:minutes(5))).
-define(INACTIVITY_TIMEOUT, application:get_env(onepanel, rest_https_inactivity_timeout, timer:minutes(10))).
-define(GUI_PACKAGE_PATH, onepanel_env:get(gui_package_path)).

-export([port/0, start/0, stop/0, reload_web_certs/0, healthcheck/0]).
-export([get_cert_chain_ders/0, get_prefix/0]).
-export([gui_package_path/0]).
% Export for eunit tests
-export([rest_routes/1, cowboy_routes/1]).

%%%===================================================================
%%% API functions
%%%===================================================================

%%--------------------------------------------------------------------
%% @doc Returns REST listener port.
%% @end
%%--------------------------------------------------------------------
-spec port() -> Port :: integer().
port() ->
    ?PORT.


%%--------------------------------------------------------------------
%% @doc Starts REST listener.
%% @end
%%--------------------------------------------------------------------
-spec start() -> ok | no_return().
start() ->
    ok = gui:start(gui_config()),
    ?info("REST listener successfully started").


%%--------------------------------------------------------------------
%% @doc Stops REST listener.
%% @end
%%--------------------------------------------------------------------
-spec stop() -> ok | {error, Reason :: term()}.
stop() ->
    gui:stop().


%%--------------------------------------------------------------------
%% @doc
%% {@link listener_behaviour} callback reload_web_certs/0.
%% @end
%%--------------------------------------------------------------------
-spec reload_web_certs() -> ok | {error, term()}.
reload_web_certs() ->
    gui:reload_web_certs(onepanel_env:get(web_cert_chain_file)).


%%--------------------------------------------------------------------
%% @doc Checks whether REST listener is working.
%% @end
%%--------------------------------------------------------------------
-spec healthcheck() -> ok | {error, server_not_responding}.
healthcheck() ->
    gui:healthcheck().


%%--------------------------------------------------------------------
%% @doc
%% Returns intermediate CA chain for the web cert used in gui listener.
%% @end
%%--------------------------------------------------------------------
-spec get_cert_chain_ders() -> [public_key:der_encoded()].
get_cert_chain_ders() ->
    gui:get_cert_chain_ders().


%%--------------------------------------------------------------------
%% @doc Returns REST listener prefix.
%% @end
%%--------------------------------------------------------------------
-spec get_prefix() -> Prefix :: binary().
get_prefix() ->
    onepanel_utils:convert(onepanel_env:get(rest_api_prefix), binary).


%%--------------------------------------------------------------------
%% @doc
%% Returns intermediate CA chain for the web cert used in gui listener.
%% @end
%%--------------------------------------------------------------------
-spec gui_package_path() -> string().
gui_package_path() ->
    ?GUI_PACKAGE_PATH.


%%--------------------------------------------------------------------
%% @doc
%% Returns the REST routes served in a cluster of the given type, one entry
%% for each path and method.
%% @end
%%--------------------------------------------------------------------
-spec rest_routes(onedata:cluster_type()) -> [{Path :: binary(), #rest_req{}}].
rest_routes(ClusterType) ->
    CommonRoutes = lists:flatten([
        cluster_rest_routes:routes(),
        security_rest_routes:routes(),
        dns_rest_routes:routes(),
        current_user_rest_routes:routes(),
        internal_rest_routes:routes()
    ]),
    SpecificRoutes = case ClusterType of
        oneprovider ->
            lists:flatten([
                oneprovider_cluster_rest_routes:routes(),
                oneprovider_identity_rest_routes:routes(),
                storages_rest_routes:routes(),
                storage_import_rest_routes:routes(),
                space_support_rest_routes:routes(),
                luma_db_rest_routes:routes(),
                luma_db_local_feed_rest_routes:routes(),
                file_popularity_rest_routes:routes(),
                auto_cleaning_rest_routes:routes(),
                debug_rest_routes:routes()
            ]);
        onezone ->
            lists:flatten([
                onezone_cluster_rest_routes:routes(),
                service_configuration_rest_routes:routes(),
                user_management_rest_routes:routes()
            ])
    end,
    CommonRoutes ++ SpecificRoutes.


%%--------------------------------------------------------------------
%% @doc
%% Returns the REST routes of a cluster of the given type as the cowboy
%% router takes them: under the REST prefix, the methods of one path merged
%% into the options of the REST handler.
%% @end
%%--------------------------------------------------------------------
-spec cowboy_routes(onedata:cluster_type()) ->
    [{Path :: binary(), module(), #{rest_handler:method() => #rest_req{}}}].
cowboy_routes(ClusterType) ->
    merge_routes(rest_routes(ClusterType)).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
-spec gui_config() -> gui:gui_config().
gui_config() ->
    deploy_standalone_gui_files(),
    prepare_test_env_certs(),

    KeyFile = onepanel_env:get(web_key_file),
    CertFile = onepanel_env:get(web_cert_file),
    ChainFile = onepanel_env:get(web_cert_chain_file),
    GuiStaticRoot = onepanel_env:get(gui_static_root),

    DynamicPages = [
        {?CONFIGURATION_PATH, [<<"GET">>], page_panel_configuration},
        {?LOGIN_PATH, [<<"POST">>], page_basic_auth_login},
        {?LOGOUT_PATH, [<<"POST">>], page_logout},
        {?GUI_CONTEXT_PATH, [<<"GET">>], page_gui_context},
        {?GUI_PREAUTHORIZE_PATH, [<<"POST">>], page_gui_preauthorize}
    ],

    #gui_config{
        port = port(),
        key_file = KeyFile,
        cert_file = CertFile,
        chain_file = ChainFile,
        number_of_acceptors = ?ACCEPTORS_NUM,
        request_timeout = ?REQUEST_TIMEOUT,
        inactivity_timeout = ?INACTIVITY_TIMEOUT,
        custom_cowboy_routes = cowboy_routes(onepanel_env:get_cluster_type()),
        dynamic_pages = DynamicPages,
        static_root = GuiStaticRoot
    }.


%%--------------------------------------------------------------------
%% @private @doc
%% Deploys standalone GUI - the GUI served by onepanel and reachable on port 9443.
%% Static GUI files are taken from GUI package tarball.
%% @end
%%--------------------------------------------------------------------
-spec deploy_standalone_gui_files() -> ok.
deploy_standalone_gui_files() ->
    utils:run_with_tempdir(fun(TempDir) ->
        GuiRoot = onepanel_env:get(gui_static_root),
        {ok, ExtractedPath} = gui:extract_package(gui_package_path(), TempDir),

        file_utils:recursive_del(GuiRoot),
        ok = file_utils:move(ExtractedPath, GuiRoot),
        ?info("Deployed standalone GUI files in ~ts", [GuiRoot])
    end),
    ok.


%% @private
-spec prepare_test_env_certs() -> ok.
prepare_test_env_certs() ->
    maybe_generate_test_cert(),
    onepanel_env:get(treat_test_ca_as_trusted) andalso trust_test_onedata_ca(),
    onepanel_env:get(treat_test_pebble_minica_ca_as_trusted) andalso trust_test_pebble_minica_ca().


%%--------------------------------------------------------------------
%% @private @doc
%% Generates a new test web server cert, given that this option is enabled in
%% env config. The generated cert should be used only for test purposes.
%% NOTE: for multi-node onepanel cluster, each node will generate its own cert
%% (for the same domain) - this is not a problem since these are test
%% certificates.
%% @end
%%--------------------------------------------------------------------
-spec maybe_generate_test_cert() -> ok.
maybe_generate_test_cert() ->
    WebKeyPath = onepanel_env:get(web_key_file),
    WebCertPath = onepanel_env:get(web_cert_file),
    WebChainPath = onepanel_env:get(web_cert_chain_file),
    WebFullChainPath = onepanel_env:get(web_cert_full_chain_file),

    case onepanel_env:get(generate_test_web_cert) of
        false ->
            ok;
        true ->
            % Back up any pre-existing certs
            onepanel_cert:backup_exisiting_certs(),
            % Both key and cert are expected in the same file
            CAPath = onepanel_env:get(test_web_cert_ca_path),
            Domain = str_utils:to_binary(onepanel_env:get(test_web_cert_domain)),
            % Used in ct tests to not generate test cert with subdomains
            IncludeS3Subdomain = onepanel_env:get(include_s3_subdomain_in_test_cert, ?APP_NAME, true),
            % At the time of starting listeners it may not be known which
            % services will be started. Just in case generate cert for all of them
            Subdomains = case onepanel_env:get_cluster_type() of
                ?ONEPROVIDER when IncludeS3Subdomain ->
                    [<<"s3.", Domain/binary>>];
                ?ONEPROVIDER ->
                    [];
                ?ONEZONE ->
                    []
            end,
            cert_utils:create_signed_webcert(
                WebKeyPath, WebCertPath, Domain, Subdomains, CAPath, CAPath
            ),
            file:copy(CAPath, WebChainPath),
            onepanel_cert:generate_web_full_chain(),
            ?warning(
                "Generated a new cert for domain '~ts'. "
                "Use only for test purposes.~n"
                "    ~ts~n"
                "    ~ts~n"
                "    ~ts~n"
                "    ~ts",
                [Domain, WebKeyPath, WebCertPath, WebChainPath, WebFullChainPath]
            ),
            % Do not generate new certificates upon listener restart
            onepanel_env:set(generate_test_web_cert, false),
            onepanel_env:write([?APP_NAME, generate_test_web_cert], false),
            ok
    end.


%% @private
-spec trust_test_onedata_ca() -> ok.
trust_test_onedata_ca() ->
    trust_test_ca(test_web_cert_ca_path).


%% @private
-spec trust_test_pebble_minica_ca() -> ok.
trust_test_pebble_minica_ca() ->
    trust_test_ca(test_pebble_minica_ca_web_cert_path).


%% @private
-spec trust_test_ca(atom()) -> ok.
trust_test_ca(CaFilePathEnvKey) ->
    CaFilePath = onepanel_env:get(CaFilePathEnvKey),
    CaFileName = filename:basename(CaFilePath),
    TargetCaFilePath = filename:join(onepanel_env:get(cacerts_dir), CaFileName),
    file:copy(CaFilePath, TargetCaFilePath),

    ?warning("Added '~ts' to trusted certificates. Use only for test purposes.", [CaFileName]),

    ok.


%%--------------------------------------------------------------------
%% @private @doc Converts routes generated by swagger to format expected
%% by cowboy router.
%% @end
%%--------------------------------------------------------------------
-spec merge_routes([{Path, #rest_req{}}]) -> Routes when
    Routes :: [{Path, module(), #{rest_handler:method() => #rest_req{}}}],
    Path :: binary().
merge_routes(AllRoutes) ->
    % Aggregate routes that share the same path
    AggregatedRoutes = lists:foldl(
        fun({Path, #rest_req{method = Method} = RestReq}, RoutesAcc) ->
            RoutesForPath = proplists:get_value(Path, RoutesAcc, #{}),
            lists:keystore(
                Path, 1, RoutesAcc,
                {Path, RoutesForPath#{Method => RestReq}}
            )
        end, [], AllRoutes),
    % Convert all routes to cowboy-compliant routes
    % - prepend REST prefix to every route
    % - rest handler module must be added as second element to the tuples
    % - the result will serve as an argument to rest_handler:init.
    Prefix = str_utils:to_binary(onepanel_env:get(rest_api_prefix)),
    lists:map(fun({Path, RoutesForPath}) ->
        {<<Prefix/binary, Path/binary>>, ?REST_HANDLER_MODULE, RoutesForPath}
    end, AggregatedRoutes).
