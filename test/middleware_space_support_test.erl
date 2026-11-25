%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of space support, down to the mocked
%%% calls of op-worker: the handlers' process/1 and the steps of
%%% service_oneprovider run, the service executor doesn't.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_space_support_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include_lib("ctool/include/space_support/support_parameters.hrl").

%% The routes of space support, as middleware_test_utils:routes_of/1 selects them.
-define(ROUTES, {route_modules, [space_support_rest_routes]}).

-define(MOCKED_WITH_PASSTHROUGH, [nodes, op_worker_storage]).

-define(WORKER_NODE, 'op_worker@host1').

-define(SPACES_PATH, <<"/provider/spaces">>).
-define(SPACE_PATH, <<"/provider/spaces/space1">>).

-define(SPACE_ID, <<"space1">>).
-define(STORAGE_ID, <<"storage1">>).
-define(TOKEN, <<"support token">>).
-define(SIZE, 1073741824).

%% What op-worker says of the space.
-define(SPACE_NAME, <<"Space One">>).
-define(SUPPORTING_PROVIDERS, #{<<"provider1">> => 1073741824, <<"provider2">> => 2147483648}).
-define(OCCUPANCY, 524288).
-define(SUPPORT_PARAMETERS, #support_parameters{
    accounting_enabled = false, dir_stats_service_enabled = true, dir_stats_service_status = enabled
}).

%% The configuration of an auto import as op-worker takes and gives it, and
%% as the REST API names it.
-define(AUTO_IMPORT_CONFIG, #{
    max_depth => 5, sync_acl => true, continuous_scan => true, scan_interval => 60,
    detect_modifications => false, detect_deletions => true
}).
-define(AUTO_IMPORT_CONFIG_IN_REST, #{
    <<"maxDepth">> => 5, <<"syncAcl">> => true, <<"continuousScan">> => true,
    <<"scanInterval">> => 60, <<"detectModifications">> => false, <<"detectDeletions">> => true
}).


%%%===================================================================
%%% Tests
%%%===================================================================


space_support_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun spaces_are_listed_by_the_worker/0,
        fun details_of_a_space_are_read_through_the_worker/0,
        fun space_is_supported_with_the_default_parameters/0,
        fun space_is_supported_with_the_parameters_given/0,
        fun space_is_supported_without_directory_statistics/0,
        fun support_on_an_unknown_storage_is_refused/0,
        fun import_is_configured_on_an_imported_storage/0,
        fun import_is_not_configured_on_a_storage_that_is_not_imported/0,
        fun support_of_a_space_is_modified/0,
        fun manual_import_of_a_space_is_left_as_it_is/0,
        fun support_of_a_space_is_revoked/0,
        fun revocation_that_the_worker_refuses_fails_the_request/0
    ]
    ++ endpoints_of_a_space_need_it_to_be_supported()
    ++ middleware_test_utils:every_endpoint_needs_healthy(?SERVICE_OPW, endpoints(), #{})
    ++ middleware_test_utils:every_endpoint_needs_healthy(
        all_healthy_ignoring_ones3, endpoints(), #{}
    )
    }}.


spaces_are_listed_by_the_worker() ->
    meck:expect(op_worker_rpc, get_spaces, fun() -> {ok, [?SPACE_ID, <<"space2">>]} end),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = #{<<"ids">> => [?SPACE_ID, <<"space2">>]}}},
        middleware_test_utils:get(?SPACES_PATH, ?MEMBER_CLIENT([]))
    ).


details_of_a_space_are_read_through_the_worker() ->
    space_has_an_auto_import(),
    ?assertEqual(
        #{
            <<"id">> => ?SPACE_ID,
            <<"name">> => ?SPACE_NAME,
            <<"supportingProviders">> => ?SUPPORTING_PROVIDERS,
            <<"storageId">> => ?STORAGE_ID,
            <<"localStorages">> => [?STORAGE_ID],
            <<"importedStorage">> => true,
            <<"storageImport">> => #{
                <<"mode">> => <<"auto">>,
                <<"autoStorageImportConfig">> => ?AUTO_IMPORT_CONFIG_IN_REST
            },
            <<"spaceOccupancy">> => ?OCCUPANCY,
            <<"accountingEnabled">> => false,
            <<"dirStatsServiceEnabled">> => true,
            <<"dirStatsServiceStatus">> => <<"enabled">>
        },
        middleware_test_utils:json_body(
            middleware_test_utils:get(?SPACE_PATH, ?MEMBER_CLIENT([]))
        )
    ).


%% Without its parameters a space is supported with accounting off and the
%% directory statistics on.
space_is_supported_with_the_default_parameters() ->
    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_201_CREATED,
            headers = #{<<"location">> => <<?REST_API_PREFIX, "/provider/spaces/space1">>},
            body = #{<<"id">> => ?SPACE_ID}
        }},
        request_support(#{})
    ),
    ?assertMatch(
        [[?STORAGE_ID, ?TOKEN, ?SIZE, #support_parameters{
            accounting_enabled = false, dir_stats_service_enabled = true
        }]],
        middleware_test_utils:calls_of(op_worker_rpc, support_space)
    ).


space_is_supported_with_the_parameters_given() ->
    ?assertMatch(
        {ok, #rest_resp{code = ?HTTP_201_CREATED}},
        request_support(#{<<"accountingEnabled">> => true, <<"dirStatsServiceEnabled">> => true})
    ),
    ?assertMatch(
        [[?STORAGE_ID, ?TOKEN, ?SIZE, #support_parameters{
            accounting_enabled = true, dir_stats_service_enabled = true
        }]],
        middleware_test_utils:calls_of(op_worker_rpc, support_space)
    ).


%% The directory statistics can be turned off only with accounting off.
space_is_supported_without_directory_statistics() ->
    ?assertMatch(
        {ok, #rest_resp{code = ?HTTP_201_CREATED}},
        request_support(#{<<"accountingEnabled">> => false, <<"dirStatsServiceEnabled">> => false})
    ),
    ?assertMatch(
        [[?STORAGE_ID, ?TOKEN, ?SIZE, #support_parameters{
            accounting_enabled = false, dir_stats_service_enabled = false
        }]],
        middleware_test_utils:calls_of(op_worker_rpc, support_space)
    ).


support_on_an_unknown_storage_is_refused() ->
    meck:expect(op_worker_rpc, storage_exists, fun(?WORKER_NODE, ?STORAGE_ID) -> false end),
    ?assertEqual(
        ?ERR_ON_NODES(?ERR_BAD_VALUE_ID_NOT_FOUND(<<"storageId">>), [<<"host1">>]),
        request_support(#{})
    ),
    ?assertEqual(
        [{storage_exists, [?WORKER_NODE, ?STORAGE_ID]}], middleware_test_utils:calls(op_worker_rpc)
    ).


import_is_configured_on_an_imported_storage() ->
    storage_is_imported(),
    ?assertMatch({ok, #rest_resp{code = ?HTTP_201_CREATED}}, request_support(#{
        <<"storageImport">> => #{
            <<"mode">> => <<"auto">>, <<"autoStorageImportConfig">> => ?AUTO_IMPORT_CONFIG_IN_REST
        }
    })),
    ?assertEqual(
        [[?WORKER_NODE, ?SPACE_ID, ?AUTO_IMPORT_CONFIG]],
        middleware_test_utils:calls_of(op_worker_rpc, storage_import_configure_auto_import)
    ).


import_is_not_configured_on_a_storage_that_is_not_imported() ->
    ?assertMatch(
        {ok, #rest_resp{code = ?HTTP_201_CREATED}},
        request_support(#{<<"storageImport">> => #{<<"mode">> => <<"auto">>}})
    ),
    ?assertEqual(
        [], middleware_test_utils:calls_of(op_worker_rpc, storage_import_configure_auto_import)
    ).


support_of_a_space_is_modified() ->
    space_has_an_auto_import(),
    ?assertEqual(ok, middleware_test_utils:patch(?SPACE_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
        <<"size">> => 2147483648,
        <<"accountingEnabled">> => false,
        <<"dirStatsServiceEnabled">> => true,
        <<"autoStorageImportConfig">> => #{
            <<"continuousScan">> => false, <<"scanInterval">> => 120
        }
    })),
    ?assertEqual(
        {
            [[?WORKER_NODE, ?SPACE_ID, 2147483648]],
            [[?WORKER_NODE, ?SPACE_ID, #support_parameters{
                accounting_enabled = false, dir_stats_service_enabled = true
            }]],
            [[?WORKER_NODE, ?SPACE_ID, #{continuous_scan => false, scan_interval => 120}]]
        },
        {
            middleware_test_utils:calls_of(op_worker_rpc, update_space_support_size),
            middleware_test_utils:calls_of(op_worker_rpc, update_space_support_parameters),
            middleware_test_utils:calls_of(op_worker_rpc, storage_import_configure_auto_import)
        }
    ).


%% A manual import has no configuration, so a change of the auto import's
%% configuration has nothing to change.
manual_import_of_a_space_is_left_as_it_is() ->
    storage_is_imported(),
    meck:expect(op_worker_rpc, storage_import_get_configuration, fun(?WORKER_NODE, ?SPACE_ID) ->
        {ok, #{mode => manual}}
    end),
    ?assertEqual(ok, middleware_test_utils:patch(?SPACE_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
        <<"autoStorageImportConfig">> => #{<<"continuousScan">> => false}
    })),
    ?assertEqual(
        [], middleware_test_utils:calls_of(op_worker_rpc, storage_import_configure_auto_import)
    ),
    % nor the size and the parameters of the support, which the change leaves out
    ?assertEqual({[], []}, {
        middleware_test_utils:calls_of(op_worker_rpc, update_space_support_size),
        middleware_test_utils:calls_of(op_worker_rpc, update_space_support_parameters)
    }).


support_of_a_space_is_revoked() ->
    ?assertEqual(
        ok, middleware_test_utils:delete(?SPACE_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]))
    ),
    ?assertEqual(
        [[?SPACE_ID]], middleware_test_utils:calls_of(op_worker_rpc, revoke_space_support)
    ).


revocation_that_the_worker_refuses_fails_the_request() ->
    meck:expect(op_worker_rpc, revoke_space_support, fun(_SpaceId) -> ?ERR_FORBIDDEN end),
    ?assertEqual(
        ?ERR_ON_NODES(?ERR_FORBIDDEN, [<<"host1">>]),
        middleware_test_utils:delete(?SPACE_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]))
    ).


%% @private
endpoints_of_a_space_need_it_to_be_supported() ->
    [{middleware_test_utils:title("unsupported space", Endpoint), fun() ->
        meck:expect(op_worker_rpc, get_space_details, fun(?WORKER_NODE, ?SPACE_ID) ->
            ?ERROR_NOT_FOUND
        end),
        ?assertEqual(
            ?ERR_ON_NODES(?ERROR_NOT_FOUND, [<<"host1">>]),
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- endpoints(), Path == ?SPACE_PATH].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(?MOCKED_WITH_PASSTHROUGH, [passthrough, no_link]),
    meck:new(op_worker_rpc, [no_link]).


%% @private
%% Before each test op-worker supports the space with the storage, which
%% isn't an imported one, and takes every change of the space; an action
%% other than the five of space support fails.
reset() ->
    middleware_test_utils:reset(handlers()),

    middleware_test_executor:runs_steps_in_place([
        {?SERVICE_OP, get_spaces}, {?SERVICE_OP, get_space_details},
        {?SERVICE_OP, support_space}, {?SERVICE_OP, modify_space},
        {?SERVICE_OP, revoke_space_support}
    ]),

    meck:expect(nodes, any, fun(?SERVICE_OPW) -> {ok, ?WORKER_NODE} end),
    % a support reads the storage only to name it in its log
    meck:expect(op_worker_storage, get, fun(?STORAGE_ID) -> #{name => <<"Storage One">>} end),
    worker_supports_the_space(),
    worker_takes_changes().


%% @private
worker_supports_the_space() ->
    meck:expect(op_worker_rpc, get_space_details, fun(?WORKER_NODE, ?SPACE_ID) ->
        {ok, #{name => ?SPACE_NAME, providers => ?SUPPORTING_PROVIDERS}}
    end),
    meck:expect(op_worker_rpc, space_logic_get_storages, fun(?WORKER_NODE, ?SPACE_ID) ->
        {ok, [?STORAGE_ID]}
    end),
    meck:expect(op_worker_rpc, storage_exists, fun(?WORKER_NODE, ?STORAGE_ID) -> true end),
    meck:expect(op_worker_rpc, storage_is_imported_storage, fun(?WORKER_NODE, ?STORAGE_ID) ->
        false
    end),
    meck:expect(op_worker_rpc, storage_import_get_configuration, fun(?WORKER_NODE, ?SPACE_ID) ->
        ?ERROR_NOT_FOUND
    end),
    meck:expect(op_worker_rpc, space_quota_current_size, fun(?WORKER_NODE, ?SPACE_ID) ->
        ?OCCUPANCY
    end),
    meck:expect(op_worker_rpc, get_space_support_parameters, fun(?WORKER_NODE, ?SPACE_ID) ->
        {ok, ?SUPPORT_PARAMETERS}
    end).


%% @private
worker_takes_changes() ->
    meck:expect(op_worker_rpc, support_space, fun(_StorageId, _Token, _Size, _Parameters) ->
        {ok, ?SPACE_ID}
    end),
    meck:expect(op_worker_rpc, storage_import_configure_auto_import, fun(_, _, _) -> ok end),
    meck:expect(op_worker_rpc, update_space_support_size, fun(_, _, _) -> ok end),
    meck:expect(op_worker_rpc, update_space_support_parameters, fun(_, _, _) -> ok end),
    meck:expect(op_worker_rpc, revoke_space_support, fun(_SpaceId) -> ok end).


%% @private
storage_is_imported() ->
    meck:expect(op_worker_rpc, storage_is_imported_storage, fun(?WORKER_NODE, ?STORAGE_ID) ->
        true
    end).


%% @private
space_has_an_auto_import() ->
    storage_is_imported(),
    meck:expect(op_worker_rpc, storage_import_get_configuration, fun(?WORKER_NODE, ?SPACE_ID) ->
        {ok, #{mode => auto, auto_storage_import_config => ?AUTO_IMPORT_CONFIG}}
    end).


%% @private
%% Asks for the support of the space on the storage, with what the request
%% adds. The panel logs each support, which stays out of the tests' output.
request_support(Request) ->
    middleware_test_utils:without_logging(fun() ->
        middleware_test_utils:post(?SPACES_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), Request#{
            <<"token">> => ?TOKEN, <<"size">> => ?SIZE, <<"storageId">> => ?STORAGE_ID
        })
    end).


%% @private
handlers() ->
    middleware_test_utils:handlers_of(middleware_test_utils:routes_of(?ROUTES)).


%% @private
%% Every endpoint of space support, with the space in place of the binding
%% of its path.
endpoints() ->
    [{Method, Path} || {_ClusterType, Method, Path} <- middleware_test_utils:endpoints_of(
        middleware_test_utils:routes_of(?ROUTES), #{<<"id">> => ?SPACE_ID}
    )].
