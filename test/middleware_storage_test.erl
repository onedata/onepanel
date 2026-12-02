%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a Oneprovider's storages. The
%%% handlers' process/1 run; a list, a read and a removal go down to the
%%% mocked calls of op-worker through the steps of service_op_worker, an
%%% addition stops at the mocked service executor, and a modification at the
%%% mocked update of op_worker_storage.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_storage_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include_lib("ctool/include/http/headers.hrl").
-include_lib("opw_panel_contracts/include/storage/common.hrl").
-include_lib("opw_panel_contracts/include/storage/posix.hrl").
-include_lib("opw_panel_contracts/include/storage/s3.hrl").

%% The routes of storages, as middleware_test_utils:routes_of/1 selects them.
-define(ROUTES, {route_modules, [storages_rest_routes]}).

-define(MOCKED_WITH_PASSTHROUGH, [
    nodes, op_worker_storage, service_oneprovider
]).

-define(WORKER_NODE, 'op_worker@host1').

-define(STORAGES_PATH, <<"/provider/storages">>).
-define(STORAGE_PATH, <<"/provider/storages/storage1">>).
-define(ENDPOINTS_CHECKING_THAT_THE_STORAGE_EXISTS, [
    {'GET', ?STORAGE_PATH},
    {'PATCH', ?STORAGE_PATH},
    {'DELETE', ?STORAGE_PATH}
]).

%% The storage of ?STORAGE_PATH, as op-worker describes it unless a test says
%% otherwise.
-define(STORAGE_ID, <<"storage1">>).
-define(STORAGE_NAME, <<"Storage One">>).
-define(STORAGE_TYPE, <<"posix">>).
-define(DESCRIPTION, #storage_description{
    id = ?STORAGE_ID, name = ?STORAGE_NAME, type = ?STORAGE_TYPE, timeout = 5000,
    readonly = true, imported = false, luma = #luma_spec{feed = local},
    qos_parameters = #{<<"country">> => <<"PL">>},
    credentials = #posix_helper_credentials{uid = 1000, gid = 1001},
    configuration = #posix_helper_configuration{
        mount_point = <<"/mnt/one">>, storage_path_type = canonical
    }
}).


%%%===================================================================
%%% Tests
%%%===================================================================


storage_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun storages_are_listed_by_the_worker/0,
        fun storages_are_added/0,
        fun storage_that_was_not_added_makes_the_request_bad/0,
        fun added_storage_needs_a_timeout_of_a_millisecond_at_least/0,
        fun added_s3_storage_needs_a_hostname_with_a_scheme_or_a_port/0,
        fun added_s3_storage_needs_an_allowed_signature_version/0,
        fun added_s3_storage_needs_a_block_size_that_is_not_negative/0,
        fun details_of_a_storage_are_read_through_the_worker/0,
        fun storage_is_modified/0,
        fun modification_names_the_storage_and_nothing_else/0,
        fun modification_keeps_the_type_of_the_storage/0,
        fun modified_storage_needs_a_timeout_of_a_millisecond_at_least/0,
        fun modified_s3_storage_needs_an_allowed_signature_version/0,
        fun storage_is_removed/0,
        fun storage_that_supports_a_space_is_not_removed/0
    ]
    ++ endpoints_of_a_storage_need_it_to_exist()
    ++ every_endpoint_needs_a_registered_provider()
    ++ middleware_test_utils:every_endpoint_needs_healthy(?SERVICE_OPW, endpoints(), #{})
    ++ middleware_test_utils:every_endpoint_needs_healthy(
        all_healthy_ignoring_ones3, endpoints(), #{}
    )
    }}.


storages_are_listed_by_the_worker() ->
    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_200_OK, body = #{<<"ids">> => [?STORAGE_ID, <<"storage2">>]}
        }},
        middleware_test_utils:get(?STORAGES_PATH, ?MEMBER_CLIENT([]))
    ).


storages_are_added() ->
    executor_adds([
        {<<"Storage One">>, {ok, ?STORAGE_ID}},
        {<<"Storage Two">>, {ok, <<"storage2">>}}
    ]),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = #{
            <<"Storage One">> => #{<<"id">> => ?STORAGE_ID},
            <<"Storage Two">> => #{<<"id">> => <<"storage2">>}
        }}},
        add_storages()
    ),
    % each storage comes with the defaults of its type
    ?assertEqual(
        [?SERVICE_OPW, add_storages, #{storages => #{
            <<"Storage One">> => #{
                type => <<"posix">>,
                mountPoint => <<"/mnt/one">>,
                timeout => 5000,
                storagePathType => <<"canonical">>,
                rootUid => 0,
                rootGid => 0,
                lumaFeed => <<"auto">>,
                qosParameters => #{}
            },
            <<"Storage Two">> => #{
                type => <<"nulldevice">>,
                storagePathType => <<"canonical">>,
                lumaFeed => <<"auto">>,
                qosParameters => #{<<"country">> => <<"PL">>}
            }
        }}],
        middleware_test_executor:executed_action()
    ).


storage_that_was_not_added_makes_the_request_bad() ->
    executor_adds([
        {<<"Storage One">>, {ok, ?STORAGE_ID}},
        {<<"Storage Two">>, ?ERR_STORAGE_TEST_FAILED(write)}
    ]),
    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_400_BAD_REQUEST,
            headers = #{?HDR_CONTENT_TYPE => <<"application/json">>},
            body = #{
                <<"Storage One">> => #{<<"id">> => ?STORAGE_ID},
                <<"Storage Two">> => #{
                    <<"error">> => errors:to_json(?ERR_STORAGE_TEST_FAILED(write))
                }
            }
        }},
        add_storages()
    ).


added_storage_needs_a_timeout_of_a_millisecond_at_least() ->
    ?assertEqual(
        ?ERR_BAD_VALUE_TOO_LOW(<<"Storage One.timeout">>, 1),
        add_storage(#{
            <<"type">> => <<"posix">>, <<"mountPoint">> => <<"/mnt/one">>, <<"timeout">> => 0
        })
    ).


added_s3_storage_needs_a_hostname_with_a_scheme_or_a_port() ->
    ?assertEqual(
        ?ERR_BAD_DATA(<<"Storage One.hostname">>, undefined),
        add_storage((s3_storage())#{<<"hostname">> => <<"s3.example.com">>})
    ).


added_s3_storage_needs_an_allowed_signature_version() ->
    ?assertEqual(
        ?ERR_BAD_VALUE_LIST_NOT_ALLOWED(<<"Storage One.signatureVersion">>, [4]),
        add_storage((s3_storage())#{<<"signatureVersion">> => 2})
    ).


added_s3_storage_needs_a_block_size_that_is_not_negative() ->
    ?assertEqual(
        ?ERR_BAD_VALUE_TOO_LOW(<<"Storage One.blockSize">>, 0),
        add_storage((s3_storage())#{<<"blockSize">> => -1})
    ).


%% Across the two descriptions each value differs from its default (but
%% storagePathType's, posix's only one), and readonly differs from
%% importedStorage in each, so a value dropped or taken from another field
%% shows.
details_of_a_storage_are_read_through_the_worker() ->
    Details = fun() ->
        middleware_test_utils:json_body(
            middleware_test_utils:get(?STORAGE_PATH, ?MEMBER_CLIENT([]))
        )
    end,
    ?assertEqual(
        #{
            <<"id">> => ?STORAGE_ID,
            <<"name">> => ?STORAGE_NAME,
            <<"type">> => ?STORAGE_TYPE,
            <<"timeout">> => 5000,
            <<"readonly">> => true,
            <<"importedStorage">> => false,
            <<"lumaFeed">> => <<"local">>,
            <<"qosParameters">> => #{<<"country">> => <<"PL">>},
            <<"rootUid">> => 1000,
            <<"rootGid">> => 1001,
            <<"mountPoint">> => <<"/mnt/one">>,
            <<"storagePathType">> => <<"canonical">>
        },
        Details()
    ),
    storage_described(?DESCRIPTION#storage_description{readonly = false, imported = true}),
    ?assertEqual(
        #{<<"readonly">> => false, <<"importedStorage">> => true},
        maps:with([<<"readonly">>, <<"importedStorage">>], Details())
    ).


storage_is_modified() ->
    Details = #{<<"id">> => ?STORAGE_ID, <<"verificationPassed">> => true},
    meck:expect(op_worker_storage, update, fun(?STORAGE_ID, _Params) -> Details end),

    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Details}},
        modify_storage(#{?STORAGE_NAME => #{
            <<"type">> => ?STORAGE_TYPE,
            <<"name">> => <<"Storage Renamed">>,
            <<"timeout">> => 5000
        }})
    ),
    ?assertEqual(
        #{type => ?STORAGE_TYPE, name => <<"Storage Renamed">>, timeout => 5000},
        meck:capture(first, op_worker_storage, update, '_', 2)
    ).


modification_names_the_storage_and_nothing_else() ->
    ?assertEqual(?ERR_MISSING_REQUIRED_VALUE(?STORAGE_NAME), modify_storage(#{})),
    ?assertEqual(
        ?ERR_BAD_VALUE_NOT_ALLOWED(<<"Storage Two">>, [?STORAGE_NAME]),
        modify_storage(#{<<"Storage Two">> => #{<<"type">> => ?STORAGE_TYPE}})
    ),
    ?assertEqual(
        ?ERR_BAD_VALUE_NOT_ALLOWED(<<"Storage Two">>, [?STORAGE_NAME]),
        modify_storage(#{
            ?STORAGE_NAME => #{<<"type">> => ?STORAGE_TYPE},
            <<"Storage Two">> => #{<<"type">> => ?STORAGE_TYPE}
        })
    ).


modification_keeps_the_type_of_the_storage() ->
    ?assertEqual(
        ?ERR_BAD_VALUE_NOT_ALLOWED(<<"Storage One.type">>, [?STORAGE_TYPE]),
        modify_storage(#{?STORAGE_NAME => #{<<"type">> => <<"nulldevice">>}})
    ).


modified_storage_needs_a_timeout_of_a_millisecond_at_least() ->
    ?assertEqual(
        ?ERR_BAD_VALUE_TOO_LOW(<<"Storage One.timeout">>, 1),
        modify_storage(#{?STORAGE_NAME => #{<<"type">> => ?STORAGE_TYPE, <<"timeout">> => 0}})
    ).


modified_s3_storage_needs_an_allowed_signature_version() ->
    storage_described((?DESCRIPTION)#storage_description{
        type = <<"s3">>,
        credentials = #s3_helper_credentials{access_key = <<"key">>, secret_key = <<"secret">>},
        configuration = #s3_helper_configuration{
            scheme = <<"https">>, hostname = <<"s3.example.com">>, bucket_name = <<"bucket1">>,
            storage_path_type = flat
        }
    }),
    ?assertEqual(
        ?ERR_BAD_VALUE_LIST_NOT_ALLOWED(<<"Storage One.signatureVersion">>, [4]),
        modify_storage(#{?STORAGE_NAME => #{<<"type">> => <<"s3">>, <<"signatureVersion">> => 2}})
    ).


storage_is_removed() ->
    ?assertEqual(ok, remove_storage()),
    ?assertEqual(
        [[?WORKER_NODE, ?STORAGE_ID]],
        middleware_test_utils:calls_of(op_worker_rpc, storage_safe_remove)
    ).


storage_that_supports_a_space_is_not_removed() ->
    meck:expect(op_worker_rpc, storage_supports_any_space, fun(?STORAGE_ID) -> true end),
    ?assertEqual(?ERR_STORAGE_IN_USE, remove_storage()).


%% @private
endpoints_of_a_storage_need_it_to_exist() ->
    [{middleware_test_utils:title("unknown storage", Endpoint), fun() ->
        meck:expect(op_worker_rpc, storage_exists, fun(?WORKER_NODE, ?STORAGE_ID) -> false end),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT))
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS_CHECKING_THAT_THE_STORAGE_EXISTS].


%% @private
every_endpoint_needs_a_registered_provider() ->
    [{middleware_test_utils:title("unregistered provider", Endpoint), fun() ->
        meck:expect(service_oneprovider, is_registered, fun() -> false end),
        ?assertEqual(
            ?ERR_UNREGISTERED_ONEPROVIDER,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- endpoints()].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(?MOCKED_WITH_PASSTHROUGH, [passthrough, no_link]),
    meck:new(op_worker_rpc, [no_link]).


%% @private
%% Before each test the provider is registered, and op-worker lists two
%% storages and describes the storage of ?STORAGE_PATH, which exists,
%% supports no space and is removed when asked. An action other than the
%% list, the read and the removal fails, and so does an addition until the
%% test says what the executor answers.
reset() ->
    middleware_test_utils:reset(handlers()),

    middleware_test_executor:runs_steps_in_place([
        {?SERVICE_OPW, get_storages}, {?SERVICE_OPW, remove_storage}
    ]),

    meck:expect(service_oneprovider, is_registered, fun() -> true end),
    meck:expect(nodes, any, fun(?SERVICE_OPW) -> {ok, ?WORKER_NODE} end),
    meck:expect(op_worker_rpc, get_storages, fun() -> {ok, [?STORAGE_ID, <<"storage2">>]} end),
    meck:expect(op_worker_rpc, storage_exists, fun(?WORKER_NODE, ?STORAGE_ID) -> true end),
    meck:expect(op_worker_rpc, storage_supports_any_space, fun(?STORAGE_ID) -> false end),
    meck:expect(op_worker_rpc, storage_safe_remove, fun(_Node, _StorageId) -> ok end),
    storage_described(?DESCRIPTION).


%% @private
%% Sets the description that op-worker gives of the storage of ?STORAGE_PATH.
storage_described(Description) ->
    meck:expect(op_worker_rpc, storage_describe, fun(?WORKER_NODE, ?STORAGE_ID) ->
        {ok, Description}
    end).


%% @private
%% Makes the executor answer an addition with the step of each storage,
%% which names the storage with what op_worker_storage:add/1 gave it.
executor_adds(Results) ->
    middleware_test_executor:returns(lists:flatmap(fun({Name, Result}) ->
        middleware_test_executor:steps(
            {service_op_worker, add_storage}, {[{"host1", {Name, Result}}], []}
        )
    end, Results) ++ middleware_test_executor:action_done(?SERVICE_OPW, add_storages)).


%% @private
add_storages() ->
    middleware_test_utils:post(?STORAGES_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
        <<"Storage One">> => #{
            <<"type">> => <<"posix">>, <<"mountPoint">> => <<"/mnt/one">>, <<"timeout">> => 5000
        },
        <<"Storage Two">> => #{
            <<"type">> => <<"nulldevice">>, <<"qosParameters">> => #{<<"country">> => <<"PL">>}
        }
    }).


%% @private
add_storage(Storage) ->
    middleware_test_utils:post(?STORAGES_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
        <<"Storage One">> => Storage
    }).


%% @private
modify_storage(Body) ->
    middleware_test_utils:patch(?STORAGE_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), Body).


%% @private
remove_storage() ->
    middleware_test_utils:delete(?STORAGE_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE])).


%% @private
s3_storage() ->
    #{
        <<"type">> => <<"s3">>,
        <<"hostname">> => <<"https://s3.example.com">>,
        <<"bucketName">> => <<"bucket1">>
    }.


%% @private
handlers() ->
    middleware_test_utils:handlers_of(middleware_test_utils:routes_of(?ROUTES)).


%% @private
%% Every endpoint of storages, with the storage in place of the binding of
%% its path.
endpoints() ->
    middleware_test_utils:endpoints(?ROUTES, #{<<"id">> => ?STORAGE_ID}).
