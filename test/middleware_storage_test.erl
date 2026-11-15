%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a Oneprovider's storages, down to
%%% the mocked process/1 of their handlers; a modification runs its handler's
%%% process/1, down to the mocked update of the storage.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_storage_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include_lib("ctool/include/http/headers.hrl").

-define(LIST_HANDLER, storage_list_get_middleware_handler).
-define(ADD_HANDLER, storage_instances_create_middleware_handler).
-define(DETAILS_HANDLER, storage_instance_get_middleware_handler).
-define(MODIFY_HANDLER, storage_instance_update_middleware_handler).
-define(REMOVE_HANDLER, storage_instance_delete_middleware_handler).
-define(HANDLERS, [
    ?LIST_HANDLER, ?ADD_HANDLER, ?DETAILS_HANDLER, ?MODIFY_HANDLER, ?REMOVE_HANDLER
]).

-define(STORAGES_PATH, <<"/provider/storages">>).
-define(STORAGE_PATH, <<"/provider/storages/storage1">>).
-define(ENDPOINTS, [
    {'GET', ?STORAGES_PATH},
    {'POST', ?STORAGES_PATH},
    {'GET', ?STORAGE_PATH},
    {'PATCH', ?STORAGE_PATH},
    {'DELETE', ?STORAGE_PATH}
]).
%% GET refuses an unknown storage too, but in process/1, which is mocked here.
-define(ENDPOINTS_CHECKING_THAT_THE_STORAGE_EXISTS, [
    {'PATCH', ?STORAGE_PATH},
    {'DELETE', ?STORAGE_PATH}
]).

%% The storage that the requests to ?STORAGE_PATH find, unless a test says
%% otherwise.
-define(STORAGE_NAME, <<"Storage One">>).
-define(STORAGE_TYPE, <<"posix">>).


%%%===================================================================
%%% Tests
%%%===================================================================


storage_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun storages_are_listed/0,
        fun storages_are_added/0,
        fun storage_that_was_not_added_makes_the_request_bad/0,
        fun added_storage_needs_a_timeout_of_a_millisecond_at_least/0,
        fun added_s3_storage_needs_a_hostname_with_a_scheme_or_a_port/0,
        fun added_s3_storage_needs_an_allowed_signature_version/0,
        fun added_s3_storage_needs_a_block_size_that_is_not_negative/0,
        fun details_of_a_storage_are_returned_in_the_types_of_its_model/0,
        fun storage_is_modified/0,
        fun modification_names_the_storage_and_nothing_else/0,
        fun modification_keeps_the_type_of_the_storage/0,
        fun modified_storage_needs_a_timeout_of_a_millisecond_at_least/0,
        fun modified_s3_storage_needs_an_allowed_signature_version/0,
        fun storage_is_removed/0,
        fun storage_that_supports_a_space_is_not_removed/0
    ]
    ++ modifying_and_removing_need_the_storage_to_exist()
    ++ every_endpoint_needs_a_registered_provider()
    ++ every_endpoint_needs_op_worker_healthy()
    ++ every_endpoint_needs_the_other_services_healthy()
    }}.


storages_are_listed() ->
    middleware_test_utils:mock_process(?LIST_HANDLER, {ok, [<<"storage1">>, <<"storage2">>]}),
    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_200_OK, body = #{<<"ids">> => [<<"storage1">>, <<"storage2">>]}
        }},
        middleware_test_utils:get(?STORAGES_PATH, ?MEMBER_CLIENT([]))
    ).


storages_are_added() ->
    Added = #{
        <<"Storage One">> => #{<<"id">> => <<"storage1">>},
        <<"Storage Two">> => #{<<"id">> => <<"storage2">>}
    },
    middleware_test_utils:mock_process(?ADD_HANDLER, {ok, Added}),

    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = Added}},
        middleware_test_utils:post(?STORAGES_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]), #{
            <<"Storage One">> => #{
                <<"type">> => <<"posix">>,
                <<"mountPoint">> => <<"/mnt/one">>,
                <<"timeout">> => 5000
            },
            <<"Storage Two">> => #{
                <<"type">> => <<"nulldevice">>,
                <<"qosParameters">> => #{<<"country">> => <<"PL">>}
            }
        })
    ),
    % each storage comes with the defaults of its type
    ?assertEqual(
        #{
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
        },
        middleware_test_utils:input_given_to_process(?ADD_HANDLER)
    ).


storage_that_was_not_added_makes_the_request_bad() ->
    Results = #{
        <<"Storage One">> => #{<<"id">> => <<"storage1">>},
        <<"Storage Two">> => #{<<"error">> => errors:to_json(?ERR_STORAGE_TEST_FAILED(write))}
    },
    middleware_test_utils:mock_process(?ADD_HANDLER, {ok, Results}),

    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_400_BAD_REQUEST,
            headers = #{?HDR_CONTENT_TYPE => <<"application/json">>},
            body = Results
        }},
        middleware_test_utils:request('POST', ?STORAGES_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]))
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


details_of_a_storage_are_returned_in_the_types_of_its_model() ->
    middleware_test_utils:mock_process(?DETAILS_HANDLER, {ok, #{
        id => <<"storage1">>,
        name => ?STORAGE_NAME,
        type => <<"webdav">>,
        endpoint => <<"https://dav.example.com">>,
        connectionPoolSize => <<"25">>,
        verifyServerCertificate => <<"true">>,
        readonly => false,
        qosParameters => #{<<"storageId">> => <<"storage1">>}
    }}),

    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = #{
            <<"id">> => <<"storage1">>,
            <<"name">> => ?STORAGE_NAME,
            <<"type">> => <<"webdav">>,
            <<"endpoint">> => <<"https://dav.example.com">>,
            <<"connectionPoolSize">> => 25,
            <<"verifyServerCertificate">> => true,
            <<"readonly">> => false,
            <<"qosParameters">> => #{<<"storageId">> => <<"storage1">>}
        }}},
        middleware_test_utils:get(?STORAGE_PATH, ?MEMBER_CLIENT([]))
    ).


%% The handler keeps a state of its own, out of which input_given_to_process/1
%% can't read the input: its process/1 runs here, down to the mocked update.
storage_is_modified() ->
    Details = #{<<"id">> => <<"storage1">>, <<"verificationPassed">> => true},
    meck:expect(?MODIFY_HANDLER, process, fun(State) -> meck:passthrough([State]) end),
    meck:expect(op_worker_storage, update, fun(<<"storage1">>, _Params) -> Details end),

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
    storage_found(#{name => ?STORAGE_NAME, type => <<"s3">>}),
    ?assertEqual(
        ?ERR_BAD_VALUE_LIST_NOT_ALLOWED(<<"Storage One.signatureVersion">>, [4]),
        modify_storage(#{?STORAGE_NAME => #{<<"type">> => <<"s3">>, <<"signatureVersion">> => 2}})
    ).


storage_is_removed() ->
    middleware_test_utils:mock_process(?REMOVE_HANDLER, ok),
    ?assertEqual(ok, remove_storage()).


storage_that_supports_a_space_is_not_removed() ->
    meck:expect(op_worker_storage, can_be_removed, fun(<<"storage1">>) -> false end),
    ?assertEqual(?ERR_STORAGE_IN_USE, remove_storage()).


%% @private
modifying_and_removing_need_the_storage_to_exist() ->
    [{title("unknown storage", Endpoint), fun() ->
        meck:expect(op_worker_storage, exists, fun(<<"storage1">>) -> false end),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT))
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS_CHECKING_THAT_THE_STORAGE_EXISTS].


%% @private
every_endpoint_needs_a_registered_provider() ->
    [{title("unregistered provider", Endpoint), fun() ->
        meck:expect(service_oneprovider, is_registered, fun() -> false end),
        ?assertEqual(
            ?ERR_UNREGISTERED_ONEPROVIDER,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS].


%% @private
every_endpoint_needs_op_worker_healthy() ->
    [{title("op-worker down", Endpoint), fun() ->
        meck:expect(service, is_healthy, fun(?SERVICE_OPW) -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS].


%% @private
every_endpoint_needs_the_other_services_healthy() ->
    [{title("another service down", Endpoint), fun() ->
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- ?ENDPOINTS].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(?HANDLERS),
    meck:new(
        [op_worker_storage, service_oneprovider, middleware_handler_utils],
        [passthrough, no_link]
    ).


%% @private
%% Before each test the provider is registered, the storage of ?STORAGE_PATH
%% exists and supports no space, and no process/1 is mocked.
reset() ->
    middleware_test_utils:reset(?HANDLERS),
    meck:reset([op_worker_storage, service_oneprovider, middleware_handler_utils]),
    meck:expect(service_oneprovider, is_registered, fun() -> true end),
    meck:expect(op_worker_storage, exists, fun(<<"storage1">>) -> true end),
    meck:expect(op_worker_storage, can_be_removed, fun(<<"storage1">>) -> true end),
    storage_found(#{name => ?STORAGE_NAME, type => ?STORAGE_TYPE}).


%% @private
%% Sets the details that the handlers find of the storage of ?STORAGE_PATH.
storage_found(Details) ->
    meck:expect(middleware_handler_utils, service_call,
        fun(?SERVICE_OPW, get_storages, #{id := <<"storage1">>}) -> {ok, Details} end).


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
title(Condition, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [Condition, Method, Path])).
