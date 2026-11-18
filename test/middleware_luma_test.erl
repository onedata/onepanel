%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a storage's LUMA, down to the mocked
%%% calls of op-worker: the handlers' process/1 and the steps of
%%% service_op_worker run, the service executor doesn't.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_luma_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-define(LUMA_ROUTES,
    luma_db_rest_routes:routes() ++ luma_db_local_feed_rest_routes:routes()
).

-define(STORAGE_ID, <<"storage1">>).
-define(STORAGE_TYPE, <<"posix">>).

-define(CONFIGURATION_PATH, <<"/provider/storages/storage1/luma/config">>).
-define(DB_PATH, <<"/provider/storages/storage1/luma/db">>).
-define(LOCAL_FEED_PATH, <<"/provider/storages/storage1/luma/local_feed">>).

-define(ONEDATA_USER, #{
    <<"mappingScheme">> => <<"onedataUser">>, <<"onedataUserId">> => <<"user1">>
}).
-define(ONEDATA_GROUP, #{
    <<"mappingScheme">> => <<"onedataGroup">>, <<"onedataGroupId">> => <<"group1">>
}).
-define(POSIX_CREDENTIALS, #{<<"uid">> => 1000, <<"gid">> => 2000}).

%% What op-worker says of a mapping; the panel passes it on as it is.
-define(DESCRIPTION, #{<<"described">> => <<"by op-worker">>}).


%%%===================================================================
%%% Tests
%%%===================================================================


luma_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0, [
        fun configuration_of_the_feed_is_returned/0,
        fun configuration_lacks_what_the_storage_lacks/0,
        fun db_is_cleared/0,
        fun user_mapping_is_added/0,
        fun added_user_mapping_needs_credentials_of_the_type_of_the_storage/0,
        fun user_mapping_is_modified/0,
        fun user_mapping_is_modified_without_its_display_uid/0
    ]
    ++ mappings_are_read_from_the_db_whatever_the_feed()
    ++ mappings_are_read_from_the_local_feed()
    ++ mappings_are_stored_in_the_local_feed()
    ++ mappings_are_removed_from_the_db_whatever_the_feed()
    ++ mappings_are_removed_from_the_local_feed()
    ++ uid_has_to_be_an_integer()
    ++ local_feed_needs_a_storage_that_has_it()
    ++ every_endpoint_needs_a_registered_provider()
    ++ every_endpoint_needs_op_worker_healthy()
    ++ every_endpoint_needs_the_other_services_healthy()
    }}.


configuration_of_the_feed_is_returned() ->
    storage_found(#{
        name => <<"Storage One">>,
        type => ?STORAGE_TYPE,
        lumaFeed => <<"external">>,
        lumaFeedUrl => <<"https://luma.example.com">>,
        lumaFeedApiKey => <<"key">>
    }),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = #{
            lumaFeed => <<"external">>,
            lumaFeedUrl => <<"https://luma.example.com">>,
            lumaFeedApiKey => <<"key">>
        }}},
        middleware_test_utils:get(?CONFIGURATION_PATH, ?MEMBER_CLIENT([]))
    ).


configuration_lacks_what_the_storage_lacks() ->
    storage_found(#{type => ?STORAGE_TYPE, lumaFeed => <<"auto">>}),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = #{lumaFeed => <<"auto">>}}},
        middleware_test_utils:get(?CONFIGURATION_PATH, ?MEMBER_CLIENT([]))
    ).


db_is_cleared() ->
    meck:expect(op_worker_rpc, luma_clear_db, fun(_StorageId) -> ok end),
    ?assertEqual(
        ok, middleware_test_utils:delete(?DB_PATH, ?MEMBER_CLIENT([?CLUSTER_UPDATE]))
    ),
    ?assertEqual([[?STORAGE_ID]], calls_of(luma_clear_db)).


%% The storage user goes to op-worker without the type of its credentials and
%% with its numbers written as binaries, which op-worker reads as numbers.
user_mapping_is_added() ->
    meck:expect(op_worker_rpc, luma_storage_users_store, fun(_, _, _) -> ok end),
    ?assertEqual(
        ok,
        add_user_mapping(#{<<"type">> => ?STORAGE_TYPE, <<"uid">> => 1000})
    ),
    ?assertEqual(
        [[?STORAGE_ID, ?ONEDATA_USER, #{
            <<"storageCredentials">> => #{<<"uid">> => <<"1000">>},
            <<"displayUid">> => <<"2000">>
        }]],
        calls_of(luma_storage_users_store)
    ).


added_user_mapping_needs_credentials_of_the_type_of_the_storage() ->
    ?assertMatch(
        {error, _},
        add_user_mapping(#{
            <<"type">> => <<"s3">>, <<"accessKey">> => <<"key">>, <<"secretKey">> => <<"secret">>
        })
    ),
    ?assertEqual([storage_get_luma_feed], asked_of_op_worker()).


user_mapping_is_modified() ->
    meck:expect(op_worker_rpc, luma_storage_users_update, fun(_, _, _) -> ok end),
    ?assertEqual(
        ok,
        middleware_test_utils:patch(
            <<?LOCAL_FEED_PATH/binary, "/storage_access/all/onedata_user_to_credentials/user1">>,
            ?MEMBER_CLIENT([?CLUSTER_UPDATE]),
            #{
                <<"storageCredentials">> => #{<<"type">> => ?STORAGE_TYPE, <<"uid">> => 1000},
                <<"displayUid">> => 2000
            }
        )
    ),
    % only the credentials are checked: what else a modification should send
    % on, and in what form, isn't settled
    ?assertMatch(
        [[?STORAGE_ID, <<"user1">>, #{<<"storageCredentials">> := #{<<"uid">> := <<"1000">>}}]],
        calls_of(luma_storage_users_update)
    ).


%% The UID that Oneclient shows for the owner of a file is optional in a
%% modification, as in an addition.
user_mapping_is_modified_without_its_display_uid() ->
    meck:expect(op_worker_rpc, luma_storage_users_update, fun(_, _, _) -> ok end),
    ?assertEqual(
        ok,
        middleware_test_utils:patch(
            <<?LOCAL_FEED_PATH/binary, "/storage_access/all/onedata_user_to_credentials/user1">>,
            ?MEMBER_CLIENT([?CLUSTER_UPDATE]),
            #{<<"storageCredentials">> => #{<<"type">> => ?STORAGE_TYPE, <<"uid">> => 1000}}
        )
    ),
    ?assertMatch(
        [[?STORAGE_ID, <<"user1">>, #{<<"storageCredentials">> := #{<<"uid">> := <<"1000">>}}]],
        calls_of(luma_storage_users_update)
    ).


%% @private
mappings_are_read_from_the_db_whatever_the_feed() ->
    [{title("read from the db", Mapping), fun() ->
        storage_has_feed(auto),
        mapping_is_read(db_path(Mapping), Mapping)
    end} || Mapping <- mappings()].


%% @private
mappings_are_read_from_the_local_feed() ->
    [{title("read from the local feed", Mapping), fun() ->
        mapping_is_read(local_feed_path(Mapping), Mapping)
    end} || Mapping <- mappings()].


%% @private
mappings_are_stored_in_the_local_feed() ->
    [{title("stored in the local feed", Mapping), fun() ->
        meck:expect(op_worker_rpc, Store, fun(_, _, _) -> ok end),
        ?assertEqual(
            ok,
            middleware_test_utils:put(
                local_feed_path(Mapping), ?MEMBER_CLIENT([?CLUSTER_UPDATE]), Body
            )
        ),
        ?assertEqual([[?STORAGE_ID, Key, Body]], calls_of(Store))
    end} || Mapping = #{store := Store, body := Body, key_for_op_worker := Key} <- mappings()].


%% @private
mappings_are_removed_from_the_db_whatever_the_feed() ->
    [{title("removed from the db", Mapping), fun() ->
        storage_has_feed(auto),
        mapping_is_removed(db_path(Mapping), Mapping)
    end} || Mapping <- mappings()].


%% @private
mappings_are_removed_from_the_local_feed() ->
    [{title("removed from the local feed", Mapping), fun() ->
        mapping_is_removed(local_feed_path(Mapping), Mapping)
    end} || Mapping <- mappings()].


%% @private
uid_has_to_be_an_integer() ->
    OfBadUid = (mapping_of_a_uid())#{key => <<"one">>},
    [{title("uid that is not an integer", Endpoint), fun() ->
        ?assertEqual(
            ?ERR_BAD_VALUE_INTEGER(uid),
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        ),
        ?assertEqual([], asked_of_op_worker())
    end} || Endpoint = {Method, Path} <- [
        {'GET', db_path(OfBadUid)},
        {'DELETE', db_path(OfBadUid)},
        {'GET', local_feed_path(OfBadUid)},
        {'PUT', local_feed_path(OfBadUid)},
        {'DELETE', local_feed_path(OfBadUid)}
    ]].


%% @private
local_feed_needs_a_storage_that_has_it() ->
    [{title("storage with another feed", Endpoint), fun() ->
        storage_has_feed(auto),
        ?assertMatch({error, _}, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)),
        ?assertEqual([storage_get_luma_feed], asked_of_op_worker())
    end} || Endpoint = {Method, Path} <- endpoints(), is_of_the_local_feed(Path)].


%% @private
every_endpoint_needs_a_registered_provider() ->
    [{title("unregistered provider", Endpoint), fun() ->
        meck:expect(service_oneprovider, is_registered, fun() -> false end),
        ?assertEqual(
            ?ERR_UNREGISTERED_ONEPROVIDER,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- endpoints()].


%% @private
every_endpoint_needs_op_worker_healthy() ->
    [{title("op-worker down", Endpoint), fun() ->
        meck:expect(service, is_healthy, fun(?SERVICE_OPW) -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- endpoints()].


%% @private
every_endpoint_needs_the_other_services_healthy() ->
    [{title("another service down", Endpoint), fun() ->
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE,
            middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || Endpoint = {Method, Path} <- endpoints()].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(
        [middleware_handler_utils, service_oneprovider, op_worker_storage],
        [passthrough, no_link]
    ),
    meck:new(op_worker_rpc, [no_link]).


%% @private
%% Before each test the provider is registered, the storage is a posix one
%% with a local feed, and op-worker has been asked nothing.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset([middleware_handler_utils, service_oneprovider, op_worker_storage, op_worker_rpc]),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end)
    end, Handlers),
    run_steps_in_place_of_the_executor(),
    meck:expect(service_oneprovider, is_registered, fun() -> true end),
    storage_found(#{type => ?STORAGE_TYPE}),
    storage_has_feed(local).


%% @private
%% Makes a service action run its step function at once. The executor
%% delivers the failure of a step in its own way, so of a request that a step
%% refuses the tests check only that it fails and what op-worker was asked.
run_steps_in_place_of_the_executor() ->
    meck:expect(middleware_handler_utils, service_call, fun(?SERVICE_OPW, Action, Ctx) ->
        case service_op_worker:Action(Ctx) of
            {ok, _} = Result -> Result;
            Result -> {ok, Result}
        end
    end),
    meck:expect(middleware_handler_utils, service_exec, fun(?SERVICE_OPW, Action, Ctx) ->
        service_op_worker:Action(Ctx),
        ok
    end).


%% @private
storage_found(Details) ->
    meck:expect(op_worker_storage, get, fun(?STORAGE_ID) -> Details end).


%% @private
storage_has_feed(Feed) ->
    meck:expect(op_worker_rpc, storage_get_luma_feed, fun(?STORAGE_ID) -> Feed end).


%% @private
%% The kinds of mappings of a LUMA DB: the path of one under the db and under
%% the local feed, its key in the path and as op-worker gets it, and the
%% functions of op_worker_rpc that read and delete it. All but a user's
%% credentials are stored by a PUT of the body, which op-worker gets as it is.
mappings() -> [
    #{
        name => "credentials of a user",
        path => <<"storage_access/all/onedata_user_to_credentials">>,
        key => <<"user1">>,
        key_for_op_worker => <<"user1">>,
        read => luma_storage_users_get_and_describe,
        delete => luma_storage_users_delete
    },
    #{
        name => "default posix credentials of a space",
        path => <<"storage_access/posix_compatible/default_credentials">>,
        key => <<"space1">>,
        key_for_op_worker => <<"space1">>,
        read => luma_spaces_posix_storage_defaults_get_and_describe,
        store => luma_spaces_posix_storage_defaults_store,
        delete => luma_spaces_posix_storage_defaults_delete,
        body => ?POSIX_CREDENTIALS
    },
    #{
        name => "display credentials of a space",
        path => <<"display_credentials/all/default">>,
        key => <<"space1">>,
        key_for_op_worker => <<"space1">>,
        read => luma_spaces_display_defaults_get_and_describe,
        store => luma_spaces_display_defaults_store,
        delete => luma_spaces_display_defaults_delete,
        body => ?POSIX_CREDENTIALS
    },
    mapping_of_a_uid(),
    #{
        name => "user of an ACL user",
        path => <<"storage_import/posix_compatible/acl_user_to_onedata_user">>,
        key => <<"acl-user1">>,
        key_for_op_worker => <<"acl-user1">>,
        read => luma_onedata_users_get_by_acl_user_and_describe,
        store => luma_onedata_users_store_by_acl_user,
        delete => luma_onedata_users_delete_acl_user_mapping,
        body => ?ONEDATA_USER
    },
    #{
        name => "group of an ACL group",
        path => <<"storage_import/posix_compatible/acl_group_to_onedata_group">>,
        key => <<"acl-group1">>,
        key_for_op_worker => <<"acl-group1">>,
        read => luma_onedata_groups_get_and_describe,
        store => luma_onedata_groups_store,
        delete => luma_onedata_groups_delete,
        body => ?ONEDATA_GROUP
    }
].


%% @private
mapping_of_a_uid() ->
    #{
        name => "user of a uid",
        path => <<"storage_import/posix_compatible/uid_to_onedata_user">>,
        key => <<"1000">>,
        key_for_op_worker => 1000,
        read => luma_onedata_users_get_by_uid_and_describe,
        store => luma_onedata_users_store_by_uid,
        delete => luma_onedata_users_delete_uid_mapping,
        body => ?ONEDATA_USER
    }.


%% @private
db_path(#{path := Path, key := Key}) ->
    <<?DB_PATH/binary, "/", Path/binary, "/", Key/binary>>.


%% @private
local_feed_path(#{path := Path, key := Key}) ->
    <<?LOCAL_FEED_PATH/binary, "/", Path/binary, "/", Key/binary>>.


%% @private
mapping_is_read(Path, #{read := Read, key_for_op_worker := Key}) ->
    meck:expect(op_worker_rpc, Read, fun(_, _) -> {ok, ?DESCRIPTION} end),
    ?assertEqual(
        {ok, #rest_resp{code = ?HTTP_200_OK, body = ?DESCRIPTION}},
        middleware_test_utils:get(Path, ?MEMBER_CLIENT([?CLUSTER_VIEW]))
    ),
    ?assertEqual([[?STORAGE_ID, Key]], calls_of(Read)).


%% @private
mapping_is_removed(Path, #{delete := Delete, key_for_op_worker := Key}) ->
    meck:expect(op_worker_rpc, Delete, fun(_, _) -> ok end),
    ?assertEqual(ok, middleware_test_utils:delete(Path, ?MEMBER_CLIENT([?CLUSTER_UPDATE]))),
    ?assertEqual([[?STORAGE_ID, Key]], calls_of(Delete)).


%% @private
add_user_mapping(StorageCredentials) ->
    middleware_test_utils:post(
        <<?LOCAL_FEED_PATH/binary, "/storage_access/all/onedata_user_to_credentials">>,
        ?MEMBER_CLIENT([?CLUSTER_UPDATE]),
        #{
            <<"onedataUser">> => ?ONEDATA_USER,
            <<"storageUser">> => #{
                <<"storageCredentials">> => StorageCredentials, <<"displayUid">> => 2000
            }
        }
    ).


%% @private
%% The arguments of each call of a function of op_worker_rpc, in order.
calls_of(Function) ->
    [Args || {op_worker_rpc, Called, Args} <- calls_of_op_worker(), Called == Function].


%% @private
asked_of_op_worker() ->
    lists:usort([Function || {op_worker_rpc, Function, _Args} <- calls_of_op_worker()]).


%% @private
calls_of_op_worker() ->
    [element(2, Call) || Call <- meck:history(op_worker_rpc)].


%% @private
handlers() ->
    lists:usort([middleware_test_utils:handler_of(RestReq) || {_Path, RestReq} <- ?LUMA_ROUTES]).


%% @private
%% Every endpoint of LUMA, with a value in place of each binding of its path.
endpoints() ->
    [{Method, with_bindings(Path)} || {Path, #rest_req{method = Method}} <- ?LUMA_ROUTES].


%% @private
with_bindings(Path) ->
    str_utils:join_binary(lists:map(fun
        (<<":id">>) -> ?STORAGE_ID;
        (<<":uid">>) -> <<"1000">>;
        (<<":", Binding/binary>>) -> Binding;
        (Segment) -> Segment
    end, binary:split(Path, <<"/">>, [global])), <<"/">>).


%% @private
is_of_the_local_feed(Path) ->
    binary:match(Path, ?LOCAL_FEED_PATH) /= nomatch.


%% @private
title(What, #{name := Name}) ->
    lists:flatten(io_lib:format("~ts: ~ts", [What, Name]));
title(Condition, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [Condition, Method, Path])).
