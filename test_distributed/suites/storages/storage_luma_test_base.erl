%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of a storage's LUMA: its configuration, and the mappings in its
%%% local feed and in its db. Each test adds the storages it works on; a
%%% suite of a scenario with a Oneprovider calls them.
%%% @end
%%%-------------------------------------------------------------------
-module(storage_luma_test_base).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").

%% tests
-export([
    luma_configuration_is_returned/1,

    user_mapping_is_added/1,
    user_mapping_without_a_display_uid_displays_the_uid_of_its_credentials/1,
    user_mapping_is_added_to_a_null_device/1,
    user_mapping_is_not_added_twice/1,
    user_mapping_with_credentials_of_another_type_is_not_added/1,
    user_mapping_with_posix_credentials_is_not_added_to_a_null_device/1,
    user_mapping_is_modified/1,
    unknown_user_mapping_is_not_modified/1,
    user_mapping_is_removed/1,

    credentials_of_a_space_are_set/1,
    credentials_of_a_space_are_removed/1,

    mappings_of_an_imported_storage_are_set/1,
    mappings_of_an_imported_storage_are_removed/1,
    mappings_of_an_imported_storage_need_the_storage_imported/1,
    uid_that_is_not_an_integer_is_refused/1,

    local_feed_of_a_storage_with_another_feed_is_not_found/1,
    luma_db_is_cleared/1
]).

-type selector() :: oct_background:entity_selector().

-define(POSIX(Feed), #{
    <<"type">> => <<"posix">>, <<"mountPoint">> => ?POSIX_MOUNTPOINT, <<"lumaFeed">> => Feed
}).
-define(SUPPORT_SIZE, 10000000).

%% The paths of the mappings, under the local feed and under the db.
-define(USERS, <<"/storage_access/all/onedata_user_to_credentials">>).
-define(DEFAULT_CREDENTIALS, <<"/storage_access/posix_compatible/default_credentials">>).
-define(DISPLAY_CREDENTIALS, <<"/display_credentials/all/default">>).
-define(UIDS, <<"/storage_import/posix_compatible/uid_to_onedata_user">>).
-define(ACL_USERS, <<"/storage_import/posix_compatible/acl_user_to_onedata_user">>).
-define(ACL_GROUPS, <<"/storage_import/posix_compatible/acl_group_to_onedata_group">>).

-define(ONEDATA_USER(UserId), #{
    <<"mappingScheme">> => <<"onedataUser">>, <<"onedataUserId">> => UserId
}).
-define(ONEDATA_GROUP, #{
    <<"mappingScheme">> => <<"onedataGroup">>, <<"onedataGroupId">> => <<"group1">>
}).


%%%===================================================================
%%% Tests
%%%===================================================================


-spec luma_configuration_is_returned(selector()) -> ok.
luma_configuration_is_returned(ProviderSelector) ->
    lists:foreach(fun(Configuration) ->
        {StorageId, _Name} = storage_test_utils:create(
            ProviderSelector, maps:merge(?POSIX(<<"auto">>), Configuration)
        ),
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, Configuration},
            ask(ProviderSelector, get, StorageId, <<"/config">>)
        )
    end, [
        #{<<"lumaFeed">> => <<"auto">>},
        #{<<"lumaFeed">> => <<"local">>},
        #{
            <<"lumaFeed">> => <<"external">>,
            <<"lumaFeedUrl">> => <<"http://luma.example.com">>,
            <<"lumaFeedApiKey">> => <<"key">>
        }
    ]).


-spec user_mapping_is_added(selector()) -> ok.
user_mapping_is_added(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        add_user_mapping(ProviderSelector, StorageId, UserId, 1000, 2000)
    ),

    ?assertEqual(
        {1000, 2000}, uids_of_user(ProviderSelector, StorageId, local_feed(?USERS, UserId))
    ),
    ?assertEqual({1000, 2000}, uids_of_user(ProviderSelector, StorageId, db(?USERS, UserId))).


-spec user_mapping_without_a_display_uid_displays_the_uid_of_its_credentials(selector()) -> ok.
user_mapping_without_a_display_uid_displays_the_uid_of_its_credentials(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        add_user_mapping(ProviderSelector, StorageId, UserId, #{
            <<"storageCredentials">> => #{<<"type">> => <<"posix">>, <<"uid">> => 1000}
        })
    ),

    ?assertEqual(
        {1000, 1000}, uids_of_user(ProviderSelector, StorageId, local_feed(?USERS, UserId))
    ).


-spec user_mapping_is_added_to_a_null_device(selector()) -> ok.
user_mapping_is_added_to_a_null_device(ProviderSelector) ->
    StorageId = add_null_device_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        add_user_mapping(ProviderSelector, StorageId, UserId, #{
            <<"storageCredentials">> => #{<<"type">> => <<"nulldevice">>, <<"uid">> => 1000},
            <<"displayUid">> => 2000
        })
    ),

    ?assertEqual(
        {1000, 2000}, uids_of_user(ProviderSelector, StorageId, local_feed(?USERS, UserId))
    ).


-spec user_mapping_is_not_added_twice(selector()) -> ok.
user_mapping_is_not_added_twice(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),
    {ok, ?HTTP_204_NO_CONTENT, _, _} = add_user_mapping(
        ProviderSelector, StorageId, UserId, 1000, 2000
    ),

    panel_test_rest:assert_refused(
        ?ERR_ON_NODES(?ERROR_ALREADY_EXISTS, panel_test_utils:hostnames(ProviderSelector)),
        add_user_mapping(ProviderSelector, StorageId, UserId, 1001, 2001)
    ),

    ?assertEqual(
        {1000, 2000}, uids_of_user(ProviderSelector, StorageId, local_feed(?USERS, UserId))
    ).


-spec user_mapping_with_credentials_of_another_type_is_not_added(selector()) -> ok.
user_mapping_with_credentials_of_another_type_is_not_added(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),

    panel_test_rest:assert_refused(
        ?ERR_ON_NODES(
            ?ERR_BAD_VALUE_NOT_ALLOWED(<<"type">>, [<<"posix">>]),
            panel_test_utils:hostnames(ProviderSelector)
        ),
        ask(ProviderSelector, post, StorageId, local_feed(?USERS), #{
            <<"onedataUser">> => ?ONEDATA_USER(UserId),
            <<"storageUser">> => #{<<"storageCredentials">> => #{
                <<"type">> => <<"s3">>,
                <<"accessKey">> => <<"key">>,
                <<"secretKey">> => <<"secret">>
            }}
        })
    ),

    assert_not_found(ProviderSelector, StorageId, local_feed(?USERS, UserId)).


-spec user_mapping_with_posix_credentials_is_not_added_to_a_null_device(selector()) -> ok.
user_mapping_with_posix_credentials_is_not_added_to_a_null_device(ProviderSelector) ->
    StorageId = add_null_device_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),

    panel_test_rest:assert_refused(
        ?ERR_ON_NODES(
            ?ERR_BAD_VALUE_NOT_ALLOWED(<<"type">>, [<<"nulldevice">>]),
            panel_test_utils:hostnames(ProviderSelector)
        ),
        add_user_mapping(ProviderSelector, StorageId, UserId, 1000, 2000)
    ),

    assert_not_found(ProviderSelector, StorageId, local_feed(?USERS, UserId)).


-spec user_mapping_is_modified(selector()) -> ok.
user_mapping_is_modified(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),
    {ok, ?HTTP_204_NO_CONTENT, _, _} = add_user_mapping(
        ProviderSelector, StorageId, UserId, 1000, 2000
    ),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        modify_user_mapping(ProviderSelector, StorageId, UserId, 1001, 2001)
    ),

    ?assertEqual(
        {1001, 2001}, uids_of_user(ProviderSelector, StorageId, local_feed(?USERS, UserId))
    ),
    ?assertEqual({1001, 2001}, uids_of_user(ProviderSelector, StorageId, db(?USERS, UserId))).


-spec unknown_user_mapping_is_not_modified(selector()) -> ok.
unknown_user_mapping_is_not_modified(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),

    panel_test_rest:assert_refused(
        ?ERR_ON_NODES(?ERROR_NOT_FOUND, panel_test_utils:hostnames(ProviderSelector)),
        modify_user_mapping(ProviderSelector, StorageId, UserId, 1001, 2001)
    ),

    assert_not_found(ProviderSelector, StorageId, local_feed(?USERS, UserId)).


-spec user_mapping_is_removed(selector()) -> ok.
user_mapping_is_removed(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),
    {ok, ?HTTP_204_NO_CONTENT, _, _} = add_user_mapping(
        ProviderSelector, StorageId, UserId, 1000, 2000
    ),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        ask(ProviderSelector, delete, StorageId, local_feed(?USERS, UserId))
    ),

    assert_not_found(ProviderSelector, StorageId, local_feed(?USERS, UserId)),
    assert_not_found(ProviderSelector, StorageId, db(?USERS, UserId)).


-spec credentials_of_a_space_are_set(selector()) -> ok.
credentials_of_a_space_are_set(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    SpaceId = space_test_utils:create_and_support_space(
        ProviderSelector, StorageId, ?SUPPORT_SIZE
    ),
    Default = #{<<"uid">> => 1000, <<"gid">> => 2000},
    Display = #{<<"uid">> => 3000, <<"gid">> => 4000},

    lists:foreach(fun({Path, Credentials}) ->
        ?assertMatch(
            {ok, ?HTTP_204_NO_CONTENT, _, _},
            ask(ProviderSelector, put, StorageId, local_feed(Path, SpaceId), Credentials)
        )
    end, [{?DEFAULT_CREDENTIALS, Default}, {?DISPLAY_CREDENTIALS, Display}]),

    lists:foreach(fun({Path, Credentials}) ->
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, Credentials},
            ask(ProviderSelector, get, StorageId, local_feed(Path, SpaceId))
        ),
        ?assertMatch(
            {ok, ?HTTP_200_OK, _, Credentials},
            ask(ProviderSelector, get, StorageId, db(Path, SpaceId))
        )
    end, [{?DEFAULT_CREDENTIALS, Default}, {?DISPLAY_CREDENTIALS, Display}]).


-spec credentials_of_a_space_are_removed(selector()) -> ok.
credentials_of_a_space_are_removed(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    SpaceId = space_test_utils:create_and_support_space(
        ProviderSelector, StorageId, ?SUPPORT_SIZE
    ),
    Credentials = #{<<"uid">> => 1000, <<"gid">> => 2000},
    lists:foreach(fun(Path) ->
        {ok, ?HTTP_204_NO_CONTENT, _, _} = ask(
            ProviderSelector, put, StorageId, local_feed(Path, SpaceId), Credentials
        )
    end, [?DEFAULT_CREDENTIALS, ?DISPLAY_CREDENTIALS]),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        ask(ProviderSelector, delete, StorageId, local_feed(?DEFAULT_CREDENTIALS, SpaceId))
    ),
    assert_not_found(ProviderSelector, StorageId, local_feed(?DEFAULT_CREDENTIALS, SpaceId)),
    assert_not_found(ProviderSelector, StorageId, db(?DEFAULT_CREDENTIALS, SpaceId)),
    ?assertMatch(
        {ok, ?HTTP_200_OK, _, Credentials},
        ask(ProviderSelector, get, StorageId, local_feed(?DISPLAY_CREDENTIALS, SpaceId))
    ),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _},
        ask(ProviderSelector, delete, StorageId, local_feed(?DISPLAY_CREDENTIALS, SpaceId))
    ),
    assert_not_found(ProviderSelector, StorageId, local_feed(?DISPLAY_CREDENTIALS, SpaceId)),
    assert_not_found(ProviderSelector, StorageId, db(?DISPLAY_CREDENTIALS, SpaceId)).


-spec mappings_of_an_imported_storage_are_set(selector()) -> ok.
mappings_of_an_imported_storage_are_set(ProviderSelector) ->
    StorageId = add_imported_storage_with_a_local_feed(ProviderSelector),

    lists:foreach(fun({Path, Mapping}) ->
        ?assertMatch(
            {ok, ?HTTP_204_NO_CONTENT, _, _},
            ask(ProviderSelector, put, StorageId, local_feed(Path), Mapping)
        ),
        ?assertEqual(Mapping, mapping(ProviderSelector, StorageId, local_feed(Path), Mapping)),
        ?assertEqual(Mapping, mapping(ProviderSelector, StorageId, db(Path), Mapping))
    end, mappings_of_an_imported_storage()).


-spec mappings_of_an_imported_storage_are_removed(selector()) -> ok.
mappings_of_an_imported_storage_are_removed(ProviderSelector) ->
    StorageId = add_imported_storage_with_a_local_feed(ProviderSelector),

    lists:foreach(fun({Path, Mapping}) ->
        {ok, ?HTTP_204_NO_CONTENT, _, _} = ask(
            ProviderSelector, put, StorageId, local_feed(Path), Mapping
        ),
        ?assertMatch(
            {ok, ?HTTP_204_NO_CONTENT, _, _},
            ask(ProviderSelector, delete, StorageId, local_feed(Path))
        ),
        assert_not_found(ProviderSelector, StorageId, local_feed(Path)),
        assert_not_found(ProviderSelector, StorageId, db(Path))
    end, mappings_of_an_imported_storage()).


-spec mappings_of_an_imported_storage_need_the_storage_imported(selector()) -> ok.
mappings_of_an_imported_storage_need_the_storage_imported(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),

    lists:foreach(fun({Path, Mapping}) ->
        panel_test_rest:assert_refused(
            Path,
            ?ERR_ON_NODES(
                ?ERR_REQUIRES_IMPORTED_STORAGE(StorageId),
                panel_test_utils:hostnames(ProviderSelector)
            ),
            ask(ProviderSelector, put, StorageId, local_feed(Path), Mapping)
        )
    end, mappings_of_an_imported_storage()).


-spec uid_that_is_not_an_integer_is_refused(selector()) -> ok.
uid_that_is_not_an_integer_is_refused(ProviderSelector) ->
    StorageId = add_imported_storage_with_a_local_feed(ProviderSelector),
    OfBadUid = <<?UIDS/binary, "/one">>,

    lists:foreach(fun(Answer) ->
        panel_test_rest:assert_refused(?ERR_BAD_VALUE_INTEGER(<<"uid">>), Answer)
    end, [
        ask(ProviderSelector, put, StorageId, local_feed(OfBadUid), ?ONEDATA_USER(<<"user1">>)),
        ask(ProviderSelector, get, StorageId, local_feed(OfBadUid)),
        ask(ProviderSelector, delete, StorageId, local_feed(OfBadUid)),
        ask(ProviderSelector, get, StorageId, db(OfBadUid)),
        ask(ProviderSelector, delete, StorageId, db(OfBadUid))
    ]).


-spec local_feed_of_a_storage_with_another_feed_is_not_found(selector()) -> ok.
local_feed_of_a_storage_with_another_feed_is_not_found(ProviderSelector) ->
    {StorageId, _Name} = storage_test_utils:create(ProviderSelector, ?POSIX(<<"auto">>)),
    UserId = ozw_test_rpc:create_user(),
    Credentials = #{<<"uid">> => 1000, <<"gid">> => 2000},

    lists:foreach(fun(Answer) ->
        panel_test_rest:assert_refused(
            ?ERR_ON_NODES(?ERROR_NOT_FOUND, panel_test_utils:hostnames(ProviderSelector)), Answer
        )
    end, [
        add_user_mapping(ProviderSelector, StorageId, UserId, 1000, 2000),
        modify_user_mapping(ProviderSelector, StorageId, UserId, 1001, 2001),
        ask(ProviderSelector, get, StorageId, local_feed(?USERS, UserId)),
        ask(ProviderSelector, delete, StorageId, local_feed(?USERS, UserId))
    ] ++ lists:flatmap(fun({Path, Body}) -> [
        ask(ProviderSelector, put, StorageId, local_feed(Path), Body),
        ask(ProviderSelector, get, StorageId, local_feed(Path)),
        ask(ProviderSelector, delete, StorageId, local_feed(Path))
    ] end, [
        {<<?DEFAULT_CREDENTIALS/binary, "/space1">>, Credentials},
        {<<?DISPLAY_CREDENTIALS/binary, "/space1">>, Credentials}
        | mappings_of_an_imported_storage()
    ])).


-spec luma_db_is_cleared(selector()) -> ok.
luma_db_is_cleared(ProviderSelector) ->
    StorageId = add_storage_with_a_local_feed(ProviderSelector),
    UserId = ozw_test_rpc:create_user(),
    SpaceId = space_test_utils:create_and_support_space(
        ProviderSelector, StorageId, ?SUPPORT_SIZE
    ),
    {ok, ?HTTP_204_NO_CONTENT, _, _} = add_user_mapping(
        ProviderSelector, StorageId, UserId, 1000, 2000
    ),
    {ok, ?HTTP_204_NO_CONTENT, _, _} = ask(
        ProviderSelector, put, StorageId, local_feed(?DEFAULT_CREDENTIALS, SpaceId),
        #{<<"uid">> => 1000, <<"gid">> => 2000}
    ),

    ?assertMatch(
        {ok, ?HTTP_204_NO_CONTENT, _, _}, ask(ProviderSelector, delete, StorageId, <<"/db">>)
    ),

    assert_not_found(ProviderSelector, StorageId, db(?USERS, UserId)),
    assert_not_found(ProviderSelector, StorageId, db(?DEFAULT_CREDENTIALS, SpaceId)).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
add_storage_with_a_local_feed(ProviderSelector) ->
    {StorageId, _Name} = storage_test_utils:create(ProviderSelector, ?POSIX(<<"local">>)),
    StorageId.


%% @private
add_imported_storage_with_a_local_feed(ProviderSelector) ->
    {StorageId, _Name} = storage_test_utils:create(
        ProviderSelector, (?POSIX(<<"local">>))#{<<"importedStorage">> => true}
    ),
    StorageId.


%% @private
%% The mappings that only an imported storage has, each with its path under
%% the local feed and under the db.
mappings_of_an_imported_storage() ->
    UserId = ozw_test_rpc:create_user(),
    [
        {<<?UIDS/binary, "/1000">>, ?ONEDATA_USER(UserId)},
        {<<?ACL_USERS/binary, "/acl-user1">>, ?ONEDATA_USER(UserId)},
        {<<?ACL_GROUPS/binary, "/acl-group1">>, ?ONEDATA_GROUP}
    ].


%% @private
add_null_device_with_a_local_feed(ProviderSelector) ->
    {StorageId, _Name} = storage_test_utils:create(ProviderSelector, #{
        <<"type">> => <<"nulldevice">>, <<"lumaFeed">> => <<"local">>
    }),
    StorageId.


%% @private
add_user_mapping(ProviderSelector, StorageId, UserId, Uid, DisplayUid) ->
    add_user_mapping(ProviderSelector, StorageId, UserId, storage_user(Uid, DisplayUid)).


%% @private
add_user_mapping(ProviderSelector, StorageId, UserId, StorageUser) ->
    ask(ProviderSelector, post, StorageId, local_feed(?USERS), #{
        <<"onedataUser">> => ?ONEDATA_USER(UserId), <<"storageUser">> => StorageUser
    }).


%% @private
modify_user_mapping(ProviderSelector, StorageId, UserId, Uid, DisplayUid) ->
    ask(
        ProviderSelector, patch, StorageId, local_feed(?USERS, UserId),
        storage_user(Uid, DisplayUid)
    ).


%% @private
storage_user(Uid, DisplayUid) ->
    #{
        <<"storageCredentials">> => #{<<"type">> => <<"posix">>, <<"uid">> => Uid},
        <<"displayUid">> => DisplayUid
    }.


%% @private
%% Returns the uid of the credentials and the display uid that a user is
%% mapped to. The answer gives a number now as a number, now as a string, so
%% only the values are read.
uids_of_user(ProviderSelector, StorageId, PathInLuma) ->
    {ok, _, _, #{
        <<"storageCredentials">> := #{<<"uid">> := Uid}, <<"displayUid">> := DisplayUid
    }} = ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{
            <<"storageCredentials">> := #{<<"uid">> := _}, <<"displayUid">> := _
        }},
        ask(ProviderSelector, get, StorageId, PathInLuma)
    ),
    {to_integer(Uid), to_integer(DisplayUid)}.


%% @private
to_integer(Number) when is_integer(Number) -> Number;
to_integer(Number) when is_binary(Number) -> binary_to_integer(Number).


%% @private
%% Returns the mapping at a path, without the keys that the given one lacks:
%% the answer names the keys of the other mapping scheme too, as nulls.
mapping(ProviderSelector, StorageId, PathInLuma, Given) ->
    {ok, _, _, Mapping} = ?assertMatch(
        {ok, ?HTTP_200_OK, _, _}, ask(ProviderSelector, get, StorageId, PathInLuma)
    ),
    maps:with(maps:keys(Given), Mapping).


%% @private
assert_not_found(ProviderSelector, StorageId, PathInLuma) ->
    panel_test_rest:assert_refused(
        ?ERR_ON_NODES(?ERROR_NOT_FOUND, panel_test_utils:hostnames(ProviderSelector)),
        ask(ProviderSelector, get, StorageId, PathInLuma)
    ).


%% @private
ask(ProviderSelector, Method, StorageId, PathInLuma) ->
    panel_test_rest:request(ProviderSelector, #{
        method => Method, path => path(StorageId, PathInLuma), auth => root
    }).


%% @private
ask(ProviderSelector, Method, StorageId, PathInLuma, Body) ->
    panel_test_rest:request(ProviderSelector, #{
        method => Method, path => path(StorageId, PathInLuma), auth => root, json => Body
    }).


%% @private
path(StorageId, PathInLuma) ->
    <<"/provider/storages/", StorageId/binary, "/luma", PathInLuma/binary>>.


%% @private
local_feed(PathOfMapping) ->
    <<"/local_feed", PathOfMapping/binary>>.


%% @private
local_feed(PathOfMappings, Key) ->
    <<"/local_feed", PathOfMappings/binary, "/", Key/binary>>.


%% @private
db(PathOfMapping) ->
    <<"/db", PathOfMapping/binary>>.


%% @private
db(PathOfMappings, Key) ->
    <<"/db", PathOfMappings/binary, "/", Key/binary>>.
