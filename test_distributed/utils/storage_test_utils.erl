%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Utilities of the suites that test what a Oneprovider panel does with
%%% storages: the requests, and the checks that are the same for a storage of
%%% any type. A suite gives them the parameters of its type.
%%% @end
%%%-------------------------------------------------------------------
-module(storage_test_utils).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").

%% Requests
-export([add/2, add/3, list/1, get/2, modify/4, remove/2]).
%% Checks
-export([
    create/2,
    check_added/2, check_added/3,
    check_not_added/3,
    check_details/3, check_details/4,
    check_modified/3,
    check_unverified_modification_changes_nothing/3,
    check_removed/2,
    check_serves_io/2
]).
%% State of op-worker
-export([describe/2, ids_named/2]).

-type selector() :: oct_background:entity_selector().
%% The parameters of a storage as the REST API takes them, its type among them.
-type spec() :: json_utils:json_map().
-type storage() :: {StorageId :: binary(), Name :: binary()}.

-export_type([spec/0, storage/0]).

-define(SUPPORT_SIZE, 10000000).
-define(ATTEMPTS, 60).


%%%===================================================================
%%% Requests
%%%===================================================================


-spec add(selector(), Name :: binary(), spec()) -> panel_test_rest:response().
add(ProviderSelector, Name, Spec) ->
    add(ProviderSelector, #{Name => Spec}).


-spec add(selector(), #{Name :: binary() => spec()}) -> panel_test_rest:response().
add(ProviderSelector, Specs) ->
    panel_test_rest:post(ProviderSelector, <<"/provider/storages">>, #{
        auth => root, json => Specs
    }).


-spec list(selector()) -> panel_test_rest:response().
list(ProviderSelector) ->
    panel_test_rest:get(ProviderSelector, <<"/provider/storages">>, #{auth => root}).


-spec get(selector(), StorageId :: binary()) -> panel_test_rest:response().
get(ProviderSelector, StorageId) ->
    panel_test_rest:get(ProviderSelector, path(StorageId), #{auth => root}).


%%--------------------------------------------------------------------
%% @doc
%% Modifies the storage that has the given name: the request names the storage
%% it modifies.
%% @end
%%--------------------------------------------------------------------
-spec modify(selector(), StorageId :: binary(), Name :: binary(), Change :: spec()) ->
    panel_test_rest:response().
modify(ProviderSelector, StorageId, Name, Change) ->
    panel_test_rest:patch(ProviderSelector, path(StorageId), #{
        auth => root, json => #{Name => Change}
    }).


-spec remove(selector(), StorageId :: binary()) -> panel_test_rest:response().
remove(ProviderSelector, StorageId) ->
    panel_test_rest:delete(ProviderSelector, path(StorageId), #{auth => root}).


%%%===================================================================
%%% Checks
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Adds a storage under a name of its own, for a case to work on.
%% @end
%%--------------------------------------------------------------------
-spec create(selector(), spec()) -> storage().
create(ProviderSelector, Spec) ->
    Name = str_utils:rand_hex(10),
    {ok, ?HTTP_200_OK, _, #{Name := #{<<"id">> := StorageId}}} = ?assertMatch(
        {ok, ?HTTP_200_OK, _, #{Name := #{<<"id">> := _}}}, add(ProviderSelector, Name, Spec)
    ),
    {StorageId, Name}.


%%--------------------------------------------------------------------
%% @doc
%% Adds a storage and checks that op-worker has it, that its details show
%% the parameters it was added with, and that it serves I/O.
%% @end
%%--------------------------------------------------------------------
-spec check_added(selector(), spec()) -> ok.
check_added(ProviderSelector, Spec) ->
    check_added(ProviderSelector, Spec, #{}).


%%--------------------------------------------------------------------
%% @doc
%% As check_added/2, for a storage whose details show some of its parameters
%% otherwise than they were given: a secret hidden, a value completed.
%% @end
%%--------------------------------------------------------------------
-spec check_added(selector(), spec(), ShownOtherwise :: json_utils:json_map()) -> ok.
check_added(ProviderSelector, Spec, ShownOtherwise) ->
    {StorageId, _Name} = create(ProviderSelector, Spec),
    ?assertEqual(
        true, lists:member(StorageId, opw_test_rpc:get_storages(ProviderSelector)), ?ATTEMPTS
    ),

    ExpShown = case maps:merge(Spec, ShownOtherwise) of
        Shown = #{<<"qosParameters">> := Qos} ->
            Shown#{<<"qosParameters">> => maps:merge(Qos, own_qos(ProviderSelector, StorageId))};
        Shown ->
            Shown
    end,
    {ok, Code, _, Details} = get(ProviderSelector, StorageId),
    ?assertEqual({?HTTP_200_OK, ExpShown}, {Code, maps:with(maps:keys(ExpShown), Details)}),

    check_serves_io(ProviderSelector, StorageId).


%%--------------------------------------------------------------------
%% @doc
%% Checks that adding the storage is refused with the error, under the
%% storage's name, and leaves no storage of that name.
%% @end
%%--------------------------------------------------------------------
-spec check_not_added(selector(), spec(), errors:error()) -> ok.
check_not_added(ProviderSelector, Spec, ExpError) ->
    Name = str_utils:rand_hex(10),
    {ok, Code, _, Body} = add(ProviderSelector, Name, Spec),
    ?assertEqual({?HTTP_400_BAD_REQUEST, #{Name => ?REST_ERROR(ExpError)}}, {Code, Body}),
    ?assertEqual([], ids_named(ProviderSelector, Name)),
    ok.


%%--------------------------------------------------------------------
%% @doc
%% Adds a storage and checks its details: what it was added with, what a
%% storage of any type gets, and what the suite expects of the type beyond
%% that (the defaults of the type, a secret hidden).
%% @end
%%--------------------------------------------------------------------
-spec check_details(selector(), spec(), ExpOfTheType :: json_utils:json_map()) -> ok.
check_details(ProviderSelector, Spec, ExpOfTheType) ->
    check_details(ProviderSelector, create(ProviderSelector, Spec), Spec, ExpOfTheType).


%%--------------------------------------------------------------------
%% @doc
%% Checks the details of a storage that was added with the given parameters,
%% as check_details/3 does.
%% @end
%%--------------------------------------------------------------------
-spec check_details(selector(), storage(), spec(), ExpOfTheType :: json_utils:json_map()) -> ok.
check_details(ProviderSelector, {StorageId, Name}, Spec, ExpOfTheType) ->
    ExpOfAnyType = #{
        <<"id">> => StorageId,
        <<"name">> => Name,
        <<"lumaFeed">> => <<"auto">>,
        <<"importedStorage">> => false,
        <<"readonly">> => false,
        <<"qosParameters">> => own_qos(ProviderSelector, StorageId)
    },
    {ok, Code, _, Details} = get(ProviderSelector, StorageId),
    ?assertEqual(
        {?HTTP_200_OK, maps_utils:merge([ExpOfAnyType, Spec, ExpOfTheType])}, {Code, Details}
    ),
    ok.


%%--------------------------------------------------------------------
%% @doc
%% Modifies the storage and checks that the change is in the answer, which
%% reports a passed verification, and in op-worker, and that the storage
%% serves I/O.
%% @end
%%--------------------------------------------------------------------
-spec check_modified(selector(), storage(), Change :: json_utils:json_map()) -> ok.
check_modified(ProviderSelector, {StorageId, Name}, Change) ->
    Details = #{<<"type">> := Type} = describe(ProviderSelector, StorageId),
    ExpDetails = json_utils:merge([Details, Change]),

    {ok, Code, _, Body} = modify(ProviderSelector, StorageId, Name, Change#{<<"type">> => Type}),

    ?assertEqual({?HTTP_200_OK, ExpDetails#{<<"verificationPassed">> => true}}, {Code, Body}),
    ?assertEqual(ExpDetails, describe(ProviderSelector, StorageId)),
    check_serves_io(ProviderSelector, StorageId).


%%--------------------------------------------------------------------
%% @doc
%% Modifies the storage so that it fails its test, and checks that the answer
%% reports a failed verification with the details as they were, that
%% op-worker has them unchanged, and that the storage still serves I/O.
%% @end
%%--------------------------------------------------------------------
-spec check_unverified_modification_changes_nothing(
    selector(), storage(), Change :: json_utils:json_map()
) -> ok.
check_unverified_modification_changes_nothing(ProviderSelector, {StorageId, Name}, Change) ->
    Details = #{<<"type">> := Type} = describe(ProviderSelector, StorageId),

    {ok, Code, _, Body} = modify(ProviderSelector, StorageId, Name, Change#{<<"type">> => Type}),

    ?assertEqual({?HTTP_200_OK, Details#{<<"verificationPassed">> => false}}, {Code, Body}),
    ?assertEqual(Details, describe(ProviderSelector, StorageId)),
    check_serves_io(ProviderSelector, StorageId).


%%--------------------------------------------------------------------
%% @doc
%% Removes the storage and checks that op-worker has it no more.
%% @end
%%--------------------------------------------------------------------
-spec check_removed(selector(), storage()) -> ok.
check_removed(ProviderSelector, {StorageId, _Name}) ->
    ?assertMatch({ok, ?HTTP_204_NO_CONTENT, _, _}, remove(ProviderSelector, StorageId)),
    ?assertEqual(false, lists:member(StorageId, opw_test_rpc:get_storages(ProviderSelector))),
    ok.


%%--------------------------------------------------------------------
%% @doc
%% Checks that a user can write a file and read it back in a new space that
%% the storage supports. A null device keeps no data and an HTTP storage
%% takes no writes, so there is nothing to check on them.
%% @end
%%--------------------------------------------------------------------
-spec check_serves_io(selector(), StorageId :: binary()) -> ok.
check_serves_io(ProviderSelector, StorageId) ->
    case describe(ProviderSelector, StorageId) of
        #{<<"type">> := Type} when Type == <<"nulldevice">>; Type == <<"http">> ->
            ok;
        _ ->
            UserId = ozw_test_rpc:create_user(),
            SpaceName = str_utils:rand_hex(10),
            SpaceId = ozw_test_rpc:create_space(UserId, SpaceName),
            SupportToken = ozw_test_rpc:create_space_support_token(UserId, SpaceId),
            SpaceId = panel_test_rpc:support_space(
                ProviderSelector, StorageId, SupportToken, ?SUPPORT_SIZE
            ),
            AccessToken = ozw_test_rpc:create_user_temporary_access_token(zone, UserId),
            ?assertEqual(
                SpaceId,
                opw_test_rpc:get_user_space_by_name(ProviderSelector, SpaceName, AccessToken),
                ?ATTEMPTS
            ),
            SpacePath = filename:join(["/", SpaceName]),
            ?assertEqual(
                ok,
                opw_test_rpc:perform_io_test(ProviderSelector, SpacePath, AccessToken),
                ?ATTEMPTS
            ),
            ok
    end.


%%%===================================================================
%%% State of op-worker
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Returns the storage as op-worker describes it, in the form of the REST
%% API's details.
%% @end
%%--------------------------------------------------------------------
-spec describe(selector(), StorageId :: binary()) -> json_utils:json_map().
describe(ProviderSelector, StorageId) ->
    to_details(opw_test_rpc:storage_describe(ProviderSelector, StorageId)).


-spec ids_named(selector(), Name :: binary()) -> [StorageId :: binary()].
ids_named(ProviderSelector, Name) ->
    lists:filter(fun(StorageId) ->
        % a storage listed may be gone by now, removed by a case that runs in parallel
        case opw_test_rpc:call(ProviderSelector, test_rpc_api, storage_describe, [StorageId]) of
            {ok, Description} -> maps:get(<<"name">>, to_details(Description)) == Name;
            {error, not_found} -> false
        end
    end, opw_test_rpc:get_storages(ProviderSelector)).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
%% The QoS parameters that every storage of the provider has, whatever it
%% was added with.
own_qos(ProviderSelector, StorageId) ->
    #{
        <<"providerId">> => oct_background:get_provider_id(ProviderSelector),
        <<"storageId">> => StorageId
    }.


%% @private
to_details(Description) ->
    onepanel_utils:convert(storage_spec_builder:description_to_map(Description), {keys, binary}).


%% @private
path(StorageId) ->
    <<"/provider/storages/", StorageId/binary>>.
