%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2020 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Utility functions used in API tests.
%%% @end
%%%-------------------------------------------------------------------
-module(api_test_utils).
-author("Bartosz Walkowicz").

-export([get_storage_id_by_name/2, describe_storage/2]).
-export([to_hostnames/1]).

%%%===================================================================
%%% API
%%%===================================================================


-spec get_storage_id_by_name(oct_background:entity_selector(), binary()) -> binary().
get_storage_id_by_name(EntitySelector, StorageName) ->
    StorageIds = opw_test_rpc:get_storages(EntitySelector),
    Storages = [describe_storage(EntitySelector, X) || X <- StorageIds],

    [StorageId | _] = [maps:get(<<"id">>, X) || X <- Storages, (maps:get(<<"name">>, X) == StorageName)],
    StorageId.


-spec describe_storage(oct_background:entity_selector(), op_worker_storage:id()) ->
    json_utils:json_map().
describe_storage(ProviderSelector, StorageId) ->
    StorageDescription = opw_test_rpc:storage_describe(ProviderSelector, StorageId),
    StorageDescriptionMap = storage_spec_builder:description_to_map(StorageDescription),
    onepanel_utils:convert(StorageDescriptionMap, {keys, binary}).


-spec to_hostnames([node()]) -> [binary()].
to_hostnames(Nodes) ->
    [list_to_binary(utils:get_host(X)) || X <- Nodes].
