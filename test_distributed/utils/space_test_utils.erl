%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Utilities of the suites that test what a Oneprovider panel does with
%%% spaces: setting a space and its support up, and asserting a refusal.
%%% @end
%%%-------------------------------------------------------------------
-module(space_test_utils).
-author("Bartosz Walkowicz").

-include("api_test_runner.hrl").
-include_lib("onenv_ct/include/chart_values.hrl").

-export([
    create_space_and_support_token/1,
    create_and_support_space/3, create_and_support_space/4,
    is_supported/2,
    add_imported_storage/1, add_imported_storage/2,
    provider_hostnames/1,
    assert_refused/2
]).

-define(ATTEMPTS, 60).


%%%===================================================================
%%% API
%%%===================================================================


-spec create_space_and_support_token(SpaceName :: binary()) ->
    {SpaceId :: binary(), Token :: binary()}.
create_space_and_support_token(SpaceName) ->
    UserId = ozw_test_rpc:create_user(),
    SpaceId = ozw_test_rpc:create_space(UserId, SpaceName),
    {SpaceId, ozw_test_rpc:create_space_support_token(UserId, SpaceId)}.


-spec create_and_support_space(oct_background:entity_selector(), binary(), integer()) ->
    SpaceId :: binary().
create_and_support_space(ProviderSelector, StorageId, SupportSize) ->
    create_and_support_space(ProviderSelector, StorageId, SupportSize, str_utils:rand_hex(12)).


-spec create_and_support_space(oct_background:entity_selector(), binary(), integer(), binary()) ->
    SpaceId :: binary().
create_and_support_space(ProviderSelector, StorageId, SupportSize, SpaceName) ->
    {SpaceId, Token} = create_space_and_support_token(SpaceName),
    SpaceId = panel_test_rpc:support_space(ProviderSelector, StorageId, Token, SupportSize),
    ?assertEqual(true, is_supported(ProviderSelector, SpaceId), ?ATTEMPTS),
    SpaceId.


-spec is_supported(oct_background:entity_selector(), SpaceId :: binary()) -> boolean().
is_supported(ProviderSelector, SpaceId) ->
    lists:member(SpaceId, opw_test_rpc:get_spaces(ProviderSelector)).


-spec add_imported_storage(oct_background:entity_selector()) -> StorageId :: binary().
add_imported_storage(ProviderSelector) ->
    add_imported_storage(ProviderSelector, 0).


%%--------------------------------------------------------------------
%% @doc
%% Adds an imported posix storage with a directory of its own, holding the
%% given number of empty files: an auto import scans whatever the mount
%% point holds, and the more it holds, the longer a scan lasts.
%% @end
%%--------------------------------------------------------------------
-spec add_imported_storage(oct_background:entity_selector(), FilesCount :: non_neg_integer()) ->
    StorageId :: binary().
add_imported_storage(ProviderSelector, FilesCount) ->
    Name = str_utils:rand_hex(8),
    MountPoint = filename:join(?POSIX_MOUNTPOINT, Name),
    ok = panel_test_rpc:call(ProviderSelector, filelib, ensure_path, [MountPoint]),
    CreateFiles = str_utils:format("cd ~ts && seq 1 ~B | xargs -r touch", [MountPoint, FilesCount]),
    [] = panel_test_rpc:call(ProviderSelector, os, cmd, [CreateFiles]),
    panel_test_rpc:add_storage(ProviderSelector, #{Name => #{
        <<"type">> => <<"posix">>, <<"mountPoint">> => MountPoint, <<"importedStorage">> => true
    }}).


%%--------------------------------------------------------------------
%% @doc
%% Returns the hosts of the provider's workers, as an error raised on its
%% nodes names them.
%% @end
%%--------------------------------------------------------------------
-spec provider_hostnames(oct_background:entity_selector()) -> [binary()].
provider_hostnames(ProviderSelector) ->
    api_test_utils:to_hostnames(oct_background:get_provider_nodes(ProviderSelector)).


%%--------------------------------------------------------------------
%% @doc
%% Asserts that a REST response is the refusal that the error stands for: its
%% HTTP code and its JSON form.
%% @end
%%--------------------------------------------------------------------
-spec assert_refused(errors:error(), panel_test_rest:response()) -> ok.
assert_refused(ExpError, {ok, Code, _Headers, Body}) ->
    ?assertEqual({errors:to_http_code(ExpError), ?REST_ERROR(ExpError)}, {Code, Body}),
    ok.
