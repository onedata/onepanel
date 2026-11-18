%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of who may call each REST endpoint: a table with a row for
%%% every endpoint, and each row asked of every kind of client.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_authorization_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-define(LUMA_DB(PathInLuma), <<"/provider/storages/:id/luma/db", PathInLuma>>).
-define(LUMA_LOCAL_FEED(PathInLuma), <<"/provider/storages/:id/luma/local_feed", PathInLuma>>).

%% Who may call an endpoint, besides root (the owner of the emergency
%% passphrase), who may call every one:
%%   anyone                   - every client, also one that didn't authenticate
%%   peer_or_member           - another node of the panel, or a member of the cluster
%%   member                   - a member of the cluster, whatever its privileges
%%   {member_with, Privilege} - a member of the cluster holding the privilege
%%   root_only                - nobody else
%%   by_state                 - it depends on the state of the cluster, so the
%%                              endpoint's own tests say it
-define(WHO_MAY_CALL, [
    %% panel, hosts and cluster
    {'GET',    <<"/cluster">>, member},
    {'POST',   <<"/cluster/invite_user_token">>, {member_with, ?CLUSTER_ADD_USER}},
    {'GET',    <<"/cluster/members_summary">>, {member_with, ?CLUSTER_VIEW}},
    {'GET',    <<"/configuration">>, anyone},
    {'GET',    <<"/cookie">>, peer_or_member},
    {'GET',    <<"/dns_check">>, member},
    {'GET',    <<"/dns_check/configuration">>, member},
    {'PATCH',  <<"/dns_check/configuration">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/emergency_passphrase">>, anyone},
    {'PUT',    <<"/emergency_passphrase">>, by_state},
    {'GET',    <<"/health">>, anyone},
    {'GET',    <<"/hosts">>, member},
    {'POST',   <<"/hosts">>, {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', <<"/hosts/:host">>, {member_with, ?CLUSTER_UPDATE}},
    {'POST',   <<"/invite_tokens">>, {member_with, ?CLUSTER_UPDATE}},
    {'POST',   <<"/join_cluster">>, by_state},
    {'GET',    <<"/node">>, anyone},
    {'GET',    <<"/progress">>, member},
    {'PATCH',  <<"/progress">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/tasks/:id">>, member},
    {'GET',    <<"/test_image">>, anyone},
    {'GET',    <<"/user">>, member},
    {'GET',    <<"/user/clusters">>, member},
    {'GET',    <<"/user/clusters/:id">>, member},
    {'GET',    <<"/web_cert">>, member},
    {'PATCH',  <<"/web_cert">>, {member_with, ?CLUSTER_UPDATE}},

    %% Oneprovider and its services
    {'GET',    <<"/provider">>, member},
    {'POST',   <<"/provider">>, root_only},
    {'PATCH',  <<"/provider">>, {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', <<"/provider">>, {member_with, ?CLUSTER_DELETE}},
    {'GET',    <<"/provider/cluster_ips">>, member},
    {'PATCH',  <<"/provider/cluster_ips">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/configuration">>, member},
    {'POST',   <<"/provider/configuration">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/databases">>, member},
    {'POST',   <<"/provider/databases">>, {member_with, ?CLUSTER_UPDATE}},
    {'PATCH',  <<"/provider/databases">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/databases/:host">>, member},
    {'PATCH',  <<"/provider/databases/:host">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/debug/transfers_mock">>, member},
    {'PATCH',  <<"/provider/debug/transfers_mock">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/managers">>, member},
    {'POST',   <<"/provider/managers">>, {member_with, ?CLUSTER_UPDATE}},
    {'PATCH',  <<"/provider/managers">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/managers/:host">>, member},
    {'PATCH',  <<"/provider/managers/:host">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/nagios">>, member},
    {'GET',    <<"/provider/ones3">>, member},
    {'POST',   <<"/provider/ones3">>, {member_with, ?CLUSTER_UPDATE}},
    {'PATCH',  <<"/provider/ones3">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/ones3/:host">>, member},
    {'PATCH',  <<"/provider/ones3/:host">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/onezone_info">>, member},
    {'GET',    <<"/provider/workers">>, member},
    {'POST',   <<"/provider/workers">>, {member_with, ?CLUSTER_UPDATE}},
    {'PATCH',  <<"/provider/workers">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/workers/:host">>, member},
    {'PATCH',  <<"/provider/workers/:host">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/providers/:id">>, member},

    %% spaces
    {'GET',    <<"/provider/spaces">>, member},
    {'POST',   <<"/provider/spaces">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/spaces/:id">>, member},
    {'PATCH',  <<"/provider/spaces/:id">>, {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', <<"/provider/spaces/:id">>, {member_with, ?CLUSTER_UPDATE}},
    {'POST',   <<"/provider/spaces/:id/auto-cleaning/cancel">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/spaces/:id/auto-cleaning/configuration">>, member},
    {'PATCH',  <<"/provider/spaces/:id/auto-cleaning/configuration">>,
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/spaces/:id/auto-cleaning/reports">>, member},
    {'GET',    <<"/provider/spaces/:id/auto-cleaning/reports/:report_id">>, member},
    {'POST',   <<"/provider/spaces/:id/auto-cleaning/start">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/spaces/:id/auto-cleaning/status">>, member},
    {'GET',    <<"/provider/spaces/:id/file-popularity/configuration">>, member},
    {'PATCH',  <<"/provider/spaces/:id/file-popularity/configuration">>,
        {member_with, ?CLUSTER_UPDATE}},
    {'POST',   <<"/provider/spaces/:id/storage-import/auto/force-start">>,
        {member_with, ?CLUSTER_UPDATE}},
    {'POST',   <<"/provider/spaces/:id/storage-import/auto/force-stop">>,
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/spaces/:id/storage-import/auto/info">>, member},
    {'GET',    <<"/provider/spaces/:id/storage-import/auto/stats">>, member},
    {'GET',    <<"/provider/spaces/:id/storage-import/manual/example">>, member},

    %% storages
    {'GET',    <<"/provider/storages">>, member},
    {'POST',   <<"/provider/storages">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/provider/storages/:id">>, member},
    {'PATCH',  <<"/provider/storages/:id">>, {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', <<"/provider/storages/:id">>, {member_with, ?CLUSTER_UPDATE}},

    %% LUMA
    {'GET',    <<"/provider/storages/:id/luma/config">>, member},
    {'DELETE', ?LUMA_DB(""), {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_DB("/display_credentials/all/default/:space_id"),
        {member_with, ?CLUSTER_VIEW}},
    {'DELETE', ?LUMA_DB("/display_credentials/all/default/:space_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_DB("/storage_access/all/onedata_user_to_credentials/:onedata_user_id"),
        {member_with, ?CLUSTER_VIEW}},
    {'DELETE', ?LUMA_DB("/storage_access/all/onedata_user_to_credentials/:onedata_user_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_DB("/storage_access/posix_compatible/default_credentials/:space_id"),
        {member_with, ?CLUSTER_VIEW}},
    {'DELETE', ?LUMA_DB("/storage_access/posix_compatible/default_credentials/:space_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_DB("/storage_import/posix_compatible/acl_group_to_onedata_group/:groupname"),
        {member_with, ?CLUSTER_VIEW}},
    {'DELETE', ?LUMA_DB("/storage_import/posix_compatible/acl_group_to_onedata_group/:groupname"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_DB("/storage_import/posix_compatible/acl_user_to_onedata_user/:username"),
        {member_with, ?CLUSTER_VIEW}},
    {'DELETE', ?LUMA_DB("/storage_import/posix_compatible/acl_user_to_onedata_user/:username"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_DB("/storage_import/posix_compatible/uid_to_onedata_user/:uid"),
        {member_with, ?CLUSTER_VIEW}},
    {'DELETE', ?LUMA_DB("/storage_import/posix_compatible/uid_to_onedata_user/:uid"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_LOCAL_FEED("/display_credentials/all/default/:space_id"),
        {member_with, ?CLUSTER_VIEW}},
    {'PUT',    ?LUMA_LOCAL_FEED("/display_credentials/all/default/:space_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', ?LUMA_LOCAL_FEED("/display_credentials/all/default/:space_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'POST',   ?LUMA_LOCAL_FEED("/storage_access/all/onedata_user_to_credentials"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_LOCAL_FEED("/storage_access/all/onedata_user_to_credentials/:onedata_user_id"),
        {member_with, ?CLUSTER_VIEW}},
    {'PATCH',  ?LUMA_LOCAL_FEED("/storage_access/all/onedata_user_to_credentials/:onedata_user_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', ?LUMA_LOCAL_FEED("/storage_access/all/onedata_user_to_credentials/:onedata_user_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_LOCAL_FEED("/storage_access/posix_compatible/default_credentials/:space_id"),
        {member_with, ?CLUSTER_VIEW}},
    {'PUT',    ?LUMA_LOCAL_FEED("/storage_access/posix_compatible/default_credentials/:space_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', ?LUMA_LOCAL_FEED("/storage_access/posix_compatible/default_credentials/:space_id"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/acl_group_to_onedata_group/:groupname"),
        {member_with, ?CLUSTER_VIEW}},
    {'PUT',    ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/acl_group_to_onedata_group/:groupname"),
        {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/acl_group_to_onedata_group/:groupname"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/acl_user_to_onedata_user/:username"),
        {member_with, ?CLUSTER_VIEW}},
    {'PUT',    ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/acl_user_to_onedata_user/:username"),
        {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/acl_user_to_onedata_user/:username"),
        {member_with, ?CLUSTER_UPDATE}},
    {'GET',    ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/uid_to_onedata_user/:uid"),
        {member_with, ?CLUSTER_VIEW}},
    {'PUT',    ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/uid_to_onedata_user/:uid"),
        {member_with, ?CLUSTER_UPDATE}},
    {'DELETE', ?LUMA_LOCAL_FEED("/storage_import/posix_compatible/uid_to_onedata_user/:uid"),
        {member_with, ?CLUSTER_UPDATE}},

    %% Onezone and its services
    {'GET',    <<"/zone/cluster_ips">>, member},
    {'PATCH',  <<"/zone/cluster_ips">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/configuration">>, member},
    {'POST',   <<"/zone/configuration">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/databases">>, member},
    {'POST',   <<"/zone/databases">>, {member_with, ?CLUSTER_UPDATE}},
    {'PATCH',  <<"/zone/databases">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/databases/:host">>, member},
    {'PATCH',  <<"/zone/databases/:host">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/gui_messages/:id">>, member},
    {'PATCH',  <<"/zone/gui_messages/:id">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/managers">>, member},
    {'POST',   <<"/zone/managers">>, {member_with, ?CLUSTER_UPDATE}},
    {'PATCH',  <<"/zone/managers">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/managers/:host">>, member},
    {'PATCH',  <<"/zone/managers/:host">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/nagios">>, member},
    {'GET',    <<"/zone/policies">>, member},
    {'PATCH',  <<"/zone/policies">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/users">>, member},
    {'POST',   <<"/zone/users">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/users/:id">>, member},
    {'PATCH',  <<"/zone/users/:id">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/workers">>, member},
    {'POST',   <<"/zone/workers">>, {member_with, ?CLUSTER_UPDATE}},
    {'PATCH',  <<"/zone/workers">>, {member_with, ?CLUSTER_UPDATE}},
    {'GET',    <<"/zone/workers/:host">>, member},
    {'PATCH',  <<"/zone/workers/:host">>, {member_with, ?CLUSTER_UPDATE}}
]).

-define(CLIENTS, [
    {guest, ?GUEST_CLIENT},
    {peer, ?PEER_CLIENT},
    {member, ?MEMBER_CLIENT([])},
    {{member_with, ?CLUSTER_VIEW}, ?MEMBER_CLIENT([?CLUSTER_VIEW])},
    {{member_with, ?CLUSTER_UPDATE}, ?MEMBER_CLIENT([?CLUSTER_UPDATE])},
    {{member_with, ?CLUSTER_DELETE}, ?MEMBER_CLIENT([?CLUSTER_DELETE])},
    {{member_with, ?CLUSTER_ADD_USER}, ?MEMBER_CLIENT([?CLUSTER_ADD_USER])},
    {root, ?ROOT_CLIENT}
]).

%% What stands for a path binding in a request.
-define(BOUND_VALUE, <<"someId">>).


%%%===================================================================
%%% Tests
%%%===================================================================


every_route_has_a_row_test() ->
    ?assertEqual([], routed_endpoints() -- endpoints_in_table()).


every_row_has_a_route_test() ->
    ?assertEqual([], endpoints_in_table() -- routed_endpoints()).


who_may_call_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, [
        {title(Method, Path), fun() -> assert_callable_by(Who, Method, Path) end}
        || {Method, Path, Who} <- ?WHO_MAY_CALL, Who /= by_state
    ]}.


%% @private
assert_callable_by(Who, Method, Path) ->
    Clients = ?CLIENTS ++ [member_with_every_other_privilege(Who)],
    lists:foreach(fun({ClusterType, BodySpec}) ->
        onepanel_env:set(cluster_type, ClusterType),
        Body = middleware_test_bodies:valid(BodySpec),
        ExpAnswers = [{Name, expected_answer(Who, Name)} || {Name, _Client} <- Clients],
        Answers = [{Name, answer(Method, Path, Client, Body)} || {Name, Client} <- Clients],
        ?assertEqual({ClusterType, ExpAnswers}, {ClusterType, Answers})
    end, cluster_types_and_body_specs(Method, Path)).


%% @private
%% A member with every privilege of the cluster but the one that the endpoint
%% requires (with every one, where it requires none), so that a handler that
%% takes another privilege for its own shows. Named as a member with
%% privileges, it may call what a member may.
member_with_every_other_privilege({member_with, Privilege}) ->
    {
        {member_with_all_but, Privilege},
        ?MEMBER_CLIENT(privileges:cluster_privileges() -- [Privilege])
    };
member_with_every_other_privilege(_Who) ->
    {{member_with_all_but, none}, ?MEMBER_CLIENT(privileges:cluster_privileges())}.


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
%% Everything but the authorization is made to pass: the services are healthy,
%% the bodies valid, and validate/1 and process/1 of every handler accept.
setup() ->
    Handlers = middleware_test_utils:routed_handlers(),
    middleware_test_utils:setup(Handlers),
    middleware_test_utils:reset(Handlers),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, validate, fun(_State) -> ok end),
        meck:expect(Handler, process, fun(_State) -> ok end)
    end, Handlers),
    % the one handler with init_state/2 reads its storage before the client is authorized
    meck:new([op_worker_storage, storage_middleware_handler_utils], [passthrough, no_link]),
    meck:expect(op_worker_storage, exists, fun(_StorageId) -> true end),
    meck:expect(storage_middleware_handler_utils, get_storage, fun(_StorageId) -> {ok, #{}} end).


%% @private
expected_answer(Who, Client) ->
    case {may_call(Who, Client), Client} of
        {true, _} -> processed;
        {false, guest} -> ?ERR_UNAUTHORIZED(undefined);
        {false, _} -> ?ERR_FORBIDDEN
    end.


%% @private
may_call(_Who, root) -> true;
may_call(anyone, _Client) -> true;
may_call(peer_or_member, Client) -> Client /= guest;
may_call(member, Client) -> Client == member orelse is_tuple(Client);
may_call({member_with, Privilege}, Client) -> Client == {member_with, Privilege};
may_call(root_only, _Client) -> false.


%% @private
answer(Method, Path, Client, Body) ->
    case middleware_test_utils:request(Method, with_bound_values(Path), Client, Body) of
        ok -> processed;
        {error, _} = Error -> eunit_utils:erase_ctx_if_error(Error)
    end.


%% @private
%% "/provider/spaces/:id" -> "/provider/spaces/someId"
with_bound_values(Path) ->
    Segments = [case Segment of
        <<":", _/binary>> -> ?BOUND_VALUE;
        _ -> Segment
    end || Segment <- binary:split(Path, <<"/">>, [global])],
    str_utils:join_binary(Segments, <<"/">>).


%% @private
cluster_types_and_body_specs(Method, Path) ->
    [{ClusterType, BodySpec}
        || {{ClusterType, M, P}, #rest_req{data_spec = BodySpec}} <- middleware_test_utils:routes(),
           M == Method, P == Path].


%% @private
routed_endpoints() ->
    lists:usort([{Method, Path}
        || {{_ClusterType, Method, Path}, _RestReq} <- middleware_test_utils:routes()]).


%% @private
endpoints_in_table() ->
    [{Method, Path} || {Method, Path, _Who} <- ?WHO_MAY_CALL].


%% @private
title(Method, Path) ->
    lists:flatten(io_lib:format("~ts ~ts", [Method, Path])).
