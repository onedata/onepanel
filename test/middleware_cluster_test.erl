%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a cluster (the details of the
%%% panel's own cluster and of another one, the summary of its members and
%%% the invite token for a user), down to the mocked calls of Onezone: its
%%% REST API in a Oneprovider, its worker in a Onezone. The handlers'
%%% process/1 and the panel's code under it run.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_cluster_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include("deployment_progress.hrl").
-include("names.hrl").
-include_lib("ctool/include/onedata.hrl").

-define(CLUSTER_TYPES, [oneprovider, onezone]).

%% A test that in_each_cluster/1 runs, with its name for the title.
-define(TEST(Name), {??Name, fun Name/0}).

-define(REST_AUTH, {token, <<"access token of the member">>}).
-define(RPC_AUTH, {user, <<"member1">>}).

-define(MOCKED_WITH_PASSTHROUGH, [onepanel_deployment, service_oneprovider]).
-define(MOCKED_WHOLE, [oz_endpoint, oz_worker_rpc]).

-define(ZONE_DOMAIN, "zone.example.com").
-define(PROVIDER_ID, <<"provider1">>).
-define(ANOTHER_CLUSTER, <<"cluster2">>).

-define(CLUSTER_PATH, <<"/cluster">>).
-define(SUMMARY_PATH, <<"/cluster/members_summary">>).
-define(TOKEN_PATH, <<"/cluster/invite_user_token">>).
-define(ANOTHER_CLUSTER_PATH, <<"/user/clusters/cluster2">>).

%% The endpoints about the cluster of the panel itself.
-define(OF_THIS_CLUSTER, [{'GET', ?CLUSTER_PATH}, {'GET', ?SUMMARY_PATH}, {'POST', ?TOKEN_PATH}]).
%% The endpoints that ask Onezone each time; the details of the panel's own
%% cluster are remembered.
-define(ASKING_ONEZONE, [
    {'GET', ?SUMMARY_PATH}, {'POST', ?TOKEN_PATH}, {'GET', ?ANOTHER_CLUSTER_PATH}
]).
-define(REFUSED_AS_ONEZONE_REFUSES, [{'GET', ?SUMMARY_PATH}, {'POST', ?TOKEN_PATH}]).

%% The versions differ in each field, so that one taken for the other shows.
-define(WORKER_VERSION, #{
    <<"release">> => <<"25.2">>, <<"build">> => <<"12-gabcdef0">>, <<"gui">> => <<"worker sha">>
}).
-define(PANEL_VERSION, #{
    <<"release">> => <<"25.3">>, <<"build">> => <<"7-g1234567">>, <<"gui">> => <<"panel sha">>
}).
%% The keys of a cluster's details in the API's model.
-define(MODEL_KEYS, [
    <<"id">>, <<"type">>, <<"serviceId">>, <<"workerVersion">>, <<"onepanelVersion">>,
    <<"onepanelProxy">>
]).
-define(CREATION_TIME, 1700000000).

%% The members of a cluster as Onezone lists them: each list has another
%% length, so that a count taken from a wrong list shows.
-define(USERS, [<<"user1">>]).
-define(EFFECTIVE_USERS, [<<"user1">>, <<"user2">>]).
-define(GROUPS, [<<"group1">>, <<"group2">>, <<"group3">>]).
-define(EFFECTIVE_GROUPS, [<<"group1">>, <<"group2">>, <<"group3">>, <<"group4">>]).
-define(SUMMARY, #{
    <<"usersCount">> => 1, <<"effectiveUsersCount">> => 2,
    <<"groupsCount">> => 3, <<"effectiveGroupsCount">> => 4
}).

-define(SERIALIZED_TOKEN, <<"serialized token of Onezone">>).

%% What Onezone's REST API answers a Oneprovider's panel.
-define(ANSWERS_OF_ONEZONE, #{
    {get, "/clusters/provider1"} =>
        {?HTTP_200_OK, cluster_of_onezone(?PROVIDER_ID)},
    {get, "/clusters/cluster2"} =>
        {?HTTP_200_OK, cluster_of_onezone(?ANOTHER_CLUSTER)},
    {get, "/clusters/provider1/users"} =>
        {?HTTP_200_OK, #{<<"users">> => ?USERS}},
    {get, "/clusters/provider1/effective_users"} =>
        {?HTTP_200_OK, #{<<"users">> => ?EFFECTIVE_USERS}},
    {get, "/clusters/provider1/groups"} =>
        {?HTTP_200_OK, #{<<"groups">> => ?GROUPS}},
    {get, "/clusters/provider1/effective_groups"} =>
        {?HTTP_200_OK, #{<<"groups">> => ?EFFECTIVE_GROUPS}},
    {post, "/provider/tokens/named"} =>
        {?HTTP_201_CREATED, #{<<"tokenId">> => <<"token1">>, <<"token">> => ?SERIALIZED_TOKEN}}
}).

%% Details of the cluster that the panel remembered at some earlier read.
-define(REMEMBERED, #{
    id => <<"remembered">>, serviceId => <<"remembered">>, type => <<"oneprovider">>,
    onepanelProxy => false
}).


%%%===================================================================
%%% Tests
%%%===================================================================


cluster_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0,
        [
            fun cluster_of_a_oneprovider_is_described_by_onezone/0,
            fun cluster_of_a_onezone_is_described_by_its_worker/0,
            fun cluster_is_described_under_the_id_of_the_panel_alone/0,

            fun members_are_counted_by_onezone/0,
            fun members_are_counted_by_the_worker_of_a_onezone/0,

            fun another_cluster_is_described_by_onezone/0,
            fun another_cluster_is_described_by_the_worker_of_a_onezone/0,

            fun invite_token_is_created_by_onezone_for_the_provider/0,
            fun invite_token_is_created_by_the_worker_of_a_onezone/0
        ]
        ++ in_each_cluster([
            ?TEST(details_read_of_the_cluster_are_remembered),
            ?TEST(remembered_details_are_returned_when_onezone_refuses),
            ?TEST(remembered_details_are_returned_when_onezone_cannot_be_asked),
            ?TEST(details_neither_read_nor_remembered_fail),

            ?TEST(members_are_counted_for_root_as_the_panel_itself),

            ?TEST(another_cluster_is_not_described_to_root),
            ?TEST(unknown_cluster_is_not_found)
        ])
        ++ refusal_of_onezone_is_passed_on()
        ++ asking_onezone_needs_a_connection_to_it()
        ++ cluster_of_an_unregistered_provider_is_not_found()
        ++ cluster_of_an_undeployed_onezone_is_not_found()
        ++ asking_onezone_needs_its_worker_healthy()
        ++ asking_onezone_needs_its_other_services_healthy()
        ++ every_endpoint_of_a_oneprovider_is_served_while_the_services_are_down()
        ++ [fun cluster_of_a_onezone_is_described_while_its_services_are_down/0]
    }}.


%% The panel asks as the provider itself, whoever its client is. Onezone's
%% answer has keys that the API's model lacks; whether they are passed on
%% isn't checked here.
cluster_of_a_oneprovider_is_described_by_onezone() ->
    ?assertEqual(cluster(?PROVIDER_ID), model_keys(current_cluster())),
    ?assertEqual([[provider, "/clusters/provider1", get, <<>>]], requests_to_onezone()).


cluster_of_a_onezone_is_described_by_its_worker() ->
    in_cluster(onezone),
    ?assertEqual(cluster(?ONEZONE_CLUSTER_ID), current_cluster()),
    ?assertEqual(
        [{get_protected_cluster_data, [?ROOT, ?ONEZONE_CLUSTER_ID]}], calls(oz_worker_rpc)
    ).


cluster_is_described_under_the_id_of_the_panel_alone() ->
    ?assertNot(maps:is_key(<<"clusterId">>, current_cluster())).


details_read_of_the_cluster_are_remembered() ->
    Details = current_cluster(),
    ?assertEqual({onepanel_env:get_cluster_type(), Details}, remembered_details()).


remembered_details_are_returned_when_onezone_refuses() ->
    details_are_remembered(),
    onezone_refuses(?ERR_FORBIDDEN),
    ?assertEqual(json(?REMEMBERED), current_cluster()).


remembered_details_are_returned_when_onezone_cannot_be_asked() ->
    details_are_remembered(),
    asking_onezone_crashes(),
    ?assertEqual(json(?REMEMBERED), current_cluster()).


%% Which error the client gets isn't checked: the panel answers with a
%% failure of its own, whatever Onezone said, and logs it.
details_neither_read_nor_remembered_fail() ->
    onezone_refuses(?ERR_FORBIDDEN),
    ?assertMatch(
        {error, _},
        without_logging(fun() -> middleware_test_utils:get(?CLUSTER_PATH, member([])) end)
    ).


members_are_counted_by_onezone() ->
    ?assertEqual(?SUMMARY, members_summary(member([?CLUSTER_VIEW]))),
    ?assertEqual(
        lists:sort([[?REST_AUTH, "/clusters/provider1/" ++ Members, get, <<>>]
            || Members <- ["users", "effective_users", "groups", "effective_groups"]]),
        lists:sort(requests_to_onezone())
    ).


members_are_counted_by_the_worker_of_a_onezone() ->
    in_cluster(onezone),
    ?assertEqual(?SUMMARY, members_summary(member([?CLUSTER_VIEW]))),
    ?assertEqual(
        lists:sort([{Asked, [?RPC_AUTH, ?ONEZONE_CLUSTER_ID]} || Asked <- [
            cluster_logic_get_users, cluster_logic_get_eff_users,
            cluster_logic_get_groups, cluster_logic_get_eff_groups
        ]]),
        lists:sort(calls(oz_worker_rpc))
    ).


members_are_counted_for_root_as_the_panel_itself() ->
    ?assertEqual(?SUMMARY, members_summary(rest_auth:root_client())),
    ?assertEqual([credentials_of_the_panel()], credentials_shown_to_onezone()).


%% A cluster that the client isn't a member of isn't tested: the panel
%% passes Onezone's refusal on as 403, and the API's description names 404.
another_cluster_is_described_by_onezone() ->
    ?assertEqual(cluster(?ANOTHER_CLUSTER), model_keys(another_cluster())),
    ?assertEqual([[?REST_AUTH, "/clusters/cluster2", get, <<>>]], requests_to_onezone()).


another_cluster_is_described_by_the_worker_of_a_onezone() ->
    in_cluster(onezone),
    ?assertEqual(cluster(?ANOTHER_CLUSTER), another_cluster()),
    ?assertEqual(
        [{get_protected_cluster_data, [?RPC_AUTH, ?ANOTHER_CLUSTER]}], calls(oz_worker_rpc)
    ).


another_cluster_is_not_described_to_root() ->
    ?assertEqual(
        ?ERROR_NOT_FOUND,
        middleware_test_utils:get(?ANOTHER_CLUSTER_PATH, rest_auth:root_client())
    ),
    ?assertEqual({[], []}, {requests_to_onezone(), calls(oz_worker_rpc)}).


unknown_cluster_is_not_found() ->
    onezone_refuses(?ERROR_NOT_FOUND),
    ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:get(?ANOTHER_CLUSTER_PATH, member([]))).


%% The privileges that the token gives aren't checked.
invite_token_is_created_by_onezone_for_the_provider() ->
    ?assertEqual(#{<<"token">> => ?SERIALIZED_TOKEN}, invite_token(member())),
    [[Auth, Urn, Method, Body]] = requests_to_onezone(),
    ?assertEqual({provider, "/provider/tokens/named", post}, {Auth, Urn, Method}),
    #{<<"name">> := Name, <<"type">> := Type, <<"usageLimit">> := UsageLimit} =
        json_utils:decode(Body),
    ?assertEqual(
        #{<<"inviteType">> => <<"userJoinCluster">>, <<"clusterId">> => ?PROVIDER_ID},
        maps:with([<<"inviteType">>, <<"clusterId">>], maps:get(<<"inviteToken">>, Type))
    ),
    ?assertEqual(1, UsageLimit),
    ?assertMatch(
        {match, _},
        re:run(Name, <<"^admin invite to cluster \\d{4}-\\d{2}-\\d{2} [0-9a-f]{6}$">>)
    ).


invite_token_is_created_by_the_worker_of_a_onezone() ->
    in_cluster(onezone),
    {ok, Serialized} = tokens:serialize(token_of_the_worker()),
    ?assertEqual(#{<<"token">> => Serialized}, invite_token(member())),
    ?assertEqual(
        [{cluster_logic_create_invite_token_to_onezone_for_admin, []}], calls(oz_worker_rpc)
    ).


%% @private
refusal_of_onezone_is_passed_on() ->
    [{title(title("refused by Onezone", Endpoint), ClusterType), fun() ->
        in_cluster(ClusterType),
        onezone_refuses(?ERR_FORBIDDEN),
        ?assertEqual(?ERR_FORBIDDEN, middleware_test_utils:request(Method, Path, member()))
    end} || Endpoint = {Method, Path} <- ?REFUSED_AS_ONEZONE_REFUSES,
        ClusterType <- ?CLUSTER_TYPES].


%% @private
asking_onezone_needs_a_connection_to_it() ->
    [{title("no connection to Onezone", Endpoint), fun() ->
        meck:expect(oz_endpoint, request, fun(_Auth, _Urn, _Method, _Body) ->
            {error, econnrefused}
        end),
        ?assertEqual(
            ?ERR_NO_CONNECTION_TO_ONEZONE(?ZONE_DOMAIN),
            middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- ?ASKING_ONEZONE].


%% @private
cluster_of_an_unregistered_provider_is_not_found() ->
    [{title("unregistered", Endpoint), fun() ->
        meck:expect(service_oneprovider, is_registered, fun() -> false end),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:request(Method, Path, member())),
        ?assertEqual([], requests_to_onezone())
    end} || Endpoint = {Method, Path} <- ?OF_THIS_CLUSTER].


%% @private
%% Every marker of the deployment's progress is set but the cluster's.
cluster_of_an_undeployed_onezone_is_not_found() ->
    [{title("not deployed", Endpoint), fun() ->
        in_cluster(onezone),
        meck:expect(onepanel_deployment, is_set, fun(Marker) -> Marker /= ?PROGRESS_CLUSTER end),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:request(Method, Path, member())),
        ?assertEqual([], calls(oz_worker_rpc))
    end} || Endpoint = {Method, Path} <- ?OF_THIS_CLUSTER].


%% @private
asking_onezone_needs_its_worker_healthy() ->
    [{title("oz-worker down", Endpoint), fun() ->
        in_cluster(onezone),
        meck:expect(service, is_healthy, fun(?SERVICE_OZW) -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- ?ASKING_ONEZONE].


%% @private
asking_onezone_needs_its_other_services_healthy() ->
    [{title("another service down", Endpoint), fun() ->
        in_cluster(onezone),
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- ?ASKING_ONEZONE].


%% @private
every_endpoint_of_a_oneprovider_is_served_while_the_services_are_down() ->
    [{title("services down", Endpoint), fun() ->
        services_are_down(),
        ?assertMatch(
            {ok, #rest_resp{code = ?HTTP_200_OK}},
            middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- [{'GET', ?CLUSTER_PATH} | ?ASKING_ONEZONE]].


cluster_of_a_onezone_is_described_while_its_services_are_down() ->
    in_cluster(onezone),
    services_are_down(),
    ?assertEqual(cluster(?ONEZONE_CLUSTER_ID), current_cluster()).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(?MOCKED_WITH_PASSTHROUGH, [passthrough, no_link]),
    meck:new(?MOCKED_WHOLE, [no_link]).


%% @private
%% Before each test the panel is one of a registered Oneprovider (of a
%% deployed Onezone, once a test changes the cluster type), Onezone answers
%% every request of the area, and the panel remembers no details of its
%% cluster.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset(?MOCKED_WITH_PASSTHROUGH ++ ?MOCKED_WHOLE),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end)
    end, Handlers),

    meck:expect(service_oneprovider, is_registered, fun() -> true end),
    meck:expect(service_oneprovider, get_id, fun() -> ?PROVIDER_ID end),
    meck:expect(service_oneprovider, get_oz_domain, fun() -> ?ZONE_DOMAIN end),
    meck:expect(onepanel_deployment, is_set, fun(_Marker) -> true end),
    meck:expect(service, get_ctx, fun(_Service) -> #{} end),
    meck:expect(service, update_ctx, fun(_Service, Diff) -> {ok, Diff} end),
    onezone_answers_every_request().


%% @private
onezone_answers_every_request() ->
    meck:expect(oz_endpoint, request, fun(_Auth, Urn, Method, _Body) ->
        {Code, Answer} = maps:get({Method, Urn}, ?ANSWERS_OF_ONEZONE),
        {ok, Code, #{}, json_utils:encode(Answer)}
    end),
    meck:expect(oz_worker_rpc, get_protected_cluster_data, fun(_Auth, ClusterId) ->
        {ok, cluster_of_the_worker(ClusterId)}
    end),
    lists:foreach(fun({Function, Members}) ->
        meck:expect(oz_worker_rpc, Function, fun(_Auth, _ClusterId) -> {ok, Members} end)
    end, [
        {cluster_logic_get_users, ?USERS},
        {cluster_logic_get_eff_users, ?EFFECTIVE_USERS},
        {cluster_logic_get_groups, ?GROUPS},
        {cluster_logic_get_eff_groups, ?EFFECTIVE_GROUPS}
    ]),
    meck:expect(oz_worker_rpc, cluster_logic_create_invite_token_to_onezone_for_admin, fun() ->
        {ok, token_of_the_worker()}
    end).


%% @private
%% Makes Onezone answer every request with the error: its REST API with the
%% error's code and JSON, its worker with the error itself.
onezone_refuses(Error) ->
    meck:expect(oz_endpoint, request, fun(_Auth, _Urn, _Method, _Body) ->
        Answer = json_utils:encode(#{<<"error">> => errors:to_json(Error)}),
        {ok, errors:to_http_code(Error), #{}, Answer}
    end),
    meck:expect(oz_worker_rpc, get_protected_cluster_data, fun(_Auth, _ClusterId) -> Error end),
    lists:foreach(fun(Function) ->
        meck:expect(oz_worker_rpc, Function, fun(_Auth, _ClusterId) -> Error end)
    end, [
        cluster_logic_get_users, cluster_logic_get_eff_users,
        cluster_logic_get_groups, cluster_logic_get_eff_groups
    ]),
    meck:expect(oz_worker_rpc, cluster_logic_create_invite_token_to_onezone_for_admin, fun() ->
        Error
    end).


%% @private
asking_onezone_crashes() ->
    meck:expect(oz_endpoint, request, fun(_Auth, _Urn, _Method, _Body) -> error(crashed) end),
    meck:expect(oz_worker_rpc, get_protected_cluster_data, fun(_Auth, _ClusterId) ->
        error(crashed)
    end).


%% @private
%% Makes the store of services hold remembered details of the cluster, in
%% the context of the service that stands for the panel's cluster type.
details_are_remembered() ->
    meck:expect(service, get_ctx, fun(Service) ->
        case onepanel_env:get_cluster_type() of
            Service -> #{cluster => ?REMEMBERED};
            _ -> #{}
        end
    end).


%% @private
%% The service whose context got details of the cluster, and the details.
remembered_details() ->
    [[Service, #{cluster := Details}]] = calls_of(service, update_ctx),
    {Service, json(Details)}.


%% @private
%% Makes a request whose failure the panel logs, without the log's entry
%% among the results of the tests.
without_logging(Request) ->
    #{level := Level} = logger:get_primary_config(),
    logger:set_primary_config(level, none),
    try
        Request()
    after
        logger:set_primary_config(level, Level)
    end.


%% @private
services_are_down() ->
    meck:expect(service, is_healthy, fun(_Service) -> false end),
    meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end).


%% @private
in_each_cluster(Tests) ->
    [{title(Name, ClusterType), fun() ->
        in_cluster(ClusterType),
        Test()
    end} || {Name, Test} <- Tests, ClusterType <- ?CLUSTER_TYPES].


%% @private
in_cluster(ClusterType) ->
    onepanel_env:set(cluster_type, ClusterType).


%% @private
%% A cluster as the API's model describes it: a Onezone's has the id that
%% every Onezone's cluster has.
cluster(ClusterId) ->
    #{
        <<"id">> => ClusterId,
        <<"serviceId">> => ClusterId,
        <<"type">> => type_of(ClusterId),
        <<"workerVersion">> => ?WORKER_VERSION,
        <<"onepanelVersion">> => ?PANEL_VERSION,
        <<"onepanelProxy">> => true
    }.


%% @private
type_of(?ONEZONE_CLUSTER_ID) -> <<"onezone">>;
type_of(_ClusterId) -> <<"oneprovider">>.


%% @private
%% A cluster as Onezone's REST API describes it: under another name of its
%% id, and without the id of its service.
cluster_of_onezone(ClusterId) ->
    (maps:without([<<"id">>, <<"serviceId">>], cluster(ClusterId)))#{
        <<"clusterId">> => ClusterId,
        <<"creationTime">> => ?CREATION_TIME,
        <<"creator">> => #{<<"type">> => <<"nobody">>, <<"id">> => null}
    }.


%% @private
%% A cluster as the worker of a Onezone describes it: without its id.
cluster_of_the_worker(ClusterId) ->
    (maps:without([<<"id">>, <<"serviceId">>], cluster(ClusterId)))#{
        <<"type">> => binary_to_atom(type_of(ClusterId)),
        <<"areEffPrivilegesRecalculated">> => true,
        <<"creationTime">> => ?CREATION_TIME,
        <<"creator">> => ?SUB(nobody)
    }.


%% @private
token_of_the_worker() ->
    tokens:construct(#token{
        onezone_domain = <<?ZONE_DOMAIN>>,
        id = <<"token1">>,
        subject = ?SUB(user, <<"user1">>),
        type = ?INVITE_TOKEN(?USER_JOIN_CLUSTER, ?ONEZONE_CLUSTER_ID),
        persistence = named
    }, <<"secret">>, []).


%% @private
%% A member of the cluster with every privilege of a cluster: which of them
%% an endpoint asks for is the matter of the table of who may call it.
member() ->
    member(privileges:cluster_admin()).


%% @private
%% A member of the cluster with the credentials that the panel of the test's
%% cluster type takes to Onezone.
member(Privileges) ->
    (?MEMBER_CLIENT(Privileges))#client{zone_credentials = credentials_of_a_member()}.


%% @private
credentials_of_a_member() ->
    case onepanel_env:get_cluster_type() of
        oneprovider -> {rest, ?REST_AUTH};
        onezone -> {rpc, ?RPC_AUTH}
    end.


%% @private
%% What the panel of the test's cluster type shows Onezone as itself.
credentials_of_the_panel() ->
    case onepanel_env:get_cluster_type() of
        oneprovider -> provider;
        onezone -> ?ROOT
    end.


%% @private
%% Whom the requests of the test were made as, to Onezone's REST API and to
%% its worker.
credentials_shown_to_onezone() ->
    lists:usort(
        [Auth || [Auth | _] <- requests_to_onezone()]
        ++ [Auth || {_Asked, [Auth | _]} <- calls(oz_worker_rpc)]
    ).


%% @private
current_cluster() ->
    json_body(middleware_test_utils:get(?CLUSTER_PATH, member([]))).


%% @private
members_summary(Client) ->
    json_body(middleware_test_utils:get(?SUMMARY_PATH, Client)).


%% @private
another_cluster() ->
    json_body(middleware_test_utils:get(?ANOTHER_CLUSTER_PATH, member([]))).


%% @private
invite_token(Client) ->
    json_body(middleware_test_utils:post(?TOKEN_PATH, Client, #{})).


%% @private
model_keys(Details) ->
    maps:with(?MODEL_KEYS, Details).


%% @private
requests_to_onezone() ->
    calls_of(oz_endpoint, request).


%% @private
%% The arguments of the calls of a mocked function, in order.
calls_of(Module, Function) ->
    [Args || {Called, Args} <- calls(Module), Called == Function].


%% @private
%% The calls of a mocked module, in order, those that failed too.
calls(Module) ->
    lists:map(fun
        ({_Pid, {_Module, Function, Args}, _Result}) -> {Function, Args};
        ({_Pid, {_Module, Function, Args}, _Class, _Reason, _Stacktrace}) -> {Function, Args}
    end, meck:history(Module)).


%% @private
%% The body of a successful answer as its client reads it.
json_body({ok, #rest_resp{code = ?HTTP_200_OK, body = Body}}) ->
    json(Body).


%% @private
json(Term) ->
    json_utils:decode(json_utils:encode(Term)).


%% @private
handlers() ->
    lists:usort([middleware_test_utils:handler_of(RestReq)
        || {_Route, RestReq = #rest_req{b_gri = #b_gri{type = onp_cluster}}}
            <- middleware_test_utils:routes()]).


%% @private
title(What, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [What, Method, Path]));
title(What, Detail) ->
    lists:flatten(io_lib:format("~ts: ~ts", [What, Detail])).
