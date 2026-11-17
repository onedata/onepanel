%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of users (the client itself and its
%%% clusters; in a Onezone, its users: their list, a new one, one's details,
%%% one's password), down to the mocked calls of Onezone: its worker in a
%%% Onezone, its REST API in a Oneprovider. The handlers' process/1 and the
%%% panel's code under it run; an action of the Onezone's users runs its
%%% step in place of the executor.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_user_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include("names.hrl").
-include_lib("ctool/include/http/headers.hrl").

-define(CLUSTER_TYPES, [oneprovider, onezone]).

%% A test that in_each_cluster/1 runs, with its name for the title.
-define(TEST(Name), {??Name, fun Name/0}).

-define(REST_AUTH, {token, <<"access token of the member">>}).
-define(RPC_AUTH, {user, <<"member1">>}).

-define(MOCKED_WITH_PASSTHROUGH, [middleware_handler_utils, nodes, service_oneprovider]).
-define(MOCKED_WHOLE, [oz_endpoint, oz_worker_rpc]).

-define(ZONE_DOMAIN, "zone.example.com").
-define(WORKER_NODE, 'oz_worker@host1').

%% The client of the requests as Onezone knows it: its full name differs from
%% its username, so that one taken for the other shows.
-define(MEMBER_ID, <<"member1">>).
-define(MEMBER_FULL_NAME, <<"Mary Member">>).
-define(MEMBER_USERNAME, <<"mmember">>).

-define(CLUSTERS, [<<"onezone">>, <<"provider1">>, <<"provider2">>]).

%% The users of Onezone, in an order that isn't sorted either way.
-define(USER_IDS, [<<"user2">>, <<"user1">>, <<"user3">>]).
-define(USER_ID, <<"user1">>).
-define(USERNAME, <<"jdoe">>).
-define(FULL_NAME, <<"Jane Doe">>).
-define(PASSWORD, <<"password of Jane">>).
-define(NEW_PASSWORD, <<"another password">>).
-define(GROUPS, [<<"group2">>, <<"group1">>]).

-define(CURRENT_USER_PATH, <<"/user">>).
-define(CLUSTERS_PATH, <<"/user/clusters">>).
-define(USERS_PATH, <<"/zone/users">>).
-define(USER_PATH, <<"/zone/users/user1">>).

%% The endpoints of the client itself, routed in both cluster types.
-define(OF_THE_CLIENT, [{'GET', ?CURRENT_USER_PATH}, {'GET', ?CLUSTERS_PATH}]).
%% The endpoints of Onezone's users, routed in a Onezone alone.
-define(OF_ONEZONE_USERS, [
    {'GET', ?USERS_PATH}, {'POST', ?USERS_PATH}, {'GET', ?USER_PATH}, {'PATCH', ?USER_PATH}
]).


%%%===================================================================
%%% Tests
%%%===================================================================


user_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0,
        [
            fun clusters_of_the_client_are_listed_by_onezone/0,
            fun clusters_of_the_client_are_listed_by_the_worker_of_a_onezone/0,
            fun listing_the_clusters_needs_a_connection_to_onezone/0,

            fun users_of_onezone_are_listed_as_its_root/0,

            fun user_is_created_in_onezone_as_its_root/0,
            fun user_is_created_with_the_required_fields_alone/0,
            fun user_that_the_worker_refuses_is_not_created/0,
            fun user_of_an_unknown_group_is_refused/0,

            fun user_is_described_from_the_details_that_the_worker_gives/0,
            fun unknown_user_is_not_described/0,

            fun password_of_a_user_is_set_in_onezone_as_its_root/0,
            fun password_that_the_worker_refuses_fails_the_request/0
        ]
        ++ in_each_cluster([
            ?TEST(client_is_described_from_what_it_authenticated_with),
            ?TEST(client_is_not_described_to_root),
            ?TEST(clusters_are_not_listed_to_root),
            ?TEST(refusal_of_onezone_to_list_the_clusters_is_passed_on)
        ])
        ++ every_endpoint_of_a_onezone_needs_its_worker_healthy()
        ++ every_endpoint_of_a_onezone_needs_its_other_services_healthy()
        ++ client_is_served_by_a_oneprovider_while_the_services_are_down()
    }}.


%% The answer is put together from the client's record alone; the key
%% "username" carries the user's full name.
client_is_described_from_what_it_authenticated_with() ->
    ?assertEqual(
        #{
            <<"userId">> => ?MEMBER_ID,
            <<"username">> => ?MEMBER_FULL_NAME,
            <<"clusterPrivileges">> => [<<"cluster_view">>, <<"cluster_update">>]
        },
        json_body(middleware_test_utils:get(
            ?CURRENT_USER_PATH, member([?CLUSTER_VIEW, ?CLUSTER_UPDATE])
        ))
    ),
    ?assertEqual({[], []}, {requests_to_onezone(), calls(oz_worker_rpc)}).


client_is_not_described_to_root() ->
    ?assertEqual(
        ?ERROR_NOT_FOUND, middleware_test_utils:get(?CURRENT_USER_PATH, rest_auth:root_client())
    ).


clusters_of_the_client_are_listed_by_onezone() ->
    ?assertEqual(#{<<"ids">> => ?CLUSTERS}, clusters_of_the_client()),
    ?assertEqual([[?REST_AUTH, "/user/effective_clusters/", get, <<>>]], requests_to_onezone()).


clusters_of_the_client_are_listed_by_the_worker_of_a_onezone() ->
    in_cluster(onezone),
    ?assertEqual(#{<<"ids">> => ?CLUSTERS}, clusters_of_the_client()),
    ?assertEqual([{get_eff_clusters_by_user_auth, [?RPC_AUTH]}], calls(oz_worker_rpc)).


clusters_are_not_listed_to_root() ->
    ?assertEqual(
        ?ERROR_NOT_FOUND, middleware_test_utils:get(?CLUSTERS_PATH, rest_auth:root_client())
    ).


refusal_of_onezone_to_list_the_clusters_is_passed_on() ->
    onezone_refuses(?ERR_FORBIDDEN),
    ?assertEqual(?ERR_FORBIDDEN, middleware_test_utils:get(?CLUSTERS_PATH, member())).


listing_the_clusters_needs_a_connection_to_onezone() ->
    meck:expect(oz_endpoint, request, fun(_Auth, _Urn, _Method, _Body) ->
        {error, econnrefused}
    end),
    ?assertEqual(
        ?ERR_NO_CONNECTION_TO_ONEZONE(?ZONE_DOMAIN),
        middleware_test_utils:get(?CLUSTERS_PATH, member())
    ).


%% The panel asks the worker as the root of Onezone, whoever its client is.
users_of_onezone_are_listed_as_its_root() ->
    in_cluster(onezone),
    ?assertEqual(
        #{<<"ids">> => ?USER_IDS}, json_body(middleware_test_utils:get(?USERS_PATH, member()))
    ),
    ?assertEqual([{list_users, [?WORKER_NODE, ?ROOT]}], calls(oz_worker_rpc)).


user_is_created_in_onezone_as_its_root() ->
    in_cluster(onezone),
    ?assertEqual(
        {ok, #rest_resp{
            code = ?HTTP_201_CREATED,
            headers = #{?HDR_LOCATION => <<?REST_API_PREFIX, "/zone/users/user1">>},
            body = #{<<"id">> => ?USER_ID}
        }},
        middleware_test_utils:post(?USERS_PATH, member(), #{
            <<"username">> => ?USERNAME,
            <<"password">> => ?PASSWORD,
            <<"fullName">> => ?FULL_NAME,
            <<"groups">> => ?GROUPS
        })
    ),
    [Created | Added] = calls(oz_worker_rpc),
    ?assertEqual(
        {create_user, [?WORKER_NODE, ?ROOT, #{
            <<"username">> => ?USERNAME,
            <<"password">> => ?PASSWORD,
            <<"fullName">> => ?FULL_NAME
        }]},
        Created
    ),
    ?assertEqual(
        lists:sort([
            {add_user_to_group, [?WORKER_NODE, ?ROOT, Group, ?USER_ID]} || Group <- ?GROUPS
        ]),
        lists:sort(Added)
    ).


%% A request without a full name asks the worker for a user without one, and
%% a request without groups adds the user to none.
user_is_created_with_the_required_fields_alone() ->
    in_cluster(onezone),
    ?assertMatch(
        {ok, #rest_resp{code = ?HTTP_201_CREATED}},
        middleware_test_utils:post(?USERS_PATH, member(), #{
            <<"username">> => ?USERNAME, <<"password">> => ?PASSWORD
        })
    ),
    ?assertEqual(
        [{create_user, [?WORKER_NODE, ?ROOT, #{
            <<"username">> => ?USERNAME, <<"password">> => ?PASSWORD
        }]}],
        calls(oz_worker_rpc)
    ).


user_that_the_worker_refuses_is_not_created() ->
    in_cluster(onezone),
    meck:expect(oz_worker_rpc, create_user, fun(_Node, _Auth, _Data) ->
        ?ERR_BAD_VALUE_PASSWORD
    end),
    ?assertMatch({error, _}, create_user_of_groups()),
    ?assertEqual([], calls_of(oz_worker_rpc, add_user_to_group)).


%% What the refusal leaves in Onezone isn't checked: the user is created
%% before it is added to its groups.
user_of_an_unknown_group_is_refused() ->
    in_cluster(onezone),
    meck:expect(oz_worker_rpc, add_user_to_group, fun(_Node, _Auth, _GroupId, _UserId) ->
        ?ERROR_NOT_FOUND
    end),
    ?assertMatch({error, _}, create_user_of_groups()).


%% A user without a username isn't tested: what stands under "username"
%% then isn't what the API's description names.
user_is_described_from_the_details_that_the_worker_gives() ->
    in_cluster(onezone),
    ?assertEqual(
        #{<<"userId">> => ?USER_ID, <<"username">> => ?USERNAME, <<"fullName">> => ?FULL_NAME},
        json_body(middleware_test_utils:get(?USER_PATH, member()))
    ),
    ?assertEqual([{get_user_details, [?ROOT, ?USER_ID]}], calls(oz_worker_rpc)).


unknown_user_is_not_described() ->
    in_cluster(onezone),
    meck:expect(oz_worker_rpc, get_user_details, fun(_Auth, _UserId) -> ?ERROR_NOT_FOUND end),
    ?assertMatch({error, _}, middleware_test_utils:get(?USER_PATH, member())).


password_of_a_user_is_set_in_onezone_as_its_root() ->
    in_cluster(onezone),
    ?assertEqual(ok, set_password()),
    ?assertEqual(
        [{set_user_password, [?WORKER_NODE, ?ROOT, ?USER_ID, ?NEW_PASSWORD]}], calls(oz_worker_rpc)
    ).


password_that_the_worker_refuses_fails_the_request() ->
    in_cluster(onezone),
    meck:expect(oz_worker_rpc, set_user_password, fun(_Node, _Auth, _UserId, _Password) ->
        ?ERR_BAD_VALUE_PASSWORD
    end),
    ?assertMatch({error, _}, set_password()).


%% @private
every_endpoint_of_a_onezone_needs_its_worker_healthy() ->
    [{title("oz-worker down", Endpoint), fun() ->
        in_cluster(onezone),
        meck:expect(service, is_healthy, fun(?SERVICE_OZW) -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- ?OF_THE_CLIENT ++ ?OF_ONEZONE_USERS].


%% @private
every_endpoint_of_a_onezone_needs_its_other_services_healthy() ->
    [{title("another service down", Endpoint), fun() ->
        in_cluster(onezone),
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertEqual(
            ?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- ?OF_THE_CLIENT ++ ?OF_ONEZONE_USERS].


%% @private
client_is_served_by_a_oneprovider_while_the_services_are_down() ->
    [{title("services down", Endpoint), fun() ->
        meck:expect(service, is_healthy, fun(_Service) -> false end),
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        ?assertMatch(
            {ok, #rest_resp{code = ?HTTP_200_OK}},
            middleware_test_utils:request(Method, Path, member())
        )
    end} || Endpoint = {Method, Path} <- ?OF_THE_CLIENT].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(?MOCKED_WITH_PASSTHROUGH, [passthrough, no_link]),
    meck:new(?MOCKED_WHOLE, [no_link]).


%% @private
%% Before each test the panel is one of a Oneprovider (of a Onezone, once a
%% test changes the cluster type) and Onezone answers every request of the
%% area: it lists the clusters of the client and its users, creates the user
%% it is asked for under one id, describes that user and takes its password.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset(?MOCKED_WITH_PASSTHROUGH ++ ?MOCKED_WHOLE),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end)
    end, Handlers),
    run_steps_in_place_of_the_executor(),

    meck:expect(service_oneprovider, get_oz_domain, fun() -> ?ZONE_DOMAIN end),
    meck:expect(nodes, any, fun(?SERVICE_OZW) -> {ok, ?WORKER_NODE} end),
    onezone_answers_every_request().


%% @private
%% Makes the four actions of Onezone's users, of one step each, run their
%% step function at once. The executor takes a step's result that is an
%% error, or an error that the step throws, for the failure of the action,
%% and delivers it in its own way: of a request that a step refuses the
%% tests check only that it fails and what was asked.
run_steps_in_place_of_the_executor() ->
    meck:expect(middleware_handler_utils, service_call, fun
        (?SERVICE_OZ, Action, Ctx, onezone_users, Action) ->
            try onezone_users:Action(Ctx) of
                {ok, _} = Result -> Result;
                {error, _} = Error -> Error;
                Result -> {ok, Result}
            catch throw:{error, _} = Error ->
                Error
            end
    end),
    meck:expect(middleware_handler_utils, service_exec, fun
        (?SERVICE_OZ, set_user_password, Ctx) ->
            case onezone_users:set_user_password(Ctx) of
                {error, _} = Error -> throw(Error);
                _ -> ok
            end
    end).


%% @private
onezone_answers_every_request() ->
    meck:expect(oz_endpoint, request, fun(_Auth, "/user/effective_clusters/", get, _Body) ->
        {ok, ?HTTP_200_OK, #{}, json_utils:encode(#{<<"clusters">> => ?CLUSTERS})}
    end),
    meck:expect(oz_worker_rpc, get_eff_clusters_by_user_auth, fun(_Auth) -> {ok, ?CLUSTERS} end),
    meck:expect(oz_worker_rpc, list_users, fun(_Node, _Auth) -> {ok, ?USER_IDS} end),
    meck:expect(oz_worker_rpc, create_user, fun(_Node, _Auth, _Data) -> {ok, ?USER_ID} end),
    meck:expect(oz_worker_rpc, add_user_to_group, fun(_Node, _Auth, _GroupId, UserId) ->
        {ok, UserId}
    end),
    meck:expect(oz_worker_rpc, get_user_details, fun(_Auth, UserId) ->
        {ok, #user_details{
            id = UserId, username = ?USERNAME, full_name = ?FULL_NAME,
            linked_accounts = [], emails = [<<"jane@example.com">>]
        }}
    end),
    meck:expect(oz_worker_rpc, set_user_password, fun(_Node, _Auth, _UserId, _Password) -> ok end).


%% @private
%% Makes Onezone refuse to list the clusters of a user: its REST API with
%% the error's code and JSON, its worker with the error itself.
onezone_refuses(Error) ->
    meck:expect(oz_endpoint, request, fun(_Auth, _Urn, _Method, _Body) ->
        Answer = json_utils:encode(#{<<"error">> => errors:to_json(Error)}),
        {ok, errors:to_http_code(Error), #{}, Answer}
    end),
    meck:expect(oz_worker_rpc, get_eff_clusters_by_user_auth, fun(_Auth) -> Error end).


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
%% A member of the cluster with every privilege of a cluster: which of them
%% an endpoint asks for is the matter of the table of who may call it.
member() ->
    member(privileges:cluster_admin()).


%% @private
%% A member of the cluster as the panel of the test's cluster type
%% authenticates one: with the user's details from Onezone and with the
%% credentials that the panel takes to Onezone for it.
member(Privileges) ->
    (?MEMBER_CLIENT(Privileges))#client{
        user = #user_details{
            id = ?MEMBER_ID, full_name = ?MEMBER_FULL_NAME, username = ?MEMBER_USERNAME
        },
        zone_credentials = case onepanel_env:get_cluster_type() of
            oneprovider -> {rest, ?REST_AUTH};
            onezone -> {rpc, ?RPC_AUTH}
        end
    }.


%% @private
clusters_of_the_client() ->
    json_body(middleware_test_utils:get(?CLUSTERS_PATH, member([]))).


%% @private
create_user_of_groups() ->
    middleware_test_utils:post(?USERS_PATH, member(), #{
        <<"username">> => ?USERNAME, <<"password">> => ?PASSWORD, <<"groups">> => ?GROUPS
    }).


%% @private
set_password() ->
    middleware_test_utils:patch(?USER_PATH, member(), #{<<"newPassword">> => ?NEW_PASSWORD}).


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
    json_utils:decode(json_utils:encode(Body)).


%% @private
handlers() ->
    lists:usort([middleware_test_utils:handler_of(RestReq)
        || {_Route, RestReq = #rest_req{b_gri = #b_gri{type = onp_user}}}
            <- middleware_test_utils:routes()]).


%% @private
title(What, {Method, Path}) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [What, Method, Path]));
title(What, Detail) ->
    lists:flatten(io_lib:format("~ts: ~ts", [What, Detail])).
