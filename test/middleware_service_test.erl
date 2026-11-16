%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Unit tests of the REST endpoints of a cluster's services, down to the
%%% mocked service executor: the handlers' process/1 runs, no step of a
%%% service does.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_service_test).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include("service.hrl").

%% Each service under its path in every cluster type that has it.
-define(SERVICES, [
    {oneprovider, ?SERVICE_CM, <<"/provider/managers">>},
    {oneprovider, ?SERVICE_CB, <<"/provider/databases">>},
    {oneprovider, ?SERVICE_ONES3, <<"/provider/ones3">>},
    {oneprovider, ?SERVICE_OPW, <<"/provider/workers">>},
    {onezone, ?SERVICE_CM, <<"/zone/managers">>},
    {onezone, ?SERVICE_CB, <<"/zone/databases">>},
    {onezone, ?SERVICE_OZW, <<"/zone/workers">>}
]).
-define(NAGIOS_REPORTS, [
    {oneprovider, ?SERVICE_OPW, <<"/provider/nagios">>},
    {onezone, ?SERVICE_OZW, <<"/zone/nagios">>}
]).

%% The hosts of every service before a test.
-define(HOSTS, ["host1", "host2"]).

-define(MEMBER, ?MEMBER_CLIENT([])).
-define(ADMIN, ?MEMBER_CLIENT([?CLUSTER_UPDATE])).

-define(NEW_HOSTS, [<<"host3">>, <<"host4">>]).
-define(SERVER_QUOTA, 4096).
-define(BUCKET_QUOTA, 1024).
-define(ONES3_PORT, 8443).

-define(TASK_ID, <<"task1">>).
-define(TASK_STARTED, {ok, #rest_resp{
    code = ?HTTP_202_ACCEPTED,
    headers = #{<<"location">> => <<?REST_API_PREFIX, "/tasks/task1">>},
    body = #{<<"taskId">> => ?TASK_ID}
}}).

-define(NAGIOS_HEADERS, #{<<"content-type">> => <<"text/xml">>}).
-define(NAGIOS_REPORT, <<"<healthdata status=\"ok\"/>">>).
-define(NAGIOS_RESPONSE, {ok, ?HTTP_200_OK, ?NAGIOS_HEADERS, ?NAGIOS_REPORT}).


%%%===================================================================
%%% Tests
%%%===================================================================


services_test_() ->
    {setup, fun setup/0, fun middleware_test_utils:teardown/1, {foreach, fun reset/0,
        statuses_on_all_hosts_are_returned()
        ++ [fun failed_status_is_reported_with_its_host/0]
        ++ status_on_a_host_is_returned()
        ++ status_on_an_unknown_host_is_not_found()
        ++ service_is_started_on_all_hosts_by_default()
        ++ service_is_stopped_on_all_hosts()
        ++ service_is_started_on_a_host_by_default()
        ++ service_is_stopped_on_a_host()
        ++ [fun failed_stop_is_reported_with_its_host/0]
        ++ service_on_an_unknown_host_is_not_started()
        ++ new_instances_are_scheduled()
        ++ [
            fun databases_are_deployed_without_quotas/0,
            fun ones3_is_added_without_a_port/0
        ]
        ++ instances_are_not_added_to_a_host_that_has_the_service()
        ++ nagios_report_is_returned()
        ++ nagios_report_of_a_worker_without_hosts_is_not_found()
        ++ nagios_report_of_a_worker_that_fails_is_unavailable()
        ++ every_endpoint_is_served_while_the_services_are_down()
    }}.


%% @private
statuses_on_all_hosts_are_returned() ->
    [{title("statuses on all hosts", Path), fun() ->
        in_cluster(ClusterType),
        executor_returns(step_done(Service, status, [{"host1", healthy}, {"host2", stopped}])),
        ?assertEqual(
            {ok, #rest_resp{
                code = ?HTTP_200_OK, body = #{<<"host1">> => healthy, <<"host2">> => stopped}
            }},
            middleware_test_utils:get(Path, ?MEMBER)
        ),
        ?assertEqual([Service, status, #{}], executed_action())
    end} || {ClusterType, Service, Path} <- ?SERVICES].


failed_status_is_reported_with_its_host() ->
    executor_returns(step_failed(?SERVICE_CM, status, [{"host2", ?ERROR_TIMEOUT}])),
    ?assertEqual(
        ?ERR_ON_NODES(?ERROR_TIMEOUT, [<<"host2">>]),
        middleware_test_utils:get(<<"/provider/managers">>, ?MEMBER)
    ).


%% @private
status_on_a_host_is_returned() ->
    [{title("status on a host", Path), fun() ->
        in_cluster(ClusterType),
        executor_returns(step_done(Service, status, [{"host1", unhealthy}])),
        ?assertEqual(
            {ok, #rest_resp{code = ?HTTP_200_OK, body = <<"unhealthy">>}},
            middleware_test_utils:get(on_host(Path, <<"host1">>), ?MEMBER)
        ),
        ?assertEqual([Service, status, #{hosts => ["host1"]}], executed_action())
    end} || {ClusterType, Service, Path} <- ?SERVICES].


%% @private
status_on_an_unknown_host_is_not_found() ->
    [{title("status on an unknown host", Path), fun() ->
        in_cluster(ClusterType),
        ?assertEqual(
            ?ERROR_NOT_FOUND,
            middleware_test_utils:get(on_host(Path, <<"host9">>), ?MEMBER)
        )
    end} || {ClusterType, _Service, Path} <- ?SERVICES].


%% @private
service_is_started_on_all_hosts_by_default() ->
    [{title("started on all hosts by default", Path), fun() ->
        in_cluster(ClusterType),
        executor_returns(step_done(Service, start, [{"host1", ok}, {"host2", ok}])),
        ?assertEqual(ok, middleware_test_utils:patch(Path, ?ADMIN, #{})),
        ?assertEqual([Service, start, #{}], executed_action())
    end} || {ClusterType, Service, Path} <- ?SERVICES].


%% @private
service_is_stopped_on_all_hosts() ->
    [{title("stopped on all hosts", Path), fun() ->
        in_cluster(ClusterType),
        executor_returns(step_done(Service, stop, [{"host1", ok}, {"host2", ok}])),
        ?assertEqual(ok, middleware_test_utils:patch(Path, ?ADMIN, #{<<"started">> => false})),
        ?assertEqual([Service, stop, #{}], executed_action())
    end} || {ClusterType, Service, Path} <- ?SERVICES].


%% @private
service_is_started_on_a_host_by_default() ->
    [{title("started on a host by default", Path), fun() ->
        in_cluster(ClusterType),
        executor_returns(step_done(Service, start, [{"host2", ok}])),
        ?assertEqual(ok, middleware_test_utils:patch(on_host(Path, <<"host2">>), ?ADMIN, #{})),
        ?assertEqual([Service, start, #{hosts => ["host2"]}], executed_action())
    end} || {ClusterType, Service, Path} <- ?SERVICES].


%% @private
service_is_stopped_on_a_host() ->
    [{title("stopped on a host", Path), fun() ->
        in_cluster(ClusterType),
        executor_returns(step_done(Service, stop, [{"host2", ok}])),
        ?assertEqual(
            ok,
            middleware_test_utils:patch(
                on_host(Path, <<"host2">>), ?ADMIN, #{<<"started">> => false}
            )
        ),
        ?assertEqual([Service, stop, #{hosts => ["host2"]}], executed_action())
    end} || {ClusterType, Service, Path} <- ?SERVICES].


failed_stop_is_reported_with_its_host() ->
    executor_returns(step_failed(?SERVICE_CB, stop, [{"host1", ?ERROR_TIMEOUT}])),
    ?assertEqual(
        ?ERR_ON_NODES(?ERROR_TIMEOUT, [<<"host1">>]),
        middleware_test_utils:patch(
            <<"/provider/databases/host1">>, ?ADMIN, #{<<"started">> => false}
        )
    ).


%% @private
service_on_an_unknown_host_is_not_started() ->
    [{title("start on an unknown host", Path), fun() ->
        in_cluster(ClusterType),
        ?assertEqual(
            ?ERROR_NOT_FOUND,
            middleware_test_utils:patch(on_host(Path, <<"host9">>), ?ADMIN, #{})
        )
    end} || {ClusterType, _Service, Path} <- ?SERVICES].


%% @private
new_instances_are_scheduled() ->
    [{title("new instances", Path), fun() ->
        in_cluster(ClusterType),
        {Body, Action, Ctx} = new_instances(Service),
        task_is_started(),
        ?assertEqual(?TASK_STARTED, middleware_test_utils:post(Path, ?ADMIN, Body)),
        ?assertEqual([Service, Action, Ctx], scheduled_action())
    end} || {ClusterType, Service, Path} <- ?SERVICES].


databases_are_deployed_without_quotas() ->
    task_is_started(),
    ?assertEqual(
        ?TASK_STARTED,
        middleware_test_utils:post(<<"/provider/databases">>, ?ADMIN, #{<<"hosts">> => ?NEW_HOSTS})
    ),
    ?assertEqual([?SERVICE_CB, deploy, #{hosts => ["host3", "host4"]}], scheduled_action()).


ones3_is_added_without_a_port() ->
    task_is_started(),
    ?assertEqual(
        ?TASK_STARTED,
        middleware_test_utils:post(<<"/provider/ones3">>, ?ADMIN, #{<<"hosts">> => ?NEW_HOSTS})
    ),
    ?assertEqual(
        [?SERVICE_ONES3, add_nodes, #{new_hosts => ["host3", "host4"]}], scheduled_action()
    ).


%% @private
instances_are_not_added_to_a_host_that_has_the_service() ->
    [{title("new instance on a host that has one", Path), fun() ->
        in_cluster(ClusterType),
        {Body, _Action, _Ctx} = new_instances(Service),
        ?assertEqual(
            ?ERROR_ALREADY_EXISTS,
            middleware_test_utils:post(
                Path, ?ADMIN, Body#{<<"hosts">> => [<<"host3">>, <<"host1">>]}
            )
        )
    end} || {ClusterType, Service, Path} <- ?SERVICES].


%% @private
nagios_report_is_returned() ->
    [{title("nagios report", Path), fun() ->
        in_cluster(ClusterType),
        executor_returns(step_done(Worker, get_nagios_response, [{"host1", ?NAGIOS_RESPONSE}])),
        ?assertEqual(
            {ok, #rest_resp{
                code = ?HTTP_200_OK, headers = ?NAGIOS_HEADERS, body = {binary, ?NAGIOS_REPORT}
            }},
            middleware_test_utils:get(Path, ?MEMBER)
        ),
        ?assertEqual([Worker, get_nagios_response, #{}], executed_action())
    end} || {ClusterType, Worker, Path} <- ?NAGIOS_REPORTS].


%% @private
nagios_report_of_a_worker_without_hosts_is_not_found() ->
    [{title("nagios report of a worker without hosts", Path), fun() ->
        in_cluster(ClusterType),
        meck:expect(service, get_hosts, fun(Service) when Service == Worker -> [] end),
        ?assertEqual(?ERROR_NOT_FOUND, middleware_test_utils:get(Path, ?MEMBER))
    end} || {ClusterType, Worker, Path} <- ?NAGIOS_REPORTS].


%% @private
nagios_report_of_a_worker_that_fails_is_unavailable() ->
    [{title("nagios report of a worker that fails", Path), fun() ->
        in_cluster(ClusterType),
        executor_returns(
            step_failed(Worker, get_nagios_response, [{"host1", ?ERROR_TIMEOUT}])
        ),
        ?assertEqual(?ERR_SERVICE_UNAVAILABLE, middleware_test_utils:get(Path, ?MEMBER))
    end} || {ClusterType, Worker, Path} <- ?NAGIOS_REPORTS].


%% @private
every_endpoint_is_served_while_the_services_are_down() ->
    [{title("services down", Method, Path), fun() ->
        in_cluster(ClusterType),
        meck:expect(service, is_healthy, fun(_Service) -> false end),
        meck:expect(service, all_healthy_ignoring_ones3, fun() -> false end),
        executor_answers_every_action(),
        ?assertNotMatch(
            {error, _}, middleware_test_utils:request(Method, Path, ?ROOT_CLIENT)
        )
    end} || {ClusterType, Method, Path} <- endpoints()].


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
setup() ->
    middleware_test_utils:setup(handlers()),
    meck:new(service_oneprovider, [passthrough, no_link]).


%% @private
%% Before each test the cluster is a registered Oneprovider's, every service
%% has two hosts, and an action that the test doesn't announce fails.
reset() ->
    Handlers = handlers(),
    middleware_test_utils:reset(Handlers),
    meck:reset(service_oneprovider),
    lists:foreach(fun(Handler) ->
        meck:expect(Handler, process, fun(State) -> meck:passthrough([State]) end)
    end, Handlers),
    meck:expect(service_oneprovider, is_registered, fun() -> true end),
    meck:expect(service, get_hosts, fun(_Service) -> ?HOSTS end),
    meck:expect(service, has_host, fun(_Service, Host) -> lists:member(Host, ?HOSTS) end),
    meck:expect(service, apply_sync, fun(_, _, _) -> error(action_not_announced) end),
    meck:expect(service, apply_async, fun(_, _, _) -> error(action_not_announced) end).


%% @private
in_cluster(ClusterType) ->
    onepanel_env:set(cluster_type, ClusterType).


%% @private
executor_returns(Results) ->
    meck:expect(service, apply_sync, fun(_Service, _Action, _Ctx) -> Results end).


%% @private
task_is_started() ->
    meck:expect(service, apply_async, fun(_Service, _Action, _Ctx) -> ?TASK_ID end).


%% @private
executor_answers_every_action() ->
    task_is_started(),
    meck:expect(service, apply_sync, fun
        (Service, get_nagios_response, _Ctx) ->
            step_done(Service, get_nagios_response, [{"host1", ?NAGIOS_RESPONSE}]);
        (Service, Action, _Ctx) ->
            step_done(Service, Action, [{"host1", healthy}])
    end).


%% @private
%% What the executor returns for an action of one step: the result of the
%% step on each host.
step_done(Service, Action, HostsResults) ->
    Module = service:get_module(Service),
    [
        #step_begin{module = Module, function = Action},
        #step_end{
            module = Module, function = Action,
            good_bad_results = {on_nodes(HostsResults), []}
        },
        #action_end{service = Service, action = Action, result = ok}
    ].


%% @private
%% As step_done/3, for a step that failed on each of the hosts given.
step_failed(Service, Action, HostsErrors) ->
    Module = service:get_module(Service),
    BadResults = {[], on_nodes(HostsErrors)},
    [
        #step_begin{module = Module, function = Action},
        #step_end{module = Module, function = Action, good_bad_results = BadResults},
        #action_end{
            service = Service, action = Action, result = {error, {Module, Action, BadResults}}
        }
    ].


%% @private
on_nodes(HostsResults) ->
    [{list_to_atom("onepanel@" ++ Host), Result} || {Host, Result} <- HostsResults].


%% @private
executed_action() ->
    arguments_of_the_first_call(apply_sync).


%% @private
scheduled_action() ->
    arguments_of_the_first_call(apply_async).


%% @private
arguments_of_the_first_call(Function) ->
    [meck:capture(first, service, Function, ['_', '_', '_'], N) || N <- [1, 2, 3]].


%% @private
%% The body of a POST of new hosts of a service, and the action that it
%% schedules with its context.
new_instances(?SERVICE_CM) -> {
    #{<<"mainHost">> => <<"host3">>, <<"hosts">> => ?NEW_HOSTS},
    deploy,
    #{main_host => "host3", hosts => ["host3", "host4"]}
};
new_instances(?SERVICE_CB) -> {
    #{
        <<"hosts">> => ?NEW_HOSTS,
        <<"serverQuota">> => ?SERVER_QUOTA,
        <<"bucketQuota">> => ?BUCKET_QUOTA
    },
    deploy,
    #{
        hosts => ["host3", "host4"],
        couchbase_server_quota => ?SERVER_QUOTA,
        couchbase_bucket_quota => ?BUCKET_QUOTA
    }
};
new_instances(?SERVICE_ONES3) -> {
    #{<<"hosts">> => ?NEW_HOSTS, <<"port">> => ?ONES3_PORT},
    add_nodes,
    #{new_hosts => ["host3", "host4"], port => ?ONES3_PORT}
};
new_instances(Worker) when Worker == ?SERVICE_OPW; Worker == ?SERVICE_OZW -> {
    #{<<"hosts">> => ?NEW_HOSTS},
    add_nodes,
    #{new_hosts => ["host3", "host4"]}
}.


%% @private
on_host(Path, Host) ->
    <<Path/binary, "/", Host/binary>>.


%% @private
handlers() ->
    lists:usort([middleware_test_utils:handler_of(RestReq) || {_Route, RestReq} <- routes()]).


%% @private
%% Every endpoint of the services, with a host of the service in place of the
%% binding of its path.
endpoints() ->
    [{ClusterType, Method, binary:replace(Path, <<":host">>, <<"host1">>)}
        || {{ClusterType, Method, Path}, _RestReq} <- routes()].


%% @private
routes() ->
    [Route || Route = {_, #rest_req{b_gri = #b_gri{type = onp_service}}}
        <- middleware_test_utils:routes()].


%% @private
title(What, Path) ->
    lists:flatten(io_lib:format("~ts: ~ts", [What, Path])).


%% @private
title(What, Method, Path) ->
    lists:flatten(io_lib:format("~ts: ~ts ~ts", [What, Method, Path])).
