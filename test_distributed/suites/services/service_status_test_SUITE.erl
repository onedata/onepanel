%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Tests of what the panel of a Oneprovider and of a Onezone tells about the
%%% services of its cluster, and of the requests about their hosts that it
%%% refuses. Starting, stopping and deploying a service is tested in the
%%% cl_* suites.
%%% TODO VFS-13067 add real deploy service tests e.g. in cl_resize suite
%%% @end
%%%-------------------------------------------------------------------
-module(service_status_test_SUITE).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").
-include_lib("onenv_ct/include/oct_background.hrl").
-include_lib("xmerl/include/xmerl.hrl").

%% exported for CT
-export([
    all/0, groups/0,
    init_per_suite/1, end_per_suite/1,
    init_per_group/2, end_per_group/2
]).

%% tests
-export([
    statuses_on_all_hosts_are_returned/1,
    status_on_each_host_is_returned/1,
    status_on_an_unknown_host_is_not_found/1,
    service_on_an_unknown_host_is_not_started/1,
    instances_are_not_added_to_a_host_that_has_the_service/1,
    nagios_report_of_the_workers_is_returned/1
]).

all() -> [
    {group, oneprovider},
    {group, onezone}
].

groups() -> [
    {oneprovider, [], cases()},
    {onezone, [], cases()}
].

-define(UNKNOWN_HOST, <<"unknown-host">>).


%%%===================================================================
%%% Tests
%%%===================================================================


statuses_on_all_hosts_are_returned(Config) ->
    Healthy = maps:from_list([
        {Host, <<"healthy">>} || Host <- panel_test_utils:hostnames(selector(Config))
    ]),

    lists:foreach(fun(Path) ->
        {ok, Code, _, Statuses} = get(Config, Path),
        ?assertEqual({Path, ?HTTP_200_OK, Healthy}, {Path, Code, Statuses})
    end, service_paths(Config)).


status_on_each_host_is_returned(Config) ->
    lists:foreach(fun(Path) ->
        {ok, Code, _, Status} = get(Config, Path),
        ?assertEqual({Path, ?HTTP_200_OK, <<"healthy">>}, {Path, Code, Status})
    end, [
        on_host(Path, Host)
        || Path <- service_paths(Config), Host <- panel_test_utils:hostnames(selector(Config))
    ]).


status_on_an_unknown_host_is_not_found(Config) ->
    lists:foreach(fun(Path) ->
        panel_test_rest:assert_refused(
            Path, ?ERROR_NOT_FOUND, get(Config, on_host(Path, ?UNKNOWN_HOST))
        )
    end, service_paths(Config)).


service_on_an_unknown_host_is_not_started(Config) ->
    lists:foreach(fun(Path) ->
        panel_test_rest:assert_refused(
            Path, ?ERROR_NOT_FOUND, patch(Config, on_host(Path, ?UNKNOWN_HOST))
        )
    end, service_paths(Config)).


instances_are_not_added_to_a_host_that_has_the_service(Config) ->
    [Host | _] = panel_test_utils:hostnames(selector(Config)),

    lists:foreach(fun(Service) ->
        panel_test_rest:assert_refused(
            Service,
            ?ERROR_ALREADY_EXISTS,
            post(Config, service_path(Config, Service), new_instances(Service, Host))
        )
    end, services(Config)).


nagios_report_of_the_workers_is_returned(Config) ->
    #{root := Root, worker := Worker} = ?config(cluster, Config),

    {ok, ?HTTP_200_OK, _, Report} = get(Config, <<Root/binary, "/nagios">>),

    {#xmlElement{name = healthdata, attributes = Attributes, content = Content}, _} =
        xmerl_scan:string(binary_to_list(Report)),
    ?assertEqual("ok", attribute(status, Attributes)),
    ?assertEqual(
        lists:sort([
            {Worker ++ "@" ++ binary_to_list(Host), "ok"}
            || Host <- panel_test_utils:hostnames(selector(Config))
        ]),
        lists:sort([
            {attribute(name, OfNode), attribute(status, OfNode)}
            || #xmlElement{attributes = OfNode} <- Content
        ])
    ).


%%%===================================================================
%%% SetUp and TearDown functions
%%%===================================================================


%% In the scenario every service of a cluster runs on each of its hosts.
init_per_suite(Config) ->
    oct_background:init_per_suite(Config, #onenv_test_config{
        onenv_scenario = "1op_2nodes_2ones3"
    }).


end_per_suite(_Config) ->
    oct_background:end_per_suite().


init_per_group(oneprovider, Config) ->
    [{cluster, #{
        selector => krakow,
        root => <<"/provider">>,
        services => [<<"managers">>, <<"databases">>, <<"workers">>, <<"ones3">>],
        worker => "op_worker"
    }} | Config];
init_per_group(onezone, Config) ->
    [{cluster, #{
        selector => zone,
        root => <<"/zone">>,
        services => [<<"managers">>, <<"databases">>, <<"workers">>],
        worker => "oz_worker"
    }} | Config].


end_per_group(_Group, Config) ->
    Config.


%%%===================================================================
%%% Requests
%%%===================================================================


%% @private
get(Config, Path) ->
    panel_test_rest:get(selector(Config), Path, #{auth => root}).


%% @private
patch(Config, Path) ->
    panel_test_rest:patch(selector(Config), Path, #{auth => root}).


%% @private
post(Config, Path, Body) ->
    panel_test_rest:post(selector(Config), Path, #{auth => root, json => Body}).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
cases() -> [
    statuses_on_all_hosts_are_returned,
    status_on_each_host_is_returned,
    status_on_an_unknown_host_is_not_found,
    service_on_an_unknown_host_is_not_started,
    instances_are_not_added_to_a_host_that_has_the_service,
    nagios_report_of_the_workers_is_returned
].


%% @private
selector(Config) ->
    maps:get(selector, ?config(cluster, Config)).


%% @private
services(Config) ->
    maps:get(services, ?config(cluster, Config)).


%% @private
service_paths(Config) ->
    [service_path(Config, Service) || Service <- services(Config)].


%% @private
service_path(Config, Service) ->
    Root = maps:get(root, ?config(cluster, Config)),
    <<Root/binary, "/", Service/binary>>.


%% @private
on_host(Path, Host) ->
    <<Path/binary, "/", Host/binary>>.


%% @private
new_instances(<<"managers">>, Host) ->
    #{<<"mainHost">> => Host, <<"hosts">> => [Host]};
new_instances(_Service, Host) ->
    #{<<"hosts">> => [Host]}.


%% @private
attribute(Name, Attributes) ->
    #xmlAttribute{value = Value} = lists:keyfind(Name, #xmlAttribute.name, Attributes),
    Value.
