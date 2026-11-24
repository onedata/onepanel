%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% The test double of the service executor in the unit tests of the REST API
%%% layer: the records that service:apply_sync/3 returns for an action, the
%%% mocks of it and of service:apply_async/3, and what they were given. A host
%%% is named as the panel names it ("host1"); the records name the panel's
%%% node on it, as the executor does.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_test_executor).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").
-include("service.hrl").

%% The executor's answers
-export([step_done/3, step_done/4, step_failed/3, step_failed/4, steps/2, action_done/2]).
%% The mocked executor
-export([returns/1, starts_task/0, fails_unannounced/0]).
%% What the executor was given
-export([executed_action/0, started_action/0]).

%% A step as the executor names it: the module and the function it runs.
-type step() :: {module(), Function :: atom()}.
-type results_on_hosts() :: [{service:host(), Result :: term()}].


%%%===================================================================
%%% The executor's answers
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Returns what the executor returns for an action of one step, which runs
%% the function named as the action in the module of the service: the result
%% of the step on each host.
%% @end
%%--------------------------------------------------------------------
-spec step_done(service:name(), service:action(), results_on_hosts()) ->
    service_executor:results().
step_done(Service, Action, HostsResults) ->
    step_done(Service, Action, {service:get_module(Service), Action}, HostsResults).


%%--------------------------------------------------------------------
%% @doc
%% As step_done/3, for a step whose module and function aren't the
%% service's and the action's.
%% @end
%%--------------------------------------------------------------------
-spec step_done(service:name(), service:action(), step(), results_on_hosts()) ->
    service_executor:results().
step_done(Service, Action, Step, HostsResults) ->
    steps(Step, {HostsResults, []}) ++ action_done(Service, Action).


%%--------------------------------------------------------------------
%% @doc
%% As step_done/3, for a step that failed on each of the hosts given.
%% @end
%%--------------------------------------------------------------------
-spec step_failed(service:name(), service:action(), results_on_hosts()) ->
    service_executor:results().
step_failed(Service, Action, HostsErrors) ->
    step_failed(Service, Action, {service:get_module(Service), Action}, HostsErrors).


%%--------------------------------------------------------------------
%% @doc
%% As step_done/4, for a step that failed on each of the hosts given. The
%% action fails with the step's error on those hosts, as the executor fails
%% it.
%% @end
%%--------------------------------------------------------------------
-spec step_failed(service:name(), service:action(), step(), results_on_hosts()) ->
    service_executor:results().
step_failed(Service, Action, {Module, Function} = Step, HostsErrors) ->
    BadResults = {[], on_nodes(HostsErrors)},
    steps(Step, {[], HostsErrors}) ++ [#action_end{
        service = Service, action = Action, result = {error, {Module, Function, BadResults}}
    }].


%%--------------------------------------------------------------------
%% @doc
%% Returns the records of a step without the end of its action, as a task
%% holds them while it runs: the results on the hosts where the step
%% succeeded, and on those where it failed.
%% @end
%%--------------------------------------------------------------------
-spec steps(step(), {Good :: results_on_hosts(), Bad :: results_on_hosts()}) ->
    [service_executor:step_result()].
steps({Module, Function}, {Good, Bad}) ->
    [
        #step_begin{module = Module, function = Function},
        #step_end{
            module = Module, function = Function,
            good_bad_results = {on_nodes(Good), on_nodes(Bad)}
        }
    ].


%%--------------------------------------------------------------------
%% @doc
%% Returns the end of an action done, without the records of its steps.
%% @end
%%--------------------------------------------------------------------
-spec action_done(service:name(), service:action()) -> [service_executor:action_result()].
action_done(Service, Action) ->
    [#action_end{service = Service, action = Action, result = ok}].


%%%===================================================================
%%% The mocked executor
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Makes the executor answer each action run to its end with the given
%% records.
%% @end
%%--------------------------------------------------------------------
-spec returns(service_executor:results()) -> ok.
returns(Results) ->
    meck:expect(service, apply_sync, fun(_Service, _Action, _Ctx) -> Results end).


%%--------------------------------------------------------------------
%% @doc
%% Makes the executor start each action as the task ?TASK_ID.
%% @end
%%--------------------------------------------------------------------
-spec starts_task() -> ok.
starts_task() ->
    meck:expect(service, apply_async, fun(_Service, _Action, _Ctx) -> ?TASK_ID end).


%%--------------------------------------------------------------------
%% @doc
%% Makes the executor fail each action, run to its end or started as a task,
%% until the test says what it answers.
%% @end
%%--------------------------------------------------------------------
-spec fails_unannounced() -> ok.
fails_unannounced() ->
    meck:expect(service, apply_sync, fun(_, _, _) -> error(action_not_announced) end),
    meck:expect(service, apply_async, fun(_, _, _) -> error(action_not_announced) end).


%%%===================================================================
%%% What the executor was given
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Returns the service, the action and the context of the first action run
%% to its end.
%% @end
%%--------------------------------------------------------------------
-spec executed_action() -> [service:name() | service:action() | service:step_ctx()].
executed_action() ->
    arguments_of_the_first_call(apply_sync).


%%--------------------------------------------------------------------
%% @doc
%% Returns the service, the action and the context of the first action
%% started as a task.
%% @end
%%--------------------------------------------------------------------
-spec started_action() -> [service:name() | service:action() | service:step_ctx()].
started_action() ->
    arguments_of_the_first_call(apply_async).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
-spec arguments_of_the_first_call(apply_sync | apply_async) -> [term()].
arguments_of_the_first_call(Function) ->
    [meck:capture(first, service, Function, ['_', '_', '_'], N) || N <- [1, 2, 3]].


%% @private
-spec on_nodes(results_on_hosts()) -> onepanel_rpc:results().
on_nodes(HostsResults) ->
    [{list_to_atom("onepanel@" ++ Host), Result} || {Host, Result} <- HostsResults].
