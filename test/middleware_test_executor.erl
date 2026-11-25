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
%%% mocks of it and of service:apply_async/3, and what they were given; and
%%% the mock of middleware_handler_utils that runs an action's step in place
%%% of the executor. A host is named as the panel names it ("host1"); the
%%% records name the panel's node on it, as the executor does.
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
%% The steps run in place of the executor
-export([runs_steps_in_place/1]).
%% What the executor was given
-export([executed_action/0, started_action/0]).

%% A step as the executor names it: the module and the function it runs.
-type step() :: {module(), Function :: atom()}.
-type results_on_hosts() :: [{service:host(), Result :: term()}].
%% What runs its step in place of the executor: each action of a service, or
%% one action.
-type in_place() :: service:name() | {service:name(), service:action()}.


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
    step_done(Service, Action, action_step(Service, Action), HostsResults).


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
    step_failed(Service, Action, action_step(Service, Action), HostsErrors).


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
    meck:expect(service, apply_sync, fun(Service, Action, _Ctx) ->
        middleware_test_utils:unannounced({action_not_announced, Service, Action})
    end),
    meck:expect(service, apply_async, fun(Service, Action, _Ctx) ->
        middleware_test_utils:unannounced({action_not_announced, Service, Action})
    end).


%%%===================================================================
%%% The steps run in place of the executor
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Makes each action given run its step at once when a handler asks for it
%% through middleware_handler_utils, which middleware_test_utils:setup/1
%% mocks.
%% The step is the action's one step as service_utils:get_steps/3 gives it,
%% with its own arguments; an action of no step or of several fails the test
%% (middleware_test_utils:unannounced/1).
%% It runs as the executor runs it on a node, and the handler gets what
%% middleware_handler_utils makes of the executor's records: the step's
%% result, or the step's error on "host1". Any other action goes to the
%% executor, mocked or not.
%% @end
%%--------------------------------------------------------------------
-spec runs_steps_in_place([in_place()]) -> ok.
runs_steps_in_place(InPlace) ->
    meck:expect(middleware_handler_utils, service_call, fun(Service, Action) ->
        call_in_place(InPlace, [Service, Action], #{}, action)
    end),
    meck:expect(middleware_handler_utils, service_call, fun(Service, Action, Ctx) ->
        call_in_place(InPlace, [Service, Action, Ctx], Ctx, action)
    end),
    meck:expect(middleware_handler_utils, service_call, fun
        (Service, Action, Ctx, Module, Function) ->
            Args = [Service, Action, Ctx, Module, Function],
            call_in_place(InPlace, Args, Ctx, {Module, Function})
    end),
    meck:expect(middleware_handler_utils, service_exec, fun(Service, Action, Ctx) ->
        exec_in_place(InPlace, Service, Action, Ctx)
    end).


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
%% Answers as middleware_handler_utils:service_call/5 answers for the
%% executor's records: the error of the step that failed, or the result of
%% the selected step on its first host, in {ok, _}.
-spec call_in_place([in_place()], Args :: [term()], service:step_ctx(), step() | action) ->
    {ok, term()} | errors:error().
call_in_place(InPlace, [Service, Action | _] = Args, Ctx, Selected) ->
    case is_in_place(InPlace, Service, Action) of
        false ->
            meck:passthrough(Args);
        true ->
            {Module, Function} = selected_step(Selected, Service, Action),
            Results = run_in_place(Service, Action, Ctx),
            case service_utils:results_contain_error(Results) of
                {true, Error} ->
                    Error;
                false ->
                    {[{_Node, Result} | _], []} = service_utils:select_service_step(
                        Module, Function, Results
                    ),
                    case Result of
                        {ok, _} -> Result;
                        _ -> {ok, Result}
                    end
            end
    end.


%% @private
%% Answers as middleware_handler_utils:service_exec/3 answers for the
%% executor's records: ok, or the error of the step that failed, thrown.
-spec exec_in_place([in_place()], service:name(), service:action(), service:step_ctx()) ->
    ok | no_return().
exec_in_place(InPlace, Service, Action, Ctx) ->
    case is_in_place(InPlace, Service, Action) of
        false ->
            meck:passthrough([Service, Action, Ctx]);
        true ->
            Results = run_in_place(Service, Action, Ctx),
            service_utils:throw_on_error(Results),
            ok
    end.


%% @private
%% Whether the action runs its step in place of the executor. It asks no
%% mocked module: meck forgets the call it handles when a call of another
%% mocked module returns, and meck:passthrough/1 after it would find no call
%% to pass on.
-spec is_in_place([in_place()], service:name(), service:action()) -> boolean().
is_in_place(InPlace, Service, Action) ->
    lists:any(fun(Entry) -> Entry == Service orelse Entry == {Service, Action} end, InPlace).


%% @private
%% The step whose result the handler gets: the one it names, or, where
%% 'action' stands for it, the one that service_call/3 selects.
-spec selected_step(step() | action, service:name(), service:action()) -> step().
selected_step(action, Service, Action) ->
    action_step(Service, Action);
selected_step(Step, _Service, _Action) ->
    Step.


%% @private
%% The step whose result middleware_handler_utils:service_call/3 selects from
%% an action's records, and which step_done/3 and step_failed/3 name: the
%% function named as the action in the module of the service. The action's
%% own step may be another (service_utils:get_steps/3).
-spec action_step(service:name(), service:action()) -> step().
action_step(Service, Action) ->
    {service:get_module(Service), Action}.


%% @private
%% Runs the action's one step as the executor runs it on a node, where an
%% error that it returns or throws fails it, and so does a crash, and returns
%% the records of the action with the step on "host1".
-spec run_in_place(service:name(), service:action(), service:step_ctx()) ->
    service_executor:results().
run_in_place(Service, Action, Ctx) ->
    case steps_of(Service, Action, Ctx) of
        [#step{module = Module, function = Function, args = Args}] ->
            Step = {Module, Function},
            {_Node, Result} = onepanel_rpc:apply(Module, Function, Args),
            case Result of
                {error, _} -> step_failed(Service, Action, Step, [{"host1", Result}]);
                _ -> step_done(Service, Action, Step, [{"host1", Result}])
            end;
        Steps ->
            StepNames = [{M, F} || #step{module = M, function = F} <- Steps],
            middleware_test_utils:unannounced({not_one_step, Service, Action, StepNames})
    end.


%% @private
%% The action's steps as the service defines them. An action that the
%% service doesn't define would crash in its get_steps/2, which the
%% middleware turns into an internal server error; it fails the test
%% instead (middleware_test_utils:unannounced/1). A crash deeper in the
%% definition of the steps is raised again as it was.
-spec steps_of(service:name(), service:action(), service:step_ctx()) -> [#step{}].
steps_of(Service, Action, Ctx) ->
    Module = service:get_module(Service),
    try
        service_utils:get_steps(Service, Action, Ctx)
    catch error:function_clause:Stacktrace ->
        case Stacktrace of
            [{Module, get_steps, [Action | _], _} | _] ->
                middleware_test_utils:unannounced({no_steps_defined, Service, Action});
            _ ->
                erlang:raise(error, function_clause, Stacktrace)
        end
    end.


%% @private
-spec on_nodes(results_on_hosts()) -> onepanel_rpc:results().
on_nodes(HostsResults) ->
    [{list_to_atom("onepanel@" ++ Host), Result} || {Host, Result} <- HostsResults].
