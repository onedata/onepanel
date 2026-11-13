%%%--------------------------------------------------------------------
%%% @author Krzysztof Trzepla
%%% @copyright (C) 2016 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc
%%% Unit tests for onepanel_env module.
%%% @end
%%%--------------------------------------------------------------------
-module(onepanel_env_test).
-author("Krzysztof Trzepla").

-ifdef(TEST).

-include("modules/errors.hrl").
-include_lib("eunit/include/eunit.hrl").

-define(APP_CONFIGS, [
    {a1, ?APP_CONFIG_1},
    {a2, ?APP_CONFIG_2}
]).
-define(APP_CONFIG_1, [
    {k1, v1},
    {k2, v2},
    {k3, v3},
    {k4, v4}
]).
-define(IGNORED, [
    {a1, [{k1, i1}]}
]).
-define(CUSTOM_1, [
    {a1, [{k1, c1}, {k2, c2}, {k4, c4}, {k10, c10}]}
]).
-define(CUSTOM_2, [
    {a1, [{k1, d1}, {k2, d2}]}
]).
-define(OVERLAY, [
    {a1, [{k1, o1}]}
]).
-define(APP_CONFIG_2, [
    {k4, v4},
    {k5, ?VALUE_5}
]).

-define(VALUE_5, [
    {k6, v6},
    {k7, ?VALUE_7}
]).
-define(VALUE_7, [
    {k8, v8}
]).
-define(PASSWORD, "S3cr3tPassw0rd!XYZ12345").
-define(PASSWORD_START, lists:sublist(?PASSWORD, 16)).
-define(FILE_CONTENT(X), lists:flatten(io_lib:format(
    "% MACHINE GENERATED FILE. DO NOT MODIFY.~n"
    "% Use overlay.config for custom configuration.~n~n"
    "~tp.", [X]))).

%%%===================================================================
%%% Test generators
%%%===================================================================

onepanel_env_test_() ->
    {foreach,
        fun start/0,
        fun stop/1,
        [
            {"read_should_return_value", fun read_should_return_value/0},
            {"read_should_report_missing_key", fun read_should_report_missing_key/0},
            {"read_should_pass_errors", fun read_should_pass_errors/0},
            {"read_should_report_syntax_error_as_einval", fun read_should_report_syntax_error_as_einval/0},
            {"read_should_log_only_where_a_syntax_error_is", fun read_should_log_only_where_a_syntax_error_is/0},
            {"read_should_report_a_reason_that_is_no_errno_as_einval",
                fun read_should_report_a_reason_that_is_no_errno_as_einval/0},
            {"upgrade_app_config_should_report_syntax_error_as_einval",
                fun upgrade_app_config_should_report_syntax_error_as_einval/0},
            {"upgrade_app_config_should_pass_errors_of_the_backup",
                fun upgrade_app_config_should_pass_errors_of_the_backup/0},
            {"write_should_append_value", fun write_should_prepend_value/0},
            {"write_should_replace_value", fun write_should_replace_value/0},
            {"rename_should_rename_key", fun rename_should_rename_key/0},
            {"rename_should_ignore_missing", fun rename_should_ignore_missing/0},
            {"write_should_pass_errors", fun write_should_pass_errors/0},
            {"read_effective_does_not_read_whole_config", fun read_effective_does_not_read_whole_config/0},
            {"read_effective_follows_priority", fun read_effective_follows_priority/0}
        ]
    }.

%%%===================================================================
%%% Test functions
%%%===================================================================

read_should_return_value() ->
    ?assertEqual({ok, ?APP_CONFIGS}, onepanel_env:read([], "p1")),
    ?assertEqual({ok, ?APP_CONFIG_1}, onepanel_env:read([a1], "p1")),
    ?assertEqual({ok, ?APP_CONFIG_1}, onepanel_env:read(a1, "p1")),
    ?assertEqual({ok, ?APP_CONFIG_2}, onepanel_env:read([a2], "p1")),
    ?assertEqual({ok, ?APP_CONFIG_2}, onepanel_env:read(a2, "p1")),
    ?assertEqual({ok, v1}, onepanel_env:read([a1, k1], "p1")),
    ?assertEqual({ok, v2}, onepanel_env:read([a1, k2], "p1")),
    ?assertEqual({ok, v3}, onepanel_env:read([a1, k3], "p1")),
    ?assertEqual({ok, v4}, onepanel_env:read([a2, k4], "p1")),
    ?assertEqual({ok, ?VALUE_5}, onepanel_env:read([a2, k5], "p1")),
    ?assertEqual({ok, v6}, onepanel_env:read([a2, k5, k6], "p1")),
    ?assertEqual({ok, ?VALUE_7}, onepanel_env:read([a2, k5, k7], "p1")),
    ?assertEqual({ok, v8}, onepanel_env:read([a2, k5, k7, k8], "p1")).


read_should_report_missing_key() ->
    ?assertMatch(error,
        onepanel_env:read([a3], "p1")),
    ?assertMatch(error,
        onepanel_env:read([a1, k5], "p1")),
    ?assertMatch(error,
        onepanel_env:read([a2, k6, k8], "p1")),
    ?assertMatch(error,
        onepanel_env:read([a2, k6, k7, k9], "p1")).


read_should_pass_errors() ->
    ?assertThrow(?ERR_FILE_ACCESS(<<"p2">>, enoent), onepanel_env:read([a1], "p2")).


read_should_report_syntax_error_as_einval() ->
    % file:consult/1 gives {Line, Module, Term} for a syntax error, which no errno carries
    Error = thrown(fun() -> onepanel_env:read([a1], "syntax_error.config") end),
    ?assertMatch(?ERR_FILE_ACCESS(<<"syntax_error.config">>, ?EINVAL), Error),
    ?assertMatch(#{<<"details">> := #{<<"errno">> := <<"einval">>}}, errors:to_json(Error)).


read_should_log_only_where_a_syntax_error_is() ->
    % the syntax error's term quotes the file: a whole string in one, a cut one in the other
    capture_logs(),
    lists:foreach(fun(Path) ->
        ?assertThrow(?ERR_FILE_ACCESS(_, ?EINVAL), onepanel_env:read([a1], Path)),
        Log = logged(),
        ?assertEqual(nomatch, string:find(Log, ?PASSWORD_START)),
        ?assertNotEqual(nomatch, string:find(Log, "line 3"))
    end, ["password_in_term.config", "password_in_cut_string.config"]).


read_should_report_a_reason_that_is_no_errno_as_einval() ->
    capture_logs(),
    Error = thrown(fun() -> onepanel_env:read([a1], "utf16.config") end),
    ?assertMatch(?ERR_FILE_ACCESS(<<"utf16.config">>, ?EINVAL), Error),
    ?assertMatch(#{<<"details">> := #{<<"errno">> := <<"einval">>}}, errors:to_json(Error)),
    ?assertNotEqual(nomatch, string:find(logged(), "utf16.config: tokens")).


upgrade_app_config_should_report_syntax_error_as_einval() ->
    ?assertThrow(?ERR_FILE_ACCESS(<<"syntax_error.config">>, ?EINVAL),
        onepanel_env:upgrade_app_config(service4, [[a1, k1]])).


upgrade_app_config_should_pass_errors_of_the_backup() ->
    meck:expect(file, rename, fun
        ("p1", _Backup) -> {error, ?EACCES};
        (Source, Target) -> meck:passthrough([Source, Target])
    end),
    ?assertThrow(?ERR_FILE_ACCESS(<<"p1.bak">>, ?EACCES),
        onepanel_env:upgrade_app_config(service5, [[a1, k1]])).


write_should_prepend_value() ->
    ?assertEqual(ok, onepanel_env:write([a3], [{k9, v9}], service1)),
    ?assertEqual({ok, ?FILE_CONTENT([
        {a3, [{k9, v9}]},
        {a1, ?APP_CONFIG_1},
        {a2, ?APP_CONFIG_2}
    ])}, pop_msg()),
    ?assertEqual(ok, onepanel_env:write([a1, k9], v9, service1)),
    ?assertEqual({ok, ?FILE_CONTENT([
        {a1, [{k9, v9}, {k1, v1}, {k2, v2}, {k3, v3}, {k4, v4}]},
        {a2, ?APP_CONFIG_2}
    ])}, pop_msg()),
    ?assertEqual(ok, onepanel_env:write([a2, k5, k9], v9, service1)),
    Msg = pop_msg(),
    ?assertEqual({ok, ?FILE_CONTENT([
        {a1, ?APP_CONFIG_1},
        {a2, [
            {k4, v4},
            {k5, [{k9, v9} | ?VALUE_5]}
        ]}
    ])}, Msg).


write_should_replace_value() ->
    ?assertEqual(ok, onepanel_env:write([a1], [{k9, v9}], service1)),
    ?assertEqual({ok, ?FILE_CONTENT([
        {a1, [{k9, v9}]},
        {a2, ?APP_CONFIG_2}
    ])}, pop_msg()),
    ?assertEqual(ok, onepanel_env:write([a1, k1], v9, service1)),
    ?assertEqual({ok, ?FILE_CONTENT([
        {a1, [{k1, v9}, {k2, v2}, {k3, v3}, {k4, v4}]},
        {a2, ?APP_CONFIG_2}
    ])}, pop_msg()),
    ?assertEqual(ok, onepanel_env:write([a2, k5], v9, service1)),
    ?assertEqual({ok, ?FILE_CONTENT([
        {a1, ?APP_CONFIG_1},
        {a2, [
            {k4, v4},
            {k5, v9}
        ]}
    ])}, pop_msg()),
    ?assertEqual(ok, onepanel_env:write([a2, k5, k7], v9, service1)),
    ?assertEqual({ok, ?FILE_CONTENT([
        {a1, ?APP_CONFIG_1},
        {a2, [
            {k4, v4},
            {k5, [
                {k6, v6},
                {k7, v9}
            ]}
        ]}
    ])}, pop_msg()),
    ?assertEqual(ok, onepanel_env:write([a2, k5, k7, k8], v9, service1)),
    Msg = pop_msg(),
    ?assertEqual({ok, ?FILE_CONTENT([
        {a1, ?APP_CONFIG_1},
        {a2, [
            {k4, v4},
            {k5, [
                {k6, v6},
                {k7, [
                    {k8, v9}
                ]}
            ]}
        ]}
    ])}, Msg).


write_should_pass_errors() ->
    ?assertThrow(?ERR_FILE_ACCESS(<<"/nonexistent/p3">>, enoent),
        onepanel_env:write([a1, k1], v9, service3)).


rename_should_rename_key() ->
    ?assertEqual(true, onepanel_env:rename(service1, [a1, k2], [a1, k9])),
    Expected = {ok, ?FILE_CONTENT([
        {a1, [{k9, v2}, {k1, v1}, {k3, v3}, {k4, v4}]},
        {a2, ?APP_CONFIG_2}
    ])},
    Result = pop_msg(),
    ?assertEqual(Expected, Result).


rename_should_ignore_missing() ->
    ?assertEqual(false, onepanel_env:rename(service1, [a1, missing], [a1, k9])),
    % no write happens when there is no change
    Msg = pop_msg(),
    ?assertEqual(timeout, Msg).


read_effective_does_not_read_whole_config() ->
    ?assertError(badarg, onepanel_env:read_effective([], s1)),
    ?assertError(badarg, onepanel_env:read_effective([a1], s1)).


read_effective_follows_priority() ->
    % not overridden
    ?assertEqual({ok, v3}, onepanel_env:read_effective([a1, k3], service1)),
    ?assertEqual({ok, v4}, onepanel_env:read_effective([a2, k4], service1)),
    % set in custom 1
    ?assertEqual({ok, c4}, onepanel_env:read_effective([a1, k4], service1)),
    ?assertEqual({ok, c10}, onepanel_env:read_effective([a1, k10], service1)),

    % set in custom 2
    ?assertEqual({ok, d2}, onepanel_env:read_effective([a1, k2], service1)),

    % set in overlay - top priority
    ?assertEqual({ok, o1}, onepanel_env:read_effective([a1, k1], service1)).


%%%===================================================================
%%% Test fixtures
%%%===================================================================

start() ->
    meck:unload(),
    meck:new([file], [unstick, passthrough]),

    meck:expect(file, consult, fun(Path) ->
        case onepanel_utils:convert(filename:flatten(Path), list) of
            "p1" -> {ok, [?APP_CONFIGS]};
            "config.d/01-custom.config" -> {ok, [?CUSTOM_1]};
            "config.d/ignored.bad-suffix" -> {ok, [?IGNORED]};
            "config.d/10-graphana.config" -> {ok, [?CUSTOM_2]};
            "overlay.config" -> {ok, [?OVERLAY]};
            "syntax_error.config" -> {error, {3, erl_parse, ["syntax error before: ", "'.'"]}};
            "password_in_term.config" ->
                {error, {3, erl_parse, ["syntax error before: ", "\"" ?PASSWORD "\""]}};
            "password_in_cut_string.config" -> {error, {3, erl_scan, {string, $", ?PASSWORD_START}}};
            % as OTP 26 answers for a file saved as UTF-16
            "utf16.config" -> {error, tokens};
            Path -> meck:passthrough([Path])
        end
    end),

    meck:expect(file, list_dir, fun
        ("config.d") -> {ok, ["10-graphana.config", "01-custom.config", "ignored.bad-suffix"]};
        ("config.d/") -> {ok, ["10-graphana.config", "01-custom.config", "ignored.bad-suffix"]};
        (Path) -> error({unexpected_dir, Path})
    end),

    meck:expect(file, write_file, fun
        ("p1", Content) ->
            self() ! {ok, lists:flatten(Content)},
            ok;
        (Path, Content) ->
            meck:passthrough([Path, Content])
    end),


    meck:expect(onepanel_env, get, fun
        (service1_app_config_file) -> "p1";
        (service1_generated_config_file) -> "p1";
        (service1_overlay_config_file) -> "overlay.config";
        (service1_custom_config_dir) -> "config.d";
        (service2_generated_config_file) -> "p1";
        (service3_generated_config_file) -> "/nonexistent/p3";
        (service4_legacy_config_file) -> "syntax_error.config";
        (service4_generated_config_file) -> "p1";
        (service5_legacy_config_file) -> "p1";
        (service5_generated_config_file) -> "p1";
        (Variable) -> meck:passthrough([Variable])
    end),

    ok.


stop(_) ->
    remove_msgs(),
    ?assert(meck:validate([file])),
    meck:unload().

%%%===================================================================
%%% Internal functions
%%%===================================================================

%%--------------------------------------------------------------------
%% @doc @equiv pop_msg(timer:seconds(5))
%% @end
%%--------------------------------------------------------------------
-spec pop_msg() -> Any :: term() | timeout.
pop_msg() ->
    pop_msg(timer:seconds(1)).


%%--------------------------------------------------------------------
%% @doc Returns first message from process message queue.
%% @end
%%--------------------------------------------------------------------
-spec pop_msg(timeout()) -> Any :: term() | timeout.
pop_msg(Timeout) ->
    receive
        Any -> Any
    after
        Timeout -> timeout
    end.


%%--------------------------------------------------------------------
%% @doc Removes all message from process message queue.
%% @end
%%--------------------------------------------------------------------
-spec remove_msgs() -> ok.
remove_msgs() ->
    case pop_msg(0) of
        timeout -> ok;
        _ -> pop_msg(0)
    end.


%%--------------------------------------------------------------------
%% @doc Returns what Fun throws.
%% @end
%%--------------------------------------------------------------------
-spec thrown(fun(() -> term())) -> term().
thrown(Fun) ->
    try Fun() of
        Result -> {nothing_thrown, Result}
    catch throw:Thrown ->
        Thrown
    end.


%%--------------------------------------------------------------------
%% @doc Sends each line that onedata_logger writes to this process,
%% for logged/0.
%% @end
%%--------------------------------------------------------------------
-spec capture_logs() -> ok.
capture_logs() ->
    meck:new(onedata_logger, [passthrough, no_link]),
    meck:expect(onedata_logger, should_log, fun(_Loglevel) -> true end),
    meck:expect(onedata_logger, log, fun(_Loglevel, _Metadata, Log) ->
        self() ! {logged, lists:flatten(Log)},
        ok
    end).


%%--------------------------------------------------------------------
%% @doc Returns the first line captured by capture_logs/0, or "" when there is
%% none.
%% @end
%%--------------------------------------------------------------------
-spec logged() -> string().
logged() ->
    receive {logged, Log} -> Log after 0 -> "" end.

-endif.