%%%--------------------------------------------------------------------
%%% @author Krzysztof Trzepla
%%% @copyright (C) 2016 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc This header contains errors definitions and utility macros.
%%% @end
%%%--------------------------------------------------------------------
-ifndef(ONEPANEL_ERRORS_HRL).
-define(ONEPANEL_ERRORS_HRL, 1).

-include_lib("ctool/include/errors.hrl").

-record(exception, {
    % 'throw' is usually treated as intentional flow control
    % and not wrapped in this record
    type :: error | exit | throw,
    value :: term(),
    stacktrace = [] :: list()
}).

%% Errors for internal onepanel use. Do not have a REST translator
-define(ONP_ERR_ALREADY_EXISTS, {error, already_exists}).
-define(ONP_ERR_DOC_NOT_FOUND, {error, not_found}).
-define(ONP_ERR_UNKNOWN_TYPE(Value), {error, {unknown_type, Value}}).

% The fileAccess error of a failed operation on Path, with its path as a
% binary and its context built where it is raised.
-define(FILE_ACCESS_ERROR(Path, Reason), onepanel_utils:file_access_error(?err_ctx(), Path, Reason)).


-endif.
