%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Definitions shared by the unit tests of the REST API layer
%%% (see middleware_test_utils).
%%% @end
%%%-------------------------------------------------------------------
-ifndef(MIDDLEWARE_TEST_HRL).
-define(MIDDLEWARE_TEST_HRL, 1).

-include("authentication.hrl").
-include("http/rest.hrl").
-include("middleware/middleware.hrl").
-include_lib("ctool/include/errors.hrl").
-include_lib("ctool/include/http/codes.hrl").
-include_lib("ctool/include/privileges.hrl").
-include_lib("ctool/include/test/test_utils.hrl").

-define(REST_API_PREFIX, "/api/v3/onepanel").

-define(CLUSTER_TYPES, [oneprovider, onezone]).

%% A test that middleware_test_utils:in_each_cluster/1 runs, with its name for
%% the title.
-define(TEST(Name), {??Name, fun Name/0}).

-define(ROOT_CLIENT, #client{role = root, auth = aai:root_auth()}).
-define(GUEST_CLIENT, #client{role = guest}).
-define(PEER_CLIENT, #client{role = peer}).
-define(MEMBER_CLIENT(Privileges), #client{role = member, privileges = Privileges}).
-define(MEMBER, ?MEMBER_CLIENT([])).
-define(ADMIN, ?MEMBER_CLIENT([?CLUSTER_UPDATE])).

%% The user of middleware_test_utils:member/1 as Onezone knows it: its full
%% name differs from its username, so that one taken for the other shows.
-define(MEMBER_ID, <<"member1">>).
-define(MEMBER_FULL_NAME, <<"Mary Member">>).
-define(MEMBER_USERNAME, <<"mmember">>).
%% What the panel takes to Onezone for that member: to its REST API in a
%% Oneprovider, to its worker in a Onezone.
-define(REST_AUTH, {token, <<"access token of the member">>}).
-define(RPC_AUTH, {user, ?MEMBER_ID}).

-define(TASK_ID, <<"task1">>).
-define(TASK_STARTED, {ok, #rest_resp{
    code = ?HTTP_202_ACCEPTED,
    headers = #{<<"location">> => <<?REST_API_PREFIX, "/tasks/task1">>},
    body = #{<<"taskId">> => ?TASK_ID}
}}).

-endif.
