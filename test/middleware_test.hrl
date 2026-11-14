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

-define(ROOT_CLIENT, #client{role = root, auth = aai:root_auth()}).
-define(GUEST_CLIENT, #client{role = guest}).
-define(PEER_CLIENT, #client{role = peer}).
-define(MEMBER_CLIENT(Privileges), #client{role = member, privileges = Privileges}).

-endif.
