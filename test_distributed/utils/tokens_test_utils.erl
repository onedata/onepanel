%%%--------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2024 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc
%%% This module contains utility generic functions tests.
%%% @end
%%%--------------------------------------------------------------------
-module(tokens_test_utils).
-author("Bartosz Walkowicz").

-include("panel_test_rest.hrl").


%% API
-export([
    create_access_token/1,
    create_access_token/2,
    create_provider_registration_token/1
]).

% Time caveat is required in temporary tokens
-define(DEFAULT_TEMP_CAVEAT_TTL, 360000).


%%%===================================================================
%%% API
%%%===================================================================


-spec create_access_token(od_user:id()) -> tokens:serialized().
create_access_token(UserId) ->
    create_access_token(UserId, []).


%% @doc The token carries the caveats besides the time caveat.
-spec create_access_token(od_user:id(), [caveats:caveat()]) -> tokens:serialized().
create_access_token(UserId, Caveats) ->
    Now = ozw_test_rpc:timestamp_seconds(),

    Token = ozw_test_rpc:create_user_temporary_token(?USER(UserId), UserId, #{
        <<"type">> => ?ACCESS_TOKEN,
        <<"caveats">> => [#cv_time{valid_until = Now + ?DEFAULT_TEMP_CAVEAT_TTL} | Caveats]
    }),
    {ok, SerializedToken} = tokens:serialize(Token),
    SerializedToken.


-spec create_provider_registration_token(od_user:id()) -> tokens:serialized().
create_provider_registration_token(AdminUserId) ->
    Now = ozw_test_rpc:timestamp_seconds(),

    Token = ozw_test_rpc:create_user_temporary_token(?USER(AdminUserId), AdminUserId, #{
        <<"type">> => ?INVITE_TOKEN(?REGISTER_ONEPROVIDER, AdminUserId),
        <<"caveats">> => [#cv_time{valid_until = Now + ?DEFAULT_TEMP_CAVEAT_TTL}]
    }),
    {ok, SerializedToken} = tokens:serialize(Token),
    SerializedToken.
