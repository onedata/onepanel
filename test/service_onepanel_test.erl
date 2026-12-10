%%%--------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%--------------------------------------------------------------------
%%% @doc
%%% Unit tests for service_onepanel module.
%%% @end
%%%--------------------------------------------------------------------
-module(service_onepanel_test).
-author("Bartosz Walkowicz").

-ifdef(TEST).

-include("modules/errors.hrl").
-include_lib("ctool/include/onedata.hrl").
-include_lib("eunit/include/eunit.hrl").

-define(ADDRESS, <<"node.example.com">>).


known_cluster_type_is_read_test() ->
    ?assertEqual(?ONEZONE, service_onepanel:cluster_type_from_json(?ADDRESS, <<"onezone">>)),
    ?assertEqual(
        ?ONEPROVIDER, service_onepanel:cluster_type_from_json(?ADDRESS, <<"oneprovider">>)
    ).


unknown_cluster_type_is_an_internal_server_error_test() ->
    % nodeNotCompatible would fail to encode a cluster type outside its enum
    ?assertThrow(
        ?ERR_INTERNAL_SERVER_ERROR(_),
        service_onepanel:cluster_type_from_json(?ADDRESS, <<"onecluster">>)
    ).

-endif.
