%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Builds a request body that the body spec of a REST route accepts, for the
%%% unit tests of the REST API layer that test something else than the body.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_test_bodies).
-author("Bartosz Walkowicz").

-export([valid/1]).

%% The key given to an entry of an object that takes any keys.
-define(ANY_KEY, <<"anyKey">>).


%%%===================================================================
%%% API
%%%===================================================================


%%--------------------------------------------------------------------
%% @doc
%% Returns a body that the spec accepts: every field present, the first
%% alternative wherever the spec has several.
%% @end
%%--------------------------------------------------------------------
-spec valid(onepanel_parser:object_spec()) -> json_utils:json_map().
valid(BodySpec) ->
    value(BodySpec).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
-spec value(onepanel_parser:multi_spec()) -> json_utils:json_term().
value(integer) ->
    7;

value(float) ->
    1.5;

value(string) ->
    <<"text">>;

value(binary) ->
    <<"text">>;

value(atom) ->
    <<"text">>;

value(boolean) ->
    true;

value(ip4) ->
    <<"10.0.0.1">>;

value({equal, Value}) ->
    as_in_json(Value);

value({enum, _Type, [Value | _]}) ->
    as_in_json(Value);

value([ElementSpec]) ->
    [value(ElementSpec)];

value({subclasses, {Discriminator, SpecsByValue}}) ->
    [{Value, SubclassSpec} | _] = maps:to_list(SpecsByValue),
    Object = value(maps:remove(Discriminator, SubclassSpec)),
    Object#{onepanel_utils:convert(Discriminator, binary) => Value};

value(ObjectSpec) when is_map(ObjectSpec) ->
    maps:from_list([{json_key(Key), value(value_spec(FieldSpec))}
        || {Key, FieldSpec} <- maps:to_list(ObjectSpec)]).


%% @private
json_key('_') -> ?ANY_KEY;
json_key(Key) -> onepanel_utils:convert(Key, binary).


%% @private
value_spec({ValueSpec, optional}) -> ValueSpec;
value_spec({ValueSpec, {optional, _Default}}) -> ValueSpec;
value_spec({ValueSpec, required}) -> ValueSpec;
value_spec(ValueSpec) -> ValueSpec.


%% @private
as_in_json(Atom) when is_atom(Atom), not is_boolean(Atom) -> atom_to_binary(Atom, utf8);
as_in_json(Value) -> Value.
