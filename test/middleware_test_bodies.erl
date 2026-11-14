%%%-------------------------------------------------------------------
%%% @author Bartosz Walkowicz
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Builds request bodies out of the body specs of the REST routes, for the
%%% unit tests of the REST API layer: a body that a spec accepts, and the same
%%% body broken in one place with the error that the sanitization must give.
%%% @end
%%%-------------------------------------------------------------------
-module(middleware_test_bodies).
-author("Bartosz Walkowicz").

-include("middleware_test.hrl").

-export([valid/1, valid_and_broken/1]).

-type broken() :: {Body :: term(), ExpError :: errors:error()}.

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
    [{Body, _BrokenBodies} | _] = valid_and_broken(BodySpec),
    Body.


%%--------------------------------------------------------------------
%% @doc
%% Returns the bodies that the spec accepts, one for each alternative of a
%% spec that has them (subclasses), each with the ways to break it: the body
%% broken in one place and the error expected for it.
%% @end
%%--------------------------------------------------------------------
-spec valid_and_broken(onepanel_parser:object_spec()) -> [{json_utils:json_map(), [broken()]}].
valid_and_broken(BodySpec) ->
    valid_and_broken(BodySpec, []).


%%%===================================================================
%%% Internal functions
%%%===================================================================


%% @private
%% Keys lead from the place to the root of the body, as the parser keeps them.
-spec valid_and_broken(onepanel_parser:multi_spec(), [term()]) -> [{term(), [broken()]}].
valid_and_broken(integer, Keys) ->
    leaf(7, <<"seven">>, ?ERR_BAD_VALUE_INTEGER(path(Keys)));

valid_and_broken(float, Keys) ->
    leaf(1.5, <<"high">>, ?ERR_BAD_VALUE_FLOAT(path(Keys)));

valid_and_broken(string, Keys) ->
    valid_and_broken(binary, Keys);

valid_and_broken(binary, Keys) ->
    leaf(<<"text">>, 7, ?ERR_BAD_VALUE_STRING(path(Keys)));

valid_and_broken(atom, Keys) ->
    leaf(<<"text">>, 7, ?ERR_BAD_VALUE_STRING(path(Keys)));

valid_and_broken(boolean, Keys) ->
    leaf(true, <<"maybe">>, ?ERR_BAD_VALUE_BOOLEAN(path(Keys)));

valid_and_broken(ip4, Keys) ->
    leaf(<<"10.0.0.1">>, <<"text">>, ?ERR_BAD_VALUE_IPV4_ADDRESS(path(Keys)));

valid_and_broken({equal, Value}, Keys) ->
    leaf(
        as_in_json(Value),
        not_allowed(onepanel_utils:get_type(Value)),
        ?ERR_BAD_VALUE_NOT_ALLOWED(path(Keys), [Value])
    );

valid_and_broken({enum, Type, AllowedValues}, Keys) ->
    leaf(
        as_in_json(hd(AllowedValues)),
        not_allowed(Type),
        ?ERR_BAD_VALUE_NOT_ALLOWED(path(Keys), AllowedValues)
    );

valid_and_broken([ElementSpec], Keys) ->
    [{Element, BrokenElements} | _] = valid_and_broken(ElementSpec, [1 | Keys]),
    % for a list of these types the parser reports the list, not its element
    ErrorOfList = case ElementSpec of
        atom -> ?ERR_BAD_VALUE_LIST_OF_STRINGS(path(Keys));
        string -> ?ERR_BAD_VALUE_LIST_OF_STRINGS(path(Keys));
        binary -> ?ERR_BAD_VALUE_LIST_OF_STRINGS(path(Keys));
        ip4 -> ?ERR_BAD_VALUE_LIST_OF_IPV4_ADDRESSES(path(Keys));
        _ -> undefined
    end,
    BrokenLists = [{[BrokenElement], utils:ensure_defined(ErrorOfList, ErrorOfElement)}
        || {BrokenElement, ErrorOfElement} <- BrokenElements],
    NotAList = {7, utils:ensure_defined(ErrorOfList, ?ERR_BAD_DATA(path(Keys), undefined))},
    [{[Element], BrokenLists ++ [NotAList]}];

valid_and_broken({subclasses, {Discriminator, SpecsByValue}}, Keys) ->
    DiscriminatorKey = onepanel_utils:convert(Discriminator, binary),
    DiscriminatorPath = path([DiscriminatorKey | Keys]),
    lists:map(fun({Value, SubclassSpec}) ->
        ObjectSpec = maps:remove(Discriminator, SubclassSpec),
        [{Object, BrokenObjects} | _] = valid_and_broken(ObjectSpec, Keys),
        Subclass = Object#{DiscriminatorKey => Value},
        {Subclass, [{BrokenObject#{DiscriminatorKey => Value}, Error}
            || {BrokenObject, Error} <- BrokenObjects] ++ [
            {Object, ?ERR_MISSING_REQUIRED_VALUE(DiscriminatorPath)},
            {Object#{DiscriminatorKey => <<"unknownSubclass">>},
                ?ERR_BAD_VALUE_NOT_ALLOWED(DiscriminatorPath, maps:keys(SpecsByValue))}
        ]}
    end, maps:to_list(SpecsByValue));

valid_and_broken(ObjectSpec, Keys) when is_map(ObjectSpec) ->
    Fields = lists:map(fun
        ({'_', FieldSpec}) ->
            {_Presence, ValueSpec} = presence(FieldSpec),
            {?ANY_KEY, optional, valid_and_broken(ValueSpec, [?ANY_KEY | Keys]), undefined};
        ({Key, FieldSpec}) ->
            {Presence, ValueSpec} = presence(FieldSpec),
            JsonKey = onepanel_utils:convert(Key, binary),
            {JsonKey, Presence, valid_and_broken(ValueSpec, [Key | Keys]), path([Key | Keys])}
    end, maps:to_list(ObjectSpec)),

    % the object of the first alternative of every field ...
    Object = maps:from_list([{Key, Value} || {Key, _, [{Value, _} | _], _} <- Fields]),
    BrokenObjects = lists:flatmap(fun({Key, Presence, [{_Value, BrokenValues} | _], Path}) ->
        [{maps:remove(Key, Object), ?ERR_MISSING_REQUIRED_VALUE(Path)} || Presence == required]
        ++ [{Object#{Key => BrokenValue}, Error} || {BrokenValue, Error} <- BrokenValues]
    end, Fields),

    % ... and one more for each further alternative of a field
    FurtherAlternatives = [
        {Object#{Key => Value},
            [{Object#{Key => BrokenValue}, Error} || {BrokenValue, Error} <- BrokenValues]}
        || {Key, _, [_ | Alternatives], _} <- Fields, {Value, BrokenValues} <- Alternatives
    ],

    [{Object, BrokenObjects} | FurtherAlternatives].


%% @private
leaf(Valid, Broken, ExpError) ->
    [{Valid, [{Broken, ExpError}]}].


%% @private
presence({ValueSpec, optional}) -> {optional, ValueSpec};
presence({ValueSpec, {optional, _Default}}) -> {optional, ValueSpec};
presence({ValueSpec, required}) -> {required, ValueSpec};
presence(ValueSpec) -> {required, ValueSpec}.


%% @private
%% The key of a place as errors give it: from the root, joined with dots.
path(KeysBottomUp) ->
    onepanel_utils:join(lists:reverse(KeysBottomUp), <<".">>).


%% @private
as_in_json(Atom) when is_atom(Atom), not is_boolean(Atom) -> atom_to_binary(Atom, utf8);
as_in_json(Value) -> Value.


%% @private
%% A value of the type that no spec lists among the allowed ones.
not_allowed(integer) -> 987654321;
not_allowed(float) -> 98765.4321;
not_allowed(_) -> <<"notAllowedValue">>.
