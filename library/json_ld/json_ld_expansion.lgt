%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%  Licensed under the Apache License, Version 2.0 (the "License");
%  you may not use this file except in compliance with the License.
%  You may obtain a copy of the License at
%
%      http://www.apache.org/licenses/LICENSE-2.0
%
%  Unless required by applicable law or agreed to in writing, software
%  distributed under the License is distributed on an "AS IS" BASIS,
%  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%  See the License for the specific language governing permissions and
%  limitations under the License.
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(json_ld_expansion,
	imports(options)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internal JSON-LD 1.1 expansion algorithm. Not part of the public API of the ``json_ld`` library.'
	]).

	:- uses(json_ld_utils, [
		throw_json_ld_error/2, is_keyword/1, is_framing_keyword/1, is_object/1, is_string/1,
		is_array/1, is_scalar/1, ensure_array/2, lookup_pair_value/3, set_pair_value/4, delete_pair/3, lookup_object_value/3,
		is_absolute_iri/1, lowercase_ascii/2, sort_pairs_by_key/2
	]).

	:- uses(json_ld_contexts, [
		initial_context/2, process_context/9, expand_iri/5, lookup_term_definition/3, term_definition_field/3,
		context_default_language/2, context_default_direction/2, context_previous/2
	]).

	:- uses(list, [
		append/3, last/2, member/2, memberchk/2, valid/1 as is_list/1
	]).

	:- public(expand_document/4).
	:- mode(expand_document(+term, +term, -list, +list), one_or_error).
	:- info(expand_document/4, [
		comment is 'Expands a document given its base IRI (``none`` if there is none) and the processing options. Context processing can also raise the exceptions documented for ``json_ld_contexts::process_context/9``.',
		argnames is ['Document', 'Base', 'Expanded', 'Options'],
		exceptions is [
			'A property in a reverse property map expands to the keyword ``ExpandedProperty``' - domain_error(json_ld_invalid_reverse_property_map, 'ExpandedProperty'),
			'Two keys expand to the same keyword ``ExpandedProperty`` where only one occurrence is allowed' - domain_error(json_ld_colliding_keywords, 'ExpandedProperty'),
			'The ``@id`` value is not a string or an allowed frame identifier' - domain_error(json_ld_invalid_id_value, 'IdValue'),
			'The ``@type`` value is not a string, an array of strings, or an allowed frame type' - domain_error(json_ld_invalid_type_value, 'TypeValue'),
			'The expansion of the ``@included`` value ``IncludedValue`` contains an item that is not a node object' - domain_error(json_ld_invalid_included_value, 'IncludedValue'),
			'The ``@value`` entry is not a scalar or an allowed JSON or frame value' - domain_error(json_ld_invalid_value_object_value, 'Value'),
			'The ``@language`` value is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_string, 'Language'),
			'The ``@direction`` value is not ``ltr``, ``rtl``, or an allowed frame value' - domain_error(json_ld_invalid_base_direction, 'Direction'),
			'The ``@index`` value is not a string' - domain_error(json_ld_invalid_index_value, 'Index'),
			'The ``@reverse`` value is not an object' - domain_error(json_ld_invalid_reverse_value, 'ReverseValue'),
			'An item ``Item`` of a reverse property is a value object or a list object' - domain_error(json_ld_invalid_reverse_property_value, 'Item'),
			'An item ``Item`` of a language map is neither a string nor null' - domain_error(json_ld_invalid_language_map_value, 'Item'),
			'An ``@nest`` item ``Nested`` is not an object or contains a key that expands to ``@value``' - domain_error(json_ld_nest_value, 'Nested'),
			'A value object contains disallowed or incompatible entries' - domain_error(json_ld_invalid_value_object, 'ValueObject'),
			'The expanded types of a value object do not specify a single valid datatype' - domain_error(json_ld_invalid_typed_value, 'Types'),
			'A value with a language or direction is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_value, 'Value'),
			'A set or list object contains an unexpected property' - domain_error(json_ld_invalid_set_or_list_object, 'SetOrListObject'),
			'No loader is configured or the loader fails to load the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, 'URL'),
			'The loader throws ``Error`` while loading the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, error('URL', 'Error'))
		]
	]).

	:- public(expand_document/5).
	:- mode(expand_document(+term, +term, -list, -term, +list), one_or_error).
	:- info(expand_document/5, [
		comment is 'Expands a document and returns the active contexts before and after processing the outer object local context, or ``none`` for a document without an outer object. Context processing can also raise the exceptions documented for ``json_ld_contexts::process_context/9``.',
		argnames is ['Document', 'Base', 'Expanded', 'LocalContexts', 'Options'],
		exceptions is [
			'A property in a reverse property map expands to the keyword ``ExpandedProperty``' - domain_error(json_ld_invalid_reverse_property_map, 'ExpandedProperty'),
			'Two keys expand to the same keyword ``ExpandedProperty`` where only one occurrence is allowed' - domain_error(json_ld_colliding_keywords, 'ExpandedProperty'),
			'The ``@id`` value is not a string or an allowed frame identifier' - domain_error(json_ld_invalid_id_value, 'IdValue'),
			'The ``@type`` value is not a string, an array of strings, or an allowed frame type' - domain_error(json_ld_invalid_type_value, 'TypeValue'),
			'The expansion of the ``@included`` value ``IncludedValue`` contains an item that is not a node object' - domain_error(json_ld_invalid_included_value, 'IncludedValue'),
			'The ``@value`` entry is not a scalar or an allowed JSON or frame value' - domain_error(json_ld_invalid_value_object_value, 'Value'),
			'The ``@language`` value is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_string, 'Language'),
			'The ``@direction`` value is not ``ltr``, ``rtl``, or an allowed frame value' - domain_error(json_ld_invalid_base_direction, 'Direction'),
			'The ``@index`` value is not a string' - domain_error(json_ld_invalid_index_value, 'Index'),
			'The ``@reverse`` value is not an object' - domain_error(json_ld_invalid_reverse_value, 'ReverseValue'),
			'An item ``Item`` of a reverse property is a value object or a list object' - domain_error(json_ld_invalid_reverse_property_value, 'Item'),
			'An item ``Item`` of a language map is neither a string nor null' - domain_error(json_ld_invalid_language_map_value, 'Item'),
			'An ``@nest`` item ``Nested`` is not an object or contains a key that expands to ``@value``' - domain_error(json_ld_nest_value, 'Nested'),
			'A value object contains disallowed or incompatible entries' - domain_error(json_ld_invalid_value_object, 'ValueObject'),
			'The expanded types of a value object do not specify a single valid datatype' - domain_error(json_ld_invalid_typed_value, 'Types'),
			'A value with a language or direction is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_value, 'Value'),
			'A set or list object contains an unexpected property' - domain_error(json_ld_invalid_set_or_list_object, 'SetOrListObject'),
			'No loader is configured or the loader fails to load the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, 'URL'),
			'The loader throws ``Error`` while loading the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, error('URL', 'Error'))
		]
	]).

	:- public(expand_element/7).
	:- mode(expand_element(+compound, +term, +term, +term, +atom, -term, +list), one_or_error).
	:- info(expand_element/7, [
		comment is 'Expansion algorithm. The arguments are the active context, the active property, the element, the base URL, the from map flag, the result (``json_literal(null)`` if the element is dropped), and the options. Context processing can also raise the exceptions documented for ``json_ld_contexts::process_context/9``.',
		argnames is ['Active', 'Property', 'Element', 'Base', 'FromMap', 'Result', 'Options'],
		exceptions is [
			'A property in a reverse property map expands to the keyword ``ExpandedProperty``' - domain_error(json_ld_invalid_reverse_property_map, 'ExpandedProperty'),
			'Two keys expand to the same keyword ``ExpandedProperty`` where only one occurrence is allowed' - domain_error(json_ld_colliding_keywords, 'ExpandedProperty'),
			'The ``@id`` value is not a string or an allowed frame identifier' - domain_error(json_ld_invalid_id_value, 'IdValue'),
			'The ``@type`` value is not a string, an array of strings, or an allowed frame type' - domain_error(json_ld_invalid_type_value, 'TypeValue'),
			'The expansion of the ``@included`` value ``IncludedValue`` contains an item that is not a node object' - domain_error(json_ld_invalid_included_value, 'IncludedValue'),
			'The ``@value`` entry is not a scalar or an allowed JSON or frame value' - domain_error(json_ld_invalid_value_object_value, 'Value'),
			'The ``@language`` value is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_string, 'Language'),
			'The ``@direction`` value is not ``ltr``, ``rtl``, or an allowed frame value' - domain_error(json_ld_invalid_base_direction, 'Direction'),
			'The ``@index`` value is not a string' - domain_error(json_ld_invalid_index_value, 'Index'),
			'The ``@reverse`` value is not an object' - domain_error(json_ld_invalid_reverse_value, 'ReverseValue'),
			'An item ``Item`` of a reverse property is a value object or a list object' - domain_error(json_ld_invalid_reverse_property_value, 'Item'),
			'An item ``Item`` of a language map is neither a string nor null' - domain_error(json_ld_invalid_language_map_value, 'Item'),
			'An ``@nest`` item ``Nested`` is not an object or contains a key that expands to ``@value``' - domain_error(json_ld_nest_value, 'Nested'),
			'A value object contains disallowed or incompatible entries' - domain_error(json_ld_invalid_value_object, 'ValueObject'),
			'The expanded types of a value object do not specify a single valid datatype' - domain_error(json_ld_invalid_typed_value, 'Types'),
			'A value with a language or direction is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_value, 'Value'),
			'A set or list object contains an unexpected property' - domain_error(json_ld_invalid_set_or_list_object, 'SetOrListObject'),
			'No loader is configured or the loader fails to load the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, 'URL'),
			'The loader throws ``Error`` while loading the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, error('URL', 'Error'))
		]
	]).

	expand_document(Input, Base, Expanded, Options) :-
		expand_document(Input, Base, Expanded, _, Options).

	expand_document(Input, Base, Expanded, LocalContexts, Options) :-
		initial_context(Base, Initial),
		(	^^option(expand_context(ExpandContext), Options, expand_context(none)),
			ExpandContext \== none ->
			(	is_object(ExpandContext),
				lookup_object_value('@context', ExpandContext, ContextValue) ->
				true
			;	ContextValue = ExpandContext
			),
			process_context(Initial, ContextValue, Base, [], false, true, false, Active0, Options)
		;	Active0 = Initial
		),
		(	^^option(context_url(ContextURL), Options, context_url(none)),
			ContextURL \== none ->
			process_context(Active0, ContextURL, Base, [], false, true, false, Active, Options)
		;	Active = Active0
		),
		(	is_object(Input) ->
			expand_object(Input, Active, none, none, Base, false, Result0, Before, After, Options),
			LocalContexts = local_contexts(Before, After)
		;	expand_element(Active, none, Input, Base, false, Result0, Options),
			LocalContexts = none
		),
		(	is_object(Result0),
			Result0 = json_object([Key-Graph]),
			Key == '@graph' ->
			Result1 = Graph
		;	Result1 = Result0
		),
		(	Result1 == json_literal(null) ->
			Expanded = []
		;	ensure_array(Result1, Expanded)
		).

	expand_element(_, _, json_literal(null), _, _, json_literal(null), _) :-
		!.
	expand_element(Active, Property, Element, Base, FromMap, Result, Options0) :-
		(	Property == '@default' ->
			Options = [frame_expansion(false)| Options0]
		;	Options = Options0
		),
		(	Property \== none,
			lookup_term_definition(Active, Property, Definition),
			term_definition_field(context, Definition, scoped(PropertyContext, PropertyBase)) ->
			PropertyScoped = scoped(PropertyContext, PropertyBase)
		;	PropertyScoped = none
		),
		(	is_array(Element) ->
			expand_array(Element, Active, Property, PropertyScoped, Base, Result, Options)
		;	is_object(Element) ->
			expand_object(Element, Active, Property, PropertyScoped, Base, FromMap, Result, _, _, Options)
		;	(	Property == none
			;	Property == '@graph'
			) ->
			Result = json_literal(null)
		;	apply_scoped(PropertyScoped, Active, Active1, Options),
			expand_value(Active1, Property, Element, Result)
		).

	apply_scoped(none, Active, Active, _).
	apply_scoped(scoped(Context, Base), Active0, Active, Options) :-
		process_context(Active0, Context, Base, [], true, true, false, Active, Options).

	container_mapping_of(Active, Property, Container) :-
		(	Property \== none,
			lookup_term_definition(Active, Property, Definition) ->
			term_definition_field(container, Definition, Container)
		;	Container = []
		).

	expand_array(Items, Active, Property, PropertyScoped, Base, Result, Options) :-
		container_mapping_of(Active, Property, Container),
		(	member('@list', Container) ->
			List = true
		;	List = false
		),
		expand_items(Items, Active, Property, PropertyScoped, Base, List, Result, Options).

	expand_items([], _, _, _, _, _, [], _).
	expand_items([Item| Items], Active, Property, PropertyScoped, Base, List, Result, Options) :-
		expand_element(Active, Property, Item, Base, false, Expanded0, Options),
		(	List == true,
			is_array(Expanded0) ->
			Expanded = json_object(['@list'-Expanded0])
		;	Expanded = Expanded0
		),
		expand_items(Items, Active, Property, PropertyScoped, Base, List, Rest, Options),
		(	Expanded == json_literal(null) ->
			Result = Rest
		;	is_array(Expanded) ->
			append(Expanded, Rest, Result)
		;	Result = [Expanded| Rest]
		).

	% value expansion algorithm

	expand_value(Active, Property, Value, Result) :-
		(	Property \== none,
			lookup_term_definition(Active, Property, Definition) ->
			term_definition_field(type, Definition, TypeMapping)
		;	Definition = none,
			TypeMapping = none
		),
		(	TypeMapping == '@id',
			is_string(Value) ->
			expand_iri(Active, Value, true, false, IRI),
			Result = json_object(['@id'-IRI])
		;	TypeMapping == '@vocab',
			is_string(Value) ->
			expand_iri(Active, Value, true, true, IRI),
			Result = json_object(['@id'-IRI])
		;	(	TypeMapping \== none,
				TypeMapping \== '@id',
				TypeMapping \== '@vocab',
				TypeMapping \== '@none' ->
				Pairs = ['@value'-Value, '@type'-TypeMapping]
			;	is_string(Value) ->
				value_language(Active, Definition, Language),
				value_direction(Active, Definition, Direction),
				language_pairs(Language, Direction, Extra),
				Pairs = ['@value'-Value| Extra]
			;	Pairs = ['@value'-Value]
			),
			Result = json_object(Pairs)
		).

	value_language(Active, Definition, Language) :-
		(	Definition \== none,
			term_definition_field(language, Definition, value(Value)) ->
			(	Value == json_literal(null) ->
				Language = none
			;	Language = Value
			)
		;	context_default_language(Active, Language)
		).

	value_direction(Active, Definition, Direction) :-
		(	Definition \== none,
			term_definition_field(direction, Definition, value(Value)) ->
			(	Value == json_literal(null) ->
				Direction = none
			;	Direction = Value
			)
		;	context_default_direction(Active, Direction)
		).

	language_pairs(Language, Direction, Pairs) :-
		(	Language \== none ->
			Pairs0 = ['@language'-Language| Tail]
		;	Pairs0 = Tail
		),
		(	Direction \== none ->
			Tail = ['@direction'-Direction]
		;	Tail = []
		),
		Pairs = Pairs0.

	% object expansion

	expand_object(Element, Active0, Property, PropertyScoped, Base, FromMap, Result, Active2, Active3, Options) :-
		Element = json_object(Pairs),
		% revert to the previous context if not propagated
		(	context_previous(Active0, Previous),
			Previous \== none,
			FromMap \== true,
			\+ expands_to_value(Pairs, Active0),
			\+ single_id_entry(Pairs, Active0) ->
			Active1 = Previous
		;	Active1 = Active0
		),
		apply_scoped(PropertyScoped, Active1, Active2, Options),
		(	lookup_pair_value('@context', Pairs, LocalContext) ->
			process_context(Active2, LocalContext, Base, [], false, true, false, Active3, Options)
		;	Active3 = Active2
		),
		TypeScoped = Active3,
		type_keys(Pairs, Active3, TypeKeys),
		apply_type_scoped(TypeKeys, TypeScoped, Active3, Active4, Base, Options),
		input_type(TypeKeys, Active4, InputType),
		Environment = expansion_environment(Active4, TypeScoped, InputType, Property, Base, Options),
		ordered_pairs(Pairs, OrderedPairs, Options),
		expand_pairs(OrderedPairs, Environment, [], [], Res1, Nests1),
		expand_nests(Nests1, Pairs, Environment, Res1, Res2),
		finish_object(Res2, Property, Result, Options).

	ordered_pairs(Pairs, Ordered, Options) :-
		(	^^option(ordered(true), Options) ->
			sort_pairs_by_key(Pairs, Ordered)
		;	Ordered = Pairs
		).

	expands_to_value(Pairs, Active) :-
		member(Key-_, Pairs),
		atom(Key),
		expand_iri(Active, Key, false, true, '@value'),
		!.

	single_id_entry([Key-_], Active) :-
		atom(Key),
		expand_iri(Active, Key, false, true, '@id').

	type_keys(Pairs, Active, TypeKeys) :-
		sort_pairs_by_key(Pairs, Sorted),
		type_keys_(Sorted, Active, TypeKeys).

	type_keys_([], _, []).
	type_keys_([Key-Value| Pairs], Active, TypeKeys) :-
		(	atom(Key),
			expand_iri(Active, Key, false, true, '@type') ->
			TypeKeys = [Value| TypeKeys1]
		;	TypeKeys = TypeKeys1
		),
		type_keys_(Pairs, Active, TypeKeys1).

	apply_type_scoped(TypeKeys, TypeScoped, Active0, Active, Base, Options) :-
		collect_type_terms(TypeKeys, Terms0),
		list::sort(Terms0, Terms),
		apply_type_terms(Terms, TypeScoped, Active0, Active, Base, Options).

	collect_type_terms([], []).
	collect_type_terms([Value| Values], Terms) :-
		ensure_array(Value, Items),
		string_items(Items, Terms0),
		collect_type_terms(Values, Terms1),
		append(Terms0, Terms1, Terms).

	string_items([], []).
	string_items([Item| Items], Strings) :-
		(	is_string(Item) ->
			Strings = [Item| Strings1]
		;	Strings = Strings1
		),
		string_items(Items, Strings1).

	apply_type_terms([], _, Active, Active, _, _).
	apply_type_terms([Term| Terms], TypeScoped, Active0, Active, Base, Options) :-
		(	lookup_term_definition(TypeScoped, Term, Definition),
			term_definition_field(context, Definition, scoped(Context, ContextBase)) ->
			process_context(Active0, Context, ContextBase, [], false, false, false, Active1, Options)
		;	Active1 = Active0
		),
		apply_type_terms(Terms, TypeScoped, Active1, Active, Base, Options).

	input_type([], _, none) :-
		!.
	input_type([Value| _], Active, InputType) :-
		ensure_array(Value, Items),
		string_items(Items, Strings),
		(	Strings == [] ->
			InputType = none
		;	last(Strings, Last),
			expand_iri(Active, Last, false, true, InputType)
		).

	expand_pairs([], _, Res, Nests, Res, Nests).
	expand_pairs([Key-Value| Pairs], Environment, Res0, Nests0, Res, Nests) :-
		expand_pair(Key, Value, Environment, Res0, Nests0, Res1, Nests1),
		expand_pairs(Pairs, Environment, Res1, Nests1, Res, Nests).

	expand_pair('@context', _, _, Res, Nests, Res, Nests) :-
		!.
	expand_pair(Key, Value, Environment, Res0, Nests0, Res, Nests) :-
		Environment = expansion_environment(Active, _, _, _, _, _),
		expand_iri(Active, Key, false, true, ExpandedProperty),
		(	ExpandedProperty == json_literal(null) ->
			Res = Res0,
			Nests = Nests0
		;	\+ is_keyword(ExpandedProperty),
			\+ sub_atom(ExpandedProperty, _, _, _, ':') ->
			Res = Res0,
			Nests = Nests0
		;	is_keyword(ExpandedProperty) ->
			expand_keyword(ExpandedProperty, Key, Value, Environment, Res0, Nests0, Res, Nests)
		;	Nests = Nests0,
			expand_property(ExpandedProperty, Key, Value, Environment, Res0, Res)
		).

	% keywords

	expand_keyword(ExpandedProperty, Key, Value, Environment, Res0, Nests0, Res, Nests) :-
		Environment = expansion_environment(_, _, _, Property, _, Options),
		(	Property == '@reverse' ->
			throw_json_ld_error(invalid_reverse_property_map, ExpandedProperty)
		;	true
		),
		(	lookup_pair_value(ExpandedProperty, Res0, _),
			ExpandedProperty \== '@included',
			ExpandedProperty \== '@type',
			ExpandedProperty \== '@nest' ->
			throw_json_ld_error(colliding_keywords, ExpandedProperty)
		;	true
		),
		expand_keyword_(ExpandedProperty, Key, Value, Environment, Res0, Nests0, Res, Nests, Options).

	expand_keyword_('@id', _, Value, Environment, Res0, Nests, Res, Nests, Options) :-
		!,
		Environment = expansion_environment(Active, _, _, _, _, _),
		(	is_string(Value) ->
			expand_iri(Active, Value, true, false, Expanded)
		;	^^option(frame_expansion(true), Options, frame_expansion(false)),
			frame_id_value(Value, Active, Expanded) ->
			true
		;	throw_json_ld_error(invalid_id_value, Value)
		),
		set_pair_value('@id', Expanded, Res0, Res).
	expand_keyword_('@type', _, Value, Environment, Res0, Nests, Res, Nests, Options) :-
		!,
		Environment = expansion_environment(_, TypeScoped, _, _, _, _),
		(	type_values(Value, TypeScoped, Expanded0, Options) ->
			true
		;	throw_json_ld_error(invalid_type_value, Value)
		),
		(	lookup_pair_value('@type', Res0, Existing) ->
			ensure_array(Existing, ExistingArray),
			append(ExistingArray, Expanded0, Expanded)
		;	Expanded = Expanded0
		),
		set_pair_value('@type', Expanded, Res0, Res).
	expand_keyword_('@graph', _, Value, Environment, Res0, Nests, Res, Nests, _) :-
		!,
		Environment = expansion_environment(Active, _, _, _, Base, Options),
		expand_element(Active, '@graph', Value, Base, false, Expanded0, Options),
		null_to_array(Expanded0, Expanded),
		set_pair_value('@graph', Expanded, Res0, Res).
	expand_keyword_('@included', _, Value, Environment, Res0, Nests, Res, Nests, _) :-
		!,
		Environment = expansion_environment(Active, _, _, _, Base, Options),
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0' ->
			Res = Res0
		;	expand_element(Active, '@included', Value, Base, false, Expanded0, Options),
			null_to_array(Expanded0, Expanded1),
			(	included_nodes(Expanded1) ->
				true
			;	throw_json_ld_error(invalid_included_value, Value)
			),
			(	lookup_pair_value('@included', Res0, Existing) ->
				append(Existing, Expanded1, Expanded)
			;	Expanded = Expanded1
			),
			set_pair_value('@included', Expanded, Res0, Res)
		).
	expand_keyword_('@value', _, Value, Environment, Res0, Nests, Res, Nests, Options) :-
		!,
		Environment = expansion_environment(_, _, InputType, _, _, _),
		(	InputType == '@json' ->
			Expanded = Value
		;	( is_scalar(Value) ->
				Expanded = Value
			;	^^option(frame_expansion(true), Options, frame_expansion(false)),
				frame_value(Value) ->
				Expanded = Value
			;	throw_json_ld_error(invalid_value_object_value, Value)
			)
		),
		set_pair_value('@value', Expanded, Res0, Res).
	expand_keyword_('@language', _, Value, Environment, Res0, Nests, Res, Nests, Options) :-
		!,
		Environment = expansion_environment(_, _, _, _, _, _),
		(	is_string(Value) ->
			lowercase_ascii(Value, Expanded)
		;	^^option(frame_expansion(true), Options, frame_expansion(false)),
			frame_value(Value) ->
			Expanded = Value
		;	throw_json_ld_error(invalid_language_tagged_string, Value)
		),
		set_pair_value('@language', Expanded, Res0, Res).
	expand_keyword_('@direction', _, Value, _, Res0, Nests, Res, Nests, Options) :-
		!,
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0' ->
			Res = Res0
		;	( Value == ltr
			;	Value == rtl
			;	^^option(frame_expansion(true), Options, frame_expansion(false)),
				frame_value(Value)
			) ->
			set_pair_value('@direction', Value, Res0, Res)
		;	throw_json_ld_error(invalid_base_direction, Value)
		).
	expand_keyword_('@index', _, Value, _, Res0, Nests, Res, Nests, _) :-
		!,
		(	is_string(Value) ->
			set_pair_value('@index', Value, Res0, Res)
		;	throw_json_ld_error(invalid_index_value, Value)
		).
	expand_keyword_('@list', _, Value, Environment, Res0, Nests, Res, Nests, _) :-
		!,
		Environment = expansion_environment(Active, _, _, Property, Base, Options),
		(	( Property == none; Property == '@graph' ) ->
			Res = Res0
		;	expand_element(Active, Property, Value, Base, false, Expanded0, Options),
			null_to_array(Expanded0, Expanded),
			set_pair_value('@list', Expanded, Res0, Res)
		).
	expand_keyword_('@set', _, Value, Environment, Res0, Nests, Res, Nests, _) :-
		!,
		Environment = expansion_environment(Active, _, _, Property, Base, Options),
		expand_element(Active, Property, Value, Base, false, Expanded0, Options),
		null_to_array(Expanded0, Expanded),
		set_pair_value('@set', Expanded, Res0, Res).
	expand_keyword_('@reverse', _, Value, Environment, Res0, Nests, Res, Nests, _) :-
		!,
		Environment = expansion_environment(Active, _, _, _, Base, Options),
		(	is_object(Value) ->
			true
		;	throw_json_ld_error(invalid_reverse_value, Value)
		),
		expand_element(Active, '@reverse', Value, Base, false, Expanded, Options),
		Expanded = json_object(ExpandedPairs),
		(	lookup_pair_value('@reverse', ExpandedPairs, json_object(Forward)) ->
			add_properties(Forward, Res0, Res1)
		;	Res1 = Res0
		),
		delete_pair('@reverse', ExpandedPairs, Others),
		(	Others == [] ->
			Res = Res1
		;	(	lookup_pair_value('@reverse', Res1, json_object(ReversePairs0)) ->
				true
			;	ReversePairs0 = []
			),
			add_reverse_items(Others, ReversePairs0, ReversePairs),
			set_pair_value('@reverse', json_object(ReversePairs), Res1, Res)
		).
	expand_keyword_('@nest', Key, _, _, Res, Nests0, Res, Nests, Options) :-
		!,
		(	^^option(processing_mode(Mode), Options),
			Mode == '1.0' ->
			Nests = Nests0
		;	(	member(Key, Nests0) ->
				Nests = Nests0
			;	append(Nests0, [Key], Nests)
			)
		).
	expand_keyword_(ExpandedProperty, _, Value, Environment, Res0, Nests, Res, Nests, Options) :-
		is_framing_keyword(ExpandedProperty),
		^^option(frame_expansion(true), Options, frame_expansion(false)),
		!,
		Environment = expansion_environment(Active, _, _, _, Base, _),
		expand_element(Active, ExpandedProperty, Value, Base, false, Expanded0, Options),
		(	Expanded0 == json_literal(null) ->
			Res = Res0
		;	set_pair_value(ExpandedProperty, Expanded0, Res0, Res)
		).
	expand_keyword_(_, _, _, _, Res, Nests, Res, Nests, _).

	null_to_array(json_literal(null), []) :-
		!.
	null_to_array(Value, Array) :-
		ensure_array(Value, Array).

	included_nodes([]).
	included_nodes([Node| Nodes]) :-
		is_object(Node),
		Node = json_object(Pairs),
		\+ lookup_pair_value('@value', Pairs, _),
		\+ lookup_pair_value('@list', Pairs, _),
		\+ lookup_pair_value('@set', Pairs, _),
		included_nodes(Nodes).

	type_values(Value, TypeScoped, Expanded, Options) :-
		(	is_string(Value) ->
			expand_iri(TypeScoped, Value, true, true, IRI),
			Expanded = [IRI]
		;	is_array(Value) ->
			expand_type_items(Value, TypeScoped, Expanded, Options)
		;	^^option(frame_expansion(true), Options, frame_expansion(false)),
			frame_type_value(Value),
			expand_type_default(Value, TypeScoped, Expanded)
		).

	expand_type_items([], _, [], _).
	expand_type_items([Item| Items], TypeScoped, [IRI| IRIs], Options) :-
		(	is_string(Item) ->
			expand_iri(TypeScoped, Item, true, true, IRI)
		;	^^option(frame_expansion(true), Options, frame_expansion(false)),
			frame_type_value(Item),
			expand_type_default(Item, TypeScoped, IRI)
		),
		expand_type_items(Items, TypeScoped, IRIs, Options).

	expand_type_default(json_object([]), _, json_object([])) :-
		!.
	expand_type_default(json_object(['@default'-Default0]), TypeScoped, json_object(['@default'-Default])) :-
		ensure_array(Default0, Defaults0),
		expand_default_types(Defaults0, TypeScoped, Defaults),
		(	is_list(Default0) ->
			Default = Defaults
		;	Defaults = [Default]
		).

	expand_default_types([], _, []).
	expand_default_types([Type0| Types0], TypeScoped, [Type| Types]) :-
		expand_iri(TypeScoped, Type0, true, true, Type),
		expand_default_types(Types0, TypeScoped, Types).

	frame_type_value(json_object([])).
	frame_type_value(json_object(['@default'-_])).

	frame_value(json_object([])).
	frame_value(Value) :-
		is_array(Value),
		all_scalar_or_empty(Value).

	all_scalar_or_empty([]).
	all_scalar_or_empty([Item| Items]) :-
		(	is_scalar(Item)
		;	Item = json_object([])
		),
		!,
		all_scalar_or_empty(Items).

	frame_id_value(json_object([]), _, json_object([])).
	frame_id_value(Value, Active, Expanded) :-
		is_array(Value),
		frame_id_items(Value, Active, Expanded).

	frame_id_items([], _, []).
	frame_id_items([Item| Items], Active, [Expanded| Expandeds]) :-
		(	is_string(Item) ->
			expand_iri(Active, Item, true, false, Expanded)
		;	Item = json_object([]),
			Expanded = Item
		),
		frame_id_items(Items, Active, Expandeds).

	add_properties([], Res, Res).
	add_properties([Property-Values| Pairs], Res0, Res) :-
		ensure_array(Values, Array),
		add_values(Property, Array, Res0, Res1),
		add_properties(Pairs, Res1, Res).

	add_values(Key, Values, Res0, Res) :-
		(	lookup_pair_value(Key, Res0, Existing) ->
			ensure_array(Existing, ExistingArray),
			append(ExistingArray, Values, All),
			set_pair_value(Key, All, Res0, Res)
		;	set_pair_value(Key, Values, Res0, Res)
		).

	add_reverse_items([], Pairs, Pairs).
	add_reverse_items([Property-Values| Others], Pairs0, Pairs) :-
		ensure_array(Values, Items),
		check_reverse_items(Items),
		add_values(Property, Items, Pairs0, Pairs1),
		add_reverse_items(Others, Pairs1, Pairs).

	check_reverse_items([]).
	check_reverse_items([Item| Items]) :-
		(	is_object(Item),
			Item = json_object(Pairs),
			( lookup_pair_value('@value', Pairs, _); lookup_pair_value('@list', Pairs, _) ) ->
			throw_json_ld_error(invalid_reverse_property_value, Item)
		;	check_reverse_items(Items)
		).

	% properties

	expand_property(ExpandedProperty, Key, Value, Environment, Res0, Res) :-
		Environment = expansion_environment(Active, _, _, _, Base, Options),
		container_mapping_of(Active, Key, Container),
		(	lookup_term_definition(Active, Key, Definition) ->
			true
		;	Definition = none
		),
		(	Definition \== none,
			term_definition_field(type, Definition, '@json') ->
			Expanded0 = json_object(['@value'-Value, '@type'-'@json'])
		;	memberchk('@language', Container),
			is_object(Value) ->
			expand_language_map(Value, Environment, Definition, Expanded0)
		;	(	member('@index', Container)
			;	member('@type', Container)
			;	member('@id', Container)
			),
			is_object(Value) ->
			expand_index_map(Value, Key, Container, Definition, Environment, Expanded0)
		;	expand_element(Active, Key, Value, Base, false, Expanded0, Options)
		),
		(	Expanded0 == json_literal(null) ->
			Res = Res0
		;	wrap_expanded(Container, Expanded0, Expanded),
			(	Definition \== none,
				term_definition_field(reverse, Definition, true) ->
				(	lookup_pair_value('@reverse', Res0, json_object(ReversePairs0)) ->
					true
				;	ReversePairs0 = []
				),
				ensure_array(Expanded, Items),
				check_reverse_items(Items),
				add_values(ExpandedProperty, Items, ReversePairs0, ReversePairs),
				set_pair_value('@reverse', json_object(ReversePairs), Res0, Res)
			;	ensure_array(Expanded, Items),
				add_values(ExpandedProperty, Items, Res0, Res)
			)
		).

	wrap_expanded(Container, Expanded0, Expanded) :-
		(	memberchk('@list', Container),
			\+ list_object(Expanded0) ->
			ensure_array(Expanded0, Array),
			Expanded1 = json_object(['@list'-Array])
		;	Expanded1 = Expanded0
		),
		(	memberchk('@graph', Container),
			\+ member('@id', Container),
			\+ member('@index', Container) ->
			ensure_array(Expanded1, Items),
			graph_wrap(Items, Expanded)
		;	Expanded = Expanded1
		).

	list_object(Value) :-
		is_object(Value),
		Value = json_object(Pairs),
		lookup_pair_value('@list', Pairs, _).

	graph_wrap([], []).
	graph_wrap([Item| Items], [json_object(['@graph'-Array])| Wrapped]) :-
		ensure_array(Item, Array),
		graph_wrap(Items, Wrapped).

	expand_language_map(json_object(LanguagePairs0), Environment, Definition, Expanded) :-
		Environment = expansion_environment(Active, _, _, _, _, Options),
		value_direction(Active, Definition, Direction),
		ordered_pairs(LanguagePairs0, LanguagePairs, Options),
		language_items(LanguagePairs, Active, Direction, Expanded).

	language_items([], _, _, []).
	language_items([Language-Values| Pairs], Active, Direction, Expanded) :-
		ensure_array(Values, Items),
		language_objects(Items, Language, Active, Direction, Objects),
		language_items(Pairs, Active, Direction, Rest),
		append(Objects, Rest, Expanded).

	language_objects([], _, _, _, []).
	language_objects([Item| Items], Language, Active, Direction, Objects) :-
		(	Item == json_literal(null) ->
			Objects = Rest
		;	is_string(Item) ->
			(	( Language == '@none'; expand_iri(Active, Language, false, true, '@none') ) ->
				Extra0 = []
			;	lowercase_ascii(Language, Lowercase),
				Extra0 = ['@language'-Lowercase]
			),
			(	Direction \== none ->
				append(Extra0, ['@direction'-Direction], Extra)
			;	Extra = Extra0
			),
			Objects = [json_object(['@value'-Item| Extra])| Rest]
		;	throw_json_ld_error(invalid_language_map_value, Item)
		),
		language_objects(Items, Language, Active, Direction, Rest).

	expand_index_map(json_object(IndexPairs0), Key, Container, Definition, Environment, Expanded) :-
		Environment = expansion_environment(Active, _, _, _, Base, Options),
		(	Definition \== none,
			term_definition_field(index, Definition, value(IndexKey0)) ->
			IndexKey = IndexKey0
		;	IndexKey = '@index'
		),
		ordered_pairs(IndexPairs0, IndexPairs, Options),
		index_items(IndexPairs, Key, Container, IndexKey, Active, Base, Expanded, Options).

	index_items([], _, _, _, _, _, [], _).
	index_items([Index-IndexValue| Pairs], Key, Container, IndexKey, Active, Base, Expanded, Options) :-
		(	(	memberchk('@id', Container)
			;	memberchk('@type', Container)
			),
			context_previous(Active, Previous),
			Previous \== none ->
			MapContext0 = Previous
		;	MapContext0 = Active
		),
		(	memberchk('@type', Container),
			lookup_term_definition(MapContext0, Index, IndexDefinition),
			term_definition_field(context, IndexDefinition, scoped(IndexContext, IndexBase)) ->
			process_context(MapContext0, IndexContext, IndexBase, [], false, true, false, MapContext, Options)
		;	MapContext = MapContext0
		),
		expand_iri(MapContext, Index, false, true, ExpandedIndex),
		ensure_array(IndexValue, IndexValues),
		expand_element(MapContext, Key, IndexValues, Base, true, Items0, Options),
		ensure_array(Items0, Items),
		index_item_objects(Items, Index, ExpandedIndex, Container, IndexKey, Active, Objects),
		index_items(Pairs, Key, Container, IndexKey, Active, Base, Rest, Options),
		append(Objects, Rest, Expanded).

	index_item_objects([], _, _, _, _, _, []).
	index_item_objects([Item0| Items], Index, ExpandedIndex, Container, IndexKey, Active, [Item| Objects]) :-
		(	memberchk('@graph', Container),
			\+ graph_object(Item0) ->
			Item1 = json_object(['@graph'-[Item0]])
		;	Item1 = Item0
		),
		(	memberchk('@index', Container),
			IndexKey \== '@index',
			ExpandedIndex \== '@none' ->
			expand_value(Active, IndexKey, Index, IndexValue),
			expand_iri(Active, IndexKey, false, true, IndexProperty),
			Item1 = json_object(ItemPairs0),
			(	lookup_pair_value('@value', ItemPairs0, _) ->
				throw_json_ld_error(invalid_value_object, Item1)
			;	true
			),
			(	lookup_pair_value(IndexProperty, ItemPairs0, Existing) ->
				ensure_array(Existing, ExistingArray)
			;	ExistingArray = []
			),
			set_pair_value(IndexProperty, [IndexValue| ExistingArray], ItemPairs0, ItemPairs),
			Item = json_object(ItemPairs)
		;	memberchk('@index', Container),
			Item1 = json_object(ItemPairs0),
			\+ lookup_pair_value('@index', ItemPairs0, _),
			ExpandedIndex \== '@none' ->
			Item = json_object(['@index'-Index| ItemPairs0])
		;	memberchk('@id', Container),
			Item1 = json_object(ItemPairs0),
			\+ lookup_pair_value('@id', ItemPairs0, _),
			ExpandedIndex \== '@none' ->
			expand_iri(Active, Index, true, false, IdValue),
			set_pair_value('@id', IdValue, ItemPairs0, ItemPairs1),
			move_pair_to_front('@id', ItemPairs1, ItemPairs),
			Item = json_object(ItemPairs)
		;	memberchk('@type', Container),
			Item1 = json_object(ItemPairs0),
			ExpandedIndex \== '@none' ->
			(	lookup_pair_value('@type', ItemPairs0, Types) ->
				ensure_array(Types, TypeArray)
			;	TypeArray = []
			),
			set_pair_value('@type', [ExpandedIndex| TypeArray], ItemPairs0, ItemPairs),
			Item = json_object(ItemPairs)
		;	Item = Item1
		),
		index_item_objects(Items, Index, ExpandedIndex, Container, IndexKey, Active, Objects).

	move_pair_to_front(Key, Pairs0, [Key-Value| Pairs]) :-
		lookup_pair_value(Key, Pairs0, Value),
		delete_pair(Key, Pairs0, Pairs).

	graph_object(json_object(Pairs)) :-
		lookup_pair_value('@graph', Pairs, _),
		\+ lookup_pair_value('@value', Pairs, _),
		\+ lookup_pair_value('@list', Pairs, _),
		all_keys_in(Pairs, ['@graph', '@id', '@index', '@context']).

	all_keys_in([], _).
	all_keys_in([Key-_| Pairs], Keys) :-
		memberchk(Key, Keys),
		all_keys_in(Pairs, Keys).

	% nested properties

	expand_nests([], _, _, Res, Res).
	expand_nests([NestKey| NestKeys], Pairs, Environment, Res0, Res) :-
		(	lookup_pair_value(NestKey, Pairs, NestValue) ->
			ensure_array(NestValue, NestedValues)
		;	NestedValues = []
		),
		Environment = expansion_environment(Active, TypeScoped, InputType, Property, Base, Options),
		(	lookup_term_definition(Active, NestKey, Definition),
			term_definition_field(context, Definition, scoped(NestContext, NestBase)) ->
			process_context(Active, NestContext, NestBase, [], true, true, false, NestActive, Options),
			NestEnv = expansion_environment(NestActive, TypeScoped, InputType, Property, Base, Options)
		;	NestEnv = Environment
		),
		expand_nested(NestedValues, NestEnv, Res0, Res1),
		expand_nests(NestKeys, Pairs, Environment, Res1, Res).

	expand_nested([], _, Res, Res).
	expand_nested([Nested| Nesteds], Environment, Res0, Res) :-
		Environment = expansion_environment(Active, _, _, _, _, Options),
		(	is_object(Nested) ->
			true
		;	throw_json_ld_error(nest_value, Nested)
		),
		Nested = json_object(NestedPairs),
		(	expands_to_value(NestedPairs, Active) ->
			throw_json_ld_error(nest_value, Nested)
		;	true
		),
		ordered_pairs(NestedPairs, OrderedPairs, Options),
		expand_pairs(OrderedPairs, Environment, Res0, [], Res1, Nests1),
		expand_nests(Nests1, NestedPairs, Environment, Res1, Res2),
		expand_nested(Nesteds, Environment, Res2, Res).

	% object post-processing

	finish_object(Res0, Property, Result, Options) :-
		(	lookup_pair_value('@value', Res0, Value) ->
			finish_value_object(Res0, Value, Result0, Options)
		;	lookup_pair_value('@type', Res0, Type),
			\+ is_list(Type) ->
			set_pair_value('@type', [Type], Res0, Res1),
			finish_node(Res1, Result0)
		;	finish_node(Res0, Result0)
		),
		(	is_object(Result0),
			Result0 = json_object([Key-_]),
			Key == '@language' ->
			Result1 = json_literal(null)
		;	Result1 = Result0
		),
		(	( Property == none; Property == '@graph' ),
			is_object(Result1) ->
			Result1 = json_object(Pairs),
			(	( Pairs == [],
					\+ ^^option(frame_expansion(true), Options, frame_expansion(false))
				;	lookup_pair_value('@value', Pairs, _)
				;	lookup_pair_value('@list', Pairs, _)
				;	Pairs = [Key1-_],
					Key1 == '@id',
					\+ ^^option(frame_expansion(true), Options, frame_expansion(false))
				) ->
				Result = json_literal(null)
			;	Result = Result1
			)
		;	Result = Result1
		).

	finish_value_object(Pairs, Value, Result, Options) :-
		(	all_keys_in(Pairs, ['@direction', '@index', '@language', '@type', '@value']) ->
			true
		;	throw_json_ld_error(invalid_value_object, json_object(Pairs))
		),
		(	( lookup_pair_value('@language', Pairs, _); lookup_pair_value('@direction', Pairs, _) ),
			lookup_pair_value('@type', Pairs, _) ->
			throw_json_ld_error(invalid_value_object, json_object(Pairs))
		;	true
		),
		(	lookup_pair_value('@type', Pairs, Types) ->
			(	Types == ['@json'] ->
				set_pair_value('@type', '@json', Pairs, Pairs1),
				Result = json_object(Pairs1)
			;	^^option(frame_expansion(true), Options, frame_expansion(false)) ->
				Result = json_object(Pairs)
			;	Types = [Type],
				atom(Type),
				valid_type_iri(Type) ->
				set_pair_value('@type', Type, Pairs, Pairs1),
				value_object_result(Value, Pairs, Pairs1, Result)
			;	throw_json_ld_error(invalid_typed_value, Types)
			)
		;	value_object_result(Value, Pairs, Pairs, Result)
		).

	valid_type_iri(Type) :-
		is_absolute_iri(Type),
		catch(iri(atom)::valid(Type), _, fail).

	value_object_result(Value, Pairs, FinalPairs, Result) :-
		(	Value == json_literal(null) ->
			Result = json_literal(null)
		;	\+ is_string(Value),
			\+ frame_value(Value),
			( lookup_pair_value('@language', Pairs, _); lookup_pair_value('@direction', Pairs, _) ) ->
			throw_json_ld_error(invalid_language_tagged_value, Value)
		;	Result = json_object(FinalPairs)
		).

	finish_node(Pairs, Result) :-
		(	( lookup_pair_value('@set', Pairs, _); lookup_pair_value('@list', Pairs, _) ) ->
			(	all_keys_in(Pairs, ['@set', '@list', '@index']) ->
				true
			;	throw_json_ld_error(invalid_set_or_list_object, json_object(Pairs))
			),
			(	lookup_pair_value('@set', Pairs, Set) ->
				Result = Set
			;	Result = json_object(Pairs)
			)
		;	Result = json_object(Pairs)
		).

:- end_object.
