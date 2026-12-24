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


:- object(json_ld_utils).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internal utility predicates shared by the JSON-LD processing algorithms. JSON values use a canonical representation: ``json_object(Pairs)`` for JSON objects (a list of ``Key-Value`` pairs with atom keys), lists for arrays, atoms or ``json_text(Codes)`` for strings, numbers for numbers, and ``json_literal(null)``, ``json_literal(true)``, and ``json_literal(false)`` for the JSON literals. Not part of the public API of the ``json_ld`` library.'
	]).

	:- uses(list, [
		append/3, valid/1 as is_list/1
	]).

	:- public(throw_json_ld_error/2).
	:- mode(throw_json_ld_error(+atom, @term), error).
	:- info(throw_json_ld_error/2, [
		comment is 'Throws the domain error reported by a JSON-LD algorithm. The domain is formed by prefixing ``Code`` with ``json_ld_``. The second argument of the error is ``ErrorDetail``.',
		argnames is ['Code', 'ErrorDetail'],
		exceptions is [
			'Two keys expand to the same keyword ``ExpandedProperty`` where only one occurrence is allowed' - domain_error(json_ld_colliding_keywords, 'ExpandedProperty'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty'),
			'Two node objects with the same identifier ``Id`` have different ``@index`` values' - domain_error(json_ld_conflicting_indexes, 'Id'),
			'The ``@base`` value is invalid or cannot be resolved' - domain_error(json_ld_context_base, 'BaseValue'),
			'The default direction is neither ``ltr``, ``rtl``, nor null' - domain_error(json_ld_context_direction, 'DirectionValue'),
			'The default language is neither a string nor null' - domain_error(json_ld_context_language, 'LanguageValue'),
			'Loading the remote context at ``URL`` would exceed the context limit' - domain_error(json_ld_context_overflow, 'URL'),
			'The ``@propagate`` value is not a boolean or propagation is unsupported in the processing mode' - domain_error(json_ld_context_propagate, 'PropagateValue'),
			'The default ``@protected`` value is not a boolean' - domain_error(json_ld_context_protected, 'ProtectedValue'),
			'The ``@version`` value is not the number 1.1' - domain_error(json_ld_context_version, 'Version'),
			'The ``@vocab`` value is invalid for the processing mode' - domain_error(json_ld_context_vocab, 'VocabValue'),
			'The IRI mapping for a term depends on itself' - domain_error(json_ld_cyclic_iri_mapping, 'Term'),
			'The value ``FlagValue`` of the ``@explicit``, ``@requireAll`` or ``@omitDefault`` flag is not a boolean' - domain_error(json_ld_framing_boolean, 'FlagValue'),
			'A direction mapping is neither ``ltr``, ``rtl``, nor null' - domain_error(json_ld_invalid_base_direction, 'DirectionValue'),
			'The ``@direction`` value is not ``ltr``, ``rtl``, or an allowed frame value' - domain_error(json_ld_invalid_base_direction, 'Direction'),
			'The ``@container`` mapping is invalid for the processing mode' - domain_error(json_ld_invalid_container_mapping, 'ContainerValue'),
			'The context imported from ``ImportURL`` contains another ``@import``' - domain_error(json_ld_invalid_context_entry, 'ImportURL'),
			'A context entry with value ``EntryValue`` requires JSON-LD 1.1 processing' - domain_error(json_ld_invalid_context_entry, 'EntryValue'),
			'A null context would remove protected terms' - domain_error(json_ld_invalid_context_nullification, json_literal(null)),
			'``EmbedValue`` is not a valid value for the ``@embed`` flag' - domain_error(json_ld_invalid_embed_value, 'EmbedValue'),
			'``Frame`` is neither an object nor an array, or its expansion contains more than one item or a non-object' - domain_error(json_ld_invalid_frame, 'Frame'),
			'An ``@id`` or ``@type`` value ``IdOrTypeValue`` in ``Frame`` contains a blank node identifier' - domain_error(json_ld_invalid_frame, 'IdOrTypeValue'),
			'The ``@id`` value is not a string or an allowed frame identifier' - domain_error(json_ld_invalid_id_value, 'IdValue'),
			'The ``@import`` value is not a string' - domain_error(json_ld_invalid_import_value, 'Import'),
			'The expansion of the ``@included`` value ``IncludedValue`` contains an item that is not a node object' - domain_error(json_ld_invalid_included_value, 'IncludedValue'),
			'The ``@index`` value is not a string' - domain_error(json_ld_invalid_index_value, 'Index'),
			'The ``@id`` value is not a valid IRI mapping' - domain_error(json_ld_invalid_iri_mapping, 'IdValue'),
			'The ``@reverse`` value is not a valid IRI mapping' - domain_error(json_ld_invalid_iri_mapping, 'ReverseValue'),
			'A term has no valid IRI mapping or expands inconsistently' - domain_error(json_ld_invalid_iri_mapping, 'Term'),
			'A term aliases ``@context``' - domain_error(json_ld_invalid_keyword_alias, 'Term'),
			'An item ``Item`` of a language map is neither a string nor null' - domain_error(json_ld_invalid_language_map_value, 'Item'),
			'A language mapping is neither a string nor null' - domain_error(json_ld_invalid_language_mapping, 'LanguageValue'),
			'The ``@language`` value is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_string, 'Language'),
			'A value with a language or direction is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_value, 'Value'),
			'A local context item ``Context`` is neither null, a string, nor an object' - domain_error(json_ld_invalid_local_context, 'Context'),
			'The ``@nest`` mapping is not a string or names a keyword other than ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestValue'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'The ``@prefix`` value is not a boolean' - domain_error(json_ld_invalid_prefix_value, 'PrefixValue'),
			'The ``@protected`` value in a term definition is not a boolean' - domain_error(json_ld_invalid_protected_value, 'ProtectedValue'),
			'The remote document at ``URL`` has no ``@context`` entry' - domain_error(json_ld_invalid_remote_context, 'URL'),
			'The context imported from ``ImportURL`` is not an object' - domain_error(json_ld_invalid_remote_context, 'ImportURL'),
			'A reverse property definition also specifies ``@id`` or ``@nest``' - domain_error(json_ld_invalid_reverse_property, 'Term'),
			'The container mapping is invalid for a reverse property' - domain_error(json_ld_invalid_reverse_property, 'ContainerValue'),
			'A property in a reverse property map expands to the keyword ``ExpandedProperty``' - domain_error(json_ld_invalid_reverse_property_map, 'ExpandedProperty'),
			'An item ``Item`` of a reverse property is a value object or a list object' - domain_error(json_ld_invalid_reverse_property_value, 'Item'),
			'The ``@reverse`` value is not an object' - domain_error(json_ld_invalid_reverse_value, 'ReverseValue'),
			'Processing a scoped context throws ``Error``' - domain_error(json_ld_invalid_scoped_context, 'Error'),
			'A set or list object contains an unexpected property' - domain_error(json_ld_invalid_set_or_list_object, 'SetOrListObject'),
			'The term is empty or its definition has an invalid form' - domain_error(json_ld_invalid_term_definition, 'Definition'),
			'``Key`` is an atom but not a valid key in a term definition' - domain_error(json_ld_invalid_term_definition, 'Key'),
			'A term definition entry with value ``EntryValue`` requires JSON-LD 1.1 processing' - domain_error(json_ld_invalid_term_definition, 'EntryValue'),
			'An ``@index`` entry has no matching ``@index`` container' - domain_error(json_ld_invalid_term_definition, '@index'),
			'The index mapping ``IndexValue`` is not a string or does not expand to an absolute IRI' - domain_error(json_ld_invalid_term_definition, 'IndexValue'),
			'The term cannot be used with the specified ``@prefix`` flag' - domain_error(json_ld_invalid_term_definition, 'Term'),
			'The ``@type`` mapping is invalid' - domain_error(json_ld_invalid_type_mapping, 'TypeValue'),
			'The type mapping is incompatible with an ``@type`` container' - domain_error(json_ld_invalid_type_mapping, 'Type'),
			'The ``@type`` value is not a string, an array of strings, or an allowed frame type' - domain_error(json_ld_invalid_type_value, 'TypeValue'),
			'The expanded types of a value object do not specify a single valid datatype' - domain_error(json_ld_invalid_typed_value, 'Types'),
			'A value object contains disallowed or incompatible entries' - domain_error(json_ld_invalid_value_object, 'ValueObject'),
			'The ``@value`` entry is not a scalar or an allowed JSON or frame value' - domain_error(json_ld_invalid_value_object_value, 'Value'),
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'A term definition attempts to redefine a keyword' - domain_error(json_ld_keyword_redefinition, 'Term'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'No loader is configured or the loader fails to load the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, 'URL'),
			'The loader throws ``Error`` while loading the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, error('URL', 'Error')),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'An ``@nest`` item ``Nested`` is not an object or contains a key that expands to ``@value``' - domain_error(json_ld_nest_value, 'Nested'),
			'The context specifies version 1.1 in JSON-LD 1.0 processing mode' - domain_error(json_ld_processing_mode_conflict, 'Version'),
			'A term definition changes a protected term' - domain_error(json_ld_protected_term_redefinition, 'Term')
		]
	]).

	:- public(is_keyword/1).
	:- mode(is_keyword(+atom), zero_or_one).
	:- info(is_keyword/1, [
		comment is 'True iff the argument is a JSON-LD keyword.',
		argnames is ['Atom']
	]).

	:- public(has_keyword_form/1).
	:- mode(has_keyword_form(+atom), zero_or_one).
	:- info(has_keyword_form/1, [
		comment is 'True iff the argument has the form of a keyword (an ``@`` followed by one or more ASCII letters).',
		argnames is ['Atom']
	]).

	:- public(is_framing_keyword/1).
	:- mode(is_framing_keyword(+atom), zero_or_one).
	:- info(is_framing_keyword/1, [
		comment is 'True iff the argument is a JSON-LD framing keyword.',
		argnames is ['Atom']
	]).

	:- public(is_array/1).
	:- mode(is_array(@term), zero_or_one).
	:- info(is_array/1, [
		comment is 'True iff the argument is a JSON array.',
		argnames is ['Value']
	]).

	:- public(is_object/1).
	:- mode(is_object(@term), zero_or_one).
	:- info(is_object/1, [
		comment is 'True iff the argument is a JSON object.',
		argnames is ['Value']
	]).

	:- public(is_string/1).
	:- mode(is_string(@term), zero_or_one).
	:- info(is_string/1, [
		comment is 'True iff the argument is a JSON string.',
		argnames is ['Value']
	]).

	:- public(is_scalar/1).
	:- mode(is_scalar(@term), zero_or_one).
	:- info(is_scalar/1, [
		comment is 'True iff the argument is a JSON string, number, boolean, or null.',
		argnames is ['Value']
	]).

	:- public(is_null/1).
	:- mode(is_null(@term), zero_or_one).
	:- info(is_null/1, [
		comment is 'True iff the argument is the JSON null.',
		argnames is ['Value']
	]).

	:- public(is_boolean/1).
	:- mode(is_boolean(@term), zero_or_one).
	:- info(is_boolean/1, [
		comment is 'True iff the argument is a JSON boolean.',
		argnames is ['Value']
	]).

	:- public(ensure_array/2).
	:- mode(ensure_array(+term, -list), one).
	:- info(ensure_array/2, [
		comment is 'Wraps a non-array value in an array.',
		argnames is ['Value', 'Array']
	]).

	:- public(lookup_pair_value/3).
	:- mode(lookup_pair_value(+atom, +list, -term), zero_or_one).
	:- info(lookup_pair_value/3, [
		comment is 'Gets the value of a key in a list of pairs.',
		argnames is ['Key', 'Pairs', 'Value']
	]).

	:- public(set_pair_value/4).
	:- mode(set_pair_value(+atom, +term, +list, -list), one).
	:- info(set_pair_value/4, [
		comment is 'Sets the value of a key in a list of pairs, replacing the existing value in place or appending a new pair.',
		argnames is ['Key', 'Value', 'Pairs0', 'Pairs']
	]).

	:- public(delete_pair/3).
	:- mode(delete_pair(+atom, +list, -list), one).
	:- info(delete_pair/3, [
		comment is 'Removes a key from a list of pairs.',
		argnames is ['Key', 'Pairs0', 'Pairs']
	]).

	:- public(lookup_object_value/3).
	:- mode(lookup_object_value(+atom, +term, -term), zero_or_one).
	:- info(lookup_object_value/3, [
		comment is 'Gets the value of a key of an object.',
		argnames is ['Key', 'Object', 'Value']
	]).

	:- public(set_object_value/4).
	:- mode(set_object_value(+atom, +term, +term, -term), one).
	:- info(set_object_value/4, [
		comment is 'Sets the value of a key of an object.',
		argnames is ['Key', 'Value', 'Object0', 'Object']
	]).

	:- public(delete_object_entry/3).
	:- mode(delete_object_entry(+atom, +term, -term), one).
	:- info(delete_object_entry/3, [
		comment is 'Removes a key from an object.',
		argnames is ['Key', 'Object0', 'Object']
	]).

	:- public(object_keys/2).
	:- mode(object_keys(+term, -list(atom)), one).
	:- info(object_keys/2, [
		comment is 'Returns the keys of an object in order.',
		argnames is ['Object', 'Keys']
	]).

	:- public(sort_pairs_by_key/2).
	:- mode(sort_pairs_by_key(+list, -list), one).
	:- info(sort_pairs_by_key/2, [
		comment is 'Sorts a list of pairs by key keeping the relative order of repeated keys.',
		argnames is ['Pairs0', 'Pairs']
	]).

	:- public(append_missing_values/3).
	:- mode(append_missing_values(+list, +list, -list), one).
	:- info(append_missing_values/3, [
		comment is 'Appends to the first list the elements of the second list that are not already in it (using JSON equality).',
		argnames is ['List0', 'Elements', 'List']
	]).

	:- public(json_member/2).
	:- mode(json_member(+term, +list), zero_or_one).
	:- info(json_member/2, [
		comment is 'True iff the element is a member of the list using JSON equality (the order of the pairs of objects is not relevant).',
		argnames is ['Element', 'List']
	]).

	:- public(json_equal/2).
	:- mode(json_equal(+term, +term), zero_or_one).
	:- info(json_equal/2, [
		comment is 'True iff the two JSON values are equal (the order of the pairs of objects is not relevant).',
		argnames is ['Value1', 'Value2']
	]).

	:- public(canonical_form/2).
	:- mode(canonical_form(+term, -term), one).
	:- info(canonical_form/2, [
		comment is 'Converts a JSON value to a form where the pairs of all objects are sorted by key.',
		argnames is ['Value', 'Canonical']
	]).

	:- public(is_blank_node_identifier/1).
	:- mode(is_blank_node_identifier(+atom), zero_or_one).
	:- info(is_blank_node_identifier/1, [
		comment is 'True iff the argument is a blank node identifier.',
		argnames is ['Atom']
	]).

	:- public(is_absolute_iri/1).
	:- mode(is_absolute_iri(+atom), zero_or_one).
	:- info(is_absolute_iri/1, [
		comment is 'True iff the argument has an IRI scheme.',
		argnames is ['Atom']
	]).

	:- public(split_compact_iri/3).
	:- mode(split_compact_iri(+atom, -atom, -atom), zero_or_one).
	:- info(split_compact_iri/3, [
		comment is 'Splits an atom at the first colon provided it is not its first character.',
		argnames is ['Atom', 'Prefix', 'Suffix']
	]).

	:- public(resolve_iri/3).
	:- mode(resolve_iri(+term, +atom, -atom), one).
	:- info(resolve_iri/3, [
		comment is 'Resolves a reference against a base IRI (``none`` when there is no base IRI). Returns the reference when it cannot be resolved.',
		argnames is ['Base', 'Reference', 'Resolved']
	]).

	:- public(relativize_iri/3).
	:- mode(relativize_iri(+atom, +atom, -atom), zero_or_one).
	:- info(relativize_iri/3, [
		comment is 'Computes a relative reference for an IRI against a base IRI. Fails if the IRI cannot be made relative.',
		argnames is ['Base', 'IRI', 'Relative']
	]).

	:- public(ends_with_general_delimiter/1).
	:- mode(ends_with_general_delimiter(+atom), zero_or_one).
	:- info(ends_with_general_delimiter/1, [
		comment is 'True iff the atom ends with one of the general delimiter characters (``:/?#[]@``) defined in RFC 3986 (section 2.2, where they are called gen-delims).',
		argnames is ['Atom']
	]).

	:- public(lowercase_ascii/2).
	:- mode(lowercase_ascii(+atom, -atom), one).
	:- info(lowercase_ascii/2, [
		comment is 'Converts the ASCII letters of an atom to lowercase.',
		argnames is ['Atom', 'Lowercase']
	]).

	:- public(is_atom_prefix/2).
	:- mode(is_atom_prefix(+atom, +atom), zero_or_one).
	:- info(is_atom_prefix/2, [
		comment is 'True iff the first atom is a prefix of the second.',
		argnames is ['Prefix', 'Atom']
	]).

	throw_json_ld_error(Code, Culprit) :-
		atom_concat(json_ld_, Code, Name),
		domain_error(Name, Culprit).

	is_keyword('@base').
	is_keyword('@container').
	is_keyword('@context').
	is_keyword('@default').
	is_keyword('@direction').
	is_keyword('@embed').
	is_keyword('@explicit').
	is_keyword('@graph').
	is_keyword('@id').
	is_keyword('@import').
	is_keyword('@included').
	is_keyword('@index').
	is_keyword('@json').
	is_keyword('@language').
	is_keyword('@list').
	is_keyword('@nest').
	is_keyword('@none').
	is_keyword('@omitDefault').
	is_keyword('@prefix').
	is_keyword('@preserve').
	is_keyword('@propagate').
	is_keyword('@protected').
	is_keyword('@requireAll').
	is_keyword('@reverse').
	is_keyword('@set').
	is_keyword('@type').
	is_keyword('@value').
	is_keyword('@version').
	is_keyword('@vocab').

	is_framing_keyword('@default').
	is_framing_keyword('@embed').
	is_framing_keyword('@explicit').
	is_framing_keyword('@omitDefault').
	is_framing_keyword('@requireAll').

	has_keyword_form(Atom) :-
		atom(Atom),
		atom_codes(Atom, [0'@, Code| Codes]),
		scheme_letters(Codes, Code).

	scheme_letters([], Code) :-
		is_ascii_letter(Code).
	scheme_letters([Code| Codes], Code0) :-
		is_ascii_letter(Code0),
		scheme_letters(Codes, Code).

	is_ascii_letter(Code) :-
		(	0'a =< Code, Code =< 0'z
		;	0'A =< Code, Code =< 0'Z
		),
		!.

	is_array(Value) :-
		is_list(Value).

	is_object(Value) :-
		nonvar(Value),
		Value = json_object(_).

	is_string(Value) :-
		atom(Value),
		Value \== [],
		!.
	is_string(Value) :-
		nonvar(Value),
		Value = json_text(_).

	is_scalar(Value) :-
		nonvar(Value),
		(	atom(Value) -> Value \== []
		;	number(Value) -> true
		;	Value = json_literal(_)
		;	Value = json_text(_)
		).

	is_null(json_literal(null)).

	is_boolean(json_literal(Boolean)) :-
		(	Boolean == true
		;	Boolean == false
		),
		!.

	ensure_array(Value, Array) :-
		(	is_list(Value) ->
			Array = Value
		;	Array = [Value]
		).

	lookup_pair_value(Key, [Key0-Value0| Pairs], Value) :-
		(	Key0 == Key ->
			Value = Value0
		;	lookup_pair_value(Key, Pairs, Value)
		).

	set_pair_value(Key, Value, Pairs0, Pairs) :-
		set_pair_value_(Pairs0, Key, Value, Pairs).

	set_pair_value_([], Key, Value, [Key-Value]).
	set_pair_value_([Key0-Value0| Pairs0], Key, Value, Pairs) :-
		(	Key0 == Key ->
			Pairs = [Key-Value| Pairs0]
		;	Pairs = [Key0-Value0| Pairs1],
			set_pair_value_(Pairs0, Key, Value, Pairs1)
		).

	delete_pair(Key, Pairs0, Pairs) :-
		delete_pair_(Pairs0, Key, Pairs).

	delete_pair_([], _, []).
	delete_pair_([Key0-Value0| Pairs0], Key, Pairs) :-
		(	Key0 == Key ->
			Pairs = Pairs1
		;	Pairs = [Key0-Value0| Pairs1]
		),
		delete_pair_(Pairs0, Key, Pairs1).

	lookup_object_value(Key, json_object(Pairs), Value) :-
		lookup_pair_value(Key, Pairs, Value).

	set_object_value(Key, Value, json_object(Pairs0), json_object(Pairs)) :-
		set_pair_value(Key, Value, Pairs0, Pairs).

	delete_object_entry(Key, json_object(Pairs0), json_object(Pairs)) :-
		delete_pair(Key, Pairs0, Pairs).

	object_keys(json_object(Pairs), Keys) :-
		pair_keys(Pairs, Keys).

	pair_keys([], []).
	pair_keys([Key-_| Pairs], [Key| Keys]) :-
		pair_keys(Pairs, Keys).

	sort_pairs_by_key(Pairs0, Pairs) :-
		keysort(Pairs0, Pairs).

	append_missing_values(List0, Elements, List) :-
		append_missing_values_(Elements, List0, List).

	append_missing_values_([], List, List).
	append_missing_values_([Element| Elements], List0, List) :-
		(	json_member(Element, List0) ->
			List1 = List0
		;	append(List0, [Element], List1)
		),
		append_missing_values_(Elements, List1, List).

	json_member(Element, List) :-
		canonical_form(Element, Canonical),
		member_canonical(List, Canonical).

	member_canonical([Head| Tail], Canonical) :-
		(	canonical_form(Head, Canonical) ->
			true
		;	member_canonical(Tail, Canonical)
		).

	json_equal(Value1, Value2) :-
		canonical_form(Value1, Canonical),
		canonical_form(Value2, Canonical).

	canonical_form(json_object(Pairs0), json_object(Pairs)) :-
		!,
		canonical_form_pairs(Pairs0, Pairs1),
		keysort(Pairs1, Pairs).
	canonical_form([], []) :-
		!.
	canonical_form([Head0| Tail0], [Head| Tail]) :-
		!,
		canonical_form(Head0, Head),
		canonical_form(Tail0, Tail).
	canonical_form(Value, Value).

	canonical_form_pairs([], []).
	canonical_form_pairs([Key-Value0| Pairs0], [Key-Value| Pairs]) :-
		canonical_form(Value0, Value),
		canonical_form_pairs(Pairs0, Pairs).

	is_blank_node_identifier(Atom) :-
		atom(Atom),
		is_atom_prefix('_:', Atom).

	is_atom_prefix(Prefix, Atom) :-
		sub_atom(Atom, 0, _, _, Prefix).

	is_absolute_iri(Atom) :-
		atom(Atom),
		atom_codes(Atom, [Code| Codes]),
		is_ascii_letter(Code),
		scheme_codes(Codes).

	scheme_codes([0':| _]) :-
		!.
	scheme_codes([Code| Codes]) :-
		(	is_ascii_letter(Code)
		;	0'0 =< Code, Code =< 0'9
		;	Code == 0'+
		;	Code == 0'-
		;	Code == 0'.
		),
		!,
		scheme_codes(Codes).

	split_compact_iri(Atom, Prefix, Suffix) :-
		atom(Atom),
		sub_atom(Atom, Before, 1, After, ':'),
		Before > 0,
		!,
		sub_atom(Atom, 0, Before, _, Prefix),
		sub_atom(Atom, _, After, 0, Suffix).

	resolve_iri(none, Reference, Reference) :-
		!.
	resolve_iri(Base, Reference, Resolved) :-
		(	is_absolute_iri(Reference) ->
			Resolved = Reference
		;	catch(iri(atom)::resolve(Base, Reference, Resolved0), _, fail) ->
			Resolved = Resolved0
		;	Resolved = Reference
		).

	relativize_iri(Base, IRI, Relative) :-
		catch(iri(atom)::relativize(Base, IRI, Relative), _, fail).

	ends_with_general_delimiter(Atom) :-
		atom_length(Atom, Length),
		Length > 0,
		Last is Length - 1,
		sub_atom(Atom, Last, 1, 0, Char),
		(	Char == (':')
		;	Char == ('/')
		;	Char == ('?')
		;	Char == ('#')
		;	Char == ('[')
		;	Char == (']')
		;	Char == ('@')
		),
		!.

	lowercase_ascii(Atom, Lowercase) :-
		atom_codes(Atom, Codes),
		lowercase_ascii_codes(Codes, LowercaseCodes),
		atom_codes(Lowercase, LowercaseCodes).

	lowercase_ascii_codes([], []).
	lowercase_ascii_codes([Code0| Codes0], [Code| Codes]) :-
		(	0'A =< Code0, Code0 =< 0'Z ->
			Code is Code0 + 32
		;	Code = Code0
		),
		lowercase_ascii_codes(Codes0, Codes).

:- end_object.
