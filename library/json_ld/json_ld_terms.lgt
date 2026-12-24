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


:- object(json_ld_terms(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internal conversion between the term representations of the ``json`` library (selected by the parameters) and the canonical representation used by the JSON-LD processing algorithms. Not part of the public API of the ``json_ld`` library.',
		parameters is [
			'ObjectRepresentation' - 'Object representation. Possible values are ``curly`` and ``list``.',
			'PairRepresentation' - 'Pair representation. Possible values are ``dash``, ``equal``, and ``colon``.',
			'StringRepresentation' - 'Text representation. Possible values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- uses(list, [
		valid/1 as is_list/1
	]).

	:- public(to_canonical_form/2).
	:- mode(to_canonical_form(+term, -term), one_or_error).
	:- info(to_canonical_form/2, [
		comment is 'Converts a term in the selected representation to the canonical representation.',
		argnames is ['Term', 'Canonical'],
		exceptions is [
			'``Term`` is not a ground term' - instantiation_error,
			'An element ``Char`` of the list ``Chars`` in ``chars(Chars)`` is neither a variable nor a character' - type_error(character, 'Char'),
			'The character or code sequence ``Sequence`` in an object key is neither a partial list nor a list' - type_error(list, 'Sequence'),
			'An element ``Code`` of the list ``Codes`` in an object key ``codes(Codes)`` is neither a variable nor a character code' - type_error(character_code, 'Code'),
			'``Term`` or one of its subterms is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'A character code in an object key cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(from_canonical_form/2).
	:- mode(from_canonical_form(+term, -term), one_or_error).
	:- info(from_canonical_form/2, [
		comment is 'Converts a term in the canonical representation to the selected representation.',
		argnames is ['Canonical', 'Term'],
		exceptions is [
			'An element ``Code`` of the list ``Codes`` in ``json_text(Codes)`` is neither a variable nor a character code' - type_error(character_code, 'Code'),
			'A character code cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	to_canonical_form(Term, Canonical) :-
		(	var(Term) ->
			instantiation_error
		;	object_pairs(Term, Pairs) ->
			to_canonical_form_pairs(Pairs, CanonicalPairs),
			Canonical = json_object(CanonicalPairs)
		;	is_list(Term) ->
			to_canonical_form_list(Term, Canonical)
		;	Term == @null ->
			Canonical = json_literal(null)
		;	Term == @true ->
			Canonical = json_literal(true)
		;	Term == @false ->
			Canonical = json_literal(false)
		;	string_value(Term, Canonical) ->
			true
		;	number(Term) ->
			Canonical = Term
		;	atom(Term) ->
			Canonical = Term
		;	domain_error(json_term, Term)
		).

	to_canonical_form_list([], []).
	to_canonical_form_list([Term| Terms], [Canonical| Canonicals]) :-
		to_canonical_form(Term, Canonical),
		to_canonical_form_list(Terms, Canonicals).

	to_canonical_form_pairs([], []).
	to_canonical_form_pairs([Pair| Pairs], [Key-Canonical| CanonicalPairs]) :-
		pair_key_value(Pair, Key0, Value),
		(	string_atom(Key0, Key) ->
			true
		;	Key = Key0
		),
		to_canonical_form(Value, Canonical),
		to_canonical_form_pairs(Pairs, CanonicalPairs).

	string_atom(chars(Chars), Atom) :-
		atom_chars(Atom, Chars).
	string_atom(codes(Codes), Atom) :-
		atom_codes(Atom, Codes).

	string_value(chars(Chars), Value) :-
		!,
		chars_codes(Chars, Codes),
		unicode_codes(Codes),
		canonical_string(Codes, Value).
	string_value(codes(Codes), Value) :-
		unicode_codes(Codes),
		canonical_string(Codes, Value).

	unicode_codes([]).
	unicode_codes([Code| Codes]) :-
		integer(Code),
		Code >= 0,
		Code =< 0x10FFFF,
		\+ (Code >= 0xD800, Code =< 0xDFFF),
		unicode_codes(Codes).

	canonical_string(Codes, json_text(Codes)) :-
		current_logtalk_flag(unicode, unsupported),
		non_ascii_or_null(Codes),
		!.
	canonical_string(Codes, Value) :-
		(	catch(atom_codes(Atom, Codes), error(representation_error(_), _), fail) ->
			Value = Atom
		;	Value = json_text(Codes)
		).

	non_ascii_or_null([Code| _]) :-
		(Code == 0; Code > 0x7F),
		!.
	non_ascii_or_null([_| Codes]) :-
		non_ascii_or_null(Codes).

	chars_codes([], []).
	chars_codes([Char| Chars], [Code| Codes]) :-
		char_code(Char, Code),
		chars_codes(Chars, Codes).

	object_pairs({}, []) :-
		_ObjectRepresentation_ == curly,
		!.
	object_pairs({Pairs}, List) :-
		_ObjectRepresentation_ == curly,
		!,
		curly_pairs_to_list(Pairs, List).
	object_pairs(json(Pairs), Pairs) :-
		_ObjectRepresentation_ == list,
		!.

	curly_pairs_to_list((Pair, Rest), [Pair| List]) :-
		!,
		curly_pairs_to_list(Rest, List).
	curly_pairs_to_list(Pair, [Pair]).

	list_to_curly_pairs([Pair], Pair) :-
		!.
	list_to_curly_pairs([Pair| Pairs], (Pair, Rest)) :-
		list_to_curly_pairs(Pairs, Rest).

	pair_key_value(Key-Value, Key, Value) :-
		_PairRepresentation_ == dash,
		!.
	pair_key_value(Key=Value, Key, Value) :-
		_PairRepresentation_ == equal,
		!.
	pair_key_value(':'(Key, Value), Key, Value) :-
		_PairRepresentation_ == colon,
		!.
	pair_key_value(Key-Value, Key, Value).
	pair_key_value(Key=Value, Key, Value).
	pair_key_value(':'(Key, Value), Key, Value).

	make_pair(Key, Value, Pair) :-
		(	_PairRepresentation_ == dash ->
			Pair = (Key-Value)
		;	_PairRepresentation_ == equal ->
			Pair = (Key=Value)
		;	Pair = ':'(Key, Value)
		).

	from_canonical_form(Canonical, Term) :-
		from_canonical_form(Canonical, data, Term).

	from_canonical_form(json_object(Pairs), _, Term) :-
		!,
		from_canonical_form_pairs(Pairs, ExportedPairs),
		(	_ObjectRepresentation_ == curly ->
			(	ExportedPairs == [] ->
				Term = {}
			;	list_to_curly_pairs(ExportedPairs, Curly),
				Term = {Curly}
			)
		;	Term = json(ExportedPairs)
		).
	from_canonical_form(json_literal(null), _, @null) :-
		!.
	from_canonical_form(json_literal(true), _, @true) :-
		!.
	from_canonical_form(json_literal(false), _, @false) :-
		!.
	from_canonical_form([], _, []) :-
		!.
	from_canonical_form([Head| Tail], Mode, [ExportedHead| ExportedTail]) :-
		!,
		from_canonical_form(Head, Mode, ExportedHead),
		from_canonical_form(Tail, Mode, ExportedTail).
	from_canonical_form(json_text(Codes), _, String) :-
		!,
		codes_string(_StringRepresentation_, Codes, String).
	from_canonical_form(Atom, data, String) :-
		atom(Atom),
		!,
		from_canonical_form_string(_StringRepresentation_, Atom, String).
	from_canonical_form(Term, _, Term).

	codes_string(codes, Codes, codes(Codes)).
	codes_string(chars, Codes, chars(Chars)) :-
		chars_codes(Chars, Codes).
	codes_string(atom, Codes, Atom) :-
		atom_codes(Atom, Codes).

	from_canonical_form_string(atom, Atom, Atom) :-
		!.
	from_canonical_form_string(chars, Atom, chars(Chars)) :-
		!,
		atom_chars(Atom, Chars).
	from_canonical_form_string(codes, Atom, codes(Codes)) :-
		atom_codes(Atom, Codes).

	from_canonical_form_pairs([], []).
	from_canonical_form_pairs([Key-Value| Pairs], [Pair| ExportedPairs]) :-
		(	iri_key(Key) ->
			from_canonical_form(Value, iri, ExportedValue)
		;	from_canonical_form(Value, data, ExportedValue)
		),
		make_pair(Key, ExportedValue, Pair),
		from_canonical_form_pairs(Pairs, ExportedPairs).

	iri_key('@id').
	iri_key('@type').
	iri_key('@language').
	iri_key('@direction').
	iri_key('@index').
	iri_key('@embed').
	iri_key('@vocab').
	iri_key('@base').

:- end_object.
