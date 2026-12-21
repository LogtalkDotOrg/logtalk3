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


:- category(jwt_json(_Representation_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JSON text conversions shared by JWT and OpenID.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- protected(json_text/2).
	:- mode(json_text(+atom, -term), one).
	:- mode(json_text(-atom, +term), zero_or_one).
	:- info(json_text/2, [
		comment is 'Converts between a protocol atom and a JSON string or member name.',
		argnames is ['Atom', 'Text']
	]).

	:- protected(json_string/1).
	:- mode(json_string(+term), zero_or_one).
	:- info(json_string/1, [
		comment is 'Checks the representation of a JSON string without converting it to an atom.',
		argnames is ['Text']
	]).

	:- protected(json_atom_member/3).
	:- mode(json_atom_member(+atom, +term, ?atom), zero_or_one).
	:- info(json_atom_member/3, [
		comment is 'Reads a JSON string member as a protocol atom.',
		argnames is ['Name', 'Object', 'Atom']
	]).

	:- protected(json_member/3).
	:- mode(json_member(+atom, +term, -term), zero_or_one).
	:- info(json_member/3, [
		comment is 'Looks up a JSON object member by name.',
		argnames is ['Key', 'Object', 'Value']
	]).

	:- protected(is_jwk_set/1).
	:- mode(is_jwk_set(+term), zero_or_one_or_error).
	:- info(is_jwk_set/1, [
		comment is 'Distinguishes a supplied JWK Set from a single key without instantiating member names.',
		argnames is ['KeyOrJWKSet'],
		exceptions is [
			'A member examined while looking for ``keys`` is malformed or has an invalid name' - domain_error(jwt_json_object, 'KeyOrJWKSet')
		]
	]).

	:- protected(object_member/3).
	:- mode(object_member(+term, +term, -term), zero_or_one).
	:- info(object_member/3, [
		comment is 'Looks up an already represented member name without building a list of pairs.',
		argnames is ['Object', 'Key', 'Value']
	]).

	:- protected(json_member_default/4).
	:- mode(json_member_default(+atom, +term, +term, -term), one).
	:- info(json_member_default/4, [
		comment is 'Returns a JSON object member value or a default when the key is absent.',
		argnames is ['Key', 'Object', 'Default', 'Value']
	]).

	:- protected(json_object_pairs/2).
	:- mode(json_object_pairs(+term, -list(compound)), zero_or_one).
	:- info(json_object_pairs/2, [
		comment is 'Extracts the key-value pairs from a JSON object term.',
		argnames is ['Object', 'Pairs']
	]).

	:- protected(pair_key_value/3).
	:- mode(pair_key_value(+compound, -term, -term), one).
	:- info(pair_key_value/3, [
		comment is 'Extracts the key and value from a JSON pair compound term.',
		argnames is ['Pair', 'Key', 'Value']
	]).

	:- protected(convert_json/4).
	:- mode(convert_json(+atom, +atom, +term, -term), one).
	:- info(convert_json/4, [
		comment is 'Converts JSON terms when crossing a validation or cache boundary.',
		argnames is ['From', 'To', 'JSON', 'Converted']
	]).

	json_atom_member(Name, Object, Atom) :-
		json_member(Name, Object, Value),
		json_text(Atom, Value).

	json_member(Name, Object, Value) :-
		json_text(Name, Key),
		object_member(Object, Key, Value).

	is_jwk_set(Object) :-
		nonvar(Object),
		json_object_pairs(Object, Pairs),
		json_text(keys, Keys),
		list::member(Pair, Pairs),
		(	pair_key_value(Pair, Name, _), json_string(Name) ->
			Name == Keys
		;	domain_error(jwt_json_object, Object)
		),
		!.

	object_member({Pairs}, Key, Value) :-
		curly_member(Pairs, Key, Value).
	object_member(json(Pairs), Key, Value) :-
		json_pair_member(Pairs, Key, Value).

	curly_member(Pairs, _, _) :-
		var(Pairs),
		!,
		fail.
	curly_member((Pair, Pairs), Key, Value) :-
		!,
		(	matching_pair(Pair, Key, Value) ->
			true
		;	curly_member(Pairs, Key, Value)
		).
	curly_member(Pair, Key, Value) :-
		matching_pair(Pair, Key, Value).

	matching_pair(Pair, Key, Value) :-
		pair_key_value(Pair, Name, Member),
		Name == Key,
		Value = Member.

	json_member_default(Key, Object, Default, Value) :-
		(	json_member(Key, Object, Value0) ->
			Value = Value0
		;	Value = Default
		).

	json_pair_member(Pairs, _, _) :-
		var(Pairs),
		!,
		fail.
	json_pair_member([Pair| _], Key, Value) :-
		matching_pair(Pair, Key, Value),
		!.
	json_pair_member([_| Pairs], Key, Value) :-
		json_pair_member(Pairs, Key, Value).

	json_object_pairs({}, []) :-
		!.
	json_object_pairs({Pairs}, PairsList) :-
		!,
		curly_pairs_to_list(Pairs, PairsList).
	json_object_pairs(json(Pairs), Pairs) :-
		!.

	curly_pairs_to_list(Pair, [Pair]) :-
		var(Pair),
		!.
	curly_pairs_to_list((Pair, Rest), [Pair| Pairs]) :-
		!,
		curly_pairs_to_list(Rest, Pairs).
	curly_pairs_to_list(Pair, [Pair]).

	pair_key_value(Key-Value, Key, Value) :-
		!.
	pair_key_value(Key=Value, Key, Value) :-
		!.
	pair_key_value(':'(Key, Value), Key, Value).

	json_text(Atom, Text) :-
		text(_Representation_, Atom, Text).

	text(atom, Atom, Atom) :-
		atom(Atom).
	text(chars, Atom, chars(Chars)) :-
		atom_chars(Atom, Chars).
	text(codes, Atom, codes(Codes)) :-
		atom_codes(Atom, Codes).

	json_string(Text) :-
		nonvar(Text),
		string_term(_Representation_, Text).

	string_term(atom, Atom) :-
		atom(Atom).
	string_term(chars, chars(Chars)) :-
		type::valid(chars, Chars).
	string_term(codes, codes(Codes)) :-
		type::valid(codes, Codes).

	convert_json(From, To, JSON, Result) :-
		(	From == To ->
			Result = JSON
		;	convert(From, To, JSON, Converted),
			Result = Converted
		).

	convert(_, _, Value, Value) :-
		(	var(Value); Value == []; Value == {}; number(Value); Value = @(_)),
		!.
	convert(From, To, [Head| Tail], [Converted| Rest]) :-
		!,
		convert(From, To, Head, Converted),
		convert(From, To, Tail, Rest).
	convert(From, To, {Pairs}, {Members}) :-
		!,
		convert(From, To, Pairs, Members).
	convert(From, To, json(Pairs), json(Members)) :-
		!,
		convert(From, To, Pairs, Members).
	convert(From, To, (Pair, Pairs), (Member, Members)) :-
		!,
		convert(From, To, Pair, Member),
		convert(From, To, Pairs, Members).
	convert(From, To, Pair, Member) :-
		compound(Pair), Pair =.. [Separator, Key, Value],
		!,
		convert_text(From, To, Key, Name),
		% a supplied atom key identifier can be the literal '{}' or '[]'
		(	From == atom, Key == kid, atom(Value) ->
			convert_text(From, To, Value, Converted)
		;	convert(From, To, Value, Converted)
		),
		Member =.. [Separator, Name, Converted].
	convert(From, To, Value, Converted) :-
		convert_text(From, To, Value, Converted).

	convert_text(codes, chars, codes(Codes), chars(Chars)) :-
		!,
		string(chars)::string_codes(Chars, Codes).
	convert_text(chars, codes, chars(Chars), codes(Codes)) :-
		!,
		string(chars)::string_codes(Chars, Codes).
	convert_text(From, To, Value, Converted) :-
		text(From, Atom, Value),
		text(To, Atom, Converted).

:- end_category.
