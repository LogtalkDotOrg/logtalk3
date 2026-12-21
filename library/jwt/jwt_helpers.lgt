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


:- category(jwt_helpers(_Representation_),
	extends((options, jwt_json(_Representation_)))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Internal shared helpers for the jwt library.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- protected(check_representation/0).
	:- mode(check_representation, one_or_error).
	:- info(check_representation/0, [
		comment is 'Checks the JSON text representation parameter.',
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(jwt_text_representation, 'Representation')
		]
	]).

	:- protected(replace_member/4).
	:- mode(replace_member(+atom, +term, +term, -term), zero_or_one).
	:- info(replace_member/4, [
		comment is 'Replaces an existing member while preserving the object format, member order and pair separator.',
		argnames is ['Name', 'Object', 'Value', 'Updated']
	]).

	:- protected(signing_object/3).
	:- mode(signing_object(+list(atom), +term, -term), one_or_error).
	:- info(signing_object/3, [
		comment is 'Checks member names and preserves string-valued fields when signing a header or claims object.',
		argnames is ['StringFields', 'Object', 'Encoded'],
		exceptions is [
			'Invalid object, duplicate member names, or names in the wrong representation' - domain_error(jwt_json_object, 'Object'),
			'A registered string or audience claim has an invalid type' - domain_error(jwt_claim('Name'), 'Value')
		]
	]).

	:- protected(valid_json_object/1).
	:- mode(valid_json_object(+term), zero_or_one).
	:- info(valid_json_object/1, [
		comment is 'Succeeds for a parsed JSON object with unique member names.',
		argnames is ['Object']
	]).

	:- protected(json_object/1).
	:- mode(json_object(+term), one_or_error).
	:- info(json_object/1, [
		comment is 'Validates that a JSON term is an object without duplicate member names.',
		argnames is ['Object'],
		exceptions is [
			'``Object`` is not a JSON object or contains duplicate member names' - domain_error(jwt_json_object, 'Object')
		]
	]).

	:- protected(base64url_atom_bytes/2).
	:- mode(base64url_atom_bytes(+atom, -list(byte)), one_or_error).
	:- mode(base64url_atom_bytes(-atom, +list(byte)), one_or_error).
	:- info(base64url_atom_bytes/2, [
		comment is 'Converts between unpadded Base64URL atoms and byte lists.',
		argnames is ['Atom', 'Bytes'],
		exceptions is [
			'``Atom`` is a variable or the sink is a variable' - instantiation_error,
			'``Atom`` is neither a variable nor a valid Base64URL source term' - domain_error(base64url_source, codes('Codes')),
			'``Bytes`` cannot be encoded in the requested Base64URL sink representation' - domain_error(base64url_sink, codes('Codes')),
			'``Atom`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- protected(atom_bytes/2).
	:- mode(atom_bytes(+atom, -list(byte)), one).
	:- mode(atom_bytes(-atom, +list(byte)), one).
	:- info(atom_bytes/2, [
		comment is 'Converts between an atom and its UTF-8 byte list representation.',
		argnames is ['Atom', 'Bytes']
	]).

	:- protected(bytes_atom/2).
	:- mode(bytes_atom(+list(byte), -atom), one).
	:- info(bytes_atom/2, [
		comment is 'Converts a UTF-8 byte list into an atom.',
		argnames is ['Bytes', 'Atom']
	]).

	:- uses(utf_8, [
		bytes_to_codes/2, codes_to_bytes/2
	]).

	:- uses(list, [
		member/2, msort/2, nextto/3, select/4, valid/1 as is_list/1
	]).

	:- uses(type, [
		valid/2
	]).

	check_representation :-
		(	var(_Representation_) ->
			instantiation_error
		;	_Representation_ == atom ->
			true
		;	_Representation_ == codes ->
			true
		;	_Representation_ == chars ->
			true
		;	domain_error(jwt_text_representation, _Representation_)
		).

	valid_option(allow_algorithms(Algorithms)) :-
		valid(list(atom), Algorithms).
	valid_option(allow_none(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(allow_missing_exp(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(clock_skew(ClockSkew)) :-
		number(ClockSkew),
		ClockSkew >= 0.
	valid_option(now(Now)) :-
		number(Now).
	valid_option(max_age(MaxAge)) :-
		number(MaxAge),
		MaxAge >= 0.
	valid_option(required_claims(RequiredClaims)) :-
		valid(list(atom), RequiredClaims).
	valid_option(claim_policy(Policy)) :-
		is_list(Policy),
		forall(member(Entry, Policy), valid_claim_policy(Entry)).
	valid_option(openssl_executable(Executable)) :-
		atom(Executable).
	valid_option(openssl_arguments(Arguments)) :-
		valid(list(atom), Arguments).
	valid_option(algorithm(Algorithm)) :-
		atom(Algorithm).

	valid_claim_policy(claim(Name, Rule)) :-
		atom(Name),
		nonvar(Rule),
		valid_claim_rule(Rule).

	valid_claim_rule(required).
	valid_claim_rule(expected(Value)) :-
		ground(Value).
	valid_claim_rule(one_of(Values)) :-
		valid(list(ground), Values).
	valid_claim_rule(contains(Value)) :-
		ground(Value).
	valid_claim_rule(time(Kind)) :-
		valid(one_of(atom, [expiration, not_before, issued_at]), Kind).
	valid_claim_rule(custom(Verifier)) :-
		callable(Verifier).

	default_option(allow_algorithms(['HS256', 'RS256', 'ES256'])).
	default_option(allow_none(false)).
	default_option(allow_missing_exp(false)).
	default_option(clock_skew(60)).
	default_option(required_claims([])).
	default_option(claim_policy([])).

	signing_object(StringFields, Object, Encoded) :-
		(	valid_json_object(Object, Pairs, supplied),
			signing_members(Pairs, StringFields, Object, Updated) ->
			Encoded = Updated
		;	domain_error(jwt_json_object, Object)
		).

	signing_members([], _, Object, Object).
	signing_members([Pair| Pairs], StringFields, Object, Encoded) :-
		^^pair_key_value(Pair, Name, Value),
		(	member(Field, StringFields),
			^^json_text(Field, Name) ->
			signing_value(Field, Value, Text),
			(	Text == Value ->
				Updated = Object
			;	replace_member(Field, Object, Text, Updated)
			)
		;	Updated = Object
		),
		signing_members(Pairs, StringFields, Updated, Encoded).

	% Header validation is handled by jwt_jwa. Only disambiguate atom key IDs here.
	signing_value(kid, Value, Text) :-
		!,
		encode_string(Value, Text).
	signing_value(Name, Value, Text) :-
		% Test strings first as [] can be the atom '[]'.
		(	signing_string(Value, Text) ->
			true
		;	Name == aud, Value = [_| _], is_list(Value), signing_audiences(Value, Text) ->
			true
		;	domain_error(jwt_claim(Name), Value)
		).

	signing_audiences([], []).
	signing_audiences([Value| Values], [Text| Texts]) :-
		signing_string(Value, Text),
		signing_audiences(Values, Texts).

	signing_string(Value, Text) :-
		^^json_string(Value),
		encode_string(Value, Text).

	encode_string(Value, Text) :-
		(	_Representation_ == atom, atom(Value), (Value == {}; Value == []) ->
			atom_codes(Value, Codes),
			Text = codes(Codes)
		;	Text = Value
		).

	replace_member(Name, json(Pairs), Value, json(Updated)) :-
		!,
		^^json_text(Name, Key),
		once((
			select(Pair, Pairs, New, Updated),
			replace_pair(Pair, Key, Value, New)
		)).
	replace_member(Name, {Pairs}, Value, {Updated}) :-
		^^json_text(Name, Key),
		replace_curly_member(Pairs, Key, Value, Updated).

	replace_curly_member((Pair, Pairs), Key, Value, (New, Rest)) :-
		!,
		(	replace_pair(Pair, Key, Value, New) ->
			Rest = Pairs
		;	New = Pair,
			replace_curly_member(Pairs, Key, Value, Rest)
		).
	replace_curly_member(Pair, Key, Value, New) :-
		replace_pair(Pair, Key, Value, New).

	replace_pair(Pair, Key, Value, New) :-
		^^pair_key_value(Pair, Key, _),
		functor(Pair, Separator, 2),
		New =.. [Separator, Key, Value].

	json_object(Object) :-
		(	valid_json_object(Object, _, supplied) ->
			true
		; 	domain_error(jwt_json_object, Object)
		).

	valid_json_object(Object) :-
		valid_json_object(Object, _, parsed).

	valid_json_object(Object, Pairs, Source) :-
		^^json_object_pairs(Object, Pairs),
		is_list(Pairs),
		pair_keys(Pairs, Source, Keys),
		msort(Keys, Sorted),
		\+ nextto(Key, Key, Sorted).

	pair_keys([], _, []).
	pair_keys([Pair| Pairs], Source, [Key| Keys]) :-
		^^pair_key_value(Pair, Key, _),
		% Parsed names are already strings. Supplied names must use one representation.
		(	Source == parsed ->
			true
		;	^^json_string(Key)
		),
		pair_keys(Pairs, Source, Keys).

	base64url_atom_bytes(Atom, Bytes) :-
		atom(Atom),
		!,
		atom_codes(Atom, Codes),
		base64url_no_padding::parse(codes(Codes), Bytes).
	base64url_atom_bytes(Atom, Bytes) :-
		base64url_no_padding::generate(codes(Codes), Bytes),
		atom_codes(Atom, Codes).

	atom_bytes(Atom, Bytes) :-
		atom_codes(Atom, Codes),
		codes_to_bytes(Codes, Bytes).

	bytes_atom(Bytes, Atom) :-
		bytes_to_codes(Bytes, Codes),
		atom_codes(Atom, Codes).

:- end_category.


:- category(jwt_helpers,
	extends(jwt_helpers(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt_helpers category using atoms for JSON text.'
	]).

:- end_category.
