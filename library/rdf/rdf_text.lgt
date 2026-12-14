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


:- object(rdf_text(_Representation_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Conversion and validation of RDF literal lexical forms.',
		parameters is [
			'Representation' - 'One of atom, chars, or codes.'
		]
	]).

	:- public(valid/1).
	:- mode(valid(@term), zero_or_one_or_error).
	:- info(valid/1, [
		comment is 'True when the argument is valid text in the selected representation.',
		argnames is ['Text'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation')
		]
	]).

	:- public(check_representation/0).
	:- mode(check_representation, one_or_error).
	:- info(check_representation/0, [
		comment is 'Checks the selected text representation.',
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation')
		]
	]).

	:- public(to_codes/2).
	:- mode(to_codes(+nonvar, -list(integer)), zero_or_one_or_error).
	:- info(to_codes/2, [
		comment is 'Converts text to character codes.',
		argnames is ['Text', 'Codes'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation')
		]
	]).

	:- public(from_codes/2).
	:- mode(from_codes(+list(integer), -text), zero_or_one_or_error).
	:- info(from_codes/2, [
		comment is 'Converts character codes to the selected representation.',
		argnames is ['Codes', 'Text'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(to_native_codes/2).
	:- mode(to_native_codes(+nonvar, -list(integer)), zero_or_one_or_error).
	:- info(to_native_codes/2, [
		comment is 'Converts text to codes used by RDF syntax streams.',
		argnames is ['Text', 'Codes'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation')
		]
	]).

	:- public(from_native_codes/2).
	:- mode(from_native_codes(+list(integer), -nonvar), zero_or_one_or_error).
	:- info(from_native_codes/2, [
		comment is 'Converts codes from an RDF syntax stream to text.',
		argnames is ['Codes', 'Text'],
		exceptions is [
			'The ``Representation`` parameter is a variable, or a UTF-8 input octet is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A UTF-8 input octet is not an evaluable arithmetic expression' - type_error(evaluable, 'Culprit'),
			'A UTF-8 input octet used in a bitwise operation is not an integer' - type_error(integer, 'Culprit'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	valid(Text) :-
		check_representation,
		ground(Text),
		valid_text(_Representation_, Text).

	check_representation :-
		(	var(_Representation_) ->
			instantiation_error
		;	(	_Representation_ == atom
			;	_Representation_ == chars
			;	_Representation_ == codes
			) ->
			true
		;	domain_error(text_representation, _Representation_)
		).

	valid_text(atom, Text) :-
		atom(Text).
	valid_text(chars, Text) :-
		type::valid(chars, Text),
		chars_codes(Text, Codes),
		utf_8_character_set::codes_to_bytes(Codes, _).
	valid_text(codes, Codes) :-
		utf_8_character_set::codes_to_bytes(Codes, _).

	to_codes(Text, Codes) :-
		valid(Text),
		text_codes(_Representation_, Text, Codes).

	text_codes(atom, Atom, Codes) :-
		atom_codes(Atom, Codes).
	text_codes(chars, Chars, Codes) :-
		chars_codes(Chars, Codes).
	text_codes(codes, Codes, Codes).

	from_codes(Codes, Text) :-
		check_representation,
		ground(Codes),
		utf_8_character_set::codes_to_bytes(Codes, _),
		codes_text(_Representation_, Codes, Text).

	codes_text(atom, Codes, Atom) :-
		atom_codes(Atom, Codes).
	codes_text(chars, Codes, Chars) :-
		codes_chars(Codes, Chars).
	codes_text(codes, Codes, Codes).

	to_native_codes(Text, Native) :-
		to_codes(Text, Codes),
		(	_Representation_ \== atom,
			current_logtalk_flag(unicode, unsupported) ->
			utf_8_character_set::codes_to_bytes(Codes, Native)
		;	Native = Codes
		).

	from_native_codes(Native, Text) :-
		(	_Representation_ \== atom,
			current_logtalk_flag(unicode, unsupported) ->
			utf_8_character_set::bytes_to_codes(Native, Codes)
		;	Codes = Native
		),
		from_codes(Codes, Text).

	chars_codes([], []).
	chars_codes([Char| Chars], [Code| Codes]) :-
		char_code(Char, Code),
		chars_codes(Chars, Codes).

	codes_chars([], []).
	codes_chars([Code| Codes], [Char| Chars]) :-
		char_code(Char, Code),
		codes_chars(Codes, Chars).

:- end_object.


:- object(rdf_text,
	extends(rdf_text(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF literal text using atoms.'
	]).

:- end_object.
