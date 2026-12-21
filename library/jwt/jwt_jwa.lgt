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


:- object(jwt_jwa(_Representation_),
	imports(jwt_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JSON Web Algorithm metadata and header helpers.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(header_algorithm/2).
	:- mode(header_algorithm(+term, -atom), one_or_error).
	:- info(header_algorithm/2, [
		comment is 'Extracts and validates the JWT header algorithm.',
		argnames is ['Header', 'Algorithm'],
		exceptions is [
			'``Header`` does not contain a valid ``alg`` member' - domain_error(jwt_header, 'Header')
		]
	]).

	:- public(header_key_id/2).
	:- mode(header_key_id(+term, -term), zero_or_one).
	:- info(header_key_id/2, [
		comment is 'Extracts the optional key identifier from a JWT header.',
		argnames is ['Header', 'KeyId']
	]).

	:- public(validate_header/1).
	:- mode(validate_header(+term), one_or_error).
	:- info(validate_header/1, [
		comment is 'Validates a JWT header object and rejects unsupported critical header parameters.',
		argnames is ['Header'],
		exceptions is [
			'``Header`` contains a non-string ``kid`` or unsupported critical header parameters' - domain_error(jwt_header, 'Header'),
			'``Header`` is not a JSON object or contains duplicate member names' - domain_error(jwt_json_object, 'Header')
		]
	]).

	:- public(validate_header_fields/1).
	:- mode(validate_header_fields(+term), one_or_error).
	:- info(validate_header_fields/1, [
		comment is 'Checks the optional key identifier and critical parameters after compact decoding has checked the object and its member names.',
		argnames is ['Header'],
		exceptions is [
			'``Header`` contains a non-string ``kid`` or unsupported critical header parameters' - domain_error(jwt_header, 'Header')
		]
	]).

	:- public(allowed_algorithm/2).
	:- mode(allowed_algorithm(+atom, +list(compound)), one_or_error).
	:- info(allowed_algorithm/2, [
		comment is 'Validates that an algorithm is supported and allowed by the options.',
		argnames is ['Algorithm', 'Options'],
		exceptions is [
			'``Algorithm`` is unsupported or disallowed by ``Options``' - domain_error(jwt_algorithm, 'Algorithm')
		]
	]).

	:- public(supported_algorithm/1).
	:- mode(supported_algorithm(+atom), zero_or_one).
	:- info(supported_algorithm/1, [
		comment is 'Succeeds when the algorithm is supported by this library.',
		argnames is ['Algorithm']
	]).

	:- public(key_type/2).
	:- mode(key_type(+atom, -atom), zero_or_one).
	:- info(key_type/2, [
		comment is 'Maps a supported algorithm to the required JWK key type.',
		argnames is ['Algorithm', 'KeyType']
	]).

	:- public(hmac_hash/2).
	:- mode(hmac_hash(+atom, -object_identifier), zero_or_one).
	:- info(hmac_hash/2, [
		comment is 'Maps a supported HMAC algorithm to its hash object.',
		argnames is ['Algorithm', 'Hash']
	]).

	:- uses(list, [
		member/2
	]).

	validate_header(Header) :-
		^^json_object(Header),
		validate_header_fields(Header).

	validate_header_fields(Header) :-
		% No critical extensions are supported, so the presence of crit suffices.
		(	\+ ^^json_member(crit, Header, _),
			(	^^json_member(kid, Header, Value) ->
				key_id(Value, _)
			;	true
			) ->
			true
		; 	domain_error(jwt_header, Header)
		).

	header_algorithm(Header, Algorithm) :-
		(	^^json_atom_member(alg, Header, Algorithm) ->
			true
		;	domain_error(jwt_header, Header)
		).

	header_key_id(Header, KeyId) :-
		^^json_member(kid, Header, Value),
		key_id(Value, KeyId).

	key_id(Value, KeyId) :-
		^^json_string(Value),
		!,
		KeyId = Value.
	% Callers using atoms can supply an explicit string for a literal "{}" or "[]".
	key_id(codes(Codes), KeyId) :-
		_Representation_ == atom,
		type::valid(codes, Codes),
		atom_codes(KeyId, Codes).

	allowed_algorithm(Algorithm, Options) :-
		( 	Algorithm == none ->
			^^option(allow_none(true), Options),
			expected_algorithm(Algorithm, Options)
		; 	supported_algorithm(Algorithm) ->
			^^option(allow_algorithms(Algorithms), Options),
			member(Algorithm, Algorithms),
			expected_algorithm(Algorithm, Options)
		; 	fail
		),
		!.
	allowed_algorithm(Algorithm, _Options) :-
		domain_error(jwt_algorithm, Algorithm).

	supported_algorithm('HS256').
	supported_algorithm('RS256').
	supported_algorithm('ES256').

	key_type('HS256', 'oct').
	key_type('RS256', 'RSA').
	key_type('ES256', 'EC').

	hmac_hash('HS256', sha256).

	expected_algorithm(Algorithm, Options) :-
		( 	^^option(algorithm(Expected), Options) ->
			( 	Algorithm == Expected ->
				true
			; 	domain_error(jwt_algorithm, Algorithm)
			)
		; 	true
		).

:- end_object.


:- object(jwt_jwa,
	extends(jwt_jwa(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt_jwa object using atoms for JSON text.'
	]).

:- end_object.
