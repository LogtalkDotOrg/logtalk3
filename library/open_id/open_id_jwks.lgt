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


:- object(open_id_jwks(_Representation_),
	imports(open_id_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JSON Web Key Set parsing and key selection helpers.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(select_key/3).
	:- mode(select_key(+term, +term, -term), one_or_error).
	:- info(select_key/3, [
		comment is 'Selects a matching verification key from a JWK Set for a JWT header.',
		argnames is ['JWKSet', 'Header', 'Key'],
		exceptions is [
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(open_id_jwks, 'JWKSet'),
			'``Header`` lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(open_id_jwt_header, 'Header'),
			'No compatible key exists for ``Header``' - existence_error(open_id_jwk, 'Header')
		]
	]).

	:- public(header_algorithm/2).
	:- mode(header_algorithm(+term, -atom), one_or_error).
	:- info(header_algorithm/2, [
		comment is 'Extracts and validates the JWT header algorithm.',
		argnames is ['Header', 'Algorithm'],
		exceptions is [
			'``Header`` does not contain a valid ``alg`` member' - domain_error(open_id_jwt_header, 'Header')
		]
	]).

	:- public(header_key_id/2).
	:- mode(header_key_id(+term, -term), zero_or_one).
	:- info(header_key_id/2, [
		comment is 'Extracts the optional key identifier from a JWT header.',
		argnames is ['Header', 'KeyId']
	]).

	select_key(JWKSet, Header, Key) :-
		catch(
			jwt_jwks(_Representation_)::select_key(JWKSet, Header, Key, [allow_algorithms(['RS256', 'ES256'])]),
			Error,
			key_selection_error(Error, Header)
		).

	key_selection_error(error(domain_error(jwt_jwks, Culprit), _), _) :-
		domain_error(open_id_jwks, Culprit).
	key_selection_error(error(domain_error(jwt_header, Header), _), Header) :-
		domain_error(open_id_jwt_header, Header).
	key_selection_error(error(domain_error(jwt_json_object, Header), _), Header) :-
		domain_error(open_id_jwt_header, Header).
	key_selection_error(error(domain_error(jwt_algorithm, _), _), Header) :-
		existence_error(open_id_jwk, Header).
	key_selection_error(error(existence_error(jwt_jwk, Header), _), Header) :-
		existence_error(open_id_jwk, Header).
	key_selection_error(Error, _) :-
		throw(Error).

	header_algorithm(Header, Algorithm) :-
		(	^^json_atom_member(alg, Header, Algorithm) ->
			true
		;	domain_error(open_id_jwt_header, Header)
		).

	header_key_id(Header, KeyId) :-
		jwt_jwa(_Representation_)::header_key_id(Header, KeyId).

:- end_object.


:- object(open_id_jwks,
	extends(open_id_jwks(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default open_id_jwks object using atoms for JSON text.'
	]).

:- end_object.
