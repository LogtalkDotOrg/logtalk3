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


:- object(jwt_jwk(_Representation_),
	imports(jwt_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JSON Web Key normalization and key material helpers.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(public_key_pem/2).
	:- mode(public_key_pem(+term, -atom), one_or_error).
	:- info(public_key_pem/2, [
		comment is 'Converts a supported JWK public key into PEM SubjectPublicKeyInfo text.',
		argnames is ['Key', 'PEM'],
		exceptions is [
			'``Key`` is not a supported RSA or P-256 EC public JWK' - domain_error(jwt_jwk_public_key, 'Key'),
			'``Key`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(symmetric_key_bytes/2).
	:- mode(symmetric_key_bytes(+term, -list(byte)), one_or_error).
	:- info(symmetric_key_bytes/2, [
		comment is 'Extracts symmetric key bytes from an atom, byte wrapper, or octet JWK.',
		argnames is ['Key', 'Bytes'],
		exceptions is [
			'``Key`` is not an atom, byte wrapper, or octet JWK with Base64URL key material' - domain_error(jwt_symmetric_key, 'Key'),
			'``Key`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(compatible_key/2).
	:- mode(compatible_key(+term, +atom), zero_or_one).
	:- info(compatible_key/2, [
		comment is 'Succeeds when a key is compatible with the requested JWT algorithm.',
		argnames is ['Key', 'Algorithm']
	]).

	:- uses(list, [
		length/2
	]).

	public_key_pem(Key, PEM) :-
		jwt_der(_Representation_)::public_key_pem(Key, PEM).

	symmetric_key_bytes(Key, Bytes) :-
		atom(Key),
		!,
		^^atom_bytes(Key, Bytes),
		valid_symmetric_key_bytes(Key, Bytes).
	symmetric_key_bytes(bytes(Bytes), Bytes) :-
		byte_list(Bytes),
		valid_symmetric_key_bytes(bytes(Bytes), Bytes),
		!.
	symmetric_key_bytes(Key, Bytes) :-
		^^json_atom_member(kty, Key, 'oct'),
		^^json_atom_member(k, Key, Encoded),
		^^base64url_atom_bytes(Encoded, Bytes),
		!,
		valid_symmetric_key_bytes(Key, Bytes).
	symmetric_key_bytes(Key, _) :-
		domain_error(jwt_symmetric_key, Key).

	compatible_key(Key, 'HS256') :-
		( 	atom(Key),
			^^atom_bytes(Key, Bytes),
			symmetric_key_bytes_length(Bytes)
		; 	Key = bytes(Bytes),
			byte_list(Bytes),
			symmetric_key_bytes_length(Bytes)
		; 	^^json_atom_member(kty, Key, 'oct'),
			^^json_atom_member(k, Key, Encoded),
			catch((^^base64url_atom_bytes(Encoded, Bytes), symmetric_key_bytes_length(Bytes)), _, fail)
		),
		!.
	compatible_key(Key, Algorithm) :-
		jwt_der(_Representation_)::valid_public_key(Key, Algorithm).

	byte_list([]).
	byte_list([Byte| Bytes]) :-
		integer(Byte),
		0 =< Byte,
		Byte =< 255,
		byte_list(Bytes).

	valid_symmetric_key_bytes(_Key, Bytes) :-
		symmetric_key_bytes_length(Bytes),
		!.
	valid_symmetric_key_bytes(Key, _Bytes) :-
		domain_error(jwt_symmetric_key, Key).

	symmetric_key_bytes_length(Bytes) :-
		length(Bytes, Length),
		Length >= 32.

:- end_object.


:- object(jwt_jwk,
	extends(jwt_jwk(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt_jwk object using atoms for JSON text.'
	]).

:- end_object.
