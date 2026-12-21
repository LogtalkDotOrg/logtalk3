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


:- object(jwt_jws(_Representation_),
	imports(jwt_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JWS signing input construction and signature algorithm dispatch.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(verify/5).
	:- mode(verify(+atom, +atom, +list(byte), +term, +list(compound)), zero_or_one_or_error).
	:- info(verify/5, [
		comment is 'Verifies a JWS signature for a signing input, algorithm, key, and options.',
		argnames is ['Algorithm', 'SigningInput', 'Signature', 'Key', 'Options'],
		exceptions is [
			'``Algorithm`` is unsupported' - domain_error(jwt_algorithm, 'Algorithm'),
			'``Key`` is not a valid symmetric key' - domain_error(jwt_symmetric_key, 'Key'),
			'``Key`` is not a supported public JWK for the given algorithm' - domain_error(jwt_jwk_public_key, 'Key'),
			'``Signature`` is not a 64-byte raw ES256 signature' - domain_error(jwt_es256_signature, 'Signature'),
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable')
		]
	]).

	:- public(sign/5).
	:- mode(sign(+term, +term, +term, -atom, +list(compound)), one_or_error).
	:- info(sign/5, [
		comment is 'Signs claims as a compact JWT using the given header, key, and options.',
		argnames is ['Header', 'Claims', 'Key', 'Token', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Header`` does not contain a valid ``alg`` member' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'``Header`` or ``Claims`` is not an object or has duplicate or incorrectly represented member names' - domain_error(jwt_json_object, 'HeaderOrClaims'),
			'A registered string or audience claim has an invalid type' - domain_error(jwt_claim('Name'), 'Value'),
			'``Header`` or ``Claims`` cannot be encoded as JSON' - domain_error(json_sink, 'HeaderOrClaims'),
			'``Key`` is not a valid symmetric key' - domain_error(jwt_symmetric_key, 'Key'),
			'``Algorithm`` is not a supported signing algorithm' - domain_error(jwt_signing_algorithm, 'Algorithm')
		]
	]).

	:- public(sign_payload/5).
	:- mode(sign_payload(+term, +term, +term, -atom, +list(compound)), one_or_error).
	:- info(sign_payload/5, [
		comment is 'Signs a payload JSON term as a compact JWS using the given header, key, and options.',
		argnames is ['Header', 'Payload', 'Key', 'Token', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Header`` does not contain a valid ``alg`` member' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'``Header`` is not an object or has duplicate or incorrectly represented member names' - domain_error(jwt_json_object, 'Header'),
			'``Header`` or ``Payload`` cannot be encoded as JSON' - domain_error(json_sink, 'HeaderOrPayload'),
			'``Key`` is not a valid symmetric key' - domain_error(jwt_symmetric_key, 'Key'),
			'``Algorithm`` is not a supported signing algorithm' - domain_error(jwt_signing_algorithm, 'Algorithm')
		]
	]).

	verify(Algorithm, SigningInput, Signature, Key, Options) :-
		(	Algorithm == none ->
			^^option(allow_none(true), Options),
			Signature == []
		;	jwt_jwa(_Representation_)::hmac_hash(Algorithm, Hash) ->
			jwt_jwk(_Representation_)::symmetric_key_bytes(Key, KeyBytes),
			atom_codes(SigningInput, MessageBytes),
			hmac::digest(Hash, KeyBytes, MessageBytes, ExpectedSignature),
			ExpectedSignature == Signature
		;	jwt_jwa(_Representation_)::key_type(Algorithm, Type) ->
			(	^^json_atom_member(kty, Key, Type) ->
				jwt_jwk(_Representation_)::public_key_pem(Key, PEM)
			;	domain_error(jwt_jwk_public_key, Key)
			),
			jwt_openssl::verify(Algorithm, PEM, SigningInput, Signature, Options)
		;	domain_error(jwt_algorithm, Algorithm)
		).

	sign(Header, Claims, Key, Token, Options) :-
		^^check_representation,
		^^signing_object([iss, sub, jti, aud], Claims, Payload),
		sign_payload(Header, Payload, Key, Token, Options).

	sign_payload(Header, Payload, Key, Token, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		jwt_jwa(_Representation_)::validate_header(Header),
		jwt_jwa(_Representation_)::header_algorithm(Header, Algorithm),
		jwt_jwa(_Representation_)::allowed_algorithm(Algorithm, MergedOptions),
		jwt_compact(_Representation_)::signing_input(Header, Payload, _HeaderSegment, SigningInput),
		signature(Algorithm, SigningInput, Key, Signature, MergedOptions),
		jwt_compact(_Representation_)::compact(_HeaderSegment, SigningInput, Signature, Token).

	signature(none, _SigningInput, _Key, [], Options) :-
		^^option(allow_none(true), Options),
		!.
	signature(Algorithm, SigningInput, Key, Signature, _Options) :-
		jwt_jwa(_Representation_)::hmac_hash(Algorithm, Hash),
		!,
		jwt_jwk(_Representation_)::symmetric_key_bytes(Key, KeyBytes),
		^^atom_bytes(SigningInput, MessageBytes),
		hmac::digest(Hash, KeyBytes, MessageBytes, Signature).
	signature(Algorithm, _SigningInput, _Key, _Signature, _Options) :-
		domain_error(jwt_signing_algorithm, Algorithm).

:- end_object.


:- object(jwt_jws,
	extends(jwt_jws(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt_jws object using atoms for JSON text.'
	]).

:- end_object.
