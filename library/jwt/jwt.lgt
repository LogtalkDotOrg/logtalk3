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


:- object(jwt(_Representation_),
	imports(jwt_helpers(_Representation_))).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Facade predicates for parsing, signing, verifying, and validating JSON Web Tokens.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(decode/3).
	:- mode(decode(+atom, -term, -term), one_or_error).
	:- info(decode/3, [
		comment is 'Decodes a compact JWT into header and claims JSON terms without verifying the signature.',
		argnames is ['Token', 'Header', 'Claims'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(decode/5).
	:- mode(decode(+atom, -term, -term, -list(byte), -atom), one_or_error).
	:- info(decode/5, [
		comment is 'Decodes a compact JWT into header, claims, signature bytes, and signing input.',
		argnames is ['Token', 'Header', 'Claims', 'Signature', 'SigningInput'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(header/2).
	:- mode(header(+atom, -term), one_or_error).
	:- info(header/2, [
		comment is 'Decodes only the JWT header JSON term.',
		argnames is ['Token', 'Header'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(claims/2).
	:- mode(claims(+atom, -term), one_or_error).
	:- info(claims/2, [
		comment is 'Decodes only the JWT claims JSON term.',
		argnames is ['Token', 'Claims'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(claim/3).
	:- mode(claim(+term, +atom, -term), zero_or_one).
	:- info(claim/3, [
		comment is 'Looks up a claim value by name in a claims JSON term.',
		argnames is ['Claims', 'Name', 'Value']
	]).

	:- public(peek_algorithm/2).
	:- mode(peek_algorithm(+atom, -atom), one_or_error).
	:- info(peek_algorithm/2, [
		comment is 'Decodes the JWT header and returns its algorithm.',
		argnames is ['Token', 'Algorithm'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64),
			'The decoded JWT header does not contain a valid ``alg`` member' - domain_error(jwt_header, 'Header')
		]
	]).

	:- public(peek_key_id/2).
	:- mode(peek_key_id(+atom, -term), zero_or_one).
	:- info(peek_key_id/2, [
		comment is 'Decodes the JWT header and returns its optional key identifier.',
		argnames is ['Token', 'KeyId']
	]).

	:- public(verify/4).
	:- mode(verify(+atom, +term, -term, +list(compound)), zero_or_one_or_error).
	:- info(verify/4, [
		comment is 'Verifies a compact JWT using a key or JWK Set and returns the claims.',
		argnames is ['Token', 'KeyOrJWKSet', 'Claims', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64),
			'The decoded JWT header lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``KeyOrJWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'KeyOrJWKSet'),
			'No compatible key exists for the JWT header' - existence_error(jwt_jwk, 'Header'),
			'``KeyOrJWKSet`` is not a valid symmetric key' - domain_error(jwt_symmetric_key, 'KeyOrJWKSet'),
			'``KeyOrJWKSet`` is not a supported public JWK' - domain_error(jwt_jwk_public_key, 'KeyOrJWKSet'),
			'The ES256 signature is not 64 bytes long' - domain_error(jwt_es256_signature, 'Signature'),
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable'),
			'A required claim is missing' - domain_error(jwt_claims, missing('Name')),
			'A claim has an invalid value' - domain_error(jwt_claim('Name'), 'Value'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time')
		]
	]).

	:- public(verify/5).
	:- mode(verify(+atom, -term, -term, +term, +list(compound)), zero_or_one_or_error).
	:- info(verify/5, [
		comment is 'Verifies a compact JWT using a key or JWK Set and returns the header and claims.',
		argnames is ['Token', 'Header', 'Claims', 'KeyOrJWKSet', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64),
			'The decoded JWT header lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``KeyOrJWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'KeyOrJWKSet'),
			'No compatible key exists for the JWT header' - existence_error(jwt_jwk, 'Header'),
			'``KeyOrJWKSet`` is not a valid symmetric key' - domain_error(jwt_symmetric_key, 'KeyOrJWKSet'),
			'``KeyOrJWKSet`` is not a supported public JWK' - domain_error(jwt_jwk_public_key, 'KeyOrJWKSet'),
			'The ES256 signature is not 64 bytes long' - domain_error(jwt_es256_signature, 'Signature'),
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable'),
			'A required claim is missing' - domain_error(jwt_claims, missing('Name')),
			'A claim has an invalid value' - domain_error(jwt_claim('Name'), 'Value'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time')
		]
	]).

	:- public(verify_with_key_source/5).
	:- meta_predicate(verify_with_key_source(*, *, *, 4, *)).
	:- mode(verify_with_key_source(+atom, -term, -term, +callable, +list(compound)), zero_or_one_or_error).
	:- info(verify_with_key_source/5, [
		comment is 'Verifies a compact JWT using a trusted closure that receives the unauthenticated header, signature bytes, and merged options. The closure returns a list of keys, selected JWK Set candidates as ``jwks(Representation, Keys)``, or validated public keys as ``public_keys(Algorithm, PEMs)``. Candidates are tried in list order.',
		argnames is ['Token', 'Header', 'Claims', 'KeySource', 'Options'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(jwt_text_representation, 'Representation'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` or a verification key contains invalid Base64URL data' - representation_error(base64),
			'The decoded header or payload contains invalid JSON' - domain_error(json, codes('Codes')),
			'The decoded header or claims term is not a JSON object or contains duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'The header lacks a valid ``alg``, contains a non-string ``kid``, or includes ``crit``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'``KeySource`` is a variable' - instantiation_error,
			'``KeySource`` is neither a variable nor a callable term' - type_error(callable, 'KeySource'),
			'No JWK Set candidate has usable key material' - existence_error(jwt_jwk, 'Header'),
			'The single key returned by ``KeySource`` is not a valid symmetric key' - domain_error(jwt_symmetric_key, 'Key'),
			'The single key returned by ``KeySource`` is not a supported public JWK' - domain_error(jwt_jwk_public_key, 'Key'),
			'The ES256 signature is not 64 bytes long' - domain_error(jwt_es256_signature, 'Signature'),
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable'),
			'A required claim is missing' - domain_error(jwt_claims, missing('Name')),
			'A claim has an invalid value' - domain_error(jwt_claim('Name'), 'Value'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time')
		]
	]).

	:- public(verify_signature/5).
	:- mode(verify_signature(+atom, +atom, +list(byte), +term, +list(compound)), zero_or_one_or_error).
	:- info(verify_signature/5, [
		comment is 'Verifies a JWS signature for a signing input, algorithm, key, and options.',
		argnames is ['Algorithm', 'SigningInput', 'Signature', 'Key', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Algorithm`` is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'``Key`` is not a valid symmetric key' - domain_error(jwt_symmetric_key, 'Key'),
			'``Key`` is not a supported public JWK' - domain_error(jwt_jwk_public_key, 'Key'),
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
			'``Header`` lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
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
			'``Header`` lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'``Header`` is not an object or has duplicate or incorrectly represented member names' - domain_error(jwt_json_object, 'Header'),
			'``Header`` or ``Payload`` cannot be encoded as JSON' - domain_error(json_sink, 'HeaderOrPayload'),
			'``Key`` is not a valid symmetric key' - domain_error(jwt_symmetric_key, 'Key'),
			'``Algorithm`` is not a supported signing algorithm' - domain_error(jwt_signing_algorithm, 'Algorithm')
		]
	]).

	:- public(validate_claims/3).
	:- mode(validate_claims(+term, +list(compound), +list(compound)), one_or_error).
	:- info(validate_claims/3, [
		comment is 'Validates JWT claims using registered-claim defaults, a policy list, and options.',
		argnames is ['Claims', 'Policy', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'A required claim is missing' - domain_error(jwt_claims, missing('Name')),
			'A claim has an invalid value' - domain_error(jwt_claim('Name'), 'Value'),
			'``Policy`` contains an invalid claim policy' - domain_error(jwt_claim_policy, 'Policy'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time'),
			'``Policy`` contains an invalid time-claim kind' - domain_error(jwt_time_claim_kind, 'Kind')
		]
	]).

	:- public(validate_claim/3).
	:- mode(validate_claim(+term, +compound, +list(compound)), one_or_error).
	:- info(validate_claim/3, [
		comment is 'Validates a single JWT claim policy against a claims JSON term.',
		argnames is ['Claims', 'ClaimPolicy', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'A required claim is missing' - domain_error(jwt_claims, missing('Name')),
			'A claim has an invalid value' - domain_error(jwt_claim('Name'), 'Value'),
			'``ClaimPolicy`` is not a valid claim policy' - domain_error(jwt_claim_policy, 'ClaimPolicy'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time'),
			'``ClaimPolicy`` contains an invalid time-claim kind' - domain_error(jwt_time_claim_kind, 'Kind')
		]
	]).

	decode(Token, Header, Claims) :-
		jwt_compact(_Representation_)::decode(Token, Header, Claims).

	decode(Token, Header, Claims, Signature, SigningInput) :-
		jwt_compact(_Representation_)::decode(Token, Header, Claims, Signature, SigningInput).

	header(Token, Header) :-
		jwt_compact(_Representation_)::header(Token, Header).

	claims(Token, Claims) :-
		jwt_compact(_Representation_)::claims(Token, Claims).

	claim(Claims, Name, Value) :-
		^^check_representation,
		jwt_claims(_Representation_)::claim(Claims, Name, Value).

	peek_algorithm(Token, Algorithm) :-
		header(Token, Header),
		jwt_jwa(_Representation_)::header_algorithm(Header, Algorithm).

	peek_key_id(Token, KeyId) :-
		^^check_representation,
		catch(
			jwt_compact(codes)::header(Token, Header),
			error(domain_error(jwt_json_object, Invalid), _),
			invalid_object(Invalid)
		),
		jwt_jwa(codes)::header_key_id(Header, ParsedId),
		^^convert_json(codes, _Representation_, ParsedId, KeyId).

	verify(Token, KeyOrJWKSet, Claims, Options) :-
		verify(Token, _Header, Claims, KeyOrJWKSet, Options).

	verify(Token, Header, Claims, KeyOrJWKSet, Options) :-
		verify_with_key_source(Token, Header, Claims, verification_keys(KeyOrJWKSet), Options).

	verify_with_key_source(Token, Header, Claims, KeySource, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		catch(
			jwt_compact(codes)::decode(Token, ParsedHeader, ParsedClaims, Signature, SigningInput),
			error(domain_error(jwt_json_object, Invalid), _),
			invalid_object(Invalid)
		),
		^^convert_json(codes, _Representation_, ParsedHeader, Header),
		jwt_jwa(_Representation_)::header_algorithm(Header, Algorithm),
		jwt_jwa(_Representation_)::allowed_algorithm(Algorithm, MergedOptions),
		catch(
			jwt_jwa(codes)::validate_header_fields(ParsedHeader),
			error(domain_error(jwt_header, _), _),
			domain_error(jwt_header, Header)
		),
		once(call(KeySource, Header, Signature, MergedOptions, Keys)),
		verify_signature_with_keys(Keys, Header, Algorithm, SigningInput, Signature, MergedOptions),
		jwt_claims(_Representation_)::validate_verified_claims(ParsedClaims, Claims, MergedOptions).

	verify_signature(Algorithm, SigningInput, Signature, Key, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		jwt_jwa(_Representation_)::allowed_algorithm(Algorithm, MergedOptions),
		jwt_jws(_Representation_)::verify(Algorithm, SigningInput, Signature, Key, MergedOptions).

	sign(HeaderOptions, Claims, Key, Token, Options) :-
		jwt_jws(_Representation_)::sign(HeaderOptions, Claims, Key, Token, Options).

	sign_payload(HeaderOptions, Payload, Key, Token, Options) :-
		jwt_jws(_Representation_)::sign_payload(HeaderOptions, Payload, Key, Token, Options).

	validate_claims(Claims, Policy, Options) :-
		^^check_representation,
		jwt_claims(_Representation_)::validate_claims(Claims, Policy, Options).

	validate_claim(Claims, ClaimPolicy, Options) :-
		^^check_representation,
		jwt_claims(_Representation_)::validate_claim(Claims, ClaimPolicy, Options).

	invalid_object(Parsed) :-
		^^convert_json(codes, _Representation_, Parsed, Object),
		domain_error(jwt_json_object, Object).

	verification_keys(KeyOrJWKSet, Header, _Signature, _Options, Keys) :-
		(	^^is_jwk_set(KeyOrJWKSet) ->
			jwt_jwks(_Representation_)::candidates_for_validated_header(KeyOrJWKSet, Header, Candidates),
			Keys = jwks(_Representation_, Candidates)
		; 	Keys = [KeyOrJWKSet]
		).

	% A malformed JWK in a set is skipped even if it is the only candidate.
	% Preserve key errors for a single key supplied directly or by a closure.
	verify_signature_with_keys(jwks(Representation, Keys), Header, Algorithm, SigningInput, Signature, Options) :-
		!,
		verify_candidates(Keys, Representation, Algorithm, SigningInput, Signature, Options, missing(Header)).
	verify_signature_with_keys(public_keys(Algorithm, PEMs), _, Algorithm, SigningInput, Signature, Options) :-
		!,
		(	Algorithm == 'RS256'; Algorithm == 'ES256'),
		list::member(PEM, PEMs),
		jwt_openssl::verify(Algorithm, PEM, SigningInput, Signature, Options),
		!.
	verify_signature_with_keys([Key], _, Algorithm, SigningInput, Signature, Options) :-
		!,
		jwt_jws(_Representation_)::verify(Algorithm, SigningInput, Signature, Key, Options).
	verify_signature_with_keys(Keys, _, Algorithm, SigningInput, Signature, Options) :-
		verify_candidates(Keys, _Representation_, Algorithm, SigningInput, Signature, Options, failed).

	% Only report a missing key if no candidate had usable key material.
	verify_candidates([], _, _, _, _, _, missing(Header)) :-
		existence_error(jwt_jwk, Header).
	verify_candidates([Key| Keys], Representation, Algorithm, SigningInput, Signature, Options, Previous) :-
		catch(
			(	jwt_jws(Representation)::verify(Algorithm, SigningInput, Signature, Key, Options) ->
				Result = verified
			;	Result = failed
			),
			Error,
			(	invalid_candidate(Error) -> Result = Previous; throw(Error))
		),
		(	Result == verified ->
			true
		;	verify_candidates(Keys, Representation, Algorithm, SigningInput, Signature, Options, Result)
		).

	invalid_candidate(error(domain_error(jwt_jwk_public_key, _), _)).
	invalid_candidate(error(domain_error(jwt_symmetric_key, _), _)).
	invalid_candidate(error(representation_error(base64), _)).

:- end_object.


:- object(jwt,
	extends(jwt(atom))).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt object using atoms for JSON text.'
	]).

:- end_object.
