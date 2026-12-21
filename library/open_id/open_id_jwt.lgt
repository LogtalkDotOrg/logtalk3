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


:- object(open_id_jwt(_Representation_),
	imports(open_id_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JWT parsing and ID-token verification helpers.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(decode/3).
	:- mode(decode(+atom, -term, -term), one_or_error).
	:- info(decode/3, [
		comment is 'Decodes a JWT into its header and claims JSON terms without verifying the signature.',
		argnames is ['Token', 'Header', 'Claims'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(verify_id_token/5).
	:- mode(verify_id_token(+atom, +compound, +term, -term, +list(compound)), zero_or_one_or_error).
	:- info(verify_id_token/5, [
		comment is 'Verifies an ID-token signature and claims using the given provider metadata and JWKS.',
		argnames is ['Token', 'Provider', 'JWKSet', 'Claims', 'Options'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(open_id_text_representation, 'Representation'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64),
			'The JWT header lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(open_id_jwt_algorithm, 'Algorithm'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'JWKSet'),
			'No compatible key exists for the JWT header' - existence_error(jwt_jwk, 'Header'),
			'The selected JWK is not a supported public key' - domain_error(jwt_jwk_public_key, 'Key'),
			'The ES256 signature is not 64 bytes long' - domain_error(jwt_es256_signature, 'Signature'),
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable'),
			'The ``iss`` claim does not match the provider issuer' - domain_error(open_id_claim(iss), 'Value'),
			'A required OpenID ID-token claim is missing' - domain_error(open_id_claims, missing('Name')),
			'The expected audience option is missing' - domain_error(open_id_claims, missing(expected_audience)),
			'An OpenID ID-token claim has an invalid value' - domain_error(open_id_claim('Name'), 'Value'),
			'An OpenID ID-token time claim value is not a number' - type_error(time_number, 'Name'-'Time')
		]
	]).

	:- public(verify_id_token_with_key_source/5).
	:- meta_predicate(verify_id_token_with_key_source(*, *, *, 4, *)).
	:- mode(verify_id_token_with_key_source(+atom, +compound, -term, +callable, +list(compound)), zero_or_one_or_error).
	:- info(verify_id_token_with_key_source/5, [
		comment is 'Verifies an ID token using a trusted verification-key closure and already merged OpenID options. The closure can return a list of keys in the caller representation or either tagged result accepted by ``jwt::verify_with_key_source/5``.',
		argnames is ['Token', 'Provider', 'Claims', 'KeySource', 'Options'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(open_id_text_representation, 'Representation'),
			'An option passed to the JWT verifier is invalid' - domain_error(option, 'Option'),
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` or a verification key contains invalid Base64URL data' - representation_error(base64),
			'The decoded header or payload contains invalid JSON' - domain_error(json, codes('Codes')),
			'The decoded header or claims term is not a JSON object or contains duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'The header lacks a valid ``alg``, contains a non-string ``kid``, or includes ``crit``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(open_id_jwt_algorithm, 'Algorithm'),
			'``KeySource`` is a variable' - instantiation_error,
			'``KeySource`` is neither a variable nor a callable term' - type_error(callable, 'KeySource'),
			'No compatible key exists for the JWT header' - existence_error(jwt_jwk, 'Header'),
			'The selected JWK is not a supported public key' - domain_error(jwt_jwk_public_key, 'Key'),
			'The key source rejects a short RS256 signature' - domain_error(open_id_id_token_signature, invalid_length('Length')),
			'The ES256 signature is not 64 bytes long' - domain_error(jwt_es256_signature, 'Signature'),
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable'),
			'A required ID-token claim is missing' - domain_error(open_id_claims, missing('Name')),
			'The expected audience is missing' - domain_error(open_id_claims, missing(expected_audience)),
			'An ID-token claim has an invalid value' - domain_error(open_id_claim('Name'), 'Value'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time')
		]
	]).

	:- public(check_id_token_signature/2).
	:- mode(check_id_token_signature(+term, +list(byte)), one_or_error).
	:- info(check_id_token_signature/2, [
		comment is 'Checks the signature length for the algorithm in an already validated ID-token header.',
		argnames is ['Header', 'Signature'],
		exceptions is [
			'The RS256 signature is shorter than the minimum supported key size' - domain_error(open_id_id_token_signature, invalid_length('Length')),
			'The ES256 signature is not 64 bytes long' - domain_error(jwt_es256_signature, 'Signature')
		]
	]).

	:- uses(list, [
		length/2, memberchk/2, valid/1 as is_list/1
	]).

	:- uses(os, [
		time_stamp/1
	]).

	decode(Token, Header, Claims) :-
		jwt(_Representation_)::decode(Token, Header, Claims).

	check_id_token_signature(Header, Signature) :-
		jwt_jwa(_Representation_)::header_algorithm(Header, Algorithm),
		check_signature_length(Algorithm, Signature).

	check_signature_length('RS256', Signature) :-
		length(Signature, Length),
		(	Length >= 256 ->
			true
		;	domain_error(open_id_id_token_signature, invalid_length(Length))
		).
	check_signature_length('ES256', Signature) :-
		(	length(Signature, 64) ->
			true
		;	domain_error(jwt_es256_signature, Signature)
		).

	verify_id_token(Token, Provider, JWKSet, Claims, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		jwt_options(MergedOptions, JWTOptions),
		catch(
			jwt(codes)::verify_with_key_source(Token, _Header, Parsed, supplied_keys(JWKSet), JWTOptions),
			Error,
			verification_error(Error)
		),
		validate_claims(Parsed, Provider, MergedOptions),
		^^convert_json(codes, _Representation_, Parsed, Claims).

	% Only the header crosses the representation boundary for a supplied set.
	% Selection errors already contain the caller's terms.
	supplied_keys(JWKSet, ParsedHeader, _Signature, _Options, Keys) :-
		catch(select_supplied_keys(JWKSet, ParsedHeader, Keys), Error, throw(selection_error(Error))).

	select_supplied_keys(JWKSet, ParsedHeader, Keys) :-
		(	^^is_jwk_set(JWKSet) ->
			^^convert_json(codes, _Representation_, ParsedHeader, Header),
			jwt_jwks(_Representation_)::candidates_for_validated_header(JWKSet, Header, Candidates),
			Keys = jwks(_Representation_, Candidates)
		;	^^convert_json(_Representation_, codes, JWKSet, Key),
			Keys = [Key]
		).

	verify_id_token_with_key_source(Token, Provider, Claims, KeySource, Options) :-
		^^check_representation,
		jwt_options(Options, JWTOptions),
		catch(
			jwt(codes)::verify_with_key_source(Token, _Header, Parsed, caller_keys(KeySource), JWTOptions),
			Error,
			verification_error(Error)
		),
		validate_claims(Parsed, Provider, Options),
		^^convert_json(codes, _Representation_, Parsed, Claims).

	:- meta_predicate(caller_keys(4, *, *, *, *)).
	caller_keys(KeySource, ParsedHeader, Signature, Options, Keys) :-
		^^convert_json(codes, _Representation_, ParsedHeader, Header),
		call(KeySource, Header, Signature, Options, Selected),
		% Tagged results carry their own representation or already prepared PEMs.
		(	nonvar(Selected), (Selected = jwks(_, _); Selected = public_keys(_, _)) ->
			Keys = Selected
		;	^^convert_json(_Representation_, codes, Selected, Keys)
		).

	verification_error(selection_error(Error)) :-
		throw(Error).
	verification_error(error(domain_error(jwt_algorithm, Algorithm), _)) :-
		domain_error(open_id_jwt_algorithm, Algorithm).
	verification_error(error(domain_error(jwt_claim(Name), Parsed), _)) :-
		memberchk(Name, [iss, sub, jti, aud]),
		invalid_claim(Name, Parsed).
	verification_error(Error) :-
		^^json_error(Error).

	jwt_options(Options, [allow_missing_exp(true)| JWTOptions]) :-
		jwt_options_(Options, JWTOptions).

	jwt_options_([], []).
	jwt_options_([Option| Options], JWTOptions) :-
		(	jwt_option(Option) ->
			JWTOptions = [Option| JWTOptionsTail]
		;	JWTOptions = JWTOptionsTail
		),
		jwt_options_(Options, JWTOptionsTail).

	jwt_option(allow_algorithms(_)).
	jwt_option(clock_skew(_)).
	jwt_option(now(_)).
	jwt_option(openssl_executable(_)).
	jwt_option(openssl_arguments(_)).

	validate_claims(Object, Provider, Options) :-
		% Extract the verified JWT members once for all OpenID claim checks.
		^^json_object_pairs(Object, Pairs),
		Claims = json(Pairs),
		^^provider_property(Provider, issuer, Issuer),
		required_claim_value(iss, Claims, Issuer),
		required_claim(sub, Claims, Subject),
		(	^^nonempty_string(Subject) ->
			true
		;	invalid_claim(sub, Subject)
		),
		expected_audience(Options, Audience),
		required_claim(aud, Claims, AudienceClaim),
		^^option(trusted_audiences(TrustedAudiences), Options),
		validate_audience(AudienceClaim, Audience, TrustedAudiences),
		validate_authorized_party(AudienceClaim, Claims, Audience),
		validate_nonce(Claims, Options),
		current_time(Options, Now),
		^^option(clock_skew(ClockSkew), Options),
		validate_time_claim(exp, Claims, Now, ClockSkew, expiration),
		validate_optional_time_claim(nbf, Claims, Now, ClockSkew, not_before),
		validate_iat(Claims, Now, ClockSkew),
		validate_required_claims(Claims, Options).

	required_claim_value(Name, Claims, Expected) :-
		required_claim(Name, Claims, Value),
		(	atom(Expected), ^^parsed_text(Expected, Value) ->
			true
		;	invalid_claim(Name, Value)
		).

	invalid_claim(Name, Parsed) :-
		^^convert_json(codes, _Representation_, Parsed, Value),
		domain_error(open_id_claim(Name), Value).

	required_claim(Name, Claims, Value) :-
		(	^^parsed_member(Name, Claims, Value) ->
			true
		;	domain_error(open_id_claims, missing(Name))
		).

	expected_audience(Options, Audience) :-
		(	^^option(expected_audience(Audience), Options) ->
			true
		;	^^option(client_id(Audience), Options) ->
			true
		;	domain_error(open_id_claims, missing(expected_audience))
		).

	validate_audience(Audience, Expected, _Trusted) :-
		^^parsed_text(Expected, Audience),
		!.
	validate_audience(Audiences, Expected, Trusted) :-
		is_list(Audiences),
		^^parsed_text(Expected, Text),
		memberchk(Text, Audiences),
		trusted_audiences(Audiences, [Expected| Trusted]),
		!.
	validate_audience(Audience, _Expected, _Trusted) :-
		invalid_claim(aud, Audience).

	trusted_audiences([], _Trusted).
	trusted_audiences([Text| Audiences], Trusted) :-
		^^parsed_text(Audience, Text),
		memberchk(Audience, Trusted),
		trusted_audiences(Audiences, Trusted).

	validate_authorized_party(Audience, Claims, Expected) :-
		(	(Audience = [_,_| _]; ^^parsed_member(azp, Claims, _)) ->
			required_claim_value(azp, Claims, Expected)
		;	true
		).

	validate_nonce(Claims, Options) :-
		(	^^option(expected_nonce(ExpectedNonce), Options) ->
			required_claim_value(nonce, Claims, ExpectedNonce)
		;	true
		).

	current_time(Options, Now) :-
		(	^^option(now(Now), Options) ->
			true
		;	time_stamp(Now)
		).

	validate_time_claim(Name, Claims, Now, ClockSkew, Kind) :-
		required_claim(Name, Claims, Time),
		validate_time_number(Name, Time),
		(	Kind == expiration ->
			(	Now < Time + ClockSkew ->
				true
			;	domain_error(open_id_claim(Name), Time)
			)
		;	Kind == not_before ->
			(	Now + ClockSkew >= Time ->
				true
			;	domain_error(open_id_claim(Name), Time)
			)
		;	domain_error(open_id_time_claim_kind, Kind)
		).

	validate_optional_time_claim(Name, Claims, Now, ClockSkew, Kind) :-
		(	^^parsed_member(Name, Claims, _) ->
			validate_time_claim(Name, Claims, Now, ClockSkew, Kind)
		;	true
		).

	validate_iat(Claims, Now, ClockSkew) :-
		required_claim(iat, Claims, IssuedAt),
		validate_time_number(iat, IssuedAt),
		(	IssuedAt =< Now + ClockSkew ->
			true
		;	domain_error(open_id_claim(iat), IssuedAt)
		).

	validate_time_number(Name, Time) :-
		(	number(Time) ->
			true
		;	^^convert_json(codes, _Representation_, Time, Value),
			type_error(time_number, Name-Value)
		).

	validate_required_claims(Claims, Options) :-
		^^option(required_claims(RequiredClaims), Options),
		validate_required_claims_(RequiredClaims, Claims).

	validate_required_claims_([], _Claims).
	validate_required_claims_([Claim| Claims], JSON) :-
		(	^^parsed_member(Claim, JSON, _) ->
			validate_required_claims_(Claims, JSON)
		;	domain_error(open_id_claims, missing(Claim))
		).

:- end_object.


:- object(open_id_jwt,
	extends(open_id_jwt(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default open_id_jwt object using atoms for JSON text.'
	]).

:- end_object.
