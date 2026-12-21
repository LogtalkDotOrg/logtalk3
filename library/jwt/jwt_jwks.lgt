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


:- object(jwt_jwks(_Representation_),
	imports(jwt_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JSON Web Key Set validation and key selection helpers.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(validate/1).
	:- mode(validate(+term), one_or_error).
	:- info(validate/1, [
		comment is 'Validates the structure of a JSON Web Key Set and checks that a nonempty set has at least one well-formed key.',
		argnames is ['JWKSet'],
		exceptions is [
			'``JWKSet`` has an invalid structure or contains no well-formed keys' - domain_error(jwt_jwks, 'JWKSet'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object')
		]
	]).

	:- public(validate/2).
	:- mode(validate(+term, -term), one_or_error).
	:- info(validate/2, [
		comment is 'Validates a JSON Web Key Set and returns the set with unusable keys removed.',
		argnames is ['JWKSet', 'ValidatedJWKSet'],
		exceptions is [
			'``JWKSet`` has an invalid structure or contains no well-formed keys' - domain_error(jwt_jwks, 'JWKSet'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object')
		]
	]).

	:- public(validate/3).
	:- mode(validate(+term, -term, -list(compound)), one_or_error).
	:- info(validate/3, [
		comment is 'Validates and filters a JWK Set as in ``validate/2``, also preparing its eligible RS256 and ES256 verification keys in set order as ``key(Algorithm, Identifier, PEM)``. The identifier is ``kid(Text)`` or ``none``.',
		argnames is ['JWKSet', 'ValidatedJWKSet', 'PublicKeys'],
		exceptions is [
			'``JWKSet`` has an invalid structure or contains no well-formed keys' - domain_error(jwt_jwks, 'JWKSet'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object')
		]
	]).

	:- public(select_key/3).
	:- mode(select_key(+term, +term, -term), one_or_error).
	:- info(select_key/3, [
		comment is 'Selects a matching verification key from a JWK Set for a JWT header.',
		argnames is ['JWKSet', 'Header', 'Key'],
		exceptions is [
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'JWKSet'),
			'``Header`` lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'No compatible key exists for ``Header``' - existence_error(jwt_jwk, 'Header')
		]
	]).

	:- public(select_key/4).
	:- mode(select_key(+term, +term, -term, +list(compound)), one_or_error).
	:- info(select_key/4, [
		comment is 'Selects a matching verification key from a JWK Set for a JWT header and options.',
		argnames is ['JWKSet', 'Header', 'Key', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'JWKSet'),
			'``Header`` lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'No compatible key exists for ``Header``' - existence_error(jwt_jwk, 'Header')
		]
	]).

	:- public(select_keys/4).
	:- mode(select_keys(+term, +term, -list(term), +list(compound)), one_or_error).
	:- info(select_keys/4, [
		comment is 'Selects all matching verification keys from a JWK Set for a JWT header and options.',
		argnames is ['JWKSet', 'Header', 'Keys', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'JWKSet'),
			'``Header`` lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'No compatible key exists for ``Header``' - existence_error(jwt_jwk, 'Header')
		]
	]).

	:- public(candidate_keys/4).
	:- mode(candidate_keys(+term, +term, -list(term), +list(compound)), one_or_error).
	:- info(candidate_keys/4, [
		comment is 'Selects JWKs by header, key type, curve, and usage in set order. The signature verifier must validate the key material before use. For fully validated keys use ``select_keys/4``.',
		argnames is ['JWKSet', 'Header', 'Keys', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'JWKSet'),
			'``Header`` lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'No candidate key exists for ``Header``' - existence_error(jwt_jwk, 'Header')
		]
	]).

	:- public(candidates_for_validated_header/3).
	:- mode(candidates_for_validated_header(+term, +term, -list(term)), one_or_error).
	:- info(candidates_for_validated_header/3, [
		comment is 'Filters JWK Set candidates for a key source after JWT verification has checked the header and algorithm policy. Use ``candidate_keys/4`` for a caller-supplied header.',
		argnames is ['JWKSet', 'Header', 'Keys'],
		exceptions is [
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'JWKSet'),
			'No candidate key exists for ``Header``' - existence_error(jwt_jwk, 'Header')
		]
	]).

	:- uses(list, [
		memberchk/2, msort/2, nextto/3, valid/1 as is_list/1
	]).

	validate(JWKSet) :-
		validated_keys(JWKSet, _, _, check, _).

	validate(JWKSet, ValidatedJWKSet) :-
		validate_set(JWKSet, ValidatedJWKSet, check, _).

	validate(JWKSet, ValidatedJWKSet, PublicKeys) :-
		validate_set(JWKSet, ValidatedJWKSet, prepare, PublicKeys).

	validate_set(JWKSet, ValidatedJWKSet, Mode, PublicKeys) :-
		validated_keys(JWKSet, Keys, ValidatedKeys, Mode, PublicKeys),
		(	Keys == ValidatedKeys ->
			ValidatedJWKSet = JWKSet
		;	^^replace_member(keys, JWKSet, ValidatedKeys, ValidatedJWKSet)
		).

	validated_keys(JWKSet, Keys, ValidatedKeys, Mode, PublicKeys) :-
		jwks_keys(JWKSet, Keys),
		filter_keys(Keys, ValidatedKeys, Mode, PublicKeys),
		(	(Keys == []; ValidatedKeys = [_| _]) ->
			true
		;	domain_error(jwt_jwks, JWKSet)
		).

	filter_keys([], [], _, []).
	filter_keys([Key| Keys], ValidatedKeys, Mode, PublicKeys) :-
		(	valid_key(Key, Mode, Prepared) ->
			ValidatedKeys = [Key| Rest],
			(	Prepared == none -> PublicKeys = Tail; PublicKeys = [Prepared| Tail])
		;	ValidatedKeys = Rest,
			PublicKeys = Tail
		),
		filter_keys(Keys, Rest, Mode, Tail).

	valid_key(Key, Mode, Prepared) :-
		key_name(kty, Key, Type),
		optional_string(kid, Key),
		optional_string(alg, Key),
		optional_string(use, Key),
		valid_key_operations(Key),
		valid_key_material(Type, Key, Mode, Prepared).

	optional_string(Name, Key) :-
		(	^^json_member(Name, Key, Value) ->
			^^json_string(Value)
		;	true
		).

	key_name(Name, Key, Atom) :-
		^^json_member(Name, Key, Text),
		Text \== {}, Text \== [],
		^^json_text(Atom, Text),
		Atom \== ''.

	valid_key_material('RSA', Key, Mode, Prepared) :-
		matching_key_policy(Key, 'RS256'),
		!,
		public_key(Mode, Key, 'RS256', Prepared).
	valid_key_material('RSA', Key, _, none) :-
		!,
		base64url_member(n, Key, [N| _]),
		N > 0,
		base64url_member(e, Key, [E| _]),
		E > 0.
	valid_key_material('EC', Key, Mode, Prepared) :-
		^^json_atom_member(crv, Key, 'P-256'),
		matching_key_policy(Key, 'ES256'),
		!,
		public_key(Mode, Key, 'ES256', Prepared).
	valid_key_material('EC', Key, _, none) :-
		!,
		key_name(crv, Key, _),
		base64url_member(x, Key, [_| _]),
		base64url_member(y, Key, [_| _]).
	valid_key_material(oct, Key, _, none) :-
		(	^^json_member(alg, Key, Algorithm) ->
			^^json_text('HS256', Algorithm)
		;	matching_key_use(Key)
		),
		!,
		jwt_jwk(_Representation_)::compatible_key(Key, 'HS256').
	valid_key_material(oct, Key, _, none) :-
		!,
		base64url_member(k, Key, [_| _]).
	valid_key_material(_Type, _Key, _, none).

	public_key(check, Key, Algorithm, none) :-
		jwt_jwk(_Representation_)::compatible_key(Key, Algorithm).
	public_key(prepare, Key, Algorithm, key(Algorithm, Identifier, PEM)) :-
		% PEM generation itself validates the key material.
		catch(
			jwt_jwk(_Representation_)::public_key_pem(Key, PEM),
			Error,
			invalid_public_key(Error)
		),
		(	^^json_member(kid, Key, Id) ->
			Identifier = kid(Id)
		;	Identifier = none
		).

	invalid_public_key(error(domain_error(jwt_jwk_public_key, _), _)) :-
		!,
		fail.
	invalid_public_key(error(representation_error(base64), _)) :-
		!,
		fail.
	invalid_public_key(Error) :-
		throw(Error).

	matching_key_policy(Key, Algorithm) :-
		matching_key_algorithm(Key, Algorithm),
		matching_key_use(Key).

	base64url_member(Name, Key, Bytes) :-
		^^json_atom_member(Name, Key, Encoded),
		catch(^^base64url_atom_bytes(Encoded, Bytes), error(representation_error(base64), _), fail).

	select_key(JWKSet, Header, Key) :-
		select_key(JWKSet, Header, Key, []).

	select_key(JWKSet, Header, Key, Options) :-
		select_keys(JWKSet, Header, [Key| _], Options).

	select_keys(JWKSet, Header, Keys, Options) :-
		select_keys(JWKSet, Header, Keys, Options, validated).

	candidate_keys(JWKSet, Header, Keys, Options) :-
		select_keys(JWKSet, Header, Keys, Options, candidates).

	select_keys(JWKSet, Header, Keys, Options, Mode) :-
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		jwks_keys(JWKSet, JWKSetKeys),
		jwt_jwa(_Representation_)::validate_header(Header),
		jwt_jwa(_Representation_)::header_algorithm(Header, Algorithm),
		jwt_jwa(_Representation_)::allowed_algorithm(Algorithm, MergedOptions),
		(	jwt_jwa(_Representation_)::header_key_id(Header, KeyId) ->
			KeySelector = kid(KeyId)
		;	KeySelector = any
		),
		matching_keys(JWKSetKeys, Header, Algorithm, KeySelector, Mode, Keys).

	candidates_for_validated_header(JWKSet, Header, Keys) :-
		jwks_keys(JWKSet, JWKSetKeys),
		^^json_atom_member(alg, Header, Algorithm),
		(	^^json_member(kid, Header, KeyId) ->
			KeySelector = kid(KeyId)
		;	KeySelector = any
		),
		matching_keys(JWKSetKeys, Header, Algorithm, KeySelector, candidates, Keys).

	matching_keys(JWKSetKeys, _Header, Algorithm, KeySelector, Mode, Keys) :-
		select_matching_keys(JWKSetKeys, Algorithm, KeySelector, Mode, Keys),
		Keys = [_| _],
		!.
	matching_keys(_, Header, _, _, _, _) :-
		existence_error(jwt_jwk, Header).

	jwks_keys(JWKSet, Keys) :-
		(	^^json_object_pairs(JWKSet, _),
			^^json_object(JWKSet),
			^^json_member(keys, JWKSet, Keys),
			is_list(Keys) ->
			check_key_members(Keys)
		;	domain_error(jwt_jwks, JWKSet)
		).

	check_key_members([]).
	check_key_members([Key| Keys]) :-
		(	^^json_object_pairs(Key, _) ->
			^^json_object(Key)
		;	true
		),
		check_key_members(Keys).

	select_matching_keys([], _Algorithm, _KeyId, _Mode, []).
	select_matching_keys([Key| Keys], Algorithm, KeyId, Mode, MatchingKeys) :-
		(	matching_key(Key, Algorithm, KeyId, Mode) ->
			MatchingKeys = [Key| OtherMatchingKeys]
		;	MatchingKeys = OtherMatchingKeys
		),
		select_matching_keys(Keys, Algorithm, KeyId, Mode, OtherMatchingKeys).

	matching_key(Key, Algorithm, KeyId, Mode) :-
		^^json_object_pairs(Key, _),
		matching_key_id(Key, KeyId),
		valid_key_operations(Key),
		matching_key_policy(Key, Algorithm),
		matching_key_type(Mode, Key, Algorithm).

	matching_key_type(validated, Key, Algorithm) :-
		jwt_jwk(_Representation_)::compatible_key(Key, Algorithm).
	matching_key_type(candidates, Key, Algorithm) :-
		jwt_jwa(_Representation_)::key_type(Algorithm, Type),
		^^json_atom_member(kty, Key, Type),
		(	Algorithm == 'ES256' ->
			^^json_atom_member(crv, Key, 'P-256')
		;	true
		).

	matching_key_id(Key, any) :-
		optional_string(kid, Key).
	matching_key_id(Key, kid(KeyId)) :-
		^^json_member(kid, Key, KeyId).

	matching_key_algorithm(Key, Algorithm) :-
		(	^^json_member(alg, Key, KeyAlgorithm) ->
			^^json_text(Algorithm, KeyAlgorithm)
		;	true
		).

	matching_key_use(Key) :-
		^^json_text(sig, SignatureUse),
		^^json_member_default(use, Key, SignatureUse, SignatureUse),
		(	^^json_member(key_ops, Key, KeyOps) ->
			^^json_text(verify, Verify),
			memberchk(Verify, KeyOps)
		;	true
		).

	valid_key_operations(Key) :-
		(	^^json_member(key_ops, Key, Operations) ->
			is_list(Operations),
			operation_strings(Operations),
			msort(Operations, Sorted),
			\+ nextto(Operation, Operation, Sorted)
		;	true
		).

	operation_strings([]).
	operation_strings([Operation| Operations]) :-
		Operation \== {},
		Operation \== [],
		^^json_string(Operation),
		operation_strings(Operations).

:- end_object.


:- object(jwt_jwks,
	extends(jwt_jwks(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt_jwks object using atoms for JSON text.'
	]).

:- end_object.
