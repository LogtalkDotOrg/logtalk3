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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:4:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Unit tests for the "jwt" library.'
	]).

	:- uses(user, [
		atomic_list_concat/2, atomic_list_concat/3
	]).

	cover(jwt(_)).
	cover(jwt_claims(_)).
	cover(jwt_compact(_)).
	cover(jwt_der(_)).
	cover(jwt_der_encoder).
	cover(jwt_jwa(_)).
	cover(jwt_jwk(_)).
	cover(jwt_jwks(_)).
	cover(jwt_jws(_)).
	cover(jwt_openssl).

	test(jwt_decode_01, deterministic) :-
		hs256_token(Token),
		jwt::decode(Token, Header, Claims),
		^^assertion(Header == {alg-'HS256', typ-'JWT'}),
		^^assertion(Claims == {sub-'1234567890', name-'John Doe', iat-1516239022}).

	test(jwt_decode_02, error(domain_error(jwt_compact_serialization, 'abc.def'))) :-
		jwt::decode('abc.def', _Header, _Claims).

	test(jwt_decode_03, error(domain_error(jwt_json_object, _))) :-
		% The encoded payload is the string "{}", not an object.
		jwt::decode('e30.Int9Ig.', _, _).

	test(jwt_decode_04, deterministic) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":"{}"}', '{"a":[{},[],{"b":["[]","{}",true,null]}]}', Key, Token),
		jwt::decode(Token, Header, Claims),
		^^assertion(Header == {alg-'HS256', kid-'{}'}),
		^^assertion(Claims == {a-[{}, [], {b-['[]', '{}', @true, @null]}]}).

	test(jwt_peek_01, deterministic(Algorithm == 'HS256')) :-
		hs256_token(Token),
		jwt::peek_algorithm(Token, Algorithm).

	test(jwt_verify_hs256_01, deterministic(Claims == {sub-'1234567890', name-'John Doe', iat-1516239022})) :-
		hs256_rfc_key(Key),
		hs256_token_from_json('{"alg":"HS256","typ":"JWT"}', '{"sub":"1234567890","name":"John Doe","iat":1516239022}', Key, Token),
		jwt::verify(Token, Key, Claims, [allow_missing_exp(true)]).

	test(jwt_verify_hs256_02, fail) :-
		hs256_rfc_key(SigningKey),
		hs256_token_from_json('{"alg":"HS256","typ":"JWT"}', '{"sub":"1234567890","name":"John Doe","iat":1516239022}', SigningKey, Token),
		hs256_wrong_key(VerificationKey),
		jwt::verify(Token, VerificationKey, _Claims, [allow_missing_exp(true)]).

	test(jwt_verify_hs256_03, error(domain_error(jwt_claims, missing(exp)))) :-
		hs256_rfc_key(Key),
		hs256_token_from_json('{"alg":"HS256","typ":"JWT"}', '{"sub":"1234567890","name":"John Doe","iat":1516239022}', Key, Token),
		jwt::verify(Token, Key, _Claims, []).

	test(jwt_verify_algorithm_01, error(domain_error(jwt_algorithm, 'HS256'))) :-
		hs256_rfc_key(Key),
		hs256_token_from_json('{"alg":"HS256","typ":"JWT"}', '{"sub":"1234567890","name":"John Doe","iat":1516239022}', Key, Token),
		jwt::verify(Token, Key, _Claims, [allow_missing_exp(true), algorithm('RS256')]).

	test(jwt_verify_hs256_short_key_01, error(domain_error(jwt_symmetric_key, short))) :-
		hs256_token(Token),
		jwt::verify(Token, short, _Claims, [allow_missing_exp(true)]).

	test(jwt_verify_crit_01, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","crit":["foo"],"foo":1}', '{"sub":"123","exp":4102444800}', Key, Token),
		jwt::verify(Token, Key, _Claims, [now(1700000001)]).

	test(jwt_verify_crit_02, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","crit":[]}', '{"sub":"123","exp":4102444800}', Key, Token),
		jwt::verify(Token, Key, _Claims, [now(1700000001)]).

	test(jwt_crit_rejected_without_decoding_names, error(domain_error(jwt_header, Header))) :-
		json(codes)::parse(atom('"crit"'), Crit),
		Header = {Crit-[codes([invalid])]},
		jwt_jwa(codes)::validate_header(Header).

	test(jwt_candidate_keys_critical_header, error(domain_error(jwt_header, _))) :-
		jwt_jwks::candidate_keys({keys-[]}, {alg-'HS256', crit-[]}, _, []).

	test(jwt_candidate_keys_disallowed_algorithm, error(domain_error(jwt_algorithm, 'HS256'))) :-
		jwt_jwks::candidate_keys({keys-[]}, {alg-'HS256'}, _, [allow_algorithms(['RS256'])]).

	test(jwt_candidate_keys_invalid_options, error(domain_error(option, clock_skew(-1)))) :-
		jwt_jwks::candidate_keys({keys-[]}, {alg-'HS256'}, _, [clock_skew(-1)]).

	test(jwt_verify_duplicate_header_01, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","alg":"HS256"}', '{"sub":"123","exp":4102444800}', Key, Token),
		jwt::verify(Token, Key, _Claims, [now(1700000001)]).

	test(jwt_verify_duplicate_claims_01, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"sub":"123","sub":"456","exp":4102444800}', Key, Token),
		jwt::verify(Token, Key, _Claims, [now(1700000001)]).

	test(jwt_verify_claims_object_01, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '[1,2,3]', Key, Token),
		jwt::verify(Token, Key, _Claims, [now(1700000001), allow_missing_exp(true)]).

	test(jwt_sign_hs256_01, deterministic(Claims == {sub-'123', exp-4102444800})) :-
		hs256_key(Key),
		jwt::sign({alg-'HS256', typ-'JWT'}, {sub-'123', exp-4102444800}, Key, Token, []),
		jwt::verify(Token, Key, Claims, [now(1700000001)]).

	test(jwt_sign_hs256_short_key_01, error(domain_error(jwt_symmetric_key, short))) :-
		jwt::sign({alg-'HS256', typ-'JWT'}, {sub-'123', exp-4102444800}, short, _Token, []).

	test(jwt_sign_crit_01, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		jwt::sign({alg-'HS256', crit-[foo], foo-1}, {sub-'123', exp-4102444800}, Key, _Token, []).

	test(jwt_claims_01, deterministic) :-
		Claims = {iss-'https://issuer.example', aud-['client', 'other'], exp-4102444800, iat-1700000000},
		Policy = [
			claim(iss, expected('https://issuer.example')),
			claim(aud, contains('client')),
			claim(iat, time(issued_at))
		],
		jwt::validate_claims(Claims, Policy, [now(1700000001)]).

	test(jwt_claims_02, error(domain_error(jwt_claim(exp), 10))) :-
		jwt::validate_claims({exp-10}, [], [now(1700000001), clock_skew(0)]).

	test(jwt_jwks_01, deterministic(Key == {kty-'oct', kid-'1', alg-'HS256', k-'MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY'})) :-
		JWKSet = {keys-[{kty-'oct', kid-'1', alg-'HS256', k-'MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY'}]},
		Header = {alg-'HS256', kid-'1'},
		jwt_jwks::select_key(JWKSet, Header, Key).

	test(jwt_jwks_02, deterministic(Claims == {sub-'abc', exp-4102444800})) :-
		hs256_key(Key),
		hs256_oct_key(EncodedKey),
		jwt::sign({alg-'HS256', typ-'JWT'}, {sub-'abc', exp-4102444800}, Key, Token, []),
		JWKSet = {keys-[{kty-'oct', k-'MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZg'}, {kty-'oct', k-EncodedKey}]},
		jwt::verify(Token, JWKSet, Claims, [now(1700000001)]).

	test(jwt_jwk_oct_01, error(domain_error(jwt_symmetric_key, _))) :-
		jwt_jwk::symmetric_key_bytes({kty-'oct'}, _Bytes).

	test(jwt_jwk_oct_02, error(domain_error(jwt_symmetric_key, _))) :-
		jwt_jwk::symmetric_key_bytes({kty-'oct', k-'c2hvcnQ'}, _Bytes).

	test(jwt_jwk_bytes_01, error(domain_error(jwt_symmetric_key, bytes([1,2,3])))) :-
		jwt_jwk::symmetric_key_bytes(bytes([1,2,3]), _Bytes).

	test(jwt_jwk_rsa_01, error(domain_error(jwt_jwk_public_key, _))) :-
		jwt_jwk::public_key_pem({kty-'RSA', n-'AQAB'}, _PEM).

	test(jwt_jwk_rsa_02, error(domain_error(jwt_jwk_public_key, _))) :-
		valid_rsa_modulus_bytes(NBytes),
		NBytes = [First| _],
		rsa_jwk_from_bytes([0, First| NBytes], [1,0,1], Key),
		jwt_jwk::public_key_pem(Key, _PEM).

	test(jwt_jwk_rsa_03, error(domain_error(jwt_jwk_public_key, _))) :-
		undersized_rsa_modulus_bytes(NBytes),
		rsa_jwk_from_bytes(NBytes, [1,0,1], Key),
		jwt_jwk::public_key_pem(Key, _PEM).

	test(jwt_jwk_rsa_04, error(domain_error(jwt_jwk_public_key, _))) :-
		even_rsa_modulus_bytes(NBytes),
		rsa_jwk_from_bytes(NBytes, [1,0,1], Key),
		jwt_jwk::public_key_pem(Key, _PEM).

	test(jwt_jwk_rsa_05, error(domain_error(jwt_jwk_public_key, _))) :-
		valid_rsa_modulus_bytes(NBytes),
		rsa_jwk_from_bytes(NBytes, [2], Key),
		jwt_jwk::public_key_pem(Key, _PEM).

	test(jwt_jwk_rsa_06, error(domain_error(jwt_jwk_public_key, _))) :-
		valid_rsa_modulus_bytes(NBytes),
		rsa_jwk_from_bytes(NBytes, NBytes, Key),
		jwt_jwk::public_key_pem(Key, _PEM).

	test(jwt_jwk_ec_01, error(domain_error(jwt_jwk_public_key, _))) :-
		jwt_jwk::public_key_pem({kty-'EC', crv-'P-256', x-'AQAB', y-'AQAB'}, _PEM).

	test(jwt_jwk_ec_02, error(domain_error(jwt_jwk_public_key, _))) :-
		repeated_byte(32, 0, Zeros),
		ec_jwk_from_bytes(Zeros, Zeros, Key),
		jwt_jwk::public_key_pem(Key, _PEM).

	test(jwt_jwk_ec_03, error(domain_error(jwt_jwk_public_key, _))) :-
		repeated_byte(32, 255, Bytes),
		ec_jwk_from_bytes(Bytes, Bytes, Key),
		jwt_jwk::public_key_pem(Key, _PEM).

	test(jwt_jwk_ec_04, error(domain_error(jwt_jwk_public_key, _))) :-
		one_32_bytes(One),
		ec_jwk_from_bytes(One, One, Key),
		jwt_jwk::public_key_pem(Key, _PEM).

	test(jwt_jwk_ec_05, deterministic) :-
		p256_generator_jwk(Key),
		jwt_jwk::public_key_pem(Key, PEM),
		^^assertion(PEM == '-----BEGIN PUBLIC KEY-----\nMFkwEwYHKoZIzj0CAQYIKoZIzj0DAQcDQgAEaxfR8uEsQkf4vOblY6RA8ncDfYEt6zOg9KE5RdiYwpZP40Li/hp/m47n60p8D54WK84zV2sxXs7LtkBoN79R9Q==\n-----END PUBLIC KEY-----\n').

	test(jwt_der_01, deterministic) :-
		rsa_public_jwk(Key),
		jwt_jwk::public_key_pem(Key, PEM),
		rsa_public_pem(Expected),
		atom_concat('-----BEGIN PUBLIC KEY-----\n', BodyAndFooter, Expected),
		atom_concat(Body, '-----END PUBLIC KEY-----\n', BodyAndFooter),
		atom::split(Body, '\n', Lines),
		atomic_list_concat(Lines, Base64),
		^^assertion(atom::split(PEM, '\n', ['-----BEGIN PUBLIC KEY-----', Base64, '-----END PUBLIC KEY-----', ''])).

	test(jwt_der_02, deterministic(DER == Expected)) :-
		repeated_byte(31, 0, Zeros),
		one_32_bytes(S),
		list::append([128| Zeros], S, Signature),
		jwt_der::es256_signature_der(Signature, DER),
		list::append([48,38,2,33,0,128| Zeros], [2,1,1], Expected).

	test(jwt_der_03, error(domain_error(jwt_es256_signature, [1,2,3]))) :-
		jwt_der::es256_signature_der([1,2,3], _).

	test(jwt_der_04, error(domain_error(jwt_es256_signature, _))) :-
		repeated_byte(63, 0, Tail),
		jwt_der::es256_signature_der([256| Tail], _).

	test(jwt_verify_rs256_01, deterministic) :-
		rsa_jwk_set(JWKSet),
		rs256_token(Token),
		jwt::verify(Token, JWKSet, Claims, [now(1700000001), claim_policy([claim(iss, expected('https://issuer.example')), claim(aud, contains('client'))])]),
		^^assertion(Claims == {
			iss-'https://issuer.example',
			aud-'client',
			azp-'client',
			nonce-'nonce',
			exp-4102444800,
			nbf-1700000000,
			iat-1700000000,
			custom-'ok'
		}).

	test(jwt_verify_rs256_ec_key, error(domain_error(jwt_jwk_public_key, _))) :-
		rs256_token(Token),
		p256_generator_jwk(Key),
		jwt::verify(Token, Key, _, [openssl_executable('__missing_jwt_test_command__')]).

	test(jwt_verify_es256_rsa_key, error(domain_error(jwt_jwk_public_key, _))) :-
		rsa_public_jwk(Key),
		jwt::verify_signature('ES256', input, [], Key, [openssl_executable('__missing_jwt_test_command__')]).

	test(jwt_verify_key_source_mismatch, error(domain_error(jwt_jwk_public_key, _))) :-
		rs256_token(Token),
		jwt::verify_with_key_source(Token, _, _, ec_verification_keys, [openssl_executable('__missing_jwt_test_command__')]).

	test(jwt_verify_prepared_algorithm_mismatch, fail) :-
		rs256_token(Token),
		rsa_public_pem(PEM),
		jwt::verify_with_key_source(Token, _, _, candidate_keys(public_keys('ES256', [PEM])), [openssl_executable('__missing_jwt_test_command__')]).

	test(jwt_verify_prepared_only_from_source, error(domain_error(jwt_jwk_public_key, _))) :-
		rs256_token(Token),
		rsa_public_pem(PEM),
		jwt::verify(Token, public_keys('RS256', [PEM]), _, [openssl_executable('__missing_jwt_test_command__')]).

	test(jwt_verify_key_source_mixed, deterministic) :-
		rs256_token(Token),
		p256_generator_jwk(EC),
		rsa_public_jwk(RSA),
		jwt::verify_with_key_source(Token, _, Claims, candidate_keys([EC, RSA]), [now(1700000001)]),
		jwt::claim(Claims, custom, ok).

	test(jwt_verify_key_source_mixed_hmac, deterministic) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"exp":4102444800}', Key, Token),
		rsa_public_jwk(RSA),
		jwt::verify_with_key_source(Token, _, _, candidate_keys([RSA, Key]), []).

	test(jwt_verify_key_source_mixed_failure, fail) :-
		hs256_key(Key),
		hs256_wrong_key(Wrong),
		hs256_token_from_json('{"alg":"HS256"}', '{"exp":4102444800}', Key, Token),
		rsa_public_jwk(RSA),
		jwt::verify_with_key_source(Token, _, _, candidate_keys([Wrong, RSA]), []).

	test(jwt_verify_key_source_malformed_candidates, deterministic) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"exp":4102444800}', Key, Token),
		Keys = [short, {kty-oct, k-'!'}, Key],
		jwt::verify_with_key_source(Token, _, _, candidate_keys(Keys), []).

	test(jwt_verify_key_source_backend_error, error(existence_error(os_command, '__missing_jwt_test_command__'))) :-
		rs256_token(Token),
		rsa_public_jwk(RSA),
		p256_generator_jwk(EC),
		jwt::verify_with_key_source(Token, _, _, candidate_keys([RSA, EC]), [openssl_executable('__missing_jwt_test_command__')]).

	test(jwt_openssl_01, error(existence_error(os_command, '__missing_jwt_test_command__'))) :-
		rsa_public_pem(PEM),
		jwt_openssl::verify('RS256', PEM, 'ignored', [0], [openssl_executable('__missing_jwt_test_command__')]).

	test(jwt_verify_rs256_02, error(domain_error(jwt_claim(exp), 4102444800))) :-
		rsa_jwk_set(JWKSet),
		rs256_token(Token),
		jwt::verify(Token, JWKSet, _, [now(4102444860), clock_skew(60)]).

	test(jwt_jwks_03, error(domain_error(jwt_jwks, {keys-[{kid-key}]}))) :-
		jwt_jwks::validate({keys-[{kid-key}]}).

	test(jwt_jwks_04, error(domain_error(jwt_jwks, {keys-[{kty-'RSA', n-'AQAB', e-'AQAB'}]}))) :-
		jwt_jwks::validate({keys-[{kty-'RSA', n-'AQAB', e-'AQAB'}]}).

	test(jwt_jwks_05, deterministic) :-
		jwt_jwks::validate({keys-[]}),
		jwt_jwks::validate({keys-[{kty-'OKP', crv-'Ed25519', x-'11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaStSB2s'}]}).

	test(jwt_jwks_object_key_type, error(domain_error(jwt_jwks, _))) :-
		jwt_jwks::validate({keys-[{kty-{}}]}).

	test(jwt_jwks_array_key_type, error(domain_error(jwt_jwks, _))) :-
		jwt_jwks::validate({keys-[{kty-[]}]}).

	test(jwt_jwks_duplicate_members_01, error(domain_error(jwt_json_object, {keys-[], keys-[]}))) :-
		jwt_jwks::validate({keys-[], keys-[]}).

	test(jwt_jwks_duplicate_members_02, deterministic) :-
		hs256_oct_key(EncodedKey),
		Key = {kty-oct, kid-first, kid-second, k-EncodedKey},
		catch(jwt_jwks::select_keys({keys-[Key]}, {alg-'HS256'}, _, []), error(domain_error(jwt_json_object, Culprit), _), true),
		^^assertion(Culprit == Key).

	test(jwt_jwk_invalid_octet_encoding, error(domain_error(jwt_symmetric_key, {kty-oct, k-'A'}))) :-
		jwt_jwk::symmetric_key_bytes({kty-oct, k-'A'}, _).

	test(jwt_verify_jwks_no_usable_key, error(existence_error(jwt_jwk, {alg-'HS256'}))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"exp":4102444800}', Key, Token),
		jwt::verify(Token, {keys-[{kty-oct, k-'AQ'}, {kty-oct, k-'!'}]}, _, []).

	test(jwt_verify_jwks_bad_signature, fail) :-
		hs256_wrong_key(Wrong),
		hs256_oct_key(Encoded),
		hs256_token_from_json('{"alg":"HS256"}', '{"exp":4102444800}', Wrong, Token),
		jwt::verify(Token, {keys-[{kty-oct, k-'AQ'}, {kty-oct, k-Encoded}, {kty-oct, k-'!'}]}, _, []).

	test(jwt_jwks_key_operations_01, deterministic) :-
		hs256_oct_key(EncodedKey),
		SigningOnly = {kty-oct, k-EncodedKey, use-sig, key_ops-[sign]},
		Verification = {kty-oct, k-EncodedKey, use-sig, key_ops-[verify]},
		UnspecifiedUse = {kty-oct, k-EncodedKey, key_ops-[verify]},
		jwt_jwks::select_keys({keys-[SigningOnly, Verification, UnspecifiedUse]}, {alg-'HS256'}, Keys, []),
		^^assertion(Keys == [Verification, UnspecifiedUse]).

	test(jwt_jwks_key_identifier_01, deterministic) :-
		hs256_oct_key(EncodedKey),
		First = {kty-oct, kid-first, k-EncodedKey},
		Named = {kty-oct, kid-none, k-EncodedKey},
		JWKSet = {keys-[First, Named]},
		jwt_jwks::select_keys(JWKSet, {alg-'HS256', kid-none}, NamedKeys, []),
		jwt_jwks::select_keys(JWKSet, {alg-'HS256'}, AllKeys, []),
		^^assertion(NamedKeys == [Named]),
		^^assertion(AllKeys == [First, Named]).

	test(jwt_jwks_key_identifier_02, error(domain_error(jwt_header, {alg-'RS256', kid-1}))) :-
		rsa_jwk_set(JWKSet),
		jwt_jwks::select_keys(JWKSet, {alg-'RS256', kid-1}, _, []).

	test(jwt_jwks_key_identifier_03, error(domain_error(jwt_header, {alg-'HS256', kid- @null}))) :-
		hs256_key(Key),
		hs256_oct_key(EncodedKey),
		hs256_token_from_json('{"alg":"HS256","kid":null}', '{"exp":4102444800}', Key, Token),
		jwt::verify(Token, {keys-[{kty-oct, kid-first, k-EncodedKey}]}, _, [now(1700000001)]).

	test(jwt_verify_key_identifier_01, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":123}', '{"exp":4102444800}', Key, Token),
		jwt::verify(Token, Key, _, [now(1700000001)]).

	test(jwt_verify_key_identifier_02, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":{}}', '{"exp":4102444800}', Key, Token),
		jwt::verify(Token, Key, _, [now(1700000001)]).

	test(jwt_verify_key_identifier_03, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":[]}', '{"exp":4102444800}', Key, Token),
		jwt::verify(Token, Key, _, [now(1700000001)]).

	test(jwt_verify_key_identifier_04, deterministic) :-
		verify_string_key_id('{"alg":"HS256","kid":"{}"}', '{}').

	test(jwt_verify_key_identifier_05, deterministic) :-
		verify_string_key_id('{"alg":"HS256","kid":"[]"}', '[]').

	test(jwt_verify_key_identifier_06, deterministic) :-
		hs256_key(Key),
		jwt::sign({alg-'HS256', kid-codes([123,125])}, {exp-4102444800}, Key, Token, []),
		jwt::verify(Token, Header, _, Key, [now(1700000001)]),
		^^assertion(Header == {alg-'HS256', kid-'{}'}).

	test(jwt_sign_key_identifier_01, deterministic) :-
		hs256_key(Key),
		jwt::sign({alg-'HS256', kid-'{}'}, {sub-'{}', extra-{}, exp-4102444800}, Key, Token, []),
		hs256_token_from_json('{"alg":"HS256","kid":"{}"}', '{"sub":"{}","extra":{},"exp":4102444800}', Key, Expected),
		^^assertion(Token == Expected).

	test(jwt_sign_key_identifier_02, deterministic) :-
		hs256_key(Key),
		jwt::sign({kid-'[]', alg-'HS256'}, {exp-4102444800, sub-'[]', extra-[]}, Key, Token, []),
		hs256_token_from_json('{"kid":"[]","alg":"HS256"}', '{"exp":4102444800,"sub":"[]","extra":[]}', Key, Expected),
		^^assertion(Token == Expected).

	test(jwt_sign_subject_list, deterministic) :-
		hs256_key(Key),
		jwt::sign(json([alg-'HS256', kid-'[]']), json([sub-'[]', nested-json([sub-[]])]), Key, Token, []),
		hs256_token_from_json('{"alg":"HS256","kid":"[]"}', '{"sub":"[]","nested":{"sub":[]}}', Key, Expected),
		^^assertion(Token == Expected).

	test(jwt_sign_untyped_payload, deterministic) :-
		hs256_key(Key),
		jwt::sign_payload({alg-'HS256'}, {sub-{}, kid-[]}, Key, Token, []),
		hs256_token_from_json('{"alg":"HS256"}', '{"sub":{},"kid":[]}', Key, Expected),
		^^assertion(Token == Expected).

	test(jwt_signing_input_key_identifier, deterministic) :-
		jwt_compact::signing_input({alg-'HS256', kid-'{}'}, {}, _, SigningInput),
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":"{}"}', '{}', Key, Expected),
		jwt::decode(Expected, _, _, _, ExpectedInput),
		^^assertion(SigningInput == ExpectedInput).

	test(jwt_verify_key_source_01, deterministic) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":"{}"}', '{"sub":"[]","exp":4102444800}', Key, Token),
		jwt::verify_with_key_source(Token, Header, Claims, verification_keys, [now(1700000001)]),
		^^assertion(Header == {alg-'HS256', kid-'{}'}),
		^^assertion(Claims == {sub-'[]', exp-4102444800}).

	test(jwt_representation_single_result, deterministic) :-
		\+ jwt::current_predicate(verify/6),
		\+ jwt::current_predicate(verify_with_key_source/6),
		\+ jwt_compact::current_predicate(decode/7),
		\+ jwt_compact::current_predicate(header/3).

	test(jwt_representation_ambiguous_strings, deterministic) :-
		hs256_key(Key),
		JSON = '{"a":"[]","b":[],"c":"{}","d":{},"exp":4102444800}',
		hs256_token_from_json('{"alg":"HS256"}', JSON, Key, Token),
		jwt::verify(Token, Key, Claims, [now(1700000001)]),
		^^assertion(Claims == {a-'[]', b-[], c-'{}', d-{}, exp-4102444800}),
		jwt(codes)::verify(Token, Key, Parsed, [now(1700000001)]),
		json(codes)::parse(atom(JSON), Expected),
		^^assertion(Parsed == Expected),
		jwt(chars)::verify(Token, Key, Chars, [now(1700000001)]),
		jwt(chars)::claim(Chars, a, chars(['[',']'])),
		jwt(chars)::claim(Chars, b, []),
		jwt(chars)::claim(Chars, c, chars(['{','}'])),
		jwt(chars)::claim(Chars, d, {}).

	test(jwt_representation_invalid_kid, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":{}}', '{}', Key, Token),
		jwt(chars)::verify(Token, Key, _, []).

	test(jwt_representation_invalid, error(domain_error(jwt_text_representation, invalid))) :-
		hs256_token(Token),
		jwt(invalid)::decode(Token, _, _).

	test(jwt_list_is_not_text, error(domain_error(jwt_text_representation, list))) :-
		hs256_token(Token),
		jwt(list)::header(Token, _).

	test(jwt_peek_key_identifier_01, fail) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":{}}', '{}', Key, Token),
		jwt::peek_key_id(Token, _).

	test(jwt_jwks_filter_01, deterministic) :-
		rsa_public_jwk(ValidKey),
		UnusableKey = {kty-'RSA', n-'AQAB', e-'AQAB'},
		jwt_jwks::validate(json([before-fixture, keys=[UnusableKey, ValidKey], after-fixture]), Validated),
		^^assertion(Validated == json([before-fixture, keys=[ValidKey], after-fixture])).

	test(jwt_jwks_prepare_public_keys, deterministic) :-
		rsa_public_jwk(RSA),
		p256_generator_jwk(EC),
		hs256_oct_key(Encoded),
		Octet = {kty-oct, k-Encoded},
		Invalid = {kty-'RSA', n-'!', e-'AQAB'},
		Set = {keys-[EC, Invalid, Octet, RSA]},
		jwt_jwks::validate(Set, Filtered, Prepared),
		^^assertion(Filtered == {keys-[EC, Octet, RSA]}),
		jwt_jwk::public_key_pem(EC, ECPem),
		jwt_jwk::public_key_pem(RSA, RSAPem),
		^^assertion(Prepared == [key('ES256', none, ECPem), key('RS256', kid('1'), RSAPem)]).

	test(jwt_jwks_filter_02, deterministic) :-
		rsa_public_jwk(ValidKey),
		UnusableKey = {kty-'RSA', kid-'1', n-'AQAB', e-'AQAB'},
		JWKSet = {keys-[UnusableKey, ValidKey]},
		jwt_jwks::select_keys(JWKSet, {alg-'RS256', kid-'1'}, Keys, []),
		^^assertion(Keys == [ValidKey]).

	test(jwt_jwks_filter_03, deterministic) :-
		rsa_public_jwk(ValidKey),
		UnusableKey = {kty-'RSA', kid-'1', n-'!', e-'AQAB'},
		rs256_token(Token),
		jwt::verify(Token, {keys-[UnusableKey, ValidKey]}, Claims, [now(1700000001)]),
		jwt::claim(Claims, aud, client).

	test(jwt_jwks_filter_04, deterministic) :-
		hs256_key(RawKey),
		hs256_oct_key(EncodedKey),
		JWK = {kty-oct, k-EncodedKey},
		jwt_jwks::select_keys({keys-[RawKey, JWK]}, {alg-'HS256'}, Keys, []),
		^^assertion(Keys == [JWK]).

	test(jwt_jwks_filter_05, error(domain_error(jwt_jwks, {keys-[{kty-oct, alg-'HS256', k-'AQ'}]}))) :-
		jwt_jwks::validate({keys-[{kty-oct, alg-'HS256', k-'AQ'}]}).

	test(jwt_jwks_filter_06, deterministic) :-
		% The same key material truncated to 31 bytes and at the 32-byte minimum.
		Short = 'MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZQ',
		hs256_oct_key(EncodedKey),
		Valid = {kty-oct, alg-'HS256', k-EncodedKey},
		Keys = [{kty-oct, alg-'HS256', k-Short}, {kty-oct, use-sig, k-Short}, {kty-oct, alg-'HS256', key_ops-[sign], k-Short}, Valid],
		jwt_jwks::validate({keys-Keys}, Filtered),
		^^assertion(Filtered == {keys-[Valid]}),
		jwt_jwks::select_keys({keys-Keys}, {alg-'HS256'}, Selected, []),
		^^assertion(Selected == [Valid]).

	test(jwt_jwks_filter_07, deterministic) :-
		EncryptionKey = {kty-oct, alg-'A128KW', use-enc, k-'MDEyMzQ1Njc4OWFiY2RlZg'},
		jwt_jwks::validate({keys-[EncryptionKey]}, Filtered),
		^^assertion(Filtered == {keys-[EncryptionKey]}).

	test(jwt_verify_es256_01, deterministic) :-
		% RFC 7515, Appendix A.3.
		Key = {kty-'EC', crv-'P-256', x-'f83OJ3D2xF1Bg8vub9tLe1gHMzV76e8Tus9uPHvRVEU', y-'x_FEzRu9m36HLN_tue659LNpXW6pCyStikYjKIWI5a0'},
		atomic_list_concat([
			'eyJhbGciOiJFUzI1NiJ9',
			'eyJpc3MiOiJqb2UiLA0KICJleHAiOjEzMDA4MTkzODAsDQogImh0dHA6Ly9leGFtcGxlLmNvbS9pc19yb290Ijp0cnVlfQ',
			'DtEhU3ljbEg8L38VWAfUAqOyKAM6-Xx-F4GawxaepmXFCgfTjDxw5djxLa8ISlSApmWQxfKTUJqPP3-Kg6NU1Q'
		], '.', Token),
		Options = [now(1300819379)],
		jwt::verify(Token, Key, Claims, Options),
		jwt_jwks::validate({keys-[Key]}, _, [key('ES256', none, PEM)]),
		jwt::verify_with_key_source(Token, _, Claims, candidate_keys(public_keys('ES256', [PEM])), Options),
		jwt::verify(Token, Key, Claims, [openssl_executable(openssl)| Options]),
		jwt::claim(Claims, iss, joe).

	% auxiliary predicates

	hs256_token('eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJzdWIiOiIxMjM0NTY3ODkwIiwibmFtZSI6IkpvaG4gRG9lIiwiaWF0IjoxNTE2MjM5MDIyfQ.SflKxwRJSMeKKF2QT4fwpMeJf36POk6yJV_adQssw5c').

	hs256_rfc_key('your-256-bit-secretyour-256-bit-secret').

	ec_verification_keys(_Header, _Signature, _Options, [Key]) :-
		p256_generator_jwk(Key).

	candidate_keys(Keys, _Header, _Signature, _Options, Keys).

	verification_keys(Header, _Signature, _Options, [Key]) :-
		Header == {alg-'HS256', kid-'{}'},
		hs256_key(Key).

	verify_string_key_id(JSON, Expected) :-
		hs256_key(Key),
		hs256_oct_key(EncodedKey),
		hs256_token_from_json(JSON, '{"exp":4102444800}', Key, Token),
		jwt::peek_key_id(Token, KeyId),
		^^assertion(KeyId == Expected),
		JWKSet = {keys-[{kty-oct, kid-Expected, k-EncodedKey}]},
		jwt::verify(Token, Header, Claims, JWKSet, [now(1700000001)]),
		^^assertion(Header == {alg-'HS256', kid-Expected}),
		^^assertion(Claims == {exp-4102444800}).

	:- include(test_fixtures).

	rsa_public_jwk({
		kty-'RSA',
		kid-'1',
		alg-'RS256',
		use-sig,
		n-'zuxofQx-whGosAeo0SD9BUVEKoglhV9gZGZwI7VlguUL-RPGgBWrsJchWjubbOlVvXmRc4kC02yOgff0i0nubqyOEnk0YIxL6mw-Egb4TkwowBatzdfE38BgPmc9GKpm4Gws_70LLcn79Bfyx509jU50AJ7UOEuSBSeeW-a5xX1DMZ46wXKa1jbNk3JvilRyIGMUPrFo-EEVDxJ_OoAEUY9bkKqhiBHjvzz-XMJbNttJ6K4vV6mf0a6kxeH9fqjBY1UnDzfYyYR-47rheDjv60VleiYzvkeQl04vDbfgHTwg6VAlG8RMeEkPnbiFqhNVAH2rtbuNnsJkd71HyAY8dw',
		e-'AQAB'
	}).

	rsa_jwk_set({keys-[Key]}) :-
		rsa_public_jwk(Key).

	rsa_public_pem(PEM) :-
		atomic_list_concat([
			'-----BEGIN PUBLIC KEY-----\n',
			'MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEAzuxofQx+whGosAeo0SD9\n',
			'BUVEKoglhV9gZGZwI7VlguUL+RPGgBWrsJchWjubbOlVvXmRc4kC02yOgff0i0nu\n',
			'bqyOEnk0YIxL6mw+Egb4TkwowBatzdfE38BgPmc9GKpm4Gws/70LLcn79Bfyx509\n',
			'jU50AJ7UOEuSBSeeW+a5xX1DMZ46wXKa1jbNk3JvilRyIGMUPrFo+EEVDxJ/OoAE\n',
			'UY9bkKqhiBHjvzz+XMJbNttJ6K4vV6mf0a6kxeH9fqjBY1UnDzfYyYR+47rheDjv\n',
			'60VleiYzvkeQl04vDbfgHTwg6VAlG8RMeEkPnbiFqhNVAH2rtbuNnsJkd71HyAY8\n',
			'dwIDAQAB\n',
			'-----END PUBLIC KEY-----\n'
		], PEM).

	rs256_token('eyJhbGciOiJSUzI1NiIsImtpZCI6IjEifQ.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwiYXVkIjoiY2xpZW50IiwiYXpwIjoiY2xpZW50Iiwibm9uY2UiOiJub25jZSIsImV4cCI6NDEwMjQ0NDgwMCwibmJmIjoxNzAwMDAwMDAwLCJpYXQiOjE3MDAwMDAwMDAsImN1c3RvbSI6Im9rIn0.OXskQlx3GGf9CKBJSCmsUR25VYYs8bj0v0UEVejkLdJ33QmnowrkF4CMNcqpehZ_x8G7Mdad974ko4y3WmTCAs8cLuNMhal59Gu4HSnkn8Qo0JSbU4Bh6BO2ZqSDILFDEMRtEQdmr4QtvAeRMhMou2aLSGepGAn-Kh_Zc30lLUqc1-Uz5rlGdsp0pvncublIp1bOFWF3_k2qDUZACcWZcD_4qurRLaJ2MtZdrvikPsWjZKpcigy7PAR5Eq_3AvKMf2D3YZQ6Mi8HKeO-igfeSgFqw3eSrKcc8tCiWYrJKfRHF9blW1Ho_Lsbc2WlSnDDgNvrcZWUppUCwvN7SaMuiA').

	rsa_jwk_from_bytes(NBytes, EBytes, {kty-'RSA', n-N, e-E}) :-
		bytes_base64url_atom(NBytes, N),
		bytes_base64url_atom(EBytes, E).

	ec_jwk_from_bytes(XBytes, YBytes, {kty-'EC', crv-'P-256', x-X, y-Y}) :-
		bytes_base64url_atom(XBytes, X),
		bytes_base64url_atom(YBytes, Y).

	bytes_base64url_atom(Bytes, Atom) :-
		base64url_no_padding::generate(codes(Codes), Bytes),
		atom_codes(Atom, Codes).

	valid_rsa_modulus_bytes([128| Bytes]) :-
		bytes_with_last(254, 0, 1, Bytes).

	even_rsa_modulus_bytes([128| Bytes]) :-
		bytes_with_last(254, 0, 2, Bytes).

	undersized_rsa_modulus_bytes([128| Bytes]) :-
		bytes_with_last(253, 0, 1, Bytes).

	one_32_bytes(Bytes) :-
		bytes_with_last(31, 0, 1, Bytes).

	bytes_with_last(0, _Byte, Last, [Last]) :-
		!.
	bytes_with_last(Count, Byte, Last, [Byte| Bytes]) :-
		Next is Count - 1,
		bytes_with_last(Next, Byte, Last, Bytes).

	repeated_byte(0, _Byte, []) :-
		!.
	repeated_byte(Count, Byte, [Byte| Bytes]) :-
		Next is Count - 1,
		repeated_byte(Next, Byte, Bytes).

	p256_generator_jwk({
		kty-'EC',
		crv-'P-256',
		x-'axfR8uEsQkf4vOblY6RA8ncDfYEt6zOg9KE5RdiYwpY',
		y-'T-NC4v4af5uO5-tKfA-eFivOM1drMV7Oy7ZAaDe_UfU'
	}).

:- end_object.
