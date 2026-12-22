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
	implements(monitoring),
	extends(lgtunit)).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Unit tests for the "open_id" library.'
	]).

	:- uses(list, [
		append/3, memberchk/2
	]).

	:- uses(user, [
		atomic_list_concat/2, setup_call_cleanup/3
	]).

	cover(open_id(_)).
	cover(open_id_client(_)).
	cover(open_id_discovery(_)).
	cover(open_id_pkce).
	cover(open_id_logout).
	cover(open_id_response).
	cover(open_id_jwt(_)).
	cover(open_id_jwks(_)).
	cover(open_id_jwks_cache(_)).
	cover(open_id_jwks_store).
	cover(open_id_der(_)).
	cover(open_id_openssl).
	cover(open_id_helpers).

	test(open_id_pkce_01, deterministic(Challenge == 'E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM')) :-
		open_id_pkce::code_challenge('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk', Challenge).

	test(open_id_pkce_02, error(domain_error(open_id_code_verifier, 'dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk!'))) :-
		open_id_pkce::code_challenge('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk!', _).

	test(open_id_authorization_url_01, deterministic) :-
		Provider = provider([
			issuer('https://issuer.example'),
			authorization_endpoint('https://issuer.example/authorize')
		]),
		Request = authorization_request([
			client_id('client'),
			redirect_uri('https://client.example/cb'),
			scope([openid, profile]),
			state('state'),
			nonce('nonce')
		]),
		open_id::authorization_url(Provider, Request, URL, Session, [code_verifier('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk')]),
		URL == 'https://issuer.example/authorize?response_type=code&client_id=client&redirect_uri=https%3A%2F%2Fclient.example%2Fcb&scope=openid+profile&state=state&nonce=nonce&code_challenge=E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM&code_challenge_method=S256',
		^^assertion(Session == session([
			state('state'),
			nonce('nonce'),
			code_verifier('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk'),
			redirect_uri('https://client.example/cb'),
			client_id('client'),
			issuer('https://issuer.example'),
			authorization_response_iss_parameter_supported(false)
		])).

	test(open_id_authorization_response_01, deterministic(Response == authorization_response([
		code('code'),
		state('state'),
		iss('https://issuer.example'),
		session_state('session-state'),
		raw([code-'code', state-'state', iss-'https://issuer.example', session_state-'session-state'])
	]))) :-
		open_id::authorization_response(
			'https://client.example/cb?code=code&state=state&iss=https%3A%2F%2Fissuer.example&session_state=session-state',
			Response,
			[]
		).

	test(open_id_authorization_response_02, deterministic(Response == authorization_error([
		error(access_denied),
		error_description('Nope'),
		state('state'),
		raw([error-access_denied, error_description-'Nope', state-'state'])
	]))) :-
		open_id::authorization_response(
			'https://client.example/cb?error=access_denied&error_description=Nope&state=state',
			Response,
			[]
		).

	test(open_id_authorization_code_01, deterministic(Code == 'code')) :-
		Session = session([state('state')]),
		open_id::authorization_code('https://client.example/cb?code=code&state=state', Session, Code, []).

	test(open_id_authorization_code_02, error(domain_error(open_id_authorization_response, state_mismatch('expected', 'actual')))) :-
		Session = session([state('expected')]),
		open_id::authorization_code('https://client.example/cb?code=code&state=actual', Session, _Code, []).

	test(open_id_authorization_code_03, error(domain_error(open_id_authorization_response, authorization_error(authorization_error([
		error(access_denied),
		state('state'),
		raw([error-access_denied, state-'state'])
	]))))) :-
		Session = session([state('state')]),
		open_id::authorization_code('https://client.example/cb?error=access_denied&state=state', Session, _Code, []).

	test(open_id_logout_url_01, deterministic(URL == 'https://issuer.example/logout')) :-
		Provider = provider([
			issuer('https://issuer.example'),
			end_session_endpoint('https://issuer.example/logout')
		]),
		open_id::logout_url(Provider, logout_request([]), URL, []).

	test(open_id_logout_url_02, deterministic) :-
		Provider = provider([
			issuer('https://issuer.example'),
			end_session_endpoint('https://issuer.example/logout')
		]),
		Request = logout_request([
			id_token_hint('id-token'),
			post_logout_redirect_uri('https://client.example/logout/callback'),
			state('logout-state'),
			client_id('client'),
			logout_hint('user@example.com'),
			ui_locales([en, pt])
		]),
		open_id::logout_url(Provider, Request, URL, []),
		URL == 'https://issuer.example/logout?id_token_hint=id-token&post_logout_redirect_uri=https%3A%2F%2Fclient.example%2Flogout%2Fcallback&state=logout-state&client_id=client&logout_hint=user%40example.com&ui_locales=en+pt'.

	test(open_id_logout_url_03, error(domain_error(open_id_provider, missing(end_session_endpoint)))) :-
		Provider = provider([issuer('https://issuer.example')]),
		open_id::logout_url(Provider, logout_request([]), _URL, []).

	test(open_id_logout_url_04, error(domain_error(open_id_post_logout_redirect_uri, 'http://client.example/logout/callback'))) :-
		Provider = provider([
			issuer('https://issuer.example'),
			end_session_endpoint('https://issuer.example/logout')
		]),
		open_id::logout_url(
			Provider,
			logout_request([post_logout_redirect_uri('http://client.example/logout/callback')]),
			_URL,
			[]
		).

	test(open_id_authorization_response_03, error(domain_error(open_id_authorization_response, issuer_mismatch('https://issuer.example', 'https://other.example')))) :-
		open_id::authorization_response(
			'https://client.example/cb?code=code&state=state&iss=https%3A%2F%2Fother.example',
			_Response,
			[provider([issuer('https://issuer.example')])]
		).

	test(open_id_authorization_response_04, deterministic) :-
		open_id::authorization_response('https://client.example/cb?code=code', authorization_response(_), [provider([issuer('https://issuer.example')])]).

	test(open_id_authorization_code_04, error(domain_error(open_id_authorization_response, missing(iss)))) :-
		discovery_metadata('https://issuer.example/authorize', {id_token_signing_alg_values_supported-['RS256'], authorization_response_iss_parameter_supported- @true}, Metadata),
		open_id_discovery::provider('https://issuer.example', Metadata, Provider),
		Request = [client_id(client), redirect_uri('https://client.example/cb'), state(state), nonce(nonce)],
		open_id::authorization_url(Provider, Request, _, Session, []),
		open_id::authorization_code('https://client.example/cb?code=code&state=state', Session, _, []).

	test(open_id_authorization_code_05, deterministic(Code == code)) :-
		Session = session([state(state), issuer('https://issuer.example'), authorization_response_iss_parameter_supported(true)]),
		open_id::authorization_code('https://client.example/cb?code=code&state=state&iss=https%3A%2F%2Fissuer.example', Session, Code, []).

	test(open_id_authorization_response_05, error(domain_error(open_id_authorization_response, duplicate(code)))) :-
		open_id::authorization_response('https://client.example/cb?code=example&code=example', _, []).

	test(open_id_authorization_code_06, error(domain_error(open_id_authorization_response, missing(code)))) :-
		Session = session([state(example)]),
		open_id::authorization_code('https://client.example/callback?code=&state=example', Session, _, []).

	test(open_id_client_exchange_06, error(domain_error(open_id_session, issuer_mismatch('https://issuer.example', 'https://other.example')))) :-
		open_id::exchange_code(provider([issuer('https://other.example')]), example, session([issuer('https://issuer.example')]), _, []).

	test(open_id_discovery_01, deterministic) :-
		JSON = {
			issuer-'https://issuer.example',
			authorization_endpoint-'https://issuer.example/authorize',
			token_endpoint-'https://issuer.example/token',
			jwks_uri-'https://issuer.example/jwks',
			userinfo_endpoint-'https://issuer.example/userinfo',
			end_session_endpoint-'https://issuer.example/logout',
			id_token_signing_alg_values_supported-['RS256', 'ES256']
		},
		open_id_discovery::provider('https://issuer.example', JSON, Provider),
		open_id_discovery::property(Provider, userinfo_endpoint, 'https://issuer.example/userinfo'),
		open_id_discovery::property(Provider, end_session_endpoint, 'https://issuer.example/logout'),
		open_id_discovery::property(Provider, jwks_uri, 'https://issuer.example/jwks').

	test(open_id_discovery_02, deterministic(URL == 'https://issuer.example/.well-known/openid-configuration')) :-
		open_id_discovery::discovery_url('https://issuer.example/', URL).

	test(open_id_discovery_03, error(domain_error(open_id_issuer, 'https://issuer.example/path?query=value'))) :-
		open_id_discovery::discovery_url('https://issuer.example/path?query=value', _).

	test(open_id_discovery_04, error(domain_error(open_id_issuer, 'https://issuer.example/path#'))) :-
		open_id_discovery::discovery_url('https://issuer.example/path#', _).

	test(open_id_discovery_05, error(domain_error(open_id_provider, missing(authorization_endpoint)))) :-
		open_id_discovery::provider('https://issuer.example', {issuer-'https://issuer.example'}, _).

	test(open_id_discovery_06, error(domain_error(open_id_provider_metadata_url, 'https://issuer.example/authorize#section'))) :-
		discovery_metadata('https://issuer.example/authorize#section', {id_token_signing_alg_values_supported-['RS256']}, Metadata),
		open_id_discovery::provider('https://issuer.example', Metadata, _).

	test(open_id_discovery_07, error(domain_error(open_id_provider, missing(id_token_signing_alg_values_supported)))) :-
		discovery_metadata('https://issuer.example/authorize', {response_types_supported-[code]}, Metadata),
		open_id_discovery::provider('https://issuer.example', Metadata, _).

	test(open_id_discovery_08, error(domain_error(open_id_provider, invalid(id_token_signing_alg_values_supported)))) :-
		discovery_metadata('https://issuer.example/authorize', {id_token_signing_alg_values_supported-'RS256'}, Metadata),
		open_id_discovery::provider('https://issuer.example', Metadata, _).

	test(open_id_discovery_09, error(domain_error(open_id_provider_metadata_url, 'https://user@issuer.example/authorize'))) :-
		discovery_metadata('https://user@issuer.example/authorize', {id_token_signing_alg_values_supported-['RS256']}, Metadata),
		open_id_discovery::provider('https://issuer.example', Metadata, _).

	test(open_id_discovery_10, error(domain_error(open_id_provider, invalid(id_token_signing_alg_values_supported)))) :-
		discovery_metadata('https://issuer.example/authorize', {id_token_signing_alg_values_supported-['RS256', {}]}, Metadata),
		open_id_discovery::provider('https://issuer.example', Metadata, _).

	test(open_id_discovery_11, error(domain_error(open_id_provider, invalid(id_token_signing_alg_values_supported)))) :-
		discovery_metadata('https://issuer.example/authorize', {id_token_signing_alg_values_supported-['RS256', []]}, Metadata),
		open_id_discovery::provider('https://issuer.example', Metadata, _).

	test(open_id_jwks_01, deterministic(Key == RSAKey)) :-
		rsa_public_jwk(RSAKey),
		JWKSet = {keys-[{kty-'RSA', kid-'1', alg-'RS256', use-sig, n-'AQAB', e-'AQAB'}, RSAKey]},
		Header = {alg-'RS256', kid-'1'},
		open_id_jwks::select_key(JWKSet, Header, Key).

	test(open_id_jwks_02, deterministic(Key == ECKey)) :-
		ECKey = {kty-'EC', crv-'P-256', key_ops-[verify], x-'f83OJ3D2xF1Bg8vub9tLe1gHMzV76e8Tus9uPHvRVEU', y-'x_FEzRu9m36HLN_tue659LNpXW6pCyStikYjKIWI5a0'},
		JWKSet = {keys-[{kty-'RSA', kid-'unused', alg-'RS256', use-sig, n-'AQAB', e-'AQAB'}, ECKey]},
		Header = {alg-'ES256'},
		open_id_jwks::select_key(JWKSet, Header, Key).

	test(open_id_jwks_03, error(domain_error(open_id_jwt_header, {alg-'RS256', kid-1}))) :-
		rsa_jwk_set(JWKSet),
		open_id_jwks::select_key(JWKSet, {alg-'RS256', kid-1}, _).

	test(open_id_jwks_04, error(existence_error(open_id_jwk, {alg-'RS256', kid-none}))) :-
		rsa_jwk_set(JWKSet),
		open_id_jwks::select_key(JWKSet, {alg-'RS256', kid-none}, _).

	test(open_id_jwks_05, error(existence_error(open_id_jwk, {alg-'HS256'}))) :-
		open_id_jwks::select_key({keys-[]}, {alg-'HS256'}, _).

	test(open_id_jwks_06, error(domain_error(open_id_jwks, {}))) :-
		open_id_jwks::select_key({}, {alg-'RS256'}, _).

	test(open_id_der_01, deterministic) :-
		rsa_public_jwk(Key),
		open_id_der::public_key_pem(Key, PEM),
		rsa_public_pem(Expected),
		atom_concat('-----BEGIN PUBLIC KEY-----\n', BodyAndFooter, Expected),
		atom_concat(Body, '-----END PUBLIC KEY-----\n', BodyAndFooter),
		atom::split(Body, '\n', Lines),
		atomic_list_concat(Lines, Base64),
		^^assertion(atom::split(PEM, '\n', ['-----BEGIN PUBLIC KEY-----', Base64, '-----END PUBLIC KEY-----', ''])).

	test(open_id_der_02, deterministic) :-
		ECKey = {kty-'EC', crv-'P-256', x-'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA', y-'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA'},
		open_id_der::public_key_pem(ECKey, PEM),
		^^assertion(PEM == '-----BEGIN PUBLIC KEY-----\nMFkwEwYHKoZIzj0CAQYIKoZIzj0DAQcDQgAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA==\n-----END PUBLIC KEY-----\n').

	test(open_id_der_03, deterministic(DER == Expected)) :-
		es256_signature_fixture(Signature),
		open_id_der::es256_signature_der(Signature, DER),
		list::take(32, Signature, R, [0| S]),
		list::append([[48,67,2,32], R, [2,31], S], Expected).

	test(open_id_der_04, error(domain_error(open_id_jwk_public_key, {kty-'oct'}))) :-
		open_id_der::public_key_pem({kty-'oct'}, _).

	test(open_id_der_05, error(domain_error(open_id_es256_signature, [1, 2, 3]))) :-
		open_id_der::es256_signature_der([1, 2, 3], _).

	test(open_id_der_06, deterministic) :-
		open_id_der::public_key_pem({kty-'RSA', n-'', e-''}, PEM),
		^^assertion(PEM == '-----BEGIN PUBLIC KEY-----\nMBowDQYJKoZIhvcNAQEBBQADCQAwBgIBAAIBAA==\n-----END PUBLIC KEY-----\n').

	test(open_id_der_07, error(domain_error(open_id_es256_signature, _))) :-
		es256_signature_fixture([_| Tail]),
		open_id_der::es256_signature_der([256| Tail], _).

	test(open_id_jwt_decode_01, deterministic) :-
		rs256_token(Token),
		open_id_jwt::decode(Token, Header, Claims),
		^^assertion(Header == {alg-'RS256', kid-'1'}),
		^^assertion(Claims == {
			iss-'https://issuer.example',
			aud-'client',
			azp-'client',
			nonce-'nonce',
			exp-4102444800,
			nbf-1700000000,
			iat-1700000000,
			custom-'ok',
			sub-subject
		}).

	test(open_id_jwt_claims_01, error(domain_error(open_id_jwt_algorithm, none))) :-
		Provider = provider([issuer('https://issuer.example')]),
		JWKSet = {keys-[{kty-'RSA', kid-'1', alg-'RS256', n-'AQAB', e-'AQAB'}]},
		Token = 'eyJhbGciOiJub25lIn0.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIn0.',
		open_id::verify_id_token(Token, Provider, JWKSet, _Claims, [expected_audience('client')]).

	test(open_id_jwt_verify_01, deterministic) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, Claims, [expected_audience('client'), expected_nonce('nonce'), required_claims([custom]), now(1700000001)]),
		^^assertion(Claims == {
			iss-'https://issuer.example',
			aud-'client',
			azp-'client',
			nonce-'nonce',
			exp-4102444800,
			nbf-1700000000,
			iat-1700000000,
			custom-'ok',
			sub-subject
		}).

	test(open_id_jwt_verify_02, deterministic) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token_list_aud(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, Claims, [expected_audience('client'), trusted_audiences([other]), expected_nonce('nonce'), required_claims([custom]), now(1700000001)]),
		^^assertion(Claims == {
			iss-'https://issuer.example',
			aud-['client', 'other'],
			azp-'client',
			nonce-'nonce',
			exp-4102444800,
			nbf-1700000000,
			iat-1700000000,
			custom-'ok',
			sub-subject
		}).

	test(open_id_jwt_verify_03, error(domain_error(open_id_claims, missing(sub)))) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token_missing_sub(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, _Claims, [expected_audience('client'), expected_nonce('nonce'), required_claims([custom]), now(1700000001)]).

	test(open_id_jwt_verify_04, error(domain_error(open_id_claims, missing(iat)))) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token_missing_iat(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, _Claims, [expected_audience('client'), expected_nonce('nonce'), required_claims([custom]), now(1700000001)]).

	test(open_id_jwt_verify_05, error(domain_error(open_id_claim(iat), 1700000900))) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token_future_iat(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, _Claims, [expected_audience('client'), expected_nonce('nonce'), required_claims([custom]), now(1700000001)]).

	test(open_id_jwt_verify_06, error(domain_error(open_id_claim(aud), [client, other]))) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token_list_aud(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, _, [expected_audience(client), now(1700000001)]).

	test(open_id_jwt_verify_07, error(domain_error(open_id_claim(nonce), nonce))) :-
		Provider = provider([issuer('https://issuer.example'), authorization_endpoint('https://issuer.example/authorize')]),
		Request = [client_id(client), redirect_uri('https://client.example/cb'), nonce(different_nonce)],
		open_id::authorization_url(Provider, Request, _, session(Session), []),
		memberchk(nonce(Nonce), Session),
		rsa_jwk_set(JWKSet),
		rs256_token(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, _, [expected_audience(client), expected_nonce(Nonce), now(1700000001)]).

	test(open_id_jwt_verify_08, error(domain_error(option, trusted_audiences([other| _])))) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token_list_aud(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, _, [expected_audience(client), trusted_audiences([other| _]), now(1700000001)]).

	test(open_id_jwt_verify_09, error(domain_error(jwt_claim(exp), 4102444800))) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, _, [expected_audience(client), now(4102444800), clock_skew(0)]).

	test(open_id_jwt_verify_10, error(domain_error(option, allow_algorithms(['HS256'])))) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(JWKSet),
		rs256_token(Token),
		open_id::verify_id_token(Token, Provider, JWKSet, _, [allow_algorithms(['HS256']), expected_audience(client), now(1700000001)]).

	test(open_id_jwt_verify_11, error(domain_error(jwt_es256_signature, [1, 2, 3]))) :-
		open_id::verify_id_token('eyJhbGciOiJFUzI1NiJ9.e30.AQID', provider([]), _, []).

	test(open_id_jwt_verify_12, error(domain_error(open_id_id_token_signature, invalid_length(0)))) :-
		open_id::verify_id_token('eyJhbGciOiJSUzI1NiJ9.e30.', provider([]), _, []).

	test(open_id_jwt_verify_13, deterministic) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_public_jwk(ValidKey),
		UnusableKey = {kty-'RSA', kid-'1', n-'AQAB', e-'AQAB'},
		rs256_token(Token),
		open_id::verify_id_token(Token, Provider, {keys-[UnusableKey, ValidKey]}, Claims, [expected_audience(client), now(1700000001)]),
		jwt::claim(Claims, sub, subject).

	test(open_id_jwt_verify_14, error(domain_error(jwt_header, {alg-'RS256', kid-1}))) :-
		open_id::verify_id_token('eyJhbGciOiJSUzI1NiIsImtpZCI6MX0.e30.', provider([]), _, []).

	test(open_id_representation_invalid, error(domain_error(open_id_text_representation, invalid))) :-
		open_id(invalid)::verify_id_token(bad, provider([]), {}, _, []).

	test(open_id_jwt_subject_01, error(domain_error(open_id_claim(sub), {}))) :-
		verify_subject('eyJhbGciOiJFUzI1NiJ9.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwic3ViIjp7fSwiYXVkIjoiY2xpZW50IiwiaWF0IjoxNzAwMDAwMDAwLCJleHAiOjQxMDI0NDQ4MDB9.vn7RQrLLxVHf8jUm16QlD_7zf9IHDuiXDkfHoGpRjWqdNCT1cfjnmBsmAg47Wb-8VWnSHyJLYU02gKxCzPKiNQ', _).

	test(open_id_jwt_subject_02, error(domain_error(open_id_claim(sub), []))) :-
		verify_subject('eyJhbGciOiJFUzI1NiJ9.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwic3ViIjpbXSwiYXVkIjoiY2xpZW50IiwiaWF0IjoxNzAwMDAwMDAwLCJleHAiOjQxMDI0NDQ4MDB9.LI4vOUPsW883sfb-rfkw5xuM-PtW_rYhsaok30PF2eNHCxL-2OTvdVfkJXIInQaVSJ-ERIasXHKJE4Nz3e3DHg', _).

	test(open_id_jwt_subject_03, deterministic(Subject == '{}')) :-
		verify_subject('eyJhbGciOiJFUzI1NiJ9.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwic3ViIjoie30iLCJhdWQiOiJjbGllbnQiLCJpYXQiOjE3MDAwMDAwMDAsImV4cCI6NDEwMjQ0NDgwMH0.EVM0VKBcHKmNx4am63mMBxTLXyvqA54sY2v57hXS4RDILv4tVeZ17bN6IWnirya17PaZW9cMjHCCb5gWoRbnhw', Subject).

	test(open_id_jwt_subject_04, deterministic(Subject == '[]')) :-
		verify_subject('eyJhbGciOiJFUzI1NiJ9.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwic3ViIjoiW10iLCJhdWQiOiJjbGllbnQiLCJpYXQiOjE3MDAwMDAwMDAsImV4cCI6NDEwMjQ0NDgwMH0.Nfo1U8Cko0eYILdARp7Qq_xXdwQV5CU7IFLH0zwe29rFTKy87G8TBeGOoyJNCzo4IahQu9HBKAAb1eQ4DAOI4g', Subject).

	test(open_id_jwt_string_claims_01, error(domain_error(open_id_claim(aud), {}))) :-
		validate_string_claims('{"iss":"issuer","sub":"s","aud":{},"nonce":"{}","iat":1,"exp":100}').

	test(open_id_jwt_string_claims_02, error(domain_error(open_id_claim(nonce), {}))) :-
		validate_string_claims('{"iss":"issuer","sub":"s","aud":"{}","nonce":{},"iat":1,"exp":100}').

	test(open_id_jwt_string_claims_03, error(domain_error(open_id_claim(azp), {}))) :-
		validate_string_claims('{"iss":"issuer","sub":"s","aud":["{}","[]"],"azp":{},"nonce":"{}","iat":1,"exp":100}').

	test(open_id_jwt_string_claims_04, deterministic) :-
		validate_string_claims('{"iss":"issuer","sub":"s","aud":["{}","[]"],"azp":"{}","nonce":"{}","iat":1,"exp":100}').

	test(open_id_client_json_charset, deterministic) :-
		Bytes = [123,34,115,117,98,34,58,34,233,34,125],
		Type = 'application/provider+json',
		Response = response(http(1,1), status(200,'OK'), [], content(Type, binary(Bytes)), [content_type(Type, [charset-'iso-8859-1'])]),
		open_id_client(codes) << response_json(Response, Parsed),
		^^assertion(Parsed == json([codes([115,117,98])-codes([233])])).

	test(open_id_userinfo_subject_01, error(domain_error(option, expected_subject('')))) :-
		open_id::userinfo(provider([]), access, _, [expected_subject('')]).

	test(open_id_userinfo_subject_02, error(domain_error(option, expected_subject([x])))) :-
		open_id::userinfo(provider([]), access, _, [expected_subject([x])]).

	test(open_id_token_response_01, error(domain_error(open_id_token_response, invalid(access_token)))) :-
		json(list, dash, codes)::parse(atom('{"access_token":{},"token_type":"Bearer"}'), Parsed),
		open_id_client(atom) << tokens(refresh_token, Parsed, _).

	test(open_id_token_response_02, error(domain_error(open_id_token_response, invalid(token_type)))) :-
		json(list, dash, codes)::parse(atom('{"access_token":"access","token_type":[]}'), Parsed),
		open_id_client(atom) << tokens(refresh_token, Parsed, _).

	test(open_id_token_response_03, error(domain_error(open_id_token_response, invalid(id_token)))) :-
		json(list, dash, codes)::parse(atom('{"access_token":"access","token_type":"Bearer","id_token":{}}'), Parsed),
		open_id_client(atom) << tokens(authorization_code, Parsed, _).

	test(open_id_openssl_01, error(existence_error(os_command, '__missing_open_id_test_command__'))) :-
		rsa_public_pem(PEM),
		open_id_openssl::verify('RS256', PEM, 'ignored', [0], [openssl_executable('__missing_open_id_test_command__')]).

	test(open_id_openssl_02, deterministic) :-
		rsa_public_pem(PEM),
		rs256_token(Token),
		jwt_signing_input_signature(Token, SigningInput, Signature),
		once(open_id_openssl::verify('RS256', PEM, SigningInput, Signature, [])).

	test(open_id_openssl_03, false) :-
		rsa_public_pem(PEM),
		rs256_token(Token),
		jwt_signing_input_signature(Token, SigningInput, Signature0),
		alter_signature(Signature0, Signature),
		open_id_openssl::verify('RS256', PEM, SigningInput, Signature, []).

	test(open_id_openssl_04, false) :-
		rsa_public_pem(PEM),
		es256_signature_fixture(Signature),
		open_id_openssl::verify('ES256', PEM, 'ignored', Signature, []).

	test(open_id_openssl_05, false) :-
		rs256_token(Token),
		jwt_signing_input_signature(Token, SigningInput, Signature0),
		alter_signature(Signature0, Signature),
		rsa_public_jwk(Key),
		jwt::verify_signature('RS256', SigningInput, Signature, Key, []).

	test(open_id_client_exchange_02, error(domain_error(open_id_session, missing(session([]), client_id)))) :-
		Provider = provider([token_endpoint('http://127.0.0.1:1/token')]),
		open_id::exchange_code(Provider, 'code', session([]), _Tokens, [allow_insecure_http(true)]).

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.
		:- private(jwt_message_/1).
		:- dynamic(jwt_message_/1).

		test(open_id_client_exchange_01, deterministic) :-
			with_test_server(exchange_code_assertions).

		test(open_id_jwks_shared_representations, deterministic) :-
			with_running_server(shared_representations).

		test(open_id_discover_01, deterministic) :-
			with_test_server(discover_assertions).

		test(open_id_jwks_http_01, deterministic) :-
			with_test_server(jwks_assertions).

		test(open_id_jwks_http_02, error(domain_error(open_id_jwks, non_public_key))) :-
			with_running_server(jwks_rejects_symmetric_keys).

		test(open_id_jwks_http_03, error(domain_error(jwt_jwks, _))) :-
			with_running_server(jwks_key_identifier({})).

		test(open_id_jwks_http_04, error(domain_error(jwt_jwks, _))) :-
			with_running_server(jwks_key_identifier([])).

		test(open_id_jwks_http_05, deterministic) :-
			with_running_server(jwks_key_identifier(codes([123,125]))).

		test(open_id_client_exchange_03, deterministic) :-
			with_test_server(exchange_code_client_secret_post_assertions).

		test(open_id_client_exchange_04, deterministic) :-
			with_test_server(exchange_code_client_secret_basic_assertions).

		test(open_id_client_exchange_05, error(domain_error(open_id_token_response, missing(id_token)))) :-
			with_test_server(exchange_code_without_id_token).

		test(open_id_refresh_token_01, deterministic) :-
			with_test_server(refresh_token_assertions).

		test(open_id_userinfo_01, deterministic) :-
			with_test_server(userinfo_assertions).

		test(open_id_userinfo_02, error(domain_error(open_id_claim(sub), '123'))) :-
			with_test_server(userinfo_subject_mismatch).

		test(open_id_userinfo_03, error(domain_error(open_id_userinfo, missing(sub)))) :-
			with_test_server(userinfo_response('/userinfo_without_sub')).

		test(open_id_userinfo_04, error(domain_error(open_id_userinfo, duplicate(sub)))) :-
			with_test_server(userinfo_duplicate_member('/userinfo_duplicate_sub')).

		test(open_id_userinfo_05, error(domain_error(open_id_userinfo, duplicate(name)))) :-
			with_test_server(userinfo_duplicate_member('/userinfo_duplicate_name')).

		test(open_id_userinfo_06, error(domain_error(open_id_claim(sub), {}))) :-
			with_test_server(userinfo_response('/userinfo_object_sub')).

		test(open_id_userinfo_07, error(domain_error(open_id_claim(sub), []))) :-
			with_test_server(userinfo_response('/userinfo_array_sub')).

		test(open_id_userinfo_08, deterministic) :-
			with_running_server(userinfo_string_subject('/userinfo_braces', '{}')).

		test(open_id_userinfo_09, deterministic) :-
			with_running_server(userinfo_string_subject('/userinfo_brackets', '[]')).

		test(open_id_token_response_04, deterministic) :-
			with_running_server(token_response_strings).

		test(open_id_cached_jwks_01, deterministic) :-
			with_test_server(cached_jwks_assertions).

		test(open_id_cached_jwks_02, deterministic) :-
			with_running_server(cached_jwks_clock_assertions).

		test(open_id_cached_jwks_03, deterministic) :-
			with_running_server(cached_jwks_invalid_replacement_assertions).

		test(open_id_cached_jwks_04, deterministic) :-
			with_running_server(cached_jwks_concurrent_assertions).

		test(open_id_cached_jwks_05, error(domain_error(open_id_provider_metadata_url, _))) :-
			with_running_server(cached_jwks_transport_policy).

		test(open_id_cached_jwks_06, deterministic) :-
			with_running_server(cached_jwks_concurrent_rotation).

		test(open_id_cached_jwks_07, deterministic) :-
			with_running_server(cached_jwks_request_partitions).

		test(open_id_cached_jwks_08, deterministic) :-
			with_running_server(cached_jwks_cancelled_waiter).

		test(open_id_cached_jwks_09, deterministic) :-
			with_running_server(cached_jwks_header_bypass).

		test(open_id_cached_jwks_10, deterministic) :-
			with_running_server(cached_jwks_expiry).

		test(open_id_cached_jwks_11, deterministic) :-
			with_running_server(cached_jwks_capacity).

		test(open_id_verify_id_token_cached_01, deterministic) :-
			with_test_server(verify_id_token_cached_assertions, 2).

		test(open_id_verify_id_token_cached_02, deterministic) :-
			with_running_server(cached_jwks_preflight).

		test(open_id_verify_id_token_cached_03, deterministic) :-
			with_running_server(cached_jwks_refresh_interval).

		test(open_id_verify_id_token_cached_04, deterministic) :-
			with_running_server(cached_jwks_mixed_keys).

		test(open_id_verify_id_token_cached_05, deterministic) :-
			with_running_server(cached_jwks_decode_once).

		test(open_id_cached_key_validation_once, deterministic) :-
			with_running_server(cached_key_validation_once).

		test(open_id_uncached_jwks_headers, deterministic) :-
			with_running_server(uncached_jwks(headers([authorization-'Bearer fixture']))).

		test(open_id_uncached_jwks_properties, deterministic) :-
			with_running_server(uncached_jwks(properties([cookies([session-fixture])]))).

		test(open_id_cached_key_replacement, deterministic) :-
			with_running_server(cached_key_replacement).

		test(open_id_cached_key_policy, error(existence_error(jwt_jwk, _))) :-
			with_running_server(cached_key_policy).

		test(open_id_supplied_key_selection, deterministic) :-
			rs256_token(Token),
			rsa_public_jwk_json('1', Key),
			rsa_public_jwk_json('2', Other),
			Provider = provider([issuer('https://issuer.example')]),
			Options = [expected_audience(client), now(1700000001)],
			key_selection_messages(open_id::verify_id_token(Token, Provider, {keys-[Other, Key]}, Claims, Options), Messages),
			jwt::claim(Claims, sub, subject),
			^^assertion(Messages == [atom]).

		test(jwt_supplied_header_validation_once, deterministic) :-
			rs256_token(Token),
			rsa_public_jwk_json('1', Key),
			header_validation_messages(jwt::verify(Token, {keys-[Key]}, Claims, [now(1700000001)]), Messages),
			jwt::claim(Claims, sub, subject),
			^^assertion(Messages == [header_algorithm/2, allowed_algorithm/2, validate_header_fields/1]).

		test(open_id_supplied_header_validation_once, deterministic) :-
			rs256_token(Token),
			rsa_public_jwk_json('1', Key),
			Provider = provider([issuer('https://issuer.example')]),
			Options = [expected_audience(client), now(1700000001)],
			header_validation_messages(open_id::verify_id_token(Token, Provider, {keys-[Key]}, Claims, Options), Messages),
			jwt::claim(Claims, sub, subject),
			^^assertion(Messages == [header_algorithm/2, allowed_algorithm/2, validate_header_fields/1]).

		test(open_id_verify_key_compatibility_once, deterministic) :-
			rs256_token(Token),
			rsa_public_jwk(Key),
			jwt::claim(Key, n, Modulus),
			Other = {kty-'RSA', kid-'1', n-Modulus, e-'Aw'},
			Provider = provider([issuer('https://issuer.example')]),
			Options = [expected_audience(client), now(1700000001)],
			key_processing_messages(open_id::verify_id_token(Token, Provider, {keys-[Other, Key]}, Claims, Options), Messages),
			jwt::claim(Claims, sub, subject),
			^^assertion(Messages == [public_key_pem/2, public_key_pem/2]).

		% auxiliary predicates

		before(jwt_compact(_), Message, _) :-
			functor(Message, Name, Arity),
			assertz(jwt_message_(Name/Arity)).
		before(jwt_der(_), Message, _) :-
			functor(Message, Name, Arity),
			assertz(jwt_message_(Name/Arity)).
		before(jwt_jwa(_), Message, _) :-
			functor(Message, Name, Arity),
			(	memberchk(Name, [header_algorithm, allowed_algorithm, validate_header, validate_header_fields]) ->
				assertz(jwt_message_(Name/Arity))
			;	true
			).
		before(jwt_jwks(Representation), _, _) :-
			assertz(jwt_message_(Representation)).

		header_validation_messages(Goal, Messages) :-
			verification_messages(jwt_jwa(_), Goal, Messages).

		key_selection_messages(Goal, Messages) :-
			verification_messages(jwt_jwks(_), Goal, Messages).

		key_processing_messages(Goal, Messages) :-
			verification_messages(jwt_der(_), Goal, Messages).

		verification_messages(Object, Goal, Messages) :-
			this(Monitor),
			retractall(jwt_message_(_)),
			setup_call_cleanup(
				define_events(before, Object, _, _, Monitor),
				once(call(Goal)),
				abolish_events(before, Object, _, _, Monitor)
			),
			findall(Message, jwt_message_(Message), Messages).

		cached_key_validation_once(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001)],
			rsa_jwk_set(Set),
			open_id_test_handler::set_jwks_sequence([Set]),
			key_processing_messages(open_id::cached_jwks(Provider, _, Options), Prepared),
			rs256_token(Token),
			key_processing_messages(open_id::verify_id_token(Token, Provider, Claims, Options), Rebuilt),
			key_selection_messages(open_id::verify_id_token(Token, Provider, Claims, Options), Rescanned),
			jwt::claim(Claims, sub, subject),
			^^assertion(Prepared == [public_key_pem/2]),
			^^assertion(Rebuilt == []),
			^^assertion(Rescanned == []).

		uncached_jwks(Option, Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001), Option],
			rsa_jwk_set(Set),
			open_id_test_handler::set_jwks_sequence([Set, Set]),
			key_processing_messages(open_id::cached_jwks(Provider, Result, Options), Messages),
			^^assertion(Result == Set),
			^^assertion(Messages == [valid_public_key/2]),
			rs256_token(Token),
			open_id::verify_id_token(Token, Provider, Claims, Options),
			jwt::claim(Claims, sub, subject),
			cache_entry_count(0).

		cached_key_replacement(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001)],
			rsa_public_jwk(Key),
			jwt::claim(Key, n, Modulus),
			Other = {kty-'RSA', kid-'1', n-Modulus, e-'Aw'},
			open_id_test_handler::set_jwks_sequence([{keys-[Other, Key]}, {keys-[Other]}]),
			rs256_token(Token),
			open_id::verify_id_token(Token, Provider, _, Options),
			open_id_jwks_cache::clear(Provider),
			\+ open_id::verify_id_token(Token, Provider, _, Options).

		cached_key_policy(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			Options = [allow_insecure_http(true), refresh_on_unknown_kid(false), expected_audience(client), now(1700000001)],
			rsa_public_jwk(Key),
			jwt::claim(Key, n, Modulus),
			Encryption = {kty-'RSA', kid-'1', n-Modulus, e-'AQAB', use-enc},
			Signing = {kty-'RSA', kid-'1', n-Modulus, e-'AQAB', key_ops-[sign]},
			Other = {kty-'RSA', kid-'1', n-Modulus, e-'AQAB', alg-'RS512'},
			open_id_test_handler::set_jwks_sequence([{keys-[Encryption, Signing, Other]}]),
			rs256_token(Token),
			open_id::verify_id_token(Token, Provider, _, Options).

		exchange_code_assertions(Port) :-
			local_provider(Port, Provider),
			open_id_discovery::property(Provider, issuer, Issuer),
			Session = session([issuer(Issuer), client_id('client'), redirect_uri('http://127.0.0.1/cb'), code_verifier('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk')]),
			open_id::exchange_code(Provider, 'code', Session, Tokens, [allow_insecure_http(true)]),
			Tokens = tokens(Properties),
			memberchk(access_token('access'), Properties),
			memberchk(token_type('Bearer'), Properties),
			memberchk(id_token(id), Properties).

		exchange_code_without_id_token(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/token_without_id', Endpoint),
			Provider = provider([token_endpoint(Endpoint)]),
			Session = session([client_id(client), redirect_uri('http://127.0.0.1/cb'), code_verifier('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk')]),
			open_id::exchange_code(Provider, code, Session, _, [allow_insecure_http(true)]).

		exchange_code_client_secret_post_assertions(Port) :-
			local_provider(Port, Provider),
			Session = session([client_id('client'), redirect_uri('http://127.0.0.1/cb'), code_verifier('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk')]),
			open_id::exchange_code(Provider, 'code', Session, Tokens, [allow_insecure_http(true), client_authentication(client_secret_post('secret'))]),
			Tokens = tokens(Properties),
			memberchk(access_token('post-access'), Properties).

		exchange_code_client_secret_basic_assertions(Port) :-
			local_provider(Port, Provider),
			Session = session([client_id('client'), redirect_uri('http://127.0.0.1/cb'), code_verifier('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk')]),
			open_id::exchange_code(Provider, 'code', Session, Tokens, [allow_insecure_http(true), client_authentication(client_secret_basic('secret'))]),
			Tokens = tokens(Properties),
			memberchk(access_token('basic-access'), Properties).

		shared_representations(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001)],
			rsa_public_jwk_json('1', First),
			rsa_public_jwk_json('2', Second),
			open_id_test_handler::set_jwks_sequence([{keys-[First]}, {keys-[Second]}]),
			json::generate(atom(JSON), {keys-[First]}),
			json(codes)::parse(atom(JSON), Codes),
			json(chars)::parse(atom(JSON), Chars),
			open_id(codes)::cached_jwks(Provider, Codes, Options),
			once(open_id_jwks_store << cached_jwks_(jwks_request(URI, _), _, _, entry(Stored, _))),
			json(list, dash, codes)::parse(atom(JSON), Parsed),
			^^assertion(Stored == Parsed),
			open_id::cached_jwks(Provider, {keys-[First]}, Options),
			open_id(chars)::cached_jwks(Provider, Chars, Options),
			rs256_token(Token),
			open_id(chars)::verify_id_token(Token, Provider, Claims, Options),
			jwt(chars)::claim(Claims, sub, chars([s,u,b,j,e,c,t])),
			open_id_jwks_cache(chars)::clear(Provider),
			open_id(atom)::cached_jwks(Provider, {keys-[Second]}, Options).

		discover_assertions(Port) :-
			local_issuer(Port, Issuer),
			test_http_options(Options),
			open_id::discover(Issuer, Provider, Options),
			local_provider(Port, ExpectedProvider),
			ExpectedProvider = provider(ExpectedProperties),
			memberchk(issuer(Issuer), ExpectedProperties),
			open_id_discovery::property(Provider, issuer, Issuer),
			open_id_discovery::property(Provider, token_endpoint, TokenEndpoint),
			open_id_discovery::property(Provider, end_session_endpoint, EndSessionEndpoint),
			memberchk(token_endpoint(TokenEndpoint), ExpectedProperties),
			memberchk(end_session_endpoint(EndSessionEndpoint), ExpectedProperties).

		jwks_assertions(Port) :-
			local_provider(Port, Provider),
			test_http_options(Options),
			open_id::jwks(Provider, JWKSet, Options),
			JWKSet == {keys-[]}.

		refresh_token_assertions(Port) :-
			local_provider(Port, Provider),
			open_id::refresh_token(
				Provider,
				'refresh',
				Tokens,
				[
					allow_insecure_http(true),
					client_id('client'),
					client_authentication(client_secret_basic('secret')),
					scope([openid, profile])
				]
			),
			Tokens = tokens(Properties),
			memberchk(access_token('refreshed-access'), Properties),
			memberchk(refresh_token('rotated-refresh'), Properties),
			memberchk(scope('openid profile'), Properties).

		userinfo_assertions(Port) :-
			local_provider(Port, Provider),
			open_id::userinfo(Provider, 'access', Claims, [allow_insecure_http(true), expected_subject('123')]),
			Claims == {sub-'123', name-'Alice'}.

		userinfo_subject_mismatch(Port) :-
			local_provider(Port, Provider),
			open_id::userinfo(Provider, access, _, [allow_insecure_http(true), expected_subject('456')]).

		userinfo_string_subject(Path, Subject, Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, Path, Endpoint),
			open_id::userinfo(provider([userinfo_endpoint(Endpoint)]), access, Claims, [allow_insecure_http(true), expected_subject(Subject)]),
			^^assertion(Claims == {sub-Subject, name-'Alice'}).

		token_response_strings(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/token_strings', Endpoint),
			open_id::refresh_token(provider([token_endpoint(Endpoint)]), refresh, Tokens, [allow_insecure_http(true), client_id(client)]),
			^^assertion(Tokens == tokens([access_token('{}'), token_type('[]'), raw({access_token-'{}', token_type-'[]'})])).

		userinfo_response(Path, Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, Path, Endpoint),
			open_id::userinfo(provider([userinfo_endpoint(Endpoint)]), access, _, [allow_insecure_http(true)]).

		userinfo_duplicate_member(Path, Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, Path, Endpoint),
			open_id::userinfo(provider([userinfo_endpoint(Endpoint)]), access, _, [allow_insecure_http(true), expected_subject('123')]).

		jwks_key_identifier(Value, Port) :-
			local_jwks_uri(Port, URI),
			rsa_public_jwk_json(Value, Key),
			open_id_test_handler::set_jwks_sequence([{keys-[Key]}]),
			open_id::jwks(provider([jwks_uri(URI)]), JWKSet, [allow_insecure_http(true)]),
			rsa_public_jwk_json('{}', Expected),
			^^assertion(JWKSet == {keys-[Expected]}).

		jwks_rejects_symmetric_keys(Port) :-
			local_jwks_uri(Port, URI),
			open_id_test_handler::set_jwks_sequence([{keys-[{kty-oct, k-'MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY'}]}]),
			open_id::jwks(provider([jwks_uri(URI)]), _, [allow_insecure_http(true)]).

		cached_jwks_assertions(Port) :-
			local_jwks_uri(Port, JWKsURI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(JWKsURI)]),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::reset_jwks_sequence,
			open_id_test_handler::set_jwks_sequence([{keys-[FirstKey]}, {keys-[SecondKey]}]),
			open_id_jwks_cache::clear,
			open_id::cached_jwks(Provider, FirstJWKSet, [allow_insecure_http(true), jwks_cache_ttl(3600)]),
			open_id::cached_jwks(Provider, SecondJWKSet, [allow_insecure_http(true), jwks_cache_ttl(3600)]),
			FirstJWKSet == {keys-[FirstKey]},
			SecondJWKSet == FirstJWKSet,
			open_id_test_handler::reset_jwks_sequence.

		cached_jwks_clock_assertions(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([jwks_uri(URI)]),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::set_jwks_sequence([{keys-[FirstKey]}, {keys-[SecondKey]}]),
			open_id::cached_jwks(Provider, First, [allow_insecure_http(true), now(1)]),
			open_id::cached_jwks(Provider, Cached, [allow_insecure_http(true)]),
			^^assertion(First == {keys-[FirstKey]}),
			^^assertion(Cached == First).

		cached_jwks_invalid_replacement_assertions(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([jwks_uri(URI)]),
			rsa_public_jwk_json('1', Key),
			Invalid = {keys-[{kty-'RSA', kid-key}]},
			open_id_test_handler::set_jwks_sequence([{keys-[Key]}, Invalid]),
			open_id::cached_jwks(Provider, First, [allow_insecure_http(true)]),
			catch(
				(open_id::cached_jwks(Provider, _, [allow_insecure_http(true), jwks_cache_ttl(0)]), Rejected = false),
				error(domain_error(jwt_jwks, Invalid), _),
				Rejected = true
			),
			open_id::cached_jwks(Provider, Cached, [allow_insecure_http(true)]),
			^^assertion(Rejected == true),
			^^assertion(Cached == First).

		cached_jwks_concurrent_assertions(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([jwks_uri(URI)]),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::set_jwks_sequence([held({keys-[FirstKey]}), {keys-[SecondKey]}]),
			threaded((
				open_id::cached_jwks(Provider, First, [allow_insecure_http(true)]),
				open_id::cached_jwks(Provider, Second, [allow_insecure_http(true)]),
				release_shared_jwks_response
			)),
			^^assertion(First == {keys-[FirstKey]}),
			^^assertion(Second == First).

		cached_jwks_transport_policy(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([jwks_uri(URI)]),
			open_id_test_handler::set_jwks_sequence([{keys-[]}]),
			open_id::cached_jwks(Provider, _, [allow_insecure_http(true)]),
			open_id::cached_jwks(Provider, _, []).

		cached_jwks_concurrent_rotation(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			rs256_token_rotated_kid(Token),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::set_jwks_sequence([{keys-[FirstKey]}, held({keys-[SecondKey]})]),
			open_id::cached_jwks(Provider, _, [allow_insecure_http(true)]),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001)],
			threaded((
				open_id::verify_id_token(Token, Provider, First, Options),
				open_id::verify_id_token(Token, Provider, Second, Options),
				release_shared_jwks_response
			)),
			jwt::claim(First, sub, subject),
			^^assertion(First == Second).

		release_shared_jwks_response :-
			setup_call_cleanup(
				open_id_test_handler::wait_for_jwks_request,
				wait_for_cache_waiter(500),
				open_id_test_handler::release_jwks_response
			).

		cached_jwks_request_partitions(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/partitioned_jwks', URI),
			Provider = provider([jwks_uri(URI)]),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::set_jwks_sequence([{keys-[FirstKey]}, {keys-[SecondKey]}]),
			FirstOptions = [allow_insecure_http(true), query([view-one])],
			SecondOptions = [allow_insecure_http(true), query([view-two])],
			open_id::cached_jwks(Provider, First, FirstOptions),
			open_id::cached_jwks(Provider, Second, SecondOptions),
			open_id::cached_jwks(Provider, Cached, FirstOptions),
			^^assertion(First == {keys-[FirstKey]}),
			^^assertion(Second == {keys-[SecondKey]}),
			^^assertion(Cached == First).

		cached_jwks_header_bypass(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([jwks_uri(URI)]),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::set_jwks_sequence([{keys-[FirstKey]}, {keys-[SecondKey]}]),
			Options = [allow_insecure_http(true), headers([authorization-'Bearer fixture'])],
			open_id::cached_jwks(Provider, First, Options),
			open_id::cached_jwks(Provider, Second, Options),
			^^assertion(First == {keys-[FirstKey]}),
			^^assertion(Second == {keys-[SecondKey]}).

		cached_jwks_expiry(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/partitioned_jwks', URI),
			Provider = provider([jwks_uri(URI)]),
			open_id::cached_jwks(Provider, _, [allow_insecure_http(true), query([view-old]), jwks_cache_ttl(0.1)]),
			open_id_jwks_store << (cached_jwks_(Old, _, _, _), assertz(last_key_miss_refresh_(Old, 0))),
			os::sleep(1),
			open_id::cached_jwks(Provider, _, [allow_insecure_http(true), query([view-new])]),
			cache_entry_count(Count),
			(\+ (open_id_jwks_store << last_key_miss_refresh_(Old, _)) -> Cleared = true; Cleared = false),
			^^assertion(Count == 1),
			^^assertion(Cleared == true).

		cached_jwks_capacity(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/partitioned_jwks', URI),
			Provider = provider([jwks_uri(URI)]),
			open_id::cached_jwks(Provider, _, [allow_insecure_http(true), query([view-first])]),
			open_id_jwks_store << (
				cached_jwks_(First, Generation, Lifetime, Keys),
				forall(
					integer::between(1, 127, Index),
					assertz(cached_jwks_(jwks_request(URI, [query([view-Index])]), Generation, Lifetime, Keys))
				)
			),
			open_id::cached_jwks(Provider, _, [allow_insecure_http(true), query([view-last])]),
			cache_entry_count(Count),
			(\+ (open_id_jwks_store << cached_jwks_(First, _, _, _)) -> Evicted = true; Evicted = false),
			^^assertion(Count == 128),
			^^assertion(Evicted == true).

		cache_entry_count(Count) :-
			open_id_jwks_store << findall(Request, cached_jwks_(Request, _, _, _), Requests),
			list::length(Requests, Count).

		cached_jwks_cancelled_waiter(Port) :-
			local_jwks_uri(Port, URI),
			open_id_test_handler::set_jwks_sequence([held({keys-[]})]),
			Provider = provider([jwks_uri(URI)]),
			Options = [allow_insecure_http(true)],
			Goal = open_id::cached_jwks(Provider, First, Options),
			threaded_once(Goal, Leader),
			open_id_test_handler::wait_for_jwks_request,
			setup_call_cleanup(
				true,
				(		threaded_once(open_id::cached_jwks(Provider, _, Options), Waiter),
						setup_call_cleanup(true, wait_for_cache_waiter(100), threaded_cancel(Waiter)),
						(\+ cache_has_waiter -> Clean = true; Clean = false),
						^^assertion(Clean == true)
				),
				(		open_id_test_handler::release_jwks_response,
						threaded_exit(Goal, Leader)
				)
			),
			^^assertion(First == {keys-[]}).

		wait_for_cache_waiter(Attempts) :-
			(	cache_has_waiter ->
				true
			;	Attempts > 0,
				os::sleep(0.01),
				Remaining is Attempts - 1,
				wait_for_cache_waiter(Remaining)
			).

		cache_has_waiter :-
			open_id_jwks_store << (waiting_(_, Waiter), Waiter \== 0).

		cached_jwks_preflight(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([jwks_uri(URI)]),
			rsa_public_jwk_json('1', Key),
			open_id_test_handler::set_jwks_sequence([{keys-[Key]}]),
			Options = [allow_insecure_http(true)],
			catch(open_id::verify_id_token('not-a-jwt', Provider, _, Options), error(domain_error(jwt_compact_serialization, _), _), MalformedRejected = true),
			rs256_token(Token),
			catch(open_id::verify_id_token(Token, Provider, _, [allow_algorithms(['ES256'])| Options]), error(domain_error(open_id_jwt_algorithm, 'RS256'), _), AlgorithmRejected = true),
			open_id::jwks(Provider, Fetched, Options),
			^^assertion(MalformedRejected == true),
			^^assertion(AlgorithmRejected == true),
			^^assertion(Fetched == {keys-[Key]}).

		cached_jwks_refresh_interval(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			rs256_token_rotated_kid(Token),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::set_jwks_sequence([{keys-[FirstKey]}, {keys-[FirstKey]}, {keys-[SecondKey]}]),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001)],
			catch(open_id::verify_id_token(Token, Provider, _, Options), error(existence_error(jwt_jwk, _), _), FirstMiss = true),
			catch(open_id::verify_id_token(Token, Provider, _, Options), error(existence_error(jwt_jwk, _), _), SecondMiss = true),
			open_id::jwks(Provider, Fetched, Options),
			^^assertion(FirstMiss == true),
			^^assertion(SecondMiss == true),
			^^assertion(Fetched == {keys-[SecondKey]}).

		cached_jwks_mixed_keys(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			rsa_public_jwk_json('1', ValidKey),
			UnusableKey = {kty-'RSA', kid-unused, n-'AQAB', e-'AQAB'},
			open_id_test_handler::set_jwks_sequence([{before-fixture, keys-[UnusableKey, ValidKey], after-fixture}]),
			rs256_token(Token),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001)],
			open_id::verify_id_token(Token, Provider, Claims, Options),
			jwt::claim(Claims, sub, subject),
			open_id::cached_jwks(Provider, Cached, Options),
			^^assertion(Cached == {before-fixture, keys-[ValidKey], after-fixture}).

		cached_jwks_decode_once(Port) :-
			local_jwks_uri(Port, URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::set_jwks_sequence([{keys-[FirstKey]}, {keys-[SecondKey]}]),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001)],
			open_id::cached_jwks(Provider, _, Options),
			rs256_token_rotated_kid(Token),
			assert_single_token_decode(Token, Provider, Options),
			assert_single_token_decode(Token, Provider, Options).

		assert_single_token_decode(Token, Provider, Options) :-
			this(Monitor),
			retractall(jwt_message_(_)),
			setup_call_cleanup(
				define_events(before, jwt_compact(_), _, _, Monitor),
				once(open_id::verify_id_token(Token, Provider, Claims, Options)),
				abolish_events(before, jwt_compact(_), _, _, Monitor)
			),
			jwt::claim(Claims, sub, subject),
			findall(Message, jwt_message_(Message), Messages),
			^^assertion(Messages == [decode/5]).

		verify_id_token_cached_assertions(Port) :-
			local_jwks_uri(Port, JWKsURI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(JWKsURI)]),
			rs256_token_rotated_kid(Token),
			rsa_public_jwk_json('1', FirstKey),
			rsa_public_jwk_json('2', SecondKey),
			open_id_test_handler::reset_jwks_sequence,
			open_id_test_handler::set_jwks_sequence([{keys-[FirstKey]}, {keys-[SecondKey]}]),
			open_id_jwks_cache::clear,
			open_id::verify_id_token(
				Token,
				Provider,
				Claims,
				[
					allow_insecure_http(true),
					expected_audience('client'),
					expected_nonce('nonce'),
					required_claims([custom]),
					now(1700000001)
				]
			),
			Claims == {
				iss-'https://issuer.example',
				aud-'client',
				azp-'client',
				nonce-'nonce',
				exp-4102444800,
				nbf-1700000000,
				iat-1700000000,
				custom-'ok',
				sub-subject
			},
			open_id_test_handler::reset_jwks_sequence.

		with_test_server(Goal) :-
			with_test_server(Goal, 1).

		with_test_server(Goal, Requests) :-
			http_process_transport::open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(serve_requests(Requests, Listener), Tag),
			catch(
				call(Goal, Port),
				Error,
				(	threaded_exit(serve_requests(Requests, Listener), Tag),
					http_process_transport::close_listener(Listener),
					throw(Error)
				)
			),
			threaded_exit(serve_requests(Requests, Listener), Tag),
			http_process_transport::close_listener(Listener).

		serve_requests(0, _Listener) :-
			!.
		serve_requests(Requests, Listener) :-
			http_process_transport::serve_once(Listener, open_id_test_handler, _),
			NextRequests is Requests - 1,
			serve_requests(NextRequests, Listener).

		test_http_options([
			allow_insecure_http(true),
			headers([]),
			query([]),
			version(http(1, 1)),
			properties([]),
			client_authentication(none),
			clock_skew(0),
			now(1700000001),
			expected_audience('client'),
			expected_nonce('nonce'),
			required_claims([custom]),
			allow_algorithms(['RS256', 'ES256']),
			code_verifier('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk'),
			openssl_executable(openssl),
			openssl_arguments([]),
			server_name('localhost'),
			connection_options([])
		]).

		local_jwks_uri(Port, JWKsURI) :-
			local_issuer(Port, Issuer),
			atomic_list_concat([Issuer, '/jwks'], JWKsURI).

		local_provider(Port, provider([
			issuer(Issuer),
			authorization_endpoint(AuthorizationEndpoint),
			token_endpoint(TokenEndpoint),
			jwks_uri(JWKsURI),
			userinfo_endpoint(UserInfoEndpoint),
			end_session_endpoint(EndSessionEndpoint)
		])) :-
			atomic_list_concat(['http://127.0.0.1:', Port], Issuer),
			atomic_list_concat([Issuer, '/authorize'], AuthorizationEndpoint),
			atomic_list_concat([Issuer, '/token'], TokenEndpoint),
			atomic_list_concat([Issuer, '/jwks'], JWKsURI),
			atomic_list_concat([Issuer, '/userinfo'], UserInfoEndpoint),
			atomic_list_concat([Issuer, '/logout'], EndSessionEndpoint).

	:- endif.

	discovery_metadata(AuthorizationEndpoint, {Extra}, {
		issuer-'https://issuer.example',
		authorization_endpoint-AuthorizationEndpoint,
		token_endpoint-'https://issuer.example/token',
		jwks_uri-'https://issuer.example/jwks',
		Extra
	}).

	:- include(test_fixtures).

	rsa_public_jwk_json(KeyId, {
		kty-'RSA',
		kid-KeyId,
		alg-'RS256',
		use-sig,
		n-'zuxofQx-whGosAeo0SD9BUVEKoglhV9gZGZwI7VlguUL-RPGgBWrsJchWjubbOlVvXmRc4kC02yOgff0i0nubqyOEnk0YIxL6mw-Egb4TkwowBatzdfE38BgPmc9GKpm4Gws_70LLcn79Bfyx509jU50AJ7UOEuSBSeeW-a5xX1DMZ46wXKa1jbNk3JvilRyIGMUPrFo-EEVDxJ_OoAEUY9bkKqhiBHjvzz-XMJbNttJ6K4vV6mf0a6kxeH9fqjBY1UnDzfYyYR-47rheDjv60VleiYzvkeQl04vDbfgHTwg6VAlG8RMeEkPnbiFqhNVAH2rtbuNnsJkd71HyAY8dw',
		e-'AQAB'
	}).

	rs256_token_list_aud('eyJhbGciOiJSUzI1NiIsImtpZCI6IjEifQ.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwiYXVkIjpbImNsaWVudCIsIm90aGVyIl0sImF6cCI6ImNsaWVudCIsIm5vbmNlIjoibm9uY2UiLCJleHAiOjQxMDI0NDQ4MDAsIm5iZiI6MTcwMDAwMDAwMCwiaWF0IjoxNzAwMDAwMDAwLCJjdXN0b20iOiJvayIsInN1YiI6InN1YmplY3QifQ.EasklgA9a3YWYrLV88eC6VOrxqanWEDGWFQ0cYqXym3IK4bfE4ZB9-i-Qlw7KsqFZ3UG64ZLMJlLTn4XBrXnIgY1nQ1FsUyrwZky52A85JV1UHnQGLtciFAmKkJeZopcGHVB7he3rS4DHCpYjNi1GAKG9QARH4qjaJu50ekGKs0SZKhfOg7aq-tu7YZY0yvdjcU3zk62FALYIL_wd1-De_1QHw0YEo5omdGGa0ZlLs4L4sWcLvnfXnGXzNnsQgZkPZIjhfvZOJBG_s11H2qodt6XU5Xv3RIX3WfD0wCQScmOFkXcxyeMrkWwGpQt5W7oXyEc_9Ji_32fazI7nvtTyA').

	rs256_token_missing_sub('eyJhbGciOiJSUzI1NiIsImtpZCI6IjEifQ.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwiYXVkIjoiY2xpZW50IiwiYXpwIjoiY2xpZW50Iiwibm9uY2UiOiJub25jZSIsImV4cCI6NDEwMjQ0NDgwMCwibmJmIjoxNzAwMDAwMDAwLCJpYXQiOjE3MDAwMDAwMDAsImN1c3RvbSI6Im9rIn0.OXskQlx3GGf9CKBJSCmsUR25VYYs8bj0v0UEVejkLdJ33QmnowrkF4CMNcqpehZ_x8G7Mdad974ko4y3WmTCAs8cLuNMhal59Gu4HSnkn8Qo0JSbU4Bh6BO2ZqSDILFDEMRtEQdmr4QtvAeRMhMou2aLSGepGAn-Kh_Zc30lLUqc1-Uz5rlGdsp0pvncublIp1bOFWF3_k2qDUZACcWZcD_4qurRLaJ2MtZdrvikPsWjZKpcigy7PAR5Eq_3AvKMf2D3YZQ6Mi8HKeO-igfeSgFqw3eSrKcc8tCiWYrJKfRHF9blW1Ho_Lsbc2WlSnDDgNvrcZWUppUCwvN7SaMuiA').

	rs256_token_missing_iat('eyJhbGciOiJSUzI1NiIsImtpZCI6IjEifQ.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwiYXVkIjoiY2xpZW50IiwiYXpwIjoiY2xpZW50Iiwibm9uY2UiOiJub25jZSIsImV4cCI6NDEwMjQ0NDgwMCwibmJmIjoxNzAwMDAwMDAwLCJjdXN0b20iOiJvayIsInN1YiI6InN1YmplY3QifQ.dDQRQLb3ItYrn6T6e88f25p6JZz2ORzcTuH23d9YMdz63bYechIRmZEgAKCdwptrMaH0c1hCSMwxOqSrg-vRhm9lDXhjeReUcAJxHXerBsap9MkoBbVcMq8O9LuOSaM__xKRjoENQZA3wju0F3iINliK6zal05N1dZZlf2Z9asI_QFUCjiAaqz8-ijcPyzFes1EutTXoZL5sHpcnZfweuocj4n5iVQZJHo3-wAkfEQrr0iPx3o_TXo7yGBaxK8wGf-CaSMr8A_0t6_c_BxwsJe23X-DYJWMc3IRiMC9-OmeG6Jfpqw7G3Z5F8fezPQ1bH_3Dl7va3DWzVOYSIJti2w').

	rs256_token_future_iat('eyJhbGciOiJSUzI1NiIsImtpZCI6IjEifQ.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwiYXVkIjoiY2xpZW50IiwiYXpwIjoiY2xpZW50Iiwibm9uY2UiOiJub25jZSIsImV4cCI6NDEwMjQ0NDgwMCwibmJmIjoxNzAwMDAwMDAwLCJpYXQiOjE3MDAwMDA5MDAsImN1c3RvbSI6Im9rIiwic3ViIjoic3ViamVjdCJ9.qauuW0gtBpM4xOH_0hZMHNMKUOtSm6RXMuSVFA8SjFOZd4sX16aNf_rVMmJVT7lZ3PjjHNTca0Fsz3RLE2f51jxRXWzzyN9uitvBCEdoMVRAfwz63K__zCTK9TRb6kYbXFCUMs-kQbUTcVBJ65zH3hakDOrwYpBg-KxtiGVW8RggxqTpnfM-4niPzpiGtJlZWnT7qJILNFTq45Rar7Iz1ejcoSlbn1X7y55h7UxfGIxsoXzX3_ybuB5cs7aMKO_sNc5tLOnbvko2qbdKB_wRUvOwLTW8NK-RWyIlirLFH-4IMO-deHBULeaAtPKZFDGP5vmb0cI-Vpc5xTFfkGdKLg').

	rs256_token_rotated_kid('eyJhbGciOiJSUzI1NiIsImtpZCI6IjIifQ.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwiYXVkIjoiY2xpZW50IiwiYXpwIjoiY2xpZW50Iiwibm9uY2UiOiJub25jZSIsImV4cCI6NDEwMjQ0NDgwMCwibmJmIjoxNzAwMDAwMDAwLCJpYXQiOjE3MDAwMDAwMDAsImN1c3RvbSI6Im9rIiwic3ViIjoic3ViamVjdCJ9.FhvoWwbJTqnLzEil4h0sRu3ywbUcWyuGhqbQV4MKQSIrYA3akcCMFgGbTDFWkYXth7yRyfa56brjbM5sualRhbAs2HoeWGxzA5g3Jhx0S5Le1K-zWJMjeOaYf1jhFG0Y86wU8cy-dSBYUfswxEv_texXKdPUne07bEsPV0HRFbjFCPjFePcmqLXdjFpmgW1WlFInb7hizVbYZhQBnlb6uucLjECUFV-4D39PdtVrcTDm8rw_qNwEEVYBmYbY7vbHzApv-8LaMRhsu_YdS07ZRfdEorPlRWohpnltwXhPpA8gXYoPfoqHZ1yB0WgQrw6g0AgspgmX7_C3ZcpNJCm8iw').

	validate_string_claims(JSON) :-
		json(codes)::parse(atom(JSON), Parsed),
		Options = [expected_audience('{}'), trusted_audiences(['[]']), expected_nonce('{}'), now(2), clock_skew(0), required_claims([])],
		open_id_jwt(atom) << validate_claims(Parsed, provider([issuer(issuer)]), Options).

	verify_subject(Token, Subject) :-
		Provider = provider([issuer('https://issuer.example')]),
		Key = {kty-'EC', crv-'P-256', x-'8iffM4lisxBL7FkVq_QKfHQzQV7vtszUAMzQv96KYlE', y-'TM9QzamPX7kvvM48sW8sRAL6lxekB3hZoJH0Q5HqAds'},
		open_id::verify_id_token(Token, Provider, {keys-[Key]}, Claims, [expected_audience(client), now(1700000001)]),
		jwt::claim(Claims, sub, Subject).

	jwt_signing_input_signature(Token, SigningInput, Signature) :-
		atom::split(Token, '.', [Header, Payload, SignatureBase64URL]),
		atom_concat(Header, '.', HeaderDot),
		atom_concat(HeaderDot, Payload, SigningInput),
		atom_codes(SignatureBase64URL, SignatureCodes),
		base64url_no_padding::parse(codes(SignatureCodes), Signature).

	alter_signature([Byte| Bytes], [AlteredByte| Bytes]) :-
		AlteredByte is (Byte + 1) mod 256.

	es256_signature_fixture(Signature) :-
		RBytes = [0, 129, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
		SBytes = [0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
		append(RBytes, SBytes, Signature).

:- end_object.
