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


:- object(tests(_Representation_),
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JSON representation tests for the "open_id" library.',
		parameters is [
			'Representation' - 'JSON text representation under test.'
		]
	]).

	:- uses(list, [
		memberchk/2
	]).
	:- uses(user, [
		atomic_list_concat/2, setup_call_cleanup/3
	]).

	cover(open_id(_)).
	cover(open_id_client(_)).
	cover(open_id_discovery(_)).
	cover(open_id_jwt(_)).
	cover(open_id_jwks(_)).

	test(open_id_jwks_cache_public_options, deterministic) :-
		forall(
			list::member(Object, [open_id_jwks_cache, open_id_jwks_cache(_Representation_)]),
			(	Object::check_option(jwks_cache_ttl(30)),
				Object::check_options([jwks_cache_ttl(30)]),
				Object::valid_option(jwks_cache_ttl(30)),
				Object::valid_options([jwks_cache_ttl(30)]),
				Object::default_option(jwks_cache_ttl(3600)),
				Object::default_options(Defaults),
				Object::option(jwks_cache_ttl(3600), Defaults),
				Object::option(jwks_cache_ttl(30), [], jwks_cache_ttl(30))
			)
		).

	test(open_id_representation_verification, deterministic) :-
		Provider = provider([issuer('https://issuer.example')]),
		rsa_jwk_set(Set),
		rsa_public_jwk(AtomKey),
		json::generate(atom(JSON), Set),
		json(_Representation_)::parse(atom(JSON), RepresentedSet),
		rs256_token(Token),
		open_id_jwt(_Representation_)::decode(Token, Header, Expected),
		open_id_jwks(_Representation_)::select_key(RepresentedSet, Header, Key),
		open_id_der(_Representation_)::public_key_pem(Key, PEM),
		open_id_der::public_key_pem(AtomKey, PEM),
		open_id(_Representation_)::verify_id_token(Token, Provider, RepresentedSet, Claims, [expected_audience(client), now(1700000001)]),
		^^assertion(Claims == Expected),
		json(_Representation_)::parse(atom('"subject"'), Subject),
		jwt(_Representation_)::claim(Claims, sub, Subject).

	test(open_id_representation_key_source, deterministic) :-
		rsa_public_jwk(AtomKey),
		json::generate(atom(JSON), AtomKey),
		json(_Representation_)::parse(atom(JSON), Key),
		verify_key_source([Key]).

	test(open_id_representation_prepared_key_source, deterministic) :-
		rsa_jwk_set(Set),
		jwt_jwks::validate(Set, _, [key('RS256', kid('1'), PEM)]),
		verify_key_source(public_keys('RS256', [PEM])).

	test(open_id_representation_jwks_key_source, deterministic) :-
		rsa_public_jwk(Key),
		verify_key_source(jwks(atom, [Key])).

	test(open_id_representation_unbound_set_name, error(domain_error(jwt_json_object, _))) :-
		rs256_token(Token),
		open_id(_Representation_)::verify_id_token(Token, provider([]), json([_Name-[]]), _, []).

	test(open_id_representation_key_id, deterministic) :-
		% ES256 fixture with the string key identifier "{}" and subject "[]".
		Token = 'eyJhbGciOiJFUzI1NiIsImtpZCI6Int9In0.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwic3ViIjoiW10iLCJhdWQiOiJjbGllbnQiLCJpYXQiOjE3MDAwMDAwMDAsImV4cCI6NDEwMjQ0NDgwMH0.oARqlB9o5htlMQqP5OnQ23_8kPQlZJLuHj6CkiPYQOktS3tWUqRqDkvjDuqzVB0LB6vBenno9NimRfWrDEMyIQ',
		JSON = '{"keys":[{"kty":"EC","kid":"{}","crv":"P-256","x":"JldfNQVx8FBzHsiM6CsKROITeEG5z10-oDjD4o-2DjY","y":"mUquLMMRBArwP0jJMEK4pCtwY-x3u7Jg_lXJRAOhSvk"}]}',
		json(_Representation_)::parse(atom(JSON), Set),
		Provider = provider([issuer('https://issuer.example')]),
		open_id(_Representation_)::verify_id_token(Token, Provider, Set, Claims, [expected_audience(client), now(1700000001)]),
		json(_Representation_)::parse(atom('"[]"'), Subject),
		jwt(_Representation_)::claim(Claims, sub, Subject).

	test(open_id_representation_duplicate_jwks, deterministic) :-
		rs256_token(Token),
		json(_Representation_)::parse(atom('{"keys":[],"keys":[]}'), Set),
		catch(open_id(_Representation_)::verify_id_token(Token, provider([]), Set, _, []), error(domain_error(jwt_json_object, Culprit), _), true),
		^^assertion(Culprit == Set).

	test(open_id_representation_duplicate_unselected_key, deterministic) :-
		rs256_token(Token),
		json(_Representation_)::parse(atom('{"keys":[{"kid":"2","kty":"RSA","kty":"RSA"}]}'), Set),
		jwt(_Representation_)::claim(Set, keys, [Key]),
		catch(open_id(_Representation_)::verify_id_token(Token, provider([]), Set, _, []), error(domain_error(jwt_json_object, Culprit), _), true),
		^^assertion(Culprit == Key).

	test(open_id_representation_unusable_candidate, deterministic) :-
		rs256_token(Token),
		jwt(_Representation_)::header(Token, Expected),
		json(_Representation_)::parse(atom('{"keys":[{"kid":"1","kty":"RSA","n":"AQAB","e":"AQAB"}]}'), Set),
		catch(open_id(_Representation_)::verify_id_token(Token, provider([]), Set, _, []), error(existence_error(jwt_jwk, Header), _), true),
		^^assertion(Header == Expected).

	test(open_id_representation_incompatible_key, deterministic) :-
		json(_Representation_)::parse(atom('{"kty":"EC","crv":"P-256"}'), Key),
		incompatible_key(Key).

	test(open_id_representation_incompatible_list_key, deterministic) :-
		json(list, dash, _Representation_)::parse(atom('{"kty":"EC","crv":"P-256"}'), Key),
		incompatible_key(Key).

	test(open_id_representation_audience_error, deterministic) :-
		rs256_token(Token),
		rsa_jwk_set(Set),
		json::generate(atom(JSON), Set),
		json(_Representation_)::parse(atom(JSON), RepresentedSet),
		Provider = provider([issuer('https://issuer.example')]),
		json(_Representation_)::parse(atom('"client"'), Expected),
		catch(
			open_id(_Representation_)::verify_id_token(Token, Provider, RepresentedSet, _, [expected_audience(other), now(1700000001)]),
			error(domain_error(open_id_claim(aud), Value), _),
			true
		),
		^^assertion(Value == Expected).

	test(open_id_discovery_duplicate_issuer, error(domain_error(open_id_provider, duplicate(issuer)))) :-
		discovery_json('"issuer":"https://other.example"', JSON),
		json(_Representation_)::parse(atom(JSON), Metadata),
		open_id_discovery(_Representation_)::provider('https://issuer.example', Metadata, _).

	test(open_id_discovery_duplicate_jwks_uri, error(domain_error(open_id_provider, duplicate(jwks_uri)))) :-
		discovery_json('"jwks_uri":"https://other.example/keys"', JSON),
		json(list, dash, _Representation_)::parse(atom(JSON), Metadata),
		open_id_discovery(_Representation_)::provider('https://issuer.example', Metadata, _, []).

	test(open_id_discovery_distinct_members, deterministic) :-
		discovery_json('"Issuer":"other","extra":{"issuer":"nested"}', JSON),
		json(_Representation_)::parse(atom(JSON), Metadata),
		open_id_discovery(_Representation_)::provider('https://issuer.example', Metadata, Provider),
		open_id_discovery(_Representation_)::property(Provider, raw, Metadata).

	test(open_id_refresh_duplicate_token, error(domain_error(open_id_token_response, duplicate(refresh_token)))) :-
		token_response(refresh_token, '{"access_token":"a","token_type":"Bearer","refresh_token":"first","refresh_token":17}', _).

	test(open_id_exchange_duplicate_token, error(domain_error(open_id_token_response, duplicate(id_token)))) :-
		token_response(authorization_code, '{"id_token":"first","access_token":"a","token_type":"Bearer","id_token":"second"}', _).

	test(open_id_refresh_duplicate_extension, error(domain_error(open_id_token_response, duplicate(extra)))) :-
		token_response(refresh_token, '{"extra":1,"access_token":"a","token_type":"Bearer","extra":1}', _).

	test(open_id_refresh_distinct_members, deterministic) :-
		token_response(refresh_token, '{"access_token":"a","token_type":"Bearer","extra":{"extra":1},"Extra":2}', tokens(Properties)),
		memberchk(access_token(a), Properties).

	test(open_id_refresh_raw_json, deterministic) :-
		JSON = '{"access_token":"a","token_type":"Bearer","extra":[{},[],{"name":"{}","value":"[]"}]}',
		token_response(refresh_token, JSON, tokens(Properties)),
		memberchk(raw(Raw), Properties),
		json(_Representation_)::parse(atom(JSON), Expected),
		^^assertion(Raw == Expected).

	test(open_id_refresh_invalid_id_token, error(domain_error(open_id_token_response, invalid(id_token)))) :-
		token_response(refresh_token, '{"access_token":"a","token_type":"Bearer","id_token":{}}', _).

	test(open_id_refresh_invalid_refresh_token, error(domain_error(open_id_token_response, invalid(refresh_token)))) :-
		token_response(refresh_token, '{"access_token":"a","token_type":"Bearer","refresh_token":17}', _).

	test(open_id_exchange_invalid_refresh_token, error(domain_error(open_id_token_response, invalid(refresh_token)))) :-
		token_response(authorization_code, '{"access_token":"a","token_type":"Bearer","id_token":"id","refresh_token":[]}', _).

	test(open_id_refresh_empty_id_token, error(domain_error(open_id_token_response, invalid(id_token)))) :-
		token_response(refresh_token, '{"access_token":"a","token_type":"Bearer","id_token":""}', _).

	test(open_id_refresh_empty_refresh_token, error(domain_error(open_id_token_response, invalid(refresh_token)))) :-
		token_response(refresh_token, '{"access_token":"a","token_type":"Bearer","refresh_token":""}', _).

	test(open_id_refresh_optional_tokens, deterministic) :-
		token_response(refresh_token, '{"access_token":"a","token_type":"Bearer"}', tokens([access_token(a), token_type('Bearer'), raw(_)])),
		token_response(refresh_token, '{"access_token":"a","token_type":"Bearer","id_token":"{}","refresh_token":"[]"}', tokens(Properties)),
		memberchk(id_token('{}'), Properties),
		memberchk(refresh_token('[]'), Properties).

	test(open_id_malformed_json_charset, error(domain_error(open_id_json_response, content('application/provider+json', binary([91,34,195,169,34]))))) :-
		% An unterminated array. The error must retain the original UTF-8 bytes.
		Type = 'application/provider+json',
		Body = content(Type, binary([91,34,195,169,34])),
		Response = response(http(1,1), status(200,'OK'), [], Body, [content_type(Type, [charset-'utf-8'])]),
		open_id_client(_Representation_) << response_json(Response, _).

	test(open_id_invalid_utf8, error(domain_error(open_id_json_response, content('application/json', binary([195]))))) :-
		Response = response(http(1,1), status(200,'OK'), [], content('application/json', binary([195])), []),
		open_id_client(_Representation_) << response_json(Response, _).

	test(open_id_invalid_utf8_charset, error(domain_error(open_id_json_response, content('application/json', binary([255]))))) :-
		Type = 'application/json',
		Response = response(http(1,1), status(200,'OK'), [], content(Type, binary([255])), [content_type(Type, [charset-'utf-8'])]),
		open_id_client(_Representation_) << response_json(Response, _).

	test(open_id_malformed_json_http_error, error(domain_error(open_id_http_status, 503))) :-
		Response = response(http(1,1), status(503,'Service Unavailable'), [], content('application/json', binary([123])), []),
		open_id_client(_Representation_) << response_json(Response, _).

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.

		test(open_id_discovery_object_algorithm, error(domain_error(open_id_provider, invalid(id_token_signing_alg_values_supported)))) :-
			with_running_server(discover_algorithms('/object', _)).

		test(open_id_discovery_array_algorithm, error(domain_error(open_id_provider, invalid(id_token_signing_alg_values_supported)))) :-
			with_running_server(discover_algorithms('/array', _)).

		test(open_id_discovery_string_algorithms, deterministic) :-
			with_running_server(discover_algorithms('/strings', Provider)),
			open_id_discovery(_Representation_)::property(Provider, id_token_signing_alg_values_supported, Algorithms),
			^^assertion(Algorithms == ['RS256', '{}', '[]']).

		test(open_id_jwks_object_key_type, deterministic) :-
			json(_Representation_)::parse(atom('{"keys":[{"kty":{}}]}'), Expected),
			catch(with_running_server(invalid_key_type({})), error(domain_error(jwt_jwks, Culprit), _), true),
			^^assertion(Culprit == Expected).

		test(open_id_jwks_array_key_type, error(domain_error(jwt_jwks, _))) :-
			with_running_server(invalid_key_type([])).

		test(open_id_cached_jwks_malformed_json, error(domain_error(open_id_json_response, content('application/json', binary([123]))))) :-
			with_running_server(malformed_jwks).

		test(open_id_cached_jwks_duplicate_key, deterministic) :-
			json(_Representation_)::parse(atom('{"kty":"RSA","kid":"first","kid":"second"}'), Key),
			catch(with_running_server(duplicate_key), error(domain_error(jwt_json_object, Culprit), _), true),
			^^assertion(Culprit == Key).

		test(open_id_cached_jwks_subject_option, deterministic) :-
			with_running_server(cached_jwks_subject_option).

		test(open_id_cached_verification_subject_option, deterministic) :-
			with_running_server(cached_verification_subject_option).

		test(open_id_http_representation, deterministic) :-
			with_running_server(http_representation).

		test(open_id_cached_verification_representation, deterministic) :-
			with_running_server(cached_verification_representation).

		test(open_id_refresh_representation, deterministic) :-
			with_running_server(refresh_representation).

		test(open_id_cached_key_error, deterministic) :-
			with_running_server(cached_key_error).

		% auxiliary predicates

		discover_algorithms(Suffix, Provider, Port) :-
			local_issuer(Port, Base),
			atom_concat(Base, Suffix, Issuer),
			open_id(_Representation_)::discover(Issuer, Provider, [allow_insecure_http(true)]).

		invalid_key_type(Type, Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/jwks', URI),
			open_id_test_handler::set_jwks_sequence([{keys-[{kty-Type}]}]),
			open_id(_Representation_)::jwks(provider([jwks_uri(URI)]), _, [allow_insecure_http(true)]).

		duplicate_key(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/jwks', URI),
			open_id_test_handler::set_jwks_sequence([{keys-[{kty-'RSA', kid-first, kid-second}]}]),
			open_id(_Representation_)::cached_jwks(provider([jwks_uri(URI)]), _, [allow_insecure_http(true)]).

		malformed_jwks(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/malformed_jwks', URI),
			open_id(_Representation_)::cached_jwks(provider([jwks_uri(URI)]), _, [allow_insecure_http(true)]).

		cached_jwks_subject_option(Port) :-
			cache_fixture(Port, Provider, Options),
			open_id(_Representation_)::cached_jwks(Provider, Set, Options),
			jwt(_Representation_)::claim(Set, keys, [_]),
			open_id(_Representation_)::cached_jwks(Provider, Set, Options).

		cached_verification_subject_option(Port) :-
			cache_fixture(Port, Provider, Options),
			rs256_token(Token),
			open_id(_Representation_)::verify_id_token(Token, Provider, Claims, Options),
			open_id(_Representation_)::verify_id_token(Token, Provider, Claims, Options).

		cache_fixture(Port, Provider, Options) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/jwks', URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			json(_Representation_)::parse(atom('"subject"'), Subject),
			Options = [allow_insecure_http(true), expected_subject(Subject), expected_audience(client), now(1700000001)],
			rsa_jwk_set(Set),
			open_id_test_handler::set_jwks_sequence([Set, {keys-[]}]).

		cached_key_error(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/jwks', URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			Options = [allow_insecure_http(true), refresh_on_unknown_kid(false)],
			rs256_token(Token),
			jwt(_Representation_)::header(Token, Expected),
			catch(
				open_id(_Representation_)::verify_id_token(Token, Provider, _, Options),
				error(existence_error(jwt_jwk, Header), _),
				true
			),
			^^assertion(Header == Expected).

		cached_verification_representation(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/jwks', URI),
			Provider = provider([issuer('https://issuer.example'), jwks_uri(URI)]),
			Options = [allow_insecure_http(true), expected_audience(client), now(1700000001)],
			rsa_jwk_set(Set),
			open_id_test_handler::set_jwks_sequence([Set]),
			open_id(codes)::cached_jwks(Provider, _, Options),
			rs256_token(Token),
			open_id(_Representation_)::verify_id_token(Token, Provider, Claims, Options),
			json(_Representation_)::parse(atom('"subject"'), Subject),
			jwt(_Representation_)::claim(Claims, sub, Subject).

		refresh_representation(Port) :-
			local_issuer(Port, Issuer),
			atom_concat(Issuer, '/token', Endpoint),
			Provider = provider([token_endpoint(Endpoint)]),
			Options = [allow_insecure_http(true), client_id(client), client_authentication(client_secret_basic(secret)), scope([openid, profile])],
			open_id(_Representation_)::refresh_token(Provider, refresh, tokens(Properties), Options),
			memberchk(refresh_token('rotated-refresh'), Properties),
			memberchk(raw(Raw), Properties),
			json(_Representation_)::parse(atom('"rotated-refresh"'), Refresh),
			jwt(_Representation_)::claim(Raw, refresh_token, Refresh).

		http_representation(Port) :-
			local_issuer(Port, Issuer),
			Options = [allow_insecure_http(true)],
			open_id(_Representation_)::discover(Issuer, Provider, Options),
			open_id(_Representation_)::jwks(Provider, JWKSet, Options),
			jwt(_Representation_)::claim(JWKSet, keys, []),
			open_id_discovery(_Representation_)::property(Provider, issuer, Issuer),
			open_id_discovery(_Representation_)::property(Provider, raw, Metadata),
			^^assertion(Metadata = {_}),
			jwt(_Representation_)::claim(Metadata, issuer, Text),
			json::generate(atom(Encoded), Issuer),
			json(_Representation_)::parse(atom(Encoded), Text),
			Session = session([client_id(client), redirect_uri('http://127.0.0.1/cb'), code_verifier('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk')]),
			open_id(_Representation_)::exchange_code(Provider, code, Session, tokens(Properties), Options),
			memberchk(access_token(access), Properties),
			memberchk(id_token(id), Properties),
			memberchk(raw(Raw), Properties),
			json(_Representation_)::parse(atom('"access"'), Access),
			jwt(_Representation_)::claim(Raw, access_token, Access),
			json(_Representation_)::parse(atom('"123"'), Subject),
			open_id(_Representation_)::userinfo(Provider, access, UserInfo, [expected_subject(Subject)| Options]),
			json(_Representation_)::parse(atom('{"sub":"123","name":"Alice"}'), Expected),
			^^assertion(UserInfo == Expected).

	:- endif.

	discovery_json(Extra, JSON) :-
		atomic_list_concat([
			'{"issuer":"https://issuer.example","authorization_endpoint":"https://issuer.example/auth",',
			'"token_endpoint":"https://issuer.example/token","jwks_uri":"https://issuer.example/keys",',
			'"id_token_signing_alg_values_supported":["RS256"],', Extra, '}'
		], JSON).

	token_response(Grant, JSON, Tokens) :-
		json(list, dash, codes)::parse(atom(JSON), Parsed),
		open_id_client(_Representation_) << tokens(Grant, Parsed, Tokens).

	verify_key_source(Keys) :-
		rs256_token(Token),
		Provider = provider([issuer('https://issuer.example')]),
		open_id_jwt(_Representation_)::decode(Token, ExpectedHeader, ExpectedClaims),
		Options = [allow_algorithms(['RS256']), expected_audience(client), now(1700000001), clock_skew(0), trusted_audiences([]), required_claims([])],
		open_id_jwt(_Representation_)::verify_id_token_with_key_source(Token, Provider, Claims, key_source(Keys, Header), Options),
		^^assertion(Header == ExpectedHeader),
		^^assertion(Claims == ExpectedClaims).

	incompatible_key(Key) :-
		rs256_token(Token),
		catch(
			open_id_jwt(_Representation_)::verify_id_token_with_key_source(Token, provider([]), _, key_source([Key], _), [allow_algorithms(['RS256'])]),
			error(domain_error(jwt_jwk_public_key, Culprit), _),
			true
		),
		^^assertion(Culprit == Key).

	key_source(Keys, Header, Header, _Signature, _Options, Keys).

	:- include(test_fixtures).

:- end_object.
