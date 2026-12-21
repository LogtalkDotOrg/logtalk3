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
		comment is 'JSON representation tests for the "jwt" library.',
		parameters is [
			'Representation' - 'JSON text representation under test.'
		]
	]).

	:- uses(list, [
		last/2, member/2
	]).

	:- uses(user, [
		atomic_list_concat/3
	]).

	cover(jwt(_)).
	cover(jwt_compact(_)).
	cover(jwt_claims(_)).
	cover(jwt_jwks(_)).

	test(jwt_public_options, deterministic) :-
		forall(
			member(Object, [jwt, jwt(_Representation_)]),
			(	Object::check_option(clock_skew(30)),
				Object::check_options([clock_skew(30)]),
				Object::valid_option(clock_skew(30)),
				Object::valid_options([clock_skew(30)]),
				Object::default_option(clock_skew(60)),
				Object::default_options(Defaults),
				Object::option(clock_skew(60), Defaults),
				Object::option(clock_skew(30), [], clock_skew(30))
			)
		).

	test(jwt_atom_list_options, deterministic) :-
		jwt(_Representation_)::check_options([required_claims([]), openssl_arguments([])]),
		jwt(_Representation_)::check_options([required_claims([sub, custom]), openssl_arguments(['-provider', default])]).

	test(jwt_required_claims_invalid_name, error(domain_error(option, required_claims([sub, 42])))) :-
		jwt(_Representation_)::check_option(required_claims([sub, 42])).

	test(jwt_openssl_arguments_invalid_argument, error(domain_error(option, openssl_arguments(['-provider', arg(default)])))) :-
		jwt(_Representation_)::check_option(openssl_arguments(['-provider', arg(default)])).

	test(jwt_atom_list_options_unbound_element, deterministic) :-
		\+ jwt(_Representation_)::valid_option(required_claims([sub, _])),
		\+ jwt(_Representation_)::valid_option(openssl_arguments(['-provider', _])).

	test(jwt_claim_policy_options, deterministic) :-
		json(_Representation_)::parse(atom('"client"'), Client),
		jwt(_Representation_)::check_option(claim_policy([])),
		jwt(_Representation_)::check_option(claim_policy([
			claim(sub, required), claim(aud, contains(Client)), claim(iss, expected(Client)),
			claim(level, one_of([1, 2])), claim(custom, expected({})),
			claim(exp, time(expiration)), claim(nbf, time(not_before)), claim(iat, time(issued_at)),
			claim(role, custom(check_role(_)))
		])).

	test(jwt_claim_policy_invalid_entries, all(\+ jwt(_Representation_)::valid_option(claim_policy([claim(sub, required), Entry])))) :-
		member(Entry, [
			_, invalid, claim(sub), claim(_, required), claim(42, required),
			claim(sub, _), claim(sub, unknown), claim(exp, time(_)), claim(exp, time(expired)),
			claim(role, custom(_)), claim(role, custom(42))
		]).

	test(jwt_claim_policy_invalid_values, all(\+ jwt(_Representation_)::valid_option(claim_policy([claim(level, Rule)])))) :-
		member(Rule, [expected(_), contains([_]), one_of(_), one_of(42), one_of([1| _]), one_of([1, _])]).

	test(jwt_invalid_claim_policy_before_decoding, error(domain_error(option, claim_policy([claim(exp, time(unknown))])))) :-
		jwt(_Representation_)::verify(invalid, key, _, [claim_policy([claim(exp, time(unknown))])]).

	test(jwt_segments_many_separators, deterministic) :-
		findall(e30, integer::between(1, 1024, _), Parts),
		atomic_list_concat(Parts, '.', Token),
		catch(jwt(_Representation_)::decode(Token, _, _), error(domain_error(jwt_compact_serialization, Culprit), _), true),
		^^assertion(Culprit == Token).

	test(jwt_segments_trailing_separator, error(domain_error(jwt_compact_serialization, 'e30.e30.AA.'))) :-
		jwt(_Representation_)::decode('e30.e30.AA.', _, _, _, _).

	test(jwt_header_extra_separator, error(domain_error(jwt_compact_serialization, 'e30.e30..'))) :-
		jwt(_Representation_)::header('e30.e30..', _).

	test(jwt_claims_extra_separator, error(domain_error(jwt_compact_serialization, '.e30.e30.'))) :-
		jwt(_Representation_)::claims('.e30.e30.', _).

	test(jwt_segments_empty, deterministic) :-
		jwt_compact(_Representation_)::segments('..', Header, Payload, Signature, Input),
		^^assertion(Header == ''),
		^^assertion(Payload == ''),
		^^assertion(Signature == ''),
		^^assertion(Input == '.').

	test(jwt_segments_signing_input, deterministic) :-
		jwt_compact(_Representation_)::segments('e30.eyJhIjoxfQ.-_8', Header, Payload, Signature, Input),
		^^assertion(Header == e30),
		^^assertion(Payload == eyJhIjoxfQ),
		^^assertion(Signature == '-_8'),
		^^assertion(Input == 'e30.eyJhIjoxfQ').

	test(jwt_partial_decoding, deterministic) :-
		jwt(_Representation_)::header('e30..AA', {}),
		jwt(_Representation_)::claims('.e30.AA', {}).

	test(jwt_decode_invalid_header_utf8, error(domain_error(jwt_compact_serialization, '_w.e30.'))) :-
		jwt(_Representation_)::decode('_w.e30.', _, _).

	test(jwt_decode_invalid_claims_utf8, error(domain_error(jwt_compact_serialization, 'e30._w.'))) :-
		jwt(_Representation_)::decode('e30._w.', _, _, _, _).

	test(jwt_header_truncated_utf8, error(domain_error(jwt_compact_serialization, 'ww.e30.'))) :-
		jwt(_Representation_)::header('ww.e30.', _).

	test(jwt_claims_truncated_utf8, error(domain_error(jwt_compact_serialization, 'e30.ww.'))) :-
		jwt(_Representation_)::claims('e30.ww.', _).

	test(jwt_decode_invalid_header_length, error(domain_error(jwt_compact_serialization, 'A.e30.'))) :-
		jwt(_Representation_)::decode('A.e30.', _, _).

	test(jwt_decode_invalid_claims_length, error(domain_error(jwt_compact_serialization, 'e30.AAAAA.'))) :-
		jwt(_Representation_)::decode('e30.AAAAA.', _, _, _, _).

	test(jwt_decode_invalid_signature_length, error(domain_error(jwt_compact_serialization, 'e30.e30.A'))) :-
		jwt(_Representation_)::decode('e30.e30.A', _, _, _, _).

	test(jwt_decode_invalid_signature_length_without_signature, error(domain_error(jwt_compact_serialization, 'e30.e30.AAAAA'))) :-
		jwt(_Representation_)::decode('e30.e30.AAAAA', _, _).

	test(jwt_decode_invalid_alphabet, error(representation_error(base64))) :-
		jwt(_Representation_)::decode('e30.e30.A!', _, _, _, _).

	test(jwt_decode_invalid_signature_alphabet, error(representation_error(base64))) :-
		jwt(_Representation_)::decode('e30.e30.A!', _, _).

	test(jwt_decode_padded_signature, error(representation_error(base64))) :-
		jwt(_Representation_)::decode('e30.e30.AA==', _, _).

	test(jwt_decode_url_safe_signature, deterministic) :-
		jwt(_Representation_)::decode('e30.e30.-_8', {}, {}).

	test(jwt_decode_empty_signature, deterministic) :-
		jwt(_Representation_)::decode('e30.e30.', {}, {}),
		jwt(_Representation_)::decode('e30.e30.', {}, {}, [], 'e30.e30').

	test(jwt_representation_string_object, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '  "{}"  ', Key, Token),
		jwt(_Representation_)::decode(Token, _, _).

	test(jwt_representation_list_input, deterministic) :-
		HeaderJSON = '{"alg":"HS256","kid":"{}"}',
		ClaimsJSON = '{"exp":4102444800,"iss":"[]","items":[{},{"object":"{}","array":[]},null],"jti":"[]"}',
		json(list, dash, _Representation_)::parse(atom(HeaderJSON), Header),
		json(list, dash, _Representation_)::parse(atom(ClaimsJSON), Claims),
		hs256_key(Key),
		hs256_token_from_json(HeaderJSON, ClaimsJSON, Key, Expected),
		jwt(_Representation_)::sign(Header, Claims, Key, Token, []),
		^^assertion(Token == Expected),
		json(_Representation_)::parse(atom(HeaderJSON), PublicHeader),
		json(_Representation_)::parse(atom(ClaimsJSON), PublicClaims),
		jwt_compact(_Representation_)::decode(Token, PublicHeader, PublicClaims),
		jwt(_Representation_)::header(Token, PublicHeader),
		jwt(_Representation_)::claims(Token, PublicClaims),
		jwt(_Representation_)::verify(Token, PublicHeader, PublicClaims, Key, [now(1700000001)]).

	test(jwt_representation_empty_object_key_id, error(domain_error(jwt_header, _))) :-
		json(list, dash, _Representation_)::parse(atom('{"alg":"HS256","kid":{}}'), Header),
		hs256_key(Key),
		jwt(_Representation_)::sign(Header, json([]), Key, _, []).

	test(jwt_representation_protocol_strings, deterministic) :-
		HeaderJSON = '{"alg":"HS256","kid":"{}"}',
		ClaimsJSON = '{"iss":"{}","sub":"[]","jti":"{}","custom":[{},[],{"iss":{},"sub":{},"jti":[]}],"exp":4102444800}',
		json(_Representation_)::parse(atom(HeaderJSON), Header),
		json(_Representation_)::parse(atom(ClaimsJSON), Claims),
		hs256_key(Key),
		jwt(_Representation_)::sign(Header, Claims, Key, Token, []),
		hs256_token_from_json(HeaderJSON, ClaimsJSON, Key, Expected),
		^^assertion(Token == Expected),
		jwt(_Representation_)::verify(Token, Header, Claims, Key, [now(1700000001)]).

	test(jwt_representation_roundtrip, deterministic) :-
		HeaderJSON = '{"alg":"HS256","kid":"one"}',
		ClaimsJSON = '{"sub":"user","aud":["user"],"exp":4102444800,"nested":[{"name":"user"},true,null]}',
		json(_Representation_)::parse(atom(HeaderJSON), Header),
		json(_Representation_)::parse(atom(ClaimsJSON), Claims),
		json(_Representation_)::parse(atom('"user"'), User),
		json(_Representation_)::parse(atom('"one"'), Id),
		json(_Representation_)::parse(atom('{"keys":[{"kty":"oct","kid":"one","use":"sig","key_ops":["verify"],"alg":"HS256","k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}]}'), Set),
		hs256_key(Key),
		hs256_token_from_json(HeaderJSON, ClaimsJSON, Key, Expected),
		jwt(_Representation_)::sign(Header, Claims, Key, Token, []),
		^^assertion(Token == Expected),
		jwt(_Representation_)::decode(Token, Header, Claims),
		jwt(_Representation_)::decode(Token, DecodedHeader, DecodedClaims, Signature, SigningInput),
		^^assertion(DecodedHeader == Header),
		^^assertion(DecodedClaims == Claims),
		jwt(_Representation_)::peek_algorithm(Token, 'HS256'),
		jwt(_Representation_)::peek_key_id(Token, Id),
		jwt(_Representation_)::claim(Claims, sub, User),
		jwt_jwks(_Representation_)::validate(Set),
		jwt_jwks(_Representation_)::select_key(Set, Header, JWK),
		jwt(_Representation_)::verify_signature('HS256', SigningInput, Signature, JWK, []),
		Options = [now(1700000001), claim_policy([claim(sub, expected(User)), claim(aud, contains(User)), claim(sub, contains(User))])],
		jwt(_Representation_)::verify(Token, Key, Claims, Options),
		jwt(_Representation_)::verify(Token, Header, Claims, Set, Options),
		jwt(_Representation_)::verify_with_key_source(Token, Header, Claims, represented_keys(Header, JWK), Options).

	test(jwt_representation_duplicate, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"a":1,"a":2}', Key, Token),
		jwt(_Representation_)::decode(Token, _, _).

	test(jwt_sign_duplicate_claim_names, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		json(_Representation_)::parse(atom('{"alg":"HS256"}'), Header),
		json(_Representation_)::parse(atom('{"sub":"first"}'), {Name-First}),
		json(_Representation_)::parse(atom('"second"'), Second),
		jwt(_Representation_)::sign(Header, {Name-First, codes([115,117,98])-Second}, Key, _, []).

	test(jwt_sign_duplicate_header_names, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		json(_Representation_)::parse(atom('{"alg":"HS256"}'), {Name-Algorithm}),
		Header = json([Name-Algorithm, chars([a,l,g])-Algorithm]),
		jwt(_Representation_)::sign_payload(Header, {}, Key, _, []).

	test(jwt_sign_mixed_claim_names, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		json(_Representation_)::parse(atom('{"alg":"HS256"}'), Header),
		jwt(_Representation_)::sign(Header, json([a-1, chars([b])-2, codes([99])-3]), Key, _, []).

	test(jwt_sign_numeric_issuer, error(domain_error(jwt_claim(iss), 1))) :-
		sign_claims('{"iss":1}', _).

	test(jwt_sign_numeric_subject, error(domain_error(jwt_claim(sub), 17))) :-
		sign_claims('{"sub":17}', _).

	test(jwt_sign_null_id, error(domain_error(jwt_claim(jti), @null))) :-
		sign_claims('{"jti":null}', _).

	test(jwt_sign_object_audience, error(domain_error(jwt_claim(aud), json([])))) :-
		hs256_key(Key),
		json(_Representation_)::parse(atom('{"alg":"HS256"}'), Header),
		json(list, dash, _Representation_)::parse(atom('{"aud":{}}'), Claims),
		jwt(_Representation_)::sign(Header, Claims, Key, _, []).

	test(jwt_sign_mixed_audience, error(domain_error(jwt_claim(aud), [_, 42]))) :-
		sign_claims('{"aud":["client",42]}', _).

	test(jwt_sign_string_audience, deterministic) :-
		audience_roundtrip('{"aud":"{}","exp":1000}', '"{}"').

	test(jwt_sign_bracket_audience, deterministic) :-
		audience_roundtrip('{"aud":"[]","exp":1000}', '"[]"').

	test(jwt_sign_string_audiences, deterministic) :-
		audience_roundtrip('{"aud":["client","{}","[]"],"exp":1000}', '"{}"').

	test(jwt_sign_untyped_claims, deterministic) :-
		hs256_key(Key),
		HeaderJSON = '{"alg":"HS256"}',
		PayloadJSON = '{"iss":1,"sub":17,"jti":null,"aud":["client",42]}',
		json(_Representation_)::parse(atom(HeaderJSON), Header),
		json(_Representation_)::parse(atom(PayloadJSON), Payload),
		jwt(_Representation_)::sign_payload(Header, Payload, Key, Token, []),
		hs256_token_from_json(HeaderJSON, PayloadJSON, Key, Expected),
		^^assertion(Token == Expected).

	test(jwt_representation_duplicate_culprit, deterministic) :-
		hs256_key(Key),
		JSON = '{"a":1,"a":2}',
		hs256_token_from_json('{"alg":"HS256"}', JSON, Key, Token),
		json(_Representation_)::parse(atom(JSON), Expected),
		catch(jwt(_Representation_)::verify(Token, Key, _, []), error(domain_error(jwt_json_object, Object), _), true),
		^^assertion(Object == Expected).

	test(jwt_large_object_unique_names, deterministic) :-
		large_object(Pairs),
		jwt_jwks(_Representation_)::validate(json(Pairs), Validated),
		^^assertion(Validated == json(Pairs)).

	test(jwt_large_object_duplicate_name, deterministic) :-
		large_object(Pairs),
		last(Pairs, Name-_),
		Object = json([Name=1| Pairs]),
		catch(jwt_jwks(_Representation_)::validate(Object), error(domain_error(jwt_json_object, Culprit), _), true),
		^^assertion(Culprit == Object).

	test(jwt_malformed_member, error(domain_error(jwt_json_object, _))) :-
		json(_Representation_)::parse(atom('"keys"'), Name),
		jwt_jwks(_Representation_)::validate(json([Name-[], invalid])).

	test(jwt_unbound_member_name, error(domain_error(jwt_json_object, _))) :-
		json(_Representation_)::parse(atom('"keys"'), Name),
		jwt_jwks(_Representation_)::validate(json([Name-[], _Other-1])).

	test(jwt_claim_lookup_preserves_names, deterministic) :-
		json(_Representation_)::parse(atom('"sub"'), Sub),
		jwt(_Representation_)::claim(json([Name-1, Sub-2]), sub, Value),
		^^assertion(var(Name)),
		^^assertion(Value == 2).

	test(jwt_header_lookup_preserves_names, error(domain_error(jwt_header, _))) :-
		json(_Representation_)::parse(atom('"RS256"'), Algorithm),
		jwt_jwa(_Representation_)::header_algorithm({_Name-Algorithm}, _).

	test(jwt_jwks_unbound_first_name, error(domain_error(jwt_json_object, json([_-[]])))) :-
		jwt_jwks(_Representation_)::validate(json([_Name-[]])).

	test(jwt_verify_unbound_set_name, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"exp":1000}', Key, Token),
		jwt(_Representation_)::verify(Token, {_Name-[]}, _, [now(10)]).

	test(jwt_jwks_mixed_set_names, deterministic) :-
		json(_Representation_)::parse(atom('"keys"'), Name),
		(	_Representation_ == atom -> Other = codes([107,101,121,115]); Other = keys),
		Set = json([Name-[], Other-[]]),
		catch(jwt_jwks(_Representation_)::validate(Set), error(domain_error(jwt_json_object, Culprit), _), true),
		^^assertion(Culprit == Set).

	test(jwt_jwks_mixed_key_names, deterministic) :-
		json(_Representation_)::parse(atom('{"keys":[{"kty":"other"}]}'), {Name-[{Pair}]}),
		(	_Representation_ == atom -> Other = chars([k,t,y]); Other = kty),
		Key = {Pair, Other-1},
		catch(jwt_jwks(_Representation_)::validate({Name-[Key]}, _, _), error(domain_error(jwt_json_object, Culprit), _), true),
		^^assertion(Culprit == Key).

	test(jwt_jwks_invalid_header_name, error(domain_error(jwt_json_object, _))) :-
		json(_Representation_)::parse(atom('{"keys":[]}'), Set),
		json(_Representation_)::parse(atom('"RS256"'), Algorithm),
		jwt_jwks(_Representation_)::candidate_keys(Set, {_Name-Algorithm}, _, []).

	test(jwt_sign_unbound_algorithm_name, error(domain_error(jwt_json_object, _))) :-
		hs256_key(Key),
		json(_Representation_)::parse(atom('"HS256"'), Algorithm),
		jwt(_Representation_)::sign({_Name-Algorithm}, {}, Key, _, []).

	test(jwt_representation_filter, deterministic) :-
		json(_Representation_)::parse(atom('{"keys":[{"kty":"oct","k":"AQ"},{"kty":"oct","k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}]}'), Set),
		json(_Representation_)::parse(atom('{"keys":[{"kty":"oct","k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}]}'), Expected),
		jwt_jwks(_Representation_)::validate(Set, Filtered),
		^^assertion(Filtered == Expected).

	test(jwt_jwks_invalid_metadata, error(domain_error(jwt_jwks, _))) :-
		key_metadata(Name, Invalid, _),
		jwt_jwks(_Representation_)::validate({Name-Invalid}).

	test(jwt_jwks_filter_metadata, deterministic) :-
		key_metadata(Name, Invalid, Valid),
		jwt_jwks(_Representation_)::validate({Name-[Valid| Invalid]}, Filtered),
		^^assertion(Filtered == {Name-[Valid]}).

	test(jwt_jwks_metadata_without_header_kid, deterministic) :-
		key_metadata(Name, Invalid, Valid),
		json(_Representation_)::parse(atom('{"alg":"HS256"}'), Header),
		jwt_jwks(_Representation_)::select_keys({Name-[Valid| Invalid]}, Header, Keys, []),
		^^assertion(Keys == [Valid]).

	test(jwt_representation_key_operations, deterministic) :-
		json(_Representation_)::parse(atom('{"alg":"HS256"}'), Header),
		json(_Representation_)::parse(atom('{"kty":"oct","key_ops":["verify",{}],"k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}'), Object),
		json(_Representation_)::parse(atom('{"kty":"oct","key_ops":["verify",[]],"k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}'), Array),
		json(_Representation_)::parse(atom('{"kty":"oct","key_ops":["verify"],"k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}'), Valid),
		json(_Representation_)::parse(atom('"keys"'), Name),
		Set = {Name-[Object, Array, Valid]},
		jwt_jwks(_Representation_)::select_keys(Set, Header, Keys, []),
		^^assertion(Keys == [Valid]),
		jwt_jwks(_Representation_)::validate(Set, Filtered),
		^^assertion(Filtered == {Name-[Valid]}).

	test(jwt_duplicate_key_operations_validation, error(domain_error(jwt_jwks, _))) :-
		json(_Representation_)::parse(atom('{"keys":[{"kty":"oct","key_ops":["verify","verify"],"k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}]}'), Set),
		jwt_jwks(_Representation_)::validate(Set).

	test(jwt_duplicate_key_operations_selection, deterministic) :-
		json(_Representation_)::parse(atom('{"alg":"HS256"}'), Header),
		json(_Representation_)::parse(atom('{"kty":"oct","key_ops":["sign","verify","sign"],"k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}'), Repeated),
		json(_Representation_)::parse(atom('{"kty":"oct","key_ops":["sign","verify"],"k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}'), Valid),
		json(_Representation_)::parse(atom('"keys"'), Name),
		Set = {Name-[Repeated, Valid]},
		jwt_jwks(_Representation_)::select_keys(Set, Header, Keys, []),
		^^assertion(Keys == [Valid]),
		jwt_jwks(_Representation_)::validate(Set, Filtered),
		^^assertion(Filtered == {Name-[Valid]}).

	test(jwt_representation_critical_header, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		json(_Representation_)::parse(atom('{"alg":"HS256","crit":["other"],"other":1}'), Header),
		jwt(_Representation_)::sign(Header, {}, Key, _, []).

	test(jwt_representation_claim_policy, error(domain_error(jwt_claim(aud), _))) :-
		json(_Representation_)::parse(atom('{"aud":"first"}'), Claims),
		json(_Representation_)::parse(atom('"second"'), Other),
		jwt(_Representation_)::validate_claim(Claims, claim(aud, contains(Other)), []).

	test(jwt_verify_object_subject, error(domain_error(jwt_claim(sub), {}))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"sub":{},"exp":1000}', Key, Token),
		json(_Representation_)::parse(atom('"{}"'), Subject),
		jwt(_Representation_)::verify(Token, Key, _, [now(10), claim_policy([claim(sub, expected(Subject))])]).

	test(jwt_verify_object_issuer, error(domain_error(jwt_claim(iss), {}))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"iss":{},"exp":1000}', Key, Token),
		jwt(_Representation_)::verify(Token, Key, _, [now(10)]).

	test(jwt_verify_array_id, error(domain_error(jwt_claim(jti), []))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"jti":[],"exp":1000}', Key, Token),
		jwt(_Representation_)::verify(Token, Key, _, [now(10)]).

	test(jwt_verify_object_audience, error(domain_error(jwt_claim(aud), {}))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"aud":{},"exp":1000}', Key, Token),
		json(_Representation_)::parse(atom('"{}"'), Audience),
		jwt(_Representation_)::verify(Token, Key, _, [now(10), claim_policy([claim(aud, contains(Audience))])]).

	test(jwt_verify_mixed_audience, deterministic) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"aud":["client",{}],"exp":1000}', Key, Token),
		json(_Representation_)::parse(atom('["client",{}]'), [Client, {}]),
		Options = [now(10), claim_policy([claim(aud, contains(Client))])],
		catch(jwt(_Representation_)::verify(Token, Key, _, Options), error(domain_error(jwt_claim(aud), Value), _), true),
		^^assertion(Value == [Client, {}]).

	test(jwt_verify_nested_audience, error(domain_error(jwt_claim(aud), [[]]))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"aud":[[]],"exp":1000}', Key, Token),
		jwt(_Representation_)::verify(Token, Key, _, [now(10)]).

	test(jwt_verify_empty_audience, error(domain_error(jwt_claim(aud), []))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"aud":[],"exp":1000}', Key, Token),
		json(_Representation_)::parse(atom('"[]"'), Audience),
		jwt(_Representation_)::verify(Token, Key, _, [now(10), claim_policy([claim(aud, contains(Audience))])]).

	test(jwt_verify_invalid_string_claim_culprit, deterministic) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"jti":{"name":"x"},"exp":1000}', Key, Token),
		json(_Representation_)::parse(atom('{"name":"x"}'), Expected),
		catch(jwt(_Representation_)::verify(Token, Key, _, [now(10)]), error(domain_error(jwt_claim(jti), Value), _), true),
		^^assertion(Value == Expected).

	test(jwt_verify_signature_before_claim_types, fail) :-
		hs256_key(Key),
		hs256_wrong_key(WrongKey),
		hs256_token_from_json('{"alg":"HS256"}', '{"sub":{},"exp":1000}', Key, Token),
		jwt(_Representation_)::verify(Token, WrongKey, _, [now(10)]).

	test(jwt_validate_claims_mixed_audience, error(domain_error(jwt_claim(aud), [_, 42]))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256"}', '{"aud":["client",42],"exp":1000}', Key, Token),
		jwt(_Representation_)::decode(Token, _, Claims, Signature, Input),
		jwt(_Representation_)::verify_signature('HS256', Input, Signature, Key, []),
		json(_Representation_)::parse(atom('"client"'), Client),
		jwt(_Representation_)::validate_claims(Claims, [claim(aud, contains(Client))], [now(10)]).

	test(jwt_validate_claim_mixed_audience, error(domain_error(jwt_claim(aud), [_, 42]))) :-
		json(_Representation_)::parse(atom('{"aud":["client",42]}'), Claims),
		json(_Representation_)::parse(atom('"client"'), Client),
		jwt(_Representation_)::validate_claim(Claims, claim(aud, contains(Client)), []).

	test(jwt_validate_claims_unchecked_issuer, error(domain_error(jwt_claim(iss), 1))) :-
		json(_Representation_)::parse(atom('{"iss":1,"exp":1000}'), Claims),
		jwt_claims(_Representation_)::validate_claims(Claims, [], [now(10)]).

	test(jwt_validate_claim_required_subject, error(domain_error(jwt_claim(sub), @null))) :-
		json(_Representation_)::parse(atom('{"sub":null}'), Claims),
		jwt_claims(_Representation_)::validate_claim(Claims, claim(sub, required), []).

	test(jwt_validate_claim_id_type, error(domain_error(jwt_claim(jti), 17))) :-
		json(_Representation_)::parse(atom('{"jti":17}'), Claims),
		jwt(_Representation_)::validate_claim(Claims, claim(jti, expected(17)), []).

	test(jwt_validate_claims_object_audience, error(domain_error(jwt_claim(aud), json([])))) :-
		json(list, dash, _Representation_)::parse(atom('{"aud":{}}'), Claims),
		jwt(_Representation_)::validate_claims(Claims, [], [allow_missing_exp(true)]).

	test(jwt_validate_claims_string_literals, deterministic) :-
		json(_Representation_)::parse(atom('{"iss":"{}","sub":"[]","jti":"{}","aud":["client","[]","{}"],"exp":1000}'), Claims),
		json(_Representation_)::parse(atom('"[]"'), Brackets),
		jwt(_Representation_)::validate_claims(Claims, [claim(aud, contains(Brackets))], [now(10)]),
		jwt(_Representation_)::validate_claim(Claims, claim(sub, expected(Brackets)), []).

	test(jwt_validate_single_claim_scope, deterministic) :-
		json(_Representation_)::parse(atom('{"iss":1,"custom":[42,null],"aud":"client"}'), Claims),
		json(_Representation_)::parse(atom('"client"'), Client),
		jwt(_Representation_)::validate_claim(Claims, claim(custom, contains(42)), []),
		jwt(_Representation_)::validate_claim(Claims, claim(aud, contains(Client)), []).

	test(jwt_validate_claim_default_skew, deterministic) :-
		json(_Representation_)::parse(atom('{"exp":100,"nbf":200,"iat":200}'), Claims),
		jwt(_Representation_)::validate_claim(Claims, claim(exp, time(expiration)), [now(159)]),
		jwt(_Representation_)::validate_claim(Claims, claim(nbf, time(not_before)), [now(140)]),
		jwt(_Representation_)::validate_claim(Claims, claim(iat, time(issued_at)), [now(140)]).

	test(jwt_validate_claim_default_skew_boundary, error(domain_error(jwt_claim(exp), 100))) :-
		json(_Representation_)::parse(atom('{"exp":100}'), Claims),
		jwt_claims(_Representation_)::validate_claim(Claims, claim(exp, time(expiration)), [now(160)]).

	test(jwt_validate_claim_explicit_skew, error(domain_error(jwt_claim(exp), 100))) :-
		json(_Representation_)::parse(atom('{"exp":100}'), Claims),
		jwt(_Representation_)::validate_claim(Claims, claim(exp, time(expiration)), [now(100), clock_skew(0)]).

	test(jwt_validate_claim_invalid_option, error(domain_error(option, clock_skew(-1)))) :-
		json(_Representation_)::parse(atom('{"exp":100}'), Claims),
		jwt(_Representation_)::validate_claim(Claims, claim(exp, required), [clock_skew(-1)]).

	test(jwt_representation_invalid_key_id, error(domain_error(jwt_header, _))) :-
		hs256_key(Key),
		hs256_token_from_json('{"alg":"HS256","kid":[]}', '{}', Key, Token),
		jwt(_Representation_)::verify(Token, Key, _, []).

	% auxiliary predicates

	large_object(Pairs) :-
		findall(Member, (
			integer::between(1, 512, Index),
			atomic_list_concat(['"field', Index, '":0'], '', Member)
		), Members),
		atomic_list_concat(Members, ',', Fields),
		atomic_list_concat(['{"keys":[],', Fields, '}'], '', JSON),
		json(list, dash, _Representation_)::parse(atom(JSON), json(Pairs)).

	key_metadata(Name, Invalid, Valid) :-
		json(_Representation_)::parse(atom('"keys"'), Name),
		json(_Representation_)::parse(atom('{"kty":"oct","k":"MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY"}'), {Members}),
		json(_Representation_)::parse(atom('{"kid":17,"alg":17,"use":17}'), {Kid, Algorithm, Use}),
		Invalid = [{Kid, Members}, {Algorithm, Members}, {Use, Members}],
		json(_Representation_)::parse(atom('{"kid":"{}","alg":"HS256","use":"sig"}'), {Id, Alg, Sig}),
		Valid = {Id, Alg, Sig, Members}.

	sign_claims(JSON, Token) :-
		hs256_key(Key),
		json(_Representation_)::parse(atom('{"alg":"HS256"}'), Header),
		json(_Representation_)::parse(atom(JSON), Claims),
		jwt(_Representation_)::sign(Header, Claims, Key, Token, []).

	audience_roundtrip(JSON, AudienceJSON) :-
		hs256_key(Key),
		sign_claims(JSON, Token),
		hs256_token_from_json('{"alg":"HS256"}', JSON, Key, Expected),
		^^assertion(Token == Expected),
		json(_Representation_)::parse(atom(AudienceJSON), Audience),
		jwt(_Representation_)::verify(Token, Key, _, [now(10), claim_policy([claim(aud, contains(Audience))])]).

	represented_keys(Expected, JWK, Header, _Signature, _Options, [JWK]) :-
		Header == Expected.

	:- include(test_fixtures).

:- end_object.
