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


:- object(crypto_key_der_tests,
	extends(lgtunit)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'DER key conversion tests for the crypto library.'
	]).

	cover(crypto_key_der).

	:- uses(crypto, [
		hex_bytes/2, public_key_der/3, private_key_der/3
	]).

	% SHA3-256 of the entire SubjectPublicKeyInfo from OpenSSL 4.1.1.
	% The private key prefixes precede the ascending test seed bytes.
	test(crypto_key_der_ed25519, deterministic) :-
		check_key(ed25519, 32, '302e020100300506032b657004220420',
			'6d3da8f532861e1389425208f180949b1362b41aab869e62b3c489d585c5e502').

	test(crypto_key_der_x25519, deterministic) :-
		check_key(x25519, 32, '302e020100300506032b656e04220420',
			'7c1ea106e6ce2e24fd7e57ff60aa23a3ef2e942da1954fcc743b19498e8a4be3').

	test(crypto_key_der_mlkem768, deterministic) :-
		check_key(mlkem768, 64, '3054020100300b060960864801650304040204428040',
			'f0405e9ee0251e1179947e7ad24515270233fe69d4223bfd3f9e26a00a1f9404').

	test(crypto_key_der_mldsa65, deterministic) :-
		check_key(mldsa65, 32, '3034020100300b060960864801650304031204228020',
			'f108209581856a8c1710e21b5fd222af21ec5914ab961c027542d970be4db0bd').

	% X-Wing draft 11. Python hashlib seed expansion and OpenSSL
	% ML-KEM-768 and X25519 component keys.
	test(crypto_key_der_xwing, deterministic) :-
		check_key(xwing, 32, '3034020100300d060b2b0601040183e62d81c87a0420',
			'8bc8097115464dacb54b5f48dabe2ac92f5a4bde649de32f365ce485757d6fe5').

	% RFC 10073 Appendix E private key and SPKI from the certificate.
	test(crypto_key_der_composite, deterministic) :-
		base64::parse(atom('I6V4IFKJVV5l3fVnYBy0cV+1k6d5ao9x1mjDvKh22Tdg6XQfX7imizxJC5Pkqg5dgiBu87jiJC4bz0cp8uFGqg=='), Key),
		base64::parse(atom('MFECAQAwCgYIKwYBBQUHBjAEQCOleCBSiVVeZd31Z2ActHFftZOneWqPcdZow7yodtk3YOl0H1+4pos8SQuT5KoOXYIgbvO44iQuG89HKfLhRqo='), Expected),
		check_encodings(mldsa65_ed25519, Key, Expected,
			'3e7099184eb8df8137f65e14be2e4c33ee46683514b53542d4a0e07bd54b0d13').

	test(crypto_key_der_algorithm_mismatch, deterministic) :-
		integer::sequence(0, 31, Seed),
		private_key_der(ed25519, Seed, Private),
		ed25519::public_key(Seed, Key),
		public_key_der(ed25519, Key, Public),
		\+ private_key_der(x25519, _, Private),
		\+ public_key_der(x25519, _, Public),
		\+ private_key_der(_, _, Public),
		\+ public_key_der(_, _, Private).

	test(crypto_key_der_unknown_public_algorithm, error(domain_error(key_algorithm, unknown))) :-
		public_key_der(unknown, [], _).

	test(crypto_key_der_unknown_private_algorithm, error(domain_error(key_algorithm, unknown))) :-
		private_key_der(unknown, [], _).

	test(crypto_key_der_unknown_filter, error(domain_error(key_algorithm, unknown))) :-
		private_key_der(unknown, _, [5,0]).

	test(crypto_key_der_unknown_oid, fail) :-
		integer::sequence(0, 31, Bytes),
		der::generate(sequence([sequence([oid([1,3,101,111])]), bit_string(0, Bytes)]), DER),
		public_key_der(_, _, DER).

	test(crypto_key_der_public_parameters, fail) :-
		integer::sequence(0, 31, Key),
		der::generate(sequence([sequence([oid([1,3,101,110]), null]), bit_string(0, Key)]), DER),
		public_key_der(_, _, DER).

	test(crypto_key_der_unused_bits, fail) :-
		integer::sequence(1, 32, Key),
		der::generate(sequence([sequence([oid([1,3,101,110])]), bit_string(1, Key)]), DER),
		public_key_der(_, _, DER).

	test(crypto_key_der_oversized_public, true(Caught == true)) :-
		zeros(2006, Bytes),
		catch(public_key_der(_, _, Bytes),
			error(domain_error(maximum_der_key_length(2005),2006), logtalk(public_key_der(_,_,_), _)), Caught = true).

	test(crypto_key_der_oversized_private, error(domain_error(maximum_der_key_length(86),87))) :-
		integer::sequence(0, 63, Seed),
		private_key_der(mlkem768, Seed, DER),
		list::append(DER, [0], Bytes),
		private_key_der(_, _, Bytes).

	test(crypto_key_der_public_length, error(type_error(list(byte,32),_))) :-
		integer::sequence(0, 30, Short),
		public_key_der(x25519, Short, _).

	test(crypto_key_der_private_length, error(type_error(list(byte,32),_))) :-
		integer::sequence(0, 30, Short),
		private_key_der(xwing, Short, _).

	test(crypto_key_der_short_encoded_key, fail) :-
		integer::sequence(0, 30, Short),
		der::generate(sequence([sequence([oid([1,3,101,110])]), bit_string(0, Short)]), DER),
		public_key_der(_, _, DER).

	test(crypto_key_der_invalid_coefficients, error(domain_error(public_key(mlkem768), _))) :-
		zeros(1182, Tail),
		public_key_der(mlkem768, [255,255| Tail], _).

	test(crypto_key_der_invalid_hybrid, error(domain_error(public_key(xwing), _))) :-
		zeros(1214, Tail),
		public_key_der(xwing, [255,255| Tail], _).

	test(crypto_key_der_invalid_encoded_coefficients, fail) :-
		zeros(1182, Tail),
		der::generate(sequence([sequence([oid([2,16,840,1,101,3,4,4,2])]), bit_string(0, [255,255| Tail])]), DER),
		public_key_der(_, _, DER).

	test(crypto_key_der_small_order, error(domain_error(public_key(ed25519), _))) :-
		zeros(32, Key),
		public_key_der(ed25519, Key, _).

	test(crypto_key_der_composite_small_order, error(domain_error(public_key(mldsa65_ed25519), _))) :-
		zeros(1984, Composite),
		public_key_der(mldsa65_ed25519, Composite, _).

	test(crypto_key_der_private_fields, deterministic) :-
		integer::sequence(0, 31, Seed),
		Algorithm = sequence([oid([1,3,101,112])]),
		Key = octet_string([4,32| Seed]),
		invalid_private([integer(1), Algorithm, Key]),
		invalid_private([integer(0), Algorithm, Key, tagged(context, 0, constructed([]))]),
		invalid_private([integer(0), sequence([oid([1,3,101,112]), null]), Key]),
		invalid_private([integer(0), Algorithm, octet_string(Seed)]).

	test(crypto_key_der_seed_choice, deterministic) :-
		integer::sequence(0, 31, Seed),
		Algorithm = sequence([oid([2,16,840,1,101,3,4,3,18])]),
		invalid_private([integer(0), Algorithm, octet_string(Seed)]),
		invalid_private([integer(0), Algorithm, octet_string([4,32| Seed])]),
		invalid_private([integer(0), Algorithm, octet_string([128,31| Seed])]),
		invalid_private([integer(0), Algorithm, octet_string([128,33| Seed])]).

	test(crypto_key_der_nonminimal_length, error(representation_error(der))) :-
		integer::sequence(0, 31, Seed),
		private_key_der(ed25519, Seed, DER),
		DER = [48,46| Rest],
		private_key_der(_, _, [48,129,46| Rest]).

	test(crypto_key_der_trailing, error(representation_error(der))) :-
		integer::sequence(0, 31, Seed),
		private_key_der(ed25519, Seed, DER),
		list::append(DER, [5,0], Trailing),
		private_key_der(_, _, Trailing).

	test(crypto_key_der_invalid_encoding, error(representation_error(der))) :-
		public_key_der(_, _, [48,128,0,0]).

	test(crypto_key_der_decode_byte_type, error(type_error(integer, foo))) :-
		public_key_der(_, _, [48,foo]).

	test(crypto_key_der_decode_byte_domain, error(domain_error(byte, 256))) :-
		private_key_der(_, _, [256]).

	test(crypto_key_der_decode_type, error(type_error(list(byte), invalid))) :-
		private_key_der(_, _, invalid).

	test(crypto_key_der_encode_byte_domain, error(domain_error(byte, 256))) :-
		integer::sequence(1, 31, Tail),
		private_key_der(ed25519, [256| Tail], _).

	test(crypto_key_der_encode_byte_type, error(type_error(integer, foo))) :-
		integer::sequence(1, 31, Tail),
		public_key_der(ed25519, [foo| Tail], _).

	test(crypto_key_der_encode_type, error(type_error(list(byte,32), bad))) :-
		private_key_der(ed25519, bad, _).

	test(crypto_key_der_encode_algorithm_type, error(type_error(atom, 1))) :-
		public_key_der(1, [], _).

	test(crypto_key_der_decode_algorithm_type, error(type_error(atom, 1))) :-
		private_key_der(1, _, [5,0]).

	test(crypto_key_der_public_context, true(Caught == true)) :-
		catch(public_key_der(x25519, [0], _), error(type_error(list(byte,32),[0]), logtalk(public_key_der(x25519, [0], _), _)), Caught = true).

	test(crypto_key_der_private_context, true(Caught == true)) :-
		catch(private_key_der(_, _, [48]), error(representation_error(der), logtalk(private_key_der(_, _, [48]), _)), Caught = true).

	test(crypto_key_der_missing_algorithm, error(instantiation_error)) :-
		public_key_der(_, [0], _).

	test(crypto_key_der_missing_private_key, error(instantiation_error)) :-
		private_key_der(mlkem768, _, _).

	test(crypto_key_der_partial_encoding, error(instantiation_error)) :-
		private_key_der(_, _, [48,_]).

	check_key(Algorithm, Size, Prefix, Digest) :-
		Last is Size - 1,
		integer::sequence(0, Last, Key),
		hex_bytes(Prefix, Header),
		list::append(Header, Key, Expected),
		check_encodings(Algorithm, Key, Expected, Digest).

	check_encodings(Algorithm, Seed, Expected, Digest) :-
		private_key_der(Algorithm, Seed, Private),
		Private == Expected,
		private_key_der(Scheme, Decoded, Expected),
		Scheme == Algorithm, Decoded == Seed,
		(	Algorithm == x25519 ->
			crypto::x25519_public_key(Seed, Key)
		;	Algorithm::public_key(Seed, Key)
		),
		public_key_der(Algorithm, Key, Public),
		sha3_256::hash(Public, Hash),
		Hash == Digest,
		public_key_der(Detected, Restored, Public),
		Detected == Algorithm, Restored == Key.

	invalid_private(Fields) :-
		der::generate(sequence(Fields), DER),
		\+ private_key_der(_, _, DER).

	zeros(0, []) :-
		!.
	zeros(N, [0| Bytes]) :-
		M is N - 1,
		zeros(M, Bytes).

:- end_object.
