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


:- object(mlkem768_tests,
	extends(lgtunit)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Unit tests for the ML-KEM-768 operations of the "crypto" library.'
	]).

	cover(crypto_mlkem768).
	cover(mlkem768).

	test(crypto_mlkem768_category, true) :-
		complements_object(crypto_mlkem768, crypto).

	test(crypto_mlkem768_protocol, deterministic(Sizes == sizes(64, 1184, 1088, 32))) :-
		conforms_to_protocol(mlkem768, kem_protocol),
		mlkem768::private_key_size(Private),
		mlkem768::public_key_size(Public),
		mlkem768::ciphertext_size(Ciphertext),
		mlkem768::shared_secret_size(Secret),
		Sizes = sizes(Private, Public, Ciphertext, Secret).

	% Deterministic ML-KEM-768 fixture generated with libsodium 1.0.22.
	% The encoded public key and ciphertext are compared by SHA3-256 digest.
	test(crypto_mlkem768_vector, deterministic) :-
		integer::sequence(0, 63, Seed),
		integer::sequence(64, 95, Message),
		mlkem768::public_key(Seed, PublicKey),
		sha3_256::hash(PublicKey, PublicHash),
		PublicHash == 'a24e16d8f8f9383a95b77050f4d9fd2f5733eec1d63ef3c23ebf9918173669a7',
		crypto << (::mlkem768_decode_key(PublicKey, DecodedKey)),
		crypto << (::mlkem768_encapsulate_derand(DecodedKey, Message, Ciphertext, Sent)),
		sha3_256::hash(Ciphertext, CipherHash),
		CipherHash == 'b4cfbd24cef67afd3764276c6980e0f88f8e9ca57f59b7f12fe1a9c1e72f4710',
		crypto::hex_bytes(Hex, Sent),
		Hex == '9cddd089ffe70e3996e76f7c8d06746df34d07e8657bc0fcf2bb0e1c3084aea1',
		crypto::mlkem768_decapsulate(Seed, Ciphertext, Received),
		Received == Sent,
		% Flip the final ciphertext bit and check implicit rejection.
		list::take(1087, Ciphertext, Prefix, [Last]),
		Changed is xor(Last, 128),
		list::append(Prefix, [Changed], Modified),
		mlkem768::decapsulate(Seed, Modified, Rejected),
		crypto::hex_bytes(RejectedHex, Rejected),
		RejectedHex == '7d194c520c0dc58f59ee1712f1242d3cbfbf8cee04bf1d7b64b56904cca784f0'.

	test(crypto_mlkem768_no_secure_random, true(Caught == true), [condition(\+ secure_random::available)]) :-
		catch(mlkem768::keypair(_, _),
			error(resource_error(secure_random), logtalk(keypair(_, _), _)), Caught = true).

	test(crypto_mlkem768_round_trip, deterministic, [condition(secure_random::available)]) :-
		mlkem768::keypair(Seed, PublicKey),
		list::length(Seed, 64),
		list::length(PublicKey, 1184),
		crypto::mlkem768_public_key(Seed, Derived),
		Derived == PublicKey,
		crypto::mlkem768_encapsulate(PublicKey, Ciphertext, Sent),
		list::length(Ciphertext, 1088),
		list::length(Sent, 32),
		mlkem768::decapsulate(Seed, Ciphertext, Received),
		Received == Sent.

	test(crypto_mlkem768_reverse_round_trip, deterministic, [condition(secure_random::available)]) :-
		crypto::mlkem768_keypair(Seed, PublicKey),
		mlkem768::encapsulate(PublicKey, Ciphertext, Sent),
		crypto::mlkem768_decapsulate(Seed, Ciphertext, Received),
		Received == Sent.

	test(crypto_mlkem768_public_key_2_01, error(instantiation_error)) :-
		mlkem768::public_key(_, _).

	test(crypto_mlkem768_public_key_2_02, error(type_error(list(byte, 64), []))) :-
		crypto::mlkem768_public_key([], _).

	test(crypto_mlkem768_public_key_2_03, error(domain_error(byte, 256))) :-
		integer::sequence(1, 63, Tail),
		mlkem768::public_key([256| Tail], _).

	test(crypto_mlkem768_encapsulate_3_01, error(type_error(list(byte, 1184), []))) :-
		mlkem768::encapsulate([], _, _).

	test(crypto_mlkem768_encapsulate_3_02, error(instantiation_error)) :-
		crypto::mlkem768_encapsulate([0| _], _, _).

	% The first encoded coefficient equals the modulus (3329).
	test(crypto_mlkem768_encapsulate_3_03, true(Caught == true)) :-
		zeroes(1182, Tail),
		PublicKey = [1,13| Tail],
		catch(mlkem768::encapsulate(PublicKey, _, _),
			error(domain_error(mlkem768_public_key, PublicKey), logtalk(encapsulate(PublicKey, _, _), _)), Caught = true).

	test(crypto_mlkem768_encapsulate_3_04, error(type_error(integer, bad))) :-
		zeroes(1183, Tail),
		crypto::mlkem768_encapsulate([bad| Tail], _, _).

	test(crypto_mlkem768_decapsulate_3_01, error(type_error(list(byte, 64), []))) :-
		crypto::mlkem768_decapsulate([], [], _).

	test(crypto_mlkem768_decapsulate_3_02, error(type_error(list(byte, 1088), []))) :-
		integer::sequence(0, 63, Seed),
		mlkem768::decapsulate(Seed, [], _).

	test(crypto_mlkem768_decapsulate_3_03, error(domain_error(byte, -1))) :-
		integer::sequence(0, 63, Seed),
		zeroes(1087, Tail),
		crypto::mlkem768_decapsulate(Seed, [-1| Tail], _).

	zeroes(0, []) :-
		!.
	zeroes(Count, [0| Rest]) :-
		Next is Count - 1,
		zeroes(Next, Rest).

:- end_object.
