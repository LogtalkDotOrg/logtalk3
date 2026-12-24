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


:- object(xwing_tests,
	extends(lgtunit)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Unit tests for the "crypto" library implementation of X-Wing.'
	]).

	:- uses(crypto, [
		hex_bytes/2, xwing_keypair/2, xwing_public_key/2,
		xwing_encapsulate/3, xwing_decapsulate/3
	]).

	:- uses(list, [
		length/2
	]).

	cover(crypto).
	cover(crypto_xwing).
	cover(xwing).

	test(crypto_xwing_protocol, deterministic(Sizes == sizes(32, 1216, 1120, 32))) :-
		conforms_to_protocol(xwing, kem_protocol),
		xwing::private_key_size(Private),
		xwing::public_key_size(Public),
		xwing::ciphertext_size(Ciphertext),
		xwing::shared_secret_size(Secret),
		Sizes = sizes(Private, Public, Ciphertext, Secret).

	% draft-connolly-cfrg-xwing-kem-11, Appendix C. Store SHA3-256
	% digests of the long public keys and ciphertexts to keep fixtures
	% compact. The private seeds, encapsulation coins and secrets are exact.

	test(crypto_xwing_vector_01, deterministic) :-
		hex_bytes('7f9c2ba4e88f827d616045507605853ed73b8093f6efbc88eb1a6eacfa66ef26', Seed),
		hex_bytes('3cb1eea988004b93103cfb0aeefd2a686e01fa4a58e8a3639ca8a1e3f9ae57e235b8cc873c23dc62b8d260169afa2f75ab916a58d974918835d25e6a435085b2', Coins),
		check_vector(Seed, Coins,
			'5121745904643ad9dfacca7869292c19a8a69533b53e60666b7db910b4ad6367',
			'c0abd149f83f45324ac3a7ddc7606c71f257e5ea86113522834a0ee1bcb34e3e',
			'd2df0522128f09dd8e2c92b1e905c793d8f57a54c3da25861f10bf4ca613e384', Ciphertext),
		% libsodium 1.0.22, first ML-KEM ciphertext bit inverted
		Ciphertext = [Byte| Rest],
		Changed is xor(Byte, 1),
		xwing_decapsulate(Seed, [Changed| Rest], Rejected),
		hex_bytes(Hex, Rejected),
		Hex == '0a403cbc6fe416a9d0582a3328819905fb512902a6a52ce32819cf80aaf2a9e8'.

	test(crypto_xwing_vector_02, deterministic) :-
		hex_bytes('badfd6dfaac359a5efbb7bcc4b59d538df9a04302e10c8bc1cbf1a0b3a5120ea', Seed),
		hex_bytes('17cda7cfad765f5623474d368ccca8af0007cd9f5e4c849f167a580b14aabdefaee7eef47cb0fca9767be1fda69419dfb927e9df07348b196691abaeb580b32d', Coins),
		check_vector(Seed, Coins,
			'799b6016e5daa56ffa1b5e79f7caf73413ceecd6df428642404cac41ddee4853',
			'7680b7ba47ae09bac4b43001edcef9d98e50df20026e70ba6a424447e1f2b961',
			'f2e86241c64d60f6649fbc6c5b7d17180b780a3f34355e64a85749949c45f150', _).

	test(crypto_xwing_vector_03, deterministic) :-
		hex_bytes('ef58538b8d23f87732ea63b02b4fa0f4873360e2841928cd60dd4cee8cc0d4c9', Seed),
		hex_bytes('22a96188d032675c8ac850933c7aff1533b94c834adbb69c6115bad4692d8619f90b0cdf8a7b9c264029ac185b70b83f2801f2f4b3f70c593ea3aeeb613a7f1b', Coins),
		check_vector(Seed, Coins,
			'1ef0c99a06026450564957a5402a788feffbbefdcce55d25de254d0a49eb095a',
			'3088688d63201d5d844170b79f148b2791c15f346ff6f8bd559807fbd442f91f',
			'953f7f4e8c5b5049bdc771d1dffada0dd961477d1a2ae0988baa7ea6898d893f', _).

	test(crypto_xwing_keypair_2_01, deterministic, [condition(secure_random::available)]) :-
		xwing_keypair(Seed, PublicKey),
		length(Seed, 32),
		length(PublicKey, 1216),
		xwing::public_key(Seed, Derived),
		Derived == PublicKey,
		xwing_encapsulate(PublicKey, Ciphertext, Sent),
		length(Ciphertext, 1120),
		length(Sent, 32),
		xwing::decapsulate(Seed, Ciphertext, Received),
		Received == Sent.

	test(crypto_xwing_reverse_round_trip, deterministic, [condition(secure_random::available)]) :-
		xwing::keypair(Seed, PublicKey),
		xwing::encapsulate(PublicKey, Ciphertext, Sent),
		xwing_decapsulate(Seed, Ciphertext, Received),
		Received == Sent.

	test(crypto_xwing_public_key_2_01, error(instantiation_error)) :-
		xwing_public_key(_, _).

	test(crypto_xwing_public_key_2_02, error(type_error(list(byte, 32), [1]))) :-
		xwing_public_key([1], _).

	test(crypto_xwing_public_key_2_03, error(domain_error(byte, 256))) :-
		zeros(31, Tail),
		xwing_public_key([256| Tail], _).

	test(crypto_xwing_encapsulate_3_01, error(type_error(list(byte, 1216), []))) :-
		xwing_encapsulate([], _, _).

	test(crypto_xwing_encapsulate_3_02, error(instantiation_error)) :-
		xwing_encapsulate([0| _], _, _).

	test(crypto_xwing_encapsulate_3_03, error(type_error(integer, bad))) :-
		zeros(1215, Tail),
		xwing_encapsulate([bad| Tail], _, _).

	test(crypto_xwing_encapsulate_3_04, true(Caught == true)) :-
		invalid_public_key(Invalid),
		catch(xwing_encapsulate(Invalid, _, _),
			error(domain_error(xwing_public_key, Invalid), logtalk(xwing_encapsulate(Invalid, _, _), _)), Caught = true).

	test(crypto_xwing_encapsulate_context, true(Caught == true)) :-
		invalid_public_key(Invalid),
		catch(xwing::encapsulate(Invalid, _, _),
			error(domain_error(xwing_public_key, Invalid), logtalk(encapsulate(Invalid, _, _), _)), Caught = true).

	test(crypto_xwing_encapsulate_3_05, fail, [condition(secure_random::available)]) :-
		zeros(1216, PublicKey),
		xwing_encapsulate(PublicKey, _, _).

	test(crypto_xwing_decapsulate_3_01, error(type_error(list(byte, 32), []))) :-
		xwing_decapsulate([], [], _).

	test(crypto_xwing_decapsulate_3_02, error(type_error(list(byte, 1120), []))) :-
		zeros(32, Seed),
		xwing_decapsulate(Seed, [], _).

	test(crypto_xwing_decapsulate_3_03, error(instantiation_error)) :-
		zeros(32, Seed),
		zeros(1119, Tail),
		xwing_decapsulate(Seed, [_| Tail], _).

	test(crypto_xwing_decapsulate_3_04, error(domain_error(byte, -1))) :-
		zeros(32, Seed),
		zeros(1119, Tail),
		xwing_decapsulate(Seed, [-1| Tail], _).

	test(crypto_xwing_decapsulate_3_05, fail) :-
		zeros(32, Seed),
		zeros(1120, Ciphertext),
		xwing_decapsulate(Seed, Ciphertext, _).

	% First encoded coefficient is exactly q. The X25519 component is valid.
	invalid_public_key(Invalid) :-
		zeros(1182, Zeroes),
		zeros(31, Tail),
		list::append([[1,13], Zeroes, [9| Tail]], Invalid).

	check_vector(Seed, Coins, KeyHash, CipherHash, Expected, Ciphertext) :-
		xwing_public_key(Seed, PublicKey),
		sha3_256::hash(PublicKey, Hash1),
		Hash1 == KeyHash,
		crypto << (::xwing_decode_key(PublicKey, DecodedKey)),
		crypto << (::xwing_encapsulate_derand(DecodedKey, Coins, Ciphertext, Sent)),
		sha3_256::hash(Ciphertext, Hash2),
		Hash2 == CipherHash,
		hex_bytes(Hex, Sent),
		Hex == Expected,
		xwing_decapsulate(Seed, Ciphertext, Received),
		Received == Sent.

	zeros(0, []) :-
		!.
	zeros(Count, [0| Rest]) :-
		Next is Count - 1,
		zeros(Next, Rest).

:- end_object.
