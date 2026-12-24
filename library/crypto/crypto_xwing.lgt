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


:- category(crypto_xwing,
	complements(crypto)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'X-Wing hybrid key encapsulation using ML-KEM-768 and X25519 (draft-connolly-cfrg-xwing-kem-11). Requires unbounded integers. This portable implementation is not constant-time.'
	]).

	:- public(xwing_keypair/2).
	:- mode(xwing_keypair(-list(byte), -list(byte)), one_or_error).
	:- info(xwing_keypair/2, [
		comment is 'Generates a fresh 32-byte private seed and the corresponding 1216-byte public encapsulation key.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'Secure random bytes are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(xwing_public_key/2).
	:- mode(xwing_public_key(+list(byte), -list(byte)), one_or_error).
	:- info(xwing_public_key/2, [
		comment is 'Derives the 1216-byte X-Wing public key from the 32-byte private seed.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 32 with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'PrivateKey'),
			'An element ``Byte`` of the ``PrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(xwing_encapsulate/3).
	:- mode(xwing_encapsulate(+list(byte), -list(byte), -list(byte)), zero_or_one_or_error).
	:- info(xwing_encapsulate/3, [
		comment is 'Encapsulates a fresh 32-byte shared secret for the supplied public key, producing a 1120-byte ciphertext. Fails for an all-zero X25519 result.',
		argnames is ['PublicKey', 'Ciphertext', 'SharedSecret'],
		exceptions is [
			'``PublicKey`` is a partial list or a list of length 1216 with an element ``Byte`` which is a variable' - instantiation_error,
			'``PublicKey`` is neither a partial list nor a list of length 1216' - type_error(list(byte, 1216), 'PublicKey'),
			'An element ``Byte`` of the ``PublicKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PublicKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'The ML-KEM part of ``PublicKey`` contains a non-canonical coefficient' - domain_error(xwing_public_key, 'PublicKey'),
			'Secure random bytes are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(xwing_decapsulate/3).
	:- mode(xwing_decapsulate(+list(byte), +list(byte), -list(byte)), zero_or_one_or_error).
	:- info(xwing_decapsulate/3, [
		comment is 'Decapsulates a 1120-byte ciphertext with a 32-byte private seed. Fails for an all-zero X25519 result. ML-KEM implicit rejection produces a replacement secret. Success does not authenticate the ciphertext or sender.',
		argnames is ['PrivateKey', 'Ciphertext', 'SharedSecret'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 32 with an element ``Byte`` which is a variable' - instantiation_error,
			'``Ciphertext`` is a partial list or a list of length 1120 with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'PrivateKey'),
			'``Ciphertext`` is neither a partial list nor a list of length 1120' - type_error(list(byte, 1120), 'Ciphertext'),
			'An element ``Byte`` of ``PrivateKey`` or ``Ciphertext`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of ``PrivateKey`` or ``Ciphertext`` is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- private(xwing_decode_key/2).
	:- mode(xwing_decode_key(+list(byte), -compound), zero_or_one).
	:- info(xwing_decode_key/2, [
		comment is 'Decodes a 1216-byte public key. Fails if the ML-KEM part contains a non-canonical coefficient.',
		argnames is ['PublicKey', 'DecodedKey']
	]).

	:- private(xwing_encapsulate_derand/4).
	:- mode(xwing_encapsulate_derand(+compound, +list(byte), -list(byte), -list(byte)), zero_or_one).
	:- info(xwing_encapsulate_derand/4, [
		comment is 'Encapsulates using a decoded public key and 64 bytes of caller-supplied randomness.',
		argnames is ['DecodedKey', 'Coins', 'Ciphertext', 'SharedSecret']
	]).

	:- uses(list, [
		append/2, append/3, take/4
	]).

	:- uses(type, [
		check/3
	]).

	xwing_keypair(PrivateKey, PublicKey) :-
		catch(secure_random::bytes(32, Seed), error(resource_error(secure_random), _), resource_error(secure_random)),
		PrivateKey = Seed,
		xwing_public_key(Seed, PublicKey).

	xwing_public_key(PrivateKey, PublicKey) :-
		context(Context),
		check(list(byte, 32), PrivateKey, Context),
		expand_key(PrivateKey, _, PublicM, _, PublicX),
		append(PublicM, PublicX, PublicKey).

	expand_key(Seed, PrivateM, PublicM, PrivateX, PublicX) :-
		shake256(96)::digest(Seed, Expanded),
		take(64, Expanded, SeedM, PrivateX),
		::mlkem768_expand_key(SeedM, PrivateM, PublicM),
		::x25519_public_key(PrivateX, PublicX).

	xwing_encapsulate(PublicKey, Ciphertext, SharedSecret) :-
		context(Context),
		check(list(byte, 1216), PublicKey, Context),
		(	xwing_decode_key(PublicKey, DecodedKey) ->
			catch(secure_random::bytes(64, Coins), error(resource_error(secure_random), _), resource_error(secure_random)),
			xwing_encapsulate_derand(DecodedKey, Coins, Ciphertext, SharedSecret)
		;	domain_error(xwing_public_key, PublicKey)
		).

	xwing_decode_key(PublicKey, key(DecodedM, PublicX)) :-
		take(1184, PublicKey, PublicM, PublicX),
		::mlkem768_decode_key(PublicM, DecodedM).

	% Section 5.4.1. Only the randomized operation is public.
	xwing_encapsulate_derand(key(DecodedM, PublicX), Coins, Ciphertext, SharedSecret) :-
		take(32, Coins, Message, Ephemeral),
		::x25519_shared_secret(Ephemeral, PublicX, SecretX),
		::x25519_public_key(Ephemeral, CipherX),
		::mlkem768_encapsulate_derand(DecodedM, Message, CipherM, SecretM),
		append(CipherM, CipherX, Ciphertext),
		combine(SecretM, SecretX, CipherX, PublicX, SharedSecret).

	xwing_decapsulate(PrivateKey, Ciphertext, SharedSecret) :-
		context(Context),
		check(list(byte, 32), PrivateKey, Context),
		check(list(byte, 1120), Ciphertext, Context),
		take(1088, Ciphertext, CipherM, CipherX),
		expand_key(PrivateKey, PrivateM, _, PrivateX, PublicX),
		::x25519_shared_secret(PrivateX, CipherX, SecretX),
		::mlkem768_decapsulate_expanded(PrivateM, CipherM, SecretM),
		combine(SecretM, SecretX, CipherX, PublicX, SharedSecret).

	combine(SecretM, SecretX, CipherX, PublicX, SharedSecret) :-
		append([SecretM, SecretX, CipherX, PublicX, [0x5c,0x2e,0x2f,0x2f,0x5e,0x5c]], Input),
		sha3_256::digest(Input, SharedSecret).

:- end_category.
