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


:- protocol(kem_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Protocol for key encapsulation mechanisms (KEMs). Keys, ciphertexts, and shared secrets are byte lists of fixed sizes for each mechanism. Implementations define the key encodings and rejection behavior.'
	]).

	:- public(keypair/2).
	:- mode(keypair(-list(byte), -list(byte)), one_or_error).
	:- info(keypair/2, [
		comment is 'Generates a fresh private decapsulation key and the corresponding public encapsulation key using secure randomness.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'Secure random bytes are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(public_key/2).
	:- mode(public_key(+list(byte), -list(byte)), one_or_error).
	:- info(public_key/2, [
		comment is 'Derives the public encapsulation key from the private key in the representation returned by keypair/2.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of the required length' - type_error(list(byte, 'PrivateKeySize'), 'PrivateKey'),
			'An element ``Byte`` of the ``PrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(encapsulate/3).
	:- mode(encapsulate(+list(byte), -list(byte), -list(byte)), zero_or_one_or_error).
	:- info(encapsulate/3, [
		comment is 'Uses the recipient public key and fresh secure randomness to produce a ciphertext for the recipient and a shared secret for the sender. The mechanism may reject the public key.',
		argnames is ['PublicKey', 'Ciphertext', 'SharedSecret'],
		exceptions is [
			'``PublicKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``PublicKey`` is neither a partial list nor a list of the required length' - type_error(list(byte, 'PublicKeySize'), 'PublicKey'),
			'An element ``Byte`` of the ``PublicKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PublicKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'For ML-KEM-768, ``PublicKey`` contains a non-canonical coefficient' - domain_error(mlkem768_public_key, 'PublicKey'),
			'For X-Wing, the ML-KEM part of ``PublicKey`` contains a non-canonical coefficient' - domain_error(xwing_public_key, 'PublicKey'),
			'Secure random bytes are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(decapsulate/3).
	:- mode(decapsulate(+list(byte), +list(byte), -list(byte)), zero_or_one_or_error).
	:- info(decapsulate/3, [
		comment is 'Recovers the shared secret using the recipient private key and ciphertext. Mechanisms with implicit rejection can return a replacement secret. Success alone does not authenticate the sender or confirm key agreement.',
		argnames is ['PrivateKey', 'Ciphertext', 'SharedSecret'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``Ciphertext`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of the required length' - type_error(list(byte, 'PrivateKeySize'), 'PrivateKey'),
			'``Ciphertext`` is neither a partial list nor a list of the required length' - type_error(list(byte, 'CiphertextSize'), 'Ciphertext'),
			'An element ``Byte`` of ``PrivateKey`` or ``Ciphertext`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of ``PrivateKey`` or ``Ciphertext`` is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(private_key_size/1).
	:- mode(private_key_size(-positive_integer), one).
	:- info(private_key_size/1, [
		comment is 'Returns the size in bytes of the private key representation returned by keypair/2.',
		argnames is ['PrivateKeySize']
	]).

	:- public(public_key_size/1).
	:- mode(public_key_size(-positive_integer), one).
	:- info(public_key_size/1, [
		comment is 'Returns the public encapsulation key size in bytes.',
		argnames is ['PublicKeySize']
	]).

	:- public(ciphertext_size/1).
	:- mode(ciphertext_size(-positive_integer), one).
	:- info(ciphertext_size/1, [
		comment is 'Returns the ciphertext size in bytes.',
		argnames is ['CiphertextSize']
	]).

	:- public(shared_secret_size/1).
	:- mode(shared_secret_size(-positive_integer), one).
	:- info(shared_secret_size/1, [
		comment is 'Returns the shared secret size in bytes.',
		argnames is ['SharedSecretSize']
	]).

:- end_protocol.
