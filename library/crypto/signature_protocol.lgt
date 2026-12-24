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


:- protocol(signature_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Protocol for digital signature schemes with fixed-size keys and detached signatures. Keys, messages, and signatures are byte lists. Each scheme defines its key encodings and randomness requirements.'
	]).

	:- public(keypair/2).
	:- mode(keypair(-list(byte), -list(byte)), one_or_error).
	:- info(keypair/2, [
		comment is 'Generates a fresh private signing key and the corresponding public verification key.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'The scheme requires secure random bytes for key generation and they are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(public_key/2).
	:- mode(public_key(+list(byte), -list(byte)), one_or_error).
	:- info(public_key/2, [
		comment is 'Derives the public verification key from the private key in the representation returned by keypair/2.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of the required length' - type_error(list(byte, 'PrivateKeySize'), 'PrivateKey'),
			'An element ``Byte`` of the ``PrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(sign/3).
	:- mode(sign(+list(byte), +list(byte), -list(byte)), one_or_error).
	:- info(sign/3, [
		comment is 'Produces a detached signature of Message using PrivateKey.',
		argnames is ['PrivateKey', 'Message', 'Signature'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``Message`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of the required length' - type_error(list(byte, 'PrivateKeySize'), 'PrivateKey'),
			'``Message`` is neither a partial list nor a list' - type_error(list(byte), 'Message'),
			'An element ``Byte`` of ``PrivateKey`` or ``Message`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of ``PrivateKey`` or ``Message`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'The scheme requires secure random bytes for signing and they are unavailable' - resource_error(secure_random),
			'For ML-DSA-65 or composite ML-DSA-65 and Ed25519, the ML-DSA-65 mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(verify/3).
	:- mode(verify(+list(byte), +list(byte), +list(byte)), zero_or_one).
	:- info(verify/3, [
		comment is 'Succeeds if Signature verifies for Message under PublicKey. Fails for invalid signatures or malformed inputs.',
		argnames is ['PublicKey', 'Message', 'Signature']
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
		comment is 'Returns the public verification key size in bytes.',
		argnames is ['PublicKeySize']
	]).

	:- public(signature_size/1).
	:- mode(signature_size(-positive_integer), one).
	:- info(signature_size/1, [
		comment is 'Returns the detached signature size in bytes.',
		argnames is ['SignatureSize']
	]).

:- end_protocol.
