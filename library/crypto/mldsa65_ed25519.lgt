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


:- object(mldsa65_ed25519,
	implements(signature_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Composite ML-DSA-65 and Ed25519 signatures with SHA-512 (RFC 10073). Delegates to the crypto object. Signing is not constant-time.',
		see_also is [crypto, mldsa65, ed25519]
	]).

	:- public(sign/4).
	:- mode(sign(+list(byte), +list(byte), -list(byte), +list(compound)), one_or_error).
	:- info(sign/4, [
		comment is 'Signs with optional context(Bytes) and deterministic(Boolean). Defaults to an empty context and hedged signing using 32 fresh random bytes.',
		argnames is ['PrivateKey', 'Message', 'Signature', 'Options'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 64 with an element ``Byte`` which is a variable' - instantiation_error,
			'``Message`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Options`` is not ground' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'PrivateKey'),
			'``Message`` is neither a partial list nor a list' - type_error(list(byte), 'Message'),
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is not a list' - type_error(list(byte), 'Bytes'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'An element ``Byte`` of ``PrivateKey``, ``Message``, or ``Bytes`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Options`` is a list of compound terms but contains an unsupported or repeated option' - domain_error(mldsa65_options, 'Options'),
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is a list of more than 255 bytes' - domain_error(mldsa65_context, 'Bytes'),
			'An element ``Byte`` of ``PrivateKey``, ``Message``, or ``Bytes`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(verify/4).
	:- mode(verify(+list(byte), +list(byte), +list(byte), +list(compound)), zero_or_one_or_error).
	:- info(verify/4, [
		comment is 'Verifies a signature with optional context(Bytes). Invalid signatures and malformed byte inputs fail. Invalid options raise an error.',
		argnames is ['PublicKey', 'Message', 'Signature', 'Options'],
		exceptions is [
			'``Options`` is not ground' - instantiation_error,
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is not a list' - type_error(list(byte), 'Bytes'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'An element ``Byte`` of the ``Bytes`` list is not an integer' - type_error(integer, 'Byte'),
			'``Options`` is a list of compound terms but contains an unsupported or repeated option' - domain_error(mldsa65_options, 'Options'),
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is a list of more than 255 bytes' - domain_error(mldsa65_context, 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	keypair(PrivateKey, PublicKey) :-
		context(Context),
		catch(crypto::mldsa65_ed25519_keypair(PrivateKey, PublicKey),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	public_key(PrivateKey, PublicKey) :-
		context(Context),
		catch(crypto::mldsa65_ed25519_public_key(PrivateKey, PublicKey),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	sign(PrivateKey, Message, Signature) :-
		context(Context),
		catch(crypto::mldsa65_ed25519_sign(PrivateKey, Message, Signature),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	sign(PrivateKey, Message, Signature, Options) :-
		context(Context),
		catch(crypto::mldsa65_ed25519_sign(PrivateKey, Message, Signature, Options),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	verify(PublicKey, Message, Signature) :-
		crypto::mldsa65_ed25519_verify(PublicKey, Message, Signature).

	verify(PublicKey, Message, Signature, Options) :-
		context(Context),
		catch(crypto::mldsa65_ed25519_verify(PublicKey, Message, Signature, Options),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	private_key_size(64).

	public_key_size(1984).

	signature_size(3373).

:- end_object.
