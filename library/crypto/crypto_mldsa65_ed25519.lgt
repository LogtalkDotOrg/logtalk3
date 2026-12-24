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


:- category(crypto_mldsa65_ed25519,
	complements(crypto)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Composite ML-DSA-65 and Ed25519 signatures with SHA-512 (RFC 10073). Requires unbounded integers. This portable implementation is not constant-time.'
	]).

	:- public(mldsa65_ed25519_keypair/2).
	:- mode(mldsa65_ed25519_keypair(-list(byte), -list(byte)), one_or_error).
	:- info(mldsa65_ed25519_keypair/2, [
		comment is 'Generates a fresh 64-byte composite private key and the corresponding 1984-byte public key. Reserve both component keys exclusively for this composite key.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'Required secure random bytes are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(mldsa65_ed25519_public_key/2).
	:- mode(mldsa65_ed25519_public_key(+list(byte), -list(byte)), one_or_error).
	:- info(mldsa65_ed25519_public_key/2, [
		comment is 'Derives the 1984-byte public key from a 64-byte composite private key.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 64 with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'PrivateKey'),
			'An element ``Byte`` of the ``PrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(mldsa65_ed25519_sign/3).
	:- mode(mldsa65_ed25519_sign(+list(byte), +list(byte), -list(byte)), one_or_error).
	:- info(mldsa65_ed25519_sign/3, [
		comment is 'Produces a detached 3373-byte composite signature with an empty context and 32 fresh random bytes.',
		argnames is ['PrivateKey', 'Message', 'Signature'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 64 with an element ``Byte`` which is a variable' - instantiation_error,
			'``Message`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'PrivateKey'),
			'``Message`` is neither a partial list nor a list' - type_error(list(byte), 'Message'),
			'An element ``Byte`` of ``PrivateKey`` or ``Message`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of ``PrivateKey`` or ``Message`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(mldsa65_ed25519_verify/3).
	:- mode(mldsa65_ed25519_verify(+list(byte), +list(byte), +list(byte)), zero_or_one).
	:- info(mldsa65_ed25519_verify/3, [
		comment is 'Verifies both components of a detached composite signature with an empty context. Fails for invalid signatures or malformed inputs.',
		argnames is ['PublicKey', 'Message', 'Signature']
	]).

	:- public(mldsa65_ed25519_sign/4).
	:- mode(mldsa65_ed25519_sign(+list(byte), +list(byte), -list(byte), +list(compound)), one_or_error).
	:- info(mldsa65_ed25519_sign/4, [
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

	:- public(mldsa65_ed25519_verify/4).
	:- mode(mldsa65_ed25519_verify(+list(byte), +list(byte), +list(byte), +list(compound)), zero_or_one_or_error).
	:- info(mldsa65_ed25519_verify/4, [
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

	:- uses(list, [
		append/2, append/3, take/4
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	% RFC 10073 sections 3.1 and 4. Generate both seeds together from
	% the operating system. Never use the standalone Ed25519 fallback.
	mldsa65_ed25519_keypair(PrivateKey, PublicKey) :-
		catch(secure_random::bytes(64, Seeds), error(resource_error(secure_random), _), resource_error(secure_random)),
		PrivateKey = Seeds,
		mldsa65_ed25519_public_key(Seeds, PublicKey).

	mldsa65_ed25519_public_key(PrivateKey, PublicKey) :-
		context(Context),
		check(list(byte, 64), PrivateKey, Context),
		take(32, PrivateKey, MLSeed, EdSeed),
		::mldsa65_public_key(MLSeed, MLPublic),
		::ed25519_public_key(EdSeed, EdPublic),
		append(MLPublic, EdPublic, PublicKey).

	mldsa65_ed25519_sign(PrivateKey, Message, Signature) :-
		context(Context),
		sign(PrivateKey, Message, Signature, [], Context).

	mldsa65_ed25519_sign(PrivateKey, Message, Signature, Options) :-
		context(Context),
		sign(PrivateKey, Message, Signature, Options, Context).

	sign(PrivateKey, Message, Signature, Options, Context) :-
		check(list(byte, 64), PrivateKey, Context),
		check(list(byte), Message, Context),
		::mldsa65_options(Options, sign, EncodedContext, Deterministic, Context),
		take(32, PrivateKey, MLSeed, EdSeed),
		representative(Message, EncodedContext, Label, Representative),
		catch(::mldsa65_sign(MLSeed, Representative, MLSignature, [context(Label), deterministic(Deterministic)]),
			error(Error, logtalk(_, _)), throw(error(Error, Context))),
		::ed25519_sign(EdSeed, Representative, EdSignature),
		append(MLSignature, EdSignature, Signature).

	mldsa65_ed25519_verify(PublicKey, Message, Signature) :-
		mldsa65_ed25519_verify(PublicKey, Message, Signature, []).

	mldsa65_ed25519_verify(PublicKey, Message, Signature, Options) :-
		context(Context),
		::mldsa65_options(Options, verify, EncodedContext, _, Context),
		valid(list(byte, 1984), PublicKey),
		valid(list(byte, 3373), Signature),
		valid(list(byte), Message),
		take(1952, PublicKey, MLPublic, EdPublic),
		take(3309, Signature, MLSignature, EdSignature),
		representative(Message, EncodedContext, Label, Representative),
		::mldsa65_verify(MLPublic, Representative, MLSignature, [context(Label)]),
		::ed25519_verify(EdPublic, Representative, EdSignature).

	% RFC 10073 sections 2.2, 3.2 and 3.3. The length-prefixed
	% application context belongs in the shared message representative.
	% The context passed to pure ML-DSA is always the algorithm label.
	representative(Message, EncodedContext, Label, Representative) :-
		atom_codes('CompositeAlgorithmSignatures2025', Prefix),
		atom_codes('COMPSIG-MLDSA65-Ed25519-SHA512', Label),
		sha512::digest(Message, Digest),
		append([Prefix, Label, EncodedContext, Digest], Representative).

:- end_category.
