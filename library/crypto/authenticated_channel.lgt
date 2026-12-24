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


:- category(authenticated_channel,
	complements(crypto)).

	:- info([
		version is 1:7:3,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Ephemeral X25519 or X-Wing channels authenticated by Ed25519 or composite ML-DSA-65 and Ed25519 signatures with directional XChaCha20-Poly1305 keys, strict counters, and per-message symmetric key ratcheting. Version 3 supports pinned keys and mutual X.509 authentication.',
		see_also is [authenticated_channel_binary, crypto_x509, crypto_x509_validation, crypto_x509_crl]
	]).

	:- public(authenticated_channel_initiate/4).
	:- mode(authenticated_channel_initiate(+list(byte), +list(byte), -compound, -compound), one_or_error).
	:- info(authenticated_channel_initiate/4, [
		comment is 'Creates a signed ephemeral-key Offer and PendingState for an initiator using IdentitySeed and the pinned ResponderIdentityPublicKey.',
		argnames is ['IdentitySeed', 'ResponderIdentityPublicKey', 'Offer', 'PendingState'],
		exceptions is [
			'``IdentitySeed`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``IdentitySeed`` is neither a variable nor a list of 32 bytes' - type_error(list(byte, 32), 'IdentitySeed'),
			'``IdentitySeed`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``IdentitySeed`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'``ResponderIdentityPublicKey`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``ResponderIdentityPublicKey`` is neither a variable nor a list of 32 bytes' - type_error(list(byte, 32), 'ResponderIdentityPublicKey'),
			'``ResponderIdentityPublicKey`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``ResponderIdentityPublicKey`` contains an integer outside the byte range' - domain_error(byte, 'Byte')
		]
	]).

	:- public(authenticated_channel_accept/5).
	:- mode(authenticated_channel_accept(+list(byte), +list(byte), +compound, -compound, -compound), zero_or_one_or_error).
	:- info(authenticated_channel_accept/5, [
		comment is 'Verifies Offer against the pinned InitiatorIdentityPublicKey, creates a signed Response, and returns the responder Channel state.',
		argnames is ['IdentitySeed', 'InitiatorIdentityPublicKey', 'Offer', 'Response', 'Channel'],
		exceptions is [
			'``IdentitySeed`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``IdentitySeed`` is neither a variable nor a list of 32 bytes' - type_error(list(byte, 32), 'IdentitySeed'),
			'``IdentitySeed`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``IdentitySeed`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'``InitiatorIdentityPublicKey`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``InitiatorIdentityPublicKey`` is neither a variable nor a list of 32 bytes' - type_error(list(byte, 32), 'InitiatorIdentityPublicKey'),
			'``InitiatorIdentityPublicKey`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``InitiatorIdentityPublicKey`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'``Offer`` is not ground' - instantiation_error,
			'``Offer`` is ground but not a compound term' - type_error(compound, 'Offer'),
			'``Offer`` is not a valid authenticated channel offer term' - domain_error(authenticated_channel_offer, 'Offer'),
			'``Offer`` contains a key field which is not a list of 32 bytes' - type_error(list(byte, 32), 'Bytes'),
			'``Offer`` contains a signature field which is not a list of 64 bytes' - type_error(list(byte, 64), 'Signature'),
			'``Offer`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``Offer`` contains an integer outside the byte range' - domain_error(byte, 'Byte')
		]
	]).

	:- public(authenticated_channel_initiate/5).
	:- mode(authenticated_channel_initiate(+list(byte), +list(byte), -compound, -compound, +list(compound)), one_or_error).
	:- info(authenticated_channel_initiate/5, [
		comment is 'Creates a signed offer and a private single-use pending state. Use [] for version 1, [kem(xwing)] for version 2 or [kem(xwing), signature(mldsa65_ed25519)] for version 3.',
		argnames is ['IdentityPrivateKey', 'ResponderIdentityPublicKey', 'Offer', 'PendingState', 'Options'],
		exceptions is [
			'``Options`` is not ground' - instantiation_error,
			'``IdentityPrivateKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``ResponderIdentityPublicKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'For version 1 or 2, ``IdentityPrivateKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'IdentityPrivateKey'),
			'For version 1 or 2, ``ResponderIdentityPublicKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'ResponderIdentityPublicKey'),
			'For version 3, ``IdentityPrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'IdentityPrivateKey'),
			'For version 3, ``ResponderIdentityPublicKey`` is neither a partial list nor a list of length 1984' - type_error(list(byte, 1984), 'ResponderIdentityPublicKey'),
			'An element ``Byte`` of ``IdentityPrivateKey`` or ``ResponderIdentityPublicKey`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Options`` is a list of compound terms but contains an unsupported combination or a duplicate option' - domain_error(authenticated_channel_options, 'Options'),
			'An element ``Byte`` of ``IdentityPrivateKey`` or ``ResponderIdentityPublicKey`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Secure random bytes are unavailable for version 2 or 3' - resource_error(secure_random),
			'The version 3 signing attempt limit was reached' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(authenticated_channel_accept/6).
	:- mode(authenticated_channel_accept(+list(byte), +list(byte), +compound, -compound, -compound, +list(compound)), zero_or_one_or_error).
	:- info(authenticated_channel_accept/6, [
		comment is 'Checks the signed offer against the pinned identity and locally required suite. Pass [kem(xwing), signature(mldsa65_ed25519)] for version 3. In versions 2 and 3 the responder must decrypt the first initiator message before sending.',
		argnames is ['IdentityPrivateKey', 'InitiatorIdentityPublicKey', 'Offer', 'Response', 'Channel', 'Options'],
		exceptions is [
			'``Options`` is not ground' - instantiation_error,
			'``IdentityPrivateKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``InitiatorIdentityPublicKey`` is a partial list or a list of the required length with an element ``Byte`` which is a variable' - instantiation_error,
			'``Offer`` is not ground' - instantiation_error,
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'For version 1 or 2, ``IdentityPrivateKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'IdentityPrivateKey'),
			'For version 1 or 2, ``InitiatorIdentityPublicKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'InitiatorIdentityPublicKey'),
			'The version 1 or 2 identity key or version 1 ephemeral key in ``Offer`` is not a list of length 32' - type_error(list(byte, 32), 'Key'),
			'For version 3, ``IdentityPrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'IdentityPrivateKey'),
			'For version 3, ``InitiatorIdentityPublicKey`` is neither a partial list nor a list of length 1984' - type_error(list(byte, 1984), 'InitiatorIdentityPublicKey'),
			'The version 3 identity key in ``Offer`` is not a list of length 1984' - type_error(list(byte, 1984), 'Key'),
			'An element ``Byte`` of a key or signature list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Offer`` is ground but not a compound term' - type_error(compound, 'Offer'),
			'The version 1 or 2 signature in ``Offer`` is not a list of length 64' - type_error(list(byte, 64), 'Signature'),
			'The version 3 signature in ``Offer`` is not a list of length 3373' - type_error(list(byte, 3373), 'Signature'),
			'The X-Wing public key in ``Offer`` is not a list of length 1216' - type_error(list(byte, 1216), 'PublicKey'),
			'``Options`` is a list of compound terms but contains an unsupported combination or a duplicate option' - domain_error(authenticated_channel_options, 'Options'),
			'An element ``Byte`` of a key or signature list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Offer`` is a compound term but has the wrong format, version or suite' - domain_error(authenticated_channel_offer, 'Offer'),
			'The X-Wing public key in ``Offer`` has a non-canonical ML-KEM coefficient' - domain_error(xwing_public_key, 'PublicKey'),
			'Secure random bytes are unavailable for version 2 or 3' - resource_error(secure_random),
			'The version 3 signing attempt limit was reached' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(authenticated_channel_initiate_x509/6).
	:- mode(authenticated_channel_initiate_x509(@list(byte), @list(compound), @list(compound), @compound, -compound, -compound), zero_or_one_or_error).
	:- info(authenticated_channel_initiate_x509/6, [
		comment is 'Creates an X.509 authenticated version 3 offer and single-use pending state. Checks the responder path and expected peer name before signing. InitiatorPath must start with the local composite certificate. Fails if authentication or the local key check fails.',
		argnames is ['IdentityPrivateKey', 'InitiatorPath', 'ResponderPath', 'Peer', 'Offer', 'PendingState'],
		see_also is [authenticated_channel_accept_x509/6, authenticated_channel_finalize/3],
		remarks is [
			'Trust policy' - 'Supply ``peer(Name, TrustAnchors, Time)`` locally. Use ``dns_name(NameAtom)`` or ``ip_address(AddressAtom)`` for the expected identity, trusted CA certificates for the anchors, and an explicit X.509 UTC time. Times accept atoms or character code lists. Paths are leaf first and exclude the trust anchor.',
			'Revocation' - 'Use ``peer(Name, TrustAnchors, Time, crls(CRLs))`` to require current, verified CRLs for the responder leaf and all intermediates. Fails if coverage is missing or a certificate is revoked. The three-argument form skips revocation checks.',
			'Leaf credentials' - 'Requires ML-DSA-65 with Ed25519, digital signature usage, and an explicit server_auth purpose for the peer.'
		],
		exceptions is [
			'``IdentityPrivateKey`` is a partial list or a list of length 64 with an element ``Byte`` which is a variable' - instantiation_error,
			'``InitiatorPath`` is not ground' - instantiation_error,
			'``ResponderPath`` is not ground' - instantiation_error,
			'``Peer`` is not ground' - instantiation_error,
			'``IdentityPrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'IdentityPrivateKey'),
			'``InitiatorPath`` is ground but not a list' - type_error(list(compound), 'InitiatorPath'),
			'``ResponderPath`` is ground but not a list' - type_error(list(compound), 'ResponderPath'),
			'``Peer`` is ground but not a compound term' - type_error(compound, 'Peer'),
			'``TrustAnchors`` in ``Peer`` is not a list' - type_error(list(compound), 'TrustAnchors'),
			'An element ``Certificate`` of ``InitiatorPath``, ``ResponderPath``, or ``TrustAnchors`` is not a compound term' - type_error(compound, 'Certificate'),
			'``CRLs`` in ``Peer`` is not a list' - type_error(list(compound), 'CRLs'),
			'An element ``CRL`` of ``CRLs`` is not a compound term' - type_error(compound, 'CRL'),
			'``Time`` in ``Peer`` is not a compound term' - type_error(compound, 'Time'),
			'An element ``Byte`` of ``IdentityPrivateKey`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Peer`` is a ground compound term other than ``peer(Name, TrustAnchors, Time)`` or ``peer(Name, TrustAnchors, Time, crls(CRLs))``' - domain_error(authenticated_channel_peer, 'Peer'),
			'``Name`` in ``Peer`` is not a supported reference identity' - domain_error(authenticated_channel_peer_name, 'Name'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time'),
			'An element ``Byte`` of ``IdentityPrivateKey`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Secure random bytes are unavailable' - resource_error(secure_random),
			'The signing attempt limit was reached' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(authenticated_channel_accept_x509/6).
	:- mode(authenticated_channel_accept_x509(@list(byte), @compound, @compound, @compound, -compound, -compound), zero_or_one_or_error).
	:- info(authenticated_channel_accept_x509/6, [
		comment is 'Checks the initiator path, expected peer name, and version 3 offer before encapsulating. Requires a local composite private key matching ResponderCertificate. The responder must receive the first confirmed initiator record before sending.',
		argnames is ['IdentityPrivateKey', 'ResponderCertificate', 'Peer', 'Offer', 'Response', 'Channel'],
		see_also is [authenticated_channel_initiate_x509/6, authenticated_channel_finalize/3],
		remarks is [
			'Trust policy' - 'Supply ``peer(Name, TrustAnchors, Time)`` locally. Use ``dns_name(NameAtom)`` or ``ip_address(AddressAtom)`` for the expected identity, trusted CA certificates for the anchors, and an explicit X.509 UTC time. Times accept atoms or character code lists. Paths are leaf first and exclude the trust anchor.',
			'Revocation' - 'Use ``peer(Name, TrustAnchors, Time, crls(CRLs))`` to require current, verified CRLs for the initiator leaf and all intermediates. Fails if coverage is missing or a certificate is revoked. The three-argument form skips revocation checks.',
			'Leaf credentials' - 'Requires ML-DSA-65 with Ed25519, digital signature usage, and an explicit client_auth purpose for the peer.'
		],
		exceptions is [
			'``IdentityPrivateKey`` is a partial list or a list of length 64 with an element ``Byte`` which is a variable' - instantiation_error,
			'``ResponderCertificate`` is not ground' - instantiation_error,
			'``Peer`` is not ground' - instantiation_error,
			'``Offer`` is not ground' - instantiation_error,
			'``IdentityPrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'IdentityPrivateKey'),
			'``ResponderCertificate`` is ground but not a compound term' - type_error(compound, 'ResponderCertificate'),
			'``Peer`` is ground but not a compound term' - type_error(compound, 'Peer'),
			'``Offer`` is ground but not a compound term' - type_error(compound, 'Offer'),
			'``TrustAnchors`` in ``Peer`` is not a list' - type_error(list(compound), 'TrustAnchors'),
			'An element ``Certificate`` of ``TrustAnchors`` is not a compound term' - type_error(compound, 'Certificate'),
			'``CRLs`` in ``Peer`` is not a list' - type_error(list(compound), 'CRLs'),
			'An element ``CRL`` of ``CRLs`` is not a compound term' - type_error(compound, 'CRL'),
			'``Time`` in ``Peer`` is not a compound term' - type_error(compound, 'Time'),
			'The X-Wing public key in ``Offer`` is not a list of length 1216' - type_error(list(byte, 1216), 'PublicKey'),
			'The composite signature in ``Offer`` is not a list of length 3373' - type_error(list(byte, 3373), 'Signature'),
			'An element ``Byte`` of ``IdentityPrivateKey`` or a key or signature in ``Offer`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Peer`` is a ground compound term other than ``peer(Name, TrustAnchors, Time)`` or ``peer(Name, TrustAnchors, Time, crls(CRLs))``' - domain_error(authenticated_channel_peer, 'Peer'),
			'``Name`` in ``Peer`` is not a supported reference identity' - domain_error(authenticated_channel_peer_name, 'Name'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time'),
			'``Offer`` is a ground compound term with the wrong format, version, or suite' - domain_error(authenticated_channel_offer, 'Offer'),
			'The X-Wing public key in ``Offer`` has a non-canonical ML-KEM coefficient' - domain_error(xwing_public_key, 'PublicKey'),
			'An element ``Byte`` of ``IdentityPrivateKey`` or a key or signature in ``Offer`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Secure random bytes are unavailable' - resource_error(secure_random),
			'The signing attempt limit was reached' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(authenticated_channel_finalize/3).
	:- mode(authenticated_channel_finalize(+compound, +compound, -compound), zero_or_one_or_error).
	:- info(authenticated_channel_finalize/3, [
		comment is 'Verifies the response against the pending version, suite and authenticated identity. In X.509 mode the transcript binds both leaf certificates. Versions 2 and 3 also verify responder key confirmation. Discard PendingState after one handshake.',
		argnames is ['PendingState', 'Response', 'Channel'],
		exceptions is [
			'``PendingState`` is not ground' - instantiation_error,
			'``Response`` is not ground' - instantiation_error,
			'``PendingState`` is neither a variable nor a compound term' - type_error(compound, 'PendingState'),
			'``PendingState`` contains a key field which is not a list of 32 bytes' - type_error(list(byte, 32), 'Bytes'),
			'``PendingState`` contains a signature field which is not a list of 64 bytes' - type_error(list(byte, 64), 'Signature'),
			'``PendingState`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``Response`` is ground but not a compound term' - type_error(compound, 'Response'),
			'A version 3 identity public key is not a list of 1984 bytes' - type_error(list(byte, 1984), 'Key'),
			'A version 3 signature is not a list of 3373 bytes' - type_error(list(byte, 3373), 'Signature'),
			'The version 2 or 3 encapsulation key is not a list of 1216 bytes' - type_error(list(byte, 1216), 'PublicKey'),
			'The version 2 or 3 ciphertext is not a list of 1120 bytes' - type_error(list(byte, 1120), 'Ciphertext'),
			'``Response`` contains a key or confirmation tag which is not a list of 32 bytes' - type_error(list(byte, 32), 'Bytes'),
			'``Response`` contains a signature field which is not a list of 64 bytes' - type_error(list(byte, 64), 'Signature'),
			'``Response`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``PendingState`` is not a valid authenticated channel pending-state term' - domain_error(authenticated_channel_pending_state, 'PendingState'),
			'``PendingState`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'``Response`` is not a valid authenticated channel response term' - domain_error(authenticated_channel_response, 'Response'),
			'``Response`` contains an integer outside the byte range' - domain_error(byte, 'Byte')
		]
	]).

	:- public(authenticated_channel_encrypt/5).
	:- mode(authenticated_channel_encrypt(+compound, +list(byte), +list(byte), -compound, -compound), one_or_error).
	:- info(authenticated_channel_encrypt/5, [
		comment is 'Encrypts and authenticates Plaintext and returns Message and the replacement Channel state. In versions 2 and 3 the first initiator message carries key confirmation. The caller must discard the input state.',
		argnames is ['Channel0', 'AAD', 'Plaintext', 'Message', 'Channel'],
		exceptions is [
			'``Channel0`` is not ground' - instantiation_error,
			'``AAD`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Plaintext`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Channel0`` is neither a variable nor a compound term' - type_error(compound, 'Channel0'),
			'A hash, key, or initial confirmation tag in ``Channel0`` is not a list of length 32' - type_error(list(byte, 32), 'Bytes'),
			'``Channel0`` contains a nonce-prefix field which is not a list of 16 bytes' - type_error(list(byte, 16), 'Bytes'),
			'``Channel0`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``Channel0`` contains a counter which is not an integer' - type_error(integer, 'Counter'),
			'``AAD`` is neither a partial list nor a list' - type_error(list(byte), 'AAD'),
			'``AAD`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``Plaintext`` is neither a partial list nor a list' - type_error(list(byte), 'Plaintext'),
			'``Plaintext`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``Channel0`` is not a valid authenticated channel state term' - domain_error(authenticated_channel_state, 'Channel0'),
			'``Channel0`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'``Channel0`` contains a negative counter' - domain_error(non_negative_integer, 'Counter'),
			'``AAD`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'``Plaintext`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'The version 2 or 3 responder has not received key confirmation' - permission_error(send, unconfirmed_channel, responder),
			'``Channel0`` send counter is exhausted' - resource_error(authenticated_channel_counter)
		]
	]).

	:- public(authenticated_channel_decrypt/5).
	:- mode(authenticated_channel_decrypt(+compound, +list(byte), +compound, -list(byte), -compound), zero_or_one_or_error).
	:- info(authenticated_channel_decrypt/5, [
		comment is 'Authenticates and decrypts the next strictly ordered Message and returns Plaintext and the replacement Channel state. In versions 2 and 3 the confirmation field must be empty or contain 32 bytes. The responder checks initiator key confirmation on the first message. Fails if a well-formed confirmation field does not match the channel state. The caller must discard the input state.',
		argnames is ['Channel0', 'AAD', 'Message', 'Plaintext', 'Channel'],
		exceptions is [
			'``Channel0`` is not ground' - instantiation_error,
			'``AAD`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Message`` is not ground' - instantiation_error,
			'``Channel0`` is neither a variable nor a compound term' - type_error(compound, 'Channel0'),
			'A hash, key, or initial confirmation tag in ``Channel0`` is not a list of length 32' - type_error(list(byte, 32), 'Bytes'),
			'``Channel0`` contains a nonce-prefix field which is not a list of 16 bytes' - type_error(list(byte, 16), 'Bytes'),
			'``Channel0`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``Channel0`` contains a counter which is not an integer' - type_error(integer, 'Counter'),
			'``AAD`` is neither a partial list nor a list' - type_error(list(byte), 'AAD'),
			'``AAD`` contains a non-integer byte' - type_error(integer, 'Byte'),
			'``Message`` is neither a variable nor a compound term' - type_error(compound, 'Message'),
			'``Message`` counter is not an integer' - type_error(integer, 'Counter'),
			'The confirmation field ``Confirmation`` in a version 2 or 3 ``Message`` is neither the empty list nor a list of length 32' - type_error(list(byte, 32), 'Confirmation'),
			'``Message`` ciphertext and tag is not a list of bytes' - type_error(list(byte), 'CiphertextAndTag'),
			'An element ``Byte`` of the confirmation field, ciphertext, or authentication tag in ``Message`` is not an integer' - type_error(integer, 'Byte'),
			'``Channel0`` is not a valid authenticated channel state term' - domain_error(authenticated_channel_state, 'Channel0'),
			'``Channel0`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'``Channel0`` contains a negative counter' - domain_error(non_negative_integer, 'Counter'),
			'``AAD`` contains an integer outside the byte range' - domain_error(byte, 'Byte'),
			'``Message`` is not a valid authenticated channel message term' - domain_error(authenticated_channel_message, 'Message'),
			'``Message`` counter is negative' - domain_error(non_negative_integer, 'Counter'),
			'An element ``Byte`` of the confirmation field, ciphertext, or authentication tag in ``Message`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Message`` ciphertext and tag is shorter than 16 bytes' - domain_error(minimum_byte_length(16), 'CiphertextAndTag'),
			'``Channel0`` receive counter is exhausted' - resource_error(authenticated_channel_counter)
		]
	]).

	:- uses(list, [
		append/2, append/3, length/2, take/4, memberchk/2
	]).

	:- uses(sha256, [
		digest/2
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	% Only locally selected suites can dispatch messages to algorithm
	% objects. Reject partial, duplicate and unsupported combinations.
	channel_options(Options, Version, Context) :-
		check(ground(list(compound)), Options, Context),
		(	selected_version(Options, Version) ->
			true
		;	throw(error(domain_error(authenticated_channel_options, Options), Context))
		).

	selected_version([], 1).
	selected_version([kem(xwing)], 2).
	selected_version([kem(xwing), signature(mldsa65_ed25519)], 3).
	selected_version([signature(mldsa65_ed25519), kem(xwing)], 3).

	hybrid_suite(2, xwing, ed25519, Label) :-
		atom_codes('logtalk-crypto-authenticated-channel-v2-xwing', Label).
	hybrid_suite(3, xwing, mldsa65_ed25519, Label) :-
		atom_codes('logtalk-crypto-authenticated-channel-v3-xwing-mldsa65_ed25519', Label).
	hybrid_suite(x509(IHash, RHash), xwing, mldsa65_ed25519, Label) :-
		hybrid_suite(3, xwing, mldsa65_ed25519, Base),
		atom_codes('-x509', Suffix),
		append([Base, Suffix, IHash, RHash], Label).

	authenticated_channel_initiate(PrivateKey, Responder, Offer, Pending, Options) :-
		context(Context),
		channel_options(Options, Version, Context),
		(	Version == 1 ->
			initiate_v1(PrivateKey, Responder, Offer, Pending, Context)
		;	initiate_hybrid(Version, PrivateKey, Responder, Offer, Pending, Context)
		).

	authenticated_channel_accept(PrivateKey, Initiator, Offer, Response, Channel, Options) :-
		context(Context),
		channel_options(Options, Version, Context),
		(	Version == 1 ->
			accept_v1(PrivateKey, Initiator, Offer, Response, Channel, Context)
		;	accept_hybrid(Version, PrivateKey, Initiator, Offer, Response, Channel, Context)
		).

	% Version 3 with certificate authentication. The initiator must know
	% the responder certificate before signing the first flight. Only the
	% initiator path travels in the offer. Trust inputs are always local.
	authenticated_channel_initiate_x509(IdentityKey, InitiatorPath, ResponderPath, Peer, Offer, Pending) :-
		context(Context),
		check(list(byte, 64), IdentityKey, Context),
		check(ground(list(compound)), InitiatorPath, Context),
		check(ground(list(compound)), ResponderPath, Context),
		check_peer(Peer, Policy, Time, Context),
		InitiatorPath = [Local| _],
		peer_certificate(ResponderPath, Policy, Time, server_auth, Responder, RHash),
		local_certificate(Local, IdentityKey, Time, client_auth, Initiator, Context),
		Initiator \== Responder,
		encode_path(InitiatorPath, Path),
		Path = [DER| _],
		digest(DER, IHash),
		create_hybrid_offer(x509(IHash, RHash), IdentityKey, Initiator, Responder, PublicKey, Signature, Pending, Context),
		Offer = authenticated_channel_offer(3, xwing, mldsa65_ed25519, x509, Path, PublicKey, Signature).

	authenticated_channel_accept_x509(IdentityKey, Local, Peer, Offer, Response, Channel) :-
		context(Context),
		check(list(byte, 64), IdentityKey, Context),
		check(ground(compound), Local, Context),
		check_peer(Peer, Policy, Time, Context),
		check(ground(compound), Offer, Context),
		(	Offer = authenticated_channel_offer(3, xwing, mldsa65_ed25519, x509, Path, PublicKey, Signature) ->
			check(list(byte, 1216), PublicKey, Context),
			check(list(byte, 3373), Signature, Context)
		;	throw(error(domain_error(authenticated_channel_offer, Offer), Context))
		),
		decode_path(Path, InitiatorPath),
		peer_certificate(InitiatorPath, Policy, Time, client_auth, Initiator, IHash),
		local_certificate(Local, IdentityKey, Time, server_auth, Responder, Context),
		Initiator \== Responder,
		x509::generate(Local, DER),
		digest(DER, RHash),
		respond_hybrid(x509(IHash, RHash), IdentityKey, Initiator, Responder, PublicKey, Signature, Response, Channel, Context).

	check_peer(Peer, policy(Name, Anchors, CRLs), Time, Context) :-
		check(ground(compound), Peer, Context),
		(	Peer = peer(Reference, Anchors, Time) ->
			CRLs = none
		;	Peer = peer(Reference, Anchors, Time, crls(CRLs)) ->
			check(list(compound), CRLs, Context)
		;	throw(error(domain_error(authenticated_channel_peer, Peer), Context))
		),
		check(list(compound), Anchors, Context),
		(	::x509_reference_name(Reference, Name) ->
			::check_x509_time(Time, Context)
		;	throw(error(domain_error(authenticated_channel_peer_name, Reference), Context))
		).

	encode_path([], []).
	encode_path([Certificate| Certificates], [DER| Path]) :-
		catch(x509::generate(Certificate, DER), error(domain_error(x509_certificate, _), _), fail),
		encode_path(Certificates, Path).

	decode_path([], []).
	decode_path([DER| Path], [Certificate| Certificates]) :-
		valid(list(byte), DER),
		catch(x509::parse(DER, Certificate), error(domain_error(x509_byte_sequence, _), _), fail),
		decode_path(Path, Certificates).

	peer_certificate(Path, policy(Name, Anchors, CRLs), Time, Role, Key, Hash) :-
		Path = [Leaf| _],
		::x509_check_path(Path, ordered, Anchors, Time, requirements(digital_signature, Role, CRLs, Name)),
		% Require the specific role even if anyExtendedKeyUsage is set.
		x509::extended_key_usage(Leaf, Purposes),
		memberchk(Role, Purposes),
		::x509_public_key(Leaf, mldsa65_ed25519, Key),
		x509::generate(Leaf, DER),
		digest(DER, Hash).

	% Only the other side can decide whether to trust our issuer.
	local_certificate(Leaf, PrivateKey, Time, Role, Key, Context) :-
		::x509_public_key(Leaf, mldsa65_ed25519, Key),
		catch(
			(	x509::valid_at(Leaf, Time),
				x509::key_usage(Leaf, Usages),
				memberchk(digital_signature, Usages),
				x509::extended_key_usage(Leaf, Purposes),
				memberchk(Role, Purposes)
			),
			error(domain_error(Domain, Value), _),
			(	Domain == x509_extension -> fail
			;	throw(error(domain_error(Domain, Value), Context))
			)
		),
		mldsa65_ed25519::public_key(PrivateKey, Actual),
		Actual == Key.

	authenticated_channel_finalize(Pending, Response, Channel) :-
		context(Context),
		check(ground(compound), Pending, Context),
		(	hybrid_pending(Version, Pending, Initiator, Responder, PrivateKey, PublicKey, OfferSignature) ->
			finalize_hybrid(Version, Initiator, Responder, PrivateKey, PublicKey, OfferSignature, Response, Channel, Context)
		;	finalize_v1(Pending, Response, Channel, Context)
		).

	% Only version 3 has an explicit signature algorithm field. Match
	% the entire header before processing a received key or signature.
	hybrid_offer(2, authenticated_channel_offer(2, xwing, I, P, SI), I, P, SI).
	hybrid_offer(3, authenticated_channel_offer(3, xwing, mldsa65_ed25519, I, P, SI), I, P, SI).

	hybrid_pending(2, authenticated_channel_pending(2, xwing, I, R, K, P, SI), I, R, K, P, SI).
	hybrid_pending(3, authenticated_channel_pending(3, xwing, mldsa65_ed25519, I, R, K, P, SI), I, R, K, P, SI).
	hybrid_pending(x509(IHash, RHash), authenticated_channel_pending(3, xwing, mldsa65_ed25519, x509(IHash, RHash), I, R, K, P, SI), I, R, K, P, SI) :-
		valid(list(byte, 32), IHash),
		valid(list(byte, 32), RHash).

	hybrid_response(2, authenticated_channel_response(2, xwing, R, C, SR, Tag), R, C, SR, Tag).
	hybrid_response(3, authenticated_channel_response(3, xwing, mldsa65_ed25519, R, C, SR, Tag), R, C, SR, Tag).
	hybrid_response(x509(_, _), authenticated_channel_response(3, xwing, mldsa65_ed25519, x509, R, C, SR, Tag), R, C, SR, Tag).

	% The handshake has already bound the authentication mode and both
	% leaf certificates into the transcript and directional keys.
	record_version(2, 2).
	record_version(3, 3).
	record_version(x509(_, _), 3).

	check_identities(Scheme, PrivateKey, Peer, Context) :-
		Scheme::private_key_size(PrivateSize),
		Scheme::public_key_size(PublicSize),
		check(list(byte, PrivateSize), PrivateKey, Context),
		check(list(byte, PublicSize), Peer, Context).

	initiate_hybrid(Version, IdentityKey, Responder, Offer, Pending, Context) :-
		hybrid_suite(Version, _, Scheme, _),
		check_identities(Scheme, IdentityKey, Responder, Context),
		Scheme::public_key(IdentityKey, Initiator),
		create_hybrid_offer(Version, IdentityKey, Initiator, Responder, PublicKey, Signature, Pending, Context),
		hybrid_offer(Version, Offer, Initiator, PublicKey, Signature).

	create_hybrid_offer(Version, IdentityKey, Initiator, Responder, PublicKey, Signature, Pending, Context) :-
		hybrid_suite(Version, KEM, Scheme, Label),
		catch(
			(	KEM::keypair(PrivateKey, PublicKey),
				offer_signed_bytes(Label, Initiator, Responder, PublicKey, Signed),
				Scheme::sign(IdentityKey, Signed, Signature)
			),
			error(Error, logtalk(_, _)),
			throw(error(Error, Context))
		),
		hybrid_pending(Version, Pending, Initiator, Responder, PrivateKey, PublicKey, Signature).

	accept_hybrid(Version, IdentityKey, Initiator, Offer, Response, Channel, Context) :-
		hybrid_suite(Version, KEM, Scheme, _),
		check_identities(Scheme, IdentityKey, Initiator, Context),
		check(ground(compound), Offer, Context),
		(	hybrid_offer(Version, Offer, Identity, PublicKey, OfferSignature) ->
			Scheme::public_key_size(IdentitySize),
			Scheme::signature_size(SignatureSize),
			KEM::public_key_size(Size),
			check(list(byte, IdentitySize), Identity, Context),
			check(list(byte, Size), PublicKey, Context),
			check(list(byte, SignatureSize), OfferSignature, Context)
		;	throw(error(domain_error(authenticated_channel_offer, Offer), Context))
		),
		Identity == Initiator,
		Scheme::public_key(IdentityKey, Responder),
		respond_hybrid(Version, IdentityKey, Initiator, Responder, PublicKey, OfferSignature, Response, Channel, Context).

	respond_hybrid(Version, IdentityKey, Initiator, Responder, PublicKey, OfferSignature, Response, Channel, Context) :-
		hybrid_suite(Version, KEM, Scheme, Label),
		offer_signed_bytes(Label, Initiator, Responder, PublicKey, SignedOffer),
		Scheme::verify(Initiator, SignedOffer, OfferSignature),
		catch(
			(	KEM::encapsulate(PublicKey, Ciphertext, Secret),
				response_signed_bytes(Label, Initiator, Responder, PublicKey, Ciphertext, OfferSignature, SignedResponse),
				Scheme::sign(IdentityKey, SignedResponse, Signature)
			),
			error(Error, logtalk(_, _)),
			throw(error(Error, Context))
		),
		transcript_hash(Label, Initiator, Responder, PublicKey, Ciphertext, OfferSignature, Signature, Hash),
		confirmation_tags(Label, Secret, Hash, ResponderTag, InitiatorTag),
		channel_material(Label, Secret, Hash, I2RKey, R2IKey, I2RPrefix, R2IPrefix),
		hybrid_response(Version, Response, Responder, Ciphertext, Signature, ResponderTag),
		record_version(Version, RecordVersion),
		state_fields(hybrid(RecordVersion, InitiatorTag), Channel, responder, Hash, R2IKey, I2RKey, R2IPrefix, I2RPrefix, 0, 0).

	finalize_hybrid(Version, Initiator, Responder, PrivateKey, PublicKey, OfferSignature, Response, Channel, Context) :-
		hybrid_suite(Version, KEM, Scheme, Label),
		Scheme::public_key_size(IdentitySize),
		Scheme::signature_size(SignatureSize),
		check(list(byte, IdentitySize), Initiator, Context),
		check(list(byte, IdentitySize), Responder, Context),
		KEM::private_key_size(PrivateSize),
		KEM::public_key_size(PublicSize),
		check(list(byte, PrivateSize), PrivateKey, Context),
		check(list(byte, PublicSize), PublicKey, Context),
		check(list(byte, SignatureSize), OfferSignature, Context),
		check(ground(compound), Response, Context),
		(	hybrid_response(Version, Response, Identity, Ciphertext, Signature, ReceivedTag) ->
			check(list(byte, IdentitySize), Identity, Context),
			KEM::ciphertext_size(Size),
			check(list(byte, Size), Ciphertext, Context),
			check(list(byte, SignatureSize), Signature, Context),
			check(list(byte, 32), ReceivedTag, Context)
		;	throw(error(domain_error(authenticated_channel_response, Response), Context))
		),
		Identity == Responder,
		response_signed_bytes(Label, Initiator, Responder, PublicKey, Ciphertext, OfferSignature, SignedResponse),
		Scheme::verify(Responder, SignedResponse, Signature),
		KEM::decapsulate(PrivateKey, Ciphertext, Secret),
		transcript_hash(Label, Initiator, Responder, PublicKey, Ciphertext, OfferSignature, Signature, Hash),
		confirmation_tags(Label, Secret, Hash, ResponderTag, InitiatorTag),
		::constant_time_equal(ResponderTag, ReceivedTag),
		channel_material(Label, Secret, Hash, I2RKey, R2IKey, I2RPrefix, R2IPrefix),
		record_version(Version, RecordVersion),
		state_fields(hybrid(RecordVersion, InitiatorTag), Channel, initiator, Hash, I2RKey, R2IKey, I2RPrefix, R2IPrefix, 0, 0).

	confirmation_tags(Label, Secret, Hash, ResponderTag, InitiatorTag) :-
		append(Label, [6], Info),
		::hkdf(sha256, Secret, 64, Keys, [salt(Hash), info(Info)]),
		take(32, Keys, ResponderKey, InitiatorKey),
		append([Label, [7], Hash], ResponderInput),
		hmac::digest(sha256, ResponderKey, ResponderInput, ResponderTag),
		append([Label, [8], Hash, ResponderTag], InitiatorInput),
		hmac::digest(sha256, InitiatorKey, InitiatorInput, InitiatorTag).

	% Version 1 retains the original terms, bytes and key schedule.

	authenticated_channel_initiate(IdentitySeed, ResponderIdentityPublicKey, Offer, PendingState) :-
		context(Context),
		initiate_v1(IdentitySeed, ResponderIdentityPublicKey, Offer, PendingState, Context).

	initiate_v1(IdentitySeed, ResponderIdentityPublicKey, Offer, PendingState, Context) :-
		check(list(byte, 32), IdentitySeed, Context),
		check(list(byte, 32), ResponderIdentityPublicKey, Context),
		::ed25519_public_key(IdentitySeed, InitiatorIdentityPublicKey),
		protocol_label(Label),
		::x25519_keypair(InitiatorEphemeralPrivateKey, InitiatorEphemeralPublicKey),
		offer_signed_bytes(Label, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPublicKey, SignedBytes),
		::ed25519_sign(IdentitySeed, SignedBytes, Signature),
		Offer = authenticated_channel_offer(1, InitiatorIdentityPublicKey, InitiatorEphemeralPublicKey, Signature),
		PendingState = authenticated_channel_pending(1, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPrivateKey, InitiatorEphemeralPublicKey, Signature).

	authenticated_channel_accept(IdentitySeed, InitiatorIdentityPublicKey, Offer, Response, Channel) :-
		context(Context),
		accept_v1(IdentitySeed, InitiatorIdentityPublicKey, Offer, Response, Channel, Context).

	accept_v1(IdentitySeed, InitiatorIdentityPublicKey, Offer, Response, Channel, Context) :-
		check(list(byte, 32), IdentitySeed, Context),
		check(list(byte, 32), InitiatorIdentityPublicKey, Context),
		protocol_label(Label),
		check_offer(Offer, OfferIdentityPublicKey, InitiatorEphemeralPublicKey, OfferSignature, Context),
		OfferIdentityPublicKey == InitiatorIdentityPublicKey,
		::ed25519_public_key(IdentitySeed, ResponderIdentityPublicKey),
		offer_signed_bytes(Label, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPublicKey, OfferSignedBytes),
		::ed25519_verify(InitiatorIdentityPublicKey, OfferSignedBytes, OfferSignature),
		::x25519_keypair(ResponderEphemeralPrivateKey, ResponderEphemeralPublicKey),
		response_signed_bytes(Label, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPublicKey, ResponderEphemeralPublicKey, OfferSignature, ResponseSignedBytes),
		::ed25519_sign(IdentitySeed, ResponseSignedBytes, ResponseSignature),
		Response = authenticated_channel_response(1, ResponderIdentityPublicKey, ResponderEphemeralPublicKey, ResponseSignature),
		transcript_hash(Label, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPublicKey, ResponderEphemeralPublicKey, OfferSignature, ResponseSignature, TranscriptHash),
		::x25519_shared_secret(ResponderEphemeralPrivateKey, InitiatorEphemeralPublicKey, SharedSecret),
		channel_material(Label, SharedSecret, TranscriptHash, I2RChainKey, R2IChainKey, I2RNoncePrefix, R2INoncePrefix),
		Channel = authenticated_channel_state(responder, TranscriptHash, R2IChainKey, I2RChainKey, R2INoncePrefix, I2RNoncePrefix, 0, 0).

	finalize_v1(PendingState, Response, Channel, Context) :-
		protocol_label(Label),
		check_pending_state(PendingState, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPrivateKey, InitiatorEphemeralPublicKey, OfferSignature, Context),
		check_response(Response, ResponseIdentityPublicKey, ResponderEphemeralPublicKey, ResponseSignature, Context),
		ResponseIdentityPublicKey == ResponderIdentityPublicKey,
		response_signed_bytes(Label, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPublicKey, ResponderEphemeralPublicKey, OfferSignature, ResponseSignedBytes),
		::ed25519_verify(ResponderIdentityPublicKey, ResponseSignedBytes, ResponseSignature),
		transcript_hash(Label, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPublicKey, ResponderEphemeralPublicKey, OfferSignature, ResponseSignature, TranscriptHash),
		::x25519_shared_secret(InitiatorEphemeralPrivateKey, ResponderEphemeralPublicKey, SharedSecret),
		channel_material(Label, SharedSecret, TranscriptHash, I2RChainKey, R2IChainKey, I2RNoncePrefix, R2INoncePrefix),
		Channel = authenticated_channel_state(initiator, TranscriptHash, I2RChainKey, R2IChainKey, I2RNoncePrefix, R2INoncePrefix, 0, 0).

	authenticated_channel_encrypt(Channel0, AAD, Plaintext, Message, Channel) :-
		context(Context),
		check(list(byte), AAD, Context),
		check(list(byte), Plaintext, Context),
		check_channel_state(Channel0, Session, Role, TranscriptHash, SendChainKey, ReceiveChainKey, SendNoncePrefix, ReceiveNoncePrefix, SendCounter, ReceiveCounter, Context),
		record_context(Session, Role, send, Label, Confirmation, NextSession, Context),
		check_counter_available(SendCounter, Context),
		channel_direction(Role, send, Direction),
		message_material(Label, SendChainKey, TranscriptHash, Direction, SendCounter, MessageKey, NextSendChainKey),
		counter_bytes(SendCounter, CounterBytes),
		append(SendNoncePrefix, CounterBytes, Nonce),
		message_aad(Label, Direction, TranscriptHash, CounterBytes, AAD, AuthenticatedData),
		::xchacha20_poly1305_encrypt(MessageKey, Nonce, AuthenticatedData, Plaintext, CiphertextAndTag),
		message_fields(Session, Message, SendCounter, CiphertextAndTag, Confirmation),
		NextSendCounter is SendCounter + 1,
		state_fields(NextSession, Channel, Role, TranscriptHash, NextSendChainKey, ReceiveChainKey, SendNoncePrefix, ReceiveNoncePrefix, NextSendCounter, ReceiveCounter).

	authenticated_channel_decrypt(Channel0, AAD, Message, Plaintext, Channel) :-
		context(Context),
		check(list(byte), AAD, Context),
		check_channel_state(Channel0, Session, Role, TranscriptHash, SendChainKey, ReceiveChainKey, SendNoncePrefix, ReceiveNoncePrefix, SendCounter, ReceiveCounter, Context),
		check_message(Session, Message, Counter, CiphertextAndTag, Received, Context),
		record_context(Session, Role, receive, Label, Expected, NextSession, Context),
		::constant_time_equal(Expected, Received),
		Counter =:= ReceiveCounter,
		check_counter_available(ReceiveCounter, Context),
		channel_direction(Role, receive, Direction),
		message_material(Label, ReceiveChainKey, TranscriptHash, Direction, ReceiveCounter, MessageKey, NextReceiveChainKey),
		counter_bytes(ReceiveCounter, CounterBytes),
		append(ReceiveNoncePrefix, CounterBytes, Nonce),
		message_aad(Label, Direction, TranscriptHash, CounterBytes, AAD, AuthenticatedData),
		::xchacha20_poly1305_decrypt(MessageKey, Nonce, AuthenticatedData, CiphertextAndTag, Plaintext),
		NextReceiveCounter is ReceiveCounter + 1,
		state_fields(NextSession, Channel, Role, TranscriptHash, SendChainKey, NextReceiveChainKey, SendNoncePrefix, ReceiveNoncePrefix, SendCounter, NextReceiveCounter).

	check_offer(Offer, IdentityPublicKey, EphemeralPublicKey, Signature, Context) :-
		check(ground(compound), Offer, Context),
		(	Offer = authenticated_channel_offer(1, IdentityPublicKey, EphemeralPublicKey, Signature) ->
			check(list(byte, 32), IdentityPublicKey, Context),
			check(list(byte, 32), EphemeralPublicKey, Context),
			check(list(byte, 64), Signature, Context)
		;	throw(error(domain_error(authenticated_channel_offer, Offer), Context))
		).

	check_response(Response, IdentityPublicKey, EphemeralPublicKey, Signature, Context) :-
		check(ground(compound), Response, Context),
		(	Response = authenticated_channel_response(1, IdentityPublicKey, EphemeralPublicKey, Signature) ->
			check(list(byte, 32), IdentityPublicKey, Context),
			check(list(byte, 32), EphemeralPublicKey, Context),
			check(list(byte, 64), Signature, Context)
		;	throw(error(domain_error(authenticated_channel_response, Response), Context))
		).

	check_pending_state(PendingState, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPrivateKey, InitiatorEphemeralPublicKey, OfferSignature, Context) :-
		check(compound, PendingState, Context),
		(	PendingState = authenticated_channel_pending(1, InitiatorIdentityPublicKey, ResponderIdentityPublicKey, InitiatorEphemeralPrivateKey, InitiatorEphemeralPublicKey, OfferSignature) ->
			check(list(byte, 32), InitiatorIdentityPublicKey, Context),
			check(list(byte, 32), ResponderIdentityPublicKey, Context),
			check(list(byte, 32), InitiatorEphemeralPrivateKey, Context),
			check(list(byte, 32), InitiatorEphemeralPublicKey, Context),
			check(list(byte, 64), OfferSignature, Context)
		;	throw(error(domain_error(authenticated_channel_pending_state, PendingState), Context))
		).

	% Version 1 keeps its original state and message shapes. In versions 2 and 3,
	% the first initiator record carries the final confirmation tag. Only
	% the replacement state after successful encryption/decryption drops it.
	state_fields(v1, authenticated_channel_state(Role, Hash, Send, Receive, SP, RP, SC, RC), Role, Hash, Send, Receive, SP, RP, SC, RC).
	state_fields(hybrid(2, Tag), authenticated_channel_state(2, xwing, Tag, Role, Hash, Send, Receive, SP, RP, SC, RC), Role, Hash, Send, Receive, SP, RP, SC, RC) :-
		!.
	state_fields(hybrid(3, Tag), authenticated_channel_state(3, xwing, mldsa65_ed25519, Tag, Role, Hash, Send, Receive, SP, RP, SC, RC), Role, Hash, Send, Receive, SP, RP, SC, RC).

	message_fields(v1, authenticated_channel_message(1, Counter, Ciphertext), Counter, Ciphertext, []).
	message_fields(hybrid(2, _), authenticated_channel_message(2, xwing, Counter, Tag, Ciphertext), Counter, Ciphertext, Tag) :-
		!.
	message_fields(hybrid(3, _), authenticated_channel_message(3, xwing, mldsa65_ed25519, Counter, Tag, Ciphertext), Counter, Ciphertext, Tag).

	check_session(v1, _, _, _, _).
	check_session(hybrid(_, Tag), Role, Send, Receive, Context) :-
		(	Send =:= 0, Receive =:= 0 ->
			check(list(byte, 32), Tag, Context)
		;	Tag == [],
			(	Role == initiator ->
				Send > 0
			;	Receive > 0
			)
		).

	record_context(v1, _, _, Label, [], v1, _) :-
		protocol_label(Label).
	record_context(hybrid(Version, Tag), Role, Operation, Label, Tag, hybrid(Version, []), Context) :-
		hybrid_suite(Version, _, _, Label),
		(	Tag == [] ->
			true
		;	Role == initiator ->
			Operation == send
		;	Operation == receive ->
			true
		;	throw(error(permission_error(send, unconfirmed_channel, responder), Context))
		).

	check_channel_state(Channel, Session, Role, TranscriptHash, SendChainKey, ReceiveChainKey, SendNoncePrefix, ReceiveNoncePrefix, SendCounter, ReceiveCounter, Context) :-
		check(ground(compound), Channel, Context),
		(	state_fields(Session, Channel, Role, TranscriptHash, SendChainKey, ReceiveChainKey, SendNoncePrefix, ReceiveNoncePrefix, SendCounter, ReceiveCounter),
			channel_role(Role),
			check(non_negative_integer, SendCounter, Context),
			check(non_negative_integer, ReceiveCounter, Context),
			check_session(Session, Role, SendCounter, ReceiveCounter, Context) ->
			check(list(byte, 32), TranscriptHash, Context),
			check(list(byte, 32), SendChainKey, Context),
			check(list(byte, 32), ReceiveChainKey, Context),
			check(list(byte, 16), SendNoncePrefix, Context),
			check(list(byte, 16), ReceiveNoncePrefix, Context)
		;	throw(error(domain_error(authenticated_channel_state, Channel), Context))
		).

	check_message(Session, Message, Counter, CiphertextAndTag, Confirmation, Context) :-
		check(ground(compound), Message, Context),
		(	message_fields(Session, Message, Counter, CiphertextAndTag, Confirmation) ->
			check(non_negative_integer, Counter, Context),
			(	Confirmation == [] -> true
			;	check(list(byte, 32), Confirmation, Context)
			),
			check(list(byte), CiphertextAndTag, Context),
			length(CiphertextAndTag, Length),
			(	Length >= 16 ->
				true
			;	throw(error(domain_error(minimum_byte_length(16), CiphertextAndTag), Context))
			)
		;	throw(error(domain_error(authenticated_channel_message, Message), Context))
		).

	channel_role(initiator) :-
		!.
	channel_role(responder).

	channel_direction(initiator, send, 0) :-
		!.
	channel_direction(initiator, receive, 1) :-
		!.
	channel_direction(responder, send, 1) :-
		!.
	channel_direction(responder, receive, 0).

	% The responder contributes an ephemeral public key in version 1
	% and a KEM ciphertext in versions 2 and 3.
	offer_signed_bytes(Label, Initiator, Responder, PublicKey, Bytes) :-
		append([Label, [0], Initiator, Responder, PublicKey], Bytes).

	response_signed_bytes(Label, Initiator, Responder, PublicKey, ResponderShare, OfferSignature, Bytes) :-
		append([Label, [1], Initiator, Responder, PublicKey, ResponderShare, OfferSignature], Bytes).

	transcript_hash(Label, Initiator, Responder, PublicKey, ResponderShare, OfferSignature, ResponseSignature, TranscriptHash) :-
		append([Label, [2], Initiator, Responder, PublicKey, ResponderShare, OfferSignature, ResponseSignature], Transcript),
		digest(Transcript, TranscriptHash).

	channel_material(Label, SharedSecret, TranscriptHash, I2RChainKey, R2IChainKey, I2RNoncePrefix, R2INoncePrefix) :-
		append(Label, [3], Info),
		::hkdf(sha256, SharedSecret, 96, Material, [salt(TranscriptHash), info(Info)]),
		length(I2RChainKey, 32),
		append(I2RChainKey, Material1, Material),
		length(R2IChainKey, 32),
		append(R2IChainKey, Material2, Material1),
		length(I2RNoncePrefix, 16),
		append(I2RNoncePrefix, R2INoncePrefix, Material2).

	message_material(Label, ChainKey, TranscriptHash, Direction, Counter, MessageKey, NextChainKey) :-
		counter_bytes(Counter, CounterBytes),
		append([Label, [4, Direction], CounterBytes], Info),
		::hkdf(sha256, ChainKey, 64, Material, [salt(TranscriptHash), info(Info)]),
		length(MessageKey, 32),
		append(MessageKey, NextChainKey, Material).

	message_aad(Label, Direction, TranscriptHash, CounterBytes, AAD, AuthenticatedData) :-
		append([Label, [5, Direction], TranscriptHash, CounterBytes, AAD], AuthenticatedData).

	check_counter_available(Counter, Context) :-
		(	Counter < 18446744073709551615 ->
			true
		;	throw(error(resource_error(authenticated_channel_counter), Context))
		).

	counter_bytes(Counter, Bytes) :-
		length(Bytes, 8),
		counter_bytes_loop(Bytes, Counter).

	counter_bytes_loop([], _Counter).
	counter_bytes_loop([Byte| Bytes], Counter) :-
		Byte is Counter /\ 0xff,
		NextCounter is Counter // 256,
		counter_bytes_loop(Bytes, NextCounter).

	protocol_label([108,111,103,116,97,108,107,45,99,114,121,112,116,111,45,97,117,116,104,101,110,116,105,99,97,116,101,100,45,99,104,97,110,110,101,108,45,118,49]).

:- end_category.
