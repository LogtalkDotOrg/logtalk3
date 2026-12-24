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


:- object(authenticated_channel_tests,
	extends(lgtunit)).

	:- info([
		version is 1:7:3,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Unit tests for the "crypto" library authenticated channel implementation.'
	]).

	:- uses(crypto, [
		hex_bytes/2, ed25519_sign/3,
		authenticated_channel_initiate/4, authenticated_channel_initiate/5,
		authenticated_channel_accept/5, authenticated_channel_accept/6,
		authenticated_channel_initiate_x509/6, authenticated_channel_accept_x509/6,
		authenticated_channel_finalize/3, authenticated_channel_encrypt/5,
		authenticated_channel_decrypt/5
	]).

	:- uses(list, [
		append/2, append/3
	]).

	:- private(channel_fixture_/5).
	:- dynamic(channel_fixture_/5).
	:- mode(channel_fixture_(?compound, ?compound, ?compound, ?compound, ?compound), zero_or_one).
	:- info(channel_fixture_/5, [
		comment is 'Stores a complete authenticated handshake and its initial channel states for reuse by the test set.',
		argnames is ['Offer', 'PendingState', 'Response', 'AliceChannel', 'BobChannel']
	]).

	:- private(message_fixture_/2).
	:- dynamic(message_fixture_/2).
	:- mode(message_fixture_(?compound, ?compound), zero_or_one).
	:- info(message_fixture_/2, [
		comment is 'Stores an initial channel message and the resulting sender state for reuse by the test set.',
		argnames is ['Message', 'AliceChannel']
	]).

	:- private(hybrid_fixture_/2).
	:- dynamic(hybrid_fixture_/2).
	:- mode(hybrid_fixture_(?compound, ?compound), zero_or_one).
	:- info(hybrid_fixture_/2, [
		comment is 'Stores the deterministic X-Wing handshake for the version 2 tests.',
		argnames is ['PendingState', 'Response']
	]).

	:- private(composite_fixture_/3).
	:- dynamic(composite_fixture_/3).
	:- mode(composite_fixture_(?compound, ?compound, ?compound), zero_or_one).
	:- info(composite_fixture_/3, [
		comment is 'Stores the deterministic version 3 handshake with composite identities.',
		argnames is ['Offer', 'PendingState', 'Response']
	]).

	:- private(certificates_/4).
	:- dynamic(certificates_/4).
	:- mode(certificates_(?compound, ?compound, ?compound, ?compound), zero_or_one).
	:- info(certificates_/4, [
		comment is 'Stores the CA and composite leaf certificates for the version 3 tests.',
		argnames is ['Root', 'Intermediate', 'Client', 'Server']
	]).

	cover(authenticated_channel).

	setup :-
		retractall(channel_fixture_(_, _, _, _, _)),
		retractall(message_fixture_(_, _)),
		retractall(hybrid_fixture_(_, _)),
		build_hybrid_vector(Pending2, Response2),
		assertz(hybrid_fixture_(Pending2, Response2)),
		retractall(composite_fixture_(_, _, _)),
		build_composite_vector(Offer3, Pending3, Response3),
		assertz(composite_fixture_(Offer3, Pending3, Response3)),
		retractall(certificates_(_, _, _, _)),
		build_certificates(Root, Intermediate, Client, Server),
		assertz(certificates_(Root, Intermediate, Client, Server)),
		build_channels(Offer, PendingState, Response, AliceChannel, BobChannel),
		assertz(channel_fixture_(Offer, PendingState, Response, AliceChannel, BobChannel)),
		authenticated_channel_encrypt(AliceChannel, [], [1], Message, AliceChannel1),
		assertz(message_fixture_(Message, AliceChannel1)).

	cleanup :-
		retractall(certificates_(_, _, _, _)),
		retractall(composite_fixture_(_, _, _)),
		retractall(hybrid_fixture_(_, _)),
		retractall(channel_fixture_(_, _, _, _, _)),
		retractall(message_fixture_(_, _)).

	test(crypto_authenticated_channel_01, deterministic(Plaintext == [72,105])) :-
		setup_channels(AliceChannel0, BobChannel0),
		authenticated_channel_encrypt(AliceChannel0, [], [72,105], Message, _AliceChannel1),
		authenticated_channel_decrypt(BobChannel0, [], Message, Plaintext, _BobChannel1).

	test(crypto_authenticated_channel_02, deterministic(AlicePlaintext-BobPlaintext == [97]-[98])) :-
		setup_channels(AliceChannel0, BobChannel0),
		authenticated_channel_encrypt(AliceChannel0, [1], [98], AliceMessage, AliceChannel1),
		authenticated_channel_decrypt(BobChannel0, [1], AliceMessage, BobPlaintext, BobChannel1),
		authenticated_channel_encrypt(BobChannel1, [2], [97], BobMessage, BobChannel2),
		authenticated_channel_decrypt(AliceChannel1, [2], BobMessage, AlicePlaintext, AliceChannel2),
		authenticated_channel_encrypt(AliceChannel2, [], [99], LastMessage, _AliceChannel3),
		authenticated_channel_decrypt(BobChannel2, [], LastMessage, [99], _BobChannel3).

	test(crypto_authenticated_channel_03, deterministic(Message1 \== Message2)) :-
		setup_channels(AliceChannel0, _BobChannel0),
		authenticated_channel_encrypt(AliceChannel0, [], [1,2,3], Message1, AliceChannel1),
		authenticated_channel_encrypt(AliceChannel1, [], [1,2,3], Message2, _AliceChannel2).

	test(crypto_authenticated_channel_04, fail) :-
		setup_channels(_AliceChannel0, BobChannel0),
		message_fixture_(Message, _AliceChannel1),
		authenticated_channel_decrypt(BobChannel0, [], Message, _Plaintext, BobChannel1),
		authenticated_channel_decrypt(BobChannel1, [], Message, _ReplayPlaintext, _BobChannel2).

	test(crypto_authenticated_channel_05, fail) :-
		setup_channels(_AliceChannel0, BobChannel0),
		message_fixture_(_Message0, AliceChannel1),
		authenticated_channel_encrypt(AliceChannel1, [], [2], Message1, _AliceChannel2),
		authenticated_channel_decrypt(BobChannel0, [], Message1, _Plaintext, _BobChannel1).

	test(crypto_authenticated_channel_06, deterministic(Plaintext == [1])) :-
		setup_channels(AliceChannel0, BobChannel0),
		authenticated_channel_encrypt(AliceChannel0, [1], [1], Message, _AliceChannel1),
		\+ authenticated_channel_decrypt(BobChannel0, [2], Message, _WrongPlaintext, _WrongBobChannel),
		authenticated_channel_decrypt(BobChannel0, [1], Message, Plaintext, _BobChannel1).

	test(crypto_authenticated_channel_07, fail) :-
		identity_keys(_AliceSeed, _AlicePublicKey, BobSeed, BobPublicKey),
		channel_fixture_(Offer, _PendingState, _Response, _AliceChannel, _BobChannel),
		authenticated_channel_accept(BobSeed, BobPublicKey, Offer, _Response, _BobChannel).

	test(crypto_authenticated_channel_08, fail) :-
		third_identity(_CharlieSeed, CharliePublicKey),
		channel_fixture_(_Offer, PendingState, authenticated_channel_response(1, _BobPublicKey, EphemeralPublicKey, Signature), _AliceChannel0, _BobChannel0),
		Response = authenticated_channel_response(1, CharliePublicKey, EphemeralPublicKey, Signature),
		authenticated_channel_finalize(PendingState, Response, _AliceChannel1).

	test(crypto_authenticated_channel_09, fail) :-
		identity_keys(AliceSeed, AlicePublicKey, BobSeed, BobPublicKey),
		channel_fixture_(_Offer1, PendingState1, _Response1, _AliceChannel1, _BobChannel1),
		authenticated_channel_initiate(AliceSeed, BobPublicKey, Offer2, _PendingState2),
		authenticated_channel_accept(BobSeed, AlicePublicKey, Offer2, Response2, _BobChannel2),
		authenticated_channel_finalize(PendingState1, Response2, _AliceChannel).

	test(crypto_authenticated_channel_10, fail) :-
		setup_channels(_AliceChannel0, BobChannel0),
		message_fixture_(authenticated_channel_message(1, Counter, CiphertextAndTag), _AliceChannel1),
		flip_last_byte(CiphertextAndTag, TamperedCiphertextAndTag),
		TamperedMessage = authenticated_channel_message(1, Counter, TamperedCiphertextAndTag),
		authenticated_channel_decrypt(BobChannel0, [], TamperedMessage, _Plaintext, _BobChannel1).

	test(crypto_authenticated_channel_11, error(resource_error(authenticated_channel_counter))) :-
		setup_channels(authenticated_channel_state(Role, TranscriptHash, SendChainKey, ReceiveChainKey, SendNoncePrefix, ReceiveNoncePrefix, _SendCounter, ReceiveCounter), _BobChannel0),
		ExhaustedChannel = authenticated_channel_state(Role, TranscriptHash, SendChainKey, ReceiveChainKey, SendNoncePrefix, ReceiveNoncePrefix, 18446744073709551615, ReceiveCounter),
		authenticated_channel_encrypt(ExhaustedChannel, [], [], _Message, _Channel).

	test(crypto_authenticated_channel_12, fail) :-
		identity_keys(AliceSeed, AlicePublicKey, BobSeed, BobPublicKey),
		low_order_public_key(LowOrderPublicKey),
		protocol_label(Label),
		append([Label, [0], AlicePublicKey, BobPublicKey, LowOrderPublicKey], SignedBytes),
		ed25519_sign(AliceSeed, SignedBytes, Signature),
		Offer = authenticated_channel_offer(1, AlicePublicKey, LowOrderPublicKey, Signature),
		authenticated_channel_accept(BobSeed, AlicePublicKey, Offer, _Response, _BobChannel).

	% Independent fixtures use libsodium for Ed25519, X25519 and
	% XChaCha20-Poly1305, the X-Wing draft, and Python hashlib and hmac.
	test(crypto_channel_v1_vector, deterministic(Hex == '40913d570f15cb085f0e374a0daa6563fd46')) :-
		identity_keys(_, Alice, _, Bob),
		integer::sequence(0, 31, Private),
		integer::sequence(32, 63, Other),
		crypto::x25519_public_key(Private, Public),
		crypto::x25519_public_key(Other, Ephemeral),
		hex_bytes('90a4db6c82472569bbe17d8577d3ee21abb5729ac2e804360479800f67524d672af0220f1f32ad6e2235eb9daed21141648f2e35f02f0dc2e3520eeefc68180a', SI),
		hex_bytes('88cebce3dbaefcb0eb3efb18140066075917ac18b8b0d01f97d67784ef4f972ec6f101e01fae529b174eb8260018063fbfb929bd34d831df62623f0f0824b900', SR),
		Pending = authenticated_channel_pending(1, Alice, Bob, Private, Public, SI),
		Response = authenticated_channel_response(1, Bob, Ephemeral, SR),
		authenticated_channel_finalize(Pending, Response, Channel),
		authenticated_channel_encrypt(Channel, [1,2], [72,105], Message, _),
		Message = authenticated_channel_message(1, 0, Bytes),
		hex_bytes(Hex, Bytes).

	test(crypto_channel_v1_initiate_context, true(Caught == true)) :-
		catch(authenticated_channel_initiate([1], [], _, _, []),
			error(type_error(list(byte,32),[1]), logtalk(authenticated_channel_initiate(_,_,_,_,[]), _)), Caught = true).

	test(crypto_channel_v1_accept_context, true(Caught == true)) :-
		integer::sequence(0, 31, Seed),
		catch(authenticated_channel_accept(Seed, Seed, bad(1), _, _, []),
			error(domain_error(authenticated_channel_offer,bad(1)), logtalk(authenticated_channel_accept(_,_,_,_,_,[]), _)), Caught = true).

	test(crypto_channel_v1_unbound_offer_version, error(instantiation_error)) :-
		identity_keys(_, Alice, B, _),
		channel_fixture_(authenticated_channel_offer(1, Alice, Public, Signature), _, _, _, _),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(_, Alice, Public, Signature), _, _).

	test(crypto_channel_v1_unbound_offer_version_options, error(instantiation_error)) :-
		identity_keys(_, Alice, B, _),
		channel_fixture_(authenticated_channel_offer(1, Alice, Public, Signature), _, _, _, _),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(_, Alice, Public, Signature), _, _, []).

	test(crypto_channel_v1_unbound_response_version, error(instantiation_error)) :-
		channel_fixture_(_, Pending, authenticated_channel_response(1, Bob, Public, Signature), _, _),
		authenticated_channel_finalize(Pending, authenticated_channel_response(_, Bob, Public, Signature), _).

	test(crypto_channel_v1_empty_options, deterministic) :-
		identity_keys(A, Alice, B, Bob),
		authenticated_channel_initiate(A, Bob, Offer, Pending, []),
		authenticated_channel_accept(B, Alice, Offer, Response, Responder, []),
		authenticated_channel_finalize(Pending, Response, Initiator),
		authenticated_channel_encrypt(Responder, [], [9], Message, _),
		Message = authenticated_channel_message(1, 0, _),
		authenticated_channel_decrypt(Initiator, [], Message, [9], _).

	test(crypto_channel_v2_vector, deterministic) :-
		hybrid_vector(Pending, Response),
		authenticated_channel_finalize(Pending, Response, Channel),
		authenticated_channel_encrypt(Channel, [1,2], [72,105], Message, _),
		Message = authenticated_channel_message(2, xwing, 0, Confirmation, Bytes),
		hex_bytes(TagHex, Confirmation),
		TagHex == 'b7546e112000c0d0c9831add73e0bee594d5b71b0b11ea5279f0a4ccefe57dbc',
		hex_bytes(Hex, Bytes),
		Hex == '517bbac49138441618965104ef1611915a64'.

	test(crypto_channel_v1_binary_exchange, deterministic) :-
		identity_keys(A, Alice, B, Bob),
		authenticated_channel_initiate(A, Bob, SentOffer, Pending),
		transmit(SentOffer, Offer),
		authenticated_channel_accept(B, Alice, Offer, SentResponse, R0),
		transmit(SentResponse, Response),
		authenticated_channel_finalize(Pending, Response, I0),
		authenticated_channel_encrypt(I0, [1], [42], Sent, _),
		crypto::authenticated_channel_encode(Sent, Bytes),
		flip_last_byte(Bytes, Changed),
		crypto::authenticated_channel_decode(Changed, Tampered),
		\+ authenticated_channel_decrypt(R0, [1], Tampered, _, _),
		crypto::authenticated_channel_decode(Bytes, Received),
		authenticated_channel_decrypt(R0, [1], Received, [42], _),
		\+ crypto::authenticated_channel_encode(Pending, _),
		\+ crypto::authenticated_channel_encode(I0, _).

	test(crypto_channel_v2_exchange, deterministic, [condition(secure_random::available)]) :-
		hybrid_channels(Initiator, Responder),
		authenticated_channel_encrypt(Initiator, [1], [], Sent, I1),
		transmit(Sent, First),
		First = authenticated_channel_message(2, xwing, 0, Tag, Ciphertext),
		list::length(Tag, 32),
		flip_last_byte(Tag, BadTag),
		flip_last_byte(Ciphertext, BadCiphertext),
		\+ authenticated_channel_decrypt(Responder, [1], authenticated_channel_message(2, xwing, 0, BadTag, Ciphertext), _, _),
		\+ authenticated_channel_decrypt(Responder, [1], authenticated_channel_message(2, xwing, 0, [], Ciphertext), _, _),
		\+ authenticated_channel_decrypt(Responder, [1], authenticated_channel_message(2, xwing, 0, Tag, BadCiphertext), _, _),
		\+ authenticated_channel_decrypt(Responder, [2], First, _, _),
		authenticated_channel_decrypt(Responder, [1], First, [], R1),
		\+ authenticated_channel_decrypt(R1, [1], First, _, _),
		authenticated_channel_encrypt(R1, [], [42], Reply, R2),
		Reply = authenticated_channel_message(2, xwing, 0, [], _),
		\+ authenticated_channel_decrypt(Initiator, [], Reply, _, _),
		authenticated_channel_decrypt(I1, [], Reply, [42], I2),
		authenticated_channel_encrypt(I2, [], [7], Next, I3),
		Next = authenticated_channel_message(2, xwing, 1, [], NextCiphertext),
		\+ authenticated_channel_decrypt(R2, [], authenticated_channel_message(2, xwing, 1, Tag, NextCiphertext), _, _),
		authenticated_channel_encrypt(I3, [], [8], Last, _),
		\+ authenticated_channel_decrypt(R2, [], Last, _, _),
		authenticated_channel_decrypt(R2, [], Next, [7], R3),
		authenticated_channel_decrypt(R3, [], Last, [8], _).

	test(crypto_channel_v2_short_confirmation, true(Caught == true)) :-
		hybrid_vector(Pending, Response),
		authenticated_channel_finalize(Pending, Response, Channel),
		integer::sequence(0, 15, Bytes),
		Message = authenticated_channel_message(2, xwing, 0, [1], Bytes),
		catch(authenticated_channel_decrypt(Channel, [], Message, _, _),
			error(type_error(list(byte, 32), [1]), logtalk(authenticated_channel_decrypt(_, _, Message, _, _), _)), Caught = true).

	test(crypto_channel_v2_no_random_initiate, true(Caught == true), [condition(\+ secure_random::available)]) :-
		identity_keys(A, _, _, Bob),
		catch(authenticated_channel_initiate(A, Bob, _, _, [kem(xwing)]),
			error(resource_error(secure_random), logtalk(authenticated_channel_initiate(_, _, _, _, _), _)), Caught = true).

	test(crypto_channel_v2_no_random_accept, true(Caught == true), [condition(\+ secure_random::available)]) :-
		identity_keys(_, Alice, B, _),
		hybrid_vector(authenticated_channel_pending(2, xwing, Alice, _, _, Public, SI), _),
		Offer = authenticated_channel_offer(2, xwing, Alice, Public, SI),
		catch(authenticated_channel_accept(B, Alice, Offer, _, _, [kem(xwing)]),
			error(resource_error(secure_random), logtalk(authenticated_channel_accept(_, _, _, _, _, _), _)), Caught = true).

	test(crypto_channel_v2_responder_waits, true(Caught == true), [condition(secure_random::available)]) :-
		identity_keys(_, Alice, B, _),
		hybrid_vector(authenticated_channel_pending(2, xwing, Alice, _, _, Public, SI), _),
		Offer = authenticated_channel_offer(2, xwing, Alice, Public, SI),
		authenticated_channel_accept(B, Alice, Offer, _, Responder, [kem(xwing)]),
		catch(authenticated_channel_encrypt(Responder, [], [1], _, _),
			error(permission_error(send, unconfirmed_channel, responder), logtalk(authenticated_channel_encrypt(_, _, _, _, _), _)), Caught = true).

	test(crypto_channel_v2_wrong_initiator, fail) :-
		identity_keys(_, Alice, B, _),
		third_identity(_, Charlie),
		hybrid_vector(authenticated_channel_pending(2, xwing, Alice, _, _, Public, SI), _),
		Offer = authenticated_channel_offer(2, xwing, Alice, Public, SI),
		authenticated_channel_accept(B, Charlie, Offer, _, _, [kem(xwing)]).

	test(crypto_channel_v2_responder_tag, fail) :-
		hybrid_vector(Pending, authenticated_channel_response(2, xwing, Bob, Ciphertext, Sig, Tag)),
		flip_last_byte(Tag, Bad),
		authenticated_channel_finalize(Pending, authenticated_channel_response(2, xwing, Bob, Ciphertext, Sig, Bad), _).

	test(crypto_channel_v2_wrong_private_seed, fail) :-
		hybrid_vector(authenticated_channel_pending(2, xwing, I, R, Seed, Public, SI), Response),
		flip_last_byte(Seed, OtherSeed),
		authenticated_channel_finalize(authenticated_channel_pending(2, xwing, I, R, OtherSeed, Public, SI), Response, _).

	test(crypto_channel_v2_tampered_response, fail) :-
		hybrid_vector(Pending, authenticated_channel_response(2, xwing, Bob, Ciphertext, Sig, Tag)),
		flip_last_byte(Ciphertext, Bad),
		authenticated_channel_finalize(Pending, authenticated_channel_response(2, xwing, Bob, Bad, Sig, Tag), _).

	test(crypto_channel_v2_wrong_responder, fail) :-
		hybrid_vector(Pending, authenticated_channel_response(2, xwing, _, Ciphertext, Sig, Tag)),
		third_identity(_, Charlie),
		authenticated_channel_finalize(Pending, authenticated_channel_response(2, xwing, Charlie, Ciphertext, Sig, Tag), _).

	test(crypto_channel_v2_tampered_offer, fail) :-
		identity_keys(_, Alice, B, _),
		hybrid_vector(authenticated_channel_pending(2, xwing, Alice, _, _, Public, SI), _),
		flip_last_byte(Public, Changed),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(2, xwing, Alice, Changed, SI), _, _, [kem(xwing)]).

	test(crypto_channel_v2_refuses_v1_offer, error(domain_error(authenticated_channel_offer, _))) :-
		identity_keys(_, Alice, B, _),
		channel_fixture_(Offer, _, _, _, _),
		authenticated_channel_accept(B, Alice, Offer, _, _, [kem(xwing)]).

	test(crypto_channel_v1_refuses_v2_offer, error(domain_error(authenticated_channel_offer, _))) :-
		identity_keys(_, Alice, B, _),
		hybrid_vector(authenticated_channel_pending(2, xwing, Alice, _, _, Public, SI), _),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(2, xwing, Alice, Public, SI), _, _).

	test(crypto_channel_v2_refuses_v1_response, error(domain_error(authenticated_channel_response, _))) :-
		hybrid_vector(Pending, _),
		channel_fixture_(_, _, Response, _, _),
		authenticated_channel_finalize(Pending, Response, _).

	test(crypto_channel_v2_refuses_v1_record, error(domain_error(authenticated_channel_message, _))) :-
		hybrid_vector(Pending, Response),
		authenticated_channel_finalize(Pending, Response, Channel),
		message_fixture_(Message, _),
		authenticated_channel_decrypt(Channel, [], Message, _, _).

	test(crypto_channel_v2_suite_pinning, error(domain_error(authenticated_channel_offer, _))) :-
		identity_keys(_, Alice, B, _),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(2, mlkem768, Alice, [], []), _, _, [kem(xwing)]).

	test(crypto_channel_v2_missing_suite, error(instantiation_error)) :-
		identity_keys(_, Alice, B, _),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(2, _, Alice, [], []), _, _, [kem(xwing)]).

	test(crypto_channel_v2_wrong_pending_suite, error(domain_error(authenticated_channel_pending_state, _))) :-
		hybrid_vector(authenticated_channel_pending(2, xwing, I, R, Seed, Public, SI), Response),
		authenticated_channel_finalize(authenticated_channel_pending(2, mlkem768, I, R, Seed, Public, SI), Response, _).

	test(crypto_channel_v2_wrong_response_suite, error(domain_error(authenticated_channel_response, _))) :-
		hybrid_vector(Pending, authenticated_channel_response(2, xwing, Bob, Ciphertext, Sig, Tag)),
		authenticated_channel_finalize(Pending, authenticated_channel_response(2, mlkem768, Bob, Ciphertext, Sig, Tag), _).

	test(crypto_channel_v2_bad_key_length, error(type_error(list(byte, 1216), []))) :-
		identity_keys(_, Alice, B, _),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(2, xwing, Alice, [], []), _, _, [kem(xwing)]).

	test(crypto_channel_v2_bad_ciphertext_length, error(type_error(list(byte, 1120), []))) :-
		hybrid_vector(Pending, authenticated_channel_response(2, xwing, Bob, _, Sig, Tag)),
		authenticated_channel_finalize(Pending, authenticated_channel_response(2, xwing, Bob, [], Sig, Tag), _).

	test(crypto_channel_unknown_option, error(domain_error(authenticated_channel_options, [unknown(1)]))) :-
		authenticated_channel_initiate([], [], _, _, [unknown(1)]).

	test(crypto_channel_duplicate_option, error(domain_error(authenticated_channel_options, [kem(xwing),kem(xwing)]))) :-
		authenticated_channel_accept([], [], [], _, _, [kem(xwing),kem(xwing)]).

	test(crypto_channel_unsupported_kem, error(domain_error(authenticated_channel_options, [kem(mlkem768)]))) :-
		authenticated_channel_initiate([], [], _, _, [kem(mlkem768)]).

	test(crypto_channel_unbound_kem, error(instantiation_error)) :-
		authenticated_channel_initiate([], [], _, _, [kem(_)]).

	% Independent version 3 transcript using OpenSSL ML-DSA-65,
	% libsodium Ed25519 and XChaCha20-Poly1305, Python hashlib and hmac,
	% and the same X-Wing Appendix C inputs as the version 2 vector.
	test(crypto_channel_v3_vector, deterministic) :-
		composite_vector(_, Pending, Response),
		authenticated_channel_finalize(Pending, Response, Channel),
		authenticated_channel_encrypt(Channel, [1,2], [72,105], Message, _),
		Message = authenticated_channel_message(3, xwing, mldsa65_ed25519, 0, Confirmation, Bytes),
		hex_bytes(TagHex, Confirmation),
		TagHex == 'a5f59b861cda33d0e20469b94b0d6787a26926795efb07a8030cd2103e3b80c5',
		hex_bytes(Hex, Bytes),
		Hex == '7489d9dea6a886c21a6c194294d8bfa6d627'.

	test(crypto_channel_v3_exchange, deterministic, [condition(secure_random::available)]) :-
		composite_identities(A, Alice, B, Bob),
		composite_options(Options),
		authenticated_channel_initiate(A, Bob, SentOffer, Pending, Options),
		transmit(SentOffer, Offer),
		Offer = authenticated_channel_offer(3, xwing, mldsa65_ed25519, Alice, _, _),
		authenticated_channel_accept(B, Alice, Offer, SentResponse, R0, [signature(mldsa65_ed25519), kem(xwing)]),
		transmit(SentResponse, Response),
		Response = authenticated_channel_response(3, xwing, mldsa65_ed25519, Bob, _, _, _),
		authenticated_channel_finalize(Pending, Response, I0),
		catch(authenticated_channel_encrypt(R0, [], [1], _, _), error(permission_error(send, unconfirmed_channel, responder), _), Blocked = true),
		Blocked == true,
		authenticated_channel_encrypt(I0, [1], [], Sent, I1),
		transmit(Sent, First),
		First = authenticated_channel_message(3, xwing, mldsa65_ed25519, 0, Tag, Encrypted),
		flip_last_byte(Tag, Bad),
		\+ authenticated_channel_decrypt(R0, [1], authenticated_channel_message(3, xwing, mldsa65_ed25519, 0, Bad, Encrypted), _, _),
		\+ authenticated_channel_decrypt(R0, [2], First, _, _),
		authenticated_channel_decrypt(R0, [1], First, [], R1),
		\+ authenticated_channel_decrypt(R1, [1], First, _, _),
		authenticated_channel_encrypt(R1, [2], [72,105], SentReply, R2),
		transmit(SentReply, Reply),
		Reply = authenticated_channel_message(3, xwing, mldsa65_ed25519, 0, [], _),
		authenticated_channel_decrypt(I1, [2], Reply, [72,105], I2),
		authenticated_channel_encrypt(I2, [], [42], Next, _),
		Next = authenticated_channel_message(3, xwing, mldsa65_ed25519, 1, [], _),
		authenticated_channel_decrypt(R2, [], Next, [42], _).

	test(crypto_channel_v3_offer_components, deterministic) :-
		composite_vector(authenticated_channel_offer(3, xwing, mldsa65_ed25519, Alice, P, SI), _, _),
		composite_options(Options),
		integer::sequence(64, 127, B),
		tamper_components(SI, BadML, BadEd),
		\+ authenticated_channel_accept(B, Alice, authenticated_channel_offer(3, xwing, mldsa65_ed25519, Alice, P, BadML), _, _, Options),
		\+ authenticated_channel_accept(B, Alice, authenticated_channel_offer(3, xwing, mldsa65_ed25519, Alice, P, BadEd), _, _, Options).

	test(crypto_channel_v3_response_components, deterministic) :-
		composite_vector(_, Pending, authenticated_channel_response(3, xwing, mldsa65_ed25519, Bob, C, SR, Tag)),
		tamper_components(SR, BadML, BadEd),
		\+ authenticated_channel_finalize(Pending, authenticated_channel_response(3, xwing, mldsa65_ed25519, Bob, C, BadML, Tag), _),
		\+ authenticated_channel_finalize(Pending, authenticated_channel_response(3, xwing, mldsa65_ed25519, Bob, C, BadEd, Tag), _).

	test(crypto_channel_v3_long_confirmation, error(type_error(list(byte, 32), Tag))) :-
		composite_vector(_, Pending, Response),
		authenticated_channel_finalize(Pending, Response, Channel),
		integer::sequence(0, 32, Tag),
		integer::sequence(0, 15, Bytes),
		authenticated_channel_decrypt(Channel, [], authenticated_channel_message(3, xwing, mldsa65_ed25519, 0, Tag, Bytes), _, _).

	test(crypto_channel_v3_responder_confirmation, fail) :-
		composite_vector(_, Pending, authenticated_channel_response(3, xwing, mldsa65_ed25519, Bob, C, SR, Tag)),
		flip_last_byte(Tag, Bad),
		authenticated_channel_finalize(Pending, authenticated_channel_response(3, xwing, mldsa65_ed25519, Bob, C, SR, Bad), _).

	test(crypto_channel_v3_pinned_identities, deterministic) :-
		composite_identities(_, Alice, B, Bob),
		composite_options(Options),
		composite_vector(Offer, Pending, authenticated_channel_response(3, xwing, mldsa65_ed25519, Bob, C, SR, Tag)),
		\+ authenticated_channel_accept(B, Bob, Offer, _, _, Options),
		\+ authenticated_channel_finalize(Pending, authenticated_channel_response(3, xwing, mldsa65_ed25519, Alice, C, SR, Tag), _).

	test(crypto_channel_v3_refuses_v2_offer, error(domain_error(authenticated_channel_offer, _))) :-
		composite_identities(_, Alice, B, _),
		composite_options(Options),
		hybrid_vector(authenticated_channel_pending(2, xwing, I, _, _, P, SI), _),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(2, xwing, I, P, SI), _, _, Options).

	test(crypto_channel_v2_refuses_v3_offer, error(domain_error(authenticated_channel_offer, _))) :-
		identity_keys(_, Alice, B, _),
		composite_vector(Offer, _, _),
		authenticated_channel_accept(B, Alice, Offer, _, _, [kem(xwing)]).

	test(crypto_channel_v3_refuses_v2_response, error(domain_error(authenticated_channel_response, _))) :-
		composite_vector(_, Pending, _),
		hybrid_vector(_, Response),
		authenticated_channel_finalize(Pending, Response, _).

	test(crypto_channel_v2_refuses_v3_response, error(domain_error(authenticated_channel_response, _))) :-
		hybrid_vector(Pending, _),
		composite_vector(_, _, Response),
		authenticated_channel_finalize(Pending, Response, _).

	test(crypto_channel_v3_refuses_v2_record, error(domain_error(authenticated_channel_message, _))) :-
		composite_vector(_, Pending, Response),
		authenticated_channel_finalize(Pending, Response, Channel),
		authenticated_channel_decrypt(Channel, [], authenticated_channel_message(2, xwing, 0, [], []), _, _).

	test(crypto_channel_v3_wrong_offer_scheme, error(domain_error(authenticated_channel_offer, _))) :-
		composite_identities(_, Alice, B, _),
		composite_options(Options),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(3, xwing, ed25519, Alice, [], []), _, _, Options).

	test(crypto_channel_v3_wrong_response_scheme, error(domain_error(authenticated_channel_response, _))) :-
		composite_vector(_, Pending, _),
		authenticated_channel_finalize(Pending, authenticated_channel_response(3, xwing, mldsa65, [], [], [], []), _).

	test(crypto_channel_v3_wrong_pending_suite, error(domain_error(authenticated_channel_pending_state, _))) :-
		authenticated_channel_finalize(authenticated_channel_pending(3, mlkem768, mldsa65_ed25519, [], [], [], [], []), [], _).

	test(crypto_channel_v3_short_signature, error(type_error(list(byte, 3373), []))) :-
		composite_identities(_, Alice, B, _),
		composite_options(Options),
		composite_vector(authenticated_channel_offer(3, xwing, mldsa65_ed25519, Alice, P, _), _, _),
		authenticated_channel_accept(B, Alice, authenticated_channel_offer(3, xwing, mldsa65_ed25519, Alice, P, []), _, _, Options).

	test(crypto_channel_v3_short_private_key, error(type_error(list(byte, 64), _))) :-
		identity_keys(A, _, _, Bob),
		composite_options(Options),
		authenticated_channel_initiate(A, Bob, _, _, Options).

	test(crypto_channel_v3_short_peer_key, error(type_error(list(byte, 1984), _))) :-
		identity_keys(_, Alice, _, _),
		integer::sequence(64, 127, B),
		composite_options(Options),
		authenticated_channel_accept(B, Alice, [], _, _, Options).

	test(crypto_channel_v3_missing_kem, error(domain_error(authenticated_channel_options, _))) :-
		authenticated_channel_initiate([], [], _, _, [signature(mldsa65_ed25519)]).

	test(crypto_channel_v3_unsupported_signature, error(domain_error(authenticated_channel_options, _))) :-
		authenticated_channel_accept([], [], [], _, _, [kem(xwing), signature(mldsa65)]).

	test(crypto_channel_v3_duplicate_signature, error(domain_error(authenticated_channel_options, _))) :-
		authenticated_channel_initiate([], [], _, _, [kem(xwing), signature(mldsa65_ed25519), signature(mldsa65_ed25519)]).

	test(crypto_channel_v3_partial_options, error(instantiation_error)) :-
		authenticated_channel_initiate([], [], _, _, [kem(xwing), signature(_)]).

	% Version 3 with X.509 authentication. Certificate fixtures use the
	% same composite identities as the pinned-key reference vector.

	test(crypto_channel_x509_no_random_initiate, true(Caught == true), [condition(\+ secure_random::available)]) :-
		credentials(A, Client, _, _, Server, ServerPolicy, CA),
		catch(authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], ServerPolicy, _, _),
			error(resource_error(secure_random), logtalk(authenticated_channel_initiate_x509(_, _, _, _, _, _), _)), Caught = true).

	test(crypto_channel_x509_exchange, deterministic, [condition(secure_random::available)]) :-
		credentials(A, Client, ClientPolicy, B, Server, ServerPolicy, CA),
		authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], ServerPolicy, Offer, Pending),
		Offer = authenticated_channel_offer(3, xwing, mldsa65_ed25519, x509, [DER,IssuerDER], P, SI),
		x509::generate(Client, DER),
		x509::generate(CA, IssuerDER),
		ClientPolicy = peer(_, Anchors, Time),
		WrongIP = peer(ip_address('192.0.2.2'), Anchors, Time),
		\+ authenticated_channel_accept_x509(B, Server, WrongIP, Offer, _, _),
		Untrusted = peer(ip_address('192.0.2.1'), [], Time),
		\+ authenticated_channel_accept_x509(B, Server, Untrusted, Offer, _, _),
		\+ authenticated_channel_accept_x509(A, Server, ClientPolicy, Offer, _, _),
		% Changing just the certificate serial and signing it again with
		% the same issuer preserves the key and both authorization checks.
		reissue(Client, 10, OtherClient),
		x509::generate(OtherClient, NewDER),
		Replaced = authenticated_channel_offer(3, xwing, mldsa65_ed25519, x509, [NewDER,IssuerDER], P, SI),
		\+ authenticated_channel_accept_x509(B, Server, ClientPolicy, Replaced, _, _),
		reissue(Server, 11, OtherServer),
		\+ authenticated_channel_accept_x509(B, OtherServer, ClientPolicy, Offer, _, _),
		authenticated_channel_accept_x509(B, Server, ClientPolicy, Offer, Response, R0),
		Response = authenticated_channel_response(3, xwing, mldsa65_ed25519, x509, Bob, C, SR, Tag),
		% Reconstruct both signed inputs from the protocol description.
		x509::generate(Server, ServerDER),
		sha256::digest(DER, IHash),
		sha256::digest(ServerDER, RHash),
		atom_codes('logtalk-crypto-authenticated-channel-v3-xwing-mldsa65_ed25519-x509', Label),
		composite_identities(_, Alice, _, Bob),
		append([Label,IHash,RHash,[0],Alice,Bob,P], OfferInput),
		append([Label,IHash,RHash,[1],Alice,Bob,P,C,SI], ResponseInput),
		mldsa65_ed25519::verify(Alice, OfferInput, SI),
		mldsa65_ed25519::verify(Bob, ResponseInput, SR),
		flip_last_byte(Tag, BadTag),
		BadResponse = authenticated_channel_response(3, xwing, mldsa65_ed25519, x509, Bob, C, SR, BadTag),
		\+ authenticated_channel_finalize(Pending, BadResponse, _),
		authenticated_channel_finalize(Pending, Response, I0),
		catch(authenticated_channel_encrypt(R0, [], [1], _, _), error(permission_error(send, unconfirmed_channel, responder), _), Blocked = true),
		^^assertion(Blocked == true),
		authenticated_channel_encrypt(I0, [1], [42], First, I1),
		authenticated_channel_decrypt(R0, [1], First, [42], R1),
		\+ authenticated_channel_decrypt(R1, [1], First, _, _),
		authenticated_channel_encrypt(R1, [2], [43], Reply, _),
		authenticated_channel_decrypt(I1, [2], Reply, [43], _).

	% use a genuine offer for the responder checks so only the local
	% revocation policy changes between rejection and acceptance
	test(crypto_channel_x509_crl_exchange, deterministic, [condition(secure_random::available)]) :-
		credentials(A, Client, peer(IP,[Root],Time), B, Server, peer(DNS,[Root],Time), CA),
		channel_crl(Root, 128, 1, [], Top),
		channel_crl(CA, 160, 1, [], Direct),
		ServerPolicy = peer(DNS, [Root], Time, crls([Direct,Top])),
		authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], ServerPolicy, SentOffer, Pending),
		transmit(SentOffer, Offer),
		Offer = authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,[ClientDER,CADER],_,_),
		x509::generate(Client, ClientDER),
		x509::generate(CA, CADER),
		channel_crl(CA, 160, 2, [revoked(integer(3),Time,[])], RevokedClient),
		channel_crl(Root, 128, 2, [revoked(integer(2),Time,[])], RevokedCA),
		\+ authenticated_channel_accept_x509(B, Server, peer(IP,[Root],Time,crls([Direct,RevokedClient,Top])), Offer, _, _),
		\+ authenticated_channel_accept_x509(B, Server, peer(IP,[Root],Time,crls([Direct,RevokedCA])), Offer, _, _),
		\+ authenticated_channel_accept_x509(B, Server, peer(IP,[Root],Time,crls([Top])), Offer, _, _),
		ClientPolicy = peer(IP, [Root], Time, crls([Top,Direct])),
		authenticated_channel_accept_x509(B, Server, ClientPolicy, Offer, SentResponse, R0),
		transmit(SentResponse, Response),
		authenticated_channel_finalize(Pending, Response, I0),
		authenticated_channel_encrypt(I0, [], [42], Sent, _),
		transmit(Sent, First),
		authenticated_channel_decrypt(R0, [], First, [42], _).

	test(crypto_channel_x509_crl_revoked_server, deterministic) :-
		credentials(A, Client, _, _, Server, peer(DNS,[Root],Time), CA),
		channel_crl(Root, 128, 1, [], Top),
		channel_crl(CA, 160, 1, [revoked(integer(4),Time,[])], Direct),
		Policy = peer(DNS, [Root], Time, crls([Top,Direct])),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], Policy, _, _).

	test(crypto_channel_x509_crl_revoked_intermediate, deterministic) :-
		credentials(A, Client, _, _, Server, peer(DNS,[Root],Time), CA),
		channel_crl(Root, 128, 1, [revoked(integer(2),Time,[])], Top),
		channel_crl(CA, 160, 1, [], Direct),
		Policy = peer(DNS, [Root], Time, crls([Direct,Top])),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], Policy, _, _).

	test(crypto_channel_x509_crl_coverage, deterministic) :-
		credentials(A, Client, _, _, Server, peer(DNS,[Root],Time), CA),
		channel_crl(Root, 128, 1, [], Top),
		channel_crl(CA, 160, 1, [], Direct),
		x509::crl_updates(Direct, _, Expired),
		Direct = crl(TBS, bit_string(0,Signature)),
		flip_last_byte(Signature, Changed),
		Bad = crl(TBS, bit_string(0,Changed)),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], peer(DNS,[Root],Time,crls([])), _, _),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], peer(DNS,[Root],Time,crls([Direct])), _, _),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], peer(DNS,[Root],Time,crls([Bad,Top])), _, _),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], peer(DNS,[Root],Expired,crls([Direct,Top])), _, _).

	test(crypto_channel_x509_crl_partial, error(instantiation_error)) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(ip_address('192.0.2.1'),[],utc_time([]),crls([_|_])), _, _).

	test(crypto_channel_x509_crl_list_type, error(type_error(list(compound),bad))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(ip_address('192.0.2.1'),[],utc_time([]),crls(bad)), _, _).

	test(crypto_channel_x509_crl_element_type, error(type_error(compound,bad))) :-
		integer::sequence(64, 127, B),
		authenticated_channel_accept_x509(B, bad(1), peer(ip_address('192.0.2.1'),[],utc_time([]),crls([bad])), bad(2), _, _).

	test(crypto_channel_x509_crl_bad_policy, error(domain_error(authenticated_channel_peer,_))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(ip_address('192.0.2.1'),[],utc_time([]),[]), _, _).

	test(crypto_channel_x509_wrong_dns, fail) :-
		credentials(A, Client, _, _, Server, peer(_,Roots,Time), CA),
		authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], peer(dns_name('other.example'),Roots,Time), _, _).

	test(crypto_channel_x509_untrusted_server, fail) :-
		credentials(A, Client, _, _, Server, peer(Name,_,Time), CA),
		authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], peer(Name,[],Time), _, _).

	test(crypto_channel_x509_missing_intermediate, fail) :-
		credentials(A, Client, _, _, Server, ServerPolicy, CA),
		authenticated_channel_initiate_x509(A, [Client,CA], [Server], ServerPolicy, _, _).

	test(crypto_channel_x509_expired, fail) :-
		credentials(A, Client, _, _, Server, peer(Name,Roots,_), CA),
		atom_codes('20360101000000Z', Expired),
		authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], peer(Name,Roots,generalized_time(Expired)), _, _).

	test(crypto_channel_x509_client_as_server, fail) :-
		credentials(_, Client, ClientPolicy, B, Server, _, CA),
		authenticated_channel_initiate_x509(B, [Server,CA], [Client,CA], ClientPolicy, _, _).

	test(crypto_channel_x509_wrong_private_key, fail) :-
		credentials(_, Client, _, B, Server, ServerPolicy, CA),
		authenticated_channel_initiate_x509(B, [Client,CA], [Server,CA], ServerPolicy, _, _).

	test(crypto_channel_x509_wrong_local_role, fail) :-
		credentials(_, _, _, B, Server, ServerPolicy, CA),
		authenticated_channel_initiate_x509(B, [Server,CA], [Server,CA], ServerPolicy, _, _).

	test(crypto_channel_x509_empty_path, fail) :-
		credentials(A, Client, _, _, _, Policy, CA),
		authenticated_channel_initiate_x509(A, [Client,CA], [], Policy, _, _).

	test(crypto_channel_x509_invalid_local_path, fail) :-
		credentials(A, Client, _, _, Server, Policy, CA),
		authenticated_channel_initiate_x509(A, [Client,bad(1)], [Server,CA], Policy, _, _).

	test(crypto_channel_x509_bad_der, fail) :-
		credentials(_, Client, Policy, B, Server, _, CA),
		certificate_offer(Client, CA, authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,_,P,SI)),
		Bad = authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,[[48,0]],P,SI),
		authenticated_channel_accept_x509(B, Server, Policy, Bad, _, _).

	test(crypto_channel_x509_pinned_signature, fail) :-
		credentials(_, Client, Policy, B, Server, _, CA),
		certificate_offer(Client, CA, Offer),
		authenticated_channel_accept_x509(B, Server, Policy, Offer, _, _).

	test(crypto_channel_x509_refuses_pinned_offer, error(domain_error(authenticated_channel_offer, _))) :-
		credentials(_, _, Policy, B, Server, _, _),
		composite_vector(Offer, _, _),
		authenticated_channel_accept_x509(B, Server, Policy, Offer, _, _).

	test(crypto_channel_pinned_refuses_x509_offer, error(domain_error(authenticated_channel_offer, _))) :-
		credentials(_, Client, _, B, _, _, CA),
		composite_identities(_, Alice, _, _),
		certificate_offer(Client, CA, Offer),
		composite_options(Options),
		authenticated_channel_accept(B, Alice, Offer, _, _, Options).

	test(crypto_channel_x509_refuses_pinned_response, error(domain_error(authenticated_channel_response, _))) :-
		composite_vector(_, authenticated_channel_pending(3,xwing,mldsa65_ed25519,I,R,K,P,SI), Response),
		integer::sequence(0, 31, Hash),
		Pending = authenticated_channel_pending(3,xwing,mldsa65_ed25519,x509(Hash,Hash),I,R,K,P,SI),
		authenticated_channel_finalize(Pending, Response, _).

	test(crypto_channel_x509_bad_pending_hash, error(domain_error(authenticated_channel_pending_state, _))) :-
		composite_vector(_, authenticated_channel_pending(3,xwing,mldsa65_ed25519,I,R,K,P,SI), Response),
		authenticated_channel_finalize(authenticated_channel_pending(3,xwing,mldsa65_ed25519,x509([],[]),I,R,K,P,SI), Response, _).

	test(crypto_channel_x509_unbound_name, error(instantiation_error)) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(_,[],bad(1)), _, _).

	test(crypto_channel_x509_bad_policy, error(domain_error(authenticated_channel_peer,bad(1)))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], bad(1), _, _).

	test(crypto_channel_x509_wildcard_reference, error(domain_error(authenticated_channel_peer_name,_))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(dns_name('*.example'),[],bad(1)), _, _).

	test(crypto_channel_x509_empty_path_bad_time, error(domain_error(x509_time,utc_time([])))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(dns_name('example.org'),[],utc_time([])), _, _).

	test(crypto_channel_x509_invalid_time, true(Caught == true)) :-
		credentials(A, Client, _, _, Server, peer(Name,Roots,_), CA),
		catch(authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], peer(Name,Roots,utc_time([])), _, _),
			error(domain_error(x509_time,utc_time([])), logtalk(authenticated_channel_initiate_x509(_,_,_,_,_,_), _)), Caught = true).

	test(crypto_channel_x509_rejects_classical_leaf, fail) :-
		credentials(A, Client, _, _, _, Policy, CA),
		integer::sequence(160, 191, Signer),
		ed25519::public_key(Signer, Key),
		atom_codes('api-1.example', DNS),
		leaf_extensions(server_auth, dns_name(DNS), Extensions),
		issue(5, 66, 68, ed25519, Key, Extensions, Signer, Server),
		authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], Policy, _, _).

	test(crypto_channel_x509_leaf_requirements, deterministic) :-
		credentials(A, Client, _, _, _, Policy, CA),
		composite_identities(_, _, _, Bob),
		integer::sequence(160, 191, Signer),
		atom_codes('api-1.example', DNS),
		leaf_extensions(server_auth, dns_name(DNS), [Usage,Purpose,SAN]),
		x509::encode_extension(extended_key_usage([any_extended_key_usage]), false, Any),
		issue(5, 66, 68, mldsa65_ed25519, Bob, [Usage,Any,SAN], Signer, Wildcard),
		issue(6, 66, 68, mldsa65_ed25519, Bob, [Usage,Purpose], Signer, MissingName),
		issue(7, 66, 68, mldsa65_ed25519, Bob, [Purpose,SAN], Signer, MissingUsage),
		issue(8, 66, 68, mldsa65_ed25519, Bob, [Usage,SAN], Signer, MissingPurpose),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [Wildcard,CA], Policy, _, _),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [MissingName,CA], Policy, _, _),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [MissingUsage,CA], Policy, _, _),
		\+ authenticated_channel_initiate_x509(A, [Client,CA], [MissingPurpose,CA], Policy, _, _).

	test(crypto_channel_x509_same_key, fail) :-
		credentials(A, Client, _, _, _, Policy, CA),
		composite_identities(_, Alice, _, _),
		integer::sequence(160, 191, Signer),
		atom_codes('api-1.example', DNS),
		leaf_extensions(server_auth, dns_name(DNS), Extensions),
		issue(9, 66, 68, mldsa65_ed25519, Alice, Extensions, Signer, Server),
		authenticated_channel_initiate_x509(A, [Client,CA], [Server,CA], Policy, _, _).

	test(crypto_channel_x509_ip_as_dns, error(domain_error(authenticated_channel_peer_name,_))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(dns_name('192.0.2.1'),[],bad(1)), _, _).

	test(crypto_channel_x509_dns_codes, error(domain_error(authenticated_channel_peer_name,dns_name([97])))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(dns_name([97]),[],bad(1)), _, _).

	test(crypto_channel_x509_ip_bytes, error(domain_error(authenticated_channel_peer_name,ip_address([192,0,2,1])))) :-
		integer::sequence(0, 63, B),
		authenticated_channel_accept_x509(B, bad(1), peer(ip_address([192,0,2,1]),[],bad(1)), bad(2), _, _).

	test(crypto_channel_x509_invalid_ip_atom, error(domain_error(authenticated_channel_peer_name,ip_address('[::1]')))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(ip_address('[::1]'),[],bad(1)), _, _).

	test(crypto_channel_x509_partial_offer, error(instantiation_error)) :-
		credentials(_, _, Policy, B, Server, _, _),
		authenticated_channel_accept_x509(B, Server, Policy, authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,_,[],[]), _, _).

	test(crypto_channel_x509_path_type, error(type_error(list(compound),bad))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, bad, [], bad(1), _, _).

	test(crypto_channel_x509_trust_anchor_type, error(type_error(compound,bad))) :-
		integer::sequence(0, 63, A),
		authenticated_channel_initiate_x509(A, [], [], peer(ip_address('192.0.2.1'),[bad],bad(1)), _, _).

	test(crypto_channel_x509_offer_key_size, error(type_error(list(byte,1216),[]))) :-
		credentials(_, _, Policy, B, Server, _, _),
		authenticated_channel_accept_x509(B, Server, Policy, authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,[],[],[]), _, _).

	% auxiliary predicates

	transmit(Sent, Received) :-
		crypto::authenticated_channel_encode(Sent, Bytes),
		crypto::authenticated_channel_decode(Bytes, Received),
		^^assertion(Received == Sent).

	credentials(A, Client, ClientPolicy, B, Server, ServerPolicy, CA) :-
		certificates_(Root, CA, Client, Server),
		!,
		composite_identities(A, _, B, _),
		ClientPolicy = peer(ip_address('192.0.2.1'), [Root], utc_time('270101000000Z')),
		ServerPolicy = peer(dns_name('API-1.Example'), [Root], utc_time('270101000000Z')).

	% Repackage a valid pinned signature with the same keys to test
	% separation between the two version 3 authentication modes.
	certificate_offer(Client, CA, authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,[DER,IssuerDER],P,SI)) :-
		composite_vector(authenticated_channel_offer(3,xwing,mldsa65_ed25519,_,P,SI), _, _),
		x509::generate(Client, DER),
		x509::generate(CA, IssuerDER).

	build_certificates(Root, CA, Client, Server) :-
		integer::sequence(128, 159, RootSeed),
		integer::sequence(160, 191, CASeed),
		ed25519::public_key(RootSeed, RootKey),
		ed25519::public_key(CASeed, CAKey),
		x509::encode_extension(basic_constraints(true,1), true, Constraints),
		x509::encode_extension(key_usage([key_cert_sign,crl_sign]), true, Usage),
		issue(1, 65, 65, ed25519, RootKey, [Constraints,Usage], RootSeed, Root),
		issue(2, 65, 66, ed25519, CAKey, [Constraints,Usage], RootSeed, CA),
		composite_identities(_, Alice, _, Bob),
		leaf_extensions(client_auth, ip_address([192,0,2,1]), ClientExtensions),
		issue(3, 66, 67, mldsa65_ed25519, Alice, ClientExtensions, CASeed, Client),
		atom_codes('api-1.example', DNS),
		leaf_extensions(server_auth, dns_name(DNS), ServerExtensions),
		issue(4, 66, 68, mldsa65_ed25519, Bob, ServerExtensions, CASeed, Server).

	channel_crl(Issuer, First, Number, Entries, CRL) :-
		Last is First + 31,
		integer::sequence(First, Last, Seed),
		atom_codes('270101000000Z', Start),
		atom_codes('270201000000Z', End),
		crypto::x509_crl_issue(Issuer, Seed, integer(Number), utc_time(Start), utc_time(End), Entries, CRL).

	leaf_extensions(Role, Name, [Usage, Purpose, SAN]) :-
		x509::encode_extension(key_usage([digital_signature]), true, Usage),
		x509::encode_extension(extended_key_usage([Role]), false, Purpose),
		x509::encode_extension(subject_alternative_names([Name]), false, SAN).

	issue(N, IssuerCode, SubjectCode, Scheme, Key, Extensions, Signer, Certificate) :-
		crypto::public_key_der(Scheme, Key, DER),
		der::parse(DER, SPKI),
		Issuer = sequence([set_of([sequence([oid([2,5,4,3]),utf8_string([IssuerCode])])])]),
		Subject = sequence([set_of([sequence([oid([2,5,4,3]),utf8_string([SubjectCode])])])]),
		atom_codes('260101000000Z', Start),
		atom_codes('350101000000Z', End),
		TBS = tbs(v3,integer(N),sequence([oid([1,3,101,112])]),Issuer,validity(utc_time(Start),utc_time(End)),Subject,SPKI,none,none,Extensions),
		crypto::x509_sign(TBS, ed25519, Signer, Certificate).

	reissue(certificate(tbs(V,_,A,I,T,S,K,X,Y,E),_), N, Certificate) :-
		integer::sequence(160, 191, CASeed),
		crypto::x509_sign(tbs(V,integer(N),A,I,T,S,K,X,Y,E), ed25519, CASeed, Certificate).

	composite_options([kem(xwing), signature(mldsa65_ed25519)]).

	composite_vector(Offer, Pending, Response) :-
		composite_fixture_(Offer, Pending, Response),
		!.

	composite_identities(A, Alice, B, Bob) :-
		integer::sequence(0, 63, A),
		integer::sequence(64, 127, B),
		composite_vector(_, authenticated_channel_pending(3, xwing, mldsa65_ed25519, Alice, Bob, _, _, _), _).

	% Only the fixture uses deterministic signing. Live handshakes
	% use fresh X-Wing keys, encapsulation randomness and hedged signing.
	build_composite_vector(Offer, Pending, Response) :-
		integer::sequence(0, 63, A),
		integer::sequence(64, 127, B),
		mldsa65_ed25519::public_key(A, Alice),
		mldsa65_ed25519::public_key(B, Bob),
		hybrid_vector(authenticated_channel_pending(2, xwing, _, _, Seed, P, _), authenticated_channel_response(2, xwing, _, C, _, _)),
		atom_codes('logtalk-crypto-authenticated-channel-v3-xwing-mldsa65_ed25519', Label),
		append([Label, [0], Alice, Bob, P], SignedOffer),
		mldsa65_ed25519::sign(A, SignedOffer, SI, [deterministic(true)]),
		append([Label, [1], Alice, Bob, P, C, SI], SignedResponse),
		mldsa65_ed25519::sign(B, SignedResponse, SR, [deterministic(true)]),
		hex_bytes('982efdc535ec773926f01eacf9f8bb2acb873221ba3660bf82d9d2d5aae7e568', Tag),
		Offer = authenticated_channel_offer(3, xwing, mldsa65_ed25519, Alice, P, SI),
		Pending = authenticated_channel_pending(3, xwing, mldsa65_ed25519, Alice, Bob, Seed, P, SI),
		Response = authenticated_channel_response(3, xwing, mldsa65_ed25519, Bob, C, SR, Tag).

	tamper_components([First| Rest], [Changed| Rest], BadEd) :-
		Changed is xor(First, 1),
		flip_last_byte([First| Rest], BadEd).

	hybrid_vector(Pending, Response) :-
		hybrid_fixture_(Pending, Response),
		!.

	hybrid_channels(Initiator, Responder) :-
		identity_keys(A, Alice, B, Bob),
		authenticated_channel_initiate(A, Bob, SentOffer, Pending, [kem(xwing)]),
		transmit(SentOffer, Offer),
		authenticated_channel_accept(B, Alice, Offer, SentResponse, Responder, [kem(xwing)]),
		transmit(SentResponse, Response),
		authenticated_channel_finalize(Pending, Response, Initiator).

	% Appendix C, first X-Wing vector, combined with the test identities.
	build_hybrid_vector(Pending, Response) :-
		identity_keys(_, Alice, _, Bob),
		hex_bytes('7f9c2ba4e88f827d616045507605853ed73b8093f6efbc88eb1a6eacfa66ef26', Seed),
		hex_bytes('3cb1eea988004b93103cfb0aeefd2a686e01fa4a58e8a3639ca8a1e3f9ae57e235b8cc873c23dc62b8d260169afa2f75ab916a58d974918835d25e6a435085b2', Coins),
		crypto::xwing_public_key(Seed, Public),
		crypto << (::xwing_decode_key(Public, DecodedKey)),
		crypto << (::xwing_encapsulate_derand(DecodedKey, Coins, Ciphertext, _)),
		hex_bytes('b5e8f1c4de59e7f72da20b468367de7b601341addfcd6d0da353270c5a29af3576a66122e93a8fd17ddfc4ea0d1ecb12826896d2b3032dda887dc12a8f647209', SI),
		hex_bytes('d87c59d318bfa46bc78c1f879d2f61cdf7c4bf19540ff0bb4cd9f6c8ad48d9710b1824d4045df2312125443b5c554a4687ada084602e2adc8033b55d210c2c00', SR),
		hex_bytes('fadd7d459a417dc848378d237cdfef25962ded204fae76209e688ac8bec3834c', Tag),
		Pending = authenticated_channel_pending(2, xwing, Alice, Bob, Seed, Public, SI),
		Response = authenticated_channel_response(2, xwing, Bob, Ciphertext, SR, Tag).


	setup_channels(AliceChannel, BobChannel) :-
		channel_fixture_(_Offer, _PendingState, _Response, AliceChannel, BobChannel),
		!.

	build_channels(Offer, PendingState, Response, AliceChannel, BobChannel) :-
		identity_keys(AliceSeed, AlicePublicKey, BobSeed, BobPublicKey),
		authenticated_channel_initiate(AliceSeed, BobPublicKey, Offer, PendingState),
		authenticated_channel_accept(BobSeed, AlicePublicKey, Offer, Response, BobChannel),
		authenticated_channel_finalize(PendingState, Response, AliceChannel).

	identity_keys(AliceSeed, AlicePublicKey, BobSeed, BobPublicKey) :-
		hex_bytes('9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60', AliceSeed),
		hex_bytes('d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a', AlicePublicKey),
		hex_bytes('4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb', BobSeed),
		hex_bytes('3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c', BobPublicKey).

	third_identity(Seed, PublicKey) :-
		hex_bytes('c5aa8df43f9f837bedb7442f31dcb7b166d38535076f094b85ce3a2e0b4458f7', Seed),
		hex_bytes('fc51cd8e6218a1a38da47ed00230f0580816ed13ba3303ac5deb911548908025', PublicKey).

	flip_last_byte(Bytes, TamperedBytes) :-
		append(Prefix, [Last], Bytes),
		!,
		TamperedLast is xor(Last, 1),
		append(Prefix, [TamperedLast], TamperedBytes).

	low_order_public_key([0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0]).

	protocol_label([108,111,103,116,97,108,107,45,99,114,121,112,116,111,45,97,117,116,104,101,110,116,105,99,97,116,101,100,45,99,104,97,110,110,101,108,45,118,49]).

:- end_object.
