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


:- object(sha1,
	implements([hash_digest_protocol, hash_state_protocol])).

	:- info([
		version is 1:5:0,
		author is 'Paulo Moura',
		date is 2026-10-12,
		comment is 'SHA-1 hash function.',
		see_also is [md5, sha256, sha224]
	]).

	:- uses(byte_order, [
		bytes_to_integer/3, integer_to_bytes/5
	]).

	:- uses(hash_common_32, [
		pad_md_tail/5, bytes_hex/2, add32/3, rol32/3
	]).

	:- uses(list, [
		append/3, length/2, take/4
	]).

	digest(Bytes, DigestBytes) :-
		length(Bytes, Length),
		sha1_consume_blocks(Bytes, 0x67452301, 0xEFCDAB89, 0x98BADCFE, 0x10325476, 0xC3D2E1F0, S0, S1, S2, S3, S4, Tail),
		pad_md_tail(big, Tail, Length, 8, PaddedTail),
		sha1_blocks(PaddedTail, S0, S1, S2, S3, S4, H0, H1, H2, H3, H4),
		integer_to_bytes(big, 4, H0, DigestBytes, B1),
		integer_to_bytes(big, 4, H1, B1, B2),
		integer_to_bytes(big, 4, H2, B2, B3),
		integer_to_bytes(big, 4, H3, B3, B4),
		integer_to_bytes(big, 4, H4, B4, []).

	digest_size(20).

	block_size(64).

	hash(Bytes, Hash) :-
		digest(Bytes, DigestBytes),
		bytes_hex(DigestBytes, Hash).

	% the state buffers the at-most-63 leftover bytes that do not yet form a
	% complete 64-byte block; Length is the total number of bytes seen so
	% far, needed only for the MD padding appended to the final, partial
	% block at finalization
	new_hash_state(state([], 0, 0x67452301, 0xEFCDAB89, 0x98BADCFE, 0x10325476, 0xC3D2E1F0)).

	update_hash_state(state(Buffer0, Length0, H0_0, H1_0, H2_0, H3_0, H4_0), Bytes, state(Buffer1, Length1, H0_1, H1_1, H2_1, H3_1, H4_1)) :-
		append(Buffer0, Bytes, Combined),
		length(Bytes, BytesLength),
		Length1 is Length0 + BytesLength,
		sha1_consume_blocks(Combined, H0_0, H1_0, H2_0, H3_0, H4_0, H0_1, H1_1, H2_1, H3_1, H4_1, Buffer1).

	final_hash_state(state(Buffer, Length, H0, H1, H2, H3, H4), Hash) :-
		pad_md_tail(big, Buffer, Length, 8, PaddedTail),
		sha1_blocks(PaddedTail, H0, H1, H2, H3, H4, FH0, FH1, FH2, FH3, FH4),
		integer_to_bytes(big, 4, FH0, DigestBytes, B1),
		integer_to_bytes(big, 4, FH1, B1, B2),
		integer_to_bytes(big, 4, FH2, B2, B3),
		integer_to_bytes(big, 4, FH3, B3, B4),
		integer_to_bytes(big, 4, FH4, B4, []),
		bytes_hex(DigestBytes, Hash).

	sha1_consume_blocks(Bytes, H0_0, H1_0, H2_0, H3_0, H4_0, H0, H1, H2, H3, H4, Tail) :-
		take(64, Bytes, Block, Rest),
		!,
		block_words_be(Block, Words0, Tail0),
		extend_sha1_words(64, Words0, Tail0),
		sha1_rounds(0, Words0, H0_0, H1_0, H2_0, H3_0, H4_0, A, B, C, D, E),
		add32(H0_0, A, H0_1),
		add32(H1_0, B, H1_1),
		add32(H2_0, C, H2_1),
		add32(H3_0, D, H3_1),
		add32(H4_0, E, H4_1),
		sha1_consume_blocks(Rest, H0_1, H1_1, H2_1, H3_1, H4_1, H0, H1, H2, H3, H4, Tail).
	sha1_consume_blocks(Bytes, H0, H1, H2, H3, H4, H0, H1, H2, H3, H4, Bytes).

	sha1_blocks([], H0, H1, H2, H3, H4, H0, H1, H2, H3, H4).
	sha1_blocks([Byte| Bytes], H0_0, H1_0, H2_0, H3_0, H4_0, H0, H1, H2, H3, H4) :-
		take(64, [Byte| Bytes], Block, Rest),
		block_words_be(Block, Words0, Tail0),
		extend_sha1_words(64, Words0, Tail0),
		sha1_rounds(0, Words0, H0_0, H1_0, H2_0, H3_0, H4_0, A, B, C, D, E),
		add32(H0_0, A, H0_1),
		add32(H1_0, B, H1_1),
		add32(H2_0, C, H2_1),
		add32(H3_0, D, H3_1),
		add32(H4_0, E, H4_1),
		sha1_blocks(Rest, H0_1, H1_1, H2_1, H3_1, H4_1, H0, H1, H2, H3, H4).

	sha1_rounds(80, _, A, B, C, D, E, A, B, C, D, E) :-
		!.
	sha1_rounds(I, [WI| W], A0, B0, C0, D0, E0, A, B, C, D, E) :-
		sha1_f_k(I, B0, C0, D0, F, K),
		rol32(A0, 5, RA),
		T is (RA + F + E0 + K + WI) /\ 0xFFFFFFFF,
		rol32(B0, 30, C1),
		NextI is I + 1,
		sha1_rounds(NextI, W, T, A0, C1, C0, D0, A, B, C, D, E).

	sha1_f_k(I, B, C, D, F, K) :-
		(	I < 20 ->
			F is ((B /\ C) \/ ((\ B) /\ D)) /\ 0xFFFFFFFF,
			K = 0x5A827999
		;	I < 40 ->
			F is xor(B, xor(C, D)) /\ 0xFFFFFFFF,
			K = 0x6ED9EBA1
		;	I < 60 ->
			F is ((B /\ C) \/ (B /\ D) \/ (C /\ D)) /\ 0xFFFFFFFF,
			K = 0x8F1BBCDC
		;	F is xor(B, xor(C, D)) /\ 0xFFFFFFFF,
			K = 0xCA62C1D6
		).

	extend_sha1_words(0, _, []) :-
		!.
	extend_sha1_words(Count, [W16| Window], [Word| Tail]) :-
		Window = [_, W14, _, _, _, _, _, W8, _, _, _, _, W3| _],
		Temp is xor(W3, xor(W8, xor(W14, W16))),
		rol32(Temp, 1, Word),
		NextCount is Count - 1,
		extend_sha1_words(NextCount, Window, Tail).

	block_words_be([], Tail, Tail).
	block_words_be([B0, B1, B2, B3| Bytes], [Word| Words], Tail) :-
		bytes_to_integer(big, [B0, B1, B2, B3], Word),
		block_words_be(Bytes, Words, Tail).

:- end_object.


:- object(sha256,
	implements([hash_digest_protocol, hash_state_protocol])).

	:- info([
		version is 1:5:0,
		author is 'Paulo Moura',
		date is 2026-10-12,
		comment is 'SHA-256 hash function.',
		see_also is [md5, sha1, sha224]
	]).

	:- uses(byte_order, [
		bytes_to_integer/3, integer_to_bytes/5
	]).

	:- uses(hash_common_32, [
		pad_md_tail/5, bytes_hex/2, add32/3, ror32/3
	]).

	:- uses(list, [
		append/3, length/2, take/4
	]).

	digest(Bytes, DigestBytes) :-
		length(Bytes, Length),
		sha256_consume_blocks(Bytes, [0x6A09E667,0xBB67AE85,0x3C6EF372,0xA54FF53A,0x510E527F,0x9B05688C,0x1F83D9AB,0x5BE0CD19], State0, Tail),
		pad_md_tail(big, Tail, Length, 8, PaddedTail),
		sha256_blocks(PaddedTail, State0, State),
		state_bytes(State, DigestBytes).

	digest_size(32).

	block_size(64).

	hash(Bytes, Hash) :-
		digest(Bytes, DigestBytes),
		bytes_hex(DigestBytes, Hash).

	% the state buffers the at-most-63 leftover bytes that do not yet form a
	% complete 64-byte block; Length is the total number of bytes seen so
	% far, needed only for the MD padding appended to the final, partial
	% block at finalization
	new_hash_state(state([], 0, [0x6A09E667,0xBB67AE85,0x3C6EF372,0xA54FF53A,0x510E527F,0x9B05688C,0x1F83D9AB,0x5BE0CD19])).

	update_hash_state(state(Buffer0, Length0, State0), Bytes, state(Buffer1, Length1, State1)) :-
		append(Buffer0, Bytes, Combined),
		length(Bytes, BytesLength),
		Length1 is Length0 + BytesLength,
		sha256_consume_blocks(Combined, State0, State1, Buffer1).

	final_hash_state(state(Buffer, Length, State), Hash) :-
		pad_md_tail(big, Buffer, Length, 8, PaddedTail),
		sha256_blocks(PaddedTail, State, FinalState),
		state_bytes(FinalState, DigestBytes),
		bytes_hex(DigestBytes, Hash).

	sha256_consume_blocks(Bytes, State0, State, Tail) :-
		take(64, Bytes, Block, Rest),
		!,
		block_words_be(Block, Words0, Tail0),
		extend_sha256_words(48, Words0, Tail0),
		sha256_compress(Words0, State0, State1),
		sha256_consume_blocks(Rest, State1, State, Tail).
	sha256_consume_blocks(Bytes, State, State, Bytes).

	sha256_blocks([], State, State).
	sha256_blocks([Byte| Bytes], State0, State) :-
		take(64, [Byte| Bytes], Block, Rest),
		block_words_be(Block, Words0, Tail0),
		extend_sha256_words(48, Words0, Tail0),
		sha256_compress(Words0, State0, State1),
		sha256_blocks(Rest, State1, State).

	sha256_compress(W, [A0,B0,C0,D0,E0,F0,G0,H0], [A,B,C,D,E,F,G,H]) :-
		sha256_rounds(0, W, A0, B0, C0, D0, E0, F0, G0, H0, A1, B1, C1, D1, E1, F1, G1, H1),
		add32(A0, A1, A),
		add32(B0, B1, B),
		add32(C0, C1, C),
		add32(D0, D1, D),
		add32(E0, E1, E),
		add32(F0, F1, F),
		add32(G0, G1, G),
		add32(H0, H1, H).

	sha256_rounds(64, _, A, B, C, D, E, F, G, H, A, B, C, D, E, F, G, H) :-
		!.
	sha256_rounds(I, [WI| W], A0, B0, C0, D0, E0, F0, G0, H0, A, B, C, D, E, F, G, H) :-
		sha256_k(I, KI),
		sha256_sigma1(E0, S1),
		Ch is xor((E0 /\ F0), ((\ E0) /\ G0)) /\ 0xFFFFFFFF,
		T1 is (H0 + S1 + Ch + KI + WI) /\ 0xFFFFFFFF,
		sha256_sigma0(A0, S0),
		Maj is ((A0 /\ B0) \/ (A0 /\ C0) \/ (B0 /\ C0)) /\ 0xFFFFFFFF,
		T2 is (S0 + Maj) /\ 0xFFFFFFFF,
		A1 is (T1 + T2) /\ 0xFFFFFFFF,
		E1 is (D0 + T1) /\ 0xFFFFFFFF,
		NextI is I + 1,
		sha256_rounds(NextI, W, A1, A0, B0, C0, E1, E0, F0, G0, A, B, C, D, E, F, G, H).

	sha256_sigma0(X, Sigma) :-
		ror32(X, 2, A),
		ror32(X, 13, B),
		ror32(X, 22, C),
		Sigma is xor(A, xor(B, C)) /\ 0xFFFFFFFF.

	sha256_sigma1(X, Sigma) :-
		ror32(X, 6, A),
		ror32(X, 11, B),
		ror32(X, 25, C),
		Sigma is xor(A, xor(B, C)) /\ 0xFFFFFFFF.

	sha256_gamma0(X, Gamma) :-
		ror32(X, 7, A),
		ror32(X, 18, B),
		C is X >> 3,
		Gamma is xor(A, xor(B, C)) /\ 0xFFFFFFFF.

	sha256_gamma1(X, Gamma) :-
		ror32(X, 17, A),
		ror32(X, 19, B),
		C is X >> 10,
		Gamma is xor(A, xor(B, C)) /\ 0xFFFFFFFF.

	extend_sha256_words(0, _, []) :-
		!.
	extend_sha256_words(Count, [W16| Window], [Word| Tail]) :-
		Window = [W15, _, _, _, _, _, _, _, W7, _, _, _, _, W2| _],
		sha256_gamma1(W2, G1),
		sha256_gamma0(W15, G0),
		Word is (G1 + W7 + G0 + W16) /\ 0xFFFFFFFF,
		NextCount is Count - 1,
		extend_sha256_words(NextCount, Window, Tail).

	state_bytes([], []).
	state_bytes([Word| Words], Bytes) :-
		integer_to_bytes(big, 4, Word, Bytes, RestBytes),
		state_bytes(Words, RestBytes).

	sha256_k( 0, 0x428A2F98).
	sha256_k( 1, 0x71374491).
	sha256_k( 2, 0xB5C0FBCF).
	sha256_k( 3, 0xE9B5DBA5).
	sha256_k( 4, 0x3956C25B).
	sha256_k( 5, 0x59F111F1).
	sha256_k( 6, 0x923F82A4).
	sha256_k( 7, 0xAB1C5ED5).
	sha256_k( 8, 0xD807AA98).
	sha256_k( 9, 0x12835B01).
	sha256_k(10, 0x243185BE).
	sha256_k(11, 0x550C7DC3).
	sha256_k(12, 0x72BE5D74).
	sha256_k(13, 0x80DEB1FE).
	sha256_k(14, 0x9BDC06A7).
	sha256_k(15, 0xC19BF174).
	sha256_k(16, 0xE49B69C1).
	sha256_k(17, 0xEFBE4786).
	sha256_k(18, 0x0FC19DC6).
	sha256_k(19, 0x240CA1CC).
	sha256_k(20, 0x2DE92C6F).
	sha256_k(21, 0x4A7484AA).
	sha256_k(22, 0x5CB0A9DC).
	sha256_k(23, 0x76F988DA).
	sha256_k(24, 0x983E5152).
	sha256_k(25, 0xA831C66D).
	sha256_k(26, 0xB00327C8).
	sha256_k(27, 0xBF597FC7).
	sha256_k(28, 0xC6E00BF3).
	sha256_k(29, 0xD5A79147).
	sha256_k(30, 0x06CA6351).
	sha256_k(31, 0x14292967).
	sha256_k(32, 0x27B70A85).
	sha256_k(33, 0x2E1B2138).
	sha256_k(34, 0x4D2C6DFC).
	sha256_k(35, 0x53380D13).
	sha256_k(36, 0x650A7354).
	sha256_k(37, 0x766A0ABB).
	sha256_k(38, 0x81C2C92E).
	sha256_k(39, 0x92722C85).
	sha256_k(40, 0xA2BFE8A1).
	sha256_k(41, 0xA81A664B).
	sha256_k(42, 0xC24B8B70).
	sha256_k(43, 0xC76C51A3).
	sha256_k(44, 0xD192E819).
	sha256_k(45, 0xD6990624).
	sha256_k(46, 0xF40E3585).
	sha256_k(47, 0x106AA070).
	sha256_k(48, 0x19A4C116).
	sha256_k(49, 0x1E376C08).
	sha256_k(50, 0x2748774C).
	sha256_k(51, 0x34B0BCB5).
	sha256_k(52, 0x391C0CB3).
	sha256_k(53, 0x4ED8AA4A).
	sha256_k(54, 0x5B9CCA4F).
	sha256_k(55, 0x682E6FF3).
	sha256_k(56, 0x748F82EE).
	sha256_k(57, 0x78A5636F).
	sha256_k(58, 0x84C87814).
	sha256_k(59, 0x8CC70208).
	sha256_k(60, 0x90BEFFFA).
	sha256_k(61, 0xA4506CEB).
	sha256_k(62, 0xBEF9A3F7).
	sha256_k(63, 0xC67178F2).

	block_words_be([], Tail, Tail).
	block_words_be([B0, B1, B2, B3| Bytes], [Word| Words], Tail) :-
		bytes_to_integer(big, [B0, B1, B2, B3], Word),
		block_words_be(Bytes, Words, Tail).

:- end_object.


:- object(sha224,
	implements([hash_digest_protocol, hash_state_protocol])).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-10-12,
		comment is 'SHA-224 hash function.',
		see_also is [sha256, sha1, sha384]
	]).

	:- uses(byte_order, [
		bytes_to_integer/3, integer_to_bytes/5
	]).

	:- uses(hash_common_32, [
		pad_md_tail/5, bytes_hex/2, add32/3, ror32/3
	]).

	:- uses(list, [
		append/3, length/2, take/4
	]).

	digest(Bytes, DigestBytes) :-
		length(Bytes, Length),
		sha224_consume_blocks(Bytes, [0xC1059ED8,0x367CD507,0x3070DD17,0xF70E5939,0xFFC00B31,0x68581511,0x64F98FA7,0xBEFA4FA4], State0, Tail),
		pad_md_tail(big, Tail, Length, 8, PaddedTail),
		sha224_blocks(PaddedTail, State0, State),
		sha224_state_bytes(State, DigestBytes).

	digest_size(28).

	block_size(64).

	hash(Bytes, Hash) :-
		digest(Bytes, DigestBytes),
		bytes_hex(DigestBytes, Hash).

	% the state buffers the at-most-63 leftover bytes that do not yet form a
	% complete 64-byte block; Length is the total number of bytes seen so
	% far, needed only for the MD padding appended to the final, partial
	% block at finalization
	new_hash_state(state([], 0, [0xC1059ED8,0x367CD507,0x3070DD17,0xF70E5939,0xFFC00B31,0x68581511,0x64F98FA7,0xBEFA4FA4])).

	update_hash_state(state(Buffer0, Length0, State0), Bytes, state(Buffer1, Length1, State1)) :-
		append(Buffer0, Bytes, Combined),
		length(Bytes, BytesLength),
		Length1 is Length0 + BytesLength,
		sha224_consume_blocks(Combined, State0, State1, Buffer1).

	final_hash_state(state(Buffer, Length, State), Hash) :-
		pad_md_tail(big, Buffer, Length, 8, PaddedTail),
		sha224_blocks(PaddedTail, State, FinalState),
		sha224_state_bytes(FinalState, DigestBytes),
		bytes_hex(DigestBytes, Hash).

	sha224_consume_blocks(Bytes, State0, State, Tail) :-
		take(64, Bytes, Block, Rest),
		!,
		block_words_be(Block, Words0, Tail0),
		extend_sha224_words(48, Words0, Tail0),
		sha224_compress(Words0, State0, State1),
		sha224_consume_blocks(Rest, State1, State, Tail).
	sha224_consume_blocks(Bytes, State, State, Bytes).

	sha224_blocks([], State, State).
	sha224_blocks([Byte| Bytes], State0, State) :-
		take(64, [Byte| Bytes], Block, Rest),
		block_words_be(Block, Words0, Tail0),
		extend_sha224_words(48, Words0, Tail0),
		sha224_compress(Words0, State0, State1),
		sha224_blocks(Rest, State1, State).

	sha224_compress(W, [A0,B0,C0,D0,E0,F0,G0,H0], [A,B,C,D,E,F,G,H]) :-
		sha224_rounds(0, W, A0, B0, C0, D0, E0, F0, G0, H0, A1, B1, C1, D1, E1, F1, G1, H1),
		add32(A0, A1, A),
		add32(B0, B1, B),
		add32(C0, C1, C),
		add32(D0, D1, D),
		add32(E0, E1, E),
		add32(F0, F1, F),
		add32(G0, G1, G),
		add32(H0, H1, H).

	sha224_rounds(64, _, A, B, C, D, E, F, G, H, A, B, C, D, E, F, G, H) :-
		!.
	sha224_rounds(I, [WI| W], A0, B0, C0, D0, E0, F0, G0, H0, A, B, C, D, E, F, G, H) :-
		sha224_k(I, KI),
		sha224_sigma1(E0, S1),
		Ch is xor((E0 /\ F0), ((\ E0) /\ G0)) /\ 0xFFFFFFFF,
		T1 is (H0 + S1 + Ch + KI + WI) /\ 0xFFFFFFFF,
		sha224_sigma0(A0, S0),
		Maj is ((A0 /\ B0) \/ (A0 /\ C0) \/ (B0 /\ C0)) /\ 0xFFFFFFFF,
		T2 is (S0 + Maj) /\ 0xFFFFFFFF,
		A1 is (T1 + T2) /\ 0xFFFFFFFF,
		E1 is (D0 + T1) /\ 0xFFFFFFFF,
		NextI is I + 1,
		sha224_rounds(NextI, W, A1, A0, B0, C0, E1, E0, F0, G0, A, B, C, D, E, F, G, H).

	sha224_sigma0(X, Sigma) :-
		ror32(X, 2, A),
		ror32(X, 13, B),
		ror32(X, 22, C),
		Sigma is xor(A, xor(B, C)) /\ 0xFFFFFFFF.

	sha224_sigma1(X, Sigma) :-
		ror32(X, 6, A),
		ror32(X, 11, B),
		ror32(X, 25, C),
		Sigma is xor(A, xor(B, C)) /\ 0xFFFFFFFF.

	sha224_gamma0(X, Gamma) :-
		ror32(X, 7, A),
		ror32(X, 18, B),
		C is X >> 3,
		Gamma is xor(A, xor(B, C)) /\ 0xFFFFFFFF.

	sha224_gamma1(X, Gamma) :-
		ror32(X, 17, A),
		ror32(X, 19, B),
		C is X >> 10,
		Gamma is xor(A, xor(B, C)) /\ 0xFFFFFFFF.

	extend_sha224_words(0, _, []) :-
		!.
	extend_sha224_words(Count, [W16| Window], [Word| Tail]) :-
		Window = [W15, _, _, _, _, _, _, _, W7, _, _, _, _, W2| _],
		sha224_gamma1(W2, G1),
		sha224_gamma0(W15, G0),
		Word is (G1 + W7 + G0 + W16) /\ 0xFFFFFFFF,
		NextCount is Count - 1,
		extend_sha224_words(NextCount, Window, Tail).

	% SHA-224 truncates the final hash value to the first seven 32-bit
	% words (28 bytes), omitting H(N)7
	sha224_state_bytes([W0, W1, W2, W3, W4, W5, W6| _], DigestBytes) :-
		integer_to_bytes(big, 4, W0, DigestBytes, B1),
		integer_to_bytes(big, 4, W1, B1, B2),
		integer_to_bytes(big, 4, W2, B2, B3),
		integer_to_bytes(big, 4, W3, B3, B4),
		integer_to_bytes(big, 4, W4, B4, B5),
		integer_to_bytes(big, 4, W5, B5, B6),
		integer_to_bytes(big, 4, W6, B6, []).

	sha224_k( 0, 0x428A2F98).
	sha224_k( 1, 0x71374491).
	sha224_k( 2, 0xB5C0FBCF).
	sha224_k( 3, 0xE9B5DBA5).
	sha224_k( 4, 0x3956C25B).
	sha224_k( 5, 0x59F111F1).
	sha224_k( 6, 0x923F82A4).
	sha224_k( 7, 0xAB1C5ED5).
	sha224_k( 8, 0xD807AA98).
	sha224_k( 9, 0x12835B01).
	sha224_k(10, 0x243185BE).
	sha224_k(11, 0x550C7DC3).
	sha224_k(12, 0x72BE5D74).
	sha224_k(13, 0x80DEB1FE).
	sha224_k(14, 0x9BDC06A7).
	sha224_k(15, 0xC19BF174).
	sha224_k(16, 0xE49B69C1).
	sha224_k(17, 0xEFBE4786).
	sha224_k(18, 0x0FC19DC6).
	sha224_k(19, 0x240CA1CC).
	sha224_k(20, 0x2DE92C6F).
	sha224_k(21, 0x4A7484AA).
	sha224_k(22, 0x5CB0A9DC).
	sha224_k(23, 0x76F988DA).
	sha224_k(24, 0x983E5152).
	sha224_k(25, 0xA831C66D).
	sha224_k(26, 0xB00327C8).
	sha224_k(27, 0xBF597FC7).
	sha224_k(28, 0xC6E00BF3).
	sha224_k(29, 0xD5A79147).
	sha224_k(30, 0x06CA6351).
	sha224_k(31, 0x14292967).
	sha224_k(32, 0x27B70A85).
	sha224_k(33, 0x2E1B2138).
	sha224_k(34, 0x4D2C6DFC).
	sha224_k(35, 0x53380D13).
	sha224_k(36, 0x650A7354).
	sha224_k(37, 0x766A0ABB).
	sha224_k(38, 0x81C2C92E).
	sha224_k(39, 0x92722C85).
	sha224_k(40, 0xA2BFE8A1).
	sha224_k(41, 0xA81A664B).
	sha224_k(42, 0xC24B8B70).
	sha224_k(43, 0xC76C51A3).
	sha224_k(44, 0xD192E819).
	sha224_k(45, 0xD6990624).
	sha224_k(46, 0xF40E3585).
	sha224_k(47, 0x106AA070).
	sha224_k(48, 0x19A4C116).
	sha224_k(49, 0x1E376C08).
	sha224_k(50, 0x2748774C).
	sha224_k(51, 0x34B0BCB5).
	sha224_k(52, 0x391C0CB3).
	sha224_k(53, 0x4ED8AA4A).
	sha224_k(54, 0x5B9CCA4F).
	sha224_k(55, 0x682E6FF3).
	sha224_k(56, 0x748F82EE).
	sha224_k(57, 0x78A5636F).
	sha224_k(58, 0x84C87814).
	sha224_k(59, 0x8CC70208).
	sha224_k(60, 0x90BEFFFA).
	sha224_k(61, 0xA4506CEB).
	sha224_k(62, 0xBEF9A3F7).
	sha224_k(63, 0xC67178F2).

	block_words_be([], Tail, Tail).
	block_words_be([B0, B1, B2, B3| Bytes], [Word| Words], Tail) :-
		bytes_to_integer(big, [B0, B1, B2, B3], Word),
		block_words_be(Bytes, Words, Tail).

:- end_object.
