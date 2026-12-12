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


:- object(sha2_64_bounded(_Variant_),
	implements([hash_digest_protocol, hash_state_protocol])).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-12,
		comment is 'SHA-384 and SHA-512 using pairs of 32-bit words.',
		parameters is ['Variant' - 'Either sha384 or sha512.']
	]).

	:- uses(byte_order, [
		bytes_to_integer/3, integer_to_bytes/5
	]).

	:- uses(hash_common_32, [
		bytes_hex/2
	]).

	:- uses(list, [
		append/3, length/2, take/4
	]).

	digest(Bytes, Digest) :-
		new_hash_state(State),
		update_hash_state(State, Bytes, Updated),
		finish_state(Updated, Digest).

	hash(Bytes, Hash) :-
		digest(Bytes, Digest),
		bytes_hex(Digest, Hash).

	block_size(128).

	digest_size(Size) :-
		variant_size(_Variant_, Size).

	variant_size(sha384, 48).
	variant_size(sha512, 64).

	new_hash_state(state([], 0, Words)) :-
		initial_state(_Variant_, Words).

	update_hash_state(state(Buffer, Length, Words), Bytes, state(Remaining, NewLength, NewWords)) :-
		append(Buffer, Bytes, Combined),
		length(Bytes, Added),
		NewLength is Length + Added,
		consume_blocks(Combined, Words, NewWords, Remaining).

	final_hash_state(State, Hash) :-
		finish_state(State, Digest),
		bytes_hex(Digest, Hash).

	finish_state(state(Buffer, Length, Words), Digest) :-
		length(Buffer, TailLength),
		ZeroCount is (112 - ((TailLength + 1) mod 128) + 128) mod 128,
		BitLength is Length * 8,
		integer_to_bytes(big, 8, BitLength, LengthBytes, []),
		zero_bytes(ZeroCount, Zeros, [0, 0, 0, 0, 0, 0, 0, 0| LengthBytes]),
		append(Buffer, [0x80| Zeros], Padded),
		consume_blocks(Padded, Words, FinalWords, []),
		digest_size(Size),
		WordCount is Size // 8,
		state_bytes(WordCount, FinalWords, Digest).

	zero_bytes(0, Tail, Tail) :-
		!.
	zero_bytes(Count, [0| Zeros], Tail) :-
		Next is Count - 1,
		zero_bytes(Next, Zeros, Tail).

	consume_blocks(Bytes, Words, FinalWords, Tail) :-
		take(128, Bytes, Block, Remaining),
		!,
		block_words(Block, Schedule, ScheduleTail),
		extend_words(64, Schedule, ScheduleTail),
		compress(Schedule, Words, Updated),
		consume_blocks(Remaining, Updated, FinalWords, Tail).
	consume_blocks(Bytes, Words, Words, Bytes).

	block_words([], Tail, Tail).
	block_words([Byte1, Byte2, Byte3, Byte4, Byte5, Byte6, Byte7, Byte8| Bytes], [word(High, Low)| Words], Tail) :-
		bytes_to_integer(big, [Byte1, Byte2, Byte3, Byte4], High),
		bytes_to_integer(big, [Byte5, Byte6, Byte7, Byte8], Low),
		block_words(Bytes, Words, Tail).

	extend_words(0, _, []) :-
		!.
	extend_words(Count, [SixteenBack| Window], [Word| Tail]) :-
		Window = [FifteenBack, _, _, _, _, _, _, _, SevenBack, _, _, _, _, TwoBack| _],
		small_sigma0(FifteenBack, FirstSigma),
		small_sigma1(TwoBack, SecondSigma),
		add_word(SixteenBack, FirstSigma, FirstSum),
		add_word(FirstSum, SevenBack, SecondSum),
		add_word(SecondSum, SecondSigma, Word),
		Next is Count - 1,
		extend_words(Next, Window, Tail).

	compress(Schedule, Initial, Final) :-
		rounds(0, Schedule, Initial, Working),
		add_states(Initial, Working, Final).

	rounds(80, _, State, State) :-
		!.
	rounds(Index, [Word| Words], [First, Second, Third, Fourth, Fifth, Sixth, Seventh, Eighth], Final) :-
		round_constant(Index, Constant),
		large_sigma1(Fifth, Sigma1),
		and_word(Fifth, Sixth, ChoiceLeft),
		not_word(Fifth, NotFifth),
		and_word(NotFifth, Seventh, ChoiceRight),
		xor_word(ChoiceLeft, ChoiceRight, Choice),
		add_word(Eighth, Sigma1, Sum1),
		add_word(Sum1, Choice, Sum2),
		add_word(Sum2, Constant, Sum3),
		add_word(Sum3, Word, Temporary1),
		large_sigma0(First, Sigma0),
		and_word(First, Second, Majority1),
		and_word(First, Third, Majority2),
		and_word(Second, Third, Majority3),
		xor_word(Majority1, Majority2, Majority12),
		xor_word(Majority12, Majority3, Majority),
		add_word(Sigma0, Majority, Temporary2),
		add_word(Temporary1, Temporary2, NewFirst),
		add_word(Fourth, Temporary1, NewFifth),
		Next is Index + 1,
		rounds(Next, Words, [NewFirst, First, Second, Third, NewFifth, Fifth, Sixth, Seventh], Final).

	add_states([], [], []).
	add_states([Left| Lefts], [Right| Rights], [Sum| Sums]) :-
		add_word(Left, Right, Sum),
		add_states(Lefts, Rights, Sums).

	add_word(word(LeftHigh, LeftLow), word(RightHigh, RightLow), word(High, Low)) :-
		LowSum is LeftLow + RightLow,
		Low is LowSum /\ 0xFFFFFFFF,
		High is (LeftHigh + RightHigh + (LowSum >> 32)) /\ 0xFFFFFFFF.

	and_word(word(LeftHigh, LeftLow), word(RightHigh, RightLow), word(High, Low)) :-
		High is LeftHigh /\ RightHigh,
		Low is LeftLow /\ RightLow.

	xor_word(word(LeftHigh, LeftLow), word(RightHigh, RightLow), word(High, Low)) :-
		High is xor(LeftHigh, RightHigh),
		Low is xor(LeftLow, RightLow).

	not_word(word(InputHigh, InputLow), word(High, Low)) :-
		High is xor(InputHigh, 0xFFFFFFFF),
		Low is xor(InputLow, 0xFFFFFFFF).

	rotate_right(word(High, Low), Count, Result) :-
		(	Count >= 32 ->
			Shift is Count - 32,
			rotate_halves(Low, High, Shift, Result)
		;	rotate_halves(High, Low, Count, Result)
		).

	rotate_halves(High, Low, 0, word(High, Low)) :-
		!.
	rotate_halves(High, Low, Count, word(ResultHigh, ResultLow)) :-
		Mask is (1 << Count) - 1,
		ResultHigh is (High >> Count) \/ ((Low /\ Mask) << (32 - Count)),
		ResultLow is (Low >> Count) \/ ((High /\ Mask) << (32 - Count)).

	shift_right(word(High, Low), Count, word(ResultHigh, ResultLow)) :-
		Mask is (1 << Count) - 1,
		ResultHigh is High >> Count,
		ResultLow is (Low >> Count) \/ ((High /\ Mask) << (32 - Count)).

	large_sigma0(Word, Result) :-
		rotate_right(Word, 28, First),
		rotate_right(Word, 34, Second),
		rotate_right(Word, 39, Third),
		xor_word(First, Second, Combined),
		xor_word(Combined, Third, Result).
	large_sigma1(Word, Result) :-
		rotate_right(Word, 14, First),
		rotate_right(Word, 18, Second),
		rotate_right(Word, 41, Third),
		xor_word(First, Second, Combined),
		xor_word(Combined, Third, Result).
	small_sigma0(Word, Result) :-
		rotate_right(Word, 1, First),
		rotate_right(Word, 8, Second),
		shift_right(Word, 7, Third),
		xor_word(First, Second, Combined),
		xor_word(Combined, Third, Result).
	small_sigma1(Word, Result) :-
		rotate_right(Word, 19, First),
		rotate_right(Word, 61, Second),
		shift_right(Word, 6, Third),
		xor_word(First, Second, Combined),
		xor_word(Combined, Third, Result).

	state_bytes(0, _, []) :-
		!.
	state_bytes(Count, [word(High, Low)| Words], Bytes) :-
		integer_to_bytes(big, 4, High, Bytes, Remaining),
		integer_to_bytes(big, 4, Low, Remaining, Tail),
		Next is Count - 1,
		state_bytes(Next, Words, Tail).

	initial_state(sha384, [
		word(0xCBBB9D5D, 0xC1059ED8),
		word(0x629A292A, 0x367CD507),
		word(0x9159015A, 0x3070DD17),
		word(0x152FECD8, 0xF70E5939),
		word(0x67332667, 0xFFC00B31),
		word(0x8EB44A87, 0x68581511),
		word(0xDB0C2E0D, 0x64F98FA7),
		word(0x47B5481D, 0xBEFA4FA4)
	]).

	initial_state(sha512, [
		word(0x6A09E667, 0xF3BCC908),
		word(0xBB67AE85, 0x84CAA73B),
		word(0x3C6EF372, 0xFE94F82B),
		word(0xA54FF53A, 0x5F1D36F1),
		word(0x510E527F, 0xADE682D1),
		word(0x9B05688C, 0x2B3E6C1F),
		word(0x1F83D9AB, 0xFB41BD6B),
		word(0x5BE0CD19, 0x137E2179)
	]).

	round_constant(0, word(0x428A2F98, 0xD728AE22)).
	round_constant(1, word(0x71374491, 0x23EF65CD)).
	round_constant(2, word(0xB5C0FBCF, 0xEC4D3B2F)).
	round_constant(3, word(0xE9B5DBA5, 0x8189DBBC)).
	round_constant(4, word(0x3956C25B, 0xF348B538)).
	round_constant(5, word(0x59F111F1, 0xB605D019)).
	round_constant(6, word(0x923F82A4, 0xAF194F9B)).
	round_constant(7, word(0xAB1C5ED5, 0xDA6D8118)).
	round_constant(8, word(0xD807AA98, 0xA3030242)).
	round_constant(9, word(0x12835B01, 0x45706FBE)).
	round_constant(10, word(0x243185BE, 0x4EE4B28C)).
	round_constant(11, word(0x550C7DC3, 0xD5FFB4E2)).
	round_constant(12, word(0x72BE5D74, 0xF27B896F)).
	round_constant(13, word(0x80DEB1FE, 0x3B1696B1)).
	round_constant(14, word(0x9BDC06A7, 0x25C71235)).
	round_constant(15, word(0xC19BF174, 0xCF692694)).
	round_constant(16, word(0xE49B69C1, 0x9EF14AD2)).
	round_constant(17, word(0xEFBE4786, 0x384F25E3)).
	round_constant(18, word(0x0FC19DC6, 0x8B8CD5B5)).
	round_constant(19, word(0x240CA1CC, 0x77AC9C65)).
	round_constant(20, word(0x2DE92C6F, 0x592B0275)).
	round_constant(21, word(0x4A7484AA, 0x6EA6E483)).
	round_constant(22, word(0x5CB0A9DC, 0xBD41FBD4)).
	round_constant(23, word(0x76F988DA, 0x831153B5)).
	round_constant(24, word(0x983E5152, 0xEE66DFAB)).
	round_constant(25, word(0xA831C66D, 0x2DB43210)).
	round_constant(26, word(0xB00327C8, 0x98FB213F)).
	round_constant(27, word(0xBF597FC7, 0xBEEF0EE4)).
	round_constant(28, word(0xC6E00BF3, 0x3DA88FC2)).
	round_constant(29, word(0xD5A79147, 0x930AA725)).
	round_constant(30, word(0x06CA6351, 0xE003826F)).
	round_constant(31, word(0x14292967, 0x0A0E6E70)).
	round_constant(32, word(0x27B70A85, 0x46D22FFC)).
	round_constant(33, word(0x2E1B2138, 0x5C26C926)).
	round_constant(34, word(0x4D2C6DFC, 0x5AC42AED)).
	round_constant(35, word(0x53380D13, 0x9D95B3DF)).
	round_constant(36, word(0x650A7354, 0x8BAF63DE)).
	round_constant(37, word(0x766A0ABB, 0x3C77B2A8)).
	round_constant(38, word(0x81C2C92E, 0x47EDAEE6)).
	round_constant(39, word(0x92722C85, 0x1482353B)).
	round_constant(40, word(0xA2BFE8A1, 0x4CF10364)).
	round_constant(41, word(0xA81A664B, 0xBC423001)).
	round_constant(42, word(0xC24B8B70, 0xD0F89791)).
	round_constant(43, word(0xC76C51A3, 0x0654BE30)).
	round_constant(44, word(0xD192E819, 0xD6EF5218)).
	round_constant(45, word(0xD6990624, 0x5565A910)).
	round_constant(46, word(0xF40E3585, 0x5771202A)).
	round_constant(47, word(0x106AA070, 0x32BBD1B8)).
	round_constant(48, word(0x19A4C116, 0xB8D2D0C8)).
	round_constant(49, word(0x1E376C08, 0x5141AB53)).
	round_constant(50, word(0x2748774C, 0xDF8EEB99)).
	round_constant(51, word(0x34B0BCB5, 0xE19B48A8)).
	round_constant(52, word(0x391C0CB3, 0xC5C95A63)).
	round_constant(53, word(0x4ED8AA4A, 0xE3418ACB)).
	round_constant(54, word(0x5B9CCA4F, 0x7763E373)).
	round_constant(55, word(0x682E6FF3, 0xD6B2B8A3)).
	round_constant(56, word(0x748F82EE, 0x5DEFB2FC)).
	round_constant(57, word(0x78A5636F, 0x43172F60)).
	round_constant(58, word(0x84C87814, 0xA1F0AB72)).
	round_constant(59, word(0x8CC70208, 0x1A6439EC)).
	round_constant(60, word(0x90BEFFFA, 0x23631E28)).
	round_constant(61, word(0xA4506CEB, 0xDE82BDE9)).
	round_constant(62, word(0xBEF9A3F7, 0xB2C67915)).
	round_constant(63, word(0xC67178F2, 0xE372532B)).
	round_constant(64, word(0xCA273ECE, 0xEA26619C)).
	round_constant(65, word(0xD186B8C7, 0x21C0C207)).
	round_constant(66, word(0xEADA7DD6, 0xCDE0EB1E)).
	round_constant(67, word(0xF57D4F7F, 0xEE6ED178)).
	round_constant(68, word(0x06F067AA, 0x72176FBA)).
	round_constant(69, word(0x0A637DC5, 0xA2C898A6)).
	round_constant(70, word(0x113F9804, 0xBEF90DAE)).
	round_constant(71, word(0x1B710B35, 0x131C471B)).
	round_constant(72, word(0x28DB77F5, 0x23047D84)).
	round_constant(73, word(0x32CAAB7B, 0x40C72493)).
	round_constant(74, word(0x3C9EBE0A, 0x15C9BEBC)).
	round_constant(75, word(0x431D67C4, 0x9C100D4C)).
	round_constant(76, word(0x4CC5D4BE, 0xCB3E42B6)).
	round_constant(77, word(0x597F299C, 0xFC657E2A)).
	round_constant(78, word(0x5FCB6FAB, 0x3AD6FAEC)).
	round_constant(79, word(0x6C44198C, 0x4A475817)).

:- end_object.


:- object(sha512, extends(sha2_64_bounded(sha512))).

	:- info([
		version is 1:3:0,
		author is 'Paulo Moura',
		date is 2026-12-12,
		comment is 'SHA-512 hash function.'
	]).

:- end_object.


:- object(sha384, extends(sha2_64_bounded(sha384))).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-12,
		comment is 'SHA-384 hash function.'
	]).

:- end_object.
