%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-FileCopyrightText: 2004-2026 World Wide Web Consortium
%  SPDX-License-Identifier: BSD-3-Clause
%
%  Copyright © 2004–2026 World Wide Web Consortium.
%
%  Redistribution and use in source and binary forms, with or without modification,
%  are permitted provided that the following conditions are met:
%
%  * Redistributions of works must retain the original copyright notice, this list
%    of conditions and the following disclaimer.
%  * Redistributions in binary form must reproduce the original copyright notice,
%    this list of conditions and the following disclaimer in the documentation
%    and/or other materials provided with the distribution.
%  * Neither the name of W3C nor the names of its contributors may be used to
%    endorse or promote products derived from this work without specific prior
%    written permission.
%
%  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
%  ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
%  WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
%  DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR
%  ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
%  DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
%  SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
%  CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
%  OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
%  OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
%
%  Source: https://www.w3.org/copyright/3-clause-bsd-license-2008/
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


% Adapted from the W3C QT3 test suite, fn/replace.xml.
% https://github.com/w3c/qt3tests/blob/master/fn/replace.xml

:- object(tests_w3c_replace,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'XPath replace tests adapted from the W3C QT3 test suite.'
	]).

	test(w3c_fn_replace3args_1, deterministic(Result == [84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101])) :-
		xpath(codes)::replace(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[],
			Result
		).

	test(w3c_fn_replace3args_2, deterministic(Result == [84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101])) :-
		xpath(codes)::replace(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[],
			Result
		).

	test(w3c_fn_replace3args_3, deterministic(Result == [84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101])) :-
		xpath(codes)::replace(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[],
			Result
		).

	test(w3c_fn_replace3args_4, deterministic(Result == [84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101])) :-
		xpath(codes)::replace(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[],
			Result
		).

	test(w3c_fn_replace3args_5, deterministic(Result == [84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101])) :-
		xpath(codes)::replace(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[],
			Result
		).

	test(w3c_fn_replace3args_6, deterministic(Result == [84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101])) :-
		xpath(codes)::replace(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[],
			Result
		).

	test(w3c_fn_replaceerr_1, error(xpath_error(forx0001))) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [98, 114, 97], [42], [112], _).

	test(w3c_fn_replaceerr_2, error(xpath_error(forx0004))) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [98, 114, 97], [92], [], _).

	test(w3c_fn_replaceerr_3, error(xpath_error(forx0004))) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [98, 114, 97], [36, 121], [], _).

	test(w3c_fn_replace_1, deterministic(Result == [97, 42, 99, 97, 100, 97, 42])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [98, 114, 97], [42], [], Result).

	test(w3c_fn_replace_2, deterministic(Result == [42])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [97, 46, 42, 97], [42], [], Result).

	test(w3c_fn_replace_3, deterministic(Result == [42, 99, 42, 98, 114, 97])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [97, 46, 42, 63, 97], [42], [], Result).

	test(w3c_fn_replace_4, deterministic(Result == [98, 114, 99, 100, 98, 114])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [97], [], [], Result).

	test(w3c_fn_replace_5, deterministic(Result == [97, 98, 98, 114, 97, 99, 99, 97, 100, 100, 97, 98, 98, 114, 97])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [97, 40, 46, 41], [97, 36, 49, 36, 49], [], Result).

	test(w3c_fn_replace_6, error(xpath_error(forx0003))) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [46, 42, 63], [36, 49], [], _).

	test(w3c_fn_replace_7, deterministic(Result == [98])) :-
		xpath(codes)::replace([65, 65, 65, 65], [65, 43], [98], [], Result).

	test(w3c_fn_replace_8, deterministic(Result == [98, 98, 98, 98])) :-
		xpath(codes)::replace([65, 65, 65, 65], [65, 43, 63], [98], [], Result).

	test(w3c_fn_replace_9, deterministic(Result == [99, 97, 114, 116, 101, 100])) :-
		xpath(codes)::replace([100, 97, 114, 116, 101, 100], [94, 40, 46, 42, 63, 41, 100, 40, 46, 42, 41, 36], [36, 49, 99, 36, 50], [], Result).

	test(w3c_fn_replace_10, deterministic(Result == [91, 49, 61, 97, 98, 93, 91, 50, 61, 93, 99, 100])) :-
		xpath(codes)::replace([97, 98, 99, 100], [40, 97, 98, 41, 124, 40, 97, 41], [91, 49, 61, 36, 49, 93, 91, 50, 61, 36, 50, 93], [], Result).

	test(w3c_fn_replace_12, deterministic(Result == [97, 42, 99, 97, 100, 97, 42])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [98, 114, 97], [42], [], Result).

	test(w3c_fn_replace_13, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 63, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 63],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_14, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 42, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 42],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_15, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 43, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 43],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_16, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 123, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 123],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_17, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 125, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 125],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_18, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 40, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 40],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_19, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 41, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 41],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_20, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 91, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 91],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_21, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 93, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 93],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_22, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 45, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 45],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_23, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 46, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 46],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_24, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 124, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 124],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_25, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 92, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 92],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_26, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 9, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 116],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_27, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 10, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 110],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_28, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 119, 105, 116, 104, 98, 114, 97, 99, 97,
		100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[97, 97, 123, 49, 125],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_29, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 119, 105, 116, 104, 98, 114, 97, 99, 97,
		100, 97, 98, 114, 119, 105, 116, 104, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[
				97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100,
				97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97
			],
			[97, 97, 123, 49, 44, 125],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_30, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 119, 105, 116, 104, 98, 114, 97, 99, 97,
		100, 97, 98, 114, 119, 105, 116, 104, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[
				97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100,
				97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97
			],
			[97, 97, 123, 49, 44, 50, 125],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_31, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 94, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 94],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_fn_replace_32, deterministic(Result == [119, 105, 116, 104, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [94, 97], [119, 105, 116, 104], [], Result).

	test(w3c_fn_replace_33, deterministic(Result == [97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [119, 119], [119, 105, 116, 104], [], Result).

	test(w3c_fn_replace_37, deterministic(Result == [36, 98, 114, 36, 99, 36, 100, 36, 98, 114, 36])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [97], [92, 36], [], Result).

	test(w3c_fn_replace_38, deterministic(Result == [36, 97, 98, 114, 36, 97, 99, 36, 97, 100, 36, 97, 98, 114, 36, 97])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [40, 97, 41], [92, 36, 36, 49], [], Result).

	test(w3c_fn_replace_39, deterministic(Result == [92, 98, 114, 92, 99, 92, 100, 92, 98, 114, 92])) :-
		xpath(codes)::replace([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [97], [92, 92], [], Result).

	test(w3c_fn_replace_40, deterministic(Result == [
		124, 97, 97, 124, 98, 114, 124, 97, 97, 124, 99, 124, 97, 97, 124, 100, 124, 97, 97,
		124, 98, 114, 124, 97, 97, 124
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[
				40, 40, 40, 40, 40, 32, 40, 40, 40, 40, 40, 32, 40, 40, 40, 40, 40, 97, 41,
				41, 41, 41, 41, 32, 41, 41, 41, 41, 41, 32, 41, 41, 41, 41, 41
			],
			[124, 36, 49, 36, 49, 53, 124],
			[120],
			Result
		).

	test(w3c_fn_replace_41, deterministic(Result == [97, 50, 48, 98, 114, 97, 50, 48, 99, 97, 50, 48, 100, 97, 50, 48, 98, 114, 97, 50, 48])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[
				40, 40, 40, 40, 40, 32, 40, 40, 40, 40, 40, 32, 40, 40, 40, 40, 40, 97, 41,
				41, 41, 41, 41, 32, 41, 41, 41, 41, 41, 32, 41, 41, 41, 41, 41
			],
			[36, 49, 53, 50, 48],
			[120],
			Result
		).

	test(w3c_fn_replace_42, deterministic(Result == [
		40, 97, 98, 46, 97, 46, 98, 46, 97, 98, 55, 41, 114, 97, 99, 97, 100, 40, 97, 98, 46,
		97, 46, 98, 46, 97, 98, 55, 41, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[
				40, 40, 40, 40, 40, 32, 40, 40, 40, 40, 40, 32, 40, 40, 40, 40, 40, 97, 41,
				40, 98, 41, 41, 41, 41, 41, 32, 41, 41, 41, 41, 41, 32, 41, 41, 41, 41, 41
			],
			[40, 36, 49, 52, 46, 36, 49, 53, 46, 36, 49, 54, 46, 36, 49, 55, 41],
			[120],
			Result
		).

	test(w3c_fn_replace_54, deterministic(Result == [97, 97, 98, 114, 97, 97, 99, 97, 97, 100, 97, 97, 98, 114, 97, 97])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[
				40, 40, 40, 40, 40, 32, 40, 40, 40, 40, 40, 32, 40, 40, 40, 40, 40, 97, 41,
				41, 41, 41, 41, 32, 41, 41, 41, 41, 41, 32, 41, 41, 41, 41, 41
			],
			[36, 49, 36, 49],
			[120],
			Result
		).

	test(w3c_fn_replace_55, deterministic(Result == [97, 107])) :-
		xpath(codes)::replace(
			[97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107],
			[
				40, 97, 41, 124, 40, 98, 41, 124, 40, 99, 41, 124, 40, 100, 41, 124, 40, 101,
				41, 124, 40, 102, 41, 124, 40, 103, 41, 124, 40, 104, 41, 124, 40, 105, 41,
				124, 40, 106, 41
			],
			[36, 49],
			[],
			Result
		).

	test(w3c_fn_replace_56, deterministic(Result == [37]), [condition(unicode_categories_supported)]) :-
		xpath(codes)::replace([49, 48, 37], [94, 92, 100, 42, 92, 46, 63, 92, 100, 43], [], [], Result).

	test(w3c_fn_replace_57, deterministic(Result == [49, 65])) :-
		xpath(codes)::replace(
			[57, 56, 55, 54, 53, 52, 51, 50, 49, 65],
			[
				94, 40, 57, 41, 40, 56, 41, 40, 55, 41, 40, 54, 41, 40, 53, 41, 40, 52, 41,
				40, 51, 41, 40, 50, 41, 40, 49, 41, 40, 40, 65, 42, 63, 41, 124, 40, 46, 43,
				41, 41, 36
			],
			[36, 57, 36, 49, 49, 36, 49, 50],
			[],
			Result
		).

	test(w3c_fn_replace_59, deterministic(Result == [50, 52, 48, 49, 49, 53])) :-
		xpath(codes)::replace(
			[49, 53, 47, 48, 49, 47, 50, 52],
			[40, 46, 123, 50, 125, 41, 47, 40, 46, 123, 50, 125, 41, 47, 40, 46, 123, 50, 125, 41],
			[36, 51, 36, 50, 36, 49],
			[],
			Result
		).

	test(w3c_k_replacefunc_1, error(xpath_error(forx0001))) :-
		xpath(codes)::replace(
			[105, 110, 112, 117, 116],
			[112, 97, 116, 116, 101, 114, 110],
			[114, 101, 112, 108, 97, 99, 101, 109, 101, 110, 116],
			[32],
			_
		).

	test(w3c_k_replacefunc_4, error(xpath_error(forx0001))) :-
		xpath(codes)::replace(
			[105, 110, 112, 117, 116],
			[112, 97, 116, 116, 101, 114, 110],
			[114, 101, 112, 108, 97, 99, 101, 109, 101, 110, 116],
			[88],
			_
		).

	test(w3c_k_replacefunc_6, error(xpath_error(forx0004))) :-
		xpath(codes)::replace([105, 110, 112, 117, 116], [105, 110], [116, 104, 105, 115, 73, 115, 73, 110, 118, 97, 108, 105, 100, 92], [], _).

	test(w3c_k_replacefunc_7, error(xpath_error(forx0004))) :-
		xpath(codes)::replace(
			[105, 110, 112, 117, 116],
			[40, 105, 110, 112, 117, 116, 41],
			[116, 104, 105, 115, 73, 115, 73, 110, 118, 97, 108, 105, 100, 36],
			[],
			_
		).

	test(w3c_k_replacefunc_8, error(xpath_error(forx0004))) :-
		xpath(codes)::replace(
			[105, 110, 112, 117, 116],
			[105, 110],
			[116, 104, 105, 115, 73, 115, 73, 110, 118, 97, 108, 105, 100, 92, 32],
			[],
			_
		).

	test(w3c_k_replacefunc_9, error(xpath_error(forx0004))) :-
		xpath(codes)::replace(
			[105, 110, 112, 117, 116],
			[105, 110],
			[116, 104, 105, 115, 73, 115, 73, 110, 118, 97, 108, 105, 100, 36, 32],
			[],
			_
		).

	test(w3c_k2_replacefunc_1, deterministic(Result == [
		97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 119, 105, 116, 104, 97, 98, 114, 97,
		99, 97, 100, 97, 98, 114, 97
	])) :-
		xpath(codes)::replace(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 10, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[92, 110],
			[119, 105, 116, 104],
			[],
			Result
		).

	test(w3c_k2_replacefunc_2, error(xpath_error(forx0004))) :-
		xpath(codes)::replace([97, 32, 97, 32, 97, 32], [40, 97, 32, 41], [114, 101, 112, 108, 97, 99, 109, 101, 110, 116, 58, 32, 92, 49], [], _).

	test(w3c_k2_replacefunc_3, error(xpath_error(forx0002))) :-
		xpath(codes)::replace([97, 98, 99, 100], [40, 97, 41, 92, 50, 40, 98, 41], [], [], _).

	test(w3c_k2_replacefunc_4, error(xpath_error(forx0002))) :-
		xpath(codes)::replace([97, 98, 99, 100], [40, 97, 115, 100, 41, 91, 92, 49, 93], [], [], _).

	test(w3c_k2_replacefunc_5, error(xpath_error(forx0002))) :-
		xpath(codes)::replace([97, 98, 99, 100], [40, 97, 115, 100, 41, 91, 97, 115, 100, 92, 49, 93], [], [], _).

	test(w3c_k2_replacefunc_6, error(xpath_error(forx0002))) :-
		xpath(codes)::replace([97, 98, 99, 100], [40, 97, 115, 100, 41, 91, 97, 115, 100, 92, 48, 93], [], [], _).

	test(w3c_k2_replacefunc_7, error(xpath_error(forx0002))) :-
		xpath(codes)::replace([97, 98, 99, 100], [49, 91, 97, 115, 100, 92, 48, 93], [], [], _).

	test(w3c_cbcl_fn_replace_002, error(xpath_error(forx0003))) :-
		xpath(codes)::replace([97], [], [98], [], _).

	unicode_categories_supported :-
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == swi; Dialect == trealla; Dialect == shumway; Dialect == xvm).

:- end_object.
