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


% Adapted from the W3C QT3 test suite, fn/matches.xml.
% https://github.com/w3c/qt3tests/blob/master/fn/matches.xml

:- object(tests_w3c_matches,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'XPath matches tests adapted from the W3C QT3 test suite.'
	]).

	test(w3c_fn_matches2args_1, deterministic) :-
		xpath(codes)::matches(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[]
		).

	test(w3c_fn_matches2args_2, deterministic) :-
		xpath(codes)::matches(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[]
		).

	test(w3c_fn_matches2args_3, deterministic) :-
		xpath(codes)::matches(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[]
		).

	test(w3c_fn_matches2args_4, deterministic) :-
		xpath(codes)::matches(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[]
		).

	test(w3c_fn_matches2args_5, deterministic) :-
		xpath(codes)::matches(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[]
		).

	test(w3c_fn_matcheserr_1, error(xpath_error(forx0001))) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [98, 114, 97], [112]).

	test(w3c_fn_matcheserr_2, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([35, 97, 98, 99, 35, 49], [94, 40, 35, 41, 97, 98, 99, 91, 92, 49, 93, 49, 36], []).

	test(w3c_fn_matcheserr_3, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([35, 97, 98, 99, 35, 49], [94, 40, 35, 41, 97, 98, 99, 92, 50, 36], []).

	test(w3c_fn_matcheserr_4, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([35, 97, 98, 99, 35, 49], [94, 40, 40, 35, 41, 97, 98, 99, 92, 49, 41, 36], []).

	test(w3c_fn_matcheserr_5, error(xpath_error(forx0002))) :-
		xpath(codes)::matches(
			[97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 113],
			[
				40, 97, 41, 40, 98, 41, 40, 99, 41, 40, 100, 41, 40, 101, 41, 40, 102, 41,
				40, 103, 41, 40, 104, 41, 40, 105, 41, 40, 106, 41, 40, 107, 41, 40, 108, 41,
				40, 40, 109, 41, 40, 110, 41, 40, 111, 41, 40, 112, 41, 40, 113, 41, 92, 49,
				51, 41, 36
			],
			[]
		).

	test(w3c_fn_matches_1, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [98, 114, 97], []).

	test(w3c_fn_matches_2, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [94, 97, 46, 42, 97, 36], []).

	test(w3c_fn_matches_3, fail) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [94, 98, 114, 97], []).

	test(w3c_fn_matches_6, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 94, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 94], []).

	test(w3c_fn_matches_7, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 63, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 63], []).

	test(w3c_fn_matches_8, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 42, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 42], []).

	test(w3c_fn_matches_9, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 43, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 43], []).

	test(w3c_fn_matches_10, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 123, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 123], []).

	test(w3c_fn_matches_11, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 125, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 125], []).

	test(w3c_fn_matches_12, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 40, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 40], []).

	test(w3c_fn_matches_13, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 41, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 41], []).

	test(w3c_fn_matches_14, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 91, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 91], []).

	test(w3c_fn_matches_15, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 93, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 93], []).

	test(w3c_fn_matches_16, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 45, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 45], []).

	test(w3c_fn_matches_17, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 46, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 46], []).

	test(w3c_fn_matches_18, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 124, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 124], []).

	test(w3c_fn_matches_19, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 92, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 92], []).

	test(w3c_fn_matches_20, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 9, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 116], []).

	test(w3c_fn_matches_21, deterministic) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 10, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [92, 110], []).

	test(w3c_fn_matches_22, deterministic) :-
		xpath(codes)::matches(
			[97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97],
			[97, 97, 123, 49, 125],
			[]
		).

	test(w3c_fn_matches_23, deterministic) :-
		xpath(codes)::matches(
			[
				97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100,
				97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97
			],
			[97, 97, 123, 49, 44, 125],
			[]
		).

	test(w3c_fn_matches_24, deterministic) :-
		xpath(codes)::matches(
			[
				97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100,
				97, 98, 114, 97, 97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97
			],
			[97, 97, 123, 49, 44, 50, 125],
			[]
		).

	test(w3c_fn_matches_25, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97], [42, 42, 37, 37], []).

	test(w3c_fn_matches_27, deterministic) :-
		xpath(codes)::matches([10, 97, 98, 99, 100, 10, 100, 101, 102, 103, 10], [94, 36], [109]).

	test(w3c_fn_matches_28, deterministic) :-
		xpath(codes)::matches([97, 98, 99, 100, 10, 10, 100, 101, 102, 103, 10], [94, 36], [109]).

	test(w3c_fn_matches_29, deterministic) :-
		xpath(codes)::matches([35, 97, 98, 99, 35, 49], [94, 40, 35, 41, 97, 98, 99, 92, 49, 49, 36], []).

	test(w3c_fn_matches_30, fail) :-
		xpath(codes)::matches(
			[35, 97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 113, 35, 49],
			[
				94, 40, 35, 41, 40, 97, 41, 40, 98, 41, 40, 99, 41, 40, 100, 41, 40, 101, 41,
				40, 102, 41, 40, 103, 41, 40, 104, 41, 40, 105, 41, 40, 106, 41, 40, 107, 41,
				40, 108, 41, 40, 109, 41, 40, 110, 41, 40, 111, 41, 40, 112, 41, 40, 113, 41,
				92, 49, 49, 36
			],
			[]
		).

	test(w3c_fn_matches_35, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97, 65], [40, 97, 41, 92, 57, 57], []).

	test(w3c_fn_matches_36, deterministic) :-
		xpath(codes)::matches(
			[97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 106],
			[
				40, 97, 41, 40, 98, 41, 40, 99, 41, 40, 100, 41, 40, 101, 41, 40, 102, 41,
				40, 103, 41, 40, 104, 41, 40, 105, 41, 40, 106, 41, 92, 49, 48
			],
			[]
		).

	test(w3c_fn_matches_37, error(xpath_error(forx0002))) :-
		xpath(codes)::matches(
			[97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107],
			[
				40, 97, 41, 40, 98, 41, 40, 99, 41, 40, 100, 41, 40, 101, 41, 40, 102, 41,
				40, 103, 41, 40, 104, 41, 40, 105, 41, 40, 106, 41, 40, 107, 92, 49, 49, 41
			],
			[]
		).

	test(w3c_fn_matches_38, error(xpath_error(forx0002))) :-
		xpath(codes)::matches(
			[97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 106],
			[
				40, 97, 41, 40, 98, 41, 40, 99, 41, 40, 100, 41, 40, 101, 41, 40, 102, 41,
				40, 103, 41, 40, 104, 41, 40, 105, 41, 40, 106, 92, 49, 48, 41
			],
			[]
		).

	test(w3c_fn_matches_39, error(xpath_error(forx0002))) :-
		xpath(codes)::matches(
			[97, 98, 99, 100, 101, 102, 103, 104, 105, 105],
			[
				40, 97, 41, 40, 98, 41, 40, 99, 41, 40, 100, 41, 40, 101, 41, 40, 102, 41,
				40, 103, 41, 40, 104, 41, 40, 105, 92, 57, 41
			],
			[]
		).

	test(w3c_fn_matches_40, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97, 97], [40, 97, 92, 49, 41], []).

	test(w3c_fn_matches_48, deterministic) :-
		xpath(codes)::matches([
			97, 98, 114, 97, 99, 97, 100, 97, 98, 114, 97, 45, 97, 98, 114, 97, 99, 97, 100,
			97, 98, 114, 97, 46
		], [92, 46], []).

	test(w3c_fn_matches_49, deterministic) :-
		xpath(codes)::matches(
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[84, 104, 105, 115, 32, 105, 115, 32, 97, 32, 99, 104, 97, 114, 97, 99, 116, 101],
			[]
		).

	test(w3c_fn_matches_51, deterministic) :-
		xpath(codes)::matches(
			[97, 98, 40, 41, 99, 100, 40, 41, 101, 102, 40, 41, 103, 104],
			[
				94, 40, 97, 98, 41, 40, 91, 40, 41, 93, 42, 41, 40, 99, 100, 41, 40, 91, 41,
				40, 93, 42, 41, 101, 102, 92, 52, 103, 104, 36
			],
			[]
		).

	test(w3c_fn_matches_52, deterministic) :-
		xpath(codes)::matches([97, 97, 97, 98, 97, 98, 97, 97, 97, 98, 97, 97], [94, 40, 97, 42, 98, 63, 97, 42, 41, 123, 51, 44, 51, 125, 36], []).

	test(w3c_fn_matches_53, deterministic) :-
		xpath(codes)::matches([65], [40, 91, 65, 45, 90, 93, 41, 92, 49, 42], []).

	test(w3c_fn_matches_54, deterministic) :-
		xpath(codes)::matches([107, 90], [40, 94, 124, 58, 41, 63, 90], []).

	test(w3c_caselessmatch01, deterministic) :-
		xpath(codes)::matches([97, 98, 99], [65, 66, 67], [105]).

	test(w3c_caselessmatch02, deterministic) :-
		xpath(codes)::matches([97, 98, 90], [91, 65, 45, 90, 93, 42], [105]).

	test(w3c_caselessmatch03, deterministic) :-
		xpath(codes)::matches([97, 98, 90], [91, 97, 45, 122, 93, 42], [105]).

	test(w3c_caselessmatch08, deterministic) :-
		xpath(codes)::matches([120], [91, 65, 45, 90, 45, 91, 79, 73, 93, 93], [105]).

	test(w3c_caselessmatch09, deterministic) :-
		xpath(codes)::matches([88], [91, 65, 45, 90, 45, 91, 79, 73, 93, 93], [105]).

	test(w3c_caselessmatch10, fail) :-
		xpath(codes)::matches([79], [91, 65, 45, 90, 45, 91, 79, 73, 93, 93], [105]).

	test(w3c_caselessmatch11, fail) :-
		xpath(codes)::matches([105], [91, 65, 45, 90, 45, 91, 79, 73, 93, 93], [105]).

	test(w3c_caselessmatch12, fail) :-
		xpath(codes)::matches([81], [91, 94, 81, 93], [105]).

	test(w3c_caselessmatch13, fail) :-
		xpath(codes)::matches([113], [91, 94, 81, 93], [105]).

	test(w3c_caselessmatch14, fail, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([109], [92, 112, 123, 76, 117, 125], [105]).

	test(w3c_caselessmatch15, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([109], [92, 80, 123, 76, 117, 125], [105]).

	test(w3c_k_matchesfunc_5, error(xpath_error(forx0001))) :-
		xpath(codes)::matches([105, 110, 112, 117, 116], [112, 97, 116, 116, 101, 114, 110], [32]).

	test(w3c_k_matchesfunc_6, error(xpath_error(forx0001))) :-
		xpath(codes)::matches([105, 110, 112, 117, 116], [112, 97, 116, 116, 101, 114, 110], [88]).

	test(w3c_k2_matchesfunc_1, deterministic) :-
		xpath(codes)::matches(
			[104, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100],
			[104, 101, 108, 108, 111, 92, 32, 115, 119, 111, 114, 108, 100],
			[120]
		).

	test(w3c_k2_matchesfunc_2, deterministic) :-
		xpath(codes)::matches(
			[104, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100],
			[32, 104, 101, 108, 108, 111, 91, 32, 93, 119, 111, 114, 108, 100],
			[120]
		).

	test(w3c_k2_matchesfunc_3, deterministic) :-
		xpath(codes)::matches(
			[104, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100],
			[104, 101, 108, 108, 111, 91, 32, 93, 119, 111, 114, 108, 100, 32],
			[120]
		).

	test(w3c_k2_matchesfunc_4, deterministic) :-
		xpath(codes)::matches(
			[104, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100],
			[104, 101, 32, 108, 108, 32, 111, 91, 32, 93, 119, 111, 114, 108, 32, 100],
			[120]
		).

	test(w3c_k2_matchesfunc_5, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches(
			[104, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100],
			[92, 112, 123, 32, 73, 115, 66, 97, 115, 105, 99, 76, 97, 116, 105, 110, 125, 43],
			[120]
		).

	test(w3c_k2_matchesfunc_6, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches(
			[104, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100],
			[
				92, 112, 123, 32, 73, 32, 115, 32, 66, 32, 97, 32, 115, 32, 105, 32, 99, 32,
				76, 32, 97, 32, 116, 32, 105, 32, 110, 32, 125, 43
			],
			[120]
		).

	test(w3c_k2_matchesfunc_7, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches(
			[104, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100],
			[92, 112, 123, 32, 73, 115, 66, 97, 115, 105, 99, 76, 97, 116, 105, 110, 125, 43],
			[]
		).

	test(w3c_k2_matchesfunc_8, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([104], [40, 46, 41, 92, 51], []).

	test(w3c_k2_matchesfunc_9, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([104], [40, 46, 41, 92, 50], []).

	test(w3c_k2_matchesfunc_10, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([105, 110, 112, 117, 116], [92, 51], []).

	test(w3c_k2_matchesfunc_11, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97, 98, 99, 100], [40, 97, 115, 100, 41, 91, 92, 49, 93], []).

	test(w3c_k2_matchesfunc_12, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97, 98, 99, 100], [40, 97, 115, 100, 41, 91, 97, 115, 100, 92, 49, 93], []).

	test(w3c_k2_matchesfunc_13, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97, 98, 99, 100], [40, 97, 115, 100, 41, 91, 97, 115, 100, 92, 48, 93], []).

	test(w3c_k2_matchesfunc_14, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97, 98, 99, 100], [49, 91, 97, 115, 100, 92, 48, 93], []).

	test(w3c_k2_matchesfunc_16a, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([105, 110, 112, 117, 116], [91, 48, 45, 57, 45, 46, 93, 42, 47], []).

	test(w3c_k2_matchesfunc_17, deterministic) :-
		xpath(codes)::matches([97, 65], [40, 97, 41, 92, 49], [105]).

	test(w3c_cbcl_matches_001, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([102, 111, 111], [91, 94, 93], []).

	test(w3c_cbcl_matches_002, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([102, 111, 111], [91, 97, 45, 92, 98, 93], []).

	test(w3c_cbcl_matches_003, deterministic) :-
		xpath(codes)::matches(
			[
				97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107, 97, 98, 99, 100, 101,
				102, 103, 104, 105, 106, 107
			],
			[
				40, 97, 41, 40, 98, 41, 40, 99, 41, 40, 100, 41, 40, 101, 41, 40, 102, 41,
				40, 103, 41, 40, 104, 41, 40, 105, 41, 40, 106, 41, 40, 107, 41, 92, 49, 92,
				50, 92, 51, 92, 52, 92, 53, 92, 54, 92, 55, 92, 56, 92, 57, 92, 49, 48, 92,
				49, 49
			],
			[]
		).

	test(w3c_cbcl_matches_004, fail) :-
		xpath(codes)::matches(
			[97, 97, 97],
			[
				97, 123, 57, 57, 57, 57, 57, 57, 57, 57, 57, 57, 57, 57, 57, 57, 57, 57, 57,
				57, 57, 57, 57, 57, 57, 57, 57, 57, 125
			],
			[]
		).

	test(w3c_cbcl_matches_005, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97], [91, 97, 45, 45, 93], []).

	test(w3c_cbcl_matches_006, deterministic) :-
		xpath(codes)::matches([9], [91, 92, 116, 93], []).

	test(w3c_cbcl_matches_006b, deterministic) :-
		xpath(codes)::matches([9], [91, 92, 116, 93], []).

	test(w3c_cbcl_matches_007, deterministic) :-
		xpath(codes)::matches([45, 97, 98, 98, 97, 45], [91, 45, 97, 98, 93, 43], []).

	test(w3c_cbcl_matches_008, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 76], []).

	test(w3c_cbcl_matches_009, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 77], []).

	test(w3c_cbcl_matches_010, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 78], []).

	test(w3c_cbcl_matches_011, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 80], []).

	test(w3c_cbcl_matches_012, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 90], []).

	test(w3c_cbcl_matches_013, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 83], []).

	test(w3c_cbcl_matches_014, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 67], []).

	test(w3c_cbcl_matches_015, fail, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 76, 125], []).

	test(w3c_cbcl_matches_016, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 77, 125], []).

	test(w3c_cbcl_matches_017, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 78, 125], []).

	test(w3c_cbcl_matches_018, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 80, 125], []).

	test(w3c_cbcl_matches_019, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 90, 125], []).

	test(w3c_cbcl_matches_020, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 83, 125], []).

	test(w3c_cbcl_matches_021, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 67, 125], []).

	test(w3c_cbcl_matches_022, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 76, 117, 125], []).

	test(w3c_cbcl_matches_023, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 77, 101, 125], []).

	test(w3c_cbcl_matches_024, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 78, 111, 125], []).

	test(w3c_cbcl_matches_025, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 80, 102, 125], []).

	test(w3c_cbcl_matches_026, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 90, 115, 125], []).

	test(w3c_cbcl_matches_027, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 83, 107, 125], []).

	test(w3c_cbcl_matches_028, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 67, 99, 125], []).

	test(w3c_cbcl_matches_029, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches(
			[104, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100],
			[92, 112, 123, 32, 73, 115, 66, 97, 115, 105, 99, 76, 97, 116, 105, 110, 125, 43],
			[120]
		).

	test(w3c_cbcl_matches_030, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 77, 97, 125], []).

	test(w3c_cbcl_matches_031, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 78, 97, 125], []).

	test(w3c_cbcl_matches_032, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 80, 97, 125], []).

	test(w3c_cbcl_matches_033, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 90, 97, 125], []).

	test(w3c_cbcl_matches_034, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 83, 97, 125], []).

	test(w3c_cbcl_matches_035, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([102, 111, 111], [92, 80, 123, 67, 97, 125], []).

	test(w3c_cbcl_matches_036, fail) :-
		xpath(codes)::matches([102, 111, 111], [97, 40, 41, 98], []).

	test(w3c_cbcl_matches_037, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([65536], [65536], []).

	test(w3c_cbcl_matches_038, fail) :-
		xpath(codes)::matches([97, 97, 97], [97, 123, 50, 49, 52, 55, 52, 56, 51, 54, 52, 55, 125], []).

	test(w3c_cbcl_matches_039, deterministic) :-
		xpath(codes)::matches(
			[97, 98, 99, 100, 101, 102, 103, 104, 105, 97, 98, 99, 100, 101, 102, 103, 104, 105, 97, 48, 97, 49],
			[
				40, 97, 41, 40, 98, 41, 40, 99, 41, 40, 100, 41, 40, 101, 41, 40, 102, 41,
				40, 103, 41, 40, 104, 41, 40, 105, 41, 92, 49, 92, 50, 92, 51, 92, 52, 92,
				53, 92, 54, 92, 55, 92, 56, 92, 57, 92, 49, 48, 92, 49, 49
			],
			[]
		).

	test(w3c_cbcl_matches_040, deterministic) :-
		xpath(codes)::matches([97, 98, 99], [92, 83, 43], []).

	test(w3c_cbcl_matches_041, fail) :-
		xpath(codes)::matches([13, 32, 9], [92, 83, 43], []).

	test(w3c_cbcl_matches_041b, fail) :-
		xpath(codes)::matches([13, 32, 9], [92, 83, 43], []).

	test(w3c_cbcl_matches_042, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([97, 95, 58], [92, 105, 43], []).

	test(w3c_cbcl_matches_043, fail, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([49, 46, 48], [92, 105, 43], []).

	test(w3c_cbcl_matches_044, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([49, 46, 48], [92, 73, 43], []).

	test(w3c_cbcl_matches_045, fail, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([97, 95, 58], [92, 73, 43], []).

	test(w3c_cbcl_matches_046, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([97, 98, 99], [92, 99, 43], []).

	test(w3c_cbcl_matches_047, fail, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([32, 9, 13], [92, 99, 43], []).

	test(w3c_cbcl_matches_047b, error(xpath_error(forx0002))) :-
		xpath(codes)::matches([97, 98, 99, 100], [40, 97, 115, 100, 41, 91, 97, 115, 100, 92, 48, 93], []).

	test(w3c_cbcl_matches_048, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([32, 9, 13], [92, 67, 43], []).

	test(w3c_cbcl_matches_049, fail, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([97, 98, 99], [92, 67, 43], []).

	test(w3c_cbcl_matches_050, deterministic) :-
		xpath(codes)::matches([77, 117, 109], [40, 91, 109, 100, 93, 41, 91, 97, 101, 105, 111, 117, 93, 92, 49], [105]).

	test(w3c_cbcl_matches_051, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([65536, 65536], [40, 65536, 41, 92, 49], []).

	test(w3c_cbcl_matches_052, fail, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([65536, 65537], [40, 65536, 41, 92, 49], []).

	test(w3c_cbcl_matches_053, fail) :-
		xpath(codes)::matches([77, 117, 100], [40, 91, 109, 100, 93, 41, 91, 97, 101, 105, 111, 117, 93, 92, 49], [105]).

	unicode_categories_supported :-
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == swi; Dialect == trealla; Dialect == shumway; Dialect == xvm).

:- end_object.
