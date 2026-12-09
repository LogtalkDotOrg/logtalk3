:- encoding('UTF-8').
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


:- object(tests_unicode,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-09,
		comment is 'Unit tests for the "json" library canonical generation (RFC 8785) of non-ASCII text. Printable non-ASCII characters are written as characters and the other ones using their code points.'
	]).

	cover(json(_, _, _)).

	:- uses(json, [
		generate_canonical/2
	]).

	% RFC 8785 section 3.2.4 example; the string includes the non-printable U+000F character
	test(canonical_unicode_rfc8785_example, deterministic(Atom == '{"literals":[null,true,false],"numbers":[333333333.3333333,1e+30,4.5,0.002,1e-27],"string":"€$\\u000f\\nA\'B\\"\\\\\\\\\\"/"}')) :-
		generate_canonical(atom(Atom), {
			numbers-[333333333.33333329, 1.0e30, 4.50, 2.0e-3, 1.0e-27],
			string-codes([0'€, 0'$, 0xF, 0xA, 0'A, 0'\', 0'B, 0'", 0'\\, 0'\\, 0'", 0'/]),
			literals-[@null, @true, @false]
		}).

	% the code points not written as characters are not printable
	test(canonical_unicode_literal_characters, deterministic(Codes == [0'", 0'é, 0'€, 0x7F, 0x80, 0x2028, 0xFFFF, 0'"])) :-
		generate_canonical(codes(Codes), codes([0'é, 0'€, 0x7F, 0x80, 0x2028, 0xFFFF])).

	test(canonical_unicode_key_sorting_bmp, deterministic(Atom == '{"z":1,"é":2,"你":3}')) :-
		generate_canonical(atom(Atom), {'你'-3, z-1, 'é'-2}).

	test(canonical_unicode_key_sorting_representations, deterministic(Atom == '{"a":1,"é":2,"你":3}')) :-
		generate_canonical(atom(Atom), {codes([0'你])-3, chars([a])-1, codes([0'é])-2}).

	test(canonical_unicode_string_representations, deterministic(Atom == '{"é":"你"}')) :-
		json(curly,dash,chars)::generate_canonical(atom(Atom), {chars(['é'])-chars(['你'])}).

	:- if(current_logtalk_flag(unicode, full)).

		% RFC 8785 section 3.2.3 sorting example (sorted by UTF-16 code units); U+FB33 is
		% written as a code point as it is decomposed by Unicode normalization when written as a character
		test(canonical_unicode_rfc8785_sorting, deterministic(Codes == [
				0'{, 0'", 0'\\, 0'r, 0'", 0':, 0'2, 0',,
				0'", 0'1, 0'", 0':, 0'4, 0',,
				0'", 0x80, 0'", 0':, 0'6, 0',,
				0'", 0'ö, 0'", 0':, 0'7, 0',,
				0'", 0'€, 0'", 0':, 0'1, 0',,
				0'", 0'😀, 0'", 0':, 0'5, 0',,
				0'", 0xFB33, 0'", 0':, 0'3, 0'}
			])) :-
			generate_canonical(codes(Codes), {
				codes([0'€])-1,
				codes([0xD])-2,
				codes([0xFB33])-3,
				codes([0'1])-4,
				codes([0'😀])-5,
				codes([0x80])-6,
				codes([0'ö])-7
			}).

		% supplementary plane characters sort by their surrogate pairs, thus before U+E000..U+FFFF
		test(canonical_unicode_key_sorting_supplementary, deterministic(Atom == '{"𐀀":1,"😀":2,"Ａ":3,"￥":4}')) :-
			generate_canonical(atom(Atom), {'￥'-4, 'Ａ'-3, '😀'-2, '𐀀'-1}).

		test(canonical_unicode_supplementary_literal, deterministic(Codes == [0'", 0'😀, 0'"])) :-
			generate_canonical(codes(Codes), codes([0'😀])).

		test(canonical_unicode_supplementary_key_codes, deterministic(Atom == '{"😀":1,"Ａ":2}')) :-
			json(curly,dash,codes)::generate_canonical(atom(Atom), {codes([0'Ａ])-2, codes([0'😀])-1}).

	:- endif.

:- end_object.
