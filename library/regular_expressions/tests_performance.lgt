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


:- object(tests_performance(_N_),
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-11,
		comment is 'Performance tests for the "regular_expressions" library.',
		parameters is [
			'N' - 'Length in characters of each input text; a non-negative integer.'
		]
	]).

	:- uses(list, [
		append/3, length/2
	]).

	:- uses(lgtunit, [
		benchmark_reified/3
	]).

	test(matches_atom, true) :-
		benchmark_matches(atom, _N_).

	test(matches_chars, true) :-
		benchmark_matches(chars, _N_).

	test(matches_codes, true) :-
		benchmark_matches(codes, _N_).

	test(backreference_atom, true) :-
		benchmark_backreference(atom, _N_).

	test(backreference_chars, true) :-
		benchmark_backreference(chars, _N_).

	test(backreference_codes, true) :-
		benchmark_backreference(codes, _N_).

	test(search_atom, true) :-
		benchmark_search(atom, _N_).

	test(search_chars, true) :-
		benchmark_search(chars, _N_).

	test(search_codes, true) :-
		benchmark_search(codes, _N_).

	test(lookbehind_atom, true) :-
		benchmark_lookbehind(atom, _N_).

	test(lookbehind_chars, true) :-
		benchmark_lookbehind(chars, _N_).

	test(lookbehind_codes, true) :-
		benchmark_lookbehind(codes, _N_).

	test(word_boundary_atom, true) :-
		benchmark_word_boundary(atom, _N_).

	test(word_boundary_chars, true) :-
		benchmark_word_boundary(chars, _N_).

	test(word_boundary_codes, true) :-
		benchmark_word_boundary(codes, _N_).

	test(newline_escape_atom, true) :-
		benchmark_newline_escape(atom, _N_).

	test(newline_escape_chars, true) :-
		benchmark_newline_escape(chars, _N_).

	test(newline_escape_codes, true) :-
		benchmark_newline_escape(codes, _N_).

	test(bsr_anycrlf_atom, true) :-
		benchmark_bsr_anycrlf(atom, _N_).

	test(bsr_anycrlf_chars, true) :-
		benchmark_bsr_anycrlf(chars, _N_).

	test(bsr_anycrlf_codes, true) :-
		benchmark_bsr_anycrlf(codes, _N_).

	test(find_all_named_atom, true) :-
		benchmark_find_all_named(atom, _N_).

	test(find_all_named_chars, true) :-
		benchmark_find_all_named(chars, _N_).

	test(find_all_named_codes, true) :-
		benchmark_find_all_named(codes, _N_).

	test(split_atom, true) :-
		benchmark_split(atom, _N_).

	test(split_chars, true) :-
		benchmark_split(chars, _N_).

	test(split_codes, true) :-
		benchmark_split(codes, _N_).

	test(replace_atom, true) :-
		benchmark_replace(atom, _N_).

	test(replace_chars, true) :-
		benchmark_replace(chars, _N_).

	test(replace_codes, true) :-
		benchmark_replace(codes, _N_).

	% auxiliary predicates
	%
	% build inputs before timing so the measurements only cover the library calls

	benchmark_matches(Representation, Length) :-
		repeated_code(Length, 0'a, Codes, []),
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, '^a*$', Pattern),
		benchmark_reified(regular_expression(Representation)::matches(Pattern, Text), _, Outcome),
		Outcome == success.

	benchmark_backreference(Representation, Length) :-
		repeated_code(Length, 0'a, Codes, []),
		representation_text(Representation, Codes, Text),
		backreference_pattern(Length, PatternAtom),
		pattern_text(Representation, PatternAtom, Pattern),
		benchmark_reified(regular_expression(Representation)::matches(Pattern, Text), _, Outcome),
		Outcome == success.

	benchmark_search(Representation, TextLength) :-
		search_input(TextLength, Codes, PatternAtom, ExpectedStart, ExpectedLength),
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, PatternAtom, Pattern),
		benchmark_reified(regular_expression(Representation)::search(Pattern, Text, Start, Length, Captures), _, Outcome),
		Outcome == success,
		Start == ExpectedStart, Length == ExpectedLength, Captures == [].

	benchmark_lookbehind(Representation, TextLength) :-
		lookbehind_input(TextLength, Codes, PatternAtom, ExpectedStart, ExpectedLength),
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, PatternAtom, Pattern),
		benchmark_reified(regular_expression(Representation)::search(Pattern, Text, Start, Length, Captures), _, Outcome),
		Outcome == success,
		Start == ExpectedStart, Length == ExpectedLength, Captures == [].

	benchmark_word_boundary(Representation, TextLength) :-
		repeated_code(TextLength, 0'a, Codes, []),
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, '\\bZ', Pattern),
		benchmark_reified(regular_expression(Representation)::search(Pattern, Text, _, _, _), _, Outcome),
		Outcome == failure.

	benchmark_newline_escape(Representation, TextLength) :-
		newline_escape_input(TextLength, Codes, ExpectedStart, ExpectedLength),
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, '\\R$', Pattern),
		benchmark_reified(regular_expression(Representation)::search(Pattern, Text, Start, Length, Captures), _, Outcome),
		(	TextLength =:= 0 ->
			Outcome == failure
		;	Outcome == success,
			Start == ExpectedStart, Length == ExpectedLength, Captures == []
		).

	benchmark_bsr_anycrlf(Representation, TextLength) :-
		repeated_code(TextLength, 12, Codes, []),
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, '\\R', Pattern),
		benchmark_reified(regular_expression(Representation)::search(Pattern, Text, _, _, _, [bsr(anycrlf)]), _, Outcome),
		Outcome == failure.

	newline_escape_input(0, [], 0, 0) :- !.
	newline_escape_input(1, [10], 0, 1) :- !.
	newline_escape_input(TextLength, Codes, Start, 2) :-
		Start is TextLength - 2,
		repeated_code(Start, 0'a, Codes, [13, 10]).

	lookbehind_input(0, [], '(?<=)$', 0, 0) :-
		!.
	lookbehind_input(1, [0'b], 'b$', 0, 1) :-
		!.
	lookbehind_input(TextLength, Codes, '(?<=a{1,3})b$', Start, 1) :-
		Start is TextLength - 1,
		repeated_code(Start, 0'a, Codes, [0'b]).

	benchmark_find_all_named(Representation, TextLength) :-
		records(TextLength, Codes),
		Count is TextLength // 17,
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, '(?<word>[a-z]+)', Pattern),
		benchmark_reified(regular_expression(Representation)::find_all_named(Pattern, Text, Matches), _, Outcome),
		Outcome == success,
		representation_text(Representation, [97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112], Word),
		length(Matches, Count),
		verify_named_matches(Matches, 0, Word).

	benchmark_split(Representation, TextLength) :-
		records(TextLength, Codes),
		Count is TextLength // 17,
		Remainder is TextLength mod 17,
		repeated_code(Remainder, 0'!, RemainderCodes, []),
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, ',', Pattern),
		benchmark_reified(regular_expression(Representation)::split(Pattern, Text, Parts), _, Outcome),
		Outcome == success,
		representation_text(Representation, [97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112], Word),
		representation_text(Representation, RemainderCodes, LastPart),
		PartsCount is Count + 1,
		length(Parts, PartsCount),
		verify_parts(Parts, Count, Word, LastPart).

	benchmark_replace(Representation, TextLength) :-
		records(TextLength, Codes),
		representation_text(Representation, Codes, Text),
		pattern_text(Representation, '(?<word>[a-z]+)', Pattern),
		pattern_text(Representation, '${word}${word}', Replacement),
		doubled_records(TextLength, ExpectedCodes),
		representation_text(Representation, ExpectedCodes, Expected),
		benchmark_reified(regular_expression(Representation)::replace(Pattern, Text, Replacement, Result), _, Outcome),
		Outcome == success, Result == Expected.

	search_input(0, [], '$', 0, 0) :-
		!.
	search_input(TextLength, Codes, 'Z$', Start, 1) :-
		Start is TextLength - 1,
		repeated_code(Start, 0'a, Codes, [0'Z]).

	backreference_pattern(TextLength, Pattern) :-
		Half is TextLength // 2,
		Remainder is TextLength mod 2,
		number_codes(Half, HalfCodes),
		number_codes(Remainder, RemainderCodes),
		atom_codes('^(?<word>a{', Prefix),
		atom_codes('})\\g{word}a{', Middle),
		atom_codes('}$', Suffix),
		append(Prefix, HalfCodes, First),
		append(First, Middle, Second),
		append(Second, RemainderCodes, Third),
		append(Third, Suffix, PatternCodes),
		atom_codes(Pattern, PatternCodes).

	pattern_text(Representation, Atom, Text) :-
		atom_codes(Atom, Codes),
		representation_text(Representation, Codes, Text).

	representation_text(atom, Codes, Atom) :-
		atom_codes(Atom, Codes).
	representation_text(chars, Codes, Characters) :-
		atom_codes(Atom, Codes),
		atom_chars(Atom, Characters).
	representation_text(codes, Codes, Codes).

	repeated_code(0, _, Tail, Tail) :-
		!.
	repeated_code(Count, Code, [Code| Codes], Tail) :-
		NextCount is Count - 1,
		repeated_code(NextCount, Code, Codes, Tail).

	% Each record contains sixteen letters followed by a comma. A short
	% non-matching suffix makes the total length exactly TextLength.
	records(TextLength, Codes) :-
		Count is TextLength // 17,
		Remainder is TextLength mod 17,
		repeated_code(Remainder, 0'!, Tail, []),
		records(Count, Codes, Tail).

	records(0, Tail, Tail) :-
		!.
	records(Count, [97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 44| Codes], Tail) :-
		NextCount is Count - 1,
		records(NextCount, Codes, Tail).

	doubled_records(TextLength, Codes) :-
		Count is TextLength // 17,
		Remainder is TextLength mod 17,
		repeated_code(Remainder, 0'!, Tail, []),
		doubled_records(Count, Codes, Tail).

	doubled_records(0, Tail, Tail) :-
		!.
	doubled_records(Count, [97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112,
			97, 98, 99, 100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 44| Codes], Tail) :-
		NextCount is Count - 1,
		doubled_records(NextCount, Codes, Tail).

	verify_named_matches([], _, _).
	verify_named_matches([match(Start, 16, Word, [capture(Start, 16, Word)], [word-capture(Start, 16, Word)])| Matches], Start, Word) :-
		NextStart is Start + 17,
		verify_named_matches(Matches, NextStart, Word).

	verify_parts([Empty], 0, _, Empty) :-
		!.
	verify_parts([Word| Parts], Count, Word, Empty) :-
		Count > 0,
		NextCount is Count - 1,
		verify_parts(Parts, NextCount, Word, Empty).

:- end_object.
