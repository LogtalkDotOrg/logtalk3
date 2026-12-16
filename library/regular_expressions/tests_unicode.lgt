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


	:- uses(list, [
		member/2
	]).

	cover(regular_expression(_)).

	test(regular_expressions_named_group_unicode_text, deterministic(Named == [word-capture(0, 1, "é")])) :-
		search_named("(?<word>é)", "é", 0, 1, _, Named).

	test(regular_expressions_character_code_unicode, deterministic) :-
		matches("\\x{e9}", "é").

	test(regular_expressions_backreference_unicode, deterministic) :-
		matches("(é)\\g{1}", "éé"),
		\+ matches("(?i:(é)\\g{1})", "ée").

	test(regular_expressions_caseless_unicode, deterministic) :-
		matches("(?i:é)", "é"),
		\+ matches("(?i:é)", "E"),
		\+ matches("(?i:é)", "É").

	test(regular_expressions_shorthand_unicode, deterministic) :-
		matches("\\D", "é"),
		matches("\\W", "é"),
		\+ matches("\\w", "é"),
		\+ matches("[[:alpha:]]", "é").

	test(regular_expressions_unicode, deterministic((Start == 1, Length == 1))) :-
		search("é", "aé", Start, Length, _).

	test(regular_expressions_unicode_category_letters, deterministic, [condition(unicode_categories_supported)]) :-
		matches("\\p{L}+", "Ab"),
		matches("\\p{Lu}\\p{Ll}", "Ab"),
		matches("\\p{lu}\\p{lL}", "Ab"),
		matches("\\p{Lc}+", "Ab"),
		\+ matches("\\p{Lu}", "a"),
		\+ matches("\\p{L}", "7").

	test(regular_expressions_unicode_category_complement, deterministic, [condition(unicode_categories_supported)]) :-
		matches("\\P{L}+", "3!"),
		\+ matches("\\P{L}", "a"),
		matches("[\\P{L}a]+", "a3!"),
		matches("[^\\P{L}]+", "ab").

	test(regular_expressions_unicode_category_class, deterministic, [condition(unicode_categories_supported)]) :-
		matches("[\\p{L}\\p{Nd}_]+", "aB7_"),
		\+ matches("[\\p{L}\\p{Nd}_]", "!"),
		matches("[^\\p{L}]", "7"),
		\+ matches("[^\\p{L}]", "A").

	test(regular_expressions_unicode_category_general, deterministic, [condition(unicode_categories_supported)]) :-
		matches("\\p{N}\\p{Nd}\\p{P}\\p{S}\\p{Z}", "17!$ "),
		matches("\\p{C}", "\n"),
		matches("\\p{Cc}", "\n"),
		\+ matches("\\p{N}", "A").

	test(regular_expressions_unicode_category_case_scope, deterministic, [condition(unicode_categories_supported)]) :-
		matches("(?i:\\p{Lu}\\p{Ll})", "aA"),
		matches("(?i:[\\p{Lu}]+)", "aA"),
		\+ matches("(?i:\\P{Lu})", "a"),
		\+ matches("(?i:[\\P{Lu}])", "A"),
		matches("(?i:(?-i:\\p{Lu})\\p{Lu})", "Aa"),
		\+ matches("(?i:(?-i:\\p{Lu}))", "a").

	test(regular_expressions_unicode_category_non_ascii, deterministic, [condition(unicode_categories_supported)]) :-
		atom_codes('\\p{Lu}\\p{Ll}\\p{M}\\p{Nd}', Pattern),
		regular_expression(codes)::matches(Pattern, [201, 233, 769, 1632]),
		atom_codes('(?i:\\p{Lu})', Caseless),
		regular_expression(codes)::matches(Caseless, [233]),
		atom_codes('\\p{Cn}', Unassigned),
		regular_expression(codes)::matches(Unassigned, [888]).

	test(regular_expressions_unicode_category_subcategories, deterministic, [condition(unicode_categories_supported)]) :-
		forall(
			member(Category-Code, [
				'Cc'-127, 'Cf'-8205, 'Cn'-888, 'Co'-57344, 'Cs'-55296,
				'Lu'-65, 'Ll'-97, 'Lt'-453, 'Lm'-688, 'Lo'-20013,
				'Mn'-768, 'Mc'-2307, 'Me'-1160, 'Nd'-48, 'Nl'-8544, 'No'-178,
				'Pc'-95, 'Pd'-45, 'Pe'-41, 'Pf'-187, 'Pi'-171, 'Po'-33, 'Ps'-40,
				'Sc'-36, 'Sk'-94, 'Sm'-43, 'So'-169, 'Zl'-8232, 'Zp'-8233, 'Zs'-32
			]),
			(	atom_concat('\\p{', Category, Prefix),
				atom_concat(Prefix, '}', Pattern),
				atom_codes(Pattern, Codes),
				regular_expression(codes)::matches(Codes, [Code])
			)
		).

	test(regular_expressions_lookbehind_unicode_category_capture, deterministic, [condition(unicode_categories_supported)]) :-
		atom_codes('(?<=(\\p{L}{1,2}))b', Pattern),
		regular_expression(codes)::search(Pattern, [201, 233, 98], 2, 1, [capture(0, 2, [201, 233])]).

	test(regular_expressions_class_edge_hyphen_unicode_category, deterministic, [condition(unicode_categories_supported)]) :-
		matches("[\\p{L}-]+", "aZ-"),
		matches("[-\\p{L}]+", "-aZ"),
		\+ matches("[\\p{L}-]", "0").

	test(regular_expressions_newline_escape_unicode, deterministic) :-
		atom_codes('\\R', Pattern),
		regular_expression(codes)::matches(Pattern, [133]),
		regular_expression(codes)::matches(Pattern, [8232]),
		regular_expression(codes)::matches(Pattern, [8233]).

	test(regular_expressions_bsr_unicode_characters, deterministic) :-
		atom_codes('\\R', Pattern),
		forall(
			member(Code, [133, 8232, 8233]),
			(	regular_expression(codes)::matches(Pattern, [Code], [bsr(unicode)]),
				\+ regular_expression(codes)::matches(Pattern, [Code], [bsr(anycrlf)])
			)
		).

	test(regular_expressions_newline_unicode, true) :-
		atom_codes('^b$', Pattern),
		forall(
			member(Separator, [11, 12, 133, 8232, 8233]),
			regular_expression(codes)::search(Pattern, [97, Separator, 98], 2, 1, [], [newline(any), multiline(true)])
		),
		\+ regular_expression(codes)::search(Pattern, [97, 8232, 98], _, _, _, [newline(anycrlf), multiline(true)]).

	test(regular_expressions_newline_crlf_wide_class_retry, deterministic, [condition(null_character_supported)]) :-
		\+ search("[\\x{0}-\\x{ff}]A", "\r\nA", _, _, _, [newline(crlf)]).

	test(regular_expressions_lookbehind_unicode, deterministic) :-
		atom_codes('(?<=\\x{e9})b', Pattern),
		regular_expression(codes)::search(Pattern, [233, 98], 1, 1, []).

	test(regular_expressions_class_unicode_edge_characters, deterministic) :-
		atom_codes('[]-\\x{e9}]', Range),
		regular_expression(codes)::matches(Range, [233]),
		atom_codes('[-\\x{e9}]', Class),
		regular_expression(codes)::matches(Class, [233]),
		regular_expression(codes)::matches(Class, [45]).

	test(regular_expressions_class_escaped_non_ascii, deterministic) :-
		regular_expression(codes)::matches([91, 92, 233, 93], [233]).

	test(regular_expressions_class_space_unicode, deterministic) :-
		atom_codes('[\\h\\v]+', Pattern),
		regular_expression(codes)::matches(Pattern, [160, 5760, 6158, 8192, 8202, 8239, 8287, 12288, 133, 8232, 8233]),
		atom_codes('\\H', HorizontalComplement),
		\+ regular_expression(codes)::matches(HorizontalComplement, [160]),
		atom_codes('\\V', VerticalComplement),
		\+ regular_expression(codes)::matches(VerticalComplement, [8232]).

	test(regular_expressions_word_boundary_unicode, deterministic) :-
		atom_codes('\\b', Pattern),
		regular_expression(codes)::find_all(Pattern, [233, 97, 233], [match(1, 0, [], []), match(2, 0, [], [])]).

	test(regular_expressions_absolute_end_unicode, deterministic) :-
		atom_codes('a\\Z', Pattern),
		regular_expression(codes)::search(Pattern, [97, 8232], 0, 1, [], [newline(any)]),
		\+ regular_expression(codes)::search(Pattern, [97, 8232], _, _, _, [newline(anycrlf)]).

	test(regular_expressions_posix_ascii_unicode, deterministic) :-
		atom_codes('[[:ascii:]]', Ascii),
		atom_codes('[[:^ascii:]]', NotAscii),
		atom_codes('[[:^digit:]]', NotDigit),
		\+ regular_expression(codes)::matches(Ascii, [128]),
		regular_expression(codes)::matches(NotAscii, [128]),
		\+ regular_expression(codes)::matches(NotAscii, [127]),
		regular_expression(codes)::matches(NotDigit, [1632]).

	% auxiliary predicates

	% match the conservative null character support used by the arbitrary library
	null_character_supported :-
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == eclipse; Dialect == ji; Dialect == sicstus; Dialect == swi; Dialect == tau; Dialect == trealla).

	unicode_categories_supported :-
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == shumway; Dialect == swi; Dialect == trealla; Dialect == xvm).
