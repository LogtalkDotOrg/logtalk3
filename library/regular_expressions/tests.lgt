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

	test(regular_expressions_unicode_category_invalid, error(domain_error(regular_expression, _))) :-
		matches("\\p{Unknown}", "a").

	test(regular_expressions_unicode_category_malformed, error(domain_error(regular_expression, _))) :-
		matches("[\\p{L]", "a").

	test(regular_expressions_unicode_category_range, error(domain_error(regular_expression, _))) :-
		matches("[\\p{L}-z]", "a").

	test(regular_expressions_unicode_category_unsupported, error(resource_error(unicode_regex_categories)), [condition(\+ unicode_categories_supported)]) :-
		matches("\\p{L}", "a").

	test(regular_expressions_deterministic_matches, deterministic(true)) :-
		matches("(a|a)*ab", "aaab").

	test(regular_expressions_deterministic_matches_options, deterministic(true)) :-
		matches("(a|a)*ab", "AAAB", [case_insensitive(true)]).

	test(regular_expressions_deterministic_search, deterministic((Start == 0, Length == 1, Captures == [capture(0, 1, "a")]))) :-
		search("(a|aa)", "aa", Start, Length, Captures).

	test(regular_expressions_deterministic_search_options, deterministic((Start == 0, Length == 1, Captures == [capture(0, 1, "A")]))) :-
		search("(a|aa)", "AA", Start, Length, Captures, [case_insensitive(true)]).

	test(regular_expressions_deterministic_search_named, deterministic((Start == 0, Length == 1, Captures == [capture(0, 1, "a")], Named == [item-capture(0, 1, "a")]))) :-
		search_named("(?<item>a|aa)", "aa", Start, Length, Captures, Named).

	test(regular_expressions_deterministic_search_named_options, deterministic((Start == 0, Length == 1, Captures == [capture(0, 1, "A")], Named == [item-capture(0, 1, "A")]))) :-
		search_named("(?<item>a|aa)", "AA", Start, Length, Captures, Named, [case_insensitive(true)]).

	test(regular_expressions_deterministic_find_all, deterministic(Matches == [match(0, 1, "a", []), match(1, 1, "a", [])])) :-
		find_all("a|aa", "aa", Matches).

	test(regular_expressions_deterministic_find_all_options, deterministic(Matches == [match(0, 1, "A", []), match(1, 1, "A", [])])) :-
		find_all("a|aa", "AA", Matches, [case_insensitive(true)]).

	test(regular_expressions_deterministic_find_all_named, deterministic(Matches == [match(0, 1, "a", [capture(0, 1, "a")], [item-capture(0, 1, "a")])])) :-
		find_all_named("(?<item>a|aa)", "a", Matches).

	test(regular_expressions_deterministic_find_all_named_options, deterministic(Matches == [match(0, 1, "A", [capture(0, 1, "A")], [item-capture(0, 1, "A")])])) :-
		find_all_named("(?<item>a|aa)", "A", Matches, [case_insensitive(true)]).

	test(regular_expressions_deterministic_split, deterministic(Parts == ["", "", ""])) :-
		split("a|aa", "aa", Parts).

	test(regular_expressions_deterministic_split_options, deterministic(Parts == ["", "", ""])) :-
		split("a|aa", "AA", Parts, [case_insensitive(true)]).

	test(regular_expressions_deterministic_replace, deterministic(Result == "xx")) :-
		replace("a|aa", "aa", "x", Result).

	test(regular_expressions_deterministic_replace_options, deterministic(Result == "xx")) :-
		replace("a|aa", "AA", "x", Result, [case_insensitive(true)]).

	test(regular_expressions_options_defaults, deterministic) :-
		matches("a", "a", []),
		\+ matches("a", "A", []),
		\+ matches(".", "\n", []),
		\+ search("^b", "a\nb", _, _, _, []).

	test(regular_expressions_options_caseless, deterministic) :-
		matches("[a-c]+", "ABc", [case_insensitive(true)]),
		\+ matches("[a-c]+", "ABc", [case_insensitive(false)]).

	test(regular_expressions_options_dotall, deterministic) :-
		matches("a.b", "a\nb", [dotall(true)]),
		\+ matches("a.b", "a\nb", [dotall(false)]).

	test(regular_expressions_options_multiline, deterministic((Start == 2, Length == 1))) :-
		search("^b$", "a\nb\nc", Start, Length, [], [multiline(true)]).

	test(regular_expressions_options_combined, deterministic) :-
		search("^a.b$", "x\nA\nb\nz", 2, 3, [], [case_insensitive(true), dotall(true), multiline(true)]).

	test(regular_expressions_options_scoped_override, deterministic) :-
		matches("a(?-i:b)c", "AbC", [case_insensitive(true)]),
		\+ matches("a(?-i:b)c", "ABC", [case_insensitive(true)]),
		matches("a(?i:b)c", "aBc", [case_insensitive(false)]),
		matches(".(?-s:.) .", "\na x", [dotall(true)]),
		\+ matches(".(?-s:.)", "\n\n", [dotall(true)]),
		\+ search("(?-m:^b)", "a\nb", _, _, _, [multiline(true)]).

	test(regular_expressions_options_repeated, deterministic) :-
		matches("a", "A", [case_insensitive(true), case_insensitive(false)]),
		\+ matches("a", "A", [case_insensitive(false), case_insensitive(true)]).

	test(regular_expressions_options_find_all, deterministic(Matches == [match(0, 1, "A", []), match(2, 1, "a", [])])) :-
		find_all("a", "A_a", Matches, [case_insensitive(true)]).

	test(regular_expressions_options_split, deterministic(Parts == ["a", "b", "c"])) :-
		split("x", "aXbxc", Parts, [case_insensitive(true)]).

	test(regular_expressions_options_variable, error(instantiation_error)) :-
		matches("a", "a", _).

	test(regular_expressions_options_partial, error(instantiation_error)) :-
		search("a", "a", _, _, _, [dotall(true)| _]).

	test(regular_expressions_options_element_variable, error(instantiation_error)) :-
		find_all("a", "a", _, [_]).

	test(regular_expressions_options_not_list, error(type_error(list, _))) :-
		split("a", "a", _, invalid).

	test(regular_expressions_options_noncompound, error(type_error(compound, _))) :-
		matches("a", "a", [invalid]).

	test(regular_expressions_options_unknown, error(domain_error(option, _))) :-
		matches("a", "a", [unknown(true)]).

	test(regular_expressions_options_invalid_value, error(domain_error(option, _))) :-
		matches("a", "a", [dotall(invalid)]).

	test(regular_expressions_options_variable_value, error(domain_error(option, _))) :-
		matches("a", "a", [multiline(_)]).

	test(regular_expressions_newline_default, deterministic) :-
		matches(".", "\r"), \+ matches(".", "\n"),
		matches(".", "\r", [newline(lf)]).

	test(regular_expressions_newline_cr, deterministic) :-
		matches(".", "\n", [newline(cr)]),
		\+ matches(".", "\r", [newline(cr)]),
		search("^b$", "a\rb\rc", 2, 1, [], [newline(cr), multiline(true)]),
		\+ search("^b$", "a\nb\nc", _, _, _, [newline(cr), multiline(true)]).

	test(regular_expressions_newline_crlf, deterministic) :-
		matches(".", "\r", [newline(crlf)]),
		matches(".", "\n", [newline(crlf)]),
		matches("\\r.", "\r\n", [newline(crlf)]),
		\+ search(".", "\r\n", _, _, _, [newline(crlf)]),
		search("^a$", "a\r\nb", 0, 1, [], [newline(crlf), multiline(true)]),
		\+ search("^a$", "a\nb", _, _, _, [newline(crlf), multiline(true)]).

	test(regular_expressions_newline_anycrlf, deterministic(Matches == [match(0, 1, "a", []), match(2, 1, "b", []), match(4, 1, "c", []), match(7, 1, "d", [])])) :-
		\+ matches(".", "\r", [newline(anycrlf)]),
		\+ matches(".", "\n", [newline(anycrlf)]),
		find_all("^.$", "a\rb\nc\r\nd", Matches, [newline(anycrlf), multiline(true)]).

	test(regular_expressions_newline_any, deterministic) :-
		\+ matches(".", "\f", [newline(any)]),
		matches(".", "\f", [newline(anycrlf)]),
		search("^b$", "a\fb", 2, 1, [], [newline(any), multiline(true)]).

	test(regular_expressions_newline_any_crlf_boundaries, deterministic) :-
		\+ search(".", "\r\n", _, _, _, [newline(any)]),
		\+ matches(".", "\r", [newline(any)]),
		\+ matches(".", "\n", [newline(any)]),
		search("^b$", "a\r\nb", 3, 1, [], [newline(any), multiline(true)]),
		search("a$", "a\r\n", 0, 1, [], [newline(any)]).

	test(regular_expressions_newline_any_empty_matches, deterministic(Matches == [match(0, 0, "", []), match(2, 0, "", [])])) :-
		find_all("", "\r\n", Matches, [newline(any)]).

	test(regular_expressions_newline_escape_ascii, deterministic) :-
		matches("\\R", "\r\n"),
		matches("\\R", "\r"),
		matches("\\R", "\n"),
		matches("\\R", "\f"),
		regular_expression(codes)::matches([92, 82], [11]),
		\+ matches("\\R", "a"),
		\+ matches("\\R", "").

	test(regular_expressions_newline_escape_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('\\R', Pattern),
		regular_expression(codes)::matches(Pattern, [133]),
		regular_expression(codes)::matches(Pattern, [8232]),
		regular_expression(codes)::matches(Pattern, [8233]).

	test(regular_expressions_newline_escape_atomic, deterministic) :-
		\+ matches("\\R\\n", "\r\n"),
		\+ matches("(\\R)\\n", "\r\n"),
		matches("\\R\\n", "\r\n\n"),
		matches("(?:\\R|\\r)\\n", "\r\n").

	test(regular_expressions_newline_escape_options, deterministic) :-
		matches("\\R", "\r\n", [newline(lf)]),
		matches("\\R", "\n", [newline(cr)]),
		matches("\\R", "\r", [newline(crlf)]),
		matches("\\R", "\n", [newline(nul), dotall(true)]),
		matches("(?s:\\R)", "\n"),
		matches("(?-s:\\R)", "\n", [dotall(true)]).

	test(regular_expressions_bsr_defaults, deterministic) :-
		matches("\\R", "\f"),
		matches("\\R", "\f", [bsr(unicode)]),
		\+ matches("\\R", "\f", [bsr(anycrlf)]).

	test(regular_expressions_bsr_anycrlf, deterministic) :-
		matches("\\R", "\r", [bsr(anycrlf)]),
		matches("\\R", "\n", [bsr(anycrlf)]),
		matches("\\R", "\r\n", [bsr(anycrlf)]),
		\+ matches("\\R", "\f", [bsr(anycrlf)]),
		regular_expression(codes)::matches([92, 82], [11], [bsr(unicode)]),
		\+ regular_expression(codes)::matches([92, 82], [11], [bsr(anycrlf)]),
		\+ matches("\\R\\n", "\r\n", [bsr(anycrlf)]).

	test(regular_expressions_bsr_unicode_characters, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('\\R', Pattern),
		forall(
			member(Code, [133, 8232, 8233]),
			(	regular_expression(codes)::matches(Pattern, [Code], [bsr(unicode)]),
				\+ regular_expression(codes)::matches(Pattern, [Code], [bsr(anycrlf)])
			)
		).

	test(regular_expressions_bsr_independent_newline, deterministic) :-
		matches("\\R", "\f", [bsr(unicode), newline(cr)]),
		\+ matches("\\R", "\f", [bsr(anycrlf), newline(any)]),
		matches(".", "\f", [bsr(anycrlf), newline(lf)]),
		\+ matches(".", "\f", [bsr(unicode), newline(any)]),
		matches("\\v", "\f", [bsr(anycrlf)]),
		matches("(?s:\\R)", "\n", [bsr(anycrlf)]).

	test(regular_expressions_bsr_independent_empty_advancement, deterministic) :-
		find_all("", "\r\n", [match(0, 0, "", []), match(1, 0, "", []), match(2, 0, "", [])], [bsr(anycrlf), newline(lf)]),
		find_all("", "\r\n", [match(0, 0, "", []), match(2, 0, "", [])], [bsr(unicode), newline(crlf)]).

	test(regular_expressions_bsr_prefixes, deterministic) :-
		\+ matches("(*BSR_ANYCRLF)\\R", "\f"),
		matches("(*BSR_UNICODE)\\R", "\f", [bsr(anycrlf)]),
		\+ matches("(*BSR_ANYCRLF)\\R", "\f", [bsr(unicode)]),
		matches("(*BSR_ANYCRLF)(*BSR_UNICODE)\\R", "\f"),
		\+ matches("(*BSR_UNICODE)(*BSR_ANYCRLF)\\R", "\f"),
		matches("(*BSR_UNICODE)", "").

	test(regular_expressions_bsr_interleaved_prefixes, deterministic) :-
		matches("(*CR)(*BSR_UNICODE)(*LF)\\R", "\f", [bsr(anycrlf)]),
		\+ matches("(*BSR_UNICODE)(*CRLF)(*BSR_ANYCRLF)\\R", "\f"),
		matches("(*BSR_ANYCRLF)(*CR)(*LF).", "\r"),
		\+ matches("(*BSR_UNICODE)(*LF)(*CR).", "\r").

	test(regular_expressions_bsr_duplicate_options, deterministic) :-
		matches("\\R", "\f", [bsr(unicode), bsr(anycrlf)]),
		\+ matches("\\R", "\f", [bsr(anycrlf), bsr(unicode)]).

	test(regular_expressions_bsr_invalid, error(domain_error(option, _))) :-
		matches("\\R", "a", [bsr(invalid)]).

	test(regular_expressions_bsr_variable, error(domain_error(option, _))) :-
		matches("\\R", "a", [bsr(_)]).

	test(regular_expressions_bsr_prefix_nested, error(domain_error(regular_expression, _))) :-
		matches("a(*BSR_UNICODE)b", "ab").

	test(regular_expressions_bsr_prefix_invalid, error(domain_error(regular_expression, _))) :-
		matches("(*BSR_INVALID)\\R", "a").

	test(regular_expressions_bsr_find_all, deterministic(Matches == [match(1, 2, "\r\n", []), match(4, 1, "\n", [])])) :-
		find_all("\\R", "a\r\n\f\nb", Matches, [bsr(anycrlf)]).

	test(regular_expressions_bsr_split, deterministic(Parts == ["a\f", "b", "c"])) :-
		split("\\R", "a\f\r\nb\nc", Parts, [bsr(anycrlf)]).

	test(regular_expressions_bsr_replace, deterministic(Result == "a\f-b-c")) :-
		replace("\\R", "a\f\r\nb\nc", "-", Result, [bsr(anycrlf)]).

	test(regular_expressions_bsr_lookbehind, deterministic) :-
		search("(?<=\\R)b", "\r\nb", 2, 1, [], [bsr(anycrlf)]),
		\+ search("(?<=\\R)b", "\fb", _, _, _, [bsr(anycrlf)]),
		search("(?<=\\R)b", "\fb", 1, 1, [], [bsr(unicode)]),
		search("(*BSR_UNICODE)(?<=(\\R))b", "\fb", 1, 1, [capture(0, 1, "\f")], [bsr(anycrlf)]),
		\+ search("(*BSR_ANYCRLF)(?<=\\R)b", "\fb", _, _, _, [bsr(unicode)]).

	test(regular_expressions_bsr_lookbehind_limit, error(domain_error(regular_expression, _))) :-
		matches("(?<=\\R{128})a", "a", [bsr(anycrlf)]).

	test(regular_expressions_newline_escape_repetition, deterministic) :-
		matches("\\R+", "\r\n\n\r"),
		matches("\\R{1,2}", "\r\n"),
		\+ matches("\\R{2}", "\r\n"),
		matches("(\\R)\\g{1}", "\r\n\r\n"),
		\+ matches("(\\R)\\g{1}", "\r\n\n").

	test(regular_expressions_newline_escape_lazy_repetition, deterministic(Matches == [match(0, 2, "\r\n", []), match(2, 1, "\n", [])])) :-
		find_all("\\R+?", "\r\n\n", Matches).

	test(regular_expressions_newline_escape_find_all, deterministic(Matches == [match(1, 2, "\r\n", []), match(3, 1, "\n", []), match(4, 1, "\r", [])])) :-
		find_all("\\R", "a\r\n\n\rb", Matches).

	test(regular_expressions_newline_escape_split, deterministic(Parts == ["a", "b", "c"])) :-
		split("\\R", "a\r\nb\rc", Parts).

	test(regular_expressions_newline_escape_replace, deterministic(Result == "a-b-c")) :-
		replace("\\R", "a\r\nb\nc", "-", Result).

	test(regular_expressions_newline_escape_lookbehind, deterministic(Captures == [capture(0, 2, "\r\n")])) :-
		search("(?<=(\\R))b", "\r\nb", 2, 1, Captures),
		\+ search("(?<=\\R\\n)b", "\r\nb", _, _, _).

	test(regular_expressions_newline_escape_lookbehind_bound, deterministic) :-
		matches("(?<=\\R{0,127})a", "a").

	test(regular_expressions_newline_escape_lookbehind_limit, error(domain_error(regular_expression, _))) :-
		matches("(?<=\\R{0,128})a", "a").

	test(regular_expressions_newline_escape_lookbehind_unbounded, error(domain_error(regular_expression, _))) :-
		matches("(?<=\\R*)a", "a").

	test(regular_expressions_newline_escape_search_crlf, deterministic) :-
		\+ search("(?<=\\s)\\RA", "\r\nA", _, _, _, [newline(crlf)]),
		search("(?<=\\r)\\RA", "\r\nA", 1, 2, [], [newline(crlf)]).

	test(regular_expressions_newline_nul, deterministic) :-
		atom_codes('.', Dot),
		atom_codes('^b$', Pattern),
		\+ regular_expression(codes)::matches(Dot, [0], [newline(nul)]),
		regular_expression(codes)::matches(Dot, [0], [newline(lf)]),
		regular_expression(codes)::search(Pattern, [97, 0, 98], 2, 1, [], [newline(nul), multiline(true)]).

	test(regular_expressions_newline_unicode, true, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('^b$', Pattern),
		forall(
			member(Separator, [11, 12, 133, 8232, 8233]),
			regular_expression(codes)::search(Pattern, [97, Separator, 98], 2, 1, [], [newline(any), multiline(true)])
		),
		\+ regular_expression(codes)::search(Pattern, [97, 8232, 98], _, _, _, [newline(anycrlf), multiline(true)]).

	test(regular_expressions_newline_terminal, deterministic) :-
		search("a$", "a\r\n", 0, 1, [], [newline(crlf)]),
		search("a$", "a\r", 0, 1, [], [newline(cr)]),
		\+ search("a$", "a\r\n", _, _, _, [newline(cr)]).

	test(regular_expressions_newline_scoped_modifiers, deterministic) :-
		search("(?m:^a$)", "A\r\nb", 0, 1, [], [newline(crlf), case_insensitive(true)]),
		\+ search("(?-m:^a$)", "A\r\nb", _, _, _, [newline(crlf), case_insensitive(true), multiline(true)]),
		matches("(?s:.)", "\r", [newline(anycrlf)]).

	test(regular_expressions_newline_crlf_explicit, deterministic) :-
		search("[\\r\\n]A", "\r\nA", 1, 2, [], [newline(crlf)]),
		search("(?m:\\r$)", "a\r\nb", 1, 1, [], [newline(anycrlf)]),
		search("(?m:\\r^\\n)", "a\r\nb", 1, 2, [], [newline(anycrlf)]),
		\+ search("(?m:\\r$)", "a\r\nb", _, _, _, [newline(crlf)]).

	test(regular_expressions_newline_crlf_class_retry, deterministic) :-
		\+ search("[\\x{1}-\\x{7f}]A", "\r\nA", _, _, _, [newline(crlf)]),
		\+ search("[\\x{9}-\\x{b}]A", "\r\nA", _, _, _, [newline(crlf)]),
		\+ search("[\\x{9}-\\x{e}]A", "\r\nA", _, _, _, [newline(crlf)]),
		\+ search("\\sA", "\r\nA", _, _, _, [newline(crlf)]),
		\+ search("[^\\r]A", "\r\nA", _, _, _, [newline(crlf)]),
		\+ search("[^\\r-\\r]A", "\r\nA", _, _, _, [newline(crlf)]),
		search("[\\x{1}-\\x{a}]A", "\r\nA", 1, 2, [], [newline(crlf)]),
		search("[\\x{9}-\\x{d}]A", "\r\nA", 1, 2, [], [newline(crlf)]),
		search("[^\\rX]A", "\r\nA", 1, 2, [], [newline(crlf)]).

	test(regular_expressions_newline_crlf_nul_class_retry, deterministic, [condition(null_character_supported)]) :-
		search("[\\x{0}-\\x{a}]A", "\r\nA", 1, 2, [], [newline(crlf)]).

	test(regular_expressions_newline_crlf_wide_class_retry, deterministic, [condition((\+ current_logtalk_flag(unicode, unsupported), null_character_supported))]) :-
		\+ search("[\\x{0}-\\x{ff}]A", "\r\nA", _, _, _, [newline(crlf)]).

	test(regular_expressions_newline_crlf_caseless_retry, deterministic) :-
		search("(?i:\\na)", "\r\nA", 1, 2, [], [newline(crlf)]),
		search("(?i:\\rZ|\\sa)", "\r\nA", 1, 2, [], [newline(crlf)]).

	test(regular_expressions_newline_crlf_range_start_retry, deterministic) :-
		search("[\\x{a}-\\x{b}]A", "\r\nA", 1, 2, [], [newline(crlf)]),
		search("[\\x{d}-\\x{e}]Z|\\sA", "\r\nA", 1, 2, [], [newline(crlf)]).

	test(regular_expressions_newline_pattern_settings, deterministic) :-
		matches("(*CR).", "\n"),
		\+ matches("(*LF).", "\n", [newline(cr)]),
		\+ search("(*CRLF).", "\r\n", _, _, _),
		\+ matches("(*ANYCRLF).", "\r"),
		\+ matches("(*ANY).", "\f"),
		matches("(*LF)(*CR).", "\n"),
		\+ matches("(*CR)(*LF).", "\n"),
		matches("(*CR)", "").

	test(regular_expressions_newline_pattern_nul, deterministic) :-
		atom_codes('(*NUL).', Pattern),
		\+ regular_expression(codes)::matches(Pattern, [0]),
		regular_expression(codes)::matches(Pattern, [10]).

	test(regular_expressions_newline_pattern_nested, error(domain_error(regular_expression, _))) :-
		matches("a(*CR)b", "ab").

	test(regular_expressions_newline_pattern_unknown, error(domain_error(regular_expression, _))) :-
		matches("(*UNKNOWN)a", "a").

	test(regular_expressions_newline_crlf_consumed, deterministic) :-
		matches("(?s:.(?m:^).)", "\r\n", [newline(anycrlf)]),
		matches("(?s:.(?m:$).)", "\r\n", [newline(anycrlf)]),
		\+ matches("(?s:.(?m:^).)", "\r\n", [newline(crlf)]).

	test(regular_expressions_newline_empty_matches, deterministic(Matches == [match(0, 0, "", []), match(1, 0, "", []), match(3, 0, "", []), match(4, 0, "", [])])) :-
		find_all("", "a\r\nb", Matches, [newline(anycrlf)]).

	test(regular_expressions_newline_split, deterministic(Parts == ["", "a", "\r\n", "b", ""])) :-
		split("", "a\r\nb", Parts, [newline(crlf)]).

	test(regular_expressions_newline_replace, deterministic(Result == "-a-\r\n-b-")) :-
		replace("", "a\r\nb", "-", Result, [newline(anycrlf)]).

	test(regular_expressions_newline_duplicates, deterministic) :-
		matches(".", "\r", [newline(lf), newline(cr)]),
		\+ matches(".", "\r", [newline(cr), newline(lf)]).

	test(regular_expressions_newline_invalid, error(domain_error(option, _))) :-
		matches(".", "a", [newline(invalid)]).

	test(regular_expressions_newline_variable, error(domain_error(option, _))) :-
		matches(".", "a", [newline(_)]).

	test(regular_expressions_matches_literal, deterministic) :-
		matches("abc", "abc").

	test(regular_expressions_matches_entire, fail) :-
		matches("b", "abc").

	test(regular_expressions_empty, deterministic) :-
		matches("", "").

	test(regular_expressions_alternation, deterministic) :-
		matches("a|bc", "bc").

	test(regular_expressions_repetition_backtracks, deterministic) :-
		matches("a*ab", "aaab").

	test(regular_expressions_lazy_star, deterministic((Start == 0, Length == 1))) :-
		search("a*?a", "aaa", Start, Length, _).

	test(regular_expressions_lazy_plus, deterministic((Start == 0, Length == 2))) :-
		search("a+?a", "aaaa", Start, Length, _).

	test(regular_expressions_lazy_optional, deterministic((Start == 0, Length == 1))) :-
		search("a??a", "aa", Start, Length, _).

	test(regular_expressions_lazy_bounded, deterministic((Start == 0, Length == 3))) :-
		search("a{2,4}?a", "aaaaa", Start, Length, _).

	test(regular_expressions_lazy_unbounded, deterministic((Start == 0, Length == 3))) :-
		search("a{2,}?a", "aaaaa", Start, Length, _).

	test(regular_expressions_lazy_exact, deterministic((Start == 0, Length == 2))) :-
		search("a{2}?", "aaaa", Start, Length, _).

	test(regular_expressions_lazy_backtracks, deterministic) :-
		matches("a*?ab", "aaab").

	test(regular_expressions_lazy_captures, deterministic(Captures == [capture(0, 2, "aa"), capture(2, 2, "ab")])) :-
		search("(a+?)(ab)", "aaab", 0, 4, Captures).

	test(regular_expressions_lazy_nested_capture, deterministic(Captures == [capture(0, 1, "a")])) :-
		search("(a)+?b", "ab", 0, 2, Captures).

	test(regular_expressions_lazy_empty_repeat, deterministic) :-
		matches("(?:a?)*?b", "b"), matches("(?:a?){2,}?b", "b").

	test(regular_expressions_lazy_find_all, deterministic(Matches == [match(0, 1, "a", []), match(1, 1, "a", []), match(2, 1, "a", [])])) :-
		find_all("a+?", "aaa", Matches).

	test(regular_expressions_possessive_star, fail) :-
		matches("a*+a", "aaa").

	test(regular_expressions_possessive_plus, fail) :-
		matches("a++a", "aaa").

	test(regular_expressions_possessive_optional, fail) :-
		matches("a?+a", "a").

	test(regular_expressions_possessive_bounded, fail) :-
		matches("a{2,4}+a", "aaa").

	test(regular_expressions_possessive_unbounded, fail) :-
		matches("a{2,}+a", "aaa").

	test(regular_expressions_possessive_exact, deterministic) :-
		matches("a{2}+a", "aaa").

	test(regular_expressions_possessive_alternative, deterministic) :-
		matches("(?:a|ab){1}c", "abc"),
		\+ matches("(?:a|ab){1}+c", "abc").

	test(regular_expressions_possessive_capture, deterministic(Captures == [capture(2, 1, "a")])) :-
		search("(a)++b", "aaab", 0, 4, Captures).

	test(regular_expressions_possessive_empty, deterministic) :-
		matches("(?:a?)*+b", "b"), matches("(?:a?){2,}+b", "b").

	test(regular_expressions_possessive_find_all, deterministic(Matches == [match(0, 3, "aaa", []), match(4, 2, "aa", [])])) :-
		find_all("a++", "aaabaa", Matches).

	test(regular_expressions_possessive_search, deterministic((Start == 1, Length == 3))) :-
		search("a++b", "zaab", Start, Length, _).

	test(regular_expressions_possessive_invalid, error(domain_error(regular_expression, _))) :-
		matches("a*?+", "a").

	test(regular_expressions_bounded, deterministic) :-
		matches("a{2,3}", "aaa").

	test(regular_expressions_bounded_failure, fail) :-
		matches("a{2,3}", "aaaa").

	test(regular_expressions_character_class, deterministic) :-
		matches("[a-z]+", "abc").

	test(regular_expressions_negative_class, deterministic) :-
		matches("[^a-c]+", "xyz").

	test(regular_expressions_anchors, fail) :-
		search("^a$", "ba", _, _, _).

	test(regular_expressions_search_captures, deterministic((Start == 1, Length == 4, Captures == [capture(3, 2, "ab")]))) :-
		search("(ab)+", "zabab", Start, Length, Captures).

	test(regular_expressions_unmatched_capture, deterministic(Captures == [unmatched])) :-
		search("(a)|b", "b", _, _, Captures).

	test(regular_expressions_nested_capture, deterministic(Captures == [capture(0, 2, "ab"), capture(1, 1, "b")])) :-
		search("(a(b))", "ab", _, _, Captures).

	test(regular_expressions_non_capturing_group, deterministic(Captures == [])) :-
		search("(?:ab)", "zab", 1, 2, Captures).

	test(regular_expressions_non_capturing_alternation, deterministic) :-
		matches("(?:ab|cd)+e", "abcde").

	test(regular_expressions_non_capturing_numbering, deterministic(Captures == [capture(0, 1, "a"), capture(1, 1, "b"), capture(2, 1, "c")])) :-
		search("(a)(?:(b))(c)", "abc", 0, 3, Captures).

	test(regular_expressions_non_capturing_nested, deterministic(Captures == [capture(0, 2, "ab"), capture(1, 1, "b")])) :-
		search("((?:a(b)))", "ab", 0, 2, Captures).

	test(regular_expressions_non_capturing_empty, deterministic(Captures == [])) :-
		search("(?:)*", "", 0, 0, Captures).

	test(regular_expressions_non_capturing_find_all, deterministic(Matches == [match(1, 2, "ab", []), match(4, 2, "cd", [])])) :-
		find_all("(?:ab|cd)", "zabxcd", Matches).

	test(regular_expressions_non_capturing_invalid, error(domain_error(regular_expression, _))) :-
		matches("(?:ab", "ab").

	test(regular_expressions_named_group_numbering, deterministic((Captures == [capture(0, 2, "ab"), capture(0, 1, "a"), capture(2, 1, "c")], Named == [outer-capture(0, 2, "ab"), inner-capture(0, 1, "a")]))) :-
		search_named("(?<outer>(?<inner>a)b)(c)", "abc", 0, 3, Captures, Named).

	test(regular_expressions_named_group_syntax, deterministic) :-
		matches("(?<name>a)(?P<other>b)(?'third'c)", "abc"),
		search_named("(?P<_name9>a)(?'other'b)", "ab", 0, 2, _, ['_name9'-capture(0, 1, "a"), other-capture(1, 1, "b")]).

	test(regular_expressions_named_group_unmatched, deterministic((Captures == [unmatched, capture(0, 1, "b")], Named == [first-unmatched, second-capture(0, 1, "b")]))) :-
		search_named("(?<first>a)|(?<second>b)", "b", 0, 1, Captures, Named).

	test(regular_expressions_named_group_empty, deterministic(Named == [empty-capture(0, 0, "")])) :-
		search_named("(?<empty>a*)", "", 0, 0, _, Named).

	test(regular_expressions_named_group_repeated, deterministic(Named == [item-capture(1, 1, "b")])) :-
		search_named("(?<item>a|b)+", "ab", 0, 2, _, Named).

	test(regular_expressions_named_group_lookahead, deterministic(Named == [next-capture(1, 1, "b")])) :-
		search_named("a(?=(?<next>b))", "ab", 0, 1, _, Named).

	test(regular_expressions_named_group_options, deterministic(Named == [letter-capture(0, 1, "A")])) :-
		search_named("(?<letter>a)", "A", 0, 1, _, Named, [case_insensitive(true)]).

	test(regular_expressions_named_group_case_sensitive, deterministic(Named == ['Name'-capture(0, 1, "a"), name-capture(1, 1, "b")])) :-
		search_named("(?<Name>a)(?<name>b)", "ab", 0, 2, _, Named).

	test(regular_expressions_named_group_unicode_text, deterministic(Named == [word-capture(0, 1, "é")]), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		search_named("(?<word>é)", "é", 0, 1, _, Named).

	test(regular_expressions_named_no_groups, deterministic(Named == [])) :-
		search_named("(a)", "a", 0, 1, _, Named).

	test(regular_expressions_named_find_all, deterministic(Matches == [match(0, 1, "A", [capture(0, 1, "A")], [letter-capture(0, 1, "A")]), match(2, 1, "a", [capture(2, 1, "a")], [letter-capture(2, 1, "a")])])) :-
		find_all_named("(?<letter>a)", "A_a", Matches, [case_insensitive(true)]).

	test(regular_expressions_named_find_all_empty, deterministic(Matches == [])) :-
		find_all_named("(?<letter>a)", "b", Matches).

	test(regular_expressions_named_search_failure, fail) :-
		search_named("(?<letter>a)", "b", _, _, _, _).

	test(regular_expressions_named_duplicate, error(domain_error(regular_expression, _))) :-
		matches("(?<same>a)|(?<same>b)", "a").

	test(regular_expressions_named_invalid_name, error(domain_error(regular_expression, _))) :-
		matches("(?<1bad>a)", "a").

	test(regular_expressions_named_missing_delimiter, error(domain_error(regular_expression, _))) :-
		matches("(?<name(a)", "a").

	test(regular_expressions_backreference_numeric, deterministic) :-
		matches("(ab)\\g{1}", "abab"), \+ matches("(ab)\\g{1}", "abac").

	test(regular_expressions_backreference_numeric_delimited, deterministic) :-
		matches("(a)\\g{1}2", "aa2").

	test(regular_expressions_backreference_multi_digit, deterministic) :-
		matches("(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)\\g{10}", "abcdefghijj").

	test(regular_expressions_backreference_named, deterministic) :-
		matches("(?<word>ab)\\g{word}", "abab").

	test(regular_expressions_backreference_named_numbered, deterministic) :-
		matches("(?<word>ab)\\g{1}", "abab"),
		matches("(a)(?<word>b)\\g{2}\\g{word}", "abbb").

	test(regular_expressions_backreference_relative, deterministic) :-
		matches("(a)(b)\\g{-1}\\g{-2}", "abba"),
		matches("(a)\\g{-1}", "aa").

	test(regular_expressions_backreference_forward, deterministic) :-
		matches("(\\g{2}a|(b))+", "bba"),
		matches("(\\g{+1}a|(b))+", "bba"),
		matches("(\\g{later}a|(?<later>b))+", "bba").

	test(regular_expressions_backreference_unmatched, fail) :-
		matches("(a)?b\\g{1}", "b").

	test(regular_expressions_backreference_forward_unset, fail) :-
		matches("\\g{1}(a)", "aa").

	test(regular_expressions_backreference_empty, deterministic) :-
		matches("(a*)\\g{1}b", "b").

	test(regular_expressions_backreference_repeated, deterministic) :-
		matches("(a|b)+\\g{1}", "abb"),
		\+ matches("(a|b)+\\g{1}", "ab").

	test(regular_expressions_backreference_backtracking, deterministic) :-
		matches("(a|aa)\\g{1}", "aaaa").

	test(regular_expressions_backreference_case_scope, deterministic) :-
		matches("(a)(?i:\\g{1})", "aA"),
		matches("(?i:(a))\\g{1}", "AA"),
		\+ matches("(?i:(a))\\g{1}", "Aa"),
		\+ matches("(?i:(a)(?-i:\\g{1}))", "aA").

	test(regular_expressions_backreference_lookahead, deterministic) :-
		matches("(?=(a))\\g{1}", "a"),
		\+ matches("(?!(a))\\g{1}", "b").

	test(regular_expressions_backreference_search, deterministic((Start == 1, Length == 4, Named == [word-capture(1, 2, "ab")]))) :-
		search_named("(?<word>ab)\\g{word}", "zabab", Start, Length, _, Named).

	test(regular_expressions_backreference_find_all, deterministic(Matches == [match(0, 2, "aa", [capture(0, 1, "a")]), match(3, 2, "bb", [capture(3, 1, "b")])])) :-
		find_all("(.)\\g{1}", "aa bb", Matches).

	test(regular_expressions_backreference_replace, deterministic(Result == "a b")) :-
		replace("(?<letter>.)\\g{letter}", "aa bb", "$letter", Result).

	test(regular_expressions_backreference_invalid_number, error(domain_error(regular_expression, _))) :-
		matches("(a)\\g{2}", "aa").

	test(regular_expressions_backreference_invalid_name, error(domain_error(regular_expression, _))) :-
		matches("(?<name>a)\\g{missing}", "aa").

	test(regular_expressions_backreference_invalid_zero, error(domain_error(regular_expression, _))) :-
		matches("(a)\\g{0}", "aa").

	test(regular_expressions_backreference_invalid_relative, error(domain_error(regular_expression, _))) :-
		matches("(a)\\g{-2}", "aa").

	test(regular_expressions_backreference_legacy_numeric, error(domain_error(regular_expression, _))) :-
		matches("(a)\\1", "aa").

	test(regular_expressions_backreference_legacy_multi_digit, error(domain_error(regular_expression, _))) :-
		matches("(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)\\10", "abcdefghijj").

	test(regular_expressions_backreference_unbraced, error(domain_error(regular_expression, _))) :-
		matches("(a)\\g1", "aa").

	test(regular_expressions_backreference_unbraced_relative, error(domain_error(regular_expression, _))) :-
		matches("(a)\\g-1", "aa").

	test(regular_expressions_backreference_k_angle, error(domain_error(regular_expression, _))) :-
		matches("(?<word>a)\\k<word>", "aa").

	test(regular_expressions_backreference_k_braces, error(domain_error(regular_expression, _))) :-
		matches("(?<word>a)\\k{word}", "aa").

	test(regular_expressions_backreference_k_quote, error(domain_error(regular_expression, _))) :-
		matches("(?<word>a)\\k'word'", "aa").

	test(regular_expressions_backreference_python, error(domain_error(regular_expression, _))) :-
		matches("(?<word>a)(?P=word)", "aa").

	test(regular_expressions_character_code_escapes, deterministic) :-
		matches("\\o{11}\\x{9}", "\t\t"),
		matches("\\x{000041}\\o{102}\\x{43}", "ABC"),
		matches("(?i:\\x{41})", "a").

	test(regular_expressions_character_code_class, deterministic) :-
		matches("[\\x{41}-\\o{103}]+", "ABC"),
		matches("[\\x{5d}]", "]"),
		\+ matches("[^\\x{41}]", "A").

	test(regular_expressions_character_code_invalid_digit, error(domain_error(regular_expression, _))) :-
		matches("\\o{8}", "a").

	test(regular_expressions_character_code_invalid_hex, error(domain_error(regular_expression, _))) :-
		matches("\\x{G}", "a").

	test(regular_expressions_character_code_empty, error(domain_error(regular_expression, _))) :-
		matches("\\x{}", "a").

	test(regular_expressions_character_code_unbraced, error(domain_error(regular_expression, _))) :-
		matches("\\x41", "A").

	test(regular_expressions_character_code_legacy_octal, error(domain_error(regular_expression, _))) :-
		matches("\\011", "\t").

	test(regular_expressions_character_code_class_unbraced, error(domain_error(regular_expression, _))) :-
		matches("[\\x41]", "A").

	test(regular_expressions_character_code_too_large, error(domain_error(regular_expression, _))) :-
		matches("\\x{110000}", "a").

	test(regular_expressions_character_code_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		matches("\\x{e9}", "é").

	test(regular_expressions_backreference_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		matches("(é)\\g{1}", "éé"), \+ matches("(?i:(é)\\g{1})", "ée").

	test(regular_expressions_dotall_newline, deterministic) :-
		matches("(?s:a.b)", "a\nb"), \+ matches("a.b", "a\nb").

	test(regular_expressions_dotall_scope_after, fail) :-
		matches("(?s:.).", "\n\n").

	test(regular_expressions_dotall_scope_before, fail) :-
		matches(".(?s:.)", "\n\n").

	test(regular_expressions_dotall_scope_alternation, deterministic) :-
		matches("(?s:.)|.", "\n"),
		\+ matches("(?s:a)|.", "\n").

	test(regular_expressions_dotall_nested_groups, deterministic) :-
		matches("(?s:(?:a(.|b)(?s:.)))", "a\n\n").

	test(regular_expressions_dotall_captures, deterministic(Captures == [capture(0, 2, "a\n"), capture(1, 1, "\n")])) :-
		search("(?s:(a(.)))", "a\nb", 0, 2, Captures).

	test(regular_expressions_dotall_lookahead, deterministic) :-
		matches("(?s:(?=.).)", "\n"),
		\+ matches("(?=(?s:.)).", "\n").

	test(regular_expressions_dotall_repetition, deterministic) :-
		matches("(?s:.+?)(?s:.{1}+)", "\n\n").

	test(regular_expressions_dotall_literal_dot, deterministic) :-
		matches("(?s:\\.)", "."),
		\+ matches("(?s:\\.)", "\n"),
		matches("(?s:[.])", "."),
		\+ matches("(?s:[.])", "\n").

	test(regular_expressions_dotall_anchors, deterministic) :-
		matches("(?s:^.$)", "\n"),
		\+ search("(?s:^b)", "a\nb", _, _, _).

	test(regular_expressions_dotall_off_default, deterministic) :-
		matches("(?-s:.)", "a"),
		\+ matches("(?-s:.)", "\n").

	test(regular_expressions_dotall_off_nested, deterministic) :-
		matches("(?s:.(?-s:.).)", "\na\n"),
		\+ matches("(?s:.(?-s:.).)", "\n\n\n").

	test(regular_expressions_dotall_off_restoration, deterministic) :-
		matches("(?s:(?-s:a).)", "a\n"),
		\+ matches("(?s:(?-s:a).).", "a\n\n").

	test(regular_expressions_dotall_off_reenable, deterministic) :-
		matches("(?s:(?-s:.(?s:.)).)", "a\n\n"),
		\+ matches("(?s:(?-s:.(?s:.).))", "a\n\n").

	test(regular_expressions_dotall_off_captures, deterministic(Captures == [capture(0, 2, "a\n"), capture(0, 1, "a"), capture(1, 1, "\n")])) :-
		search("(?s:((?-s:(.))(.)))", "a\n", 0, 2, Captures).

	test(regular_expressions_dotall_off_lookahead, deterministic) :-
		matches("(?s:(?-s:(?=a).).)", "a\n"),
		\+ matches("(?s:(?-s:(?=.).).)", "\n\n").

	test(regular_expressions_dotall_off_alternatives, deterministic) :-
		matches("(?s:(?-s:.)|.)", "\n"),
		\+ matches("(?s:(?-s:.)|a)", "\n").

	test(regular_expressions_dotall_off_repetition, deterministic) :-
		matches("(?s:(?-s:.+).)", "ab\n"),
		\+ matches("(?s:(?-s:.+).)", "\n\n").

	test(regular_expressions_dotall_off_invalid, error(domain_error(regular_expression, _))) :-
		matches("(?-s:.", "a").

	test(regular_expressions_dotall_invalid, error(domain_error(regular_expression, _))) :-
		matches("(?s:.", "a").

	test(regular_expressions_caseless_literals, deterministic) :-
		matches("(?i:AbC)", "aBc"),
		\+ matches("AbC", "aBc").

	test(regular_expressions_caseless_scope, deterministic) :-
		matches("a(?i:b)c", "aBc"),
		\+ matches("a(?i:b)c", "ABc"),
		\+ matches("a(?i:b)c", "aBC").

	test(regular_expressions_caseless_off_default, deterministic) :-
		matches("(?-i:a)", "a"),
		\+ matches("(?-i:a)", "A").

	test(regular_expressions_caseless_off_restoration, deterministic) :-
		matches("(?i:a(?-i:b)c)", "AbC"),
		\+ matches("(?i:a(?-i:b)c)", "ABC").

	test(regular_expressions_caseless_nested, deterministic) :-
		matches("(?i:a(?-i:b(?i:c)d)e)", "AbCdE"),
		\+ matches("(?i:a(?-i:b(?i:c)d)e)", "AbCDE").

	test(regular_expressions_caseless_ranges, deterministic) :-
		matches("(?i:[a-c]+)", "AbC"),
		matches("(?i:[A-C]+)", "aBc"),
		\+ matches("(?i:[a-c])", "D").

	test(regular_expressions_caseless_negated_class, deterministic) :-
		matches("(?i:[^a-c])", "D"),
		\+ matches("(?i:[^a-c])", "A"),
		\+ matches("(?i:[^A-C])", "b").

	test(regular_expressions_caseless_posix, deterministic) :-
		matches("(?i:[[:upper:]]+)", "aZ"),
		matches("(?i:[[:lower:]]+)", "Az"),
		\+ matches("(?i:[^[:lower:]])", "A").

	test(regular_expressions_caseless_shorthand, deterministic) :-
		matches("(?i:[\\w]+)", "aZ0_"),
		\+ matches("(?i:\\W)", "A").

	test(regular_expressions_caseless_captures, deterministic(Captures == [capture(0, 2, "Ab"), capture(1, 1, "b")])) :-
		search("(?i:(a(?-i:(b))))", "Ab", 0, 2, Captures).

	test(regular_expressions_caseless_lookahead, deterministic) :-
		matches("(?i:(?=ab)AB)", "ab"),
		\+ matches("(?i:(?-i:(?=ab))AB)", "Ab").

	test(regular_expressions_caseless_dotall, deterministic) :-
		matches("(?i:a(?s:.)(?-i:b)c)", "A\nbC"),
		\+ matches("(?i:a(?s:.)(?-i:b)c)", "A\nBC"),
		\+ matches("(?s:(?i:a).)(?-s:.)", "A\n\n").

	test(regular_expressions_caseless_invalid, error(domain_error(regular_expression, _))) :-
		matches("(?i:a", "a").

	test(regular_expressions_caseless_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		matches("(?i:é)", "é"), \+ matches("(?i:é)", "E"),
		\+ regular_expression(codes)::matches([40, 63, 105, 58, 233, 41], [201]).

	test(regular_expressions_multiline_search, deterministic((Start == 2, Length == 1))) :-
		search("(?m:^b$)", "a\nb\nc", Start, Length, []).

	test(regular_expressions_multiline_default, deterministic) :-
		\+ search("^b$", "a\nb\nc", _, _, _),
		\+ search("(?-m:^b$)", "a\nb\nc", _, _, _).

	test(regular_expressions_multiline_scope_restored, deterministic) :-
		search("(?m:^b$)", "a\nb\nc", 2, 1, []),
		\+ search("(?m:^b)$", "a\nb\nc", _, _, _),
		\+ search("^(?m:b$)", "a\nb\nc", _, _, _).

	test(regular_expressions_multiline_nested_off, deterministic) :-
		search("(?m:^(?-m:b)$)", "a\nb\nc", 2, 1, []),
		\+ search("(?m:(?-m:^b)$)", "a\nb\nc", _, _, _),
		\+ search("(?m:^b(?-m:$))", "a\nb\nc", _, _, _).

	test(regular_expressions_multiline_nested_reenable, deterministic) :-
		search("(?m:(?-m:(?m:^b$)))", "a\nb\nc", 2, 1, []),
		\+ search("(?m:(?-m:(?m:^b)$))", "a\nb\nc", _, _, _).

	test(regular_expressions_multiline_boundaries, deterministic) :-
		find_all("(?m:^)", "a\nb\n", [match(0, 0, "", []), match(2, 0, "", [])]),
		find_all("(?m:$)", "a\nb\n", [match(1, 0, "", []), match(3, 0, "", []), match(4, 0, "", [])]).

	test(regular_expressions_multiline_empty, deterministic) :-
		matches("(?m:^$)", ""),
		find_all("(?m:^$)", "\n", [match(0, 0, "", [])]).

	test(regular_expressions_end_before_final_newline, deterministic) :-
		search("a$", "a\n", 0, 1, []),
		\+ search("a$", "a\nb", _, _, _),
		\+ matches("a$", "a\n"),
		search("(?-m:a$)", "a\n", 0, 1, [], [multiline(true)]).

	test(regular_expressions_end_newline_positions, deterministic(Matches == [match(1, 0, "", []), match(2, 0, "", [])])) :-
		find_all("$", "a\n", Matches).

	test(regular_expressions_multiline_crlf, deterministic) :-
		\+ search("(?m:^a$)", "a\r\n", _, _, _),
		search("(?m:^a\r$)", "a\r\n", 0, 2, []).

	test(regular_expressions_multiline_captures, deterministic(Captures == [capture(2, 1, "b")])) :-
		search("(?m:^(b)$)", "a\nb\nc", 2, 1, Captures).

	test(regular_expressions_multiline_lookahead, deterministic) :-
		search("(?m:(?=^b)b$)", "a\nb\nc", 2, 1, []),
		\+ search("(?m:(?-m:(?=^b))b$)", "a\nb\nc", _, _, _).

	test(regular_expressions_multiline_modifiers, deterministic) :-
		search("(?i:(?s:(?m:^a.b$)))", "x\nA\nb\nz", 2, 3, []),
		\+ search("(?i:(?m:^a.b$))", "x\nA\nb\nz", _, _, _).

	test(regular_expressions_multiline_find_all, deterministic(Matches == [match(0, 1, "a", []), match(2, 1, "b", []), match(4, 1, "c", [])])) :-
		find_all("(?m:^.$)", "a\nb\nc", Matches).

	test(regular_expressions_multiline_invalid, error(domain_error(regular_expression, _))) :-
		matches("(?m:^a", "a").

	test(regular_expressions_combined_modifiers_enable, deterministic) :-
		matches("(?is:a.b)", "A\nb"),
		matches("(?si:a.b)", "A\nb"),
		\+ matches("(?i:a.b)", "A\nb"),
		search("(?ism:^a.b$)", "x\nA\nb\nz", 2, 3, []).

	test(regular_expressions_combined_modifiers_disable, deterministic) :-
		matches("(?-is:a.b)", "aXb", [case_insensitive(true), dotall(true)]),
		\+ matches("(?-is:a.b)", "A\nb", [case_insensitive(true), dotall(true)]),
		\+ search("(?-im:^a$)", "x\nA\nz", _, _, _, [case_insensitive(true), multiline(true)]).

	test(regular_expressions_combined_modifiers_mixed, deterministic) :-
		search("(?im-s:^a.b$)", "x\nAXB\nz", 2, 3, [], [dotall(true)]),
		\+ search("(?im-s:^a.b$)", "x\nA\nb\nz", _, _, _, [dotall(true)]),
		matches("(?s-i:a.b)", "a\nb", [case_insensitive(true)]),
		\+ matches("(?s-i:a.b)", "A\nb", [case_insensitive(true)]).

	test(regular_expressions_combined_modifiers_nested_restoration, deterministic) :-
		matches("(?is:a.(?-is:b.)(?i-s:c.)d.)", "A\nbxCYD\n"),
		\+ matches("(?is:a.(?-is:b.)(?i-s:c.)d.)", "A\nBxCYD\n"),
		\+ matches("(?is:a.(?-is:b.)(?i-s:c.)d.)", "A\nbxC\nD\n"),
		\+ matches("(?is:a.).", "A\n\n").

	test(regular_expressions_combined_modifiers_captures, deterministic(Captures == [capture(0, 3, "A\nb"), capture(2, 1, "b")])) :-
		search("(?is:(a.(?-i:(b))))", "A\nb", 0, 3, Captures).

	test(regular_expressions_combined_modifiers_assertions, deterministic) :-
		search("(?im-s:(?=^a$)a)", "x\nA\nz", 2, 1, []),
		search("(?im:(?<=^a)b$)", "x\nAB\nz", 3, 1, []).

	test(regular_expressions_combined_modifiers_repeated, deterministic) :-
		matches("(?iim:a)", "A"),
		\+ matches("(?i-i:a)", "A"),
		matches("(?is-is:a.b)", "aXb"),
		\+ matches("(?is-is:a.b)", "A\nb"),
		matches("(?i-:a)", "A"),
		matches("(?-:a)", "a").

	test(regular_expressions_combined_modifiers_unknown, error(domain_error(regular_expression, _))) :-
		matches("(?ix:a)", "a").

	test(regular_expressions_combined_modifiers_multiple_hyphens, error(domain_error(regular_expression, _))) :-
		matches("(?i--s:a)", "a").

	test(regular_expressions_combined_modifiers_unscoped, error(domain_error(regular_expression, _))) :-
		matches("(?im)a", "a").

	test(regular_expressions_combined_modifiers_incomplete, error(domain_error(regular_expression, _))) :-
		matches("(?im-s:a", "a").

	test(regular_expressions_positive_lookahead, deterministic((Start == 1, Length == 1))) :-
		search("a(?=b)", "zab", Start, Length, []).

	test(regular_expressions_positive_lookahead_failure, fail) :-
		search("a(?=b)", "zac", _, _, _).

	test(regular_expressions_negative_lookahead, deterministic((Start == 0, Length == 1))) :-
		search("a(?!b)", "ac", Start, Length, []).

	test(regular_expressions_negative_lookahead_failure, fail) :-
		search("a(?!b)", "ab", _, _, _).

	test(regular_expressions_lookahead_capture, deterministic(Captures == [capture(0, 1, "a"), capture(1, 1, "b")])) :-
		search("(a)(?=(b))", "ab", 0, 1, Captures).

	test(regular_expressions_negative_lookahead_capture, deterministic(Captures == [unmatched, capture(0, 1, "a")])) :-
		search("(?!(b))(a)", "a", 0, 1, Captures).

	test(regular_expressions_lookahead_alternative, deterministic(Captures == [capture(0, 1, "a"), capture(0, 1, "a"), unmatched])) :-
		search("(?=((a)|(ab)))abc", "abc", 0, 3, Captures).

	test(regular_expressions_lookahead_atomic_alternative, fail) :-
		matches("(?=(a|ab))\\g{1}c", "abc").

	test(regular_expressions_lookahead_atomic_repetition, fail) :-
		matches("(?=(a+))\\g{1}ab", "aaab").

	test(regular_expressions_lookahead_internal_backtracking, deterministic(Captures == [capture(0, 2, "ab")])) :-
		search("(?=(a|ab)c)abc", "abc", 0, 3, Captures).

	test(regular_expressions_lookahead_outer_alternative, deterministic(Captures == [unmatched])) :-
		search("(?:(?=(a|ab))\\g{1}c|abc)", "abc", 0, 3, Captures).

	test(regular_expressions_lookahead_outer_repetition, deterministic(Captures == [capture(2, 1, "a")])) :-
		search("a*(?=(a))\\g{1}b", "aaab", 0, 4, Captures).

	test(regular_expressions_lookahead_search_later_position, deterministic(Captures == [capture(3, 1, "a")])) :-
		search("(?=(a|ab))\\g{1}c", "abcac", 3, 2, Captures).

	test(regular_expressions_lookahead_nested, deterministic(Captures == [capture(1, 1, "b")])) :-
		search("a(?=(?!(c))(b))b", "ab", 0, 2, [unmatched|Captures]).

	test(regular_expressions_empty_lookahead, deterministic) :-
		matches("(?=)*a", "a"), matches("(?!)?a", "a"),
		\+ matches("(?!)a", "a").

	test(regular_expressions_lookahead_find_all, deterministic(Matches == [match(0, 0, "", []), match(1, 0, "", [])])) :-
		find_all("(?=aa)", "aaa", Matches).

	test(regular_expressions_lookbehind_positive, deterministic) :-
		search("(?<=ab)c", "zabc", 3, 1, []),
		\+ search("(?<=ab)c", "zac", _, _, _),
		\+ matches("(?<=a)b", "b").

	test(regular_expressions_lookbehind_negative, deterministic) :-
		search("(?<!ab)c", "zac", 2, 1, []),
		\+ search("(?<!ab)c", "zabc", _, _, _),
		matches("(?<!a)b", "b").

	test(regular_expressions_lookbehind_variable, deterministic(Captures == [capture(0, 3, "aaa")])) :-
		search("(?<=(a{1,3}))b", "aaab", 3, 1, Captures).

	test(regular_expressions_lookbehind_lazy_longest, deterministic(Captures == [capture(0, 3, "aaa")])) :-
		search("(?<=(a{1,3}?))b", "aaab", 3, 1, Captures).

	test(regular_expressions_lookbehind_nullable_repetition, deterministic(Captures == [capture(0, 1, "a")])) :-
		search("(?<=(a??){0,2})b", "ab", 1, 1, Captures).

	test(regular_expressions_lookbehind_lazy_nullable_repetition, deterministic(Captures == [capture(0, 1, "a")])) :-
		search("(?<=(a??){0,2}?)b", "ab", 1, 1, Captures).

	test(regular_expressions_lookbehind_possessive_nullable_repetition, deterministic(Captures == [capture(1, 0, "")])) :-
		search("(?<=(a??){0,2}+)b", "ab", 1, 1, Captures).

	test(regular_expressions_lookbehind_empty_alternative_repetition, deterministic(Captures == [capture(0, 1, "a")])) :-
		search("(?<=((?:|a)){0,2})b", "ab", 1, 1, Captures).

	test(regular_expressions_nullable_repetition_capture, deterministic(Captures == [capture(0, 1, "a")])) :-
		search("(a??){0,2}b", "ab", 0, 2, Captures).

	test(regular_expressions_lookbehind_branch_order, deterministic(Captures == [capture(1, 1, "a"), unmatched])) :-
		search("(?<=(a)|(aa))b", "aab", 2, 1, Captures).

	test(regular_expressions_lookbehind_nested_alternative, deterministic(Captures == [capture(0, 2, "aa")])) :-
		search("(?<=(a|aa))b", "aab", 2, 1, Captures).

	test(regular_expressions_lookbehind_named_capture, deterministic(Named == [pre-capture(0, 2, "aa")])) :-
		search_named("(?<=(?<pre>a{1,2}))b", "aab", 2, 1, _, Named).

	test(regular_expressions_lookbehind_negative_capture, deterministic(Captures == [unmatched])) :-
		search("(?<!(a))b", "b", 0, 1, Captures).

	test(regular_expressions_lookbehind_negative_preserves_captures, deterministic(Captures == [capture(0, 1, "a"), unmatched])) :-
		search("(a)(?<!(b))", "a", 0, 1, Captures).

	test(regular_expressions_lookbehind_atomic, fail) :-
		matches("aa(?<=(a|aa))\\g{1}b", "aaab").

	test(regular_expressions_lookbehind_nested_assertions, deterministic) :-
		search("(?<=a(?=b))b", "ab", 1, 1, []),
		search("(?<=a(?<=a))b", "ab", 1, 1, []),
		search("(?=(?<=a)b)b", "ab", 1, 1, []).

	test(regular_expressions_lookbehind_scoped_options, deterministic) :-
		search("(?i:(?<=ab))c", "ABc", 2, 1, []),
		\+ search("(?i:(?<=(?-i:ab)))c", "ABc", _, _, _),
		search("(?m:(?<=^a)b)", "x\nab", 3, 1, []).

	test(regular_expressions_lookbehind_classes_and_anchors, deterministic) :-
		search("(?<=\\w)b", "ab", 1, 1, []),
		search("(?i:(?<=[a-z])b)", "Ab", 1, 1, []),
		search("(?<=.)b", "ab", 1, 1, []),
		search("(?s:(?<=.)b)", "\nb", 1, 1, []),
		search("(?<=^a)b", "ab", 1, 1, []),
		search("(?<=$)\\n", "a\n", 1, 1, []),
		search("(?m:(?<=a$)\\n)", "a\nb", 1, 1, []).

	test(regular_expressions_lookbehind_possessive, deterministic(Captures == [capture(1, 2, "aa")])) :-
		search("(?<=(a{1,2}+))b", "aaab", 3, 1, Captures).

	test(regular_expressions_lookbehind_backreference, deterministic(Captures == [capture(0, 2, "aa")])) :-
		search("(?<=(a{1,2})\\g{1})b", "aaaab", 4, 1, Captures).

	test(regular_expressions_lookbehind_external_backreference, deterministic(Captures == [capture(0, 2, "aa")])) :-
		search("(a{1,2})(?<=\\g{1})b", "aab", 0, 3, Captures).

	test(regular_expressions_lookbehind_optional_backreference, deterministic(Captures == [capture(0, 1, "a")])) :-
		search("(a)?\\g{1}(?<=\\g{1})b", "aab", 0, 3, Captures).

	test(regular_expressions_lookbehind_named_backreference, deterministic(Named == [word-capture(0, 2, "aa")])) :-
		search_named("(?<=(?<word>a{1,2})\\g{word})b", "aaaab", 4, 1, _, Named).

	test(regular_expressions_lookbehind_explicit_newline, deterministic) :-
		search("(?<=\\r)\\sA", "\r\nA", 1, 2, [], [newline(crlf)]).

	test(regular_expressions_lookbehind_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('(?<=\\x{e9})b', Pattern),
		regular_expression(codes)::search(Pattern, [233, 98], 1, 1, []).

	test(regular_expressions_lookbehind_unicode_category_capture, deterministic, [condition(unicode_categories_supported)]) :-
		atom_codes('(?<=(\\p{L}{1,2}))b', Pattern),
		regular_expression(codes)::search(Pattern, [201, 233, 98], 2, 1, [capture(0, 2, [201, 233])]).

	test(regular_expressions_lookbehind_empty, deterministic) :-
		matches("(?<=)a", "a"),
		\+ matches("(?<!)a", "a"),
		matches("(?<=(?=a)*)a", "a").

	test(regular_expressions_lookbehind_find_all, deterministic(Matches == [match(1, 1, "b", []), match(3, 1, "b", [])])) :-
		find_all("(?<=a)b", "abab", Matches).

	test(regular_expressions_lookbehind_empty_find_all, deterministic(Matches == [match(1, 0, "", []), match(2, 0, "", [])])) :-
		find_all("(?<=a)", "aa", Matches).

	test(regular_expressions_lookbehind_split, deterministic(Parts == ["a", "a", ""])) :-
		split("(?<=a)b", "abab", Parts).

	test(regular_expressions_lookbehind_replace, deterministic(Result == "a-a-")) :-
		replace("(?<=a)b", "abab", "-", Result).

	test(regular_expressions_lookbehind_unbounded, error(domain_error(regular_expression, _))) :-
		matches("(?<=a*)b", "b").

	test(regular_expressions_lookbehind_unbounded_nested, error(domain_error(regular_expression, _))) :-
		matches("(?<=(a*){0})b", "b").

	test(regular_expressions_lookbehind_variable_limit, error(domain_error(regular_expression, _))) :-
		matches("(?<=a{0,256})b", "b").

	test(regular_expressions_lookbehind_mixed_limit, error(domain_error(regular_expression, _))) :-
		matches("(?<=a{256}|b{0,1})c", "c").

	test(regular_expressions_lookbehind_fixed_limit, deterministic) :-
		\+ matches("(?<=a{256})b", "b").

	test(regular_expressions_lookbehind_fixed_too_long, error(domain_error(regular_expression, _))) :-
		matches("(?<=a{65536})b", "b").

	test(regular_expressions_lookbehind_unbounded_backreference, error(domain_error(regular_expression, _))) :-
		matches("(a*)(?<=\\g{1})b", "b").

	test(regular_expressions_lookbehind_recursive_backreference, error(domain_error(regular_expression, _))) :-
		matches("((?<=\\g{1})a)", "a").

	test(regular_expressions_lookbehind_malformed, error(domain_error(regular_expression, _))) :-
		matches("(?<=a", "a").

	test(regular_expressions_lookahead_invalid, error(domain_error(regular_expression, _))) :-
		matches("(?=a", "a").

	test(regular_expressions_find_all, deterministic(Matches == [match(1, 2, "aa", []), match(4, 1, "a", [])])) :-
		find_all("a+", "zaaba", Matches).

	test(regular_expressions_split_basic, deterministic(Parts == ["a", "b", "c"])) :-
		split(",", "a,b,c", Parts).

	test(regular_expressions_split_empty_fields, deterministic(Parts == ["", "a", "", "b", ""])) :-
		split(",", ",a,,b,", Parts).

	test(regular_expressions_split_repeated_separator, deterministic(Parts == ["a", "b"])) :-
		split(",+", "a,,,b", Parts).

	test(regular_expressions_split_no_match, deterministic(Parts == ["abc"])) :-
		split(",", "abc", Parts).

	test(regular_expressions_split_capture_ignored, deterministic(Parts == ["a", "b"])) :-
		split("(,)", "a,b", Parts).

	test(regular_expressions_split_empty_pattern, deterministic(Parts == ["", "a", "b", ""])) :-
		split("", "ab", Parts).

	test(regular_expressions_split_empty_subject, deterministic(Parts == ["", ""])) :-
		split("", "", Parts).

	test(regular_expressions_split_empty_subject_no_match, deterministic(Parts == [""])) :-
		split(",", "", Parts).

	test(regular_expressions_split_lookahead, deterministic(Parts == ["a", "ba"])) :-
		split("(?=b)", "aba", Parts).

	test(regular_expressions_split_multiline, deterministic(Parts == ["", "a\n", "b"])) :-
		split("(?m:^)", "a\nb", Parts).

	test(regular_expressions_split_invalid, error(domain_error(regular_expression, _))) :-
		split("(", "a", _).

	test(regular_expressions_split_unbound, error(instantiation_error)) :-
		split(_, "a", _).

	test(regular_expressions_replace_all, deterministic(Result == "a-b-c")) :-
		replace(",+", "a,,b,c", "-", Result).

	test(regular_expressions_replace_no_match, deterministic(Result == "abc")) :-
		replace(",", "abc", "x", Result).

	test(regular_expressions_replace_delete, deterministic(Result == "ab")) :-
		replace("[0-9]+", "a12b34", "", Result).

	test(regular_expressions_replace_capture, deterministic(Result == "aa")) :-
		replace("(a)", "aa", "$1", Result).

	test(regular_expressions_replace_numbered, deterministic(Result == "ba ba")) :-
		replace("(a)(b)", "ab ab", "$2$1", Result).

	test(regular_expressions_replace_named, deterministic(Result == "ba ba")) :-
		replace("(?<first>a)(?<second>b)", "ab ab", "${second}$<first>", Result).

	test(regular_expressions_replace_named_unbraced, deterministic(Result == "a-a2")) :-
		replace("(?<name>a)", "a", "$name-${name}2", Result).

	test(regular_expressions_replace_named_and_numbered, deterministic(Result == "aba")) :-
		replace("(?<first>a)(b)", "ab", "$first$2$1", Result).

	test(regular_expressions_replace_named_unknown, error(existence_error(capture_group, missing))) :-
		replace("(?<name>a)", "a", "$missing", _).

	test(regular_expressions_replace_named_unmatched, error(domain_error(matched_capture, name))) :-
		replace("(?<name>a)?b", "b", "${name}", _).

	test(regular_expressions_replace_named_no_match, deterministic(Result == "b")) :-
		replace("(?<name>a)", "b", "$missing", Result).

	test(regular_expressions_replace_nested_capture, deterministic(Result == "b-ab-a")) :-
		replace("((a)(b))", "ab", "$3-${1}-$2", Result).

	test(regular_expressions_replace_whole_match, deterministic(Result == "<ab>-ab-ab")) :-
		replace("ab", "ab", "<$0>-${0}-$&", Result).

	test(regular_expressions_replace_dollar, deterministic(Result == "$a$")) :-
		replace("(a)", "a", "$$$1$$", Result).

	test(regular_expressions_replace_numeric_boundary, deterministic(Result == "a2")) :-
		replace("(a)", "a", "${1}2", Result).

	test(regular_expressions_replace_tenth_capture, deterministic(Result == "ja")) :-
		replace("(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)", "abcdefghij", "$10$1", Result).

	test(regular_expressions_replace_empty_capture, deterministic(Result == "xx")) :-
		replace("(a*)b", "b", "x$1x", Result).

	test(regular_expressions_replace_repeated_capture, deterministic(Result == "b")) :-
		replace("(a|b)+", "ab", "$1", Result).

	test(regular_expressions_replace_lookahead_capture, deterministic(Result == "bb")) :-
		replace("a(?=(b))", "ab", "$1", Result).

	test(regular_expressions_replace_original_case, deterministic(Result == "AA")) :-
		replace("(a)", "A", "$1$1", Result, [case_insensitive(true)]).

	test(regular_expressions_replace_unknown_capture, error(existence_error(capture_group, 2))) :-
		replace("(a)", "a", "$2", _).

	test(regular_expressions_replace_unknown_multi_digit, error(existence_error(capture_group, 12))) :-
		replace("(a)", "a", "$12", _).

	test(regular_expressions_replace_unmatched_capture, error(domain_error(matched_capture, 1))) :-
		replace("(a)?b", "b", "$1", _).

	test(regular_expressions_replace_later_unmatched_capture, error(domain_error(matched_capture, 1))) :-
		replace("(a)?b", "abb", "$1", _).

	test(regular_expressions_replace_invalid_dollar, error(domain_error(replacement, _))) :-
		replace("a", "a", "$", _).

	test(regular_expressions_replace_invalid_braces, error(domain_error(replacement, _))) :-
		replace("(a)", "a", "${1", _).

	test(regular_expressions_replace_invalid_non_numeric, error(domain_error(replacement, _))) :-
		replace("a", "a", "${1x}", _).

	test(regular_expressions_replace_no_match_invalid_reference, deterministic(Result == "b")) :-
		replace("(a)", "b", "$2", Result).

	test(regular_expressions_replace_no_match_invalid_syntax, deterministic(Result == "b")) :-
		replace("a", "b", "$", Result).

	test(regular_expressions_replace_empty_pattern, deterministic(Result == "-a-b-")) :-
		replace("", "ab", "-", Result).

	test(regular_expressions_replace_empty_subject, deterministic(Result == ("-"))) :-
		replace("", "", "-", Result).

	test(regular_expressions_replace_empty_subject_no_match, deterministic(Result == "")) :-
		replace("a", "", "-", Result).

	test(regular_expressions_replace_lookahead, deterministic(Result == "a-ba")) :-
		replace("(?=b)", "aba", "-", Result).

	test(regular_expressions_replace_multiline, deterministic(Result == ">a\n>b")) :-
		replace("^", "a\nb", ">", Result, [multiline(true)]).

	test(regular_expressions_replace_options, deterministic(Result == "x_x")) :-
		replace("a", "A_a", "x", Result, [case_insensitive(true)]).

	test(regular_expressions_replace_invalid_pattern, error(domain_error(regular_expression, _))) :-
		replace("(", "a", "x", _).

	test(regular_expressions_replace_invalid_options, error(domain_error(option, _))) :-
		replace("a", "a", "x", _, [dotall(invalid)]).

	test(regular_expressions_replace_unbound, error(instantiation_error)) :-
		replace("a", "a", _, _).

	test(regular_expressions_empty_matches, deterministic(Matches == [match(0, 0, "", []), match(1, 0, "", []), match(2, 0, "", [])])) :-
		find_all("", "ab", Matches).

	test(regular_expressions_empty_then_nonempty, deterministic(Matches == [match(0, 0, "", []), match(0, 1, "a", []), match(1, 0, "", [])])) :-
		find_all("a*?", "a", Matches).

	test(regular_expressions_empty_alternative_nonempty, deterministic(Matches == [match(0, 0, "", []), match(0, 1, "a", []), match(1, 0, "", [])])) :-
		find_all("(?:|a)", "a", Matches).

	test(regular_expressions_empty_then_nonempty_split, deterministic(Parts == ["", "", "", ""])) :-
		split("a*?", "a", Parts).

	test(regular_expressions_empty_then_nonempty_replace, deterministic(Result == "---")) :-
		replace("a*?", "a", "-", Result).

	test(regular_expressions_control_escapes, deterministic) :-
		matches("\\f\\n\\r\\t", "\f\n\r\t"),
		matches("[\\n\\r\\t]+", "\n\r\t"),
		\+ matches("\\n", "n"),
		regular_expression(codes)::matches([92, 97, 92, 101], [7, 27]).

	test(regular_expressions_class_backspace, deterministic) :-
		regular_expression(codes)::matches([91, 92, 98, 93], [8]),
		\+ matches("[\\b]", "b").

	test(regular_expressions_class_invalid_alphabetic_escape, error(domain_error(regular_expression, _))) :-
		matches("[\\q]", "q").

	test(regular_expressions_class_invalid_escape_after_literal, error(domain_error(regular_expression, _))) :-
		matches("[a\\q]", "a").

	test(regular_expressions_class_invalid_boundary_escape, error(domain_error(regular_expression, _))) :-
		matches("[\\B]", "B").

	test(regular_expressions_class_invalid_anchor_escape, error(domain_error(regular_expression, _))) :-
		matches("[\\A]", "A").

	test(regular_expressions_class_invalid_newline_escape, error(domain_error(regular_expression, _))) :-
		matches("[\\R]", "R").

	test(regular_expressions_class_invalid_numeric_escape, error(domain_error(regular_expression, _))) :-
		matches("[\\1]", "1").

	test(regular_expressions_class_escaped_punctuation, deterministic) :-
		matches("[\\#\\_\\/\\-\\]]+", "#_/-]"),
		\+ matches("[\\#]", "a").

	test(regular_expressions_class_edge_hyphens, deterministic) :-
		matches("[-]", "-"),
		matches("[--]", "-"),
		matches("[-a]+", "-a"),
		matches("[a-]+", "a-"),
		matches("[-a-]+", "-a-"),
		matches("[^-]", "a"),
		\+ matches("[^-]", "-"),
		\+ matches("[-a]", "b").

	test(regular_expressions_class_leading_closing_bracket, deterministic) :-
		matches("[]]", "]"),
		matches("[]a]+", "]a"),
		matches("[^]]", "a"),
		\+ matches("[^]]", "]"),
		matches("[]-]+", "]-"),
		matches("[[]", "[").

	test(regular_expressions_class_hyphen_after_range, deterministic) :-
		matches("[b-d-z]+", "bcd-z"),
		\+ matches("[b-d-z]", "a"),
		matches("[a-b--d]+", "-0abcd"),
		\+ matches("[a-b--d]", "z").

	test(regular_expressions_class_hyphen_range_endpoint, deterministic) :-
		matches("[--a]+", "-0a"),
		\+ matches("[--a]", "b"),
		matches("[!--]+", "!%-"),
		matches("[---]", "-").

	test(regular_expressions_class_closing_bracket_range_start, deterministic) :-
		matches("[]-a]+", "]^_`a"),
		\+ matches("[]-a]", "b"),
		matches("[^]-a]", "b"),
		\+ matches("[^]-a]", "^").

	test(regular_expressions_class_edge_hyphen_shorthand, deterministic) :-
		matches("[\\w-]+", "a_0-"),
		matches("[-\\d]+", "-09"),
		matches("[[:digit:]-]+", "09-"),
		matches("[a-b-\\d]+", "a-b09"),
		\+ matches("[\\w-]", "!").

	test(regular_expressions_class_edge_hyphen_unicode_category, deterministic, [condition(unicode_categories_supported)]) :-
		matches("[\\p{L}-]+", "aZ-"),
		matches("[-\\p{L}]+", "-aZ"),
		\+ matches("[\\p{L}-]", "0").

	test(regular_expressions_class_edge_case_insensitive, deterministic) :-
		matches("(?i:[-a-c]+)", "-ABc"),
		matches("(?i:[]a-]+)", "]A-"),
		\+ matches("(?i:[^-a])", "A").

	test(regular_expressions_class_edge_find_all, deterministic(Matches == [match(1, 1, "]", []), match(3, 1, "-", [])])) :-
		find_all("[]-]", "a]b-c", Matches).

	test(regular_expressions_class_edge_lookbehind, deterministic) :-
		search("(?<=[]-])[A-Z]", "-A", 1, 1, []),
		search("(?<=[]-])[A-Z]", "]B", 1, 1, []).

	test(regular_expressions_class_unicode_edge_characters, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('[]-\\x{e9}]', Range),
		regular_expression(codes)::matches(Range, [233]),
		atom_codes('[-\\x{e9}]', Class),
		regular_expression(codes)::matches(Class, [233]),
		regular_expression(codes)::matches(Class, [45]).

	test(regular_expressions_class_empty, error(domain_error(regular_expression, _))) :-
		matches("[]", "").

	test(regular_expressions_class_negated_empty, error(domain_error(regular_expression, _))) :-
		matches("[^]", "a").

	test(regular_expressions_class_descending_hyphen_range, error(domain_error(regular_expression, _))) :-
		matches("[a--]", "-").

	test(regular_expressions_class_hyphen_before_shorthand, error(domain_error(regular_expression, _))) :-
		matches("[\\d-a]", "a").

	test(regular_expressions_class_hyphen_to_shorthand, error(domain_error(regular_expression, _))) :-
		matches("[a-\\d]", "a").

	test(regular_expressions_class_hyphen_to_posix, error(domain_error(regular_expression, _))) :-
		matches("[a-[:digit:]]", "a").

	test(regular_expressions_class_hyphen_from_posix, error(domain_error(regular_expression, _))) :-
		matches("[[:digit:]-a]", "a").

	test(regular_expressions_class_escaped_non_ascii, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		regular_expression(codes)::matches([91, 92, 233, 93], [233]).

	test(regular_expressions_class_horizontal_vertical_space, deterministic) :-
		matches("[\\h]+", " \t"),
		matches("[\\v]+", "\n\r\f"),
		regular_expression(codes)::matches([91, 92, 118, 93], [11]),
		\+ matches("[\\v]", "v"),
		\+ matches("[\\h]", "h"),
		matches("[\\H]", "a"), \+ matches("[\\H]", " "),
		matches("[\\V]", "a"), \+ matches("[\\V]", "\n"),
		matches("[^\\V]", "\n").

	test(regular_expressions_class_space_union, deterministic) :-
		matches("[a\\h\\v]+", "a \t\n"),
		\+ matches("[a\\h\\v]", "b"),
		matches("(?i:[\\H])", "a"),
		\+ matches("(?i:[\\H])", " ").

	test(regular_expressions_class_space_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('[\\h\\v]+', Pattern),
		regular_expression(codes)::matches(Pattern, [160, 5760, 6158, 8192, 8202, 8239, 8287, 12288, 133, 8232, 8233]),
		atom_codes('\\H', HorizontalComplement),
		\+ regular_expression(codes)::matches(HorizontalComplement, [160]),
		atom_codes('\\V', VerticalComplement),
		\+ regular_expression(codes)::matches(VerticalComplement, [8232]).

	test(regular_expressions_shorthand_horizontal_vertical_space, deterministic) :-
		matches("\\h+", " \t"),
		matches("\\v+", "\r\n\f"),
		matches("\\H", "a"), \+ matches("\\H", "\t"),
		matches("\\V", "a"), \+ matches("\\V", "\r").

	test(regular_expressions_word_boundary_find_all, deterministic(Matches == [match(0, 0, "", []), match(3, 0, "", []), match(4, 0, "", []), match(7, 0, "", [])])) :-
		find_all("\\b", "cat sat!", Matches).

	test(regular_expressions_nonword_boundary_find_all, deterministic(Matches == [match(0, 0, "", []), match(2, 0, "", []), match(4, 0, "", []), match(5, 0, "", [])])) :-
		find_all("\\B", " a_! ", Matches).

	test(regular_expressions_word_boundary_empty, deterministic) :-
		\+ matches("\\b", ""),
		matches("\\B", ""),
		\+ search("\\b", "!!!", _, _, _),
		search("\\B", "!!!", 0, 0, []).

	test(regular_expressions_word_boundary_captures, deterministic(Matches == [match(0, 1, "a", [capture(0, 1, "a")]), match(2, 2, "_2", [capture(2, 2, "_2")])])) :-
		find_all("\\b(\\w+)\\b", "a _2!", Matches).

	test(regular_expressions_word_boundary_lookaround, deterministic) :-
		search("(?<=\\ba)b", "ab", 1, 1, []),
		search("(?<=a\\B)b", "ab", 1, 1, []),
		matches("(?=\\babc\\b)abc", "abc"),
		\+ matches("a\\bb", "ab").

	test(regular_expressions_word_boundary_modifiers, deterministic) :-
		search("(?i:\\babc\\b)", "ABC!", 0, 3, []),
		search("(?m:\\babc\\b)", "\nabc\n", 1, 3, []),
		search("\\babc\\b", "\r\nabc\r\n", 2, 3, [], [newline(anycrlf)]).

	test(regular_expressions_word_boundary_split, deterministic(Parts == ["", "ab", " ", "cd", ""])) :-
		split("\\b", "ab cd", Parts).

	test(regular_expressions_word_boundary_replace, deterministic(Result == "|cat| |sat|")) :-
		replace("\\b", "cat sat", "|", Result).

	test(regular_expressions_word_boundary_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('\\b', Pattern),
		regular_expression(codes)::find_all(Pattern, [233, 97, 233], [match(1, 0, [], []), match(2, 0, [], [])]).

	test(regular_expressions_absolute_anchors_empty, deterministic) :-
		matches("\\A\\z", ""),
		matches("\\A\\Z", ""),
		matches("(?m:\\A\\z)", ""),
		matches("(?m:\\A\\Z)", "").

	test(regular_expressions_absolute_start, deterministic) :-
		matches("\\Aabc", "abc"),
		search("\\Aabc", "abcdef", 0, 3, []),
		\+ search("\\Aabc", "xabc", _, _, _),
		\+ search("(?m:\\Aabc)", "x\nabc", _, _, _),
		search("(?m:^abc)", "x\nabc", 2, 3, []).

	test(regular_expressions_absolute_end, deterministic) :-
		matches("abc\\z", "abc"),
		search("abc\\z", "xabc", 1, 3, []),
		\+ search("abc\\z", "abc\n", _, _, _),
		\+ search("(?m:abc\\z)", "abc\nx", _, _, _),
		search("(?m:abc$)", "abc\nx", 0, 3, []).

	test(regular_expressions_absolute_end_before_newline, deterministic) :-
		search("abc\\Z", "abc", 0, 3, []),
		search("abc\\Z", "abc\n", 0, 3, []),
		\+ search("abc\\Z", "abc\nx", _, _, _),
		\+ search("(?m:abc\\Z)", "abc\nx", _, _, _),
		search("(?m:abc\\Z)", "abc\n", 0, 3, []).

	test(regular_expressions_absolute_end_newline_conventions, deterministic) :-
		search("a\\Z", "a\r", 0, 1, [], [newline(cr)]),
		search("a\\Z", "a\r\n", 0, 1, [], [newline(crlf)]),
		search("a\\Z", "a\r\n", 0, 1, [], [newline(anycrlf)]),
		\+ search("a\\Z", "a\n", _, _, _, [newline(crlf)]),
		\+ search("a\\Z", "a\r\n", _, _, _, [newline(cr)]),
		search("\\r\\Z", "\r\n", 0, 1, [], [newline(anycrlf)]),
		\+ search("\\r\\Z", "\r\n", _, _, _, [newline(crlf)]).

	test(regular_expressions_absolute_end_bsr_independence, deterministic) :-
		search("a\\Z", "a\f", 0, 1, [], [newline(any), bsr(anycrlf)]),
		\+ search("a\\Z", "a\f", _, _, _, [newline(lf), bsr(unicode)]).

	test(regular_expressions_absolute_end_nul, deterministic) :-
		atom_codes('a\\Z', Pattern),
		regular_expression(codes)::search(Pattern, [97, 0], 0, 1, [], [newline(nul)]),
		\+ regular_expression(codes)::search(Pattern, [97, 0], _, _, _, [newline(lf)]).

	test(regular_expressions_absolute_end_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('a\\Z', Pattern),
		regular_expression(codes)::search(Pattern, [97, 8232], 0, 1, [], [newline(any)]),
		\+ regular_expression(codes)::search(Pattern, [97, 8232], _, _, _, [newline(anycrlf)]).

	test(regular_expressions_absolute_anchors_modifiers, deterministic) :-
		matches("(?i:\\Aabc\\z)", "ABC"),
		matches("(?s:\\A.\\z)", "\n"),
		\+ search("(?m:\\Aabc\\Z)", "abc\nx", _, _, _),
		search("(?m:(?-m:abc\\Z))", "abc\n", 0, 3, []).

	test(regular_expressions_absolute_anchors_lookaround, deterministic) :-
		search("(?<=\\A)a", "a", 0, 1, []),
		search("(?<=a\\z)", "a", 1, 0, []),
		search("(?<=a\\Z)\\n", "a\n", 1, 1, []),
		matches("\\Aa(?=\\z)", "a"),
		\+ search("(?<=\\A)a", "ba", _, _, _).

	test(regular_expressions_absolute_anchors_find_all, deterministic(Matches == [match(0, 0, "", []), match(2, 0, "", [])])) :-
		find_all("\\A|\\z", "ab", Matches).

	test(regular_expressions_absolute_end_before_newline_find_all, deterministic(Matches == [match(1, 0, "", []), match(2, 0, "", [])])) :-
		find_all("\\Z", "a\n", Matches).

	test(regular_expressions_absolute_end_find_all, deterministic(Matches == [match(2, 0, "", [])])) :-
		find_all("\\z", "a\n", Matches).

	test(regular_expressions_absolute_end_crlf_find_all, deterministic(Matches == [match(1, 0, "", []), match(3, 0, "", [])])) :-
		find_all("\\Z", "a\r\n", Matches, [newline(crlf)]).

	test(regular_expressions_absolute_anchors_replace, deterministic(Result == "?ab?")) :-
		replace("\\A|\\z", "ab", "?", Result).

	test(regular_expressions_absolute_end_class_invalid, error(domain_error(regular_expression, _))) :-
		matches("[\\z]", "z").

	test(regular_expressions_absolute_end_newline_class_invalid, error(domain_error(regular_expression, _))) :-
		matches("[\\Z]", "Z").

	test(regular_expressions_escaped_metacharacters, deterministic) :-
		matches("\\^\\$\\\\", "^$\\"),
		matches("\\{\\}\\[\\]", "{}[]"),
		matches("[\\]]", "]").

	test(regular_expressions_empty_repetition, deterministic) :-
		matches("(a?)*", "").

	test(regular_expressions_empty_bounded_repetition, deterministic) :-
		matches("(a?){2}", "").

	test(regular_expressions_unsupported_escape, error(domain_error(regular_expression, _))) :-
		matches("\\q", "a").


	test(regular_expressions_posix_alnum, deterministic) :-
		matches("[[:alnum:]]+", "aZ09"),
		\+ matches("[[:alnum:]]", "_").

	test(regular_expressions_posix_alpha, deterministic) :-
		matches("[[:alpha:]]+", "aZ"),
		\+ matches("[[:alpha:]]", "0").

	test(regular_expressions_posix_ascii, deterministic) :-
		matches("[[:ascii:]]+", "aZ09_!"),
		atom_codes('[[:ascii:]]', Pattern),
		regular_expression(codes)::matches(Pattern, [0]),
		regular_expression(codes)::matches(Pattern, [127]).

	test(regular_expressions_posix_blank, deterministic) :-
		matches("[[:blank:]]+", " \t"),
		\+ matches("[[:blank:]]", "\n").

	test(regular_expressions_posix_cntrl, deterministic) :-
		matches("[[:cntrl:]]+", "\t\n"),
		\+ matches("[[:cntrl:]]", " ").

	test(regular_expressions_posix_cntrl_del, deterministic) :-
		atom_codes('[[:cntrl:]]', Pattern),
		regular_expression(codes)::matches(Pattern, [127]),
		\+ regular_expression(codes)::matches(Pattern, [126]).

	test(regular_expressions_posix_digit, deterministic) :-
		matches("[[:digit:]]+", "09"),
		\+ matches("[[:digit:]]", "a").

	test(regular_expressions_posix_graph, deterministic) :-
		matches("[[:graph:]]+", "!a~"),
		\+ matches("[[:graph:]]", " ").

	test(regular_expressions_posix_lower, deterministic) :-
		matches("[[:lower:]]+", "az"),
		\+ matches("[[:lower:]]", "A").

	test(regular_expressions_posix_print, deterministic) :-
		matches("[[:print:]]+", " !~"),
		\+ matches("[[:print:]]", "\n").

	test(regular_expressions_posix_punct, deterministic) :-
		matches("[[:punct:]]+", "!_~"),
		\+ matches("[[:punct:]]", "a").

	test(regular_expressions_posix_space, deterministic) :-
		matches("[[:space:]]+", " \t\n\r\f"),
		\+ matches("[[:space:]]", "x").

	test(regular_expressions_posix_upper, deterministic) :-
		matches("[[:upper:]]+", "AZ"),
		\+ matches("[[:upper:]]", "a").

	test(regular_expressions_posix_word, deterministic) :-
		matches("[[:word:]]+", "aZ09_"),
		\+ matches("[[:word:]]", "-").

	test(regular_expressions_posix_xdigit, deterministic) :-
		matches("[[:xdigit:]]+", "09aAfF"),
		\+ matches("[[:xdigit:]]", "g").


	test(regular_expressions_shorthand_digit, deterministic) :-
		matches("\\d+", "0123456789"),
		\+ matches("\\d", "a").

	test(regular_expressions_shorthand_not_digit, deterministic) :-
		matches("\\D+", "az_"),
		\+ matches("\\D", "0").

	test(regular_expressions_shorthand_word, deterministic) :-
		matches("\\w+", "aZ09_"),
		\+ matches("\\w", "-").

	test(regular_expressions_shorthand_not_word, deterministic) :-
		matches("\\W+", "-! "),
		\+ matches("\\W", "_").

	test(regular_expressions_shorthand_space, deterministic) :-
		matches("\\s+", " \t\n\r\f"),
		\+ matches("\\s", "a").

	test(regular_expressions_shorthand_not_space, deterministic) :-
		matches("\\S+", "a0_"),
		\+ matches("\\S", " ").

	test(regular_expressions_shorthand_class_union, deterministic) :-
		matches("[a\\d_]+", "a90_"),
		\+ matches("[a\\d_]", "b").

	test(regular_expressions_shorthand_class_complement, deterministic) :-
		matches("[\\D]+", "abc"),
		\+ matches("[\\D]", "0"),
		matches("[^\\D]+", "012"),
		\+ matches("[^\\D]", "x").

	test(regular_expressions_shorthand_class_space, deterministic) :-
		matches("[\\s\\w]+", "a 1_"),
		\+ matches("[\\s\\w]", "-").

	test(regular_expressions_posix_mixed_and_negated, deterministic) :-
		matches("[[:digit:]a-c_]+", "1a_c"),
		matches("[^[:digit:]]+", "abc"),
		\+ matches("[^[:digit:]]", "4").

	test(regular_expressions_posix_negated_classes, deterministic) :-
		forall(
			member(Name-Outside-Inside, [
				alnum-45-97, alpha-48-97, blank-97-32, cntrl-97-10,
				digit-97-48, graph-32-33, lower-65-97, print-10-32,
				punct-97-33, space-97-32, upper-97-65, word-45-95,
				xdigit-71-70
			]),
			(	atom_concat('[[:^', Name, Prefix),
				atom_concat(Prefix, ':]]', Pattern),
				atom_codes(Pattern, Codes),
				regular_expression(codes)::matches(Codes, [Outside]),
				\+ regular_expression(codes)::matches(Codes, [Inside])
			)
		).

	test(regular_expressions_posix_negated_union, deterministic) :-
		matches("[[:^digit:]0-2_]+", "a_01"),
		\+ matches("[[:^digit:]0-2_]", "3"),
		matches("[[:^word:]-]+", "-!"),
		\+ matches("[[:^word:]-]", "a"),
		matches("[[:^digit:][:^alpha:]]+", "a0!").

	test(regular_expressions_posix_double_negation, deterministic) :-
		matches("[^[:^digit:]]+", "012"),
		\+ matches("[^[:^digit:]]", "a"),
		matches("[^[:^word:]]+", "a0_"),
		\+ matches("[^[:^word:]]", "!").

	test(regular_expressions_posix_negated_caseless, deterministic) :-
		\+ matches("(?i:[[:^lower:]])", "A"),
		\+ matches("(?i:[[:^upper:]])", "a"),
		matches("(?i:[[:^lower:]])", "0"),
		matches("(?i:[[:^upper:]a])", "A"),
		matches("(?i:[^[:^upper:]])", "a"),
		\+ matches("(?i:[^[:^lower:]])", "0").

	test(regular_expressions_posix_negated_case_scope, deterministic) :-
		matches("(?i:(?-i:[[:^lower:]])[[:^lower:]])", "A0"),
		\+ matches("(?i:(?-i:[[:^lower:]])[[:^lower:]])", "AA"),
		matches("(?-i:[[:^upper:]])", "a", [case_insensitive(true)]),
		\+ matches("(?-i:[[:^upper:]])", "A", [case_insensitive(true)]).

	test(regular_expressions_posix_ascii_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('[[:ascii:]]', Ascii),
		atom_codes('[[:^ascii:]]', NotAscii),
		atom_codes('[[:^digit:]]', NotDigit),
		\+ regular_expression(codes)::matches(Ascii, [128]),
		regular_expression(codes)::matches(NotAscii, [128]),
		\+ regular_expression(codes)::matches(NotAscii, [127]),
		regular_expression(codes)::matches(NotDigit, [1632]).

	test(regular_expressions_unknown_posix, error(domain_error(regular_expression, _))) :-
		matches("[[:unknown:]]", "a").

	test(regular_expressions_incomplete_posix, error(domain_error(regular_expression, _))) :-
		matches("[[:digit:]", "4").

	test(regular_expressions_unknown_negated_posix, error(domain_error(regular_expression, _))) :-
		matches("[[:^unknown:]]", "a").

	test(regular_expressions_posix_name_case, error(domain_error(regular_expression, _))) :-
		matches("[[:^Digit:]]", "4").

	test(regular_expressions_negated_posix_range, error(domain_error(regular_expression, _))) :-
		matches("[a-[:^digit:]]", "a").

	test(regular_expressions_shorthand_range, error(domain_error(regular_expression, _))) :-
		matches("[a-\\d]", "a").

	test(regular_expressions_shorthand_unicode, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		matches("\\D", "é"),
		matches("\\W", "é"),
		\+ matches("\\w", "é"),
		\+ matches("[[:alpha:]]", "é").

	test(regular_expressions_invalid_pattern, error(domain_error(regular_expression, _))) :-
		matches("(", "").

	test(regular_expressions_unicode, deterministic((Start == 1, Length == 1)), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		search("é", "aé", Start, Length, _).

	% auxiliary predicates

	% Match the conservative null character support used by the arbitrary library.
	null_character_supported :-
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == eclipse; Dialect == ji; Dialect == sicstus; Dialect == swi; Dialect == tau; Dialect == trealla).

	unicode_categories_supported :-
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == shumway; Dialect == swi; Dialect == trealla; Dialect == xvm).
