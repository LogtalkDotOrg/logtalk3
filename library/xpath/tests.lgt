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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Unit tests for the "xpath" library.'
	]).

	cover(xpath(_)).
	cover(xpath_regex_engine(_)).

	test(regex_engine_default_options, deterministic(SortedOptions == [
		bsr(unicode), case_insensitive(false), dotall(false), multiline(false), newline(lf)
	])) :-
		xpath_regex_engine(codes)::default_options(Options),
		list::msort(Options, SortedOptions).

	test(search, deterministic) :-
		xpath(atom)::matches(abracadabra, bra).

	test(codes_unicode_search, deterministic) :-
		xpath(codes)::matches([0x65E5, 0x672C, 0x8A9E], [0x672C]).

	test(codes_unicode_replace, deterministic(Result == [0'-, 0'-, 0'-])) :-
		xpath(codes)::replace([0x65E5, 0x672C, 0x8A9E], [0'[, 0'^, 0'a, 0'-, 0'z, 0'0, 0'-, 0'9, 0']], [0'-], Result).

	test(codes_unicode_tokenize, deterministic(Tokens == [[0x65E5], [0x8A9E]])) :-
		xpath(codes)::tokenize([0x65E5, 0x672C, 0x8A9E], [0x672C], Tokens).

	test(codes_supplementary_character, deterministic(Result == [0'x])) :-
		xpath(codes)::replace([0x1F600], [0'.], [0'x], Result).

	test(no_match, fail) :-
		xpath(atom)::matches(abc, xyz).

	test(flags, deterministic) :-
		xpath(atom)::matches('HELLOWORLD', 'hello world', ix).

	test(extended_flag_preserves_class_space, fail) :-
		xpath(atom)::matches(helloworld, 'hello[ ]world', x).

	test(extended_flag_removes_space_after_backslash, deterministic) :-
		xpath(atom)::matches('hello world', 'hello\\ sworld', x).

	test(captures, deterministic(Result == 'ba ba')) :-
		xpath(atom)::replace('ab ab', '(a)(b)', '$2$1', Result).

	test(unmatched, deterministic(Result == '[a][]')) :-
		xpath(atom)::replace(a, '(a)|(b)', '[$1][$2]', Result).

	test(empty_match_error, error(xpath_error(forx0003))) :-
		xpath(atom)::replace(abc, 'a*', x, _).

	test(bad_replacement, error(xpath_error(forx0004))) :-
		xpath(atom)::replace(abc, z, '$x', _).

	test(bad_flag, error(xpath_error(forx0001))) :-
		xpath(atom)::matches(abc, a, q).

	test(absolute_end, fail) :-
		xpath(atom)::matches('a\n', 'a$').

	test(absolute_end_2, deterministic) :-
		xpath(atom)::matches(a, 'a$').

	test(multiline_end, deterministic) :-
		xpath(atom)::matches('a\nb', 'a$', m).

	test(begin, fail) :-
		xpath(atom)::matches(ba, '^a').

	test(invalid_count, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(aaa, 'a{3,2}').

	test(escape_newline, deterministic) :-
		xpath(atom)::matches('a\n', 'a\\n').

	test(shorthand_space, deterministic) :-
		xpath(atom)::matches('a\nb', 'a\\sb').

	test(shorthand_space_excludes_formfeed, fail) :-
		xpath(codes)::matches([12], [92, 115]).

	test(shorthand_digit_unicode, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([1632], [92, 100]).

	test(category, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches('A', '\\p{Lu}').

	test(category_class, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches('A', '[\\p{Lu}]').

	test(category_i, fail, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches(a, '\\p{Lu}', i).

	test(category_i_upper, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches('A', '\\p{Lu}', i).

	test(category_class_i, fail, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches(a, '[\\p{Lu}]', i).

	test(class_space, deterministic) :-
		xpath(atom)::matches(' ', '[\\s]').

	test(class_digit_unicode, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(codes)::matches([1632], [91, 92, 100, 93]).

	test(block_basic, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('A', '\\p{IsBasicLatin}').

	test(block_greek, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([945], [92, 112, 123, 73, 115, 71, 114, 101, 101, 107, 125]).

	test(block_negative, fail, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('A', '\\P{IsBasicLatin}').

	test(block_inside_negative, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('A', '[\\P{IsGreek}]').

	test(unicode_codepoints_without_categories, deterministic(Result == [0'-, 0'-, 0'-]), [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::replace([0x65E5, 0x672C, 0x8A9E], [0'[, 0'^, 0'a, 0'-, 0'z, 0'0, 0'-, 0'9, 0']], [0'-], Result).

	test(block_i, fail, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('a', '\\p{IsBasicLatin}', i),
		xpath(atom)::matches('a', '\\P{IsBasicLatin}', i).

	test(xml_initial, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches(':', '\\i').

	test(xml_initial_digit, fail, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('1', '\\i').

	test(xml_name_digit, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('1', '\\c').

	test(xml_name_not, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('!', '\\C').

	test(xml_initial_class, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('A', '[\\i]').

	test(xml_initial_third_edition, fail, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([895], [92, 105]).

	test(xml_initial_normalized_endpoint, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([0x958], [0'\\, 0'i]).

	test(xml_initial_normalized_singleton, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([0x2126], [0'\\, 0'i]).

	test(xml_initial_before_normalized_endpoint, fail, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([0x957], [0'\\, 0'i]).

	test(xml_name_normalized_endpoint_class, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([0x9DC], [0'[, 0'\\, 0'c, 0']]).

	test(xml_initial_normalized_endpoint_replace, deterministic(Result == [0'x]), [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::replace([0x958], [0'\\, 0'i], [0'x], Result).

	test(xml_initial_normalized_endpoint_ignore_case, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([0x958], [0'\\, 0'i], [0'i]).

	test(invalid_category, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '\\p{Bad}').

	test(invalid_block, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '\\p{IsUnknown}').

	test(unterminated_category, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '\\p{L').

	test(surrogate_category_invalid, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '\\p{Cs}').

	test(class_word, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches(a, '[\\w]').

	test(class_word_complement, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches('!', '[\\W]').

	test(class_word_negative, fail, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches(a, '[^\\w]').

	test(class_word_union, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches('!', '[!\\w]').

	test(class_not_space_formfeed, deterministic) :-
		xpath(codes)::matches([12], [91, 92, 83, 93]).

	test(xml_initial_complement_class, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('1', '[\\I]').

	test(xml_initial_complement_negative, fail, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('A', '[\\I]').

	test(block_specials_first, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([65279], [92, 112, 123, 73, 115, 83, 112, 101, 99, 105, 97, 108, 115, 125]).

	test(block_specials_second, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([65520], [92, 112, 123, 73, 115, 83, 112, 101, 99, 105, 97, 108, 115, 125]).

	test(block_unsupported_backend, error(resource_error(xpath_regex(unicode_regex_categories))), [condition(\+ current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches(a, '\\p{IsBasicLatin}').

	test(unicode_block_with_unicode_flag, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([0x03B1], [0'\\, 0'p, 0'{, 0'I, 0's, 0'G, 0'r, 0'e, 0'e, 0'k, 0'}]).

	test(unicode_name_with_unicode_flag, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([0x03B1], [0'\\, 0'i]).

	test(unicode_case_with_unicode_flag, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([0x212A], [0'k], [0'i]).

	test(unicode_category_requires_matching_engine_support, error(resource_error(unicode_regex_categories)), [condition((current_logtalk_flag(unicode, full), \+ unicode_categories_supported))]) :-
		xpath(codes)::matches([0x03B1], [0'\\, 0'p, 0'{, 0'L, 0'l, 0'}]).

	test(unicode_kelvin, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([8490], [107], [105]).

	test(unicode_kelvin_range, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([8490], [91, 65, 45, 90, 93], [105]).

	test(unicode_dotted_i, fail, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([304], [105], [105]).

	test(unicode_sharp_s, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([7838], [223], [105]).

	test(unicode_17_case, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([42959], [42958], [105]).

	test(unicode_17_case_class, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([42959], [91, 42958, 93], [105]).

	test(unicode_backreference, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([107, 8490], [40, 107, 41, 92, 49], [105]).

	test(block_class_i, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(atom)::matches('A', '[\\p{IsBasicLatin}]', i).

	test(xml_name_class_i, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([201], [91, 92, 105, 93], [105]).

	test(xml_name_class_i_unchanged, fail, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([8490], [91, 92, 73, 93], [105]).

	test(word_with_range, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches('4', '[\\w0-9]').

	test(word_before_dash, deterministic, [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches('-', '[\\w-]').

	test(word_bad_range1, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches(a, '[a-\\w]').

	test(word_bad_range2, error(xpath_error(forx0002)), [condition(unicode_categories_supported)]) :-
		xpath(atom)::matches(a, '[\\w-a]').

	test(class_bad_range, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '[a-z-a]').

	test(invalid_class_backreference, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '[\\1]').

	test(invalid_unclosed_group, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '(a').

	test(invalid_escape, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '\\q').

	test(invalid_quantifier, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '*a').

	test(tokenize_simple, deterministic(Tokens == [a,b,c])) :-
		xpath(atom)::tokenize('a,b,c', ',', Tokens).

	test(tokenize_empty_fields, deterministic(Tokens == ['',a,'',b,''])) :-
		xpath(atom)::tokenize(',a,,b,', ',', Tokens).

	test(tokenize_empty, deterministic(Tokens == [])) :-
		xpath(atom)::tokenize('', ',', Tokens).

	test(tokenize_case, deterministic(Tokens == [a,b])) :-
		xpath(atom)::tokenize('aXb', x, i, Tokens).

	test(tokenize_empty_pattern, error(xpath_error(forx0003))) :-
		xpath(atom)::tokenize(abc, 'a*', _).

	test(wildcard_cr, deterministic) :-
		xpath(codes)::matches([13], [46]).

	test(wildcard_cr_dotall, deterministic) :-
		xpath(codes)::matches([13], [46], [115]).

	test(wildcard_escaped, deterministic) :-
		xpath(atom)::matches('.', '\\.').

	test(negated_class_newline, deterministic) :-
		xpath(codes)::matches([10], [91, 94, 97, 93]).

	test(huge_literal_min, fail) :-
		xpath(atom)::matches(aaa, 'a{999999999999999999999999999}').

	test(huge_literal_max, deterministic) :-
		xpath(atom)::matches(aaa, '^a{1,999999999999999999999999999}$').

	test(huge_invalid_bounds, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(aaa, 'a{999999999999999999999999999,2}').

	test(w3c_empty_line_at_terminal_newline, fail) :-
		xpath(codes)::matches([97, 98, 99, 100, 10, 100, 101, 102, 103, 10], [94, 36], [109]).

	test(w3c_terminal_newline_anchor, fail) :-
		xpath(codes)::matches([77, 97, 114, 121, 10], [77, 97, 114, 121, 36]).

	test(xpath20_cr_wildcard, deterministic) :-
		xpath(codes)::matches([77, 97, 114, 121, 13, 74, 111, 110, 101, 115], [77, 97, 114, 121, 46, 74, 111, 110, 101, 115]).

	test(w3c_cr_wildcard_s, deterministic) :-
		xpath(codes)::matches([77, 97, 114, 121, 13, 74, 111, 110, 101, 115], [77, 97, 114, 121, 46, 74, 111, 110, 101, 115], [115]).

	test(huge_class_min, fail) :-
		xpath(atom)::matches(aaa, '[a]{999999999999999999999999999}').

	test(huge_dot_min, fail) :-
		xpath(atom)::matches(aaa, '.{999999999999999999999999999}').

	test(huge_escaped_min, fail) :-
		xpath(atom)::matches('---', '\\-{999999999999999999999999999}').

	test(input_variable, error(instantiation_error)) :-
		xpath(codes)::matches(_, [97]).

	test(input_code_variable, error(instantiation_error)) :-
		xpath(codes)::matches([_], [97]).

	test(input_code_invalid, error(domain_error(character_code,-1))) :-
		xpath(codes)::matches([-1], [97]).

	test(input_list_invalid, error(type_error(codes,[97|bad]))) :-
		xpath(codes)::matches([97|bad], [97]).

	test(input_chars_partial, error(instantiation_error)) :-
		xpath(chars)::matches([a|_], [a]).

	test(input_chars_improper, error(type_error(chars, [a|bad]))) :-
		xpath(chars)::matches([a|bad], [a]).

	test(pattern_chars_partial, error(instantiation_error)) :-
		xpath(chars)::matches([a], [a|_]).

	test(flags_chars_partial, error(instantiation_error)) :-
		xpath(chars)::matches([a], [a], [i|_]).

	test(replacement_chars_partial, error(instantiation_error)) :-
		xpath(chars)::replace([a], [a], [b|_], _).

	test(huge_group_min, fail) :-
		xpath(atom)::matches(aaa, '(a){999999999999999999999999999}').

	test(huge_group_alternative_min, fail) :-
		xpath(atom)::matches(aaa, '(a|b){999999999999999999999999999}').

	test(huge_group_class_min, fail) :-
		xpath(atom)::matches(aaa, '([a-z]){999999999999999999999999999}').

	test(group_nullable_unchanged, deterministic) :-
		xpath(atom)::matches(aaa, '(a?){2}').

	test(huge_nullable_min, deterministic) :-
		xpath(atom)::matches(b, '(a?){999999999999999999999999999}b').

	test(huge_nullable_range, deterministic) :-
		xpath(atom)::matches(b, '(a?){999999999999999999999999999,1000000000000000000000000001}b').

	test(huge_nullable_open, deterministic) :-
		xpath(atom)::matches(b, '(a?){999999999999999999999999999,}b').

	test(huge_nullable_replace, deterministic(Result == 'X')) :-
		xpath(atom)::replace(b, '(a?){999999999999999999999999999}b', '$1X', Result).

	test(huge_nullable_max, deterministic) :-
		xpath(atom)::matches(b, '(a?){0,999999999999999999999999999}b').

	test(nullable_backtrack, deterministic) :-
		xpath(atom)::matches(ba, '(a?|b){5}a').

	test(huge_nullable_capture, deterministic(Result == '')) :-
		xpath(atom)::replace(b, '(a?){999999999999999999999999999}b', '$1', Result).

	test(nullable_thousands, deterministic) :-
		xpath(atom)::matches(b, '(a?){9999}b').

	test(negated_class_repetition, fail) :-
		xpath(atom)::matches(ba, '^[^a]+$').

	test(negated_class_repetition_match, deterministic) :-
		xpath(atom)::matches(bc, '^[^a]+$').

	test(dot_repetition_newline, fail) :-
		xpath(codes)::matches([120, 97, 10, 121], [94, 120, 46, 42, 121, 36]).

	test(dot_excludes_line_feed, fail) :-
		xpath(codes)::matches([0'\n], [0'.]).

	test(dot_matches_line_feed_with_s_flag, deterministic) :-
		xpath(codes)::matches([0'\n], [0'.], [0's]).

	test(w3c_empty_line_middle, deterministic) :-
		xpath(codes)::matches([97, 10, 10], [94, 36], [109]).

	test(w3c_terminal_newline_anchor_s, fail) :-
		xpath(codes)::matches([77, 97, 114, 121, 10], [77, 97, 114, 121, 36], [115]).

	test(w3c_terminal_newline_g, fail) :-
		xpath(codes)::matches([97, 98, 99, 100, 10, 100, 101, 102, 103, 10], [103, 36]).

	test(w3c_newline_dot_s, deterministic) :-
		xpath(codes)::matches([77, 97, 114, 121, 10, 74, 111, 110, 101, 115], [77, 97, 114, 121, 46, 74, 111, 110, 101, 115], [115]).

	test(w3c_kelvin_lower_range, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([8490], [91, 97, 45, 122, 93], [105]).

	test(w3c_kelvin_upper_literal, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([8490], [75], [105]).

	test(class_mixed_fixed_i, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::matches([8490], [91, 107, 92, 112, 123, 73, 115, 71, 114, 101, 101, 107, 125, 93], [105]).

	test(tokenize_no_match, deterministic(Tokens == [abc])) :-
		xpath(atom)::tokenize(abc, z, Tokens).

	test(tokenize_capture, deterministic(Tokens == [a,b])) :-
		xpath(atom)::tokenize('a,b', '(,)', Tokens).

	test(tokenize_empty_separator_even_empty_input, error(xpath_error(forx0003))) :-
		xpath(atom)::tokenize('', '.*', _).

	test(tokenize_invalid_pattern, error(xpath_error(forx0002))) :-
		xpath(atom)::tokenize(abc, '[', _).

	test(tokenize_invalid_flag, error(xpath_error(forx0001))) :-
		xpath(atom)::tokenize(abc, a, q, _).

	test(tokenize_reference, deterministic(Tokens == [a,b])) :-
		xpath(atom)::tokenize('a11b', '(1)\\1', Tokens).

	test(tokenize_unicode, deterministic(Tokens == [[945],[946]]), [condition(current_logtalk_flag(unicode, full))]) :-
		xpath(codes)::tokenize([945, 8490, 946], [107], [105], Tokens).

	test(count, deterministic) :-
		xpath(atom)::matches(aaab, 'a{2,3}b').

	test(count_exact, fail) :-
		xpath(atom)::matches(ab, 'a{2}b').

	test(class_subtraction, deterministic) :-
		xpath(atom)::matches(b, '[a-z-[aeiou]]').

	test(class_subtraction_excludes, fail) :-
		xpath(atom)::matches(a, '[a-z-[aeiou]]').

	test(class_subtraction_i, fail) :-
		xpath(atom)::matches(i, '[a-z-[IO]]', i).

	test(class_subtraction_i_2, deterministic) :-
		xpath(atom)::matches(b, '[a-z-[IO]]', i).

	test(nested_subtraction, deterministic) :-
		xpath(atom)::matches(a, '[a-z-[a-z-[aeiou]]]').

	test(backreference, deterministic) :-
		xpath(atom)::matches(abab, '(ab)\\1').

	test(backreference_fails, fail) :-
		xpath(atom)::matches(abac, '(ab)\\1').

	test(backreference_number_suffix, deterministic) :-
		xpath(atom)::matches(aa2, '(a)\\12').

	test(backreference_i, deterministic) :-
		xpath(atom)::matches('aA', '(a)\\1', i).

	test(backreference_invalid, error(xpath_error(forx0002))) :-
		xpath(atom)::matches(a, '\\1').

	test(backreference_optional, deterministic) :-
		xpath(atom)::matches('', '(a)?\\1').

	test(backreference_optional_mismatch, fail) :-
		xpath(atom)::matches(ab, '^(a)?b\\1$').

	test(backreference_alternative, deterministic) :-
		xpath(atom)::matches(b, '(a|b)(c)?\\2').

	test(backreference_replace, deterministic(Result == 'X')) :-
		xpath(atom)::replace(b, '(a)?b\\1', 'X', Result).

	test(class, deterministic) :-
		xpath(atom)::matches('c3', '[a-z][0-9]').

	test(class_x, deterministic) :-
		xpath(atom)::matches('a b', 'a[ ] b', x).

	test(class_dollar, deterministic) :-
		xpath(atom)::matches('$', '[$]').

	test(class_negative, fail) :-
		xpath(atom)::matches(a, '[^a]').

	test(multi_capture, deterministic(Result == 'b3')) :-
		xpath(atom)::replace(ab, '(a)(b)', '$23', Result).

	test(long_capture, deterministic(Result == 'j')) :-
		xpath(atom)::replace(abcdefghij, '(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)', '$10', Result).

	test(codes, deterministic(Result == [98])) :-
		xpath(codes)::replace([97], [97], [98], Result).

	test(chars, deterministic(Result == [b])) :-
		xpath(chars)::replace([a], [a], [b], Result).

	unicode_categories_supported :-
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == swi; Dialect == trealla; Dialect == shumway; Dialect == xvm).

:- end_object.
