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


:- object(tests_engine,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Tests for the XPath regular expression engine.'
	]).

	cover(xpath_regex_engine(_)).

	test(matches_whole_input, deterministic) :-
		xpath_regex_engine(atom)::matches('a+', aaa).

	test(matches_rejects_remaining_input, fail) :-
		xpath_regex_engine(atom)::matches(a, ab).

	test(matches_case_option, deterministic) :-
		xpath_regex_engine(atom)::matches('[a-c]+', 'ABc', [case_insensitive(true)]).

	test(search_leftmost_and_captures, deterministic((Start == 1, Length == 2, Captures == [capture(1, 2, ab)]))) :-
		xpath_regex_engine(atom)::search('(ab|a)', zabab, Start, Length, Captures).

	test(search_caseless_backreference, deterministic((Start == 1, Length == 4, Captures == [capture(1, 2, ab)]))) :-
		xpath_regex_engine(atom)::search('(ab)\\g{1}', 'zabAB', Start, Length, Captures, [case_insensitive(true)]).

	test(search_lazy_repetition, deterministic((Start == 0, Length == 1))) :-
		xpath_regex_engine(atom)::search('a*?a', aaa, Start, Length, _).

	test(search_greedy_backtracking, deterministic((Start == 0, Length == 4))) :-
		xpath_regex_engine(atom)::search('a*ab', aaab, Start, Length, _).

	test(find_all_with_captures, deterministic(Matches == [
		match(0, 2, aa, [capture(0, 1, a)]),
		match(3, 2, bb, [capture(3, 1, b)])
	])) :-
		xpath_regex_engine(atom)::find_all('(.)\\g{1}', 'aa bb', Matches).

	test(find_all_empty_matches, deterministic(Matches == [
		match(0, 0, '', []), match(1, 0, '', []), match(2, 0, '', [])
	])) :-
		xpath_regex_engine(atom)::find_all('a*?', bb, Matches).

	test(search_named_capture, deterministic((Start == 1, Length == 2, Named == [word-capture(1, 2, ab)]))) :-
		xpath_regex_engine(atom)::search_named('(?<word>ab)', zab, Start, Length, _, Named).

	test(find_all_named_captures, deterministic(Matches == [
		match(0, 1, a, [capture(0, 1, a)], [item-capture(0, 1, a)])
	])) :-
		xpath_regex_engine(atom)::find_all_named('(?<item>a)', a, Matches).

	test(split_adjacent_matches, deterministic(Parts == ['', '', ''])) :-
		xpath_regex_engine(atom)::split(a, aa, Parts).

	test(replace_named_capture, deterministic(Result == 'a b')) :-
		xpath_regex_engine(atom)::replace('(?<letter>.)\\g{letter}', 'aa bb', '$letter', Result).

	test(backreference_unmatched_is_empty, deterministic) :-
		xpath_regex_engine(atom)::matches('(a)?b\\g{1}', b).

	test(backreference_mismatch, fail) :-
		xpath_regex_engine(atom)::matches('(ab)\\g{1}', abac).

	test(positive_lookahead, deterministic) :-
		xpath_regex_engine(atom)::search('a(?=b)', zab, 1, 1, []).

	test(negative_lookahead, deterministic) :-
		xpath_regex_engine(atom)::search('a(?!b)', zac, 1, 1, []).

	test(positive_lookbehind, deterministic) :-
		xpath_regex_engine(atom)::search('(?<=a)b', zab, 2, 1, []).

	test(negative_lookbehind, deterministic) :-
		xpath_regex_engine(atom)::search('(?<!a)b', zcb, 2, 1, []).

	test(possessive_repetition, fail) :-
		xpath_regex_engine(atom)::matches('a*+a', aaa).

	test(escaped_controls, deterministic) :-
		xpath_regex_engine(codes)::matches([0'\\, 0'n, 0'\\, 0't], [10, 9]).

	test(multiline_search, deterministic((Start == 2, Length == 1))) :-
		xpath_regex_engine(codes)::search([0'^, 0'b, 0'$], [0'a, 10, 0'b, 10], Start, Length, [], [multiline(true)]).

	test(unicode_case_mapping, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath_regex_engine(codes)::matches([0x212A], [0'k], [case_insensitive(true)]).

	test(invalid_pattern, error(domain_error(regular_expression, _))) :-
		xpath_regex_engine(atom)::matches('[', a).

	test(invalid_option, error(domain_error(option, _))) :-
		xpath_regex_engine(atom)::matches(a, a, [dotall(maybe)]).

	test(alternatives_backtrack, deterministic) :-
		xpath_regex_engine(atom)::matches('(a|ab)c', abc).

	test(repeated_capture_uses_last_match, deterministic(Captures == [capture(1, 1, b)])) :-
		xpath_regex_engine(atom)::search('(a|b)+\\g{1}', abb, 0, 3, Captures).

	test(empty_capture_backreference, deterministic) :-
		xpath_regex_engine(atom)::matches('(a*)\\g{1}b', b).

	test(case_sensitive_backreference, fail) :-
		xpath_regex_engine(atom)::matches('(a)\\g{1}', 'aA').

	test(case_insensitive_backreference, deterministic) :-
		xpath_regex_engine(atom)::matches('(a)\\g{1}', 'aA', [case_insensitive(true)]).

	test(bounded_repetition_backtracks, deterministic) :-
		xpath_regex_engine(atom)::matches('a{2,4}ab', aaaab).

	test(lazy_bounded_repetition, deterministic((Start == 0, Length == 3))) :-
		xpath_regex_engine(atom)::search('a{2,4}?a', aaaaa, Start, Length, []).

	test(nullable_repetition_terminates, deterministic) :-
		xpath_regex_engine(atom)::matches('(a?)*b', b).

	test(large_repetition_rejects_short_subject, fail) :-
		xpath_regex_engine(atom)::matches('a{100000000000000000000}', aaa).

	test(negative_class, deterministic) :-
		xpath_regex_engine(atom)::matches('[^a-c]+', xyz).

	test(negative_class_rejects_member, fail) :-
		xpath_regex_engine(atom)::matches('[^a-c]+', ax).

	test(caseless_class_range, deterministic) :-
		xpath_regex_engine(atom)::matches('[a-c]+', 'ABC', [case_insensitive(true)]).

	test(caseless_negated_class, fail) :-
		xpath_regex_engine(atom)::matches('[^a-c]+', 'B', [case_insensitive(true)]).

	test(caseless_scoped_override, deterministic) :-
		xpath_regex_engine(atom)::matches('(?i:a(?-i:b)c)', 'AbC').

	test(caseless_scoped_override_rejects, fail) :-
		xpath_regex_engine(atom)::matches('(?i:a(?-i:b)c)', 'ABC').

	test(dotall_option, deterministic) :-
		xpath_regex_engine(codes)::matches([0'a, 0'., 0'b], [0'a, 10, 0'b], [dotall(true)]).

	test(dot_excludes_newline, fail) :-
		xpath_regex_engine(codes)::matches([0'a, 0'., 0'b], [0'a, 10, 0'b]).

	test(newline_escape_crlf, deterministic) :-
		xpath_regex_engine(codes)::matches([0'\\, 0'R], [13, 10]).

	test(word_boundary, deterministic) :-
		xpath_regex_engine(atom)::search('\\bcat\\b', 'a cat!', 2, 3, []).

	test(named_backreference, deterministic) :-
		xpath_regex_engine(atom)::matches('(?<word>ab)\\g{word}', abab).

	test(named_backreference_unknown, error(domain_error(regular_expression, _))) :-
		xpath_regex_engine(atom)::matches('(?<word>ab)\\g{missing}', abab).

	test(duplicate_group_names, error(domain_error(regular_expression, _))) :-
		xpath_regex_engine(atom)::matches('(?<item>a)(?<item>b)', ab).

	test(find_all_after_nonmatch, deterministic(Matches == [match(1, 1, a, []), match(3, 1, a, [])])) :-
		xpath_regex_engine(atom)::find_all(a, baba, Matches).

	test(find_all_no_matches, deterministic(Matches == [])) :-
		xpath_regex_engine(atom)::find_all(a, bbb, Matches).

	test(split_no_matches, deterministic(Parts == [bbb])) :-
		xpath_regex_engine(atom)::split(a, bbb, Parts).

	test(replace_no_matches, deterministic(Result == bbb)) :-
		xpath_regex_engine(atom)::replace(a, bbb, x, Result).

	test(replace_numbered_capture, deterministic(Result == ba)) :-
		xpath_regex_engine(atom)::replace('(a)(b)', ab, '$2$1', Result).

	test(replace_unmatched_capture, error(domain_error(matched_capture, 1))) :-
		xpath_regex_engine(atom)::replace('(a)?b', b, '[$1]b', _).

	test(chars_representation, deterministic(Captures == [capture(0, 1, [a])])) :-
		xpath_regex_engine(chars)::search(['(', a, ')'], [a, b], 0, 1, Captures).

	test(codes_representation_with_null, deterministic) :-
		xpath_regex_engine(codes)::matches([0], [0]).

	test(newline_cr, deterministic) :-
		xpath_regex_engine(codes)::matches([0'.], [10], [newline(cr)]),
		\+ xpath_regex_engine(codes)::matches([0'.], [13], [newline(cr)]),
		xpath_regex_engine(codes)::search([0'^, 0'b, 0'$], [0'a, 13, 0'b, 13, 0'c], 2, 1, [], [newline(cr), multiline(true)]).

	test(newline_crlf, deterministic) :-
		xpath_regex_engine(codes)::matches([0'.], [13], [newline(crlf)]),
		xpath_regex_engine(codes)::matches([0'.], [10], [newline(crlf)]),
		\+ xpath_regex_engine(codes)::search([0'.], [13, 10], _, _, _, [newline(crlf)]),
		xpath_regex_engine(codes)::search([0'^, 0'b, 0'$], [0'a, 13, 10, 0'b], 3, 1, [], [newline(crlf), multiline(true)]).

	test(newline_anycrlf, deterministic(Matches == [
		match(0, 1, [0'a], []), match(2, 1, [0'b], []),
		match(4, 1, [0'c], []), match(7, 1, [0'd], [])
	])) :-
		xpath_regex_engine(codes)::find_all([0'^, 0'., 0'$], [0'a, 13, 0'b, 10, 0'c, 13, 10, 0'd], Matches, [newline(anycrlf), multiline(true)]).

	test(newline_any, deterministic) :-
		\+ xpath_regex_engine(codes)::matches([0'.], [12], [newline(any)]),
		xpath_regex_engine(codes)::matches([0'.], [12], [newline(anycrlf)]),
		xpath_regex_engine(codes)::search([0'^, 0'b, 0'$], [0'a, 12, 0'b], 2, 1, [], [newline(any), multiline(true)]).

	test(newline_empty_matches_crlf, deterministic(Matches == [match(0, 0, [], []), match(2, 0, [], [])])) :-
		xpath_regex_engine(codes)::find_all([], [13, 10], Matches, [newline(any)]).

	test(newline_escape_unicode, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		xpath_regex_engine(codes)::matches([0'\\, 0'R], [133]),
		xpath_regex_engine(codes)::matches([0'\\, 0'R], [0x2028]),
		xpath_regex_engine(codes)::matches([0'\\, 0'R], [0x2029]).

	test(newline_escape_bsr_anycrlf, deterministic) :-
		xpath_regex_engine(codes)::matches([0'\\, 0'R], [13, 10], [bsr(anycrlf)]),
		\+ xpath_regex_engine(codes)::matches([0'\\, 0'R], [12], [bsr(anycrlf)]).

	test(explicit_character_codes, deterministic) :-
		xpath_regex_engine(atom)::matches('\\x{41}\\o{102}\\x{43}', 'ABC'),
		xpath_regex_engine(atom)::matches('[\\x{41}-\\o{103}]+', 'ABC').

	test(invalid_octal_digit, error(domain_error(regular_expression, _))) :-
		xpath_regex_engine(atom)::matches('\\o{8}', a).

	test(invalid_hexadecimal_digit, error(domain_error(regular_expression, _))) :-
		xpath_regex_engine(atom)::matches('\\x{G}', a).

	test(shorthand_classes, deterministic) :-
		xpath_regex_engine(atom)::matches('\\w+\\s\\d+', 'abc 123'),
		xpath_regex_engine(atom)::matches('\\W\\S\\D', '!a!'),
		\+ xpath_regex_engine(atom)::matches('\\d+', abc).

	test(posix_classes, deterministic) :-
		xpath_regex_engine(atom)::matches('[[:alpha:]][[:digit:]][[:space:]]', 'a1 '),
		xpath_regex_engine(atom)::matches('[[:upper:]][[:lower:]][[:xdigit:]]', 'AaF'),
		\+ xpath_regex_engine(atom)::matches('[[:digit:]]', a).

	test(negative_word_boundary, deterministic) :-
		xpath_regex_engine(atom)::search('a\\Bb', ab, 0, 2, []).

	test(lookbehind_branch_captures, deterministic(Captures == [capture(1, 1, a), unmatched])) :-
		xpath_regex_engine(atom)::search('(?<=(a)|(aa))b', aab, 2, 1, Captures).

	test(lookbehind_nested_alternative, deterministic(Captures == [capture(0, 2, aa)])) :-
		xpath_regex_engine(atom)::search('(?<=(a|aa))b', aab, 2, 1, Captures).

	test(lookbehind_named_capture, deterministic(Named == [pre-capture(0, 2, aa)])) :-
		xpath_regex_engine(atom)::search_named('(?<=(?<pre>a{1,2}))b', aab, 2, 1, _, Named).

	test(negative_lookbehind_capture, deterministic(Captures == [unmatched])) :-
		xpath_regex_engine(atom)::search('(?<!(a))b', b, 0, 1, Captures).

	test(lookbehind_with_backreference, deterministic(Captures == [capture(0, 2, aa)])) :-
		xpath_regex_engine(atom)::search('(?<=(a{1,2})\\g{1})b', aaaab, 4, 1, Captures).

	test(unbounded_lookbehind_rejected, error(domain_error(regular_expression, _))) :-
		xpath_regex_engine(atom)::search('(?<=a*)b', ab, _, _, _).

	test(relative_backreferences, deterministic) :-
		xpath_regex_engine(atom)::matches('(a)(b)\\g{-1}\\g{-2}', abba).

	test(forward_backreference_unmatched, deterministic) :-
		xpath_regex_engine(atom)::matches('\\g{1}(a)', a).

	test(find_all_with_options, deterministic(Matches == [match(0, 1, 'A', []), match(2, 1, a, [])])) :-
		xpath_regex_engine(atom)::find_all(a, 'A a', Matches, [case_insensitive(true)]).

	test(find_all_named_with_options, deterministic(Matches == [
		match(0, 1, 'A', [capture(0, 1, 'A')], [item-capture(0, 1, 'A')])
	])) :-
		xpath_regex_engine(atom)::find_all_named('(?<item>a)', 'A', Matches, [case_insensitive(true)]).

	test(split_with_options, deterministic(Parts == ['', '', ''])) :-
		xpath_regex_engine(atom)::split(a, 'Aa', Parts, [case_insensitive(true)]).

	test(replace_with_options, deterministic(Result == xx)) :-
		xpath_regex_engine(atom)::replace(a, 'Aa', x, Result, [case_insensitive(true)]).

	test(invalid_newline_option, error(domain_error(option, _))) :-
		xpath_regex_engine(atom)::matches(a, a, [newline(invalid)]).

	test(invalid_bsr_option, error(domain_error(option, _))) :-
		xpath_regex_engine(atom)::matches(a, a, [bsr(invalid)]).

	test(posix_class_boundaries, deterministic) :-
		xpath_regex_engine(atom)::matches('[[:alnum:]]+', 'a7'),
		xpath_regex_engine(atom)::matches('[[:ascii:]]', 'A'),
		xpath_regex_engine(atom)::matches('[[:blank:]]', ' '),
		xpath_regex_engine(codes)::matches([0'[, 0'[, 0':, 0'c, 0'n, 0't, 0'r, 0'l, 0':, 0'], 0']], [127]),
		xpath_regex_engine(atom)::matches('[[:graph:]]', '!'),
		xpath_regex_engine(atom)::matches('[[:print:]]', ' '),
		xpath_regex_engine(atom)::matches('[[:punct:]]', '!'),
		xpath_regex_engine(atom)::matches('[[:word:]]+', 'a_1'),
		\+ xpath_regex_engine(atom)::matches('[[:graph:]]', ' '),
		\+ xpath_regex_engine(atom)::matches('[[:punct:]]', a).

	test(negated_posix_class, deterministic) :-
		xpath_regex_engine(atom)::matches('[[:^digit:]]+', abc),
		\+ xpath_regex_engine(atom)::matches('[[:^digit:]]', '1').

	test(unknown_posix_class, error(domain_error(regular_expression, _))) :-
		xpath_regex_engine(atom)::matches('[[:unknown:]]', a).

	test(escaped_class_characters, deterministic) :-
		xpath_regex_engine(atom)::matches('[\\]\\-\\\\]+', ']-\\'),
		xpath_regex_engine(atom)::matches('[a\\-c]+', 'a-c').

	test(control_escapes, deterministic) :-
		xpath_regex_engine(codes)::matches([0'\\, 0'r, 0'\\, 0'f, 0'\\, 0'a, 0'\\, 0'e], [13, 12, 7, 27]).

	test(newline_nul, deterministic) :-
		\+ xpath_regex_engine(codes)::matches([0'.], [0], [newline(nul)]),
		xpath_regex_engine(codes)::matches([0'.], [10], [newline(nul)]).

	test(lookbehind_classes_and_anchors, deterministic) :-
		xpath_regex_engine(atom)::search('(?<=\\w)b', ab, 1, 1, []),
		xpath_regex_engine(atom)::search('(?i:(?<=[a-z])b)', 'Ab', 1, 1, []),
		xpath_regex_engine(atom)::search('(?<=^a)b', ab, 1, 1, []).

	test(lookbehind_scoped_dotall, deterministic) :-
		xpath_regex_engine(codes)::search([0'(, 0'?, 0's, 0':, 0'(, 0'?, 0'<, 0'=, 0'., 0'), 0'b, 0')], [10, 0'b], 1, 1, []).

	test(lookbehind_nested_assertions, deterministic) :-
		xpath_regex_engine(atom)::search('(?<=a(?=b))b', ab, 1, 1, []),
		xpath_regex_engine(atom)::search('(?<=a(?<=a))b', ab, 1, 1, []),
		xpath_regex_engine(atom)::search('(?=(?<=a)b)b', ab, 1, 1, []).

	test(lookbehind_possessive_repetition, deterministic(Captures == [capture(1, 2, aa)])) :-
		xpath_regex_engine(atom)::search('(?<=(a{1,2}+))b', aaab, 3, 1, Captures).

	test(lookbehind_empty, deterministic) :-
		xpath_regex_engine(atom)::matches('(?<=)a', a),
		\+ xpath_regex_engine(atom)::matches('(?<!)a', a).

	test(replace_unknown_named_capture, error(existence_error(capture_group, missing))) :-
		xpath_regex_engine(atom)::replace('(a)', a, '$missing', _).

:- end_object.
