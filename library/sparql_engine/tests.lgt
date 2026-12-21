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
		date is 2026-12-21,
		comment is 'Unit tests for the SPARQL algebra.'
	]).

	cover(sparql(_)).
	cover(sparql_algebra(_)).
	cover(sparql_dataset(_, _, _, _)).
	cover(sparql_datasets).
	cover(sparql_expressions(_)).
	cover(sparql_memory_dataset(_, _, _)).
	cover(sparql_parser(_)).
	cover(sparql_results(_)).
	cover(sparql_template_common).
	cover(sparql_update(_)).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2
	]).

	test(select_algebra_all, deterministic(Selected == visible(bgp([])))) :-
		sparql_parser(atom)<<select_algebra(all, false, bgp([]), Selected).

	test(select_algebra_all_distinct, deterministic(Selected == distinct(visible(bgp([]))))) :-
		sparql_parser(atom)<<select_algebra(all, true, bgp([]), Selected).

	test(select_algebra_variables, deterministic(Selected == project([value], bgp([])))) :-
		sparql_parser(atom)<<select_algebra(variables([value]), false, bgp([]), Selected).

	test(select_algebra_variables_distinct, deterministic(Selected == distinct(project([value], bgp([]))))) :-
		sparql_parser(atom)<<select_algebra(variables([value]), true, bgp([]), Selected).

	test(parser_text_representations, deterministic((AtomQuery == CharsQuery, CharsQuery == CodesQuery))) :-
		Text = 'SELECT ?value WHERE { ?subject <http://e/p> ?value }',
		atom_chars(Text, Characters),
		atom_codes(Text, Codes),
		sparql_parser(atom)::parse(Text, AtomQuery),
		sparql_parser(chars)::parse(Characters, CharsQuery),
		sparql_parser(codes)::parse(Codes, CodesQuery).

	test(parser_query_lines, deterministic((AtomQuery == Expected, CharsQuery == Expected, CodesQuery == Expected))) :-
		sparql_parser(atom)::parse('ASK\n{}', Expected),
		sparql_parser(atom)::parse(['ASK', '{}'], AtomQuery),
		sparql_parser(chars)::parse([['A', 'S', 'K'], ['{', '}']], CharsQuery),
		sparql_parser(codes)::parse([[0'A, 0'S, 0'K], [0'{, 0'}]], CodesQuery).

	test(parser_update_lines, deterministic((AtomOperations == Expected, CharsOperations == Expected, CodesOperations == Expected))) :-
		sparql_parser(atom)::parse_update('CLEAR\nDEFAULT', Expected),
		atom_chars('CLEAR', ClearChars),
		atom_chars('DEFAULT', DefaultChars),
		atom_codes('CLEAR', ClearCodes),
		atom_codes('DEFAULT', DefaultCodes),
		sparql_parser(atom)::parse_update(['CLEAR', 'DEFAULT'], AtomOperations),
		sparql_parser(chars)::parse_update([ClearChars, DefaultChars], CharsOperations),
		sparql_parser(codes)::parse_update([ClearCodes, DefaultCodes], CodesOperations).

	test(parser_empty_update_lines, deterministic((AtomOperations == [], CharsOperations == [], CodesOperations == []))) :-
		sparql_parser(atom)::parse_update([], AtomOperations),
		sparql_parser(chars)::parse_update([], CharsOperations),
		sparql_parser(codes)::parse_update([], CodesOperations).

	test(parser_empty_query_lines, fail) :-
		sparql_parser(atom)::parse([], _).

	test(parser_rejects_mixed_atom_lines, fail) :-
		sparql_parser(atom)::parse(['ASK {}', [0' ]], _).

	test(parser_rejects_mixed_chars_lines, fail) :-
		sparql_parser(chars)::parse_update([[], 'CLEAR DEFAULT'], _).

	test(parser_rejects_mixed_codes_lines, fail) :-
		sparql_parser(codes)::parse([[0'A, 0'S, 0'K], 0' , [0'{, 0'}]], _).

	test(parser_rejects_invalid_character_in_line, fail) :-
		sparql_parser(chars)::parse_update([[], [invalid]], _).

	test(parser_rejects_invalid_code_in_line, fail) :-
		sparql_parser(codes)::parse_update([[], [-1]], _).

	test(parser_rejects_partial_lines, fail) :-
		sparql_parser(atom)::parse(['ASK {}'| _], _).

	test(parser_rejects_partial_line, fail) :-
		sparql_parser(codes)::parse_update([[0'#| _]], _).

	test(parser_rejects_unbound_line, fail) :-
		sparql_parser(chars)::parse_update([_, []], _).

	test(parser_result_term_rejects_lines, fail) :-
		sparql_parser(atom)::parse_result_term(['<http://e/s>'], _).

	test(query_lines_preserve_literal_whitespace, deterministic(Result == select([
		[value-literal('first\n\n  last', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store, [
			'SELECT ?value WHERE { # a comment ends here',
			'    BIND("""first',
			'',
			'  last""" AS ?value)',
			'}'
		], Result).

	test(query_lines_external_base, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store, ['ASK {', '    <a> <knows> <a>', '}'], 'http://e/', Result).

	test(query_lines_with_datetime, deterministic(Result == ask(true))) :-
		atom_codes('ASK { # use the supplied offset', Start),
		atom_codes('    FILTER(TZ(NOW()) = "+02:00")', Filter),
		sparql(codes)::query_at(sparql_test_codes_store,
			[Start, Filter, [0'}]], dateTime(2026, 7, 1, 12, 0, 0, 120), Result).

	test(update_and_query_lines_with_datetime, deterministic(Result == ask(true))) :-
		sparql_test_store::clear,
		DateTime = dateTime(2026, 7, 1, 12, 0, 0, 120),
		sparql::update_at(sparql_test_store, [
			'INSERT { <http://e/s> <http://e/p> ?now }',
			'WHERE { BIND(NOW() AS ?now) }'
		], DateTime),
		sparql::query_at(sparql_test_store, [
			'ASK { <s> <p> ?value',
			'    FILTER(?value = NOW()) }'
		], 'http://e/', DateTime, Result).

	test(update_lines_multiple_operations, deterministic(Result == ask(true))) :-
		sparql_test_store::clear,
		sparql::update(sparql_test_store, [
			'PREFIX ex: <http://e/>',
			'INSERT DATA { ex:s ex:p ex:o } \\u003B # next operation',
			'',
			'INSERT { ex:s ex:q ?object }',
			'WHERE { ex:s ex:p ?object }'
		]),
		sparql::query(sparql_test_store, ['ASK { <http://e/s> <http://e/q> <http://e/o> }'], Result).

	test(update_lines_invalid_last_line_leaves_store_unchanged, deterministic) :-
		fixture,
		\+ sparql::update(sparql_test_store, ['CLEAR ALL;', 'INSERT DATA {']),
		sparql_test_store::contains(t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a'))).

	test(chars_update_and_query_lines, deterministic(Result == select([[value-lang_literal([h, i], en)]]))) :-
		sparql_test_chars_store::clear,
		atom_chars('INSERT DATA {', Insert),
		atom_chars('    <http://e/s> <http://e/p> "hi"@en', Triple),
		sparql(chars)::update(sparql_test_chars_store, [[], Insert, Triple, ['}']]),
		atom_chars('SELECT ?value WHERE {', Select),
		atom_chars('    <s> <p> ?value', Pattern),
		sparql(chars)::query(sparql_test_chars_store, [Select, Pattern, ['}'], []], 'http://e/', Result).

	test(codes_update_and_query_lines, deterministic(Result == select([[value-lang_literal([0, 0xE9], en)]]))) :-
		sparql_test_codes_store::clear,
		atom_codes('INSERT DATA {', Insert),
		atom_codes('    <http://e/s> <http://e/p> "\\u0000\\u00E9"@en', Triple),
		sparql(codes)::update(sparql_test_codes_store, [Insert, Triple, [0'}]]),
		atom_codes('SELECT ?value WHERE {', Select),
		atom_codes('    <http://e/s> <http://e/p> ?value', Pattern),
		sparql(codes)::query(sparql_test_codes_store, [[], Select, Pattern, [0'}]], Result).

	test(parser_accepts_lowercase_type_abbreviation, deterministic) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> a <http://e/o> }', _).

	test(parser_rejects_uppercase_type_abbreviation, fail) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> A <http://e/o> }', _).

	test(parser_accepts_escaped_lowercase_type_abbreviation, deterministic) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> \\u0061 <http://e/o> }', _).

	test(parser_rejects_escaped_uppercase_type_abbreviation, fail) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> \\u0041 <http://e/o> }', _).

	test(parser_rejects_uppercase_negated_type_abbreviation, fail) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> !A <http://e/o> }', _).

	test(parser_accepts_whitespace_after_negated_path_operator, deterministic) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> ! <http://e/p> <http://e/o> }', _).

	test(parser_accepts_whitespace_before_negated_path_set, deterministic) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> ! (a | ^<http://e/p>) <http://e/o> }', _).

	test(parser_rejects_grouped_negated_path_member, fail) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> !((<http://e/p>)) <http://e/o> }', _).

	test(parser_rejects_grouped_inverse_negated_path_member, fail) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> !(^(<http://e/p>)) <http://e/o> }', _).

	test(parser_rejects_trailing_negated_path_alternative, fail) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> !(<http://e/p>|) <http://e/o> }', _).

	test(parser_accepts_empty_negated_path_set, deterministic) :-
		sparql_parser(atom)::parse('ASK { <http://e/s> !() <http://e/o> }', _).

	test(parser_accepts_uppercase_prefix_name, deterministic) :-
		sparql_parser(atom)::parse('PREFIX A: <http://e/> ASK { A:s A:p A:o }', _).

	test(parser_text_representations_with_base, deterministic((AtomQuery == CharsQuery, CharsQuery == CodesQuery))) :-
		Text = 'ASK { <subject> <predicate> <object> }',
		atom_chars(Text, Characters),
		atom_codes(Text, Codes),
		Base = 'http://example.org/',
		sparql_parser(atom)::parse(Text, Base, AtomQuery),
		sparql_parser(chars)::parse(Characters, Base, CharsQuery),
		sparql_parser(codes)::parse(Codes, Base, CodesQuery).

	test(parser_update_text_representations, deterministic((AtomOperations == CharsOperations, CharsOperations == CodesOperations))) :-
		Text = 'INSERT DATA { <http://e/s> <http://e/p> <http://e/o> }',
		atom_chars(Text, Characters),
		atom_codes(Text, Codes),
		sparql_parser(atom)::parse_update(Text, AtomOperations),
		sparql_parser(chars)::parse_update(Characters, CharsOperations),
		sparql_parser(codes)::parse_update(Codes, CodesOperations).

	test(parser_codepoint_escapes_in_keywords_and_variables, deterministic(Result == select([
		[x-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'\\u0053ELECT ?\\u0078 WHERE { VALUES ?x { 1 } }', Result).

	test(parser_codepoint_escaped_string_delimiters, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(\\u0022value\\u0022 = "value" && \\u0027other\\u0027 = "other") }', Result).

	test(parser_codepoint_escaped_mixed_string_delimiters, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(\\u0022value" = "value\\u0022) }', Result).

	test(parser_codepoint_escaped_long_string_delimiters, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(\\u0022\\u0022\\u0022first\\nsecond\\u0022\\u0022\\u0022 = "first\\nsecond") }', Result).

	test(parser_codepoint_escaped_quote_within_string, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(STRLEN(\\U00000022a\\u005C\\u0022b\\u0022) = 3) }', Result).

	test(parser_codepoint_newline_in_long_string, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(STRLEN(\\u0022\\u0022\\u0022a\\u000Ab\\u0022\\u0022\\u0022) = 3) }', Result).

	test(parser_rejects_codepoint_newline_in_short_string, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER("a\\u000Ab" = "a") }', _).

	test(parser_rejects_reprocessed_escape_in_string, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER("\\u005Cu0061" = "a") }', _).

	test(parser_rejects_reprocessed_escape_in_iri, fail) :-
		sparql_parser(atom)::parse('ASK { <http://e/\\u005Cu0061> <http://e/p> <http://e/o> }', _).

	test(parser_rejects_reprocessed_escape_in_version, fail) :-
		sparql_parser(atom)::parse('VERSION "1.\\u005Cu0031" ASK {}', _).

	test(parser_codepoint_escapes_are_not_reprocessed, deterministic(Result == ask(true))) :-
		atom_codes('ASK { FILTER(STRLEN("', Prefix),
		atom_codes('u00750041") = 6) }', Suffix),
		append(Prefix, [0'\\, 0'\\, 0'\\| Suffix], Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(parser_codepoint_escapes_text_representations, deterministic((AtomQuery == CharsQuery, CharsQuery == CodesQuery))) :-
		Text = '\\U00000041SK \\u007B \\u007D',
		atom_chars(Text, Characters),
		atom_codes(Text, Codes),
		sparql_parser(atom)::parse(Text, AtomQuery),
		sparql_parser(chars)::parse(Characters, CharsQuery),
		sparql_parser(codes)::parse(Codes, CodesQuery).

	test(parser_unicode_escape_in_variable, deterministic(Result == select([[Name-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]])), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes(Name, [0xE9]),
		sparql::query(sparql_test_store,
			'SELECT ?\\u00E9 WHERE { VALUES ?\\u00E9 { 1 } }', Result).

	test(parser_rejects_escape_invalid_in_variable, fail) :-
		sparql_parser(atom)::parse('SELECT ?value\\u0020suffix WHERE {}', _).

	test(version_12_rejects_codepoint_escape_in_keyword, fail) :-
		sparql_parser(atom)::parse('VERSION "1.2" \\u0041SK {}', _).

	test(version_12_rejects_codepoint_escape_in_variable, fail) :-
		sparql_parser(atom)::parse('VERSION "1.2" SELECT ?\\u0078 WHERE {}', _).

	test(version_12_rejects_codepoint_escape_in_local_name, fail) :-
		sparql_parser(atom)::parse('VERSION "1.2" PREFIX ex: <http://e/> ASK { ex:a\\u0062 ex:p ex:o }', _).

	test(version_12_retains_literal_codepoint_escape, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, 'VERSION "1.2" ASK { FILTER("\\u0061" = "a") }', Result).

	test(version_12_literal_escape_is_not_preprocessed, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" ASK { FILTER(STRLEN("\\u005Cu0061") = 6) }', Result).

	test(version_12_escape_in_version_string, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, 'VERSION "1.\\u0032" ASK {}', Result).

	test(version_12_escaped_iri_before_version, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'BASE <http://e/\\u0061/> VERSION "1.2" ASK { FILTER(IRI("b") = <http://e/a/b>) }', Result).

	test(parser_codepoint_escapes_in_prefix_and_punctuation, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex\\u003A <http://e/> ASK \\u007B ex\\u003Aa ex:knows ex:a \\u007D', Result).

	test(parser_codepoint_escape_in_comment_ends_comment, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, '# ignored " text \\u000A ASK {}', Result).

	test(parser_codepoint_escape_after_backslash_in_comment, deterministic(Result == ask(true))) :-
		atom_codes('# ignored ', Prefix),
		atom_codes('u000A ASK {}', Suffix),
		append(Prefix, [0'\\, 0'\\| Suffix], Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(parser_invalid_codepoint_escape_in_comment, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, '# ignored \\u00Q0\nASK {}', Result).

	test(parser_preserves_literal_backslash_escape, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, 'VERSION "1.2" ASK { FILTER(STRLEN("\\\\u0041") = 6) }', Result).

	test(parser_codepoint_escape_after_long_string, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER("""a # b""" = "a # b" && \\u0074rue) }', Result).

	test(parser_codepoint_escape_after_iri_fragment, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/#> ASK { FILTER(STR(ex:a) = "http://e/#a" && \\u0074rue) }', Result).

	test(parser_preserves_escaped_local_hash, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/a#b'), iri('http://e/p'), iri('http://e/o'))),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a\\#b ex:p ex:o FILT\\u0045R(true) }', Result).

	test(parser_codepoint_escapes_in_update, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'INSERT\\u0020DATA { <http://e/escaped> <http://e/p> <http://e/o> }'),
		sparql_test_store::contains(t(iri('http://e/escaped'), iri('http://e/p'), iri('http://e/o'))).

	test(update_codepoint_escapes_then_version_12, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'VERSION "1.1" INSERT DATA { <http://e/first> <http://e/p> \\u0022one\\u0022 } \\u003B VERSION "1.2" INSERT DATA { <http://e/second> <http://e/p> "two" }'),
		sparql_test_store::contains(t(iri('http://e/first'), iri('http://e/p'), literal(one, 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_store::contains(t(iri('http://e/second'), iri('http://e/p'), literal(two, 'http://www.w3.org/2001/XMLSchema#string'))).

	test(update_escaped_semicolon_inside_literal_and_between_operations, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'VERSION "1.1" INSERT DATA { <http://e/first> <http://e/p> \\u0022a\\u003Bb\\u0022; <http://e/q> "value" } \\u003B VERSION "1.2" CREATE GRAPH <http://e/new>'),
		sparql_test_store::contains(t(iri('http://e/first'), iri('http://e/p'), literal('a;b', 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_store::contains(t(iri('http://e/first'), iri('http://e/q'), literal(value, 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_store::has_graph(iri('http://e/new')).

	test(update_version_12_then_codepoint_escapes, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'VERSION "1.2" INSERT DATA { <http://e/first> <http://e/p> "one" }; VERSION "1.1" \\u0049NSERT DATA { <http://e/second> <http://e/p> \\u0022two\\u0022 }'),
		sparql_test_store::contains(t(iri('http://e/first'), iri('http://e/p'), literal(one, 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_store::contains(t(iri('http://e/second'), iri('http://e/p'), literal(two, 'http://www.w3.org/2001/XMLSchema#string'))).

	test(update_version_12_rejects_later_escaped_keyword, fail) :-
		sparql_parser(atom)::parse_update(
			'VERSION "1.1" CREATE GRAPH <http://e/first>; VERSION "1.2" \\u0043REATE GRAPH <http://e/second>', _).

	test(update_version_12_inherited_by_later_operation, fail) :-
		sparql_parser(atom)::parse_update(
			'VERSION "1.2" CREATE GRAPH <http://e/first>; \\u0043REATE GRAPH <http://e/second>', _).

	test(update_version_changes_preserve_prefixes, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'VERSION "1.1" PREFIX ex: <http://e/> INSERT DATA { ex:first ex:p \\u0022one\\u0022 }; VERSION "1.2" INSERT DATA { ex:second ex:p "two" }; VERSION "1.1" INSERT DATA { ex:third ex:p \\u0022three\\u0022 }'),
		sparql_test_store::contains(t(iri('http://e/first'), iri('http://e/p'), literal(one, 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_store::contains(t(iri('http://e/second'), iri('http://e/p'), literal(two, 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_store::contains(t(iri('http://e/third'), iri('http://e/p'), literal(three, 'http://www.w3.org/2001/XMLSchema#string'))).

	test(update_version_12_escaped_base_before_declaration, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'VERSION "1.1" CREATE GRAPH <http://e/first>; BASE <http://e/\\u0061/> VERSION "1.2" INSERT DATA { <s> <p> "value" }'),
		sparql_test_store::contains(t(iri('http://e/a/s'), iri('http://e/a/p'), literal(value, 'http://www.w3.org/2001/XMLSchema#string'))).

	test(update_codepoint_escapes_with_unicode_and_version_change, deterministic) :-
		sparql_test_codes_store::clear,
		atom_codes('VERSION "1.1" INSERT DATA { <http://e/first> <http://e/p> "\\u00E9" }; VERSION "1.2" INSERT DATA { <http://e/second> <http://e/p> "value" }', Update),
		sparql(codes)::update(sparql_test_codes_store, Update),
		sparql_test_codes_store::contains(t(iri('http://e/first'), iri('http://e/p'), literal([0xE9], 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_codes_store::contains(t(iri('http://e/second'), iri('http://e/p'), literal([0'v, 0'a, 0'l, 0'u, 0'e], 'http://www.w3.org/2001/XMLSchema#string'))).

	test(parser_result_term_text_representations, deterministic((AtomTerm == lang_literal(value, en), CharsTerm == lang_literal([v, a, l, u, e], en), CodesTerm == lang_literal([0'v, 0'a, 0'l, 0'u, 0'e], en)))) :-
		Text = '"value"@en',
		atom_chars(Text, Characters),
		atom_codes(Text, Codes),
		sparql_parser(atom)::parse_result_term(Text, AtomTerm),
		sparql_parser(chars)::parse_result_term(Characters, CharsTerm),
		sparql_parser(codes)::parse_result_term(Codes, CodesTerm).

	test(parser_codes_literal_null, deterministic(Term == lang_literal([0, 0xE9], en))) :-
		atom_codes('"\\u0000\\u00E9"@en', Codes),
		sparql_parser(codes)::parse_result_term(Codes, Term).

	test(parser_codes_numeric_literal, deterministic(Term == literal([0'4, 0'2], 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		atom_codes('42', Codes),
		sparql_parser(codes)::parse_result_term(Codes, Term).

	test(parser_chars_boolean_literal, deterministic(Term == literal([t, r, u, e], 'http://www.w3.org/2001/XMLSchema#boolean'))) :-
		atom_chars(true, Characters),
		sparql_parser(chars)::parse_result_term(Characters, Term).

	test(parser_rejects_missing_unary_argument, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(STR()) }', _).

	test(parser_rejects_extra_unary_argument, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(ISIRI(1, 2)) }', _).

	test(parser_rejects_argument_to_nullary_function, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(RAND(1)) }', _).

	test(parser_rejects_extra_bnode_argument, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(BNODE("a", "b")) }', _).

	test(parser_rejects_missing_binary_argument, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(CONTAINS("a")) }', _).

	test(parser_rejects_extra_binary_argument, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(STRLANG("a", "en", "extra")) }', _).

	test(parser_rejects_missing_if_argument, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(IF(true, 1)) }', _).

	test(parser_rejects_missing_substr_argument, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(SUBSTR("text")) }', _).

	test(parser_rejects_extra_replace_argument, fail) :-
		sparql_parser(atom)::parse('ASK { FILTER(REPLACE("a", "a", "b", "i", "extra")) }', _).

	test(parser_rejects_missing_triple_argument, fail) :-
		sparql_parser(atom)::parse('VERSION "1.2" ASK { FILTER(isTRIPLE(TRIPLE(<http://e/s>, <http://e/p>))) }', _).

	test(parser_accepts_variadic_and_optional_arguments, deterministic) :-
		sparql_parser(atom)::parse('SELECT (CONCAT() AS ?empty) (COALESCE(1, 2, 3) AS ?value) (BNODE() AS ?blank) (SUBSTR("abc", 1, 2) AS ?substring) (REPLACE("a", "a", "b", "i") AS ?replacement) WHERE {}', _).

	test(parser_accepts_extension_function_arguments, deterministic) :-
		sparql_parser(atom)::parse('SELECT (<http://example.org/function>(1, 2, 3, 4) AS ?value) WHERE {}', _).

	test(parser_accepts_distinct_extension_function_arguments, deterministic) :-
		sparql_parser(atom)::parse('SELECT (<http://example.org/function>(DISTINCT 1, 2) AS ?value) WHERE {}', Query),
		once(term::subterm(function(cast('http://example.org/function'), distinct([
			literal('1', 'http://www.w3.org/2001/XMLSchema#integer'),
			literal('2', 'http://www.w3.org/2001/XMLSchema#integer')
		])), Query)).

	test(parser_rejects_empty_distinct_extension_arguments, fail) :-
		sparql_parser(atom)::parse('SELECT (<http://example.org/function>(DISTINCT) AS ?value) WHERE {}', _).

	test(distinct_extension_function_without_implementation_is_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store, 'SELECT (<http://example.org/function>(DISTINCT 1) AS ?value) WHERE {}', Result).

	test(parser_rejects_typed_group_concat_separator, fail) :-
		sparql_parser(atom)::parse('SELECT (GROUP_CONCAT(?value; SEPARATOR="x"^^<http://www.w3.org/2001/XMLSchema#string>) AS ?result) WHERE { VALUES ?value { "a" } }', _).

	test(parser_rejects_language_group_concat_separator, fail) :-
		sparql_parser(atom)::parse('SELECT (GROUP_CONCAT(?value; SEPARATOR="x"@en) AS ?result) WHERE { VALUES ?value { "a" } }', _).

	test(parser_accepts_long_group_concat_separator, deterministic) :-
		sparql_parser(atom)::parse('SELECT (GROUP_CONCAT(?value; SEPARATOR="""x""") AS ?result) WHERE { VALUES ?value { "a" } }', _).

	test(codes_group_concat_null_separator, deterministic) :-
		atom_codes('SELECT (GROUP_CONCAT(?value; SEPARATOR="\\u0000") AS ?result) WHERE { VALUES ?value { "a" "b" } }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, select([[result-literal(Text, 'http://www.w3.org/2001/XMLSchema#string')]])),
		memberchk(Text, [[0'a, 0, 0'b], [0'b, 0, 0'a]]).

	test(codes_expression_strlen_null_unicode, deterministic(Value == literal([0'2], 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		String = literal([0, 0xE9], 'http://www.w3.org/2001/XMLSchema#string'),
		sparql_expressions(codes)::value(term(function(strlen, [String])), [], Value).

	test(codes_expression_concat_null_unicode, deterministic(Value == literal([0, 0xE9], 'http://www.w3.org/2001/XMLSchema#string'))) :-
		First = literal([0], 'http://www.w3.org/2001/XMLSchema#string'),
		Second = literal([0xE9], 'http://www.w3.org/2001/XMLSchema#string'),
		sparql_expressions(codes)::value(term(function(concat, [First, Second])), [], Value).

	test(codes_expression_boolean, deterministic(Value == literal([0't, 0'r, 0'u, 0'e], 'http://www.w3.org/2001/XMLSchema#boolean'))) :-
		sparql_expressions(codes)::value(boolean_expression(boolean(true)), [], Value).

	test(codes_expression_numeric_add, deterministic(Value == literal([0'4, 0'2], 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		First = literal([0'4, 0'0], 'http://www.w3.org/2001/XMLSchema#integer'),
		Second = literal([0'2], 'http://www.w3.org/2001/XMLSchema#integer'),
		sparql_expressions(codes)::value(term(operation(add, First, Second)), [], Value).

	test(codes_query_null_unicode_functions, deterministic(Result == ask(true))) :-
		atom_codes('ASK { FILTER(STRLEN("\\u0000\\u00E9") = 2 && CONTAINS("\\u0000\\u00E9", "\\u00E9")) }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_unicode_replace, deterministic(Result == ask(true))) :-
		atom_codes('ASK { FILTER(REPLACE("\\u65E5\\u672C\\u8A9E", "[^a-z0-9]", "-") = "---") }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_unicode_variable, deterministic(Result == select([[Name-literal([0'4, 0'2], 'http://www.w3.org/2001/XMLSchema#integer')]]))) :-
		atom_codes('SELECT ?', Prefix),
		atom_codes(' WHERE { VALUES ?', Middle),
		atom_codes(' { 42 } }', Suffix),
		list::append(Prefix, [0x732B| Middle], First),
		list::append(First, [0x732B| Suffix], UnicodeQuery),
		rdf_text(codes)::to_native_codes(UnicodeQuery, Query),
		rdf_text(codes)::to_native_codes([0x732B], NativeName),
		atom_codes(Name, NativeName),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(variable_subtraction_without_whitespace, deterministic(Result == select([[difference-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]]))) :-
		sparql::query(sparql_test_store, 'SELECT (?left-?right AS ?difference) WHERE { VALUES (?left ?right) { (4 2) } }', Result).

	test(codes_query_store_literal, deterministic(Result == select([[value-lang_literal([0, 0xE9], en)]]))) :-
		sparql_test_codes_store::clear,
		sparql_test_codes_store::add(t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en))),
		atom_codes('SELECT ?value WHERE { <http://e/s> <http://e/p> ?value FILTER(STRLEN(?value) = 2) }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_relative_unicode_iri, deterministic(Result == select([[value-iri(IRI)]]))) :-
		atom_codes('SELECT ?value WHERE { VALUES ?value { <../\\U0001F47E> } }', Query),
		IRICodes = [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0x1F47E],
		rdf_text(codes)::to_native_codes(IRICodes, NativeIRICodes),
		atom_codes(IRI, NativeIRICodes),
		sparql(codes)::query(sparql_test_codes_store, Query, 'http://e/base/', Result).

	test(codes_query_iri_string_unicode_roundtrip, deterministic(Result == select([[value-literal(Expected, 'http://www.w3.org/2001/XMLSchema#string')]]))) :-
		atom_codes('SELECT (STR(IRI("http://e/\\U0001F47E")) AS ?value) WHERE {}', Query),
		Expected = [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0x1F47E],
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_serialize_unicode_iri, deterministic) :-
		IRICodes = [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0x1F47E],
		rdf_text(codes)::to_native_codes(IRICodes, NativeIRICodes),
		atom_codes(IRI, NativeIRICodes),
		Result = select([value], [[value-iri(IRI)]]),
		forall(
			member(Format, [json, xml, csv, tsv]),
			(	sparql_results(codes)::serialize(Format, Result, Serialized),
				member(0x1F47E, Serialized)
			)
		).

	test(codes_serialize_unicode_variable, deterministic) :-
		rdf_text(codes)::to_native_codes([0x732B], NativeName),
		atom_codes(Name, NativeName),
		Result = select([Name], [[Name-literal([0'1], 'http://www.w3.org/2001/XMLSchema#integer')]]),
		forall(
			member(Format, [json, xml, csv, tsv]),
			(	sparql_results(codes)::serialize(Format, Result, Serialized),
				member(0x732B, Serialized)
			)
		).

	test(codes_query_numeric_aggregate, deterministic(Result == select([[total-literal([0'4, 0'2], 'http://www.w3.org/2001/XMLSchema#integer')]]))) :-
		atom_codes('SELECT (SUM(?value) AS ?total) WHERE { VALUES ?value { 40 2 } }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_repeating_decimal_division, deterministic(Result == ask(true))) :-
		atom_codes('ASK { BIND(4 / 3 AS ?value) FILTER(?value > 1 && ?value < 2) }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_group_concat_null, deterministic(Result == select([[joined-literal([0'a, 0',, 0], 'http://www.w3.org/2001/XMLSchema#string')]]))) :-
		atom_codes('SELECT (GROUP_CONCAT(?value; SEPARATOR=",") AS ?joined) WHERE { VALUES ?value { "a" "\\u0000" } }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_regex_null, deterministic(Result == ask(true))) :-
		atom_codes('ASK { FILTER(REGEX("\\u0000\\u00E9", "\\u00E9$")) }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_language_and_casts, deterministic(Result == ask(true))) :-
		atom_codes('PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { FILTER(LANG(STRLANG("hello", "en")) = "en" && xsd:integer("42") = 42 && STRLEN(STR(xsd:integer("42"))) = 2) }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_derived_integer_cast, deterministic(Result == ask(true))) :-
		atom_codes('PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { FILTER(xsd:byte("-128") + 1 = -127 && COALESCE(xsd:byte(128), 7) = 7) }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(codes_query_now_stable, deterministic(Result == ask(true))) :-
		atom_codes('ASK { BIND(NOW() AS ?first) BIND(NOW() AS ?second) FILTER(?first = ?second) }', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(chars_query_aggregate, deterministic(Result == select([[total-literal(['4', '2'], 'http://www.w3.org/2001/XMLSchema#integer')]]))) :-
		atom_chars('SELECT (SUM(?value) AS ?total) WHERE { VALUES ?value { 40 2 } }', Query),
		sparql(chars)::query(sparql_test_chars_store, Query, Result).

	test(chars_update_and_query, deterministic(Result == select([[value-lang_literal([h, e, l, l, o], en)]]))) :-
		sparql_test_chars_store::clear,
		atom_chars('INSERT DATA { <http://e/s> <http://e/p> "hello"@en }', Update),
		sparql(chars)::update(sparql_test_chars_store, Update),
		atom_chars('SELECT ?value WHERE { <http://e/s> <http://e/p> ?value }', Query),
		sparql(chars)::query(sparql_test_chars_store, Query, Result).

	test(codes_update_insert_data, deterministic) :-
		sparql_test_codes_store::clear,
		atom_codes('INSERT DATA { <http://e/s> <http://e/p> "\\u0000\\u00E9"@en }', Update),
		sparql(codes)::update(sparql_test_codes_store, Update),
		sparql_test_codes_store::match(t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en))).

	test(codes_update_insert_where, deterministic) :-
		sparql_test_codes_store::clear,
		sparql_test_codes_store::add(t(iri('http://e/s'), iri('http://e/p'), literal([0], 'http://www.w3.org/2001/XMLSchema#string'))),
		atom_codes('INSERT { ?subject <http://e/q> ?value } WHERE { ?subject <http://e/p> ?value FILTER(STRLEN(?value) = 1) }', Update),
		sparql(codes)::update(sparql_test_codes_store, Update),
		sparql_test_codes_store::match(t(iri('http://e/s'), iri('http://e/q'), literal([0], 'http://www.w3.org/2001/XMLSchema#string'))).

	test(parser_codes_rejects_non_codes, fail) :-
		sparql_parser(codes)::parse([not_a_code], _).

	test(parser_chars_rejects_non_characters, fail) :-
		sparql_parser(chars)::parse([not_a_character], _).

	test(parser_rejects_invalid_representation, error(domain_error(text_representation, invalid))) :-
		sparql_parser(invalid)::parse('ASK {}', _).

	test(parser_rejects_unbound_representation, error(instantiation_error)) :-
		sparql_parser(_)::parse('ASK {}', _).

	test(algebra_rejects_invalid_representation, error(domain_error(text_representation, invalid))) :-
		sparql_algebra(invalid)::with_current_datetime(bgp([]), dateTime(2026, 1, 1, 0, 0, 0, 0), _).

	test(results_reject_invalid_representation, error(domain_error(text_representation, invalid))) :-
		sparql_results(invalid)::serialize(json, ask(true), _).

	test(empty_basic_graph_pattern, deterministic(Solutions == [[]])) :-
		sparql_algebra::evaluate(sparql_test_store, bgp([]), Solutions).

	test(repeated_variable, deterministic) :-
		fixture,
		sparql_algebra::evaluate(sparql_test_store,
			bgp([t(var(subject), iri('http://e/knows'), var(subject))]), Solutions),
		length(Solutions, 2),
		memberchk([subject-iri('http://e/a')], Solutions),
		memberchk([subject-iri('http://e/b')], Solutions).

	test(blank_node_pattern_repeated_label, deterministic(Result == select([
		[name-literal(bob, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?name WHERE { _:item ex:knows _:item . _:item ex:name ?name }', Result).

	test(blank_node_label_across_filter_in_same_pattern, deterministic(Result == select([
		[name-literal(bob, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?name WHERE { _:item ex:knows ?friend FILTER(BOUND(?friend)) _:item ex:name ?name }', Result).

	test(blank_node_patterns_hidden_from_select_all, deterministic(Result == select([[], []]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT * WHERE { _:item ex:knows _:item }', Result).

	test(blank_node_patterns_projected_before_distinct, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT DISTINCT * WHERE { _:item ex:knows _:item }', Result).

	test(anonymous_blank_patterns_are_independent, deterministic(Result == select([[], []]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT * WHERE { [] ex:knows [ ] }', Result).

	test(anonymous_construct_nodes_are_distinct, deterministic) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> CONSTRUCT { [] ex:p ex:a . [] ex:q ex:a } WHERE {}', construct(Triples)),
		memberchk(t(bnode(First), iri('http://e/p'), iri('http://e/a')), Triples),
		memberchk(t(bnode(Second), iri('http://e/q'), iri('http://e/a')), Triples),
		First \== Second.

	test(blank_property_list_in_subject, deterministic(Result == select([[friend-iri('http://e/b')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?friend WHERE { [ ex:name "bob" ] ex:knows ?friend }', Result).

	test(blank_property_list_in_object, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:b ex:knows [ ex:knows ex:b ] }', Result).

	test(blank_property_list_standalone, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { [ ex:name "bob" ] }', Result).

	test(collection_pattern, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add_all([
			t(bnode(first), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), iri('http://e/a')),
			t(bnode(first), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), bnode(second)),
			t(bnode(second), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), iri('http://e/b')),
			t(bnode(second), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')),
			t(iri('http://e/a'), iri('http://e/list'), bnode(first))
		]),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a ex:list (ex:a ex:b) }', Result).

	test(empty_collection_pattern, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/a'), iri('http://e/list'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'))),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a ex:list () }', Result).

	test(blank_node_label_cannot_span_basic_graph_patterns, fail) :-
		sparql_parser(atom)::parse(
			'PREFIX ex: <http://e/> SELECT * WHERE { _:item ex:knows ?value OPTIONAL { _:item ex:name ?name } }', _).

	test(blank_node_label_rejected_in_values, fail) :-
		sparql_parser(atom)::parse('SELECT * WHERE { VALUES ?value { _:item } }', _).

	test(construct_blank_nodes_fresh_per_solution, deterministic) :-
		fixture,
		sparql_test_store::add_graph(bnode(sparql0)),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> CONSTRUCT { _:item ex:linked ?subject . _:item ex:self _:item } WHERE { ?subject ex:knows ?subject }',
			construct(Triples)),
		length(Triples, 4),
		memberchk(t(bnode(First), iri('http://e/linked'), iri('http://e/a')), Triples),
		memberchk(t(bnode(Second), iri('http://e/linked'), iri('http://e/b')), Triples),
		First \== Second,
		First \== sparql0,
		Second \== sparql0,
		memberchk(t(bnode(First), iri('http://e/self'), bnode(First)), Triples),
		memberchk(t(bnode(Second), iri('http://e/self'), bnode(Second)), Triples).

	test(join_shared_variable, deterministic(Solutions == [[subject-iri('http://e/b')]])) :-
		fixture,
		Algebra = project([subject], join(
			bgp([t(var(subject), iri('http://e/knows'), var(friend))]),
			bgp([t(var(friend), iri('http://e/name'), literal(bob, 'http://www.w3.org/2001/XMLSchema#string'))])
		)),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(union_preserves_duplicates, deterministic(Solutions == [[], []])) :-
		sparql_algebra::evaluate(sparql_test_store, union(bgp([]), bgp([])), Solutions).

	test(distinct_removes_duplicates, deterministic(Solutions == [[]])) :-
		sparql_algebra::evaluate(sparql_test_store, distinct(union(bgp([]), bgp([]))), Solutions).

	test(distinct_preserves_different_bound_variables, deterministic(Result == select([
		[left-iri('http://e/a')], [right-iri('http://e/a')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT DISTINCT ?left ?right WHERE { VALUES (?left ?right) { (<http://e/a> UNDEF) (UNDEF <http://e/a>) (<http://e/a> UNDEF) } }', Result).

	test(distinct_ignores_binding_order, deterministic(Solutions == [[second-iri(b), first-iri(a)]])) :-
		Rows = [[second-iri(b), first-iri(a)], [first-iri(a), second-iri(b)]],
		sparql_algebra::evaluate(sparql_test_store, distinct(table(Rows)), Solutions).

	test(count_distinct_preserves_different_bound_variables, deterministic(Result == select([
		[count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT (COUNT(DISTINCT *) AS ?count) WHERE { VALUES (?left ?right) { (1 UNDEF) (UNDEF 1) (1 UNDEF) } }', Result).

	test(group_by_preserves_different_bound_variables, deterministic(Result == select([
		[count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT (COUNT(*) AS ?count) WHERE { VALUES (?left ?right) { (1 UNDEF) (UNDEF 1) (1 UNDEF) } } GROUP BY ?left ?right ORDER BY ?count', Result).

	test(optional_preserves_unmatched, deterministic(Solutions == [[subject-iri('http://e/a')]])) :-
		fixture,
		Algebra = left_join(
			bgp([t(var(subject), iri('http://e/knows'), iri('http://e/a'))]),
			bgp([t(var(subject), iri('http://e/name'), var(name))])
		),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(minus_disjoint_variables, deterministic(Solutions == [[]])) :-
		fixture,
		Algebra = minus(bgp([]), bgp([t(var(subject), iri('http://e/name'), var(name))])),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(slice_preserves_order, deterministic(Solutions == [[], []])) :-
		Algebra = slice(1, 2, union(bgp([]), union(bgp([]), bgp([])))),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(order_by_expression, deterministic(Result == select([
		[value-literal('3', 'http://www.w3.org/2001/XMLSchema#integer')],
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 1 3 2 } } ORDER BY ASC(-?value)', Result).

	test(order_by_numeric_values_among_strings, deterministic(Numbers == ['2', '10'])) :-
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 10 "15" 2 } } ORDER BY ?value', select(Solutions)),
		findall(Number, member([value-literal(Number, 'http://www.w3.org/2001/XMLSchema#integer')], Solutions), Numbers).

	test(order_by_numeric_values_among_strings_descending, deterministic(Numbers == ['10', '2'])) :-
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 2 "15" 10 } } ORDER BY DESC(?value)', select(Solutions)),
		findall(Number, member([value-literal(Number, 'http://www.w3.org/2001/XMLSchema#integer')], Solutions), Numbers).

	test(order_by_numeric_values_among_unknown_literals, deterministic(Numbers == ['2', '10'])) :-
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 10 "15"^^<http://e/unknown> 2 } } ORDER BY ?value', select(Solutions)),
		findall(Number, member([value-literal(Number, 'http://www.w3.org/2001/XMLSchema#integer')], Solutions), Numbers).

	test(order_by_numeric_values_among_strings_codes, deterministic(Numbers == [[0'2], [0'1, 0'0]])) :-
		atom_codes('SELECT ?value WHERE { VALUES ?value { 10 "15" 2 } } ORDER BY ?value', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, select(Solutions)),
		findall(Number, member([value-literal(Number, 'http://www.w3.org/2001/XMLSchema#integer')], Solutions), Numbers).

	test(order_by_correlated_exists, deterministic(Result == select([
		[subject-iri('http://e/b')],
		[subject-iri('http://e/a')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:knows ?subject } ORDER BY DESC(EXISTS { ?subject ex:name ?name })', Result).

	test(order_by_expression_evaluated_once_per_solution, deterministic(Matches == 4)) :-
		sparql_test_store::clear,
		sparql_test_store::add_all([
			t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/b'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/c'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/d'), iri('http://e/p'), iri('http://e/o'))
		]),
		sparql_counting_store::reset,
		sparql::query(sparql_counting_store,
			'SELECT ?subject WHERE { VALUES ?subject { <http://e/a> <http://e/b> <http://e/c> <http://e/d> } } ORDER BY (EXISTS { ?subject <http://e/p> ?object })', _),
		sparql_counting_store::matches(Matches).

	test(order_by_multiple_conditions_and_unbound_values, deterministic(Result == select([
		[label-literal(a, 'http://www.w3.org/2001/XMLSchema#string')],
		[label-literal(c, 'http://www.w3.org/2001/XMLSchema#string')],
		[label-literal(b, 'http://www.w3.org/2001/XMLSchema#string')],
		[label-literal(d, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?label WHERE { VALUES (?label ?rank) { ("b" UNDEF) ("c" 1) ("a" 1) ("d" UNDEF) } } ORDER BY DESC(?rank) ASC(?label)', Result).

	test(order_by_bnode_function_has_solution_scope, deterministic(Result == select([
		[rank-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[rank-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?rank WHERE { VALUES ?rank { 1 2 } } ORDER BY (IF(?rank = 1, BNODE("key"), ?missing))', Result).

	test(order_boolean_by_value, deterministic(Result == select([
		[value-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')],
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#boolean')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { "1"^^<http://www.w3.org/2001/XMLSchema#boolean> false } } ORDER BY ?value', Result).

	test(order_datetime_by_value, deterministic(Result == select([
		[value-literal('2020-01-01T00:00:00+02:00', 'http://www.w3.org/2001/XMLSchema#dateTime')],
		[value-literal('2019-12-31T23:00:00Z', 'http://www.w3.org/2001/XMLSchema#dateTime')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { "2019-12-31T23:00:00Z"^^<http://www.w3.org/2001/XMLSchema#dateTime> "2020-01-01T00:00:00+02:00"^^<http://www.w3.org/2001/XMLSchema#dateTime> } } ORDER BY ?value', Result).

	test(filter_error_is_discarded, deterministic(Solutions == [])) :-
		Algebra = filter(regex(var(missing), literal(a, 'http://www.w3.org/2001/XMLSchema#string'),
			literal('', 'http://www.w3.org/2001/XMLSchema#string')), bgp([])),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(filter_or_masks_error, deterministic(Solutions == [[]])) :-
		Algebra = filter(or(boolean(true), same_term(var(missing), iri('http://e/a'))), bgp([])),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(filter_and_masks_error, deterministic(Solutions == [])) :-
		Algebra = filter(and(boolean(false), same_term(var(missing), iri('http://e/a'))), bgp([])),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(optional_filter_sees_left_bindings, deterministic(Solutions == [[subject-iri('http://e/a')]])) :-
		fixture,
		Algebra = left_join(
			bgp([t(var(subject), iri('http://e/knows'), iri('http://e/a'))]),
			bgp([]),
			bound(subject)
		),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(regex_filter, deterministic(Solutions == [[name-literal(bob, 'http://www.w3.org/2001/XMLSchema#string')]])) :-
		fixture,
		Algebra = project([name], filter(
			regex(var(name), literal('^B', 'http://www.w3.org/2001/XMLSchema#string'),
				literal(i, 'http://www.w3.org/2001/XMLSchema#string')),
			bgp([t(var(subject), iri('http://e/name'), var(name))])
		)),
		sparql_algebra::evaluate(sparql_test_store, Algebra, Solutions).

	test(numeric_value_equality, deterministic(Truth == true)) :-
		sparql_expressions::test(equal(
			literal('01', 'http://www.w3.org/2001/XMLSchema#integer'),
			literal('1.0', 'http://www.w3.org/2001/XMLSchema#decimal')
		), [], Truth).

	test(numeric_nan_equality, deterministic(Truth == false)) :-
		sparql_expressions::test(equal(
			literal('NaN', 'http://www.w3.org/2001/XMLSchema#double'),
			literal('NaN', 'http://www.w3.org/2001/XMLSchema#double')
		), [], Truth).

	test(ill_typed_numeric_equality, deterministic(Truth == error)) :-
		sparql_expressions::test(equal(
			literal(invalid, 'http://www.w3.org/2001/XMLSchema#integer'),
			literal(other, 'http://www.w3.org/2001/XMLSchema#integer')
		), [], Truth).

	test(select_query, deterministic(Result == select([[subject-iri('http://e/b')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:name "bob" }', Result).

	test(trailing_values_before_projection_and_slice, deterministic(Result == select([
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE {} ORDER BY ?value LIMIT 1 OFFSET 1 VALUES ?value { 1 2 3 }', Result).

	test(trailing_values_after_aggregation, deterministic(Result == select([
		[count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (COUNT(*) AS ?count) ?value WHERE {} VALUES ?value { 1 2 }', Result).

	test(ask_query_true, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { <http://e/a> <http://e/knows> <http://e/a> }', Result).

	test(ask_having_aggregate_empty_group, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { VALUES ?value {} } HAVING (COUNT(*) = 0)', Result).

	test(ask_query_false, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { <http://e/a> <http://e/name> "bob" }', Result).

	test(predicate_and_object_lists, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/b'), iri('http://e/knows'), iri('http://e/a'))),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:b ex:knows ex:a, ex:b ; ex:name "bob" ; }', Result).

	test(construct_query, deterministic(Result == construct([
		t(iri('http://e/a'), iri('http://e/related'), iri('http://e/a')),
		t(iri('http://e/b'), iri('http://e/related'), iri('http://e/b'))
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> CONSTRUCT { ?subject ex:related ?object } WHERE { ?subject ex:knows ?object }', Result).

	test(construct_unbound_variable, deterministic(Result == construct([]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> CONSTRUCT { ?subject ex:related ?missing } WHERE { ?subject ex:knows ?object }', Result).

	test(construct_where_shortcut, deterministic) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> CONSTRUCT WHERE { ?subject ex:knows ?subject }', construct(Triples)),
		length(Triples, 2),
		memberchk(t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a')), Triples),
		memberchk(t(iri('http://e/b'), iri('http://e/knows'), iri('http://e/b')), Triples).

	test(construct_template_rejects_property_path, fail) :-
		sparql_parser(atom)::parse('CONSTRUCT { ?s <http://e/p>+ ?o } WHERE { ?s <http://e/p> ?o }', _).

	test(describe_explicit, deterministic(Result == describe([
		t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a'))
	]))) :-
		fixture,
		sparql::query(sparql_test_store, 'DESCRIBE <http://e/a>', Result).

	test(describe_variable, deterministic(Result == describe([
		t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a'))
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> DESCRIBE ?subject WHERE { ?subject ex:knows ex:a }', Result).

	test(describe_star_ignores_blank_node_pattern_bindings, deterministic(Result == describe([]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> DESCRIBE * WHERE { _:hidden ex:knows ex:a }', Result).

	test(describe_star_uses_only_query_variables, deterministic(Result == describe([
		t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a'))
	]))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/b'), iri('http://e/knows'), iri('http://e/a'))),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> DESCRIBE * WHERE { VALUES ?object { ex:a } _:hidden ex:knows ?object }', Result).

	test(named_graph_pattern, deterministic(Result == select([[subject-iri('http://e/c')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { GRAPH ex:graph { ?subject ex:knows ex:a } }', Result).

	test(named_graph_variable, deterministic(Result == select([[graph-iri('http://e/graph')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?graph WHERE { GRAPH ?graph { ex:c ex:knows ex:a } }', Result).

	test(order_by_numeric, deterministic(Result == select([[subject-iri('http://e/a')], [subject-iri('http://e/b')]]))) :-
		fixture,
		sparql_test_store::add_all([
			t(iri('http://e/a'), iri('http://e/age'), literal('2', 'http://www.w3.org/2001/XMLSchema#integer')),
			t(iri('http://e/b'), iri('http://e/age'), literal('10', 'http://www.w3.org/2001/XMLSchema#integer'))
		]),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:age ?age } ORDER BY ?age', Result).

	test(order_by_descending, deterministic(Result == select([[subject-iri('http://e/b')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:knows ?subject } ORDER BY DESC(?subject) LIMIT 1', Result).

	test(empty_named_graph, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store, 'ASK { GRAPH <http://e/empty> {} }', Result).

	test(values_bag_and_undef, deterministic) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { VALUES ?subject { ex:a ex:a UNDEF } ?subject ex:knows ?subject }',
			select(Solutions)),
		length(Solutions, 4),
		findall(Solution, (member(Solution, Solutions), Solution == [subject-iri('http://e/a')]), Matches),
		length(Matches, 3).

	test(values_multiple_variables, deterministic(Result == select([
		[first-iri('http://e/a')],
		[second-literal(bob, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?first ?second WHERE { VALUES (?first ?second) { (ex:a UNDEF) (UNDEF "bob") } }', Result).

	test(values_empty, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store, 'ASK { VALUES ?subject {} }', Result).

	test(bind_term_and_unbound, deterministic(Result == select([
		[source-iri('http://e/a'), copy-iri('http://e/a')], []
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?source ?copy WHERE { VALUES ?source { ex:a UNDEF } BIND(?source AS ?copy) }', Result).

	test(bind_numeric_expression, deterministic(Result == select([
		[result-literal('7', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store, 'SELECT ?result WHERE { BIND(1 + 2 * 3 AS ?result) }', Result).

	test(if_does_not_evaluate_unused_exists, deterministic((Result == ask(true), Matches == 0))) :-
		sparql_test_store::clear,
		sparql_test_store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_counting_store::reset,
		sparql::query(sparql_counting_store,
			'ASK { FILTER(IF(true, true, EXISTS { <http://e/s> <http://e/p> ?object })) }', Result),
		sparql_counting_store::matches(Matches).

	test(coalesce_does_not_evaluate_unused_exists, deterministic((Result == ask(true), Matches == 0))) :-
		sparql_test_store::clear,
		sparql_test_store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_counting_store::reset,
		sparql::query(sparql_counting_store,
			'ASK { FILTER(COALESCE(1, EXISTS { <http://e/s> <http://e/p> ?object }) = 1) }', Result),
		sparql_counting_store::matches(Matches).

	test(if_evaluates_selected_exists, deterministic((Result == ask(true), Matches == 1))) :-
		sparql_test_store::clear,
		sparql_test_store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_counting_store::reset,
		sparql::query(sparql_counting_store,
			'ASK { FILTER(IF(false, false, EXISTS { <http://e/s> <http://e/p> ?object })) }', Result),
		sparql_counting_store::matches(Matches).

	test(coalesce_evaluates_needed_exists, deterministic((Result == ask(true), Matches == 1))) :-
		sparql_test_store::clear,
		sparql_test_store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_counting_store::reset,
		sparql::query(sparql_counting_store,
			'ASK { FILTER(COALESCE(?missing, EXISTS { <http://e/s> <http://e/p> ?object })) }', Result),
		sparql_counting_store::matches(Matches).

	test(if_error_does_not_evaluate_either_branch, deterministic((Result == ask(true), Matches == 0))) :-
		sparql_test_store::clear,
		sparql_test_store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_counting_store::reset,
		sparql::query(sparql_counting_store,
			'ASK { FILTER(COALESCE(IF(?missing, EXISTS { <http://e/s> <http://e/p> ?object }, EXISTS { <http://e/s> <http://e/p> ?other }), true)) }', Result),
		sparql_counting_store::matches(Matches).

	test(bind_expression_error, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store, 'SELECT ?result WHERE { BIND(1 / 0 AS ?result) }', Result).

	test(bind_rejects_existing_pattern_variable, fail) :-
		sparql_parser(atom)::parse('SELECT * WHERE { ?value <http://e/p> ?object BIND(1 AS ?value) }', _).

	test(select_expression_aliases, deterministic(Result == select([
		[first-literal('3', 'http://www.w3.org/2001/XMLSchema#integer'),
		 second-literal('6', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (1 + 2 AS ?first) (?first * 2 AS ?second) WHERE {}', Result).

	test(select_expression_error_is_unbound, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store, 'SELECT (1 / 0 AS ?value) WHERE {}', Result).

	test(select_duplicate_variable_projects_one_binding, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store, 'SELECT ?value ?value WHERE { VALUES ?value { 1 } }', Result).

	test(algebra_projection_duplicate_variable, deterministic(Solutions == [[first-iri('http://e/a'), second-iri('http://e/b')]])) :-
		sparql_algebra::evaluate(sparql_test_store,
			project([first, second, first], table([[first-iri('http://e/a'), second-iri('http://e/b')]])), Solutions).

	test(select_expression_rejects_in_scope_alias, fail) :-
		sparql_parser(atom)::parse('SELECT (1 AS ?value) WHERE { VALUES ?value { 2 } }', _).

	test(select_expression_rejects_duplicate_alias, fail) :-
		sparql_parser(atom)::parse('SELECT (1 AS ?value) (2 AS ?value) WHERE {}', _).

	test(select_expression_rejects_previously_projected_variable, fail) :-
		sparql_parser(atom)::parse('SELECT ?value (1 AS ?value) WHERE {}', _).

	test(select_aggregate_rejects_previously_projected_variable, fail) :-
		sparql_parser(atom)::parse('SELECT ?value (COUNT(*) AS ?value) WHERE {}', _).

	test(select_expression_allows_repeated_variable_after_alias, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store, 'SELECT (1 AS ?value) ?value WHERE {}', Result).

	test(bind_rejects_values_variable_even_when_unbound, fail) :-
		sparql_parser(atom)::parse('SELECT * WHERE { VALUES ?value { UNDEF } BIND(1 AS ?value) }', _).

	test(bind_allows_variable_only_in_minus, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { MINUS { ?value <http://e/p> ?object } BIND(1 AS ?value) }', Result).

	test(bind_decimal_division, deterministic(Result == select([
		[result-literal('0.5', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store, 'SELECT ?result WHERE { BIND(1 / 2 AS ?result) }', Result).

	test(numeric_abs_decimal, deterministic(Result == select([
		[value-literal('1.5', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store, 'SELECT (ABS(-1.5) AS ?value) WHERE {}', Result).

	test(numeric_abs_negative_infinity, deterministic(Result == select([
		[value-literal('INF', 'http://www.w3.org/2001/XMLSchema#double')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (ABS("-INF"^^<http://www.w3.org/2001/XMLSchema#double>) AS ?value) WHERE {}', Result).

	test(numeric_abs_negative_zero, deterministic) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (ABS("-0"^^<http://www.w3.org/2001/XMLSchema#double>) AS ?value) WHERE {}',
			select([[value-literal(Text, 'http://www.w3.org/2001/XMLSchema#double')]])),
		xsd_datatypes(atom)::value(double, Text, Value),
		Value \== negative_zero,
		xsd_datatypes(atom)::equal(double, Text, double, '0').

	test(numeric_round_ties_towards_positive_infinity, deterministic(Result == select([
		[positive-literal('3', 'http://www.w3.org/2001/XMLSchema#decimal'),
		 negative-literal('-2', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (ROUND(2.5) AS ?positive) (ROUND(-2.5) AS ?negative) WHERE {}', Result).

	test(numeric_ceil_and_floor_small_decimals, deterministic(Result == select([
		[ceiling-literal('1', 'http://www.w3.org/2001/XMLSchema#decimal'),
		 floor-literal('-1', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (CEIL(0.0000000000000000000001) AS ?ceiling) (FLOOR(-0.0000000000000000000001) AS ?floor) WHERE {}', Result).

	test(numeric_round_preserves_negative_zero, deterministic(Value == negative_zero)) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (ROUND(-0.5e0) AS ?value) WHERE {}',
			select([[value-literal(Text, 'http://www.w3.org/2001/XMLSchema#double')]])),
		xsd_datatypes(atom)::value(double, Text, Value).

	test(numeric_ceil_infinity, deterministic(Result == select([
		[value-literal('INF', 'http://www.w3.org/2001/XMLSchema#double')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (CEIL("INF"^^<http://www.w3.org/2001/XMLSchema#double>) AS ?value) WHERE {}', Result).

	test(numeric_round_fraction_boundaries, deterministic(Result == select([
		[first-literal('1', 'http://www.w3.org/2001/XMLSchema#decimal'),
		 second-literal('-2', 'http://www.w3.org/2001/XMLSchema#decimal'),
		 third-literal('0', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (ROUND(1.4999) AS ?first) (ROUND(-1.5001) AS ?second) (ROUND(-0.5) AS ?third) WHERE {}', Result).

	test(datetime_components_and_timezone, deterministic(Result == select([
		[year-literal('2011', 'http://www.w3.org/2001/XMLSchema#integer'),
		 hours-literal('14', 'http://www.w3.org/2001/XMLSchema#integer'),
		 seconds-literal('13.815', 'http://www.w3.org/2001/XMLSchema#decimal'),
		 zone-literal('-05:00', 'http://www.w3.org/2001/XMLSchema#string'),
		 duration-literal('-PT5H', 'http://www.w3.org/2001/XMLSchema#dayTimeDuration')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (YEAR(?date) AS ?year) (HOURS(?date) AS ?hours) (SECONDS(?date) AS ?seconds) (TZ(?date) AS ?zone) (TIMEZONE(?date) AS ?duration) WHERE { BIND("2011-01-10T14:45:13.815-05:00"^^<http://www.w3.org/2001/XMLSchema#dateTime> AS ?date) }', Result).

	test(datetime_no_timezone_error, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (TIMEZONE(?date) AS ?value) WHERE { BIND("2011-01-10T14:45:13"^^<http://www.w3.org/2001/XMLSchema#dateTime> AS ?date) }', Result).

	test(datetime_timezone_zero_lexical_preserved, deterministic(Result == select([
		[zone-literal('-00:00', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (TZ(?date) AS ?zone) WHERE { BIND("2011-01-10T14:45:13-00:00"^^<http://www.w3.org/2001/XMLSchema#dateTime> AS ?date) }', Result).

	test(bind_str_iri, deterministic(Result == select([
		[result-literal('http://e/a', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store, 'SELECT ?result WHERE { BIND(STR(<http://e/a>) AS ?result) }', Result).

	test(bind_iri_with_base, deterministic(Result == select([[result-iri('http://e/a')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'BASE <http://e/base/> SELECT ?result WHERE { BIND(IRI("../a") AS ?result) }', Result).

	test(bind_uri_without_base_rejects_relative, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store, 'SELECT ?result WHERE { BIND(URI("relative") AS ?result) }', Result).

	test(filter_term_predicates, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER(isIRI(<http://e/a>) && isLiteral("a") && !isNumeric("oops")) }', Result).

	test(bind_if_does_not_evaluate_other_branch, deterministic(Result == select([
		[result-literal(good, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(IF(1 = 1, "good", 1 / 0) AS ?result) }', Result).

	test(bind_coalesce_skips_errors, deterministic(Result == select([
		[result-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(COALESCE(?missing, 1 / 0, 2) AS ?result) }', Result).

	test(bind_strlen_unicode_codepoints, deterministic(Result == select([
		[result-literal([0'2], 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		codes_query('SELECT ?result WHERE { BIND(STRLEN("\\u00E9\\u03BB") AS ?result) }', Result).

	test(bind_lang_and_datatype, deterministic(Result == select([
		[language-literal(en, 'http://www.w3.org/2001/XMLSchema#string'),
		 datatype-iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#langString')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?language ?datatype WHERE { BIND(LANG("abc"@en) AS ?language) BIND(DATATYPE("abc"@en) AS ?datatype) }', Result).

	test(string_predicates_and_language_range, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER(STRSTARTS("abc"@en, "a") && STRENDS("abc", "bc") && CONTAINS("abc", "b") && LANGMATCHES("en-GB", "EN")) }', Result).

	test(language_range_rejects_invalid_syntax, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(!LANGMATCHES("123", "123") && !LANGMATCHES("abcdefghi", "abcdefghi") && !LANGMATCHES("en-123456789", "en-123456789") && !LANGMATCHES("en--x", "en-")) }', Result).

	test(language_range_accepts_basic_ranges_and_wildcard, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(LANGMATCHES("EN-Latn-US", "en-latn") && LANGMATCHES("foo-a1", "FOO-A1") && LANGMATCHES("abcdefgh-12345678-x", "ABCDEFGH-12345678") && LANGMATCHES("!", "*") && !LANGMATCHES("", "*")) }', Result).

	test(language_range_rejects_invalid_syntax_codes, deterministic(Result == ask(true))) :-
		codes_query('ASK { FILTER(!LANGMATCHES("123", "123") && !LANGMATCHES("en--x", "en-")) }', Result).

	test(comparison_of_boolean_function, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER(sameTerm(STR(<http://e/a>), "http://e/a") = true) }', Result).

	test(effective_boolean_language_and_invalid_literal, deterministic(Result == select([[
		language-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean'),
		invalid-literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')
	]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?language ?invalid WHERE { BIND(!"a"@en AS ?language) BIND(!"bad"^^xsd:boolean AS ?invalid) }', Result).

	test(version_12_effective_boolean_errors, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VErsion "1.2" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?language ?invalid WHERE { BIND(!"a"@en AS ?language) BIND(!"bad"^^xsd:boolean AS ?invalid) }', Result).

	test(version_12_disjoint_literal_equality, deterministic(Result == select([[
		equal-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean'),
		not_equal-literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')
	]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?equal ?not_equal WHERE { BIND("true" = true AS ?equal) BIND("true" != true AS ?not_equal) }', Result).

	test(version_12_numeric_and_string_equality, deterministic(Result == select([[
		equal-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean'),
		reversed-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')
	]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?equal ?reversed WHERE { BIND(1 = "1" AS ?equal) BIND("1" = 1 AS ?reversed) }', Result).

	test(version_12_numeric_and_boolean_equality, deterministic(Result == select([[
		equal-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')
	]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?equal WHERE { BIND(1 = true AS ?equal) }', Result).

	test(version_11_disjoint_literal_equality_is_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.1" SELECT ?equal WHERE { BIND("true" = true AS ?equal) }', Result).

	test(version_11_unknown_datatype_and_language_are_unequal, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'VErsion "1.1" ASK { FILTER("x"@en != "x"^^<http://e/unknown>) }', Result).

	test(version_11_unknown_datatype_and_language_are_unequal_reverse, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'VErsion "1.1" ASK { FILTER("x"^^<http://e/unknown> != "x"@en) }', Result).

	test(version_12_unknown_datatype_language_in_recovers_after_error, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" ASK { FILTER("x"@en IN ("x"^^<http://e/unknown>, "x"@en)) }', Result).

	test(version_12_unknown_datatype_language_in_reports_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ("x"@en IN ("x"^^<http://e/unknown>) AS ?found) WHERE {}', Result).

	test(version_12_unknown_datatype_language_equality_is_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ("x"@en = "x"^^<http://e/unknown> AS ?equal) WHERE {}', Result).

	test(version_12_unknown_datatype_language_equality_reverse_is_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ("x"^^<http://e/unknown> = "x"@en AS ?equal) WHERE {}', Result).

	test(version_12_ill_typed_boolean_language_equality_is_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?equal WHERE { BIND("bad"^^xsd:boolean = "value"@en AS ?equal) }', Result).

	test(version_12_ill_typed_boolean_numeric_equality_is_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?equal WHERE { BIND(1 = "bad"^^xsd:boolean AS ?equal) }', Result).

	test(version_12_ill_typed_boolean_self_equality_is_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?equal WHERE { BIND("bad"^^xsd:boolean = "bad"^^xsd:boolean AS ?equal) }', Result).

	test(version_12_in_disjoint_literal_types, deterministic(Result == select([[
		result-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')
	]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?result WHERE { BIND(true IN ("true") AS ?result) }', Result).

	test(version_12_if_effective_boolean_error, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?value WHERE { BIND(IF("a"@en, 1, 2) AS ?value) }', Result).

	test(regex_expression_arguments, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER(REGEX(CONCAT("ab", "c"), STR("^ABC"), "i")) }', Result).

	test(absolute_iri_preserved_with_base, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/a'), iri('http://e/p'), iri('eXAMPLE://a/./b/%63'))),
		sparql::query(sparql_test_store,
			'BASE <http://base/> PREFIX ex: <eXAMPLE://a/./b/> ASK { <http://e/a> <http://e/p> ex:%63 }', Result).

	test(select_star_in_scope_variables, deterministic(Variables == [graph, object, subject, value])) :-
		sparql_parser(atom)::parse(
			'SELECT * WHERE { GRAPH ?graph { ?subject <http://e/p> ?object } VALUES ?value { 1 } MINUS { ?subject <http://e/q> ?hidden } }', Query),
		sparql_parser(atom)::select_variables(Query, Variables).

	test(select_explicit_unbound_variable, deterministic(Variables == [value, missing])) :-
		sparql_parser(atom)::parse('SELECT ?value ?missing WHERE { VALUES ?value { 1 } }', Query),
		sparql_parser(atom)::select_variables(Query, Variables).

	test(select_explicit_variable_order_with_distinct_and_dataset, deterministic(Variables == [z, a])) :-
		sparql_parser(atom)::parse(
			'SELECT DISTINCT ?z ?a FROM <http://e/graph> WHERE { ?z <http://e/p> ?a } LIMIT 1', Query),
		sparql_parser(atom)::select_variables(Query, Variables).

	test(select_explicit_repeated_variable_order, deterministic(Variables == [z, a])) :-
		sparql_parser(atom)::parse('SELECT ?z ?a ?z WHERE {}', Query),
		sparql_parser(atom)::select_variables(Query, Variables).

	test(select_explicit_variable_order_in_xml, deterministic(Text == '<?xml version="1.0" encoding="UTF-8"?>\n<sparql xmlns="http://www.w3.org/2005/sparql-results#"><head><variable name="z"/><variable name="a"/></head><results></results></sparql>\n')) :-
		sparql_parser(atom)::parse('SELECT ?z ?a WHERE {}', Query),
		sparql_parser(atom)::select_variables(Query, Variables),
		sparql_results::serialize(xml, select(Variables, []), Text).

	test(regex_literal_flag, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER(REGEX("a?+*.{}()[]C", "a?+*.{}()[]c", "iq")) }', Result).

	test(regex_literal_flag_preserves_whitespace, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER(REGEX("ab", "a b", "qx")) }', Result).

	test(directional_string_functions, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER(LANGDIR(STRLANGDIR("abc", "en", "ltr")) = "ltr" && hasLANG("abc"@en--ltr) && hasLANGDIR("abc"@en--ltr) && CONTAINS("abc"@en--ltr, "b")) }', Result).

	test(directional_string_concat, deterministic(Result == select([
		[result-dir_lang_literal(ab, en, ltr)]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (CONCAT("a"@en--ltr, "b"@en--ltr) AS ?result) WHERE {}', Result).

	test(language_string_contains_null_codepoint, deterministic(Result == ask(true))) :-
		codes_query(
			'VERSION "1.2" ASK { FILTER(STRLEN("\\u0000"@fr) = 1 && CONTAINS("foo\\u0000bar"@en, "\\u0000b"@en)) }', Result).

	test(language_string_null_unicode_operations, deterministic(Result == ask(true))) :-
		codes_query(
			'VERSION "1.2" ASK { BIND(CONCAT("\\u00E9"@en, "\\u0000x"@en) AS ?text) FILTER(STRLEN(?text) = 3 && STRSTARTS(?text, "\\u00E9\\u0000"@en) && STRENDS(?text, "\\u0000x"@en) && REGEX(?text, "x$") && ENCODE_FOR_URI(STR(?text)) = "%C3%A9%00x") }', Result).

	test(language_string_null_store_query, deterministic(Result == select([[text-lang_literal([0xE9, 0], en)]]))) :-
		sparql_test_codes_store::clear,
		sparql_test_codes_store::add(t(iri('http://e/s'), iri('http://e/null'), lang_literal([0xE9, 0], en))),
		codes_query(
			'VERSION "1.2" SELECT ?text WHERE { <http://e/s> <http://e/null> ?text FILTER(CONTAINS(?text, "\\u0000"@en)) }', Result).

	test(language_string_raw_null_query_codes, deterministic(Result == ask(true))) :-
		atom_codes('VERSION "1.2" ASK { FILTER(STRLEN("', Prefix),
		atom_codes('"@en) = 1) }', Suffix),
		list::append(Prefix, [0| Suffix], Codes),
		sparql_parser(codes)::parse(Codes, Query),
		sparql(codes)::evaluate(sparql_test_codes_store, Query, Result).

	test(triple_term_functions, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { BIND(TRIPLE(<http://e/s>, <http://e/p>, "value") AS ?triple) FILTER(isTRIPLE(?triple) && SUBJECT(?triple) = <http://e/s> && PREDICATE(?triple) = <http://e/p> && OBJECT(?triple) = "value") }', Result).

	test(triple_term_invalid_subject, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?triple WHERE { BIND(TRIPLE("invalid", <http://e/p>, "value") AS ?triple) }', Result).

	test(triple_term_in_values, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { VALUES ?triple { <<(<http://e/s> <http://e/p> "value")>> } FILTER(isTRIPLE(?triple) && OBJECT(?triple) = "value") }', Result).

	test(triple_term_pattern_variables, deterministic(Result == select([
		[subject-iri('http://e/s'), object-literal(value, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/a'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/q'), literal(value, 'http://www.w3.org/2001/XMLSchema#string')))),
		sparql::query(sparql_test_store,
			'SELECT ?subject ?object WHERE { <http://e/a> <http://e/p> <<(?subject <http://e/q> ?object)>> }', Result).

	test(triple_pattern_with_literal_subject_does_not_match, deterministic(Result == ask(false))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" ASK { ?node <http://e/p> <<("literal" <http://e/q> ?object)>> }', Result).

	test(construct_template_skips_literal_subject, deterministic(Result == construct([
		t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))
	]))) :-
		sparql::query(sparql_test_store,
			'CONSTRUCT { "literal" <http://e/p> <http://e/o> . <http://e/s> <http://e/p> <http://e/o> } WHERE {}', Result).

	test(construct_where_literal_subject_does_not_match, deterministic(Result == construct([]))) :-
		sparql::query(sparql_test_store,
			'CONSTRUCT WHERE { "literal" <http://e/p> ?object }', Result).

	test(codes_construct_template_skips_literal_subject, deterministic(Result == construct([
		t(iri('http://e/s'), iri('http://e/p'), literal([0'o], 'http://www.w3.org/2001/XMLSchema#string'))
	]))) :-
		atom_codes('CONSTRUCT { "literal" <http://e/p> "o" . <http://e/s> <http://e/p> "o" } WHERE {}', Query),
		sparql(codes)::query(sparql_test_codes_store, Query, Result).

	test(reified_pattern_with_literal_subject_does_not_match, deterministic(Result == ask(false))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" ASK { << "literal" <http://e/q> ?object >> }', Result).

	test(triple_expression_rejects_literal_subject, fail) :-
		sparql_parser(atom)::parse(
			'VERSION "1.2" SELECT * WHERE { BIND(<<("literal" <http://e/p> <http://e/o>)>> AS ?triple) }', _).

	test(triple_value_rejects_literal_subject, fail) :-
		sparql_parser(atom)::parse(
			'VERSION "1.2" SELECT * WHERE { VALUES ?triple { <<("literal" <http://e/p> <http://e/o>)>> } }', _).

	test(version_12_basic_allows_ordinary_query, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, 'VERSION "1.2-basic" ASK {}', Result).

	test(version_12_basic_allows_directional_literals, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, 'VERSION "1.2-basic" ASK { FILTER(LANGDIR("text"@en--ltr) = "ltr") }', Result).

	test(version_12_basic_rejects_triple_term_value, fail) :-
		sparql_parser(atom)::parse('VERSION "1.2-basic" SELECT * WHERE { VALUES ?value { <<(<http://e/s> <http://e/p> <http://e/o>)>> } }', _).

	test(version_12_basic_rejects_reified_pattern, fail) :-
		sparql_parser(atom)::parse('VERSION "1.2-basic" ASK { << ?subject <http://e/p> <http://e/o> >> <http://e/q> ?value }', _).

	test(version_12_basic_rejects_annotation, fail) :-
		sparql_parser(atom)::parse('VERSION "1.2-basic" ASK { <http://e/s> <http://e/p> <http://e/o> {| <http://e/source> <http://e/g> |} }', _).

	test(version_12_basic_rejects_annotation_update, fail) :-
		sparql_parser(atom)::parse_update('VERSION "1.2-basic" INSERT DATA { <http://e/s> <http://e/p> <http://e/o> {| <http://e/source> <http://e/g> |} }', _).

	test(version_12_basic_rejects_triple_term_update, fail) :-
		sparql_parser(atom)::parse_update('VERSION "1.2-basic" INSERT DATA { <http://e/s> <http://e/p> <<(<http://e/a> <http://e/b> <http://e/c>)>> }', _).

	test(version_12_accepts_triple_term_update, deterministic) :-
		sparql_parser(atom)::parse_update('VERSION "1.2" INSERT DATA { <http://e/s> <http://e/p> <<(<http://e/a> <http://e/b> <http://e/c>)>> }', _).

	test(version_11_allows_ordinary_query, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, 'VERSION "1.1" ASK {}', Result).

	test(version_11_allows_language_functions, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store, 'VERSION "1.1" ASK { FILTER(isLITERAL(STRLANG("text", "en"))) }', Result).

	test(latest_version_allows_triple_term, deterministic) :-
		sparql_parser(atom)::parse('VERSION "1.1" VERSION "1.2" SELECT * WHERE { VALUES ?value { <<(<http://e/s> <http://e/p> <http://e/o>)>> } }', _).

	test(latest_version_restricts_triple_term, fail) :-
		sparql_parser(atom)::parse('VERSION "1.2" VERSION "1.2-basic" SELECT * WHERE { VALUES ?value { <<(<http://e/s> <http://e/p> <http://e/o>)>> } }', _).

	test(version_11_rejects_triple_term, fail) :-
		sparql_parser(atom)::parse('VERSION "1.1" SELECT * WHERE { VALUES ?value { <<(<http://e/s> <http://e/p> <http://e/o>)>> } }', _).

	test(version_11_rejects_triple_function, fail) :-
		sparql_parser(atom)::parse('VERSION "1.1" ASK { FILTER(isTRIPLE(<http://e/s>)) }', _).

	test(version_11_rejects_directional_literal, fail) :-
		sparql_parser(atom)::parse('VERSION "1.1" SELECT * WHERE { VALUES ?value { "text"@en--ltr } }', _).

	test(version_11_rejects_directional_function, fail) :-
		sparql_parser(atom)::parse('VERSION "1.1" SELECT (LANGDIR("text") AS ?direction) WHERE {}', _).

	test(version_11_rejects_annotation_update, fail) :-
		sparql_parser(atom)::parse_update('VERSION "1.1" INSERT DATA { <http://e/s> <http://e/p> <http://e/o> {| <http://e/source> <http://e/g> |} }', _).

	test(repeated_graph_pattern_preserves_cardinality, deterministic(Result == select([
		[subject-iri('http://e/b')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?subject WHERE { ?subject <http://e/knows> <http://e/b> . ?subject <http://e/knows> <http://e/b> }', Result).

	test(selective_pattern_is_evaluated_first, deterministic((Result == select([[subject-iri('http://e/s50')]]), Matches == 2))) :-
		sparql_test_store::clear,
		findall(t(iri(Subject), iri('http://e/common'), iri('http://e/value')), (
			integer::between(1, 100, Index),
			number_codes(Index, Codes),
			atom_codes(Suffix, Codes),
			atom_concat('http://e/s', Suffix, Subject)
		), Triples),
		sparql_test_store::add_all(Triples),
		sparql_test_store::add(t(iri('http://e/s50'), iri('http://e/rare'), iri('http://e/target'))),
		sparql_counting_store::reset,
		sparql::query(sparql_counting_store,
			'SELECT ?subject WHERE { ?subject <http://e/common> ?value . ?subject <http://e/rare> <http://e/target> }', Result),
		sparql_counting_store::matches(Matches).

	test(construct_triple_term, deterministic(Result == construct([
		t(iri('http://e/a'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/q'), literal(value, 'http://www.w3.org/2001/XMLSchema#string')))
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'CONSTRUCT { <http://e/a> <http://e/p> <<(?subject <http://e/q> "value")>> } WHERE { VALUES ?subject { <http://e/s> } }', Result).

	test(triple_term_value_equality, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER(TRIPLE(<http://e/s>, <http://e/p>, 1) = TRIPLE(<http://e/s>, <http://e/p>, 1.0)) }', Result).

	test(triple_term_unequal_subject_masks_object_error, deterministic(Result == select([[equal-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT (TRIPLE(<http://e/first>, <http://e/p>, "a"^^<http://e/unknown>) = TRIPLE(<http://e/second>, <http://e/p>, "b"^^<http://e/unknown>) AS ?equal) WHERE {}', Result).

	test(triple_term_unequal_predicate_masks_object_error, deterministic(Result == select([[equal-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT (TRIPLE(<http://e/s>, <http://e/first>, "a"^^<http://e/unknown>) = TRIPLE(<http://e/s>, <http://e/second>, "b"^^<http://e/unknown>) AS ?equal) WHERE {}', Result).

	test(triple_term_value_equality_nan, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { FILTER(!(TRIPLE(<http://e/s>, <http://e/p>, "NaN"^^xsd:float) = TRIPLE(<http://e/s>, <http://e/p>, "NaN"^^xsd:double)) && !("NaN"^^xsd:float = "NaN"^^xsd:double)) }', Result).

	test(triple_term_equal_components_preserve_object_error, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT (TRIPLE(<http://e/s>, <http://e/p>, "a"^^<http://e/unknown>) = TRIPLE(<http://e/s>, <http://e/p>, "b"^^<http://e/unknown>) AS ?equal) WHERE {}', Result).

	test(reified_triple_query, deterministic(Result == select([
		[subject-iri('http://e/s'), reifier-iri('http://e/id')]
	]))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/id'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')))),
		sparql::query(sparql_test_store,
			'SELECT ?subject ?reifier WHERE { <<?subject <http://e/p> <http://e/o> ~ ?reifier>> }', Result).

	test(annotation_query, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_test_store::add(t(iri('http://e/id'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')))),
		sparql_test_store::add(t(iri('http://e/id'), iri('http://e/source'), iri('http://e/doc'))),
		sparql::query(sparql_test_store,
			'ASK { <http://e/s> <http://e/p> <http://e/o> {| <http://e/source> <http://e/doc> |} }', Result).

	test(insert_triple_term, deterministic(Result == ask(true))) :-
		fixture,
		sparql::update(sparql_test_store,
			'INSERT DATA { <http://e/a> <http://e/p> <<(<http://e/s> <http://e/q> "value")>> }'),
		sparql::query(sparql_test_store,
			'ASK { <http://e/a> <http://e/p> <<(?subject <http://e/q> "value")>> FILTER(?subject = <http://e/s>) }', Result).

	test(insert_annotation, deterministic(Result == ask(true))) :-
		fixture,
		sparql::update(sparql_test_store,
			'INSERT DATA { <http://e/s> <http://e/p> <http://e/o> {| <http://e/source> <http://e/doc> |} }'),
		sparql::query(sparql_test_store,
			'ASK { << <http://e/s> <http://e/p> <http://e/o> >> <http://e/source> <http://e/doc> }', Result).

	test(dataset_merge_standardizes_nested_blank_nodes, deterministic(Result == ask(false))) :-
		fixture,
		sparql_test_store::add(q(iri('http://e/a'), iri('http://e/p'), triple_term(bnode(shared), iri('http://e/q'), iri('http://e/x')), iri('http://e/first'))),
		sparql_test_store::add(q(iri('http://e/b'), iri('http://e/p'), triple_term(bnode(shared), iri('http://e/q'), iri('http://e/y')), iri('http://e/second'))),
		sparql::query(sparql_test_store,
			'ASK FROM <http://e/first> FROM <http://e/second> { <http://e/a> <http://e/p> <<(?shared <http://e/q> <http://e/x>)>> . <http://e/b> <http://e/p> <<(?shared <http://e/q> <http://e/y>)>> }', Result).

	test(replace_literal_flag, deterministic(Result == select([
		[result-literal('a$1b', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(REPLACE("a.b", ".", "$1", "q") AS ?result) }', Result).

	test(string_predicate_incompatible_language, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(CONTAINS("abc"@en, "a"@fr) AS ?result) }', Result).

	test(concat_preserves_matching_language, deterministic(Result == select([
		[result-lang_literal(hello, en)]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(CONCAT("hel"@en, "lo"@en) AS ?result) }', Result).

	test(concat_mixed_language, deterministic(Result == select([
		[result-literal(hello, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(CONCAT("hel"@en, "lo") AS ?result) }', Result).

	test(strlang_normalizes_language, deterministic(Result == select([
		[result-lang_literal(hello, en)]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(STRLANG("hello", "EN") AS ?result) }', Result).

	test(strdt_creates_typed_literal, deterministic(Result == select([
		[result-literal('42', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(STRDT("42", <http://www.w3.org/2001/XMLSchema#integer>) AS ?result) }', Result).

	test(strlang_rejects_bad_tag, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(STRLANG("hello", "bad_tag") AS ?result) }', Result).

	test(replace_preserves_language, deterministic(Result == select([
		[result-lang_literal('Ab!', en)]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(REPLACE("Abc"@en, "c$", "!") AS ?result) }', Result).

	test(replace_invalid_pattern_is_error, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(REPLACE("abc", "[", "x") AS ?result) }', Result).

	test(string_before_after_language, deterministic(Result == select([
		[before-lang_literal(abc, en), after-lang_literal(def, en)]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?before ?after WHERE { BIND(STRBEFORE("abc-def"@en, "-") AS ?before) BIND(STRAFTER("abc-def"@en, "-") AS ?after) }', Result).

	test(string_before_missing_match_is_plain_empty, deterministic(Result == select([
		[result-literal('', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(STRBEFORE("abc"@en, "z") AS ?result) }', Result).

	test(count_all, deterministic(Result == select([
		[count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (COUNT(*) AS ?count) WHERE { ?subject <http://e/knows> ?object }', Result).

	test(count_distinct_all_excludes_blank_pattern_bindings, deterministic(Result == select([
		[count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT (COUNT(DISTINCT *) AS ?count) WHERE { _:item ex:knows _:item }', Result).

	test(count_empty, deterministic(Result == select([
		[count-literal('0', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (COUNT(*) AS ?count) WHERE { ?subject <http://e/missing> ?object }', Result).

	test(count_expression_skips_unbound, deterministic(Result == select([
		[count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (COUNT(?value) AS ?count) WHERE { VALUES ?value { 1 UNDEF } }', Result).

	test(count_correlated_exists_expression, deterministic(Result == select([
		[count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT (COUNT(EXISTS { ?subject ex:name ?name }) AS ?count) WHERE { ?subject ex:knows ?subject }', Result).

	test(count_distinct_group, deterministic(Result == select([
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer'), count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?group (COUNT(DISTINCT ?value) AS ?count) WHERE { VALUES (?group ?value) { (1 4) (1 4) (1 5) (2 5) } } GROUP BY ?group ORDER BY ?group', Result).

	test(group_by_expression_alias, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer'), count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('3', 'http://www.w3.org/2001/XMLSchema#integer'), count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?group (COUNT(*) AS ?count) WHERE { VALUES ?value { 1 1 2 } } GROUP BY (?value + 1 AS ?group) ORDER BY ?group', Result).

	test(group_order_by_ungrouped_variable, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('3', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES (?group ?rank) { (1 30) (2 10) (3 20) } } GROUP BY ?group ORDER BY ?rank', Result).

	test(group_order_by_expression_with_ungrouped_variable, deterministic(Result == select([
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('3', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES (?group ?rank) { (1 30) (2 10) (3 20) } } GROUP BY ?group ORDER BY DESC(?rank + 1)', Result).

	test(group_order_by_bound_ungrouped_variable, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES (?group ?rank) { (1 UNDEF) (2 10) } } GROUP BY ?group ORDER BY DESC(BOUND(?rank))', Result).

	test(group_order_by_ungrouped_variable_codes, deterministic(Result == select([
		[group-literal([0'2], 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal([0'1], 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		codes_query('SELECT ?group WHERE { VALUES (?group ?rank) { (1 20) (2 10) } } GROUP BY ?group ORDER BY ?rank', Result).

	test(group_order_by_trailing_values_variable, deterministic(Result == select([
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), rank-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), rank-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?group ?rank WHERE { VALUES (?group ?rank) { (1 30) } } GROUP BY ?group ORDER BY ?rank VALUES ?rank { 2 1 }', Result).

	test(group_order_by_exists_with_ungrouped_variable, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/match'), iri('http://e/p'), iri('http://e/o'))),
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES (?group ?subject) { (1 <http://e/missing>) (2 <http://e/match>) } } GROUP BY ?group ORDER BY DESC(EXISTS { ?subject <http://e/p> ?object })', Result).

	test(group_order_by_exists_with_ungrouped_values_variable, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES (?group ?rank) { (1 1) (2 2) } } GROUP BY ?group ORDER BY DESC(EXISTS { VALUES ?rank { 2 } })', Result).

	test(group_order_by_not_exists_with_ungrouped_values_variable, deterministic(Result == select([
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES (?group ?rank) { (2 2) (1 1) } } GROUP BY ?group ORDER BY DESC(NOT EXISTS { VALUES ?rank { 2 } })', Result).

	test(group_order_by_exists_with_ungrouped_filter_variable, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES (?group ?rank) { (1 1) (2 2) } } GROUP BY ?group ORDER BY DESC(EXISTS { FILTER(?rank = 2) })', Result).

	test(group_order_by_exists_with_ungrouped_variable_codes, deterministic(Result == select([
		[group-literal([0'2], 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal([0'1], 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		codes_query('SELECT ?group WHERE { VALUES (?group ?rank) { (1 1) (2 2) } } GROUP BY ?group ORDER BY DESC(EXISTS { VALUES ?rank { 2 } })', Result).

	test(version_12_group_order_by_exists_with_ungrouped_variable, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?group WHERE { VALUES (?group ?rank) { (1 1) (2 2) } } GROUP BY ?group ORDER BY DESC(EXISTS { VALUES ?rank { 2 } })', Result).

	test(group_order_by_exists_reuses_sample_outside_pattern, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES (?group ?rank) { (1 1) (2 2) } } GROUP BY ?group ORDER BY DESC(IF(EXISTS { VALUES ?rank { 2 } }, ?rank, 0))', Result).

	test(select_star_rejects_explicit_group_by, fail) :-
		sparql_parser(atom)::parse(
			'SELECT * WHERE { VALUES ?group { 1 2 } } GROUP BY ?group', _).

	test(select_star_rejects_aliased_group_by, fail) :-
		sparql_parser(atom)::parse(
			'SELECT * WHERE { VALUES ?value { 1 2 } } GROUP BY (?value + 1 AS ?group)', _).

	test(select_star_implicit_group_with_having, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'SELECT * WHERE { VALUES ?value { 1 2 } } HAVING (COUNT(*) = 2)', Result).

	test(select_star_having_without_aggregate, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT * WHERE { VALUES ?value { 1 2 } } HAVING (true)', Result).

	test(select_star_having_variable_without_grouping, deterministic(Result == select([
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT * WHERE { VALUES ?value { 1 2 } } HAVING (?value > 1)', Result).

	test(having_variable_without_grouping, deterministic(Result == select([
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 1 2 } } HAVING (?value > 1)', Result).

	test(having_bound_variable_without_grouping, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 1 UNDEF } } HAVING (BOUND(?value))', Result).

	test(having_rejects_bound_ungrouped_variable, fail) :-
		sparql_parser(atom)::parse(
			'SELECT ?group WHERE { VALUES (?group ?value) { (1 2) } } GROUP BY ?group HAVING (BOUND(?value))', _).

	test(select_star_implicit_group_with_order, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'SELECT * WHERE { VALUES ?value { 1 2 } } ORDER BY COUNT(*)', Result).

	test(select_star_implicit_group_with_having_codes, deterministic(Result == select([[]]))) :-
		codes_query('SELECT * WHERE { VALUES ?value { 1 2 } } HAVING (COUNT(*) = 2)', Result).

	test(aggregate_nested_in_projection_expression, deterministic(Result == select([
		[result-literal('7', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (SUM(?value) + 1 AS ?result) WHERE { VALUES ?value { 1 2 3 } }', Result).

	test(having_aggregate_filters_groups, deterministic(Result == select([
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?group (COUNT(*) AS ?count) WHERE { VALUES ?group { 1 1 2 } } GROUP BY ?group HAVING (COUNT(*) > 1)', Result).

	test(having_exists_with_local_variable, deterministic(Result == select([
		[group-iri('http://e/a')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?group WHERE { VALUES ?group { ex:a ex:b } } GROUP BY ?group HAVING (EXISTS { ?group ex:knows ?other FILTER(?other = ex:a) })', Result).

	test(having_not_exists_with_local_variable, deterministic(Result == select([
		[group-iri('http://e/b')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?group WHERE { VALUES ?group { ex:a ex:b } } GROUP BY ?group HAVING (NOT EXISTS { ?group ex:knows ?other FILTER(?other = ex:a) })', Result).

	test(grouped_projection_exists_with_local_variable, deterministic(Result == select([
		[group-iri('http://e/a'), found-literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')],
		[group-iri('http://e/b'), found-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?group (EXISTS { ?group ex:knows ?other FILTER(?other = ex:a) } AS ?found) WHERE { VALUES ?group { ex:a ex:b } } GROUP BY ?group ORDER BY ?group', Result).

	test(having_exists_with_local_variable_codes, deterministic(Result == select([
		[group-literal([0'1], 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		codes_query(
			'SELECT ?group WHERE { VALUES ?group { 1 } } GROUP BY ?group HAVING (EXISTS { VALUES ?other { 2 } })', Result).

	test(version_12_having_exists_with_local_variable, deterministic(Result == select([
		[group-iri('http://e/a')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" PREFIX ex: <http://e/> SELECT ?group WHERE { VALUES ?group { ex:a ex:b } } GROUP BY ?group HAVING (EXISTS { ?group ex:knows ?other FILTER(?other = ex:a) })', Result).

	test(order_by_aggregate_expression, deterministic(Result == select([
		[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')],
		[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?group WHERE { VALUES ?group { 1 2 2 } } GROUP BY ?group ORDER BY DESC(COUNT(*))', Result).

	test(having_does_not_see_select_alias, fail) :-
		sparql_parser(atom)::parse('SELECT (COUNT(*) AS ?count) WHERE {} HAVING (?count > 0)', _).

	test(nested_aggregate_rejected, fail) :-
		sparql_parser(atom)::parse('SELECT (SUM(COUNT(*)) AS ?count) WHERE {}', _).

	test(aggregate_in_where_filter_rejected, fail) :-
		sparql_parser(atom)::parse('SELECT * WHERE { FILTER(COUNT(*) > 0) }', _).

	test(aggregate_in_bind_rejected, fail) :-
		sparql_parser(atom)::parse('SELECT * WHERE { BIND(COUNT(*) AS ?count) }', _).

	test(group_expression_alias_cannot_rebind, fail) :-
		sparql_parser(atom)::parse('SELECT ?value WHERE { VALUES ?value { 1 } } GROUP BY (?value + 1 AS ?value)', _).

	test(group_by_unaliased_expression, deterministic(Result == select([
		[count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (COUNT(*) AS ?count) WHERE { VALUES ?value { 1 1 2 } } GROUP BY (?value + 1) ORDER BY ?count', Result).

	test(count_alias_must_not_be_in_scope, fail) :-
		sparql_parser(atom)::parse('SELECT (COUNT(*) AS ?value) WHERE { VALUES ?value { 1 } }', _).

	test(count_duplicate_alias, fail) :-
		sparql_parser(atom)::parse('SELECT (COUNT(*) AS ?value) (COUNT(*) AS ?value) WHERE {}', _).

	test(group_rejects_ungrouped_projection, fail) :-
		sparql_parser(atom)::parse('SELECT ?value (COUNT(*) AS ?count) WHERE { VALUES ?value { 1 } }', _).

	test(group_rejects_ungrouped_expression, fail) :-
		sparql_parser(atom)::parse('SELECT (?value + 1 AS ?result) (COUNT(*) AS ?count) WHERE { VALUES ?value { 1 } }', _).

	test(group_select_expression_uses_previous_aggregate, deterministic(Result == select([
		[count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer'),
		 result-literal('3', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (COUNT(*) AS ?count) (?count + 1 AS ?result) WHERE { VALUES ?value { 1 2 } }', Result).

	test(aggregate_sum_avg_min_max, deterministic(Result == select([
		[sum-literal('6', 'http://www.w3.org/2001/XMLSchema#integer'),
		 avg-literal('2', 'http://www.w3.org/2001/XMLSchema#decimal'),
		 min-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'),
		 max-literal('3', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (SUM(?v) AS ?sum) (AVG(?v) AS ?avg) (MIN(?v) AS ?min) (MAX(?v) AS ?max) WHERE { VALUES ?v { 1 2 3 } }', Result).

	test(aggregate_empty_min_unbound_sum_zero, deterministic(Result == select([
		[sum-literal('0', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (MIN(?v) AS ?min) (SUM(?v) AS ?sum) WHERE { ?subject <http://e/missing> ?v }', Result).

	test(aggregate_numeric_error_unbound, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (SUM(?v) AS ?sum) WHERE { VALUES ?v { 1 "bad" } }', Result).

	test(aggregate_distinct_preserves_solution_order, deterministic(Result == select([
		[total-literal('1', 'http://www.w3.org/2001/XMLSchema#double')]
	]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT (SUM(DISTINCT ?value) AS ?total) WHERE { { SELECT ?value WHERE { VALUES (?rank ?value) { (1 1e0) (2 1e16) (3 -1e16) (4 1e0) } } ORDER BY ?rank } }', Result).

	test(aggregate_group_concat_separator, deterministic(Result == select([
		[result-literal('a,b', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (GROUP_CONCAT(DISTINCT ?v; SEPARATOR=",") AS ?result) WHERE { VALUES ?v { "a" "b" "a" } }', Result).

	test(aggregate_group_concat_empty, deterministic(Result == select([
		[result-literal('', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT (GROUP_CONCAT(?v) AS ?result) WHERE { ?s <http://e/missing> ?v }', Result).

	test(aggregate_group_concat_empty_components, deterministic(Result == select([
		[result-literal('::middle::', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT (GROUP_CONCAT(?v; SEPARATOR="::") AS ?result) WHERE { VALUES ?v { "" "middle" "" } }', Result).

	test(aggregate_group_concat_directional_literal, deterministic(Result == select([
		[result-literal(hello, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT (GROUP_CONCAT(?value) AS ?result) WHERE { VALUES ?value { "hello"@en--ltr } }', Result).

	test(serialize_ask_json, deterministic(JSON == json([head-json([]), boolean- @true]))) :-
		sparql_results::serialize(json, ask(true), Text),
		json(list, dash, atom)::parse(atom(Text), JSON).

	test(serialize_select_json, deterministic(JSON == json([
		head-json([vars-[subject, name]]),
		results-json([bindings-[json([
			subject-json([type-uri, value-'http://e/a']),
			name-json([type-literal, value-hello, 'xml:lang'-en])
		])]])
	]))) :-
		sparql_results::serialize(json, select([subject, name], [[subject-iri('http://e/a'), name-lang_literal(hello, en)]]), Text),
		json(list, dash, atom)::parse(atom(Text), JSON).

	test(serialize_select_csv, deterministic(Codes == [
		0'x, 0',, 0'y, 13, 10,
		0'_, 0':, 0'b, 0',, 0'", 0'a, 0',, 0'", 0'", 0'b, 0'", 13, 10,
		0',, 13, 10
	])) :-
		sparql_results::serialize(csv, select([x, y], [
			[x-bnode(b), y-literal('a,"b', 'http://www.w3.org/2001/XMLSchema#string')],
			[]
		]), Text),
		atom_codes(Text, Codes).

	test(serialize_select_tsv, deterministic(Text == '?x\t?y\n<http://e/a>\t"a\\tb\\n"@en\n\t"42"^^<http://www.w3.org/2001/XMLSchema#integer>\n')) :-
		sparql_results::serialize(tsv, select([x, y], [
			[x-iri('http://e/a'), y-lang_literal('a\tb\n', en)],
			[y-literal('42', 'http://www.w3.org/2001/XMLSchema#integer')]
		]), Text).

	test(serialize_tsv_preserves_numeric_lexical_form, deterministic(Text == '?value\n"1.0E6"^^<http://www.w3.org/2001/XMLSchema#double>\n')) :-
		sparql_results::serialize(tsv, select([value], [
			[value-literal('1.0E6', 'http://www.w3.org/2001/XMLSchema#double')]
		]), Text).

	test(numeric_value_equality_preserves_term_identity, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { FILTER("1.0E6"^^xsd:double = "1.0e6"^^xsd:double && !SAMETERM("1.0E6"^^xsd:double, "1.0e6"^^xsd:double) && STR("1.0E6"^^xsd:double) = "1.0E6") }', Result).

	test(serialize_directional_tsv, deterministic(Text == '?value\n"abc"@en--ltr\n')) :-
		sparql_results::serialize(tsv, select([value], [[value-dir_lang_literal(abc, en, ltr)]]), Text).

	test(serialize_codes_tsv_null_codepoint, deterministic(Text == Expected)) :-
		sparql_results(codes)::serialize(tsv, select([value], [[value-lang_literal([0], en)]]), Text),
		atom_codes('?value\n"\\u0000"@en\n', Expected).

	test(serialize_codes_csv_null_unicode, deterministic(Text == [0'v, 13, 10, 0, 0xE9, 13, 10])) :-
		sparql_results(codes)::serialize(csv, select([v], [[v-lang_literal([0, 0xE9], en)]]), Text).

	test(serialize_codes_json_null_unicode, deterministic) :-
		sparql_results(codes)::serialize(json, select([value], [[value-lang_literal([0, 0xE9], en)]]), Text),
		json(list, dash, codes)::parse(codes(Text), json(Pairs)),
		atom_codes(results, ResultsKey),
		memberchk(codes(ResultsKey)-json(Results), Pairs),
		atom_codes(bindings, BindingsKey),
		memberchk(codes(BindingsKey)-[json(Bindings)], Results),
		atom_codes(value, ValueKey),
		memberchk(codes(ValueKey)-json(Fields), Bindings),
		memberchk(codes(ValueKey)-codes([0, 0xE9]), Fields).

	test(serialize_chars_tsv, deterministic(Text == Expected)) :-
		sparql_results(chars)::serialize(tsv, select([value], [[value-lang_literal([a, b], en)]]), Text),
		atom_chars('?value\n"ab"@en\n', Expected).

	test(serialize_codes_xml_unicode, deterministic(Text == Expected)) :-
		sparql_results(codes)::serialize(xml, select([value], [[value-lang_literal([0xE9], en)]]), Text),
		atom_codes('<?xml version="1.0" encoding="UTF-8"?>\n<sparql xmlns="http://www.w3.org/2005/sparql-results#"><head><variable name="value"/></head><results><result><binding name="value"><literal xml:lang="en">', Prefix),
		atom_codes('</literal></binding></result></results></sparql>\n', Suffix),
		list::append(Prefix, [0xE9| Suffix], Expected).

	test(serialize_codes_xml_null, fail) :-
		sparql_results(codes)::serialize(xml, select([value], [[value-lang_literal([0], en)]]), _).

	test(serialize_tsv_null_codepoint, deterministic(Text == '?value\n"\\u0000"@en\n'), [condition(atom_supports_null)]) :-
		rdf_text::from_codes([0], Lexical),
		sparql_results::serialize(tsv, select([value], [[value-lang_literal(Lexical, en)]]), Text).

	test(serialize_csv_null_codepoint, deterministic(Codes == [0'v, 13, 10, 0, 13, 10]), [condition(atom_supports_null)]) :-
		rdf_text::from_codes([0], Lexical),
		sparql_results::serialize(csv, select([v], [[v-lang_literal(Lexical, en)]]), Text),
		rdf_text::to_codes(Text, Codes).

	test(serialize_directional_json, deterministic(JSON == json([
		head-json([vars-[value]]),
		results-json([bindings-[json([value-json([type-literal, value-abc, 'xml:lang'-en, 'its:dir'-ltr])])]])
	]))) :-
		sparql_results::serialize(json, select([value], [[value-dir_lang_literal(abc, en, ltr)]]), Text),
		json(list, dash, atom)::parse(atom(Text), JSON).

	test(serialize_json_null_codepoint, deterministic, [condition(atom_supports_null)]) :-
		rdf_text::from_codes([0, 0xE9], Lexical),
		sparql_results::serialize(json, select([value], [[value-lang_literal(Lexical, en)]]), Text),
		json(list, dash, codes)::parse(atom(Text), json(Pairs)),
		atom_codes(results, ResultsKey),
		memberchk(codes(ResultsKey)-json(Results), Pairs),
		atom_codes(bindings, BindingsKey),
		memberchk(codes(BindingsKey)-[json(Bindings)], Results),
		atom_codes(value, ValueKey),
		memberchk(codes(ValueKey)-json(Fields), Bindings),
		memberchk(codes(ValueKey)-codes(NativeCodes), Fields),
		rdf_text::from_native_codes(NativeCodes, Parsed),
		rdf_text::to_codes(Parsed, [0, 0xE9]).

	test(serialize_directional_xml, deterministic(Text == '<?xml version="1.0" encoding="UTF-8"?>\n<sparql xmlns="http://www.w3.org/2005/sparql-results#" xmlns:its="http://www.w3.org/2005/11/its" its:version="2.0"><head><variable name="value"/></head><results><result><binding name="value"><literal xml:lang="en" its:dir="ltr">abc</literal></binding></result></results></sparql>\n')) :-
		sparql_results::serialize(xml, select([value], [[value-dir_lang_literal(abc, en, ltr)]]), Text).

	test(serialize_triple_term_tsv, deterministic(Text == '?value\n<<( <http://e/s> <http://e/p> "abc"@en--ltr )>>\n')) :-
		sparql_results::serialize(tsv, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(abc, en, ltr))]]), Text).

	test(serialize_triple_term_csv_iris, deterministic(Text == 'value\r\n<<( http://e/s http://e/p http://e/o )>>\r\n')) :-
		sparql_results::serialize(csv, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))]]), Text).

	test(serialize_triple_term_csv_literal, deterministic(Text == 'value\r\n"<<( http://e/s http://e/p ""a""""b"" )>>"\r\n')) :-
		sparql_results::serialize(csv, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), lang_literal('a"b', en))]]), Text).

	test(serialize_triple_term_csv_directional_literal, deterministic(Text == 'value\r\n"<<( http://e/s http://e/p ""abc"" )>>"\r\n')) :-
		sparql_results::serialize(csv, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(abc, en, ltr))]]), Text).

	test(serialize_triple_term_csv_typed_literal, deterministic(Text == 'value\r\n"<<( http://e/s http://e/p ""42"" )>>"\r\n')) :-
		sparql_results::serialize(csv, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), literal('42', 'http://www.w3.org/2001/XMLSchema#integer'))]]), Text).

	test(serialize_triple_term_csv_iri_with_comma, deterministic(Text == 'value\r\n"<<( ""http://e/s,a"" http://e/p http://e/o )>>"\r\n')) :-
		sparql_results::serialize(csv, select([value], [[value-triple_term(iri('http://e/s,a'), iri('http://e/p'), iri('http://e/o'))]]), Text).

	test(serialize_triple_term_csv_literal_with_newline, deterministic(Text == 'value\r\n"<<( http://e/s http://e/p ""a\nb"" )>>"\r\n')) :-
		sparql_results::serialize(csv, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), literal('a\nb', 'http://www.w3.org/2001/XMLSchema#string'))]]), Text).

	test(serialize_triple_term_csv_codes_null_unicode, deterministic(Text == Expected)) :-
		atom_codes('value\r\n"<<( http://e/s http://e/p ""', Prefix),
		atom_codes('"" )>>"\r\n', Suffix),
		list::append(Prefix, [0, 0x65E5| Suffix], Expected),
		sparql_results(codes)::serialize(csv, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), literal([0, 0x65E5], 'http://www.w3.org/2001/XMLSchema#string'))]]), Text).

	test(serialize_triple_term_csv_nested, deterministic(Text == 'value\r\n"<<( http://e/s http://e/p ""<<( _:node http://e/q """"text"""" )>>"" )>>"\r\n')) :-
		sparql_results::serialize(csv, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), triple_term(bnode(node), iri('http://e/q'), literal(text, 'http://www.w3.org/2001/XMLSchema#string')))]]), Text).

	test(serialize_triple_term_json, deterministic(JSON == json([
		head-json([vars-[value]]),
		results-json([bindings-[json([value-json([type-triple, value-json([
			subject-json([type-uri, value-'http://e/s']),
			predicate-json([type-uri, value-'http://e/p']),
			object-json([type-literal, value-abc, 'xml:lang'-en, 'its:dir'-ltr])
		])])])]])
	]))) :-
		sparql_results::serialize(json, select([value], [[value-triple_term(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(abc, en, ltr))]]), Text),
		json(list, dash, atom)::parse(atom(Text), JSON).

	test(serialize_ask_xml, deterministic(Text == '<?xml version="1.0" encoding="UTF-8"?>\n<sparql xmlns="http://www.w3.org/2005/sparql-results#"><head/><boolean>false</boolean></sparql>\n')) :-
		sparql_results::serialize(xml, ask(false), Text).

	test(serialize_select_xml_escapes, deterministic(Text == '<?xml version="1.0" encoding="UTF-8"?>\n<sparql xmlns="http://www.w3.org/2005/sparql-results#"><head><variable name="x"/></head><results><result><binding name="x"><literal xml:lang="en">a&amp;&lt;&#xD;</literal></binding></result><result></result></results></sparql>\n')) :-
		sparql_results::serialize(xml, select([x], [
			[x-lang_literal('a&<\r', en)],
			[]
		]), Text).

	test(serialize_ask_csv_unsupported, fail) :-
		sparql_results::serialize(csv, ask(true), _).

	test(serialize_json_only_projected_variables, deterministic(JSON == json([
		head-json([vars-[name]]),
		results-json([bindings-[json([name-json([type-uri, value-'http://e/a'])])]])
	]))) :-
		sparql_results::serialize(json, select([name], [[extra-iri('http://e/b'), name-iri('http://e/a')]]), Text),
		json(list, dash, atom)::parse(atom(Text), JSON).

	test(serialize_xml_invalid_character, fail) :-
		atom_codes(Lexical, [1]),
		sparql_results::serialize(xml, select([x], [[x-literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')]]), _).

	test(serialize_xml_rejects_fffe, fail) :-
		sparql_results(codes)::serialize(xml, select([value], [[value-lang_literal([0xFFFE], en)]]), _).

	test(serialize_xml_rejects_ffff, fail) :-
		sparql_results(codes)::serialize(xml, select([value], [[value-lang_literal([0xFFFF], en)]]), _).

	test(filter_numeric_expression, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store, 'ASK { FILTER(1 + 2 * 3 = 7) }', Result).

	test(in_masks_comparison_error, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store, 'ASK { FILTER(2 IN (1 / 0, 2)) }', Result).

	test(in_propagates_comparison_error, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store, 'SELECT ?value WHERE { BIND(2 IN (3, 1 / 0) AS ?value) }', Result).

	test(not_in_empty, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store, 'ASK { FILTER(2 NOT IN ()) }', Result).

	test(filter_numeric_relational, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store, 'ASK { FILTER(2 < 10 && 3 >= 3) }', Result).

	test(filter_nan_relational, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER("NaN"^^<http://www.w3.org/2001/XMLSchema#double> <= 1) }', Result).

	test(filter_datetime_implicit_timezone, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER("2020-01-01T00:00:00"^^<http://www.w3.org/2001/XMLSchema#dateTime> = "2020-01-01T01:00:00+01:00"^^<http://www.w3.org/2001/XMLSchema#dateTime>) }',
			Result).

	test(missing_named_graph, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store, 'ASK { GRAPH <http://e/missing> {} }', Result).

	test(select_distinct_limit, deterministic(Result == select([[]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT DISTINCT ?unbound WHERE { ?subject <http://e/knows> ?object } LIMIT 1', Result).

	test(subquery_projection_hides_variables, deterministic) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?subject ?object WHERE { { SELECT ?subject WHERE { ?subject <http://e/knows> ?object } } }',
			select(Solutions)),
		length(Solutions, 2),
		memberchk([subject-iri('http://e/a')], Solutions),
		memberchk([subject-iri('http://e/b')], Solutions).

	test(subquery_limit_applies_before_outer_join, deterministic(Result == select([
		[subject-iri('http://e/b')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { { SELECT ?subject WHERE { ?subject ex:knows ?subject } ORDER BY DESC(?subject) LIMIT 1 } ?subject ex:name "bob" }', Result).

	test(subquery_projected_variable_in_scope_for_bind, fail) :-
		sparql_parser(atom)::parse('SELECT * WHERE { { SELECT ?subject WHERE { ?subject <http://e/p> ?object } } BIND(1 AS ?subject) }', _).

	test(subquery_unprojected_variable_not_in_scope_for_bind, deterministic) :-
		sparql_parser(atom)::parse('SELECT * WHERE { { SELECT ?subject WHERE { ?subject <http://e/p> ?object } } BIND(1 AS ?object) }', _).

	test(select_optional, deterministic) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject ?name WHERE { ?subject ex:knows ?subject OPTIONAL { ?subject ex:name ?name } }',
			select(Solutions)),
		length(Solutions, 2),
		memberchk([subject-iri('http://e/a')], Solutions),
		memberchk([subject-iri('http://e/b'), name-literal(bob, 'http://www.w3.org/2001/XMLSchema#string')], Solutions).

	test(select_minus, deterministic(Result == select([[subject-iri('http://e/a')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:knows ?subject MINUS { ?subject ex:name ?name } }', Result).

	test(select_union_duplicates, deterministic(Result == select([[subject-iri('http://e/b')], [subject-iri('http://e/b')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { { ?subject ex:name "bob" } UNION { ?subject ex:name "bob" } }', Result).

	test(select_regex_filter, deterministic(Result == select([[name-literal(bob, 'http://www.w3.org/2001/XMLSchema#string')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?name WHERE { ?subject ex:name ?name FILTER regex(?name, "^B", "i") }', Result).

	test(select_string_equality_filter, deterministic(Result == select([[name-literal(bob, 'http://www.w3.org/2001/XMLSchema#string')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?name WHERE { ?subject ex:name ?name FILTER(?name = "bob") }', Result).

	test(filter_before_pattern, deterministic(Result == select([[name-literal(bob, 'http://www.w3.org/2001/XMLSchema#string')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?name WHERE { FILTER(BOUND(?name)) ?subject ex:name ?name }', Result).

	test(correlated_exists, deterministic(Result == select([[subject-iri('http://e/b')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:knows ?subject FILTER EXISTS { ?subject ex:name ?name } }', Result).

	test(correlated_not_exists, deterministic(Result == select([[subject-iri('http://e/a')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:knows ?subject FILTER NOT EXISTS { ?subject ex:name ?name } }', Result).

	test(exists_filter_references_outer_binding, deterministic(Result == select([[subject-iri('http://e/a')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:knows ?subject FILTER EXISTS { FILTER(?subject = ex:a) } }', Result).

	test(exists_correlates_values, deterministic(Result == select([
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER EXISTS { VALUES ?value { 2 } } }', Result).

	test(exists_values_undef_compatible, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER EXISTS { VALUES ?value { 2 UNDEF } } }', Result).

	test(version_12_exists_correlates_values, deterministic(Result == select([
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER EXISTS { VALUES ?value { 2 } } }', Result).

	test(version_12_exists_values_undef_compatible, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER EXISTS { VALUES ?value { 2 UNDEF } } }', Result).

	test(version_12_not_exists_correlates_values, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2-basic" SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER NOT EXISTS { VALUES ?value { 2 } } }', Result).

	test(version_12_nested_exists_correlates_values, deterministic(Result == select([
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER EXISTS { FILTER EXISTS { VALUES ?value { 2 } } } }', Result).

	test(version_12_bind_exists_correlates_values, deterministic(Result == select([
		[result-literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')],
		[result-literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?result WHERE { VALUES ?value { 1 2 } BIND(EXISTS { VALUES ?value { 2 } } AS ?result) }', Result).

	test(version_12_exists_correlates_graph, deterministic(Result == select([
		[graph-iri('http://e/graph')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" PREFIX ex: <http://e/> SELECT ?graph WHERE { VALUES ?graph { ex:graph ex:empty } FILTER EXISTS { GRAPH ?graph { ?s ex:knows ?o } } }', Result).

	test(version_12_exists_correlates_subquery_before_limit, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')],
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER EXISTS { SELECT ?inner WHERE { VALUES ?value { 1 2 } BIND(?value AS ?inner) } LIMIT 1 } }', Result).

	test(version_12_exists_correlates_optional, deterministic(Result == select([
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER EXISTS { OPTIONAL { VALUES ?value { 2 } BIND(true AS ?matched) } FILTER(BOUND(?matched)) } }', Result).

	test(version_12_exists_correlates_minus, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?value WHERE { VALUES ?value { 1 2 } FILTER EXISTS { VALUES ?other { 7 } MINUS { VALUES ?value { 2 } } } }', Result).

	test(version_12_update_exists_correlates_values, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'VERSION "1.2" PREFIX ex: <http://e/> INSERT { ?subject ex:matched true } WHERE { VALUES ?subject { ex:a ex:b } FILTER EXISTS { VALUES ?subject { ex:b } } }'),
		\+ sparql_test_store::contains(t(iri('http://e/a'), iri('http://e/matched'), _)),
		sparql_test_store::contains(t(iri('http://e/b'), iri('http://e/matched'), literal(true, 'http://www.w3.org/2001/XMLSchema#boolean'))).

	test(correlated_graph_rejects_blank_node_name, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add_graph(bnode(graph)),
		sparql_test_store::add(t(iri('http://e/a'), iri('http://e/graph'), bnode(graph))),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a ex:graph ?name FILTER NOT EXISTS { GRAPH ?name {} } }', Result).

	test(version_12_graph_variable_matches_blank_node_name, deterministic(Result == select([[graph-bnode(graph)]]))) :-
		fixture,
		sparql_test_store::add(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode(graph))),
		sparql::query(sparql_test_store,
			'VERSION "1.2" SELECT ?graph WHERE { GRAPH ?graph { <http://e/s> <http://e/p> <http://e/o> } }', Result).

	test(version_12_select_all_graph_variables, deterministic(Variables == [graph, object])) :-
		sparql_parser(atom)::parse(
			'VERSION "1.2" SELECT * WHERE { GRAPH ?graph { <http://e/s> <http://e/p> ?object } }', Query),
		sparql_parser(atom)::select_variables(Query, Variables).

	test(version_12_correlated_graph_accepts_blank_node_name, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add_graph(bnode(graph)),
		sparql_test_store::add(t(iri('http://e/a'), iri('http://e/graph'), bnode(graph))),
		sparql::query(sparql_test_store,
			'VERSION "1.2" PREFIX ex: <http://e/> ASK { ex:a ex:graph ?name FILTER EXISTS { GRAPH ?name {} } }', Result).

	test(version_12_basic_graph_variable_matches_blank_node_name, deterministic(Result == select([[graph-bnode(graph)]]))) :-
		fixture,
		sparql_test_store::add(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode(graph))),
		sparql::query(sparql_test_store,
			'VERSION "1.2-basic" SELECT ?graph WHERE { GRAPH ?graph { <http://e/s> <http://e/p> <http://e/o> } }', Result).

	test(bind_exists, deterministic(Result == select([
		[result-literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(EXISTS { <http://e/b> <http://e/name> ?name } AS ?result) }', Result).

	test(exists_nested_in_expression, deterministic(Result == select([
		[result-literal(yes, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?result WHERE { BIND(IF(EXISTS { <http://e/b> <http://e/name> ?name }, "yes", "no") AS ?result) }', Result).

	test(optional_filter_references_outer_variable, deterministic(Result == select([[subject-iri('http://e/a')]]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ?subject ex:knows ex:a OPTIONAL { FILTER(BOUND(?subject)) } }', Result).

	test(parse_numeric_literals, deterministic) :-
		sparql_parser(atom)::parse(
			'SELECT * WHERE { ?subject <http://e/p> 1.25 . ?subject <http://e/q> -2e3 }',
			select(slice(0, none, visible(join(bgp([]), bgp([
				t(var(subject), iri('http://e/p'), literal('1.25', 'http://www.w3.org/2001/XMLSchema#decimal')),
				t(var(subject), iri('http://e/q'), literal('-2e3', 'http://www.w3.org/2001/XMLSchema#double'))
			])))))
		).

	test(parse_language_literal, deterministic) :-
		sparql_parser(atom)::parse(
			'ASK { <http://e/a> <http://e/name> "hello"@EN }',
			ask(slice(0, none, join(bgp([]), bgp([
				t(iri('http://e/a'), iri('http://e/name'), lang_literal(hello, en))
			]))))
		).

	test(parse_long_string_literal, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK { FILTER("""first\nsecond""" = "first\\nsecond") }', Result).

	test(base_resolves_relative_terms_and_prefixes, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'BASE <http://e/base/> PREFIX ex: <../> ASK { <../a> ex:knows <../a> }', Result).

	test(base_changes_between_update_operations, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'BASE <http://e/> CREATE GRAPH <new>; BASE <http://f/> CREATE GRAPH <new>'),
		sparql_test_store::has_graph(iri('http://e/new')),
		sparql_test_store::has_graph(iri('http://f/new')).

	test(relative_iri_without_base_rejected, fail) :-
		sparql_parser(atom)::parse('ASK { <relative> <http://e/p> <http://e/o> }', _).

	test(relative_iri_with_external_base, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store, 'ASK { <a> <knows> <a> }', 'http://e/', Result).

	test(prefixed_names_with_dots_escapes_and_percent, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/s.foo'), iri('http://e/p~x'), iri('http://e/o%20a'))),
		sparql::query(sparql_test_store,
			'PREFIX a.b: <http://e/> ASK { a.b:s.foo a.b:p\\~x a.b:o%20a. }', Result).

	test(type_keyword_predicate, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/a'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/Class'))),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a a ex:Class }', Result).

	test(property_path_cycle, deterministic) :-
		fixture,
		sparql_test_store::add_all([
			t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/b')),
			t(iri('http://e/b'), iri('http://e/knows'), iri('http://e/c'))
		]),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?object WHERE { ex:a ex:knows+ ?object }', select(Solutions)),
		length(Solutions, 3),
		memberchk([object-iri('http://e/a')], Solutions),
		memberchk([object-iri('http://e/b')], Solutions),
		memberchk([object-iri('http://e/c')], Solutions).

	test(property_path_zero_length_absent_node, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:missing ex:knows* ex:missing }', Result).

	test(property_path_variable_bound_only_as_predicate, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a ?predicate ex:a . ?predicate ex:knows* ?end }', Result).

	test(property_path_reverse_variable_bound_only_as_predicate, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a ?predicate ex:a . ?start ex:knows? ?predicate }', Result).

	test(property_path_variable_bound_as_graph_node, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/c'), iri('http://e/p'), iri('http://e/knows'))),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a ?predicate ex:a . ?predicate ex:knows* ?end }', Result).

	test(property_path_sequence_variable_intermediate, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:missing ex:p*/ex:q* ?end }', Result).

	test(property_path_sequence_constant_endpoints, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:missing ex:p*/ex:q* ex:missing }', Result).

	test(property_path_modifier_with_whitespace, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:missing ex:knows * ex:missing }', Result).

	test(signed_numeric_object_not_path_modifier, deterministic(Result == ask(true))) :-
		fixture,
		sparql_test_store::add(t(iri('http://e/a'), iri('http://e/p'), literal('+1', 'http://www.w3.org/2001/XMLSchema#integer'))),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:a ex:p +1 }', Result).

	test(property_path_inverse_sequence, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { "bob" ^ex:name/ex:knows ex:b }', Result).

	test(property_path_negated_set, deterministic(Result == ask(true))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:b !(ex:knows|^ex:name) "bob" }', Result).

	test(property_path_negated_excludes_predicate, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> ASK { ex:b !ex:name "bob" }', Result).

	test(property_path_negated_deduplicates_endpoints, deterministic(Result == select([[object-iri('http://e/target')]]))) :-
		fixture,
		sparql_test_store::add_all([
			t(iri('http://e/source'), iri('http://e/p'), iri('http://e/target')),
			t(iri('http://e/source'), iri('http://e/q'), iri('http://e/target'))
		]),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?object WHERE { ex:source !ex:excluded ?object }', Result).

	test(property_path_negated_inverse_deduplicates_endpoints, deterministic(Result == select([[subject-iri('http://e/source')]]))) :-
		fixture,
		sparql_test_store::add_all([
			t(iri('http://e/source'), iri('http://e/p'), iri('http://e/target')),
			t(iri('http://e/source'), iri('http://e/q'), iri('http://e/target'))
		]),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?subject WHERE { ex:target !^ex:excluded ?subject }', Result).

	test(property_path_negated_preserves_union_multiplicity, deterministic(Result == select([
		[object-iri('http://e/target')], [object-iri('http://e/target')]
	]))) :-
		fixture,
		sparql_test_store::add_all([
			t(iri('http://e/source'), iri('http://e/p'), iri('http://e/target')),
			t(iri('http://e/source'), iri('http://e/q'), iri('http://e/target'))
		]),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?object WHERE { { ex:source !ex:excluded ?object } UNION { ex:source !ex:excluded ?object } }', Result).

	test(property_path_negated_named_graph, deterministic(Result == select([[object-iri('http://e/target')]]))) :-
		fixture,
		sparql_test_store::add_all([
			q(iri('http://e/source'), iri('http://e/p'), iri('http://e/target'), iri('http://e/graph')),
			q(iri('http://e/source'), iri('http://e/q'), iri('http://e/target'), iri('http://e/graph'))
		]),
		sparql::query(sparql_test_store,
			'PREFIX ex: <http://e/> SELECT ?object WHERE { GRAPH ex:graph { ex:source !ex:excluded ?object } }', Result).

	test(update_clear_preserves_graph, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'CLEAR GRAPH <http://e/graph>'),
		sparql_test_store::has_graph(iri('http://e/graph')),
		sparql_test_store::size(iri('http://e/graph'), 0),
		sparql_test_store::size(default, 3).

	test(update_clear_all_preserves_named_graphs, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'CLEAR ALL'),
		sparql_test_store::size(0),
		sparql_test_store::has_graph(iri('http://e/empty')),
		sparql_test_store::has_graph(iri('http://e/graph')).

	test(update_drop_named_preserves_default, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'DROP NAMED'),
		sparql_test_store::graph_names([]),
		sparql_test_store::size(default, 3).

	test(update_create_and_drop_sequence, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'PREFIX ex: <http://e/> CREATE GRAPH ex:new; DROP GRAPH ex:graph; CREATE SILENT GRAPH ex:empty'),
		sparql_test_store::has_graph(iri('http://e/new')),
		\+ sparql_test_store::has_graph(iri('http://e/graph')),
		sparql_test_store::has_graph(iri('http://e/empty')).

	test(update_silent_missing_graph, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'CLEAR SILENT GRAPH <http://e/missing>').

	test(update_missing_graph_error, error(existence_error(rdf_graph, iri('http://e/missing')))) :-
		fixture,
		sparql::update(sparql_test_store, 'CLEAR GRAPH <http://e/missing>').

	test(update_existing_graph_error, error(permission_error(create, rdf_graph, iri('http://e/empty')))) :-
		fixture,
		sparql::update(sparql_test_store, 'CREATE GRAPH <http://e/empty>').

	test(update_syntax_checked_before_execution, deterministic) :-
		fixture,
		\+ sparql::update(sparql_test_store, 'DROP GRAPH <http://e/graph>; UNSUPPORTED'),
		sparql_test_store::has_graph(iri('http://e/graph')).

	test(update_insert_and_delete_data, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'PREFIX ex: <http://e/> INSERT DATA { ex:c ex:name "carol" . GRAPH ex:new { ex:a ex:knows ex:c } }; DELETE DATA { ex:a ex:knows ex:a }'),
		sparql_test_store::contains(t(iri('http://e/c'), iri('http://e/name'), literal(carol, 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_store::contains(q(iri('http://e/a'), iri('http://e/knows'), iri('http://e/c'), iri('http://e/new'))),
		\+ sparql_test_store::contains(t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a'))).

	test(update_data_rejects_variables, deterministic) :-
		fixture,
		\+ sparql::update(sparql_test_store, 'INSERT DATA { ?subject <http://e/p> <http://e/o> }'),
		sparql_test_store::size(4).

	test(update_data_rejects_invalid_triples, fail) :-
		sparql_parser(atom)::parse_update('INSERT DATA { "literal" <http://e/p> <http://e/o> }', _).

	test(equal_same_ill_typed_literal, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { FILTER("invalid"^^xsd:integer = "invalid"^^xsd:integer) }', Result).

	test(unequal_language_tagged_literals, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER("first"@en != "second"@en && "first"@en != "first") }', Result).

	test(filter_effective_boolean_rejects_numeric_zero, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { VALUES ?value { 0 1 } FILTER(?value) }', Result).

	test(optional_filter_rejects_numeric_zero, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'SELECT ?value WHERE { OPTIONAL { VALUES ?value { 0 } FILTER(?value) } }', Result).

	test(arithmetic_accepts_boolean_expression_operands, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(COALESCE((1 = 1) + 2, 42) = 42 && COALESCE(2 - (1 = 1), 42) = 42 && COALESCE((1 = 1) * 2, 42) = 42 && COALESCE(2 / (1 = 1), 42) = 42) }', Result).

	test(unary_arithmetic_accepts_boolean_expressions, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(COALESCE(+(1 = 1), 42) = 42 && COALESCE(-(1 = 1), 42) = 42) }', Result).

	test(comparison_respects_iri_longest_token, fail) :-
		sparql_parser(atom)::parse('SELECT * WHERE { FILTER (?x<?a&&?b>?y) }', _).

	test(comparison_less_than_without_iri_token, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { FILTER(1<2 && 2<3) }', Result).

	test(update_accepts_empty_request, deterministic(Operations == [])) :-
		sparql_parser(atom)::parse_update('PREFIX ex: <http://e/>', Operations).

	test(update_rejects_blank_label_reused_across_operations, fail) :-
		sparql_parser(atom)::parse_update(
			'PREFIX ex: <http://e/> INSERT DATA { _:item ex:p ex:o }; INSERT DATA { _:item ex:p ex:o }', _).

	test(update_allows_distinct_blank_labels_across_operations, deterministic) :-
		sparql_parser(atom)::parse_update(
			'PREFIX ex: <http://e/> INSERT DATA { _:first ex:p ex:o }; INSERT DATA { _:second ex:p ex:o }', _).

	test(update_rejects_blank_label_reused_in_where_clauses, fail) :-
		sparql_parser(atom)::parse_update(
			'PREFIX ex: <http://e/> INSERT { ex:s ex:p ex:o } WHERE { _:item ex:p ?x }; WITH ex:g INSERT { ex:s ex:p ex:o } USING ex:g WHERE { _:item ex:p ?x }', _).

	test(update_rejects_reused_blank_label_in_nested_exists, fail) :-
		sparql_parser(atom)::parse_update(
			'PREFIX ex: <http://e/> INSERT { ex:s ex:p ex:o } WHERE { FILTER EXISTS { _:item ex:p ?x } }; INSERT { ex:s ex:p ex:o } WHERE { _:item ex:p ?x }', _).

	test(update_allows_blank_label_repeated_in_one_pattern, deterministic) :-
		sparql_parser(atom)::parse_update(
			'PREFIX ex: <http://e/> INSERT { ex:s ex:p ex:o } WHERE { _:item ex:p ?x ; ex:q ?y }', _).

	test(update_allows_distinct_blank_labels_in_where_clauses, deterministic) :-
		sparql_parser(atom)::parse_update(
			'PREFIX ex: <http://e/> INSERT { ex:s ex:p ex:o } WHERE { _:first ex:p ?x }; INSERT { ex:s ex:p ex:o } WHERE { _:second ex:p ?x }', _).

	test(update_allows_blank_label_in_insert_data_and_where, deterministic) :-
		sparql_parser(atom)::parse_update(
			'PREFIX ex: <http://e/> INSERT DATA { _:item ex:p ex:o }; INSERT { _:item ex:p ex:o } WHERE { _:item ex:p ?x }', _).

	test(update_allows_anonymous_blanks_in_separate_where_clauses, deterministic) :-
		sparql_parser(atom)::parse_update(
			'PREFIX ex: <http://e/> INSERT { ex:s ex:p ex:o } WHERE { [] ex:p ?x }; INSERT { ex:s ex:p ex:o } WHERE { [] ex:p ?x }', _).

	test(update_reuses_template_label_with_fresh_nodes, deterministic) :-
		sparql_test_store::clear,
		sparql::update(sparql_test_store,
			'INSERT { _:item <http://e/p> <http://e/o> } WHERE {}; INSERT { _:item <http://e/p> <http://e/o> } WHERE {}'),
		sparql_test_store::size(2).

	test(update_insert_data_blank_node_scope, true) :-
		fixture,
		sparql_test_store::add_graph(bnode(sparql0)),
		sparql::update(sparql_test_store,
			'PREFIX ex: <http://e/> INSERT DATA { _:item ex:p _:item . GRAPH ex:new { _:item ex:p _:item } }'),
		sparql_test_store::match(t(bnode(Label), iri('http://e/p'), bnode(Label))),
		Label \== sparql0,
		sparql_test_store::contains(q(bnode(Label), iri('http://e/p'), bnode(Label), iri('http://e/new'))).

	test(update_insert_data_anonymous_blanks, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'INSERT DATA { [] <http://e/p> [] }'),
		sparql_test_store::match(t(bnode(First), iri('http://e/p'), bnode(Second))),
		First \== Second.

	test(update_insert_data_collection, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'PREFIX ex: <http://e/> INSERT DATA { ex:a ex:list (ex:a ex:b) }'),
		sparql_test_store::match(t(iri('http://e/a'), iri('http://e/list'), bnode(First))),
		sparql_test_store::contains(t(bnode(First), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), iri('http://e/a'))),
		sparql_test_store::match(t(bnode(First), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), bnode(Second))),
		sparql_test_store::contains(t(bnode(Second), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), iri('http://e/b'))),
		sparql_test_store::contains(t(bnode(Second), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'))).

	test(update_insert_template_blank_node_per_solution, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'PREFIX ex: <http://e/> INSERT { _:item ex:linked ?subject } WHERE { ?subject ex:knows ?subject }'),
		findall(Node, sparql_test_store::match(t(bnode(Node), iri('http://e/linked'), iri('http://e/a'))), [First]),
		findall(Node, sparql_test_store::match(t(bnode(Node), iri('http://e/linked'), iri('http://e/b'))), [Second]),
		First \== Second.

	test(update_delete_data_rejects_blank_nodes, fail) :-
		sparql_parser(atom)::parse_update('DELETE DATA { _:item <http://e/p> <http://e/o> }', _).

	test(update_delete_template_rejects_blank_nodes, fail) :-
		sparql_parser(atom)::parse_update('DELETE { _:item <http://e/p> ?object } WHERE { ?subject <http://e/p> ?object }', _).

	test(update_delete_insert_where, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'PREFIX ex: <http://e/> DELETE { ?s ex:knows ?o } INSERT { ?s ex:related ?o } WHERE { ?s ex:knows ?o }'),
		\+ sparql_test_store::contains(t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a'))),
		sparql_test_store::contains(t(iri('http://e/a'), iri('http://e/related'), iri('http://e/a'))),
		sparql_test_store::contains(t(iri('http://e/b'), iri('http://e/related'), iri('http://e/b'))).

	test(update_delete_insert_restores_on_store_error, deterministic) :-
		Old = t(iri('http://e/s'), iri('http://e/old'), iri('http://e/o')),
		New = t(iri('http://e/s'), iri('http://e/new'), iri('http://e/o')),
		sparql_failure_store::clear,
		sparql_failure_store::add(Old),
		sparql_failure_store::add_graph(iri('http://e/empty')),
		sparql_failure_store::fail_next_insert,
		catch(
			sparql::update(sparql_failure_store,
				'DELETE { ?s <http://e/old> ?o } INSERT { ?s <http://e/new> ?o } WHERE { ?s <http://e/old> ?o }'),
			error(resource_error(test_insert), _),
			Caught = true
		),
		Caught == true,
		sparql_failure_store::contains(Old),
		\+ sparql_failure_store::contains(New),
		sparql_failure_store::has_graph(iri('http://e/empty')),
		sparql_failure_store::size(1).

	test(update_delete_insert_same_triple_preserves_it, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'DELETE { ?subject <http://e/knows> ?object } INSERT { ?subject <http://e/knows> ?object } WHERE { ?subject <http://e/knows> ?object }'),
		sparql_test_store::contains(t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a'))),
		sparql_test_store::contains(t(iri('http://e/b'), iri('http://e/knows'), iri('http://e/b'))),
		sparql_test_store::size(4).

	test(query_preserves_empty_graphs_and_shared_blank_nodes, deterministic) :-
		sparql_test_store::clear,
		sparql_test_store::add_graph(iri('http://e/empty')),
		sparql_test_store::add(t(bnode(shared), iri('http://e/p'), iri('http://e/o'))),
		sparql_test_store::add(q(bnode(shared), iri('http://e/p'), iri('http://e/o'), iri('http://e/graph'))),
		sparql::query(sparql_test_store, 'ASK { GRAPH <http://e/empty> {} }', ask(true)),
		sparql::query(sparql_test_store,
			'ASK { ?subject <http://e/p> <http://e/o> GRAPH <http://e/graph> { ?subject <http://e/p> <http://e/o> } }', ask(true)).

	test(update_failure_stops_following_operations, deterministic) :-
		fixture,
		catch(
			(	sparql::update(sparql_test_store,
					'CREATE GRAPH <http://e/first>; CREATE GRAPH <http://e/first>; CREATE GRAPH <http://e/last>'),
				Outcome = success
			),
			error(permission_error(create, rdf_graph, iri('http://e/first')), _),
			Outcome = error
		),
		Outcome == error,
		\+ sparql_test_store::has_graph(iri('http://e/last')).

	test(update_failure_rolls_back_whole_request, deterministic) :-
		fixture,
		catch(
			sparql::update(sparql_test_store,
				'CREATE GRAPH <http://e/first>; INSERT DATA { <http://e/s> <http://e/p> <http://e/o> }; CREATE GRAPH <http://e/first>'),
			error(permission_error(create, rdf_graph, iri('http://e/first')), _),
			Caught = true
		),
		Caught == true,
		\+ sparql_test_store::has_graph(iri('http://e/first')),
		\+ sparql_test_store::contains(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_test_store::size(4).

	test(update_silent_error_continues_request, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'CREATE GRAPH <http://e/first>; CREATE SILENT GRAPH <http://e/first>; CREATE GRAPH <http://e/last>'),
		sparql_test_store::has_graph(iri('http://e/first')),
		sparql_test_store::has_graph(iri('http://e/last')).

	test(update_silent_load_discards_partial_operation, deterministic) :-
		fixture,
		sparql_partial_dataset_loader::execute(sparql_test_store,
			'VERSION "1.2" LOAD SILENT <http://e/partial>; CREATE GRAPH <http://e/last>'),
		\+ sparql_test_store::contains(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_test_store::has_graph(iri('http://e/last')),
		sparql_test_store::size(4).

	test(update_load_error_discards_partial_request, deterministic) :-
		fixture,
		catch(
			sparql_partial_dataset_loader::execute(sparql_test_store,
				'VERSION "1.2" CREATE GRAPH <http://e/first>; LOAD <http://e/partial>'),
			error(domain_error(rdf_graph_name, literal(invalid, 'http://www.w3.org/2001/XMLSchema#string')), _),
			Caught = true
		),
		Caught == true,
		\+ sparql_test_store::has_graph(iri('http://e/first')),
		\+ sparql_test_store::contains(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_test_store::size(4).

	test(update_silent_load_continues_after_failure, deterministic) :-
		fixture,
		sparql_malformed_graph_loader::execute(sparql_test_store,
			'LOAD SILENT <http://e/malformed>; CREATE GRAPH <http://e/last>'),
		sparql_test_store::has_graph(iri('http://e/last')),
		sparql_test_store::size(4).

	test(update_failed_load_rolls_back_request, deterministic) :-
		fixture,
		\+ sparql_malformed_graph_loader::execute(sparql_test_store,
			'CREATE GRAPH <http://e/first>; LOAD <http://e/malformed>'),
		\+ sparql_test_store::has_graph(iri('http://e/first')),
		sparql_test_store::size(4).

	test(concurrent_updates_keep_all_increments, deterministic, [condition(current_logtalk_flag(threads, supported))]) :-
		sparql_test_store::clear,
		sparql_test_store::add(t(iri('http://e/s'), iri('http://e/count'), literal('0', 'http://www.w3.org/2001/XMLSchema#integer'))),
		sparql_transaction_workers::increment_concurrently(sparql_test_store, 20),
		sparql_test_store::contains(t(iri('http://e/s'), iri('http://e/count'), literal('40', 'http://www.w3.org/2001/XMLSchema#integer'))),
		sparql_test_store::size(1).

	test(concurrent_query_uses_consistent_snapshot, deterministic, [condition(current_logtalk_flag(threads, supported))]) :-
		sparql_test_store::clear,
		sparql_test_store::add_all([
			t(iri('http://e/a'), iri('http://e/p'), iri('http://e/first')),
			t(iri('http://e/b'), iri('http://e/p'), iri('http://e/first'))
		]),
		sparql_transaction_workers::check_query_isolation(sparql_test_store, 100).

	test(update_with_uses_named_graph, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'PREFIX ex: <http://e/> WITH ex:graph DELETE { ?s ex:knows ?o } INSERT { ?s ex:related ?o } WHERE { ?s ex:knows ?o }'),
		\+ sparql_test_store::contains(q(iri('http://e/c'), iri('http://e/knows'), iri('http://e/a'), iri('http://e/graph'))),
		sparql_test_store::contains(q(iri('http://e/c'), iri('http://e/related'), iri('http://e/a'), iri('http://e/graph'))),
		sparql_test_store::size(default, 3).

	test(update_with_insert_creates_graph, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'PREFIX ex: <http://e/> WITH ex:new INSERT { ex:a ex:p ex:b } WHERE {}'),
		sparql_test_store::contains(q(iri('http://e/a'), iri('http://e/p'), iri('http://e/b'), iri('http://e/new'))).

	test(update_delete_where_named_graph, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'DELETE WHERE { GRAPH ?graph { ?subject <http://e/knows> ?object } }'),
		sparql_test_store::has_graph(iri('http://e/graph')),
		sparql_test_store::size(iri('http://e/graph'), 0),
		sparql_test_store::size(default, 3).

	test(update_template_skips_unbound_and_invalid, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'INSERT { ?subject <http://e/p> ?object } WHERE { VALUES (?subject ?object) { (<http://e/c> <http://e/d>) ("bad" <http://e/d>) (<http://e/e> UNDEF) } }'),
		sparql_test_store::contains(t(iri('http://e/c'), iri('http://e/p'), iri('http://e/d'))),
		sparql_test_store::size(5).

	test(update_insert_template_skips_literal_subject, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'INSERT { "literal" <http://e/p> <http://e/o> . <http://e/s> <http://e/p> <http://e/o> } WHERE {}'),
		sparql_test_store::contains(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		sparql_test_store::size(5).

	test(update_named_template_skips_literal_subject, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'INSERT { GRAPH <http://e/graph> { "literal" <http://e/p> <http://e/o> . <http://e/s> <http://e/p> <http://e/o> } } WHERE {}'),
		sparql_test_store::contains(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/graph'))),
		sparql_test_store::size(5).

	test(update_delete_template_skips_literal_subject, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'DELETE { "literal" <http://e/p> <http://e/o> . <http://e/b> <http://e/name> "bob" } WHERE {}'),
		\+ sparql_test_store::contains(t(iri('http://e/b'), iri('http://e/name'), literal(bob, 'http://www.w3.org/2001/XMLSchema#string'))),
		sparql_test_store::size(3).

	test(update_template_rejects_property_path, fail) :-
		sparql_parser(atom)::parse_update('DELETE { ?s <http://e/p>+ ?o } WHERE { ?s <http://e/p> ?o }', _).

	test(update_insert_data_rejects_literal_subject, fail) :-
		sparql_parser(atom)::parse_update('INSERT DATA { "literal" <http://e/p> <http://e/o> }', _).

	test(update_copy_replaces_destination, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'COPY DEFAULT TO GRAPH <http://e/graph>'),
		sparql_test_store::size(iri('http://e/graph'), 3),
		sparql_test_store::size(default, 3),
		\+ sparql_test_store::contains(q(iri('http://e/c'), iri('http://e/knows'), iri('http://e/a'), iri('http://e/graph'))).

	test(update_add_merges_graphs, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'ADD GRAPH <http://e/graph> TO DEFAULT'),
		sparql_test_store::size(default, 4),
		sparql_test_store::size(iri('http://e/graph'), 1).

	test(update_move_removes_source_graph, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'MOVE <http://e/graph> TO <http://e/new>'),
		\+ sparql_test_store::has_graph(iri('http://e/graph')),
		sparql_test_store::size(iri('http://e/new'), 1).

	test(update_move_same_graph_is_noop, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'MOVE GRAPH <http://e/graph> TO GRAPH <http://e/graph>'),
		sparql_test_store::size(iri('http://e/graph'), 1).

	test(update_copy_silent_missing_source, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'COPY SILENT <http://e/missing> TO DEFAULT'),
		sparql_test_store::size(default, 3).

	test(update_create_silent_suppresses_store_error, deterministic) :-
		sparql::update(sparql_failing_graph_store, 'CREATE SILENT GRAPH <http://e/new>').

	test(update_clear_silent_suppresses_store_error, deterministic) :-
		sparql::update(sparql_failing_graph_store, 'CLEAR SILENT GRAPH <http://e/existing>').

	test(update_drop_silent_suppresses_store_error, deterministic) :-
		sparql::update(sparql_failing_graph_store, 'DROP SILENT GRAPH <http://e/existing>').

	test(update_copy_silent_suppresses_store_error, deterministic) :-
		sparql::update(sparql_failing_graph_store, 'COPY SILENT <http://e/existing> TO <http://e/new>').

	test(update_move_silent_suppresses_store_error, deterministic) :-
		sparql::update(sparql_failing_graph_store, 'MOVE SILENT <http://e/existing> TO <http://e/new>').

	test(update_add_silent_suppresses_store_error, deterministic) :-
		sparql::update(sparql_failing_graph_store, 'ADD SILENT <http://e/existing> TO <http://e/new>').

	test(update_store_error_without_silent, error(permission_error(modify, rdf_graph, blocked))) :-
		sparql::update(sparql_failing_graph_store, 'CREATE GRAPH <http://e/new>').

	test(update_continues_after_silent_store_error, error(permission_error(create, rdf_graph, iri('http://e/existing')))) :-
		sparql::update(sparql_failing_graph_store,
			'CREATE SILENT GRAPH <http://e/new>; CREATE GRAPH <http://e/existing>').

	test(update_load_uses_fresh_blank_nodes, deterministic) :-
		fixture,
		sparql_test_store::add_graph(bnode(sparql0)),
		sparql_mock_loader::execute(sparql_test_store, 'LOAD <http://e/source> INTO GRAPH <http://e/loaded>'),
		sparql_test_store::match(q(bnode(Label), iri('http://e/p'), bnode(Label), iri('http://e/loaded'))),
		Label \== sparql0.

	test(update_load_empty_creates_named_graph, deterministic) :-
		fixture,
		sparql_mock_loader::execute(sparql_test_store, 'LOAD <http://e/empty> INTO GRAPH <http://e/loaded>'),
		sparql_test_store::has_graph(iri('http://e/loaded')),
		sparql_test_store::size(iri('http://e/loaded'), 0).

	test(update_load_empty_preserves_existing_graph, deterministic) :-
		fixture,
		sparql_mock_loader::execute(sparql_test_store, 'LOAD <http://e/empty> INTO GRAPH <http://e/graph>'),
		sparql_test_store::size(iri('http://e/graph'), 1).

	test(update_load_failure_does_not_create_named_graph, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'LOAD SILENT <http://e/source> INTO GRAPH <http://e/loaded>'),
		\+ sparql_test_store::has_graph(iri('http://e/loaded')).

	test(update_load_without_transport, error(existence_error(sparql_load_transport, 'http://e/source'))) :-
		fixture,
		sparql::update(sparql_test_store, 'LOAD <http://e/source>').

	test(update_load_silent_without_transport, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'LOAD SILENT <http://e/source>'),
		sparql_test_store::size(4).

	test(update_12_load_without_transport, error(existence_error(sparql_load_transport, 'http://e/source'))) :-
		fixture,
		sparql::update(sparql_test_store, 'VERSION "1.2" LOAD <http://e/source>').

	test(update_12_load_silent_without_transport, deterministic) :-
		fixture,
		sparql::update(sparql_test_store, 'VERSION "1.2" LOAD SILENT <http://e/source>'),
		sparql_test_store::size(4).

	test(bnode_with_same_string_in_one_solution, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { BIND(BNODE("label") AS ?first) BIND(BNODE("label") AS ?second) FILTER(SAMETERM(?first, ?second)) }', Result).

	test(bnode_aggregate_calls_share_solution_scope, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT (SAMPLE(BNODE("label")) AS ?first) (SAMPLE(BNODE("label")) AS ?second) WHERE {}',
			select([[first-bnode(Label), second-bnode(Label)]])).

	test(bnode_aggregate_reuses_existing_solution_scope, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT (SAMPLE(?seed) AS ?first) (SAMPLE(BNODE("label")) AS ?second) WHERE { BIND(BNODE("label") AS ?seed) }',
			select([[first-bnode(Label), second-bnode(Label)]])).

	test(bnode_aggregate_duplicate_solutions_have_distinct_scopes, deterministic(Result == select([
		[count-literal('2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT (COUNT(DISTINCT BNODE("label")) AS ?count) WHERE { VALUES ?value { 1 1 } }', Result).

	test(bnode_aggregate_calls_share_solution_scope_codes, deterministic) :-
		atom_codes('SELECT (SAMPLE(BNODE("label")) AS ?first) (SAMPLE(BNODE("label")) AS ?second) WHERE {}', Query),
		sparql(codes)::query(sparql_test_codes_store, Query,
			select([[first-bnode(Label), second-bnode(Label)]])).

	test(bnode_aggregate_scope_is_distinct_between_groups, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?group (SAMPLE(BNODE("label")) AS ?first) (SAMPLE(BNODE("label")) AS ?second) WHERE { VALUES ?group { 1 2 } } GROUP BY ?group ORDER BY ?group',
			select([
				[group-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), first-bnode(First), second-bnode(First)],
				[group-literal('2', 'http://www.w3.org/2001/XMLSchema#integer'), first-bnode(Second), second-bnode(Second)]
			])),
		First \== Second.

	test(bnode_with_same_string_in_distinct_solutions, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?node WHERE { VALUES ?value { "label" "label" } BIND(BNODE(?value) AS ?node) }', select([[node-bnode(First)], [node-bnode(Second)]])),
		First \== Second.

	test(bnode_scope_separated_after_join, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?first ?second WHERE { BIND(BNODE("earlier") AS ?seed) VALUES ?value { 1 2 } BIND(BNODE("later") AS ?first) BIND(BNODE("later") AS ?second) }',
			select([[first-bnode(First), second-bnode(First)], [first-bnode(Second), second-bnode(Second)]])),
		First \== Second.

	test(bnode_scope_separated_after_duplicate_join, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?node WHERE { BIND(BNODE("earlier") AS ?seed) VALUES ?value { 1 1 } BIND(BNODE("later") AS ?node) }',
			select([[node-bnode(First)], [node-bnode(Second)]])),
		First \== Second.

	test(bnode_scope_preserved_after_single_join, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { BIND(BNODE("label") AS ?first) VALUES ?value { 1 } BIND(BNODE("label") AS ?second) FILTER(SAMETERM(?first, ?second)) }', Result).

	test(bnode_scope_separated_after_optional, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?node WHERE { BIND(BNODE("earlier") AS ?seed) OPTIONAL { VALUES ?value { 1 2 } } BIND(BNODE("later") AS ?node) }',
			select([[node-bnode(First)], [node-bnode(Second)]])),
		First \== Second.

	test(bnode_scope_separated_before_optional_filter, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?node WHERE { BIND(BNODE("earlier") AS ?seed) OPTIONAL { VALUES ?value { 1 2 } FILTER(ISBLANK(BNODE("local"))) } BIND(BNODE("local") AS ?node) }',
			select([[node-bnode(First)], [node-bnode(Second)]])),
		First \== Second.

	test(bnode_scope_separated_after_union, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?node WHERE { BIND(BNODE("earlier") AS ?seed) { VALUES ?value { 1 } } UNION { VALUES ?value { 2 } } BIND(BNODE("later") AS ?node) }',
			select([[node-bnode(First)], [node-bnode(Second)]])),
		First \== Second.

	test(bnode_scope_preserves_independent_join_scope, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?right ?repeated WHERE { BIND(BNODE("earlier") AS ?seed) { VALUES ?value { 1 2 } BIND(BNODE("right") AS ?right) } BIND(BNODE("right") AS ?repeated) }',
			select([[right-bnode(First), repeated-bnode(First)], [right-bnode(Second), repeated-bnode(Second)]])),
		First \== Second.

	test(bnode_scope_separated_after_join_codes, deterministic) :-
		codes_query(
			'SELECT ?node WHERE { BIND(BNODE("earlier") AS ?seed) VALUES ?value { 1 2 } BIND(BNODE("later") AS ?node) }',
			select([[node-bnode(First)], [node-bnode(Second)]])),
		First \== Second.

	test(bnode_scope_separated_after_repeated_joins, deterministic) :-
		sparql::query(sparql_test_store,
			'SELECT ?node WHERE { BIND(BNODE("earlier") AS ?seed) VALUES ?first { 1 2 } BIND(BNODE("middle") AS ?middle) VALUES ?second { 3 4 } BIND(BNODE("later") AS ?node) }',
			select([[node-bnode(First)], [node-bnode(Second)], [node-bnode(Third)], [node-bnode(Fourth)]])),
		sort([First, Second, Third, Fourth], Distinct),
		length(Distinct, 4).

	test(bnode_scope_preserved_when_optional_filter_fails, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { BIND(BNODE("label") AS ?first) OPTIONAL { VALUES ?value { 1 2 } FILTER(false) } BIND(BNODE("label") AS ?second) FILTER(SAMETERM(?first, ?second)) }', Result).

	test(bnode_without_argument_is_fresh, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { BIND(BNODE() AS ?first) BIND(BNODE() AS ?second) FILTER(!SAMETERM(?first, ?second)) }', Result).

	test(bnode_scope_is_not_visible, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'SELECT * WHERE { FILTER(SAMETERM(BNODE("label"), BNODE("label"))) }', Result).

	test(now_with_supplied_timezone, deterministic(Result == ask(true))) :-
		sparql::query_at(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { BIND(NOW() AS ?first) BIND(NOW() AS ?second) FILTER(?first = ?second && ?first = "2026-07-01T10:00:00Z"^^xsd:dateTime && TZ(?first) = "+02:00") }',
			dateTime(2026, 7, 1, 12, 0, 0, 120), Result).

	test(now_with_supplied_datetime_compares_using_implicit_utc, deterministic(Result == ask(true))) :-
		sparql::query_at(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { FILTER(NOW() = "2026-07-01T10:00:00"^^xsd:dateTime) }',
			dateTime(2026, 7, 1, 12, 0, 0, 120), Result).

	test(now_with_supplied_datetime_requires_timezone, fail) :-
		sparql::query_at(sparql_test_store, 'ASK {}', dateTime(2026, 7, 1, 12, 0, 0, none), _).

	test(now_with_supplied_datetime_rejects_invalid_offset, fail) :-
		sparql::query_at(sparql_test_store, 'ASK {}', dateTime(2026, 7, 1, 12, 0, 0, 841), _).

	test(now_with_supplied_datetime_rejects_invalid_date, fail) :-
		sparql::query_at(sparql_test_store, 'ASK {}', dateTime(2026, 2, 30, 12, 0, 0, 0), _).

	test(now_with_supplied_datetime_rejects_unbound_fields, fail) :-
		sparql::query_at(sparql_test_store, 'ASK {}', dateTime(2026, 7, _, 12, 0, 0, 0), _).

	test(now_with_supplied_datetime_and_base, deterministic(Result == ask(true))) :-
		sparql::query_at(sparql_test_store,
			'ASK { BIND(IRI("item") AS ?item) FILTER(?item = <http://e/item> && TZ(NOW()) = "Z") }',
			'http://e/', dateTime(2026, 7, 1, 10, 0, 0, 0), Result).

	test(now_with_supplied_datetime_in_update, deterministic(Result == ask(true))) :-
		sparql_test_store::clear,
		sparql::update_at(sparql_test_store,
			'INSERT { <http://e/s> <http://e/p> ?now } WHERE { BIND(NOW() AS ?now) }',
			dateTime(2026, 7, 1, 12, 0, 0, 120)),
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { <http://e/s> <http://e/p> ?now FILTER(?now = "2026-07-01T10:00:00Z"^^xsd:dateTime) }', Result).

	test(now_with_supplied_datetime_in_codes, deterministic(Result == ask(true))) :-
		atom_codes('ASK { FILTER(TZ(NOW()) = "+02:00") }', Query),
		sparql(codes)::query_at(sparql_test_codes_store, Query, dateTime(2026, 7, 1, 12, 0, 0, 120), Result).

	test(now_function_is_stable_during_query, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { BIND(NOW() AS ?first) BIND(NOW() AS ?second) FILTER(?first = ?second && DATATYPE(?first) = xsd:dateTime) }', Result).

	test(now_function_uses_os_date_time, deterministic) :-
		os::date_time(BeforeYear, BeforeMonth, BeforeDay, BeforeHours, BeforeMinutes, BeforeSeconds, _),
		sparql::query(sparql_test_store, 'SELECT (NOW() AS ?value) WHERE {}', select([[value-literal(Lexical, Datatype)]])),
		os::date_time(AfterYear, AfterMonth, AfterDay, AfterHours, AfterMinutes, AfterSeconds, _),
		Datatype == 'http://www.w3.org/2001/XMLSchema#dateTime',
		xsd_datatypes(atom)::value(dateTime, Lexical, DateTime),
		Before = dateTime(BeforeYear, BeforeMonth, BeforeDay, BeforeHours, BeforeMinutes, BeforeSeconds, none),
		After = dateTime(AfterYear, AfterMonth, AfterDay, AfterHours, AfterMinutes, AfterSeconds, none),
		(	Before @=< After ->
			Before @=< DateTime,
			DateTime @=< After
		;	(	Before @=< DateTime
			;	DateTime @=< After
			)
		).

	test(uuid_function_returns_distinct_iris, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { BIND(UUID() AS ?first) BIND(UUID() AS ?second) FILTER(ISIRI(?first) && ?first != ?second) }', Result).

	test(struuid_function_returns_uuid_string, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'ASK { BIND(STRUUID() AS ?uuid) FILTER(STRLEN(?uuid) = 36) }', Result).

	test(rand_function_returns_double_in_range, deterministic(Result == ask(true))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> ASK { BIND(RAND() AS ?number) FILTER(DATATYPE(?number) = xsd:double && ?number >= 0.0 && ?number < 1.0) }', Result).

	test(md5_function, deterministic(Result == select([
		[value-literal('900150983cd24fb0d6963f7d28e17f72', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store, 'SELECT (MD5("abc") AS ?value) WHERE {}', Result).

	test(md5_function_uses_utf8, deterministic(Result == select([
		[value-literal(Expected, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		atom_codes('66ddcd97cfdeabb2f6fb8a999b4bc76f', Expected),
		codes_query('SELECT (MD5("\\u00E9") AS ?value) WHERE {}', Result).

	test(sha1_function, deterministic(Result == select([
		[value-literal('a9993e364706816aba3e25717850c26c9cd0d89d', 'http://www.w3.org/2001/XMLSchema#string')]
	])), [condition(current_object(sha1))]) :-
		sparql::query(sparql_test_store, 'SELECT (SHA1("abc") AS ?value) WHERE {}', Result).

	test(sha256_function, deterministic(Result == select([
		[value-literal('ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad', 'http://www.w3.org/2001/XMLSchema#string')]
	])), [condition(current_object(sha256))]) :-
		sparql::query(sparql_test_store, 'SELECT (SHA256("abc") AS ?value) WHERE {}', Result).

	test(sha384_function, deterministic(Result == select([
		[value-literal('cb00753f45a35e8bb5a03d699ac65007272c32ab0eded1631a8b605a43ff5bed8086072ba1e7cc2358baeca134c825a7', 'http://www.w3.org/2001/XMLSchema#string')]
	])), [condition(current_object(sha384))]) :-
		sparql::query(sparql_test_store, 'SELECT (SHA384("abc") AS ?value) WHERE {}', Result).

	test(sha512_function, deterministic(Result == select([
		[value-literal('ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f', 'http://www.w3.org/2001/XMLSchema#string')]
	])), [condition(current_object(sha512))]) :-
		sparql::query(sparql_test_store, 'SELECT (SHA512("abc") AS ?value) WHERE {}', Result).

	test(ucase_expands_unicode_and_preserves_language, deterministic(Result == ask(true))) :-
		codes_query(
			'ASK { FILTER(UCASE("stra\\u00DFe"@de) = "STRASSE"@de) }', Result).

	test(lcase_uses_unicode_final_sigma, deterministic(Result == ask(true))) :-
		codes_query(
			'ASK { FILTER(LCASE("\\u039F\\u03A3") = "\\u03BF\\u03C2") }', Result).

	test(ucase_supplementary_character, deterministic(Result == ask(true))) :-
		codes_query(
			'ASK { FILTER(UCASE("\\U00010428") = "\\U00010400") }', Result).

	test(encode_for_uri_utf8_and_reserved_characters, deterministic(Result == select([
		[value-literal(Expected, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		atom_codes('a%20%2F%C3%A9', Expected),
		codes_query(
			'SELECT (ENCODE_FOR_URI("a /\\u00E9") AS ?value) WHERE {}', Result).

	test(encode_for_uri_language_tagged_string, deterministic(Result == select([
		[value-literal('Los%20Angeles', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT (ENCODE_FOR_URI("Los Angeles"@en) AS ?value) WHERE {}', Result).

	test(substr_preserves_language_and_counts_characters, deterministic(Result == ask(true))) :-
		codes_query(
			'ASK { FILTER(SUBSTR("a\\u00E9\\u65E5z"@fr, 2, 2) = "\\u00E9\\u65E5"@fr) }', Result).

	test(substr_rounds_positions, deterministic(Result == select([
		[value-literal('234', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'SELECT (SUBSTR("12345", 1.5, 2.6) AS ?value) WHERE {}', Result).

	test(substr_nan_start_is_empty, deterministic(Result == select([
		[value-literal('', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (SUBSTR("abc", "NaN"^^xsd:double) AS ?value) WHERE {}', Result).

	test(cast_string_to_integer, deterministic(Result == select([
		[value-literal('42', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:integer("42") AS ?value) WHERE {}', Result).

	test(cast_float_equivalent_input_lexical_forms, deterministic(Result == select([
		[first-literal('0', 'http://www.w3.org/2001/XMLSchema#float'), second-literal('0', 'http://www.w3.org/2001/XMLSchema#float')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:float("0.0") AS ?first) (xsd:float("0") AS ?second) WHERE {}', Result).

	test(cast_double_equivalent_input_lexical_forms, deterministic(Result == select([
		[first-literal('1', 'http://www.w3.org/2001/XMLSchema#double'), second-literal('1', 'http://www.w3.org/2001/XMLSchema#double')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:double("1.0") AS ?first) (xsd:double("1E0") AS ?second) WHERE {}', Result).

	test(cast_decimal_integral_string_value, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:decimal("1.0") AS ?value) WHERE {}', Result).

	test(cast_decimal_to_integer_truncates_towards_zero, deterministic(Result == select([
		[value-literal('-2', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:integer(-2.9) AS ?value) WHERE {}', Result).

	test(cast_integer_to_integer, deterministic(Result == select([
		[value-literal('42', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:integer(42) AS ?value) WHERE {}', Result).

	test(cast_derived_integer_from_string, deterministic(Result == select([
		[value-literal('-128', 'http://www.w3.org/2001/XMLSchema#byte')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:byte(" -128 ") AS ?value) WHERE {}', Result).

	test(cast_derived_integer_from_decimal, deterministic(Result == select([
		[value-literal('2', 'http://www.w3.org/2001/XMLSchema#unsignedByte')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:unsignedByte(2.9) AS ?value) WHERE {}', Result).

	test(cast_derived_integer_from_boolean, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#positiveInteger')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:positiveInteger(true) AS ?value) WHERE {}', Result).

	test(cast_derived_integer_out_of_range_is_unbound, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:byte(128) AS ?value) WHERE {}', Result).

	test(cast_derived_integer_boolean_out_of_range_is_unbound, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:positiveInteger(false) AS ?value) WHERE {}', Result).

	test(cast_derived_integer_invalid_lexical_is_unbound, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:unsignedByte("-1") AS ?value) WHERE {}', Result).

	test(cast_derived_integer_nonfinite_is_unbound, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:short("NaN"^^xsd:double) AS ?value) WHERE {}', Result).

	test(cast_invalid_lexical_form_is_unbound, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:integer("no") AS ?value) WHERE {}', Result).

	test(cast_string_collapses_xml_whitespace, deterministic(Result == select([
		[value-literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:boolean(" \\t1\\n ") AS ?value) WHERE {}', Result).

	test(cast_iri_to_string, deterministic(Result == select([
		[value-literal('http://e/value', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:string(<http://e/value>) AS ?value) WHERE {}', Result).

	test(cast_derived_integer_to_string, deterministic(Result == select([
		[value-literal('12', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:string("+012"^^xsd:byte) AS ?value) WHERE {}', Result).

	test(cast_decimal_integer_value_to_string, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:string(1.0) AS ?value) WHERE {}', Result).

	test(cast_double_to_string_uses_decimal_notation, deterministic(Result == select([
		[value-literal('0.00125', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:string(1.25E-3) AS ?value) WHERE {}', Result).

	test(cast_negative_zero_to_string, deterministic(Result == select([
		[value-literal('-0', 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:string("-0"^^xsd:double) AS ?value) WHERE {}', Result).

	test(cast_boolean_to_decimal, deterministic(Result == select([
		[value-literal('1', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:decimal(true) AS ?value) WHERE {}', Result).

	test(cast_double_infinity_to_float, deterministic(Result == select([
		[value-literal('INF', 'http://www.w3.org/2001/XMLSchema#float')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:float("INF"^^xsd:double) AS ?value) WHERE {}', Result).

	test(cast_double_to_decimal, deterministic(Result == select([
		[value-literal('1.25', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:decimal(1.25E0) AS ?value) WHERE {}', Result).

	test(cast_negative_zero_to_decimal, deterministic(Result == select([
		[value-literal('0', 'http://www.w3.org/2001/XMLSchema#decimal')]
	]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:decimal("-0"^^xsd:double) AS ?value) WHERE {}', Result).

	test(cast_nonfinite_to_decimal_is_unbound, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:decimal("INF"^^xsd:double) AS ?value) WHERE {}', Result).

	test(cast_nonfinite_to_integer_is_unbound, deterministic(Result == select([[]]))) :-
		sparql::query(sparql_test_store,
			'PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT (xsd:integer("NaN"^^xsd:double) AS ?value) WHERE {}', Result).

	test(dataset_from_selects_default_graph, deterministic(Result == select([
		[subject-iri('http://e/c')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?subject FROM <http://e/graph> WHERE { ?subject <http://e/knows> <http://e/a> }', Result).

	test(dataset_from_named_has_empty_default_graph, deterministic(Result == ask(false))) :-
		fixture,
		sparql::query(sparql_test_store,
			'ASK FROM NAMED <http://e/graph> WHERE { ?subject <http://e/knows> <http://e/a> }', Result).

	test(dataset_from_named_limits_graphs, deterministic(Result == select([
		[graph-iri('http://e/graph')]
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'SELECT ?graph FROM NAMED <http://e/graph> WHERE { GRAPH ?graph { ?s ?p ?o } }', Result).

	test(dataset_from_merges_duplicate_triples, deterministic(Result == select([
		[subject-iri('http://e/c')]
	]))) :-
		fixture,
		sparql_test_store::add(q(iri('http://e/c'), iri('http://e/knows'), iri('http://e/a'), iri('http://e/other'))),
		sparql::query(sparql_test_store,
			'SELECT ?subject FROM <http://e/graph> FROM <http://e/other> WHERE { ?subject <http://e/knows> <http://e/a> }', Result).

	test(dataset_from_renames_blank_nodes_per_source, deterministic(Result == ask(false))) :-
		fixture,
		sparql_test_store::add(q(bnode(shared), iri('http://e/p'), iri('http://e/a'), iri('http://e/first'))),
		sparql_test_store::add(q(bnode(shared), iri('http://e/q'), iri('http://e/b'), iri('http://e/second'))),
		sparql::query(sparql_test_store,
			'ASK FROM <http://e/first> FROM <http://e/second> WHERE { ?s <http://e/p> <http://e/a>; <http://e/q> <http://e/b> }', Result).

	test(dataset_construct_uses_default_graph, deterministic(Result == construct([
		t(iri('http://e/c'), iri('http://e/knows'), iri('http://e/a'))
	]))) :-
		fixture,
		sparql::query(sparql_test_store,
			'CONSTRUCT { ?s ?p ?o } FROM <http://e/graph> WHERE { ?s ?p ?o }', Result).

	test(update_using_evaluates_selected_default_graph, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'INSERT { ?s <http://e/copied> ?o } USING <http://e/graph> WHERE { ?s <http://e/knows> ?o }'),
		sparql_test_store::match(t(iri('http://e/c'), iri('http://e/copied'), iri('http://e/a'))),
		\+ sparql_test_store::match(t(iri('http://e/b'), iri('http://e/copied'), _)).

	test(update_using_named_exposes_only_selected_graphs, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'INSERT { ?s <http://e/copied> ?o } USING NAMED <http://e/graph> WHERE { GRAPH ?g { ?s <http://e/knows> ?o } }'),
		sparql_test_store::match(t(iri('http://e/c'), iri('http://e/copied'), iri('http://e/a'))).

	test(update_with_using_selects_source_and_target_independently, deterministic) :-
		fixture,
		sparql::update(sparql_test_store,
			'WITH <http://e/empty> INSERT { ?s <http://e/copied> ?o } USING <http://e/graph> WHERE { ?s <http://e/knows> ?o }'),
		sparql_test_store::match(q(iri('http://e/c'), iri('http://e/copied'), iri('http://e/a'), iri('http://e/empty'))).

	test(update_using_reserves_merged_blank_nodes, deterministic) :-
		fixture,
		sparql_test_store::add(q(bnode(source), iri('http://e/p'), iri('http://e/a'), iri('http://e/graph'))),
		sparql::update(sparql_test_store,
			'INSERT { ?s <http://e/copied> _:new } USING <http://e/graph> WHERE { ?s <http://e/p> <http://e/a> }'),
		sparql_test_store::match(t(bnode(Subject), iri('http://e/copied'), bnode(Object))),
		Subject \== Object.

	% auxiliary predicates

	codes_query(Text, Result) :-
		atom_codes(Text, Codes),
		sparql(codes)::query(sparql_test_codes_store, Codes, Result).

	atom_supports_null :-
		catch((atom_codes(Atom, [0]), atom_codes(Atom, Codes), Codes == [0]), _, fail).

	fixture :-
		sparql_test_store::clear,
		sparql_test_store::add_graph(iri('http://e/empty')),
		sparql_test_store::add_all([
			t(iri('http://e/a'), iri('http://e/knows'), iri('http://e/a')),
			t(iri('http://e/b'), iri('http://e/knows'), iri('http://e/b')),
			t(iri('http://e/b'), iri('http://e/name'), literal(bob, 'http://www.w3.org/2001/XMLSchema#string')),
			q(iri('http://e/c'), iri('http://e/knows'), iri('http://e/a'), iri('http://e/graph'))
		]).

:- end_object.
