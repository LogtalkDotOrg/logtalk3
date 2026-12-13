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
		date is 2026-12-07,
		comment is 'Unit tests for the "n_triples" library.'
	]).

	cover(n_triples(_)).
	cover(n_statements_grammar).
	cover(rdf_parser_common(_)).
	cover(rdf_serializer_common(_)).
	cover(rdf_lexical).
	cover(rdf_files).
	cover(rdf_options).

	:- uses(n_triples, [
		parse/2, parse/3, parse_to/3, serialize/2, serialize/3
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2
	]).

	:- uses(list, [
		append/3, length/2
	]).

	:- uses(user, [
		atomic_concat/3
	]).

	:- uses(integer, [
		between/3
	]).

	cleanup :-
		^^clean_file('test_files/output.nt'),
		^^clean_file('test_files/output_lines.nt').

	% syntax/1 tests

	test(n_triples_syntax_1_01, deterministic(Syntax == n_triples)) :-
		n_triples::syntax(Syntax).

	% parse/2 tests: documents

	test(n_triples_parse_2_01, deterministic(Statements == [])) :-
		parse(atom(''), Statements).

	test(n_triples_parse_2_02, deterministic(Statements == [])) :-
		parse(atom('# a comment\n\n   \t \n# another comment'), Statements).

	test(n_triples_parse_2_03, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))])) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> .'), Statements).

	test(n_triples_parse_2_04, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))])) :-
		parse(atom('<http://e/s><http://e/p><http://e/o>.'), Statements).

	test(n_triples_parse_2_05, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))])) :-
		parse(atom('  <http://e/s> \t <http://e/p>\t<http://e/o>   .   # comment\n'), Statements).

	test(n_triples_parse_2_06, deterministic(length(Statements, 1))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> . # comment at the end of the document'), Statements).

	test(n_triples_parse_2_07, deterministic(length(Statements, 2))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o1> .\r\n<http://e/s> <http://e/p> <http://e/o2> .\r\n'), Statements).

	test(n_triples_parse_2_08, deterministic(length(Statements, 2))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o1> .\r<http://e/s> <http://e/p> <http://e/o2> .'), Statements).

	% leading byte order mark
	test(n_triples_parse_2_09, deterministic(length(Statements, 1)), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('<http://e/s> <http://e/p> <http://e/o> .', Codes),
		parse(codes([0xFEFF| Codes]), Statements).

	% parse/2 tests: blank nodes

	test(n_triples_parse_2_10, deterministic(Statements == [t(bnode(b1), iri('http://e/p'), bnode(b2)), t(bnode(b2), iri('http://e/p'), bnode(b1))])) :-
		parse(atom('_:x <http://e/p> _:y .\n_:y <http://e/p> _:x .'), Statements).

	test(n_triples_parse_2_11, deterministic(Statements == [t(bnode(b1), iri('http://e/p'), bnode(b1))])) :-
		parse(atom('_:a.b-c_1 <http://e/p> _:a.b-c_1 .'), Statements).

	% labels with full stops: the last full stop terminates the statement
	test(n_triples_parse_2_12, deterministic(Statements == [t(bnode(b1), iri('http://e/p'), bnode(b2))])) :-
		parse(atom('_:1a.b <http://e/p> _:o.'), Statements).

	test(n_triples_parse_2_13, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), bnode(b1))])) :-
		parse(atom('<http://e/s> <http://e/p> _:o.'), Statements).

	% parse/2 tests: literals

	test(n_triples_parse_2_14, deterministic(Object == literal(abc, 'http://www.w3.org/2001/XMLSchema#string'))) :-
		parse(atom('<http://e/s> <http://e/p> "abc" .'), [t(_, _, Object)]).

	test(n_triples_parse_2_15, deterministic(Object == literal('', 'http://www.w3.org/2001/XMLSchema#string'))) :-
		parse(atom('<http://e/s> <http://e/p> "" .'), [t(_, _, Object)]).

	test(n_triples_parse_2_16, deterministic(Object == lang_literal(abc, 'en-us'))) :-
		parse(atom('<http://e/s> <http://e/p> "abc"@en-US .'), [t(_, _, Object)]).

	test(n_triples_parse_2_17, deterministic(Object == dir_lang_literal(abc, ar, rtl))) :-
		parse(atom('<http://e/s> <http://e/p> "abc"@AR--rtl .'), [t(_, _, Object)]).

	test(n_triples_parse_2_18, deterministic(Object == dir_lang_literal(abc, 'pt-br', ltr))) :-
		parse(atom('<http://e/s> <http://e/p> "abc"@pt-BR--ltr .'), [t(_, _, Object)]).

	test(n_triples_parse_2_19, deterministic(Object == literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		parse(atom('<http://e/s> <http://e/p> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .'), [t(_, _, Object)]).

	test(n_triples_parse_2_20, deterministic(Object == literal('1', 'http://www.w3.org/2001/XMLSchema#string'))) :-
		parse(atom('<http://e/s> <http://e/p> "1"^^<http://www.w3.org/2001/XMLSchema#string> .'), [t(_, _, Object)]).

	test(n_triples_parse_2_21, deterministic(Codes == [9, 8, 10, 13, 12, 34, 39, 92])) :-
		parse(atom('<http://e/s> <http://e/p> "\\t\\b\\n\\r\\f\\"\\\'\\\\" .'), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes).

	test(n_triples_parse_2_22, deterministic(Codes == [233, 0x1F600, 0x10FFFF]), [condition(current_logtalk_flag(unicode, full))]) :-
		parse(atom('<http://e/s> <http://e/p> "\\u00e9\\U0001F600\\U0010FFFF" .'), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes).

	test(n_triples_parse_2_24, deterministic(Codes == [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0xE9, 0x1F600]), [condition(current_logtalk_flag(unicode, full))]) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/\\u00E9\\U0001F600> .'), [t(_, _, iri(IRI))]),
		atom_codes(IRI, Codes).

	test(n_triples_parse_2_90, deterministic(Codes == [0'c, 0'a, 0'f, 0xE9, 32, 0x20AC, 0x1F600]), [condition(current_logtalk_flag(unicode, full))]) :-
		^^file_path('test_files/unicode.nt', Path),
		parse(file(Path), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes).

	test(n_triples_parse_2_23, deterministic(Codes == [0'a, 32, 0'#, 0'<, 0'>, 0'., 0'\\])) :-
		parse(atom('<http://e/s> <http://e/p> "a #<>.\\\\" .'), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes).

	test(n_triples_parse_2_25, deterministic) :-
		parse(atom('<http://e/s> <http://e/p> "\\u00e9" .'), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes),
		( (current_logtalk_flag(prolog_dialect, gnu); current_logtalk_flag(prolog_dialect, eclipse)) ->
			Codes == [195, 169]
		; Codes == [233]
		).

	% parse/2 tests: triple terms

	test(n_triples_parse_2_26, deterministic(Object == triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), [t(_, _, Object)]).

	test(n_triples_parse_2_27, deterministic(Object == triple_term(bnode(b1), iri('http://e/b'), triple_term(iri('http://e/a'), iri('http://e/b'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'))))) :-
		parse(atom('<http://e/s> <http://e/p> <<(_:x <http://e/b> <<( <http://e/a> <http://e/b> "x" )>> )>> .'), [t(_, _, Object)]).

	test(n_triples_parse_2_28, deterministic(Object == triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))) :-
		parse(atom('<http://e/s> <http://e/p> <<(<http://e/a><http://e/b><http://e/c>)>> .'), [t(_, _, Object)]).

	test(n_triples_parse_2_29, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <<( "x" <http://e/b> <http://e/c> )>> .'), _).

	test(n_triples_parse_2_30, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<<( <http://e/a> <http://e/b> <http://e/c> )>> <http://e/p> <http://e/o> .'), _).

	test(n_triples_parse_2_31, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> ) .'), _).

	% parse/2 tests: version directive

	test(n_triples_parse_2_32, deterministic(length(Statements, 1))) :-
		parse(atom('VERSION "1.2"\n<http://e/s> <http://e/p> <http://e/o> .\n'), Statements).

	test(n_triples_parse_2_33, deterministic(length(Statements, 1))) :-
		parse(atom('VERSION "1.2-basic" # comment\n<http://e/s> <http://e/p> <http://e/o> .\n'), Statements).

	test(n_triples_parse_2_34, deterministic(length(Statements, 2))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> .\nVERSION "1.1"\n<http://e/s> <http://e/p> <http://e/o2> .\n'), Statements).

	test(n_triples_parse_2_35, deterministic(length(Statements, 0))) :-
		parse(atom('VERSION "1.2"'), Statements).

	test(n_triples_parse_2_36, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('VERSION "2.0"\n'), _).

	test(n_triples_parse_2_37, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('version "1.2"\n'), _).

	test(n_triples_parse_2_38, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('VERSION 1.2\n'), _).

	test(n_triples_parse_2_39, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('@version "1.2" .\n'), _).

	test(n_triples_parse_2_40, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('VERSION "1.2" .\n'), _).

	test(n_triples_parse_2_41, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.1"\n<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .\n'), _).

	test(n_triples_parse_2_42, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.1"\n<http://e/s> <http://e/p> "x"@en--ltr .\n'), _).

	test(n_triples_parse_2_43, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.2-basic"\n<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .\n'), _).

	test(n_triples_parse_2_44, deterministic(length(Statements, 1))) :-
		parse(atom('VERSION "1.2-basic"\n<http://e/s> <http://e/p> "x"@en--ltr .\n'), Statements).

	% parse/3 tests: options

	test(n_triples_parse_3_01, deterministic(Statements == [t(bnode(x1), iri('http://e/p'), bnode(x2))])) :-
		parse(atom('_:a <http://e/p> _:b .'), Statements, [bnode_prefix(x)]).

	test(n_triples_parse_3_02, deterministic(Statements == [t(bnode(a), iri('http://e/p'), bnode(b))])) :-
		parse(atom('_:a <http://e/p> _:b .'), Statements, [bnode_labels(keep)]).

	test(n_triples_parse_3_03, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), _, [version('1.1')]).

	test(n_triples_parse_3_04, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"@en--ltr .'), _, [version('1.1')]).

	test(n_triples_parse_3_05, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), _, [version('1.2-basic')]).

	test(n_triples_parse_3_06, deterministic(length(Statements, 1))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), Statements, [version('1.2')]).

	% an explicit version option takes precedence over the version directive
	test(n_triples_parse_3_07, deterministic(length(Statements, 1))) :-
		parse(atom('VERSION "1.1"\n<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), Statements, [version('1.2')]).

	test(n_triples_parse_3_08, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<s> <p> <o> .'), _).

	test(n_triples_parse_3_09, deterministic(Statements == [t(iri(s), iri(p), iri(o))])) :-
		parse(atom('<s> <p> <o> .'), Statements, [validate_iris(false)]).

	test(n_triples_parse_3_10, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "abc"^^<http://www.w3.org/2001/XMLSchema#integer> .'), _, [validate_datatypes(true)]).

	test(n_triples_parse_3_11, deterministic(length(Statements, 1))) :-
		parse(atom('<http://e/s> <http://e/p> "abc"^^<http://www.w3.org/2001/XMLSchema#integer> .'), Statements).

	test(n_triples_parse_3_12, deterministic(length(Statements, 1))) :-
		parse(atom('<http://e/s> <http://e/p> "12"^^<http://www.w3.org/2001/XMLSchema#integer> .'), Statements, [validate_datatypes(true)]).

	test(n_triples_parse_3_13, error(instantiation_error)) :-
		parse(atom(''), _, _).

	test(n_triples_parse_3_14, error(type_error(list, foo))) :-
		parse(atom(''), _, foo).

	test(n_triples_parse_3_15, error(domain_error(option, foo(bar)))) :-
		parse(atom(''), _, [foo(bar)]).

	test(n_triples_parse_3_16, error(domain_error(option, version(foo)))) :-
		parse(atom(''), _, [version(foo)]).

	test(n_triples_parse_3_17, error(domain_error(option, bnode_labels(foo)))) :-
		parse(atom(''), _, [bnode_labels(foo)]).

	test(n_triples_parse_3_18, error(domain_error(option, base(foo)))) :-
		parse(atom(''), _, [base(foo)]).

	test(n_triples_parse_3_19, error(domain_error(option, bnode_prefix('a b')))) :-
		parse(atom(''), _, [bnode_prefix('a b')]).

	% parse/2-3 tests: sources

	test(n_triples_parse_2_45, deterministic(length(Statements, 3))) :-
		^^file_path('test_files/sample.nt', Path),
		parse(file(Path), Statements).

	test(n_triples_parse_2_46, deterministic(Statements == Statements0)) :-
		^^file_path('test_files/sample.nt', Path),
		parse(file(Path), Statements0),
		open(Path, read, Stream),
		parse(stream(Stream), Statements),
		close(Stream).

	test(n_triples_parse_2_47, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))])) :-
		atom_codes('<http://e/s> <http://e/p> <http://e/o> .', Codes),
		parse(codes(Codes), Statements).

	test(n_triples_parse_2_48, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))])) :-
		atom_chars('<http://e/s> <http://e/p> <http://e/o> .', Chars),
		parse(chars(Chars), Statements).

	test(n_triples_parse_2_49, error(instantiation_error)) :-
		parse(_, _).

	test(n_triples_parse_2_50, error(type_error(compound, foo))) :-
		parse(foo, _).

	test(n_triples_parse_2_51, error(domain_error(rdf_source, foo(bar)))) :-
		parse(foo(bar), _).

	test(n_triples_parse_2_52, error(domain_error(rdf_source, foo(bar, baz)))) :-
		parse(foo(bar, baz), _).

	test(n_triples_parse_2_53, error(instantiation_error)) :-
		parse(file(_), _).

	test(n_triples_parse_2_54, error(type_error(atom, 1))) :-
		parse(atom(1), _).

	test(n_triples_parse_2_55, error(type_error(list(character_code), foo))) :-
		parse(codes(foo), _).

	test(n_triples_parse_2_56, error(existence_error(_, _))) :-
		^^file_path('test_files/non_existing.nt', Path),
		parse(file(Path), _).

	% parse/2 tests: syntax errors with positions

	test(n_triples_parse_2_57, error(syntax_error(rdf(1, 1, _)))) :-
		parse(atom('x <http://e/p> <http://e/o> .'), _).

	test(n_triples_parse_2_58, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> .\n<http://e/s> <http://e/p> .\n'), _).

	test(n_triples_parse_2_59, error(syntax_error(rdf(3, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> .\r\n<http://e/s> <http://e/p> <http://e/o> .\r\nfoo'), _).

	test(n_triples_parse_2_60, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o>'), _).

	test(n_triples_parse_2_61, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> . <http://e/s> <http://e/p> <http://e/o> .'), _).

	test(n_triples_parse_2_62, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('"s" <http://e/p> <http://e/o> .'), _).

	test(n_triples_parse_2_63, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> _:p <http://e/o> .'), _).

	test(n_triples_parse_2_64, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "unterminated .'), _).

	test(n_triples_parse_2_65, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "a\nb" .'), _).

	test(n_triples_parse_2_66, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "\\x" .'), _).

	test(n_triples_parse_2_67, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "\\u00G0" .'), _).

	test(n_triples_parse_2_68, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "\\uD800" .'), _).

	test(n_triples_parse_2_69, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "\\U00110000" .'), _).

	test(n_triples_parse_2_70, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/a b> .'), _).

	test(n_triples_parse_2_71, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/\\u0020> .'), _).

	test(n_triples_parse_2_72, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/unterminated .'), _).

	test(n_triples_parse_2_73, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"@ .'), _).

	test(n_triples_parse_2_74, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"@en- .'), _).

	test(n_triples_parse_2_75, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"@en--up .'), _).

	test(n_triples_parse_2_76, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"@toolongsubtag .'), _).

	test(n_triples_parse_2_77, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"^^"y" .'), _).

	test(n_triples_parse_2_78, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"^^<s> .'), _).

	test(n_triples_parse_2_79, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"^^<http://www.w3.org/1999/02/22-rdf-syntax-ns#langString> .'), _).

	test(n_triples_parse_2_80, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('_: <http://e/p> <http://e/o> .'), _).

	test(n_triples_parse_2_81, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('_:-a <http://e/p> <http://e/o> .'), _).

	test(n_triples_parse_2_82, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> . garbage'), _).

	test(n_triples_parse_2_83, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> <http://e/g> .'), _).

	test(n_triples_parse_2_84, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p>'), _).

	test(n_triples_parse_2_85, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/\\x> .'), _).

	test(n_triples_parse_2_86, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"@en-- .'), _).

	test(n_triples_parse_2_87, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"@en--ltr--rtl .'), _).

	% white space is allowed between the lexical form and the language tag or datatype
	test(n_triples_parse_2_88, deterministic(Object == lang_literal(x, en))) :-
		parse(atom('<http://e/s> <http://e/p> "x" \t@en .'), [t(_, _, Object)]).

	test(n_triples_parse_2_89, deterministic(Object == literal('1', 'http://e/dt'))) :-
		parse(atom('<http://e/s> <http://e/p> "1" ^^ <http://e/dt> .'), [t(_, _, Object)]).

	% syntax errors are reported at the start of the offending token

	test(n_triples_parse_2_91, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/a b> .'), _).

	test(n_triples_parse_2_92, error(syntax_error(rdf(2, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> .\n<http://e/s> <http://e/p> "a"@1 .'), _).

	test(n_triples_parse_2_93, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "abc'), _).

	test(n_triples_parse_2_94, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> _: .'), _).

	test(n_triples_parse_2_95, error(syntax_error(rdf(1, 1, _)))) :-
		parse(atom('<http://e/s\\u0020> <http://e/p> <http://e/o> .'), _).

	test(n_triples_parse_2_96, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "1"^^<relative> .'), _).

	% parse_to/3 tests

	test(n_triples_parse_to_3_01, deterministic(Events == [begin, statement(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))), end])) :-
		parse_to(atom('<http://e/s> <http://e/p> <http://e/o> .'), nt_test_handler, []),
		nt_test_handler::events(Events).

	test(n_triples_parse_to_3_02, deterministic(Events == [begin, version('1.2'), statement(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))), end])) :-
		parse_to(atom('VERSION "1.2"\n<http://e/s> <http://e/p> <http://e/o> .'), nt_test_handler, []),
		nt_test_handler::events(Events).

	test(n_triples_parse_to_3_03, deterministic(Events == [begin, version('1.1'), end])) :-
		parse_to(atom(''), nt_test_handler, [version('1.1')]),
		nt_test_handler::events(Events).

	test(n_triples_parse_to_3_04, deterministic(Events == [begin])) :-
		catch(parse_to(atom('<http://e/s> <http://e/p> .'), nt_test_handler, []), error(syntax_error(_), _), true),
		nt_test_handler::events(Events).

	test(n_triples_parse_to_3_05, deterministic(length(Events, 5))) :-
		^^file_path('test_files/sample.nt', Path),
		parse_to(file(Path), nt_test_handler, []),
		nt_test_handler::events(Events).

	test(n_triples_parse_to_3_06, error(instantiation_error)) :-
		parse_to(atom(''), _, []).

	test(n_triples_parse_to_3_07, error(type_error(object_identifier, 1))) :-
		parse_to(atom(''), 1, []).

	test(n_triples_parse_to_3_08, error(existence_error(object, non_existing_handler))) :-
		parse_to(atom(''), non_existing_handler, []).

	test(n_triples_parse_to_3_09, error(instantiation_error)) :-
		parse_to(_, nt_test_handler, []).

	% serialize/2-3 tests

	test(n_triples_serialize_2_01, deterministic(Atom == '')) :-
		serialize(atom(Atom), []).

	test(n_triples_serialize_2_02, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))]).

	test(n_triples_serialize_2_03, deterministic(Atom == '_:b1 <http://e/p> _:b2 .\n')) :-
		serialize(atom(Atom), [t(bnode(b1), iri('http://e/p'), bnode(b2))]).

	test(n_triples_serialize_2_04, deterministic(Atom == '<http://e/s> <http://e/p> "abc" .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), literal(abc, 'http://www.w3.org/2001/XMLSchema#string'))]).

	test(n_triples_serialize_2_05, deterministic(Atom == '<http://e/s> <http://e/p> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))]).

	test(n_triples_serialize_2_06, deterministic(Atom == '<http://e/s> <http://e/p> "abc"@en-us .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), lang_literal(abc, 'en-us'))]).

	test(n_triples_serialize_2_07, deterministic(Atom == '<http://e/s> <http://e/p> "abc"@ar--rtl .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(abc, ar, rtl))]).

	test(n_triples_serialize_2_08, deterministic(Atom == '<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> _:c )>> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), bnode(c)))]).

	test(n_triples_serialize_2_09, deterministic(Atom == '<http://e/s> <http://e/p> "\\b\\t\\n\\f\\r\\"\\\\\\u0001\\u007F\\u000B" .\n')) :-
		atom_codes(Lexical, [8, 9, 10, 12, 13, 34, 92, 1, 127, 11]),
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))]).

	test(n_triples_null_literal_round_trip, true(Codes == [0, 0xE9])) :-
		Lexical = [0, 0xE9],
		Statements = [t(iri('http://e/s'), iri('http://e/p'), lang_literal(Lexical, en))],
		n_triples(codes)::serialize(codes(Serialized), Statements),
		n_triples(codes)::parse(codes(Serialized), [t(_, _, lang_literal(Parsed, en))]),
		Codes = Parsed.

	test(n_triples_codes_unicode_escape_round_trip, true(Statements == Parsed)) :-
		n_triples(codes)::parse(atom('<http://e/s> <http://e/p> "\\u0000\\U0001F600"@en .'), Statements),
		Statements = [t(_, _, lang_literal([0, 0x1F600], en))],
		n_triples(codes)::serialize(codes(Serialized), Statements),
		n_triples(codes)::parse(codes(Serialized), Parsed).

	test(n_triples_invalid_representation, error(domain_error(text_representation, invalid))) :-
		n_triples(invalid)::parse(atom(''), _).

	test(n_triples_codes_invalid_utf8, error(syntax_error(rdf(_, _, _))), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('<http://e/s> <http://e/p> "', Prefix),
		atom_codes('" .', Suffix),
		list::append(Prefix, [0xFF| Suffix], Document),
		n_triples(codes)::parse(codes(Document), _).

	test(n_triples_codes_invalid_utf8_in_comment, error(syntax_error(rdf(2, 4, 'invalid UTF-8'))), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		n_triples(codes)::parse(codes([0'#, 0'\n, 0'#, 0xC3, 0xA9, 0' , 0xFF, 0'\n]), _).

	test(n_triples_codes_invalid_utf8_after_bom, error(syntax_error(rdf(1, 2, 'invalid UTF-8'))), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		n_triples(codes)::parse(codes([0xEF, 0xBB, 0xBF, 0'#, 0xFF]), _).

	test(n_triples_codes_invalid_utf8_in_file, error(syntax_error(rdf(2, 3, 'invalid UTF-8'))), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		^^file_path('test_files/invalid-utf8.nt', Path),
		n_triples(codes)::parse(file(Path), _).

	test(n_triples_unbound_representation, error(instantiation_error)) :-
		n_triples(_)::serialize(codes(_), []).

	test(n_triples_chars_round_trip, true(Statements == Parsed)) :-
		Statements = [t(iri('http://e/s'), iri('http://e/p'), lang_literal([a, b], en))],
		n_triples(chars)::serialize(codes(Serialized), Statements),
		n_triples(chars)::parse(codes(Serialized), Parsed).

	test(n_triples_parse_file_null_literal, true(Codes == [0, 0xE9])) :-
		^^file_path('test_files/null-literal.txt', Path),
		n_triples(codes)::parse(file(Path), [t(_, _, lang_literal(Lexical, en))]),
		Codes = Lexical.

	test(n_triples_parse_file_bom_null_literal, true(Codes == [0, 0xE9])) :-
		^^file_path('test_files/null-literal-bom.txt', Path),
		n_triples(codes)::parse(file(Path), [t(_, _, lang_literal(Lexical, en))]),
		Codes = Lexical.

	test(n_triples_parse_binary_stream_null_literal, true(Codes == [0, 0xE9]), [condition(current_logtalk_flag(prolog_dialect, gnu))]) :-
		^^file_path('test_files/null-literal.txt', Path),
		open(Path, read, Stream, [type(binary)]),
		n_triples(codes)::parse(stream(Stream), [t(_, _, lang_literal(Lexical, en))]),
		close(Stream),
		Codes = Lexical.

	test(n_triples_parse_codes_null_literal, true(Codes == [0])) :-
		atom_codes('<http://e/s> <http://e/p> "', Prefix),
		atom_codes('"@en .', Suffix),
		append(Prefix, [0| Suffix], Input),
		n_triples(codes)::parse(codes(Input), [t(_, _, lang_literal(Lexical, en))]),
		Codes = Lexical.

	test(n_triples_serialize_2_10, deterministic(Codes == Expected), [condition(current_logtalk_flag(unicode, full))]) :-
		atom_codes(Lexical, [0'c, 0'a, 0'f, 0xE9, 0x1F600]),
		serialize(codes(Codes), [t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))]),
		atom_codes('<http://e/s> <http://e/p> "', Prefix),
		append(Prefix, [0'c, 0'a, 0'f, 0xE9, 0x1F600, 0'", 32, 0'., 10], Expected).

	test(n_triples_serialize_2_31, deterministic(Atom == '<http://e/s> <http://e/p> "\\uFFFE\\uFFFF" .\n'), [condition(current_logtalk_flag(unicode, full))]) :-
		atom_codes(Lexical, [0xFFFE, 0xFFFF]),
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))]).

	test(n_triples_serialize_2_20, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		^^file_path('test_files/output.nt', Path),
		atom_codes(Lexical, [0'c, 0'a, 0'f, 0xE9, 0x1F600]),
		Statements = [t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))],
		serialize(file(Path), Statements),
		parse(file(Path), Statements1),
		isomorphic(Statements, Statements1).

	test(n_triples_serialize_2_11, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)]).

	test(n_triples_serialize_2_12, error(domain_error(rdf_statement, q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))))) :-
		serialize(atom(_), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))]).

	test(n_triples_serialize_2_13, deterministic(Atom == '<http://e/a> <http://e/p> <http://e/o> .\n<http://e/b> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/b'), iri('http://e/p'), iri('http://e/o')), t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))], [order(sorted)]).

	test(n_triples_serialize_2_14, deterministic(Atom == '<http://e/b> <http://e/p> <http://e/o> .\n<http://e/a> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/b'), iri('http://e/p'), iri('http://e/o')), t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))]).

	test(n_triples_serialize_2_15, deterministic(Atom == 'VERSION "1.2"\n<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], [version('1.2')]).

	test(n_triples_serialize_2_16, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], [version('1.1')]).

	test(n_triples_serialize_2_17, error(domain_error(rdf_statement, t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(abc, ar, rtl))))) :-
		serialize(atom(_), [t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(abc, ar, rtl))], [version('1.1')]).

	test(n_triples_serialize_2_18, deterministic(Chars == ['<', a, '>', ' ', '<', b, '>', ' ', '<', c, '>', ' ', '.', '\n'])) :-
		serialize(chars(Chars), [t(iri(a), iri(b), iri(c))]).

	test(n_triples_serialize_2_19, deterministic(Atom == Atom0)) :-
		^^file_path('test_files/output.nt', Path),
		Statements = [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))],
		serialize(file(Path), Statements),
		parse(file(Path), Statements1),
		serialize(atom(Atom), Statements1),
		serialize(atom(Atom0), Statements).

	test(n_triples_serialize_2_21, error(instantiation_error)) :-
		serialize(_, []).

	test(n_triples_serialize_2_22, error(type_error(compound, foo))) :-
		serialize(foo, []).

	test(n_triples_serialize_2_23, error(domain_error(rdf_sink, foo(bar)))) :-
		serialize(foo(bar), []).

	test(n_triples_serialize_2_24, error(instantiation_error)) :-
		serialize(atom(_), _).

	test(n_triples_serialize_2_25, error(type_error(list, foo))) :-
		serialize(atom(_), foo).

	test(n_triples_serialize_2_26, error(instantiation_error)) :-
		serialize(atom(_), [_]).

	test(n_triples_serialize_2_27, error(instantiation_error)) :-
		serialize(atom(_), [t(iri(s), iri(p), _)]).

	test(n_triples_serialize_2_28, error(domain_error(rdf_statement, foo))) :-
		serialize(atom(_), [foo]).

	test(n_triples_serialize_2_29, error(domain_error(rdf_statement, t(literal(a, b), iri(p), iri(o))))) :-
		serialize(atom(_), [t(literal(a, b), iri(p), iri(o))]).

	% characters that cannot be part of IRIs are escaped
	test(n_triples_serialize_2_30, deterministic(Atom == '<http://e/a\\u0020b\\u003Ec\\u007F> <http://e/p> <http://e/o> .\n')) :-
		atom_codes(IRI, [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0'a, 32, 0'b, 0'>, 0'c, 127]),
		serialize(atom(Atom), [t(iri(IRI), iri('http://e/p'), iri('http://e/o'))]).

	test(n_triples_serialize_3_01, error(domain_error(option, foo(bar)))) :-
		serialize(atom(_), [], [foo(bar)]).

	test(n_triples_serialize_3_02, error(domain_error(option, order(foo)))) :-
		serialize(atom(_), [], [order(foo)]).

	test(n_triples_serialize_3_03, error(domain_error(option, version('1.2-basic')))) :-
		serialize(atom(_), [], [version('1.2-basic')]).

	test(n_triples_serialize_3_04, error(domain_error(option, prefixes(foo)))) :-
		serialize(atom(_), [], [prefixes(foo)]).

	test(n_triples_serialize_3_05, deterministic(Atom == '')) :-
		serialize(atom(Atom), [], [prefixes([ex-'http://example.org/']), pretty(true), base('http://example.org/')]).

	% parsing files and streams one line at a time

	test(n_triples_parse_lines_01, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o1')), t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2'))])) :-
		^^file_path('test_files/output_lines.nt', Path),
		% CRLF line breaks and a comment
		write_file(Path, [0'#, 32, 0'c, 13, 10, 0'<, 0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0's, 0'>, 32, 0'<, 0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0'p, 0'>, 32, 0'<, 0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0'o, 0'1, 0'>, 32, 0'., 13, 10, 13, 10, 0'<, 0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0's, 0'>, 32, 0'<, 0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0'p, 0'>, 32, 0'<, 0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0'o, 0'2, 0'>, 32, 0'.]),
		parse(file(Path), Statements).

	% a byte order mark
	test(n_triples_parse_lines_09, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))]), [condition(current_logtalk_flag(unicode, full))]) :-
		^^file_path('test_files/output_lines.nt', Path),
		atom_codes('<http://e/s> <http://e/p> <http://e/o> .\n', Codes),
		write_file(Path, [0xFEFF| Codes]),
		parse(file(Path), Statements).

	test(n_triples_parse_lines_02, deterministic(Statements1 == Statements2)) :-
		^^file_path('test_files/output_lines.nt', Path),
		lines_document(Atom),
		atom_codes(Atom, Codes),
		write_file(Path, Codes),
		parse(file(Path), Statements1),
		parse(atom(Atom), Statements2).

	test(n_triples_parse_lines_03, deterministic(Statements1 == Statements2)) :-
		^^file_path('test_files/output_lines.nt', Path),
		lines_document(Atom),
		atom_codes(Atom, Codes),
		write_file(Path, Codes),
		open(Path, read, Stream),
		parse(stream(Stream), Statements1),
		close(Stream),
		parse(atom(Atom), Statements2).

	% blank node labels are scoped to the document, not to the lines
	test(n_triples_parse_lines_04, deterministic(Subject1 == Subject2)) :-
		^^file_path('test_files/output_lines.nt', Path),
		lines_document(Atom),
		atom_codes(Atom, Codes),
		write_file(Path, Codes),
		parse(file(Path), [t(Subject1, _, _), _, t(Subject2, _, _)| _]).

	% a version directive applies to the lines that follow it
	test(n_triples_parse_lines_05, error(syntax_error(rdf(3, _, _)))) :-
		^^file_path('test_files/output_lines.nt', Path),
		atom_codes('VERSION "1.1"\n<http://e/s> <http://e/p> <http://e/o> .\n<http://e/s> <http://e/p> <<( <http://e/s> <http://e/p> <http://e/o> )>> .\n', Codes),
		write_file(Path, Codes),
		parse(file(Path), _).

	% the error positions are the same when parsing files and strings
	test(n_triples_parse_lines_06, deterministic(Error1 == Error2)) :-
		^^file_path('test_files/output_lines.nt', Path),
		Atom = '# comment\n\r\n<http://e/s> <http://e/p> <http://e/o> .\n   <http://e/s> <http://e/p> <http://e/o\n',
		atom_codes(Atom, Codes),
		write_file(Path, Codes),
		catch(parse(file(Path), _), error(Error1, _), true),
		catch(parse(atom(Atom), _), error(Error2, _), true),
		Error1 = syntax_error(rdf(4, _, _)).

	test(n_triples_parse_lines_07, deterministic(Count == 2001)) :-
		^^file_path('test_files/output_lines.nt', Path),
		findall(t(iri(IRI), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')), (between(1, 2001, N), atomic_concat('http://e/s', N, IRI), atomic_concat(x, N, Lexical)), Triples),
		serialize(file(Path), Triples),
		parse_to(file(Path), nt_count_handler, []),
		nt_count_handler::count(Count).

	% serializing in chunks of statements
	test(n_triples_parse_lines_08, deterministic(length(Events, 603))) :-
		^^file_path('test_files/output_lines.nt', Path),
		findall(t(iri(IRI), iri('http://e/p'), iri('http://e/o')), (between(1, 600, N), atomic_concat('http://e/s', N, IRI)), Triples),
		serialize(file(Path), Triples, [version('1.2')]),
		parse_to(file(Path), nt_test_handler, []),
		nt_test_handler::events(Events),
		Events = [begin, version('1.2')| _].

	test(n_triples_serialize_chunks_01, deterministic(Atom == Atom1)) :-
		^^file_path('test_files/output_lines.nt', Path),
		findall(t(iri(IRI), iri('http://e/p'), iri('http://e/o')), (between(1, 600, N), atomic_concat('http://e/s', N, IRI)), Triples),
		serialize(atom(Atom), Triples),
		serialize(file(Path), Triples),
		file_atom(Path, Atom1).

	test(n_triples_serialize_chunks_02, deterministic(Codes == '')) :-
		^^file_path('test_files/output_lines.nt', Path),
		serialize(file(Path), []),
		file_atom(Path, Codes).

	% round trip tests

	test(n_triples_round_trip_1_01, deterministic) :-
		^^file_path('test_files/sample.nt', Path),
		parse(file(Path), Statements0),
		serialize(atom(Atom), Statements0),
		parse(atom(Atom), Statements),
		isomorphic(Statements0, Statements).

	test(n_triples_round_trip_1_02, deterministic) :-
		parse(atom('_:a <http://e/p> _:b .\n_:b <http://e/p> "x\\ny"@en .\n_:b <http://e/q> <<( _:a <http://e/p> "1"^^<http://e/dt> )>> .\n'), Statements0),
		serialize(atom(Atom), Statements0, [order(sorted)]),
		parse(atom(Atom), Statements),
		isomorphic(Statements0, Statements).

	test(n_triples_round_trip_1_03, all(isomorphic(Triples, Triples1))) :-
		between(1, 30, N),
		arbitrary_triples(N, Triples),
		serialize(atom(Atom), Triples),
		parse(atom(Atom), Triples1).

	% the flat encoding of terms in facts (see the rdf_facts object) uses the N-Triples syntax

	test(n_triples_rdf_facts_01, all(Serialized == Document)) :-
		(	facts_object(Object)
		;	facts_invalid_object(Object)
		),
		rdf_facts::statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), Object)], [triple(_, _, Atom)], [terms(flat)]),
		atom_concat('<http://e/s> <http://e/p> ', Atom, Line0),
		atom_concat(Line0, ' .\n', Document),
		serialize(atom(Serialized), [t(iri('http://e/s'), iri('http://e/p'), Object)]).

	test(n_triples_rdf_facts_02, all(Parsed == Object)) :-
		facts_object(Object),
		rdf_facts::statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), Object)], [triple(_, _, Atom)], [terms(flat)]),
		atom_concat('<http://e/s> <http://e/p> ', Atom, Line0),
		atom_concat(Line0, ' .\n', Document),
		parse(atom(Document), [t(_, _, Parsed)], [bnode_labels(keep)]).

	% auxiliary predicates

	facts_object(iri('http://e/o')).
	facts_object(bnode(b1)).
	facts_object(literal(abc, 'http://www.w3.org/2001/XMLSchema#string')).
	facts_object(literal('', 'http://www.w3.org/2001/XMLSchema#string')).
	facts_object(literal('1', 'http://www.w3.org/2001/XMLSchema#integer')).
	facts_object(lang_literal(hello, en)).
	facts_object(lang_literal(hello, 'en-gb')).
	facts_object(dir_lang_literal(hello, ar, rtl)).
	facts_object(literal('a "b"\n\t\r\b\f\\ c', 'http://www.w3.org/2001/XMLSchema#string')).
	facts_object(literal('x y < > ( ) { }', 'http://e/datatype')).
	facts_object(triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))).
	facts_object(triple_term(bnode(x), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), lang_literal('a b', en)))).

	% IRIs with characters that are not allowed in IRIs are written using escape sequences by the
	% serializer but are rejected by the parser (the escaped characters are checked after decoding)
	facts_invalid_object(iri('http://e/a b')).
	facts_invalid_object(iri('http://e/<>"{}|^`\\')).

	arbitrary_triples(_, Triples) :-
		type::arbitrary(list(rdf_triple), Triples).

	write_file(Path, Codes) :-
		rdf_files::open_file(Path, write, Stream),
		write_codes(Codes, Stream),
		close(Stream).

	write_codes([], _).
	write_codes([Code| Codes], Stream) :-
		put_code(Stream, Code),
		write_codes(Codes, Stream).

	file_atom(Path, Atom) :-
		rdf_files::file_to_codes(Path, Codes),
		atom_codes(Atom, Codes).

	lines_document('_:a <http://e/p> <http://e/o1> .\n# comment\n\n<http://e/s> <http://e/p> "x" .\n_:a <http://e/p> <http://e/o2> .\n').

:- end_object.
