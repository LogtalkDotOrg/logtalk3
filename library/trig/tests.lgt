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
		date is 2026-12-08,
		comment is 'Unit tests for the "trig" library.'
	]).

	cover(trig(_)).
	cover(trig_grammar).

	:- uses(trig, [
		parse/2, parse/3, parse_to/3, serialize/2, serialize/3
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2
	]).

	:- uses(list, [
		length/2, msort/2
	]).

	:- uses(integer, [
		between/3
	]).

	:- uses(user, [
		atomic_concat/3
	]).

	cleanup :-
		^^clean_file('test_files/output.trig').

	% syntax/1 tests

	test(codes_literal_round_trip, true(Statements == Parsed)) :-
		Statements = [q(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en), iri('http://e/g'))],
		trig(codes)::serialize(codes(Codes), Statements),
		trig(codes)::parse(codes(Codes), Parsed).

	test(trig_syntax_1_01, deterministic(Syntax == trig)) :-
		trig::syntax(Syntax).

	% parse/2-3 tests: default graph

	test(trig_parse_2_01, deterministic(Statements == [])) :-
		parse(atom(''), Statements).

	test(trig_parse_2_02, deterministic(Statements == [])) :-
		parse(atom('# comment\n\n  # another\n'), Statements).

	test(trig_parse_2_03, deterministic) :-
		parses_to('<s> <p> <o> .', [q(e(s), e(p), e(o), default)]).

	test(trig_parse_2_04, deterministic) :-
		parses_to('{ <s> <p> <o> . }', [q(e(s), e(p), e(o), default)]).

	test(trig_parse_2_05, deterministic) :-
		parses_to('{ <s> <p> <o> }', [q(e(s), e(p), e(o), default)]).

	test(trig_parse_2_06, deterministic) :-
		parses_to('{ }', []).

	test(trig_parse_2_07, deterministic) :-
		parses_to('{}', []).

	test(trig_parse_2_08, deterministic) :-
		parses_to('{ <s> <p> <o> ; <q> <v> , <w> ; . <s2> <p> <o> }', [
			q(e(s), e(p), e(o), default), q(e(s), e(q), e(v), default), q(e(s), e(q), e(w), default), q(e(s2), e(p), e(o), default)
		]).

	test(trig_parse_2_09, deterministic) :-
		parses_to('<s> <p> <o> . { <s> <p> <o2> } <s> <p> <o3> .', [
			q(e(s), e(p), e(o), default), q(e(s), e(p), e(o2), default), q(e(s), e(p), e(o3), default)
		]).

	% named graphs

	test(trig_parse_2_10, deterministic) :-
		parses_to('<g> { <s> <p> <o> . }', [q(e(s), e(p), e(o), e(g))]).

	test(trig_parse_2_11, deterministic) :-
		parses_to('<g> { <s> <p> <o> }', [q(e(s), e(p), e(o), e(g))]).

	test(trig_parse_2_12, deterministic) :-
		parses_to('GRAPH <g> { <s> <p> <o> . }', [q(e(s), e(p), e(o), e(g))]).

	test(trig_parse_2_13, deterministic) :-
		parses_to('graph <g> { <s> <p> <o> . }', [q(e(s), e(p), e(o), e(g))]).

	test(trig_parse_2_14, deterministic) :-
		parses_to('GRAPH\n# comment\n<g>{<s> <p> <o>}', [q(e(s), e(p), e(o), e(g))]).

	test(trig_parse_2_15, deterministic) :-
		parses_to('_:g { <s> <p> <o> }', [q(e(s), e(p), e(o), bnode(g))]).

	test(trig_parse_2_16, deterministic) :-
		parses_to('GRAPH _:g { <s> <p> <o> }', [q(e(s), e(p), e(o), bnode(g))]).

	test(trig_parse_2_17, deterministic) :-
		parses_to('[] { <s> <p> <o> }', [q(e(s), e(p), e(o), bnode(g))]).

	test(trig_parse_2_18, deterministic) :-
		parses_to('[ \n # comment\n ] { <s> <p> <o> }', [q(e(s), e(p), e(o), bnode(g))]).

	test(trig_parse_2_19, deterministic) :-
		parses_to('GRAPH [] { <s> <p> <o> }', [q(e(s), e(p), e(o), bnode(g))]).

	test(trig_parse_2_20, deterministic) :-
		parses_to('<g> { } <g2> { <s> <p> <o> }', [q(e(s), e(p), e(o), e(g2))]).

	test(trig_parse_2_21, deterministic) :-
		parses_to('<g1> { <s> <p> <o> } <g2> { <s> <p> <o> } <g1> { <s> <p> <o2> }', [
			q(e(s), e(p), e(o), e(g1)), q(e(s), e(p), e(o), e(g2)), q(e(s), e(p), e(o2), e(g1))
		]).

	test(trig_parse_2_22, deterministic) :-
		parses_to('@prefix ex: <http://e/ns#> . ex:g { ex:s ex:p ex:o }', [q(ns(s), ns(p), ns(o), ns(g))]).

	test(trig_parse_2_23, deterministic) :-
		parses_to('PREFIX ex: <http://e/ns#> GRAPH ex:g { ex:s ex:p ex:o }', [q(ns(s), ns(p), ns(o), ns(g))]).

	test(trig_parse_2_24, deterministic) :-
		parses_to('@base <http://e/base/> . <g> { <s> <p> <o> }', [q(iri('http://e/base/s'), iri('http://e/base/p'), iri('http://e/base/o'), iri('http://e/base/g'))]).

	% the same blank node label in different graphs is the same blank node
	test(trig_parse_2_25, deterministic) :-
		parse(atom('_:b <http://e/p> <http://e/o> . <http://e/g> { _:b <http://e/p> <http://e/o2> }'), [q(Subject1, _, _, default), q(Subject2, _, _, iri('http://e/g'))]),
		Subject1 == Subject2.

	test(trig_parse_2_26, deterministic) :-
		parse(atom('_:g { <http://e/s> <http://e/p> <http://e/o> } <http://e/s2> { _:g <http://e/p> <http://e/o> }'), [q(_, _, _, Graph), q(Subject, _, _, _)]),
		Graph == Subject.

	% Turtle constructs inside and outside graph blocks

	test(trig_parse_2_27, deterministic) :-
		parses_to('[ <p> <o> ] <q> <v> .', [q(bnode(b), e(p), e(o), default), q(bnode(b), e(q), e(v), default)]).

	test(trig_parse_2_28, deterministic) :-
		parses_to('[ <p> <o> ] .', [q(bnode(b), e(p), e(o), default)]).

	test(trig_parse_2_29, deterministic) :-
		parses_to('[] <p> <o> .', [q(bnode(b), e(p), e(o), default)]).

	test(trig_parse_2_30, deterministic) :-
		parses_to('( <a> ) <p> <o> .', [
			q(bnode(l), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), e(a), default),
			q(bnode(l), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'), default),
			q(bnode(l), e(p), e(o), default)
		]).

	test(trig_parse_2_31, deterministic) :-
		parses_to('<g> { [ <p> <o> ] <q> ( <a> ) . ( <b> ) <r> <v> }', [
			q(bnode(b), e(p), e(o), e(g)), q(bnode(b), e(q), bnode(l), e(g)),
			q(bnode(l), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), e(a), e(g)),
			q(bnode(l), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'), e(g)),
			q(bnode(m), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), e(b), e(g)),
			q(bnode(m), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'), e(g)),
			q(bnode(m), e(r), e(v), e(g))
		]).

	test(trig_parse_2_32, deterministic) :-
		parses_to('<g> { <s> a <C> ; <p> 1, true, "x"@en, "y"^^<http://e/dt> }', [
			q(e(s), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), e('C'), e(g)),
			q(e(s), e(p), int('1'), e(g)),
			q(e(s), e(p), literal(true, 'http://www.w3.org/2001/XMLSchema#boolean'), e(g)),
			q(e(s), e(p), lang_literal(x, en), e(g)),
			q(e(s), e(p), literal(y, 'http://e/dt'), e(g))
		]).

	% RDF 1.2

	test(trig_parse_2_33, deterministic) :-
		parses_to('VERSION "1.2" <g> { <s> <p> <<( <a> <b> <c> )>> }', [q(e(s), e(p), triple_term(e(a), e(b), e(c)), e(g))]).

	test(trig_parse_2_34, deterministic) :-
		parses_to('<< <a> <b> <c> >> <q> <v> .', [
			q(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(a), e(b), e(c)), default),
			q(bnode(r), e(q), e(v), default)
		]).

	test(trig_parse_2_35, deterministic) :-
		parses_to('<g> { << <a> <b> <c> ~ <r> >> <q> <v> }', [
			q(e(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(a), e(b), e(c)), e(g)),
			q(e(r), e(q), e(v), e(g))
		]).

	test(trig_parse_2_36, deterministic) :-
		parses_to('<g> { <s> <p> <o> {| <q> <v> |} }', [
			q(e(s), e(p), e(o), e(g)),
			q(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o)), e(g)),
			q(bnode(r), e(q), e(v), e(g))
		]).

	test(trig_parse_2_37, deterministic) :-
		parses_to('<g> { <s> <p> "x"@ar--rtl }', [q(e(s), e(p), dir_lang_literal(x, ar, rtl), e(g))]).

	test(trig_parse_2_38, deterministic) :-
		syntax_error_at('<g> { <s> <p> "x"@ar--rtl }', [version('1.1')], 1, 'directional language-tagged strings require RDF 1.2').

	test(trig_parse_2_39, deterministic) :-
		syntax_error_at('<g> { <s> <p> <<( <a> <b> <c> )>> }', [version('1.1')], 1, 'triple terms require RDF 1.2').

	% syntax errors

	test(trig_parse_2_40, deterministic) :-
		syntax_error_at('<g> { <s> <p> <o> .', [], 1, _).

	test(trig_parse_2_41, deterministic) :-
		syntax_error_at('<s> <p> <o>', [], 1, 'expected a full stop').

	test(trig_parse_2_42, deterministic) :-
		syntax_error_at('GRAPH <g> <s> <p> <o> .', [], 1, 'expected a left curly bracket').

	test(trig_parse_2_43, deterministic) :-
		syntax_error_at('GRAPH { <s> <p> <o> }', [], 1, _).

	test(trig_parse_2_44, deterministic) :-
		syntax_error_at('{ <s> <p> <o> } .', [], 1, _).

	test(trig_parse_2_45, deterministic) :-
		syntax_error_at('<g> { @prefix ex: <http://e/> . }', [], 1, _).

	test(trig_parse_2_46, deterministic) :-
		syntax_error_at('{ { <s> <p> <o> } }', [], 1, _).

	test(trig_parse_2_47, deterministic) :-
		syntax_error_at('<<( <a> <b> <c> )>> <p> <o> .', [], 1, 'a triple term cannot be a subject').

	test(trig_parse_2_48, deterministic) :-
		syntax_error_at('"literal" { <s> <p> <o> }', [], 1, _).

	test(trig_parse_2_49, deterministic) :-
		syntax_error_at('GRAPH [ <p> <o> ] { <s> <p> <o> }', [], 1, 'expected a graph name').

	test(trig_parse_2_50, deterministic) :-
		syntax_error_at('<g> {\n  <s> <p> <o> .\n  <s> <p> <o> <extra>\n}', [], 3, 'expected a full stop or a right curly bracket').

	test(trig_parse_2_56, deterministic) :-
		syntax_error_at('# comment\n<g> {\n  <s> <p> <o> .\n}\n<h> {\n  <s> <p>\n}', [], 7, _).

	% parse/2-3 tests: sources

	test(trig_parse_2_51, deterministic(length(Statements, 16))) :-
		^^file_path('test_files/sample.trig', Path),
		parse(file(Path), Statements).

	test(trig_parse_2_53, deterministic(Statements == Statements0)) :-
		^^file_path('test_files/sample.trig', Path),
		parse(file(Path), Statements0),
		open(Path, read, Stream),
		parse(stream(Stream), Statements),
		close(Stream).

	test(trig_parse_2_54, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))])) :-
		atom_codes('<http://e/g> { <http://e/s> <http://e/p> <http://e/o> }', Codes),
		parse(codes(Codes), Statements).

	test(trig_parse_2_55, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))])) :-
		atom_chars('<http://e/g> { <http://e/s> <http://e/p> <http://e/o> }', Chars),
		parse(chars(Chars), Statements).

	% parse_to/3 tests

	test(trig_parse_to_3_01, deterministic(Events == [begin, graph(iri('http://e/g')), statement(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))), end])) :-
		parse_to(atom('<http://e/g> { <http://e/s> <http://e/p> <http://e/o> }'), trig_test_handler, []),
		trig_test_handler::events(Events).

	% empty graph blocks are reported
	test(trig_parse_to_3_02, deterministic(Events == [begin, graph(iri('http://e/g1')), graph(bnode(b1)), end])) :-
		parse_to(atom('<http://e/g1> {} GRAPH [] { }'), trig_test_handler, []),
		trig_test_handler::events(Events).

	test(trig_parse_to_3_03, deterministic(Events == [begin, statement(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)), end])) :-
		parse_to(atom('{ <http://e/s> <http://e/p> <http://e/o> }'), trig_test_handler, []),
		trig_test_handler::events(Events).

	test(trig_parse_to_3_04, deterministic(Events == [begin, version('1.2'), prefix(ex, 'http://e/'), base('http://b/'), graph(iri('http://e/g')), end])) :-
		parse_to(atom('VERSION "1.2" @prefix ex: <http://e/> . @base <http://b/> . ex:g {}'), trig_test_handler, []),
		trig_test_handler::events(Events).

	test(trig_parse_to_3_05, deterministic(Count == 2)) :-
		parse_to(atom('<http://e/g> { <http://e/s> <http://e/p> <http://e/o> } <http://e/g2> { <http://e/s> <http://e/p> <http://e/o> }'), trig_basic_handler, []),
		trig_basic_handler::count(Count).

	% serialize/2-3 tests

	test(trig_serialize_2_01, deterministic(Atom == '')) :-
		serialize(atom(Atom), []).

	test(trig_serialize_2_02, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)]).

	test(trig_serialize_2_03, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))]).

	test(trig_serialize_2_04, deterministic(Atom == '<http://e/g> {\n<http://e/s> <http://e/p> <http://e/o> .\n}\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))]).

	test(trig_serialize_2_05, deterministic(Atom == '_:g {\n<http://e/s> <http://e/p> <http://e/o> .\n}\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode(g))]).

	test(trig_serialize_2_06, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o1> .\n<http://e/g> {\n<http://e/s> <http://e/p> <http://e/o2> .\n<http://e/s> <http://e/p> <http://e/o3> .\n}\n')) :-
		serialize(atom(Atom), [
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o1'), default),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2'), iri('http://e/g')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o3'), iri('http://e/g'))
		]).

	% the statements of a graph are grouped even when not consecutive and the default graph is written first
	test(trig_serialize_2_07, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o2> .\n<http://e/g> {\n<http://e/s> <http://e/p> <http://e/o1> .\n<http://e/s> <http://e/p> <http://e/o3> .\n}\n')) :-
		serialize(atom(Atom), [
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o1'), iri('http://e/g')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2'), default),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o3'), iri('http://e/g'))
		]).

	test(trig_serialize_2_08, deterministic(Atom == '@prefix ex: <http://e/> .\n\nex:s ex:p ex:o .\n<http://e/g> {\nex:s ex:p ex:o .\n}\n')) :-
		serialize(atom(Atom), [
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))
		], [prefixes([ex-'http://e/'])]).

	test(trig_serialize_2_09, deterministic(Atom == 'PREFIX ex: <http://e/>\n\n<http://e/g> {\nex:s ex:p ex:o .\n}\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))], [prefixes([ex-'http://e/']), directive_style(sparql)]).

	test(trig_serialize_2_10, deterministic(Atom == '@prefix ex: <http://e/> .\n\n<http://e/g> {\nex:s a ex:C ;\n    ex:p 1, 2 .\n}\n')) :-
		serialize(atom(Atom), [
			q(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/C'), iri('http://e/g')),
			q(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), iri('http://e/g')),
			q(iri('http://e/s'), iri('http://e/p'), literal('2', 'http://www.w3.org/2001/XMLSchema#integer'), iri('http://e/g'))
		], [prefixes([ex-'http://e/']), pretty(true)]).

	test(trig_serialize_2_11, deterministic(Atom == 'VERSION "1.2"\n<http://e/g> {\n<http://e/s> <http://e/p> <http://e/o> .\n}\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))], [version('1.2')]).

	test(trig_serialize_2_12, error(domain_error(rdf_statement, q(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(x, ar, rtl), default)))) :-
		serialize(atom(_), [q(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(x, ar, rtl), default)], [version('1.1')]).

	test(trig_serialize_2_13, deterministic(Atom == '<http://e/g1> {\n}\n<http://e/g2> {\n<http://e/s> <http://e/p> <http://e/o> .\n}\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g2'))], [empty_graphs([iri('http://e/g1'), iri('http://e/g2')]), order(sorted)]).

	test(trig_serialize_2_14, deterministic(Atom == '<http://e/g> {\n}\n')) :-
		serialize(atom(Atom), [], [empty_graphs([iri('http://e/g')])]).

	test(trig_serialize_2_15, deterministic(Atom == '_:g {\n}\n')) :-
		serialize(atom(Atom), [], [empty_graphs([bnode(g)])]).

	test(trig_serialize_2_16, error(domain_error(option, empty_graphs(foo)))) :-
		serialize(atom(_), [], [empty_graphs(foo)]).

	test(trig_serialize_2_17, error(domain_error(option, empty_graphs([literal(a, b)])))) :-
		serialize(atom(_), [], [empty_graphs([literal(a, b)])]).

	test(trig_serialize_2_18, error(domain_error(option, empty_graphs([default])))) :-
		serialize(atom(_), [], [empty_graphs([default])]).

	test(trig_serialize_2_19, error(type_error(list, foo))) :-
		serialize(atom(_), [], foo).

	test(trig_serialize_2_20, error(instantiation_error)) :-
		serialize(atom(_), [_]).

	test(trig_serialize_2_21, error(domain_error(rdf_statement, foo))) :-
		serialize(atom(_), [foo]).

	test(trig_serialize_2_22, error(domain_error(rdf_statement, q(literal(a, b), iri(p), iri(o), default)))) :-
		serialize(atom(_), [q(literal(a, b), iri(p), iri(o), default)]).

	test(trig_serialize_2_23, error(domain_error(rdf_statement, q(iri(s), iri(p), iri(o), literal(a, b))))) :-
		serialize(atom(_), [q(iri(s), iri(p), iri(o), literal(a, b))]).

	test(trig_serialize_2_24, error(type_error(list, foo))) :-
		serialize(atom(_), foo, [empty_graphs([iri(g)])]).

	% blank nodes shared between graphs are not inlined by the pretty serializer
	test(trig_serialize_2_25, deterministic) :-
		Quads = [
			q(iri('http://e/s'), iri('http://e/p'), bnode(b), iri('http://e/g1')),
			q(bnode(b), iri('http://e/q'), iri('http://e/v'), iri('http://e/g2'))
		],
		serialize(atom(Atom), Quads, [pretty(true)]),
		\+ sub_atom(Atom, _, _, _, '['),
		parse(atom(Atom), Quads1),
		isomorphic(Quads, Quads1).

	% blank nodes in a single graph can be inlined by the pretty serializer
	test(trig_serialize_2_26, deterministic) :-
		Quads = [
			q(iri('http://e/s'), iri('http://e/p'), bnode(b), iri('http://e/g1')),
			q(bnode(b), iri('http://e/q'), iri('http://e/v'), iri('http://e/g1'))
		],
		serialize(atom(Atom), Quads, [pretty(true)]),
		once(sub_atom(Atom, _, _, _, '[ ')),
		parse(atom(Atom), Quads1),
		isomorphic(Quads, Quads1).

	% a blank node used as a graph name and in another graph
	test(trig_serialize_2_27, deterministic) :-
		Quads = [
			q(iri('http://e/s'), iri('http://e/p'), bnode(g), iri('http://e/g1')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode(g))
		],
		serialize(atom(Atom), Quads, [pretty(true)]),
		parse(atom(Atom), Quads1),
		isomorphic(Quads, Quads1).

	test(trig_serialize_2_28, deterministic) :-
		serialize(codes(Codes), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))]),
		atom_codes('<http://e/g> {\n<http://e/s> <http://e/p> <http://e/o> .\n}\n', Codes).

	test(trig_serialize_2_29, deterministic) :-
		^^file_path('test_files/output.trig', Path),
		Quads = [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))],
		serialize(file(Path), Quads),
		parse(file(Path), Quads1),
		Quads1 == Quads.

	% round trip tests

	test(trig_round_trip_1_01, deterministic) :-
		^^file_path('test_files/sample.trig', Path),
		parse(file(Path), Quads0),
		serialize(atom(Atom), Quads0),
		parse(atom(Atom), Quads),
		isomorphic(Quads0, Quads).

	test(trig_round_trip_1_02, deterministic) :-
		^^file_path('test_files/sample.trig', Path),
		parse(file(Path), Quads0),
		serialize(atom(Atom), Quads0, [pretty(true), prefixes([ex-'http://example.org/ex/', ns-'http://example.org/ns#']), base('http://example.org/')]),
		parse(atom(Atom), Quads),
		isomorphic(Quads0, Quads).

	test(trig_round_trip_1_03, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_quads(N, Quads),
				serialize(atom(Atom), Quads),
				parse(atom(Atom), Quads1),
				isomorphic(Quads, Quads1)
			)
		).

	test(trig_round_trip_1_04, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_quads(N, Quads),
				serialize(atom(Atom), Quads, [pretty(true), prefixes([ex-'http://example.org/'])]),
				parse(atom(Atom), Quads1),
				isomorphic(Quads, Quads1)
			)
		).

	test(trig_round_trip_1_05, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_quads(N, Quads),
				serialize(atom(Atom), Quads, [pretty(true), order(sorted), base('http://example.org/'), directive_style(sparql)]),
				parse(atom(Atom), Quads1),
				isomorphic(Quads, Quads1)
			)
		).

	test(trig_round_trip_1_06, deterministic) :-
		findall(q(iri(S), iri('http://e/p'), iri('http://e/o'), iri(G)), (between(1, 20, N), atomic_concat('http://e/s', N, S), atomic_concat('http://e/g', N, G)), Quads),
		serialize(atom(Atom), Quads),
		parse(atom(Atom), Quads1),
		msort(Quads1, Sorted1),
		msort(Quads, Sorted),
		Sorted1 == Sorted.

	% auxiliary predicates

	% the error is a syntax error at the given line (and not an invalid IRI error caused by a relative IRI)
	syntax_error_at(Text, Options, Line, Message) :-
		catch(parse(atom(Text), _, [base('http://e/')| Options]), error(syntax_error(rdf(Line0, _, Message0)), _), true),
		nonvar(Line0),
		Line0 == Line,
		Message0 \== 'invalid IRI',
		(	var(Message) ->
			true
		;	Message == Message0
		).

	arbitrary_quads(_, Quads) :-
		type::arbitrary(list(rdf_quad), Quads).

	parses_to(Text, Expected) :-
		parse(atom(Text), Quads, [base('http://e/'), bnode_prefix(b)]),
		expand_quads(Expected, Expected1),
		isomorphic(Quads, Expected1).

	expand_quads([], []).
	expand_quads([Quad0| Quads0], [Quad| Quads]) :-
		expand(Quad0, Quad),
		expand_quads(Quads0, Quads).

	expand(Term0, Term) :-
		(	var(Term0) ->
			Term = Term0
		;	Term0 = e(Name) ->
			atom_concat('http://e/', Name, IRI),
			Term = iri(IRI)
		;	Term0 = ns(Name) ->
			atom_concat('http://e/ns#', Name, IRI),
			Term = iri(IRI)
		;	Term0 = int(Lexical) ->
			Term = literal(Lexical, 'http://www.w3.org/2001/XMLSchema#integer')
		;	compound(Term0) ->
			Term0 =.. [Functor| Arguments0],
			expand_arguments(Arguments0, Arguments),
			Term =.. [Functor| Arguments]
		;	Term = Term0
		).

	expand_arguments([], []).
	expand_arguments([Argument0| Arguments0], [Argument| Arguments]) :-
		expand(Argument0, Argument),
		expand_arguments(Arguments0, Arguments).

:- end_object.
