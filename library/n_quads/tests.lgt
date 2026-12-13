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
		comment is 'Unit tests for the "n_quads" library.'
	]).

	cover(n_quads(_)).
	cover(rdf_parser_common(_)).
	cover(rdf_serializer_common(_)).
	cover(rdf_lexical).
	cover(rdf_files).
	cover(rdf_options).

	:- uses(n_quads, [
		parse/2, parse/3, parse_to/3, serialize/2, serialize/3
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2
	]).

	:- uses(list, [
		length/2, member/2
	]).

	:- uses(user, [
		atomic_concat/3
	]).

	:- uses(integer, [
		between/3
	]).

	cleanup :-
		^^clean_file('test_files/output.nq').

	test(codes_literal_round_trip, true(Statements == Parsed)) :-
		Statements = [q(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en), iri('http://e/g'))],
		n_quads(codes)::serialize(codes(Codes), Statements),
		n_quads(codes)::parse(codes(Codes), Parsed).

	test(n_quads_syntax_1_01, deterministic(Syntax == n_quads)) :-
		n_quads::syntax(Syntax).

	% parse/2-3 tests

	test(n_quads_parse_2_01, deterministic(Statements == [])) :-
		parse(atom('# comment\n\n'), Statements).

	test(n_quads_parse_2_02, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)])) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> .'), Statements).

	test(n_quads_parse_2_03, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))])) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> <http://e/g> .'), Statements).

	test(n_quads_parse_2_04, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))])) :-
		parse(atom('<http://e/s><http://e/p><http://e/o><http://e/g>.'), Statements).

	test(n_quads_parse_2_05, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode(b1))])) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> _:g .'), Statements).

	test(n_quads_parse_2_06, deterministic(Statements == [q(bnode(b1), iri('http://e/p'), bnode(b2), bnode(b1)), q(bnode(b2), iri('http://e/p'), bnode(b1), bnode(b2))])) :-
		parse(atom('_:a <http://e/p> _:b _:a .\n_:b <http://e/p> _:a _:b .'), Statements).

	test(n_quads_parse_2_07, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/g'))])) :-
		parse(atom('<http://e/s> <http://e/p> "x" <http://e/g> .'), Statements).

	test(n_quads_parse_2_08, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), lang_literal(x, en), iri('http://e/g'))])) :-
		parse(atom('<http://e/s> <http://e/p> "x"@en <http://e/g> .'), Statements).

	test(n_quads_parse_2_09, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://e/dt'), iri('http://e/g'))])) :-
		parse(atom('<http://e/s> <http://e/p> "1"^^<http://e/dt> <http://e/g> .'), Statements).

	test(n_quads_parse_2_10, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')), iri('http://e/g'))])) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> <http://e/g> .'), Statements).

	test(n_quads_parse_2_11, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> "g" .'), _).

	test(n_quads_parse_2_12, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> <http://e/g1> <http://e/g2> .'), _).

	test(n_quads_parse_2_13, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> <g> .'), _).

	test(n_quads_parse_2_14, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), _).

	test(n_quads_parse_2_15, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> <http://e/g>'), _).

	test(n_quads_parse_2_16, deterministic(length(Statements, 3))) :-
		^^file_path('test_files/sample.nq', Path),
		parse(file(Path), Statements).

	test(n_quads_parse_2_17, deterministic(Statements == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)])) :-
		parse(atom('VERSION "1.2"\n<http://e/s> <http://e/p> <http://e/o> .'), Statements).

	test(n_quads_parse_2_18, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.1"\n<http://e/s> <http://e/p> "x"@en--ltr <http://e/g> .'), _).

	test(n_quads_parse_3_01, deterministic(Statements == [q(bnode(x1), iri('http://e/p'), bnode(x2), bnode(x1))])) :-
		parse(atom('_:a <http://e/p> _:b _:a .'), Statements, [bnode_prefix(x)]).

	test(n_quads_parse_3_02, deterministic(Statements == [q(bnode(a), iri('http://e/p'), bnode(b), bnode(g))])) :-
		parse(atom('_:a <http://e/p> _:b _:g .'), Statements, [bnode_labels(keep)]).

	test(n_quads_parse_3_03, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> <http://e/g> .'), _, [version('1.1')]).

	test(n_quads_parse_3_04, deterministic(Statements == [q(iri(s), iri(p), iri(o), iri(g))])) :-
		parse(atom('<s> <p> <o> <g> .'), Statements, [validate_iris(false)]).

	test(n_quads_parse_3_05, error(domain_error(option, foo(bar)))) :-
		parse(atom(''), _, [foo(bar)]).

	% parse_to/3 tests

	test(n_quads_parse_to_3_01, deterministic(Events == [begin, statement(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))), end])) :-
		parse_to(atom('<http://e/s> <http://e/p> <http://e/o> <http://e/g> .'), nq_test_handler, []),
		nq_test_handler::events(Events).

	test(n_quads_parse_to_3_02, deterministic(Events == [begin, version('1.2'), end])) :-
		parse_to(atom('VERSION "1.2"'), nq_test_handler, []),
		nq_test_handler::events(Events).

	% serialize/2-3 tests

	test(n_quads_serialize_2_01, deterministic(Atom == '')) :-
		serialize(atom(Atom), []).

	test(n_quads_serialize_2_02, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)]).

	test(n_quads_serialize_2_03, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> <http://e/g> .\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))]).

	test(n_quads_serialize_2_04, deterministic(Atom == '<http://e/s> <http://e/p> "x"@en _:g .\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), lang_literal(x, en), bnode(g))]).

	% triples are serialized as quads in the default graph
	test(n_quads_serialize_2_05, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))]).

	test(n_quads_serialize_2_06, deterministic(Atom == '<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> <http://e/g> .\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')), iri('http://e/g'))]).

	test(n_quads_serialize_2_07, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n<http://e/s> <http://e/p> <http://e/o> <http://e/g> .\n')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g')), q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)], [order(sorted)]).

	test(n_quads_serialize_2_08, error(domain_error(rdf_statement, q(iri(s), iri(p), iri(o), literal(a, b))))) :-
		serialize(atom(_), [q(iri(s), iri(p), iri(o), literal(a, b))]).

	test(n_quads_serialize_2_09, error(domain_error(rdf_statement, q(iri(s), iri(p), dir_lang_literal(a, en, ltr), iri(g))))) :-
		serialize(atom(_), [q(iri(s), iri(p), dir_lang_literal(a, en, ltr), iri(g))], [version('1.1')]).

	test(n_quads_serialize_2_10, deterministic) :-
		^^file_path('test_files/output.nq', Path),
		Statements = [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))],
		serialize(file(Path), Statements),
		parse(file(Path), Statements1),
		isomorphic(Statements, Statements1).

	test(n_quads_serialize_2_11, error(domain_error(rdf_sink, foo(bar)))) :-
		serialize(foo(bar), []).

	% round trip tests

	test(n_quads_round_trip_1_01, deterministic) :-
		^^file_path('test_files/sample.nq', Path),
		parse(file(Path), Statements0),
		serialize(atom(Atom), Statements0),
		parse(atom(Atom), Statements),
		isomorphic(Statements0, Statements).

	test(n_quads_round_trip_1_02, deterministic) :-
		parse(atom('_:a <http://e/p> _:b _:g .\n_:b <http://e/p> "x\\ny"@en _:g .\n_:b <http://e/q> <<( _:a <http://e/p> "1"^^<http://e/dt> )>> <http://e/g> .\n'), Statements0),
		serialize(atom(Atom), Statements0, [order(sorted)]),
		parse(atom(Atom), Statements),
		isomorphic(Statements0, Statements).

	test(n_quads_round_trip_1_03, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_quads(N, Quads),
				serialize(atom(Atom), Quads),
				parse(atom(Atom), Quads1),
				isomorphic(Quads, Quads1)
			)
		).

	% parsing files one line at a time and serializing files in chunks

	test(n_quads_round_trip_1_04, deterministic) :-
		^^file_path('test_files/output.nq', Path),
		findall(q(iri(S), iri('http://e/p'), iri('http://e/o'), iri(G)), (between(1, 600, N), atomic_concat('http://e/s', N, S), atomic_concat('http://e/g', N, G)), Quads),
		serialize(file(Path), Quads),
		parse(file(Path), Quads1),
		Quads1 == Quads,
		open(Path, read, Stream),
		parse(stream(Stream), Quads2),
		close(Stream),
		Quads2 == Quads.

	test(n_quads_round_trip_1_05, error(syntax_error(rdf(3, _, _)))) :-
		^^file_path('test_files/output.nq', Path),
		rdf_files::open_file(Path, write, Stream),
		forall(member(Code, [0'#, 10, 10, 0'<, 0'x, 10]), put_code(Stream, Code)),
		close(Stream),
		parse(file(Path), _).

	% auxiliary predicates

	arbitrary_quads(_, Quads) :-
		type::arbitrary(list(rdf_quad), Quads).

:- end_object.
