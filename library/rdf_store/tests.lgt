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
		length/2, member/2, msort/2
	]).

	:- uses(integer, [
		between/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	% add/1, add_all/1, contains/1, and size/1-2 tests

	test(rdf_store_add_1_01, deterministic) :-
		store::clear,
		store::size(0),
		store::quads([]),
		store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		store::size(1),
		store::contains(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))).

	test(rdf_store_add_1_02, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)])) :-
		store::clear,
		store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		store::quads(Quads).

	test(rdf_store_add_1_03, deterministic) :-
		store::clear,
		store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		store::contains(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)),
		\+ store::contains(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))).

	test(rdf_store_add_1_04, deterministic(Size == 1)) :-
		store::clear,
		store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		store::add(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)),
		store::size(Size).

	test(rdf_store_add_1_05, deterministic) :-
		store::clear,
		store::add(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))),
		store::size(1),
		store::size(iri('http://e/g'), 1),
		store::size(default, 0),
		store::graph_names([iri('http://e/g')]).

	test(rdf_store_add_1_06, error(instantiation_error)) :-
		store::add(_).

	test(rdf_store_add_1_07, error(instantiation_error)) :-
		store::add(t(iri('http://e/s'), _, iri('http://e/o'))).

	test(rdf_store_add_1_08, error(domain_error(rdf_triple, t(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/p'), iri('http://e/o'))))) :-
		store::add(t(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/p'), iri('http://e/o'))).

	test(rdf_store_add_1_09, error(domain_error(rdf_quad, q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), literal(a, 'http://www.w3.org/2001/XMLSchema#string'))))) :-
		store::add(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), literal(a, 'http://www.w3.org/2001/XMLSchema#string'))).

	test(rdf_store_add_1_10, error(domain_error(rdf_statement, foo))) :-
		store::add(foo).

	test(rdf_store_add_1_11, deterministic) :-
		store::clear,
		store::add(t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')))),
		store::contains(t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')))).

	test(rdf_store_add_all_1_01, deterministic(Size == 6)) :-
		store::clear,
		fixture(Fixture),
		store::add_all(Fixture),
		store::size(Size).

	test(rdf_store_add_all_1_02, deterministic(Size == 6)) :-
		store::clear,
		fixture(Fixture),
		store::add_all(Fixture),
		store::add_all(Fixture),
		store::size(Size).

	test(rdf_store_add_all_1_03, deterministic) :-
		store::clear,
		catch(store::add_all([t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')), foo]), error(domain_error(rdf_statement, foo), _), true),
		store::size(0),
		store::graph_names([]).

	test(rdf_store_add_all_1_04, error(instantiation_error)) :-
		store::add_all(_).

	test(rdf_store_add_all_1_05, error(type_error(list, foo))) :-
		store::add_all(foo).

	test(rdf_store_add_all_1_06, deterministic) :-
		store::clear,
		store::add_all([]),
		store::size(0).

	test(rdf_store_contains_1_01, false) :-
		store::clear,
		store::contains(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))).

	test(rdf_store_contains_1_02, false) :-
		store::clear,
		store::contains(t(_, _, _)).

	test(rdf_store_contains_1_03, false) :-
		store::clear,
		store::contains(foo).

	test(rdf_store_size_2_01, deterministic(Size == 0)) :-
		store::clear,
		store::size(iri('http://e/unknown'), Size).

	test(rdf_store_size_2_02, deterministic) :-
		load_fixture,
		store::size(default, 2),
		store::size(iri('http://e/g1'), 3),
		store::size(bnode(g2), 1).

	test(rdf_store_size_2_03, error(instantiation_error)) :-
		store::size(_, _).

	% match/1 tests

	test(rdf_store_match_1_01, deterministic) :-
		load_fixture,
		fixture(Fixture),
		forall(
			(	member(Source, Fixture),
				mask(Mask)
			),
			match_agrees(Fixture, Source, Mask)
		).

	test(rdf_store_match_1_02, deterministic(Triples == Expected)) :-
		load_fixture,
		findall(t(Subject, Predicate, Object), store::match(t(Subject, Predicate, Object)), Triples0),
		msort(Triples0, Triples),
		msort([
			t(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1')),
			t(iri('http://e/s1'), iri('http://e/p2'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))
		], Expected).

	test(rdf_store_match_1_03, deterministic(Count == 6)) :-
		load_fixture,
		findall(x, store::match(q(_, _, _, _)), Xs),
		length(Xs, Count).

	test(rdf_store_match_1_04, deterministic(Graphs == Expected)) :-
		load_fixture,
		findall(Graph, store::match(q(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'), Graph)), Graphs0),
		msort(Graphs0, Graphs),
		msort([default, iri('http://e/g1')], Expected).

	test(rdf_store_match_1_05, false) :-
		load_fixture,
		store::match(q(iri('http://e/unknown'), _, _, _)).

	test(rdf_store_match_1_06, false) :-
		load_fixture,
		store::match(q(foo, _, _, _)).

	test(rdf_store_match_1_07, deterministic(Objects == Expected)) :-
		store::clear,
		store::add(t(iri(x), iri(p), iri(x))),
		store::add(t(bnode(x), iri(p), bnode(x))),
		store::add(t(iri(x), iri(p), literal(x, 'http://www.w3.org/2001/XMLSchema#string'))),
		store::add(t(iri(x), iri(p), lang_literal(x, en))),
		findall(Object, store::match(t(iri(x), iri(p), Object)), Objects0),
		msort(Objects0, Objects),
		msort([iri(x), literal(x, 'http://www.w3.org/2001/XMLSchema#string'), lang_literal(x, en)], Expected).

	test(rdf_store_match_1_08, deterministic(Subjects == Expected)) :-
		store::clear,
		store::add(t(iri(x), iri(p), iri(x))),
		store::add(t(bnode(x), iri(p), bnode(x))),
		findall(Subject, store::match(t(Subject, iri(p), bnode(x))), Subjects),
		Expected = [bnode(x)].

	test(rdf_store_match_1_09, deterministic) :-
		load_fixture,
		findall(Quad, (Quad = q(_, _, _, _), store::match(Quad), store::remove(Quad)), Quads),
		length(Quads, 6),
		store::size(0).

	test(rdf_store_match_1_10, error(instantiation_error)) :-
		store::match(_).

	test(rdf_store_match_1_11, error(type_error(compound, foo))) :-
		store::match(foo).

	test(rdf_store_match_1_12, error(domain_error(rdf_statement, f(x)))) :-
		store::match(f(x)).

	% remove/1, remove_all/1, remove_matching/1, and clear/0 tests

	test(rdf_store_remove_1_01, deterministic) :-
		load_fixture,
		store::remove(t(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'))),
		store::size(5),
		\+ store::contains(t(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'))),
		store::contains(q(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'), iri('http://e/g1'))).

	test(rdf_store_remove_1_02, deterministic(Size == 6)) :-
		load_fixture,
		store::remove(t(iri('http://e/unknown'), iri('http://e/p1'), iri('http://e/o1'))),
		store::remove(foo),
		store::remove(_),
		store::remove(t(_, _, _)),
		store::size(Size).

	test(rdf_store_remove_1_03, deterministic) :-
		store::clear,
		store::add(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))),
		store::remove(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))),
		store::size(0),
		store::has_graph(iri('http://e/g')).

	test(rdf_store_remove_1_04, deterministic) :-
		store::clear,
		store::add(t(iri(x), iri(p), iri(x))),
		store::add(t(bnode(x), iri(p), bnode(x))),
		store::remove(t(iri(x), iri(p), iri(x))),
		store::size(1),
		store::contains(t(bnode(x), iri(p), bnode(x))).

	test(rdf_store_remove_all_1_01, deterministic(Size == 0)) :-
		load_fixture,
		fixture(Fixture),
		store::remove_all(Fixture),
		store::size(Size).

	test(rdf_store_remove_all_1_02, error(type_error(list, foo))) :-
		store::remove_all(foo).

	test(rdf_store_remove_matching_1_01, deterministic) :-
		load_fixture,
		store::remove_matching(t(iri('http://e/s1'), _, _)),
		store::size(4),
		store::size(default, 0),
		store::contains(q(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'), iri('http://e/g1'))).

	test(rdf_store_remove_matching_1_02, deterministic) :-
		load_fixture,
		store::remove_matching(q(_, _, _, iri('http://e/g1'))),
		store::size(3),
		store::size(iri('http://e/g1'), 0).

	test(rdf_store_remove_matching_1_03, deterministic) :-
		load_fixture,
		store::remove_matching(q(_, _, _, _)),
		store::size(0),
		store::quads([]),
		store::graph_names(Graphs),
		msort([iri('http://e/g1'), bnode(g2)], Graphs).

	test(rdf_store_remove_matching_1_04, deterministic) :-
		load_fixture,
		store::remove_matching(q(_, iri('http://e/nothing'), _, _)),
		store::size(6).

	test(rdf_store_remove_matching_1_05, error(instantiation_error)) :-
		store::remove_matching(_).

	test(rdf_store_remove_matching_1_06, error(type_error(compound, foo))) :-
		store::remove_matching(foo).

	test(rdf_store_remove_matching_1_07, error(domain_error(rdf_statement, f(x)))) :-
		store::remove_matching(f(x)).

	test(rdf_store_clear_0_01, deterministic) :-
		load_fixture,
		store::clear,
		store::size(0),
		store::quads([]),
		store::graph_names([]),
		store::bnodes([]).

	test(rdf_store_clear_0_02, deterministic(Size == 1)) :-
		load_fixture,
		store::clear,
		store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		store::size(Size).

	% named graph tests

	test(rdf_store_add_graph_1_01, deterministic) :-
		store::clear,
		store::add_graph(iri('http://e/g')),
		store::has_graph(iri('http://e/g')),
		store::graph_names([iri('http://e/g')]),
		store::size(0),
		store::size(iri('http://e/g'), 0).

	test(rdf_store_add_graph_1_02, deterministic) :-
		store::clear,
		store::add_graph(bnode(g)),
		store::add_graph(bnode(g)),
		store::graph_names([bnode(g)]).

	test(rdf_store_add_graph_1_03, error(instantiation_error)) :-
		store::add_graph(_).

	test(rdf_store_add_graph_1_04, error(domain_error(rdf_graph_name, foo))) :-
		store::add_graph(foo).

	test(rdf_store_add_graph_1_05, error(domain_error(rdf_graph_name, default))) :-
		store::add_graph(default).

	test(rdf_store_has_graph_1_01, deterministic) :-
		store::clear,
		store::has_graph(default),
		\+ store::has_graph(iri('http://e/g')).

	test(rdf_store_has_graph_1_02, error(instantiation_error)) :-
		store::has_graph(_).

	test(rdf_store_remove_graph_1_01, deterministic) :-
		load_fixture,
		store::remove_graph(iri('http://e/g1')),
		store::size(3),
		\+ store::has_graph(iri('http://e/g1')),
		store::graph_names([bnode(g2)]).

	test(rdf_store_remove_graph_1_02, deterministic) :-
		load_fixture,
		store::remove_graph(default),
		store::size(4),
		store::size(default, 0),
		store::has_graph(default).

	test(rdf_store_remove_graph_1_03, deterministic) :-
		load_fixture,
		store::remove_graph(iri('http://e/unknown')),
		store::size(6).

	test(rdf_store_remove_graph_1_04, deterministic) :-
		store::clear,
		store::add_graph(iri('http://e/g')),
		store::remove_graph(iri('http://e/g')),
		store::graph_names([]).

	test(rdf_store_remove_graph_1_05, error(instantiation_error)) :-
		store::remove_graph(_).

	test(rdf_store_graph_names_1_01, deterministic(Names == Expected)) :-
		load_fixture,
		store::add_graph(iri('http://e/g0')),
		store::graph_names(Names),
		msort([iri('http://e/g0'), iri('http://e/g1'), bnode(g2)], Expected).

	test(rdf_store_triples_2_01, deterministic(Triples == Expected)) :-
		load_fixture,
		store::triples(iri('http://e/g1'), Triples),
		msort([
			t(iri('http://e/s2'), iri('http://e/p1'), bnode(b1)),
			t(bnode(b1), iri('http://e/p1'), lang_literal(hello, en)),
			t(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'))
		], Expected).

	test(rdf_store_triples_2_02, deterministic(Triples == [])) :-
		load_fixture,
		store::triples(iri('http://e/unknown'), Triples).

	test(rdf_store_triples_2_03, deterministic(Count == 2)) :-
		load_fixture,
		store::triples(default, Triples),
		length(Triples, Count).

	test(rdf_store_triples_2_04, error(instantiation_error)) :-
		store::triples(_, _).

	% quads/1, subjects/1, predicates/1, objects/1, bnodes/1, and rdf_version/1 tests

	test(rdf_store_quads_1_01, deterministic(Quads == Expected)) :-
		load_fixture,
		fixture(Fixture),
		msort(Fixture, Expected),
		store::quads(Quads).

	test(rdf_store_subjects_1_01, deterministic(Subjects == Expected)) :-
		load_fixture,
		store::subjects(Subjects),
		msort([iri('http://e/s1'), iri('http://e/s2'), bnode(b1)], Expected).

	test(rdf_store_predicates_1_01, deterministic(Predicates == [iri('http://e/p1'), iri('http://e/p2')])) :-
		load_fixture,
		store::predicates(Predicates).

	test(rdf_store_objects_1_01, deterministic(Objects == Expected)) :-
		load_fixture,
		store::objects(Objects),
		msort([iri('http://e/o1'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), bnode(b1), lang_literal(hello, en)], Expected).

	test(rdf_store_bnodes_1_01, deterministic(BNodes == Expected)) :-
		load_fixture,
		store::bnodes(BNodes),
		msort([bnode(b1), bnode(g2)], Expected).

	test(rdf_store_bnodes_1_02, deterministic(BNodes == Expected)) :-
		store::clear,
		store::add(t(iri('http://e/s'), iri('http://e/p'), triple_term(bnode(n), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), bnode(m))))),
		store::add_graph(bnode(empty)),
		store::bnodes(BNodes),
		msort([bnode(n), bnode(m), bnode(empty)], Expected).

	test(rdf_store_bnodes_1_03, deterministic(BNodes == [])) :-
		store::clear,
		store::bnodes(BNodes).

	test(rdf_store_rdf_version_1_01, deterministic(Version == '1.1')) :-
		load_fixture,
		store::rdf_version(Version).

	test(rdf_store_rdf_version_1_02, deterministic(Version == '1.1')) :-
		store::clear,
		store::rdf_version(Version).

	test(rdf_store_rdf_version_1_03, deterministic(Version == '1.2')) :-
		load_fixture,
		store::add(t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')))),
		store::rdf_version(Version).

	test(rdf_store_rdf_version_1_04, deterministic(Version == '1.2')) :-
		load_fixture,
		store::add(t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(hello, ar, rtl))),
		store::rdf_version(Version).

	% handler interface tests

	test(rdf_store_handler_01, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)])) :-
		store::clear,
		store(Store),
		n_triples::parse_to(atom('<http://e/s> <http://e/p> <http://e/o> .\n'), Store, []),
		store::quads(Quads).

	test(rdf_store_handler_02, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))])) :-
		store::clear,
		store(Store),
		n_quads::parse_to(atom('<http://e/s> <http://e/p> <http://e/o> <http://e/g> .\n'), Store, []),
		store::quads(Quads).

	test(rdf_store_handler_03, deterministic) :-
		store::clear,
		store(Store),
		turtle_document(Document),
		turtle::parse(atom(Document), Triples),
		turtle::parse_to(atom(Document), Store, []),
		store::triples(default, StoredTriples),
		rdf_isomorphism::isomorphic(Triples, StoredTriples).

	test(rdf_store_handler_04, deterministic) :-
		store::clear,
		store(Store),
		trig::parse_to(atom('<http://e/g> { <http://e/s> <http://e/p> <http://e/o> . }\n<http://e/empty> { }\n'), Store, []),
		store::size(1),
		store::size(iri('http://e/g'), 1),
		store::graph_names(Graphs),
		msort([iri('http://e/g'), iri('http://e/empty')], Graphs).

	% the blank nodes of different documents are different blank nodes
	test(rdf_store_handler_05, deterministic) :-
		store::clear,
		store(Store),
		turtle_document(Document),
		turtle::parse_to(atom(Document), Store, []),
		store::size(Size),
		store::bnodes(BNodes),
		length(BNodes, Count),
		turtle::parse_to(atom(Document), Store, []),
		store::size(DoubleSize),
		DoubleSize =:= 2 * Size,
		store::bnodes(DoubleBNodes),
		length(DoubleBNodes, DoubleCount),
		DoubleCount =:= 2 * Count.

	test(rdf_store_handler_06, deterministic(Quads == Expected)) :-
		store::clear,
		store(Store),
		n_triples::parse_to(atom('_:a <http://e/p> <http://e/o> .\n'), Store, [bnode_labels(keep)]),
		n_triples::parse_to(atom('_:a <http://e/p> <http://e/o> .\n'), Store, [bnode_labels(keep)]),
		n_triples::parse_to(atom('_:a <http://e/p> <http://e/o> .\n'), Store, [bnode_labels(keep)]),
		store::quads(Quads),
		msort([
			q(bnode(a), iri('http://e/p'), iri('http://e/o'), default),
			q(bnode(a_1), iri('http://e/p'), iri('http://e/o'), default),
			q(bnode(a_2), iri('http://e/p'), iri('http://e/o'), default)
		], Expected).

	% a renamed label must not clash with another label of the same document
	test(rdf_store_handler_07, deterministic(Quads == Expected)) :-
		store::clear,
		store(Store),
		n_triples::parse_to(atom('_:a <http://e/p> <http://e/o> .\n'), Store, [bnode_labels(keep)]),
		n_triples::parse_to(atom('_:a <http://e/p> _:a_1 .\n'), Store, [bnode_labels(keep)]),
		store::quads(Quads),
		msort([
			q(bnode(a), iri('http://e/p'), iri('http://e/o'), default),
			q(bnode(a_1), iri('http://e/p'), bnode(a_1_1), default)
		], Expected).

	% a label that is the name of an IRI is not in use
	test(rdf_store_handler_08, deterministic) :-
		store::clear,
		store::add(t(iri(b), iri(p), iri(o))),
		store::begin,
		store::statement(t(bnode(b), iri(p), iri(o))),
		store::end,
		store::contains(t(bnode(b), iri(p), iri(o))).

	test(rdf_store_handler_09, deterministic(BNodes == Expected)) :-
		store::clear,
		store::add(t(iri(s), iri(p), triple_term(bnode(n), iri(p), iri(o)))),
		store::begin,
		store::statement(t(bnode(n), iri(p), iri(o))),
		store::end,
		store::bnodes(BNodes),
		msort([bnode(n), bnode(n_1)], Expected).

	test(rdf_store_handler_10, deterministic(BNodes == Expected)) :-
		store::clear,
		store::add_graph(bnode(g)),
		store::begin,
		store::graph(bnode(g)),
		store::end,
		store::bnodes(BNodes),
		msort([bnode(g), bnode(g_1)], Expected).

	test(rdf_store_handler_11, deterministic(Quads == Expected)) :-
		store::clear,
		store::begin,
		store::statement(t(bnode(n), iri(p), triple_term(bnode(n), iri(p), bnode(m)))),
		store::end,
		store::quads(Quads),
		Expected = [q(bnode(n), iri(p), triple_term(bnode(n), iri(p), bnode(m)), default)].

	test(rdf_store_handler_12, deterministic(Quads == Expected)) :-
		store::clear,
		store::add(t(bnode(n), iri(p), iri(o))),
		store::begin,
		store::statement(t(bnode(n), iri(p), triple_term(bnode(n), iri(p), bnode(m)))),
		store::end,
		store::quads(Quads),
		msort([
			q(bnode(n), iri(p), iri(o), default),
			q(bnode(n_1), iri(p), triple_term(bnode(n_1), iri(p), bnode(m)), default)
		], Expected).

	% the statements found before a syntax error are kept and the next document starts clean
	test(rdf_store_handler_13, deterministic(Quads == Expected)) :-
		store::clear,
		store(Store),
		catch(n_triples::parse_to(atom('_:a <http://e/p> <http://e/o> .\nnot a statement\n'), Store, [bnode_labels(keep)]), error(syntax_error(rdf(2, _, _)), _), true),
		store::size(1),
		n_triples::parse_to(atom('_:a <http://e/p> <http://e/o2> .\n'), Store, [bnode_labels(keep)]),
		store::quads(Quads),
		msort([
			q(bnode(a), iri('http://e/p'), iri('http://e/o'), default),
			q(bnode(a_1), iri('http://e/p'), iri('http://e/o2'), default)
		], Expected).

	test(rdf_store_handler_14, deterministic) :-
		store::clear,
		store::begin,
		store::version('1.2'),
		store::base('http://e/'),
		store::prefix(e, 'http://e/'),
		store::end,
		store::size(0).

	test(rdf_store_handler_15, error(domain_error(rdf_triple, _))) :-
		store::begin,
		store::statement(t(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri(p), iri(o))).

	test(rdf_store_handler_16, error(domain_error(rdf_graph_name, default))) :-
		store::graph(default).

	% round trip and comparison tests

	test(rdf_store_round_trip_01, deterministic) :-
		store::clear,
		store(Store),
		dataset_document(Document),
		n_quads::parse(atom(Document), Quads0),
		n_quads::parse_to(atom(Document), Store, []),
		store::quads(Quads1),
		rdf_isomorphism::isomorphic(Quads0, Quads1),
		n_quads::serialize(atom(Serialized), Quads1, []),
		n_quads::parse(atom(Serialized), Quads2),
		rdf_isomorphism::isomorphic(Quads0, Quads2).

	test(rdf_store_dataset_01, deterministic) :-
		store::clear,
		script(Script),
		apply_store(Script),
		dataset::new(Dataset0),
		apply_dataset(Script, Dataset0, Dataset),
		dataset::quads(Dataset, Quads),
		store::quads(Quads),
		dataset::size(Dataset, Size),
		store::size(Size),
		dataset::graph_names(Dataset, GraphNames),
		store::graph_names(GraphNames),
		dataset::triples(Dataset, default, Triples),
		store::triples(default, Triples),
		dataset::rdf_version(Dataset, Version),
		store::rdf_version(Version).

	% concurrency tests

	test(rdf_store_concurrency_01, deterministic(Size == 100), [condition(current_logtalk_flag(threads, supported))]) :-
		store::clear,
		store(Store),
		store_workers::add_concurrently(Store, 50),
		store::size(Size).

	test(rdf_store_concurrency_02, deterministic(Quads == Expected), [condition(current_logtalk_flag(threads, supported))]) :-
		store::clear,
		store(Store),
		store_workers::add_concurrently(Store, 5),
		store::quads(Quads),
		findall(
			q(iri(Subject), iri(p), iri(o), default),
			(	member(Number, [1, 2, 3, 4, 5, 1001, 1002, 1003, 1004, 1005]),
				atomic_list_concat([s, Number], Subject)
			),
			Expected0
		),
		msort(Expected0, Expected).

	% as_facts/1-2 and add_facts/1-2 tests

	test(rdf_store_as_facts_1_01, deterministic(Facts == Expected)) :-
		load_fixture,
		fixture(Fixture),
		store::as_facts(Facts),
		findall(quad(Subject, Predicate, Object, Graph), member(q(Subject, Predicate, Object, Graph), Fixture), Facts0),
		msort(Facts0, Expected).

	test(rdf_store_as_facts_1_02, deterministic(Facts == [])) :-
		store::clear,
		store::as_facts(Facts).

	test(rdf_store_as_facts_2_01, deterministic(GraphFacts == Expected)) :-
		load_fixture,
		store::add_graph(iri('http://e/empty')),
		store::as_facts(Facts, [graph_facts(true)]),
		findall(graph(Name), member(graph(Name), Facts), GraphFacts),
		msort([graph(iri('http://e/empty')), graph(iri('http://e/g1')), graph(bnode(g2))], Expected).

	test(rdf_store_as_facts_2_02, deterministic(Facts == Expected)) :-
		load_fixture,
		store::as_facts(Facts, [shape(triple)]),
		Expected = [
			triple(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1')),
			triple(iri('http://e/s1'), iri('http://e/p2'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))
		].

	test(rdf_store_as_facts_2_03, deterministic(Facts == Expected)) :-
		load_fixture,
		store::as_facts(Facts, [shape(triple), graph(bnode(g2)), terms(flat)]),
		Expected = [triple('<http://e/s2>', '<http://e/p2>', '<http://e/o1>')].

	test(rdf_store_as_facts_2_04, deterministic(Facts == Expected)) :-
		store::clear,
		store::add(t(iri(s), iri(p), triple_term(iri(a), iri(b), iri(c)))),
		store::as_facts(Facts, [terms(flat), triple_terms(reified), functor(f)]),
		Expected = [
			f('<s>', '<p>', '<<( <a> <b> <c> )>>', default),
			triple_term('<<( <a> <b> <c> )>>', '<a>', '<b>', '<c>')
		].

	test(rdf_store_as_facts_2_05, error(domain_error(option, shape(foo)))) :-
		store::as_facts(_, [shape(foo)]).

	test(rdf_store_as_facts_2_06, error(instantiation_error)) :-
		store::as_facts(_, _).

	test(rdf_store_as_facts_2_07, error(type_error(list, foo))) :-
		store::as_facts(_, foo).

	test(rdf_store_as_facts_2_08, error(domain_error(rdf_flat_term, bnode('a b')))) :-
		store::clear,
		store::add(t(bnode('a b'), iri(p), iri(o))),
		store::as_facts(_, [terms(flat)]).

	test(rdf_store_as_facts_2_09, deterministic(Facts == [triple(bnode('a b'), iri(p), iri(o))])) :-
		store::clear,
		store::add(t(bnode('a b'), iri(p), iri(o))),
		store::as_facts(Facts, [shape(triple)]).

	test(rdf_store_add_facts_1_01, deterministic(Quads == Expected)) :-
		store::clear,
		fixture(Fixture),
		findall(quad(Subject, Predicate, Object, Graph), member(q(Subject, Predicate, Object, Graph), Fixture), Facts),
		store::add_facts(Facts),
		store::quads(Quads),
		msort(Fixture, Expected).

	test(rdf_store_add_facts_1_02, deterministic(Size == 6)) :-
		load_fixture,
		store::as_facts(Facts),
		store::add_facts(Facts),
		store::size(Size).

	test(rdf_store_add_facts_1_03, deterministic) :-
		store::clear,
		store::add_facts([]),
		store::size(0).

	% blank nodes are not renamed
	test(rdf_store_add_facts_1_04, deterministic(BNodes == [bnode(b1), bnode(g2)])) :-
		load_fixture,
		store::add_facts([quad(bnode(b1), iri('http://e/p3'), iri('http://e/o1'), default)]),
		store::size(7),
		store::bnodes(BNodes).

	test(rdf_store_add_facts_1_05, error(domain_error(rdf_fact, foo))) :-
		store::add_facts([foo]).

	test(rdf_store_add_facts_1_06, error(domain_error(rdf_fact, triple(iri(s), iri(p), iri(o))))) :-
		store::add_facts([triple(iri(s), iri(p), iri(o))]).

	test(rdf_store_add_facts_1_07, error(domain_error(rdf_fact, quad(iri(s), iri(p), iri(o), foo)))) :-
		store::add_facts([quad(iri(s), iri(p), iri(o), foo)]).

	test(rdf_store_add_facts_1_08, error(instantiation_error)) :-
		store::add_facts(_).

	test(rdf_store_add_facts_1_09, error(type_error(list, foo))) :-
		store::add_facts(foo).

	% the store is unchanged when an exception is thrown
	test(rdf_store_add_facts_2_01, deterministic) :-
		store::clear,
		store::add(t(iri(s), iri(p), iri(o))),
		catch(
			store::add_facts([quad(iri(a), iri(p), iri(o), iri(g)), graph(iri(g2)), quad(iri(b), iri(p), foo, default)], [graph_facts(true)]),
			error(domain_error(rdf_fact, _), _),
			true
		),
		store::size(1),
		store::graph_names([]).

	test(rdf_store_add_facts_2_02, deterministic) :-
		store::clear,
		store::add_facts([graph(iri('http://e/g')), graph(bnode(empty))], [graph_facts(true)]),
		store::size(0),
		store::has_graph(iri('http://e/g')),
		store::has_graph(bnode(empty)).

	test(rdf_store_add_facts_2_03, deterministic(Quads == Expected)) :-
		store::clear,
		store::add_facts([triple(iri(s), iri(p), iri(o))], [shape(triple), graph(iri(g))]),
		store::quads(Quads),
		Expected = [q(iri(s), iri(p), iri(o), iri(g))].

	test(rdf_store_add_facts_2_04, deterministic(Quads == Expected)) :-
		store::clear,
		store::add_facts([triple(iri(s), iri(p), iri(o))], [shape(triple)]),
		store::quads(Quads),
		Expected = [q(iri(s), iri(p), iri(o), default)].

	test(rdf_store_add_facts_2_05, deterministic(Quads == Expected)) :-
		store::clear,
		store::add_facts([f('<s>', '<p>', '<o>', '_:g'), other(a)], [functor(f), terms(flat), other_facts(ignore)]),
		store::quads(Quads),
		Expected = [q(iri(s), iri(p), iri(o), bnode(g))].

	test(rdf_store_add_facts_2_06, error(domain_error(option, other_facts(foo)))) :-
		store::add_facts([], [other_facts(foo)]).

	test(rdf_store_add_facts_2_07, error(existence_error(rdf_triple_term, t1))) :-
		store::add_facts([quad(iri(s), iri(p), t1, default)], [triple_terms(reified)]).

	% round trips between facts and stores, datasets, and graphs
	test(rdf_store_facts_01, deterministic) :-
		load_fixture,
		store::add_graph(iri('http://e/empty')),
		store::add(t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), triple_term(bnode(x), iri('http://e/p'), iri('http://e/o'))))),
		store::quads(Expected),
		store::graph_names(GraphNames),
		forall(
			facts_options(Options),
			(	store::as_facts(Facts, [graph_facts(true)| Options]),
				store::clear,
				store::add_facts(Facts, [graph_facts(true)| Options]),
				store::quads(Quads),
				store::graph_names(Names),
				Quads == Expected,
				Names == GraphNames
			)
		).

	test(rdf_store_facts_02, deterministic) :-
		load_fixture,
		store::add_graph(iri('http://e/empty')),
		store::as_facts(Facts, [graph_facts(true)]),
		dataset::from_facts(Facts, Dataset, [graph_facts(true)]),
		dataset::quads(Dataset, Quads),
		store::quads(Quads),
		dataset::graph_names(Dataset, Names),
		store::graph_names(Names),
		dataset::as_facts(Dataset, Facts, [graph_facts(true)]).

	% the facts of a store are the facts of the dataset with the same quads
	test(rdf_store_facts_03, deterministic) :-
		forall(
			between(1, 25, N),
			(	arbitrary_quads(N, Quads),
				store::clear,
				store::add_all(Quads),
				store::as_facts(Facts),
				dataset::new(Quads, Dataset),
				dataset::as_facts(Dataset, Facts),
				store::clear,
				store::add_facts(Facts),
				store::quads(StoredQuads),
				dataset::quads(Dataset, StoredQuads)
			)
		).

	% auxiliary predicates

	arbitrary_quads(_, Quads) :-
		type::arbitrary(list(rdf_quad), Quads).

	% all the combinations of term encoding and triple terms mode
	facts_options([terms(Terms), triple_terms(TripleTerms)]) :-
		member(Terms, [structured, flat]),
		member(TripleTerms, [nested, reified]).

	fixture([
		q(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'), default),
		q(iri('http://e/s1'), iri('http://e/p2'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), default),
		q(iri('http://e/s2'), iri('http://e/p1'), bnode(b1), iri('http://e/g1')),
		q(bnode(b1), iri('http://e/p1'), lang_literal(hello, en), iri('http://e/g1')),
		q(iri('http://e/s2'), iri('http://e/p2'), iri('http://e/o1'), bnode(g2)),
		q(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'), iri('http://e/g1'))
	]).

	load_fixture :-
		store::clear,
		fixture(Fixture),
		store::add_all(Fixture).

	% all the combinations of bound and unbound positions of a quad pattern
	mask(m(S, P, O, G)) :-
		member(S, [0, 1]),
		member(P, [0, 1]),
		member(O, [0, 1]),
		member(G, [0, 1]).

	match_agrees(Fixture, q(Subject, Predicate, Object, Graph), m(S, P, O, G)) :-
		pattern_term(S, Subject, Subject1),
		pattern_term(P, Predicate, Predicate1),
		pattern_term(O, Object, Object1),
		pattern_term(G, Graph, Graph1),
		Pattern = q(Subject1, Predicate1, Object1, Graph1),
		findall(Pattern, member(Pattern, Fixture), Expected0),
		findall(Pattern, store::match(Pattern), Actual0),
		msort(Expected0, Expected),
		msort(Actual0, Actual),
		Expected == Actual.

	pattern_term(1, Term, Term).
	pattern_term(0, _, _).

	turtle_document('@prefix e: <http://e/> . e:s e:p [ e:q 1, 2 ; e:r ( e:a e:b ) ] , [] . _:x e:p _:x .\n').

	dataset_document('<http://e/s> <http://e/p> _:b1 <http://e/g> .\n_:b1 <http://e/p> "hello"@en <http://e/g> .\n<http://e/s> <http://e/p> <http://e/o> .\n_:b2 <http://e/p> _:b1 _:g .\n').

	script([
		add(q(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'), default)),
		add(q(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'), iri('http://e/g1'))),
		add_graph(iri('http://e/g3')),
		add(q(iri('http://e/s2'), iri('http://e/p1'), bnode(b1), bnode(g2))),
		remove(q(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1'), default)),
		add(q(iri('http://e/s2'), iri('http://e/p2'), triple_term(iri('http://e/s1'), iri('http://e/p1'), iri('http://e/o1')), default)),
		remove(q(iri('http://e/s9'), iri('http://e/p1'), iri('http://e/o1'), default)),
		remove_graph(iri('http://e/g1')),
		add(q(iri('http://e/s1'), iri('http://e/p2'), iri('http://e/o1'), iri('http://e/g1'))),
		add_graph(iri('http://e/g1')),
		remove(q(iri('http://e/s1'), iri('http://e/p2'), iri('http://e/o1'), iri('http://e/g1'))),
		add(q(iri('http://e/s3'), iri('http://e/p1'), literal('x', 'http://www.w3.org/2001/XMLSchema#string'), default)),
		remove_graph(default),
		add(q(iri('http://e/s4'), iri('http://e/p1'), iri('http://e/o1'), default)),
		remove_graph(iri('http://e/unknown'))
	]).

	apply_store([]).
	apply_store([Operation| Operations]) :-
		apply_store_operation(Operation),
		apply_store(Operations).

	apply_store_operation(add(Quad)) :-
		store::add(Quad).
	apply_store_operation(remove(Quad)) :-
		store::remove(Quad).
	apply_store_operation(add_graph(Graph)) :-
		store::add_graph(Graph).
	apply_store_operation(remove_graph(Graph)) :-
		store::remove_graph(Graph).

	apply_dataset([], Dataset, Dataset).
	apply_dataset([Operation| Operations], Dataset0, Dataset) :-
		apply_dataset_operation(Operation, Dataset0, Dataset1),
		apply_dataset(Operations, Dataset1, Dataset).

	apply_dataset_operation(add(Quad), Dataset0, Dataset) :-
		dataset::add(Dataset0, Quad, Dataset).
	apply_dataset_operation(remove(Quad), Dataset0, Dataset) :-
		dataset::remove(Dataset0, Quad, Dataset).
	apply_dataset_operation(add_graph(Graph), Dataset0, Dataset) :-
		dataset::add_graph(Dataset0, Graph, Dataset).
	apply_dataset_operation(remove_graph(Graph), Dataset0, Dataset) :-
		dataset::remove_graph(Dataset0, Graph, Dataset).
