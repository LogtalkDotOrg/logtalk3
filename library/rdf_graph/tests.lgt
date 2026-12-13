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


	cover(rdf_graph(_, _)).

	:- uses(list, [
		length/2, member/2, memberchk/2
	]).

	:- uses(integer, [
		between/3
	]).

	% new/1-2 and empty/1 tests

	test(rdf_graph_new_1_01, deterministic) :-
		graph::new(Graph),
		graph::empty(Graph),
		graph::size(Graph, 0),
		graph::triples(Graph, []).

	test(rdf_graph_new_2_01, deterministic(Size == 7)) :-
		sample_graph(Graph),
		graph::size(Graph, Size).

	test(rdf_graph_new_2_02, deterministic(Triples == Sorted)) :-
		sample(Sample),
		sort(Sample, Sorted),
		sample_graph(Graph),
		graph::triples(Graph, Triples).

	test(rdf_graph_new_2_03, deterministic) :-
		graph::new([], Graph),
		graph::empty(Graph).

	test(rdf_graph_new_2_04, false) :-
		sample_graph(Graph),
		graph::empty(Graph).

	test(rdf_graph_new_2_05, error(instantiation_error)) :-
		graph::new(_, _).

	test(rdf_graph_new_2_06, error(instantiation_error)) :-
		graph::new([t(iri(a), iri(b), iri(c))| _], _).

	test(rdf_graph_new_2_07, error(instantiation_error)) :-
		graph::new([t(iri(a), iri(b), _)], _).

	test(rdf_graph_new_2_08, error(type_error(list, foo))) :-
		graph::new(foo, _).

	test(rdf_graph_new_2_09, error(domain_error(rdf_triple, t(literal(a, b), iri(p), iri(o))))) :-
		graph::new([t(literal(a, b), iri(p), iri(o))], _).

	test(rdf_graph_new_2_10, error(domain_error(rdf_triple, foo))) :-
		graph::new([foo], _).

	% add/3 and add_all/3 tests

	test(rdf_graph_add_3_01, deterministic(Triples == [t(iri(s), iri(p), iri(o))])) :-
		graph::new(Graph0),
		graph::add(Graph0, t(iri(s), iri(p), iri(o)), Graph),
		graph::triples(Graph, Triples).

	test(rdf_graph_add_3_02, deterministic(Size == 1)) :-
		graph::new(Graph0),
		graph::add(Graph0, t(iri(s), iri(p), iri(o)), Graph1),
		graph::add(Graph1, t(iri(s), iri(p), iri(o)), Graph),
		graph::size(Graph, Size).

	test(rdf_graph_add_3_03, deterministic(Size == 8)) :-
		sample_graph(Graph0),
		graph::add(Graph0, t(iri(s4), iri(p4), iri(o4)), Graph),
		graph::size(Graph, Size).

	test(rdf_graph_add_3_04, deterministic(Size == 7)) :-
		sample_graph(Graph0),
		graph::add(Graph0, t(iri(s2), iri(p3), bnode(b1)), Graph),
		graph::size(Graph, Size).

	test(rdf_graph_add_3_05, deterministic) :-
		graph::new(Graph0),
		graph::add(Graph0, t(iri(s), iri(p), triple_term(iri(a), iri(b), literal(c, d))), Graph),
		graph::contains(Graph, t(iri(s), iri(p), triple_term(iri(a), iri(b), literal(c, d)))).

	test(rdf_graph_add_3_06, error(instantiation_error)) :-
		graph::new(Graph0),
		graph::add(Graph0, _, _).

	test(rdf_graph_add_3_07, error(instantiation_error)) :-
		graph::new(Graph0),
		graph::add(Graph0, t(iri(s), _, iri(o)), _).

	test(rdf_graph_add_3_08, error(domain_error(rdf_triple, t(iri(s), bnode(p), iri(o))))) :-
		graph::new(Graph0),
		graph::add(Graph0, t(iri(s), bnode(p), iri(o)), _).

	test(rdf_graph_add_3_09, error(domain_error(rdf_triple, t(triple_term(iri(a), iri(b), iri(c)), iri(p), iri(o))))) :-
		graph::new(Graph0),
		graph::add(Graph0, t(triple_term(iri(a), iri(b), iri(c)), iri(p), iri(o)), _).

	test(rdf_graph_add_3_10, error(domain_error(rdf_triple, q(iri(s), iri(p), iri(o), default)))) :-
		graph::new(Graph0),
		graph::add(Graph0, q(iri(s), iri(p), iri(o), default), _).

	test(rdf_graph_add_all_3_01, deterministic(Size == 3)) :-
		graph::new(Graph0),
		graph::add_all(Graph0, [t(iri(a), iri(b), iri(c)), t(iri(a), iri(b), iri(d)), t(iri(a), iri(b), iri(c)), t(iri(e), iri(b), iri(c))], Graph),
		graph::size(Graph, Size).

	test(rdf_graph_add_all_3_02, deterministic(Size == 7)) :-
		sample_graph(Graph0),
		sample(Sample),
		graph::add_all(Graph0, Sample, Graph),
		graph::size(Graph, Size).

	test(rdf_graph_add_all_3_03, error(type_error(list, foo))) :-
		graph::new(Graph0),
		graph::add_all(Graph0, foo, _).

	test(rdf_graph_add_all_3_04, error(instantiation_error)) :-
		graph::new(Graph0),
		graph::add_all(Graph0, [t(iri(a), iri(b), iri(c))| _], _).

	% remove/3 and remove_all/3 tests

	test(rdf_graph_remove_3_01, deterministic(Size == 6)) :-
		sample_graph(Graph0),
		graph::remove(Graph0, t(iri(s1), iri(p1), iri(o1)), Graph),
		graph::size(Graph, Size).

	test(rdf_graph_remove_3_02, false) :-
		sample_graph(Graph0),
		graph::remove(Graph0, t(iri(s1), iri(p1), iri(o1)), Graph),
		graph::contains(Graph, t(iri(s1), iri(p1), iri(o1))).

	test(rdf_graph_remove_3_03, deterministic(Size == 7)) :-
		sample_graph(Graph0),
		graph::remove(Graph0, t(iri(s9), iri(p9), iri(o9)), Graph),
		graph::size(Graph, Size).

	test(rdf_graph_remove_3_04, deterministic(Size == 7)) :-
		sample_graph(Graph0),
		graph::remove(Graph0, t(iri(s1), iri(p1), _), Graph),
		graph::size(Graph, Size).

	test(rdf_graph_remove_3_05, deterministic(Size == 7)) :-
		sample_graph(Graph0),
		graph::remove(Graph0, foo, Graph),
		graph::size(Graph, Size).

	test(rdf_graph_remove_3_06, deterministic) :-
		graph::new(Graph0),
		graph::add(Graph0, t(iri(s), iri(p), iri(o)), Graph1),
		graph::remove(Graph1, t(iri(s), iri(p), iri(o)), Graph),
		graph::empty(Graph),
		graph::subjects(Graph, []),
		graph::predicates(Graph, []),
		graph::objects(Graph, []),
		graph::triples(Graph, []).

	test(rdf_graph_remove_3_07, deterministic(Triples == [t(iri(s), iri(p), iri(o1)), t(iri(s2), iri(p), iri(o))])) :-
		graph::new([t(iri(s), iri(p), iri(o)), t(iri(s), iri(p), iri(o1)), t(iri(s2), iri(p), iri(o))], Graph0),
		graph::remove(Graph0, t(iri(s), iri(p), iri(o)), Graph),
		graph::triples(Graph, Triples),
		graph::subjects(Graph, [iri(s), iri(s2)]),
		graph::objects(Graph, [iri(o), iri(o1)]).

	test(rdf_graph_remove_all_3_01, deterministic) :-
		sample_graph(Graph0),
		sample(Sample),
		graph::remove_all(Graph0, Sample, Graph),
		graph::empty(Graph),
		graph::subjects(Graph, []),
		graph::predicates(Graph, []),
		graph::objects(Graph, []),
		graph::bnodes(Graph, []).

	test(rdf_graph_remove_all_3_02, deterministic(Size == 5)) :-
		sample_graph(Graph0),
		graph::remove_all(Graph0, [t(iri(s1), iri(p1), iri(o1)), t(iri(s9), iri(p1), iri(o1)), t(iri(s2), iri(p1), iri(o1))], Graph),
		graph::size(Graph, Size).

	% contains/2 tests

	test(rdf_graph_contains_2_01, deterministic) :-
		sample_graph(Graph),
		graph::contains(Graph, t(iri(s1), iri(p2), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))).

	test(rdf_graph_contains_2_02, deterministic) :-
		sample_graph(Graph),
		graph::contains(Graph, t(iri(s3), iri(p1), triple_term(iri(s1), iri(p1), bnode(b2)))).

	test(rdf_graph_contains_2_03, false) :-
		sample_graph(Graph),
		graph::contains(Graph, t(iri(s1), iri(p2), iri(o1))).

	test(rdf_graph_contains_2_04, false) :-
		sample_graph(Graph),
		graph::contains(Graph, t(iri(s1), iri(p1), _)).

	test(rdf_graph_contains_2_05, false) :-
		sample_graph(Graph),
		graph::contains(Graph, foo).

	test(rdf_graph_contains_2_06, false) :-
		graph::new(Graph),
		graph::contains(Graph, t(iri(s1), iri(p1), iri(o1))).

	% match/2 tests

	test(rdf_graph_match_2_01, deterministic) :-
		sample_graph(Graph),
		graph::match(Graph, t(iri(s1), iri(p1), iri(o1))).

	test(rdf_graph_match_2_02, false) :-
		sample_graph(Graph),
		graph::match(Graph, t(iri(s1), iri(p1), iri(o3))).

	test(rdf_graph_match_2_03, true(Objects == [iri(o1), iri(o2)])) :-
		sample_graph(Graph),
		findall(Object, graph::match(Graph, t(iri(s1), iri(p1), Object)), Objects).

	test(rdf_graph_match_2_04, true(Predicates == [iri(p1)])) :-
		sample_graph(Graph),
		findall(Predicate, graph::match(Graph, t(iri(s2), Predicate, iri(o1))), Predicates).

	test(rdf_graph_match_2_05, true(Subjects == [iri(s1), iri(s2)])) :-
		sample_graph(Graph),
		findall(Subject, graph::match(Graph, t(Subject, iri(p1), iri(o1))), Subjects).

	test(rdf_graph_match_2_06, true(Count == 4)) :-
		sample_graph(Graph),
		findall(Subject-Object, graph::match(Graph, t(Subject, iri(p1), Object)), Pairs),
		length(Pairs, Count).

	test(rdf_graph_match_2_07, true(Pairs == [iri(p1)-iri(o1), iri(p1)-iri(o2), iri(p2)-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')])) :-
		sample_graph(Graph),
		findall(Predicate-Object, graph::match(Graph, t(iri(s1), Predicate, Object)), Pairs).

	test(rdf_graph_match_2_08, true(Pairs == [iri(s1)-iri(p1), iri(s2)-iri(p1)])) :-
		sample_graph(Graph),
		findall(Subject-Predicate, graph::match(Graph, t(Subject, Predicate, iri(o1))), Pairs).

	test(rdf_graph_match_2_09, true(Count == 7)) :-
		sample_graph(Graph),
		findall(Triple, graph::match(Graph, Triple), Triples),
		length(Triples, Count).

	test(rdf_graph_match_2_10, true(Triples == [t(iri(s3), iri(p1), triple_term(iri(s1), iri(p1), bnode(b2)))])) :-
		sample_graph(Graph),
		Pattern = t(_, _, triple_term(_, _, bnode(b2))),
		findall(Pattern, graph::match(Graph, Pattern), Triples).

	test(rdf_graph_match_2_11, true(Predicates == [iri(p1)])) :-
		sample_graph(Graph),
		findall(Predicate, graph::match(Graph, t(iri(s3), Predicate, triple_term(iri(s1), _, _))), Predicates).

	test(rdf_graph_match_2_12, false) :-
		sample_graph(Graph),
		graph::match(Graph, t(iri(s1), iri(p1), triple_term(_, _, _))).

	test(rdf_graph_match_2_13, false) :-
		graph::new(Graph),
		graph::match(Graph, _).

	test(rdf_graph_match_2_14, all(Matches == Expected)) :-
		sample_graph(Graph),
		sample(Sample),
		member(Pattern, [
			t(_, _, _), t(iri(s1), _, _), t(_, iri(p1), _), t(_, _, iri(o1)), t(iri(s1), iri(p1), _),
			t(iri(s1), _, iri(o1)), t(_, iri(p1), iri(o1)), t(iri(s1), iri(p1), iri(o1)), t(bnode(b1), _, _),
			t(_, _, bnode(b1)), t(_, _, triple_term(_, _, _)), t(_, iri(p2), _), t(_, iri(p9), _), t(iri(s9), _, _), t(_, _, iri(o9))
		]),
		findall(Pattern, graph::match(Graph, Pattern), Matches0),
		findall(Pattern, member(Pattern, Sample), Expected0),
		sort(Matches0, Matches),
		sort(Expected0, Expected).

	% triples/2, size/2, subjects/2, predicates/2, objects/2, and bnodes/2 tests

	test(rdf_graph_subjects_2_01, deterministic(Subjects == [bnode(b1), iri(s1), iri(s2), iri(s3)])) :-
		sample_graph(Graph),
		graph::subjects(Graph, Subjects0),
		sort(Subjects0, Subjects).

	test(rdf_graph_subjects_2_02, deterministic(Subjects == Sorted)) :-
		sample_graph(Graph),
		graph::subjects(Graph, Subjects),
		sort(Subjects, Sorted).

	test(rdf_graph_predicates_2_01, deterministic(Predicates == [iri(p1), iri(p2), iri(p3)])) :-
		sample_graph(Graph),
		graph::predicates(Graph, Predicates).

	test(rdf_graph_objects_2_01, deterministic(Count == 6)) :-
		sample_graph(Graph),
		graph::objects(Graph, Objects),
		length(Objects, Count).

	test(rdf_graph_objects_2_02, deterministic(Objects == Sorted)) :-
		sample_graph(Graph),
		graph::objects(Graph, Objects),
		sort(Objects, Sorted).

	test(rdf_graph_bnodes_2_01, deterministic(BNodes == [bnode(b1), bnode(b2)])) :-
		sample_graph(Graph),
		graph::bnodes(Graph, BNodes).

	test(rdf_graph_bnodes_2_02, deterministic(BNodes == [])) :-
		graph::new(Graph),
		graph::bnodes(Graph, BNodes).

	test(rdf_graph_bnodes_2_03, deterministic(BNodes == [bnode(x), bnode(y), bnode(z)])) :-
		graph::new([t(iri(s), iri(p), triple_term(bnode(x), iri(p), triple_term(bnode(y), iri(p), bnode(z))))], Graph),
		graph::bnodes(Graph, BNodes).

	% union/3, merge/3, and difference/3 tests

	test(rdf_graph_union_3_01, deterministic(Size == 8)) :-
		sample_graph(Graph1),
		graph::new([t(iri(s1), iri(p1), iri(o1)), t(iri(s9), iri(p9), iri(o9))], Graph2),
		graph::union(Graph1, Graph2, Union),
		graph::size(Union, Size).

	test(rdf_graph_union_3_02, deterministic(Triples1 == Triples2)) :-
		sample_graph(Graph1),
		graph::new([t(iri(s1), iri(p1), iri(o1)), t(iri(s9), iri(p9), iri(o9))], Graph2),
		graph::union(Graph1, Graph2, Union1),
		graph::union(Graph2, Graph1, Union2),
		graph::triples(Union1, Triples1),
		graph::triples(Union2, Triples2).

	test(rdf_graph_union_3_03, deterministic) :-
		sample_graph(Graph),
		graph::new(Empty),
		graph::union(Graph, Empty, Union1),
		graph::union(Empty, Graph, Union2),
		graph::triples(Graph, Triples),
		graph::triples(Union1, Triples),
		graph::triples(Union2, Triples).

	test(rdf_graph_union_3_04, deterministic(Triples == [t(bnode(b), iri(p), iri(o)), t(bnode(b), iri(p), iri(o2))])) :-
		graph::new([t(bnode(b), iri(p), iri(o))], Graph1),
		graph::new([t(bnode(b), iri(p), iri(o2))], Graph2),
		graph::union(Graph1, Graph2, Union),
		graph::triples(Union, Triples).

	test(rdf_graph_merge_3_01, deterministic(Triples == [t(bnode(b), iri(p), iri(o)), t(bnode(b_1), iri(p), iri(o2))])) :-
		graph::new([t(bnode(b), iri(p), iri(o))], Graph1),
		graph::new([t(bnode(b), iri(p), iri(o2))], Graph2),
		graph::merge(Graph1, Graph2, Merge),
		graph::triples(Merge, Triples).

	test(rdf_graph_merge_3_02, deterministic(Triples == [t(bnode(b), iri(p), iri(o)), t(bnode(b_1), iri(p), iri(o)), t(bnode(b_2), iri(p), iri(o2))])) :-
		graph::new([t(bnode(b), iri(p), iri(o))], Graph1),
		graph::new([t(bnode(b), iri(p), iri(o2)), t(bnode(b_1), iri(p), iri(o))], Graph2),
		graph::merge(Graph1, Graph2, Merge),
		graph::triples(Merge, Triples).

	test(rdf_graph_merge_3_03, deterministic(Triples == [t(bnode(b), iri(p), triple_term(iri(a), iri(p), bnode(b))), t(bnode(b_1), iri(p), triple_term(iri(a), iri(p), bnode(b_1)))])) :-
		graph::new([t(bnode(b), iri(p), triple_term(iri(a), iri(p), bnode(b)))], Graph1),
		graph::new([t(bnode(b), iri(p), triple_term(iri(a), iri(p), bnode(b)))], Graph2),
		graph::merge(Graph1, Graph2, Merge),
		graph::triples(Merge, Triples).

	test(rdf_graph_merge_3_04, deterministic) :-
		graph::new([t(bnode(a), iri(p), iri(o))], Graph1),
		graph::new([t(bnode(b), iri(p), iri(o))], Graph2),
		graph::merge(Graph1, Graph2, Merge),
		graph::union(Graph1, Graph2, Union),
		graph::triples(Merge, Triples),
		graph::triples(Union, Triples).

	% the four triples without blank nodes are shared
	test(rdf_graph_merge_3_05, deterministic(Size == 10)) :-
		sample_graph(Graph),
		graph::merge(Graph, Graph, Merge),
		graph::size(Merge, Size).

	test(rdf_graph_merge_3_06, deterministic) :-
		sample_graph(Graph),
		graph::merge(Graph, Graph, Merge),
		graph::bnodes(Merge, BNodes),
		length(BNodes, 4).

	test(rdf_graph_difference_3_01, deterministic(Size == 5)) :-
		sample_graph(Graph1),
		graph::new([t(iri(s1), iri(p1), iri(o1)), t(iri(s9), iri(p9), iri(o9)), t(iri(s2), iri(p1), iri(o1))], Graph2),
		graph::difference(Graph1, Graph2, Difference),
		graph::size(Difference, Size).

	test(rdf_graph_difference_3_02, deterministic) :-
		sample_graph(Graph),
		graph::difference(Graph, Graph, Difference),
		graph::empty(Difference).

	test(rdf_graph_difference_3_03, deterministic) :-
		sample_graph(Graph),
		graph::new(Empty),
		graph::difference(Graph, Empty, Difference),
		graph::triples(Graph, Triples),
		graph::triples(Difference, Triples).

	test(rdf_graph_difference_3_04, deterministic(Triples == [t(iri(zz), iri(p), iri(o))])) :-
		graph::new([t(iri(s1), iri(p1), iri(o1)), t(iri(zz), iri(p), iri(o))], Graph1),
		sample_graph(Graph2),
		graph::difference(Graph1, Graph2, Difference),
		graph::triples(Difference, Triples).

	test(rdf_graph_difference_3_05, deterministic(Triples == [t(iri(a), iri(p), iri(o))])) :-
		graph::new([t(iri(a), iri(p), iri(o)), t(iri(b), iri(p), iri(o))], Graph1),
		graph::new([t(iri(b), iri(p), iri(o)), t(iri(c), iri(p), iri(o))], Graph2),
		graph::difference(Graph1, Graph2, Difference),
		graph::triples(Difference, Triples).

	% rdf_version/2 tests

	test(rdf_graph_rdf_version_2_01, deterministic(Version == '1.1')) :-
		graph::new(Graph),
		graph::rdf_version(Graph, Version).

	test(rdf_graph_rdf_version_2_02, deterministic(Version == '1.2')) :-
		sample_graph(Graph),
		graph::rdf_version(Graph, Version).

	test(rdf_graph_rdf_version_2_03, deterministic(Version == '1.1')) :-
		graph::new([t(iri(s), iri(p), lang_literal(a, en)), t(iri(s), iri(p), iri(o))], Graph),
		graph::rdf_version(Graph, Version).

	test(rdf_graph_rdf_version_2_04, deterministic(Version == '1.2')) :-
		graph::new([t(iri(s), iri(p), dir_lang_literal(a, en, ltr))], Graph),
		graph::rdf_version(Graph, Version).

	test(rdf_graph_rdf_version_2_05, deterministic(Version == '1.1')) :-
		sample_graph(Graph0),
		graph::remove(Graph0, t(iri(s3), iri(p1), triple_term(iri(s1), iri(p1), bnode(b2))), Graph),
		graph::rdf_version(Graph, Version).

	% as_directed_graph/2-3 and from_directed_graph/3 tests

	test(rdf_graph_as_directed_graph_2_01, deterministic(Edges == [])) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, DirectedGraph),
		directed_graph::edges(DirectedGraph, Edges).

	% literals and triple terms are not selected by default
	test(rdf_graph_as_directed_graph_2_02, deterministic(Edges == [iri(s1)-iri(o1), iri(s1)-iri(o2), iri(s2)-bnode(b1), iri(s2)-iri(o1)])) :-
		sample_graph(Graph),
		graph::as_directed_graph(Graph, DirectedGraph),
		directed_graph::edges(DirectedGraph, Edges).

	test(rdf_graph_as_directed_graph_3_01, deterministic(Edges == [iri(s1)-iri(o1), iri(s1)-iri(o2), iri(s2)-iri(o1)])) :-
		sample_graph(Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [predicates([iri(p1)])]),
		directed_graph::edges(DirectedGraph, Edges).

	test(rdf_graph_as_directed_graph_3_02, deterministic(Edges == [iri(s2)-bnode(b1)])) :-
		sample_graph(Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [predicates([iri(p3)])]),
		directed_graph::edges(DirectedGraph, Edges).

	test(rdf_graph_as_directed_graph_3_03, deterministic) :-
		sample_graph(Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [predicates([])]),
		directed_graph::empty(DirectedGraph).

	test(rdf_graph_as_directed_graph_3_04, deterministic(Edges == [bnode(b1)-lang_literal(x, en), iri(s1)-iri(o1), iri(s1)-iri(o2), iri(s1)-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), iri(s2)-bnode(b1), iri(s2)-iri(o1)])) :-
		sample_graph(Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [include_literals(true)]),
		directed_graph::edges(DirectedGraph, Edges).

	test(rdf_graph_as_directed_graph_3_05, deterministic(Edges == [iri(s1)-iri(o1), iri(s1)-iri(o2), iri(s2)-iri(o1)])) :-
		sample_graph(Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [include_bnodes(false)]),
		directed_graph::edges(DirectedGraph, Edges).

	% distinct predicates between the same subject and object are collapsed into a single edge
	test(rdf_graph_as_directed_graph_3_06, deterministic(Edges == [iri(s)-iri(o)])) :-
		graph::new([t(iri(s), iri(p1), iri(o)), t(iri(s), iri(p2), iri(o))], Graph),
		graph::as_directed_graph(Graph, DirectedGraph),
		directed_graph::edges(DirectedGraph, Edges).

	test(rdf_graph_as_directed_graph_3_07, error(instantiation_error)) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, _, _).

	test(rdf_graph_as_directed_graph_3_08, error(type_error(list, foo))) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, _, foo).

	test(rdf_graph_as_directed_graph_3_09, error(instantiation_error)) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, _, [_]).

	test(rdf_graph_as_directed_graph_3_10, error(type_error(compound, foo))) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, _, [foo]).

	test(rdf_graph_as_directed_graph_3_11, error(domain_error(option, foo(bar)))) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, _, [foo(bar)]).

	test(rdf_graph_as_directed_graph_3_12, error(domain_error(option, predicates([foo])))) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, _, [predicates([foo])]).

	test(rdf_graph_as_directed_graph_3_13, error(domain_error(option, include_literals(maybe)))) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, _, [include_literals(maybe)]).

	test(rdf_graph_as_directed_graph_3_14, error(domain_error(option, include_bnodes(1)))) :-
		graph::new(Graph),
		graph::as_directed_graph(Graph, _, [include_bnodes(1)]).

	% detect cycles in a class hierarchy
	test(rdf_graph_as_directed_graph_3_15, deterministic) :-
		graph::new([t(iri(a), iri(sub_class_of), iri(b)), t(iri(b), iri(sub_class_of), iri(c)), t(iri(c), iri(sub_class_of), iri(a))], Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [predicates([iri(sub_class_of)])]),
		directed_graph::has_cycle(DirectedGraph).

	test(rdf_graph_as_directed_graph_3_16, deterministic(Sorted == [iri(a), iri(b), iri(c)])) :-
		graph::new([t(iri(a), iri(sub_class_of), iri(b)), t(iri(b), iri(sub_class_of), iri(c))], Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [predicates([iri(sub_class_of)])]),
		directed_graph::topological_sort(DirectedGraph, Sorted).

	% compute the transitive closure of a class hierarchy
	test(rdf_graph_as_directed_graph_3_17, deterministic(Reachable == [iri(a), iri(b), iri(c)])) :-
		graph::new([t(iri(a), iri(sub_class_of), iri(b)), t(iri(b), iri(sub_class_of), iri(c))], Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [predicates([iri(sub_class_of)])]),
		directed_graph::reachable(iri(a), DirectedGraph, Reachable0),
		sort(Reachable0, Reachable).

	test(rdf_graph_as_directed_graph_3_18, deterministic(Edges == [iri(s)-dir_lang_literal(a, en, ltr)])) :-
		graph::new([t(iri(s), iri(p), dir_lang_literal(a, en, ltr))], Graph),
		graph::as_directed_graph(Graph, DirectedGraph, [include_literals(true)]),
		directed_graph::edges(DirectedGraph, Edges).

	test(rdf_graph_as_directed_graph_3_19, deterministic(Edges == [])) :-
		graph::new([t(iri(s), iri(p), dir_lang_literal(a, en, ltr))], Graph),
		graph::as_directed_graph(Graph, DirectedGraph),
		directed_graph::edges(DirectedGraph, Edges).

	test(rdf_graph_from_directed_graph_3_01, deterministic) :-
		directed_graph::new(DirectedGraph),
		graph::from_directed_graph(DirectedGraph, iri(p), Graph),
		graph::empty(Graph).

	test(rdf_graph_from_directed_graph_3_02, deterministic(Triples == [t(iri(a), iri(p), iri(b)), t(iri(a), iri(p), iri(c)), t(iri(b), iri(p), iri(c))])) :-
		directed_graph::new([], [iri(a)-iri(b), iri(a)-iri(c), iri(b)-iri(c)], DirectedGraph),
		graph::from_directed_graph(DirectedGraph, iri(p), Graph),
		graph::triples(Graph, Triples).

	test(rdf_graph_from_directed_graph_3_03, deterministic(Triples == [t(bnode(b), iri(p), iri(c))])) :-
		directed_graph::new([], [bnode(b)-iri(c)], DirectedGraph),
		graph::from_directed_graph(DirectedGraph, iri(p), Graph),
		graph::triples(Graph, Triples).

	test(rdf_graph_from_directed_graph_3_04, error(instantiation_error)) :-
		directed_graph::new(DirectedGraph),
		graph::from_directed_graph(DirectedGraph, _, _).

	test(rdf_graph_from_directed_graph_3_05, error(type_error(rdf_iri, foo))) :-
		directed_graph::new(DirectedGraph),
		graph::from_directed_graph(DirectedGraph, foo, _).

	test(rdf_graph_from_directed_graph_3_06, error(domain_error(rdf_triple, t(literal(a, b), iri(p), iri(c))))) :-
		directed_graph::new([], [literal(a, b)-iri(c)], DirectedGraph),
		graph::from_directed_graph(DirectedGraph, iri(p), _).

	% the projection of a graph with a single predicate is recovered by converting back
	test(rdf_graph_from_directed_graph_3_07, deterministic(Triples == Sorted)) :-
		Triples0 = [t(iri(a), iri(p), iri(b)), t(iri(b), iri(p), bnode(c)), t(bnode(c), iri(p), iri(a))],
		sort(Triples0, Sorted),
		graph::new(Triples0, Graph0),
		graph::as_directed_graph(Graph0, DirectedGraph),
		graph::from_directed_graph(DirectedGraph, iri(p), Graph),
		graph::triples(Graph, Triples).

	% property-based tests using arbitrary triples

	test(rdf_graph_arbitrary_graphs_1_01, deterministic) :-
		arbitrary_triples(200, Triples),
		graph::new(Triples, Graph),
		sort(Triples, Sorted),
		graph::triples(Graph, Sorted),
		length(Sorted, Size),
		graph::size(Graph, Size).

	test(rdf_graph_arbitrary_graphs_1_02, all(graph::contains(Graph, Triple))) :-
		arbitrary_triples(100, Triples),
		graph::new(Triples, Graph),
		member(Triple, Triples).

	test(rdf_graph_arbitrary_graphs_1_03, all(Matches == Expected)) :-
		arbitrary_triples(100, Triples),
		graph::new(Triples, Graph),
		member(t(S, P, O), Triples),
		member(Pattern, [t(S, _, _), t(_, P, _), t(_, _, O), t(S, P, _), t(S, _, O), t(_, P, O), t(S, P, O)]),
		findall(Pattern, graph::match(Graph, Pattern), Matches0),
		findall(Pattern, member(Pattern, Triples), Expected0),
		sort(Matches0, Matches),
		sort(Expected0, Expected).

	test(rdf_graph_arbitrary_graphs_1_04, deterministic) :-
		arbitrary_triples(100, Triples),
		graph::new(Triples, Graph0),
		graph::remove_all(Graph0, Triples, Graph),
		graph::empty(Graph),
		graph::subjects(Graph, []),
		graph::predicates(Graph, []),
		graph::objects(Graph, []).

	test(rdf_graph_arbitrary_graphs_1_05, deterministic) :-
		arbitrary_triples(100, Triples1),
		arbitrary_triples(100, Triples2),
		graph::new(Triples1, Graph1),
		graph::new(Triples2, Graph2),
		graph::union(Graph1, Graph2, Union),
		graph::difference(Union, Graph2, Difference),
		graph::difference(Graph1, Graph2, Expected),
		graph::triples(Difference, Triples),
		graph::triples(Expected, Triples),
		graph::merge(Graph1, Graph2, Merge),
		graph::size(Graph1, Size1),
		graph::size(Graph2, Size2),
		graph::size(Merge, Size),
		Size =< Size1 + Size2,
		Size >= Size1.

	test(rdf_graph_arbitrary_graphs_1_06, deterministic) :-
		arbitrary_triples(100, Triples1),
		arbitrary_triples(100, Triples2),
		graph::new(Triples1, Graph1),
		graph::new(Triples2, Graph2),
		graph::merge(Graph1, Graph2, Merge),
		graph::size(Graph1, Size1),
		graph::size(Graph2, Size2),
		graph::size(Merge, Size),
		% only triples without blank nodes can be shared
		graph::triples(Graph2, TriplesB),
		findall(Triple, (member(Triple, TriplesB), graph::contains(Graph1, Triple), \+ has_bnode(Triple)), SharedTriples),
		length(SharedTriples, Shared),
		Size =:= Size1 + Size2 - Shared.

	% as_facts/2-3 and from_facts/2-3 tests

	test(rdf_graph_as_facts_2_01, deterministic(Facts == Expected)) :-
		sample(Sample),
		sample_graph(Graph),
		graph::as_facts(Graph, Facts),
		findall(triple(Subject, Predicate, Object), member(t(Subject, Predicate, Object), Sample), Facts0),
		sort(Facts0, Expected).

	test(rdf_graph_as_facts_2_02, deterministic(Facts == [])) :-
		graph::new(Graph),
		graph::as_facts(Graph, Facts).

	test(rdf_graph_as_facts_3_01, deterministic) :-
		sample_graph(Graph),
		graph::as_facts(Graph, Facts, [terms(flat)]),
		Facts \== [],
		forall(
			member(triple(Subject, Predicate, Object), Facts),
			(	atom(Subject), atom(Predicate), atom(Object)
			)
		),
		memberchk(triple('<s3>', '<p1>', '<<( <s1> <p1> _:b2 )>>'), Facts).

	test(rdf_graph_as_facts_3_02, deterministic(Facts == Expected)) :-
		graph::new([t(iri(s1), iri(p1), iri(o1)), t(iri(s2), iri(p1), iri(o1))], Graph),
		graph::as_facts(Graph, Facts, [shape(quad), functor(fact)]),
		Expected = [fact(iri(s1), iri(p1), iri(o1), default), fact(iri(s2), iri(p1), iri(o1), default)].

	test(rdf_graph_as_facts_3_03, deterministic(Facts == Expected)) :-
		graph::new([t(iri(s3), iri(p1), triple_term(iri(s1), iri(p1), bnode(b2)))], Graph),
		graph::as_facts(Graph, Facts, [terms(flat), triple_terms(reified)]),
		Expected = [
			triple('<s3>', '<p1>', '<<( <s1> <p1> _:b2 )>>'),
			triple_term('<<( <s1> <p1> _:b2 )>>', '<s1>', '<p1>', '_:b2')
		].

	test(rdf_graph_as_facts_3_04, deterministic(Facts == [])) :-
		sample_graph(Graph),
		graph::as_facts(Graph, Facts, [graph(iri(g))]).

	test(rdf_graph_as_facts_3_05, error(domain_error(option, shape(foo)))) :-
		sample_graph(Graph),
		graph::as_facts(Graph, _, [shape(foo)]).

	test(rdf_graph_as_facts_3_06, error(instantiation_error)) :-
		sample_graph(Graph),
		graph::as_facts(Graph, _, _).

	test(rdf_graph_as_facts_3_07, error(domain_error(rdf_flat_term, bnode('a b')))) :-
		graph::new([t(bnode('a b'), iri(p), iri(o))], Graph),
		graph::as_facts(Graph, _, [terms(flat)]).

	test(rdf_graph_from_facts_2_01, deterministic(Triples == Expected)) :-
		sample(Sample),
		sample_graph(Graph0),
		graph::as_facts(Graph0, Facts),
		graph::from_facts(Facts, Graph),
		graph::triples(Graph, Triples),
		sort(Sample, Expected).

	test(rdf_graph_from_facts_2_02, deterministic) :-
		graph::from_facts([], Graph),
		graph::empty(Graph).

	test(rdf_graph_from_facts_3_01, all(Triples == Expected)) :-
		sample_graph(Graph0),
		graph::triples(Graph0, Expected),
		facts_options(Options),
		graph::as_facts(Graph0, Facts, Options),
		graph::from_facts(Facts, Graph, Options),
		graph::triples(Graph, Triples).

	% quad facts in the default graph are accepted
	test(rdf_graph_from_facts_3_02, deterministic(Triples == Expected)) :-
		sample_graph(Graph0),
		graph::as_facts(Graph0, Facts, [shape(quad)]),
		graph::from_facts(Facts, Graph, [shape(quad)]),
		graph::triples(Graph, Triples),
		graph::triples(Graph0, Expected).

	test(rdf_graph_from_facts_3_03, deterministic(Triples == [t(iri(s), iri(p), iri(o))])) :-
		graph::from_facts([f(iri(s), iri(p), iri(o)), other(a)], Graph, [functor(f), other_facts(ignore)]),
		graph::triples(Graph, Triples).

	% a graph has no named graphs
	test(rdf_graph_from_facts_3_04, error(domain_error(rdf_triple, q(iri(s), iri(p), iri(o), iri(g))))) :-
		graph::from_facts([quad(iri(s), iri(p), iri(o), iri(g))], _, [shape(quad)]).

	test(rdf_graph_from_facts_3_05, error(domain_error(rdf_triple, q(iri(s), iri(p), iri(o), iri(g))))) :-
		graph::from_facts([triple(iri(s), iri(p), iri(o))], _, [graph(iri(g))]).

	test(rdf_graph_from_facts_3_06, error(domain_error(rdf_triple, graph(iri(g))))) :-
		graph::from_facts([graph(iri(g))], _, [shape(quad), graph_facts(true)]).

	test(rdf_graph_from_facts_3_07, error(domain_error(rdf_fact, triple(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri(p), iri(o))))) :-
		graph::from_facts([triple(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri(p), iri(o))], _).

	test(rdf_graph_from_facts_3_08, error(domain_error(rdf_flat_term, foo))) :-
		graph::from_facts([triple(foo, '<p>', '<o>')], _, [terms(flat)]).

	test(rdf_graph_from_facts_3_09, error(instantiation_error)) :-
		graph::from_facts(_, _).

	test(rdf_graph_from_facts_3_10, error(type_error(list, foo))) :-
		graph::from_facts(foo, _).

	test(rdf_graph_from_facts_3_11, error(domain_error(option, terms(foo)))) :-
		graph::from_facts([], _, [terms(foo)]).

	% facts of random graphs
	test(rdf_graph_from_facts_3_12, all(graph::triples(Graph, Triples))) :-
		between(1, 25, N),
		arbitrary_triples(N, Triples0),
		sort(Triples0, Triples),
		graph::new(Triples, Graph0),
		facts_options(Options),
		graph::as_facts(Graph0, Facts, Options),
		graph::from_facts(Facts, Graph, Options).

	% auxiliary predicates

	% all the combinations of term encoding and triple terms mode
	facts_options([terms(Terms), triple_terms(TripleTerms)]) :-
		member(Terms, [structured, flat]),
		member(TripleTerms, [nested, reified]).

	has_bnode(t(Subject, _, Object)) :-
		(	Subject = bnode(_) -> true
		;	Object = bnode(_)
		).

	arbitrary_triples(N, Triples) :-
		findall(
			Triple,
			(	between(1, N, Index),
				arbitrary_triple(Index, Triple)
			),
			Triples
		).

	arbitrary_triple(_, Triple) :-
		type::arbitrary(rdf_triple, Triple).

	% sample triples (including a duplicate); blank nodes in subject and object positions and in a triple term

	sample([
		t(iri(s1), iri(p1), iri(o1)),
		t(iri(s1), iri(p1), iri(o2)),
		t(iri(s1), iri(p2), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')),
		t(iri(s2), iri(p1), iri(o1)),
		t(bnode(b1), iri(p2), lang_literal(x, en)),
		t(iri(s2), iri(p3), bnode(b1)),
		t(iri(s3), iri(p1), triple_term(iri(s1), iri(p1), bnode(b2))),
		t(iri(s1), iri(p1), iri(o1))
	]).

	sample_graph(Graph) :-
		sample(Triples),
		graph::new(Triples, Graph).
