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


	cover(rdf_dataset(_, _)).

	:- uses(list, [
		length/2, member/2
	]).

	:- uses(integer, [
		between/3
	]).

	% new/1-2 and empty/1 tests

	test(rdf_dataset_new_1_01, deterministic) :-
		dataset::new(Dataset),
		dataset::empty(Dataset),
		dataset::size(Dataset, 0),
		dataset::quads(Dataset, []),
		dataset::graph_names(Dataset, []).

	test(rdf_dataset_new_2_01, deterministic(Size == 7)) :-
		sample_dataset(Dataset),
		dataset::size(Dataset, Size).

	test(rdf_dataset_new_2_02, deterministic(Quads == Sorted)) :-
		sample(Sample),
		sort(Sample, Sorted),
		sample_dataset(Dataset),
		dataset::quads(Dataset, Quads).

	test(rdf_dataset_new_2_03, deterministic) :-
		dataset::new([], Dataset),
		dataset::empty(Dataset).

	test(rdf_dataset_new_2_04, false) :-
		sample_dataset(Dataset),
		dataset::empty(Dataset).

	test(rdf_dataset_new_2_05, error(instantiation_error)) :-
		dataset::new(_, _).

	test(rdf_dataset_new_2_06, error(instantiation_error)) :-
		dataset::new([_], _).

	test(rdf_dataset_new_2_07, error(instantiation_error)) :-
		dataset::new([q(iri(s), iri(p), _, default)], _).

	test(rdf_dataset_new_2_08, error(type_error(list, foo))) :-
		dataset::new(foo, _).

	test(rdf_dataset_new_2_09, error(domain_error(rdf_quad, q(literal(a, b), iri(p), iri(o), default)))) :-
		dataset::new([q(literal(a, b), iri(p), iri(o), default)], _).

	test(rdf_dataset_new_2_10, error(domain_error(rdf_quad, q(iri(s), iri(p), iri(o), literal(a, b))))) :-
		dataset::new([q(iri(s), iri(p), iri(o), literal(a, b))], _).

	test(rdf_dataset_new_2_11, error(domain_error(rdf_quad, t(iri(s), iri(p), iri(o))))) :-
		dataset::new([t(iri(s), iri(p), iri(o))], _).

	% add/3, add_all/3, remove/3, remove_all/3, and remove_graph/3 tests

	test(rdf_dataset_add_3_01, deterministic(Size == 1)) :-
		dataset::new(Dataset0),
		dataset::add(Dataset0, q(iri(s), iri(p), iri(o), default), Dataset),
		dataset::size(Dataset, Size).

	test(rdf_dataset_add_3_02, deterministic) :-
		sample_dataset(Dataset0),
		dataset::add(Dataset0, q(iri(s1), iri(p1), iri(o1), default), Dataset),
		Dataset == Dataset0.

	test(rdf_dataset_add_3_03, deterministic) :-
		sample_dataset(Dataset0),
		dataset::add(Dataset0, q(iri(s2), iri(p2), iri(o1), iri(g1)), Dataset),
		Dataset == Dataset0.

	test(rdf_dataset_add_3_04, deterministic(Names == [iri(g1), iri(g2), iri(g3)])) :-
		sample_dataset(Dataset0),
		dataset::add(Dataset0, q(iri(s), iri(p), iri(o), iri(g3)), Dataset),
		dataset::graph_names(Dataset, Names).

	test(rdf_dataset_add_3_05, deterministic(Size == 8)) :-
		sample_dataset(Dataset0),
		dataset::add(Dataset0, q(iri(s1), iri(p1), iri(o2), iri(g2)), Dataset),
		dataset::size(Dataset, Size).

	test(rdf_dataset_add_3_06, error(instantiation_error)) :-
		dataset::new(Dataset),
		dataset::add(Dataset, _, _).

	test(rdf_dataset_add_3_07, error(domain_error(rdf_quad, foo))) :-
		dataset::new(Dataset),
		dataset::add(Dataset, foo, _).

	test(rdf_dataset_add_all_3_01, deterministic(Size == 2)) :-
		dataset::new(Dataset0),
		dataset::add_all(Dataset0, [q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), iri(g)), q(iri(s), iri(p), iri(o), iri(g))], Dataset),
		dataset::size(Dataset, Size).

	test(rdf_dataset_add_all_3_02, error(type_error(list, foo))) :-
		dataset::new(Dataset),
		dataset::add_all(Dataset, foo, _).

	test(rdf_dataset_remove_3_01, deterministic(Size == 6)) :-
		sample_dataset(Dataset0),
		dataset::remove(Dataset0, q(iri(s1), iri(p1), iri(o2), default), Dataset),
		dataset::size(Dataset, Size).

	test(rdf_dataset_remove_3_02, deterministic(Names == [iri(g1), iri(g2)])) :-
		sample_dataset(Dataset0),
		sample_g2_quads(Quads),
		dataset::remove_all(Dataset0, Quads, Dataset),
		dataset::graph_names(Dataset, Names).

	% removing a quad that is not in the dataset returns the same dataset
	test(rdf_dataset_remove_3_03, deterministic) :-
		sample_dataset(Dataset0),
		dataset::remove(Dataset0, q(iri(x), iri(p1), iri(o2), default), Dataset),
		Dataset == Dataset0.

	test(rdf_dataset_remove_3_04, deterministic) :-
		sample_dataset(Dataset0),
		dataset::remove(Dataset0, q(iri(s1), iri(p1), iri(o1), iri(unknown)), Dataset),
		Dataset == Dataset0.

	test(rdf_dataset_remove_3_05, deterministic) :-
		sample_dataset(Dataset0),
		dataset::remove(Dataset0, q(iri(s1), iri(p1), _, default), Dataset),
		Dataset == Dataset0.

	% the graph remains in the dataset when its last triple is removed
	test(rdf_dataset_remove_3_06, deterministic) :-
		dataset::new(Dataset0),
		dataset::add(Dataset0, q(iri(s), iri(p), iri(o), iri(g)), Dataset1),
		dataset::remove(Dataset1, q(iri(s), iri(p), iri(o), iri(g)), Dataset),
		dataset::empty(Dataset),
		dataset::graph_names(Dataset, [iri(g)]),
		dataset::triples(Dataset, iri(g), []).

	test(rdf_dataset_remove_3_07, deterministic) :-
		dataset::new(Dataset0),
		dataset::add(Dataset0, q(iri(s), iri(p), iri(o), iri(g)), Dataset1),
		dataset::remove(Dataset1, q(iri(s), iri(p), iri(o), iri(g)), Dataset2),
		dataset::remove_graph(Dataset2, iri(g), Dataset),
		dataset::graph_names(Dataset, []).

	% add_graph/3 and has_graph/2 tests

	test(rdf_dataset_add_graph_3_01, deterministic) :-
		dataset::new(Dataset0),
		dataset::add_graph(Dataset0, iri(g), Dataset),
		dataset::empty(Dataset),
		dataset::size(Dataset, 0),
		dataset::graph_names(Dataset, [iri(g)]),
		dataset::has_graph(Dataset, iri(g)),
		dataset::triples(Dataset, iri(g), []),
		dataset::quads(Dataset, []).

	test(rdf_dataset_add_graph_3_02, deterministic) :-
		dataset::new(Dataset0),
		dataset::add_graph(Dataset0, bnode(g), Dataset),
		dataset::graph_names(Dataset, [bnode(g)]).

	test(rdf_dataset_add_graph_3_03, deterministic) :-
		sample_dataset(Dataset0),
		dataset::add_graph(Dataset0, iri(g1), Dataset),
		Dataset == Dataset0.

	test(rdf_dataset_add_graph_3_04, deterministic(Size == 8)) :-
		sample_dataset(Dataset0),
		dataset::add_graph(Dataset0, iri(g3), Dataset1),
		dataset::add(Dataset1, q(iri(s), iri(p), iri(o), iri(g3)), Dataset),
		dataset::size(Dataset, Size).

	test(rdf_dataset_add_graph_3_05, error(instantiation_error)) :-
		dataset::new(Dataset),
		dataset::add_graph(Dataset, _, _).

	test(rdf_dataset_add_graph_3_06, error(domain_error(rdf_graph_name, default))) :-
		dataset::new(Dataset),
		dataset::add_graph(Dataset, default, _).

	test(rdf_dataset_add_graph_3_07, error(domain_error(rdf_graph_name, literal(a, b)))) :-
		dataset::new(Dataset),
		dataset::add_graph(Dataset, literal(a, b), _).

	test(rdf_dataset_has_graph_2_01, true) :-
		dataset::new(Dataset),
		dataset::has_graph(Dataset, default).

	test(rdf_dataset_has_graph_2_02, true) :-
		sample_dataset(Dataset),
		dataset::has_graph(Dataset, iri(g1)).

	test(rdf_dataset_has_graph_2_03, false) :-
		sample_dataset(Dataset),
		dataset::has_graph(Dataset, iri(unknown)).

	test(rdf_dataset_remove_graph_3_01, deterministic(Size == 5)) :-
		sample_dataset(Dataset0),
		dataset::remove_graph(Dataset0, default, Dataset),
		dataset::size(Dataset, Size).

	test(rdf_dataset_remove_graph_3_02, deterministic(Names == [iri(g2)])) :-
		sample_dataset(Dataset0),
		dataset::remove_graph(Dataset0, iri(g1), Dataset),
		dataset::graph_names(Dataset, Names).

	test(rdf_dataset_remove_graph_3_03, deterministic(Size == 3)) :-
		sample_dataset(Dataset0),
		dataset::remove_graph(Dataset0, iri(g1), Dataset1),
		dataset::remove_graph(Dataset1, default, Dataset),
		dataset::size(Dataset, Size).

	test(rdf_dataset_remove_graph_3_04, deterministic) :-
		sample_dataset(Dataset0),
		dataset::remove_graph(Dataset0, iri(unknown), Dataset),
		Dataset == Dataset0.

	% contains/2 tests

	test(rdf_dataset_contains_2_01, true) :-
		sample_dataset(Dataset),
		dataset::contains(Dataset, q(iri(s1), iri(p1), iri(o1), default)).

	test(rdf_dataset_contains_2_02, true) :-
		sample_dataset(Dataset),
		dataset::contains(Dataset, q(iri(s2), iri(p2), iri(o1), iri(g1))).

	test(rdf_dataset_contains_2_03, false) :-
		sample_dataset(Dataset),
		dataset::contains(Dataset, q(iri(s2), iri(p2), iri(o1), default)).

	test(rdf_dataset_contains_2_04, false) :-
		sample_dataset(Dataset),
		dataset::contains(Dataset, q(iri(s2), iri(p2), iri(o1), iri(unknown))).

	test(rdf_dataset_contains_2_05, false) :-
		sample_dataset(Dataset),
		dataset::contains(Dataset, q(iri(s1), iri(p1), _, default)).

	% match/2 tests

	test(rdf_dataset_match_2_01, deterministic(Quads == [q(iri(s1), iri(p1), iri(o1), default), q(iri(s1), iri(p1), iri(o2), default)])) :-
		sample_dataset(Dataset),
		findall(q(iri(s1), iri(p1), O, default), dataset::match(Dataset, q(iri(s1), iri(p1), O, default)), Quads0),
		sort(Quads0, Quads).

	test(rdf_dataset_match_2_02, deterministic(Names == [default, iri(g1), iri(g2)])) :-
		sample_dataset(Dataset),
		findall(Name, dataset::match(Dataset, q(iri(s1), iri(p1), iri(o1), Name)), Names0),
		sort(Names0, Names).

	test(rdf_dataset_match_2_03, deterministic(Quads == [q(iri(s1), iri(p1), iri(o1), iri(g1)), q(iri(s2), iri(p2), iri(o1), iri(g1))])) :-
		sample_dataset(Dataset),
		findall(q(S, P, O, iri(g1)), dataset::match(Dataset, q(S, P, O, iri(g1))), Quads0),
		sort(Quads0, Quads).

	test(rdf_dataset_match_2_04, deterministic(Size == 7)) :-
		sample_dataset(Dataset),
		findall(Quad, dataset::match(Dataset, Quad), Quads),
		length(Quads, Size).

	test(rdf_dataset_match_2_05, deterministic(Size == 2)) :-
		sample_dataset(Dataset),
		findall(q(S, P, O, default), dataset::match(Dataset, q(S, P, O, default)), Quads),
		length(Quads, Size).

	test(rdf_dataset_match_2_06, false) :-
		sample_dataset(Dataset),
		dataset::match(Dataset, q(_, _, _, iri(unknown))).

	test(rdf_dataset_match_2_07, deterministic(Names == [iri(g2)])) :-
		sample_dataset(Dataset),
		findall(Name, dataset::match(Dataset, q(iri(s3), iri(p3), _, Name)), Names0),
		sort(Names0, Names).

	test(rdf_dataset_match_2_08, deterministic(Size == 5)) :-
		sample_dataset(Dataset),
		findall(q(S, P, O, iri(N)), dataset::match(Dataset, q(S, P, O, iri(N))), Quads),
		length(Quads, Size).

	% quads/2, triples/3, and graph_names/2 tests

	test(rdf_dataset_triples_3_01, deterministic(Triples == [t(iri(s1), iri(p1), iri(o1)), t(iri(s1), iri(p1), iri(o2))])) :-
		sample_dataset(Dataset),
		dataset::triples(Dataset, default, Triples).

	test(rdf_dataset_triples_3_02, deterministic(Triples == [t(iri(s1), iri(p1), iri(o1)), t(iri(s2), iri(p2), iri(o1))])) :-
		sample_dataset(Dataset),
		dataset::triples(Dataset, iri(g1), Triples).

	test(rdf_dataset_triples_3_03, deterministic(Triples == [])) :-
		sample_dataset(Dataset),
		dataset::triples(Dataset, iri(unknown), Triples).

	test(rdf_dataset_graph_names_2_01, deterministic(Names == [iri(g1), iri(g2)])) :-
		sample_dataset(Dataset),
		dataset::graph_names(Dataset, Names).

	test(rdf_dataset_graph_names_2_02, deterministic(Names == [bnode(g), iri(g)])) :-
		dataset::new([q(iri(s), iri(p), iri(o), iri(g)), q(iri(s), iri(p), iri(o), bnode(g))], Dataset),
		dataset::graph_names(Dataset, Names).

	% rdf_version/2 tests

	test(rdf_dataset_rdf_version_2_01, deterministic(Version == '1.1')) :-
		dataset::new(Dataset),
		dataset::rdf_version(Dataset, Version).

	test(rdf_dataset_rdf_version_2_02, deterministic(Version == '1.2')) :-
		sample_dataset(Dataset),
		dataset::rdf_version(Dataset, Version).

	test(rdf_dataset_rdf_version_2_03, deterministic(Version == '1.2')) :-
		dataset::new([q(iri(s), iri(p), dir_lang_literal(a, en, ltr), default)], Dataset),
		dataset::rdf_version(Dataset, Version).

	test(rdf_dataset_rdf_version_2_04, deterministic(Version == '1.2')) :-
		dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), triple_term(iri(a), iri(b), iri(c)), iri(g))], Dataset),
		dataset::rdf_version(Dataset, Version).

	test(rdf_dataset_rdf_version_2_05, deterministic(Version == '1.1')) :-
		dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), iri(g))], Dataset),
		dataset::rdf_version(Dataset, Version).

	% union/3, merge/3, and difference/3 tests

	test(rdf_dataset_union_3_01, deterministic(Quads == Expected)) :-
		dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), iri(g1))], Dataset1),
		dataset::new([q(iri(s), iri(p), iri(o2), default), q(iri(s), iri(p), iri(o), iri(g2)), q(iri(s), iri(p), iri(o3), iri(g1))], Dataset2),
		dataset::union(Dataset1, Dataset2, Union),
		dataset::quads(Union, Quads),
		sort([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o2), default), q(iri(s), iri(p), iri(o), iri(g1)), q(iri(s), iri(p), iri(o3), iri(g1)), q(iri(s), iri(p), iri(o), iri(g2))], Expected).

	test(rdf_dataset_union_3_02, deterministic(Size == 7)) :-
		sample_dataset(Dataset),
		dataset::union(Dataset, Dataset, Union),
		dataset::size(Union, Size).

	test(rdf_dataset_union_3_03, deterministic(Names == [iri(g)])) :-
		dataset::new(Dataset1),
		dataset::new([q(iri(s), iri(p), iri(o), iri(g))], Dataset2),
		dataset::union(Dataset1, Dataset2, Union),
		dataset::graph_names(Union, Names).

	test(rdf_dataset_difference_3_01, deterministic(Quads == Expected)) :-
		dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o2), default), q(iri(s), iri(p), iri(o), iri(g1)), q(iri(s), iri(p), iri(o), iri(g2))], Dataset1),
		dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), iri(g2)), q(iri(s), iri(p), iri(o), iri(g3))], Dataset2),
		dataset::difference(Dataset1, Dataset2, Difference),
		dataset::quads(Difference, Quads),
		sort([q(iri(s), iri(p), iri(o2), default), q(iri(s), iri(p), iri(o), iri(g1))], Expected).

	test(rdf_dataset_difference_3_02, deterministic(Names-Size == [iri(g1), iri(g2)]-2)) :-
		dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), iri(g1)), q(iri(s), iri(p), iri(o), iri(g2))], Dataset1),
		dataset::new([q(iri(s), iri(p), iri(o), iri(g2))], Dataset2),
		dataset::difference(Dataset1, Dataset2, Difference),
		dataset::graph_names(Difference, Names),
		dataset::size(Difference, Size).

	test(rdf_dataset_difference_3_03, deterministic) :-
		sample_dataset(Dataset),
		dataset::difference(Dataset, Dataset, Difference),
		dataset::empty(Difference),
		dataset::graph_names(Difference, [iri(g1), iri(g2)]).

	test(rdf_dataset_union_3_04, deterministic(Names == [iri(g1), iri(g2), iri(g3)])) :-
		dataset::new([q(iri(s), iri(p), iri(o), iri(g1))], Dataset1),
		dataset::add_graph(Dataset1, iri(g2), Dataset2),
		dataset::add_graph(Dataset1, iri(g3), Dataset3),
		dataset::union(Dataset2, Dataset3, Union),
		dataset::graph_names(Union, Names).

	test(rdf_dataset_merge_3_05, deterministic(Names == [bnode(g), bnode(g_1), iri(g)])) :-
		dataset::new([q(bnode(g), iri(p), iri(o), bnode(g))], Dataset1),
		dataset::add_graph(Dataset1, iri(g), Dataset2),
		dataset::new(Dataset3),
		dataset::add_graph(Dataset3, bnode(g), Dataset4),
		dataset::merge(Dataset2, Dataset4, Merge),
		dataset::graph_names(Merge, Names).

	test(rdf_dataset_merge_3_01, deterministic(Merge == Union)) :-
		dataset::new([q(iri(s), iri(p), iri(o), default)], Dataset1),
		dataset::new([q(bnode(b), iri(p), iri(o), iri(g))], Dataset2),
		dataset::merge(Dataset1, Dataset2, Merge),
		dataset::union(Dataset1, Dataset2, Union).

	test(rdf_dataset_merge_3_02, deterministic(Quads == Expected)) :-
		dataset::new([q(bnode(b), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), bnode(g))], Dataset1),
		dataset::new([q(bnode(b), iri(p), iri(o2), default), q(iri(s), iri(p), iri(o3), bnode(g)), q(bnode(b), iri(p), iri(o4), bnode(g))], Dataset2),
		dataset::merge(Dataset1, Dataset2, Merge),
		dataset::quads(Merge, Quads),
		sort([
			q(bnode(b), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), bnode(g)),
			q(bnode(b_1), iri(p), iri(o2), default), q(iri(s), iri(p), iri(o3), bnode(g_1)), q(bnode(b_1), iri(p), iri(o4), bnode(g_1))
		], Expected).

	test(rdf_dataset_merge_3_03, deterministic(Size == 3)) :-
		dataset::new([q(bnode(a), iri(p), iri(o), default), q(iri(x), iri(p), iri(y), default)], Dataset),
		dataset::merge(Dataset, Dataset, Merge),
		dataset::size(Merge, Size).

	test(rdf_dataset_merge_3_04, deterministic(Quads == Expected)) :-
		dataset::new([q(bnode(a), iri(p), iri(o), default), q(bnode(a_1), iri(p), iri(o), default)], Dataset1),
		dataset::new([q(bnode(a), iri(p), iri(o2), default)], Dataset2),
		dataset::merge(Dataset1, Dataset2, Merge),
		dataset::quads(Merge, Quads),
		sort([q(bnode(a), iri(p), iri(o), default), q(bnode(a_1), iri(p), iri(o), default), q(bnode(a_2), iri(p), iri(o2), default)], Expected).

	% property-based tests

	% isomorphic/2-3 and isomorphism/3-4 tests

	test(rdf_dataset_isomorphic_2_01, deterministic) :-
		sample_dataset(Dataset),
		dataset::isomorphic(Dataset, Dataset).

	test(rdf_dataset_isomorphic_2_02, deterministic) :-
		dataset::new([q(bnode(a), iri(p), bnode(b), bnode(g))], Dataset1),
		dataset::new([q(bnode(x), iri(p), bnode(y), bnode(h))], Dataset2),
		dataset::isomorphic(Dataset1, Dataset2).

	test(rdf_dataset_isomorphic_2_03, false) :-
		dataset::new([q(bnode(a), iri(p), bnode(b), bnode(g))], Dataset1),
		dataset::new([q(bnode(x), iri(p), bnode(y), default)], Dataset2),
		dataset::isomorphic(Dataset1, Dataset2).

	test(rdf_dataset_isomorphic_2_04, deterministic) :-
		dataset::new(Dataset0),
		dataset::add_graph(Dataset0, iri(g), Dataset1),
		dataset::add_graph(Dataset0, iri(g), Dataset2),
		dataset::isomorphic(Dataset1, Dataset2).

	test(rdf_dataset_isomorphic_2_05, false) :-
		dataset::new(Dataset1),
		dataset::add_graph(Dataset1, iri(g), Dataset2),
		dataset::isomorphic(Dataset1, Dataset2).

	test(rdf_dataset_isomorphic_2_06, false) :-
		dataset::new(Dataset0),
		dataset::add_graph(Dataset0, iri(g1), Dataset1),
		dataset::add_graph(Dataset0, iri(g2), Dataset2),
		dataset::isomorphic(Dataset1, Dataset2).

	test(rdf_dataset_isomorphic_2_07, deterministic) :-
		dataset::new(Dataset0),
		dataset::add_graph(Dataset0, bnode(a), Dataset1),
		dataset::add_graph(Dataset0, bnode(b), Dataset2),
		dataset::isomorphic(Dataset1, Dataset2).

	% an empty named graph with a blank node name must map to an empty graph with a blank node name
	test(rdf_dataset_isomorphic_2_08, false) :-
		dataset::new([q(bnode(a), iri(p), iri(o), default)], Dataset0),
		dataset::add_graph(Dataset0, bnode(a), Dataset1),
		dataset::new([q(bnode(a), iri(p), iri(o), default)], Dataset2),
		dataset::add_graph(Dataset2, bnode(b), Dataset3),
		dataset::isomorphic(Dataset1, Dataset3).

	test(rdf_dataset_isomorphic_2_09, deterministic) :-
		dataset::new([q(bnode(a), iri(p), iri(o), default)], Dataset0),
		dataset::add_graph(Dataset0, bnode(a), Dataset1),
		dataset::new([q(bnode(b), iri(p), iri(o), default)], Dataset2),
		dataset::add_graph(Dataset2, bnode(b), Dataset3),
		dataset::isomorphic(Dataset1, Dataset3).

	test(rdf_dataset_isomorphic_3_01, deterministic) :-
		dataset::new([q(iri(s), iri(p), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), default)], Dataset1),
		dataset::new([q(iri(s), iri(p), literal('01', 'http://www.w3.org/2001/XMLSchema#integer'), default)], Dataset2),
		dataset::isomorphic(Dataset1, Dataset2, [normalize_literals(true)]).

	test(rdf_dataset_isomorphic_3_02, error(domain_error(option, foo(bar)))) :-
		dataset::new(Dataset),
		dataset::isomorphic(Dataset, Dataset, [foo(bar)]).

	test(rdf_dataset_isomorphism_3_01, deterministic(Bijection == [bnode(a)-bnode(x), bnode(g)-bnode(h)])) :-
		dataset::new([q(bnode(a), iri(p), iri(o), bnode(g))], Dataset1),
		dataset::new([q(bnode(x), iri(p), iri(o), bnode(h))], Dataset2),
		dataset::isomorphism(Dataset1, Dataset2, Bijection).

	test(rdf_dataset_isomorphism_4_01, deterministic(Bijection == [bnode(g)-bnode(h)])) :-
		dataset::new(Dataset0),
		dataset::add_graph(Dataset0, bnode(g), Dataset1),
		dataset::add_graph(Dataset0, bnode(h), Dataset2),
		dataset::isomorphism(Dataset1, Dataset2, Bijection, []).

	test(rdf_dataset_arbitrary_datasets_1_01, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_quads(N, Quads),
				dataset::new(Quads, Dataset),
				sort(Quads, Sorted),
				dataset::quads(Dataset, Sorted),
				length(Sorted, Size),
				dataset::size(Dataset, Size),
				forall(member(Quad, Sorted), dataset::contains(Dataset, Quad)),
				dataset::remove_all(Dataset, Quads, Empty),
				dataset::empty(Empty)
			)
		).

	test(rdf_dataset_arbitrary_datasets_1_02, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_quads(N, Quads),
				dataset::new(Quads, Dataset),
				sort(Quads, Sorted),
				findall(Quad, dataset::match(Dataset, Quad), Matched0),
				sort(Matched0, Sorted)
			)
		).

	test(rdf_dataset_arbitrary_datasets_1_03, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_quads(N, Quads),
				dataset::new(Quads, Dataset),
				dataset::graph_names(Dataset, Names),
				forall(
					member(Name, [default| Names]),
					(	dataset::triples(Dataset, Name, Triples),
						Triples \== []
					;	Name == default
					)
				)
			)
		).

	% as_facts/2-3 and from_facts/2-3 tests

	test(rdf_dataset_as_facts_2_01, deterministic(Facts == Expected)) :-
		sample(Sample),
		sample_dataset(Dataset),
		dataset::as_facts(Dataset, Facts),
		findall(quad(Subject, Predicate, Object, Graph), member(q(Subject, Predicate, Object, Graph), Sample), Facts0),
		sort(Facts0, Expected).

	test(rdf_dataset_as_facts_2_02, deterministic(Facts == [])) :-
		dataset::new(Dataset),
		dataset::as_facts(Dataset, Facts).

	test(rdf_dataset_as_facts_3_01, deterministic(GraphFacts == [graph(iri(empty)), graph(iri(g1)), graph(iri(g2))])) :-
		sample_dataset(Dataset0),
		dataset::add_graph(Dataset0, iri(empty), Dataset),
		dataset::as_facts(Dataset, Facts, [graph_facts(true)]),
		findall(graph(Name), member(graph(Name), Facts), GraphFacts).

	test(rdf_dataset_as_facts_3_02, deterministic(Facts == Expected)) :-
		sample_dataset(Dataset),
		dataset::as_facts(Dataset, Facts, [shape(triple)]),
		Expected = [triple(iri(s1), iri(p1), iri(o1)), triple(iri(s1), iri(p1), iri(o2))].

	test(rdf_dataset_as_facts_3_03, deterministic(Facts == Expected)) :-
		sample_dataset(Dataset),
		dataset::as_facts(Dataset, Facts, [shape(triple), graph(iri(g1))]),
		Expected = [triple(iri(s1), iri(p1), iri(o1)), triple(iri(s2), iri(p2), iri(o1))].

	test(rdf_dataset_as_facts_3_04, deterministic(Facts == Expected)) :-
		dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), bnode(g))], Dataset),
		dataset::as_facts(Dataset, Facts, [terms(flat), functor(fact)]),
		Expected = [fact('<s>', '<p>', '<o>', '_:g'), fact('<s>', '<p>', '<o>', default)].

	test(rdf_dataset_as_facts_3_05, deterministic(Facts == Expected)) :-
		dataset::new([q(iri(s), iri(p), iri(o), iri(g))], Dataset),
		dataset::as_facts(Dataset, Facts, [shape(quad), shape(triple), terms(flat)]),
		Expected = [quad('<s>', '<p>', '<o>', '<g>')].

	test(rdf_dataset_as_facts_3_06, error(domain_error(option, shape(foo)))) :-
		sample_dataset(Dataset),
		dataset::as_facts(Dataset, _, [shape(foo)]).

	test(rdf_dataset_as_facts_3_07, error(instantiation_error)) :-
		sample_dataset(Dataset),
		dataset::as_facts(Dataset, _, _).

	test(rdf_dataset_as_facts_3_08, error(type_error(list, foo))) :-
		sample_dataset(Dataset),
		dataset::as_facts(Dataset, _, foo).

	test(rdf_dataset_as_facts_3_09, error(domain_error(rdf_flat_term, bnode('g 1')))) :-
		dataset::new([q(iri(s), iri(p), iri(o), bnode('g 1'))], Dataset),
		dataset::as_facts(Dataset, _, [terms(flat)]).

	test(rdf_dataset_as_facts_3_10, error(domain_error(rdf_flat_term, bnode('g 1')))) :-
		dataset::new(Dataset0),
		dataset::add_graph(Dataset0, bnode('g 1'), Dataset),
		dataset::as_facts(Dataset, _, [terms(flat), graph_facts(true)]).

	test(rdf_dataset_from_facts_2_01, deterministic(Quads == Expected)) :-
		sample(Sample),
		sample_dataset(Dataset0),
		dataset::as_facts(Dataset0, Facts),
		dataset::from_facts(Facts, Dataset),
		dataset::quads(Dataset, Quads),
		sort(Sample, Expected).

	test(rdf_dataset_from_facts_2_02, deterministic) :-
		dataset::from_facts([], Dataset),
		dataset::size(Dataset, 0),
		dataset::graph_names(Dataset, []).

	test(rdf_dataset_from_facts_3_01, all((Quads == Expected, Names == GraphNames))) :-
		sample_dataset(Dataset0),
		dataset::add_graph(Dataset0, iri(empty), Dataset1),
		dataset::add_graph(Dataset1, bnode(empty2), Dataset2),
		dataset::quads(Dataset2, Expected),
		dataset::graph_names(Dataset2, GraphNames),
		facts_options(Options),
		dataset::as_facts(Dataset2, Facts, [graph_facts(true)| Options]),
		dataset::from_facts(Facts, Dataset, [graph_facts(true)| Options]),
		dataset::quads(Dataset, Quads),
		dataset::graph_names(Dataset, Names).

	% empty named graphs are lost unless graph facts are used
	test(rdf_dataset_from_facts_3_02, deterministic(Names == [iri(g1), iri(g2)])) :-
		sample_dataset(Dataset0),
		dataset::add_graph(Dataset0, iri(empty), Dataset1),
		dataset::as_facts(Dataset1, Facts),
		dataset::from_facts(Facts, Dataset),
		dataset::graph_names(Dataset, Names).

	test(rdf_dataset_from_facts_3_03, deterministic(Quads == Expected)) :-
		dataset::from_facts([triple(iri(s), iri(p), iri(o))], Dataset, [shape(triple)]),
		dataset::quads(Dataset, Quads),
		Expected = [q(iri(s), iri(p), iri(o), default)].

	test(rdf_dataset_from_facts_3_04, deterministic(Quads == Expected)) :-
		dataset::from_facts([triple(iri(s), iri(p), iri(o))], Dataset, [shape(triple), graph(iri(g))]),
		dataset::quads(Dataset, Quads),
		Expected = [q(iri(s), iri(p), iri(o), iri(g))].

	test(rdf_dataset_from_facts_3_05, deterministic(Quads == Expected)) :-
		dataset::from_facts([f('<s>', '<p>', '<o>', '_:g'), f('<s>', '<p>', '<o>', default), other(a)], Dataset, [functor(f), terms(flat), other_facts(ignore)]),
		dataset::quads(Dataset, Quads),
		Expected = [q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), bnode(g))].

	test(rdf_dataset_from_facts_3_06, deterministic) :-
		dataset::from_facts([graph(iri(g))], Dataset, [graph_facts(true)]),
		dataset::has_graph(Dataset, iri(g)),
		dataset::size(Dataset, 0).

	test(rdf_dataset_from_facts_3_07, error(domain_error(rdf_fact, graph(iri(g))))) :-
		dataset::from_facts([graph(iri(g))], _).

	test(rdf_dataset_from_facts_3_08, error(domain_error(rdf_fact, quad(iri(s), iri(p), iri(o), foo)))) :-
		dataset::from_facts([quad(iri(s), iri(p), iri(o), foo)], _).

	test(rdf_dataset_from_facts_3_09, error(domain_error(rdf_fact, triple(iri(s), iri(p), iri(o))))) :-
		dataset::from_facts([triple(iri(s), iri(p), iri(o))], _).

	test(rdf_dataset_from_facts_3_10, error(instantiation_error)) :-
		dataset::from_facts(_, _).

	test(rdf_dataset_from_facts_3_11, error(type_error(list, foo))) :-
		dataset::from_facts(foo, _).

	test(rdf_dataset_from_facts_3_12, error(domain_error(option, shape(foo)))) :-
		dataset::from_facts([], _, [shape(foo)]).

	test(rdf_dataset_from_facts_3_13, error(existence_error(rdf_triple_term, t1))) :-
		dataset::from_facts([quad(iri(s), iri(p), t1, default)], _, [triple_terms(reified)]).

	% facts of random datasets
	test(rdf_dataset_from_facts_3_14, all(dataset::quads(Dataset, Quads))) :-
			between(1, 25, N),
			arbitrary_quads(N, Quads0),
			dataset::new(Quads0, Dataset0),
			dataset::quads(Dataset0, Quads),
			facts_options(Options),
			dataset::as_facts(Dataset0, Facts, Options),
			dataset::from_facts(Facts, Dataset, Options).

	% auxiliary predicates

	% all the combinations of term encoding and triple terms mode
	facts_options([terms(Terms), triple_terms(TripleTerms)]) :-
		member(Terms, [structured, flat]),
		member(TripleTerms, [nested, reified]).

	arbitrary_quads(_, Quads) :-
		type::arbitrary(list(rdf_quad), Quads).

	% a default graph, two named graphs, and a named graph with a blank node name
	sample([
		q(iri(s1), iri(p1), iri(o1), default),
		q(iri(s1), iri(p1), iri(o2), default),
		q(iri(s1), iri(p1), iri(o1), iri(g1)),
		q(iri(s2), iri(p2), iri(o1), iri(g1)),
		q(iri(s3), iri(p3), lang_literal(x, en), iri(g2)),
		q(iri(s3), iri(p3), triple_term(iri(s1), iri(p1), bnode(b1)), iri(g2)),
		q(iri(s1), iri(p1), iri(o1), iri(g2))
	]).

	sample_g2_quads([
		q(iri(s3), iri(p3), lang_literal(x, en), iri(g2)),
		q(iri(s3), iri(p3), triple_term(iri(s1), iri(p1), bnode(b1)), iri(g2)),
		q(iri(s1), iri(p1), iri(o1), iri(g2))
	]).

	sample_dataset(Dataset) :-
		sample(Quads),
		dataset::new(Quads, Dataset).
