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
		comment is 'Unit tests for the "rdf_isomorphism" library.'
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2, isomorphic/3, isomorphism/3, isomorphism/4
	]).

	:- uses(list, [
		append/3, length/2, memberchk/2, msort/2, reverse/2
	]).

	:- uses(integer, [
		between/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	cover(rdf_isomorphism(_)).

	% ground statements

	test(codes_literal_isomorphism, true) :-
		Statement = t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en)),
		rdf_isomorphism(codes)::isomorphic([Statement], [Statement]).

	test(codes_literal_canonical_isomorphism, true) :-
		Datatype = 'http://www.w3.org/2001/XMLSchema#integer',
		Left = [t(iri('http://e/s'), iri('http://e/p'), literal([0'0, 0'1], Datatype))],
		Right = [t(iri('http://e/s'), iri('http://e/p'), literal([0'1], Datatype))],
		rdf_isomorphism(codes)::isomorphic(Left, Right, [normalize_literals(true)]).

	test(rdf_isomorphism_isomorphic_2_01, deterministic) :-
		isomorphic([], []).

	test(rdf_isomorphism_isomorphic_2_02, deterministic) :-
		isomorphic([t(iri(s), iri(p), iri(o))], [t(iri(s), iri(p), iri(o))]).

	test(rdf_isomorphism_isomorphic_2_03, false) :-
		isomorphic([t(iri(s), iri(p), iri(o))], [t(iri(s), iri(p), iri(o2))]).

	test(rdf_isomorphism_isomorphic_2_04, false) :-
		isomorphic([t(iri(s), iri(p), iri(o))], []).

	test(rdf_isomorphism_isomorphic_2_05, false) :-
		isomorphic([], [t(iri(s), iri(p), iri(o))]).

	% the order of the statements and duplicated statements are irrelevant
	test(rdf_isomorphism_isomorphic_2_06, deterministic) :-
		isomorphic(
			[t(iri(s), iri(p), iri(o1)), t(iri(s), iri(p), iri(o2)), t(iri(s), iri(p), iri(o1))],
			[t(iri(s), iri(p), iri(o2)), t(iri(s), iri(p), iri(o1))]
		).

	test(rdf_isomorphism_isomorphic_2_07, false) :-
		isomorphic(
			[t(bnode(a), iri(p), iri(o)), t(iri(s), iri(p), iri(o))],
			[t(bnode(a), iri(p), iri(o)), t(iri(s), iri(p), iri(o2))]
		).

	test(rdf_isomorphism_isomorphic_2_08, deterministic) :-
		isomorphic(
			[t(iri(s), iri(p), literal(a, 'http://www.w3.org/2001/XMLSchema#string'))],
			[t(iri(s), iri(p), literal(a, 'http://www.w3.org/2001/XMLSchema#string'))]
		).

	test(rdf_isomorphism_isomorphic_2_09, false) :-
		isomorphic(
			[t(iri(s), iri(p), lang_literal(a, en))],
			[t(iri(s), iri(p), lang_literal(a, pt))]
		).

	% blank nodes

	test(rdf_isomorphism_isomorphism_3_01, deterministic(Bijection == [bnode(a)-bnode(b)])) :-
		isomorphism([t(bnode(a), iri(p), iri(o))], [t(bnode(b), iri(p), iri(o))], Bijection).

	test(rdf_isomorphism_isomorphism_3_02, deterministic(Bijection == [bnode(a)-bnode(b)])) :-
		isomorphism([t(iri(s), iri(p), bnode(a))], [t(iri(s), iri(p), bnode(b))], Bijection).

	test(rdf_isomorphism_isomorphic_2_10, false) :-
		isomorphic([t(bnode(a), iri(p), iri(o))], [t(iri(s), iri(p), iri(o))]).

	test(rdf_isomorphism_isomorphic_2_11, false) :-
		isomorphic([t(bnode(a), iri(p), iri(o))], [t(bnode(a), iri(q), iri(o))]).

	test(rdf_isomorphism_isomorphic_2_12, false) :-
		isomorphic([t(bnode(a), iri(p), iri(o))], [t(iri(o), iri(p), bnode(a))]).

	% a bnode shared by two statements cannot be matched by two distinct bnodes
	test(rdf_isomorphism_isomorphic_2_13, false) :-
		isomorphic(
			[t(bnode(a), iri(p), iri(o1)), t(bnode(a), iri(p), iri(o2))],
			[t(bnode(b), iri(p), iri(o1)), t(bnode(c), iri(p), iri(o2))]
		).

	test(rdf_isomorphism_isomorphic_2_14, false) :-
		isomorphic(
			[t(bnode(b), iri(p), iri(o1)), t(bnode(c), iri(p), iri(o2))],
			[t(bnode(a), iri(p), iri(o1)), t(bnode(a), iri(p), iri(o2))]
		).

	% the same labels with a different role
	test(rdf_isomorphism_isomorphism_3_03, deterministic(Bijection == [bnode(a)-bnode(b), bnode(b)-bnode(a)])) :-
		isomorphism(
			[t(bnode(a), iri(p), iri(o1)), t(bnode(b), iri(p), iri(o2))],
			[t(bnode(b), iri(p), iri(o1)), t(bnode(a), iri(p), iri(o2))],
			Bijection
		).

	% indistinguishable bnodes
	test(rdf_isomorphism_isomorphism_3_04, deterministic) :-
		isomorphism(
			[t(iri(s), iri(p), bnode(a)), t(iri(s), iri(p), bnode(b)), t(iri(s), iri(p), bnode(c))],
			[t(iri(s), iri(p), bnode(x)), t(iri(s), iri(p), bnode(y)), t(iri(s), iri(p), bnode(z))],
			Bijection
		),
		length(Bijection, 3).

	test(rdf_isomorphism_isomorphic_2_15, false) :-
		isomorphic(
			[t(iri(s), iri(p), bnode(a)), t(iri(s), iri(p), bnode(b)), t(iri(s), iri(p), bnode(c))],
			[t(iri(s), iri(p), bnode(x)), t(iri(s), iri(p), bnode(y))]
		).

	% chains
	test(rdf_isomorphism_isomorphic_2_16, deterministic) :-
		isomorphic(
			[t(iri(s), iri(p), bnode(a)), t(bnode(a), iri(p), bnode(b)), t(bnode(b), iri(p), iri(o))],
			[t(bnode(y), iri(p), iri(o)), t(iri(s), iri(p), bnode(x)), t(bnode(x), iri(p), bnode(y))]
		).

	test(rdf_isomorphism_isomorphic_2_17, false) :-
		isomorphic(
			[t(iri(s), iri(p), bnode(a)), t(bnode(a), iri(p), bnode(b)), t(bnode(b), iri(p), iri(o))],
			[t(iri(s), iri(p), bnode(x)), t(bnode(x), iri(q), bnode(y)), t(bnode(y), iri(p), iri(o))]
		).

	% self loops
	test(rdf_isomorphism_isomorphic_2_18, deterministic) :-
		isomorphic([t(bnode(a), iri(p), bnode(a))], [t(bnode(b), iri(p), bnode(b))]).

	test(rdf_isomorphism_isomorphic_2_19, false) :-
		isomorphic([t(bnode(a), iri(p), bnode(a))], [t(bnode(b), iri(p), bnode(c))]).

	% triple terms (RDF 1.2)
	test(rdf_isomorphism_isomorphic_2_20, deterministic) :-
		isomorphic(
			[t(iri(s), iri(p), triple_term(bnode(a), iri(q), iri(o))), t(bnode(a), iri(r), iri(o))],
			[t(iri(s), iri(p), triple_term(bnode(b), iri(q), iri(o))), t(bnode(b), iri(r), iri(o))]
		).

	test(rdf_isomorphism_isomorphic_2_21, false) :-
		isomorphic(
			[t(iri(s), iri(p), triple_term(bnode(a), iri(q), iri(o))), t(bnode(a), iri(r), iri(o))],
			[t(iri(s), iri(p), triple_term(bnode(b), iri(q), iri(o))), t(bnode(c), iri(r), iri(o))]
		).

	test(rdf_isomorphism_isomorphic_2_22, deterministic) :-
		isomorphic(
			[t(iri(s), iri(p), triple_term(iri(a), iri(q), triple_term(bnode(a), iri(r), bnode(b))))],
			[t(iri(s), iri(p), triple_term(iri(a), iri(q), triple_term(bnode(x), iri(r), bnode(y))))]
		).

	test(rdf_isomorphism_isomorphic_2_23, false) :-
		isomorphic(
			[t(iri(s), iri(p), triple_term(iri(a), iri(q), triple_term(bnode(a), iri(r), bnode(a))))],
			[t(iri(s), iri(p), triple_term(iri(a), iri(q), triple_term(bnode(x), iri(r), bnode(y))))]
		).

	% quads
	test(rdf_isomorphism_isomorphic_2_24, deterministic) :-
		isomorphic(
			[q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), bnode(g)), q(bnode(g), iri(p), iri(o), iri(g2))],
			[q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), bnode(h)), q(bnode(h), iri(p), iri(o), iri(g2))]
		).

	test(rdf_isomorphism_isomorphic_2_25, false) :-
		isomorphic(
			[q(iri(s), iri(p), iri(o), bnode(g)), q(bnode(g), iri(p), iri(o), iri(g2))],
			[q(iri(s), iri(p), iri(o), bnode(g)), q(bnode(h), iri(p), iri(o), iri(g2))]
		).

	test(rdf_isomorphism_isomorphic_2_26, false) :-
		isomorphic(
			[q(iri(s), iri(p), iri(o), default)],
			[q(iri(s), iri(p), iri(o), iri(g))]
		).

	test(rdf_isomorphism_isomorphic_2_27, false) :-
		isomorphic(
			[t(iri(s), iri(p), iri(o))],
			[q(iri(s), iri(p), iri(o), default)]
		).

	% the refinement is not enough to distinguish regular graphs
	test(rdf_isomorphism_isomorphic_2_28, deterministic) :-
		cycle(a, 6, Cycle1),
		cycle(b, 6, Cycle2),
		isomorphic(Cycle1, Cycle2).

	test(rdf_isomorphism_isomorphic_2_29, false) :-
		cycle(a, 6, Cycle1),
		cycle(b, 3, Cycle2),
		cycle(c, 3, Cycle3),
		append(Cycle2, Cycle3, Cycles),
		isomorphic(Cycle1, Cycles).

	test(rdf_isomorphism_isomorphic_2_30, false) :-
		cycle(a, 12, Cycle),
		cycle(b, 6, Cycle1),
		cycle(c, 6, Cycle2),
		append(Cycle1, Cycle2, Cycles),
		isomorphic(Cycle, Cycles).

	test(rdf_isomorphism_isomorphic_2_31, deterministic) :-
		cycle(a, 6, Cycle1),
		cycle(b, 3, Cycle2),
		cycle(c, 3, Cycle3),
		cycle(d, 3, Cycle4),
		cycle(e, 3, Cycle5),
		append(Cycle2, Cycle3, Cycles1),
		append(Cycle4, Cycle5, Cycles2),
		append(Cycle1, Cycles1, Graph1),
		append(Cycle1, Cycles2, Graph2),
		relabel(Graph2, Graph3),
		isomorphic(Graph1, Graph3).

	% complete directed graph
	test(rdf_isomorphism_isomorphic_2_32, deterministic) :-
		complete(a, 5, Graph1),
		complete(b, 5, Graph2),
		isomorphic(Graph1, Graph2).

	test(rdf_isomorphism_isomorphic_2_33, false) :-
		complete(a, 5, [_| Graph1]),
		complete(b, 5, Graph2),
		isomorphic(Graph1, Graph2).

	% two complete graphs with a missing edge in different places
	test(rdf_isomorphism_isomorphic_2_34, deterministic) :-
		complete(a, 4, [_| Graph1]),
		complete(b, 4, Graph2),
		reverse(Graph2, [_| Graph3]),
		relabel(Graph3, Graph4),
		isomorphic(Graph1, Graph4).

	% larger graphs
	test(rdf_isomorphism_isomorphic_2_35, deterministic) :-
		sample_graph(50, Graph1),
		relabel(Graph1, Graph2),
		isomorphic(Graph1, Graph2).

	test(rdf_isomorphism_isomorphism_3_05, deterministic) :-
		sample_graph(50, Graph1),
		relabel(Graph1, Graph2),
		reverse(Graph2, Graph3),
		isomorphism(Graph1, Graph3, Bijection),
		apply_bijection(Graph1, Bijection, Graph4),
		msort(Graph3, Sorted3),
		msort(Graph4, Sorted4),
		^^assertion(Sorted3 == Sorted4).

	test(rdf_isomorphism_isomorphic_2_36, false) :-
		sample_graph(50, [_| Graph1]),
		sample_graph(50, Graph2),
		relabel(Graph2, Graph3),
		isomorphic(Graph1, Graph3).

	test(rdf_isomorphism_isomorphic_2_37, deterministic) :-
		cycle(a, 60, Cycle1),
		cycle(b, 60, Cycle2),
		isomorphic(Cycle1, Cycle2).

	test(rdf_isomorphism_isomorphic_2_38, false) :-
		cycle(a, 24, Cycle),
		cycle(b, 12, Cycle1),
		cycle(c, 12, Cycle2),
		append(Cycle1, Cycle2, Cycles),
		isomorphic(Cycle, Cycles).

	% several classes of indistinguishable bnodes
	test(rdf_isomorphism_isomorphic_2_49, deterministic) :-
		Graph1 = [
			t(iri(s), iri(p), bnode(a1)), t(iri(s), iri(p), bnode(a2)), t(iri(s), iri(p), bnode(a3)),
			t(iri(s), iri(q), bnode(b1)), t(iri(s), iri(q), bnode(b2))
		],
		relabel(Graph1, Graph2),
		reverse(Graph2, Graph3),
		isomorphic(Graph1, Graph3).

	test(rdf_isomorphism_isomorphic_2_50, deterministic) :-
		Graph1 = [
			t(iri(s), iri(p), bnode(a1)), t(iri(s), iri(p), bnode(a2)),
			t(iri(s), iri(q), bnode(b1)), t(iri(s), iri(q), bnode(b2)), t(iri(s), iri(q), bnode(b3))
		],
		relabel(Graph1, Graph2),
		reverse(Graph2, Graph3),
		isomorphic(Graph1, Graph3).

	test(rdf_isomorphism_isomorphic_2_51, false) :-
		Graph1 = [
			t(iri(s), iri(p), bnode(a1)), t(iri(s), iri(p), bnode(a2)),
			t(iri(s), iri(q), bnode(b1)), t(iri(s), iri(q), bnode(b2)), t(iri(s), iri(q), bnode(b3))
		],
		Graph2 = [
			t(iri(s), iri(p), bnode(a1)), t(iri(s), iri(p), bnode(a2)), t(iri(s), iri(p), bnode(a3)),
			t(iri(s), iri(q), bnode(b1)), t(iri(s), iri(q), bnode(b2))
		],
		isomorphic(Graph1, Graph2).

	% invalid arguments

	test(rdf_isomorphism_isomorphic_2_39, error(instantiation_error)) :-
		isomorphic(_, []).

	test(rdf_isomorphism_isomorphic_2_40, error(instantiation_error)) :-
		isomorphic([], _).

	test(rdf_isomorphism_isomorphic_2_41, error(instantiation_error)) :-
		isomorphic([t(iri(s), iri(p), iri(o))| _], []).

	test(rdf_isomorphism_isomorphic_2_42, error(type_error(list, foo))) :-
		isomorphic(foo, []).

	test(rdf_isomorphism_isomorphic_2_43, error(type_error(list, foo))) :-
		isomorphic([], foo).

	test(rdf_isomorphism_isomorphic_2_44, error(instantiation_error)) :-
		isomorphic([_], []).

	test(rdf_isomorphism_isomorphic_2_45, error(instantiation_error)) :-
		isomorphic([], [t(iri(s), iri(p), _)]).

	test(rdf_isomorphism_isomorphic_2_46, error(domain_error(rdf_statement, foo))) :-
		isomorphic([foo], []).

	test(rdf_isomorphism_isomorphic_2_47, error(domain_error(rdf_statement, t(literal(a, b), iri(p), iri(o))))) :-
		isomorphic([], [t(literal(a, b), iri(p), iri(o))]).

	test(rdf_isomorphism_isomorphic_2_48, error(domain_error(rdf_statement, q(iri(s), iri(p), iri(o), literal(a, b))))) :-
		isomorphic([q(iri(s), iri(p), iri(o), literal(a, b))], []).

	% normalize_literals(Boolean) option tests

	test(rdf_isomorphism_isomorphic_3_01, false) :-
		isomorphic([t(iri(s), iri(p), literal('01', 'http://www.w3.org/2001/XMLSchema#integer'))], [t(iri(s), iri(p), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))]).

	test(rdf_isomorphism_isomorphic_3_02, deterministic) :-
		isomorphic([t(iri(s), iri(p), literal('01', 'http://www.w3.org/2001/XMLSchema#integer'))], [t(iri(s), iri(p), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], [normalize_literals(true)]).

	test(rdf_isomorphism_isomorphic_3_03, false) :-
		isomorphic([t(iri(s), iri(p), literal('01', 'http://www.w3.org/2001/XMLSchema#integer'))], [t(iri(s), iri(p), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], [normalize_literals(false)]).

	test(rdf_isomorphism_isomorphic_3_04, false) :-
		isomorphic([t(iri(s), iri(p), literal(abc, 'http://www.w3.org/2001/XMLSchema#integer'))], [t(iri(s), iri(p), literal(abd, 'http://www.w3.org/2001/XMLSchema#integer'))], [normalize_literals(true)]).

	test(rdf_isomorphism_isomorphic_3_05, deterministic) :-
		isomorphic([t(bnode(a), iri(p), literal('+1', 'http://www.w3.org/2001/XMLSchema#integer'))], [t(bnode(b), iri(p), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], [normalize_literals(true)]).

	test(rdf_isomorphism_isomorphic_3_06, deterministic) :-
		isomorphic(
			[t(iri(s), iri(p), triple_term(iri(a), iri(b), literal('1.0', 'http://www.w3.org/2001/XMLSchema#decimal')))],
			[t(iri(s), iri(p), triple_term(iri(a), iri(b), literal('1.00', 'http://www.w3.org/2001/XMLSchema#decimal')))],
			[normalize_literals(true)]
		).

	test(rdf_isomorphism_isomorphic_3_07, deterministic) :-
		isomorphic([q(iri(s), iri(p), literal('TRUE', 'http://www.w3.org/2001/XMLSchema#string'), iri(g))], [q(iri(s), iri(p), literal('TRUE', 'http://www.w3.org/2001/XMLSchema#string'), iri(g))], [normalize_literals(true)]).

	test(rdf_isomorphism_isomorphic_3_08, error(domain_error(option, foo(bar)))) :-
		isomorphic([], [], [foo(bar)]).

	test(rdf_isomorphism_isomorphic_3_09, error(domain_error(option, normalize_literals(maybe)))) :-
		isomorphic([], [], [normalize_literals(maybe)]).

	test(rdf_isomorphism_isomorphic_3_10, error(instantiation_error)) :-
		isomorphic([], [], _).

	test(rdf_isomorphism_isomorphism_4_01, deterministic(Bijection == [bnode(a)-bnode(b)])) :-
		isomorphism([t(bnode(a), iri(p), literal('01', 'http://www.w3.org/2001/XMLSchema#integer'))], [t(bnode(b), iri(p), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], Bijection, [normalize_literals(true)]).

	% auxiliary predicates

	% a directed cycle of bnodes
	cycle(Prefix, N, Triples) :-
		findall(
			t(bnode(From), iri(p), bnode(To)),
			(	between(1, N, I),
				J is I mod N + 1,
				atomic_list_concat([Prefix, I], From),
				atomic_list_concat([Prefix, J], To)
			),
			Triples
		).

	% a complete directed graph of bnodes without loops
	complete(Prefix, N, Triples) :-
		findall(
			t(bnode(From), iri(p), bnode(To)),
			(	between(1, N, I),
				between(1, N, J),
				I =\= J,
				atomic_list_concat([Prefix, I], From),
				atomic_list_concat([Prefix, J], To)
			),
			Triples
		).

	% a graph with two kinds of edges between bnodes and with literal and iri properties
	sample_graph(N, Triples) :-
		findall(
			Triple,
			(	between(1, N, I),
				sample_triple(N, I, Triple)
			),
			Triples
		).

	sample_triple(N, I, t(bnode(From), iri(p), bnode(To))) :-
		J is (I * 7 + 3) mod N + 1,
		atomic_list_concat([s, I], From),
		atomic_list_concat([s, J], To).
	sample_triple(N, I, t(bnode(From), iri(q), bnode(To))) :-
		J is (I * I + 1) mod N + 1,
		atomic_list_concat([s, I], From),
		atomic_list_concat([s, J], To).
	sample_triple(_, I, t(bnode(From), iri(r), iri(Kind))) :-
		K is I mod 3,
		atomic_list_concat([s, I], From),
		atomic_list_concat([kind, K], Kind).

	% renames all bnodes
	relabel([], []).
	relabel([Statement0| Statements0], [Statement| Statements]) :-
		Statement0 =.. [Functor| Terms0],
		relabel_terms(Terms0, Terms),
		Statement =.. [Functor| Terms],
		relabel(Statements0, Statements).

	relabel_terms([], []).
	relabel_terms([Term0| Terms0], [Term| Terms]) :-
		relabel_term(Term0, Term),
		relabel_terms(Terms0, Terms).

	relabel_term(bnode(Label0), bnode(Label)) :-
		!,
		atomic_list_concat([x_, Label0], Label).
	relabel_term(triple_term(Subject0, Predicate, Object0), triple_term(Subject, Predicate, Object)) :-
		!,
		relabel_term(Subject0, Subject),
		relabel_term(Object0, Object).
	relabel_term(Term, Term).

	apply_bijection([], _, []).
	apply_bijection([Statement0| Statements0], Bijection, [Statement| Statements]) :-
		Statement0 =.. [Functor| Terms0],
		apply_bijection_terms(Terms0, Bijection, Terms),
		Statement =.. [Functor| Terms],
		apply_bijection(Statements0, Bijection, Statements).

	apply_bijection_terms([], _, []).
	apply_bijection_terms([Term0| Terms0], Bijection, [Term| Terms]) :-
		apply_bijection_term(Term0, Bijection, Term),
		apply_bijection_terms(Terms0, Bijection, Terms).

	apply_bijection_term(bnode(Label), Bijection, Term) :-
		!,
		memberchk(bnode(Label)-Term, Bijection).
	apply_bijection_term(Term, _, Term).

:- end_object.
