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


% store using the default storage

:- object(dynamic_store,
	imports(rdf_store_dynamic)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Test store using the dynamic predicates storage.'
	]).

:- end_object.


:- object(codes_store,
	imports(rdf_store_dynamic(codes))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Test store using code-list literal lexical forms.'
	]).

:- end_object.


% deliberately naive storage (a single list of quads) used to check that
% the common code relies only on the backend protocol

:- category(naive_storage,
	extends(rdf_store_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Test storage keeping the quads and the named graphs in lists.'
	]).

	:- uses(list, [
		delete/3, length/2, member/2, memberchk/2
	]).

	:- private(quads_/1).
	:- dynamic(quads_/1).

	:- private(graphs_/1).
	:- dynamic(graphs_/1).

	store_insert(Subject, Predicate, Object, Graph) :-
		current_quads(Quads),
		replace_quads([q(Subject, Predicate, Object, Graph)| Quads]).

	store_delete(Subject, Predicate, Object, Graph) :-
		current_quads(Quads0),
		delete(Quads0, q(Subject, Predicate, Object, Graph), Quads),
		replace_quads(Quads).

	store_lookup(Subject, Predicate, Object, Graph) :-
		current_quads(Quads),
		member(q(Subject, Predicate, Object, Graph), Quads).

	store_count(Count) :-
		current_quads(Quads),
		length(Quads, Count).

	store_insert_graph(Graph) :-
		current_graphs(Graphs),
		replace_graphs([Graph| Graphs]).

	store_delete_graph(Graph) :-
		current_graphs(Graphs0),
		delete(Graphs0, Graph, Graphs),
		replace_graphs(Graphs).

	store_graph(Graph) :-
		current_graphs(Graphs),
		(	ground(Graph) ->
			memberchk(Graph, Graphs)
		;	member(Graph, Graphs)
		).

	store_bnode_in_use(Label) :-
		(	current_quads(Quads),
			contains(Quads, bnode(Label)) ->
			true
		;	current_graphs(Graphs),
			contains(Graphs, bnode(Label))
		).

	store_clear :-
		retractall(quads_(_)),
		retractall(graphs_(_)).

	current_quads(Quads) :-
		(	quads_(Quads0) ->
			Quads = Quads0
		;	Quads = []
		).

	replace_quads(Quads) :-
		retractall(quads_(_)),
		assertz(quads_(Quads)).

	current_graphs(Graphs) :-
		(	graphs_(Graphs0) ->
			Graphs = Graphs0
		;	Graphs = []
		).

	replace_graphs(Graphs) :-
		retractall(graphs_(_)),
		assertz(graphs_(Graphs)).

	contains(Term, Term) :-
		!.
	contains(Term, Subterm) :-
		compound(Term),
		Term =.. [_| Arguments],
		member(Argument, Arguments),
		contains(Argument, Subterm),
		!.

:- end_category.


:- object(naive_store,
	imports(naive_storage)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Test store using the naive storage.'
	]).

:- end_object.


% runs updates of a store from several threads (when threads are supported)

:- object(store_workers).

	:- if(current_logtalk_flag(threads, supported)).
		:- threaded.
	:- endif.

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Adds quads to a store from several concurrent threads (or sequentially when threads are not supported).'
	]).

	:- public(add_concurrently/2).
	:- mode(add_concurrently(+object_identifier, +integer), one).
	:- info(add_concurrently/2, [
		comment is 'Runs four threads each adding the given number of quads to a store. The first two threads and the last two threads add the same quads.',
		argnames is ['Store', 'Count']
	]).

	:- uses(integer, [
		between/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	:- if(current_logtalk_flag(threads, supported)).

		add_concurrently(Store, Count) :-
			threaded((
				add_quads(Store, 0, Count),
				add_quads(Store, 0, Count),
				add_quads(Store, 1000, Count),
				add_quads(Store, 1000, Count)
			)).

	:- else.

		add_concurrently(Store, Count) :-
			add_quads(Store, 0, Count),
			add_quads(Store, 0, Count),
			add_quads(Store, 1000, Count),
			add_quads(Store, 1000, Count).

	:- endif.

	add_quads(Store, Offset, Count) :-
		forall(
			between(1, Count, Index),
			(	Number is Offset + Index,
				atomic_list_concat([s, Number], Subject),
				Store::add(t(iri(Subject), iri(p), iri(o)))
			)
		).

:- end_object.
