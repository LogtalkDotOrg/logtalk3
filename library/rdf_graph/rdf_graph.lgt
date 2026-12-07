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


:- object(rdf_graph(_Dictionary_),
	implements(rdf_graph_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Immutable RDF graph using three nested dictionary indexes. The parametric object parameter is the dictionary to use for the indexes.',
		parameters is [
			'Dictionary' - 'Dictionary object implementing the ``dictionaryp`` protocol (``avltree``, ``bintree``, ``rbtree``, ``splaytree``, or ``two3tree``).'
		],
		remarks is [
			'Representation' - 'A graph is represented by a ``graph(Size, SPO, POS, OSP)`` term where the last three arguments are indexes represented by nested dictionaries: ``SPO`` maps subjects to dictionaries mapping predicates to ordered sets of objects, ``POS`` maps predicates to dictionaries mapping objects to ordered sets of subjects, and ``OSP`` maps objects to dictionaries mapping subjects to ordered sets of predicates. Graph representations should be regarded as opaque terms.',
			'Index selection' - 'The ``match/2`` predicate selects the index from the ground positions of the triple pattern: ``SPO`` for patterns with a ground subject (except when only the subject and the object are ground), ``OSP`` for patterns with a ground object (except when only the predicate and the object are ground), and ``POS`` for patterns with a ground predicate. Lookups of ground positions take logarithmic time (for balanced tree dictionaries).',
			'Triple order' - 'As the dictionaries order keys by the standard order of terms, the ``triples/2``, ``subjects/2``, ``predicates/2``, and ``objects/2`` predicates return sorted lists without any extra sorting step, which makes serializing graphs in a deterministic order cheap.',
			'Ground terms' - 'Triples must be ground (dictionary keys must be ground terms) and well-formed (see the ``rdf`` library).'
		],
		see_also is [rdf_graph, rdf_graph_protocol, rdf]
	]).

	:- uses(_Dictionary_, [
		as_dictionary/2, as_list/2, delete/4 as dictionary_delete/4, empty/1 as dictionary_empty/1,
		insert/4 as dictionary_insert/4, keys/2 as dictionary_keys/2, lookup/3 as dictionary_lookup/3,
		update/4 as dictionary_update/4
	]).

	:- uses(set, [
		delete/3 as set_delete/3, insert/3 as set_insert/3, intersection/3 as set_intersection/3,
		memberchk/2 as set_memberchk/2, union/3 as set_union/3
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	:- uses(rdf, [
		rdf_version/2 as term_rdf_version/2, well_formed_triple/1
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	new(Graph) :-
		empty_graph(Graph).

	new(Triples, Graph) :-
		empty_graph(Graph0),
		add_all(Graph0, Triples, Graph).

	empty_graph(graph(0, Dictionary, Dictionary, Dictionary)) :-
		as_dictionary([], Dictionary).

	empty(graph(0, _, _, _)).

	add(Graph0, Triple, Graph) :-
		(	ground(Triple) ->
			true
		;	instantiation_error
		),
		(	well_formed_triple(Triple) ->
			true
		;	domain_error(rdf_triple, Triple)
		),
		add_triple(Graph0, Triple, Graph).

	add_all(Graph0, Triples, Graph) :-
		context(Context),
		type::check(list, Triples, Context),
		add_all_(Triples, Graph0, Graph).

	add_all_([], Graph, Graph).
	add_all_([Triple| Triples], Graph0, Graph) :-
		add(Graph0, Triple, Graph1),
		add_all_(Triples, Graph1, Graph).

	% adds a triple that is known to be ground and well-formed
	add_triple(Graph0, t(Subject, Predicate, Object), Graph) :-
		Graph0 = graph(Size0, SPO0, POS0, OSP0),
		(	spo_contains(SPO0, Subject, Predicate, Object) ->
			Graph = Graph0
		;	Size is Size0 + 1,
			index_insert(SPO0, Subject, Predicate, Object, SPO),
			index_insert(POS0, Predicate, Object, Subject, POS),
			index_insert(OSP0, Object, Subject, Predicate, OSP),
			Graph = graph(Size, SPO, POS, OSP)
		).

	add_triples([], Graph, Graph).
	add_triples([Triple| Triples], Graph0, Graph) :-
		add_triple(Graph0, Triple, Graph1),
		add_triples(Triples, Graph1, Graph).

	% existing keys are updated using update/4 and new keys inserted using insert/4
	index_insert(Index0, Key1, Key2, Value, Index) :-
		(	dictionary_lookup(Key1, Inner0, Index0) ->
			(	dictionary_lookup(Key2, Values0, Inner0) ->
				set_insert(Values0, Value, Values),
				dictionary_update(Inner0, Key2, Values, Inner)
			;	dictionary_insert(Inner0, Key2, [Value], Inner)
			),
			dictionary_update(Index0, Key1, Inner, Index)
		;	as_dictionary([Key2-[Value]], Inner),
			dictionary_insert(Index0, Key1, Inner, Index)
		).

	remove(Graph0, Triple, Graph) :-
		(	ground(Triple),
			Triple = t(Subject, Predicate, Object),
			Graph0 = graph(Size0, SPO0, POS0, OSP0),
			spo_contains(SPO0, Subject, Predicate, Object) ->
			Size is Size0 - 1,
			index_delete(SPO0, Subject, Predicate, Object, SPO),
			index_delete(POS0, Predicate, Object, Subject, POS),
			index_delete(OSP0, Object, Subject, Predicate, OSP),
			Graph = graph(Size, SPO, POS, OSP)
		;	Graph = Graph0
		).

	remove_all(Graph0, Triples, Graph) :-
		remove_all_(Triples, Graph0, Graph).

	remove_all_([], Graph, Graph).
	remove_all_([Triple| Triples], Graph0, Graph) :-
		remove(Graph0, Triple, Graph1),
		remove_all_(Triples, Graph1, Graph).

	% removes empty nested dictionaries so that the indexes never contain empty entries
	index_delete(Index0, Key1, Key2, Value, Index) :-
		dictionary_lookup(Key1, Inner0, Index0),
		dictionary_lookup(Key2, Values0, Inner0),
		set_delete(Values0, Value, Values),
		(	Values == [] ->
			dictionary_delete(Inner0, Key2, _, Inner)
		;	dictionary_update(Inner0, Key2, Values, Inner)
		),
		(	dictionary_empty(Inner) ->
			dictionary_delete(Index0, Key1, _, Index)
		;	dictionary_update(Index0, Key1, Inner, Index)
		).

	contains(graph(_, SPO, _, _), t(Subject, Predicate, Object)) :-
		ground(t(Subject, Predicate, Object)),
		spo_contains(SPO, Subject, Predicate, Object).

	spo_contains(SPO, Subject, Predicate, Object) :-
		dictionary_lookup(Subject, Inner, SPO),
		dictionary_lookup(Predicate, Objects, Inner),
		set_memberchk(Object, Objects).

	match(graph(_, SPO, POS, OSP), Pattern) :-
		Pattern = t(Subject, Predicate, Object),
		(	ground(Subject) ->
			(	ground(Predicate) ->
				% subject and predicate (and possibly object) are ground: SPO index
				dictionary_lookup(Subject, Inner, SPO),
				dictionary_lookup(Predicate, Objects, Inner),
				set_member(Object, Objects)
			;	ground(Object) ->
				% subject and object are ground: OSP index
				dictionary_lookup(Object, Inner, OSP),
				dictionary_lookup(Subject, Predicates, Inner),
				set_member(Predicate, Predicates)
			;	% only the subject is ground: SPO index
				dictionary_lookup(Subject, Inner, SPO),
				pair(Predicate, Objects, Inner),
				set_member(Object, Objects)
			)
		;	ground(Predicate) ->
			% the predicate (and possibly the object) are ground: POS index
			dictionary_lookup(Predicate, Inner, POS),
			(	ground(Object) ->
				dictionary_lookup(Object, Subjects, Inner),
				set_member(Subject, Subjects)
			;	pair(Object, Subjects, Inner),
				set_member(Subject, Subjects)
			)
		;	ground(Object) ->
			% only the object is ground: OSP index
			dictionary_lookup(Object, Inner, OSP),
			pair(Subject, Predicates, Inner),
			set_member(Predicate, Predicates)
		;	% no ground positions: enumerate the SPO index
			pair(Subject, Inner, SPO),
			pair(Predicate, Objects, Inner),
			set_member(Object, Objects)
		).

	% enumerates the key-value pairs of a dictionary unifying the key with a possibly non-ground term
	pair(Key, Value, Dictionary) :-
		as_list(Dictionary, Pairs),
		member(Key-Value, Pairs).

	% a ground element is checked deterministically instead of enumerating the set
	set_member(Element, Set) :-
		(	ground(Element) ->
			memberchk(Element, Set)
		;	member(Element, Set)
		).

	triples(graph(_, SPO, _, _), Triples) :-
		as_list(SPO, Pairs),
		subject_triples(Pairs, Triples, []).

	subject_triples([], Triples, Triples).
	subject_triples([Subject-Inner| Pairs], Triples0, Triples) :-
		as_list(Inner, InnerPairs),
		predicate_triples(InnerPairs, Subject, Triples0, Triples1),
		subject_triples(Pairs, Triples1, Triples).

	predicate_triples([], _, Triples, Triples).
	predicate_triples([Predicate-Objects| Pairs], Subject, Triples0, Triples) :-
		object_triples(Objects, Subject, Predicate, Triples0, Triples1),
		predicate_triples(Pairs, Subject, Triples1, Triples).

	object_triples([], _, _, Triples, Triples).
	object_triples([Object| Objects], Subject, Predicate, [t(Subject, Predicate, Object)| Triples0], Triples) :-
		object_triples(Objects, Subject, Predicate, Triples0, Triples).

	size(graph(Size, _, _, _), Size).

	subjects(graph(_, SPO, _, _), Subjects) :-
		dictionary_keys(SPO, Subjects).

	predicates(graph(_, _, POS, _), Predicates) :-
		dictionary_keys(POS, Predicates).

	objects(graph(_, _, _, OSP), Objects) :-
		dictionary_keys(OSP, Objects).

	bnodes(Graph, BNodes) :-
		subjects(Graph, Subjects),
		objects(Graph, Objects),
		terms_bnodes(Subjects, [], BNodes0),
		terms_bnodes(Objects, BNodes0, BNodes1),
		sort(BNodes1, BNodes).

	terms_bnodes([], BNodes, BNodes).
	terms_bnodes([Term| Terms], BNodes0, BNodes) :-
		term_bnodes(Term, BNodes0, BNodes1),
		terms_bnodes(Terms, BNodes1, BNodes).

	term_bnodes(bnode(Label), BNodes, [bnode(Label)| BNodes]) :-
		!.
	term_bnodes(triple_term(Subject, Predicate, Object), BNodes0, BNodes) :-
		!,
		term_bnodes(Subject, BNodes0, BNodes1),
		term_bnodes(Predicate, BNodes1, BNodes2),
		term_bnodes(Object, BNodes2, BNodes).
	term_bnodes(_, BNodes, BNodes).

	union(Graph1, Graph2, Union) :-
		size(Graph1, Size1),
		size(Graph2, Size2),
		(	Size1 >= Size2 ->
			triples(Graph2, Triples),
			add_triples(Triples, Graph1, Union)
		;	triples(Graph1, Triples),
			add_triples(Triples, Graph2, Union)
		).

	merge(Graph1, Graph2, Merge) :-
		bnodes(Graph1, BNodes1),
		bnodes(Graph2, BNodes2),
		set_intersection(BNodes1, BNodes2, Clashes),
		(	Clashes == [] ->
			union(Graph1, Graph2, Merge)
		;	set_union(BNodes1, BNodes2, Used),
			fresh_bnodes(Clashes, Used, Renaming),
			triples(Graph2, Triples0),
			rename_triples(Triples0, Renaming, Triples),
			add_triples(Triples, Graph1, Merge)
		).

	% fresh labels are the original labels followed by an underscore and a number
	fresh_bnodes([], _, []).
	fresh_bnodes([bnode(Label)| BNodes], Used0, [bnode(Label)-New| Renaming]) :-
		fresh_bnode(Label, 1, Used0, New),
		set_insert(Used0, New, Used),
		fresh_bnodes(BNodes, Used, Renaming).

	fresh_bnode(Label, N, Used, New) :-
		atomic_list_concat([Label, '_', N], Candidate),
		(	set_memberchk(bnode(Candidate), Used) ->
			N1 is N + 1,
			fresh_bnode(Label, N1, Used, New)
		;	New = bnode(Candidate)
		).

	rename_triples([], _, []).
	rename_triples([t(Subject0, Predicate, Object0)| Triples0], Renaming, [t(Subject, Predicate, Object)| Triples]) :-
		rename_term(Subject0, Renaming, Subject),
		rename_term(Object0, Renaming, Object),
		rename_triples(Triples0, Renaming, Triples).

	rename_term(bnode(Label), Renaming, Term) :-
		!,
		(	memberchk(bnode(Label)-New, Renaming) ->
			Term = New
		;	Term = bnode(Label)
		).
	rename_term(triple_term(Subject0, Predicate, Object0), Renaming, triple_term(Subject, Predicate, Object)) :-
		!,
		rename_term(Subject0, Renaming, Subject),
		rename_term(Object0, Renaming, Object).
	rename_term(Term, _, Term).

	difference(Graph1, Graph2, Difference) :-
		triples(Graph2, Triples),
		remove_all(Graph1, Triples, Difference).

	rdf_version(Graph, Version) :-
		objects(Graph, Objects),
		(	member(Object, Objects),
			term_rdf_version(Object, '1.2') ->
			Version = '1.2'
		;	Version = '1.1'
		).

:- end_object.


:- object(rdf_graph,
	extends(rdf_graph(avltree))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Immutable RDF graph using AVL trees as the dictionary representation for the indexes.',
		see_also is [rdf_graph(_), rdf_graph_protocol]
	]).

:- end_object.
