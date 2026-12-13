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


:- object(rdf_graph(_Dictionary_, _Representation_),
	implements(rdf_graph_protocol),
	imports(options)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Immutable RDF graph using three nested dictionary indexes. The parametric object parameter is the dictionary to use for the indexes.',
		parameters is [
			'Dictionary' - 'Dictionary object implementing the ``dictionaryp`` protocol (``avltree``, ``bintree``, ``rbtree``, ``splaytree``, or ``two3tree``).',
			'Representation' - 'Literal lexical form representation.'
		],
		remarks is [
			'Representation' - 'A graph is represented by a ``graph(Size, SPO, POS, OSP)`` term where the last three arguments are indexes represented by nested dictionaries: ``SPO`` maps subjects to dictionaries mapping predicates to ordered sets of objects, ``POS`` maps predicates to dictionaries mapping objects to ordered sets of subjects, and ``OSP`` maps objects to dictionaries mapping subjects to ordered sets of predicates. Graph representations should be regarded as opaque terms.',
			'Index selection' - 'The ``match/2`` predicate selects the index from the ground positions of the triple pattern: ``SPO`` for patterns with a ground subject (except when only the subject and the object are ground), ``OSP`` for patterns with a ground object (except when only the predicate and the object are ground), and ``POS`` for patterns with a ground predicate. Lookups of ground positions take logarithmic time (for balanced tree dictionaries).',
			'Triple order' - 'As the dictionaries order keys by the standard order of terms, the ``triples/2``, ``subjects/2``, ``predicates/2``, and ``objects/2`` predicates return sorted lists without any extra sorting step, which makes serializing graphs in a deterministic order cheap.',
			'Ground terms' - 'Triples must be ground (dictionary keys must be ground terms) and well-formed (see the ``rdf`` library).',
			'Directed graph projection' - 'The ``as_directed_graph/2-3`` and ``from_directed_graph/3`` predicates convert between RDF graphs and the unweighted directed graphs of the ``graphs`` library using the same dictionary object. Directed graphs cannot represent parallel edges with different labels. The projection is therefore meant for analysis (e.g., finding cycles in ``rdfs:subClassOf`` statements, computing transitive closures, or finding connected components) and not for storage.'
		],
		see_also is [rdf_graph, rdf_graph_protocol, rdf, unweighted_directed_graph(_)]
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

	:- uses(rdf(_Representation_), [
		is_iri/1, rdf_version/2 as term_rdf_version/2, well_formed_triple/1
	]).

	:- uses(unweighted_directed_graph(_Dictionary_), [
		new/3 as directed_graph_new/3, edges/2 as directed_graph_edges/2
	]).

	:- uses(rdf_facts(_Representation_), [
		facts_to_statements/3, statements_to_facts/3
	]).

	:- uses(type, [
		check/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	new(Graph) :-
		rdf_text(_Representation_)::check_representation,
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
		check(list, Triples, Context),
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
		(	member(bnode(Label)-New, Renaming) ->
			Term = New
		;	Term = bnode(Label)
		).
	rename_term(triple_term(Subject0, Predicate, Object0), Renaming, triple_term(Subject, Predicate, Object)) :-
		!,
		rename_term(Subject0, Renaming, Subject),
		rename_term(Object0, Renaming, Object).
	rename_term(Term, _, Term).

	% the cost is proportional to the size of the smaller graph
	difference(Graph1, Graph2, Difference) :-
		size(Graph1, Size1),
		size(Graph2, Size2),
		(	Size1 =< Size2 ->
			triples(Graph1, Triples),
			not_contained(Triples, Graph2, Kept),
			new(Kept, Difference)
		;	triples(Graph2, Triples),
			remove_all(Graph1, Triples, Difference)
		).

	not_contained([], _, []).
	not_contained([Triple| Triples], Graph, Kept) :-
		(	contains(Graph, Triple) ->
			Kept = Kept1
		;	Kept = [Triple| Kept1]
		),
		not_contained(Triples, Graph, Kept1).

	rdf_version(Graph, Version) :-
		objects(Graph, Objects),
		(	member(Object, Objects),
			term_rdf_version(Object, '1.2') ->
			Version = '1.2'
		;	Version = '1.1'
		).

	as_facts(Graph, Facts) :-
		as_facts(Graph, Facts, []).

	as_facts(Graph, Facts, Options) :-
		triples(Graph, Triples),
		statements_to_facts(Triples, Facts, Options).

	from_facts(Facts, Graph) :-
		from_facts(Facts, Graph, []).

	from_facts(Facts, Graph, Options) :-
		facts_to_statements(Facts, Statements, Options),
		statements_triples(Statements, Triples),
		new(Triples, Graph).

	% a graph has no named graphs
	statements_triples([], []).
	statements_triples([Statement| Statements], [Triple| Triples]) :-
		(	Statement = t(_, _, _) ->
			Triple = Statement
		;	Statement = q(Subject, Predicate, Object, default) ->
			Triple = t(Subject, Predicate, Object)
		;	domain_error(rdf_triple, Statement)
		),
		statements_triples(Statements, Triples).

	:- public(as_directed_graph/2).
	:- mode(as_directed_graph(+graph, -directed_graph), one).
	:- info(as_directed_graph/2, [
		comment is 'Projects a graph into an unweighted directed graph using the default options. Same as calling ``as_directed_graph/3`` with an empty list of options.',
		argnames is ['Graph', 'DirectedGraph']
	]).

	:- public(as_directed_graph/3).
	:- mode(as_directed_graph(+graph, -directed_graph, +list(compound)), one).
	:- info(as_directed_graph/3, [
		comment is 'Projects a graph into an unweighted directed graph (a ``unweighted_directed_graph(Dictionary)`` graph) where the vertices are the subjects and objects of the selected triples and each selected triple ``t(Subject, Predicate, Object)`` is represented by an edge from ``Subject`` to ``Object``. Triples whose object is a triple term are never selected. The predicates of the triples are not represented, which means that distinct triples with the same subject and object but different predicates are represented by a single edge. The available options are ``predicates(Predicates)`` (``all`` by default or a list of IRIs; only triples with one of these predicates are selected), ``include_literals(Boolean)`` (``false`` by default; when ``false`` triples with a literal object are not selected), and ``include_bnodes(Boolean)`` (``true`` by default; when ``false`` triples with a blank node subject or object are not selected).',
		argnames is ['Graph', 'DirectedGraph', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(from_directed_graph/3).
	:- mode(from_directed_graph(+directed_graph, +iri, -graph), one).
	:- info(from_directed_graph/3, [
		comment is 'Converts an unweighted directed graph into a graph by representing each edge ``Vertex1-Vertex2`` by a triple ``t(Vertex1, Predicate, Vertex2)``. The vertices must be RDF terms that are valid in the subject and object positions.',
		argnames is ['DirectedGraph', 'Predicate', 'Graph'],
		exceptions is [
			'``Predicate`` is a variable' - instantiation_error,
			'``Predicate`` is neither a variable nor an IRI term' - type_error(rdf_iri, 'Predicate'),
			'An edge ``Vertex1-Vertex2`` does not result in a well-formed triple' - domain_error(rdf_triple, 't(Vertex1, Predicate, Vertex2)')
		]
	]).

	as_directed_graph(Graph, DirectedGraph) :-
		as_directed_graph(Graph, DirectedGraph, []).

	as_directed_graph(Graph, DirectedGraph, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(predicates(Predicates), Options),
		^^option(include_literals(IncludeLiterals), Options),
		^^option(include_bnodes(IncludeBNodes), Options),
		triples(Graph, Triples),
		projection_edges(Triples, Predicates, IncludeLiterals, IncludeBNodes, Edges),
		directed_graph_new([], Edges, DirectedGraph).

	projection_edges([], _, _, _, []).
	projection_edges([t(Subject, Predicate, Object)| Triples], Predicates, IncludeLiterals, IncludeBNodes, Edges) :-
		(	selected_triple(Subject, Predicate, Object, Predicates, IncludeLiterals, IncludeBNodes) ->
			Edges = [Subject-Object| Edges1]
		;	Edges = Edges1
		),
		projection_edges(Triples, Predicates, IncludeLiterals, IncludeBNodes, Edges1).

	selected_triple(Subject, Predicate, Object, Predicates, IncludeLiterals, IncludeBNodes) :-
		(	Predicates == all ->
			true
		;	memberchk(Predicate, Predicates)
		),
		Object \= triple_term(_, _, _),
		(	IncludeLiterals == true ->
			true
		;	\+ literal_term(Object)
		),
		(	IncludeBNodes == true ->
			true
		;	Subject \= bnode(_),
			Object \= bnode(_)
		).

	literal_term(literal(_, _)).
	literal_term(lang_literal(_, _)).
	literal_term(dir_lang_literal(_, _, _)).

	from_directed_graph(DirectedGraph, Predicate, Graph) :-
		context(Context),
		check(rdf_iri, Predicate, Context),
		directed_graph_edges(DirectedGraph, Edges),
		empty_graph(Graph0),
		edges_to_triples(Edges, Predicate, Triples),
		add_all(Graph0, Triples, Graph).

	edges_to_triples([], _, []).
	edges_to_triples([Subject-Object| Edges], Predicate, [t(Subject, Predicate, Object)| Triples]) :-
		edges_to_triples(Edges, Predicate, Triples).

	default_option(predicates(all)).
	default_option(include_literals(false)).
	default_option(include_bnodes(true)).

	valid_option(predicates(Predicates)) :-
		(	Predicates == all ->
			true
		;	valid_iris(Predicates)
		).
	valid_option(include_literals(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(include_bnodes(Boolean)) :-
		once((Boolean == true; Boolean == false)).

	valid_iris(Predicates) :-
		nonvar(Predicates),
		valid_iris_(Predicates).

	valid_iris_([]).
	valid_iris_([Predicate| Predicates]) :-
		is_iri(Predicate),
		valid_iris(Predicates).

:- end_object.


:- object(rdf_graph(_Dictionary_),
	extends(rdf_graph(_Dictionary_, atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Default atom lexical form representation.',
		parameters is ['Dictionary' - 'Dictionary implementation.']
	]).

:- end_object.


:- object(rdf_graph,
	extends(rdf_graph(avltree))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Immutable RDF graph using AVL trees as the dictionary representation for the indexes.',
		see_also is [rdf_graph(_), rdf_graph_protocol]
	]).

:- end_object.
