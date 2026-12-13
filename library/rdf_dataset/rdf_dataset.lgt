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


:- object(rdf_dataset(_Dictionary_, _Representation_),
	implements(rdf_dataset_protocol)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Immutable RDF dataset (a default graph plus named graphs) using immutable ``rdf_graph(Dictionary)`` graphs. The parametric object parameter is the dictionary to use for the graph indexes and for mapping graph names to graphs.',
		parameters is [
			'Dictionary' - 'Dictionary object implementing the ``dictionaryp`` protocol (``avltree``, ``bintree``, ``rbtree``, ``splaytree``, or ``two3tree``).',
			'Representation' - 'Literal lexical form representation.'
		],
		remarks is [
			'Representation' - 'A dataset is represented by a ``dataset(Size, DefaultGraph, NamedGraphs)`` term where ``Size`` is the total number of quads, ``DefaultGraph`` is a graph, and ``NamedGraphs`` is a dictionary mapping graph names to graphs (possibly empty). Dataset representations should be regarded as opaque terms.',
			'Named graphs' - 'Graph names are IRIs or blank nodes. A named graph can be empty and remains in the dataset when its last triple is removed (use the ``remove_graph/3`` predicate to remove a named graph). Empty named graphs are created using the ``add_graph/3`` predicate and are listed by the ``graph_names/2`` predicate but do not contribute to the dataset size.',
			'Blank nodes' - 'Blank nodes are scoped to the dataset: the same blank node label in different graphs denotes the same blank node.'
		],
		see_also is [rdf_dataset, rdf_dataset_protocol, rdf_graph(_)]
	]).

	:- uses(_Dictionary_, [
		as_dictionary/2, as_list/2, delete/4 as dictionary_delete/4, insert/4 as dictionary_insert/4,
		keys/2 as dictionary_keys/2, lookup/3 as dictionary_lookup/3, update/4 as dictionary_update/4
	]).

	:- uses(rdf_graph(_Dictionary_, _Representation_), [
		add/3 as graph_add/3, bnodes/2 as graph_bnodes/2, contains/2 as graph_contains/2,
		difference/3 as graph_difference/3, empty/1 as graph_empty/1, match/2 as graph_match/2,
		new/1 as graph_new/1, rdf_version/2 as graph_rdf_version/2, remove/3 as graph_remove/3,
		size/2 as graph_size/2, triples/2 as graph_triples/2, union/3 as graph_union/3
	]).

	:- uses(list, [
		append/3, member/2
	]).

	:- uses(set, [
		insert/3 as set_insert/3, intersection/3 as set_intersection/3, member/2 as set_member/2,
		union/3 as set_union/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	:- uses(rdf(_Representation_), [
		is_bnode/1, is_iri/1, well_formed_quad/1
	]).

	:- uses(rdf_facts(_Representation_), [
		facts_to_statements/3, statements_to_facts/3
	]).

	:- public(isomorphic/2).
	:- mode(isomorphic(+term, +term), zero_or_one).
	:- info(isomorphic/2, [
		comment is 'True iff the two datasets are isomorphic: there is a bijection between their blank nodes (including blank node graph names) that maps the quads of one dataset into the quads of the other dataset and the two datasets have the same empty named graphs (after renaming blank node graph names).',
		argnames is ['Dataset1', 'Dataset2']
	]).

	:- public(isomorphic/3).
	:- mode(isomorphic(+term, +term, +list(compound)), zero_or_one_or_error).
	:- info(isomorphic/3, [
		comment is 'True iff the two datasets are isomorphic. The supported options are the ones of the ``rdf_isomorphism::isomorphic/3`` predicate.',
		argnames is ['Dataset1', 'Dataset2', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(isomorphism/3).
	:- mode(isomorphism(+term, +term, -list(pair)), zero_or_one).
	:- info(isomorphism/3, [
		comment is 'True iff the two datasets are isomorphic. The bijection between the blank nodes of the first dataset and the blank nodes of the second dataset is returned as in the ``rdf_isomorphism::isomorphism/3`` predicate.',
		argnames is ['Dataset1', 'Dataset2', 'Bijection']
	]).

	:- public(isomorphism/4).
	:- mode(isomorphism(+term, +term, -list(pair), +list(compound)), zero_or_one_or_error).
	:- info(isomorphism/4, [
		comment is 'True iff the two datasets are isomorphic. The bijection is returned as in the ``rdf_isomorphism::isomorphism/3`` predicate. The supported options are the ones of the ``rdf_isomorphism::isomorphic/3`` predicate.',
		argnames is ['Dataset1', 'Dataset2', 'Bijection', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(union/3).
	:- mode(union(+term, +term, --term), one).
	:- info(union/3, [
		comment is 'Returns the set union of two datasets: the default graphs are merged and the named graphs with the same name are merged. Blank nodes with the same label in both datasets are assumed to be the same blank node.',
		argnames is ['Dataset1', 'Dataset2', 'Union']
	]).

	:- public(merge/3).
	:- mode(merge(+term, +term, --term), one).
	:- info(merge/3, [
		comment is 'Returns the RDF merge of two datasets: the union of the first dataset with a copy of the second dataset where the blank nodes that also occur in the first dataset (in any graph, including as graph names) are renamed apart using fresh labels. The same renaming is used in all the graphs of the second dataset.',
		argnames is ['Dataset1', 'Dataset2', 'Merge']
	]).

	:- public(difference/3).
	:- mode(difference(+term, +term, --term), one).
	:- info(difference/3, [
		comment is 'Returns the dataset with the quads of the first dataset that are not in the second dataset.',
		argnames is ['Dataset1', 'Dataset2', 'Difference']
	]).

	:- uses(type, [
		check/3
	]).

	new(dataset(0, Graph, Named)) :-
		rdf_text(_Representation_)::check_representation,
		graph_new(Graph),
		as_dictionary([], Named).

	new(Quads, Dataset) :-
		new(Dataset0),
		add_all(Dataset0, Quads, Dataset).

	empty(dataset(0, _, _)).

	add(Dataset0, Quad, Dataset) :-
		(	ground(Quad) ->
			true
		;	instantiation_error
		),
		(	well_formed_quad(Quad) ->
			true
		;	domain_error(rdf_quad, Quad)
		),
		add_quad(Dataset0, Quad, Dataset).

	add_all(Dataset0, Quads, Dataset) :-
		context(Context),
		check(list, Quads, Context),
		add_all_(Quads, Dataset0, Dataset).

	add_all_([], Dataset, Dataset).
	add_all_([Quad| Quads], Dataset0, Dataset) :-
		add(Dataset0, Quad, Dataset1),
		add_all_(Quads, Dataset1, Dataset).

	% adds a quad that is known to be ground and well-formed
	add_quad(Dataset0, q(Subject, Predicate, Object, Name), Dataset) :-
		Dataset0 = dataset(Size0, Default0, Named0),
		Triple = t(Subject, Predicate, Object),
		(	Name == default ->
			(	graph_contains(Default0, Triple) ->
				Dataset = Dataset0
			;	graph_add(Default0, Triple, Default),
				Size is Size0 + 1,
				Dataset = dataset(Size, Default, Named0)
			)
		;	dictionary_lookup(Name, Graph0, Named0) ->
			(	graph_contains(Graph0, Triple) ->
				Dataset = Dataset0
			;	graph_add(Graph0, Triple, Graph),
				dictionary_update(Named0, Name, Graph, Named),
				Size is Size0 + 1,
				Dataset = dataset(Size, Default0, Named)
			)
		;	graph_new(Graph0),
			graph_add(Graph0, Triple, Graph),
			dictionary_insert(Named0, Name, Graph, Named),
			Size is Size0 + 1,
			Dataset = dataset(Size, Default0, Named)
		).

	remove(Dataset0, Quad, Dataset) :-
		(	ground(Quad),
			Quad = q(Subject, Predicate, Object, Name),
			Dataset0 = dataset(Size0, Default0, Named0),
			Triple = t(Subject, Predicate, Object),
			(	Name == default ->
				graph_contains(Default0, Triple),
				graph_remove(Default0, Triple, Default),
				Named = Named0
			;	dictionary_lookup(Name, Graph0, Named0),
				graph_contains(Graph0, Triple),
				Default = Default0,
				graph_remove(Graph0, Triple, Graph),
				dictionary_update(Named0, Name, Graph, Named)
			) ->
			Size is Size0 - 1,
			Dataset = dataset(Size, Default, Named)
		;	Dataset = Dataset0
		).

	remove_all(Dataset0, Quads, Dataset) :-
		remove_all_(Quads, Dataset0, Dataset).

	remove_all_([], Dataset, Dataset).
	remove_all_([Quad| Quads], Dataset0, Dataset1) :-
		remove(Dataset0, Quad, Dataset2),
		remove_all_(Quads, Dataset2, Dataset1).

	add_graph(Dataset0, Name, Dataset) :-
		(	var(Name) ->
			instantiation_error
		;	( is_iri(Name); is_bnode(Name) ) ->
			true
		;	domain_error(rdf_graph_name, Name)
		),
		Dataset0 = dataset(Size, Default, Named0),
		(	dictionary_lookup(Name, _, Named0) ->
			Dataset = Dataset0
		;	graph_new(Graph),
			dictionary_insert(Named0, Name, Graph, Named),
			Dataset = dataset(Size, Default, Named)
		).

	has_graph(dataset(_, _, Named), Name) :-
		(	Name == default ->
			true
		;	dictionary_lookup(Name, _, Named)
		).

	remove_graph(Dataset0, Name, Dataset) :-
		Dataset0 = dataset(Size0, Default0, Named0),
		(	Name == default ->
			graph_size(Default0, GraphSize),
			graph_new(Default),
			Size is Size0 - GraphSize,
			Dataset = dataset(Size, Default, Named0)
		;	dictionary_lookup(Name, Graph, Named0) ->
			graph_size(Graph, GraphSize),
			dictionary_delete(Named0, Name, _, Named),
			Size is Size0 - GraphSize,
			Dataset = dataset(Size, Default0, Named)
		;	Dataset = Dataset0
		).

	contains(dataset(_, Default, Named), q(Subject, Predicate, Object, Name)) :-
		ground(q(Subject, Predicate, Object, Name)),
		Triple = t(Subject, Predicate, Object),
		(	Name == default ->
			graph_contains(Default, Triple)
		;	dictionary_lookup(Name, Graph, Named),
			graph_contains(Graph, Triple)
		).

	match(dataset(_, Default, Named), q(Subject, Predicate, Object, Name)) :-
		Pattern = t(Subject, Predicate, Object),
		(	ground(Name) ->
			(	Name == default ->
				graph_match(Default, Pattern)
			;	dictionary_lookup(Name, Graph, Named),
				graph_match(Graph, Pattern)
			)
		;	(	Name = default,
				graph_match(Default, Pattern)
			;	as_list(Named, Graphs),
				member(Name-Graph, Graphs),
				graph_match(Graph, Pattern)
			)
		).

	quads(dataset(_, Default, Named), Quads) :-
		graph_triples(Default, Triples),
		triples_quads(Triples, default, Quads0, Tail),
		as_list(Named, Graphs),
		named_quads(Graphs, Tail),
		sort(Quads0, Quads).

	triples_quads([], _, Quads, Quads).
	triples_quads([t(Subject, Predicate, Object)| Triples], Name, [q(Subject, Predicate, Object, Name)| Quads], Tail) :-
		triples_quads(Triples, Name, Quads, Tail).

	named_quads([], []).
	named_quads([Name-Graph| Graphs], Quads) :-
		graph_triples(Graph, Triples),
		triples_quads(Triples, Name, Quads, Tail),
		named_quads(Graphs, Tail).

	triples(dataset(_, Default, Named), Name, Triples) :-
		(	Name == default ->
			graph_triples(Default, Triples)
		;	dictionary_lookup(Name, Graph, Named) ->
			graph_triples(Graph, Triples)
		;	Triples = []
		).

	graph_names(dataset(_, _, Named), Names) :-
		dictionary_keys(Named, Names).

	size(dataset(Size, _, _), Size).

	rdf_version(dataset(_, Default, Named), Version) :-
		(	graph_rdf_version(Default, '1.2') ->
			Version = '1.2'
		;	as_list(Named, Graphs),
			member(_-Graph, Graphs),
			graph_rdf_version(Graph, '1.2') ->
			Version = '1.2'
		;	Version = '1.1'
		).

	as_facts(Dataset, Facts) :-
		as_facts(Dataset, Facts, []).

	as_facts(Dataset, Facts, UserOptions) :-
		facts_options(UserOptions, Options),
		quads(Dataset, Quads),
		graph_names(Dataset, Names),
		graph_markers(Names, Markers),
		append(Markers, Quads, Statements),
		statements_to_facts(Statements, Facts, Options).

	from_facts(Facts, Dataset) :-
		from_facts(Facts, Dataset, []).

	from_facts(Facts, Dataset, UserOptions) :-
		facts_options(UserOptions, Options),
		facts_to_statements(Facts, Statements, Options),
		new(Dataset0),
		statements_dataset(Statements, Dataset0, Dataset).

	% facts are quads by default (the first occurrence of an option is used)
	facts_options(UserOptions, Options) :-
		context(Context),
		check(list, UserOptions, Context),
		append(UserOptions, [shape(quad)], Options).

	graph_markers([], []).
	graph_markers([Name| Names], [graph(Name)| Markers]) :-
		graph_markers(Names, Markers).

	statements_dataset([], Dataset, Dataset).
	statements_dataset([Statement| Statements], Dataset0, Dataset) :-
		(	Statement = graph(Name) ->
			add_graph(Dataset0, Name, Dataset1)
		;	Statement = t(Subject, Predicate, Object) ->
			add(Dataset0, q(Subject, Predicate, Object, default), Dataset1)
		;	add(Dataset0, Statement, Dataset1)
		),
		statements_dataset(Statements, Dataset1, Dataset).

	union(Dataset1, Dataset2, Union) :-
		Dataset1 = dataset(_, Default1, Named1),
		Dataset2 = dataset(_, Default2, Named2),
		graph_union(Default1, Default2, Default),
		as_list(Named2, Graphs2),
		union_named(Graphs2, Named1, Named),
		dataset_size(Default, Named, Size),
		Union = dataset(Size, Default, Named).

	union_named([], Named, Named).
	union_named([Name-Graph2| Graphs], Named0, Named) :-
		(	dictionary_lookup(Name, Graph1, Named0) ->
			graph_union(Graph1, Graph2, Graph),
			dictionary_update(Named0, Name, Graph, Named1)
		;	dictionary_insert(Named0, Name, Graph2, Named1)
		),
		union_named(Graphs, Named1, Named).

	difference(Dataset1, Dataset2, Difference) :-
		Dataset1 = dataset(_, Default1, Named1),
		Dataset2 = dataset(_, Default2, Named2),
		graph_difference(Default1, Default2, Default),
		as_list(Named1, Graphs1),
		difference_named(Graphs1, Named2, Named1, Named),
		dataset_size(Default, Named, Size),
		Difference = dataset(Size, Default, Named).

	difference_named([], _, Named, Named).
	difference_named([Name-Graph1| Graphs], Named2, Named0, Named) :-
		(	dictionary_lookup(Name, Graph2, Named2) ->
			graph_difference(Graph1, Graph2, Graph),
			dictionary_update(Named0, Name, Graph, Named1)
		;	Named1 = Named0
		),
		difference_named(Graphs, Named2, Named1, Named).

	dataset_size(Default, Named, Size) :-
		graph_size(Default, Size0),
		as_list(Named, Graphs),
		named_sizes(Graphs, Size0, Size).

	named_sizes([], Size, Size).
	named_sizes([_-Graph| Graphs], Size0, Size) :-
		graph_size(Graph, GraphSize),
		Size1 is Size0 + GraphSize,
		named_sizes(Graphs, Size1, Size).

	merge(Dataset1, Dataset2, Merge) :-
		dataset_bnodes(Dataset1, BNodes1),
		dataset_bnodes(Dataset2, BNodes2),
		set_intersection(BNodes1, BNodes2, Clashes),
		(	Clashes == [] ->
			union(Dataset1, Dataset2, Merge)
		;	set_union(BNodes1, BNodes2, Used),
			fresh_bnodes(Clashes, Used, Renaming),
			quads(Dataset2, Quads0),
			rename_quads(Quads0, Renaming, Quads),
			add_all_(Quads, Dataset1, Dataset3),
			Dataset2 = dataset(_, _, Named2),
			dictionary_keys(Named2, Names0),
			rename_names(Names0, Renaming, Names),
			add_graphs(Names, Dataset3, Merge)
		).

	rename_names([], _, []).
	rename_names([Name0| Names0], Renaming, [Name| Names]) :-
		rename_term(Name0, Renaming, Name),
		rename_names(Names0, Renaming, Names).

	add_graphs([], Dataset, Dataset).
	add_graphs([Name| Names], Dataset0, Dataset) :-
		add_graph(Dataset0, Name, Dataset1),
		add_graphs(Names, Dataset1, Dataset).

	isomorphic(Dataset1, Dataset2) :-
		isomorphism(Dataset1, Dataset2, _, []).

	isomorphic(Dataset1, Dataset2, Options) :-
		isomorphism(Dataset1, Dataset2, _, Options).

	isomorphism(Dataset1, Dataset2, Bijection) :-
		isomorphism(Dataset1, Dataset2, Bijection, []).

	isomorphism(Dataset1, Dataset2, Bijection, Options) :-
		isomorphism_statements(Dataset1, Statements1),
		isomorphism_statements(Dataset2, Statements2),
		rdf_isomorphism::isomorphism(Statements1, Statements2, Bijection, Options).

	% the empty named graphs are represented by pseudo quads that are renamed consistently with the other quads
	isomorphism_statements(Dataset, Statements) :-
		quads(Dataset, Quads),
		Dataset = dataset(_, _, Named),
		as_list(Named, Graphs),
		empty_graph_statements(Graphs, Quads, Statements).

	empty_graph_statements([], Statements, Statements).
	empty_graph_statements([Name-Graph| Graphs], Statements0, Statements) :-
		(	graph_empty(Graph) ->
			Statements = [q(Name, iri('urn:x-logtalk:rdf_dataset:empty_graph'), iri('urn:x-logtalk:rdf_dataset:empty_graph'), iri('urn:x-logtalk:rdf_dataset:empty_graph'))| Statements1]
		;	Statements = Statements1
		),
		empty_graph_statements(Graphs, Statements0, Statements1).

	dataset_bnodes(dataset(_, Default, Named), BNodes) :-
		graph_bnodes(Default, BNodes0),
		as_list(Named, Graphs),
		named_bnodes(Graphs, BNodes0, BNodes1),
		sort(BNodes1, BNodes).

	named_bnodes([], BNodes, BNodes).
	named_bnodes([Name-Graph| Graphs], BNodes0, BNodes) :-
		graph_bnodes(Graph, GraphBNodes),
		append(GraphBNodes, BNodes0, BNodes1),
		(	Name = bnode(_) ->
			BNodes2 = [Name| BNodes1]
		;	BNodes2 = BNodes1
		),
		named_bnodes(Graphs, BNodes2, BNodes).

	% fresh labels are the original labels followed by an underscore and a number
	fresh_bnodes([], _, []).
	fresh_bnodes([bnode(Label)| BNodes], Used0, [bnode(Label)-New| Renaming]) :-
		fresh_bnode(Label, 1, Used0, New),
		set_insert(Used0, New, Used),
		fresh_bnodes(BNodes, Used, Renaming).

	fresh_bnode(Label, N, Used, New) :-
		atomic_list_concat([Label, '_', N], Candidate),
		(	set_member(bnode(Candidate), Used) ->
			N1 is N + 1,
			fresh_bnode(Label, N1, Used, New)
		;	New = bnode(Candidate)
		).

	rename_quads([], _, []).
	rename_quads([q(Subject0, Predicate, Object0, Name0)| Quads0], Renaming, [q(Subject, Predicate, Object, Name)| Quads]) :-
		rename_term(Subject0, Renaming, Subject),
		rename_term(Object0, Renaming, Object),
		rename_term(Name0, Renaming, Name),
		rename_quads(Quads0, Renaming, Quads).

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

:- end_object.


:- object(rdf_dataset(_Dictionary_),
	extends(rdf_dataset(_Dictionary_, atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Default atom lexical form representation.',
		parameters is ['Dictionary' - 'Dictionary implementation.']
	]).

:- end_object.


:- object(rdf_dataset,
	extends(rdf_dataset(avltree))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Immutable RDF dataset using AVL trees as the dictionary representation.',
		see_also is [rdf_dataset(_), rdf_dataset_protocol]
	]).

:- end_object.
