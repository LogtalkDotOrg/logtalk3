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


:- object(sparql_dataset(_Store_, _DefaultTriples_, _NamedGraphs_, _BlankNodes_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Read-only dataset view for SPARQL dataset clauses.',
		parameters is [
			'Store' - 'Underlying RDF store.',
			'DefaultTriples' - 'Triples in the merged default graph.',
			'NamedGraphs' - 'Selected named graph IRIs.',
			'BlankNodes' - 'Blank nodes reserved by the dataset.'
		]
	]).

	:- public(match/1).
	:- mode(match(?compound), zero_or_more).
	:- info(match/1, [
		comment is 'Matches a triple in the merged default graph or a quad in a selected named graph.',
		argnames is ['Statement']
	]).

	:- public(graph_names/1).
	:- mode(graph_names(-list(compound)), one).
	:- info(graph_names/1, [
		comment is 'Returns the selected named graph names.',
		argnames is ['Graphs']
	]).

	:- public(has_graph/1).
	:- mode(has_graph(+compound), zero_or_one).
	:- info(has_graph/1, [
		comment is 'True when the selected named graph exists.',
		argnames is ['Graph']
	]).

	:- public(bnodes/1).
	:- mode(bnodes(-list(compound)), one).
	:- info(bnodes/1, [
		comment is 'Returns the blank nodes reserved by the dataset view.',
		argnames is ['BlankNodes']
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	match(t(Subject, Predicate, Object)) :-
		member(t(Subject, Predicate, Object), _DefaultTriples_).
	match(q(Subject, Predicate, Object, Graph)) :-
		member(Graph, _NamedGraphs_),
		_Store_::match(q(Subject, Predicate, Object, Graph)).

	graph_names(_NamedGraphs_).

	has_graph(Graph) :-
		memberchk(Graph, _NamedGraphs_).

	bnodes(_BlankNodes_).

:- end_object.


:- object(sparql_memory_dataset(_DefaultTriples_, _NamedGraphs_, _BlankNodes_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Read-only in-memory dataset view for retrieved graph documents.',
		parameters is [
			'DefaultTriples' - 'Triples in the merged default graph.',
			'NamedGraphs' - 'Pairs of graph names and their triples.',
			'BlankNodes' - 'Blank nodes reserved by the dataset.'
		]
	]).

	:- public(match/1).
	:- mode(match(?compound), zero_or_more).
	:- info(match/1, [
		comment is 'Enumerates matching triples or named-graph quads.',
		argnames is ['Pattern']
	]).

	:- public(graph_names/1).
	:- mode(graph_names(-list(compound)), one).
	:- info(graph_names/1, [
		comment is 'Returns the named graph IRIs.',
		argnames is ['Graphs']
	]).

	:- public(has_graph/1).
	:- mode(has_graph(+compound), zero_or_one).
	:- info(has_graph/1, [
		comment is 'True when the named graph is present.',
		argnames is ['Graph']
	]).

	:- public(bnodes/1).
	:- mode(bnodes(-list(compound)), one).
	:- info(bnodes/1, [
		comment is 'Returns the blank nodes reserved by the dataset.',
		argnames is ['BlankNodes']
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	match(t(Subject, Predicate, Object)) :-
		member(t(Subject, Predicate, Object), _DefaultTriples_).
	match(q(Subject, Predicate, Object, Graph)) :-
		member(Graph-Triples, _NamedGraphs_),
		member(t(Subject, Predicate, Object), Triples).

	graph_names(Graphs) :-
		findall(Graph, member(Graph-_, _NamedGraphs_), Graphs).

	has_graph(Graph) :-
		memberchk(Graph-_, _NamedGraphs_).

	bnodes(_BlankNodes_).

:- end_object.


:- object(sparql_datasets,
	imports(sparql_template_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-12,
		comment is 'Construction of store-backed SPARQL dataset views.'
	]).

	:- public(view/4).
	:- mode(view(+object_identifier, +list(compound), +list(compound), -object_identifier), one).
	:- info(view/4, [
		comment is 'Constructs a read-only view over the named source graphs, merging default graphs with distinct blank nodes.',
		argnames is ['Store', 'DefaultGraphs', 'NamedGraphs', 'View']
	]).

	:- public(document_view/4).
	:- mode(document_view(+list(compound), +list(compound), +list(compound), -object_identifier), zero_or_one).
	:- info(document_view/4, [
		comment is 'Constructs a dataset from graph-name and document-triples pairs, standardizing blank nodes apart.',
		argnames is ['Documents', 'DefaultGraphs', 'NamedGraphs', 'View']
	]).

	:- public(document_view/5).
	:- mode(document_view(+list(compound), +list(compound), +list(compound), +list(compound), -object_identifier), zero_or_one).
	:- info(document_view/5, [
		comment is 'Constructs a document dataset while also reserving the given blank nodes.',
		argnames is ['Documents', 'DefaultGraphs', 'NamedGraphs', 'Reserved', 'View']
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2
	]).

	view(Store, Defaults, Named, sparql_dataset(Store, Triples, NamedGraphs, BlankNodes)) :-
		sort(Defaults, DistinctDefaults),
		sort(Named, DistinctNamed),
		Store::bnodes(Used),
		default_graphs(DistinctDefaults, Store, Used, BlankNodes, 0, _, Unsorted),
		sort(Unsorted, Triples),
		findall(
			Graph,
			(	member(Graph, DistinctNamed),
				Store::has_graph(Graph)
			),
			NamedGraphs
		).

	document_view(Documents, Defaults, Named, View) :-
		document_view(Documents, Defaults, Named, [], View).

	document_view(Documents, Defaults, Named, Reserved, sparql_memory_dataset(Triples, NamedGraphs, BlankNodes)) :-
		sort(Defaults, DistinctDefaults),
		sort(Named, DistinctNamed),
		findall(
			Node,
			(	member(_-Statements, Documents),
				member(Statement, Statements),
				document_blank_node(Statement, Node)
			),
			DocumentNodes
		),
		append(Reserved, DocumentNodes, Used),
		document_named_graphs(DistinctNamed, Documents, Used, Used1, 0, Index, NamedGraphs),
		document_default_graphs(DistinctDefaults, Documents, Used1, BlankNodes, Index, _, Unsorted),
		sort(Unsorted, Triples).

	document_named_graphs([], _, Used, Used, Index, Index, []).
	document_named_graphs([Graph| Graphs], Documents, Used0, Used, Index0, Index, [Graph-Triples| NamedGraphs]) :-
		memberchk(Graph-Source, Documents),
		fresh_document(Source, Used0, Used1, Index0, Index1, Triples),
		document_named_graphs(Graphs, Documents, Used1, Used, Index1, Index, NamedGraphs).

	document_default_graphs([], _, Used, Used, Index, Index, []).
	document_default_graphs([Graph| Graphs], Documents, Used0, Used, Index0, Index, Triples) :-
		memberchk(Graph-Source, Documents),
		fresh_document(Source, Used0, Used1, Index0, Index1, Current),
		document_default_graphs(Graphs, Documents, Used1, Used, Index1, Index, Remaining),
		append(Current, Remaining, Triples).

	fresh_document(Source, Used0, Used, Index0, Index, Triples) :-
		dataset_templates(Source, Templates),
		::template_blank_labels(Templates, Labels),
		::fresh_blank_bindings(Labels, Used0, Used, Index0, Index, Bindings),
		findall(Triple, (member(Template, Templates), instantiate_triple(Template, Bindings, Triple)), Unsorted),
		sort(Unsorted, Triples).

	document_blank_node(bnode(Label), bnode(Label)).
	document_blank_node(Term, Node) :-
		compound(Term),
		Term =.. [_| Arguments],
		member(Argument, Arguments),
		document_blank_node(Argument, Node).

	default_graphs([], _, Used, Used, Index, Index, []).
	default_graphs([Graph| Graphs], Store, Used0, Used, Index0, Index, Triples) :-
		findall(t(Subject, Predicate, Object),
			Store::match(q(Subject, Predicate, Object, Graph)), Source),
		dataset_templates(Source, Templates),
		::template_blank_labels(Templates, Labels),
		::fresh_blank_bindings(Labels, Used0, Used1, Index0, Index1, Bindings),
		findall(Triple, (
			member(Template, Templates),
			instantiate_triple(Template, Bindings, Triple)
		), Current),
		default_graphs(Graphs, Store, Used1, Used, Index1, Index, Remaining),
		append(Current, Remaining, Triples).

	dataset_templates([], []).
	dataset_templates([t(Subject, Predicate, Object)| Triples], [t(TemplateSubject, Predicate, TemplateObject)| Templates]) :-
		dataset_template_term(Subject, TemplateSubject),
		dataset_template_term(Object, TemplateObject),
		dataset_templates(Triples, Templates).

	dataset_template_term(bnode(Label), blank(Label)) :-
		!.
	dataset_template_term(triple_term(Subject, Predicate, Object), triple_term(TemplateSubject, Predicate, TemplateObject)) :-
		!,
		dataset_template_term(Subject, TemplateSubject),
		dataset_template_term(Object, TemplateObject).
	dataset_template_term(Term, Term).

	instantiate_triple(t(Subject, Predicate, Object), Bindings, t(ActualSubject, Predicate, ActualObject)) :-
		instantiate_term(Subject, Bindings, ActualSubject),
		instantiate_term(Object, Bindings, ActualObject).

	instantiate_term(blank(Label), Bindings, Value) :-
		!,
		memberchk(Label-Value, Bindings).
	instantiate_term(triple_term(Subject, Predicate, Object), Bindings, triple_term(ActualSubject, Predicate, ActualObject)) :-
		!,
		instantiate_term(Subject, Bindings, ActualSubject),
		instantiate_term(Object, Bindings, ActualObject).
	instantiate_term(Term, _, Term).

:- end_object.
