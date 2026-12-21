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


:- object(sparql(_Representation_),
	imports(sparql_template_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL query and update interface. The ``Text`` argument accepts a single text or a list of lines joined with newlines.',
		parameters is ['Representation' - 'Representation of query and update text, individual lines, and RDF literal lexical forms: ``atom``, ``chars``, or ``codes``.']
	]).

	:- public(query/3).
	:- mode(query(+object_identifier, +nonvar, -compound), zero_or_one_or_error).
	:- info(query/3, [
		comment is 'Parses and evaluates a query given as text or a list of lines against an RDF store. Results are select(Solutions), ask(Boolean), construct(Triples), or describe(Triples).',
		argnames is ['Store', 'Text', 'Result'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(query/4).
	:- mode(query(+object_identifier, +nonvar, +atom, -compound), zero_or_one_or_error).
	:- info(query/4, [
		comment is 'Parses and evaluates a supported query using the given absolute base IRI.',
		argnames is ['Store', 'Text', 'Base', 'Result'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(query_at/4).
	:- mode(query_at(+object_identifier, +nonvar, +compound, -compound), zero_or_one_or_error).
	:- info(query_at/4, [
		comment is 'Parses and evaluates a query using the supplied current dateTime for every NOW() call. The dateTime must include a timezone offset in minutes.',
		argnames is ['Store', 'Text', 'DateTime', 'Result'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(query_at/5).
	:- mode(query_at(+object_identifier, +nonvar, +atom, +compound, -compound), zero_or_one_or_error).
	:- info(query_at/5, [
		comment is 'Parses and evaluates a query using an absolute base IRI and the supplied current dateTime for every NOW() call.',
		argnames is ['Store', 'Text', 'Base', 'DateTime', 'Result'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(update/2).
	:- mode(update(+object_identifier, +nonvar), zero_or_one_or_error).
	:- info(update/2, [
		comment is 'Parses and executes a SPARQL update request given as text or a list of lines against an RDF store.',
		argnames is ['Store', 'Text'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A non-silent CREATE targets an existing graph' - permission_error(create, rdf_graph, 'Graph'),
			'A non-silent operation requires a graph that does not exist' - existence_error(rdf_graph, 'Graph'),
			'A non-silent LOAD has no transport for the source' - existence_error(sparql_load_transport, 'Source'),
			'A non-silent LOAD fails to retrieve the source' - domain_error(sparql_load_source, 'Source'),
			'The transaction commit and restoration both fail' - rdf_store_rollback_error('CommitError', 'RollbackError')
		]
	]).

	:- public(update_at/3).
	:- mode(update_at(+object_identifier, +nonvar, +compound), zero_or_one_or_error).
	:- info(update_at/3, [
		comment is 'Parses and executes an update request using the supplied current dateTime for every NOW() call.',
		argnames is ['Store', 'Text', 'DateTime'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A non-silent CREATE targets an existing graph' - permission_error(create, rdf_graph, 'Graph'),
			'A non-silent operation requires a graph that does not exist' - existence_error(rdf_graph, 'Graph'),
			'A non-silent LOAD has no transport for the source' - existence_error(sparql_load_transport, 'Source'),
			'A non-silent LOAD fails to retrieve the source' - domain_error(sparql_load_source, 'Source'),
			'The transaction commit and restoration both fail' - rdf_store_rollback_error('CommitError', 'RollbackError')
		]
	]).

	:- public(evaluate/3).
	:- mode(evaluate(+object_identifier, +compound, -compound), zero_or_one_or_error).
	:- info(evaluate/3, [
		comment is 'Evaluates a query form and algebra term against an RDF store.',
		argnames is ['Store', 'Query', 'Result'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation')
		]
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2
	]).

	query(Store, Text, Result) :-
		sparql_parser(_Representation_)::parse(Text, Query),
		query_result(Query, Store, Result).
	query(Store, Text, Base, Result) :-
		sparql_parser(_Representation_)::parse(Text, Base, Query),
		query_result(Query, Store, Result).

	query_at(Store, Text, DateTime, Result) :-
		sparql_parser(_Representation_)::parse(Text, Query),
		sparql_algebra(_Representation_)::with_current_datetime(Query, DateTime, Prepared),
		query_result(Prepared, Store, Result).
	query_at(Store, Text, Base, DateTime, Result) :-
		sparql_parser(_Representation_)::parse(Text, Base, Query),
		sparql_algebra(_Representation_)::with_current_datetime(Query, DateTime, Prepared),
		query_result(Prepared, Store, Result).

	update(Store, Text) :-
		sparql_update(_Representation_)::execute(Store, Text).
	update_at(Store, Text, DateTime) :-
		sparql_update(_Representation_)::execute_at(Store, Text, DateTime).

	evaluate(Store, Query, Result) :-
		query_result(Query, Store, Result).

	query_result(Query, Store, Result) :-
		(	current_logtalk_flag(threads, supported),
			conforms_to_protocol(Store, rdf_store_atomic_protocol) ->
			Store::snapshot(Quads, Graphs),
			create_object(View, [imports(rdf_store_dynamic(_Representation_))], [], []),
			(	catch(
				(	View::add_all(Quads),
					snapshot_graphs(Graphs, View),
					query_result_(Query, View, Result)
				),
				Error,
				(abolish_object(View), throw(Error))
			) ->
				abolish_object(View)
			;	abolish_object(View),
				fail
			)
		;	query_result_(Query, Store, Result)
		).

	snapshot_graphs([], _).
	snapshot_graphs([Graph| Graphs], Store) :-
		Store::add_graph(Graph),
		snapshot_graphs(Graphs, Store).

	query_result_(dataset(Defaults, Named, Query), Store, Result) :-
		sparql_datasets::view(Store, Defaults, Named, View),
		query_result_(Query, View, Result).
	query_result_(select(Algebra), Store, select(Solutions)) :-
		sparql_algebra(_Representation_)::evaluate(Store, Algebra, Solutions).
	query_result_(ask(Algebra), Store, ask(Boolean)) :-
		sparql_algebra(_Representation_)::evaluate(Store, Algebra, Solutions),
		(	Solutions == [] ->
			Boolean = false
		;	Boolean = true
		).
	query_result_(construct(Templates, Algebra), Store, construct(Triples)) :-
		sparql_algebra(_Representation_)::evaluate(Store, Algebra, Solutions),
		::template_blank_labels(Templates, Labels),
		Store::bnodes(Used),
		construct_solutions(Solutions, Templates, Labels, Used, 0, Unsorted),
		sort(Unsorted, Triples).
	query_result_(describe(Targets, Algebra), Store, describe(Triples)) :-
		sparql_algebra(_Representation_)::evaluate(Store, Algebra, Solutions),
		findall(
			Triple,
			(	describe_resource(Targets, Solutions, Resource),
				Store::match(t(Resource, Predicate, Object)),
				Triple = t(Resource, Predicate, Object)
			),
			Unsorted
		),
		sort(Unsorted, Triples).

	describe_resource(targets(Targets), _, Resource) :-
		member(Resource, Targets),
		Resource = iri(_).
	describe_resource(targets(Targets), Solutions, Resource) :-
		member(var(Name), Targets),
		member(Solution, Solutions),
		memberchk(Name-Resource, Solution),
		resource(Resource).
	describe_resource(all, Solutions, Resource) :-
		member(Solution, Solutions),
		member(Name-Resource, Solution),
		atom(Name),
		resource(Resource).

	resource(iri(_)).
	resource(bnode(_)).

	construct_solutions([], _, _, _, _, []).
	construct_solutions([Solution| Solutions], Templates, Labels, Used0, Index0, Triples) :-
		::fresh_blank_bindings(Labels, Used0, Used, Index0, Index, Bindings),
		findall(
			Triple,
			(	member(Template, Templates),
				instantiate_triple(Template, Solution, Bindings, Triple),
				rdf(_Representation_)::well_formed_triple(Triple)
			),
			Current
		),
		construct_solutions(Solutions, Templates, Labels, Used, Index, Remaining),
		append(Current, Remaining, Triples).

	instantiate_triple(t(Subject, Predicate, Object), Solution, Bindings, t(ActualSubject, ActualPredicate, ActualObject)) :-
		instantiate_term(Subject, Solution, Bindings, ActualSubject),
		instantiate_term(Predicate, Solution, Bindings, ActualPredicate),
		instantiate_term(Object, Solution, Bindings, ActualObject).

	instantiate_term(var(Name), Solution, _, Value) :-
		!,
		memberchk(Name-Value, Solution).
	instantiate_term(blank(Label), _, Bindings, Value) :-
		!,
		memberchk(Label-Value, Bindings).
	instantiate_term(triple_term(Subject, Predicate, Object), Solution, Bindings, Triple) :-
		!,
		instantiate_term(Subject, Solution, Bindings, ActualSubject),
		instantiate_term(Predicate, Solution, Bindings, ActualPredicate),
		instantiate_term(Object, Solution, Bindings, ActualObject),
		Triple = triple_term(ActualSubject, ActualPredicate, ActualObject),
		rdf(_Representation_)::is_triple_term(Triple).
	instantiate_term(Term, _, _, Term).

:- end_object.


:- object(sparql,
	extends(sparql(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL query and update interface accepting an atom or a list of atoms.'
	]).

:- end_object.
