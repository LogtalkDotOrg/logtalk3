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


:- object(sparql_update(_Representation_),
	imports(sparql_template_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL update operations over an RDF store.',
		parameters is ['Representation' - 'Representation of update text and RDF literal lexical forms.']
	]).

	:- public(execute/2).
	:- mode(execute(+object_identifier, +nonvar), zero_or_one_or_error).
	:- info(execute/2, [
		comment is 'Parses an update request given as text or a list of lines and executes its operations in order. Unsupported syntax fails before any operation is executed.',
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

	:- public(execute_at/3).
	:- mode(execute_at(+object_identifier, +nonvar, +compound), zero_or_one_or_error).
	:- info(execute_at/3, [
		comment is 'Executes an update request given as text or a list of lines using the supplied current dateTime for every NOW() call.',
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

	:- protected(load_source/2).
	:- mode(load_source(+atom, -list(compound)), one_or_error).
	:- info(load_source/2, [
		comment is 'Retrieves an RDF graph for a LOAD operation. The default implementation reports that no transport is available.',
		argnames is ['Source', 'Triples'],
		exceptions is [
			'No transport is available for the source' - existence_error(sparql_load_transport, 'Source')
		]
	]).

	:- protected(load_dataset_source/3).
	:- mode(load_dataset_source(+atom, -list(compound), -list(compound)), one_or_error).
	:- info(load_dataset_source/3, [
		comment is 'Retrieves an RDF dataset for a SPARQL 1.2 LOAD operation, returning statements and named graph identifiers.',
		argnames is ['Source', 'Statements', 'Graphs'],
		exceptions is [
			'No transport is available for the source' - existence_error(sparql_load_transport, 'Source')
		]
	]).

	:- protected(update_dataset/4).
	:- mode(update_dataset(+object_identifier, +list(compound), +list(compound), -object_identifier), zero_or_one_or_error).
	:- info(update_dataset/4, [
		comment is 'Constructs the dataset selected by USING clauses.',
		argnames is ['Store', 'DefaultGraphs', 'NamedGraphs', 'View']
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2
	]).

	execute(Store, Text) :-
		sparql_parser(_Representation_)::parse_update(Text, Operations),
		execute_request(Store, Operations).
	execute_at(Store, Text, DateTime) :-
		sparql_parser(_Representation_)::parse_update(Text, Operations),
		sparql_algebra(_Representation_)::with_current_datetime(Operations, DateTime, Prepared),
		execute_request(Store, Prepared).

	execute_request(Store, Operations) :-
		(	Operations == [] ->
			true
		;	conforms_to_protocol(Store, rdf_store_atomic_protocol) ->
			Store::transaction(execute_operations(Operations))
		;	execute_operations(Operations, Store)
		).

	execute_operations([], _).
	execute_operations([Operation| Operations], Store) :-
		execute_request_operation(Operation, Store),
		execute_operations(Operations, Store).

	execute_request_operation(Operation, Store) :-
		(	silent_operation(Operation, Strict) ->
			ignore(catch(execute_silent_operation(Store, Strict), Error, silent_operation_error(Error)))
		;	execute_operation(Operation, Store)
		).

	execute_silent_operation(Store, Operation) :-
		(	conforms_to_protocol(Store, rdf_store_atomic_protocol) ->
			Store::transaction(execute_operation(Operation))
		;	execute_operation(Operation, Store)
		).

	silent_operation(create(true, Graph), create(false, Graph)).
	silent_operation(clear(true, Target), clear(false, Target)).
	silent_operation(drop(true, Target), drop(false, Target)).
	silent_operation(transfer(Operation, true, Source, Destination), transfer(Operation, false, Source, Destination)).
	silent_operation(load(true, Source, Destination), load(false, Source, Destination)).
	silent_operation(load_12(true, Source, Destination), load_12(false, Source, Destination)).

	silent_operation_error(error(rdf_store_rollback_error(Error, RollbackError), Context)) :-
		throw(error(rdf_store_rollback_error(Error, RollbackError), Context)).
	silent_operation_error(_).

	execute_operation(create(Silent, Graph), Store) :-
		catch(create_graph(Store, Silent, Graph), Error, operation_failure(Silent, Error)).
	execute_operation(clear(Silent, Target), Store) :-
		catch(clear_target(Target, Store, Silent), Error, operation_failure(Silent, Error)).
	execute_operation(drop(Silent, Target), Store) :-
		catch(drop_target(Target, Store, Silent), Error, operation_failure(Silent, Error)).
	execute_operation(insert_data(Statements), Store) :-
		instantiate_templates(Store, Statements, [[]], Instantiated),
		apply_statement_changes(Store, [], Instantiated).
	execute_operation(delete_data(Statements), Store) :-
		apply_statement_changes(Store, Statements, []).
	execute_operation(transfer(Operation, Silent, Source, Destination), Store) :-
		catch(transfer(Store, Operation, Silent, Source, Destination), Error, operation_failure(Silent, Error)).
	execute_operation(load(Silent, iri(Source), Destination), Store) :-
		catch(load_graph(Store, Source, Destination), Error, operation_failure(Silent, Error)).
	execute_operation(load_12(Silent, iri(Source), default), Store) :-
		!,
		catch(load_dataset(Store, Source), Error, operation_failure(Silent, Error)).
	execute_operation(load_12(Silent, iri(Source), Destination), Store) :-
		catch(load_graph(Store, Source, Destination), Error, operation_failure(Silent, Error)).
	execute_operation(with(Graph, using(Defaults, Named, modify(Deletes, Inserts, Algebra))), Store) :-
		!,
		::update_dataset(Store, Defaults, Named, View),
		sparql_algebra(_Representation_)::evaluate(View, Algebra, Solutions),
		with_templates(Deletes, Graph, GraphDeletes),
		with_templates(Inserts, Graph, GraphInserts),
		apply_modification(Store, View, GraphDeletes, GraphInserts, Solutions).
	execute_operation(using(Defaults, Named, modify(Deletes, Inserts, Algebra)), Store) :-
		::update_dataset(Store, Defaults, Named, View),
		sparql_algebra(_Representation_)::evaluate(View, Algebra, Solutions),
		apply_modification(Store, View, Deletes, Inserts, Solutions).
	execute_operation(with(Graph, modify(Deletes, Inserts, Algebra)), Store) :-
		sparql_algebra(_Representation_)::evaluate(Store, Graph, Algebra, Solutions),
		with_templates(Deletes, Graph, GraphDeletes),
		with_templates(Inserts, Graph, GraphInserts),
		apply_modification(Store, Store, GraphDeletes, GraphInserts, Solutions).
	execute_operation(modify(Deletes, Inserts, Algebra), Store) :-
		sparql_algebra(_Representation_)::evaluate(Store, Algebra, Solutions),
		apply_modification(Store, Store, Deletes, Inserts, Solutions).

	create_graph(Store, Silent, Graph) :-
		(	Store::has_graph(Graph) ->
			graph_failure(Silent, permission_error(create, rdf_graph, Graph))
		;	Store::add_graph(Graph)
		).
	transfer(Store, Operation, Silent, Source, Destination) :-
		(	Store::has_graph(Source) ->
			transfer_graph(Store, Operation, Source, Destination)
		;	graph_failure(Silent, existence_error(rdf_graph, Source))
		).

	apply_modification(Store, BlankNodeStore, Deletes, Inserts, Solutions) :-
		instantiate_templates(BlankNodeStore, Deletes, Solutions, DeleteStatements),
		instantiate_templates(BlankNodeStore, Inserts, Solutions, InsertStatements),
		apply_statement_changes(Store, DeleteStatements, InsertStatements).

	% Transactional requests apply these changes to their isolated working store.
	apply_statement_changes(Store, DeleteStatements, InsertStatements) :-
		Store::remove_all(DeleteStatements),
		Store::add_all(InsertStatements).

	update_dataset(Store, Defaults, Named, View) :-
		sparql_datasets::view(Store, Defaults, Named, View).

	load_source(Source, _) :-
		existence_error(sparql_load_transport, Source).

	load_dataset_source(Source, Statements, []) :-
		::load_source(Source, Statements).

	operation_failure(true, _).
	operation_failure(false, Error) :-
		throw(Error).

	load_graph(Store, Source, Destination) :-
		(	::load_source(Source, Triples) ->
			true
		;	domain_error(sparql_load_source, Source)
		),
		load_templates(Triples, Destination, Templates),
		instantiate_templates(Store, Templates, [[]], Statements),
		(	Statements == [] ->
			ensure_load_destination(Destination, Store)
		;	apply_statement_changes(Store, [], Statements)
		).

	ensure_load_destination(default, _).
	ensure_load_destination(iri(IRI), Store) :-
		Store::add_graph(iri(IRI)).

	load_dataset(Store, Source) :-
		(	::load_dataset_source(Source, SourceStatements, SourceGraphs) ->
			true
		;	domain_error(sparql_load_source, Source)
		),
		dataset_load_templates(SourceStatements, Templates),
		dataset_load_graphs(SourceGraphs, GraphTemplates),
		::template_blank_labels(Templates, StatementLabels),
		findall(Label, member(blank(Label), GraphTemplates), GraphLabels),
		append(StatementLabels, GraphLabels, AllLabels),
		sort(AllLabels, Labels),
		Store::bnodes(Used),
		::fresh_blank_bindings(Labels, Used, _, 0, _, Bindings),
		findall(Statement, (
			member(Template, Templates),
			instantiate_dataset_statement(Template, Bindings, Statement)
		), Statements),
		findall(Graph, (
			member(GraphTemplate, GraphTemplates),
			instantiate_term(GraphTemplate, [], Bindings, Graph)
		), Graphs),
		Store::add_all(Statements),
		add_loaded_graphs(Graphs, Store).

	dataset_load_templates([], []).
	dataset_load_templates([Statement| Statements], [Template| Templates]) :-
		dataset_load_template(Statement, Template),
		dataset_load_templates(Statements, Templates).

	dataset_load_template(t(Subject, Predicate, Object), t(ActualSubject, Predicate, ActualObject)) :-
		load_term(Subject, ActualSubject),
		load_term(Object, ActualObject).
	dataset_load_template(q(Subject, Predicate, Object, Graph), Template) :-
		load_term(Subject, ActualSubject),
		load_term(Object, ActualObject),
		dataset_load_quad(Graph, ActualSubject, Predicate, ActualObject, Template).

	dataset_load_quad(default, Subject, Predicate, Object, t(Subject, Predicate, Object)).
	dataset_load_quad(iri(Graph), Subject, Predicate, Object, q(Subject, Predicate, Object, iri(Graph))).
	dataset_load_quad(bnode(Label), Subject, Predicate, Object, q(Subject, Predicate, Object, blank(Label))).

	dataset_load_graphs([], []).
	dataset_load_graphs([Graph| Graphs], [Template| Templates]) :-
		load_term(Graph, Template),
		dataset_load_graphs(Graphs, Templates).

	instantiate_dataset_statement(t(Subject, Predicate, Object), Bindings, t(ActualSubject, Predicate, ActualObject)) :-
		instantiate_term(Subject, [], Bindings, ActualSubject),
		instantiate_term(Object, [], Bindings, ActualObject),
		rdf(_Representation_)::well_formed_triple(t(ActualSubject, Predicate, ActualObject)).
	instantiate_dataset_statement(q(Subject, Predicate, Object, Graph), Bindings, q(ActualSubject, Predicate, ActualObject, ActualGraph)) :-
		instantiate_term(Subject, [], Bindings, ActualSubject),
		instantiate_term(Object, [], Bindings, ActualObject),
		instantiate_term(Graph, [], Bindings, ActualGraph),
		rdf(_Representation_)::well_formed_quad(q(ActualSubject, Predicate, ActualObject, ActualGraph)).

	add_loaded_graphs([], _).
	add_loaded_graphs([Graph| Graphs], Store) :-
		Store::add_graph(Graph),
		add_loaded_graphs(Graphs, Store).

	load_templates([], _, []).
	load_templates([t(Subject, Predicate, Object)| Triples], Destination, [Template| Templates]) :-
		load_term(Subject, ActualSubject),
		load_term(Object, ActualObject),
		(	Destination == default ->
			Template = t(ActualSubject, Predicate, ActualObject)
		;	Template = q(ActualSubject, Predicate, ActualObject, Destination)
		),
		load_templates(Triples, Destination, Templates).

	load_term(bnode(Label), blank(Label)) :-
		!.
	load_term(triple_term(Subject, Predicate, Object), triple_term(ActualSubject, Predicate, ActualObject)) :-
		!,
		load_term(Subject, ActualSubject),
		load_term(Object, ActualObject).
	load_term(Term, Term).

	with_templates([], _, []).
	with_templates([Template| Templates], Graph, [Actual| Rest]) :-
		with_template(Template, Graph, Actual),
		with_templates(Templates, Graph, Rest).

	with_template(t(Subject, Predicate, Object), Graph, q(Subject, Predicate, Object, Graph)).
	with_template(q(Subject, Predicate, Object, Name), _, q(Subject, Predicate, Object, Name)).

	transfer_graph(_, _, Source, Destination) :-
		Source == Destination,
		!.
	transfer_graph(Store, Operation, Source, Destination) :-
		Store::triples(Source, Triples),
		prepare_destination(Store, Operation, Destination),
		transfer_statements(Triples, Destination, Statements),
		Store::add_all(Statements),
		finish_transfer(Store, Operation, Source).

	prepare_destination(_, add, default) :-
		!.
	prepare_destination(Store, add, Destination) :-
		!,
		Store::add_graph(Destination).
	prepare_destination(Store, _, default) :-
		!,
		Store::remove_matching(t(_, _, _)).
	prepare_destination(Store, _, Destination) :-
		Store::add_graph(Destination),
		Store::remove_matching(q(_, _, _, Destination)).

	transfer_statements(Triples, default, Triples) :-
		!.
	transfer_statements([], _, []).
	transfer_statements([t(Subject, Predicate, Object)| Triples], Graph, [q(Subject, Predicate, Object, Graph)| Statements]) :-
		transfer_statements(Triples, Graph, Statements).

	finish_transfer(Store, move, Source) :-
		!,
		Store::remove_graph(Source).
	finish_transfer(_, _, _).

	instantiate_templates(Store, Templates, Solutions, Statements) :-
		::template_blank_labels(Templates, Labels),
		Store::bnodes(Used),
		instantiate_solutions(Solutions, Templates, Labels, Used, 0, Statements).

	instantiate_solutions([], _, _, _, _, []).
	instantiate_solutions([Solution| Solutions], Templates, Labels, Used0, Index0, Statements) :-
		::fresh_blank_bindings(Labels, Used0, Used, Index0, Index, Bindings),
		findall(
			Statement,
			(	member(Template, Templates),
				instantiate_statement(Template, Solution, Bindings, Statement)
			),
			Current
		),
		instantiate_solutions(Solutions, Templates, Labels, Used, Index, Remaining),
		append(Current, Remaining, Statements).

	instantiate_statement(t(Subject, Predicate, Object), Solution, Bindings, t(ActualSubject, ActualPredicate, ActualObject)) :-
		instantiate_term(Subject, Solution, Bindings, ActualSubject),
		instantiate_term(Predicate, Solution, Bindings, ActualPredicate),
		instantiate_term(Object, Solution, Bindings, ActualObject),
		rdf(_Representation_)::well_formed_triple(t(ActualSubject, ActualPredicate, ActualObject)).
	instantiate_statement(q(Subject, Predicate, Object, Graph), Solution, Bindings, q(ActualSubject, ActualPredicate, ActualObject, ActualGraph)) :-
		instantiate_term(Subject, Solution, Bindings, ActualSubject),
		instantiate_term(Predicate, Solution, Bindings, ActualPredicate),
		instantiate_term(Object, Solution, Bindings, ActualObject),
		instantiate_term(Graph, Solution, Bindings, ActualGraph),
		ActualGraph = iri(_),
		rdf(_Representation_)::well_formed_quad(q(ActualSubject, ActualPredicate, ActualObject, ActualGraph)).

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

	graph_failure(true, _).
	graph_failure(false, Error) :-
		context(Context),
		throw(error(Error, Context)).

	clear_target(default, Store, _) :-
		Store::remove_matching(t(_, _, _)).
	clear_target(named, Store, _) :-
		Store::graph_names(Graphs),
		clear_graphs(Graphs, Store).
	clear_target(all, Store, _) :-
		Store::remove_matching(q(_, _, _, _)).
	clear_target(graph(Graph), Store, Silent) :-
		(	Store::has_graph(Graph) ->
			Store::remove_matching(q(_, _, _, Graph))
		;	graph_failure(Silent, existence_error(rdf_graph, Graph))
		).

	clear_graphs([], _).
	clear_graphs([Graph| Graphs], Store) :-
		Store::remove_matching(q(_, _, _, Graph)),
		clear_graphs(Graphs, Store).

	drop_target(default, Store, _) :-
		Store::remove_graph(default).
	drop_target(named, Store, _) :-
		Store::graph_names(Graphs),
		drop_graphs(Graphs, Store).
	drop_target(all, Store, _) :-
		Store::clear.
	drop_target(graph(Graph), Store, Silent) :-
		(	Store::has_graph(Graph) ->
			Store::remove_graph(Graph)
		;	graph_failure(Silent, existence_error(rdf_graph, Graph))
		).

	drop_graphs([], _).
	drop_graphs([Graph| Graphs], Store) :-
		Store::remove_graph(Graph),
		drop_graphs(Graphs, Store).

:- end_object.


:- object(sparql_update,
	extends(sparql_update(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'SPARQL update operations using atoms.'
	]).

:- end_object.
