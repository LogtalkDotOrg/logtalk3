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


:- category(rdf_store_common(_Representation_),
	implements((rdf_store_protocol, rdf_store_atomic_protocol, rdf_store_backend_protocol, rdf_handler_protocol))).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		parameters is [
			'Representation' - 'Literal lexical form representation.'
		],
		comment is 'Storage independent code of the mutable RDF stores: implements the ``rdf_store_protocol``, ``rdf_store_atomic_protocol``, and ``rdf_handler_protocol`` protocols on top of the primitives of the ``rdf_store_backend_protocol`` protocol. This category is abstract: stores import a storage category that extends it and defines the primitives (e.g., ``rdf_store_dynamic``).',
		remarks is [
			'Validation' - 'The statements are checked here (using the ``rdf`` library) before being passed to the storage, which only receives ground and well-formed quads. Duplicated quads are discarded, and the named graph of a quad added to the store is created if necessary.',
			'Synchronization' - 'Store updates and deterministic snapshot reads share a mutex. On threaded backends, the match predicate enumerates a snapshot collected under the same mutex; on single-threaded backends, it enumerates the storage directly. Synchronized predicates only call unsynchronized helpers.',
			'Handler interface' - 'The ``rdf_handler_protocol`` predicates allow the parsers to stream the statements of a document into the store. Blank nodes in different documents are different blank nodes even if they have the same label: the blank nodes of a document whose label is already in use in the store are renamed by appending an underscore and a number to the label (as in the ``rdf_graph`` and ``rdf_dataset`` ``merge/3`` predicates). The statements are added when found and are not removed when a syntax error is found. One document at a time can be loaded into a store. The ``version/1``, ``base/1``, and ``prefix/2`` events are ignored.'
		],
		see_also is [
			rdf_store_protocol, rdf_store_atomic_protocol, rdf_store_backend_protocol, rdf_store_dynamic,
			rdf_handler_protocol, rdf
		]
	]).

	:- uses(list, [
		append/3, length/2, member/2
	]).

	:- uses(rdf(_Representation_), [
		is_bnode/1, is_iri/1, rdf_version/2 as term_rdf_version/2, well_formed_quad/1, well_formed_triple/1
	]).

	:- uses(rdf_facts(_Representation_), [
		facts_to_statements/3, statements_to_facts/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	% add_facts/2 must only call unsynchronized predicates
	:- synchronized([
		add/1, add_all/1, remove/1, remove_all/1, remove_matching/1, add_graph/1, remove_graph/1, clear/0,
		add_facts/2, begin/0, statement/1, graph/1, end/0, apply_changes/2, snapshot/2, transaction/1,
		contains/1, match_snapshot/2, quads/1, triples/2, graph_names/1, has_graph/1, size/1, size/2,
		subjects/1, predicates/1, objects/1, bnodes/1, rdf_version/1
	]).

	:- private(match_snapshot/2).
	:- mode(match_snapshot(+compound, -list(compound)), one_or_error).
	:- info(match_snapshot/2, [
		comment is 'Collects matching quads while excluding concurrent store updates.',
		argnames is ['Pattern', 'Quads']
	]).

	:- private(match_snapshot_quad/2).
	:- mode(match_snapshot_quad(+list(compound), ?compound), zero_or_more).
	:- info(match_snapshot_quad/2, [
		comment is 'Enumerates the quads collected by a snapshot.',
		argnames is ['Quads', 'Quad']
	]).

	% blank node labels found in the document being loaded and the labels
	% that they are mapped to (see the handler predicates)
	:- private(bnode_map_/2).
	:- dynamic(bnode_map_/2).
	:- mode(bnode_map_(?atom, ?atom), zero_or_more).
	:- info(bnode_map_/2, [
		comment is 'Blank node labels found in the document being loaded and the labels that they are mapped to.',
		argnames is ['DocumentLabel', 'StoreLabel']
	]).

	:- private(bnode_image_/1).
	:- dynamic(bnode_image_/1).
	:- mode(bnode_image_(?atom), zero_or_more).
	:- info(bnode_image_/1, [
		comment is 'Blank node labels that the labels of the document being loaded are mapped to.',
		argnames is ['StoreLabel']
	]).

	:- uses(type, [
		check/3
	]).

	% updates

	add(Statement) :-
		statement_quad(Statement, Quad),
		insert_quad(Quad).

	add_all(Statements) :-
		context(Context),
		check(list, Statements, Context),
		statements_quads(Statements, Quads),
		insert_quads(Quads).

	apply_changes(Deletes, Inserts) :-
		context(Context),
		check(list, Deletes, Context),
		check(list, Inserts, Context),
		statements_quads(Deletes, DeleteQuads),
		statements_quads(Inserts, InsertQuads),
		findall(q(Subject, Predicate, Object, Graph), ::store_lookup(Subject, Predicate, Object, Graph), SavedQuads),
		findall(Name, ::store_graph(Name), SavedGraphs),
		catch(
			(	delete_quads(DeleteQuads),
				insert_quads(InsertQuads) ->
				true
			;	throw(error(rdf_store_update_failed, Context))
			),
			Error,
			(	catch((restore_store(SavedQuads, SavedGraphs) -> true; throw(error(rdf_store_restore_failed, Context))), RollbackError,
					throw(error(rdf_store_rollback_error(Error, RollbackError), Context))),
				throw(Error)
			)
		).

	snapshot(Quads, Graphs) :-
		findall(q(Subject, Predicate, Object, Graph), ::store_lookup(Subject, Predicate, Object, Graph), UnsortedQuads),
		sort(UnsortedQuads, Quads),
		findall(Name, ::store_graph(Name), UnsortedGraphs),
		sort(UnsortedGraphs, Graphs).

	:- meta_predicate(transaction(1)).

	transaction(Closure) :-
		context(Context),
		findall(q(Subject, Predicate, Object, Graph), ::store_lookup(Subject, Predicate, Object, Graph), OriginalQuads),
		findall(Name, ::store_graph(Name), OriginalGraphs),
		create_object(Working, [imports(rdf_store_dynamic(_Representation_))], [], []),
		(	catch(
			(	Working::add_all(OriginalQuads),
				working_graphs(OriginalGraphs, Working),
				call(Closure, Working),
				Working::snapshot(UpdatedQuads, UpdatedGraphs)
			),
			Error,
			(abolish_object(Working), throw(Error))
		) ->
			abolish_object(Working),
			commit_working_store(OriginalQuads, OriginalGraphs, UpdatedQuads, UpdatedGraphs, Context)
		;	abolish_object(Working),
			fail
		).

	working_graphs([], _).
	working_graphs([Graph| Graphs], Store) :-
		Store::add_graph(Graph),
		working_graphs(Graphs, Store).

	commit_working_store(OriginalQuads, OriginalGraphs, UpdatedQuads, UpdatedGraphs, Context) :-
		sort(OriginalQuads, SortedQuads),
		sort(OriginalGraphs, SortedGraphs),
		sorted_difference(SortedQuads, UpdatedQuads, DeletedQuads),
		sorted_difference(UpdatedQuads, SortedQuads, InsertedQuads),
		sorted_difference(SortedGraphs, UpdatedGraphs, DeletedGraphs),
		sorted_difference(UpdatedGraphs, SortedGraphs, InsertedGraphs),
		(	DeletedQuads == [], InsertedQuads == [], DeletedGraphs == [], InsertedGraphs == [] ->
			true
		;	catch(
				(	delete_quads(DeletedQuads),
					delete_graphs(DeletedGraphs),
					restore_graphs(InsertedGraphs),
					insert_quads(InsertedQuads) ->
					true
				;	throw(error(rdf_store_update_failed, Context))
				),
				Error,
				(	catch((restore_store(OriginalQuads, OriginalGraphs) -> true; throw(error(rdf_store_restore_failed, Context))), RollbackError,
						throw(error(rdf_store_rollback_error(Error, RollbackError), Context))),
					throw(Error)
				)
			)
		).

	sorted_difference([], _, []).
	sorted_difference([First| Rest], Other, Difference) :-
		(	Other = [OtherFirst| OtherRest] ->
			compare(Order, First, OtherFirst),
			sorted_difference_order(Order, First, Rest, OtherFirst, OtherRest, Difference)
		;	Difference = [First| Rest]
		).

	sorted_difference_order((<), First, Rest, OtherFirst, OtherRest, [First| Difference]) :-
		sorted_difference(Rest, [OtherFirst| OtherRest], Difference).
	sorted_difference_order((=), _, Rest, _, OtherRest, Difference) :-
		sorted_difference(Rest, OtherRest, Difference).
	sorted_difference_order((>), First, Rest, _, OtherRest, Difference) :-
		sorted_difference([First| Rest], OtherRest, Difference).

	delete_graphs([]).
	delete_graphs([Graph| Graphs]) :-
		::store_delete_graph(Graph),
		delete_graphs(Graphs).

	restore_store(Quads, Graphs) :-
		::store_clear,
		restore_graphs(Graphs),
		insert_quads(Quads).

	restore_graphs([]).
	restore_graphs([Graph| Graphs]) :-
		::store_insert_graph(Graph),
		restore_graphs(Graphs).

	remove(Statement) :-
		(	ground(Statement),
			lenient_quad(Statement, Quad) ->
			delete_quad(Quad)
		;	true
		).

	remove_all(Statements) :-
		context(Context),
		check(list, Statements, Context),
		remove_all_(Statements).

	remove_all_([]).
	remove_all_([Statement| Statements]) :-
		(	ground(Statement),
			lenient_quad(Statement, Quad) ->
			delete_quad(Quad)
		;	true
		),
		remove_all_(Statements).

	remove_matching(Pattern) :-
		pattern_quad(Pattern, q(Subject, Predicate, Object, Graph)),
		findall(q(Subject, Predicate, Object, Graph), ::store_lookup(Subject, Predicate, Object, Graph), Quads),
		delete_quads(Quads).

	add_graph(Graph) :-
		graph_name(Graph),
		ensure_graph(Graph).

	remove_graph(Graph) :-
		(	var(Graph) ->
			instantiation_error
		;	findall(q(Subject, Predicate, Object, Graph), ::store_lookup(Subject, Predicate, Object, Graph), Quads),
			delete_quads(Quads),
			(	::store_graph(Graph) ->
				::store_delete_graph(Graph)
			;	true
			)
		).

	clear :-
		::store_clear.

	% queries

	contains(Statement) :-
		ground(Statement),
		lenient_quad(Statement, q(Subject, Predicate, Object, Graph)),
		::store_lookup(Subject, Predicate, Object, Graph),
		!.

	match(Pattern) :-
		(	current_logtalk_flag(threads, supported) ->
			match_snapshot(Pattern, Quads),
			pattern_quad(Pattern, Quad),
			match_snapshot_quad(Quads, Quad)
		;	pattern_quad(Pattern, q(Subject, Predicate, Object, Graph)),
			::store_lookup(Subject, Predicate, Object, Graph)
		).

	match_snapshot_quad([First| Rest], Quad) :-
		(	Rest == [] ->
			Quad = First
		;	(	Quad = First
			;	match_snapshot_quad(Rest, Quad)
			)
		).

	match_snapshot(Pattern, Quads) :-
		pattern_quad(Pattern, q(Subject, Predicate, Object, Graph)),
		findall(q(Subject, Predicate, Object, Graph), ::store_lookup(Subject, Predicate, Object, Graph), Quads).

	quads(Quads) :-
		findall(q(Subject, Predicate, Object, Graph), ::store_lookup(Subject, Predicate, Object, Graph), Quads0),
		sort(Quads0, Quads).

	triples(Graph, Triples) :-
		(	var(Graph) ->
			instantiation_error
		;	findall(t(Subject, Predicate, Object), ::store_lookup(Subject, Predicate, Object, Graph), Triples0),
			sort(Triples0, Triples)
		).

	graph_names(Graphs) :-
		findall(Graph, ::store_graph(Graph), Graphs0),
		sort(Graphs0, Graphs).

	has_graph(Graph) :-
		(	var(Graph) ->
			instantiation_error
		;	Graph == default ->
			true
		;	::store_graph(Graph)
		).

	size(Size) :-
		::store_count(Size).

	size(Graph, Size) :-
		(	var(Graph) ->
			instantiation_error
		;	findall(x, ::store_lookup(_, _, _, Graph), Xs),
			length(Xs, Size)
		).

	subjects(Subjects) :-
		findall(Subject, ::store_lookup(Subject, _, _, _), Subjects0),
		sort(Subjects0, Subjects).

	predicates(Predicates) :-
		findall(Predicate, ::store_lookup(_, Predicate, _, _), Predicates0),
		sort(Predicates0, Predicates).

	objects(Objects) :-
		findall(Object, ::store_lookup(_, _, Object, _), Objects0),
		sort(Objects0, Objects).

	bnodes(BNodes) :-
		findall(
			BNode,
			(	(	::store_lookup(Subject, _, Object, Graph),
					member(Term, [Subject, Object, Graph])
				;	::store_graph(Term)
				),
				term_bnode(Term, BNode)
			),
			BNodes0
		),
		sort(BNodes0, BNodes).

	rdf_version(Version) :-
		(	::store_lookup(Subject, Predicate, Object, _),
			term_rdf_version(t(Subject, Predicate, Object), '1.2') ->
			Version = '1.2'
		;	Version = '1.1'
		).

	as_facts(Facts) :-
		as_facts(Facts, []).

	as_facts(Facts, UserOptions) :-
		facts_options(UserOptions, Options),
		snapshot(Quads, Names),
		graph_markers(Names, Markers),
		append(Markers, Quads, Statements),
		statements_to_facts(Statements, Facts, Options).

	add_facts(Facts) :-
		add_facts(Facts, []).

	% the facts are converted and checked before any statement is added
	add_facts(Facts, UserOptions) :-
		facts_options(UserOptions, Options),
		facts_to_statements(Facts, Statements, Options),
		insert_statements(Statements).

	% facts are quads by default (the first occurrence of an option is used)
	facts_options(UserOptions, Options) :-
		context(Context),
		check(list, UserOptions, Context),
		append(UserOptions, [shape(quad)], Options).

	graph_markers([], []).
	graph_markers([Name| Names], [graph(Name)| Markers]) :-
		graph_markers(Names, Markers).

	insert_statements([]).
	insert_statements([Statement| Statements]) :-
		(	Statement = graph(Name) ->
			ensure_graph(Name)
		;	Statement = t(Subject, Predicate, Object) ->
			insert_quad(q(Subject, Predicate, Object, default))
		;	insert_quad(Statement)
		),
		insert_statements(Statements).

	% handler events

	begin :-
		clear_document_state.

	statement(Statement) :-
		statement_quad(Statement, q(Subject0, Predicate, Object0, Graph0)),
		rename_term(Subject0, Subject),
		rename_term(Object0, Object),
		rename_term(Graph0, Graph),
		insert_quad(q(Subject, Predicate, Object, Graph)).

	graph(Graph0) :-
		graph_name(Graph0),
		rename_term(Graph0, Graph),
		ensure_graph(Graph).

	version(_).

	base(_).

	prefix(_, _).

	end :-
		clear_document_state.

	% statement checking

	% accepts triples and quads in the same way as the rdf library
	statement_quad(Statement, Quad) :-
		(	ground(Statement) ->
			true
		;	instantiation_error
		),
		(	Statement = t(Subject, Predicate, Object) ->
			(	well_formed_triple(Statement) ->
				Quad = q(Subject, Predicate, Object, default)
			;	domain_error(rdf_triple, Statement)
			)
		;	Statement = q(_, _, _, _) ->
			(	well_formed_quad(Statement) ->
				Quad = Statement
			;	domain_error(rdf_quad, Statement)
			)
		;	domain_error(rdf_statement, Statement)
		).

	statements_quads([], []).
	statements_quads([Statement| Statements], [Quad| Quads]) :-
		statement_quad(Statement, Quad),
		statements_quads(Statements, Quads).

	% fails instead of throwing an error for ground terms that cannot be in the store
	lenient_quad(Statement, Quad) :-
		(	Statement = t(Subject, Predicate, Object) ->
			Quad = q(Subject, Predicate, Object, default)
		;	Statement = q(_, _, _, _),
			Quad = Statement
		).

	pattern_quad(Pattern, Quad) :-
		(	var(Pattern) ->
			instantiation_error
		;	Pattern = t(Subject, Predicate, Object) ->
			Quad = q(Subject, Predicate, Object, default)
		;	Pattern = q(_, _, _, _) ->
			Quad = Pattern
		;	compound(Pattern) ->
			domain_error(rdf_statement, Pattern)
		;	type_error(compound, Pattern)
		).

	graph_name(Graph) :-
		(	var(Graph) ->
			instantiation_error
		;	(	is_iri(Graph)
			;	is_bnode(Graph)
			) ->
			true
		;	domain_error(rdf_graph_name, Graph)
		).

	% updates calling the storage primitives; the quads are known to be ground and well-formed

	insert_quads([]).
	insert_quads([Quad| Quads]) :-
		insert_quad(Quad),
		insert_quads(Quads).

	insert_quad(q(Subject, Predicate, Object, Graph)) :-
		(	::store_lookup(Subject, Predicate, Object, Graph) ->
			true
		;	ensure_graph(Graph),
			::store_insert(Subject, Predicate, Object, Graph)
		).

	delete_quads([]).
	delete_quads([Quad| Quads]) :-
		delete_quad(Quad),
		delete_quads(Quads).

	delete_quad(q(Subject, Predicate, Object, Graph)) :-
		(	::store_lookup(Subject, Predicate, Object, Graph) ->
			::store_delete(Subject, Predicate, Object, Graph)
		;	true
		).

	ensure_graph(Graph) :-
		(	Graph == default ->
			true
		;	::store_graph(Graph) ->
			true
		;	::store_insert_graph(Graph)
		).

	% blank nodes

	term_bnode(bnode(Label), bnode(Label)).
	term_bnode(triple_term(Subject, _, _), BNode) :-
		term_bnode(Subject, BNode).
	term_bnode(triple_term(_, _, Object), BNode) :-
		term_bnode(Object, BNode).

	clear_document_state :-
		::retractall(bnode_map_(_, _)),
		::retractall(bnode_image_(_)).

	rename_term(Term, Renamed) :-
		(	Term = bnode(Label0) ->
			document_label(Label0, Label),
			Renamed = bnode(Label)
		;	Term = triple_term(Subject0, Predicate, Object0) ->
			rename_term(Subject0, Subject),
			rename_term(Object0, Object),
			Renamed = triple_term(Subject, Predicate, Object)
		;	Renamed = Term
		).

	document_label(Label0, Label) :-
		(	::bnode_map_(Label0, Label1) ->
			Label = Label1
		;	(	label_taken(Label0) ->
				fresh_label(Label0, 1, Label)
			;	Label = Label0
			),
			::assertz(bnode_map_(Label0, Label)),
			::assertz(bnode_image_(Label))
		).

	% fresh labels are the original labels followed by an underscore and a number
	fresh_label(Label0, N, Label) :-
		atomic_list_concat([Label0, '_', N], Candidate),
		(	label_taken(Candidate) ->
			N1 is N + 1,
			fresh_label(Label0, N1, Label)
		;	Label = Candidate
		).

	label_taken(Label) :-
		(	::bnode_image_(Label) ->
			true
		;	::store_bnode_in_use(Label)
		).

:- end_category.


:- category(rdf_store_common,
	extends(rdf_store_common(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Mutable RDF store operations using atom lexical forms.'
	]).

:- end_category.
