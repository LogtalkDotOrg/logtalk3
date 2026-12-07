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


:- protocol(rdf_store_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Mutable RDF store protocol. A store holds a set of quads ``q(Subject, Predicate, Object, Graph)`` where the graph is ``default`` for the default graph or an IRI or blank node term naming a graph (see the ``rdf_term_protocol`` protocol). A triple ``t(Subject, Predicate, Object)`` is accepted wherever a statement is expected and denotes the quad in the default graph. A store is an object, and its state is kept in the object predicates: there is no store term to thread, unlike in the ``rdf_graph_protocol`` and ``rdf_dataset_protocol`` protocols. Named graphs are first-class: a named graph can be empty and remains in the store when its last quad is removed (see the ``add_graph/1`` and ``remove_graph/1`` predicates).',
		remarks is [
			'Update view' - 'The logical update view is assumed: the solutions of a call to the ``match/1`` predicate are not affected by updates made after the call started, which allows removing the statements being enumerated.',
			'Concurrency' - 'The predicates that update the store are synchronized (they share a single mutex). The query predicates are not synchronized.'
		],
		see_also is [rdf_term_protocol, rdf_graph_protocol, rdf_dataset_protocol, rdf_handler_protocol]
	]).

	:- public(add/1).
	:- mode(add(+compound), one_or_error).
	:- info(add/1, [
		comment is 'Adds a triple (to the default graph) or a quad to the store, creating the named graph if necessary. Succeeds if the statement is already in the store. Blank nodes are not renamed: the same label denotes the same blank node.',
		argnames is ['Statement'],
		exceptions is [
			'``Statement`` is not a ground term' - instantiation_error,
			'``Statement`` is a ground ``t/3`` term but not a well-formed triple' - domain_error(rdf_triple, 'Statement'),
			'``Statement`` is a ground ``q/4`` term but not a well-formed quad' - domain_error(rdf_quad, 'Statement'),
			'``Statement`` is a ground term but not a ``t/3`` or ``q/4`` term' - domain_error(rdf_statement, 'Statement')
		]
	]).

	:- public(add_all/1).
	:- mode(add_all(+list(compound)), one_or_error).
	:- info(add_all/1, [
		comment is 'Adds a list of triples and quads to the store. The list is checked before any statement is added: the store is unchanged if an exception is thrown.',
		argnames is ['Statements'],
		exceptions is [
			'``Statements`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of the ``Statements`` list is a ground ``t/3`` term but not a well-formed triple' - domain_error(rdf_triple, 'Statement'),
			'An element ``Statement`` of the ``Statements`` list is a ground ``q/4`` term but not a well-formed quad' - domain_error(rdf_quad, 'Statement'),
			'An element ``Statement`` of the ``Statements`` list is a ground term but not a ``t/3`` or ``q/4`` term' - domain_error(rdf_statement, 'Statement')
		]
	]).

	:- public(remove/1).
	:- mode(remove(+compound), one).
	:- info(remove/1, [
		comment is 'Removes a triple (from the default graph) or a quad from the store. Succeeds if the statement is not in the store. The named graph of a removed quad remains in the store even if it becomes empty.',
		argnames is ['Statement']
	]).

	:- public(remove_all/1).
	:- mode(remove_all(+list(compound)), one_or_error).
	:- info(remove_all/1, [
		comment is 'Removes a list of triples and quads from the store. Statements that are not in the store are ignored.',
		argnames is ['Statements'],
		exceptions is [
			'``Statements`` is a partial list' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements')
		]
	]).

	:- public(remove_matching/1).
	:- mode(remove_matching(+compound), one_or_error).
	:- info(remove_matching/1, [
		comment is 'Removes all the statements that unify with a triple or quad pattern where any position can be unbound. The patterns follow the ``match/1`` predicate. The removal is atomic.',
		argnames is ['Pattern'],
		exceptions is [
			'``Pattern`` is a variable' - instantiation_error,
			'``Pattern`` is neither a variable nor a compound term' - type_error(compound, 'Pattern'),
			'``Pattern`` is a compound term but not a ``t/3`` or ``q/4`` term' - domain_error(rdf_statement, 'Pattern')
		]
	]).

	:- public(add_graph/1).
	:- mode(add_graph(+nonvar), one_or_error).
	:- info(add_graph/1, [
		comment is 'Adds a named graph, possibly empty, to the store. Succeeds if the store already has a graph with that name.',
		argnames is ['GraphName'],
		exceptions is [
			'``GraphName`` is a variable' - instantiation_error,
			'``GraphName`` is not an IRI or blank node term (``default`` is not a valid name for a named graph)' - domain_error(rdf_graph_name, 'GraphName')
		]
	]).

	:- public(remove_graph/1).
	:- mode(remove_graph(+nonvar), one_or_error).
	:- info(remove_graph/1, [
		comment is 'Removes a named graph and all its quads from the store. For the default graph, removes all its quads (the default graph is always present).',
		argnames is ['GraphName'],
		exceptions is [
			'``GraphName`` is a variable' - instantiation_error
		]
	]).

	:- public(clear/0).
	:- mode(clear, one).
	:- info(clear/0, [
		comment is 'Removes all the quads and all the named graphs from the store.'
	]).

	:- public(contains/1).
	:- mode(contains(+compound), zero_or_one).
	:- info(contains/1, [
		comment is 'True iff the (ground) triple or quad is in the store.',
		argnames is ['Statement']
	]).

	:- public(match/1).
	:- mode(match(?compound), zero_or_more_or_error).
	:- info(match/1, [
		comment is 'Enumerates, by backtracking, the statements in the store that unify with a triple or quad pattern where any position can be unbound. A ``t/3`` pattern only matches the default graph. For a ``q/4`` pattern, an unbound graph position ranges over the default graph (``default``) and all the named graphs. Statements are enumerated in an unspecified order.',
		argnames is ['Pattern'],
		exceptions is [
			'``Pattern`` is a variable' - instantiation_error,
			'``Pattern`` is neither a variable nor a compound term' - type_error(compound, 'Pattern'),
			'``Pattern`` is a compound term but not a ``t/3`` or ``q/4`` term' - domain_error(rdf_statement, 'Pattern')
		]
	]).

	:- public(quads/1).
	:- mode(quads(-list(compound)), one).
	:- info(quads/1, [
		comment is 'Returns the list of all quads in the store sorted by the standard order of terms.',
		argnames is ['Quads']
	]).

	:- public(triples/2).
	:- mode(triples(+nonvar, -list(compound)), one).
	:- info(triples/2, [
		comment is 'Returns the sorted list of triples of a graph (``default`` or a graph name). The list is empty when the graph is not in the store.',
		argnames is ['GraphName', 'Triples']
	]).

	:- public(graph_names/1).
	:- mode(graph_names(-list(compound)), one).
	:- info(graph_names/1, [
		comment is 'Returns the sorted list of the names of the named graphs in the store, including the empty named graphs (the default graph is not included).',
		argnames is ['GraphNames']
	]).

	:- public(has_graph/1).
	:- mode(has_graph(+nonvar), zero_or_one).
	:- info(has_graph/1, [
		comment is 'True iff the store has a named graph with the given name, even if the graph is empty. The default graph is always present: the predicate is also true for ``default``.',
		argnames is ['GraphName']
	]).

	:- public(size/1).
	:- mode(size(-integer), one).
	:- info(size/1, [
		comment is 'Returns the total number of quads in the store.',
		argnames is ['Size']
	]).

	:- public(size/2).
	:- mode(size(+nonvar, -integer), one).
	:- info(size/2, [
		comment is 'Returns the number of quads in a graph (``default`` or a graph name). The size is zero when the graph is not in the store.',
		argnames is ['GraphName', 'Size']
	]).

	:- public(subjects/1).
	:- mode(subjects(-list(compound)), one).
	:- info(subjects/1, [
		comment is 'Returns the sorted list of distinct subjects of the quads in the store.',
		argnames is ['Subjects']
	]).

	:- public(predicates/1).
	:- mode(predicates(-list(compound)), one).
	:- info(predicates/1, [
		comment is 'Returns the sorted list of distinct predicates of the quads in the store.',
		argnames is ['Predicates']
	]).

	:- public(objects/1).
	:- mode(objects(-list(compound)), one).
	:- info(objects/1, [
		comment is 'Returns the sorted list of distinct objects of the quads in the store.',
		argnames is ['Objects']
	]).

	:- public(bnodes/1).
	:- mode(bnodes(-list(compound)), one).
	:- info(bnodes/1, [
		comment is 'Returns the sorted list of distinct blank nodes occurring in the quads in the store (including in triple terms and as graph names) and as names of empty named graphs.',
		argnames is ['BNodes']
	]).

	:- public(rdf_version/1).
	:- mode(rdf_version(-atom), one).
	:- info(rdf_version/1, [
		comment is 'Returns the minimum RDF version (``''1.1''`` or ``''1.2''``) required by the quads in the store. The result is ``''1.2''`` iff the store contains a triple term or a directional language-tagged string.',
		argnames is ['Version']
	]).

	:- public(as_facts/1).
	:- mode(as_facts(-list(compound)), one).
	:- info(as_facts/1, [
		comment is 'Converts the store to a sorted list of facts using the default options. Same as calling ``as_facts/2`` with an empty list of options.',
		argnames is ['Facts']
	]).

	:- public(as_facts/2).
	:- mode(as_facts(-list(compound), ++list(compound)), one_or_error).
	:- info(as_facts/2, [
		comment is 'Converts the store to a sorted list of facts using the given options (see the ``rdf_facts_protocol`` protocol). By default, the facts are ``quad(Subject, Predicate, Object, Graph)`` facts for all the graphs. With the ``shape(triple)`` option, the facts are the triples of the graph selected by the ``graph(Graph)`` option (the default graph by default). With the ``graph_facts(true)`` option, ``graph(Name)`` facts are also generated for all the named graphs, including the empty ones. The facts are not asserted.',
		argnames is ['Facts', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'A term cannot be read back from its flat representation (see the ``rdf_facts_protocol`` protocol)' - domain_error(rdf_flat_term, 'Term')
		]
	]).

	:- public(add_facts/1).
	:- mode(add_facts(+list(compound)), one_or_error).
	:- info(add_facts/1, [
		comment is 'Adds a list of facts to the store using the default options. Same as calling ``add_facts/2`` with an empty list of options.',
		argnames is ['Facts'],
		exceptions is [
			'``Facts`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Facts`` is neither a partial list nor a list' - type_error(list, 'Facts'),
			'An element ``Fact`` of the ``Facts`` list is not of the expected shape or does not result in a well-formed quad' - domain_error(rdf_fact, 'Fact')
		]
	]).

	:- public(add_facts/2).
	:- mode(add_facts(+list(compound), ++list(compound)), one_or_error).
	:- info(add_facts/2, [
		comment is 'Adds a list of facts to the store using the given options (see the ``rdf_facts_protocol`` protocol). By default, the facts are ``quad(Subject, Predicate, Object, Graph)`` facts. With the ``shape(triple)`` option, the triples are added to the graph selected by the ``graph(Graph)`` option (the default graph by default). With the ``graph_facts(true)`` option, ``graph(Name)`` facts add (possibly empty) named graphs. The facts are converted and checked before any statement is added: the store is unchanged if an exception is thrown. As with the ``add_all/1`` predicate, blank nodes are not renamed.',
		argnames is ['Facts', 'Options'],
		exceptions is [
			'``Facts`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Facts`` is neither a partial list nor a list' - type_error(list, 'Facts'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'An element ``Fact`` of the ``Facts`` list is not of the expected shape or does not result in a well-formed quad' - domain_error(rdf_fact, 'Fact'),
			'An atom ``Atom`` representing a term in a fact is not a valid term in the flat encoding' - domain_error(rdf_flat_term, 'Atom'),
			'The identifier ``Id`` of a triple term in a fact has no ``triple_term/4`` fact (reified triple terms)' - existence_error(rdf_triple_term, 'Id')
		]
	]).

:- end_protocol.
