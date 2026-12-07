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


:- protocol(rdf_dataset_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Immutable RDF dataset protocol. A dataset is a default graph plus zero or more named graphs, whose names are IRI or blank node terms. Statements are quads ``q(Subject, Predicate, Object, Graph)`` where the graph is ``default`` for the default graph (see the ``rdf_term_protocol`` protocol). Dataset representations are opaque terms that must only be accessed using the protocol predicates. Predicates that update a dataset return a new dataset and follow the argument order of the ``rdf_graph_protocol`` protocol. Named graphs are first-class: a named graph can be empty (see the ``add_graph/3`` predicate) and remains in the dataset when its last triple is removed.',
		see_also is [rdf_term_protocol, rdf_graph_protocol]
	]).

	:- public(new/1).
	:- mode(new(--term), one).
	:- info(new/1, [
		comment is 'Creates a new empty dataset.',
		argnames is ['Dataset']
	]).

	:- public(new/2).
	:- mode(new(+list(compound), --term), one_or_error).
	:- info(new/2, [
		comment is 'Creates a new dataset from a list of quads. Duplicated quads are discarded.',
		argnames is ['Quads', 'Dataset'],
		exceptions is [
			'``Quads`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Quads`` is neither a partial list nor a list' - type_error(list, 'Quads'),
			'An element ``Quad`` of the ``Quads`` list is a ground term but not a well-formed quad' - domain_error(rdf_quad, 'Quad')
		]
	]).

	:- public(empty/1).
	:- mode(empty(+term), zero_or_one).
	:- info(empty/1, [
		comment is 'True iff the dataset has no quads.',
		argnames is ['Dataset']
	]).

	:- public(add/3).
	:- mode(add(+term, +compound, --term), one_or_error).
	:- info(add/3, [
		comment is 'Adds a quad to a dataset. Succeeds, returning the same dataset, if the quad is already in the dataset.',
		argnames is ['Dataset', 'Quad', 'NewDataset'],
		exceptions is [
			'``Quad`` is not a ground term' - instantiation_error,
			'``Quad`` is a ground term but not a well-formed quad' - domain_error(rdf_quad, 'Quad')
		]
	]).

	:- public(add_all/3).
	:- mode(add_all(+term, +list(compound), --term), one_or_error).
	:- info(add_all/3, [
		comment is 'Adds a list of quads to a dataset.',
		argnames is ['Dataset', 'Quads', 'NewDataset'],
		exceptions is [
			'``Quads`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Quads`` is neither a partial list nor a list' - type_error(list, 'Quads'),
			'An element ``Quad`` of the ``Quads`` list is a ground term but not a well-formed quad' - domain_error(rdf_quad, 'Quad')
		]
	]).

	:- public(remove/3).
	:- mode(remove(+term, +compound, --term), one).
	:- info(remove/3, [
		comment is 'Removes a quad from a dataset. Succeeds, returning the same dataset, if the quad is not in the dataset.',
		argnames is ['Dataset', 'Quad', 'NewDataset']
	]).

	:- public(remove_all/3).
	:- mode(remove_all(+term, +list(compound), --term), one).
	:- info(remove_all/3, [
		comment is 'Removes a list of quads from a dataset.',
		argnames is ['Dataset', 'Quads', 'NewDataset']
	]).

	:- public(add_graph/3).
	:- mode(add_graph(+term, +nonvar, --term), one_or_error).
	:- info(add_graph/3, [
		comment is 'Adds a named graph, possibly empty, to a dataset. The dataset is unchanged if it already has a graph with that name.',
		argnames is ['Dataset', 'GraphName', 'NewDataset'],
		exceptions is [
			'``GraphName`` is a variable' - instantiation_error,
			'``GraphName`` is not an IRI or blank node term (``default`` is not a valid name for a named graph)' - domain_error(rdf_graph_name, 'GraphName')
		]
	]).

	:- public(has_graph/2).
	:- mode(has_graph(+term, +nonvar), zero_or_one).
	:- info(has_graph/2, [
		comment is 'True iff the dataset has a named graph with the given name, even if the graph is empty. The default graph is always present: the predicate is also true for ``default``.',
		argnames is ['Dataset', 'GraphName']
	]).

	:- public(remove_graph/3).
	:- mode(remove_graph(+term, +nonvar, --term), one).
	:- info(remove_graph/3, [
		comment is 'Removes a named graph and all its quads from a dataset. For the default graph, removes all its quads (the default graph is always present).',
		argnames is ['Dataset', 'GraphName', 'NewDataset']
	]).

	:- public(contains/2).
	:- mode(contains(+term, +compound), zero_or_one).
	:- info(contains/2, [
		comment is 'True iff the (ground) quad is in the dataset.',
		argnames is ['Dataset', 'Quad']
	]).

	:- public(match/2).
	:- mode(match(+term, ?compound), zero_or_more).
	:- info(match/2, [
		comment is 'Enumerates, by backtracking, the quads in a dataset that unify with a quad pattern ``q(Subject, Predicate, Object, Graph)`` where any position can be unbound. An unbound graph position ranges over the default graph (``default``) and all the named graphs. Quads are enumerated in an unspecified order.',
		argnames is ['Dataset', 'Pattern']
	]).

	:- public(quads/2).
	:- mode(quads(+term, -list(compound)), one).
	:- info(quads/2, [
		comment is 'Returns the list of all quads in a dataset sorted by the standard order of terms.',
		argnames is ['Dataset', 'Quads']
	]).

	:- public(triples/3).
	:- mode(triples(+term, +nonvar, -list(compound)), one).
	:- info(triples/3, [
		comment is 'Returns the sorted list of triples of a graph of a dataset (``default`` or a graph name). The list is empty when the graph is not in the dataset.',
		argnames is ['Dataset', 'GraphName', 'Triples']
	]).

	:- public(graph_names/2).
	:- mode(graph_names(+term, -list(compound)), one).
	:- info(graph_names/2, [
		comment is 'Returns the sorted list of the names of the named graphs in a dataset, including the empty named graphs (the default graph is not included).',
		argnames is ['Dataset', 'GraphNames']
	]).

	:- public(size/2).
	:- mode(size(+term, -integer), one).
	:- info(size/2, [
		comment is 'Returns the total number of quads in a dataset.',
		argnames is ['Dataset', 'Size']
	]).

	:- public(rdf_version/2).
	:- mode(rdf_version(+term, -atom), one).
	:- info(rdf_version/2, [
		comment is 'Returns the minimum RDF version (``''1.1''`` or ``''1.2''``) required by a dataset. The result is ``''1.2''`` iff the dataset contains a triple term or a directional language-tagged string.',
		argnames is ['Dataset', 'Version']
	]).

	:- public(as_facts/2).
	:- mode(as_facts(+term, -list(compound)), one).
	:- info(as_facts/2, [
		comment is 'Converts a dataset to a sorted list of facts using the default options. Same as calling ``as_facts/3`` with an empty list of options.',
		argnames is ['Dataset', 'Facts']
	]).

	:- public(as_facts/3).
	:- mode(as_facts(+term, -list(compound), ++list(compound)), one_or_error).
	:- info(as_facts/3, [
		comment is 'Converts a dataset to a sorted list of facts using the given options (see the ``rdf_facts_protocol`` protocol). By default, the facts are ``quad(Subject, Predicate, Object, Graph)`` facts for all the graphs. With the ``shape(triple)`` option, the facts are the triples of the graph selected by the ``graph(Graph)`` option (the default graph by default). With the ``graph_facts(true)`` option, ``graph(Name)`` facts are also generated for all the named graphs, including the empty ones. The facts are not asserted.',
		argnames is ['Dataset', 'Facts', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'A term cannot be read back from its flat representation (see the ``rdf_facts_protocol`` protocol)' - domain_error(rdf_flat_term, 'Term')
		]
	]).

	:- public(from_facts/2).
	:- mode(from_facts(+list(compound), --term), one_or_error).
	:- info(from_facts/2, [
		comment is 'Creates a dataset from a list of facts using the default options. Same as calling ``from_facts/3`` with an empty list of options.',
		argnames is ['Facts', 'Dataset'],
		exceptions is [
			'``Facts`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Facts`` is neither a partial list nor a list' - type_error(list, 'Facts'),
			'An element ``Fact`` of the ``Facts`` list is not of the expected shape or does not result in a well-formed quad' - domain_error(rdf_fact, 'Fact')
		]
	]).

	:- public(from_facts/3).
	:- mode(from_facts(+list(compound), --term, ++list(compound)), one_or_error).
	:- info(from_facts/3, [
		comment is 'Creates a dataset from a list of facts using the given options (see the ``rdf_facts_protocol`` protocol). By default, the facts are ``quad(Subject, Predicate, Object, Graph)`` facts. With the ``shape(triple)`` option, the triples are added to the graph selected by the ``graph(Graph)`` option (the default graph by default). With the ``graph_facts(true)`` option, ``graph(Name)`` facts add (possibly empty) named graphs. Blank nodes are not renamed.',
		argnames is ['Facts', 'Dataset', 'Options'],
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
