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


:- protocol(rdf_graph_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Immutable RDF graph protocol. A graph is a set of well-formed triples (see the ``rdf_term_protocol`` protocol). Graph representations are opaque terms that must only be accessed using the protocol predicates. Predicates that update a graph return a new graph and follow the argument order of the ``graphs`` and ``dictionaries`` libraries (the graph being updated is the first argument and the updated graph is the last argument).',
		see_also is [rdf_term_protocol, rdf_dataset_protocol]
	]).

	:- public(new/1).
	:- mode(new(--term), one).
	:- info(new/1, [
		comment is 'Creates a new empty graph.',
		argnames is ['Graph']
	]).

	:- public(new/2).
	:- mode(new(+list(compound), --term), one_or_error).
	:- info(new/2, [
		comment is 'Creates a new graph from a list of triples. Duplicated triples are discarded.',
		argnames is ['Triples', 'Graph'],
		exceptions is [
			'``Triples`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Triples`` is neither a partial list nor a list' - type_error(list, 'Triples'),
			'An element ``Triple`` of the ``Triples`` list is a ground term but not a well-formed triple' - domain_error(rdf_triple, 'Triple')
		]
	]).

	:- public(empty/1).
	:- mode(empty(+term), zero_or_one).
	:- info(empty/1, [
		comment is 'True iff the graph is empty.',
		argnames is ['Graph']
	]).

	:- public(add/3).
	:- mode(add(+term, +compound, --term), one_or_error).
	:- info(add/3, [
		comment is 'Adds a triple to a graph. Succeeds, returning the same graph, if the triple is already in the graph.',
		argnames is ['Graph', 'Triple', 'NewGraph'],
		exceptions is [
			'``Triple`` is not a ground term' - instantiation_error,
			'``Triple`` is a ground term but not a well-formed triple' - domain_error(rdf_triple, 'Triple')
		]
	]).

	:- public(add_all/3).
	:- mode(add_all(+term, +list(compound), --term), one_or_error).
	:- info(add_all/3, [
		comment is 'Adds a list of triples to a graph.',
		argnames is ['Graph', 'Triples', 'NewGraph'],
		exceptions is [
			'``Triples`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Triples`` is neither a partial list nor a list' - type_error(list, 'Triples'),
			'An element ``Triple`` of the ``Triples`` list is a ground term but not a well-formed triple' - domain_error(rdf_triple, 'Triple')
		]
	]).

	:- public(remove/3).
	:- mode(remove(+term, +compound, --term), one).
	:- info(remove/3, [
		comment is 'Removes a triple from a graph. Succeeds, returning the same graph, if the triple is not in the graph.',
		argnames is ['Graph', 'Triple', 'NewGraph']
	]).

	:- public(remove_all/3).
	:- mode(remove_all(+term, +list(compound), --term), one).
	:- info(remove_all/3, [
		comment is 'Removes a list of triples from a graph.',
		argnames is ['Graph', 'Triples', 'NewGraph']
	]).

	:- public(contains/2).
	:- mode(contains(+term, +compound), zero_or_one).
	:- info(contains/2, [
		comment is 'True iff the (ground) triple is in the graph.',
		argnames is ['Graph', 'Triple']
	]).

	:- public(match/2).
	:- mode(match(+term, ?compound), zero_or_more).
	:- info(match/2, [
		comment is 'Enumerates, by backtracking, the triples in a graph that unify with a triple pattern ``t(Subject, Predicate, Object)`` where any position (including positions inside triple terms) can be unbound. Implementations should use the bound positions to select an index. Triples are enumerated in an unspecified order.',
		argnames is ['Graph', 'Pattern']
	]).

	:- public(triples/2).
	:- mode(triples(+term, -list(compound)), one).
	:- info(triples/2, [
		comment is 'Returns the list of all triples in a graph sorted by the standard order of terms.',
		argnames is ['Graph', 'Triples']
	]).

	:- public(size/2).
	:- mode(size(+term, -integer), one).
	:- info(size/2, [
		comment is 'Returns the number of triples in a graph.',
		argnames is ['Graph', 'Size']
	]).

	:- public(subjects/2).
	:- mode(subjects(+term, -list(compound)), one).
	:- info(subjects/2, [
		comment is 'Returns the sorted list of distinct subjects of the triples in a graph.',
		argnames is ['Graph', 'Subjects']
	]).

	:- public(predicates/2).
	:- mode(predicates(+term, -list(compound)), one).
	:- info(predicates/2, [
		comment is 'Returns the sorted list of distinct predicates of the triples in a graph.',
		argnames is ['Graph', 'Predicates']
	]).

	:- public(objects/2).
	:- mode(objects(+term, -list(compound)), one).
	:- info(objects/2, [
		comment is 'Returns the sorted list of distinct objects of the triples in a graph.',
		argnames is ['Graph', 'Objects']
	]).

	:- public(bnodes/2).
	:- mode(bnodes(+term, -list(compound)), one).
	:- info(bnodes/2, [
		comment is 'Returns the sorted list of distinct blank nodes occurring in the triples of a graph (including in triple terms).',
		argnames is ['Graph', 'BNodes']
	]).

	:- public(union/3).
	:- mode(union(+term, +term, --term), one).
	:- info(union/3, [
		comment is 'Returns the set union of two graphs. Blank nodes with the same label in both graphs are assumed to be the same blank node.',
		argnames is ['Graph1', 'Graph2', 'Union']
	]).

	:- public(merge/3).
	:- mode(merge(+term, +term, --term), one).
	:- info(merge/3, [
		comment is 'Returns the RDF merge of two graphs: the union of the first graph with a copy of the second graph where the blank nodes that also occur in the first graph are renamed apart using fresh labels.',
		argnames is ['Graph1', 'Graph2', 'Merge']
	]).

	:- public(difference/3).
	:- mode(difference(+term, +term, --term), one).
	:- info(difference/3, [
		comment is 'Returns the graph with the triples of the first graph that are not in the second graph.',
		argnames is ['Graph1', 'Graph2', 'Difference']
	]).

	:- public(rdf_version/2).
	:- mode(rdf_version(+term, -atom), one).
	:- info(rdf_version/2, [
		comment is 'Returns the minimum RDF version (``''1.1''`` or ``''1.2''``) required by a graph. The result is ``''1.2''`` iff the graph contains a triple term or a directional language-tagged string.',
		argnames is ['Graph', 'Version']
	]).

:- end_protocol.
