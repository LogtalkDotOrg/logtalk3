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


:- protocol(rdf_store_backend_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Storage primitives protocol for mutable RDF stores. A storage option is a category that extends the ``rdf_store_common`` category and defines these protected predicates, which are the only ones that access the stored quads. The common category validates the statements, filters duplicates, creates the named graphs, and calls the update primitives inside the store mutex: the primitives can therefore assume ground and well-formed arguments (with the graph as ``default`` or an IRI or blank node term), that ``store_insert/4`` is only called for quads that are not in the store and ``store_delete/4`` only for quads that are in the store, and that updates are never concurrent. The query primitives may be called concurrently with an update.',
		see_also is [rdf_store_protocol, rdf_handler_protocol]
	]).

	:- protected(store_insert/4).
	:- mode(store_insert(+compound, +compound, +compound, +nonvar), one).
	:- info(store_insert/4, [
		comment is 'Inserts a quad that is not in the store.',
		argnames is ['Subject', 'Predicate', 'Object', 'Graph']
	]).

	:- protected(store_delete/4).
	:- mode(store_delete(+compound, +compound, +compound, +nonvar), one).
	:- info(store_delete/4, [
		comment is 'Deletes a quad that is in the store.',
		argnames is ['Subject', 'Predicate', 'Object', 'Graph']
	]).

	:- protected(store_lookup/4).
	:- mode(store_lookup(?term, ?term, ?term, ?term), zero_or_more).
	:- info(store_lookup/4, [
		comment is 'Enumerates, by backtracking, the quads in the store that unify with a quad pattern where any position can be unbound (including partially instantiated terms). The positions are not necessarily valid terms and must not raise errors. The storage should select the best index from the bound positions. An unbound graph position ranges over the default graph and the named graphs. The logical update view must be preserved.',
		argnames is ['Subject', 'Predicate', 'Object', 'Graph']
	]).

	:- protected(store_count/1).
	:- mode(store_count(-integer), one).
	:- info(store_count/1, [
		comment is 'Returns the number of quads in the store. Should take constant time.',
		argnames is ['Count']
	]).

	:- protected(store_insert_graph/1).
	:- mode(store_insert_graph(+nonvar), one).
	:- info(store_insert_graph/1, [
		comment is 'Records a named graph (an IRI or blank node term) that is not yet recorded. A named graph is recorded when it is explicitly added or when a quad is added to it, and remains recorded until it is explicitly removed.',
		argnames is ['Graph']
	]).

	:- protected(store_delete_graph/1).
	:- mode(store_delete_graph(+nonvar), one).
	:- info(store_delete_graph/1, [
		comment is 'Forgets a recorded named graph.',
		argnames is ['Graph']
	]).

	:- protected(store_graph/1).
	:- mode(store_graph(?nonvar), zero_or_more).
	:- info(store_graph/1, [
		comment is 'Enumerates, by backtracking, the recorded named graphs. When the argument is bound, it must be efficient and succeed at most once.',
		argnames is ['Graph']
	]).

	:- protected(store_bnode_in_use/1).
	:- mode(store_bnode_in_use(+atom), zero_or_one).
	:- info(store_bnode_in_use/1, [
		comment is 'True iff a blank node label occurs in a stored quad (as subject, object, graph name, or inside a triple term) or as a recorded graph name. May also succeed when the label does not occur (blank nodes are then renamed unnecessarily) but must not fail when it does.',
		argnames is ['Label']
	]).

	:- protected(store_clear/0).
	:- mode(store_clear, one).
	:- info(store_clear/0, [
		comment is 'Removes all quads and all recorded named graphs.'
	]).

:- end_protocol.
