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


:- object(sparql_query_http(_Representation_),
	extends(sparql_update_http(_Representation_))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL query evaluation with HTTP dataset document retrieval. Queries can be given as text or lists of lines.',
		parameters is [
			'Representation' - 'Representation of query text and RDF literal lexical forms.'
		]
	]).

	:- public(query/3).
	:- mode(query(+object_identifier, +nonvar, -compound), zero_or_one_or_error).
	:- info(query/3, [
		comment is 'Evaluates a query, retrieving graph documents named by FROM and FROM NAMED over HTTP.',
		argnames is ['Store', 'Text', 'Result'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code),
			'The HTTP response does not provide a supported RDF document' - domain_error(sparql_load_response, 'Response')
		]
	]).

	:- public(query/4).
	:- mode(query(+object_identifier, +nonvar, +atom, -compound), zero_or_one_or_error).
	:- info(query/4, [
		comment is 'Evaluates a query using an external base IRI and HTTP dataset document retrieval.',
		argnames is ['Store', 'Text', 'Base', 'Result'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code),
			'The HTTP response does not provide a supported RDF document' - domain_error(sparql_load_response, 'Response')
		]
	]).

	:- uses(list, [
		append/3
	]).

	query(Store, Text, Result) :-
		sparql_parser(_Representation_)::parse(Text, Query),
		query_result(Store, Query, Result).

	query(Store, Text, Base, Result) :-
		sparql_parser(_Representation_)::parse(Text, Base, Query),
		query_result(Store, Query, Result).

	query_result(Store, dataset(Defaults, Named, Query), Result) :-
		!,
		append(Defaults, Named, Graphs),
		sort(Graphs, DistinctGraphs),
		::retrieve_graphs(DistinctGraphs, Documents),
		Store::bnodes(Reserved),
		sparql_datasets::document_view(Documents, Defaults, Named, Reserved, Dataset),
		sparql(_Representation_)::evaluate(Dataset, Query, Result).
	query_result(Store, Query, Result) :-
		sparql(_Representation_)::evaluate(Store, Query, Result).

:- end_object.


:- object(sparql_query_http,
	extends(sparql_query_http(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'HTTP-backed SPARQL queries using atoms.'
	]).

:- end_object.
