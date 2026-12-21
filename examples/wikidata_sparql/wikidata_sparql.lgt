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


:- object(wikidata_sparql).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Example of querying Wikidata using the SPARQL HTTP client.'
	]).

	:- public(douglas_adams_label/1).
	:- mode(douglas_adams_label(-term), one_or_error).
	:- info(douglas_adams_label/1, [
		comment is 'Queries Wikidata for the English label of item Q42, falling back to the multilingual label, and returns the decoded JSON result.',
		argnames is ['JSON']
	]).

	:- protected(query/3).
	:- mode(query(+atom, +list(atom), -term), one_or_error).
	:- info(query/3, [
		comment is 'Submits a query given as a list of lines to the endpoint and returns its decoded JSON response.',
		argnames is ['Endpoint', 'Lines', 'JSON']
	]).

	douglas_adams_label(JSON) :-
		Lines = [
			'PREFIX wd: <http://www.wikidata.org/entity/>',
			'PREFIX rdfs: <http://www.w3.org/2000/01/rdf-schema#>',
			'SELECT ?label WHERE {',
			'    wd:Q42 rdfs:label ?label .',
			'    FILTER(LANG(?label) IN ("en", "mul"))',
			'}',
			'ORDER BY IF(LANG(?label) = "en", 0, 1)',
			'LIMIT 1'
		],
		::query('https://query.wikidata.org/sparql', Lines, JSON).

	query(Endpoint, Lines, JSON) :-
		sparql_client::query(Endpoint, Lines, JSON).

:- end_object.
