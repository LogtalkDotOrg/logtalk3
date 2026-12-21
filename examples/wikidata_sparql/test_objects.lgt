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


:- object(mock_wikidata_store,
	imports(rdf_store_dynamic)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Local RDF store for testing the example query.'
	]).

:- end_object.


:- object(mock_wikidata_client,
	extends(sparql_client)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Mock Wikidata endpoint for the example tests.'
	]).

	post('https://query.wikidata.org/sparql', content('application/x-www-form-urlencoded', form([query-Codes])), Response) :-
		atom_codes(Query, Codes),
		sparql::query(mock_wikidata_store, Query, select(Solutions)),
		sparql_results::serialize(json, select([label], Solutions), Text),
		json::parse(atom(Text), JSON),
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('application/sparql-results+json', json(JSON)), [], Response).

:- end_object.


:- object(mock_wikidata_sparql,
	extends(wikidata_sparql)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Runs the example using the offline Wikidata client.'
	]).

	query(Endpoint, Lines, JSON) :-
		mock_wikidata_client::query(Endpoint, Lines, JSON).

:- end_object.


:- object(failing_wikidata_sparql,
	extends(wikidata_sparql)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Mock failing endpoint for the example tests.'
	]).

	query(_, _, _) :-
		resource_error(mock_endpoint).

:- end_object.
