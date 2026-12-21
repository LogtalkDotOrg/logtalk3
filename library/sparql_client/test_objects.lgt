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


:- object(mock_sparql_client,
	extends(sparql_client)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Mock endpoint client for SPARQL client tests.'
	]).

	post('https://example.org/sparql', content('application/x-www-form-urlencoded', form([query-Codes])), Response) :-
		atom_codes('ASK {}', Codes),
		Message = 'HTTP/1.1 200 OK\r\nContent-Type: application/sparql-results+json\r\n\r\n{"head":{},"boolean":true}',
		http_core::parse_response(atom(Message), Response).

:- end_object.


:- object(mock_sparql_status_client(_Status_),
	extends(sparql_client)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Mock endpoint client returning the specified HTTP status.'
	]).

	post('https://example.org/sparql', _, Response) :-
		http_core::response(http(1,1), status(_Status_, 'Test'), [],
			content('application/sparql-results+json', json({head-{}, boolean- @true})), [], Response).
	post('https://example.org/empty', _, Response) :-
		http_core::response(http(1,1), status(_Status_, 'Test'), [], empty, [], Response).

:- end_object.


:- object(mock_sparql_parametric_client(_Representation_),
	extends(sparql_client(_Representation_))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Mock endpoint client for text representation tests.'
	]).

	:- public(body/2).
	:- mode(body(+nonvar, -compound), one_or_error).
	:- info(body/2, [
		comment is 'Constructs the query form body.',
		argnames is ['Query', 'Body']
	]).

	body(Query, Body) :-
		::query_body(Query, Body).

	post('https://example.org/sparql', _, Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('application/sparql-results+json', json({head-{}, boolean- @true})), [], Response).

:- end_object.
