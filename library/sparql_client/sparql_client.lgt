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


:- object(sparql_client(_Representation_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'HTTP client for SPARQL endpoints returning JSON results.',
		parameters is [
			'Representation' - 'Text representation: ``atom``, ``chars``, or ``codes``.'
		]
	]).

	:- public(query/3).
	:- mode(query(+atom, +nonvar, ?term), zero_or_one_or_error).
	:- info(query/3, [
		comment is 'Posts a query to an endpoint and returns its decoded JSON response. The query can be a single text or a list of lines in the selected representation. Consecutive lines are separated by a single newline.',
		argnames is ['Endpoint', 'Query', 'JSON'],
		exceptions is [
			'The endpoint, representation, query, a list element, or a list tail is a variable' - instantiation_error,
			'The endpoint is not an absolute HTTP URL' - domain_error(http_client_url, 'Endpoint'),
			'The endpoint uses an unsupported URL scheme' - domain_error(http_client_scheme, 'Scheme'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'The list of lines is improper' - type_error(list('Representation'), 'Query'),
			'The query or a line is not an atom when using atom text' - type_error(atom, 'Text'),
			'The query or a line is not a list when using character lists' - type_error(chars, 'Text'),
			'The query or a line is not a list when using code lists' - type_error(codes, 'Text'),
			'A character is not an atom' - type_error(atom, 'Character'),
			'A character is not a single-character atom' - domain_error(character, 'Character'),
			'A character code is not an integer' - type_error(integer, 'Code'),
			'A character code is outside the backend character range' - domain_error(character_code, 'Code'),
			'The HTTP client rejects the form body' - domain_error(http_body, 'Body'),
			'The HTTP transport rejects the response stream' - domain_error(http_response_stream, 'Error'),
			'The endpoint response is not a successful HTTP response containing decoded JSON' - domain_error(sparql_endpoint_response, 'Response')
		]
	]).

	:- protected(post/3).
	:- mode(post(+atom, +compound, --compound), one_or_error).
	:- info(post/3, [
		comment is 'Posts a prepared query form and returns the HTTP response.',
		argnames is ['Endpoint', 'Body', 'Response']
	]).

	:- protected(query_body/2).
	:- mode(query_body(+nonvar, -compound), one_or_error).
	:- info(query_body/2, [
		comment is 'Constructs the URL-encoded form body for a query.',
		argnames is ['Query', 'Body']
	]).

	query(Endpoint, Query, JSON) :-
		query_body(Query, Body),
		::post(Endpoint, Body, Response),
		(	http_core::status(Response, status(Status, _)),
			200 =< Status, Status < 300,
			http_core::body(Response, content(_, json(Decoded))) ->
			JSON = Decoded
		;	domain_error(sparql_endpoint_response, Response)
		).

	post(Endpoint, Body, Response) :-
		http_client::post(
			Endpoint,
			Body,
			Response,
			[headers([
				accept-'application/sparql-results+json',
				user_agent-'Logtalk SPARQL client (https://logtalk.org/)'
			])]
		).

	% The form codec encodes text as UTF-8 when generating the request body.
	query_body(Query, content('application/x-www-form-urlencoded', form([query-Codes]))) :-
		query_codes(Query, Codes).

	query_codes(Query, Codes) :-
		context(Context),
		(	var(_Representation_) ->
			throw(error(instantiation_error, Context))
		;	\+ list::memberchk(_Representation_, [atom, chars, codes]) ->
			throw(error(domain_error(text_representation, _Representation_), Context))
		;	query_lines(Query) ->
			type::check(list(_Representation_), Query, Context),
			lines_codes(Query, Codes)
		;	type::check(_Representation_, Query, Context),
			text_codes(_Representation_, Query, Codes)
		).

	% A flat list of characters or codes is already a single query.
	query_lines(Query) :-
		nonvar(Query),
		(	Query == []
		;	Query = [First| _],
			(	_Representation_ == atom
			;	nonvar(First),
				(First == []; First = [_| _])
			)
		).

	lines_codes([], []).
	lines_codes([Line| Lines], Codes) :-
		text_codes(_Representation_, Line, LineCodes),
		(	Lines == [] ->
			Codes = LineCodes
		;	list::append(LineCodes, [0'\n| Rest], Codes),
			lines_codes(Lines, Rest)
		).

	text_codes(atom, Atom, Codes) :-
		atom_codes(Atom, Codes).
	text_codes(chars, Chars, Codes) :-
		chars_to_codes(Chars, Codes).
	text_codes(codes, Codes, Codes).

	chars_to_codes([], []).
	chars_to_codes([Character| Characters], [Code| Codes]) :-
		char_code(Character, Code),
		chars_to_codes(Characters, Codes).

:- end_object.


:- object(sparql_client,
	extends(sparql_client(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'HTTP client for SPARQL endpoints using atom query text.'
	]).

:- end_object.
