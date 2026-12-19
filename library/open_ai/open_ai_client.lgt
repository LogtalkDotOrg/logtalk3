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


:- object(open_ai_client,
	imports(http_origin_site_helpers)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'OpenAI-compatible client facade using the ``http_client`` library.'
	]).

	:- public(request/5).
	:- mode(request(+atom, +list(pair), +compound, --compound, +list(compound)), one_or_error).
	:- info(request/5, [
		comment is 'Calls an OpenAI operation by identifier. Supply path parameters as ``Name-Value`` pairs of atoms. The body is ignored for operations without a request body. Options are ``base_url/1``, ``api_key/1``, ``organization/1``, ``project/1``, ``headers/1``, ``query/1``, ``version/1``, ``properties/1``, ``connection_options/1``, ``transport/1``, and ``response_file(Path)`` to stream a successful response body to a file.',
		argnames is ['OperationId', 'PathParameters', 'Body', 'Response', 'Options'],
		exceptions is [
			'``OperationId`` is not a catalog operation' - existence_error(open_ai_operation, 'OperationId'),
			'An element ``Parameter`` of the list ``PathParameters`` is not a ``Name-Value`` pair of atoms' - domain_error(open_ai_path_parameter, 'Parameter'),
			'``Options`` contains an invalid OpenAI client option' - domain_error(open_ai_client_option, 'Option'),
			'The delegated HTTP client rejects the response stream' - domain_error(http_response_stream, 'Error')
		]
	]).

	:- public(open_stream/5).
	:- mode(open_stream(+atom, +list(pair), +compound, --compound, +list(compound)), one_or_error).
	:- info(open_stream/5, [
		comment is 'Opens an incremental Server-Sent Events response for a catalog operation. Supply the streaming flag in the body or query when the operation requires it. Use the http_sse receive and close predicates with the returned handle.',
		argnames is ['OperationId', 'PathParameters', 'Body', 'SSE', 'Options'],
		exceptions is [
			'The catalog operation does not declare a Server-Sent Events response' - domain_error(open_ai_stream_operation, 'OperationId'),
			'The server rejects the stream. HTTP error responses include the response body' - domain_error(http_client_sse_response, 'Response')
		]
	]).

	:- public(request/6).
	:- mode(request(+compound, +atom, +list(pair), +compound, --compound, +list(compound)), one_or_error).
	:- info(request/6, [
		comment is 'Calls an OpenAI operation over a caller-managed HTTP connection or connection pool.',
		argnames is ['ConnectionOrPool', 'OperationId', 'PathParameters', 'Body', 'Response', 'Options']
	]).

	:- public(operation_url/4).
	:- mode(operation_url(+atom, +list(pair), -atom, +list(compound)), one_or_error).
	:- info(operation_url/4, [
		comment is 'Builds an absolute request URL, encoding each supplied path parameter as one path segment.',
		argnames is ['OperationId', 'PathParameters', 'URL', 'Options'],
		exceptions is [
			'An element ``Parameter`` of the list ``PathParameters`` is not a ``Name-Value`` pair of atoms' - domain_error(open_ai_path_parameter, 'Parameter')
		]
	]).

	:- uses(list, [
		member/2, select/3, valid/1 as proper_list/1
	]).

	request(OperationId, PathParameters, Body, Response, Options) :-
		operation_request(OperationId, PathParameters, Body, Options, Method, URL, HTTPOptions),
		http_client::request(Method, URL, Response, HTTPOptions).

	request(ConnectionOrPool, OperationId, PathParameters, Body, Response, Options) :-
		operation_request(OperationId, PathParameters, Body, Options, Method, URL, HTTPOptions),
		http_client::request(ConnectionOrPool, Method, URL, Response, HTTPOptions).

	open_stream(OperationId, PathParameters, Body, SSE, Options) :-
		operation_descriptor(OperationId, Method, Path, RequestBody, Responses),
		(	member(response(_, _, Media), Responses),
			member(media('text/event-stream', _), Media) ->
			true
		;	domain_error(open_ai_stream_operation, OperationId)
		),
		check_client_options(Options),
		path_url(Path, PathParameters, Options, URL),
		http_request_options(Options, HTTPOptions),
		(	RequestBody == none -> RequestContent = empty ; RequestContent = Body ),
		http_sse::open(Method, URL, RequestContent, SSE, HTTPOptions).

	operation_url(OperationId, PathParameters, URL, Options) :-
		operation_descriptor(OperationId, _Method, Path, _RequestBody, _Responses),
		check_client_options(Options),
		path_url(Path, PathParameters, Options, URL).

	operation_request(OperationId, PathParameters, Body, Options, Method, URL, HTTPOptions) :-
		operation_descriptor(OperationId, Method, Path, RequestBody, _Responses),
		check_client_options(Options),
		path_url(Path, PathParameters, Options, URL),
		http_request_options(Options, HTTPOptions0),
		request_body_options(RequestBody, Body, HTTPOptions0, HTTPOptions).

	operation_descriptor(Id, Method, Path, RequestBody, Responses) :-
		type::check(atom, Id),
		(	open_ai_catalog::operation(Id, _Tag, Method, Path, _Summary, _Parameters, RequestBody, Responses) ->
			true
		;		existence_error(open_ai_operation, Id)
		).

	path_url(Path, PathParameters, Options, URL) :-
		base_url(Options, BaseURL),
		expand_path_parameters(PathParameters, Path, ExpandedPath),
		atom_concat(BaseURL, ExpandedPath, URL).

	request_body_options(none, _Body, Options, Options).
	request_body_options(request_body(_, _, _), Body, Options, [body(Body)| Options]).

	base_url(Options, BaseURL) :-
		(	member(base_url(URL), Options) ->
			(	\+ sub_atom(URL, _, _, _, '?'),
				\+ sub_atom(URL, _, _, _, '#'),
				url(atom)::parse(URL, [scheme(Scheme), authority(Authority), path(_), query(''), fragment('')]),
				atom_concat('://', Authority, Suffix),
				atom_concat(Scheme, Suffix, Origin),
				^^origin_endpoint(Origin, _) ->
				strip_trailing_slashes(URL, BaseURL)
			;		domain_error(open_ai_base_url, URL)
			)
		;	BaseURL = 'https://api.openai.com/v1'
		).

	strip_trailing_slashes(URL, BaseURL) :-
		(	sub_atom(URL, _, 1, 0, '/') ->
			sub_atom(URL, 0, _, 1, Prefix),
			strip_trailing_slashes(Prefix, BaseURL)
		;		BaseURL = URL
		).

	check_client_options(Options) :-
		type::check(list, Options),
		check_client_options_(Options).

	check_client_options_([]).
	check_client_options_([Option| Options]) :-
		(	nonvar(Option), valid_client_option(Option) ->
			check_client_options_(Options)
		;		domain_error(open_ai_client_option, Option)
		).

	valid_client_option(base_url(URL)) :- atom(URL).
	valid_client_option(api_key(Key)) :- atom(Key), Key \== ''.
	valid_client_option(organization(Organization)) :- atom(Organization), Organization \== ''.
	valid_client_option(project(Project)) :- atom(Project), Project \== ''.
	valid_client_option(headers(Headers)) :- proper_list(Headers).
	valid_client_option(Option) :- forwarded_option(Option).

	http_request_options(Options, [headers(Headers)| Forwarded]) :-
		request_headers(Options, Headers),
		findall(Option, (member(Option, Options), forwarded_option(Option)), Forwarded).

	request_headers(Options, Headers) :-
		(	member(headers(Headers0), Options) ->
			true
		;	Headers0 = []
		),
		api_key_headers(Options, Headers0, Headers1),
		organization_headers(Options, Headers1, Headers2),
		project_headers(Options, Headers2, Headers),
		unique_header(authorization, Headers),
		unique_header(openai_organization, Headers),
		unique_header(openai_project, Headers).

	unique_header(Name, Headers) :-
		(	findall(Value, member(Name-Value, Headers), [_,_| _]) ->
			domain_error(open_ai_duplicate_header, Name)
		;		true
		).

	api_key_headers(Options, Headers0, [authorization-Authorization| Headers0]) :-
		member(api_key(APIKey), Options),
		!,
		atom_concat('Bearer ', APIKey, Authorization).
	api_key_headers(_, Headers, Headers).

	organization_headers(Options, Headers0, [openai_organization-Organization| Headers0]) :-
		member(organization(Organization), Options),
		!.
	organization_headers(_, Headers, Headers).

	project_headers(Options, Headers0, [openai_project-Project| Headers0]) :-
		member(project(Project), Options),
		!.
	project_headers(_, Headers, Headers).

	forwarded_option(query(_)).
	forwarded_option(version(_)).
	forwarded_option(properties(_)).
	forwarded_option(connection_options(_)).
	forwarded_option(transport(_)).
	forwarded_option(response_file(_)).

	expand_path_parameters(Parameters, Template, Path) :-
		type::check(list, Parameters),
		uri_template(atom)::variables(Template, Names),
		path_bindings(Parameters, Names, Bindings),
		uri_template(atom)::expand(Template, Bindings, Path).

	path_bindings([], [], []) :-
		!.
	path_bindings([], [Name| _], _) :-
		existence_error(open_ai_path_parameter, Name).
	path_bindings([Parameter| Parameters], Names, [Name-string(Value)| Bindings]) :-
		(	Parameter = Name-Value, atom(Name), atom(Value),
			Value \== '', Value \== '.', Value \== '..',
			select(Name, Names, Remaining) ->
			path_bindings(Parameters, Remaining, Bindings)
		;		domain_error(open_ai_path_parameter, Parameter)
		).

:- end_object.
