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


:- object(open_ai_server(_Backend_, _Authentication_),
	implements([http_handler_protocol, open_api_provider_protocol]),
	imports(rest)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'OpenAI-compatible REST server facade backed by an application object.',
		parameters is [
			'Backend' - 'Application object implementing ``open_ai_backend_protocol``.',
			'Authentication' - 'Either ``none`` for application-managed authentication or ``bearer(Verifier, Options)`` using the ``http_oauth`` library.'
		]
	]).

	:- uses(list, [
		append/3, member/2, remove_duplicates/2, select/3
	]).

	:- protected(open_api_info/1).
	:- mode(open_api_info(-compound), one).
	:- info(open_api_info/1, [
		comment is 'Hook returning the OpenAPI information object for the server facade.',
		argnames is ['Info']
	]).

	:- protected(open_api_servers/1).
	:- mode(open_api_servers(-list(compound)), one).
	:- info(open_api_servers/1, [
		comment is 'Hook returning the OpenAPI server list for the local server facade.',
		argnames is ['Servers']
	]).

	:- protected(open_api_security/1).
	:- mode(open_api_security(-list(compound)), zero_or_one).
	:- info(open_api_security/1, [
		comment is 'Hook returning the OpenAPI security requirements for the server facade.',
		argnames is ['Security']
	]).

	:- protected(open_api_security_scheme/2).
	:- mode(open_api_security_scheme(?atom, ?compound), zero_or_more).
	:- info(open_api_security_scheme/2, [
		comment is 'Hook enumerating OpenAPI security schemes for the server facade.',
		argnames is ['Name', 'Scheme']
	]).

	:- protected(authorize_routed_request/2).
	:- mode(authorize_routed_request(+compound, -compound), one_or_error).
	:- info(authorize_routed_request/2, [
		comment is 'Applies the configured Bearer authentication policy before dispatching to the backend.',
		argnames is ['Request', 'Action']
	]).

	:- protected(open_api_schema/2).
	:- mode(open_api_schema(?atom, ?compound), zero_or_more).
	:- info(open_api_schema/2, [
		comment is 'Hook enumerating named OpenAPI schemas for the server facade.',
		argnames is ['Name', 'Schema']
	]).

	:- protected(endpoint/5).
	:- mode(endpoint(?atom, ?atom, ?atom, ?atom, ?list(compound)), zero_or_more).
	:- info(endpoint/5, [
		comment is 'Hook enumerating REST endpoint descriptors derived from the generated OpenAI catalog.',
		argnames is ['Id', 'Method', 'Path', 'Action', 'Options']
	]).

	:- protected(endpoint_route/3).
	:- mode(endpoint_route(-atom, ?atom, ?atom), zero_or_more).
	:- info(endpoint_route/3, [
		comment is 'Enumerates routes directly from the validated OpenAI catalog when the server uses its catalog endpoints.',
		argnames is ['Id', 'Method', 'Path']
	]).

	:- protected(open_api_validate_request/1).
	:- mode(open_api_validate_request(?atom), zero_or_more).
	:- info(open_api_validate_request/1, [
		comment is 'Hook selecting operations whose requests should be validated against the OpenAPI contract.',
		argnames is ['Id']
	]).

	:- protected(open_api_validate_response/1).
	:- mode(open_api_validate_response(?atom), zero_or_more).
	:- info(open_api_validate_response/1, [
		comment is 'Hook selecting operations whose responses should be validated against the OpenAPI contract.',
		argnames is ['Id']
	]).

	:- protected(open_api_response_validation_error_response/5).
	:- mode(open_api_response_validation_error_response(+compound, +atom, +compound, +list, -compound), zero_or_one).
	:- info(open_api_response_validation_error_response/5, [
		comment is 'Preserves normalized HTTP client and server error responses from REST dispatch when they fall outside the generated OpenAPI response contract.',
		argnames is ['Request', 'Id', 'CandidateResponse', 'Errors', 'Response']
	]).

	:- protected(dispatch_rest_endpoint/2).
	:- mode(dispatch_rest_endpoint(+compound, --compound), one).
	:- info(dispatch_rest_endpoint/2, [
		comment is 'Dispatches the REST endpoint and enforces a negotiated Server-Sent Events media type on successful responses.',
		argnames is ['Request', 'Response']
	]).

	:- protected(dispatch_open_ai/2).
	:- mode(dispatch_open_ai(+compound, --term), one).
	:- info(dispatch_open_ai/2, [
		comment is 'Dispatches a routed OpenAI request to the backend object and returns a REST result. Backend application errors should be returned as REST result terms; unexpected backend failure or error is left to the ``rest`` action failure handling.',
		argnames is ['Request', 'Result']
	]).

	open_api_info(Info) :-
		open_ai_api::api_info(Info).

	open_api_servers([
		server('/', 'OpenAI-compatible local server')
	]).

	open_api_security(Security) :-
		(	_Authentication_ == none ->
			Security = []
		;	open_ai_api::security(Security)
		).

	open_api_security_scheme(Name, Scheme) :-
		_Authentication_ \== none,
		open_ai_api::security_scheme(Name, Scheme).

	authorize_routed_request(Request, Action) :-
		(	_Authentication_ == none ->
			Action = continue(Request)
		;	nonvar(_Authentication_), _Authentication_ = bearer(Verifier, Options) ->
			http_oauth::protect_request(Request, Verifier, Action, Options)
		;		domain_error(open_ai_server_authentication, _Authentication_)
		).

	open_api_schema(Name, Schema) :-
		open_ai_api::schema(Name, Schema).

	endpoint(Id, Method, Path, dispatch_open_ai, Options) :-
		open_ai_catalog::operation(Id, _Tag, Method, Path, Summary, Parameters, RequestBody, Responses),
		open_ai_catalog::operation_properties(Id, Properties),
		endpoint_options(Summary, Parameters, RequestBody, Responses, Properties, Options).

	endpoint_route(Id, Method, Path) :-
		(	::predicate_property(endpoint(_, _, _, _, _), defined_in(Definition)),
			Definition = open_ai_server(_, _) ->
			open_ai_catalog::operation(Id, _, Method, Path, _, _, _, _)
		;	^^endpoint_route(Id, Method, Path)
		).

	open_api_validate_request(Id) :-
		open_ai_catalog::operation(Id, _, _, _, _, _, _, _).

	open_api_validate_response(Id) :-
		open_ai_catalog::operation(Id, _, _, _, _, _, _, _).

	validation_operations(Id, Operations) :-
		^^validation_operations(Id, Descriptors),
		open_ai_catalog::validation_descriptors(Descriptors, Operations).

	open_api_response_validation_error_response(_Request, _Id, Response, _Errors, Response) :-
		http_core::is_response(Response),
		http_core::status(Response, status(Code, _Reason)),
		400 =< Code, Code < 600.

	dispatch_rest_endpoint(Request, Response) :-
		^^dispatch_rest_endpoint(Request, Candidate),
		catch(
			(	http_core::status(Candidate, status(Code, _)),
				200 =< Code, Code < 300,
				response_media_type_error(Request, Candidate, Detail) ->
				^^problem_response(Request, 500, 'urn:logtalk:open-ai:response-media-type-mismatch', 'Invalid Response', Detail, Response),
				http_core::close_replaced_response(Candidate, Response)
			;	Response = Candidate
			),
			Error,
			(	http_core::close_replaced_response(Candidate, none),
				throw(Error)
			)
		).

	response_media_type_error(Request, Response, 'Backend response does not use the negotiated Server-Sent Events media type.') :-
		http_core::property(Request, response_media_type('text/event-stream')),
		\+ event_stream_body(Response),
		!.
	response_media_type_error(Request, Response, 'Backend response media type is not acceptable for the request.') :-
		http_core::body(Response, content(MediaType, _)),
		\+ http_core::property(Request, response_media_type(MediaType)),
		\+ ^^negotiated_response_media_type(Request, [MediaType], _).

	event_stream_body(Response) :-
		http_core::body(Response, content(MediaType, _)),
		atom_codes(MediaType, Codes),
		^^lowercase_ascii_codes(Codes, Lowercase),
		atom_codes('text/event-stream', Lowercase).

	dispatch_open_ai(Request, Result) :-
		http_core::property(Request, route(OperationId)),
		decode_request_path_parameters(Request, BackendRequest),
		_Backend_::handle_open_ai(OperationId, BackendRequest, BackendResult),
		(	nonvar(BackendResult), BackendResult = event_stream(Handler, InitialState) ->
			http_sse::response_body(Handler, InitialState, Body),
			http_core::version(Request, Version),
			(	Version == http(1, 0) ->
				Properties = []
			;	Properties = [transfer_encoding([chunked])]
			),
			Headers = [content_type-media_type('text/event-stream', [charset-'UTF-8']), cache_control-'no-cache'],
			Status = status(200, 'OK'),
			catch(
				http_core::response(Version, Status, Headers, Body, Properties, Result),
				Error,
				(	http_core::close_replaced_response(response(Version, Status, Headers, Body, Properties), none),
					throw(Error)
				)
			)
		;	Result = BackendResult
		).

	decode_request_path_parameters(Request0, Request) :-
		Request0 = request(Method, Target, Version, Headers, Body, Properties0),
		(	select(path_params([Parameter| Parameters]), Properties0, OtherProperties) ->
			decode_path_parameters([Parameter| Parameters], DecodedParameters),
			Request = request(Method, Target, Version, Headers, Body, [path_params(DecodedParameters)| OtherProperties])
		;	Request = Request0
		).

	decode_path_parameters([], []).
	decode_path_parameters([Name-Encoded| Parameters], [Name-Decoded| DecodedParameters]) :-
		(	http_core::decode_path_segment(Encoded, Decoded) ->
			decode_path_parameters(Parameters, DecodedParameters)
		;	throw(problem(400, 'urn:logtalk:open-ai:invalid-path-parameter', 'Bad Request', 'Invalid encoding in a path parameter.'))
		).

	endpoint_options(Summary, Parameters, RequestBody, Responses, Properties, Options) :-
		Base = [
			summary(Summary),
			parameters(Parameters),
			responses(Responses),
			request_body(RequestBody)
		],
		findall(MediaType, (member(response(_, _, Media), Responses), member(media(MediaType, _), Media)), MediaTypes0),
		remove_duplicates(MediaTypes0, MediaTypes),
		(	MediaTypes = [_| _],
			\+ (member(Wildcard, MediaTypes), sub_atom(Wildcard, _, _, _, '*')) ->
			append([produces(MediaTypes)| Base], Properties, Options)
		;	append(Base, Properties, Options)
		).

:- end_object.


:- object(open_ai_server(_Backend_),
	extends(open_ai_server(_Backend_, none))).

	:- info([
		version is 1:2:1,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'OpenAI-compatible REST server facade for use with application-managed authentication.',
		parameters is ['Backend' - 'Application object implementing ``open_ai_backend_protocol``.']
	]).

:- end_object.
