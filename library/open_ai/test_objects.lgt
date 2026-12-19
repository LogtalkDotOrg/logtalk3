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


:- object(sample_open_ai_backend,
	implements(open_ai_backend_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-07-09,
		comment is 'Sample backend used by the open_ai tests.'
	]).

	handle_open_ai(createResponse, Request, Response) :-
		http_core::property(Request, response_media_type('text/event-stream')),
		!,
		http_core::version(Request, Version),
		http_core::response(Version, status(200, 'OK'), [], content('text/event-stream', text('data: {}\n\n')), [], Response).
	handle_open_ai(OperationId, _Request, ok({operation-OperationId, object-'test'})).

:- end_object.


:- object(open_ai_test_event_source,
	implements(http_sse_service_handler_protocol)).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Produces SSE records for OpenAI server response tests.'
	]).

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.

		:- public(allow_next/1).
		:- mode(allow_next(+integer), one).
		:- info(allow_next/1, [
			comment is 'Releases the second batch of records for the given test connection.',
			argnames is ['Port']
		]).

		allow_next(Port) :-
			threaded_notify(next_open_ai_server_event(Port)).

		next(first(Port), second(Port), [comment(heartbeat), event('response.output_text.delta', first)], continue).
		next(second(Port), done, [event('response.output_text.delta', second), event('response.completed', '{}')], stop) :-
			threaded_wait(next_open_ai_server_event(Port)).

	:- endif.

	next(unused, _, _, _) :-
		throw(unexpected_event_production).

:- end_object.


:- object(open_ai_owned_stream_test_backend(_Path_),
	implements([open_ai_backend_protocol, http_sse_service_handler_protocol])).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Backend that attaches an open input stream to a deferred SSE response.',
		parameters is ['Path' - 'Path to open for each deferred response.']
	]).

	handle_open_ai(_Operation, _Request, event_stream(open_ai_owned_stream_test_backend(_Path_), opened(Input))) :-
		open(_Path_, read, Input, [type(binary), alias(open_ai_owned_stream_test_input)]).

	next(_State0, _State, _Records, _Continue) :-
		throw(unexpected_event_production).

	close_stream(opened(Input)) :-
		close(Input).

:- end_object.


:- object(open_ai_stream_middleware_test_server(_Path_, _Replacement_),
	extends(open_ai_server(open_ai_owned_stream_test_backend(_Path_)))).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Rewrites the headers of a deferred response before replacing its body.',
		parameters is [
			'Path' - 'Path to open for the deferred response.',
			'Replacement' - 'Either ``unavailable`` or ``invalid``.'
		]
	]).

	:- protected(add_stream_header/3).
	:- mode(add_stream_header(+compound, +compound, -compound), one).
	:- info(add_stream_header/3, [
		comment is 'Adds a header while preserving the original deferred body.',
		argnames is ['Request', 'Original', 'Response']
	]).

	:- protected(replace_stream_response/3).
	:- mode(replace_stream_response(+compound, +compound, -compound), zero_or_one).
	:- info(replace_stream_response/3, [
		comment is 'Checks that the first middleware kept the stream open and replaces the response.',
		argnames is ['Request', 'Original', 'Response']
	]).

	response_middleware(add_stream_header, add_stream_header).
	response_middleware(replace_stream_response, replace_stream_response).

	add_stream_header(_Request, response(Version, Status, Headers, Body, Properties), Response) :-
		http_core::response(Version, Status, [x_stream_stage-prepared| Headers], Body, Properties, Response).

	replace_stream_response(Request, Original, Response) :-
		http_core::header(Original, x_stream_stage, prepared),
		stream_property(_, alias(open_ai_owned_stream_test_input)),
		http_core::version(Request, Version),
		(	_Replacement_ == invalid ->
			open(_Path_, read, Input, [type(binary), alias(open_ai_invalid_stream_test_input)]),
			http_sse::response_body(open_ai_owned_stream_test_backend(_Path_), opened(Input), Body),
			Response = response(Version, status(200, 'OK'), [], Body, [])
		;	http_core::response(Version, status(503, 'Service Unavailable'), [], empty, [], Response)
		).

:- end_object.


:- object(open_ai_throwing_validation_test_server(_Path_),
	extends(open_ai_server(open_ai_owned_stream_test_backend(_Path_)))).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Throws an error from the response validation hook.',
		parameters is ['Path' - 'Path to open for the deferred response.']
	]).

	open_api_response_validation_error_response(_Request, _Id, _Response, _Errors, _Replacement) :-
		throw(test_response_validation_error).

:- end_object.


:- object(open_ai_invalid_validation_test_server(_Path_),
	extends(open_ai_server(open_ai_owned_stream_test_backend(_Path_)))).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Returns the original deferred body without its required framing from the response validation hook.',
		parameters is ['Path' - 'Path to open for the deferred response.']
	]).

	open_api_response_validation_error_response(_Request, _Id, response(Version, Status, Headers, Body, _Properties), _Errors, response(Version, Status, Headers, Body, [])).

:- end_object.


:- object(open_ai_deferred_negotiation_test_server(_Path_),
	extends(open_ai_server(open_ai_owned_stream_test_backend(_Path_)))).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Exposes a deferred application endpoint whose response is negotiated after dispatch.',
		parameters is ['Path' - 'Path to open for the deferred response.']
	]).

	endpoint(extended_stream, get, '/extended-stream', dispatch_open_ai, []).

:- end_object.


:- object(extended_open_ai_test_server,
	extends(open_ai_server(sample_open_ai_backend))).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'OpenAI server fixture with an application endpoint alongside the catalog routes.'
	]).

	:- protected(endpoint/5).
	:- mode(endpoint(?atom, ?atom, ?atom, ?atom, ?list(compound)), zero_or_more).
	:- info(endpoint/5, [
		comment is 'Enumerates the fixture endpoint and the inherited OpenAI endpoints.',
		argnames is ['Id', 'Method', 'Path', 'Action', 'Options']
	]).

	:- protected(show_extra/2).
	:- mode(show_extra(+compound, -term), one).
	:- info(show_extra/2, [
		comment is 'Returns the result for the extra application endpoint.',
		argnames is ['Request', 'Result']
	]).

	endpoint(show_extra, get, '/extra', show_extra, []).
	endpoint(Id, Method, Path, Action, Options) :-
		^^endpoint(Id, Method, Path, Action, Options).

	show_extra(_Request, ok({object-extra})).

:- end_object.


:- object(failing_open_ai_backend,
	implements(open_ai_backend_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-07-13,
		comment is 'Failing backend used by the open_ai tests.'
	]).

	handle_open_ai(_OperationId, _Request, _Result) :-
		fail.

:- end_object.


:- object(open_ai_response_test_backend(_Result_),
	implements(open_ai_backend_protocol)).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Backend that returns a supplied REST result for server tests.',
		parameters is ['Result' - 'REST result to return for the operation.']
	]).

	handle_open_ai(_OperationId, _Request, _Result_).

:- end_object.


:- object(open_ai_path_test_backend,
	implements(open_ai_backend_protocol)).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Backend that echoes the captured model identifier.'
	]).

	handle_open_ai(retrieveModel, Request, ok({model-Model})) :-
		http_core::property(Request, path_params([model-Model])).

:- end_object.


:- object(open_ai_test_verifier,
	implements(http_oauth_verifier_protocol)).

	verify('test-key', 'https://local.example/v1', oauth_token_info([
		source(test),
		scopes([]),
		audience_validation(exact('https://local.example/v1')),
		claims([])
	])).

:- end_object.


:- object(open_ai_client_test_handler,
	implements(http_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-07-09,
		comment is 'HTTP handler used by the open_ai client tests.'
	]).

	handle(Request, Response) :-
		http_core::version(Request, Version),
		http_core::method(Request, Method),
		http_core::target(Request, Target),
		target_path(Target, Path),
		http_core::response(Version, status(200, 'OK'), [], content('application/json', json({method-Method, path-Path})), [], Response).

	target_path(origin(Path), Path).
	target_path(origin(Path, _Query), Path).

:- end_object.
