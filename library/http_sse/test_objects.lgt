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


:- object(sse_test_transport(_ResponseFile_, _RequestFile_),
	implements(http_transport_protocol)).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'File-backed transport for checking SSE connection cleanup after malformed input.',
		parameters is ['ResponseFile' - 'HTTP response to read.', 'RequestFile' - 'Destination for the HTTP request.']
	]).

	supported_request_scheme(http).

	open_connection(_, _, connection(Input, Output), _) :-
		open(_ResponseFile_, read, Input, [type(binary), alias(sse_test_input)]),
		open(_RequestFile_, write, Output, [type(binary), alias(sse_test_output)]).

	connection_streams(connection(Input, Output), Input, Output).

	close_connection(connection(Input, Output)) :-
		close(Input),
		close(Output).

:- end_object.


:- object(sse_serve_once_handler,
	implements(http_sse_service_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-07-29,
		comment is 'Helper server session handler used by http_sse wrapper tests.'
	]).

	next([], [sent(greeting)], [event(greeting, hello, none)], continue).
	next([sent(greeting)], done, [data(bye)], stop).

:- end_object.


:- object(sse_deferred_test_handler,
	implements(http_sse_service_handler_protocol)).

	:- info([
		version is 1:0:0,
		date is 2026-12-19,
		comment is 'Opens a source stream while producing a batch and closes it from the deferred response cleanup callback.'
	]).

	next(start(Source, Records), opened(Input), Records, stop) :-
		open(Source, read, Input, [type(binary), alias(sse_deferred_source)]).

	close_stream(opened(Input)) :-
		close(Input).

:- end_object.


:- object(sse_open_session_handler,
	implements(http_sse_service_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-07-29,
		comment is 'Helper client session handler used by http_sse wrapper tests.'
	]).

	:- private(events_/1).
	:- dynamic(events_/1).

	handle(Event, stop) :-
		retractall(events_(_)),
		assertz(events_(Event)).

	:- public(last_event/1).
	last_event(Event) :-
		events_(Event).

:- end_object.
