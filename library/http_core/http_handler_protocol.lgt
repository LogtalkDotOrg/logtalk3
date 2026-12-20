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


:- protocol(http_handler_protocol).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'Protocol for portable HTTP request handlers.'
	]).

	:- public(handle/2).
	:- mode(handle(+compound, -compound), one_or_error).
	:- info(handle/2, [
		comment is 'Handles a normalized HTTP request term and returns a normalized HTTP response term.',
		argnames is ['Request', 'Response'],
		exceptions is [
			'``Request`` is not a valid normalized HTTP request term' - domain_error(http_request, 'Request'),
			'``Response`` is not a valid normalized HTTP response term' - domain_error(http_response, 'Response'),
			'The handler rebuilds or sends an HTTP/1.0 request with chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The handler requests ``verify_peer(true)`` on a process-backed TCP connection, for example during OAuth token introspection' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

:- end_protocol.
