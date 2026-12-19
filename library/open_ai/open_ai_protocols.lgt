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


:- protocol(open_ai_backend_protocol).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Protocol implemented by OpenAI-compatible server backends.'
	]).

	:- public(handle_open_ai/3).
	:- mode(handle_open_ai(+atom, +compound, --term), one).
	:- info(handle_open_ai/3, [
		comment is 'Handles an OpenAI operation selected by operation identifier for the normalized HTTP request and returns a REST result or ``event_stream(Handler, InitialState)`` for a Server-Sent Events response. The stream handler implements ``next/4`` from ``http_sse_service_handler_protocol``. The predicate is expected to succeed once for both successful and application error outcomes. The server facade treats plain failure or error as an unexpected server error.',
		argnames is ['OperationId', 'Request', 'Result']
	]).

:- end_protocol.
