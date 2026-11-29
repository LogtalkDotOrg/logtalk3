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


:- protocol(mcp_task_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-11-28,
		comment is 'Optional protocol for the MCP Tasks extension (``io.modelcontextprotocol/tasks``) used by the MCP 2026-07-28 specification. An application that implements this protocol and declares ``tasks`` in ``capabilities/1`` can select which ``tools/call`` requests are executed as a durable, pollable task (``CreateTaskResult``) instead of synchronously. The 2026-07-28 adapter durably creates the task before replying and executes the tool call, including any multi-round input requests (surfaced as task ``inputRequests``/``inputResponses`` via ``tasks/get``/``tasks/update`` instead of synchronous MRTR), in a background thread when the backend Prolog compiler supports multi-threading; otherwise each round runs synchronously, driven by the ``tools/call`` request (first round) and subsequent ``tasks/update`` requests (later rounds).',
		remarks is [
			'Eligibility' - 'The adapter only calls ``task_policy/4`` for clients that negotiated the extension (``io.modelcontextprotocol/clientCapabilities.extensions[''io.modelcontextprotocol/tasks'']`` present in the request ``_meta``). When ``task_policy/4`` succeeds for a client that did not negotiate the extension, the adapter returns a ``-32021`` (Missing Required Client Capability) error instead of falling back to a synchronous call.',
			'TTL' - '``TTLms`` is the task time-to-live in milliseconds, counted from creation. A value of ``0`` or less is reported to clients as unlimited (JSON ``null``).',
			'Poll interval' - '``PollIntervalMs`` is the suggested client polling interval in milliseconds. A value of ``0`` or less omits the ``pollIntervalMs`` field (no suggestion).',
			'Threading' - 'Without multi-threading support (the ``threads`` flag is not set to ``supported``), each task round still runs to completion before the triggering request (``tools/call`` or ``tasks/update``) returns; the returned ``CreateTaskResult`` or acknowledgement simply reports the task''s current, possibly already terminal, state.'
		]
	]).

	:- public(task_policy/4).
	:- mode(task_policy(+atom, +list(pair), -integer, -integer), zero_or_one).
	:- info(task_policy/4, [
		comment is 'Decides whether a ``tools/call`` request for tool ``Name`` with ``Arguments`` (a list of ``ArgumentName-Value`` pairs) should be executed as an asynchronous task. Succeeding selects task execution and returns the task ``TTLms`` and ``PollIntervalMs``. Failure (including when the predicate is not defined) runs the tool call synchronously as usual.',
		argnames is ['Name', 'Arguments', 'TTLms', 'PollIntervalMs']
	]).

:- end_protocol.
