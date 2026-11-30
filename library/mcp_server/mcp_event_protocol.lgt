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


:- protocol(mcp_event_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-11-30,
		comment is 'Optional protocol for the MCP Events extension (``io.modelcontextprotocol/events``, SEP-3415) used by the MCP 2026-07-28 specification. This library currently implements only the **poll** delivery mode (``events/list`` and ``events/poll``). Push and webhook modes are not offered. An application that implements this protocol and declares ``events`` in ``capabilities/1`` advertises event types whose ``delivery`` list includes ``poll``.',
		remarks is [
			'Descriptors' - '``events/1`` returns a list of ``event(Name, Description, Delivery, InputSchema, PayloadSchema)`` or ``event(Name, Description, Delivery, InputSchema, PayloadSchema, Meta)`` terms. ``Delivery`` is a list of mode atoms; the adapter only advertises ``poll`` even if other modes are listed. ``InputSchema`` and ``PayloadSchema`` are curly-term JSON Schema objects.',
			'Poll' - '``event_poll/5`` is called for each ``events/poll`` request. ``Cursor`` is ``null`` (start from now) or an opaque atom from a previous response. ``Options`` is a list that may include ``max_age_ms(N)`` and ``max_events(N)``. The result is ``poll_result(Occurrences, Cursor, Truncated, HasMore, NextPollMs)`` where each occurrence is ``event_occurrence(EventId, Name, Timestamp, Data)`` or ``event_occurrence(EventId, Name, Timestamp, Data, Meta)``.',
			'Stateless' - 'The adapter holds no per-client poll subscription state. Cursors and retention are entirely application-defined.'
		]
	]).

	:- public(events/1).
	:- mode(events(-list), one).
	:- info(events/1, [
		comment is 'Returns the list of published event type descriptors.',
		argnames is ['EventDescriptors']
	]).

	:- public(event_poll/5).
	:- mode(event_poll(+atom, +list(pair), +nonvar, +list, -nonvar), zero_or_one).
	:- info(event_poll/5, [
		comment is 'Polls for occurrences of event type ``Name`` with subscription ``Arguments`` (``Name-Value`` pairs) and opaque ``Cursor`` (``null`` means start from now). ``Options`` may include ``max_age_ms(NonNeg)`` and ``max_events(PositiveInteger)``. On success, unifies ``Result`` with ``poll_result(Occurrences, NextCursor, Truncated, HasMore, NextPollMs)``. Failure means the event type is unknown or the cursor/arguments are rejected (adapter maps to ``-32602``).',
		argnames is ['Name', 'Arguments', 'Cursor', 'Options', 'Result']
	]).

:- end_protocol.
