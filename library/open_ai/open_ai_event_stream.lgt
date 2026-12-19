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


:- object(open_ai_event_stream).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Small Server-Sent Events helpers used by OpenAI streaming endpoints.'
	]).

	:- public(event/2).
	:- mode(event(+atom, -compound), zero_or_one_or_error).
	:- info(event/2, [
		comment is 'Parses a single OpenAI event-stream frame atom into ``event(Name, Data)``. Unknown fields are ignored. Fails if the frame dispatches no event or is followed by additional records.',
		argnames is ['Frame', 'Event'],
		exceptions is [
			'``Frame`` is not an atom' - domain_error(open_ai_event_stream_frame, 'Frame')
		]
	]).

	:- public(frame/2).
	:- mode(frame(+compound, -atom), one_or_error).
	:- info(frame/2, [
		comment is 'Generates an event-stream frame atom from ``event(Name, Data)``.',
		argnames is ['Event', 'Frame'],
		exceptions is [
			'``Event`` is not an event-stream event term' - domain_error(open_ai_event_stream_event, 'Event')
		]
	]).

	event(Frame, event(Name, Data)) :-
		(	atom(Frame) ->
			http_sse::parse_event(Frame, event(Name, Data, _))
		;	domain_error(open_ai_event_stream_frame, Frame)
		).

	frame(Event, Frame) :-
		(	nonvar(Event), Event = event(Name, Data), atom(Name), atom(Data),
			\+ sub_atom(Name, _, _, _, '\r'),
			\+ sub_atom(Name, _, _, _, '\n') ->
			(	Name == none ->
				http_sse::generate_event(data(Data), DataFrame),
				atom_concat('event: none\n', DataFrame, Frame)
			;	http_sse::generate_event(Event, Frame)
			)
		;	domain_error(open_ai_event_stream_event, Event)
		).

:- end_object.
