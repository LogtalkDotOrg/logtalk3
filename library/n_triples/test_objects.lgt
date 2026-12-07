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


:- object(nt_test_handler,
	implements(rdf_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Handler used for testing the parsing events.'
	]).

	:- public(events/1).

	:- private(event_/1).
	:- dynamic(event_/1).

	events(Events) :-
		findall(Event, event_(Event), Events).

	reset :-
		retractall(event_(_)).

	:- public(reset/0).

	begin :-
		reset,
		assertz(event_(begin)).

	statement(Statement) :-
		assertz(event_(statement(Statement))).

	graph(Name) :-
		assertz(event_(graph(Name))).

	version(Version) :-
		assertz(event_(version(Version))).

	base(IRI) :-
		assertz(event_(base(IRI))).

	prefix(Prefix, Namespace) :-
		assertz(event_(prefix(Prefix, Namespace))).

	end :-
		assertz(event_(end)).

:- end_object.


:- object(nt_count_handler,
	implements(rdf_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Handler used for testing the parsing of large documents: it only counts the statements.'
	]).

	:- public(count/1).

	:- private(count_/1).
	:- dynamic(count_/1).

	count(Count) :-
		count_(Count).

	begin :-
		retractall(count_(_)),
		assertz(count_(0)).

	statement(_) :-
		retract(count_(Count0)),
		Count is Count0 + 1,
		assertz(count_(Count)).

	graph(_).

	version(_).

	base(_).

	prefix(_, _).

	end.

:- end_object.
