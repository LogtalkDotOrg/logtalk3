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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:4:0,
		author is 'Paulo Moura',
		date is 2026-12-28,
		comment is 'Unit tests for the initialization/1 built-in directive.'
	]).

	:- private(init_context_/3).
	:- dynamic(init_context_/3).

	% allow declaring new predicates at runtime
	:- set_logtalk_flag(dynamic_declarations, allow).
	% avoid distracting warnings
	:- set_logtalk_flag(missing_directives, silent).
	:- set_logtalk_flag(unknown_predicates, silent).

	% multiple initialization/1 directives must be executed in order
	:- initialization(assertz(foo(1))).
	:- initialization(assertz(foo(2))).
	:- initialization(assertz(foo(3))).

	:- initialization((
		this(This), self(Self), sender(Sender),
		assertz(init_context_(This, Self, Sender))
	)).

	% verify that the foo/1 predicate is known
	test(initialization_1_01, true) :-
		current_predicate(foo/1).

	% verify that the foo/1 predicate is declared private
	test(initialization_1_02, true) :-
		predicate_property(foo(_), private).

	% verify that the foo/1 predicate is declared dynamic
	test(initialization_1_03, true) :-
		predicate_property(foo(_), (dynamic)).

	% verify initialization/1 directives goal execution order
	test(initialization_1_04, true(L == [1, 2, 3])) :-
		findall(X, foo(X), L).

	% test multiple initialization/1 directives in dynamically created objects
	test(initialization_1_05, true(L == [1, 2, 3])) :-
		create_object(Object, [], [
			public(o/1), dynamic(o/1),
			initialization(assertz(o(1))), initialization(assertz(o(2))), initialization(assertz(o(3)))
		], []),
		findall(N, Object::o(N), L).

	test(initialization_1_06, true([This, Self, Sender] == [tests, tests, tests])) :-
		init_context_(This, Self, Sender).

	test(initialization_1_07, true([This, Self, Sender] == [Object, Object, Object])) :-
		create_object(Object, [], [
			public(init_context_/3),
			dynamic(init_context_/3),
			initialization((
				this(T), self(S), sender(R),
				assertz(init_context_(T, S, R))
			))
		], []),
		Object::init_context_(This, Self, Sender),
		abolish_object(Object).

:- end_object.
