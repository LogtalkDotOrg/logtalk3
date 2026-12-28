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


:- include('file.pl').


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:9:0,
		author is 'Paulo Moura',
		date is 2026-12-28,
		comment is 'Unit tests for the include/1 built-in directive.'
	]).

	:- uses(os, [decompose_file_name/4]).
	:- uses(list, [memberchk/2]).

	:- include('file.pl').

	test(include_1_01, true(Xs == [1, 2, 3])) :-
		findall(X, {a(X)}, Xs).

	test(include_1_02, true(Xs == [1, 2, 3])) :-
		findall(X, {b(_, X)}, Xs).

	test(include_1_03, false) :-
		{current_predicate(c/3)}.

	test(include_1_04, true(Xs == [1, 2, 3])) :-
		findall(X, a(X), Xs).

	test(include_1_05, true(Xs == [1, 2, 3])) :-
		findall(X, b(_, X), Xs).

	test(include_1_06, true(Pairs == [a-b, b-c, c-d])) :-
		findall(X-Y, foo(X,Y), Pairs).

	test(include_1_07, false) :-
		current_predicate(c/3).

	% test multiple initialization/1 directives
	% in main file and in the included files

	test(include_1_08, true) :-
		main<<a,
		main<<i(main_1).

	test(include_1_09, true) :-
		main<<a,
		main<<i(main_2).

	test(include_1_10, true) :-
		main<<b,
		main<<i(include_1_1).

	test(include_1_11, true) :-
		main<<b,
		main<<i(include_1_2).

	test(include_1_12, true) :-
		main<<c,
		main<<i(include_2).

	% test multiple initialization/1 directives order

	test(include_1_13, true(Args == [main_1,include_1_1,include_2,include_1_2,main_2])) :-
		findall(Arg, main<<i(Arg), Args).

	% test reflection API

	test(include_1_14, true) :-
		object_property(main, declares(b/0, Properties)),
		memberchk(include(Include1), Properties),
		object_property(main, file(_,Directory)),
		decompose_file_name(Include1, Directory, include_1, '.pl').

	test(include_1_15, true) :-
		object_property(main, declares(b/0, Properties)),
		memberchk(line_count(Line), Properties),
		integer(Line).

	test(include_1_16, true) :-
		object_property(main, defines(b/0, Properties)),
		memberchk(include(Include1), Properties),
		object_property(main, file(_,Directory)),
		decompose_file_name(Include1, Directory, include_1, '.pl').

	test(include_1_17, true) :-
		object_property(main, defines(b/0, Properties)),
		memberchk(line_count(Line), Properties),
		integer(Line).

	test(include_1_18, true) :-
		object_property(main, declares(c/0, Properties)),
		memberchk(include(Include2), Properties),
		object_property(main, file(_,Directory)),
		decompose_file_name(Include2, Directory, include_2, '.pl').

	test(include_1_19, true) :-
		object_property(main, declares(c/0, Properties)),
		memberchk(line_count(Line), Properties),
		integer(Line).

	test(include_1_20, true) :-
		object_property(main, defines(c/0, Properties)),
		memberchk(include(Include2), Properties),
		object_property(main, file(_,Directory)),
		decompose_file_name(Include2, Directory, include_2, '.pl').

	test(include_1_21, true) :-
		object_property(main, defines(c/0, Properties)),
		memberchk(line_count(Line), Properties),
		integer(Line).

	% tests for conditional compilation directives in included files

	test(include_1_22, false) :-
		object_property(main, defines(bar/0, _)).

	test(include_1_23, true) :-
		object_property(main, defines(baz/0, Properties)),
		memberchk(line_count(Line), Properties),
		integer(Line).

	% other tests

	test(include_1_24, true(X == 1)) :-
		{plain_1(X)}.

	test(include_1_25, true(X == 1)) :-
		{up::plain_1(X)}.

	test(include_1_26, true(X == 1)) :-
		{plain_2(X)}.

	test(include_1_27, true(X == 1)) :-
		{sub::plain_2(X)}.

	% handling of dynamic/1 directives in included files

	test(include_1_28, false) :-
		dyn << bar(_).

	test(include_1_29, false) :-
		create_object(Object, [], [set_logtalk_flag(context_switching_calls,allow), include('include_3.pl')], []),
		Object << bar(_).

	test(include_1_30, error(_)) :-
		create_object(_, [], [include('broken.pl')], []).

	test(include_1_31, error(_)) :-
		create_category(_, [], [include('broken.pl')], []).

	test(include_1_32, error(_)) :-
		create_protocol(_, [], [include('broken.pl')]).

	test(include_1_33, error(domain_error(directive, object/1))) :-
		create_object(_, [], [include('main.lgt')], []).

	% up.lgt exists only in down/. A failed nested include must not cause
	% a subsequent logtalk_load(up) call to search that directory

	test(include_1_34, error(existence_error(file, up))) :-
		\+ logtalk_load(nested_file),
		logtalk_load(up).

	test(include_1_35, error(existence_error(file, up))) :-
		\+ logtalk_load(nested_entity),
		logtalk_load(up).

	% the cycle between the two included files does not involve the main file
	test(include_1_37, false) :-
		logtalk_compile(cycle).

	test(include_1_38, error(permission_error(include, file, '../cycle_a.pl'))) :-
		create_object(_, [], [include('cycle_a.pl')], []).

	test(include_1_39, true(Xs == [1, 1]), [cleanup(abolish_object(Object))]) :-
		Include = include('one/two/plain_1.pl'),
		create_object(Object, [], [public(plain_1/1), Include, Include], []),
		findall(X, Object::plain_1(X), Xs).

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		sub_atom(File, _, _, 0, '/broken.pl').
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		sub_atom(File, _, _, 0, '/cycle_b.pl').

:- end_object.
