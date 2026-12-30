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
		version is 1:6:0,
		author is 'Paulo Moura',
		date is 2026-12-29,
		comment is 'Unit tests for the logtalk_compile/1-2 built-in predicates.'
	]).

	:- discontiguous([
		succeeds/1, throws/2
	]).

	% logtalk_compile/1

	throws(logtalk_compile_1_1, error(instantiation_error, logtalk(logtalk_compile(_), _))) :-
		logtalk_compile(_).

	throws(logtalk_compile_1_2, error(instantiation_error, logtalk(logtalk_compile([_]), _))) :-
		logtalk_compile([_]).

	throws(logtalk_compile_1_3, error(type_error(source_file_name,1), logtalk(logtalk_compile(1), _))) :-
		logtalk_compile(1).

	throws(logtalk_compile_1_4, error(type_error(source_file_name,1), logtalk(logtalk_compile([1]), _))) :-
		logtalk_compile([1]).

	throws(logtalk_compile_1_5, error(type_error(source_file_name,a(1,2)), logtalk(logtalk_compile(a(1,2)), _))) :-
		logtalk_compile(a(1,2)).

	throws(logtalk_compile_1_6, error(type_error(source_file_name,a(1,2)), logtalk(logtalk_compile([a(1,2)]), _))) :-
		logtalk_compile([a(1,2)]).

	throws(logtalk_compile_1_7, error(existence_error(library, non_exisiting_library), logtalk(logtalk_compile(non_exisiting_library(file)), _))) :-
		logtalk_compile(non_exisiting_library(file)).

	throws(logtalk_compile_1_8, error(existence_error(library, non_exisiting_library), logtalk(logtalk_compile([non_exisiting_library(file)]), _))) :-
		logtalk_compile([non_exisiting_library(file)]).

	throws(logtalk_compile_1_9, error(existence_error(file, non_exisiting_file), logtalk(logtalk_compile(non_exisiting_file), _))) :-
		logtalk_compile(non_exisiting_file).

	throws(logtalk_compile_1_10, error(existence_error(file, non_exisiting_file), logtalk(logtalk_compile([non_exisiting_file]), _))) :-
		logtalk_compile([non_exisiting_file]).

	succeeds(logtalk_compile_1_11) :-
		logtalk_compile(a1).

	succeeds(logtalk_compile_1_12) :-
		logtalk_compile(a2).

	succeeds(logtalk_compile_1_13) :-
		logtalk_compile(a3).

	succeeds(logtalk_compile_1_14) :-
		logtalk_compile(a4).

	succeeds(logtalk_compile_1_15) :-
		logtalk_compile('a5.b.c').

	succeeds(logtalk_compile_1_16) :-
		logtalk_compile('a6.b.c').

	succeeds(logtalk_compile_1_17) :-
		logtalk_compile('a7.b.c').

	succeeds(logtalk_compile_1_18) :-
		logtalk_compile('a8.b.c').

	succeeds(logtalk_compile_1_19) :-
		logtalk_compile('a9.foo').

	succeeds(logtalk_compile_1_20) :-
		logtalk_compile(a10).

	test(logtalk_compile_1_21, true(Path == Expected)) :-
		^^file_path('relative/a3.pl', Expected),
		logtalk_compile('relative/include_file'),
		retract(included_(Path)).

	succeeds(logtalk_compile_1_22) :-
		^^file_path('a1.lgt', File),
		Goal = logtalk_compile(File),
		call(Goal).

	% logtalk_compile/2

	throws(logtalk_compile_2_1, error(instantiation_error, logtalk(logtalk_compile(_,[]), _))) :-
		logtalk_compile(_, []).

	throws(logtalk_compile_2_2, error(instantiation_error, logtalk(logtalk_compile([_],[]), _))) :-
		logtalk_compile([_], []).

	throws(logtalk_compile_2_3, error(type_error(source_file_name,1), logtalk(logtalk_compile(1,[]), _))) :-
		logtalk_compile(1, []).

	throws(logtalk_compile_2_4, error(type_error(source_file_name,1), logtalk(logtalk_compile([1],[]), _))) :-
		logtalk_compile([1], []).

	throws(logtalk_compile_2_5, error(type_error(source_file_name,a(1,2)), logtalk(logtalk_compile(a(1,2),[]), _))) :-
		logtalk_compile(a(1,2), []).

	throws(logtalk_compile_2_6, error(type_error(source_file_name,a(1,2)), logtalk(logtalk_compile([a(1,2)],[]), _))) :-
		logtalk_compile([a(1,2)], []).

	throws(logtalk_compile_2_7, error(existence_error(library, non_exisiting_library), logtalk(logtalk_compile(non_exisiting_library(file),[]), _))) :-
		logtalk_compile(non_exisiting_library(file), []).

	throws(logtalk_compile_2_8, error(existence_error(library, non_exisiting_library), logtalk(logtalk_compile([non_exisiting_library(file)],[]), _))) :-
		logtalk_compile([non_exisiting_library(file)], []).

	throws(logtalk_compile_2_9, error(existence_error(file, non_exisiting_file), logtalk(logtalk_compile(non_exisiting_file,[]), _))) :-
		logtalk_compile(non_exisiting_file, []).

	throws(logtalk_compile_2_10, error(existence_error(file, non_exisiting_file), logtalk(logtalk_compile([non_exisiting_file],[]), _))) :-
		logtalk_compile([non_exisiting_file], []).

	throws(logtalk_compile_2_11, error(instantiation_error, logtalk(logtalk_compile([],_), _))) :-
		logtalk_compile([], _).

	throws(logtalk_compile_2_12, error(instantiation_error, logtalk(logtalk_compile([],[_]), _))) :-
		logtalk_compile([], [_]).

	throws(logtalk_compile_2_13, error(type_error(list,1), logtalk(logtalk_compile([],1), _))) :-
		logtalk_compile([], 1).

	throws(logtalk_compile_2_14, error(type_error(compound,1), logtalk(logtalk_compile([],[1]), _))) :-
		logtalk_compile([], [1]).

	throws(logtalk_compile_2_15, error(domain_error(compiler_flag,a(1,2)), logtalk(logtalk_compile([],[a(1,2)]), _))) :-
		logtalk_compile([], [a(1,2)]).

	throws(logtalk_compile_2_16, error(domain_error(flag_value,portability+invalid_value), logtalk(logtalk_compile([],[portability(invalid_value)]), _))) :-
		logtalk_compile([], [portability(invalid_value)]).

	throws(logtalk_compile_2_17, error(permission_error(modify,flag,threads), logtalk(logtalk_compile([],[threads(supported)]), _))) :-
		logtalk_compile([], [threads(supported)]).

	succeeds(logtalk_compile_2_18) :-
		logtalk_compile(a1, []).

	succeeds(logtalk_compile_2_19) :-
		logtalk_compile(a2, []).

	succeeds(logtalk_compile_2_20) :-
		logtalk_compile(a3, []).

	succeeds(logtalk_compile_2_21) :-
		logtalk_compile(a4, []).

	succeeds(logtalk_compile_2_22) :-
		logtalk_compile('a5.b.c', []).

	succeeds(logtalk_compile_2_23) :-
		logtalk_compile('a6.b.c', []).

	succeeds(logtalk_compile_2_24) :-
		logtalk_compile('a7.b.c', []).

	succeeds(logtalk_compile_2_25) :-
		logtalk_compile('a8.b.c', []).

	succeeds(logtalk_compile_2_26) :-
		logtalk_compile('a9.foo', []).

	succeeds(logtalk_compile_2_27) :-
		logtalk_compile(a10, []).

	test(logtalk_compile_2_28, true(Optimize-Flags == on-Options)) :-
		^^file_path(relative, Directory),
		Options = [optimize(on), relative_to(Directory), clean(on)],
		logtalk_compile(relative_source, Options),
		retract(compilation_(Optimize, Flags)).

	test(logtalk_compile_2_29, true(Path == Expected)) :-
		^^file_path(relative, Directory),
		^^file_path('relative/a3.pl', Expected),
		logtalk_compile(include_entity, [relative_to(Directory), clean(on)]),
		retract(included_(Path)).

	test(logtalk_compile_2_30, true(Path == Expected)) :-
		^^file_path('relative/a3.pl', Expected),
		logtalk_load(build, [reload(always)]),
		retract(compiled_(Path)).

	test(logtalk_compile_2_31, true(Path == Expected)) :-
		^^file_path(relative, Directory),
		^^file_path('relative/a3.pl', Expected),
		Goal = logtalk_compile(a3, [relative_to(Directory), clean(on)]),
		call(Goal),
		retract(compiled_(Path)).

	test(logtalk_compile_2_32, true(Flags == Options), [
		setup(create_object(Object, [], [public(run/1)], [(run(Opts) :- logtalk_compile(relative_source, Opts))])),
		cleanup(abolish_object(Object))
	]) :-
		^^file_path(relative, Directory),
		Options = [relative_to(Directory), clean(on)],
		Object::run(Options),
		retract(compilation_(_, Flags)).

	:- private(compiled_/1).
	:- dynamic(compiled_/1).

	:- private(compilation_/2).
	:- dynamic(compilation_/2).

	:- private(included_/1).
	:- dynamic(included_/1).

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(compiling_file(Path, [relative_to(_), clean(on)]), silent(compiling), core, _) :-
		logtalk_load_context(basename, 'a3.pl'),
		assertz(compiled_(Path)).

	logtalk::message_hook(compiling_file(_, _), silent(compiling), core, _) :-
		logtalk_load_context(basename, 'relative_source.lgt'),
		current_logtalk_flag(optimize, Optimize),
		logtalk_load_context(flags, Flags),
		assertz(compilation_(Optimize, Flags)).

	logtalk::message_hook(compiling_file(Path, []), silent(compiling), core, _) :-
		logtalk_load_context(source, Source),
		Path \== Source,
		assertz(included_(Path)).

:- end_object.
