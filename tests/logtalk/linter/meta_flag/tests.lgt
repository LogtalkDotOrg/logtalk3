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
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-18,
		comment is 'Unit tests for the scope of the linter meta-flag.'
	]).

	:- private(warned_/1).
	:- dynamic(warned_/1).

	:- private(previous_singletons_/1).
	:- dynamic(previous_singletons_/1).

	setup :-
		current_logtalk_flag(singleton_variables, Value),
		assertz(previous_singletons_(Value)).

	cleanup :-
		retract(previous_singletons_(Value)),
		set_logtalk_flag(singleton_variables, Value),
		retractall(warned_(_)).

	test(linter_meta_flag_01, true(Warnings == [linter_entity_directive])) :-
		load_with_flags(warning, [linter(off)], Warnings).

	test(linter_meta_flag_02, true(Warnings == [linter_entity_directive])) :-
		load_with_flags(warning, [linter(off), optimize(on)], Warnings).

	test(linter_meta_flag_03, true(Warnings == [linter_entity_directive])) :-
		load_with_flags(warning, [debug(on), linter(off)], Warnings).

	test(linter_meta_flag_04, true(Warnings == [linter_file_options, linter_entity_directive, linter_next_entity])) :-
		load_with_flags(silent, [linter(on)], Warnings).

	test(linter_meta_flag_05, true(Warnings == [linter_file_options, linter_entity_directive, linter_next_entity])) :-
		load_with_flags(silent, [singleton_variables(warning), linter(off)], Warnings).

	test(linter_meta_flag_06, true(Warnings == [linter_before_file_directive])) :-
		set_logtalk_flag(singleton_variables, warning),
		retractall(warned_(_)),
		logtalk_compile(test_file_directive, [linter(on), clean(on)]),
		findall(Entity, warned_(Entity), Warnings),
		current_logtalk_flag(singleton_variables, warning).

	test(linter_meta_flag_07, true(FromWarning == FromSilent)) :-
		load_with_flags(warning, [linter(default)], FromWarning),
		load_with_flags(silent, [linter(default)], FromSilent).

	load_with_flags(Session, Flags, Warnings) :-
		set_logtalk_flag(singleton_variables, Session),
		retractall(warned_(_)),
		logtalk_load(test_entities, [reload(always), clean(on)| Flags]),
		findall(Entity, warned_(Entity), Warnings),
		current_logtalk_flag(singleton_variables, Session).

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(singleton_variables(_, _, object, Entity, _, p(_)), warning(singleton_variables), core, _) :-
		assertz(warned_(Entity)).

:- end_object.
