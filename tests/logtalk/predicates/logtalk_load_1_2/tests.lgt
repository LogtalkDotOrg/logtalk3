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
		version is 1:10:0,
		author is 'Paulo Moura',
		date is 2026-12-29,
		comment is 'Unit tests for the logtalk_load/1-2 built-in predicates.'
	]).

	:- discontiguous([
		succeeds/1, throws/2
	]).

	:- private(reported_/1).
	:- dynamic(reported_/1).

	% logtalk_load/1

	throws(logtalk_load_1_1, error(instantiation_error, logtalk(logtalk_load(_), _))) :-
		logtalk_load(_).

	throws(logtalk_load_1_2, error(instantiation_error, logtalk(logtalk_load([_]), _))) :-
		logtalk_load([_]).

	throws(logtalk_load_1_3, error(type_error(source_file_name,1), logtalk(logtalk_load(1), _))) :-
		logtalk_load(1).

	throws(logtalk_load_1_4, error(type_error(source_file_name,1), logtalk(logtalk_load([1]), _))) :-
		logtalk_load([1]).

	throws(logtalk_load_1_5, error(type_error(source_file_name,a(1,2)), logtalk(logtalk_load(a(1,2)), _))) :-
		logtalk_load(a(1,2)).

	throws(logtalk_load_1_6, error(type_error(source_file_name,a(1,2)), logtalk(logtalk_load([a(1,2)]), _))) :-
		logtalk_load([a(1,2)]).

	throws(logtalk_load_1_7, error(existence_error(library, non_exisiting_library), logtalk(logtalk_load(non_exisiting_library(file)), _))) :-
		logtalk_load(non_exisiting_library(file)).

	throws(logtalk_load_1_8, error(existence_error(library, non_exisiting_library), logtalk(logtalk_load([non_exisiting_library(file)]), _))) :-
		logtalk_load([non_exisiting_library(file)]).

	throws(logtalk_load_1_9, error(existence_error(file, non_exisiting_file), logtalk(logtalk_load(non_exisiting_file), _))) :-
		logtalk_load(non_exisiting_file).

	throws(logtalk_load_1_10, error(existence_error(file, non_exisiting_file), logtalk(logtalk_load([non_exisiting_file]), _))) :-
		logtalk_load([non_exisiting_file]).

	succeeds(logtalk_load_1_11) :-
		logtalk_load(a1).

	succeeds(logtalk_load_1_12) :-
		logtalk_load(a2).

	succeeds(logtalk_load_1_13) :-
		logtalk_load(a3).

	succeeds(logtalk_load_1_14) :-
		logtalk_load(a4).

	succeeds(logtalk_load_1_15) :-
		logtalk_load('a5.b.c').

	succeeds(logtalk_load_1_16) :-
		logtalk_load('a6.b.c').

	succeeds(logtalk_load_1_17) :-
		logtalk_load('a7.b.c').

	succeeds(logtalk_load_1_18) :-
		logtalk_load('a8.b.c').

	succeeds(logtalk_load_1_19) :-
		logtalk_load('a9.foo').

	succeeds(logtalk_load_1_20) :-
		logtalk_load(a10).

	test(logtalk_load_1_21, true(Reported == [File])) :-
		^^file_path('clashing_entities.lgt', File),
		retractall(reported_(_)),
		\+ logtalk_load(clashing_entities),
		findall(Report, reported_(Report), Reported).

	% sub/loader.lgt loads ../parent.lgt, which in turn loads a2.logtalk
	test(logtalk_load_1_22, true(Parents == [Loader])) :-
		^^file_path('sub/loader.lgt', Loader),
		^^file_path('parent.lgt', File),
		logtalk_load(Loader),
		findall(Parent, logtalk::loaded_file_property(File, parent(Parent)), Parents).

	test(logtalk_load_1_23, true(logtalk::loaded_file_property(File, parent(Parent)))) :-
		^^file_path('parent.lgt', Parent),
		^^file_path('a2.logtalk', File),
		logtalk_load('sub/loader').

	succeeds(logtalk_load_1_24) :-
		^^file_path('a1.lgt', File),
		Goal = logtalk_load(File),
		call(Goal).

	test(logtalk_load_1_25, true(logtalk::loaded_file(File)), [
		setup((os::working_directory(Previous), create_object(Object, [], [public(run/0), dynamic(run/0)], []))),
		cleanup((os::change_directory(Previous), abolish_object(Object)))
	]) :-
		^^file_path(sub, Directory),
		^^file_path('sub/a1.lgt', File),
		Object::assertz((run :- logtalk_load(a1))),
		os::change_directory(Directory),
		Object::run.

	% logtalk_load/2

	throws(logtalk_load_2_1, error(instantiation_error, logtalk(logtalk_load(_,[]), _))) :-
		logtalk_load(_, []).

	throws(logtalk_load_2_2, error(instantiation_error, logtalk(logtalk_load([_],[]), _))) :-
		logtalk_load([_], []).

	throws(logtalk_load_2_3, error(type_error(source_file_name,1), logtalk(logtalk_load(1,[]), _))) :-
		logtalk_load(1, []).

	throws(logtalk_load_2_4, error(type_error(source_file_name,1), logtalk(logtalk_load([1],[]), _))) :-
		logtalk_load([1], []).

	throws(logtalk_load_2_5, error(type_error(source_file_name,a(1,2)), logtalk(logtalk_load(a(1,2),[]), _))) :-
		logtalk_load(a(1,2), []).

	throws(logtalk_load_2_6, error(type_error(source_file_name,a(1,2)), logtalk(logtalk_load([a(1,2)],[]), _))) :-
		logtalk_load([a(1,2)], []).

	throws(logtalk_load_2_7, error(existence_error(library, non_exisiting_library), logtalk(logtalk_load(non_exisiting_library(file),[]), _))) :-
		logtalk_load(non_exisiting_library(file), []).

	throws(logtalk_load_2_8, error(existence_error(library, non_exisiting_library), logtalk(logtalk_load([non_exisiting_library(file)],[]), _))) :-
		logtalk_load([non_exisiting_library(file)], []).

	throws(logtalk_load_2_9, error(existence_error(file, non_exisiting_file), logtalk(logtalk_load(non_exisiting_file,[]), _))) :-
		logtalk_load(non_exisiting_file, []).

	throws(logtalk_load_2_10, error(existence_error(file, non_exisiting_file), logtalk(logtalk_load([non_exisiting_file],[]), _))) :-
		logtalk_load([non_exisiting_file], []).

	throws(logtalk_load_2_11, error(instantiation_error, logtalk(logtalk_load([],_), _))) :-
		logtalk_load([], _).

	throws(logtalk_load_2_12, error(instantiation_error, logtalk(logtalk_load([],[_]), _))) :-
		logtalk_load([], [_]).

	throws(logtalk_load_2_13, error(type_error(list,1), logtalk(logtalk_load([],1), _))) :-
		logtalk_load([], 1).

	throws(logtalk_load_2_14, error(type_error(compound,1), logtalk(logtalk_load([],[1]), _))) :-
		logtalk_load([], [1]).

	throws(logtalk_load_2_15, error(domain_error(compiler_flag,a(1,2)), logtalk(logtalk_load([],[a(1,2)]), _))) :-
		logtalk_load([], [a(1,2)]).

	throws(logtalk_load_2_16, error(domain_error(flag_value,portability+invalid_value), logtalk(logtalk_load([],[portability(invalid_value)]), _))) :-
		logtalk_load([], [portability(invalid_value)]).

	throws(logtalk_load_2_17, error(permission_error(modify,flag,threads), logtalk(logtalk_load([],[threads(supported)]), _))) :-
		logtalk_load([], [threads(supported)]).

	succeeds(logtalk_load_2_18) :-
		logtalk_load(a1, []).

	succeeds(logtalk_load_2_19) :-
		logtalk_load(a2, []).

	succeeds(logtalk_load_2_20) :-
		logtalk_load(a3, []).

	succeeds(logtalk_load_2_21) :-
		logtalk_load(a4, []).

	succeeds(logtalk_load_2_22) :-
		logtalk_load('a5.b.c', []).

	succeeds(logtalk_load_2_23) :-
		logtalk_load('a6.b.c', []).

	succeeds(logtalk_load_2_24) :-
		logtalk_load('a7.b.c', []).

	succeeds(logtalk_load_2_25) :-
		logtalk_load('a8.b.c', []).

	succeeds(logtalk_load_2_26) :-
		logtalk_load('a9.foo', []).

	succeeds(logtalk_load_2_27) :-
		logtalk_load(a10, []).

	% recompiling the caller must bind the inherited message to its new definition
	test(logtalk_load_2_28, true(After == second)) :-
		create_logtalk_flag(static_binding_parent, first, []),
		Flags = [optimize(on), complements(deny), reload(always), clean(on)],
		logtalk_load(static_binding_parents, Flags),
		logtalk_load(static_binding_hierarchy, [static_binding_parent(first)| Flags]),
		logtalk_load(static_binding_client, Flags),
		{static_binding_client::value(Before)},
		Before == first,
		logtalk_load(static_binding_hierarchy, [static_binding_parent(second)| Flags]),
		logtalk_load(static_binding_client, Flags),
		{static_binding_client::value(After)}.

	% both old objects must be gone when the first redefinition is reported
	test(logtalk_load_2_29, true(Reported == [first_parent, second_parent])) :-
		Flags = [reload(always), clean(on)],
		logtalk_load(static_binding_parents, Flags),
		retractall(reported_(_)),
		logtalk_load(static_binding_parents, Flags),
		setof(Parent, reported_(Parent), Reported).

	% a clash later in the file must leave the earlier object's registration intact
	test(logtalk_load_2_30, true(Reported == [File, File])) :-
		logtalk_load(static_binding_parents, [reload(always), clean(on)]),
		^^file_path('clashing_entities.lgt', File),
		retractall(reported_(_)),
		current_logtalk_flag(source_data, SourceData),
		(SourceData == on -> Override = off; Override = on),
		Flags = [source_data(Override), clean(off)],
		\+ logtalk_load(clashing_entities, Flags),
		current_logtalk_flag(source_data, SourceData),
		current_object(first_parent),
		{first_parent::value(first)},
		% retrying must report the same clash
		\+ logtalk_load(clashing_entities, Flags),
		findall(Report, reported_(Report), Reported).

	test(logtalk_load_2_31, true(Flags1-Flags2 == Options-Options)) :-
		object_property(tests, file(_, Directory)),
		Options = [optimize(on), relative_to(Directory), clean(on)],
		logtalk_load([a1, a2], Options),
		^^file_path('a1.lgt', File1),
		^^file_path('a2.logtalk', File2),
		logtalk::loaded_file_property(File1, flags(Flags1)),
		logtalk::loaded_file_property(File2, flags(Flags2)).

	test(logtalk_load_2_32, true(Flags == Options)) :-
		object_property(tests, file(_, Directory)),
		Options = [relative_to(Directory), clean(on)],
		logtalk_load(a1, Options),
		^^file_path('a1.lgt', File),
		logtalk::loaded_file_property(File, flags(Flags)).

	% an exception during compilation must not prevent a subsequent load
	succeeds(logtalk_load_2_33) :-
		catch(
			(logtalk_load(a1, [clean(on)]), fail),
			compilation_interrupted,
			true
		),
		logtalk_load(a1).

	:- if(current_logtalk_flag(engines, supported)).

		:- threaded.

		% reloading must destroy engines for all parameter values and leave the caller's engine alone
		test(logtalk_load_2_34, true(Running == []), [cleanup(threaded_engine_destroy(tag))]) :-
			Flags = [reload(always), clean(on)],
			logtalk_load(engine_owner, Flags),
			threaded_engine_create(caller, true, tag),
			{engine_owner(one)::start(One)},
			{engine_owner(two)::start(Two)},
			logtalk_load(engine_owner, Flags),
			threaded_engine_next(tag, caller),
			\+ (engine_owner(_)<<threaded_engine(_)),
			findall(Id, (thread_property(Id, status(running)), (Id == One; Id == Two)), Running).

	:- endif.

	test(logtalk_load_2_35, true(logtalk::loaded_file_property(File, flags(Options)))) :-
		^^file_path('sub/a1.lgt', File),
		^^file_path(sub, Directory),
		Options = [relative_to(Directory), reload(always)],
		logtalk_load(a1, Options).

	test(logtalk_load_2_36, true(logtalk::loaded_file_property(File, parent(Loader))), [
		setup(os::working_directory(Previous)),
		cleanup(os::change_directory(Previous))
	]) :-
		^^file_path('a1.lgt', File),
		^^file_path('sub/load_a1.lgt', Loader),
		object_property(tests, file(_, Directory)),
		os::change_directory(Directory),
		logtalk_load(Loader, [reload(always)]).

	test(logtalk_load_2_37, true(Flags == Options)) :-
		^^file_path(sub, Directory),
		^^file_path('sub/a1.lgt', File),
		Options = [relative_to(Directory), optimize(on), reload(always)],
		Goal = logtalk_load(a1, Options),
		call(Goal),
		logtalk::loaded_file_property(File, flags(Flags)).

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(compiling_file(_, [clean(on)]), silent(compiling), core, _) :-
		logtalk_load_context(basename, 'a1.lgt'),
		throw(compilation_interrupted).

	logtalk::message_hook(compiler_error(File, _, permission_error(modify, protocol, monitoring)), error, core, _) :-
		assertz(reported_(File)).

	logtalk::message_hook(redefining_entity(object, Parent), comment(loading), core, _) :-
		(Parent == first_parent; Parent == second_parent),
		\+ current_object(first_parent),
		\+ current_object(second_parent),
		assertz(reported_(Parent)).

:- end_object.
