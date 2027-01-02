%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2017-2027 Paulo Moura <pmoura@logtalk.org>
%  SPDX-FileCopyrightText: 2017 Ebrahim Azarisooreh <ebrahim.azarisooreh@gmail.com>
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


% record the libraries and entities selected by the default scans
:- object(rlibrary_test_metric,
	extends(code_metrics)).

	:- public([scanned_libraries/2, scanned_entities/2]).
	:- private(scanned/1).
	:- dynamic(scanned/1).

	scanned_libraries(Options, Libraries) :-
		retractall(scanned(_)),
		::rlibrary(tools, Options),
		findall(Library, retract(scanned(Library)), Libraries).

	scanned_entities(Options, Entities) :-
		retractall(scanned(_)),
		::all(Options),
		findall(Entity, retract(scanned(Entity)), Entities).

	process_library(Library, _) :-
		assertz(scanned(Library)).

	process_entity(_, Entity) :-
		assertz(scanned(Entity)).

:- end_object.


:- object(code_metrics_tests,
	extends(lgtunit)).

	:- info([
		version is 0:10:0,
		author is 'Ebrahim Azarisooreh',
		date is 2027-01-02,
		comment is 'Unit tests for code metrics framework.'
	]).

	cover(code_metric).
	cover(code_metrics_utilities).
	cover(code_metrics).

	:- uses(code_metrics, [
		rlibrary/1,
		library/1,
		rdirectory/1,
		directory/1,
		file/1,
		entity/1
	]).

	test(code_metrics_entity, deterministic) :-
		entity(obj_c).

	test(code_metrics_file, deterministic) :-
		object_property(logtalk, file(File)),
		file(File).

	test(code_metrics_library, deterministic) :-
		library(options).

	test(code_metrics_rlibrary, deterministic) :-
		rlibrary(options).

	test(code_metrics_rlibrary_exclude_child, deterministic) :-
		rlibrary_test_metric::scanned_libraries([exclude_libraries([code_metrics])], Libraries),
		list::memberchk(tools, Libraries),
		list::memberchk(lgtunit, Libraries),
		\+ list::member(code_metrics, Libraries).

	test(code_metrics_rlibrary_exclude_parent, deterministic) :-
		rlibrary_test_metric::scanned_libraries([exclude_libraries([tools])], Libraries),
		list::memberchk(tools, Libraries),
		list::memberchk(code_metrics, Libraries).

	test(code_metrics_rlibrary_exclude_directory, deterministic) :-
		logtalk::expand_library_path(code_metrics, Directory),
		rlibrary_test_metric::scanned_libraries([exclude_directories([Directory])], Libraries),
		list::memberchk(tools, Libraries),
		list::memberchk(lgtunit, Libraries),
		\+ list::member(code_metrics, Libraries).

	test(code_metrics_rlibrary_aliases, deterministic(list::length(Aliases, 1)), [
		cleanup({retractall(logtalk_library_path(metric_test_alias, _))})
	]) :-
		logtalk::expand_library_path(lgtunit, Directory),
		{asserta(logtalk_library_path(metric_test_alias, Directory))},
		rlibrary_test_metric::scanned_libraries([], Libraries),
		findall(Alias, (list::member(Alias, Libraries), logtalk::expand_library_path(Alias, Directory)), Aliases),
		rlibrary_test_metric::scanned_libraries([exclude_libraries([lgtunit])], Filtered),
		list::memberchk(metric_test_alias, Filtered).

	test(code_metrics_rlibrary_score_aliases, deterministic(Recursive == Score), [
		cleanup({retractall(logtalk_library_path(metric_test_alias, _))})
	]) :-
		logtalk::expand_library_path(options, Directory),
		{asserta(logtalk_library_path(metric_test_alias, Directory))},
		noc_metric::library_score(options, Score),
		noc_metric::rlibrary_score(options, Recursive).

	test(code_metrics_directory, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		directory(Directory).

	test(code_metrics_rdirectory, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		rdirectory(Directory).

	% check selection without running every metric on every loaded entity
	test(code_metrics_all, deterministic) :-
		rlibrary_test_metric::scanned_entities([], Entities),
		list::memberchk(expert_system, Entities),
		list::memberchk(metric_sender(_), Entities),
		list::memberchk(metric_updater(_), Entities),
		list::memberchk(cat_a, Entities),
		list::memberchk(prot_a, Entities).

	test(code_metrics_all_exclude_directory, deterministic) :-
		object_property(expert_system, file(_, Directory)),
		rlibrary_test_metric::scanned_entities([exclude_directories([Directory])], Entities),
		list::memberchk(noc_metric, Entities),
		list::memberchk(user, Entities),
		\+ list::member(expert_system, Entities),
		\+ list::member(cat_a, Entities),
		\+ list::member(prot_a, Entities).

	test(code_metrics_all_exclude_file, deterministic) :-
		object_property(obj_a, file(File)),
		rlibrary_test_metric::scanned_entities([exclude_files([File])], Entities),
		list::memberchk(expert_system, Entities),
		list::memberchk(user, Entities),
		\+ list::member(metric_sender(_), Entities),
		\+ list::member(cat_a, Entities),
		\+ list::member(prot_a, Entities).

	test(code_metrics_all_exclude_module, deterministic) :-
		rlibrary_test_metric::scanned_entities([exclude_files([metric_test_module])], Entities),
		list::memberchk(obj_a, Entities),
		\+ list::member(metric_test_module, Entities).

	test(code_metrics_all_exclude_entities, deterministic) :-
		Options = [exclude_entities([metric_sender(_), metric_updater(_), cat_a])],
		rlibrary_test_metric::scanned_entities(Options, Entities),
		list::memberchk(metric_peer(_), Entities),
		\+ list::member(metric_sender(_), Entities),
		\+ list::member(metric_updater(_), Entities),
		\+ list::member(cat_a, Entities).

	test(code_metrics_invalid_entity_exclusion, error(domain_error(option, exclude_entities([42])))) :-
		code_metrics::all([exclude_entities([42])]).

:- end_object.
