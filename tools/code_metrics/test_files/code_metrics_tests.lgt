%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2017-2026 Paulo Moura <pmoura@logtalk.org>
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


% Record the library aliases selected by the default recursive scan.
:- object(rlibrary_test_metric,
	extends(code_metrics)).

	:- public(scanned_libraries/2).
	:- private(scanned/1).
	:- dynamic(scanned/1).

	scanned_libraries(Excluded, Libraries) :-
		retractall(scanned(_)),
		::rlibrary(tools, [exclude_libraries(Excluded)]),
		findall(Library, retract(scanned(Library)), Libraries).

	process_library(Library, _) :-
		assertz(scanned(Library)).

:- end_object.


:- object(code_metrics_tests,
	extends(lgtunit)).

	:- info([
		version is 0:8:0,
		author is 'Ebrahim Azarisooreh',
		date is 2026-12-31,
		comment is 'Unit tests for code metrics framework.'
	]).

	cover(code_metric).
	cover(code_metrics_utilities).
	cover(code_metrics).

	:- uses(code_metrics, [
		all/0,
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
		library(core).

	test(code_metrics_rlibrary, deterministic) :-
		rlibrary(core).

	test(code_metrics_rlibrary_exclude_child, deterministic) :-
		rlibrary_test_metric::scanned_libraries([code_metrics], Libraries),
		list::memberchk(tools, Libraries),
		list::memberchk(lgtunit, Libraries),
		\+ list::memberchk(code_metrics, Libraries).

	test(code_metrics_rlibrary_exclude_parent, deterministic) :-
		rlibrary_test_metric::scanned_libraries([tools], Libraries),
		list::memberchk(tools, Libraries),
		list::memberchk(code_metrics, Libraries).

	test(code_metrics_directory, deterministic) :-
		logtalk::expand_library_path(core, Directory),
		directory(Directory).

	test(code_metrics_rdirectory, deterministic) :-
		logtalk::expand_library_path(core, Directory),
		rdirectory(Directory).

	test(code_metrics_all, deterministic) :-
		all.

:- end_object.
