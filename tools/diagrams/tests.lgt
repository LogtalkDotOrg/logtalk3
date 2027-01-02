%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2027 Paulo Moura <pmoura@logtalk.org>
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


:- object(tests(_Format_),
	extends(lgtunit)).

	:- info([
		version is 0:14:1,
		author is 'Paulo Moura',
		date is 2026-12-28,
		comment is 'Unit tests for the "diagrams" tool.'
	]).

	cover(diagram(_)).
	cover(diagrams(_)).
	cover(entity_diagram(_)).
	cover(directory_dependency_diagram(_)).
	cover(directory_diagram(_)).
	cover(directory_load_diagram(_)).
	cover(file_dependency_diagram(_)).
	cover(file_diagram(_)).
	cover(file_load_diagram(_)).
	cover(cytoscapejs_graph_language).
	cover(graph_language_registry).
	cover(inheritance_diagram(_)).
	cover(library_dependency_diagram(_)).
	cover(library_diagram(_)).
	cover(library_load_diagram(_)).
	:- if(current_logtalk_flag(modules, supported)).
		cover(modules_diagram_support).
	:- endif.
	cover(plantuml_graph_language).
	cover(uses_diagram(_)).
	cover(xref_diagram(_)).
	cover(caller_diagram(_)).

	setup :-
		logtalk::expand_library_path(logtalk_user(scratch), Directory),
		os::change_directory(Directory).

	cleanup :-
		logtalk::expand_library_path(logtalk_user(scratch), ScratchDirectory),
		os::path_concat(ScratchDirectory, 'dot_dias', OutputDirectory),
		^^clean_directory(OutputDirectory).

	% entity_diagram tests

	test(entity_diagram_libraries_2_01, deterministic) :-
		entity_diagram(_Format_)::libraries(test, [assertions,options]).

	test(entity_diagram_libraries_1_01, deterministic) :-
		entity_diagram(_Format_)::libraries([assertions,options]).

	test(entity_diagram_all_libraries_0_01, deterministic) :-
		entity_diagram(_Format_)::all_libraries.

	test(entity_diagram_rlibrary_1_01, deterministic) :-
		entity_diagram(_Format_)::rlibrary(options).

	test(entity_diagram_library_1_01, deterministic) :-
		entity_diagram(_Format_)::library(options).

	test(entity_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		entity_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(entity_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		entity_diagram(_Format_)::directory(test, Directory).

	test(entity_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		entity_diagram(_Format_)::directory(Directory).

	test(entity_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		entity_diagram(_Format_)::files(test, Files).

	test(entity_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		entity_diagram(_Format_)::files(Files).

	test(entity_diagram_all_files_0_01, deterministic) :-
		entity_diagram(_Format_)::all_files.

	test(entity_diagram_file_1_01, deterministic) :-
		object_property(entity_diagram, file(File)),
		entity_diagram(_Format_)::file(File).

	% inheritance_diagram tests

	test(inheritance_diagram_libraries_2_01, deterministic) :-
		inheritance_diagram(_Format_)::libraries(test, [assertions,options]).

	test(inheritance_diagram_libraries_1_01, deterministic) :-
		inheritance_diagram(_Format_)::libraries([assertions,options]).

	test(inheritance_diagram_all_libraries_0_01, deterministic) :-
		inheritance_diagram(_Format_)::all_libraries.

	test(inheritance_diagram_rlibrary_1_01, deterministic) :-
		inheritance_diagram(_Format_)::rlibrary(options).

	test(inheritance_diagram_library_1_01, deterministic) :-
		inheritance_diagram(_Format_)::library(options).

	test(inheritance_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		inheritance_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(inheritance_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		inheritance_diagram(_Format_)::directory(test, Directory).

	test(inheritance_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		inheritance_diagram(_Format_)::directory(Directory).

	test(inheritance_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		inheritance_diagram(_Format_)::files(test, Files).

	test(inheritance_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		inheritance_diagram(_Format_)::files(Files).

	test(inheritance_diagram_all_files_0_01, deterministic) :-
		inheritance_diagram(_Format_)::all_files.

	test(inheritance_diagram_file_1_01, deterministic) :-
		object_property(inheritance_diagram, file(File)),
		inheritance_diagram(_Format_)::file(File).

	% directory_dependency_diagram tests

	test(directory_dependency_diagram_rdirectory_2_01, deterministic) :-
		logtalk::expand_library_path(options, LgtunitDirectory),
		directory_dependency_diagram(_Format_)::rdirectory(test, LgtunitDirectory).

	test(directory_dependency_diagram_rdirectory_1_01, deterministic) :-
		logtalk::expand_library_path(options, LgtunitDirectory),
		directory_dependency_diagram(_Format_)::rdirectory(LgtunitDirectory).

	test(directory_dependency_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		directory_dependency_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(directory_dependency_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		directory_dependency_diagram(_Format_)::directory(test, Directory).

	test(directory_dependency_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		directory_dependency_diagram(_Format_)::directory(Directory).

	test(directory_dependency_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		directory_dependency_diagram(_Format_)::files(test, Files).

	test(directory_dependency_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		directory_dependency_diagram(_Format_)::files(Files).

	test(directory_dependency_diagram_all_files_0_01, deterministic) :-
		directory_dependency_diagram(_Format_)::all_files.

	% directory_load_diagram tests

	test(directory_load_diagram_rdirectory_2_01, deterministic) :-
		logtalk::expand_library_path(options, LgtunitDirectory),
		directory_load_diagram(_Format_)::rdirectory(test, LgtunitDirectory).

	test(directory_load_diagram_rdirectory_1_01, deterministic) :-
		logtalk::expand_library_path(options, LgtunitDirectory),
		directory_load_diagram(_Format_)::rdirectory(LgtunitDirectory).

	test(directory_load_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		directory_load_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(directory_load_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		directory_load_diagram(_Format_)::directory(test, Directory).

	test(directory_load_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		directory_load_diagram(_Format_)::directory(Directory).

	test(directory_load_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		directory_load_diagram(_Format_)::files(test, Files).

	test(directory_load_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		directory_load_diagram(_Format_)::files(Files).

	test(directory_load_diagram_all_files_0_01, deterministic) :-
		directory_load_diagram(_Format_)::all_files.

	% file_dependency_diagram tests

	test(file_dependency_diagram_libraries_2_01, deterministic) :-
		file_dependency_diagram(_Format_)::libraries(test, [assertions,options]).

	test(file_dependency_diagram_libraries_1_01, deterministic) :-
		file_dependency_diagram(_Format_)::libraries([assertions,options]).

	test(file_dependency_diagram_all_libraries_0_01, deterministic) :-
		file_dependency_diagram(_Format_)::all_libraries.

	test(file_dependency_diagram_rlibrary_1_01, deterministic) :-
		file_dependency_diagram(_Format_)::rlibrary(options).

	test(file_dependency_diagram_library_1_01, deterministic) :-
		file_dependency_diagram(_Format_)::library(options).

	test(file_dependency_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		file_dependency_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(file_dependency_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		file_dependency_diagram(_Format_)::directory(test, Directory).

	test(file_dependency_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		file_dependency_diagram(_Format_)::directory(Directory).

	test(file_dependency_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		file_dependency_diagram(_Format_)::files(test, Files).

	test(file_dependency_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		file_dependency_diagram(_Format_)::files(Files).

	test(file_dependency_diagram_all_files_0_01, deterministic) :-
		file_dependency_diagram(_Format_)::all_files.

	% file_load_diagram tests

	test(file_load_diagram_libraries_2_01, deterministic) :-
		file_load_diagram(_Format_)::libraries(test, [assertions,options]).

	test(file_load_diagram_libraries_1_01, deterministic) :-
		file_load_diagram(_Format_)::libraries([assertions,options]).

	test(file_load_diagram_all_libraries_0_01, deterministic) :-
		file_load_diagram(_Format_)::all_libraries.

	test(file_load_diagram_rlibrary_1_01, deterministic) :-
		file_load_diagram(_Format_)::rlibrary(options).

	test(file_load_diagram_library_1_01, deterministic) :-
		file_load_diagram(_Format_)::library(options).

	test(file_load_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		file_load_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(file_load_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		file_load_diagram(_Format_)::directory(test, Directory).

	test(file_load_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		file_load_diagram(_Format_)::directory(Directory).

	test(file_load_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		file_load_diagram(_Format_)::files(test, Files).

	test(file_load_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		file_load_diagram(_Format_)::files(Files).

	test(file_load_diagram_all_files_0_01, deterministic) :-
		file_load_diagram(_Format_)::all_files.

	% library_dependency_diagram tests

	test(library_dependency_diagram_libraries_2_01, deterministic) :-
		library_dependency_diagram(_Format_)::libraries(test, [assertions,options]).

	test(library_dependency_diagram_libraries_1_01, deterministic) :-
		library_dependency_diagram(_Format_)::libraries([assertions,options]).

	test(library_dependency_diagram_all_libraries_0_01, deterministic) :-
		library_dependency_diagram(_Format_)::all_libraries.

	test(library_dependency_diagram_rlibrary_1_01, deterministic) :-
		library_dependency_diagram(_Format_)::rlibrary(options).

	test(library_dependency_diagram_library_1_01, deterministic) :-
		library_dependency_diagram(_Format_)::library(options).

	test(library_dependency_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		library_dependency_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(library_dependency_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		library_dependency_diagram(_Format_)::directory(test, Directory).

	test(library_dependency_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		library_dependency_diagram(_Format_)::directory(Directory).

	test(library_dependency_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		library_dependency_diagram(_Format_)::files(test, Files).

	test(library_dependency_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		library_dependency_diagram(_Format_)::files(Files).

	test(library_dependency_diagram_all_files_0_01, deterministic) :-
		library_dependency_diagram(_Format_)::all_files.

	% library_load_diagram tests

	test(library_load_diagram_libraries_2_01, deterministic) :-
		library_load_diagram(_Format_)::libraries(test, [assertions,options]).

	test(library_load_diagram_libraries_1_01, deterministic) :-
		library_load_diagram(_Format_)::libraries([assertions,options]).

	test(library_load_diagram_all_libraries_0_01, deterministic) :-
		library_load_diagram(_Format_)::all_libraries.

	test(library_load_diagram_rlibrary_1_01, deterministic) :-
		library_load_diagram(_Format_)::rlibrary(options).

	test(library_load_diagram_library_1_01, deterministic) :-
		library_load_diagram(_Format_)::library(options).

	test(library_load_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		library_load_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(library_load_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		library_load_diagram(_Format_)::directory(test, Directory).

	test(library_load_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		library_load_diagram(_Format_)::directory(Directory).

	test(library_load_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		library_load_diagram(_Format_)::files(test, Files).

	test(library_load_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		library_load_diagram(_Format_)::files(Files).

	test(library_load_diagram_all_files_0_01, deterministic) :-
		library_load_diagram(_Format_)::all_files.

	% uses_diagram tests

	test(uses_diagram_libraries_2_01, deterministic) :-
		uses_diagram(_Format_)::libraries(test, [assertions,options]).

	test(uses_diagram_libraries_1_01, deterministic) :-
		uses_diagram(_Format_)::libraries([assertions,options]).

	test(uses_diagram_all_libraries_0_01, deterministic) :-
		uses_diagram(_Format_)::all_libraries.

	test(uses_diagram_rlibrary_1_01, deterministic) :-
		uses_diagram(_Format_)::rlibrary(options).

	test(uses_diagram_library_1_01, deterministic) :-
		uses_diagram(_Format_)::library(options).

	test(uses_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		uses_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(uses_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		uses_diagram(_Format_)::directory(test, Directory).

	test(uses_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		uses_diagram(_Format_)::directory(Directory).

	test(uses_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		uses_diagram(_Format_)::files(test, Files).

	test(uses_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		uses_diagram(_Format_)::files(Files).

	test(uses_diagram_all_files_0_01, deterministic) :-
		uses_diagram(_Format_)::all_files.

	test(uses_diagram_file_1_01, deterministic) :-
		object_property(uses_diagram, file(File)),
		uses_diagram(_Format_)::file(File).

	% xref_diagram tests

	test(xref_diagram_libraries_2_01, deterministic) :-
		xref_diagram(_Format_)::libraries(test, [assertions,options]).

	test(xref_diagram_libraries_1_01, deterministic) :-
		xref_diagram(_Format_)::libraries([assertions,options]).

	test(xref_diagram_all_libraries_0_01, deterministic) :-
		xref_diagram(_Format_)::all_libraries.

	test(xref_diagram_rlibrary_1_01, deterministic) :-
		xref_diagram(_Format_)::rlibrary(options).

	test(xref_diagram_library_1_01, deterministic) :-
		xref_diagram(_Format_)::library(options).

	test(xref_diagram_directories_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, CodeMetricsDirectory),
		logtalk::expand_library_path(options, LgtunitDirectory),
		xref_diagram(_Format_)::directories(test, [CodeMetricsDirectory,LgtunitDirectory]).

	test(xref_diagram_directory_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		xref_diagram(_Format_)::directory(test, Directory).

	test(xref_diagram_directory_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		xref_diagram(_Format_)::directory(Directory).

	test(xref_diagram_files_2_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		xref_diagram(_Format_)::files(test, Files).

	test(xref_diagram_files_1_01, deterministic) :-
		logtalk::expand_library_path(assertions, Directory),
		os::directory_files(Directory, Files0),
		findall(File, (list::member(File,Files0), sub_atom(File,_,12,0,'_diagram.lgt')), Files),
		xref_diagram(_Format_)::files(Files).

	test(xref_diagram_all_files_0_01, deterministic) :-
		xref_diagram(_Format_)::all_files.

	test(xref_diagram_file_1_01, deterministic) :-
		object_property(xref_diagram, file(File)),
		xref_diagram(_Format_)::file(File).

	% caller_diagram tests

	test(caller_diagram_predicate_1_01, deterministic) :-
		caller_diagram(_Format_)::predicate(list::member/2).

:- end_object.



:- object(exporter_tests,
	extends(lgtunit)).

	:- info([
		version is 0:6:0,
		author is 'Paulo Moura',
		date is 2027-01-02,
		comment is 'Unit tests for format-specific output of the "diagrams" tool.'
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	setup :-
		logtalk::expand_library_path(logtalk_user(scratch), Directory),
		os::change_directory(Directory).

	cleanup :-
		logtalk::expand_library_path(logtalk_user(scratch), ScratchDirectory),
		os::path_concat(ScratchDirectory, 'dot_dias', OutputDirectory),
		^^clean_directory(OutputDirectory).

	test(d2_graph_link_tooltip, true) :-
		d2_graph_output('Library "name"\\path', [url('https://example.com'), tooltip('Other')], Output),
		sub_atom(Output, _, _, _, 'link: "https://example.com"\n'),
		sub_atom(Output, _, _, _, 'tooltip: "Library \\"name\\"\\\\path"\n').

	test(d2_graph_unlinked_tooltip, true) :-
		d2_graph_output('Library', [url(''), tooltip('Path')], Output),
		\+ sub_atom(Output, _, _, _, 'link:'),
		sub_atom(Output, _, _, _, 'tooltip: Path\n').

	test(d2_graph_unnamed_group, true) :-
		d2_graph_output('', [], Output),
		sub_atom(Output, _, _, _, '\nlabel: ""\n'),
		sub_atom(Output, _, _, _, '\ntooltip: ""\n').

	test(d2_node_comment_tooltip, true) :-
		d2_node_output(
			[comment('He said "hi": ${value}\\path\nnext'), tooltip(object), url('https://example.com'), zoom_url('entity.svg')],
			Output
		),
		sub_atom(Output, _, _, _, 'tooltip: "He said \\"hi\\": \\${value}\\\\path\\nnext"\n'),
		sub_atom(Output, _, _, _, '[&#128269;](entity.svg "Zoom")\n'),
		sub_atom(Output, _, _, _, '## [entity](https://example.com "https://example.com")\n').

	test(d2_node_no_comment_tooltip, true) :-
		d2_node_output([url('https://example.com')], Output),
		\+ sub_atom(Output, _, _, _, 'tooltip:'),
		sub_atom(Output, _, _, _, '## [entity](https://example.com "https://example.com")\n').

	test(d2_node_link_tooltip_escaping, true) :-
		d2_node_output([url('https://example.com/a(b)?q="x"&v=1'), zoom_url('some (entity).svg')], Output),
		sub_atom(Output, _, _, _, '[&#128269;](some%20\\(entity\\).svg "Zoom")\n'),
		sub_atom(Output, _, _, _, '## [entity](https://example.com/a\\(b\\)?q=\\"x\\"&amp;v=1 "https://example.com/a(b)?q=\\"x\\"&amp;v=1")\n').

	test(d2_node_unlinked, true) :-
		d2_node_output([comment('Comment'), tooltip(object), url('')], Output),
		sub_atom(Output, _, _, _, 'tooltip: "Comment"\n'),
		sub_atom(Output, _, _, _, '## entity\n'),
		sub_atom(Output, _, _, _, '"entity_".text: {\ntooltip: "object"\n}\n').

	test(d2_node_tooltip_without_comment_or_url, true) :-
		d2_node_output([tooltip('Object path'), url('')], Output),
		sub_atom(Output, _, _, _, 'style.stroke-dash: 0\nlabel: ""\n'),
		sub_atom(Output, _, _, _, '## entity\n'),
		sub_atom(Output, _, _, _, '"entity_".text: {\ntooltip: "Object path"\n}\n').

	test(d2_node_empty_comment_tooltip, true) :-
		d2_node_output([comment('')], Output),
		\+ sub_atom(Output, _, _, _, 'tooltip:').

	test(d2_node_markdown_hover_classes, true) :-
		d2_node_output([], Output),
		sub_atom(Output, Before, _, _, '\nclass: [logtalk-svg-node; logtalk-svg-node-'),
		Start is Before + 1,
		sub_atom(Output, Start, _, _, ClassAndRest),
		once(sub_atom(ClassAndRest, Length, 1, _, '\n')),
		sub_atom(ClassAndRest, 0, Length, _, Class),
		atom_concat('\ntext.', Class, TextClass),
		sub_atom(Output, _, _, _, TextClass).

	test(dot_protocol_extension_file_dependency, true) :-
		protocol_property(omt_problem_protocol, file(Child)),
		protocol_property(smt_problem_protocol, file(Parent)),
		file_dependency_diagram(dot)::files(test, [Child, Parent]),
		dot_dependency_edge('dot_dias/test_file_dependency_diagram.dot', Child, Parent).

	test(dot_protocol_extension_directory_dependency, true) :-
		logtalk::expand_library_path(omt, Child),
		logtalk::expand_library_path(smt, Parent),
		directory_dependency_diagram(dot)::directories(test, [Child, Parent]),
		dot_dependency_edge('dot_dias/test_directory_dependency_diagram.dot', Child, Parent).

	test(dot_protocol_extension_library_dependency, true) :-
		logtalk::expand_library_path(omt, Child),
		logtalk::expand_library_path(smt, Parent),
		library_dependency_diagram(dot)::libraries(test, [omt, smt]),
		dot_dependency_edge('dot_dias/test_library_dependency_diagram.dot', Child, Parent).

	test(dot_library_dependency_alias, true, [cleanup({retractall(logtalk_library_path(diagrams_test_alias, _))})]) :-
		check_library_alias(library_dependency_diagram(dot), 'dot_dias/diagrams_test_alias_library_dependency_diagram.dot').

	test(dot_library_load_alias, true, [cleanup({retractall(logtalk_library_path(diagrams_test_alias, _))})]) :-
		check_library_alias(library_load_diagram(dot), 'dot_dias/diagrams_test_alias_library_load_diagram.dot').

	test(dot_directory_dependency_exclude_directories, true) :-
		os::make_directory_path('dot_dias/project/app/child'),
		os::make_directory_path('dot_dias/project/app2'),
		directory_dependency_diagram(dot)::rdirectory(test, 'dot_dias/project', [exclude_directories(['dot_dias/project/app'])]),
		dot_diagram_output('dot_dias/test_directory_dependency_diagram.dot', Output),
		sub_atom(Output, _, _, _, '/project/app2/'),
		\+ sub_atom(Output, _, _, _, '/project/app/').

	test(dot_directory_load_exclude_directories, true) :-
		object_property(lgtunit, file(_, Excluded)),
		object_property(noc_metric, file(_, Included)),
		atom_concat(Path, '/', Excluded),
		os::decompose_file_name(Path, Directory, _),
		directory_load_diagram(dot)::rdirectory(test, Directory, [exclude_directories([Excluded]), externals(false)]),
		dot_diagram_output('dot_dias/test_directory_load_diagram.dot', Output),
		sub_atom(Output, _, _, _, Included),
		\+ sub_atom(Output, _, _, _, Excluded).

	test(dot_library_dependency_exclude_directories, true) :-
		check_library_exclusion(library_dependency_diagram(dot), 'dot_dias/tools_library_dependency_diagram.dot').

	test(dot_library_load_exclude_directories, true) :-
		check_library_exclusion(library_load_diagram(dot), 'dot_dias/tools_library_load_diagram.dot').

	test(dot_entity_rlibrary_exclude_directories, true) :-
		check_library_exclusion(entity_diagram(dot), 'dot_dias/tools_entity_diagram.dot').

	test(dot_entity_exclude_entities, true) :-
		object_property(entity_diagram(_), file(ObjectFile)),
		category_property(diagram(_), file(CategoryFile)),
		Options = [exclude_entities([entity_diagram(_), diagram(_)]), externals(false)],
		entity_diagram(dot)::files(test, [ObjectFile, CategoryFile], Options),
		dot_diagram_output('dot_dias/test_entity_diagram.dot', Output),
		sub_atom(Output, _, _, _, '"entity_diagram"'),
		\+ sub_atom(Output, _, _, _, '"entity_diagram('),
		\+ sub_atom(Output, _, _, _, '"diagram(').

	test(dot_invalid_entity_exclusion, error(domain_error(option, exclude_entities([42])))) :-
		entity_diagram(dot)::files(test, [], [exclude_entities([42])]).

	test(xref_external_call_sites, true(Calls == Expected)) :-
		findall(Caller-Callee,
			xref_diagram(dot)<<calls_external_predicate(object, xref_test_source, Caller, _, Callee, []),
			Sites
		),
		list::msort(Sites, Calls),
		list::msort([
			(:-)/1-(xref_test_target::start/0),
			parse//1-(xref_test_target::token//1),
			join/1-(user::atomic_list_concat/2)
		], Expected).

	test(dot_xref_external_calls, true) :-
		xref_diagram(dot)::entity(xref_test_source),
		dot_diagram_output('dot_dias/xref_test_source_object_xref_diagram.dot', Output),
		term_io::write_to_atom((:-)/1, Directive),
		atomic_list_concat(['"', Directive, '" -> "xref_test_target::start/0"'], Edge),
		sub_atom(Output, _, _, _, Edge),
		sub_atom(Output, _, _, _, '"parse//1" -> "xref_test_target::token//1"'),
		\+ sub_atom(Output, _, _, _, '"parse//1" -> "xref_test_target::start/0"'),
		\+ sub_atom(Output, _, _, _, '"xref_test_target::token/3"').

	test(dot_caller_local_cycle, true) :-
		caller_diagram(dot)::predicate(caller_test_tree::walk/1),
		dot_diagram_output('dot_dias/caller_test_tree_walk_1_caller_diagram.dot', Output),
		dot_caller_edge(Output, 'visit_all/1', 'caller_test_tree::walk/1'),
		dot_caller_edge(Output, 'visit/1', 'visit_all/1'),
		dot_caller_edge(Output, 'caller_test_tree::walk/1', 'visit/1'),
		\+ sub_atom(Output, _, _, _, '"walk/1"').

	test(dot_caller_indirect_paths, true) :-
		caller_diagram(dot)::predicate(caller_test_tree::walk/1, [relation_labels(false)]),
		dot_diagram_output('dot_dias/caller_test_tree_walk_1_caller_diagram.dot', Output),
		dot_caller_edge(Output, 'caller_test_paths::left/1', 'caller_test_tree::walk/1'),
		dot_caller_edge(Output, 'caller_test_paths::right/1', 'caller_test_tree::walk/1'),
		dot_caller_edge(Output, 'caller_test_pair::both/1', 'caller_test_paths::left/1'),
		dot_caller_edge(Output, 'caller_test_pair::both/1', 'caller_test_paths::right/1'),
		dot_caller_edge(Output, 'caller_test_client::walk_pairs/1', 'caller_test_pair::both/1').

	test(dot_caller_non_terminals, true) :-
		caller_diagram(dot)::predicate(xref_test_target::token//1, [relation_labels(false)]),
		dot_diagram_output('dot_dias/xref_test_target_token_3_caller_diagram.dot', Output),
		dot_caller_edge(Output, 'caller_test_grammar::read_pair//2', 'xref_test_source::parse//1').

	test(dot_caller_externals_false, true) :-
		caller_diagram(dot)::predicate(caller_test_tree::walk/1, [externals(false)]),
		dot_diagram_output('dot_dias/caller_test_tree_walk_1_caller_diagram.dot', Output),
		dot_caller_edge(Output, 'visit_all/1', 'caller_test_tree::walk/1'),
		dot_caller_edge(Output, 'visit/1', 'visit_all/1'),
		dot_caller_edge(Output, 'caller_test_tree::walk/1', 'visit/1'),
		\+ sub_atom(Output, _, _, _, 'caller_test_paths::'),
		\+ sub_atom(Output, _, _, _, 'caller_test_pair::'),
		\+ sub_atom(Output, _, _, _, 'caller_test_client::').

	test(dot_caller_exclude_entities, true) :-
		caller_diagram(dot)::predicate(caller_test_tree::walk/1, [exclude_entities([caller_test_pair])]),
		dot_diagram_output('dot_dias/caller_test_tree_walk_1_caller_diagram.dot', Output),
		dot_caller_edge(Output, 'caller_test_paths::left/1', 'caller_test_tree::walk/1'),
		\+ sub_atom(Output, _, _, _, 'caller_test_pair::'),
		\+ sub_atom(Output, _, _, _, 'caller_test_client::').

	test(dot_caller_exclude_files, true) :-
		object_property(caller_test_paths, file(Path)),
		check_caller_exclusion(exclude_files([Path])),
		check_caller_exclusion(exclude_files(['test_objects.lgt'])),
		check_caller_exclusion(exclude_files([test_objects])).

	test(dot_caller_exclude_directories, true) :-
		object_property(caller_test_paths, file(_, Directory)),
		check_caller_exclusion(exclude_directories([Directory])).

	test(dot_caller_exclude_category_directory, true) :-
		category_property(caller_test_grammar, file(_, Directory)),
		caller_diagram(dot)::predicate(xref_test_source::parse//1, [exclude_directories([Directory])]),
		dot_diagram_output('dot_dias/xref_test_source_parse_3_caller_diagram.dot', Output),
		\+ sub_atom(Output, _, _, _, '"caller_test_grammar::read_pair//2"').

	test(dot_neighborhood_hover_selectors, true) :-
		hover_diagram_output(dot_graph_language, Output),
		hover_class_suffix(Output, '\n"alpha" [class="logtalk-svg-node logtalk-svg-node-', '"', Alpha),
		hover_class_suffix(Output, '\n"beta" [class="logtalk-svg-node logtalk-svg-node-', '"', Beta),
		hover_selectors(Output, '#', Alpha, Beta, EdgeClass),
		atomic_list_concat(['\n"alpha" -> "beta" [class="logtalk-svg-edge ', EdgeClass, '"'], Edge),
		findall(Start, sub_atom(Output, Start, _, _, Edge), [_, _]).

	test(mermaid_neighborhood_hover_selectors, true) :-
		hover_diagram_output(mermaid_graph_language, Output),
		hover_class_suffix(Output, '\nclass \'alpha\' logtalk-svg-node\nclass \'alpha\' logtalk-svg-node-', '\n', Alpha),
		hover_class_suffix(Output, '\nclass \'beta\' logtalk-svg-node\nclass \'beta\' logtalk-svg-node-', '\n', Beta),
		hover_selectors(Output, '%%', Alpha, Beta, EdgeClass),
		atomic_list_concat(['\n\'alpha\' ', EdgeClass, '-0@--> |first| \'beta\'\n'], FirstEdge),
		atomic_list_concat(['\n\'alpha\' ', EdgeClass, '-1@--> |second| \'beta\'\n'], SecondEdge),
		sub_atom(Output, _, _, _, FirstEdge),
		sub_atom(Output, _, _, _, SecondEdge).

	test(mermaid_edge_hover_style, true) :-
		hover_diagram_output(mermaid_graph_language, Output),
		sub_atom(Output, _, _, _, '.mermaid path.flowchart-link:hover { stroke: #060000 !important; stroke-width: 3px !important; }').

	test(plantuml_interactive_svg, true) :-
		hover_diagram_output(plantuml_graph_language, Output),
		sub_atom(Output, 0, _, _, '@startuml\n!pragma svginteractive true\n').

	test(cx2_node_comment_tooltip, true) :-
		cx2_node_output(
			[comment('A "comment"\\path\nnext'), tooltip(object), url('https://example.com')],
			Output
		),
		sub_atom(Output, _, _, _, '"comment": "A \\"comment\\"\\\\path\\nnext"'),
		sub_atom(Output, _, _, _, '"url": "https://example.com"'),
		sub_atom(Output, _, _, _, '"tooltip": "object"').

	test(cx2_node_no_comment_tooltip, true) :-
		cx2_node_output([tooltip(object)], Output),
		\+ sub_atom(Output, _, _, _, '"comment": "'),
		sub_atom(Output, _, _, _, '"tooltip": "object"').

	test(cx2_node_empty_comment_tooltip, true) :-
		cx2_node_output([comment(''), tooltip(object)], Output),
		\+ sub_atom(Output, _, _, _, '"comment": "'),
		sub_atom(Output, _, _, _, '"tooltip": "object"').

	test(mermaid_graph_link_tooltip, true) :-
		mermaid_graph_output('Library "A" & B', [url('https://example.com/o\'reilly?a=1&b=2'), tooltip('Other')], Output),
		sub_atom(Output, _, _, _, 'subgraph graph ["<a href=\'https://example.com/o#39;reilly?a=1#amp;b=2\' title=\'https://example.com/o#39;reilly?a=1#amp;b=2\'>Library #quot;A#quot; #amp; B</a>"]\n').

	test(mermaid_graph_editor_link, true) :-
		mermaid_graph_output('File', [url('vscode://file/path/file.lgt:58:0')], Output),
		sub_atom(Output, _, _, _, 'dompurifyConfig: { ALLOW_UNKNOWN_PROTOCOLS: true }'),
		sub_atom(Output, _, _, _, '<a href=\'vscode://file/path/file.lgt:58:0\' title=\'vscode://file/path/file.lgt:58:0\'>File</a>').

	test(mermaid_graph_unlinked_tooltip, true) :-
		mermaid_graph_output('Library', [url(''), tooltip('Path\'s "name" & more')], Output),
		sub_atom(Output, _, _, _, 'subgraph graph ["<span title=\'Path#39;s #quot;name#quot; #amp; more\'>Library</span>"]\n'),
		mermaid_graph_output('Library', [tooltip('Path')], Output2),
		sub_atom(Output2, _, _, _, '<span title=\'Path\'>Library</span>').

	test(mermaid_graph_without_tooltip, true) :-
		mermaid_graph_output('Library', [], Output),
		sub_atom(Output, _, _, _, 'subgraph graph ["Library"]\n'),
		mermaid_graph_output('Library', [url('')], Output),
		sub_atom(Output, _, _, _, 'subgraph graph ["Library"]\n').

	test(mermaid_node_comment_tooltips, true) :-
		mermaid_node_output(
			[comment('O\'Reilly "A" <x>\nnext'), tooltip(object), url('https://example.com')],
			Output
		),
		sub_atom(Output, _, _, _, '<b title=\'https://example.com\'>'),
		sub_atom(Output, _, _, _, 'click \'entity\' "https://example.com" "O#39;Reilly #quot;A#quot; #amp;lt;x#amp;gt;#10;next"').

	test(mermaid_node_comment_without_url, true) :-
		mermaid_node_output([comment('Comment'), tooltip('An "object"\nnext')], Output),
		sub_atom(Output, _, _, _, '<b title=\'An #quot;object#quot;#10;next\'>'),
		sub_atom(Output, _, _, _, 'click \'entity\' noop "Comment"').

	test(mermaid_node_comment_only, true) :-
		mermaid_node_output([comment('Comment')], Output),
		\+ sub_atom(Output, _, _, _, '<b title='),
		sub_atom(Output, _, _, _, 'click \'entity\' noop "Comment"').

	test(mermaid_node_empty_comment, true) :-
		mermaid_node_output([comment(''), tooltip(object)], Output),
		\+ sub_atom(Output, _, _, _, '<b title='),
		sub_atom(Output, _, _, _, 'click \'entity\' noop "object"').

	test(mermaid_node_url_tooltip_line_number, true) :-
		mermaid_node_output(
			[url('vscode://file/path/file.lgt:58:0'), tooltip('vscode://file/path/file.lgt')],
			Output
		),
		sub_atom(Output, _, _, _, 'click \'entity\' "vscode://file/path/file.lgt:58:0" "vscode://file/path/file.lgt:58:0"').

	test(mermaid_node_zoom_tooltips, true) :-
		mermaid_node_output(
			[zoom_url('entity\'s.html?x=1&y=2'), comment('Comment'), url('https://example.com')],
			Output
		),
		sub_atom(Output, _, _, _, '<a href=\'entity#39;s.html?x=1#amp;y=2\' title=\'Zoom\'>&#128269;</a><br/>'),
		sub_atom(Output, _, _, _, '<b title=\'https://example.com\'>'),
		sub_atom(Output, _, _, _, 'click \'entity\' "https://example.com" "Comment"').

	test(mermaid_node_zoom_without_url, true) :-
		mermaid_node_output([zoom_url('entity.svg'), comment('Comment')], Output),
		sub_atom(Output, _, _, _, '<a href=\'entity.html\' title=\'Zoom\'>&#128269;</a>'),
		sub_atom(Output, _, _, _, 'click \'entity\' noop "Comment"').

	test(mermaid_node_without_zoom, true) :-
		mermaid_node_output([comment('Comment'), url('https://example.com')], Output),
		\+ sub_atom(Output, _, _, _, 'title=\'Zoom\''),
		sub_atom(Output, _, _, _, 'click \'entity\' "https://example.com" "Comment"').

	test(mermaid_zoom_generated_subdiagram, true) :-
		object_property(d2_graph_language, file(File)),
		entity_diagram(mermaid)::file(File, [zoom(true)]),
		logtalk::expand_library_path(logtalk_user(scratch), ScratchDirectory),
		os::path_concat(ScratchDirectory, 'dot_dias/d2_graph_language_entity_diagram.html', Path),
		os::file_exists(Path),
		open(Path, read, Stream),
		read_node_output_chars(Stream, Chars),
		close(Stream),
		atom_chars(Output, Chars),
		sub_atom(Output, _, _, _, 'href=\'d2_graph_language_object_xref_diagram.html\' title=\'Zoom\'').

	test(mermaid_zoom_explicit_suffix, true) :-
		object_property(d2_graph_language, file(File)),
		entity_diagram(mermaid)::file(File, [zoom(true), zoom_url_suffix('.custom')]),
		logtalk::expand_library_path(logtalk_user(scratch), ScratchDirectory),
		os::path_concat(ScratchDirectory, 'dot_dias/d2_graph_language_entity_diagram.html', Path),
		open(Path, read, Stream),
		read_node_output_chars(Stream, Chars),
		close(Stream),
		atom_chars(Output, Chars),
		sub_atom(Output, _, _, _, 'href=\'d2_graph_language_object_xref_diagram.custom\' title=\'Zoom\'').

	test(mermaid_zoom_library_subdiagram, true) :-
		library_dependency_diagram(mermaid)::libraries(test, [options], [zoom(true)]),
		logtalk::expand_library_path(logtalk_user(scratch), ScratchDirectory),
		os::path_concat(ScratchDirectory, 'dot_dias/test_library_dependency_diagram.html', Path),
		os::file_exists(Path),
		open(Path, read, Stream),
		read_node_output_chars(Stream, Chars),
		close(Stream),
		atom_chars(Output, Chars),
		sub_atom(Output, _, _, _, 'href=\'options_entity_diagram.html\' title=\'Zoom\'').

	% auxiliary predicates

	check_library_alias(Diagram, File) :-
		logtalk::expand_library_path(code_metrics, Metrics),
		logtalk::expand_library_path(options, Options),
		{assertz(logtalk_library_path(diagrams_test_alias, Metrics))},
		Diagram::library(diagrams_test_alias),
		dot_dependency_edge(File, Metrics, Options),
		\+ dot_dependency_edge(File, Metrics, Metrics).

	check_caller_exclusion(Option) :-
		caller_diagram(dot)::predicate(caller_test_tree::walk/1, [Option]),
		dot_diagram_output('dot_dias/caller_test_tree_walk_1_caller_diagram.dot', Output),
		sub_atom(Output, _, _, _, '"caller_test_tree::walk/1"'),
		\+ sub_atom(Output, _, _, _, '"caller_test_paths::left/1"'),
		\+ sub_atom(Output, _, _, _, '"caller_test_pair::both/1"'),
		\+ sub_atom(Output, _, _, _, ' -> ').

	check_library_exclusion(Diagram, File) :-
		logtalk::expand_library_path(code_metrics, Directory),
		Diagram::rlibrary(tools, [
			exclude_directories([Directory]),
			exclude_libraries([startup, scratch_directory, diagrams, lgtunit]),
			externals(false)
		]),
		dot_diagram_output(File, Output),
		sub_atom(Output, _, _, _, '"cluster_library_assertions"'),
		\+ sub_atom(Output, _, _, _, '"cluster_library_code_metrics"'),
		\+ sub_atom(Output, _, _, _, '"cluster_library_diagrams"'),
		\+ sub_atom(Output, _, _, _, Directory).

	dot_dependency_edge(File, From, To) :-
		dot_diagram_output(File, Output),
		atomic_list_concat(['"', From, '" -> "', To, '"'], Edge),
		sub_atom(Output, _, _, _, Edge).

	dot_caller_edge(Output, From, To) :-
		atomic_list_concat(['"', From, '" -> "', To, '"'], Edge),
		findall(Start, sub_atom(Output, Start, _, _, Edge), [_]).

	dot_diagram_output(File, Output) :-
		logtalk::expand_library_path(logtalk_user(scratch), ScratchDirectory),
		os::path_concat(ScratchDirectory, File, Path),
		open(Path, read, Stream),
		read_node_output_chars(Stream, Chars),
		close(Stream),
		atom_chars(Output, Chars).

	hover_diagram_output(Language, Output) :-
		^^file_path('hover_diagram_test.tmp', File),
		\+ os::file_exists(File),
		Options = [layout(top_to_bottom), title('Hover test'), description('')],
		open(File, write, Stream),
		Language::file_header(Stream, hover, Options),
		Language::node(Stream, alpha, 'Alpha', object, [], prototype, []),
		Language::node(Stream, beta, 'Beta', object, [], prototype, []),
		Language::edge(Stream, []-alpha, []-beta, [first], extends_object, []),
		Language::edge(Stream, []-alpha, []-beta, [second], extends_object, []),
		Language::file_footer(Stream, hover, Options),
		close(Stream),
		open(File, read, Input),
		read_node_output_chars(Input, Chars),
		close(Input),
		os::delete_file(File),
		atom_chars(Output, Chars).

	hover_class_suffix(Output, Prefix, Separator, Suffix) :-
		sub_atom(Output, Before, Length, After, Prefix),
		Start is Before + Length,
		sub_atom(Output, Start, After, 0, Rest),
		once(sub_atom(Rest, SuffixLength, 1, _, Separator)),
		sub_atom(Rest, 0, SuffixLength, _, Suffix).

	hover_selectors(Output, Comment, Alpha, Beta, EdgeClass) :-
		Alpha \== Beta,
		atom_concat('logtalk-svg-node-', Alpha, AlphaClass),
		atom_concat('logtalk-svg-node-', Beta, BetaClass),
		atomic_list_concat(['logtalk-svg-edge-', Alpha, '-', Beta], EdgeClass),
		hover_selector(Output, Comment, AlphaClass, BetaClass, EdgeClass),
		hover_selector(Output, Comment, BetaClass, AlphaClass, EdgeClass).

	hover_selector(Output, Comment, NodeClass, NeighborClass, EdgeClass) :-
		atomic_list_concat(['\n', Comment, ' logtalk-hover: svg:has(.', NodeClass, ':hover) :is(.', NeighborClass, ', .', EdgeClass, ')\n'], Selector),
		sub_atom(Output, _, _, _, Selector).

	d2_graph_output(Label, Options, Output) :-
		^^file_path('d2_graph_tooltip_test.tmp', File),
		\+ os::file_exists(File),
		open(File, write, Stream),
		d2_graph_language::graph_header(Stream, graph, Label, library, Options),
		d2_graph_language::graph_footer(Stream, graph, Label, library, Options),
		close(Stream),
		open(File, read, Input),
		read_node_output_chars(Input, Chars),
		close(Input),
		os::delete_file(File),
		atom_chars(Output, Chars).

	d2_node_output(Options, Output) :-
		^^file_path('d2_node_tooltip_test.tmp', File),
		\+ os::file_exists(File),
		open(File, write, Stream),
		d2_graph_language::node(Stream, entity, entity, object, [predicate/1], prototype, Options),
		close(Stream),
		open(File, read, Input),
		read_node_output_chars(Input, Chars),
		close(Input),
		os::delete_file(File),
		atom_chars(Output, Chars).

	cx2_node_output(Options, Output) :-
		^^file_path('cx2_node_tooltip_test.tmp', File),
		\+ os::file_exists(File),
		open(File, write, Stream),
		cytoscapejs_graph_language::file_header(Stream, test, [title(''), description('')]),
		cytoscapejs_graph_language::node(Stream, entity, entity, object, [predicate/1], prototype, Options),
		cytoscapejs_graph_language::file_footer(Stream, test, []),
		close(Stream),
		open(File, read, Input),
		read_node_output_chars(Input, Chars),
		close(Input),
		os::delete_file(File),
		atom_chars(Output, Chars).

	mermaid_graph_output(Label, Options, Output) :-
		^^file_path('mermaid_graph_tooltip_test.tmp', File),
		\+ os::file_exists(File),
		open(File, write, Stream),
		mermaid_graph_language::file_header(Stream, graph, [layout(top_to_bottom)]),
		mermaid_graph_language::graph_header(Stream, graph, Label, library, Options),
		mermaid_graph_language::graph_footer(Stream, graph, Label, library, Options),
		close(Stream),
		open(File, read, Input),
		read_node_output_chars(Input, Chars),
		close(Input),
		os::delete_file(File),
		atom_chars(Output, Chars).

	mermaid_node_output(Options, Output) :-
		^^file_path('mermaid_node_tooltip_test.tmp', File),
		\+ os::file_exists(File),
		open(File, write, Stream),
		mermaid_graph_language::node(Stream, entity, entity, object, [predicate/1], prototype, Options),
		close(Stream),
		open(File, read, Input),
		read_node_output_chars(Input, Chars),
		close(Input),
		os::delete_file(File),
		atom_chars(Output, Chars).

	read_node_output_chars(Stream, Chars) :-
		get_char(Stream, Char),
		(	Char == end_of_file ->
			Chars = []
		;	Chars = [Char| Rest],
			read_node_output_chars(Stream, Rest)
		).

	% suppress all messages from the "diagrams" tool
	% component to not pollute the unit tests output

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(_Message, _Kind, diagrams, _Tokens).

:- end_object.
