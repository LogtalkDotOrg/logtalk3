%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2017-2027 Paulo Moura <pmoura@logtalk.org>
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


:- object(metric_api_tests,
	extends(lgtunit)).

	:- info([
		version is 1:5:0,
		author is 'Paulo Moura',
		date is 2027-01-02,
		comment is 'API-level tests to exercise the entity/file/directory/library/all predicates in metrics.'
	]).

	cover(code_metric).
	cover(cc_metric).
	cover(noc_metric).
	cover(nor_metric).
	cover(upn_metric).
	cover(wmc_metric).
	cover(rfc_metric).
	cover(cogc_metric).
	cover(size_metric).
	:- if(current_object(lines_metric)).
		cover(lines_metric).
	:- endif.

	test(metric_api_cc, deterministic) :-
		run_metric_api(cc_metric).

	test(metric_api_noc, deterministic) :-
		run_metric_api(noc_metric).

	test(metric_api_nor, deterministic) :-
		run_metric_api(nor_metric).

	test(metric_api_upn, deterministic) :-
		run_metric_api(upn_metric).

	test(metric_api_wmc, deterministic) :-
		run_metric_api(wmc_metric).

	test(metric_api_rfc, deterministic) :-
		run_metric_api(rfc_metric).

	test(metric_api_cogc, deterministic) :-
		run_metric_api(cogc_metric).

	test(metric_scores_size, deterministic) :-
		aggregate_scores(size_metric, _, _).

	:- if(current_object(lines_metric)).
		test(metric_scores_lines, deterministic((Code > 0, All == Directory))) :-
			aggregate_scores(test_lines_metric, Directory, All),
			Directory = lines(Code, _, _).
	:- endif.

	test(entity_unknown_atom, false) :-
		noc_metric::entity(unknown_metric_test_entity).

	test(entity_unknown_compound, false) :-
		noc_metric::entity(unknown_metric_test_entity(_)).

	test(entity_known_identifiers, deterministic) :-
		noc_metric::entity(metric_sender(_)),
		noc_metric::entity(metric_updater(_)),
		noc_metric::entity(prot_a).

	test(file_score_default_options, deterministic(Score == Expected)) :-
		object_property(noc_metric, file(File)),
		noc_metric::default_options(Options),
		noc_metric<<file_score(File, Expected, Options),
		noc_metric::file_score(File, Score).

	test(file_score_unknown, false) :-
		noc_metric::file_score(unknown_metric_test_file, _).

	test(directory_score_unknown, false) :-
		noc_metric::directory_score(unknown_metric_test_directory, _).

	test(library_score_unknown, false) :-
		noc_metric::library_score(unknown_metric_test_library, _).

	test(file_score_not_applicable, false) :-
		object_property(expert_system, file(File)),
		dit_metric::file_score(File, _).

	test(rdirectory_cc, true((Root =\= Child, Total =:= Root + Child))) :-
		recursive_scores(cc_metric, Root, Child, Total).

	test(rdirectory_noc, true((T =:= R + C, TU =:= RU + CU))) :-
		recursive_scores(noc_metric, number_of_clauses(R, RU), number_of_clauses(C, CU), number_of_clauses(T, TU)).

	test(rdirectory_nor, true((T =:= R + C, TU =:= RU + CU))) :-
		recursive_scores(nor_metric, number_of_rules(R, RU), number_of_rules(C, CU), number_of_rules(T, TU)).

	test(rdirectory_upn, true(Total =:= Root + Child)) :-
		recursive_scores(upn_metric, Root, Child, Total).

	test(rdirectory_wmc, true(Total =:= Root + Child)) :-
		recursive_scores(wmc_metric, Root, Child, Total).

	test(rdirectory_rfc, true(Total =:= Root + Child)) :-
		recursive_scores(rfc_metric, Root, Child, Total).

	test(rdirectory_cogc, true(Total =:= Root + Child)) :-
		recursive_scores(cogc_metric, Root, Child, Total).

	test(rdirectory_size, true(Total =:= Root + Child)) :-
		recursive_scores(size_metric, Root, Child, Total).

	:- if(current_object(lines_metric)).
		test(rdirectory_lines, true((T =:= R + C, TC =:= RC + CC, TB =:= RB + CB))) :-
			recursive_scores(lines_metric, lines(R, RC, RB), lines(C, CC, CB), lines(T, TC, TB)).
	:- endif.

	test(rdirectory_exclude_directory, true(Total == Root)) :-
		object_property(noc_metric, file(_, Directory)),
		object_property(expert_system, file(_, SubDirectory)),
		Options = [exclude_directories([SubDirectory]), exclude_files([]), exclude_entities([])],
		noc_metric<<directory_score(Directory, Root, Options),
		noc_metric<<rdirectory_score(Directory, Total, Options).

	test(directory_exclude_module, deterministic) :-
		object_property(metric_test_module, file(Basename, Directory)),
		atom_concat(Directory, Basename, File),
		atom_concat(Directory, metric_test_module, Path),
		noc_metric::directory_score(Directory, number_of_clauses(Total, User)),
		forall(
			list::member(Excluded, [File, Basename, Path, metric_test_module]),
			(	Options = [exclude_files([Excluded]), exclude_entities([])],
				noc_metric<<directory_score(Directory, number_of_clauses(T, U), Options),
				lgtunit::assertion(Excluded, (Total =:= T + 1, User =:= U + 1))
			)
		).

	test(rdirectory_exclude_file, true((T =:= R + F, TU =:= RU + FU))) :-
		object_property(noc_metric, file(_, Directory)),
		object_property(expert_system, file(File)),
		noc_metric::default_options(Defaults),
		noc_metric<<file_score(File, number_of_clauses(F, FU), Defaults),
		noc_metric<<rdirectory_score(Directory, number_of_clauses(T, TU), Defaults),
		Options = [exclude_directories([]), exclude_files([File]), exclude_entities([])],
		noc_metric<<rdirectory_score(Directory, number_of_clauses(R, RU), Options).

	% select one file from each sibling library; only the lgtunit file should count
	test(aggregate_exclude_directories, deterministic) :-
		category_property(tool_diagnostics_common, file(_, DiagnosticsDirectory)),
		category_property(tool_diagnostics_common, file(Diagnostics)),
		category_property(lgtunit_messages, file(Messages)),
		exclude_other_files([Diagnostics, Messages], ExcludedFiles),
		Options = [
			exclude_directories([DiagnosticsDirectory]),
			exclude_libraries([startup, scratch_directory]),
			exclude_files(ExcludedFiles),
			exclude_entities([])
		],
		forall(
			(	list::member(Metric, [cc_metric, noc_metric, nor_metric, upn_metric, wmc_metric, rfc_metric, cogc_metric, size_metric, lines_metric]),
				current_object(Metric)
			),
			(	Metric<<library_score(lgtunit, Expected, Options),
				Metric<<rlibrary_score(tools, Recursive, Options),
				Metric<<all_score(All, Options),
				lgtunit::assertion(rlibrary(Metric), Recursive == Expected),
				lgtunit::assertion(all(Metric), All == Expected)
			)
		).

	% test all/0 separately for metrics that don't call cloc
	test(metric_api_coupling_all, deterministic) :-
		coupling_metric::all.

	test(metric_api_doc_all, deterministic) :-
		doc_metric::all.

	test(metric_api_halstead_all, deterministic) :-
		halstead_metric::all.

	% use one source file at the root and two in test_files;
	% this limits the number of calls to cloc when testing lines_metric
	recursive_scores(Metric, Root, Child, Total) :-
		object_property(Metric, file(_, Directory)),
		object_property(expert_system, file(_, SubDirectory)),
		object_property(code_metrics, file(Metrics)),
		object_property(obj_a, file(Entities)),
		object_property(expert_system, file(ThirdPartyEntities)),
		exclude_other_files([Metrics, Entities, ThirdPartyEntities], ExcludedFiles),
		Options = [exclude_directories([]), exclude_files(ExcludedFiles), exclude_entities([])],
		Metric<<directory_score(Directory, Root, Options),
		Metric<<directory_score(SubDirectory, Child, Options),
		Metric<<rdirectory_score(Directory, Total, Options).

	exclude_other_files(Files, ExcludedFiles) :-
		findall(
			File,
			(	logtalk::loaded_file(File),
				\+ list::member(File, Files)
			),
			ExcludedFiles
		).

	run_metric_api(Metric) :-
		Metric::entity(expert_system),
		object_property(expert_system, file(File)),
		Metric::file(File),
		logtalk::expand_library_path(core, Directory),
		Metric::directory(Directory),
		Metric::rdirectory(Directory),
		Metric::library(core),
		Metric::rlibrary(core),
		Metric::all,
		aggregate_scores(Metric, _, _).

	aggregate_scores(Metric, DirectoryScore, AllScore) :-
		object_property(expert_system, file(File)),
		Metric::file_score(File, FileScore),
		ground(FileScore),
		% the options library has no sub-libraries or loaded sub-directories
		logtalk::expand_library_path(options, Directory),
		atom_concat(Path, '/', Directory),
		Metric::directory_score(Path, DirectoryScore),
		Metric::rdirectory_score(Path, RecursiveDirectoryScore),
		Metric::library_score(options, LibraryScore),
		Metric::rlibrary_score(options, RecursiveLibraryScore),
		ground(DirectoryScore),
		DirectoryScore == RecursiveDirectoryScore,
		DirectoryScore == LibraryScore,
		DirectoryScore == RecursiveLibraryScore,
		Metric::all_score(AllScore),
		ground(AllScore).

:- end_object.
