%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2016-2027 Paulo Moura <pmoura@logtalk.org>
%  SPDX-FileCopyrightText: 2016 Barry Evans <barryevans@kyndi.com>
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
		version is 0:14:0,
		author is 'Barry Evans and Paulo Moura',
		date is 2027-01-02,
		comment is 'Unit tests for the "dead_code_scanner" tool.'
	]).

	:- uses(dead_code_scanner, [
		diagnostics/2, diagnostics/3, diagnostic/2, diagnostic/3,
		diagnostics_summary/2, diagnostics_summary/3,
		diagnostics_preflight/2, diagnostics_preflight/3,
		predicates/2, predicates/3, predicate/2, predicate/3,
		all/0, all/1,
		rlibrary/1, library/1,
		rdirectory/2, rdirectory/1, directory/1,
		file/1, file/2,
		entity/2, entity/1
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	:- uses(list, [
		length/2, member/2, memberchk/2
	]).

	:- uses(user, [
		atomic_list_concat/3
	]).

	cover(dead_code_scanner).

	% category tests

	test(dcs_tool_info_01, deterministic) :-
		object_property(dead_code_scanner, info(Info)),
		memberchk(version(Major:Minor:Patch), Info),
		atomic_list_concat([Major, Minor, Patch], '.', Version),
		dead_code_scanner::diagnostics_tool(dead_code_scanner, dead_code_scanner, Version, 'https://logtalk.org/', Properties),
		assertion(member(guid(_), Properties)),
		assertion(member(fingerprint_algorithm(canonical_finding_v1), Properties)),
		assertion(member(automation_id(target), Properties)),
		assertion(member(include_invocations(true), Properties)),
		assertion(member(include_git_metadata(true), Properties)),
		assertion(member(include_version_control_provenance(true), Properties)).

	test(dcs_stand_alone_category_01, deterministic) :-
		predicates(stand_alone_category, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_stand_alone_category_02, deterministic) :-
		setof(Predicate, predicate(stand_alone_category, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_category_01, deterministic) :-
		predicates(category, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_category_02, deterministic) :-
		setof(Predicate, predicate(category, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_findings_entity_01, deterministic) :-
		diagnostics(entity(category), Diagnostics),
		setof(Predicate, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_predicate(category, category, Predicate, Diagnostic)), Predicates),
		setof(RuleId-Confidence, Severity^Message^File^Lines^Properties^member(diagnostic(RuleId, Severity, Confidence, Message, context(category, category), File, Lines, Properties), Diagnostics), Metadata),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]),
		assertion(Metadata == [local_dead_code-medium]).

	test(dcs_findings_entity_02, deterministic) :-
		diagnostics(entity(category), Diagnostics, [exclude_predicates([dead_predicate/0, dead_non_terminal//0])]),
		setof(Predicate, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_predicate(category, category, Predicate, Diagnostic)), Predicates),
		assertion(Predicates == [
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0
		]).

	test(dcs_findings_entity_03, deterministic) :-
		diagnostics(entity(category), Diagnostics, [waive_findings([
			dead_predicate(local_dead_code, medium, _, category, category, dead_predicate/0, _, _),
			dead_predicate(local_dead_code, medium, _, category, category, dead_non_terminal//0, _, _)
		])]),
		setof(Predicate, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_predicate(category, category, Predicate, Diagnostic)), Predicates),
		assertion(Predicates == [
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0
		]).

	test(dcs_waive_findings, deterministic) :-
		Options = [waive_findings([dead_predicate(local_dead_code, high, _, object, dcs_test_module, unused/0, _, _)])],
		predicates(dcs_test_module, Predicates, Options),
		assertion(Predicates == [included/0]),
		findall(Predicate, predicate(dcs_test_module, Predicate, Options), Enumerated),
		assertion(Enumerated == [included/0]),
		retractall(reported_predicate(_)),
		file(dcs_test_module, Options),
		findall(Predicate, reported_predicate(Predicate), Reported),
		assertion(Reported == [included/0]).

	test(dcs_finding_entity_01, deterministic) :-
		setof(Diagnostic, diagnostic(entity(category), Diagnostic), Diagnostics),
		setof(Predicate, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_predicate(category, category, Predicate, Diagnostic)), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_finding_entity_02, deterministic) :-
		setof(
			Diagnostic,
			Properties^File^Lines^diagnostic(entity(category), Diagnostic, [waive_findings([dead_predicate(local_dead_code, medium, Properties, category, category, dead_predicate_1/0, File, Lines)])]),
			Diagnostics
		),
		setof(Predicate, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_predicate(category, category, Predicate, Diagnostic)), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_diagnostics_options_01, deterministic) :-
		diagnostics(entity(category), Diagnostics, [explanations(true)]),
		assertion(length(Diagnostics, 5)).

	test(dcs_diagnostics_options_02, deterministic) :-
		findall(Diagnostic, diagnostic(entity(category), Diagnostic, [explanations(false)]), Enumerated),
		assertion(length(Enumerated, 5)).

	test(dcs_diagnostics_options_03, deterministic) :-
		diagnostics_summary(entity(category), diagnostics_summary(entity(category), 1, 5, _Breakdown, _ContextSummaries), [explanations(true)]),
		true.

	test(dcs_diagnostics_options_04, deterministic) :-
		diagnostics_preflight(entity(category), Issues),
		diagnostics_preflight(entity(category), Issues0, [explanations(false)]),
		assertion(Issues0 == Issues).

	test(dcs_summary_entity_01, deterministic) :-
		diagnostics_summary(entity(category), Summary),
		assertion(Summary == diagnostics_summary(entity(category), 1, 5, diagnostic_breakdown([rule_count(local_dead_code, 5)], [severity_count(note, 5)], [confidence_count(medium, 5)]), [context_summary(context(category, category), 5, diagnostic_breakdown([rule_count(local_dead_code, 5)], [severity_count(note, 5)], [confidence_count(medium, 5)]))])).

	test(dcs_summary_entity_02, deterministic) :-
		diagnostics_summary(entity(category), Summary, [exclude_predicates([dead_predicate/0, dead_non_terminal//0])]),
		assertion(Summary == diagnostics_summary(entity(category), 1, 3, diagnostic_breakdown([rule_count(local_dead_code, 3)], [severity_count(note, 3)], [confidence_count(medium, 3)]), [context_summary(context(category, category), 3, diagnostic_breakdown([rule_count(local_dead_code, 3)], [severity_count(note, 3)], [confidence_count(medium, 3)]))])).

	test(dcs_summary_entity_03, deterministic) :-
		diagnostics_summary(entity(category), Summary, [waive_findings([dead_predicate(local_dead_code, medium, _, category, category, dead_predicate_1/0, _, _)])]),
		assertion(Summary == diagnostics_summary(entity(category), 1, 4, diagnostic_breakdown([rule_count(local_dead_code, 4)], [severity_count(note, 4)], [confidence_count(medium, 4)]), [context_summary(context(category, category), 4, diagnostic_breakdown([rule_count(local_dead_code, 4)], [severity_count(note, 4)], [confidence_count(medium, 4)]))])).

	test(dcs_summary_file_parametric, deterministic) :-
		object_property(parametric_object(_), file(File)),
		diagnostics_summary(file(File), diagnostics_summary(_, _, Total, _, Summaries)),
		findall(Count, member(context_summary(context(object, parametric_object(_)), Count, _), Summaries), ObjectCounts),
		findall(Count, member(context_summary(context(category, parametric_category(_)), Count, _), Summaries), CategoryCounts),
		assertion(ObjectCounts == [2]),
		assertion(CategoryCounts == [2]),
		findall(Count, member(context_summary(_, Count, _), Summaries), Counts),
		assertion(numberlist::sum(Counts, Total)).

	test(dcs_summary_distinct_contexts, variant(Counts, [parametric_object(_)-2, parametric_object(a)-2])) :-
		diagnostics(entity(parametric_object(Parameter)), General),
		diagnostics(entity(parametric_object(a)), Specific),
		list::append(General, Specific, Diagnostics),
		dead_code_scanner<<(^^context_summaries(Diagnostics, Summaries)),
		assertion(var(Parameter)),
		findall(Entity-Count, member(context_summary(context(object, Entity), Count, _), Summaries), Counts).

	test(dcs_summary_all_01, variant(SummaryContexts, Contexts)) :-
		diagnostics(all, Diagnostics),
		diagnostics_summary(all, diagnostics_summary(all, TotalContexts, TotalDiagnostics, _Breakdown, ContextSummaries)),
		findall(Context, member(diagnostic(_, _, _, _, Context, _, _, _), Diagnostics), Contexts0),
		list::msort(Contexts0, Contexts),
		findall(Context, (member(context_summary(Context, Count, _), ContextSummaries), integer::between(1, Count, _)), SummaryContexts),
		assertion(length(Diagnostics, TotalDiagnostics)),
		assertion(length(ContextSummaries, TotalContexts)).

	test(dcs_category_03, deterministic) :-
		predicates(category, Predicates, [exclude_predicates([dead_predicate/0, dead_non_terminal//0])]),
		assertion(Predicates == [
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0
		]).

	test(dcs_category_04, deterministic) :-
		setof(Predicate, predicate(category, Predicate, [exclude_predicates([dead_predicate/0, dead_non_terminal//0])]), Predicates),
		assertion(Predicates == [
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0
		]).

	% prototype tests

	test(dcs_stand_alone_prototype_01, deterministic) :-
		predicates(stand_alone_prototype, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_stand_alone_prototype_02, deterministic) :-
		setof(Predicate, predicate(stand_alone_prototype, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_prototype_01, deterministic) :-
		predicates(prototype, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_prototype_02, deterministic) :-
		setof(Predicate, predicate(prototype, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	% class and instance tests

	test(dcs_stand_alone_class_01, deterministic) :-
		predicates(stand_alone_class, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_stand_alone_class_02, deterministic) :-
		setof(Predicate, predicate(stand_alone_class, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_class_01, deterministic) :-
		predicates(class, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_class_02, deterministic) :-
		setof(Predicate, predicate(class, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_subclass_with_metaclass_01, deterministic) :-
		predicates(subclass_with_metaclass, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_subclass_with_metaclass_02, deterministic) :-
		setof(Predicate, predicate(subclass_with_metaclass, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_subclass_01, deterministic) :-
		predicates(subclass, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_subclass_02, deterministic) :-
		setof(Predicate, predicate(subclass, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_instance_01, deterministic) :-
		predicates(instance, Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	test(dcs_instance_02, deterministic) :-
		setof(Predicate, predicate(instance, Predicate), Predicates),
		assertion(Predicates == [
			dead_predicate/0,
			dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0,
			dead_non_terminal//0
		]).

	% the following tests ony check (for now) that the called
	% predicates succeed as expected and are deterministic

	test(dcs_predicates_2_01, deterministic) :-
		predicates(stand_alone_prototype, _).

	test(dcs_entity_1_01, deterministic) :-
		entity(stand_alone_prototype).

	test(dcs_entity_1_02, deterministic) :-
		entity(category).

	test(dcs_entity_2_01, deterministic) :-
		entity(category, [exclude_predicates([dead_predicate/0])]).

	test(dcs_all_0_01, deterministic) :-
		all.

	test(dcs_library_1_01, deterministic) :-
		library(options).

	test(dcs_rlibrary_1_01, deterministic) :-
		rlibrary(options).

	test(dcs_file_1_01, deterministic) :-
		object_property(stand_alone_prototype, file(File)),
		file(File).

	test(dcs_directory_1_01, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		directory(Directory).

	test(dcs_rdirectory_1_01, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		rdirectory(Directory).

	% the scanner and its test entities are loaded from different files in
	% the same sub-directory; preserve repetitions when checking enumeration
	test(dcs_diagnostic_rdirectory_01, variant(Sorted, Diagnostics)) :-
		test_directories(Root, _),
		findall(Diagnostic, diagnostic(rdirectory(Root), Diagnostic), Enumerated),
		list::msort(Enumerated, Sorted),
		diagnostics(rdirectory(Root), Diagnostics),
		assertion(member(diagnostic(local_dead_code, _, _, _, context(object, stand_alone_prototype), _, _, _), Diagnostics)).

	test(dcs_diagnostic_rdirectory_02, deterministic) :-
		test_directories(Root, _),
		object_property(dead_code_scanner, file(File)),
		Options = [exclude_files([File]), exclude_predicates([dead_predicate/0])],
		findall(
			Predicate,
			(	diagnostic(rdirectory(Root), Diagnostic, Options),
				diagnostic_predicate(category, category, Predicate, Diagnostic)
			),
			Predicates
		),
		list::msort(Predicates, Sorted),
		assertion(Sorted == [dead_predicate_1/0, dead_predicate_2/0, dead_predicate_3/0, dead_non_terminal//0]).

	test(dcs_diagnostic_rdirectory_03, deterministic) :-
		test_directories(Root, Directory),
		diagnostics(rdirectory(Root), Diagnostics, [exclude_directories([Directory])]),
		\+ member(diagnostic(_, _, _, _, context(object, stand_alone_prototype), _, _, _), Diagnostics).

	test(dcs_diagnostic_rlibrary_aliases, variant(Sorted, Diagnostics), [cleanup(remove_test_library_aliases)]) :-
		object_property(stand_alone_prototype, file(_, Directory)),
		{asserta(logtalk_library_path(dcs_test_alias, Directory))},
		{asserta(logtalk_library_path(dcs_test_library, Directory))},
		findall(Diagnostic, diagnostic(rlibrary(dcs_test_library), Diagnostic), Enumerated),
		list::msort(Enumerated, Sorted),
		diagnostics(rlibrary(dcs_test_library), Diagnostics),
		diagnostics(rlibrary(dcs_test_library), Filtered, [exclude_libraries([dcs_test_library])]),
		assertion(member(diagnostic(local_dead_code, _, _, _, context(object, stand_alone_prototype), _, _, _), Filtered)).

	test(dcs_diagnostic_rlibrary_exclude_directory, deterministic) :-
		logtalk::expand_library_path(tools, Root),
		logtalk::expand_library_path(tool_diagnostics, Excluded),
		logtalk::expand_library_path(lgtunit, Included),
		Options = [exclude_directories([Excluded]), exclude_libraries([])],
		assertion(dead_code_scanner<<rlibrary_path(Root, Included, Options)),
		\+ dead_code_scanner<<rlibrary_path(Root, Excluded, Options).

	test(dcs_diagnostic_all_exclude_file, deterministic) :-
		object_property(dcs_test_module, file(File)),
		Options = [exclude_files([File])],
		diagnostics(all, Diagnostics, Options),
		assertion(member(diagnostic(local_dead_code, _, _, _, context(object, stand_alone_prototype), _, _, _), Diagnostics)),
		\+ member(diagnostic(_, _, _, _, context(object, dcs_test_module), _, _, _), Diagnostics),
		retractall(reported_predicate(_)),
		all(Options),
		\+ reported_predicate(_).

	test(dcs_diagnostic_directory_exclude_module, deterministic) :-
		object_property(dcs_test_module, file(Basename, Directory)),
		atom_concat(Directory, Basename, File),
		atom_concat(Directory, dcs_test_module, Path),
		diagnostics(directory(Directory), Diagnostics),
		assertion(member(diagnostic(local_dead_code, _, _, _, context(object, dcs_test_module), _, _, _), Diagnostics)),
		forall(
			member(Excluded, [File, Basename, Path, dcs_test_module]),
			(	diagnostics(directory(Directory), Filtered, [exclude_files([Excluded])]),
				assertion(Filtered == [])
			)
		).

	test(dcs_diagnostic_all_exclude_directory, deterministic) :-
		object_property(stand_alone_prototype, file(_, Directory)),
		Options = [exclude_directories([Directory])],
		diagnostics(all, Before),
		assertion(member(diagnostic(local_dead_code, _, _, _, context(object, stand_alone_prototype), _, _, _), Before)),
		diagnostics(all, After, Options),
		\+ member(diagnostic(_, _, _, _, context(object, stand_alone_prototype), _, _, _), After),
		\+ member(diagnostic(_, _, _, _, context(category, category), _, _, _), After),
		diagnostics_preflight(all, Issues, Options),
		\+ (	member(preflight_issue(_, _, _, context(file, File), _, _, _), Issues),
			sub_atom(File, 0, _, _, Directory)
		).

	% tests for non-called predicates listed in uses/2 and use_module/2 directives

	:- if(current_logtalk_flag(modules, supported)).

		test(dcs_uses_directive_01, deterministic) :-
			setof(Predicate, predicate(predicate_directives, Predicate), Predicates),
			assertion(Predicates == [some_module:bar/2, some_module:baz/2, list::app/3, list::member/2, logtalk::dbg/1]).

		test(dcs_findings_uses_directive_01, deterministic) :-
			setof(Diagnostic, diagnostic(entity(predicate_directives), Diagnostic), Diagnostics),
			setof(Predicate, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_predicate(object, predicate_directives, Predicate, Diagnostic)), Predicates),
			setof(Classification, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_classification(Diagnostic, Classification)), ClassifiedPredicates),
			assertion(Predicates == [some_module:bar/2, some_module:baz/2, list::app/3, list::member/2, logtalk::dbg/1]),
			assertion(ClassifiedPredicates == [classification(unused_use_module_resource, some_module:bar/2), classification(unused_use_module_resource, some_module:baz/2), classification(unused_uses_resource, list::app/3), classification(unused_uses_resource, list::member/2), classification(unused_uses_resource, logtalk::dbg/1)]).

	:- else.

		test(dcs_uses_directive_01, deterministic) :-
			setof(Predicate, predicate(predicate_directives, Predicate), Predicates),
			assertion(Predicates == [list::app/3, list::member/2, logtalk::dbg/1]).

		test(dcs_findings_uses_directive_01, deterministic) :-
			setof(Diagnostic, diagnostic(entity(predicate_directives), Diagnostic), Diagnostics),
			setof(Predicate, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_predicate(object, predicate_directives, Predicate, Diagnostic)), Predicates),
			setof(Classification, Diagnostic^(member(Diagnostic, Diagnostics), diagnostic_classification(Diagnostic, Classification)), ClassifiedPredicates),
			assertion(Predicates == [list::app/3, list::member/2, logtalk::dbg/1]),
			assertion(ClassifiedPredicates == [classification(unused_uses_resource, list::app/3), classification(unused_uses_resource, list::member/2), classification(unused_uses_resource, logtalk::dbg/1)]).

	:- endif.

	% tests for option validation

	test(dcs_exclude_directories_option_01, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		rdirectory(Directory, [exclude_directories([foo, bar])]).

	test(dcs_exclude_files_option_01, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		rdirectory(Directory, [exclude_files([foo, bar])]).

	test(dcs_exclude_libraries_option_01, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		rdirectory(Directory, [exclude_libraries([foo, bar])]).

	test(dcs_exclude_entities_option_01, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		rdirectory(Directory, [exclude_entities([foo, bar])]).

	test(dcs_exclude_entities_option_02, deterministic) :-
		diagnostics(file(test_entities), Before),
		assertion(member(diagnostic(_, _, _, _, context(object, parametric_object(_)), _, _, _), Before)),
		assertion(member(diagnostic(_, _, _, _, context(category, parametric_category(_)), _, _, _), Before)),
		Options = [exclude_entities([parametric_object(_), parametric_category(_), stand_alone_prototype])],
		diagnostics(file(test_entities), After, Options),
		assertion(member(diagnostic(_, _, _, _, context(category, category), _, _, _), After)),
		\+ member(diagnostic(_, _, _, _, context(object, parametric_object(_)), _, _, _), After),
		\+ member(diagnostic(_, _, _, _, context(category, parametric_category(_)), _, _, _), After),
		\+ member(diagnostic(_, _, _, _, context(object, stand_alone_prototype), _, _, _), After).

	test(dcs_exclude_entities_option_03, error(domain_error(option, exclude_entities([42])))) :-
		diagnostics(file(test_entities), _, [exclude_entities([42])]).

	test(dcs_exclude_predicates_option_01, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		rdirectory(Directory, [exclude_predicates([foo/1, bar//2])]).

	test(dcs_waive_findings_option_01, deterministic) :-
		logtalk::expand_library_path(options, Directory),
		rdirectory(Directory, [waive_findings([dead_predicate(local_dead_code, medium, _, object, foo, bar/1, _, _)])]).

	test(dcs_preflight_01, deterministic) :-
		current_logtalk_flag(source_data, OldSourceData),
		current_logtalk_flag(optimize, OldOptimize),
		set_logtalk_flag(source_data, on),
		set_logtalk_flag(optimize, on),
		logtalk_load(test_entities, [reload(always), unknown_entities(silent)]),
		diagnostics_preflight(file(test_entities), Issues),
		set_logtalk_flag(source_data, OldSourceData),
		set_logtalk_flag(optimize, OldOptimize),
		logtalk_load(test_entities, [reload(always), source_data(on), unknown_entities(silent)]),
		assertion(Issues == []).

	test(dcs_preflight_02, deterministic) :-
		logtalk_load(test_entities, [reload(always), source_data(off), optimize(off), unknown_entities(silent)]),
		diagnostics_preflight(file(test_entities), Issues),
		logtalk_load(test_entities, [reload(always), source_data(on), unknown_entities(silent)]),
		assertion(length(Issues, 2)),
		assertion(member(preflight_issue(missing_analysis_prerequisite, note, _, context(file, _), _, 0-0, [prerequisite(optimize)]), Issues)),
		assertion(member(preflight_issue(missing_analysis_prerequisite, warning, _, context(file, _), _, 0-0, [prerequisite(source_data)]), Issues)).

	test(dcs_preflight_loader, true(Issues == [])) :-
		diagnostics_preflight(file(lgtunit(loader)), Issues).

	test(dcs_preflight_unknown_source_data, true(Issues == [])) :-
		current_logtalk_flag(source_data, OldSourceData),
		set_logtalk_flag(source_data, off),
		logtalk_load(test_entities, [reload(always), optimize(on), unknown_entities(silent)]),
		set_logtalk_flag(source_data, OldSourceData),
		diagnostics_preflight(file(test_entities), Issues),
		logtalk_load(test_entities, [reload(always), source_data(on), unknown_entities(silent)]).

	test(dcs_preflight_source_data_off, deterministic, [cleanup(restore_test_entities)]) :-
		object_property(stand_alone_prototype, file(File)),
		test_directories(Root, Directory),
		{asserta(logtalk_library_path(dcs_test_library, Directory))},
		logtalk_load(test_entities, [reload(always), source_data(off), optimize(on), unknown_entities(silent)]),
		Issue = preflight_issue(missing_analysis_prerequisite, warning, _, context(file, File), File, 0-0, [prerequisite(source_data)]),
		diagnostics_preflight(file(File), [Issue]),
		forall(
			member(Target, [directory(Directory), rdirectory(Root), library(dcs_test_library), rlibrary(dcs_test_library), all]),
			(	diagnostics_preflight(Target, Issues),
				assertion(member(Issue, Issues)),
				diagnostics_preflight(Target, Filtered, [exclude_files([File])]),
				\+ member(Issue, Filtered)
			)
		),
		diagnostics_preflight(rdirectory(Root), Excluded, [exclude_directories([Directory])]),
		\+ member(Issue, Excluded).

	test(dcs_preflight_warning_01, deterministic) :-
		retractall(preflight_warning(_)),
		current_logtalk_flag(source_data, OldSourceData),
		current_logtalk_flag(optimize, OldOptimize),
		set_logtalk_flag(source_data, on),
		set_logtalk_flag(optimize, on),
		logtalk_load(test_entities, [reload(always), unknown_entities(silent)]),
		file(test_entities),
		set_logtalk_flag(source_data, OldSourceData),
		set_logtalk_flag(optimize, OldOptimize),
		logtalk_load(test_entities, [reload(always), source_data(on), unknown_entities(silent)]),
		\+ preflight_warning(_).

	test(dcs_preflight_warning_02, deterministic) :-
		retractall(preflight_warning(_)),
		logtalk_load(test_entities, [reload(always), source_data(off), optimize(off), unknown_entities(silent)]),
		file(test_entities),
		logtalk_load(test_entities, [reload(always), source_data(on), unknown_entities(silent)]),
		setof(Warning, preflight_warning(Warning), Warnings),
		assertion(subsumes_term([
			missing_analysis_prerequisite(_, optimize),
			missing_analysis_prerequisite(_, source_data)
		], Warnings)).

	test(dcs_local_dead_code_confidence_01, deterministic) :-
		current_logtalk_flag(source_data, OldSourceData),
		current_logtalk_flag(optimize, OldOptimize),
		set_logtalk_flag(source_data, on),
		set_logtalk_flag(optimize, on),
		logtalk_load(test_entities, [reload(always), unknown_entities(silent)]),
		diagnostics(file(test_entities), Diagnostics),
		set_logtalk_flag(source_data, OldSourceData),
		set_logtalk_flag(optimize, OldOptimize),
		logtalk_load(test_entities, [reload(always), source_data(on), unknown_entities(silent)]),
		assertion(member(diagnostic(local_dead_code, warning, high, _, context(category, category), _, _, Properties), Diagnostics)),
		assertion(member(finding_properties(FindingProperties), Properties)),
		assertion(member(optimize(on), FindingProperties)).

	test(dcs_local_dead_code_confidence_include, deterministic) :-
		once(object_property(dcs_test_module, defines(included/0, Properties))),
		memberchk(include(File), Properties),
		memberchk(lines(Start, End), Properties),
		diagnostics(entity(dcs_test_module), Diagnostics),
		assertion(member(diagnostic(local_dead_code, warning, high, _, context(object, dcs_test_module), File, Start-End, [
			finding_properties([source_data(on), optimize(on)]), entity_kind(object), entity(dcs_test_module), predicate(included/0)
		]), Diagnostics)).

	% suppress all messages from the "dead_code_scanner"
	% component to not pollute the unit tests output

	:- private(preflight_warning/1).
	:- dynamic(preflight_warning/1).

	:- private(reported_predicate/1).
	:- dynamic(reported_predicate/1).

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(Message, _Kind, dead_code_scanner, _Tokens) :-
		Message = missing_analysis_prerequisite(_, _),
		assertz(preflight_warning(Message)).
	logtalk::message_hook(dead_predicate(_, _, _, object, dcs_test_module, Predicate, _, _), warning, dead_code_scanner, _Tokens) :-
		assertz(reported_predicate(Predicate)).
	logtalk::message_hook(_Message, _Kind, dead_code_scanner, _Tokens).

	test_directories(Root, Directory) :-
		object_property(stand_alone_prototype, file(_, Directory)),
		atom_concat(Path, '/', Directory),
		os::decompose_file_name(Path, Root, _).

	remove_test_library_aliases :-
		{retractall(logtalk_library_path(dcs_test_library, _))},
		{retractall(logtalk_library_path(dcs_test_alias, _))}.

	restore_test_entities :-
		remove_test_library_aliases,
		logtalk_load(test_entities, [reload(always), source_data(on), unknown_entities(silent)]).

	diagnostic_predicate(EntityKind, Entity, Predicate, diagnostic(_RuleId, _Severity, _Confidence, _Message, context(EntityKind, Entity), _File, _Lines, Properties)) :-
		member(predicate(Predicate), Properties).

	diagnostic_classification(diagnostic(RuleId, _Severity, _Confidence, _Message, _Context, _File, _Lines, Properties), classification(RuleId, Predicate)) :-
		member(predicate(Predicate), Properties).

:- end_object.
