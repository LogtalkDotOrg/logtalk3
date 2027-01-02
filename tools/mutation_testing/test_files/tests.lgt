%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2026-2027 Paulo Moura <pmoura@logtalk.org>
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
		version is 1:7:0,
		author is 'Paulo Moura',
		date is 2027-01-01,
		comment is 'Unit tests for the "mutation_testing" tool.'
	]).

	:- uses(lgtunit, [
		assertion/1, assertion/2
	]).

	:- uses(list, [
		length/2, member/2, memberchk/2
	]).

	cover(mutation_testing).
	cover(mutation_testing_messages).
	cover(mutator_common).
	% default mutators
	cover(fail_insertion(_, _, _, _, _)).
	cover(body_goal_negation(_, _, _, _, _)).
	cover(relational_operator_inversion(_, _, _, _, _)).
	cover(relational_operator_replacement(_, _, _, _, _)).
	cover(arithmetic_operator_replacement(_, _, _, _, _)).
	cover(truth_literal_flip(_, _, _, _, _)).
	cover(head_arguments_mutation(_, _, _, _, _)).
	cover(head_arguments_reordering(_, _, _, _, _)).
	cover(clauses_reordering(_, _, _, _, _)).
	cover(scope_directive_replacement(_, _, _, _, _)).
	cover(predicate_directive_suppression(_, _, _, _, _)).
	cover(uses_directive_resource_deletion(_, _, _, _, _)).

	cleanup :-
		^^clean_file('mutation_test_report.txt'),
		^^clean_file('mutation_text_report.txt'),
		^^clean_file('mutation_json_report.json'),
		^^clean_file('mutation_absolute_report.txt').

	report_schema_available(Path) :-
		^^file_path('mutation-testing-report-schema.json', Path),
		os::file_exists(Path).

	% predicate_mutants/3 tests

	test(mt_predicate_mutants_3_01, all(Object-Predicate == mt_other_sample-(check/1))) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, Mutants),
		assertion(Mutants \== []),
		member(mutant(Object, Predicate, _, _, _), Mutants).

	% predicate_mutants/4 tests

	test(mt_predicate_mutants_4_01, deterministic) :-
		mutation_testing::predicate_mutants(mt_sample, check/1, Mutants, [mutators([fail_insertion])]),
		Mutants = [mutant(mt_sample, check/1, _, fail_insertion, _)| _].

	test(mt_predicate_mutants_4_02, deterministic(Length == 4)) :-
		mutation_testing::predicate_mutants(mt_fail_insertion, a/0, Mutants, [mutators([fail_insertion])]),
		length(Mutants, Length).

	test(mt_predicate_mutants_4_03, deterministic(Clauses == [1, 1, 2, 2, 3, 3, 4, 4])) :-
		mutation_testing::predicate_mutants(mt_dcg_sample, dcg_multi//0, Mutants, [mutators([fail_insertion]), max_mutations_per_mutator(all)]),
		findall(Clause, member(mutant(mt_dcg_sample, dcg_multi//0, clause(Clause), fail_insertion, _), Mutants), Clauses).

	test(mt_predicate_mutants_4_04, deterministic(Mutants == [])) :-
		mutation_testing::predicate_mutants(mt_dcg_sample, dcg_multi//0, Mutants, [mutators([body_goal_negation])]).

	% entity_mutants/2 tests

	test(mt_entity_mutants_2_01, deterministic(Mutants \== [])) :-
		mutation_testing::entity_mutants(mt_other_sample, Mutants).

	test(mt_entity_mutants_2_02, deterministic(Length == 7)) :-
		mutation_testing::entity_mutants(mt_fail_insertion, Mutants, [mutators([fail_insertion])]),
		length(Mutants, Length).

	% entity_mutants/3 tests

	test(mt_entity_mutants_3_01, subsumes(mutant(mt_other_sample, _, _, fail_insertion, _), Mutant)) :-
		mutation_testing::entity_mutants(mt_other_sample, Mutants, [mutators([fail_insertion])]),
		memberchk(Mutant, Mutants).

	test(mt_entity_mutants_3_02, deterministic) :-
		mutation_testing::entity_mutants(mt_dcg_sample, Mutants, [mutators([fail_insertion]), max_mutations_per_mutator(1)]),
		memberchk(mutant(mt_dcg_sample, dcg_multi//0, clause(1), fail_insertion, 1), Mutants),
		memberchk(mutant(mt_dcg_sample, dcg_multi_check/1, clause(1), fail_insertion, 1), Mutants).

	test(mt_entity_mutants_occurrence_01, deterministic(Mutants == [mutant(mt_other_sample, check/1, clause(1), fail_insertion, 1), mutant(mt_other_sample, check/1, clause(1), fail_insertion, 2)])) :-
		mutation_testing::entity_mutants(mt_other_sample, Mutants, [mutators([fail_insertion])]).

	test(mt_entity_mutants_ordering_01, deterministic) :-
		mutation_testing::entity_mutants(mt_other_sample, Mutants, [mutators([fail_insertion, body_goal_negation])]),
		assertion(Mutants == [
			mutant(mt_other_sample, check/1, clause(1), fail_insertion, 1),
			mutant(mt_other_sample, check/1, clause(1), fail_insertion, 2),
			mutant(mt_other_sample, check/1, clause(1), body_goal_negation, 1)
		]).

	test(mt_entity_mutants_occurrence_02, deterministic) :-
		mutation_testing::entity_mutants(mt_other_sample, Mutants, [mutators([fail_insertion, body_goal_negation, relational_operator_replacement])]),
		memberchk(mutant(mt_other_sample, check/1, clause(1), fail_insertion, 1), Mutants),
		memberchk(mutant(mt_other_sample, check/1, clause(1), body_goal_negation, 1), Mutants),
		memberchk(mutant(mt_other_sample, check/1, clause(1), relational_operator_replacement, 1), Mutants).

	test(mt_entity_mutants_head_arguments_reordering_occurrence_01, deterministic) :-
		mutation_testing::entity_mutants(mt_code_coverage, Mutants, [mutators([head_arguments_reordering])]),
		memberchk(mutant(mt_code_coverage, p/2, _ClauseIndex, head_arguments_reordering, _Occurrence), Mutants).

	test(mt_entity_mutants_scope_directive_replacement_occurrence_01, deterministic(Mutants == [mutant(mt_other_sample, check/1, directive(1), scope_directive_replacement, 1), mutant(mt_other_sample, check/1, directive(1), scope_directive_replacement, 2)])) :-
		mutation_testing::entity_mutants(mt_other_sample, Mutants, [mutators([scope_directive_replacement])]).

	test(mt_predicate_mutants_predicate_directive_suppression_01, deterministic(Length == 2)) :-
		mutation_testing::predicate_mutants(mt_predicate_directives_sample, local_dynamic/1, Mutants, [mutators([predicate_directive_suppression])]),
		length(Mutants, Length).

	test(mt_predicate_mutants_uses_directive_resource_deletion_01, deterministic(Mutants == [mutant(mt_predicate_directives_sample, resource/1, directive(1), uses_directive_resource_deletion, 1)])) :-
		mutation_testing::predicate_mutants(mt_predicate_directives_sample, resource/1, Mutants, [mutators([uses_directive_resource_deletion])]).

	test(mt_predicate_mutants_uses_directive_resource_deletion_02, deterministic(Mutants == [mutant(mt_predicate_directives_sample, resource_alias/1, directive(1), uses_directive_resource_deletion, 1)])) :-
		mutation_testing::predicate_mutants(mt_predicate_directives_sample, resource_alias/1, Mutants, [mutators([uses_directive_resource_deletion])]).

	% library_mutants/3 tests

	test(mt_library_mutants_3_01, deterministic(Mutants \== [])) :-
		loaded_test_library(Library),
		mutation_testing::library_mutants(Library, Mutants, [include_entities([mt_other_sample]), mutators([fail_insertion])]).

	test(mt_directory_mutants_3_01, deterministic(Mutants \== [])) :-
		loaded_test_directory(Directory),
		mutation_testing::directory_mutants(Directory, Mutants, [include_entities([mt_other_sample]), mutators([fail_insertion])]).

	test(mt_parametric_category_mutants, deterministic) :-
		loaded_test_library(Library),
		loaded_test_directory(Directory),
		Options = [mutators([fail_insertion]), max_mutations_per_mutator(1)],
		mutation_testing::entity_mutants(mt_limit_category(_), Direct, Options),
		assertion(Direct = [mutant(mt_limit_category(_), above/1, clause(1), fail_insertion, 1)]),
		Selection = [include_entities([mt_limit_category(_)])| Options],
		mutation_testing::library_mutants(Library, FromLibrary, Selection),
		mutation_testing::directory_mutants(Directory, FromDirectory, Selection),
		assertion(lgtunit::variant(Direct, FromLibrary)),
		assertion(lgtunit::variant(Direct, FromDirectory)).

	test(mt_parametric_entity_filters, variant(Mutants, [mutant(mt_limit_object(_), below/1, clause(1), fail_insertion, 1)])) :-
		loaded_test_directory(Directory),
		mutation_testing::directory_mutants(Directory, Mutants, [
			include_entities([mt_limit_category(_), mt_limit_object(_)]),
			exclude_entities([mt_limit_category(_)]),
			mutators([fail_insertion]), max_mutations_per_mutator(1)
		]).

	test(mt_invalid_entity_filter, error(domain_error(option, include_entities([42])))) :-
		loaded_test_directory(Directory),
		mutation_testing::directory_mutants(Directory, _, [include_entities([42])]).

	% report_predicate/4 tests

	test(mt_report_predicate_4_01, deterministic) :-
		mutation_testing::report_predicate(mt_other_sample, check/1, report(mt_other_sample, summary(Total, _Killed, _Survived, _Untested, _Timeout, _NoCoverage, _Errors, _Score, _Threshold, _Passed), Results), [
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			sampling(count(1)),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(Total == 1),
		assertion(subsumes_term([mutant_result(1, _, _)], Results)).

	% report_entity/3 tests

	test(mt_report_entity_3_01, deterministic) :-
		mutation_testing::report_entity(mt_other_sample, report(mt_other_sample, summary(Total, Killed, Survived, Untested, Timeout, NoCoverage, Errors, _Score, Threshold, Passed), Results), [
			mutators([fail_insertion]),
			sampling(count(3)),
			threshold(0.0),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(Total == 2),
		assertion(Killed == 2),
		Accounted is Killed + Survived + Untested + Timeout + NoCoverage + Errors,
		assertion(Accounted == Total),
		assertion(Threshold =:= 0),
		assertion(Passed == true),
		assertion(Results = [mutant_result(1, _, _)| _]).

	test(mt_report_entity_3_02, deterministic) :-
		mt_mutation_state::set(original),
		mutation_testing::report_entity(mt_other_sample, report(mt_other_sample, summary(Total, Killed, Survived, Untested, Timeout, NoCoverage, Errors, _Score, _Threshold, _Passed), _), [
			mutators([fail_insertion, relational_operator_replacement]),
			max_mutations_per_mutator(1),
			sampling(count(2)),
			threshold(0.0),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(Total == 2),
		assertion(Killed == 2),
		Accounted is Killed + Survived + Untested + Timeout + NoCoverage + Errors,
		assertion(Accounted == Total),
		% verify subprocess execution didn't affect main process state
		mt_mutation_state::get(State),
		assertion(State == original).

	% report_library/3 tests

	test(mt_report_library_3_01, deterministic) :-
		loaded_test_library(Library),
		mutation_testing::report_library(Library, report(library(Library), [report(mt_other_sample, summary(Total, _Killed, _Survived, _Untested, _Timeout, _NoCoverage, _Errors, _Score, _Threshold, _Passed), Results)]), [
			include_entities([mt_other_sample]),
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			sampling(count(1)),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(Total == 1),
		assertion(subsumes_term([mutant_result(1, _, _)], Results)).

	% report_directory/3 tests

	test(mt_report_directory_3_01, deterministic) :-
		loaded_test_directory(Directory),
		mutation_testing::report_directory(Directory, report(directory(Directory), [report(mt_other_sample, summary(Total, _Killed, _Survived, _Untested, _Timeout, _NoCoverage, _Errors, _Score, _Threshold, _Passed), Results)]), [
			include_entities([mt_other_sample]),
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			sampling(count(1)),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(Total == 1),
		assertion(subsumes_term([mutant_result(1, _, _)], Results)).

	test(mt_report_directory_parametric_category, deterministic) :-
		loaded_test_directory(Directory),
		mutation_testing::report_directory(Directory, report(directory(Directory), Reports), [
			include_entities([mt_limit_category(_)]),
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			tester_file_name('subprocess_tester.lgt')
		]),
		Reports = [report(mt_limit_category(_), _, [mutant_result(1, mutant(mt_limit_category(_), above/1, clause(1), fail_insertion, 1), killed)])].

	% predicate/2 tests

	test(mt_predicate_2_01, false) :-
		mutation_testing::predicate(mt_sample, missing/1).

	% predicate/3 tests

	test(mt_predicate_3_01, deterministic) :-
		^^suppress_text_output,
		mutation_testing::predicate(mt_sample, check/1, [
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			sampling(count(1)),
			threshold(0.0),
			format(none),
			tester_file_name('subprocess_tester.lgt')
		]).

	test(mt_predicate_3_02, fail) :-
		mutation_testing::predicate(mt_sample, missing/1, []).

	% entity/2 tests

	test(mt_entity_2_01, deterministic) :-
		^^suppress_text_output,
		mutation_testing::entity(mt_code_coverage, [
			mutators([head_arguments_reordering]),
			max_mutations_per_mutator(1),
			sampling(count(3)),
			threshold(0.0),
			format(none),
			tester_file_name('subprocess_tester.lgt')
		]).

	% library/1 tests

	test(mt_library_1_02, fail) :-
		mutation_testing::library('this_library_should_not_exist_for_tests').

	% library/2 tests

	test(mt_library_2_01, deterministic) :-
		^^suppress_text_output,
		loaded_test_library(Library),
		mutation_testing::library(Library, [
			include_entities([this_entity_is_not_loaded]),
			mutators([fail_insertion]),
			sampling(count(1)),
			threshold(0.0),
			tester_file_name('subprocess_tester.lgt')
		]).

	% directory/1 tests

	test(mt_directory_1_02, fail) :-
		mutation_testing::directory('/this_directory_should_not_exist_for_tests').

	% directory/2 tests

	test(mt_directory_2_01, deterministic) :-
		^^suppress_text_output,
		loaded_test_directory(Directory),
		mutation_testing::directory(Directory, [
			include_entities([this_entity_is_not_loaded]),
			mutators([fail_insertion]),
			sampling(count(1)),
			threshold(0.0),
			tester_file_name('subprocess_tester.lgt')
		]).

	% default mutator tests

	test(mt_mutator_fail_insertion_01, deterministic) :-
		load_with_hook(fail_insertion(mt_sample, check/1, 1, 1, false)),
		assertion(\+ mt_sample::check(1)),
		assertion(mt_other_sample::check(1)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::check(1)),
		assertion(mt_other_sample::check(1)).

	test(mt_mutator_fail_insertion_02, deterministic) :-
		load_with_hook(fail_insertion(mt_sample, multi_clause/1, 1, 1, false)),
		assertion(mt_sample::multi_clause_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::multi_clause_check).

	test(mt_mutator_fail_insertion_03, deterministic) :-
		load_with_hook(fail_insertion(mt_sample, multi_clause/1, 2, 2, false)),
		assertion(\+ mt_sample::multi_clause_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::multi_clause_check).

	test(mt_mutator_fail_insertion_dcg_01, true) :-
		load_with_hook(fail_insertion(mt_dcg_sample, dcg_multi//0, 2, 4, false)),
		assertion(\+ mt_dcg_sample::dcg_multi_check(b)),
		assertion(mt_dcg_sample::dcg_multi_check(a)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_dcg_sample::dcg_multi_check(b)).

	test(mt_mutator_fail_insertion_dcg_02, deterministic) :-
		load_with_hook(fail_insertion(mt_dcg_sample, dcg_multi//0, 1, 1, false)),
		assertion(mt_dcg_sample::dcg_multi),
		assertion(\+ mt_dcg_sample::dcg_multi_check(a)),
		logtalk_load(test_entities, [reload(always), source_data(on)]).

	test(mt_mutator_fail_insertion_dcg_03, deterministic) :-
		load_with_hook(fail_insertion(mt_dcg_sample, dcg_guard/0, 1, 1, false)),
		assertion(\+ mt_dcg_sample::dcg_guard),
		assertion(mt_dcg_sample::dcg_guard_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]).

	test(mt_mutator_body_goal_negation_01, deterministic) :-
		load_with_hook(body_goal_negation(mt_sample, check/1, 1, 1, false)),
		assertion(\+ mt_sample::check(1)),
		assertion(mt_other_sample::check(1)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::check(1)),
		assertion(mt_other_sample::check(1)).

	test(mt_mutator_body_goal_negation_02, deterministic) :-
		load_with_hook(body_goal_negation(mt_sample, neg_multi/1, 1, 1, false)),
		assertion(mt_sample::neg_multi_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::neg_multi_check).

	test(mt_mutator_body_goal_negation_03, deterministic) :-
		load_with_hook(body_goal_negation(mt_sample, check/1, 1, 2, false)),
		assertion(\+ mt_sample::check(1)),
		assertion(mt_other_sample::check(1)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::check(1)),
		assertion(mt_other_sample::check(1)).

	test(mt_mutator_body_goal_negation_dcg_01, deterministic) :-
		load_with_hook(body_goal_negation(mt_dcg_sample, dcg_guard//0, 1, 1, false)),
		assertion(\+ mt_dcg_sample::dcg_guard_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_dcg_sample::dcg_guard_check).

	test(mt_mutator_relational_operator_inversion_01, true) :-
		load_with_hook(relational_operator_inversion(mt_sample, target/2, 1, 1, false)),
		assertion(\+ mt_sample::check(1)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::check(1)).

	test(mt_mutator_relational_operator_inversion_02, true) :-
		load_with_hook(relational_operator_inversion(mt_sample, term_target/2, 1, 1, false)),
		assertion(\+ mt_sample::term_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::term_check).

	test(mt_mutator_relational_operator_inversion_03, true) :-
		load_with_hook(relational_operator_inversion(mt_sample, disj_cmp/1, 1, 1, false)),
		assertion(\+ mt_sample::disj_cmp_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::disj_cmp_check).

	test(mt_mutator_relational_operator_inversion_dcg_01, true) :-
		load_with_hook(relational_operator_inversion(mt_dcg_sample, dcg_guard//0, 1, 1, false)),
		assertion(\+ mt_dcg_sample::dcg_guard_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_dcg_sample::dcg_guard_check).

	test(mt_mutator_relational_operator_replacement_01, true) :-
		load_with_hook(relational_operator_replacement(mt_sample, target/2, 1, 1, false)),
		assertion(\+ mt_sample::check(1)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::check(1)).

	test(mt_mutator_relational_operator_replacement_02, true) :-
		load_with_hook(relational_operator_replacement(mt_sample, term_target/2, 1, 1, false)),
		assertion(\+ mt_sample::term_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::term_check).

	test(mt_mutator_relational_operator_replacement_03, true) :-
		load_with_hook(relational_operator_replacement(mt_sample, disj_cmp/1, 1, 1, false)),
		assertion(\+ mt_sample::disj_cmp_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::disj_cmp_check).

	test(mt_mutator_relational_operator_replacement_dcg_01, true) :-
		load_with_hook(relational_operator_replacement(mt_dcg_sample, dcg_guard//0, 1, 1, false)),
		assertion(\+ mt_dcg_sample::dcg_guard_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_dcg_sample::dcg_guard_check).

	test(mt_mutator_arithmetic_operator_replacement_01, deterministic) :-
		load_with_hook(arithmetic_operator_replacement(mt_sample, target/2, 1, 1, false)),
		assertion(\+ mt_sample::check(1)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::check(1)).

	test(mt_mutator_arithmetic_operator_replacement_02, deterministic) :-
		load_with_hook(arithmetic_operator_replacement(mt_sample, arithmetic_value/1, 1, 1, false)),
		mt_sample::arithmetic_value(Value),
		assertion(Value == 7),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		mt_sample::arithmetic_value(OriginalValue),
		assertion(OriginalValue == 5).

	test(mt_mutator_arithmetic_operator_replacement_dcg_01, deterministic) :-
		load_with_hook(arithmetic_operator_replacement(mt_dcg_sample, dcg_arithmetic//1, 1, 1, false)),
		mt_dcg_sample::dcg_arithmetic_check(Value),
		assertion(Value == 0),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		mt_dcg_sample::dcg_arithmetic_check(OriginalValue),
		assertion(OriginalValue == 2).

	test(mt_mutator_truth_literal_flip_01, deterministic) :-
		load_with_hook(truth_literal_flip(mt_sample, always_true/0, 1, 1, false)),
		assertion(\+ mt_sample::always_true),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::always_true).

	test(mt_mutator_truth_literal_flip_02, deterministic) :-
		load_with_hook(truth_literal_flip(mt_sample, truth_choice/0, 1, 1, false)),
		assertion(\+ mt_sample::truth_choice),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::truth_choice).

	test(mt_mutator_truth_literal_flip_dcg_01, deterministic) :-
		load_with_hook(truth_literal_flip(mt_dcg_sample, dcg_truth//0, 1, 1, false)),
		assertion(\+ mt_dcg_sample::dcg_truth_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_dcg_sample::dcg_truth_check).

	test(mt_mutator_head_arguments_mutation_01, deterministic) :-
		load_with_hook(head_arguments_mutation(mt_sample, head_bound_atom_integer/2, 1, 1, false)),
		assertion(\+ mt_sample::head_bound_atom_integer_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::head_bound_atom_integer_check).

	test(mt_mutator_head_arguments_mutation_dcg_01, deterministic) :-
		load_with_hook(head_arguments_mutation(mt_dcg_sample, dcg_head_bound//1, 1, 1, false)),
		assertion(\+ mt_dcg_sample::dcg_head_bound_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_dcg_sample::dcg_head_bound_check).

	test(mt_mutator_head_arguments_reordering_01, deterministic) :-
		load_with_hook(head_arguments_reordering(mt_sample, pair_match/2, 1, 1, false)),
		assertion(\+ mt_sample::pair_match_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_sample::pair_match_check).

	test(mt_mutator_head_arguments_reordering_dcg_01, deterministic) :-
		load_with_hook(head_arguments_reordering(mt_dcg_sample, dcg_pair//2, 1, 1, false)),
		assertion(\+ mt_dcg_sample::dcg_pair_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_dcg_sample::dcg_pair_check).

	test(mt_mutator_clauses_reordering_01, deterministic) :-
		load_with_hook(clauses_reordering(mt_sample, ordered_choice/1, 1, 1, false)),
		mt_sample::ordered_choice_check(Value),
		assertion(Value == second),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		mt_sample::ordered_choice_check(OriginalValue),
		assertion(OriginalValue == first).

	test(mt_mutator_clauses_reordering_dcg_01, deterministic) :-
		load_with_hook(clauses_reordering(mt_dcg_sample, dcg_ordered_choice//1, 1, 1, false)),
		mt_dcg_sample::dcg_ordered_choice_check(Value),
		assertion(Value == second),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		mt_dcg_sample::dcg_ordered_choice_check(OriginalValue),
		assertion(OriginalValue == first).

	test(mt_mutator_clauses_reordering_02, deterministic(Length == 5)) :-
		mutation_testing::predicate_mutants(mt_clauses_reordering, p/1, Mutants, [mutators([clauses_reordering])]),
		length(Mutants, Length).

	test(mt_mutator_body_goal_negation_04, deterministic(Length == 3)) :-
		mutation_testing::predicate_mutants(mt_body_goal_negation, a/0, Mutants, [mutators([body_goal_negation])]),
		length(Mutants, Length).

	test(mt_mutator_scope_directive_replacement_01, deterministic) :-
		load_with_hook(scope_directive_replacement(mt_other_sample, check/1, 1, 1, false)),
		once(object_property(mt_other_sample, declares(check/1, Properties))),
		assertion(memberchk(scope(protected), Properties)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_other_sample::check(1)).

	test(mt_mutator_scope_directive_replacement_dcg_01, deterministic) :-
		load_with_hook(scope_directive_replacement(mt_dcg_sample, dcg_multi//0, 1, 1, false)),
		once(object_property(mt_dcg_sample, declares(dcg_multi/2, Properties))),
		assertion(memberchk(scope(protected), Properties)),
		assertion(memberchk(non_terminal(dcg_multi//0), Properties)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_dcg_sample::dcg_multi_check(a)).

	test(mt_mutator_predicate_directive_suppression_01, deterministic) :-
		load_with_hook(predicate_directive_suppression(mt_predicate_directives_sample, local_dynamic/1, 2, 1, false)),
		once(object_property(mt_predicate_directives_sample, declares(local_dynamic/1, Properties))),
		assertion(\+ member(dynamic, Properties)),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_predicate_directives_sample::local_dynamic_check).

	test(mt_mutator_predicate_directive_suppression_02, fail) :-
		predicate_directive_suppression(mt_predicate_directives_sample, local_dynamic/1, 1, 1, false)::mutation((:- object(foo)), _).

	test(mt_mutator_uses_directive_resource_deletion_01, deterministic) :-
		load_with_hook(uses_directive_resource_deletion(mt_predicate_directives_sample, resource/1, 1, 1, false)),
		catch(mt_predicate_directives_sample::resource_check, error(existence_error(procedure, _), _), true),
		assertion(mt_predicate_directives_sample::resource_alias_check),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_predicate_directives_sample::resource_check),
		assertion(mt_predicate_directives_sample::resource_alias_check).

	test(mt_mutator_uses_directive_resource_deletion_02, deterministic) :-
		load_with_hook(uses_directive_resource_deletion(mt_predicate_directives_sample, resource_alias/1, 1, 1, false)),
		assertion(mt_predicate_directives_sample::resource_check),
		catch(mt_predicate_directives_sample::resource_alias_check, error(existence_error(procedure, _), _), true),
		logtalk_load(test_entities, [reload(always), source_data(on)]),
		assertion(mt_predicate_directives_sample::resource_check),
		assertion(mt_predicate_directives_sample::resource_alias_check).

	test(mt_mutator_uses_directive_resource_deletion_03, fail) :-
		uses_directive_resource_deletion(mt_predicate_directives_sample, resource/1, 1, 1, false)::mutation((:- uses(mt_uses_provider, [resource/1])), _).

	% options validation tests

	test(mt_max_mutators_option_01, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [
			max_mutators(1)
		]).

	test(mt_mutators_option_01, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([fail_insertion])]).

	test(mt_mutators_option_02, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([body_goal_negation])]).

	test(mt_mutators_option_03, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([relational_operator_inversion])]).

	test(mt_mutators_option_04, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([relational_operator_replacement])]).

	test(mt_mutators_option_05, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([arithmetic_operator_replacement])]).

	test(mt_mutators_option_06, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([truth_literal_flip])]).

	test(mt_mutators_option_07, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([head_arguments_mutation])]).

	test(mt_mutators_option_08, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([head_arguments_reordering])]).

	test(mt_mutators_option_09, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([clauses_reordering])]).

	test(mt_mutators_option_10, deterministic) :-
		mutation_testing::predicate_mutants(mt_other_sample, check/1, _, [mutators([scope_directive_replacement])]).

	test(mt_mutators_option_11, deterministic) :-
		mutation_testing::predicate_mutants(mt_predicate_directives_sample, local_dynamic/1, _, [mutators([predicate_directive_suppression])]).

	test(mt_mutators_option_12, deterministic) :-
		mutation_testing::predicate_mutants(mt_predicate_directives_sample, resource/1, _, [mutators([uses_directive_resource_deletion])]).

	test(mt_max_mutations_per_mutator_option_01, deterministic) :-
		mutation_testing::entity_mutants(mt_body_goal_negation, Mutants, [
			mutators([fail_insertion]),
			max_mutations_per_mutator(1)
		]),
		assertion(\+ member(mutant(mt_body_goal_negation, a/0, clause(1), fail_insertion, 2), Mutants)).

	test(mt_max_mutations_per_mutator_option_02, deterministic) :-
		mutation_testing::entity_mutants(mt_body_goal_negation, Mutants, [
			mutators([fail_insertion]),
			max_mutations_per_mutator(all)
		]),
		assertion(member(mutant(mt_body_goal_negation, a/0, clause(1), fail_insertion, 3), Mutants)).

	test(mt_max_mutations_per_mutator_option_03, deterministic) :-
		mutation_testing::entity_mutants(mt_body_goal_negation, Mutants, [
			mutators([fail_insertion, body_goal_negation]),
			max_mutations_per_mutator(1)
		]),
		once(member(mutant(mt_body_goal_negation, a/0, clause(1), fail_insertion, 1), Mutants)),
		once(member(mutant(mt_body_goal_negation, a/0, clause(1), body_goal_negation, 1), Mutants)).

	test(mt_threshold_option_01, deterministic) :-
		mutation_testing::report_predicate(mt_other_sample, check/1, _, [
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			threshold(75.0),
			tester_file_name('subprocess_tester.lgt')
		]).

	test(mt_verbose_option_01, deterministic) :-
		mutation_testing::report_predicate(mt_other_sample, check/1, _, [
			mutators([relational_operator_replacement]),
			max_mutations_per_mutator(1),
			verbose(true),
			tester_file_name('subprocess_tester.lgt')
		]).

	test(mt_format_option_01, deterministic) :-
		mutation_testing::predicate(mt_sample, head_bound_atom_integer/2, [
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			sampling(count(1)),
			threshold(0.0),
			format(none),
			tester_file_name('subprocess_tester.lgt')
		]).

	test(mt_format_option_02, deterministic(os::file_exists(Report))) :-
		^^suppress_text_output,
		^^file_path('mutation_text_report.txt', Report),
		mutation_testing::predicate(mt_sample, head_bound_atom_integer/2, [
			mutators([head_arguments_reordering]),
			max_mutations_per_mutator(2),
			sampling(count(2)),
			threshold(0.0),
			format(text),
			report_file_name('mutation_text_report'),
			tester_file_name('subprocess_tester.lgt')
		]).

	test(mt_format_option_03, deterministic(os::file_exists(Report))) :-
		^^suppress_text_output,
		^^file_path('mutation_json_report.json', Report),
		mutation_testing::predicate(mt_sample, check/1, [
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			sampling(count(1)),
			threshold(60.0),
			format(json),
			report_file_name('mutation_json_report'),
			tester_file_name('subprocess_tester.lgt')
		]),
		json(list, dash, atom)::parse(file(Report), JSON),
		JSON = json(Pairs),
		assertion(memberchk('$schema'-'https://git.io/mutation-testing-schema', Pairs)),
		assertion(memberchk('schemaVersion'-'2', Pairs)),
		memberchk('thresholds'-json(Thresholds), Pairs),
		assertion(memberchk('high'-_, Thresholds)),
		assertion(memberchk('low'-_, Thresholds)),
		memberchk('projectRoot'-ProjectRoot, Pairs),
		assertion(ProjectRoot \== ''),
		memberchk('files'-json(FilePairs), Pairs),
		memberchk('framework'-json(FrameworkPairs), Pairs),
		assertion(memberchk('name'-'Logtalk "mutation_testing" tool', FrameworkPairs)),
		assertion(memberchk('version'-_, FrameworkPairs)),
		memberchk('system'-json(SystemPairs), Pairs),
		memberchk('ci'-CI, SystemPairs),
		assertion(memberchk(CI, [@true, @false])),
		memberchk('os'-json(OSPairs), SystemPairs),
		assertion(memberchk('platform'-_, OSPairs)),
		FilePairs = [File-FileReport| _],
		assertion(File \== ''),
		FileReport = json(FileReportPairs),
		assertion(memberchk('language'-_, FileReportPairs)),
		assertion(memberchk('source'-_, FileReportPairs)),
		memberchk('mutants'-[json(MutantPairs)], FileReportPairs),
		memberchk('location'-json(Location), MutantPairs),
		memberchk('start'-json(Start), Location),
		memberchk('end'-json(End), Location),
		once(object_property(mt_sample, defines(check/1, Properties))),
		memberchk(lines(FirstLine, LastLine), Properties),
		EndLine is LastLine + 1,
		assertion(memberchk('line'-FirstLine, Start)),
		assertion(memberchk('line'-EndLine, End)),
		assertion(memberchk('column'-1, Start)),
		assertion(memberchk('column'-1, End)),
		assertion(memberchk('description'-_, MutantPairs)),
		assertion(memberchk('replacement'-_, MutantPairs)),
		(   report_schema_available(SchemaPath) ->
			json_schema::parse(file(SchemaPath), Schema),
			assertion(json_schema::validate(Schema, JSON))
		;   true
		).

	test(mt_format_report_json_01, deterministic) :-
		loaded_test_directory(Directory),
		Summary = summary(1, 1, 0, 0, 0, 0, 0, 100.0, 0.0, true),
		Reports = [
			report(mt_sample, Summary, [mutant_result(1, mutant(mt_sample, check/1, clause(1), fail_insertion, 1), killed)]),
			report(mt_other_sample, Summary, [mutant_result(1, mutant(mt_other_sample, check/1, clause(1), fail_insertion, 1), killed)])
		],
		^^set_text_output(json_report, ''),
		mutation_testing::format_report(json_report, json, report(directory(Directory), Reports)),
		^^text_output_contents(json_report, Chars),
		json(list, dash, atom)::parse(chars(Chars), json(Pairs)),
		memberchk('files'-json([_-json(FilePairs)]), Pairs),
		memberchk('mutants'-[json(First), json(Second)], FilePairs),
		memberchk('id'-FirstId, First),
		memberchk('id'-SecondId, Second),
		assertion(FirstId \== SecondId).

	test(mt_report_file_name_option_01, deterministic(os::file_exists(Report))) :-
		^^suppress_text_output,
		^^file_path('mutation_absolute_report', BasePath),
		atom_concat(BasePath, '.txt', Report),
		mutation_testing::predicate(mt_sample, check/1, [
			mutators([fail_insertion]),
			max_mutations_per_mutator(1),
			sampling(count(1)),
			threshold(0.0),
			format(text),
			report_file_name(BasePath),
			tester_file_name('subprocess_tester.lgt')
		]).

	test(mt_print_mutation_option_01, deterministic) :-
		mutation_testing::report_predicate(mt_other_sample, check/1, _, [
			mutators([relational_operator_replacement]),
			max_mutations_per_mutator(1),
			print_mutation(true),
			tester_file_name('subprocess_tester.lgt')
		]).

	test(mt_timeout_option_01, deterministic) :-
		mutation_testing::report_predicate(mt_other_sample, check/1, _, [
			mutators([relational_operator_replacement]),
			max_mutations_per_mutator(1),
			timeout(1),
			tester_file_name('subprocess_tester.lgt')
		]).

	test(mt_no_coverage_results_01, deterministic) :-
		mutation_testing::report_predicate(mt_sample, multi_clause/1, report(mt_sample, summary(Total, _Killed, _Survived, _Untested, _Timeout, NoCoverage, _Errors, _Score, _Threshold, _Passed), Results), [
			mutators([fail_insertion]),
			sampling(all),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(Total >= 2),
		assertion(NoCoverage >= 1),
		assertion(member(mutant_result(_, mutant(mt_sample, multi_clause/1, clause(1), fail_insertion, 1), no_coverage), Results)).

	test(mt_code_coverage_guided_mutants_01, deterministic) :-
		mutation_testing::report_predicate(mt_code_coverage, p/2, report(mt_code_coverage, summary(Total, Killed, Survived, Untested, Timeout, NoCoverage, Errors, _Score, _Threshold, _Passed), Results), [
			mutators([fail_insertion]),
			sampling(all),
			max_mutations_per_mutator(5),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(Total == 5),
		assertion(Killed == 1),
		assertion(Survived == 0),
		assertion(Untested == 0),
		assertion(Timeout == 0),
		assertion(NoCoverage == 4),
		assertion(Errors == 0),
		assertion(Results == [
			mutant_result(1, mutant(mt_code_coverage, p/2, clause(1), fail_insertion, 1), no_coverage),
			mutant_result(2, mutant(mt_code_coverage, p/2, clause(1), fail_insertion, 2), no_coverage),
			mutant_result(3, mutant(mt_code_coverage, p/2, clause(2), fail_insertion, 3), no_coverage),
			mutant_result(4, mutant(mt_code_coverage, p/2, clause(2), fail_insertion, 4), no_coverage),
			mutant_result(5, mutant(mt_code_coverage, p/2, clause(3), fail_insertion, 5), killed)
		]).

	test(mt_sampling_option_01, deterministic) :-
		mutation_testing::report_entity(mt_other_sample, report(mt_other_sample, summary(Total, Killed, Survived, Untested, Timeout, NoCoverage, Errors, _Score, _Threshold, _Passed), Results), [
			mutators([fail_insertion, relational_operator_replacement]),
			sampling(count(3)),
			seed(1234),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(total, Total == 3),
		Accounted is Killed + Survived + Untested + Timeout + NoCoverage + Errors,
		assertion(accounted, Accounted == 3),
		assertion(Results = [mutant_result(1, _, _), mutant_result(2, _, _), mutant_result(3, _, _)]).

	test(mt_sampling_seed_reproducibility_01, deterministic) :-
		mutation_testing::report_predicate(mt_other_sample, check/1, report(mt_other_sample, summary(Total1, _Killed1, _Survived1, _Untested1, _Timeout1, _NoCoverage1, _Errors1, _Score1, _Threshold1, _Passed1), Results1), [
			mutators([relational_operator_replacement]),
			sampling(count(2)),
			seed(20260303),
			tester_file_name('subprocess_tester.lgt')
		]),
		mutation_testing::report_predicate(mt_other_sample, check/1, report(mt_other_sample, summary(Total2, _Killed2, _Survived2, _Untested2, _Timeout2, _NoCoverage2, _Errors2, _Score2, _Threshold2, _Passed2), Results2), [
			mutators([relational_operator_replacement]),
			sampling(count(2)),
			seed(20260303),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(total1, Total1 == 2),
		assertion(total2, Total2 == 2),
		assertion(results, Results1 == Results2).

	test(mt_sampling_all_seed_invariance_01, deterministic) :-
		mutation_testing::report_predicate(mt_code_coverage, p/2, report(mt_code_coverage, summary(Total1, _Killed1, _Survived1, _Untested1, _Timeout1, _NoCoverage1, _Errors1, _Score1, _Threshold1, _Passed1), Results1), [
			mutators([relational_operator_inversion]),
			sampling(all),
			seed(1),
			tester_file_name('subprocess_tester.lgt')
		]),
		mutation_testing::report_predicate(mt_code_coverage, p/2, report(mt_code_coverage, summary(Total2, _Killed2, _Survived2, _Untested2, _Timeout2, _NoCoverage2, _Errors2, _Score2, _Threshold2, _Passed2), Results2), [
			mutators([relational_operator_inversion]),
			sampling(all),
			seed(9999),
			tester_file_name('subprocess_tester.lgt')
		]),
		assertion(total, Total1 == Total2),
		assertion(results, Results1 == Results2).

	% auxiliary predicates

	load_with_hook(Hook) :-
		catch(Hook::reset, _, true),
		logtalk_load(test_entities, [hook(Hook), reload(always), source_data(on)]).

	loaded_test_library(mt_sample_library) :-
		object_property(mt_sample, file(_, Directory)),
		{retractall(logtalk_library_path(mt_sample_library, _))},
		{asserta(logtalk_library_path(mt_sample_library, Directory))}.

	loaded_test_directory(Directory) :-
		object_property(mt_sample, file(File)),
		logtalk::loaded_file_property(File, directory(Directory)).

	% suppress all error messages from the "mutation_testing" tool
	% to not pollute the unit tests output

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(_Message, error, mutation_testing, _Tokens).

:- end_object.
