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


:- object(tests_dynamic,
	extends(lgtunit)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Unit tests for the "rdf_store" library using the dynamic predicates storage.'
	]).

	:- uses([
		dynamic_store as store, rdf_dataset(avltree) as dataset
	]).

	cover(rdf_store_common(_)).
	cover(rdf_store_dynamic(_)).

	store(dynamic_store).

	test(transaction_commits_statements_and_empty_graph, deterministic) :-
		store::clear,
		store::transaction(transaction_fixture),
		store::contains(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		store::has_graph(iri('http://e/empty')).

	test(transaction_commits_graph_removal, deterministic) :-
		Graph = iri('http://e/graph'),
		Statement = q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), Graph),
		store::clear,
		store::add(Statement),
		store::transaction(remove_transaction_graph(Graph)),
		\+ store::has_graph(Graph),
		\+ store::contains(Statement).

	test(transaction_preserves_codes_representation, deterministic) :-
		Statement = t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en)),
		codes_store::clear,
		codes_store::transaction(add_transaction_statement(Statement)),
		codes_store::contains(Statement).

	test(transaction_discards_changes_on_error, deterministic) :-
		store::clear,
		catch(store::transaction(transaction_failure), error(resource_error(test_transaction), _), Caught = true),
		Caught == true,
		store::size(0),
		\+ store::has_graph(iri('http://e/empty')).

	test(transaction_discards_changes_on_failure, deterministic) :-
		store::clear,
		\+ store::transaction(transaction_fail),
		store::size(0),
		\+ store::has_graph(iri('http://e/empty')).

	test(transaction_restores_store_on_commit_error, deterministic) :-
		failing_insert_store::clear,
		failing_insert_store::add_graph(iri('http://e/existing')),
		failing_insert_store::fail_next_insert,
		catch(failing_insert_store::transaction(transaction_fixture), error(resource_error(test_insert), _), Caught = true),
		Caught == true,
		failing_insert_store::size(0),
		failing_insert_store::has_graph(iri('http://e/existing')),
		\+ failing_insert_store::has_graph(iri('http://e/empty')).

	test(transaction_reports_rollback_failure, deterministic) :-
		Old = t(iri('http://e/old'), iri('http://e/p'), iri('http://e/o')),
		failing_insert_store::clear,
		failing_insert_store::add(Old),
		failing_insert_store::fail_inserts(2),
		catch(
			failing_insert_store::transaction(transaction_fixture),
			error(rdf_store_rollback_error(error(resource_error(test_insert), _), error(resource_error(test_insert), _)), _),
			Caught = true
		),
		Caught == true,
		failing_insert_store::clear.

	test(apply_changes_restores_after_insert_error, deterministic) :-
		Old = t(iri('http://e/old'), iri('http://e/p'), iri('http://e/o')),
		New = t(iri('http://e/new'), iri('http://e/p'), iri('http://e/o')),
		failing_insert_store::clear,
		failing_insert_store::add(Old),
		failing_insert_store::add_graph(iri('http://e/empty')),
		failing_insert_store::fail_next_insert,
		catch(failing_insert_store::apply_changes([Old], [New]), error(resource_error(test_insert), _), Caught = true),
		Caught == true,
		failing_insert_store::contains(Old),
		\+ failing_insert_store::contains(New),
		failing_insert_store::has_graph(iri('http://e/empty')),
		failing_insert_store::size(1).

	test(apply_changes_reinserts_deleted_statement, deterministic) :-
		Statement = t(iri('http://e/subject'), iri('http://e/p'), iri('http://e/o')),
		store::clear,
		store::add(Statement),
		store::apply_changes([Statement], [Statement]),
		store::contains(Statement),
		store::size(1).

	test(apply_changes_reports_rollback_failure, deterministic) :-
		Old = t(iri('http://e/old'), iri('http://e/p'), iri('http://e/o')),
		New = t(iri('http://e/new'), iri('http://e/p'), iri('http://e/o')),
		failing_insert_store::clear,
		failing_insert_store::add(Old),
		failing_insert_store::fail_inserts(2),
		catch(
			failing_insert_store::apply_changes([Old], [New]),
			error(rdf_store_rollback_error(error(resource_error(test_insert), _), error(resource_error(test_insert), _)), _),
			Caught = true
		),
		Caught == true,
		failing_insert_store::clear.

	test(snapshot_during_atomic_changes, deterministic, [condition(current_logtalk_flag(threads, supported))]) :-
		store::clear,
		store::add(t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))),
		store_workers::check_atomic_changes(dynamic_store, 100).

	test(codes_store_null_literal, true) :-
		Statement = t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en)),
		codes_store::clear,
		codes_store::add(Statement),
		codes_store::match(Statement),
		codes_store::match(t(_, _, lang_literal(_, en))),
		codes_store::match(t(_, _, lang_literal([0| _], en))),
		codes_store::estimate(q(_, _, lang_literal(_, en), _), 1),
		codes_store::estimate(q(_, _, lang_literal([0| _], en), _), 1),
		codes_store::estimate(t(_, _, lang_literal([0, 0xE9], en)), 1),
		codes_store::remove(Statement),
		\+ codes_store::match(Statement).

	test(codes_store_rejects_atom_literal, error(domain_error(rdf_triple, t(iri('http://e/s'), iri('http://e/p'), lang_literal(abc, en))))) :-
		codes_store::add(t(iri('http://e/s'), iri('http://e/p'), lang_literal(abc, en))).

	test(codes_store_hash_collision, true) :-
		First = t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 33], en)),
		Second = t(iri('http://e/s'), iri('http://e/p'), lang_literal([1, 0], en)),
		codes_store::clear,
		codes_store::add(First),
		codes_store::add(Second),
		codes_store::estimate(t(_, _, lang_literal([0, 33], en)), 2),
		codes_store::remove(First),
		codes_store::match(Second),
		\+ codes_store::match(First).

	test(index_estimates_follow_updates, true) :-
		store::clear,
		store::add(t(iri('http://e/a'), iri('http://e/p'), iri('http://e/x'))),
		store::add(t(iri('http://e/b'), iri('http://e/p'), iri('http://e/y'))),
		store::add(q(iri('http://e/a'), iri('http://e/q'), iri('http://e/y'), iri('http://e/g'))),
		store::estimate(t(_, iri('http://e/p'), _), 2),
		store::estimate(t(iri('http://e/a'), _, _), 2),
		store::estimate(q(_, _, iri('http://e/y'), iri('http://e/g')), 1),
		store::remove(t(iri('http://e/a'), iri('http://e/p'), iri('http://e/x'))),
		store::estimate(t(_, iri('http://e/p'), _), 1),
		store::estimate(t(_, _, iri('http://e/x')), 0),
		store::clear,
		store::estimate(t(_, _, _), 0).

	test(index_estimates_ignore_duplicate_updates, true) :-
		store::clear,
		store::add(t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))),
		store::add(t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))),
		store::remove(t(iri('http://e/missing'), iri('http://e/p'), iri('http://e/o'))),
		store::estimate(t(_, iri('http://e/p'), _), 1),
		store::remove(t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))),
		store::estimate(t(_, iri('http://e/p'), _), 0),
		store::add(t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))),
		store::estimate(t(_, iri('http://e/p'), _), 1).

	test(index_null_literal_updates, true) :-
		Statement = t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en)),
		codes_store::clear,
		codes_store::add(Statement),
		codes_store::add(Statement),
		codes_store::estimate(t(_, _, lang_literal([0, 0xE9], en)), 1),
		codes_store::remove(Statement),
		codes_store::estimate(t(_, _, lang_literal([0, 0xE9], en)), 0).

	:- include(tests).

	transaction_fixture(Store) :-
		Store::add(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		Store::add_graph(iri('http://e/empty')).

	remove_transaction_graph(Graph, Store) :-
		Store::remove_graph(Graph).

	add_transaction_statement(Statement, Store) :-
		Store::add(Statement).

	transaction_failure(Store) :-
		transaction_fixture(Store),
		resource_error(test_transaction).

	transaction_fail(Store) :-
		transaction_fixture(Store),
		fail.

:- end_object.


:- object(tests_naive,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Unit tests for the "rdf_store" library using a naive test-only storage.'
	]).

	:- uses([
		naive_store as store, rdf_dataset(avltree) as dataset
	]).

	cover(rdf_store_common(_)).

	store(naive_store).

	:- include(tests).

:- end_object.
