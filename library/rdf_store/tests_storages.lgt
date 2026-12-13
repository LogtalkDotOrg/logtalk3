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
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Unit tests for the "rdf_store" library using the dynamic predicates storage.'
	]).

	:- uses([
		dynamic_store as store,
		rdf_dataset(avltree) as dataset
	]).

	cover(rdf_store_common(_)).
	cover(rdf_store_dynamic(_)).

	store(dynamic_store).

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
		naive_store as store,
		rdf_dataset(avltree) as dataset
	]).

	cover(rdf_store_common(_)).

	store(naive_store).

	:- include(tests).

:- end_object.
