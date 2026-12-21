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


:- object(tests_specification,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-12,
		comment is 'Conformance cases based on SPARQL 1.1 Query Language expression definitions and examples.',
		see_also is ['https://www.w3.org/TR/sparql11-query/']
	]).

	cover(sparql(_)).
	cover(sparql_algebra(_)).
	cover(sparql_expressions(_)).
	cover(sparql_parser(_)).

	test(in_empty, deterministic(Result == ask(false))) :-
		query('ASK { FILTER(2 IN ()) }', Result).

	test(not_in_empty, deterministic(Result == ask(true))) :-
		query('ASK { FILTER(2 NOT IN ()) }', Result).

	test(in_value_comparison, deterministic(Result == ask(true))) :-
		query('ASK { FILTER(2 IN (1, 2.0, 3)) }', Result).

	test(in_error_before_match, deterministic(Result == ask(true))) :-
		query('ASK { FILTER(2 IN (1/0, 2)) }', Result).

	test(in_error_after_match, deterministic(Result == ask(true))) :-
		query('ASK { FILTER(2 IN (2, 1/0)) }', Result).

	test(in_error_without_match, deterministic(Result == select([[]]))) :-
		query('SELECT ?value WHERE { BIND(2 IN (3, 1/0) AS ?value) }', Result).

	test(in_left_expression_error, deterministic(Result == select([[]]))) :-
		query('SELECT ?value WHERE { BIND((1/0) IN (1, 2) AS ?value) }', Result).

	test(in_match_after_error, deterministic(Result == ask(true))) :-
		query('ASK { FILTER((1 + 1) IN (1/0, 3, 2)) }', Result).

	test(coalesce_ignores_unbound, deterministic(Result == select([
		[value-literal('3', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		query('SELECT ?value WHERE { BIND(COALESCE(?missing, 3) AS ?value) }', Result).

	test(if_does_not_evaluate_unselected_expression, deterministic(Result == select([
		[value-literal(yes, 'http://www.w3.org/2001/XMLSchema#string')]
	]))) :-
		query('SELECT ?value WHERE { BIND(IF(2 = 2, "yes", 1/0) AS ?value) }', Result).

	test(invalid_numeric_ebv, deterministic(Result == ask(false))) :-
		query('ASK { FILTER("abc"^^<http://www.w3.org/2001/XMLSchema#integer>) }', Result).

	test(aggregate_unbound_inputs, deterministic(Result == select([
		[count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer'),
		 maximum-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		query('SELECT (COUNT(?value) AS ?count) (SUM(?value) AS ?sum) (AVG(?value) AS ?average) (MIN(?value) AS ?minimum) (MAX(?value) AS ?maximum) WHERE { VALUES ?value { 1 UNDEF } }', Result).

	test(aggregate_average_only_unbound_inputs, deterministic(Result == select([
		[average-literal('0', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		query('SELECT (AVG(?value) AS ?average) WHERE { VALUES ?value { UNDEF } }', Result).

	test(aggregate_expression_errors, deterministic(Result == select([
		[count-literal('1', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		query('SELECT (COUNT(1 / ?value) AS ?count) (SUM(1 / ?value) AS ?sum) WHERE { VALUES ?value { 0 1 } }', Result).

	test(aggregate_group_concat_unbound_input, deterministic(Result == select([[]]))) :-
		query('SELECT (GROUP_CONCAT(?value) AS ?result) WHERE { VALUES ?value { "a" UNDEF } }', Result).

	% auxiliary predicates

	query(Text, Result) :-
		sparql_test_store::clear,
		sparql::query(sparql_test_store, Text, Result).

:- end_object.
