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


:- object(sparql_test_store,
	imports(rdf_store_dynamic)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'RDF store used by SPARQL algebra tests.'
	]).

:- end_object.


:- object(sparql_failing_graph_store).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Store that raises errors when graph management operations modify or read graphs.'
	]).

	:- public(has_graph/1).
	:- mode(has_graph(+compound), zero_or_one).
	:- info(has_graph/1, [comment is 'Recognizes the existing test graph.', argnames is ['Graph']]).

	:- public(add_graph/1).
	:- mode(add_graph(+compound), error).
	:- info(add_graph/1, [comment is 'Raises a graph access error.', argnames is ['Graph']]).

	:- public(remove_matching/1).
	:- mode(remove_matching(+compound), error).
	:- info(remove_matching/1, [comment is 'Raises a graph access error.', argnames is ['Pattern']]).

	:- public(remove_graph/1).
	:- mode(remove_graph(+compound), error).
	:- info(remove_graph/1, [comment is 'Raises a graph access error.', argnames is ['Graph']]).

	:- public(triples/2).
	:- mode(triples(+compound, -list(compound)), error).
	:- info(triples/2, [comment is 'Raises a graph access error.', argnames is ['Graph', 'Triples']]).

	has_graph(iri('http://e/existing')).

	add_graph(_) :-
		permission_error(modify, rdf_graph, blocked).

	remove_matching(_) :-
		permission_error(modify, rdf_graph, blocked).

	remove_graph(_) :-
		permission_error(modify, rdf_graph, blocked).

	triples(_, _) :-
		permission_error(modify, rdf_graph, blocked).

:- end_object.


:- object(sparql_test_codes_store,
	imports(rdf_store_dynamic(codes))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Code-list RDF store used by SPARQL tests.'
	]).

:- end_object.


:- object(sparql_test_chars_store,
	imports(rdf_store_dynamic(chars))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Character-list RDF store used by SPARQL tests.'
	]).

:- end_object.


:- object(sparql_counting_store,
	implements(rdf_store_estimate_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Instrumented store for testing pattern selection.'
	]).

	:- public(match/1).
	:- mode(match(?compound), zero_or_more).
	:- info(match/1, [
		comment is 'Records each match returned by the underlying store.',
		argnames is ['Pattern']
	]).

	:- public(reset/0).
	:- mode(reset, one).
	:- info(reset/0, [
		comment is 'Clears the match counter.'
	]).

	:- public(matches/1).
	:- mode(matches(-integer), one).
	:- info(matches/1, [
		comment is 'Returns the number of matches.',
		argnames is ['Count']
	]).

	:- private(hit_/0).
	:- dynamic(hit_/0).

	estimate(Pattern, Estimate) :-
		sparql_test_store::estimate(Pattern, Estimate).

	match(Pattern) :-
		sparql_test_store::match(Pattern),
		::assertz(hit_).

	reset :-
		::retractall(hit_).

	matches(Count) :-
		findall(hit, ::hit_, Hits),
		list::length(Hits, Count).

:- end_object.


:- object(sparql_mock_loader,
	extends(sparql_update)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Mock source for SPARQL LOAD tests.'
	]).

	load_source('http://e/source', [
		t(bnode(source), iri('http://e/p'), bnode(source))
	]).
	load_source('http://e/empty', []).

:- end_object.


:- category(sparql_failure_storage,
	extends(rdf_store_dynamic)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'RDF storage with an injectable insertion error.'
	]).

	:- public(fail_next_insert/0).
	:- mode(fail_next_insert, one).
	:- info(fail_next_insert/0, [comment is 'Injects an error on the next insertion.']).

	:- private(fail_insert_/0).
	:- dynamic(fail_insert_/0).
	:- mode(fail_insert_, zero_or_one).
	:- info(fail_insert_/0, [comment is 'Indicates that the next insertion fails.']).

	fail_next_insert :-
		::assertz(fail_insert_).

	store_insert(Subject, Predicate, Object, Graph) :-
		(	::retract(fail_insert_) ->
			resource_error(test_insert)
		;	^^store_insert(Subject, Predicate, Object, Graph)
		).

:- end_category.


:- object(sparql_failure_store,
	imports(sparql_failure_storage)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Store used to test failed SPARQL updates.'
	]).

:- end_object.


:- object(sparql_transaction_workers).

	:- if(current_logtalk_flag(threads, supported)).
		:- threaded.
	:- endif.

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Concurrent workers for testing SPARQL transactions.'
	]).

	:- public(increment_concurrently/2).
	:- mode(increment_concurrently(+object_identifier, +integer), one).
	:- info(increment_concurrently/2, [
		comment is 'Runs two workers incrementing the same stored value.',
		argnames is ['Store', 'Count']
	]).

	:- public(check_query_isolation/2).
	:- mode(check_query_isolation(+object_identifier, +integer), one).
	:- info(check_query_isolation/2, [
		comment is 'Checks a query invariant while another worker changes two triples.',
		argnames is ['Store', 'Count']
	]).

	:- if(current_logtalk_flag(threads, supported)).
		increment_concurrently(Store, Count) :-
			threaded((increment(Count, Store), increment(Count, Store))).
		check_query_isolation(Store, Count) :-
			threaded((replace_pair(Count, Store), query_pair(Count, Store))).
	:- else.
		increment_concurrently(Store, Count) :-
			increment(Count, Store),
			increment(Count, Store).
		check_query_isolation(Store, Count) :-
			replace_pair(Count, Store),
			query_pair(Count, Store).
	:- endif.

	increment(0, _).
	increment(Count, Store) :-
		Count > 0,
		sparql::update(Store,
			'DELETE { <http://e/s> <http://e/count> ?value } INSERT { <http://e/s> <http://e/count> ?next } WHERE { <http://e/s> <http://e/count> ?value BIND(?value + 1 AS ?next) }'),
		Remaining is Count - 1,
		increment(Remaining, Store).

	replace_pair(0, _).
	replace_pair(Count, Store) :-
		Count > 0,
		First = [t(iri('http://e/a'), iri('http://e/p'), iri('http://e/first')), t(iri('http://e/b'), iri('http://e/p'), iri('http://e/first'))],
		Second = [t(iri('http://e/a'), iri('http://e/p'), iri('http://e/second')), t(iri('http://e/b'), iri('http://e/p'), iri('http://e/second'))],
		Store::apply_changes(First, Second),
		Store::apply_changes(Second, First),
		Remaining is Count - 1,
		replace_pair(Remaining, Store).

	query_pair(0, _).
	query_pair(Count, Store) :-
		Count > 0,
		sparql::query(Store,
			'ASK { <http://e/a> <http://e/p> ?first . <http://e/b> <http://e/p> ?second FILTER(?first != ?second) }', ask(false)),
		Remaining is Count - 1,
		query_pair(Remaining, Store).

:- end_object.


:- object(sparql_partial_dataset_loader,
	extends(sparql_update)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Mock dataset loader with a graph that cannot be added.'
	]).

	load_dataset_source('http://e/partial',
		[t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))],
		[literal(invalid, 'http://www.w3.org/2001/XMLSchema#string')]).

:- end_object.


:- object(sparql_malformed_graph_loader,
	extends(sparql_update)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Mock loader returning a malformed graph.'
	]).

	load_source('http://e/malformed', [invalid(triple)]).

:- end_object.
