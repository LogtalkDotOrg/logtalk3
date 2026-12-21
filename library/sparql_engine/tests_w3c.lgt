%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-FileCopyrightText: 2004-2026 World Wide Web Consortium
%  SPDX-License-Identifier: BSD-3-Clause
%
%  Copyright © 2004–2026 World Wide Web Consortium.
%
%  Redistribution and use in source and binary forms, with or without modification,
%  are permitted provided that the following conditions are met:
%
%  * Redistributions of works must retain the original copyright notice, this list
%    of conditions and the following disclaimer.
%  * Redistributions in binary form must reproduce the original copyright notice,
%    this list of conditions and the following disclaimer in the documentation
%    and/or other materials provided with the distribution.
%  * Neither the name of W3C nor the names of its contributors may be used to
%    endorse or promote products derived from this work without specific prior
%    written permission.
%
%  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
%  ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
%  WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
%  DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR
%  ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
%  DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
%  SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
%  CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
%  OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
%  OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
%
%  Source: https://www.w3.org/copyright/3-clause-bsd-license-2008/
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


% Adapted from the W3C SPARQL 1.1 and SPARQL 1.0 test suites.
% https://github.com/w3c/rdf-tests/tree/main/sparql/sparql11/aggregates
% https://www.w3.org/2001/sw/DataAccess/tests/r2#syntax-dataset-04

:- object(tests_w3c,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura and the W3C',
		date is 2026-12-21,
		comment is 'W3C SPARQL 1.0, 1.1, and 1.2 syntax, evaluation, and result serialization tests.',
		see_also is [
			'https://github.com/w3c/rdf-tests/tree/main/sparql',
			'https://github.com/w3c/rdf-tests/tree/main/sparql/sparql11/aggregates',
			'https://www.w3.org/2001/sw/DataAccess/tests/r2#syntax-dataset-04'
		]
	]).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2
	]).

	:- uses(sparql_conformance(codes), [
		syntax_tests/2, query_tests/2, update_tests/2, results_tests/2,
		json_results_tests/2, xml_results_tests/2, tsv_results_tests/2
	]).

	% SPARQL 1.0

	test(sparql10_syntax, deterministic) :-
		^^file_path('test_files/sparql10/manifest.ttl', Manifest),
		syntax_tests(Manifest, Results),
		check_results(Results, 199, []).

	test(sparql10_query, deterministic) :-
		^^file_path('test_files/sparql10/manifest.ttl', Manifest),
		query_tests(Manifest, Results),
		% normalization-1 distinguishes IRIs ending in U+00E9 and U+0065 U+0301
		(	\+ current_logtalk_flag(unicode, unsupported),
			atom_codes(Composed, [233]),
			atom_codes(Decomposed, [0'e, 769]),
			Composed == Decomposed ->
			ExpectedFailures = ['http://www.w3.org/2001/sw/DataAccess/tests/data-r2/i18n/manifest#normalization-1'-failed(result)]
		;	ExpectedFailures = []
		),
		check_results(Results, 285, ExpectedFailures).

	test(sparql10_xml_results, deterministic) :-
		^^file_path('test_files/sparql10/manifest.ttl', Manifest),
		xml_results_tests(Manifest, Results),
		check_results(Results, 124, []).

	% SPARQL 1.1

	test(sparql11_syntax, deterministic) :-
		^^file_path('test_files/sparql11/manifest.ttl', Manifest),
		syntax_tests(Manifest, Results),
		check_results(Results, 169, []).

	test(sparql11_query, deterministic) :-
		^^file_path('test_files/sparql11/manifest.ttl', Manifest),
		query_tests(Manifest, Results),
		xml_numeric_mismatches(XML),
		tsv_numeric_mismatches(TSV),
		append(XML, TSV, ExpectedFailures),
		check_results(Results, 254, ExpectedFailures).

	test(sparql11_update, deterministic) :-
		^^file_path('test_files/sparql11/manifest.ttl', Manifest),
		update_tests(Manifest, Results),
		check_results(Results, 94, []).

	test(sparql11_csv_results, deterministic) :-
		^^file_path('test_files/sparql11/manifest.ttl', Manifest),
		results_tests(Manifest, Results),
		check_results(Results, 4, []).

	test(sparql11_json_results, deterministic) :-
		^^file_path('test_files/sparql11/manifest.ttl', Manifest),
		json_results_tests(Manifest, Results),
		check_results(Results, 6, []).

	test(sparql11_xml_results, deterministic) :-
		^^file_path('test_files/sparql11/manifest.ttl', Manifest),
		xml_results_tests(Manifest, Results),
		xml_numeric_mismatches(ExpectedFailures),
		check_results(Results, 232, ExpectedFailures).

	test(sparql11_tsv_results, deterministic) :-
		^^file_path('test_files/sparql11/manifest.ttl', Manifest),
		tsv_results_tests(Manifest, Results),
		tsv_numeric_mismatches(ExpectedFailures),
		check_results(Results, 3, ExpectedFailures).

	% SPARQL 1.2

	test(sparql12_syntax, deterministic) :-
		^^file_path('test_files/sparql12/manifest.ttl', Manifest),
		syntax_tests(Manifest, Results),
		check_results(Results, 203, []).

	test(sparql12_query, deterministic) :-
		^^file_path('test_files/sparql12/manifest.ttl', Manifest),
		query_tests(Manifest, Results),
		check_results(Results, 65, []).

	test(sparql12_update, deterministic) :-
		^^file_path('test_files/sparql12/manifest.ttl', Manifest),
		update_tests(Manifest, Results),
		check_results(Results, 3, []).

	test(sparql12_json_results, deterministic) :-
		^^file_path('test_files/sparql12/manifest.ttl', Manifest),
		json_results_tests(Manifest, Results),
		check_results(Results, 49, []).

	test(sparql12_xml_results, deterministic) :-
		^^file_path('test_files/sparql12/manifest.ttl', Manifest),
		xml_results_tests(Manifest, Results),
		check_results(Results, 9, []).

	% Additional checks on individual query results.

	test(syntax_dataset_04, deterministic(Result == select([[]]))) :-
		sparql_test_store::clear,
		sparql::query(sparql_test_store,
			'PREFIX : <http://example.org/> SELECT ?x FROM :g1 FROM :g2 FROM NAMED :graph1 FROM NAMED :graph2 WHERE {}', Result).

	test(aggregate_empty_group_count_1, deterministic(Result == select([]))) :-
		sparql_test_store::clear,
		sparql::query(sparql_test_store,
			'PREFIX : <http://example/> SELECT (count(*) AS ?C) WHERE { ?s :p ?x } GROUP BY ?s', Result).

	test(aggregate_empty_group_count_2, deterministic(Result == select([
		['C'-literal('0', 'http://www.w3.org/2001/XMLSchema#integer')]
	]))) :-
		sparql_test_store::clear,
		sparql::query(sparql_test_store,
			'PREFIX : <http://example/> SELECT (count(*) AS ?C) WHERE { ?s :p ?x }', Result).

	test(aggregate_errors_01, deterministic) :-
		sparql_test_store::clear,
		numeric_triples('http://example.com/data/#x', integer, ['1', '2', '3', '4'], First),
		numeric_triples('http://example.com/data/#y', integer, ['1', '3', '4'], Second),
		numeric_triples('http://example.com/data/#z', decimal, ['1.0', '2.0', '3.0'], Third),
		sparql_test_store::add_all(First),
		sparql_test_store::add_all(Second),
		sparql_test_store::add_all(Third),
		sparql_test_store::add(t(iri('http://example.com/data/#z'), iri('http://example.com/data/#p'), literal('4', 'http://www.w3.org/2001/XMLSchema#integer'))),
		sparql_test_store::add(t(iri('http://example.com/data/#y'), iri('http://example.com/data/#p'), bnode(b2))),
		sparql::query(sparql_test_store,
			'PREFIX : <http://example.com/data/#> SELECT ?g (AVG(?p) AS ?avg) ((MIN(?p) + MAX(?p)) / 2 AS ?c) WHERE { ?g :p ?p } GROUP BY ?g',
			select(Solutions)),
		length(Solutions, 3),
		Decimal = 'http://www.w3.org/2001/XMLSchema#decimal',
		memberchk([g-iri('http://example.com/data/#x'), avg-literal('2.5', Decimal), c-literal('2.5', Decimal)], Solutions),
		memberchk([g-iri('http://example.com/data/#y')], Solutions),
		memberchk([g-iri('http://example.com/data/#z'), avg-literal('2.5', Decimal), c-literal('2.5', Decimal)], Solutions).

	% auxiliary predicates

	check_results(Results, ExpectedCount, ExpectedFailures) :-
		length(Results, Count),
		findall(Test-Outcome, (member(Test-Outcome, Results), Outcome \== passed), Failures),
		keysort(Failures, SortedFailures),
		keysort(ExpectedFailures, SortedExpectedFailures),
		^^assertion(Count == ExpectedCount),
		^^assertion(SortedFailures == SortedExpectedFailures).

	% Strict RDF-term comparison detects the same lexical differences
	% during query evaluation and serialization (see NOTES.md).

	xml_numeric_mismatches([
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/aggregates/manifest#agg-sum-02'-failed(numeric_lexical),
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/aggregates/manifest#agg-avg-02'-failed(numeric_lexical),
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/aggregates/manifest#agg-err-02'-failed(numeric_lexical),
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/cast/manifest#cast-float'-failed(numeric_lexical),
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/cast/manifest#cast-double'-failed(numeric_lexical),
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/cast/manifest#cast-decimal'-failed(numeric_lexical),
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/functions/manifest#plus-1-corrected'-failed(numeric_lexical),
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/functions/manifest#coalesce01'-failed(numeric_lexical)
	]).

	tsv_numeric_mismatches([
		'http://www.w3.org/2009/sparql/docs/tests/data-sparql11/csv-tsv-res/manifest#tsv03'-failed(numeric_lexical)
	]).

	numeric_triples(_, _, [], []).
	numeric_triples(Subject, Type, [Lexical| Lexicals], [Triple| Triples]) :-
		atom_concat('http://www.w3.org/2001/XMLSchema#', Type, Datatype),
		Triple = t(iri(Subject), iri('http://example.com/data/#p'), literal(Lexical, Datatype)),
		numeric_triples(Subject, Type, Lexicals, Triples),
		!.

:- end_object.
