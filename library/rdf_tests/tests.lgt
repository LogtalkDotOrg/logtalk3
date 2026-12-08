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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-08,
		comment is 'Unit tests for the "rdf_tests" library. The W3C test suites are run using the vendored copies of the test files and checking the number of passed tests.'
	]).

	cover(rdf_tests).

	:- uses(rdf_tests, [
		failures/2, iri_path/2, path_iri/2, run/2, run_test/2, summary/4, tests/2
	]).

	:- uses(list, [
		length/2
	]).

	% W3C test suites; the test documents are UTF-8 encoded and contain code points that require full Unicode support
	% (SICStus Prolog uses by default a locale-dependent encoding when reading files)

	test(rdf_tests_rdf11_turtle_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf11/rdf-turtle', 313).

	test(rdf_tests_rdf12_turtle_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf12/rdf-turtle', 109).

	test(rdf_tests_rdf11_trig_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf11/rdf-trig', 357).

	test(rdf_tests_rdf12_trig_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf12/rdf-trig', 64).

	test(rdf_tests_rdf11_n_triples_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf11/rdf-n-triples', 70).

	test(rdf_tests_rdf12_n_triples_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf12/rdf-n-triples', 75).

	test(rdf_tests_rdf11_n_quads_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf11/rdf-n-quads', 87).

	test(rdf_tests_rdf12_n_quads_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf12/rdf-n-quads', 72).

	test(rdf_tests_rdf11_rdf_xml_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf11/rdf-xml', 166).

	test(rdf_tests_rdf12_rdf_xml_1_01, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		suite('rdf12/rdf-xml', 31).

	% tests/2 tests

	test(rdf_tests_tests_2_01, deterministic(Count == 70)) :-
		manifest('rdf11/rdf-n-triples', Manifest),
		tests(Manifest, Tests),
		length(Tests, Count).

	test(rdf_tests_tests_2_02, deterministic) :-
		manifest('rdf11/rdf-n-triples', Manifest),
		tests(Manifest, Tests),
		Tests = [test(IRI, Type, Name, Action, Result, Base)| _],
		atom(IRI),
		atom(Type),
		atom(Name),
		atom(Action),
		Result == none,
		atom(Base).

	% path_iri/2 and iri_path/2 tests

	test(rdf_tests_path_iri_2_01, deterministic(IRI == 'file:///home/user/manifest.ttl')) :-
		path_iri('/home/user/manifest.ttl', IRI).

	test(rdf_tests_path_iri_2_02, deterministic(IRI == 'file:///C:/tests/manifest.ttl')) :-
		path_iri('C:/tests/manifest.ttl', IRI).

	test(rdf_tests_path_iri_2_03, deterministic(IRI == 'file:///C:/tests/manifest.ttl')) :-
		path_iri('C:\\tests\\manifest.ttl', IRI).

	test(rdf_tests_path_iri_2_04, deterministic(IRI == 'file:///my%20tests/a%23b%25.ttl')) :-
		path_iri('/my tests/a#b%.ttl', IRI).

	test(rdf_tests_iri_path_2_01, deterministic(Path == '/home/user/manifest.ttl')) :-
		iri_path('file:///home/user/manifest.ttl', Path).

	test(rdf_tests_iri_path_2_02, deterministic(Path == 'C:/tests/manifest.ttl')) :-
		iri_path('file:///C:/tests/manifest.ttl', Path).

	test(rdf_tests_iri_path_2_03, deterministic(Path == '/my tests/a#b%.ttl')) :-
		iri_path('file:///my%20tests/a%23b%25.ttl', Path).

	test(rdf_tests_iri_path_2_04, false) :-
		iri_path('http://example.org/manifest.ttl', _).

	% run_test/2 tests

	test(rdf_tests_run_test_2_01, deterministic(Outcome == skip(unsupported('TestJSONLDEval')))) :-
		run_test(test(test, 'TestJSONLDEval', name, none, none, none), Outcome).

	test(rdf_tests_run_test_2_02, deterministic(Outcome == pass)) :-
		^^file_path('test_files/rdf11/rdf-n-triples/nt-syntax-file-01.nt', Action),
		run_test(test(test, 'TestNTriplesPositiveSyntax', name, Action, none, none), Outcome).

	test(rdf_tests_run_test_2_03, deterministic) :-
		^^file_path('test_files/rdf11/rdf-n-triples/nt-syntax-file-01.nt', Action),
		run_test(test(test, 'TestNTriplesNegativeSyntax', name, Action, none, none), Outcome),
		Outcome = fail(_).

	test(rdf_tests_run_test_2_04, deterministic(Outcome == pass)) :-
		^^file_path('test_files/rdf11/rdf-n-triples/nt-syntax-bad-uri-01.nt', Action),
		run_test(test(test, 'TestNTriplesNegativeSyntax', name, Action, none, none), Outcome).

	test(rdf_tests_run_test_2_05, deterministic) :-
		^^file_path('test_files/rdf11/rdf-n-triples/nt-syntax-bad-uri-01.nt', Action),
		run_test(test(test, 'TestNTriplesPositiveSyntax', name, Action, none, none), Outcome),
		Outcome = fail(_).

	test(rdf_tests_run_test_2_06, deterministic) :-
		^^file_path('test_files/rdf11/rdf-n-triples/non_existing.nt', Action),
		run_test(test(test, 'TestNTriplesPositiveSyntax', name, Action, none, none), Outcome),
		Outcome = fail(_).

	% summary/4 and failures/2 tests

	test(rdf_tests_summary_4_01, deterministic(Counts == [2, 1, 1])) :-
		Results = [a-pass, b-fail(reason), c-pass, d-skip(reason)],
		summary(Results, Passed, Failed, Skipped),
		Counts = [Passed, Failed, Skipped].

	test(rdf_tests_failures_2_01, deterministic(Failures == [b-fail(reason)])) :-
		failures([a-pass, b-fail(reason), c-skip(reason)], Failures).

	% auxiliary predicates

	manifest(Suite, Manifest) :-
		atom_concat('test_files/', Suite, Directory),
		atom_concat(Directory, '/manifest.ttl', File),
		^^file_path(File, Manifest).

	suite(Suite, ExpectedPassed) :-
		manifest(Suite, Manifest),
		run(Manifest, Results),
		summary(Results, Passed, Failed, Skipped),
		failures(Results, Failures),
		^^assertion(Failures == []),
		^^assertion(Passed == ExpectedPassed),
		^^assertion(Failed == 0),
		^^assertion(Skipped == 0).

:- end_object.
