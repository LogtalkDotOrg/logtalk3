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


:- object(rdf_tests).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-08,
		comment is 'Runner for the W3C RDF test suites (https://github.com/w3c/rdf-tests) driven by their manifests. The manifests are parsed using the Turtle parser. Supports the N-Triples, N-Quads, Turtle, TriG, and RDF/XML positive syntax, negative syntax, and evaluation tests, and the N-Triples and N-Quads canonicalization tests. The evaluation tests compare the parsed graph or dataset with the expected one using isomorphism and the canonicalization tests compare the serialized statements with the expected canonical document.',
		remarks is [
			'Test results' - 'The outcome of a test is ``pass``, ``fail(Reason)``, or ``skip(Reason)``. Tests of unsupported types are skipped.',
			'Base IRIs' - 'Relative IRIs in the test documents are resolved using the base IRI given by the ``mf:assumedTestBase`` property of the manifest and the relative path of the test document.',
			'Manifests' - 'Manifests are given by the (absolute) path of the manifest file. Included manifests (``mf:include``) are also processed.'
		],
		see_also is [turtle, n_triples, n_quads, rdf_isomorphism]
	]).

	:- public(tests/2).
	:- mode(tests(+atom, -list(compound)), one).
	:- info(tests/2, [
		comment is 'Returns the list of tests of a manifest (including the tests of the manifests included by it) as ``test(Test, Type, Name, Action, Result, Base)`` terms where ``Test`` is the test IRI, ``Type`` is the local name of the test type, ``Name`` is the test name, ``Action`` is the path of the test document, ``Result`` is the path of the expected result document (or ``none``), and ``Base`` is the base IRI for parsing the test document.',
		argnames is ['Manifest', 'Tests']
	]).

	:- public(run_test/2).
	:- mode(run_test(+compound, -compound), one).
	:- info(run_test/2, [
		comment is 'Runs a test and returns its outcome: ``pass``, ``fail(Reason)``, or ``skip(Reason)``.',
		argnames is ['Test', 'Outcome']
	]).

	:- public(run/2).
	:- mode(run(+atom, -list(pair)), one).
	:- info(run/2, [
		comment is 'Runs all the tests of a manifest returning a list of ``Test-Outcome`` pairs where ``Test`` is the test IRI.',
		argnames is ['Manifest', 'Results']
	]).

	:- public(summary/4).
	:- mode(summary(+list(pair), -integer, -integer, -integer), one).
	:- info(summary/4, [
		comment is 'Counts the passed, failed, and skipped tests in a list of results.',
		argnames is ['Results', 'Passed', 'Failed', 'Skipped']
	]).

	:- public(failures/2).
	:- mode(failures(+list(pair), -list(pair)), one).
	:- info(failures/2, [
		comment is 'Returns the results of the failed tests.',
		argnames is ['Results', 'Failures']
	]).

	:- public(path_iri/2).
	:- mode(path_iri(+atom, -atom), one).
	:- info(path_iri/2, [
		comment is 'Converts a file path to a ``file`` IRI. Backslashes are converted to slashes, drive letter paths (e.g., ``C:/dir/file``) get a leading slash (``file:///C:/dir/file``), and characters that are not allowed in IRIs (and the percent sign) are percent-encoded.',
		argnames is ['Path', 'IRI']
	]).

	:- public(iri_path/2).
	:- mode(iri_path(+atom, -atom), zero_or_one).
	:- info(iri_path/2, [
		comment is 'Converts a ``file`` IRI to a file path (the inverse of the ``path_iri/2`` predicate). Fails if the IRI is not a ``file`` IRI.',
		argnames is ['IRI', 'Path']
	]).

	:- uses(list, [
		append/3, memberchk/2
	]).

	:- uses(rdf_graph, [
		match/2 as graph_match/2, new/2 as graph_new/2
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2
	]).

	tests(Manifest, Tests) :-
		path_iri(Manifest, Base),
		turtle::parse(file(Manifest), Triples, [base(Base), validate_iris(false)]),
		graph_new(Triples, Graph),
		manifest_directory(Manifest, Directory),
		findall(
			Manifest1,
			(	graph_match(Graph, t(Node, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#Manifest'))),
				manifest_item(Graph, Node, 'http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#include', iri(Included)),
				iri_path(Included, Manifest1)
			),
			Manifests
		),
		findall(
			Test,
			(	graph_match(Graph, t(Node, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#Manifest'))),
				manifest_item(Graph, Node, 'http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#entries', Entry),
				entry_test(Graph, Node, Directory, Entry, Test)
			),
			Tests0
		),
		included_tests(Manifests, Tests1),
		append(Tests0, Tests1, Tests).

	manifest_directory(Manifest, Directory) :-
		atom_codes(Manifest, Codes),
		last_slash(Codes, Prefix),
		atom_codes(Directory, Prefix).

	% the prefix of a path up to and including the last slash
	last_slash(Codes, Prefix) :-
		(	append(Prefix0, [0'/| Rest], Codes),
			\+ memberchk_slash(Rest) ->
			append(Prefix0, [0'/], Prefix)
		;	Prefix = []
		).

	memberchk_slash(Codes) :-
		append(_, [0'/| _], Codes),
		!.

	included_tests([], []).
	included_tests([Manifest| Manifests], Tests) :-
		tests(Manifest, Tests0),
		append(Tests0, Tests1, Tests),
		included_tests(Manifests, Tests1).

	% the items of an RDF list that is the object of a property
	manifest_item(Graph, Node, Property, Item) :-
		graph_match(Graph, t(Node, iri(Property), List)),
		list_item(Graph, List, Item).

	list_item(Graph, List, Item) :-
		List = bnode(_),
		graph_match(Graph, t(List, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), First)),
		graph_match(Graph, t(List, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), Rest)),
		(	Item = First
		;	list_item(Graph, Rest, Item)
		).

	entry_test(Graph, Manifest, Directory, iri(Test), test(Test, Type, Name, Action, Result, Base)) :-
		graph_match(Graph, t(iri(Test), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri(TypeIRI))),
		atom_concat('http://www.w3.org/ns/rdftest#', Type, TypeIRI),
		(	graph_match(Graph, t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#name'), literal(Name, _))) ->
			true
		;	Name = Test
		),
		graph_match(Graph, t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#action'), iri(ActionIRI))),
		iri_path(ActionIRI, Action),
		(	graph_match(Graph, t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#result'), iri(ResultIRI))) ->
			iri_path(ResultIRI, Result)
		;	Result = none
		),
		test_base(Graph, Manifest, Directory, Action, Base).

	path_iri(Path, IRI) :-
		atom_codes(Path, Codes0),
		backslashes_to_slashes(Codes0, Codes1),
		(	Codes1 = [Drive, 0':| _],
			letter(Drive) ->
			Codes2 = [0'/| Codes1]
		;	Codes2 = Codes1
		),
		escape_path(Codes2, Codes),
		atom_codes(Escaped, Codes),
		atom_concat('file://', Escaped, IRI).

	backslashes_to_slashes([], []).
	backslashes_to_slashes([Code| Codes], [Converted| Converted0]) :-
		(	Code == 0'\\ ->
			Converted = 0'/
		;	Converted = Code
		),
		backslashes_to_slashes(Codes, Converted0).

	letter(Code) :-
		(	Code >= 0'a, Code =< 0'z
		;	Code >= 0'A, Code =< 0'Z
		),
		!.

	% characters not allowed in IRIs (and the percent sign) are percent-encoded
	escape_path([], []).
	escape_path([Code| Codes], Escaped) :-
		(	escape_code(Code) ->
			High is Code >> 4,
			Low is Code /\ 15,
			hex_digit(High, HighDigit),
			hex_digit(Low, LowDigit),
			Escaped = [0'%, HighDigit, LowDigit| Escaped0]
		;	Escaped = [Code| Escaped0]
		),
		escape_path(Codes, Escaped0).

	escape_code(Code) :-
		(	Code =< 32
		;	Code == 127
		;	memberchk(Code, [0'%, 0'", 0'<, 0'>, 0'\\, 0'^, 0'`, 0'{, 0'|, 0'}, 0'#, 0'?])
		),
		!.

	hex_digit(Value, Digit) :-
		(	Value < 10 ->
			Digit is 0'0 + Value
		;	Digit is 0'A + Value - 10
		).

	iri_path(IRI, Path) :-
		atom_concat('file://', Escaped, IRI),
		atom_codes(Escaped, Codes0),
		unescape_path(Codes0, Codes1),
		(	Codes1 = [0'/, Drive, 0':| _],
			letter(Drive) ->
			Codes1 = [_| Codes]
		;	Codes = Codes1
		),
		atom_codes(Path, Codes).

	unescape_path([], []).
	unescape_path([Code| Codes], [Unescaped| Unescaped0]) :-
		(	Code == 0'%,
			Codes = [High, Low| Rest],
			hex_value(High, HighValue),
			hex_value(Low, LowValue) ->
			Unescaped is HighValue * 16 + LowValue,
			unescape_path(Rest, Unescaped0)
		;	Unescaped = Code,
			unescape_path(Codes, Unescaped0)
		).

	hex_value(Code, Value) :-
		(	Code >= 0'0, Code =< 0'9 ->
			Value is Code - 0'0
		;	Code >= 0'A, Code =< 0'F ->
			Value is Code - 0'A + 10
		;	Code >= 0'a,
			Code =< 0'f,
			Value is Code - 0'a + 10
		).

	% assumed test base IRI plus the path of the test document relative to the manifest directory
	test_base(Graph, Manifest, Directory, Action, Base) :-
		(	graph_match(Graph, t(Manifest, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#assumedTestBase'), iri(AssumedBase))),
			atom_concat(Directory, Relative, Action) ->
			atom_concat(AssumedBase, Relative, Base)
		;	path_iri(Action, Base)
		).

	% test outcomes

	run_test(test(_, Type, _, Action, Result, Base), Outcome) :-
		(	test_kind(Type, Syntax, Kind) ->
			(	catch(run_kind(Kind, Syntax, Action, Result, Base, Outcome0), Error, Outcome0 = fail(unexpected(Error))) ->
				Outcome = Outcome0
			;	Outcome = fail(failed)
			)
		;	Outcome = skip(unsupported(Type))
		).

	test_kind('TestTurtlePositiveSyntax', turtle, positive_syntax).
	test_kind('TestTurtleNegativeSyntax', turtle, negative_syntax).
	test_kind('TestTurtleEval', turtle, eval).
	test_kind('TestTrigPositiveSyntax', trig, positive_syntax).
	test_kind('TestTrigNegativeSyntax', trig, negative_syntax).
	test_kind('TestTrigEval', trig, eval).
	test_kind('TestNTriplesPositiveSyntax', n_triples, positive_syntax).
	test_kind('TestNTriplesNegativeSyntax', n_triples, negative_syntax).
	test_kind('TestNQuadsPositiveSyntax', n_quads, positive_syntax).
	test_kind('TestNQuadsNegativeSyntax', n_quads, negative_syntax).
	test_kind('TestNTriplesPositiveC14N', n_triples, c14n).
	test_kind('TestNQuadsPositiveC14N', n_quads, c14n).
	test_kind('TestXMLEval', rdf_xml, eval).
	test_kind('TestXMLNegativeSyntax', rdf_xml, negative_syntax).

	run_kind(positive_syntax, Syntax, Action, _, Base, Outcome) :-
		parse_options(Syntax, Base, Options),
		catch(
			(	Syntax::parse(file(Action), _, Options) ->
				Outcome = pass
			;	Outcome = fail(failed)
			),
			error(syntax_error(Error), _),
			Outcome = fail(syntax_error(Error))
		).
	run_kind(negative_syntax, Syntax, Action, _, Base, Outcome) :-
		parse_options(Syntax, Base, Options),
		catch(
			(	Syntax::parse(file(Action), _, Options) ->
				Outcome = fail(accepted)
			;	Outcome = fail(failed)
			),
			error(syntax_error(_), _),
			Outcome = pass
		).
	run_kind(eval, Syntax, Action, Result, Base, Outcome) :-
		parse_options(Syntax, Base, Options),
		result_syntax(Syntax, ResultSyntax),
		catch(
			(	Syntax::parse(file(Action), Actual, Options),
				ResultSyntax::parse(file(Result), Expected),
				(	isomorphic(Actual, Expected) ->
					Outcome = pass
				;	Outcome = fail(not_isomorphic)
				)
			),
			error(syntax_error(Error), _),
			Outcome = fail(syntax_error(Error))
		).

	% canonical N-Triples and N-Quads: the serialized statements must be equal to the expected document
	run_kind(c14n, Syntax, Action, Result, _, Outcome) :-
		Syntax::parse(file(Action), Statements, [bnode_labels(keep)]),
		Syntax::serialize(codes(Actual), Statements),
		rdf_files::file_to_codes(Result, Expected),
		(	Actual == Expected ->
			Outcome = pass
		;	Outcome = fail(not_canonical)
		).

	% the syntax of the documents with the expected results
	result_syntax(turtle, n_triples).
	result_syntax(trig, n_quads).
	result_syntax(rdf_xml, n_triples).

	parse_options(turtle, Base, [base(Base)]) :-
		!.
	parse_options(trig, Base, [base(Base)]) :-
		!.
	parse_options(rdf_xml, Base, [base(Base)]) :-
		!.
	parse_options(_, _, []).

	run(Manifest, Results) :-
		tests(Manifest, Tests),
		run_tests(Tests, Results).

	run_tests([], []).
	run_tests([Test| Tests], [Id-Outcome| Results]) :-
		Test = test(Id, _, _, _, _, _),
		run_test(Test, Outcome),
		run_tests(Tests, Results).

	summary([], 0, 0, 0).
	summary([_-Outcome| Results], Passed, Failed, Skipped) :-
		summary(Results, Passed0, Failed0, Skipped0),
		(	Outcome == pass ->
			Passed is Passed0 + 1,
			Failed = Failed0,
			Skipped = Skipped0
		;	Outcome = fail(_) ->
			Passed = Passed0,
			Failed is Failed0 + 1,
			Skipped = Skipped0
		;	Passed = Passed0,
			Failed = Failed0,
			Skipped is Skipped0 + 1
		).

	failures([], []).
	failures([Id-Outcome| Results], Failures) :-
		(	Outcome = fail(_) ->
			Failures = [Id-Outcome| Failures1]
		;	Failures = Failures1
		),
		failures(Results, Failures1).

:- end_object.
