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


:- object(sparql_conformance_store(_Representation_),
	imports(rdf_store_dynamic(_Representation_))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'RDF store for SPARQL conformance tests.',
		parameters is ['Representation' - 'Representation of RDF literal lexical forms.']
	]).

:- end_object.


:- object(sparql_conformance_expected_store(_Representation_),
	imports(rdf_store_dynamic(_Representation_))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Expected RDF store for SPARQL update conformance tests.',
		parameters is ['Representation' - 'Representation of RDF literal lexical forms.']
	]).

:- end_object.


:- object(sparql_conformance(_Representation_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Runner for W3C SPARQL test manifests.',
		parameters is ['Representation' - 'Representation of RDF literal lexical forms.']
	]).

	:- public(syntax_tests/2).
	:- mode(syntax_tests(+atom, -list(compound)), one_or_error).
	:- info(syntax_tests/2, [
		comment is 'Runs query and update syntax tests in a W3C manifest. Returns Test-Outcome pairs; other test types are ignored.',
		argnames is ['Manifest', 'Results']
	]).

	:- public(query_tests/2).
	:- mode(query_tests(+atom, -list(compound)), one_or_error).
	:- info(query_tests/2, [
		comment is 'Runs query evaluation tests in a W3C manifest. Returns Test-Outcome pairs, including unsupported result formats.',
		argnames is ['Manifest', 'Results']
	]).

	:- public(update_tests/2).
	:- mode(update_tests(+atom, -list(compound)), one_or_error).
	:- info(update_tests/2, [
		comment is 'Runs update evaluation tests in a W3C manifest and compares the resulting graph stores.',
		argnames is ['Manifest', 'Results']
	]).

	:- public(results_tests/2).
	:- mode(results_tests(+atom, -list(compound)), one_or_error).
	:- info(results_tests/2, [
		comment is 'Runs CSV result serialization tests in a W3C manifest.',
		argnames is ['Manifest', 'Results']
	]).

	:- public(json_results_tests/2).
	:- mode(json_results_tests(+atom, -list(compound)), one_or_error).
	:- info(json_results_tests/2, [
		comment is 'Runs JSON result serialization tests in a W3C manifest.',
		argnames is ['Manifest', 'Results']
	]).

	:- public(xml_results_tests/2).
	:- mode(xml_results_tests(+atom, -list(compound)), one_or_error).
	:- info(xml_results_tests/2, [
		comment is 'Runs XML result serialization tests in a W3C manifest.',
		argnames is ['Manifest', 'Results']
	]).

	:- public(tsv_results_tests/2).
	:- mode(tsv_results_tests(+atom, -list(compound)), one_or_error).
	:- info(tsv_results_tests/2, [
		comment is 'Runs TSV result serialization tests in a W3C manifest.',
		argnames is ['Manifest', 'Results']
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2
	]).

	syntax_tests(Manifest, Results) :-
		manifest_tests(syntax, Manifest, [], Results).

	query_tests(Manifest, Results) :-
		manifest_tests(query, Manifest, [], Results).

	update_tests(Manifest, Results) :-
		manifest_tests(update, Manifest, [], Results).

	results_tests(Manifest, Results) :-
		manifest_tests(results, Manifest, [], Results).

	json_results_tests(Manifest, Results) :-
		manifest_tests(json_results, Manifest, [], Results).

	xml_results_tests(Manifest, Results) :-
		manifest_tests(xml_results, Manifest, [], Results).

	tsv_results_tests(Manifest, Results) :-
		manifest_tests(tsv_results, Manifest, [], Results).

	manifest_tests(_, Manifest, Seen, []) :-
		memberchk(Manifest, Seen),
		!.
	manifest_tests(Kind, Manifest, Seen, Results) :-
		rdf_tests::path_iri(Manifest, ManifestIRI),
		turtle::parse(file(Manifest), Triples, [base(ManifestIRI), validate_iris(false)]),
		manifest_local_tests(Kind, Triples, Local),
		findall(Included, (
			member(t(_, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#include'), List), Triples),
			rdf_list_item(Triples, List, iri(IRI)),
			rdf_tests::iri_path(IRI, Included)
		), IncludedManifests),
		included_manifest_tests(IncludedManifests, Kind, [Manifest| Seen], IncludedResults),
		append(Local, IncludedResults, Results).

	included_manifest_tests([], _, _, []).
	included_manifest_tests([Manifest| Manifests], Kind, Seen, Results) :-
		manifest_tests(Kind, Manifest, Seen, First),
		included_manifest_tests(Manifests, Kind, Seen, Rest),
		append(First, Rest, Results).

	manifest_entry(Triples, Test) :-
		member(t(_, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#entries'), List), Triples),
		rdf_list_item(Triples, List, Test).

	rdf_list_item(Triples, List, Item) :-
		List = bnode(_),
		member(t(List, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), Item), Triples).
	rdf_list_item(Triples, List, Item) :-
		List = bnode(_),
		member(t(List, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), Rest), Triples),
		rdf_list_item(Triples, Rest, Item).

	manifest_local_tests(syntax, Triples, Results) :-
		local_syntax_tests(Triples, Results).
	manifest_local_tests(query, Triples, Results) :-
		local_query_tests(Triples, Results).
	manifest_local_tests(update, Triples, Results) :-
		local_update_tests(Triples, Results).
	manifest_local_tests(results, Triples, Results) :-
		local_results_tests(Triples, Results).
	manifest_local_tests(json_results, Triples, Results) :-
		local_format_results_tests(json, '.srj', Triples, Results).
	manifest_local_tests(xml_results, Triples, Results) :-
		local_format_results_tests(xml, '.srx', Triples, Results).
	manifest_local_tests(tsv_results, Triples, Results) :-
		local_format_results_tests(tsv, '.tsv', Triples, Results).

	local_syntax_tests(Triples, Results) :-
		findall(Test-Outcome, (
			manifest_entry(Triples, iri(Test)),
			member(t(iri(Test), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri(Type)), Triples),
			syntax_type(Type, Kind, Expected),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#action'), iri(ActionIRI)), Triples),
			rdf_tests::iri_path(ActionIRI, Action),
			run_syntax(Triples, Kind, Action, ActionIRI, Actual),
			syntax_outcome(Expected, Actual, Outcome)
		), Results).

	syntax_type('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#PositiveSyntaxTest', query, accepted).
	syntax_type('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#NegativeSyntaxTest', query, rejected).
	syntax_type('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#PositiveSyntaxTest11', query, accepted).
	syntax_type('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#NegativeSyntaxTest11', query, rejected).
	syntax_type('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#PositiveUpdateSyntaxTest', update, accepted).
	syntax_type('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#NegativeUpdateSyntaxTest', update, rejected).
	syntax_type('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#PositiveUpdateSyntaxTest11', update, accepted).
	syntax_type('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#NegativeUpdateSyntaxTest11', update, rejected).

	run_syntax(Manifest, Kind, Path, Base, Actual) :-
		catch(
			(	read_query_codes(Path, Codes),
				manifest_query_version(Manifest, Codes, Query),
				(	syntax_parse(Kind, Query, Base) -> Actual = accepted; Actual = rejected )
			),
			Error,
			syntax_exception(Error, Actual)
		).

	syntax_parse(query, Codes, Base) :-
		query_text(Codes, Query),
		sparql_parser(_Representation_)::parse(Query, Base, _).
	syntax_parse(update, Codes, Base) :-
		atom_concat('BASE <', Base, Prefix),
		atom_concat(Prefix, '>\n', Prologue),
		atom_codes(Prologue, PrologueCodes),
		append(PrologueCodes, Codes, Request),
		query_text(Request, Update),
		sparql_parser(_Representation_)::parse_update(Update, _).

	syntax_exception(rdf_syntax_error(_, _), rejected) :-
		!.
	syntax_exception(Error, exception(Error)).

	syntax_outcome(Expected, Expected, passed) :-
		!.
	syntax_outcome(Expected, Actual, failed(Expected, Actual)).

	local_query_tests(Triples, Results) :-
		findall(Test-Outcome, (
			manifest_entry(Triples, iri(Test)),
			member(t(iri(Test), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#QueryEvaluationTest')), Triples),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#action'), Action), Triples),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#result'), iri(ResultIRI)), Triples),
			query_test_entry(Triples, iri(Test), Action, ResultIRI, Outcome)
		), Results).

	query_test_entry(Manifest, Test, _, _, unsupported(federated_service)) :-
		member(t(Test, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#feature'), iri('http://www.w3.org/ns/sparql-service-description#BasicFederatedQuery')), Manifest),
		!.
	query_test_entry(Manifest, _, Action, ResultIRI, Outcome) :-
		query_test(Manifest, Action, ResultIRI, Outcome).

	query_test(Manifest, Action, _, unsupported(entailment_regime)) :-
		member(t(Action, iri('http://www.w3.org/ns/sparql-service-description#entailmentRegime'), _), Manifest),
		!.
	query_test(Manifest, Action, _, unsupported(federated_service)) :-
		member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#serviceData'), _), Manifest),
		!.
	query_test(Manifest, Action, ResultIRI, Outcome) :-
		catch(
			(	run_query_test(Manifest, Action, ResultIRI, Result) ->
				Outcome = Result
			;	Outcome = failed(evaluation)
			),
			Error,
			Outcome = failed(exception(Error))
		).

	run_query_test(Manifest, Action, ResultIRI, Outcome) :-
		member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#query'), iri(QueryIRI)), Manifest),
		rdf_tests::iri_path(QueryIRI, QueryPath),
		read_query_codes(QueryPath, QueryCodes),
		manifest_query_version(Manifest, QueryCodes, Query),
		sparql_conformance_store(_Representation_)::clear,
		findall(DataIRI, member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#data'), iri(DataIRI)), Manifest), DefaultSources),
		findall(Graph, member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#graphData'), Graph), Manifest), NamedSources),
		load_sources(sparql_conformance_store(_Representation_), DefaultSources, default, 0, Next),
		load_named_sources(sparql_conformance_store(_Representation_), Manifest, NamedSources, Next),
		rdf_tests::iri_path(ResultIRI, ResultPath),
		(	expected_result(ResultPath, ResultIRI, Expected) ->
			(	Expected = unsupported(Reason) ->
				Outcome = unsupported(Reason)
			;	conformance_query(sparql_conformance_store(_Representation_), Query, QueryIRI, Actual0) ->
				query_result_variables(Query, QueryIRI, Actual0, Actual),
				compare_query_results(Expected, Actual, Outcome)
			;	Outcome = failed(query)
			)
		;	Outcome = unsupported(result_format(ResultIRI))
		).

	manifest_query_version(Manifest, QueryCodes, Query) :-
		member(t(_, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#specVersion'), VersionIRI), Manifest),
		manifest_version(VersionIRI, Version),
		!,
		atom_concat('VERSION "', Version, PrefixStart),
		atom_concat(PrefixStart, '"\n', PrefixAtom),
		atom_codes(PrefixAtom, Prefix),
		append(Prefix, QueryCodes, Query).
	manifest_query_version(_, Query, Query).

	manifest_version(iri('http://www.w3.org/ns/sparql#version-1.1'), '1.1').
	manifest_version(iri('http://www.w3.org/ns/sparql#version-1.2-basic'), '1.2-basic').
	manifest_version(iri('http://www.w3.org/ns/sparql#version-1.2'), '1.2').

	conformance_query(Store, Query, Base, Result) :-
		query_text(Query, Text),
		sparql(_Representation_)::query(Store, Text, Base, Result).

	read_query_codes(Path, Codes) :-
		reader::file_to_bytes(Path, Bytes),
		(	current_logtalk_flag(unicode, unsupported) ->
			Codes = Bytes
		;	utf_8_character_set::bytes_to_codes(Bytes, Codes)
		).

	query_text(Codes, Text) :-
		(	_Representation_ == atom ->
			atom_codes(Text, Codes)
		;	_Representation_ == chars ->
			query_characters(Codes, Text)
		;	_Representation_ == codes ->
			Text = Codes
		;	rdf_text(_Representation_)::check_representation
		).

	query_characters([], []).
	query_characters([Code| Codes], [Character| Characters]) :-
		char_code(Character, Code),
		query_characters(Codes, Characters).

	query_result_variables(Query, Base, select(Solutions), select(Variables, Solutions)) :-
		!,
		query_text(Query, Text),
		sparql_parser(_Representation_)::parse(Text, Base, Parsed),
		sparql_parser(_Representation_)::select_variables(Parsed, Variables).
	query_result_variables(_, _, Result, Result).

	expected_result(Path, _, Result) :-
		atom_concat(_, '.srx', Path),
		!,
		read_xml_result(Path, Result).
	expected_result(Path, _, Result) :-
		atom_concat(_, '.srj', Path),
		!,
		read_json_result(Path, Result).
	expected_result(Path, _, Result) :-
		atom_concat(_, '.tsv', Path),
		!,
		read_tsv_result(Path, Result).
	expected_result(Path, IRI, Result) :-
		atom_concat(_, '.rdf', Path),
		!,
		rdf_xml(_Representation_)::parse(file(Path), Triples, [base(IRI)]),
		(	result_set_graph(Triples, Result) ->
			true
		;	Result = construct(Triples)
		).
	expected_result(Path, _, construct(Triples)) :-
		atom_concat(_, '.nt', Path),
		!,
		n_triples(_Representation_)::parse(file(Path), Triples, []).
	expected_result(Path, IRI, Result) :-
		atom_concat(_, '.ttl', Path),
		!,
		turtle(_Representation_)::parse(file(Path), Triples, [base(IRI)]),
		(	result_set_graph(Triples, Result) ->
			true
		;	Result = construct(Triples)
		).

	load_sources(_, [], _, Index, Index).
	load_sources(Store, [IRI| IRIs], Graph, Index, Last) :-
		rdf_tests::iri_path(IRI, Path),
		number_codes(Index, IndexCodes),
		atom_codes(IndexAtom, IndexCodes),
		atom_concat(conformance, IndexAtom, Prefix),
		read_data(Path, IRI, Prefix, Statements),
		load_graph_triples(Store, Statements, Graph),
		Next is Index + 1,
		load_sources(Store, IRIs, Graph, Next, Last).

	read_data(Path, IRI, Prefix, Statements) :-
		(	atom_concat(_, '.trig', Path) ->
			trig(_Representation_)::parse(file(Path), Statements, [base(IRI), bnode_prefix(Prefix), bnode_labels(rename)])
		;	atom_concat(_, '.rdf', Path) ->
			rdf_xml(_Representation_)::parse(file(Path), Statements, [base(IRI), bnode_prefix(Prefix), bnode_labels(rename)])
		;	atom_concat(_, '.nt', Path) ->
			n_triples(_Representation_)::parse(file(Path), Statements, [base(IRI), bnode_prefix(Prefix), bnode_labels(rename)])
		;	atom_concat(_, '.nq', Path) ->
			n_quads(_Representation_)::parse(file(Path), Statements, [base(IRI), bnode_prefix(Prefix), bnode_labels(rename)])
		;	turtle(_Representation_)::parse(file(Path), Statements, [base(IRI), bnode_prefix(Prefix), bnode_labels(rename)])
		).

	load_named_sources(_, _, [], _).
	load_named_sources(Store, Manifest, [Source| Sources], Index) :-
		named_source(Manifest, Source, Graph, IRI),
		Store::add_graph(Graph),
		load_sources(Store, [IRI], Graph, Index, Next),
		load_named_sources(Store, Manifest, Sources, Next).

	named_source(_, iri(IRI), iri(IRI), IRI).
	named_source(Manifest, Node, iri(Name), IRI) :-
		Node = bnode(_),
		member(t(Node, iri('http://www.w3.org/2009/sparql/tests/test-update#graph'), iri(IRI)), Manifest),
		member(t(Node, iri('http://www.w3.org/2000/01/rdf-schema#label'), literal(Name, _)), Manifest).

	load_graph_triples(_, [], _).
	load_graph_triples(Store, [t(Subject, Predicate, Object)| Triples], Graph) :-
		(	Graph == default ->
			Statement = t(Subject, Predicate, Object)
		;	Statement = q(Subject, Predicate, Object, Graph)
		),
		Store::add(Statement),
		load_graph_triples(Store, Triples, Graph).
	load_graph_triples(Store, [q(Subject, Predicate, Object, Graph)| Statements], default) :-
		Store::add(q(Subject, Predicate, Object, Graph)),
		load_graph_triples(Store, Statements, default).

	read_xml_result(Path, Result) :-
		reader::file_to_bytes(Path, Bytes),
		utf_8_character_set::bytes_to_codes(Bytes, Codes),
		xml_result_codes(Codes, Result).

	xml_result_codes(Codes, Result) :-
		xml::parse([format(false)], Codes, xml(_, Content)),
		member(Root, Content),
		xml_sparql_root(Root, Children),
		(	member(element(boolean, _, BooleanContent), Children) ->
			xml_text(BooleanContent, BooleanCodes),
			atom_codes(Boolean, BooleanCodes),
			memberchk(Boolean, [true, false]),
			Result = ask(Boolean)
		;	member(element(head, _, Head), Children),
			findall(Name, (
				member(element(variable, Attributes, _), Head),
				memberchk(name=NameCodes, Attributes),
				native_atom(NameCodes, Name)
			), Variables),
			member(element(results, _, Rows), Children),
			findall(Solution, (
				member(element(result, _, Bindings), Rows),
				findall(Name-Value, xml_binding(Bindings, Name, Value), Solution)
			), Solutions),
			Result = select(Variables, Solutions)
		).

	xml_sparql_root(namespace('http://www.w3.org/2005/sparql-results#', _, element(sparql, _, Children)), Children).
	xml_sparql_root(element(sparql, _, Children), Children).

	xml_binding(Bindings, Name, Value) :-
		member(element(binding, Attributes, Content), Bindings),
		memberchk(name=NameCodes, Attributes),
		native_atom(NameCodes, Name),
		member(Element, Content),
		xml_result_element(Element, Value).

	xml_result_element(element(triple, _, Children), triple_term(Subject, Predicate, Object)) :-
		!,
		member(element(subject, _, SubjectContent), Children),
		member(element(predicate, _, PredicateContent), Children),
		member(element(object, _, ObjectContent), Children),
		member(SubjectElement, SubjectContent),
		member(PredicateElement, PredicateContent),
		member(ObjectElement, ObjectContent),
		xml_result_element(SubjectElement, Subject),
		xml_result_element(PredicateElement, Predicate),
		xml_result_element(ObjectElement, Object),
		rdf(_Representation_)::is_triple_term(triple_term(Subject, Predicate, Object)).
	xml_result_element(element(Type, TermAttributes, TermContent), Value) :-
		xml_text(TermContent, TextCodes),
		(	Type == literal ->
			rdf_text(_Representation_)::from_codes(TextCodes, Text)
		;	native_atom(TextCodes, Text)
		),
		xml_result_term(Type, TermAttributes, Text, Value).

	xml_result_term(uri, _, Text, iri(Text)).
	xml_result_term(bnode, _, Text, bnode(Text)).
	xml_result_term(literal, Attributes, Text, Literal) :-
		(	memberchk('xml:lang'=LanguageCodes, Attributes),
			memberchk('its:dir'=DirectionCodes, Attributes) ->
			atom_codes(Language, LanguageCodes),
			atom_codes(Direction, DirectionCodes),
			rdf(_Representation_)::new_dir_lang_literal(Text, Language, Direction, Literal)
		;	member('xml:lang'=LanguageCodes, Attributes) ->
			atom_codes(Language, LanguageCodes),
			rdf(_Representation_)::new_lang_literal(Text, Language, Literal)
		;	member(datatype=DatatypeCodes, Attributes) ->
			native_atom(DatatypeCodes, Datatype),
			Literal = literal(Text, Datatype)
		;	Literal = literal(Text, 'http://www.w3.org/2001/XMLSchema#string')
		).

	xml_text([], []).
	xml_text([pcdata(Codes)| Content], Text) :-
		!,
		xml_text(Content, Rest),
		append(Codes, Rest, Text).
	xml_text([cdata(Codes)| Content], Text) :-
		!,
		xml_text(Content, Rest),
		append(Codes, Rest, Text).
	xml_text([_| Content], Text) :-
		xml_text(Content, Text).

	read_json_result(Path, Result) :-
		reader::file_to_bytes(Path, Bytes),
		utf_8_character_set::bytes_to_codes(Bytes, Codes),
		json_result_codes(Codes, Result).

	json_result_codes(Codes, Result) :-
		json(list, dash, codes)::parse(codes(Codes), Parsed),
		json_native_text(Parsed, json(Pairs)),
		(	member(boolean-Boolean, Pairs) ->
			json_result_boolean(Boolean, Truth),
			Result = ask(Truth)
		;	memberchk(head-json(Head), Pairs),
			memberchk(vars-Variables, Head),
			memberchk(results-json(Results), Pairs),
			memberchk(bindings-Rows, Results),
			json_result_rows(Rows, Solutions),
			Result = select(Variables, Solutions)
		).

	json_native_text(json(Pairs), json(Converted)) :-
		!,
		json_native_pairs(Pairs, Converted).
	json_native_text(codes(Codes), Text) :-
		!,
		native_atom(Codes, Text).
	json_native_text([], []) :-
		!.
	json_native_text([Value| Values], [Converted| ConvertedValues]) :-
		!,
		json_native_text(Value, Converted),
		json_native_text(Values, ConvertedValues).
	json_native_text(Value, Value).

	json_native_pairs([], []).
	json_native_pairs([codes(Codes)-Value| Pairs], [Name-Converted| ConvertedPairs]) :-
		native_atom(Codes, Name),
		(	Name == value, Value = codes(_) ->
			Converted = Value
		;	json_native_text(Value, Converted)
		),
		json_native_pairs(Pairs, ConvertedPairs).

	json_result_boolean(@true, true).
	json_result_boolean(@false, false).

	json_result_rows([], []).
	json_result_rows([json(Bindings)| Rows], [Solution| Solutions]) :-
		json_result_bindings(Bindings, Solution),
		json_result_rows(Rows, Solutions).

	json_result_bindings([], []).
	json_result_bindings([Name-json(Fields)| Bindings], [Name-Value| Solution]) :-
		memberchk(type-Type, Fields),
		memberchk(value-Text, Fields),
		json_result_term(Type, Fields, Text, Value),
		json_result_bindings(Bindings, Solution).

	json_result_term(uri, _, codes(Codes), iri(IRI)) :-
		native_atom(Codes, IRI).
	json_result_term(bnode, _, codes(Codes), bnode(Label)) :-
		native_atom(Codes, Label).
	json_result_term(literal, Fields, codes(Codes), Literal) :-
		rdf_text(_Representation_)::from_codes(Codes, Text),
		json_result_literal(Fields, Text, Literal).
	json_result_term('typed-literal', Fields, codes(Codes), Literal) :-
		rdf_text(_Representation_)::from_codes(Codes, Text),
		json_result_literal(Fields, Text, Literal).
	json_result_term(triple, _, json(Fields), triple_term(Subject, Predicate, Object)) :-
		memberchk(subject-SubjectJSON, Fields),
		memberchk(predicate-PredicateJSON, Fields),
		memberchk(object-ObjectJSON, Fields),
		json_result_term_object(SubjectJSON, Subject),
		json_result_term_object(PredicateJSON, Predicate),
		json_result_term_object(ObjectJSON, Object),
		rdf(_Representation_)::is_triple_term(triple_term(Subject, Predicate, Object)).

	json_result_term_object(json(Fields), Term) :-
		memberchk(type-Type, Fields),
		memberchk(value-Value, Fields),
		json_result_term(Type, Fields, Value, Term).

	json_result_literal(Fields, Text, Literal) :-
		(	memberchk('xml:lang'-Language, Fields),
			memberchk('its:dir'-Direction, Fields) ->
			rdf(_Representation_)::new_dir_lang_literal(Text, Language, Direction, Literal)
		;	member('xml:lang'-Language, Fields) ->
			rdf(_Representation_)::new_lang_literal(Text, Language, Literal)
		;	member(datatype-Datatype, Fields) ->
			Literal = literal(Text, Datatype)
		;	Literal = literal(Text, 'http://www.w3.org/2001/XMLSchema#string')
		).

	read_tsv_result(Path, Result) :-
		reader::file_to_bytes(Path, Bytes),
		utf_8_character_set::bytes_to_codes(Bytes, Codes),
		tsv_result_codes(Codes, Result).

	tsv_result_codes(Codes, select(Variables, Solutions)) :-
		tsv_lines(Codes, [Header| Rows]),
		tsv_fields(Header, HeaderFields),
		tsv_variables(HeaderFields, Variables),
		tsv_rows(Rows, Variables, Solutions).

	tsv_lines([], []).
	tsv_lines(Codes, [Line| Lines]) :-
		append(RawLine, [0'\n| Rest], Codes),
		!,
		strip_line_return(RawLine, Line),
		tsv_lines(Rest, Lines).
	tsv_lines(Codes, [Line]) :-
		strip_line_return(Codes, Line).

	strip_line_return(Codes, Line) :-
		(	append(Line0, [0'\r], Codes) ->
			Line = Line0
		;	Line = Codes
		).

	tsv_fields(Codes, [Field| Fields]) :-
		append(Field, [0'\t| Rest], Codes),
		!,
		tsv_fields(Rest, Fields).
	tsv_fields(Codes, [Codes]).

	tsv_variables([], []).
	tsv_variables([[0'?| Codes]| Fields], [Name| Names]) :-
		Codes \== [],
		native_atom(Codes, Name),
		tsv_variables(Fields, Names).

	native_atom(Codes, Atom) :-
		(	current_logtalk_flag(unicode, unsupported) ->
			utf_8_character_set::codes_to_bytes(Codes, NativeCodes)
		;	NativeCodes = Codes
		),
		atom_codes(Atom, NativeCodes).

	tsv_rows([], _, []).
	tsv_rows([Row| Rows], Variables, [Solution| Solutions]) :-
		tsv_fields(Row, Fields),
		tsv_bindings(Fields, Variables, Solution),
		tsv_rows(Rows, Variables, Solutions).

	tsv_bindings([], [], []).
	tsv_bindings([[]| Fields], [_| Variables], Solution) :-
		!,
		tsv_bindings(Fields, Variables, Solution).
	tsv_bindings([Field| Fields], [Name| Variables], [Name-Term| Solution]) :-
		(	current_logtalk_flag(unicode, unsupported) ->
			utf_8_character_set::codes_to_bytes(Field, Native)
		;	Native = Field
		),
		query_text(Native, Text),
		sparql_parser(_Representation_)::parse_result_term(Text, Term),
		tsv_bindings(Fields, Variables, Solution).

	result_set_graph(Triples, Result) :-
		member(t(Set, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#ResultSet')), Triples),
		findall(Name, (
			member(t(Set, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#resultVariable'), literal(NameText, _)), Triples),
			literal_atom(NameText, Name)
		), Variables),
		(	member(t(_, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#index'), _), Triples) ->
			findall(Index-Solution, (
				member(t(Set, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#solution'), Row), Triples),
				member(t(Row, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#index'), literal(IndexText, _)), Triples),
				rdf_text(_Representation_)::to_codes(IndexText, IndexCodes),
				number_codes(Index, IndexCodes),
				result_set_solution(Triples, Row, Solution)
			), Indexed),
			keysort(Indexed, Sorted),
			indexed_solutions(Sorted, Solutions),
			Result = ordered_select(Variables, Solutions)
		;	member(t(Set, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#boolean'), literal(BooleanText, _)), Triples) ->
			literal_atom(BooleanText, Boolean),
			memberchk(Boolean, [true, false]),
			Result = ask(Boolean)
		;	findall(Solution, (
				member(t(Set, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#solution'), Row), Triples),
				result_set_solution(Triples, Row, Solution)
			), Solutions),
			Result = select(Variables, Solutions)
		).

	result_set_solution(Triples, Row, Solution) :-
		findall(Name-Value, (
			member(t(Row, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#binding'), Binding), Triples),
			member(t(Binding, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#variable'), literal(NameText, _)), Triples),
			literal_atom(NameText, Name),
			member(t(Binding, iri('http://www.w3.org/2001/sw/DataAccess/tests/result-set#value'), Value), Triples)
		), Solution).

	literal_atom(Text, Atom) :-
		rdf_text(_Representation_)::to_native_codes(Text, NativeCodes),
		atom_codes(Atom, NativeCodes).

	indexed_solutions([], []).
	indexed_solutions([_-Solution| Indexed], [Solution| Solutions]) :-
		indexed_solutions(Indexed, Solutions).

	compare_query_results(ask(Expected), ask(Actual), Outcome) :-
		!,
		(	Expected == Actual -> Outcome = passed; Outcome = failed(result) ).
	compare_query_results(select(ExpectedVariables, _), select(ActualVariables, _), failed(variables)) :-
		\+ same_variables(ExpectedVariables, ActualVariables),
		!.
	compare_query_results(ordered_select(ExpectedVariables, _), select(ActualVariables, _), failed(variables)) :-
		\+ same_variables(ExpectedVariables, ActualVariables),
		!.
	compare_query_results(select(_, Expected), select(_, Actual), Outcome) :-
		!,
		result_graph(Expected, ExpectedGraph),
		result_graph(Actual, ActualGraph),
		(	rdf_isomorphism(_Representation_)::isomorphic(ExpectedGraph, ActualGraph) ->
			Outcome = passed
		;	compare_numeric_graphs(ExpectedGraph, ActualGraph, Outcome)
		).
	compare_query_results(ordered_select(_, Expected), select(_, Actual), Outcome) :-
		!,
		ordered_result_graph(Expected, ExpectedGraph),
		ordered_result_graph(Actual, ActualGraph),
		(	rdf_isomorphism(_Representation_)::isomorphic(ExpectedGraph, ActualGraph) ->
			Outcome = passed
		;	compare_numeric_graphs(ExpectedGraph, ActualGraph, Outcome)
		).
	compare_query_results(construct(Expected), construct(Actual), Outcome) :-
		!,
		(	rdf_isomorphism(_Representation_)::isomorphic(Expected, Actual) ->
			Outcome = passed
		;	Outcome = failed(result)
		).
	compare_query_results(_, _, failed(result_type)).

	compare_numeric_graphs(Expected, Actual, Outcome) :-
		normalize_numeric_graph(Expected, NormalizedExpected),
		normalize_numeric_graph(Actual, NormalizedActual),
		(	rdf_isomorphism(_Representation_)::isomorphic(NormalizedExpected, NormalizedActual) ->
			Outcome = failed(numeric_lexical)
		;	Outcome = failed(result)
		).

	normalize_numeric_graph([], []).
	normalize_numeric_graph([t(Subject, Predicate, Object)| Triples], [t(NormalizedSubject, Predicate, NormalizedObject)| Normalized]) :-
		normalize_numeric_term(Subject, NormalizedSubject),
		normalize_numeric_term(Object, NormalizedObject),
		normalize_numeric_graph(Triples, Normalized).

	normalize_numeric_term(literal(Lexical, Datatype), literal(Canonical, Datatype)) :-
		xsd_datatypes(_Representation_)::datatype_iri(Name, Datatype),
		memberchk(Name, [integer, decimal, float, double, nonPositiveInteger, negativeInteger, long, int, short, byte, nonNegativeInteger, unsignedLong, unsignedInt, unsignedShort, unsignedByte, positiveInteger]),
		catch(xsd_datatypes(_Representation_)::canonical(Name, Lexical, Canonical), _, fail),
		!.
	normalize_numeric_term(triple_term(Subject, Predicate, Object), triple_term(NormalizedSubject, Predicate, NormalizedObject)) :-
		!,
		normalize_numeric_term(Subject, NormalizedSubject),
		normalize_numeric_term(Object, NormalizedObject).
	normalize_numeric_term(Term, Term).

	same_variables(Left, Right) :-
		sort(Left, Sorted),
		sort(Right, Sorted).

	result_graph(Solutions, Graph) :-
		findall(Node, (member(Solution, Solutions), member(_-Term, Solution), result_blank_node(Term, Node)), Used),
		result_rows(Solutions, Used, 0, Graph).

	ordered_result_graph(Solutions, Graph) :-
		findall(Node, (member(Solution, Solutions), member(_-Term, Solution), result_blank_node(Term, Node)), Used),
		ordered_result_rows(Solutions, Used, 0, 0, Graph).

	result_blank_node(bnode(Label), bnode(Label)).
	result_blank_node(triple_term(Subject, _, _), Node) :-
		result_blank_node(Subject, Node).
	result_blank_node(triple_term(_, _, Object), Node) :-
		result_blank_node(Object, Node).

	ordered_result_rows([], _, _, _, []).
	ordered_result_rows([Solution| Solutions], Used, NodeIndex, Position, Graph) :-
		result_row_node(Used, NodeIndex, NextNodeIndex, Row),
		number_codes(Position, PositionCodes),
		rdf_text(_Representation_)::from_codes(PositionCodes, PositionText),
		result_bindings(Solution, Row, Bindings),
		NextPosition is Position + 1,
		ordered_result_rows(Solutions, [Row| Used], NextNodeIndex, NextPosition, Remaining),
		append([t(Row, iri('urn:logtalk:sparql:position'), literal(PositionText, 'http://www.w3.org/2001/XMLSchema#integer'))| Bindings], Remaining, Graph).

	result_rows([], _, _, []).
	result_rows([Solution| Solutions], Used, Index, Graph) :-
		result_row_node(Used, Index, Next, Row),
		result_bindings(Solution, Row, Bindings),
		result_rows(Solutions, [Row| Used], Next, Remaining),
		append([t(Row, iri('urn:logtalk:sparql:row'), iri('urn:logtalk:sparql:solution'))| Bindings], Remaining, Graph).

	result_row_node(Used, Index, Next, Row) :-
		number_codes(Index, Codes),
		atom_codes(Suffix, Codes),
		atom_concat('sparql-result-row-', Suffix, Label),
		Candidate = bnode(Label),
		Following is Index + 1,
		(	member(Candidate, Used) ->
			result_row_node(Used, Following, Next, Row)
		;	Row = Candidate,
			Next = Following
		).

	result_bindings([], _, []).
	result_bindings([Name-Value| Bindings], Row, [t(Row, iri(Predicate), Value)| Triples]) :-
		atom_concat('urn:logtalk:sparql:variable:', Name, Predicate),
		result_bindings(Bindings, Row, Triples).

	local_format_results_tests(Format, Extension, Triples, Results) :-
		findall(Test-Outcome, (
			manifest_entry(Triples, iri(Test)),
			member(t(iri(Test), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#QueryEvaluationTest')), Triples),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#action'), Action), Triples),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#result'), iri(ResultIRI)), Triples),
			atom_concat(_, Extension, ResultIRI),
			format_result_test(Format, Triples, iri(Test), Action, ResultIRI, Outcome)
		), Results).

	format_result_test(Format, Manifest, Test, Action, ResultIRI, Outcome) :-
		(	unsupported_result_test(Manifest, Test, Action, Reason) ->
			Outcome = unsupported(Reason)
		;	catch(
				(	run_format_result_test(Format, Manifest, Action, ResultIRI, Result) ->
					Outcome = Result
				;	Outcome = failed(evaluation)
				),
				Error,
				Outcome = failed(exception(Error))
			)
		).

	unsupported_result_test(Manifest, Test, Action, Reason) :-
		(	memberchk(t(Test, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#feature'), iri('http://www.w3.org/ns/sparql-service-description#BasicFederatedQuery')), Manifest) ->
			Reason = federated_service
		;	memberchk(t(Action, iri('http://www.w3.org/ns/sparql-service-description#entailmentRegime'), _), Manifest) ->
			Reason = entailment_regime
		;	memberchk(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#serviceData'), _), Manifest),
			Reason = federated_service
		).

	run_format_result_test(Format, Manifest, Action, ResultIRI, Outcome) :-
		member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#query'), iri(QueryIRI)), Manifest),
		rdf_tests::iri_path(QueryIRI, QueryPath),
		read_query_codes(QueryPath, QueryCodes),
		manifest_query_version(Manifest, QueryCodes, Query),
		sparql_conformance_store(_Representation_)::clear,
		findall(DataIRI, member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#data'), iri(DataIRI)), Manifest), DefaultSources),
		findall(Graph, member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#graphData'), Graph), Manifest), NamedSources),
		load_sources(sparql_conformance_store(_Representation_), DefaultSources, default, 0, Next),
		load_named_sources(sparql_conformance_store(_Representation_), Manifest, NamedSources, Next),
		rdf_tests::iri_path(ResultIRI, ResultPath),
		format_result_file(Format, ResultPath, Expected),
		conformance_query(sparql_conformance_store(_Representation_), Query, QueryIRI, Actual0),
		query_result_variables(Query, QueryIRI, Actual0, Actual),
		sparql_results(_Representation_)::serialize(Format, Actual, Text),
		rdf_text(_Representation_)::to_codes(Text, Codes),
		format_result_codes(Format, Codes, Serialized),
		compare_query_results(Expected, Serialized, Outcome).

	format_result_file(json, Path, Result) :-
		read_json_result(Path, Result).
	format_result_file(xml, Path, Result) :-
		read_xml_result(Path, Result).
	format_result_file(tsv, Path, Result) :-
		read_tsv_result(Path, Result).

	format_result_codes(json, Codes, Result) :-
		json_result_codes(Codes, Result).
	format_result_codes(xml, Codes, Result) :-
		xml_result_codes(Codes, Result).
	format_result_codes(tsv, Codes, Result) :-
		tsv_result_codes(Codes, Result).

	local_results_tests(Triples, Results) :-
		findall(Test-Outcome, (
			manifest_entry(Triples, iri(Test)),
			member(t(iri(Test), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#CSVResultFormatTest')), Triples),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#action'), Action), Triples),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#result'), iri(ResultIRI)), Triples),
			csv_result_test(Triples, iri(Test), Action, ResultIRI, Outcome)
		), Results).

	csv_result_test(Manifest, Test, Action, ResultIRI, Outcome) :-
		(	unsupported_result_test(Manifest, Test, Action, Reason) ->
			Outcome = unsupported(Reason)
		;	catch(
				(	run_csv_result_test(Manifest, Action, ResultIRI, Result) ->
					Outcome = Result
				;	Outcome = failed(evaluation)
				),
				Error,
				Outcome = failed(exception(Error))
			)
		).

	run_csv_result_test(Manifest, Action, ResultIRI, Outcome) :-
		member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#query'), iri(QueryIRI)), Manifest),
		rdf_tests::iri_path(QueryIRI, QueryPath),
		read_query_codes(QueryPath, QueryCodes),
		manifest_query_version(Manifest, QueryCodes, Query),
		sparql_conformance_store(_Representation_)::clear,
		findall(DataIRI, member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#data'), iri(DataIRI)), Manifest), DefaultSources),
		findall(Graph, member(t(Action, iri('http://www.w3.org/2001/sw/DataAccess/tests/test-query#graphData'), Graph), Manifest), NamedSources),
		load_sources(sparql_conformance_store(_Representation_), DefaultSources, default, 0, Next),
		load_named_sources(sparql_conformance_store(_Representation_), Manifest, NamedSources, Next),
		rdf_tests::iri_path(ResultIRI, ResultPath),
		reader::file_to_bytes(ResultPath, ExpectedBytes),
		utf_8_character_set::bytes_to_codes(ExpectedBytes, ExpectedUnicode),
		phrase(csv_rows([Header| ExpectedRows]), ExpectedUnicode),
		literal_atoms(Header, Variables),
		query_text(Query, RepresentedQuery),
		sparql_parser(_Representation_)::parse(RepresentedQuery, QueryIRI, Parsed),
		sparql_parser(_Representation_)::select_variables(Parsed, ActualVariables),
		(	\+ same_variables(Variables, ActualVariables) ->
			Outcome = failed(variables)
		;	conformance_query(sparql_conformance_store(_Representation_), Query, QueryIRI, select(Solutions)),
			sparql_results(_Representation_)::serialize(csv, select(Variables, Solutions), Text),
			rdf_text(_Representation_)::to_codes(Text, ActualCodes),
			phrase(csv_rows([ActualHeader| ActualRows]), ActualCodes),
			literal_atoms(ActualHeader, Variables),
			csv_solutions(ExpectedRows, Variables, ExpectedSolutions),
			csv_solutions(ActualRows, Variables, ActualSolutions),
			result_graph(ExpectedSolutions, ExpectedGraph),
			result_graph(ActualSolutions, ActualGraph),
			(	rdf_isomorphism(_Representation_)::isomorphic(ExpectedGraph, ActualGraph) ->
				Outcome = passed
			;	Outcome = failed(result)
			)
		).

	csv_rows([]) -->
		[].
	csv_rows([Row| Rows]) -->
		csv_fields(Row),
		(	[0'\r, 0'\n] -> csv_rows(Rows)
		;	[0'\n] -> csv_rows(Rows)
		;	{Rows = []}
		).

	csv_fields([Field| Fields]) -->
		csv_field(Codes),
		{rdf_text(_Representation_)::from_codes(Codes, Field)},
		(	[0',] -> csv_fields(Fields)
		;	{Fields = []}
		).

	csv_field(Codes) -->
		[0'"],
		!,
		csv_quoted(Codes).
	csv_field([Code| Codes]) -->
		[Code],
		{Code =\= 0',, Code =\= 0'\r, Code =\= 0'\n, Code =\= 0'"},
		!,
		csv_field(Codes).
	csv_field([]) -->
		[].

	csv_quoted([0'"| Codes]) -->
		[0'", 0'"],
		!,
		csv_quoted(Codes).
	csv_quoted([]) -->
		[0'"],
		!.
	csv_quoted([Code| Codes]) -->
		[Code],
		csv_quoted(Codes).

	csv_solutions([], _, []).
	csv_solutions([Row| Rows], Variables, [Solution| Solutions]) :-
		csv_solution(Row, Variables, Solution),
		csv_solutions(Rows, Variables, Solutions).

	csv_solution([], [], []).
	csv_solution([Field| Fields], [Name| Names], [Name-Term| Solution]) :-
		rdf_text(_Representation_)::to_codes(Field, Codes),
		(	phrase(csv_triple_term(Triple), Codes) ->
			Term = Triple
		;	Codes = [0'_, 0':| LabelCodes],
			LabelCodes \== [],
			native_atom(LabelCodes, Label) ->
			Term = bnode(Label)
		;	Term = literal(Field, 'http://www.w3.org/2001/XMLSchema#string')
		),
		csv_solution(Fields, Names, Solution).

	csv_triple_term(triple_term(Subject, Predicate, Object)) -->
		[0'<, 0'<, 0'(],
		csv_optional_space,
		csv_triple_component(subject, Subject),
		[0' ],
		csv_triple_component(predicate, Predicate),
		[0' ],
		csv_triple_component(object, Object),
		csv_optional_space,
		[0'), 0'>, 0'>],
		{rdf(_Representation_)::is_triple_term(triple_term(Subject, Predicate, Object))}.

	csv_optional_space -->
		[0' ],
		!.
	csv_optional_space -->
		[].

	csv_triple_component(Role, Triple) -->
		{Role \== predicate},
		csv_triple_term(Triple),
		!.
	csv_triple_component(Role, Term) -->
		csv_component_codes(Quoted, Codes),
		{csv_component_term(Role, Quoted, Codes, Term)}.

	csv_component_codes(true, Codes) -->
		[0'"],
		!,
		csv_quoted(Codes).
	csv_component_codes(false, Codes) -->
		csv_unquoted_component(Codes),
		{Codes \== []}.

	csv_unquoted_component([]), [0' ] -->
		[0' ],
		!.
	csv_unquoted_component([]), [0'), 0'>, 0'>] -->
		[0'), 0'>, 0'>],
		!.
	csv_unquoted_component([Code| Codes]) -->
		[Code],
		csv_unquoted_component(Codes).

	csv_component_term(subject, _, Codes, Term) :-
		csv_resource_term(Codes, Term).
	csv_component_term(predicate, _, Codes, iri(IRI)) :-
		native_atom(Codes, IRI).
	csv_component_term(object, true, Codes, Term) :-
		(	phrase(csv_triple_term(Triple), Codes) ->
			Term = Triple
		;	rdf_text(_Representation_)::from_codes(Codes, Text),
			Term = literal(Text, 'http://www.w3.org/2001/XMLSchema#string')
		).
	csv_component_term(object, false, Codes, Term) :-
		csv_resource_term(Codes, Term).

	csv_resource_term([0'_, 0':| LabelCodes], bnode(Label)) :-
		LabelCodes \== [],
		!,
		native_atom(LabelCodes, Label).
	csv_resource_term(Codes, iri(IRI)) :-
		native_atom(Codes, IRI).

	literal_atoms([], []).
	literal_atoms([Text| Texts], [Atom| Atoms]) :-
		literal_atom(Text, Atom),
		literal_atoms(Texts, Atoms).

	local_update_tests(Triples, Results) :-
		findall(update(Test, Action, Result), (
			manifest_entry(Triples, iri(Test)),
			member(t(iri(Test), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#UpdateEvaluationTest')), Triples),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#action'), Action), Triples),
			member(t(iri(Test), iri('http://www.w3.org/2001/sw/DataAccess/tests/test-manifest#result'), Result), Triples)
		), Updates),
		run_update_tests(Updates, Triples, Results).

	run_update_tests([], _, []).
	run_update_tests([update(Test, Action, Result)| Updates], Manifest, [Test-Outcome| Results]) :-
		update_test(Manifest, Action, Result, Outcome),
		run_update_tests(Updates, Manifest, Results).

	update_test(Manifest, Action, Result, Outcome) :-
		catch(
			(	run_update_test(Manifest, Action, Result, Actual) ->
				Outcome = Actual
			;	Outcome = failed(evaluation)
			),
			Error,
			Outcome = failed(exception(Error))
		).

	run_update_test(Manifest, Action, Result, Outcome) :-
		member(t(Action, iri('http://www.w3.org/2009/sparql/tests/test-update#request'), iri(RequestIRI)), Manifest),
		rdf_tests::iri_path(RequestIRI, RequestPath),
		read_query_codes(RequestPath, Codes),
		atom_concat('BASE <', RequestIRI, Prefix),
		atom_concat(Prefix, '>\n', Prologue),
		atom_codes(Prologue, PrologueCodes),
		append(PrologueCodes, Codes, CompleteRequest),
		manifest_query_version(Manifest, CompleteRequest, VersionedRequest),
		load_update_dataset(sparql_conformance_store(_Representation_), Manifest, Action),
		load_update_dataset(sparql_conformance_expected_store(_Representation_), Manifest, Result),
		query_text(VersionedRequest, Update),
		(	sparql_parser(_Representation_)::parse_update(Update, Parsed) ->
			Operations = Parsed
		;	Operations = []
		),
		(	single_graph_update(Operations) ->
			nonempty_named_graphs(sparql_conformance_store(_Representation_), InitiallyNonempty)
		;	InitiallyNonempty = []
		),
		(	sparql(_Representation_)::update(sparql_conformance_store(_Representation_), Update) ->
			compare_update_stores(sparql_conformance_expected_store(_Representation_), sparql_conformance_store(_Representation_), Operations, InitiallyNonempty, Outcome)
		;	Outcome = failed(update)
		).

	nonempty_named_graphs(Store, Nonempty) :-
		Store::graph_names(Graphs),
		findall(Graph, (
			member(Graph, Graphs),
			once(Store::match(q(_, _, _, Graph)))
		), Nonempty).

	load_update_dataset(Store, Manifest, Node) :-
		Store::clear,
		findall(IRI, member(t(Node, iri('http://www.w3.org/2009/sparql/tests/test-update#data'), iri(IRI)), Manifest), Defaults),
		findall(Graph, member(t(Node, iri('http://www.w3.org/2009/sparql/tests/test-update#graphData'), Graph), Manifest), Named),
		load_sources(Store, Defaults, default, 0, Next),
		load_named_sources(Store, Manifest, Named, Next).

	compare_update_stores(ExpectedStore, ActualStore, Operations, InitiallyNonempty, Outcome) :-
		ExpectedStore::graph_names(ExpectedGraphs),
		ActualStore::graph_names(ActualGraphs),
		findall(q(Subject, Predicate, Object, Graph), ExpectedStore::match(q(Subject, Predicate, Object, Graph)), Expected),
		findall(q(Subject, Predicate, Object, Graph), ActualStore::match(q(Subject, Predicate, Object, Graph)), Actual),
		(	rdf_isomorphism(_Representation_)::isomorphic(Expected, Actual),
			compatible_update_graphs(ExpectedGraphs, ActualGraphs, Operations, InitiallyNonempty) ->
			Outcome = passed
		;	Outcome = failed(result)
		).

	compatible_update_graphs(Expected, Actual, _, _) :-
		Expected == Actual,
		!.
	compatible_update_graphs(Expected, Actual, Operations, InitiallyNonempty) :-
		single_graph_update(Operations),
		expected_graphs_present(Expected, Actual),
		extra_graphs_emptied(Actual, Expected, InitiallyNonempty).

	single_graph_update([modify(_, _, _)]).
	single_graph_update([with(_, modify(_, _, _))]).
	single_graph_update([using(_, _, modify(_, _, _))]).
	single_graph_update([with(_, using(_, _, modify(_, _, _)))]).

	expected_graphs_present([], _).
	expected_graphs_present([Graph| Graphs], Actual) :-
		memberchk(Graph, Actual),
		expected_graphs_present(Graphs, Actual).

	extra_graphs_emptied([], _, _).
	extra_graphs_emptied([Graph| Graphs], Expected, InitiallyNonempty) :-
		(	member(Graph, Expected) ->
			true
		;	memberchk(Graph, InitiallyNonempty)
		),
		extra_graphs_emptied(Graphs, Expected, InitiallyNonempty).

:- end_object.


:- object(sparql_conformance,
	extends(sparql_conformance(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'SPARQL conformance runner using atom literal lexical forms.'
	]).

:- end_object.
