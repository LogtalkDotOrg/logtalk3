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


:- object(tests_conformance(_Representation_),
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Tests for the SPARQL conformance manifest runner.',
		parameters is ['Representation' - 'Representation of RDF literal lexical forms.']
	]).

	cover(sparql_conformance(_)).

	test(syntax_manifest, deterministic(Results == [
		'http://example.org/conformance#positive'-passed,
		'http://example.org/conformance#negative'-passed,
		'http://example.org/conformance#included'-passed
	])) :-
		^^file_path('test_files/conformance/manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::syntax_tests(Manifest, Results).

	test(function_syntax_manifest, deterministic(Results == [
		'http://example.org/function-syntax#valid'-passed,
		'http://example.org/function-syntax#invalid-arity'-passed,
		'http://example.org/function-syntax#invalid-separator'-passed,
		'http://example.org/function-syntax#invalid-triple'-passed
	])) :-
		^^file_path('test_files/conformance/function-syntax-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::syntax_tests(Manifest, Results).

	test(version11_syntax_manifest, deterministic(Results == [
		'http://example.org/version-syntax#implicit-11'-passed,
		'http://example.org/version-syntax#explicit-12'-passed
	])) :-
		^^file_path('test_files/conformance/version11-syntax-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::syntax_tests(Manifest, Results).

	test(version12_basic_syntax_manifest, deterministic(Results == [
		'http://example.org/version-syntax#implicit-basic'-passed,
		'http://example.org/version-syntax#explicit-12'-passed
	])) :-
		^^file_path('test_files/conformance/version12-basic-syntax-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::syntax_tests(Manifest, Results).

	test(update12_syntax_manifest, deterministic(Results == [
		'http://example.org/update12#positive'-passed,
		'http://example.org/update12#negative'-passed
	])) :-
		^^file_path('test_files/conformance/update12-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::syntax_tests(Manifest, Results).

	test(update_blank_scope_syntax_manifest, deterministic(Results == [
		'http://example.org/update-scope#reused-where'-passed,
		'http://example.org/update-scope#distinct-where'-passed,
		'http://example.org/update-scope#separate-uses'-passed
	])) :-
		^^file_path('test_files/conformance/update-blank-scope-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::syntax_tests(Manifest, Results).

	test(projection_scope_syntax_manifest, deterministic(Results == [
		'http://example.org/projection-scope#variable-before-alias'-passed,
		'http://example.org/projection-scope#alias-before-variable'-passed
	])) :-
		^^file_path('test_files/conformance/projection-scope-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::syntax_tests(Manifest, Results).

	test(query12_blank_graph_manifest, deterministic(Results == [
		'http://example.org/query12#blank-graph'-passed
	])) :-
		^^file_path('test_files/conformance/query12-blank-graph-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::query_tests(Manifest, Results).

	test(query12_equality_manifest, deterministic(Results == [
		'http://example.org/equality12#equality'-passed
	])) :-
		^^file_path('test_files/conformance/query12-equality-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::query_tests(Manifest, Results).

	test(query_order_manifest, deterministic(Results == [
		'http://example.org/order#multiple-conditions'-passed,
		'http://example.org/order#bnode-scope'-passed
	])) :-
		^^file_path('test_files/conformance/query-order-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::query_tests(Manifest, Results).

	test(unicode_variable_rdf_result_manifest, deterministic(Results == [
		'http://example.org/unicode-variable#result'-passed
	]), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		^^file_path('test_files/conformance/unicode-variable-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::query_tests(Manifest, Results).

	test(arithmetic_expression_manifest, deterministic(Results == [
		'http://example.org/arithmetic-expression#boolean-operands'-passed
	])) :-
		^^file_path('test_files/conformance/arithmetic-expression-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::query_tests(Manifest, Results).

	test(csv12_triple_term_manifest, deterministic(Results == [
		'http://example.org/csv12#triple-term'-passed,
		'http://example.org/csv12#wrong-triple'-failed(result),
		'http://example.org/csv12#blank-nodes'-passed,
		'http://example.org/csv12#wrong-identity'-failed(result),
		'http://example.org/csv12#nested-blank'-passed,
		'http://example.org/csv12#quoted-iri'-passed,
		'http://example.org/csv12#wrong-literal'-failed(result)
	])) :-
		^^file_path('test_files/conformance/csv12-triple-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::results_tests(Manifest, Results).

	test(update_empty_named_graphs, deterministic(Results == [
		'http://example.org/update12#emptied-graph'-passed,
		'http://example.org/update12#emptied-with'-passed,
		'http://example.org/update12#wrong-result'-failed(result),
		'http://example.org/update12#created-graph'-failed(result),
		'http://example.org/update12#implicit-version'-passed,
		'http://example.org/update12#explicit-version'-passed
	])) :-
		^^file_path('test_files/conformance/update12-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::update_tests(Manifest, Results).

	test(query_manifest, deterministic(Results == [
		'http://example.org/conformance#duplicates'-passed,
		'http://example.org/conformance#blank_nodes'-passed,
		'http://example.org/conformance#json'-passed,
		'http://example.org/conformance#null_json'-passed,
		'http://example.org/conformance#null_raw'-passed,
		'http://example.org/conformance#wrong_json'-failed(result),
		'http://example.org/conformance#numeric_lexical'-failed(numeric_lexical),
		'http://example.org/conformance#numeric_value'-failed(result),
		'http://example.org/conformance#numeric_type'-failed(result),
		'http://example.org/conformance#tsv'-passed,
		'http://example.org/conformance#directional_json'-passed,
		'http://example.org/conformance#directional_xml'-passed,
		'http://example.org/conformance#triple_json'-passed,
		'http://example.org/conformance#triple_xml'-passed,
		'http://example.org/conformance#wrong_cardinality'-failed(result),
		'http://example.org/conformance#wrong_variables'-failed(variables),
		'http://example.org/conformance#ordered'-passed,
		'http://example.org/conformance#ordered_rdf_xml'-passed,
		'http://example.org/conformance#wrong_order'-failed(result)
	]), [condition(representation_supports_null_unicode)]) :-
		^^file_path('test_files/conformance/manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::query_tests(Manifest, Results).

	test(update_manifest, deterministic(Results == [
		'http://example.org/conformance#update'-passed
	])) :-
		^^file_path('test_files/conformance/manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::update_tests(Manifest, Results).

	test(unicode_iri_results, deterministic(Results == [
		'http://example.org/conformance#unicode_iri_xml'-passed,
		'http://example.org/conformance#unicode_iri_json'-passed
	])) :-
		^^file_path('test_files/conformance/unicode-iri-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::query_tests(Manifest, Results).

	test(unicode_query_file, deterministic(Results == [
		'http://example.org/conformance#unicode_query'-passed
	]), [condition(representation_supports_unicode)]) :-
		^^file_path('test_files/conformance/unicode-query-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::query_tests(Manifest, Results).

	test(unicode_iri_xml_serialization, deterministic(Results == [
		'http://example.org/conformance#unicode_iri_xml'-passed
	]), [condition(representation_supports_unicode)]) :-
		^^file_path('test_files/conformance/unicode-iri-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::xml_results_tests(Manifest, Results).

	test(unicode_iri_json_serialization, deterministic(Results == [
		'http://example.org/conformance#unicode_iri_json'-passed
	]), [condition(representation_supports_unicode)]) :-
		^^file_path('test_files/conformance/unicode-iri-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::json_results_tests(Manifest, Results).

	test(results_manifest, deterministic(Results == [
		'http://example.org/conformance#null_csv'-passed,
		'http://example.org/conformance#csv'-passed,
		'http://example.org/conformance#wrong_csv'-failed(result)
	]), [condition(representation_supports_null_unicode)]) :-
		^^file_path('test_files/conformance/manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::results_tests(Manifest, Results).

	test(json_results_manifest, deterministic(Results == [
		'http://example.org/conformance#json'-passed,
		'http://example.org/conformance#null_json'-passed,
		'http://example.org/conformance#null_raw'-passed,
		'http://example.org/conformance#wrong_json'-failed(result),
		'http://example.org/conformance#numeric_lexical'-failed(numeric_lexical),
		'http://example.org/conformance#numeric_value'-failed(result),
		'http://example.org/conformance#numeric_type'-failed(result),
		'http://example.org/conformance#directional_json'-passed,
		'http://example.org/conformance#triple_json'-passed
	]), [condition(representation_supports_null_unicode)]) :-
		^^file_path('test_files/conformance/manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::json_results_tests(Manifest, Results).

	test(xml_results_manifest, deterministic(Results == [
		'http://example.org/conformance#duplicates'-passed,
		'http://example.org/conformance#blank_nodes'-passed,
		'http://example.org/conformance#directional_xml'-passed,
		'http://example.org/conformance#triple_xml'-passed,
		'http://example.org/conformance#wrong_cardinality'-failed(result),
		'http://example.org/conformance#wrong_variables'-failed(variables)
	])) :-
		^^file_path('test_files/conformance/manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::xml_results_tests(Manifest, Results).

	test(xml_results_federated_feature, deterministic(Results == [
		'http://example.org/conformance#service'-unsupported(federated_service)
	])) :-
		^^file_path('test_files/conformance/service-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::xml_results_tests(Manifest, Results).

	test(csv_results_unsupported_features, deterministic(Results == [
		'http://example.org/csv-unsupported#feature'-unsupported(federated_service),
		'http://example.org/csv-unsupported#service-data'-unsupported(federated_service),
		'http://example.org/csv-unsupported#entailment'-unsupported(entailment_regime)
	])) :-
		^^file_path('test_files/conformance/csv-unsupported-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::results_tests(Manifest, Results).

	test(tsv_results_manifest, deterministic(Results == [
		'http://example.org/conformance#tsv'-passed
	])) :-
		^^file_path('test_files/conformance/manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::tsv_results_tests(Manifest, Results).

	test(tsv_numeric_lexical_mismatch, deterministic(Results == [
		'http://example.org/conformance#numeric_tsv'-failed(numeric_lexical)
	])) :-
		^^file_path('test_files/conformance/numeric-tsv-manifest.ttl', Manifest),
		sparql_conformance(_Representation_)::tsv_results_tests(Manifest, Results).

	representation_supports_null_unicode :-
		representation_supports_unicode,
		catch(null_roundtrip(_Representation_), _, fail).

	representation_supports_unicode :-
		(	_Representation_ == codes ->
			true
		;	\+ current_logtalk_flag(unicode, unsupported),
			catch(rdf_text(_Representation_)::from_codes([0xE9], _), _, fail)
		).

	null_roundtrip(codes).
	null_roundtrip(atom) :-
		atom_codes(Atom, [0]),
		atom_codes(Atom, Codes),
		Codes == [0].
	null_roundtrip(chars) :-
		char_code(Char, 0),
		atom_length(Char, 1),
		char_code(Char, Code),
		Code == 0.

:- end_object.
