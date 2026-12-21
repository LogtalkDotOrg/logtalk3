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


:- object(http_update_tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Tests for HTTP-backed SPARQL queries and updates.'
	]).

	cover(sparql_query_http(_)).
	cover(sparql_update_http(_)).
	cover(sparql_http_dataset_collector(_)).

	test(load_12_trig_dataset, deterministic) :-
		sparql_http_test_store::clear,
		sparql_http_test_store::add(t(bnode(sparql0), iri('http://e/existing'), iri('http://e/value'))),
		mock_sparql_http_update::execute(sparql_http_test_store, 'VERSION "1.2" LOAD <https://example.org/dataset.trig>'),
		sparql_http_test_store::match(t(bnode(Label), iri('https://example.org/p'), iri('https://example.org/a'))),
		Label \== sparql0,
		sparql_http_test_store::contains(q(bnode(Label), iri('https://example.org/q'), iri('https://example.org/b'), iri('https://example.org/named'))),
		sparql_http_test_store::has_graph(iri('https://example.org/empty')),
		sparql_http_test_store::has_graph(bnode(Label)).

	test(load_12_n_quads_dataset, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'VERSION "1.2" LOAD <https://example.org/dataset.nq>'),
		sparql_http_test_store::match(t(bnode(Label), iri('https://example.org/p'), iri('https://example.org/a'))),
		sparql_http_test_store::contains(q(bnode(Label), iri('https://example.org/q'), iri('https://example.org/b'), iri('https://example.org/named'))).

	test(load_12_graph_document, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'VERSION "1.2" LOAD <https://example.org/data>'),
		sparql_http_test_store::contains(t(iri('https://example.org/item'), iri('https://example.org/p'), literal(hello, 'http://www.w3.org/2001/XMLSchema#string'))).

	test(load_12_graph_document_into_named_graph, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store,
			'VERSION "1.2" LOAD <https://example.org/data> INTO GRAPH <http://e/graph>'),
		sparql_http_test_store::contains(q(
			iri('https://example.org/item'), iri('https://example.org/p'),
			literal(hello, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/graph')
		)).

	test(load_12_dataset_repeated_blank_nodes_are_fresh, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'VERSION "1.2" LOAD <https://example.org/dataset.nq>; LOAD <https://example.org/dataset.nq>'),
		findall(Label, sparql_http_test_store::match(t(bnode(Label), iri('https://example.org/p'), iri('https://example.org/a'))), Labels),
		list::length(Labels, 2),
		sort(Labels, Distinct),
		list::length(Distinct, 2).

	test(load_12_silent_invalid_dataset_is_atomic, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'VERSION "1.2" LOAD SILENT <https://example.org/invalid.trig>'),
		sparql_http_test_store::size(0).

	test(codes_load_12_n_quads_unicode, deterministic) :-
		sparql_http_codes_store::clear,
		atom_codes('VERSION "1.2" LOAD <https://example.org/codes.nq>', Update),
		mock_sparql_http_codes::execute(sparql_http_codes_store, Update),
		sparql_http_codes_store::contains(q(
			iri('https://example.org/s'), iri('https://example.org/p'),
			literal([0, 0xE9], 'http://www.w3.org/2001/XMLSchema#string'), iri('https://example.org/g')
		)).

	test(codes_load_utf8_and_null, deterministic) :-
		sparql_http_codes_store::clear,
		atom_codes('LOAD <https://example.org/codes>', Update),
		mock_sparql_http_codes::execute(sparql_http_codes_store, Update),
		sparql_http_codes_store::contains(t(
			iri('https://example.org/item'),
			iri('https://example.org/p'),
			literal([0, 0xE9], 'http://www.w3.org/2001/XMLSchema#string')
		)).

	test(codes_query_http_dataset, deterministic(Result == ask(true))) :-
		sparql_http_codes_store::clear,
		atom_codes('ASK FROM <https://example.org/codes> { <https://example.org/item> <https://example.org/p> ?value FILTER(STRLEN(?value) = 2) }', Query),
		mock_sparql_http_codes::query(sparql_http_codes_store, Query, Result).

	test(load_turtle_resolves_source_base, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store,
			'LOAD <https://example.org/data> INTO GRAPH <http://e/graph>'),
		sparql_http_test_store::contains(q(
			iri('https://example.org/item'),
			iri('https://example.org/p'),
			literal(hello, 'http://www.w3.org/2001/XMLSchema#string'),
			iri('http://e/graph')
		)).

	test(load_silent_http_error, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'LOAD SILENT <https://example.org/missing>'),
		sparql_http_test_store::size(0).

	test(load_turtle_utf8_bytes, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'LOAD <https://example.org/unicode>'),
		rdf_text(codes)::to_native_codes([0'c, 0'a, 0'f, 0xE9], NativeCodes),
		atom_codes(Lexical, NativeCodes),
		sparql_http_test_store::contains(t(
			iri('https://example.org/item'),
			iri('https://example.org/p'),
			literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')
		)).

	test(load_empty_turtle, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'LOAD <https://example.org/empty>'),
		sparql_http_test_store::size(0).

	test(load_n_triples, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'LOAD <https://example.org/triples>'),
		sparql_http_test_store::contains(t(
			iri('https://example.org/s'),
			iri('https://example.org/p'),
			literal(value, 'http://www.w3.org/2001/XMLSchema#string')
		)).

	test(load_rdf_xml_resolves_source_base, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'LOAD <https://example.org/xml>'),
		sparql_http_test_store::contains(t(
			iri('https://example.org/item'),
			iri('https://example.org/p'),
			literal(value, 'http://www.w3.org/2001/XMLSchema#string')
		)).

	test(load_rdf_xml_utf8_bytes, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, 'LOAD <https://example.org/xml-unicode>'),
		rdf_text(codes)::to_native_codes([0'c, 0'a, 0'f, 0xE9], NativeCodes),
		atom_codes(Lexical, NativeCodes),
		sparql_http_test_store::contains(t(
			iri('https://example.org/item'),
			iri('https://example.org/p'),
			literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')
		)).

	test(query_http_default_graph, deterministic(Result == ask(true))) :-
		sparql_http_test_store::clear,
		mock_sparql_http_query::query(sparql_http_test_store,
			'ASK FROM <https://example.org/first> { ?subject <https://example.org/p> <https://example.org/a> }', Result).

	test(query_http_lines_with_base, deterministic(Result == ask(true))) :-
		sparql_http_test_store::clear,
		mock_sparql_http_query::query(sparql_http_test_store, [
			'ASK FROM <first>',
			'WHERE { ?subject <p> <a> }'
		], 'https://example.org/', Result).

	test(update_http_lines, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store, [
			'LOAD # graph document',
			'<https://example.org/first>'
		]),
		sparql_http_test_store::match(t(bnode(_), iri('https://example.org/p'), iri('https://example.org/a'))).

	test(query_http_named_graph, deterministic(Result == ask(true))) :-
		sparql_http_test_store::clear,
		mock_sparql_http_query::query(sparql_http_test_store,
			'ASK FROM NAMED <https://example.org/first> { GRAPH <https://example.org/first> { ?subject <https://example.org/p> <https://example.org/a> } }', Result).

	test(query_http_merge_blank_nodes_apart, deterministic(Result == ask(false))) :-
		sparql_http_test_store::clear,
		mock_sparql_http_query::query(sparql_http_test_store,
			'ASK FROM <https://example.org/first> FROM <https://example.org/second> { ?subject <https://example.org/p> <https://example.org/a>; <https://example.org/q> <https://example.org/b> }', Result).

	test(update_http_using_document, deterministic) :-
		sparql_http_test_store::clear,
		sparql_http_test_store::add(t(bnode(sparql0), iri('http://e/existing'), iri('http://e/value'))),
		mock_sparql_http_update::execute(sparql_http_test_store,
			'INSERT { ?subject <http://e/copied> [] } USING <https://example.org/first> WHERE { ?subject <https://example.org/p> <https://example.org/a> }'),
		sparql_http_test_store::match(t(bnode(Subject), iri('http://e/copied'), bnode(Object))),
		Subject \== sparql0,
		Object \== sparql0,
		Subject \== Object.

	test(update_http_using_named_with_target, deterministic) :-
		sparql_http_test_store::clear,
		mock_sparql_http_update::execute(sparql_http_test_store,
			'WITH <http://e/target> INSERT { ?subject <http://e/copied> <http://e/value> } USING NAMED <https://example.org/first> WHERE { GRAPH <https://example.org/first> { ?subject <https://example.org/p> <https://example.org/a> } }'),
		sparql_http_test_store::match(q(bnode(_), iri('http://e/copied'), iri('http://e/value'), iri('http://e/target'))).

:- end_object.
