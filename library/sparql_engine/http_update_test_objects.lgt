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


:- object(sparql_http_test_store,
	imports(rdf_store_dynamic)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'RDF store used by SPARQL HTTP update tests.'
	]).

:- end_object.


:- object(sparql_http_codes_store,
	imports(rdf_store_dynamic(codes))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Code-list RDF store used by SPARQL HTTP tests.'
	]).

:- end_object.


:- object(mock_sparql_http_codes,
	extends(sparql_query_http(codes))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Mock HTTP transport for code-list SPARQL tests.'
	]).

	request_dataset(Source, Response) :-
		::request(Source, Response).

	request('https://example.org/codes', Response) :-
		atom_codes('<item> <https://example.org/p> "\\u0000', Prefix),
		atom_codes('" .', Suffix),
		list::append(Prefix, [0xC3, 0xA9| Suffix], Bytes),
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('text/turtle', text(unused)), [entity_body_bytes(Bytes)], Response).
	request('https://example.org/codes.nq', Response) :-
		atom_codes('<https://example.org/s> <https://example.org/p> "\\u0000', Prefix),
		atom_codes('" <https://example.org/g> .', Suffix),
		list::append(Prefix, [0xC3, 0xA9| Suffix], Bytes),
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('application/n-quads', text(unused)), [entity_body_bytes(Bytes)], Response).

:- end_object.


:- object(mock_sparql_http_update,
	extends(sparql_update_http)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Mock HTTP transport for SPARQL LOAD tests.'
	]).

	request_dataset(Source, Response) :-
		::request(Source, Response).

	request('https://example.org/data', Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('text/turtle', text('<item> <https://example.org/p> "hello" .')), [], Response).
	request('https://example.org/unicode', Response) :-
		atom_codes('<item> <https://example.org/p> "caf', Prefix),
		atom_codes('" .', Suffix),
		list::append(Prefix, [0xC3, 0xA9| Suffix], Bytes),
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('text/turtle', text('unused')), [entity_body_bytes(Bytes)], Response).
	request('https://example.org/missing', Response) :-
		http_core::response(http(1,1), status(404, 'Not Found'), [], empty, [], Response).
	request('https://example.org/empty', Response) :-
		http_core::response(http(1,1), status(200, 'OK'),
			[content_type-media_type('text/turtle', [])], empty, [], Response).
	request('https://example.org/triples', Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('application/n-triples', text('<https://example.org/s> <https://example.org/p> "value" .')), [], Response).
	request('https://example.org/xml', Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('application/rdf+xml', text('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:e="https://example.org/"><rdf:Description rdf:about="item"><e:p>value</e:p></rdf:Description></rdf:RDF>')), [], Response).
	request('https://example.org/xml-unicode', Response) :-
		atom_codes('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:e="https://example.org/"><rdf:Description rdf:about="item"><e:p>caf', Prefix),
		atom_codes('</e:p></rdf:Description></rdf:RDF>', Suffix),
		list::append(Prefix, [0xC3, 0xA9| Suffix], Bytes),
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('application/rdf+xml', text(unused)), [entity_body_bytes(Bytes)], Response).
	request('https://example.org/first', Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('text/turtle', text('_:same <https://example.org/p> <https://example.org/a> .')), [], Response).
	request('https://example.org/dataset.trig', Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('application/trig', text('_:same <https://example.org/p> <https://example.org/a> . <named> { _:same <https://example.org/q> <https://example.org/b> . } <empty> {} _:same {}')), [], Response).
	request('https://example.org/dataset.nq', Response) :-
		http_core::parse_response(
			atom('HTTP/1.1 200 OK\r\ncontent-type: application/n-quads\r\n\r\n_:same <https://example.org/p> <https://example.org/a> .\n_:same <https://example.org/q> <https://example.org/b> <https://example.org/named> .\n'),
			Response
		).
	request('https://example.org/invalid.trig', Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('application/trig', text('<https://example.org/s> <https://example.org/p> <https://example.org/o> . <invalid> {')), [], Response).

:- end_object.


:- object(mock_sparql_http_query,
	extends(sparql_query_http)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Mock HTTP transport for SPARQL dataset queries.'
	]).

	request('https://example.org/first', Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('text/turtle', text('_:same <https://example.org/p> <https://example.org/a> .')), [], Response).
	request('https://example.org/second', Response) :-
		http_core::response(http(1,1), status(200, 'OK'), [],
			content('text/turtle', text('_:same <https://example.org/q> <https://example.org/b> .')), [], Response).

:- end_object.
