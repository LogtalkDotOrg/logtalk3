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


:- object(client_tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Tests for the "sparql_client" library.'
	]).

	cover(sparql_client(_)).

	test(mock_json_response, deterministic(JSON == {head-{}, boolean- @true})) :-
		mock_sparql_client::query('https://example.org/sparql', 'ASK {}', JSON).

	test(mock_json_response_different_result, fail) :-
		mock_sparql_client::query('https://example.org/sparql', 'ASK {}', {head-{}, boolean- @false}).

	test(relative_endpoint, error(domain_error(http_client_url, '/sparql')), [condition(current_object(http_client))]) :-
		sparql_client::query('/sparql', 'ASK {}', _).

	test(unsupported_endpoint_scheme, error(domain_error(http_client_scheme, ftp)), [condition(current_object(http_client))]) :-
		sparql_client::query('ftp://example.org/sparql', 'ASK {}', _).

	test(mock_json_response_status_201, deterministic(JSON == {head-{}, boolean- @true})) :-
		mock_sparql_status_client(201)::query('https://example.org/sparql', 'ASK {}', JSON).

	test(mock_json_response_status_299, deterministic(JSON == {head-{}, boolean- @true})) :-
		mock_sparql_status_client(299)::query('https://example.org/sparql', 'ASK {}', JSON).

	test(mock_informational_response_rejected, error(domain_error(sparql_endpoint_response, response(http(1,1), status(199, 'Test'), [], empty, [])))) :-
		mock_sparql_status_client(199)::query('https://example.org/empty', 'ASK {}', _).

	test(mock_json_response_status_300_rejected, error(domain_error(sparql_endpoint_response, _))) :-
		mock_sparql_status_client(300)::query('https://example.org/sparql', 'ASK {}', _).

	test(mock_empty_response_status_204_rejected, error(domain_error(sparql_endpoint_response, _))) :-
		mock_sparql_status_client(204)::query('https://example.org/empty', 'ASK {}', _).

	test(mock_chars_query, deterministic(JSON == {head-{}, boolean- @true})) :-
		atom_chars('ASK {}', Query),
		mock_sparql_parametric_client(chars)::query('https://example.org/sparql', Query, JSON).

	test(mock_codes_query_with_null, deterministic(JSON == {head-{}, boolean- @true})) :-
		mock_sparql_parametric_client(codes)::query('https://example.org/sparql', [0], JSON).

	test(mock_codes_rejects_atom, error(type_error(codes, _))) :-
		mock_sparql_parametric_client(codes)::query('https://example.org/sparql', 'ASK {}', _).

	test(unbound_representation, error(instantiation_error)) :-
		mock_sparql_parametric_client(_)::query('https://example.org/sparql', 'ASK {}', _).

	test(invalid_representation, error(domain_error(text_representation, invalid))) :-
		mock_sparql_parametric_client(invalid)::query('https://example.org/sparql', 'ASK {}', _).

	test(atom_lines_reject_code, error(type_error(atom, 0'A))) :-
		mock_sparql_client::query('https://example.org/sparql', [0'A], _).

	test(atom_lines_reject_nested_list, error(type_error(atom, [a]))) :-
		mock_sparql_client::query('https://example.org/sparql', ['ASK', [a]], _).

	test(chars_lines_reject_atom, error(type_error(chars, 'ASK'))) :-
		mock_sparql_parametric_client(chars)::query('https://example.org/sparql', [[], 'ASK'], _).

	test(codes_lines_reject_code, error(type_error(codes, 0'A))) :-
		mock_sparql_parametric_client(codes)::query('https://example.org/sparql', [[0'#], 0'A], _).

	test(chars_lines_reject_invalid_character, error(domain_error(character, ab))) :-
		mock_sparql_parametric_client(chars)::query('https://example.org/sparql', [[a], [ab]], _).

	test(codes_lines_reject_invalid_code, error(domain_error(character_code, -1))) :-
		mock_sparql_parametric_client(codes)::query('https://example.org/sparql', [[], [-1]], _).

	test(codes_query_rejects_line_after_code, error(type_error(integer, [0'S]))) :-
		mock_sparql_parametric_client(codes)::query('https://example.org/sparql', [0'A, [0'S]], _).

	test(atom_lines_reject_improper_list, error(type_error(list(atom), ['ASK'| end]))) :-
		mock_sparql_client::query('https://example.org/sparql', ['ASK'| end], _).

	test(chars_lines_reject_partial_list, error(instantiation_error)) :-
		mock_sparql_parametric_client(chars)::query('https://example.org/sparql', [[a]| _], _).

	test(codes_lines_reject_partial_line, error(instantiation_error)) :-
		mock_sparql_parametric_client(codes)::query('https://example.org/sparql', [[0'A| _]], _).

	test(chars_lines_reject_unbound_first_line, error(instantiation_error)) :-
		mock_sparql_parametric_client(chars)::query('https://example.org/sparql', [_, [a]], _).

	test(atom_lines_reject_unbound_line, error(instantiation_error)) :-
		mock_sparql_client::query('https://example.org/sparql', ['ASK', _], _).

	test(chars_query_rejects_invalid_character, error(domain_error(character, ab))) :-
		mock_sparql_parametric_client(chars)::query('https://example.org/sparql', [ab], _).

	test(codes_query_rejects_partial_list, error(instantiation_error)) :-
		mock_sparql_parametric_client(codes)::query('https://example.org/sparql', [0'A| _], _).

	test(codes_query_values_are_not_utf8_octets, deterministic(Bytes == Expected)) :-
		atom_codes('query=%C3%83%C2%A9', Expected),
		mock_sparql_parametric_client(codes)::body([195, 169], RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(native_atom_unicode, deterministic(Bytes == Expected), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('query=%C3%A9', Expected),
		atom_codes(Query, [0xE9]),
		mock_sparql_parametric_client(atom)::body(Query, RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(native_chars_unicode, deterministic(Bytes == Expected), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes('query=%C3%A9', Expected),
		char_code(Character, 0xE9),
		mock_sparql_parametric_client(chars)::body([Character], RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(codes_query_utf8_form_body, deterministic(Bytes == Expected)) :-
		atom_codes('query=%C3%A9%00', Expected),
		mock_sparql_parametric_client(codes)::body([0xE9, 0], RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(codes_query_supplementary_utf8_form_body, deterministic(Bytes == Expected), [condition(current_logtalk_flag(unicode, full))]) :-
		atom_codes('query=%F0%9F%91%BE', Expected),
		mock_sparql_parametric_client(codes)::body([0x1F47E], RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(codes_query_rejects_out_of_range, error(domain_error(character_code, 0x110000))) :-
		mock_sparql_parametric_client(codes)::query('https://example.org/sparql', [0x110000], _).

	test(form_encoded_query, deterministic(Bytes == Expected)) :-
		atom_codes('query=ASK+%7B%7D', Expected),
		mock_sparql_parametric_client(atom)::body('ASK {}', RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(single_atom_line, deterministic(JSON == {head-{}, boolean- @true})) :-
		mock_sparql_client::query('https://example.org/sparql', ['ASK {}'], JSON).

	test(equivalent_lines, deterministic((AtomBytes == Expected, CharsBytes == Expected, CodesBytes == Expected))) :-
		atom_codes('query=ASK%0A%7B%7D', Expected),
		mock_sparql_parametric_client(atom)::body(['ASK', '{}'], AtomBody),
		mock_sparql_parametric_client(chars)::body([['A', 'S', 'K'], ['{', '}']], CharsBody),
		mock_sparql_parametric_client(codes)::body([[0'A, 0'S, 0'K], [0'{, 0'}]], CodesBody),
		http_core::request_body_bytes([], AtomBody, [], AtomBytes),
		http_core::request_body_bytes([], CharsBody, [], CharsBytes),
		http_core::request_body_bytes([], CodesBody, [], CodesBytes).

	test(atom_lines_form_body, deterministic(Bytes == Expected)) :-
		atom_codes('query=%23+comment%0A%0A++ASK+%7B%7D', Expected),
		mock_sparql_parametric_client(atom)::body(['# comment', '', '  ASK {}'], RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(chars_lines_form_body, deterministic(Bytes == Expected)) :-
		atom_codes('query=%0AASK%0A++%7B%7D%0A', Expected),
		mock_sparql_parametric_client(chars)::body([[], ['A', 'S', 'K'], [' ', ' ', '{', '}'], []], RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(codes_lines_form_body, deterministic(Bytes == Expected)) :-
		atom_codes('query=%0A%23+%C3%A9%00%0AASK+%7B%7D', Expected),
		atom_codes('ASK {}', LastLine),
		mock_sparql_parametric_client(codes)::body([[], [0'#, 0' , 0xE9, 0], LastLine], RequestBody),
		http_core::request_body_bytes([], RequestBody, [], Bytes).

	test(empty_query, deterministic((AtomBytes == Expected, CharsBytes == Expected, CodesBytes == Expected))) :-
		atom_codes('query=', Expected),
		mock_sparql_parametric_client(atom)::body([], AtomBody),
		mock_sparql_parametric_client(chars)::body([], CharsBody),
		mock_sparql_parametric_client(codes)::body([], CodesBody),
		http_core::request_body_bytes([], AtomBody, [], AtomBytes),
		http_core::request_body_bytes([], CharsBody, [], CharsBytes),
		http_core::request_body_bytes([], CodesBody, [], CodesBytes).

:- end_object.
