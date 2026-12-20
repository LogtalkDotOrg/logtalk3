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
		version is 1:7:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'Unit tests for the "http_core" library.'
	]).

	:- uses(http_core, [
		request/7, response/6, is_request/1, is_response/1, parse_request/2, generate_request/2,
		parse_response/2, generate_response/2, generate_response_headers/2, parse_request_line/2,
		generate_request_line/2, parse_status_line/2, generate_status_line/2, parse_headers/2,
		generate_headers/2, parse_body/4, generate_body/3, encode_body/4, decode_body/4,
		method/2, target/2, version/2, status/2, headers/2, header/3, body/2, property/2
	]).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	cover(http_core).
	cover(http_core(_)).
	cover(http_origin_site_helpers).
	cover(http_docroot_paths).
	cover(http_octet_stream_body_codec).
	cover(http_text_body_codec).
	cover(http_json_body_codec).
	cover(http_form_body_codec).

	cleanup :-
		^^clean_file('test_http_response_body.tmp'),
		^^clean_file('test_http_streamed_request.tmp').

	test(http_core_zip_response_round_trip, deterministic) :-
		Body = content('application/zip', binary([80, 75, 0, 255])),
		response(http(1, 1), status(200, 'OK'), [], Body, [], Response),
		generate_response(bytes(Wire), Response),
		parse_response(bytes(Wire), Parsed),
		body(Parsed, ParsedBody),
		assertion(ParsedBody == Body).

	test(http_core_sdp_request_round_trip, deterministic) :-
		Body = content('application/sdp', text('v=0\r\ns=call\r\n')),
		request(post, origin('/realtime/calls'), http(1, 1), [], Body, [], Request),
		generate_request(bytes(Wire), Request),
		parse_request(bytes(Wire), Parsed),
		body(Parsed, ParsedBody),
		assertion(ParsedBody == Body).

	test(http_core_http_1_0_request_transfer_encoding_header, error(consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])))) :-
		request(put, origin('/'), http(1, 0), [transfer_encoding-[chunked]], empty, [], _).

	test(http_core_http_1_0_request_transfer_encoding_property, error(consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])))) :-
		Request = request(put, origin('/'), http(1, 0), [], empty, [transfer_encoding([chunked])]),
		generate_request(bytes(_), Request).

	test(http_core_deferred_response_headers, deterministic(Wire == 'HTTP/1.1 200 OK\r\ncontent-type: text/plain\r\ntransfer-encoding: chunked\r\n\r\n')) :-
		Body = content('text/plain', stream(http_core_test_stream_producer, start)),
		response(http(1, 1), status(200, 'OK'), [], Body, [transfer_encoding([chunked])], Response),
		is_response(Response),
		generate_response_headers(atom(Wire), Response).

	test(http_core_deferred_response_rejects_buffered_generation, error(domain_error(http_buffered_response_body, content('text/plain', stream(http_core_test_stream_producer, start))))) :-
		Body = content('text/plain', stream(http_core_test_stream_producer, start)),
		response(http(1, 1), status(200, 'OK'), [], Body, [transfer_encoding([chunked])], Response),
		generate_response(bytes(_), Response).

	test(http_core_deferred_response_rejects_content_length, error(domain_error(http_header_semantics, content_length(7)))) :-
		Body = content('text/plain', stream(http_core_test_stream_producer, start)),
		response(http(1, 0), status(200, 'OK'), [content_length-7], Body, [], _).

	test(http_core_deferred_response_requires_chunked_http_1_1, error(domain_error(http_response_stream_framing, http(1, 1)))) :-
		Body = content('text/plain', stream(http_core_test_stream_producer, start)),
		response(http(1, 1), status(200, 'OK'), [], Body, [], _).

	test(http_docroot_paths_validate_relative_path_1_01, deterministic) :-
		http_docroot_paths_test_helper::check_relative_path('/assets/app.js').

	test(http_docroot_paths_validate_relative_path_1_02, deterministic) :-
		http_docroot_paths_test_helper::check_relative_path('').

	test(http_docroot_paths_validate_relative_path_1_03, deterministic) :-
		http_docroot_paths_test_helper::check_relative_path('../etc/passwd').

	test(http_docroot_paths_validate_relative_path_1_04, error(domain_error(http_docroot_relative_path, 'assets\\app.js'))) :-
		http_docroot_paths_test_helper::check_relative_path('assets\\app.js').

	test(http_docroot_paths_validate_relative_path_1_05, deterministic) :-
		http_docroot_paths_test_helper::check_relative_path('./index.html').

	test(http_docroot_paths_validate_document_root_1_01, deterministic) :-
		os::working_directory(Directory),
		http_docroot_paths_test_helper::check_document_root(Directory).

	test(http_docroot_paths_validate_document_root_1_02, error(domain_error(http_docroot_document_root, '.'))) :-
		http_docroot_paths_test_helper::check_document_root('.').

	test(http_docroot_paths_validate_document_root_1_03, error(domain_error(http_docroot_document_root, ''))) :-
		http_docroot_paths_test_helper::check_document_root('').

	test(http_origin_site_helpers_absolute_url_context_2_01, deterministic(Context == http_url_context(https, 'api.example.com', 443, '/'))) :-
		http_origin_site_test_helper::check_absolute_url_context('https://api.example.com', Context).

	test(http_origin_site_helpers_absolute_url_context_2_02, deterministic(Context == http_url_context(http, 'api.example.com', 8080, '/v1/users'))) :-
		http_origin_site_test_helper::check_absolute_url_context('http://api.example.com:8080/v1/users', Context).

	test(http_origin_site_helpers_origin_endpoint_2_01, deterministic(Endpoint == http_endpoint(https, '2001:db8::1', 444))) :-
		http_origin_site_test_helper::check_origin_endpoint('https://[2001:db8::1]:444', Endpoint).

	test(http_origin_site_helpers_request_endpoint_2_01, deterministic(Endpoint == http_endpoint(https, 'api.example.com', 443))) :-
		url(atom)::parse('https://api.example.com/users', Components),
		request(get, absolute(Components), http(1, 1), [], empty, [], Request),
		http_origin_site_test_helper::check_request_endpoint(Request, Endpoint).

	test(http_origin_site_helpers_same_site_2_01, deterministic) :-
		Left = http_endpoint(https, 'api.example.com', 443),
		Right = http_endpoint(https, 'cdn.example.com', 8443),
		http_origin_site_test_helper::check_same_site(Left, Right).

	test(http_origin_site_helpers_same_site_2_02, deterministic) :-
		Left = http_endpoint(https, 'api.example.com', 443),
		Right = http_endpoint(http, 'api.example.com', 80),
		\+ http_origin_site_test_helper::check_same_site(Left, Right).

	test(http_origin_site_helpers_same_site_2_03, deterministic) :-
		Left = http_endpoint(https, 'service.co.uk', 443),
		Right = http_endpoint(https, 'admin.co.uk', 443),
		\+ http_origin_site_test_helper::check_same_site(Left, Right).

	test(http_origin_site_helpers_same_site_2_04, deterministic) :-
		Left = http_endpoint(https, 'app.service.co.uk', 443),
		Right = http_endpoint(https, 'cdn.service.co.uk', 8443),
		http_origin_site_test_helper::check_same_site(Left, Right).

	test(http_origin_site_helpers_same_site_2_05, deterministic) :-
		Left = http_endpoint(https, 'alice.github.io', 443),
		Right = http_endpoint(https, 'bob.github.io', 443),
		\+ http_origin_site_test_helper::check_same_site(Left, Right).

	test(http_origin_site_helpers_same_site_2_06, deterministic) :-
		Left = http_endpoint(https, 'foo.city.kawasaki.jp', 443),
		Right = http_endpoint(https, 'bar.city.kawasaki.jp', 8443),
		http_origin_site_test_helper::check_same_site(Left, Right).

	test(http_origin_site_helpers_same_site_2_07, deterministic) :-
		Left = http_endpoint(https, 'foo.kawasaki.jp', 443),
		Right = http_endpoint(https, 'bar.kawasaki.jp', 443),
		\+ http_origin_site_test_helper::check_same_site(Left, Right).

	test(http_request_7_01, deterministic(Request == request(get, origin('/users'), http(1, 1), [host-'example.com'], empty, []))) :-
		request(get, origin('/users'), http(1, 1), [host-'example.com'], empty, [], Request).

	test(http_request_7_02, deterministic) :-
		url(atom)::parse('https://api.example.com/v1/users', Components),
		request(get, absolute(Components), http(1, 1), [host-'api.example.com'], empty, [scheme(https)], _).

	test(http_request_7_03, error(domain_error(http_method, fetch))) :-
		request(fetch, origin('/users'), http(1, 1), [], empty, [], _).

	test(http_request_7_04, error(domain_error(http_header_name, 'Content-Type'))) :-
		request(get, origin('/users'), http(1, 1), ['Content-Type'-'application/json'], empty, [], _).

	test(http_request_7_05, deterministic) :-
		request(
			post,
			origin('/upload'),
			http(1, 1),
			[content_type-'multipart/form-data; boundary=abc'],
			content('multipart/form-data', multipart([
				part([content_type-'text/plain'], content('text/plain', text('hello')), [decoded_body(true)])
			])),
			[],
			_
		).

	test(http_request_7_06, deterministic(Request == request(get, origin('/users'), http(1, 1), ['foo!bar'-'baz'], empty, []))) :-
		request(get, origin('/users'), http(1, 1), ['foo!bar'-'baz'], empty, [], Request).

	test(http_request_7_12, deterministic) :-
		% a parsed multipart/form-data part omitting the optional per-part "Content-Type"
		% header (as sent by some browsers) must not be rejected when the request is
		% re-validated to attach additional properties (as done by the "http_router"
		% library when annotating a matched route)
		Body = '--abc\r\ncontent-disposition: form-data; name="field"\r\n\r\nhello\r\n--abc--\r\n',
		atom_codes(Body, BodyCodes),
		length(BodyCodes, Length),
		atomic_list_concat([
			'POST /upload HTTP/1.1\r\nhost: example.com\r\ncontent-type: multipart/form-data; boundary=abc\r\ncontent-length: ',
			Length,
			'\r\n\r\n',
			Body
		], Message),
		parse_request(atom(Message), request(Method, Target, Version, Headers, ParsedBody, Properties)),
		request(Method, Target, Version, Headers, ParsedBody, [route(upload), path_params([])| Properties], _).

	test(http_request_7_11, deterministic(Request == request(query, origin('/contacts'), http(1, 1), [host-'example.com'], content('application/x-www-form-urlencoded', form([limit-'10'])), []))) :-
		request(query, origin('/contacts'), http(1, 1), [host-'example.com'], content('application/x-www-form-urlencoded', form([limit-'10'])), [], Request).

	test(http_response_6_01, deterministic(Response == response(http(1, 1), status(200, 'OK'), [content_type-'application/json'], content('application/json', json({ok- @true})), [decoded_body(true)]))) :-
		response(http(1, 1), status(200, 'OK'), [content_type-'application/json'], content('application/json', json({ok- @true})), [decoded_body(true)], Response).

	test(http_response_6_02, error(domain_error(http_status, status(99, 'Invalid')))) :-
		response(http(1, 1), status(99, 'Invalid'), [], empty, [], _).

	test(http_is_request_1_01, true) :-
		is_request(request(get, origin('/users'), http(1, 1), [host-'example.com'], empty, [])).

	test(http_is_request_1_02, false) :-
		is_request(request(fetch, origin('/users'), http(1, 1), [], empty, [])).

	test(http_is_response_1_01, true) :-
		is_response(response(http(1, 1), status(204, 'No Content'), [], empty, [])).

	test(http_accessor_2_01, deterministic((Method == put, Target == origin('/users/42'), Version == http(1, 1), Body == content('application/json', json({name-'Alice'}))))) :-
		Request = request(put, origin('/users/42'), http(1, 1), [host-'example.com'], content('application/json', json({name-'Alice'})), [path_params([id-'42'])]),
		method(Request, Method),
		target(Request, Target),
		version(Request, Version),
		body(Request, Body).

	test(http_accessor_3_01, deterministic(Values == ['a', 'b'])) :-
		Response = response(http(1, 1), status(200, 'OK'), [set_cookie-'a', set_cookie-'b'], empty, []),
		findall(Value, header(Response, set_cookie, Value), Values).

	test(http_property_2_01, deterministic) :-
		Request = request(get, origin('/users/42'), http(1, 1), [], empty, [path_params([id-'42']), custom(trace_id-'abc')]),
		property(Request, path_params([id-'42'])),
		property(Request, custom(trace_id-'abc')).

	test(http_headers_2_01, deterministic((Headers == [host-'example.com'], Status == status(404, 'Not Found')))) :-
		Response = response(http(1, 1), status(404, 'Not Found'), [host-'example.com'], empty, []),
		headers(Response, Headers),
		status(Response, Status).

	test(http_property_2_02, error(domain_error(http_property, scheme(ftp)))) :-
		request(get, origin('/users'), http(1, 1), [], empty, [scheme(ftp)], _).

	test(http_header_cookie_3_01, deterministic) :-
		request(get, origin('/users'), http(1, 1), [cookie-'session=abc'], empty, [], Request),
		header(Request, cookie, 'session=abc').

	test(http_property_2_03, deterministic) :-
		response(http(1, 1), status(200, 'OK'), [], empty, [trailers([etag-'abc']), decoded_body(false)], Response),
		property(Response, trailers([etag-'abc'])),
		property(Response, decoded_body(false)),
		memberchk(decoded_body(false), [decoded_body(false)]).

	test(http_parse_request_line_2_01, deterministic(RequestLine == request_line(get, origin('/users', 'active=true'), http(1, 1)))) :-
		parse_request_line(atom('GET /users?active=true HTTP/1.1\r\n'), RequestLine).

	test(http_parse_request_line_2_02, deterministic(RequestLine == request_line(query, origin('/contacts'), http(1, 1)))) :-
		parse_request_line(atom('QUERY /contacts HTTP/1.1\r\n'), RequestLine).

	test(http_generate_request_line_2_01, deterministic(Line == 'POST example.com:443 HTTP/1.1\r\n')) :-
		generate_request_line(atom(Line), request_line(post, authority('example.com', 443), http(1, 1))).

	test(http_generate_request_line_2_02, deterministic(Line == 'QUERY /contacts HTTP/1.1\r\n')) :-
		generate_request_line(atom(Line), request_line(query, origin('/contacts'), http(1, 1))).

	test(http_parse_status_line_2_01, deterministic(StatusLine == status_line(http(1, 1), status(404, 'Not Found')))) :-
		parse_status_line(atom('HTTP/1.1 404 Not Found\r\n'), StatusLine).

	test(http_generate_status_line_2_01, deterministic(Line == 'HTTP/1.1 201 Created\r\n')) :-
		generate_status_line(atom(Line), status_line(http(1, 1), status(201, 'Created'))).

	test(http_parse_headers_2_01, deterministic(Headers == [
		content_type-media_type('application/json', [charset-'utf-8']),
		content_length-17,
		cookie-[session-'abc'],
		set_cookie-set_cookie('SID', '31d4d96e407aad42', [path-('/'), secure-true]),
		host-host('example.com', 8080)
	])) :-
		parse_headers(
			atom('Content-Type: application/json; charset=utf-8\r\nContent-Length: 17\r\nCookie: session=abc\r\nSet-Cookie: SID=31d4d96e407aad42; Path=/; Secure\r\nHost: example.com:8080\r\n'),
			Headers
		).

	test(http_parse_headers_2_02, deterministic(Headers == [
		upgrade-[websocket],
		connection-[upgrade],
		sec_websocket_key-'dGhlIHNhbXBsZSBub25jZQ==',
		sec_websocket_version-13,
		sec_websocket_protocol-[chat, superchat],
		sec_websocket_accept-'s3pPLMBiTxaQ9kYGzzhZRbK+xOo='
	])) :-
		parse_headers(
			atom('Upgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\nSec-WebSocket-Protocol: chat, superchat\r\nSec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n'),
			Headers
		).

	test(http_parse_headers_2_03, deterministic(Headers == ['foo!bar'-'baz'])) :-
		parse_headers(
			atom('Foo!Bar: baz\r\n'),
			Headers
		).

	test(http_parse_headers_2_04, deterministic(Headers == [accept_query-[media_range('application/jsonpath', []), media_range('application/sql', [charset-'UTF-8'])]])) :-
		parse_headers(
			atom('Accept-Query: "application/jsonpath", application/sql;charset="UTF-8"\r\n'),
			Headers
		).

	test(http_generate_headers_2_01, deterministic(HeaderBlock == 'content-type: application/json; charset=utf-8\r\ncontent-length: 17\r\ncookie: session=abc\r\nset-cookie: SID=31d4d96e407aad42; Path=/; Secure\r\nhost: example.com:8080\r\n')) :-
		generate_headers(
			atom(HeaderBlock),
			[
				content_type-media_type('application/json', [charset-'utf-8']),
				content_length-17,
				cookie-[session-'abc'],
				set_cookie-set_cookie('SID', '31d4d96e407aad42', [path-('/'), secure-true]),
				host-host('example.com', 8080)
			]
		).

	test(http_generate_headers_2_02, deterministic(HeaderBlock == 'upgrade: websocket\r\nconnection: upgrade\r\nsec-websocket-key: dGhlIHNhbXBsZSBub25jZQ==\r\nsec-websocket-version: 13\r\nsec-websocket-protocol: chat, superchat\r\nsec-websocket-accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n')) :-
		generate_headers(
			atom(HeaderBlock),
			[
				upgrade-[websocket],
				connection-[upgrade],
				sec_websocket_key-'dGhlIHNhbXBsZSBub25jZQ==',
				sec_websocket_version-13,
				sec_websocket_protocol-[chat, superchat],
				sec_websocket_accept-'s3pPLMBiTxaQ9kYGzzhZRbK+xOo='
			]
		).

	test(http_generate_headers_2_03, deterministic(HeaderBlock == 'foo!bar: baz\r\n')) :-
		generate_headers(
			atom(HeaderBlock),
			['foo!bar'-'baz']
		).

	test(http_generate_headers_2_04, deterministic(HeaderBlock == 'accept-query: application/jsonpath, application/sql;charset="UTF-8"\r\n')) :-
		generate_headers(
			atom(HeaderBlock),
			[accept_query-[media_range('application/jsonpath', []), media_range('application/sql', [charset-'UTF-8'])]]
		).

	test(http_core_public_default_options, deterministic(AtomDefaults-CodeDefaults == []-[])) :-
		http_core::default_options(AtomDefaults),
		http_core(codes)::default_options(CodeDefaults).

	test(http_core_accepts_valid_body_options, deterministic) :-
		http_core::valid_options([
			boundary(abc), boundary([a, b, c]), boundary([0'a, 0'b, 0'c]),
			charset('CsUtF16Le'), wire_bytes(true), wire_bytes(false)
		]).

	test(http_core_rejects_invalid_body_option_values, deterministic) :-
		forall(
			member(Option, [
				_, boundary(_), boundary([a| _]), boundary(''), boundary('a\nb'), boundary(42),
				charset(_), charset('x-logtalk-test-unsupported'), charset(42),
				wire_bytes(_), wire_bytes(on), unknown(value)
			]),
			\+ http_core::valid_option(Option)
		).

	test(http_core_rejects_nonlist_body_options, error(type_error(list, invalid))) :-
		parse_body(atom(hello), 'text/plain', _, invalid).

	test(http_core_rejects_variable_body_option, error(instantiation_error)) :-
		parse_body(atom(hello), 'text/plain', _, [_]).

	test(http_core_rejects_noncompound_body_option, error(type_error(compound, invalid))) :-
		parse_body(atom(hello), 'text/plain', _, [invalid]).

	test(http_core_rejects_nonground_body_option, error(domain_error(option, wire_bytes(_)))) :-
		parse_body(atom(hello), 'text/plain', _, [wire_bytes(_)]).

	test(http_core_rejects_unknown_body_option, error(domain_error(option, unknown(value)))) :-
		generate_body(atom(_), content('text/plain', text(hello)), [unknown(value)]).

	test(http_encode_body_4_01, deterministic(Body == content('application/json', json({name-'Alice'})))) :-
		encode_body('application/json', {name-'Alice'}, Body, []).

	test(http_decode_body_4_01, deterministic(Pairs == [name-'Alice Smith', city-'Porto'])) :-
		decode_body('application/x-www-form-urlencoded', content('application/x-www-form-urlencoded', form([name-'Alice Smith', city-'Porto'])), Pairs, []).

	test(http_parse_body_4_01, deterministic(Body == content('application/json', json({name-'Alice'})))) :-
		parse_body(atom('{"name":"Alice"}'), 'application/json', Body, []).

	test(http_parse_body_4_02, deterministic(Body == content('text/plain', text('hello world')))) :-
		parse_body(atom('hello world'), 'text/plain', Body, []).

	test(http_parse_body_text_chars, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		Bytes = [0xC3, 0xA9],
		atom_codes(Atom, [0xE9]),
		atom_chars(Atom, Chars),
		http_core(chars)::parse_body(bytes(Bytes), 'text/plain', CharBody, [charset('utf-8')]),
		CharBody == content('text/plain', text(Chars)),
		http_core::generate_body(bytes(Bytes), CharBody, [charset('utf-8')]).

	test(http_parse_body_text_codes, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		Bytes = [0xF0, 0x9F, 0x98, 0x80],
		http_core(codes)::parse_body(bytes(Bytes), 'text/plain', Body, [charset('utf-8')]),
		Body == content('text/plain', text([0x1F600])),
		http_core(codes)::generate_body(bytes(Bytes), Body, [charset('utf-8')]).

	test(http_generate_body_text_requires_byte_encoding, error(representation_error(byte)), [condition(current_logtalk_flag(unicode, full))]) :-
		http_core(codes)::generate_body(bytes(_), content('text/plain', text([0x1F600])), []).

	test(http_parse_request_form_representation, deterministic) :-
		http_core(codes)::parse_request(
			atom('POST /submit?name=Alice HTTP/1.1\r\nHost: example.org\r\nContent-Type: application/x-www-form-urlencoded\r\nContent-Length: 8\r\n\r\nname=%2B'),
			Request
		),
		body(Request, Body),
		Body == content('application/x-www-form-urlencoded', form([name-[0'+]])),
		property(Request, query_pairs([name-'Alice'])).

	test(http_form_ascii_empty_roundtrip, deterministic) :-
		MediaType = 'application/x-www-form-urlencoded',
		Body = content(MediaType, form([empty-[], sign-[0'+]])),
		http_core(codes)::generate_body(atom(Wire), Body, []),
		Wire == 'empty=&sign=%2B',
		http_core(codes)::parse_body(atom(Wire), MediaType, Parsed, []),
		Parsed == Body.

	test(http_form_supplementary_code_point, deterministic(Bytes == [0'q, 0'=, 0'%, 0'F, 0'0, 0'%, 0'9, 0'F, 0'%, 0'9, 0'1, 0'%, 0'B, 0'E]), [condition(current_logtalk_flag(unicode, full))]) :-
		Body = content('application/x-www-form-urlencoded', form([q-[0x1F47E]])),
		http_core::generate_body(bytes(Bytes), Body, []).

	test(http_form_utf8_roundtrip, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
		MediaType = 'application/x-www-form-urlencoded',
		atom_codes(Name, [0xE9]),
		Body = content(MediaType, form([Name-[0xE9, 0x20AC, 0x1F600, 0' , 0'&], empty-[]])),
		http_core(codes)::generate_body(atom(Wire), Body, []),
		Wire == '%C3%A9=%C3%A9%E2%82%AC%F0%9F%98%80+%26&empty=',
		http_core(codes)::parse_body(atom(Wire), MediaType, Parsed, []),
		Parsed == Body,
		Request = request(post, origin('/submit', 'name=%C3%A9'), http(1, 1), [host-host('example.org')], Body, []),
		http_core(codes)::generate_request(bytes(RequestBytes), Request),
		http_core(codes)::parse_request(bytes(RequestBytes), ParsedRequest),
		body(ParsedRequest, ParsedBody),
		ParsedBody == Body,
		atom_length(Wire, ContentLength),
		property(ParsedRequest, content_length(ContentLength)),
		property(ParsedRequest, query_pairs([name-Name])).

	test(http_form_latin_1_roundtrip, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		MediaType = 'application/x-www-form-urlencoded',
		Body = content(MediaType, form([word-[0xE9]])),
		Options = [charset('iso-8859-1')],
		http_core(codes)::generate_body(atom(Wire), Body, Options),
		Wire == 'word=%E9',
		http_core(codes)::parse_body(atom(Wire), MediaType, Parsed, Options),
		Parsed == Body,
		http_core(codes)::parse_body(atom(Wire), MediaType, LegacyBody, []),
		LegacyBody == Body.

	test(http_form_resolves_charset_alias, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		MediaType = 'application/x-www-form-urlencoded',
		Options = [charset('LaTiN1')],
		Body = content(MediaType, form([word-[0xE9]])),
		http_core(codes)::generate_body(atom(Wire), Body, Options),
		Wire == 'word=%E9',
		http_core(codes)::parse_body(atom('word=%C3%A9'), MediaType, Parsed, Options),
		Parsed == content(MediaType, form([word-[0xC3, 0xA9]])).

	test(http_generate_request_form_rejects_unsupported_charset, error(domain_error(option, charset('x-logtalk-test-unsupported')))) :-
		MediaType = 'application/x-www-form-urlencoded',
		Headers = [host-host('example.org'), content_type-media_type(MediaType, [charset-'x-logtalk-test-unsupported'])],
		Request = request(post, origin('/form'), http(1, 1), Headers, content(MediaType, form([word-[0'A]])), []),
		http_core(codes)::generate_request(bytes(_), Request).

	test(http_parse_body_form_rejects_unsupported_charset, error(domain_error(option, charset('x-logtalk-test-unsupported')))) :-
		http_core(codes)::parse_body(atom('word=A'), 'application/x-www-form-urlencoded', _, [charset('x-logtalk-test-unsupported')]).

	test(http_parse_body_form_reports_malformed_charset_bytes, error(syntax_error(http_form_text)), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		http_core(codes)::parse_body(atom('word=%E9'), 'application/x-www-form-urlencoded', _, [charset('UTF-8')]).

	test(http_parse_request_form_reports_invalid_escape, error(syntax_error(http_form_text))) :-
		parse_request(
			atom('POST /form HTTP/1.1\r\nhost: example.org\r\ncontent-type: application/x-www-form-urlencoded\r\ncontent-length: 8\r\n\r\nword=%ZZ'),
			_
		).

	test(http_parse_body_form_rejects_trailing_percent_in_name, error(syntax_error(http_form_text))) :-
		http_core(codes)::parse_body(atom('word%=A'), 'application/x-www-form-urlencoded', _, []).

	test(http_parse_body_form_rejects_truncated_escape_in_value, error(syntax_error(http_form_text))) :-
		http_core(codes)::parse_body(atom('word=%A'), 'application/x-www-form-urlencoded', _, []).

	test(http_parse_body_form_accepts_escaped_percent, deterministic(Body == content('application/x-www-form-urlencoded', form([word-[0'%]])))) :-
		http_core(codes)::parse_body(atom('word=%25'), 'application/x-www-form-urlencoded', Body, []).

	test(http_parse_request_query_preserves_trailing_percent_escape, deterministic) :-
		parse_request(atom('GET /?word=%A HTTP/1.1\r\nhost: example.org\r\n\r\n'), Request),
		property(Request, query_pairs([word-'%A'])).

	test(http_body_resolves_charset_alias, deterministic) :-
		Options = [charset('CsUtF16Le')],
		http_core(codes)::generate_body(bytes(Bytes), content('text/plain', text([0'A])), Options),
		Bytes == [0'A, 0],
		http_core(codes)::parse_body(bytes(Bytes), 'text/plain', Parsed, Options),
		Parsed == content('text/plain', text([0'A])).

	test(http_parse_body_rdf_xml, deterministic(Body == content('application/rdf+xml', text('<rdf/>')))) :-
		parse_body(atom('<rdf/>'), 'application/rdf+xml', Body, []).

	test(http_parse_body_n_triples, deterministic(Body == content('application/n-triples', text('<s> <p> <o> .')))) :-
		parse_body(atom('<s> <p> <o> .'), 'application/n-triples', Body, []).

	test(http_parse_body_n_quads, deterministic(Body == content('application/n-quads', text('<s> <p> <o> <g> .')))) :-
		parse_body(atom('<s> <p> <o> <g> .'), 'application/n-quads', Body, []).

	test(http_parse_body_trig, deterministic(Body == content('application/trig', text('<g> {}')))) :-
		parse_body(atom('<g> {}'), 'application/trig', Body, []).

	test(http_parse_body_4_03, deterministic) :-
		parse_body(
			atom('--abc\r\ncontent-type: text/plain\r\n\r\nhello\r\n--abc--\r\n'),
			'multipart/form-data',
			Body,
			[boundary(abc)]
		),
		Body = content('multipart/form-data', multipart([Part])),
		Part = part(Headers, content('text/plain', text(hello)), Properties),
		memberchk(content_type-media_type('text/plain', []), Headers),
		memberchk(content_type('text/plain', []), Properties),
		\+ member(content_length(_), Properties),
		memberchk(decoded_body(true), Properties).

	test(http_parse_body_4_04, deterministic(UnitCodes == [176,67])) :-
		parse_body(
			bytes([123, 34, 117, 34, 58, 34, 194, 176, 67, 34, 125]),
			'application/json',
			content('application/json', json({u-Unit})),
			[]
		),
		atom_codes(Unit, UnitCodes).

	test(http_generate_body_3_01, deterministic(BodyAtom == '{"name":"Alice"}')) :-
		generate_body(atom(BodyAtom), content('application/json', json({name-'Alice'})), []).

	test(http_generate_body_3_02, deterministic(BodyAtom == 'name=Alice+Smith&city=Porto')) :-
		generate_body(atom(BodyAtom), content('application/x-www-form-urlencoded', form([name-'Alice Smith', city-'Porto'])), []).

	test(http_generate_body_3_03, deterministic(BodyAtom == '--abc\r\ncontent-type: text/plain\r\n\r\nhello\r\n--abc--\r\n')) :-
		generate_body(
			atom(BodyAtom),
			content('multipart/form-data', multipart([
				part([], content('text/plain', text(hello)), [])
			])),
			[boundary(abc)]
		).

	test(http_parse_request_2_01, deterministic) :-
		parse_request(
			atom('POST /users?active=true HTTP/1.1\r\nhost: example.com\r\ncontent-type: application/json\r\ncontent-length: 16\r\ncookie: session=abc\r\n\r\n{"name":"Alice"}'),
			Request
		),
		method(Request, post),
		target(Request, origin('/users', 'active=true')),
		headers(Request, Headers),
		memberchk(host-host('example.com'), Headers),
		memberchk(content_type-media_type('application/json', []), Headers),
		body(Request, content('application/json', json({name-'Alice'}))),
		property(Request, host('example.com')),
		property(Request, query_pairs([active-'true'])),
		property(Request, path_segments([users])),
		property(Request, cookies([session-'abc'])),
		property(Request, decoded_body(true)).

	test(http_parse_request_2_02, deterministic) :-
		parse_request(
			atom('POST /wiki HTTP/1.1\r\nhost: example.com\r\ntransfer-encoding: chunked\r\ncontent-type: text/plain\r\n\r\n4\r\nWiki\r\n5\r\npedia\r\n0\r\netag: abc\r\n\r\n'),
			Request
		),
		method(Request, post),
		target(Request, origin('/wiki')),
		body(Request, content('text/plain', text('Wikipedia'))),
		property(Request, transfer_encoding([chunked])),
		property(Request, trailers([etag-'abc'])).

	test(http_parse_request_2_03, deterministic) :-
		atom_codes('POST /cities HTTP/1.1\r\nhost: example.com\r\ncontent-type: application/json\r\ncontent-length: 17\r\n\r\n', HeaderBytes),
		unicode_escaped_json_body_bytes(BodyBytes),
		append(HeaderBytes, BodyBytes, Message),
		parse_request(bytes(Message), Request),
		body(Request, content('application/json', json({city-City}))),
		atom_codes(City, [225]),
		property(Request, content_length(17)),
		property(Request, decoded_body(true)).

	test(http_parse_request_2_04, deterministic) :-
		parse_request(
			atom('QUERY /contacts HTTP/1.1\r\nhost: example.com\r\ncontent-type: application/x-www-form-urlencoded\r\ncontent-length: 8\r\n\r\nlimit=10'),
			Request
		),
		method(Request, query),
		target(Request, origin('/contacts')),
		body(Request, content('application/x-www-form-urlencoded', form([limit-'10']))),
		property(Request, host('example.com')),
		property(Request, content_type('application/x-www-form-urlencoded', [])),
		property(Request, content_length(8)),
		property(Request, decoded_body(true)).

	test(http_generate_request_2_01, deterministic(Message == 'POST /users HTTP/1.1\r\ncontent-length: 16\r\ncontent-type: application/json\r\nhost: example.com\r\n\r\n{"name":"Alice"}')) :-
		Request = request(post, origin('/users'), http(1, 1), [host-host('example.com')], content('application/json', json({name-'Alice'})), []),
		generate_request(atom(Message), Request).

	test(http_generate_request_recomputes_form_content_length, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		http_core(codes)::parse_request(
			atom('POST /form HTTP/1.1\r\nhost: example.org\r\ncontent-type: application/x-www-form-urlencoded\r\ncontent-length: 8\r\n\r\nword=%E9'),
			Request
		),
		http_core(codes)::generate_request(bytes(Bytes), Request),
		http_core(codes)::parse_request(bytes(Bytes), Regenerated),
		property(Regenerated, content_length(11)),
		body(Regenerated, Body),
		Body == content('application/x-www-form-urlencoded', form([word-[0xE9]])).

	test(http_generate_request_2_02, deterministic) :-
		Request = request(
			post,
			origin('/upload'),
			http(1, 1),
			[host-host('example.com')],
			content('multipart/form-data', multipart([
				part([], content('text/plain', text(hello)), [])
			])),
			[content_type('multipart/form-data', [boundary-abc])]
		),
		generate_request(atom(Message), Request),
		parse_request(atom(Message), ParsedRequest),
		body(ParsedRequest, content('multipart/form-data', multipart([Part]))),
		Part = part(PartHeaders, content('text/plain', text(hello)), _),
		memberchk(content_type-media_type('text/plain', []), PartHeaders),
		property(ParsedRequest, content_type('multipart/form-data', [boundary-abc])).

	test(http_generate_request_2_03, deterministic) :-
		Request = request(
			get,
			origin('/socket'),
			http(1, 1),
			[],
			empty,
			[
				connection([upgrade]),
				upgrade([websocket]),
				websocket_key('dGhlIHNhbXBsZSBub25jZQ=='),
				websocket_version(13),
				websocket_protocol([chat, superchat])
			]
		),
		generate_request(atom(Message), Request),
		parse_request(atom(Message), ParsedRequest),
		header(ParsedRequest, upgrade, [websocket]),
		header(ParsedRequest, sec_websocket_key, 'dGhlIHNhbXBsZSBub25jZQ=='),
		header(ParsedRequest, sec_websocket_version, 13),
		property(ParsedRequest, connection([upgrade])),
		property(ParsedRequest, upgrade([websocket])),
		property(ParsedRequest, websocket_key('dGhlIHNhbXBsZSBub25jZQ==')),
		property(ParsedRequest, websocket_version(13)),
		property(ParsedRequest, websocket_protocol([chat, superchat])).

	test(http_parse_response_2_01, deterministic) :-
		parse_response(
			atom('HTTP/1.1 201 Created\r\ncontent-type: text/plain\r\ncontent-length: 7\r\nset-cookie: SID=abc; Path=/; HttpOnly\r\n\r\ncreated'),
			Response
		),
		status(Response, status(201, 'Created')),
		body(Response, content('text/plain', text(created))),
		property(Response, set_cookies([set_cookie('SID', 'abc', [path-('/'), http_only-true])])),
		property(Response, decoded_body(true)).

	test(http_parse_response_rdf_xml, deterministic) :-
		parse_response(
			atom('HTTP/1.1 200 OK\r\ncontent-type: application/rdf+xml\r\ncontent-length: 4\r\n\r\n<x/>'),
			Response
		),
		body(Response, content('application/rdf+xml', text('<x/>'))),
		property(Response, decoded_body(true)).

	test(http_parse_response_trig, deterministic) :-
		parse_response(
			atom('HTTP/1.1 200 OK\r\ncontent-type: application/trig\r\ncontent-length: 6\r\n\r\n<g> {}'),
			Response
		),
		body(Response, content('application/trig', text('<g> {}'))),
		property(Response, decoded_body(true)).

	test(http_parse_response_n_quads, deterministic) :-
		parse_response(
			atom('HTTP/1.1 200 OK\r\ncontent-type: application/n-quads\r\ncontent-length: 3\r\n\r\n# x'),
			Response
		),
		body(Response, content('application/n-quads', text('# x'))),
		property(Response, decoded_body(true)).

	test(http_parse_response_2_02, deterministic) :-
		parse_response(
			atom('HTTP/1.1 426 Upgrade Required\r\nsec-websocket-version: 13\r\nsec-websocket-version: 8, 7\r\ncontent-length: 0\r\n\r\n'),
			Response
		),
		status(Response, status(426, 'Upgrade Required')),
		header(Response, sec_websocket_version, 13),
		header(Response, sec_websocket_version, [8, 7]),
		property(Response, websocket_version([13, 8, 7])).

	test(http_parse_response_2_03, deterministic) :-
		atom_codes('HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: 17\r\n\r\n', HeaderBytes),
		unicode_escaped_json_body_bytes(BodyBytes),
		append(HeaderBytes, BodyBytes, Message),
		parse_response(bytes(Message), Response),
		body(Response, content('application/json', json({city-City}))),
		atom_codes(City, [225]),
		property(Response, content_length(17)),
		property(Response, decoded_body(true)).

	test(http_parse_response_2_04, deterministic) :-
		atom_codes('HTTP/1.1 200 OK\r\ncontent-type: text/plain; charset=utf-8\r\ncontent-length: 2\r\n\r\n', HeaderBytes),
		utf_8_text_body_bytes(BodyBytes),
		append(HeaderBytes, BodyBytes, Message),
		parse_response(bytes(Message), Response),
		body(Response, content('text/plain', text(Text))),
		atom_codes(Text, [225]),
		property(Response, content_length(2)),
		property(Response, decoded_body(true)),
		is_response(Response).

	test(http_generate_response_headers_2_01, deterministic(Message == 'HTTP/1.1 206 Partial Content\r\ncontent-length: 3\r\ncontent-type: application/octet-stream\r\n\r\n')) :-
		write_file_atom('test_http_response_body.tmp', 'abcde'),
		^^file_path('test_http_response_body.tmp', File),
		Response = response(http(1, 1), status(206, 'Partial Content'), [], content('application/octet-stream', file(File, 1, 3)), []),
		generate_response_headers(atom(Message), Response).

	test(http_generate_response_recomputes_content_length, deterministic) :-
		parse_response(
			atom('HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: 6\r\n\r\n[1, 2]'),
			Response
		),
		generate_response_headers(atom(Headers), Response),
		Headers == 'HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: 5\r\n\r\n',
		generate_response(atom(Message), Response),
		atom_concat(Headers, '[1,2]', Message).

	test(http_generate_response_adds_serialized_content_length, deterministic(Message == 'HTTP/1.1 200 OK\r\ncontent-length: 5\r\ncontent-type: application/json\r\n\r\n[1,2]')) :-
		parse_response(
			atom('HTTP/1.1 200 OK\r\ncontent-type: application/json\r\n\r\n[1, 2]'),
			Response
		),
		generate_response(atom(Message), Response).

	test(http_generate_response_2_01, deterministic(Message == 'HTTP/1.1 201 Created\r\ncontent-length: 7\r\ncontent-type: text/plain\r\nset-cookie: SID=abc; Path=/; HttpOnly\r\n\r\ncreated')) :-
		Response = response(http(1, 1), status(201, 'Created'), [], content('text/plain', text(created)), [set_cookies([set_cookie('SID', 'abc', [path-('/'), http_only-true])])]),
		generate_response(atom(Message), Response).

	test(http_generate_response_2_02, deterministic(Message == 'HTTP/1.1 200 OK\r\ncontent-type: text/plain\r\ntransfer-encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\netag: abc\r\n\r\n')) :-
		Response = response(
			http(1, 1),
			status(200, 'OK'),
			[],
			content('text/plain', text(hello)),
			[transfer_encoding([chunked]), trailers([etag-'abc'])]
		),
		generate_response(atom(Message), Response).

	test(http_generate_response_2_03, deterministic) :-
		Response = response(
			http(1, 1),
			status(101, 'Switching Protocols'),
			[],
			empty,
			[
				connection([upgrade]),
				upgrade([websocket]),
				websocket_accept('s3pPLMBiTxaQ9kYGzzhZRbK+xOo='),
				websocket_protocol([chat])
			]
		),
		generate_response(atom(Message), Response),
		parse_response(atom(Message), ParsedResponse),
		header(ParsedResponse, upgrade, [websocket]),
		header(ParsedResponse, sec_websocket_accept, 's3pPLMBiTxaQ9kYGzzhZRbK+xOo='),
		property(ParsedResponse, connection([upgrade])),
		property(ParsedResponse, upgrade([websocket])),
		property(ParsedResponse, websocket_accept('s3pPLMBiTxaQ9kYGzzhZRbK+xOo=')),
		property(ParsedResponse, websocket_protocol([chat])).

	test(http_generate_informational_response_without_content_length, deterministic) :-
		response(http(1, 1), status(103, 'Early Hints'), [], empty, [], Response),
		generate_response(atom('HTTP/1.1 103 Early Hints\r\n\r\n'), Response).

	test(http_generate_204_without_content_length, deterministic(Message == 'HTTP/1.1 204 No Content\r\n\r\n')) :-
		response(http(1, 1), status(204, 'No Content'), [content_length-0], empty, [], Response),
		generate_response(atom(Message), Response),
		generate_response_headers(atom(Message), Response).

	test(http_generate_304_without_representation_length, deterministic(Message == 'HTTP/1.1 304 Not Modified\r\n\r\n')) :-
		response(http(1, 1), status(304, 'Not Modified'), [], empty, [], Response),
		generate_response(atom(Message), Response),
		generate_response_headers(atom(Message), Response).

	test(http_generate_304_preserves_representation_length, deterministic(Message == 'HTTP/1.1 304 Not Modified\r\ncontent-length: 123\r\n\r\n')) :-
		response(http(1, 1), status(304, 'Not Modified'), [content_length-123], empty, [], Response),
		generate_response(atom(Message), Response),
		generate_response_headers(atom(Message), Response),
		parse_response(atom(Message), Parsed),
		is_response(Parsed),
		header(Parsed, content_length, 123),
		body(Parsed, empty).

	test(http_generate_response_2_04, deterministic) :-
		Response = response(
			http(1, 1),
			status(426, 'Upgrade Required'),
			[],
			content('text/plain', text('Upgrade Required')),
			[websocket_version(13)]
		),
		generate_response(atom(Message), Response),
		parse_response(atom(Message), ParsedResponse),
		header(ParsedResponse, sec_websocket_version, 13),
		property(ParsedResponse, websocket_version(13)).

	test(http_generate_response_2_05, deterministic) :-
		Response = response(
			http(1, 1),
			status(426, 'Upgrade Required'),
			[],
			content('text/plain', text('Upgrade Required')),
			[websocket_version([13, 8, 7])]
		),
		generate_response(atom(Message), Response),
		parse_response(atom(Message), ParsedResponse),
		header(ParsedResponse, sec_websocket_version, [13, 8, 7]),
		property(ParsedResponse, websocket_version([13, 8, 7])).

	test(http_generate_response_2_06, deterministic(Message == 'HTTP/1.1 206 Partial Content\r\ncontent-length: 3\r\ncontent-type: application/octet-stream\r\n\r\nbcd')) :-
		write_file_atom('test_http_response_body.tmp', 'abcde'),
		^^file_path('test_http_response_body.tmp', File),
		Response = response(http(1, 1), status(206, 'Partial Content'), [], content('application/octet-stream', file(File, 1, 3)), []),
		generate_response(atom(Message), Response).

	test(http_generate_response_2_07, deterministic) :-
		Response = response(
			http(1, 1),
			status(200, 'OK'),
			[],
			empty,
			[accept_query([media_range('application/jsonpath', []), media_range('application/sql', [charset-'UTF-8'])])]
		),
		generate_response(atom(Message), Response),
		parse_response(atom(Message), ParsedResponse),
		header(ParsedResponse, accept_query, [media_range('application/jsonpath', []), media_range('application/sql', [charset-'UTF-8'])]),
		property(ParsedResponse, accept_query([media_range('application/jsonpath', []), media_range('application/sql', [charset-'UTF-8'])])).

	test(http_response_6_03, error(domain_error(http_header_value(accept_query), [media_range('*/json', [])]))) :-
		response(http(1, 1), status(200, 'OK'), [accept_query-[media_range('*/json', [])]], empty, [], _).

	test(http_request_7_07, error(domain_error(http_header_semantics, content_length(5)))) :-
		request(get, origin('/users'), http(1, 1), [content_length-5], empty, [], _).

	test(http_request_7_08, error(domain_error(http_property_semantics, scheme(http)))) :-
		url(atom)::parse('https://api.example.com/users', Components),
		request(get, absolute(Components), http(1, 1), [host-'api.example.com'], empty, [scheme(http)], _).

	test(http_request_7_09, error(domain_error(http_header_value(sec_websocket_key), invalid))) :-
		request(get, origin('/socket'), http(1, 1), [sec_websocket_key-invalid], empty, [], _).

	test(http_request_7_10, error(domain_error(http_property, websocket_protocol([chat, chat])))) :-
		request(get, origin('/socket'), http(1, 1), [], empty, [websocket_protocol([chat, chat])], _).

	test(http_generate_file_backed_multipart_request, deterministic) :-
		write_file_atom('test_http_response_body.tmp', 'abcde'),
		^^file_path('test_http_response_body.tmp', Source),
		^^file_path('test_http_streamed_request.tmp', Destination),
		Body = content('multipart/form-data', multipart([
			part([], content('text/plain', text(purpose)), []),
			part([], content('application/octet-stream', file(Source, 1, 3)), [])
		])),
		Properties = [content_type('multipart/form-data', [boundary-test])],
		generate_body(bytes(Entity), Body, [boundary(test)]),
		length(Entity, Length),
		forall(
			member(Headers, [[content_length-Length], [transfer_encoding-[chunked]]]),
			(	Request = request(post, origin('/upload'), http(1, 1), Headers, Body, Properties),
				generate_request(bytes(Expected), Request),
				open(Destination, write, Output, [type(binary)]),
				generate_request(stream(Output), Request),
				close(Output),
				reader::file_to_bytes(Destination, Actual),
				assertion(Actual == Expected)
			)
		).

	test(http_generate_file_backed_request_checks_range_before_writing, deterministic) :-
		write_file_atom('test_http_response_body.tmp', 'abcde'),
		^^file_path('test_http_response_body.tmp', Source),
		^^file_path('test_http_streamed_request.tmp', Destination),
		File = file(Source, 1, 5),
		Request = request(post, origin('/upload'), http(1, 1), [], content('application/octet-stream', File), []),
		open(Destination, write, Output, [type(binary)]),
		catch(generate_request(stream(Output), Request), error(domain_error(http_body_file_range, File), _), Rejected = true),
		close(Output),
		os::file_size(Destination, Size),
		assertion(Rejected == true),
		assertion(Size == 0).

	% auxiliary predicates

	write_file_atom(Name, Atom) :-
		atom_codes(Atom, Bytes),
		^^file_path(Name, File),
		open(File, write, Output, [type(binary)]),
		write_bytes(Bytes, Output),
		close(Output).

	write_bytes([], _Output).
	write_bytes([Byte| Bytes], Output) :-
		put_byte(Output, Byte),
		write_bytes(Bytes, Output).

	unicode_escaped_json_body_bytes([123, 34, 99, 105, 116, 121, 34, 58, 34, 92, 117, 48, 48, 101, 49, 34, 125]).

	utf_8_text_body_bytes([195, 161]).

:- end_object.
