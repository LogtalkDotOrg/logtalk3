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
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Backend-independent unit tests for the "http_sse" library.'
	]).

	cover(http_sse).
	cover(http_sse(_)).

	:- uses(lgtunit, [
		assertion/1
	]).

	cleanup :-
		(	stream_property(Input, alias(sse_deferred_source)) ->
			close(Input)
		;	true
		),
		^^clean_file('test_http_sse_wire.tmp'),
		^^clean_file('test_http_sse_request.tmp').

	test(http_sse_public_default_options, deterministic(Defaults == [
		transport(default), max_field_length(none), last_event_id(none), retry(none),
		flush(on), reconnect(on), max_reconnect_attempts(infinite)
	])) :-
		http_sse::default_options(Defaults).

	test(http_sse_write_option_uses_first_occurrence, deterministic(Flush == off)) :-
		http_sse(atom) << parse_write_options(Flush, [flush(off), flush(on)]).

	test(http_sse_public_valid_options, deterministic) :-
		http_sse(codes)::check_options([transport(default), max_field_length(32), flush(on), query([name-value])]).

	test(http_sse_open_rejects_partial_option_list, error(instantiation_error)) :-
		http_sse::open('http://127.0.0.1/events', _, [transport(default)| _]).

	test(http_sse_open_rejects_noncompound_option, error(type_error(compound, retry))) :-
		http_sse::open('http://127.0.0.1/events', _, [retry]).

	test(http_sse_open_rejects_nonground_option, error(domain_error(option, max_field_length(_)))) :-
		http_sse::open('http://127.0.0.1/events', _, [max_field_length(_)]).

	test(http_sse_accept_rejects_invalid_forwarded_option, error(domain_error(option, headers(invalid)))) :-
		http_sse::accept(unused_listener, _, _, [headers(invalid)]).

	test(http_sse_send_rejects_inapplicable_option, error(domain_error(option, retry(0)))) :-
		http_sse::send(_, comment(heartbeat), [retry(0)]).

	test(http_sse_write_event_3_01, deterministic(Atom == 'id: id1\nevent: greeting\ndata: line1\ndata: line2\n\n')) :-
		write_sse_record_atom(event(greeting, 'line1\nline2', id1), Atom).

	test(http_sse_write_event_with_mixed_line_endings, deterministic(Atom == 'data: A\ndata: B\ndata: C\ndata: D\ndata: \n\n')) :-
		write_sse_record_atom(data('A\rB\r\nC\nD\r'), Atom).

	test(http_sse_write_comment_3_01, deterministic(Atom == ': heartbeat\n\n')) :-
		write_sse_record_atom(comment(heartbeat), Atom).

	test(http_sse_write_comment_with_lone_cr, deterministic(Atom == ': A\n: B\n\n')) :-
		write_sse_record_atom(comment('A\rB'), Atom).

	test(http_sse_write_comment_text_representations, deterministic) :-
		atom_codes(': A\n: B\n\n', ExpectedBytes),
		http_sse(chars) << encode_outbound_event(comment(['A', '\r', 'B']), _, CharBytes),
		http_sse(codes) << encode_outbound_event(comment([0'A, 0'\r, 0'B]), _, CodeBytes),
		CharBytes == ExpectedBytes,
		CodeBytes == ExpectedBytes.

	test(http_sse_write_comment_rejects_wrong_representation, error(domain_error(http_sse_event, comment(heartbeat)))) :-
		http_sse(codes) << encode_outbound_event(comment(heartbeat), _, _).

	test(http_sse_write_retry_3_01, deterministic(Atom == 'retry: 4000\n\n')) :-
		write_sse_record_atom(retry(4000), Atom).

	test(http_sse_read_record_7_01, deterministic((Event == event(update, 'hello\nworld', id42), LastEventId == id42, Retry == 1500))) :-
		read_sse_record_atom('retry: 1500\nid: id42\nevent: update\ndata: hello\ndata: world\n\n', none, none, none, LastEventId, Retry, Event).

	test(http_sse_read_record_7_02, deterministic((Event == end_of_file, LastEventId == last, Retry == 2000))) :-
		read_sse_record_atom('', last, 2000, none, LastEventId, Retry, Event).

	test(http_sse_read_record_7_03, error(domain_error(http_sse_field_length, 4))) :-
		read_sse_record_atom('data: hello\n\n', none, none, 4, _LastEventId, _Retry, _Event).

	test(http_sse_initial_bom_does_not_count_toward_field_limit, deterministic) :-
		Bytes = [239,187,191,0'd,0'a,0't,0'a,0':,32,0'x,10,10],
		http_sse(atom) << read_sse_record(none, 7, read_state(none, none, false, first(bytes(Bytes))), _, Event),
		assertion(Event == event(message, x, none)).

	test(http_sse_initial_bom_does_not_extend_field_limit, error(domain_error(http_sse_field_length, 7))) :-
		Bytes = [239,187,191,0'd,0'a,0't,0'a,0':,32,0'x,0'y,10,10],
		http_sse(atom) << read_sse_record(none, 7, read_state(none, none, false, first(bytes(Bytes))), _, _).

	test(http_sse_non_bom_prefix_replays_all_bytes, deterministic) :-
		Bytes = [239,187,190,10],
		http_sse(atom) << read_sse_raw_line(none, 3, false, _, first(bytes(Bytes)), Cursor, Line, End),
		assertion(Line == [239,187,190]),
		assertion(Cursor == bytes([])),
		assertion(End == false).

	test(http_sse_read_record_rejects_malformed_utf8_comment, error(syntax_error(http_sse_utf8)), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		atom_codes(Record, [0':, 32, 0xE9, 0'\n, 0'\n]),
		read_sse_record_atom(Record, none, none, none, _LastEventId, _Retry, _Event).

	test(http_sse_data_representations, deterministic, [cleanup(close(sse_wire_input))]) :-
		DataCodes = [0'A, 0'\n, 0'\n, 0'B, 0'\n],
		atom_codes(Atom, DataCodes),
		atom_chars(Atom, DataChars),
		http_sse(chars) << encode_outbound_event(event(update, DataChars, id42), _, Bytes),
		atom_codes(Wire, Bytes),
		write_file_atom(Wire),
		^^file_path('test_http_sse_wire.tmp', File),
		open(File, read, Input, [type(binary), alias(sse_wire_input)]),
		http_sse(codes) << read_sse_record(Input, none, read_state(none, none, false, close_delimited), read_state(LastEventId, _, _, close_delimited), Event),
		Event == event(update, DataCodes, id42),
		LastEventId == id42.

	test(http_sse_rejects_surrogate_data, error(domain_error(http_sse_event, event(update, [0xD800], id1))), [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		http_sse(codes) << encode_outbound_event(event(update, [0xD800], id1), _, _).

	test(http_sse_read_records_with_mixed_line_endings, deterministic, [cleanup(close(sse_wire_input))]) :-
		write_file_atom('id: id1\rdata: A\rdata: B\r\rdata: C\r\n\r\ndata: D\n\n'),
		^^file_path('test_http_sse_wire.tmp', File),
		open(File, read, Input, [type(binary), alias(sse_wire_input)]),
		http_sse(atom) << read_sse_record(Input, none, read_state(none, none, false, close_delimited), State1, Event1),
		http_sse(atom) << read_sse_record(Input, none, State1, State2, Event2),
		http_sse(atom) << read_sse_record(Input, none, State2, _, Event3),
		State1 == read_state(id1, none, true, close_delimited),
		State2 == read_state(id1, none, true, close_delimited),
		Event1 == event(message, 'A\nB', id1),
		Event2 == event(message, 'C', id1),
		Event3 == event(message, 'D', id1).

	test(http_sse_closes_on_malformed_headers, deterministic, [cleanup(close_test_streams)]) :-
		Wire = 'HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nbad header\r\n\r\n',
		test_transport(Wire, Transport),
		catch(
			(	http_sse::open('http://localhost/events', _, [transport(Transport)]) -> Outcome = opened ; Outcome = failed ),
			Error, Outcome = Error
		),
		assertion(\+ stream_property(_, alias(sse_test_input))),
		assertion(\+ stream_property(_, alias(sse_test_output))),
		assertion(Outcome = error(domain_error(http_response_stream, malformed_headers(_)), _)).

	test(http_sse_closes_on_malformed_trailers, deterministic, [cleanup(close_test_streams)]) :-
		Wire = 'HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nbad trailer\r\n\r\n',
		test_transport(Wire, Transport),
		http_sse::open('http://localhost/events', SSE, [transport(Transport)]),
		catch(
			(	http_sse::receive(SSE, _) -> Outcome = received ; Outcome = failed ),
			Error, Outcome = Error
		),
		assertion(\+ stream_property(_, alias(sse_test_input))),
		assertion(\+ stream_property(_, alias(sse_test_output))),
		assertion(Outcome = error(domain_error(http_response_stream, malformed_headers(_)), _)).

	test(http_sse_deferred_body_closes_latest_state, deterministic) :-
		write_deferred_response([data(test_record)], Outcome),
		assertion(Outcome == ok),
		assertion(\+ stream_property(_, alias(sse_deferred_source))).

	test(http_sse_deferred_body_closes_after_encoding_error, deterministic) :-
		write_deferred_response([invalid_record], Outcome),
		assertion(Outcome = error(domain_error(http_sse_event, invalid_record), _)),
		assertion(\+ stream_property(_, alias(sse_deferred_source))).

	test_transport(Wire, sse_test_transport(ResponseFile, RequestFile)) :-
		write_file_atom(Wire),
		^^file_path('test_http_sse_wire.tmp', ResponseFile),
		^^file_path('test_http_sse_request.tmp', RequestFile).

	close_test_streams :-
		catch(close(sse_test_input), _, true),
		catch(close(sse_test_output), _, true).

	write_deferred_response(Records, Outcome) :-
		^^file_path('tests.lgt', Source),
		^^file_path('test_http_sse_wire.tmp', File),
		http_sse::response_body(sse_deferred_test_handler, start(Source, Records), Body),
		http_core::response(http(1, 1), status(200, 'OK'), [], Body, [transfer_encoding([chunked])], Response),
		open(File, write, Output, [type(binary)]),
		catch((http_server_core::write_response(Output, Response), Outcome = ok), Error, Outcome = Error),
		close(Output).

	write_sse_record_atom(Message, Atom) :-
		http_sse(atom) << encode_outbound_event(Message, _, Bytes),
		atom_codes(Atom, Bytes).

	read_sse_record_atom(Atom, LastEventId0, Retry0, MaxFieldLength, LastEventId, Retry, Event) :-
		write_file_atom(Atom),
		^^file_path('test_http_sse_wire.tmp', File),
		open(File, read, Input, [type(binary)]),
		catch(
			http_sse(atom) << read_sse_record(Input, MaxFieldLength, read_state(LastEventId0, Retry0, false, close_delimited), read_state(LastEventId, Retry, _, close_delimited), Event),
			Error,
			( close(Input), throw(Error) )
		),
		close(Input).

	write_file_atom(Atom) :-
		atom_codes(Atom, Bytes),
		^^file_path('test_http_sse_wire.tmp', File),
		open(File, write, Output, [type(binary)]),
		write_bytes(Bytes, Output),
		close(Output).

	write_bytes([], _Output).
	write_bytes([Byte| Bytes], Output) :-
		put_byte(Output, Byte),
		write_bytes(Bytes, Output).

:- end_object.


:- object(tests(_HTTPTransport_),
	extends(lgtunit)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Unit tests for the "http_sse" library.'
	]).

	:- uses(http_core, [
		header/3, property/2, status/2
	]).

	:- uses(_HTTPTransport_, [
		close_listener/1, open_listener/4
	]).

	:- uses(user, [
		atomic_list_concat/2, setup_call_cleanup/3
	]).

	condition :-
		current_object(_HTTPTransport_),
		current_logtalk_flag(threads, supported).

	cover(http_sse).

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.

		test(http_sse_direct_data_2_01, deterministic) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_direct_exchange(Listener, ServerSession), Tag),
			catch(
				client_direct_exchange(Port, ClientSession),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_direct_exchange(Listener, _ServerSession), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_direct_exchange(Listener, ServerSession), Tag),
			catch(close_listener(Listener), _, true),
			ServerSession = session(ServerResponse),
			status(ServerResponse, status(200, 'OK')),
			header(ServerResponse, content_type, media_type('text/event-stream', _)),
			ClientSession = session(ClientResponse, Event1, Event2, Event3, Retry),
			status(ClientResponse, status(200, 'OK')),
			header(ClientResponse, content_type, media_type('text/event-stream', _)),
			Event1 == event(greeting, hello, id1),
			Event2 == event(message, 'line1\nline2', id1),
			Event3 == event(message, bye, id1),
			Retry == 4000.

		test(http_sse_rejects_surrogate_without_partial_event, deterministic, [condition(current_logtalk_flag(unicode, full))]) :-
			setup_call_cleanup(
				open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(server_rejects_invalid_event(Listener), Tag),
					sse_url(Port, URL),
					setup_call_cleanup(
						http_sse(codes)::open(URL, SSE, [transport(_HTTPTransport_)]),
						http_sse(codes)::receive(SSE, Event),
						catch(http_sse(codes)::close(SSE), _, true)
					),
					threaded_exit(server_rejects_invalid_event(Listener), Tag)
				),
				catch(close_listener(Listener), _, true)
			),
			Event == event(message, [0x1F600], none).

		test(http_sse_send_comment_uses_selected_representation, deterministic) :-
			setup_call_cleanup(
				open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(server_comment_and_data(Listener), Tag),
					sse_url(Port, URL),
					setup_call_cleanup(
						http_sse(codes)::open(URL, SSE, [transport(_HTTPTransport_)]),
						http_sse(codes)::receive(SSE, Event),
						catch(http_sse(codes)::close(SSE), _, true)
					),
					threaded_exit(server_comment_and_data(Listener), Tag)
				),
				catch(close_listener(Listener), _, true)
			),
			Event == event(message, [0'B], none).

		test(http_sse_receive_closes_handle_on_malformed_utf8, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
			Bytes = [0'd, 0'a, 0't, 0'a, 0':, 32, 0xE9, 0'\n, 0'\n],
			setup_call_cleanup(
				open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(server_raw_event_stream(Listener, Bytes), Tag),
					sse_url(Port, URL),
					setup_call_cleanup(
						http_sse(codes)::open(URL, SSE, [transport(_HTTPTransport_)]),
						(	catch(http_sse(codes)::receive(SSE, _), error(syntax_error(http_sse_utf8), _), Rejected = true),
							catch(http_sse(codes)::property(SSE, role(_)), error(existence_error(http_sse_handle, SSE), _), Closed = true)
						),
						catch(http_sse(codes)::close(SSE), _, true)
					),
					threaded_exit(server_raw_event_stream(Listener, Bytes), Tag)
				),
				catch(close_listener(Listener), _, true)
			),
			Rejected == true,
			Closed == true.

		test(http_sse_receives_cr_and_crlf_across_events, deterministic) :-
			setup_call_cleanup(
				open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(server_mixed_line_endings(Listener), Tag),
					sse_url(Port, URL),
					setup_call_cleanup(
						http_sse::open(URL, SSE, [transport(_HTTPTransport_)]),
						(	http_sse::receive(SSE, First),
							http_sse::receive(SSE, Second)
						),
						catch(http_sse::close(SSE), _, true)
					),
					threaded_exit(server_mixed_line_endings(Listener), Tag)
				),
				catch(close_listener(Listener), _, true)
			),
			First == event(message, 'A\nB', first),
			Second == event(message, 'C', first).

		test(http_sse_accept_retry_4_01, deterministic) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_accept_retry(Listener, RetryAfterAccept), Tag),
			catch(
				client_accept_retry(Port, Event, Retry),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_accept_retry(Listener, _RetryAfterAccept), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_accept_retry(Listener, RetryAfterAccept), Tag),
			catch(close_listener(Listener), _, true),
			RetryAfterAccept == 2500,
			Event == event(message, hello, none),
			Retry == 2500.

		% peer-close detection (`receive/2` returning `end_of_file`) relies on the
		% transport promptly propagating a closed connection as a read-side end of
		% file condition. This holds for `http_socket_transport` and is exercised
		% here regardless of the parameter under test; see the NOTES.md "Current
		% scope" section for the corresponding `http_process_transport` caveat.
		test(http_sse_receive_end_of_file_2_01, deterministic) :-
			http_socket_transport::open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_immediate_close(Listener), Tag),
			catch(
				client_expect_end_of_file(Port, Event),
				Error,
				(	catch(http_socket_transport::close_listener(Listener), _, true),
					catch(threaded_exit(server_immediate_close(Listener), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_immediate_close(Listener), Tag),
			catch(http_socket_transport::close_listener(Listener), _, true),
			Event == end_of_file.

		test(http_sse_direct_json_2_01, deterministic(ReplyJSON == JSON)) :-
			JSON = {message-hello, count-1},
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_json_exchange(Listener, JSON), Tag),
			catch(
				client_json_exchange(Port, ReplyJSON),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_json_exchange(Listener, JSON), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_json_exchange(Listener, JSON), Tag),
			catch(close_listener(Listener), _, true).

		test(http_sse_direct_term_2_01, deterministic(ReplyTerm == point(1, 2))) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_term_exchange(Listener), Tag),
			catch(
				client_term_exchange(Port, point(1, 2), ReplyTerm),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_term_exchange(Listener), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_term_exchange(Listener), Tag),
			catch(close_listener(Listener), _, true).

		test(http_sse_serve_once_6_01, deterministic) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_serve_once_exchange(Listener, ServerState), Tag),
			catch(
				client_collect_events(Port, 2, ClientEvents),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_serve_once_exchange(Listener, _ServerState), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_serve_once_exchange(Listener, ServerState), Tag),
			catch(close_listener(Listener), _, true),
			ServerState == done,
			ClientEvents == [event(greeting, hello, none), event(message, bye, none)].

		test(http_sse_open_session_5_01, deterministic) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_for_open_session(Listener), Tag),
			catch(
				client_open_session_exchange(Port, ClientResponse, ClientState),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_for_open_session(Listener), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_for_open_session(Listener), Tag),
			catch(close_listener(Listener), _, true),
			status(ClientResponse, status(200, 'OK')),
			header(ClientResponse, content_type, media_type('text/event-stream', _)),
			ClientState == closed(id1),
			sse_open_session_handler::last_event(event(message, hello, id1)).

		% auxiliary predicates

		server_mixed_line_endings(Listener) :-
			atom_codes('id: first\rdata: A\rdata: B\r\rdata: C\r\n\r\n', Bytes),
			server_raw_event_stream(Listener, Bytes).

		server_raw_event_stream(Listener, Bytes) :-
			setup_call_cleanup(
				http_sse::accept(Listener, SSE, _, [transport(_HTTPTransport_)]),
				(	http_sse::property(SSE, connection(Connection)),
					_HTTPTransport_::connection_streams(Connection, _, Output),
					http_sse(atom) << write_sse_record(Output, Bytes, on)
				),
				catch(http_sse::close(SSE), _, true)
			).

		server_rejects_invalid_event(Listener) :-
			setup_call_cleanup(
				http_sse(codes)::accept(Listener, SSE, _, [transport(_HTTPTransport_)]),
				(	Invalid = event(update, [0xD800], unwanted),
					catch(http_sse(codes)::send(SSE, Invalid), error(domain_error(http_sse_event, Invalid), _), Rejected = true),
					Rejected == true,
					http_sse(codes)::send_data(SSE, [0x1F600])
				),
				catch(http_sse(codes)::close(SSE), _, true)
			).

		server_comment_and_data(Listener) :-
			setup_call_cleanup(
				http_sse(chars)::accept(Listener, SSE, _, [transport(_HTTPTransport_)]),
				(	http_sse(chars)::send_comment(SSE, ['A']),
					http_sse(chars)::send_data(SSE, ['B'])
				),
				catch(http_sse(chars)::close(SSE), _, true)
			).

		server_direct_exchange(Listener, session(Response)) :-
			http_sse::accept(Listener, SSE, _ClientInfo, [transport(_HTTPTransport_)]),
			http_sse::property(SSE, response(Response)),
			http_sse::send(SSE, event(greeting, hello, id1)),
			http_sse::send_data(SSE, 'line1\nline2'),
			http_sse::send_comment(SSE, heartbeat),
			http_sse::send_retry(SSE, 4000),
			http_sse::close(SSE, data(bye)).

		client_direct_exchange(Port, session(Response, Event1, Event2, Event3, Retry)) :-
			sse_url(Port, URL),
			http_sse::open(URL, SSE, [transport(_HTTPTransport_)]),
			http_sse::property(SSE, response(Response)),
			http_sse::receive(SSE, Event1),
			http_sse::receive(SSE, Event2),
			http_sse::receive(SSE, Event3),
			http_sse::property(SSE, retry(Retry)).

		server_accept_retry(Listener, RetryAfterAccept) :-
			http_sse::accept(Listener, SSE, _ClientInfo, [transport(_HTTPTransport_), retry(2500)]),
			http_sse::property(SSE, retry(RetryAfterAccept)),
			http_sse::send_data(SSE, hello),
			http_sse::close(SSE).

		client_accept_retry(Port, Event, Retry) :-
			sse_url(Port, URL),
			http_sse::open(URL, SSE, [transport(_HTTPTransport_)]),
			http_sse::receive(SSE, Event),
			http_sse::property(SSE, retry(Retry)).

		server_immediate_close(Listener) :-
			http_sse::accept(Listener, SSE, _ClientInfo, [transport(http_socket_transport)]),
			http_sse::close(SSE).

		client_expect_end_of_file(Port, Event) :-
			sse_url(Port, URL),
			http_sse::open(URL, SSE, [transport(http_socket_transport)]),
			http_sse::receive(SSE, Event).

		server_json_exchange(Listener, JSON) :-
			http_sse::accept(Listener, SSE, _ClientInfo, [transport(_HTTPTransport_)]),
			http_sse::send_json(SSE, JSON),
			http_sse::close(SSE).

		client_json_exchange(Port, ReplyJSON) :-
			sse_url(Port, URL),
			http_sse::open(URL, SSE, [transport(_HTTPTransport_)]),
			http_sse::receive_json(SSE, ReplyJSON).

		server_term_exchange(Listener) :-
			http_sse::accept(Listener, SSE, _ClientInfo, [transport(_HTTPTransport_)]),
			http_sse::send_term(SSE, point(1, 2)),
			http_sse::close(SSE).

		client_term_exchange(Port, _Term, ReplyTerm) :-
			sse_url(Port, URL),
			http_sse::open(URL, SSE, [transport(_HTTPTransport_)]),
			http_sse::receive_term(SSE, ReplyTerm).

		server_serve_once_exchange(Listener, ServerState) :-
			http_sse::serve_once(Listener, sse_serve_once_handler, _Response, ServerState, _ClientInfo, [transport(_HTTPTransport_)]).

		client_collect_events(Port, Count, Events) :-
			sse_url(Port, URL),
			http_sse::open(URL, SSE, [transport(_HTTPTransport_)]),
			collect_events(SSE, Count, Events).

		collect_events(_SSE, 0, []) :-
			!.
		collect_events(SSE, Count, [Event| Events]) :-
			Count > 0,
			http_sse::receive(SSE, Event),
			Event \== end_of_file,
			Count1 is Count - 1,
			collect_events(SSE, Count1, Events).

		server_for_open_session(Listener) :-
			http_sse::accept(Listener, SSE, _ClientInfo, [transport(_HTTPTransport_)]),
			http_sse::send(SSE, event(none, hello, id1)),
			http_sse::close(SSE).

		client_open_session_exchange(Port, Response, State) :-
			sse_url(Port, URL),
			http_sse::open_session(URL, sse_open_session_handler, Response, State, [transport(_HTTPTransport_), reconnect(off)]).

		sse_url(Port, URL) :-
			atomic_list_concat(['http://127.0.0.1:', Port, '/events'], URL).

	:- endif.

:- end_object.
