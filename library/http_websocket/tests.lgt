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


:- object(tests(_HTTPTransport_),
	extends(lgtunit)).

	:- info([
		version is 1:3:0,
		author is 'Paulo Moura',
		date is 2026-12-16,
		comment is 'Unit tests for the "http_websocket" library.'
	]).

	:- uses(http_core, [
		property/2, status/2
	]).

	:- uses(_HTTPTransport_, [
		close_listener/1, open_listener/4
	]).

	:- uses(http_websocket_messages, [
		message/3 as normalized_message/3
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	:- uses(user, [
		atomic_list_concat/2, setup_call_cleanup/3
	]).

	condition :-
		current_object(_HTTPTransport_).

	cover(http_websocket).
	cover(http_websocket(_)).

	test(http_websocket_send_text_mode, true) :-
		http_websocket(codes)::predicate_property(send_text(_, _), mode(send_text(+compound, +term), one_or_error)).

	test(http_websocket_public_default_options, deterministic(Defaults == [transport(default), auto_pong(on), max_payload_length(none), max_message_length(none)])) :-
		http_websocket::default_options(Defaults).

	test(http_websocket_public_valid_loop_options, deterministic) :-
		http_websocket::valid_option(auto_pong(on)),
		http_websocket::valid_option(keepalive_interval(1)),
		http_websocket::valid_option(idle_timeout(1)).

	test(http_websocket_public_valid_options, deterministic) :-
		http_websocket(codes)::check_options([
			transport(default), initial_messages([message(text, [0'A])]),
			auto_pong(on), keepalive_interval(10), idle_timeout(30),
			fragment_size(10), max_payload_length(32), max_message_length(64),
			key('dGhlIHNhbXBsZSBub25jZQ==')
		]).

	test(http_websocket_open_rejects_variable_option, error(instantiation_error)) :-
		http_websocket::open('ws://127.0.0.1/chat', _, [_]).

	test(http_websocket_open_rejects_nonlist_options, error(type_error(list, invalid))) :-
		http_websocket::open('ws://127.0.0.1/chat', _, invalid).

	test(http_websocket_open_rejects_nonground_option, error(domain_error(option, auto_pong(_)))) :-
		http_websocket::open('ws://127.0.0.1/chat', _, [auto_pong(_)]).

	test(http_websocket_open_rejects_invalid_key, error(domain_error(option, key('!')))) :-
		http_websocket::open('ws://127.0.0.1/chat', _, [key('!')]).

	test(http_websocket_accept_rejects_client_option, error(domain_error(option, query([])))) :-
		http_websocket::accept(unused_listener, _, _, [query([])]).

	test(http_websocket_open_session_rejects_invalid_loop_option, error(domain_error(option, idle_timeout(none)))) :-
		http_websocket::open_session('ws://127.0.0.1/chat', unused_handler, _, _, [idle_timeout(none)]).

	test(http_websocket_open_session_prepares_first_initial_messages, deterministic) :-
		Options = [
			initial_messages([message(text, [65]), message(close, status(1000, []))]),
			transport(default), auto_pong(off), initial_messages([message(text, [66])])
		],
		http_websocket(codes) << parse_transport_options(Transport, Prepared, Forwarded, Options),
		assertion(Transport == default),
		assertion(Prepared == [
			prepared(message(text, [65]), [65], 1),
			prepared(message(close, status(1000)), [3, 232], 2)
		]),
		assertion(Forwarded == [auto_pong(off)]).

	test(http_websocket_open_session_rejects_invalid_initial_messages_before_url, error(domain_error(option, initial_messages([message(text, atom_payload)])))) :-
		http_websocket(codes)::open_session(_, unused_handler, _, _, [initial_messages([message(text, atom_payload)])]).

	test(http_websocket_open_session_checks_duplicate_initial_messages, error(domain_error(option, initial_messages([message(binary, [256])])))) :-
		http_websocket::open_session(_, unused_handler, _, _, [initial_messages([]), initial_messages([message(binary, [256])])]).

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.

		test(http_websocket_direct_text_2_01, deterministic) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_accept_text_exchange(Listener, ServerSession), Tag),
			catch(
				client_direct_text_exchange(Port, ClientSession),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_accept_text_exchange(Listener, _ServerSession), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_accept_text_exchange(Listener, ServerSession), Tag),
			catch(close_listener(Listener), _, true),
			ServerSession = session(ServerResponse, server, chat, message(text, hello), message(close, status(1000, done))),
			ClientSession = session(ClientResponse, client, chat, message(text, hello), message(text, 'Echo: hello')),
			assertion(status(ServerResponse, status(101, 'Switching Protocols'))),
			assertion(property(ServerResponse, websocket_protocol([chat]))),
			assertion(status(ClientResponse, status(101, 'Switching Protocols'))),
			assertion(property(ClientResponse, websocket_protocol([chat]))).

		test(http_websocket_direct_json_2_01, deterministic(ReplyJSON == JSON)) :-
			JSON = {message-hello, count-1},
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_accept_json_exchange(Listener, _ReceivedJSON), Tag),
			catch(
				client_direct_json_exchange(Port, JSON, ReplyJSON),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_accept_json_exchange(Listener, _ServerReceivedJSON), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_accept_json_exchange(Listener, _ReceivedJSON), Tag),
			catch(close_listener(Listener), _, true).

		test(http_websocket_direct_term_2_01, deterministic(ReplyTerm == hello(world, 42))) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_accept_term_exchange(Listener, _ReceivedTerm), Tag),
			catch(
				client_direct_term_exchange(Port, hello(world, 42), ReplyTerm),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_accept_term_exchange(Listener, _ServerReceivedTerm), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_accept_term_exchange(Listener, _ReceivedTerm), Tag),
			catch(close_listener(Listener), _, true).

		test(http_websocket_open_session_5_01, deterministic) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_accept_for_open_session(Listener, ServerSession), Tag),
			catch(
				client_open_session_exchange(Port, ClientResponse, ClientState),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_accept_for_open_session(Listener, _ServerSession), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_accept_for_open_session(Listener, ServerSession), Tag),
			catch(close_listener(Listener), _, true),
			ServerSession = session(ServerResponse, message(text, hello), message(close, status(1000, done))),
			assertion(status(ServerResponse, status(101, 'Switching Protocols'))),
			assertion(property(ServerResponse, websocket_protocol([chat]))),
			assertion(status(ClientResponse, status(101, 'Switching Protocols'))),
			assertion(property(ClientResponse, websocket_protocol([chat]))),
			assertion(ClientState == session_state(idle, closed(status(1000, done), status(1000, done)))).

		test(http_websocket_serve_once_6_01, deterministic) :-
			open_listener('127.0.0.1', Port, Listener, []),
			threaded_once(server_serve_once_exchange(Listener, ServerResponse, ServerState), Tag),
			catch(
				client_direct_text_exchange(Port, ClientSession),
				Error,
				(	catch(close_listener(Listener), _, true),
					catch(threaded_exit(server_serve_once_exchange(Listener, _Response, _State), Tag), _, true),
					throw(Error)
				)
			),
			threaded_exit(server_serve_once_exchange(Listener, ServerResponse, ServerState), Tag),
			catch(close_listener(Listener), _, true),
			ClientSession = session(ClientResponse, client, chat, message(text, hello), message(text, hello)),
			assertion(status(ServerResponse, status(101, 'Switching Protocols'))),
			assertion(property(ServerResponse, websocket_protocol([chat]))),
			assertion(ServerState == session_state(idle, closed(status(1000, done), status(1000, done)))),
			assertion(status(ClientResponse, status(101, 'Switching Protocols'))),
			assertion(property(ClientResponse, websocket_protocol([chat]))).

		test(http_websocket_direct_text_representations, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
			atom_codes(Unicode, [0xE9, 0xA3]),
			atom_chars(Unicode, Chars),
			setup_call_cleanup(
				open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(server_accept_codes(Listener, CloseMessage), Tag),
					client_exchange_chars(Port, Unicode, Chars),
					threaded_exit(server_accept_codes(Listener, CloseMessage), Tag)
				),
				catch(close_listener(Listener), _, true)
			),
			CloseMessage == message(close, status(1000, [0xE9, 0xA3])).

		test(http_websocket_callback_text_representations, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
			atom_codes(Reason, [0xE9]),
			atom_chars(Reason, Chars),
			setup_call_cleanup(
				open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(server_serve_codes(Listener, ServerState, []), Tag),
					websocket_url(Port, URL),
					http_websocket(chars)::open_session(URL, websocket_close_after_echo_handler(Chars, _HTTPTransport_, chars), _, ClientState, [transport(_HTTPTransport_), initial_messages([message(text, Chars)])]),
					threaded_exit(server_serve_codes(Listener, ServerState, []), Tag)
				),
				catch(close_listener(Listener), _, true)
			),
			ServerState == session_state(idle, closed(status(1000, [0xE9]), status(1000, [0xE9]))),
			ClientState == session_state(idle, closed(status(1000, Chars), status(1000, Chars))).

		test(http_websocket_codes_idle_timeout_reason, deterministic) :-
			Options = [idle_timeout(0.1)],
			setup_call_cleanup(
				open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(server_serve_codes(Listener, ServerState, Options), Tag),
					websocket_url(Port, URL),
					setup_call_cleanup(
						http_websocket(chars)::open(URL, WebSocket, [transport(_HTTPTransport_)]),
						http_websocket(chars)::receive(WebSocket, Close),
						catch(http_websocket(chars)::close(WebSocket), _, true)
					),
					threaded_exit(server_serve_codes(Listener, ServerState, Options), Tag)
				),
				catch(close_listener(Listener), _, true)
			),
			atom_chars(idle_timeout, Reason),
			Close == message(close, status(1001, Reason)).

		% auxiliary predicates

		server_accept_codes(Listener, CloseMessage) :-
			http_websocket(codes)::accept(Listener, WebSocket, _, [transport(_HTTPTransport_)]),
			setup_call_cleanup(
				true,
				(	http_websocket(codes)::receive_text(WebSocket, [0xE9, 0xA3]),
					http_websocket(codes)::send_text(WebSocket, [0xE9, 0xA3]),
					http_websocket(codes)::receive_json(WebSocket, JSON),
					http_websocket(codes)::send_json(WebSocket, JSON),
					http_websocket(codes)::receive_term(WebSocket, Term),
					http_websocket(codes)::send_term(WebSocket, Term),
					http_websocket(codes)::receive(WebSocket, CloseMessage)
				),
				catch(http_websocket(codes)::close(WebSocket), _, true)
			).

		client_exchange_chars(Port, Unicode, Chars) :-
			websocket_url(Port, URL),
			setup_call_cleanup(
				http_websocket(chars)::open(URL, WebSocket, [transport(_HTTPTransport_)]),
				(	catch(http_websocket(codes)::property(WebSocket, role(_)), error(domain_error(http_websocket_handle, WebSocket), _), WrongRepresentation = rejected),
					WrongRepresentation == rejected,
					http_websocket(chars)::send(WebSocket, text(Chars), [fragment_size(1)]),
					http_websocket(chars)::receive_text(WebSocket, Echo),
					Echo == Chars,
					JSON = {message-Unicode},
					http_websocket(chars)::send_json(WebSocket, JSON),
					http_websocket(chars)::receive_json(WebSocket, ReplyJSON),
					ReplyJSON == JSON,
					http_websocket(chars)::send_term(WebSocket, text(Unicode)),
					http_websocket(chars)::receive_term(WebSocket, ReplyTerm),
					ReplyTerm == text(Unicode),
					http_websocket(chars)::close(WebSocket, status(1000, Chars))
				),
				catch(http_websocket(chars)::close(WebSocket), _, true)
			).

		server_serve_codes(Listener, State, Options) :-
			http_websocket(codes)::serve_once(Listener, websocket_echo_session_handler, _, State, _, [transport(_HTTPTransport_)| Options]).

		server_accept_text_exchange(Listener, session(Response, Role, Protocol, ReceivedMessage, CloseMessage)) :-
			http_websocket::accept(Listener, WebSocket, _ClientInfo, [transport(_HTTPTransport_), protocol(chat)]),
			http_websocket::property(WebSocket, role(Role)),
			http_websocket::property(WebSocket, response(Response)),
			http_websocket::property(WebSocket, subprotocol(Protocol)),
			http_websocket::receive(WebSocket, ReceivedMessage),
			echo_reply_message(ReceivedMessage, ReplyMessage),
			http_websocket::send(WebSocket, ReplyMessage),
			http_websocket::receive(WebSocket, CloseMessage).

		client_direct_text_exchange(Port, session(Response, Role, Protocol, SentMessage, ReplyMessage)) :-
			websocket_url(Port, URL),
			normalized_message(text, hello, SentMessage),
			http_websocket::open(URL, WebSocket, [transport(_HTTPTransport_), protocols([chat]), max_message_length(1)]),
			http_websocket::property(WebSocket, role(Role)),
			http_websocket::property(WebSocket, response(Response)),
			http_websocket::property(WebSocket, subprotocol(Protocol)),
			catch(http_websocket::send(WebSocket, SentMessage, [fragment_size(0)]), error(domain_error(option, fragment_size(0)), _), RejectedSend = true),
			RejectedSend == true,
			catch(http_websocket::receive(WebSocket, _, [max_payload_length(-1)]), error(domain_error(option, max_payload_length(-1)), _), RejectedReceive = true),
			RejectedReceive == true,
			http_websocket::send(WebSocket, SentMessage),
			http_websocket::receive(WebSocket, ReplyMessage, [max_message_length(11)]),
			http_websocket::property(WebSocket, state(session_state(idle))),
			http_websocket::close(WebSocket, status(1000, done)).

		server_accept_json_exchange(Listener, ReceivedJSON) :-
			http_websocket::accept(Listener, WebSocket, _ClientInfo, [transport(_HTTPTransport_)]),
			http_websocket::receive_json(WebSocket, ReceivedJSON),
			http_websocket::send_json(WebSocket, ReceivedJSON),
			http_websocket::receive(WebSocket, _CloseMessage).

		client_direct_json_exchange(Port, JSON, ReplyJSON) :-
			websocket_url(Port, URL),
			http_websocket::open(URL, WebSocket, [transport(_HTTPTransport_)]),
			http_websocket::send_json(WebSocket, JSON),
			http_websocket::receive_json(WebSocket, ReplyJSON),
			http_websocket::close(WebSocket, status(1000, done)).

		server_accept_term_exchange(Listener, ReceivedTerm) :-
			http_websocket::accept(Listener, WebSocket, _ClientInfo, [transport(_HTTPTransport_)]),
			http_websocket::receive_term(WebSocket, ReceivedTerm),
			http_websocket::send_term(WebSocket, ReceivedTerm),
			http_websocket::receive(WebSocket, _CloseMessage).

		client_direct_term_exchange(Port, Term, ReplyTerm) :-
			websocket_url(Port, URL),
			http_websocket::open(URL, WebSocket, [transport(_HTTPTransport_)]),
			http_websocket::send_term(WebSocket, Term),
			http_websocket::receive_term(WebSocket, ReplyTerm),
			http_websocket::close(WebSocket, status(1000, done)).

		server_accept_for_open_session(Listener, session(Response, ReceivedMessage, CloseMessage)) :-
			http_websocket::accept(Listener, WebSocket, _ClientInfo, [transport(_HTTPTransport_), protocol(chat)]),
			http_websocket::property(WebSocket, response(Response)),
			http_websocket::receive(WebSocket, ReceivedMessage),
			echo_reply_message(ReceivedMessage, ReplyMessage),
			http_websocket::send(WebSocket, ReplyMessage),
			http_websocket::receive(WebSocket, CloseMessage).

		client_open_session_exchange(Port, Response, State) :-
			websocket_url(Port, URL),
			http_websocket::open_session(URL, websocket_close_after_echo_handler(done, _HTTPTransport_, atom), Response, State, [transport(_HTTPTransport_), protocols([chat]), initial_messages([message(text, hello)]), max_message_length(11)]).

		server_serve_once_exchange(Listener, Response, State) :-
			http_websocket::serve_once(Listener, websocket_echo_session_handler, Response, State, _ClientInfo, [transport(_HTTPTransport_), protocol(chat)]).

		websocket_url(Port, URL) :-
			atomic_list_concat(['ws://127.0.0.1:', Port, '/echo'], URL).

		echo_reply_message(message(text, Text), ReplyMessage) :-
			atom_concat('Echo: ', Text, ReplyText),
			normalized_message(text, ReplyText, ReplyMessage).

	:- endif.

:- end_object.
