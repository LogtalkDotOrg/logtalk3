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


:- object(http_websocket(_Representation_),
	extends((protected::http_websocket_client_service(default, _Representation_), protected::http_websocket_session(server, _Representation_))),
	imports(options)).

	:- info([
		version is 1:2:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'High-level WebSocket predicates for opening and closing connections, exchanging messages, and running common client and server session loops.',
		parameters is [
			'Representation' - 'Selects atoms (``atom``), lists of characters (``chars``), or lists of character codes (``codes``) for text payloads and close reasons.'
		]
	]).

	:- public(open/2).
	:- mode(open(+atom, -compound), one_or_error).
	:- info(open/2, [
		comment is 'Opens a client WebSocket connection to the given ``ws://`` or ``wss://`` URL and returns an opaque handle managed by this object.',
		argnames is ['URL', 'WebSocket'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is not a supported absolute WebSocket URL' - domain_error(http_client_websocket_url, 'URL'),
			'``URL`` uses an unsupported WebSocket scheme' - domain_error(http_client_websocket_scheme, 'Scheme')
		]
	]).

	:- public(open/3).
	:- mode(open(+atom, -compound, +list), one_or_error).
	:- info(open/3, [
		comment is 'Opens a client WebSocket connection to the given URL, returning an opaque handle. Client handshake options are forwarded to ``http_client::open_websocket/4``. The direct API also accepts ``auto_pong(on|off)``, ``max_payload_length(Bytes|none)``, and ``max_message_length(Bytes|none)`` options.',
		argnames is ['URL', 'WebSocket', 'Options'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is not a supported absolute WebSocket URL' - domain_error(http_client_websocket_url, 'URL'),
			'``URL`` uses an unsupported WebSocket scheme' - domain_error(http_client_websocket_scheme, 'Scheme'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'The WebSocket server response is not a valid opening handshake response' - domain_error(http_client_websocket_response, 'Response'),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(accept/3).
	:- mode(accept(+compound, -compound, -compound), one_or_error).
	:- info(accept/3, [
		comment is 'Accepts one incoming WebSocket connection on the given listener using the default opening-handshake policy and returns an opaque server-side handle together with the accepted client information.',
		argnames is ['Listener', 'WebSocket', 'ClientInfo'],
		exceptions is [
			'The WebSocket opening request does not exist' - existence_error(http_socket_transport_websocket_request, 'Request'),
			'The WebSocket opening response is invalid' - domain_error(http_socket_transport_websocket_response, 'Response')
		]
	]).

	:- public(accept/4).
	:- mode(accept(+compound, -compound, -compound, +list), one_or_error).
	:- info(accept/4, [
		comment is 'Accepts one incoming WebSocket connection on the given listener and returns an opaque server-side handle. Server opening-handshake options are forwarded to ``http_server_core::accept_websocket/3``. The direct API also accepts ``auto_pong(on|off)``, ``max_payload_length(Bytes|none)``, and ``max_message_length(Bytes|none)`` options.',
		argnames is ['Listener', 'WebSocket', 'ClientInfo', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'The WebSocket opening request does not exist' - existence_error(http_socket_transport_websocket_request, 'Request'),
			'The WebSocket opening response is invalid' - domain_error(http_socket_transport_websocket_response, 'Response')
		]
	]).

	:- public(send/2).
	:- mode(send(+compound, +term), one_or_error).
	:- info(send/2, [
		comment is 'Writes one outbound WebSocket message using the opaque handle. Accepts normalized ``message(Type, Payload)`` terms and the convenience wrappers ``text(Text)``, ``binary(Bytes)``, ``ping(Bytes)``, ``pong(Bytes)``, ``close(Payload)``, ``json(JSON)``, and ``term(Term)``.',
		argnames is ['WebSocket', 'Message'],
		exceptions is [
			'``WebSocket`` is a variable' - instantiation_error,
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``WebSocket`` refers to a closed opaque WebSocket handle' - existence_error(http_websocket_handle, 'WebSocket'),
			'``Message`` is not a valid outbound WebSocket message' - domain_error(http_websocket_message, 'Message')
		]
	]).

	:- public(send/3).
	:- mode(send(+compound, +term, +list), one_or_error).
	:- info(send/3, [
		comment is 'Writes one outbound WebSocket message using the opaque handle and the given write options, forwarding those options to the underlying session ``write_message/5`` predicate.',
		argnames is ['WebSocket', 'Message', 'Options'],
		exceptions is [
			'``WebSocket`` is a variable' - instantiation_error,
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``Message`` is not a valid outbound WebSocket message' - domain_error(http_websocket_message, 'Message'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option')
		]
	]).

	:- public(receive/2).
	:- mode(receive(+compound, -term), one_or_error).
	:- info(receive/2, [
		comment is 'Reads the next normalized WebSocket message using the opaque handle. Returns ``end_of_file`` when the peer closes the transport before another message is available.',
		argnames is ['WebSocket', 'Message'],
		exceptions is [
			'``WebSocket`` is a variable' - instantiation_error,
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``WebSocket`` refers to a closed opaque WebSocket handle' - existence_error(http_websocket_handle, 'WebSocket'),
			'The inbound WebSocket session sequence is invalid' - domain_error(http_websocket_session_sequence, 'Frame')
		]
	]).

	:- public(receive/3).
	:- mode(receive(+compound, -term, +list), one_or_error).
	:- info(receive/3, [
		comment is 'Reads the next normalized WebSocket message using the opaque handle and the given read options. The direct API accepts per-call ``auto_pong(on|off)``, ``max_payload_length(Bytes|none)``, and ``max_message_length(Bytes|none)`` overrides.',
		argnames is ['WebSocket', 'Message', 'Options'],
		exceptions is [
			'``WebSocket`` is a variable' - instantiation_error,
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'The inbound WebSocket session sequence is invalid' - domain_error(http_websocket_session_sequence, 'Frame')
		]
	]).

	:- public(close/1).
	:- mode(close(+compound), one_or_error).
	:- info(close/1, [
		comment is 'Best-effort graceful close of the WebSocket handle using the normal close payload ``empty``.',
		argnames is ['WebSocket'],
		exceptions is [
			'``WebSocket`` is a variable' - instantiation_error,
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``WebSocket`` refers to a closed opaque WebSocket handle' - existence_error(http_websocket_handle, 'WebSocket')
		]
	]).

	:- public(close/2).
	:- mode(close(+compound, +term), one_or_error).
	:- info(close/2, [
		comment is 'Best-effort graceful close of the WebSocket handle using the given close payload, which must be valid for a normalized ``message(close, Payload)`` term.',
		argnames is ['WebSocket', 'Payload'],
		exceptions is [
			'``WebSocket`` is a variable' - instantiation_error,
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``Payload`` is not a valid close payload' - domain_error(http_websocket_close_payload, 'Payload')
		]
	]).

	:- public(property/2).
	:- mode(property(+compound, +compound), zero_or_one).
	:- mode(property(+compound, -compound), zero_or_more).
	:- info(property/2, [
		comment is 'Enumerates properties of an open opaque WebSocket handle. Supported properties are ``role(Role)``, ``transport(Transport)``, ``response(Response)``, ``connection(Connection)``, ``state(State)``, ``client_info(ClientInfo)``, and ``subprotocol(Protocol)``.',
		argnames is ['WebSocket', 'Property']
	]).

	:- public(send_text/2).
	:- mode(send_text(+compound, +term), one_or_error).
	:- info(send_text/2, [
		comment is 'Convenience wrapper for sending one text message in the selected representation.',
		argnames is ['WebSocket', 'Text'],
		exceptions is [
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``Text`` is not a valid text payload' - domain_error(http_websocket_message_text, 'Text')
		]
	]).

	:- public(receive_text/2).
	:- mode(receive_text(+compound, -term), one_or_error).
	:- info(receive_text/2, [
		comment is 'Reads the next message and returns its text payload when the message type is ``text``. Returns ``end_of_file`` unchanged.',
		argnames is ['WebSocket', 'Text'],
		exceptions is [
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'The received message is not a text message' - domain_error(http_websocket_text_message, 'Message')
		]
	]).

	:- public(send_binary/2).
	:- mode(send_binary(+compound, +list(byte)), one_or_error).
	:- info(send_binary/2, [
		comment is 'Convenience wrapper for sending one binary message.',
		argnames is ['WebSocket', 'Bytes'],
		exceptions is [
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``Bytes`` is not a valid binary payload' - domain_error(http_websocket_message, 'Message')
		]
	]).

	:- public(receive_binary/2).
	:- mode(receive_binary(+compound, -term), one_or_error).
	:- info(receive_binary/2, [
		comment is 'Reads the next message and returns its binary payload when the message type is ``binary``. Returns ``end_of_file`` unchanged.',
		argnames is ['WebSocket', 'Bytes'],
		exceptions is [
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'The received message is not a binary message' - domain_error(http_websocket_binary_message, 'Message')
		]
	]).

	:- public(send_json/2).
	:- mode(send_json(+compound, +nonvar), one_or_error).
	:- info(send_json/2, [
		comment is 'Serializes a JSON term as UTF-8 text and sends it as one text message. Uses curly terms for parsed JSON objects, dashes for parsed JSON pairs, and atoms for parsed JSON strings.',
		argnames is ['WebSocket', 'JSON'],
		exceptions is [
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``JSON`` cannot be serialized as a text WebSocket message' - domain_error(json_sink, 'JSON')
		]
	]).

	:- public(receive_json/2).
	:- mode(receive_json(+compound, -term), one_or_error).
	:- info(receive_json/2, [
		comment is 'Reads the next text message and decodes its payload as JSON. Returns ``end_of_file`` unchanged. Uses curly terms for parsed JSON objects, dashes for parsed JSON pairs, and atoms for parsed JSON strings.',
		argnames is ['WebSocket', 'JSON'],
		exceptions is [
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'The received text payload is not valid JSON' - domain_error(http_websocket_json_text, 'Text')
		]
	]).

	:- public(send_term/2).
	:- mode(send_term(+compound, +term), one_or_error).
	:- info(send_term/2, [
		comment is 'Serializes a Prolog term using canonical write options and sends it as one text message.',
		argnames is ['WebSocket', 'Term'],
		exceptions is [
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'``Term`` cannot be serialized as a text WebSocket message' - domain_error(http_websocket_term_text, 'Text')
		]
	]).

	:- public(receive_term/2).
	:- mode(receive_term(+compound, -term), one_or_error).
	:- info(receive_term/2, [
		comment is 'Reads the next text message and parses its payload as one Prolog term. Returns ``end_of_file`` unchanged.',
		argnames is ['WebSocket', 'Term'],
		exceptions is [
			'``WebSocket`` is not an open opaque WebSocket handle' - domain_error(http_websocket_handle, 'WebSocket'),
			'The received text payload is not a canonical Prolog term' - domain_error(http_websocket_term_text, 'Text')
		]
	]).

	:- public(open_session/4).
	:- mode(open_session(+atom, +object_identifier, -compound, -compound), one_or_error).

	:- info(open_session/4, [
		comment is 'Opens a callback-driven client session using the transport selected for the URL scheme and the default session options.',
		argnames is ['URL', 'Handler', 'Response', 'State'],
		exceptions is [
			'``URL`` is not a supported absolute WebSocket URL' - domain_error(http_client_websocket_url, 'URL'),
			'``Handler`` is not a valid WebSocket service handler' - domain_error(http_websocket_service_handler, 'Handler')
		]
	]).

	:- public(open_session/5).
	:- mode(open_session(+atom, +object_identifier, -compound, -compound, +list), one_or_error).

	:- info(open_session/5, [
		comment is 'Opens a callback-driven client session using the given transport, handshake, initial message, and session options.',
		argnames is ['URL', 'Handler', 'Response', 'State', 'Options'],
		exceptions is [
			'``URL`` is not a supported absolute WebSocket URL' - domain_error(http_client_websocket_url, 'URL'),
			'``Handler`` is not a valid WebSocket service handler' - domain_error(http_websocket_service_handler, 'Handler'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(serve_once/5).
	:- mode(serve_once(+compound, +object_identifier, -compound, -compound, -compound), one_or_error).
	:- info(serve_once/5, [
		comment is 'Convenience wrapper that accepts one incoming WebSocket connection on the given listener, performs the opening handshake using the default server policy, and runs one callback-driven server session.',
		argnames is ['Listener', 'Handler', 'Response', 'State', 'ClientInfo'],
		exceptions is [
			'``Handler`` is not a valid WebSocket service handler' - domain_error(http_websocket_service_handler, 'Handler'),
			'The WebSocket opening request does not exist' - existence_error(http_socket_transport_websocket_request, 'Request'),
			'The WebSocket opening response is invalid' - domain_error(http_socket_transport_websocket_response, 'Response')
		]
	]).

	:- public(serve_once/6).
	:- mode(serve_once(+compound, +object_identifier, -compound, -compound, -compound, +list), one_or_error).
	:- info(serve_once/6, [
		comment is 'Convenience wrapper that accepts one incoming WebSocket connection on the given listener and runs one callback-driven server session using the given combined handshake and session options.',
		argnames is ['Listener', 'Handler', 'Response', 'State', 'ClientInfo', 'Options'],
		exceptions is [
			'``Handler`` is not a valid WebSocket service handler' - domain_error(http_websocket_service_handler, 'Handler'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'The WebSocket opening request does not exist' - existence_error(http_socket_transport_websocket_request, 'Request'),
			'The WebSocket opening response is invalid' - domain_error(http_socket_transport_websocket_response, 'Response')
		]
	]).

	:- private(handle_seed_/1).
	:- dynamic(handle_seed_/1).
	:- mode(handle_seed_(?positive_integer), zero_or_one).
	:- info(handle_seed_/1, [
		comment is 'Last allocated opaque WebSocket handle identifier.',
		argnames is ['HandleId']
	]).

	:- private(handle_state_/10).
	:- dynamic(handle_state_/10).
	:- mode(handle_state_(?positive_integer, ?atom, ?atom, ?object_identifier, ?compound, ?compound, ?term, ?compound, ?atom, ?term), zero_or_more).
	:- info(handle_state_/10, [
		comment is 'Stored opaque WebSocket handle state.',
		argnames is [
			'HandleId', 'Representation', 'Role', 'Transport', 'Connection', 'Response',
			'ClientInfo', 'State', 'AutoPong', 'Limits'
		]
	]).

	:- synchronized([
		allocate_handle_id/1, register_handle/9, update_handle_state/2, retract_handle_state/2,
		handle_id_outcome/2
	]).

	:- uses(list, [
		length/2, member/2
	]).

	:- uses(http_core, [
		property/2 as http_property/2
	]).

	:- alias(http_websocket_client_service(default, _), [
		read_prepared_message/6 as client_read_prepared_message/6,
		write_prepared_message/5 as client_write_prepared_message/5
	]).

	:- alias(http_websocket_session(server, _), [
		read_prepared_message/6 as server_read_prepared_message/6,
		write_prepared_message/5 as server_write_prepared_message/5
	]).

	:- uses(http_websocket_session(server, _Representation_), [
		check_options/2 as check_session_options/2,
		default_option/2 as default_session_option/2,
		valid_option/2 as valid_session_option/2,
		option/4 as session_option/4
	]).

	:- uses(http_websocket_service(default, client, _Representation_), [
		valid_option/2 as valid_service_option/2
	]).

	:- uses(json, [
		parse/2 as json_decode/2, generate/2 as json_encode/2
	]).

	:- uses(term_io, [
		read_term_from_atom/3, read_term_from_chars/3, read_term_from_codes/3,
		write_term_to_atom/3, write_term_to_chars/3, write_term_to_codes/3
	]).

	open(URL, WebSocket) :-
		open(URL, WebSocket, []).

	open(URL, WebSocket, Options) :-
		validate_text_representation,
		check_websocket_options([transport, auto_pong, max_payload_length, max_message_length, headers, query, version, protocols, key, connection_options], Options),
		parse_direct_options(Transport0, AutoPong, Limits, WebSocketOptions, Options),
		resolve_client_transport(URL, Transport0, Transport),
		http_client::open_websocket(URL, Connection, Response, [transport(Transport)| WebSocketOptions]),
		^^initial_state(State),
		catch(
			register_new_handle(client, Transport, Connection, Response, none, State, AutoPong, Limits, WebSocket),
			Error,
			( 	catch(Transport::close_connection(Connection), _, true),
				throw(Error)
			)
		).

	accept(Listener, WebSocket, ClientInfo) :-
		accept(Listener, WebSocket, ClientInfo, []).

	accept(Listener, WebSocket, ClientInfo, Options) :-
		validate_text_representation,
		check_websocket_options([transport, auto_pong, max_payload_length, max_message_length, headers, properties, protocol], Options),
		parse_direct_options(Transport0, AutoPong, Limits, AcceptOptions, Options),
		resolve_server_transport(Transport0, Transport),
		Transport::serve_websocket_once(Listener, http_websocket_accept_handler(AcceptOptions), Connection, Response, ClientInfo),
		^^initial_state(State),
		catch(
			register_new_handle(server, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits, WebSocket),
			Error,
			( 	catch(Transport::close_connection(Connection), _, true),
				throw(Error)
			)
		).

	send(WebSocket, Message) :-
		send(WebSocket, Message, []).

	send(WebSocket, Message0, Options) :-
		normalize_outbound_message(Message0, Prepared),
		with_handle_state(WebSocket, Role, Transport, Connection, _Response, _ClientInfo, State0, _AutoPong, _Limits),
		check_session_options(write, Options),
		default_session_option(write, fragment_size(DefaultFragmentSize)),
		session_option(write, fragment_size(FragmentSize), Options, fragment_size(DefaultFragmentSize)),
		Transport::connection_streams(Connection, _Input, Output),
		catch(
			role_write_message(Role, Output, State0, State, Prepared, FragmentSize),
			Error,
			(	best_effort_close(WebSocket),
				throw(Error)
			)
		),
		update_or_close_handle(WebSocket, Transport, Connection, State0, State).

	receive(WebSocket, Message) :-
		receive(WebSocket, Message, []).

	receive(WebSocket, Message, Options) :-
		with_handle_state(WebSocket, Role, Transport, Connection, _Response, _ClientInfo, State0, AutoPong0, Limits0),
		parse_read_override_options(AutoPong0, Limits0, ReadOptions, Options),
		Transport::connection_streams(Connection, Input, Output),
		catch(
			role_read_message(Role, Input, Output, State0, State, Message, ReadOptions),
			Error,
			(	best_effort_close(WebSocket),
				throw(Error)
			)
		),
		update_or_close_after_receive(WebSocket, Transport, Connection, State0, State, Message).

	close(WebSocket) :-
		close(WebSocket, empty).

	close(WebSocket, Payload) :-
		normalize_close_message(Payload, Message),
		close_handle(WebSocket, Message).

	property(WebSocket, Property) :-
		property_(Property, WebSocket).

	property_(role(Role), WebSocket) :-
		with_handle_state(WebSocket, Role, _Transport, _Connection, _Response, _ClientInfo, _State, _AutoPong, _Limits).
	property_(transport(Transport), WebSocket) :-
		with_handle_state(WebSocket, _Role, Transport, _Connection, _Response, _ClientInfo, _State, _AutoPong, _Limits).
	property_(response(Response), WebSocket) :-
		with_handle_state(WebSocket, _Role, _Transport, _Connection, Response, _ClientInfo, _State, _AutoPong, _Limits).
	property_(connection(Connection), WebSocket) :-
		with_handle_state(WebSocket, _Role, _Transport, Connection, _Response, _ClientInfo, _State, _AutoPong, _Limits).
	property_(state(State), WebSocket) :-
		with_handle_state(WebSocket, _Role, _Transport, _Connection, _Response, _ClientInfo, PreparedState, _AutoPong, _Limits),
		^^public_session_state(PreparedState, State).
	property_(client_info(ClientInfo), WebSocket) :-
		with_handle_state(WebSocket, server, _Transport, _Connection, _Response, ClientInfo, _State, _AutoPong, _Limits).
	property_(subprotocol(Protocol), WebSocket) :-
		with_handle_state(WebSocket, _Role, _Transport, _Connection, Response, _ClientInfo, _State, _AutoPong, _Limits),
		http_property(Response, websocket_protocol([Protocol])).

	send_text(WebSocket, Text) :-
		send(WebSocket, text(Text)).

	receive_text(WebSocket, Text) :-
		receive(WebSocket, Message),
		message_text(Message, Text).

	send_binary(WebSocket, Bytes) :-
		send(WebSocket, binary(Bytes)).

	receive_binary(WebSocket, Bytes) :-
		receive(WebSocket, Message),
		message_binary(Message, Bytes).

	send_json(WebSocket, JSON) :-
		send(WebSocket, json(JSON)).

	receive_json(WebSocket, JSON) :-
		receive_text(WebSocket, Text),
		decode_json_text(Text, JSON).

	send_term(WebSocket, Term) :-
		send(WebSocket, term(Term)).

	receive_term(WebSocket, Term) :-
		receive_text(WebSocket, Text),
		decode_term_text(Text, Term).

	open_session(URL, Handler, Response, State) :-
		open_session(URL, Handler, Response, State, []).

	open_session(URL, Handler, Response, State, Options) :-
		parse_transport_options(Transport0, InitialMessages, SessionOptions, Options),
		resolve_client_transport(URL, Transport0, Transport),
		^^validate_text_representation,
		^^open_prepared_session(Transport, URL, Handler, Response, State, InitialMessages, SessionOptions).

	serve_once(Listener, Handler, Response, State, ClientInfo) :-
		serve_once(Listener, Handler, Response, State, ClientInfo, []).

	serve_once(Listener, Handler, Response, State, ClientInfo, Options) :-
		parse_server_session_options(Transport0, AcceptOptions, SessionOptions, Options),
		resolve_server_transport(Transport0, Transport),
		http_websocket_server_service(Transport, _Representation_)::serve_once(Listener, http_websocket_accept_handler(AcceptOptions), Handler, Response, State, ClientInfo, SessionOptions).

	allocate_handle_id(HandleId) :-
		(	retract(handle_seed_(CurrentHandleId)) ->
			HandleId is CurrentHandleId + 1
		;	HandleId = 1
		),
		assertz(handle_seed_(HandleId)).

	register_handle(HandleId, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits) :-
		assertz(handle_state_(HandleId, _Representation_, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits)).

	update_handle_state(HandleId, State) :-
		retract(handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, _OldState, AutoPong, Limits)),
		assertz(handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits)).

	retract_handle_state(HandleId, Outcome) :-
		( 	retract(handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits)) ->
			Outcome = handle(Representation, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits)
		;	Outcome = missing
		).

	handle_id_outcome(HandleId, Outcome) :-
		( 	handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits) ->
			Outcome = handle(Representation, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits)
		;	Outcome = missing
		).

	register_new_handle(Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits, http_websocket_handle(HandleId)) :-
		allocate_handle_id(HandleId),
		register_handle(HandleId, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits).

	with_handle_state(WebSocket, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits) :-
		handle_identifier(WebSocket, HandleId),
		handle_id_outcome(HandleId, Outcome),
		( 	Outcome = handle(Representation, Role, Transport, Connection, Response, ClientInfo, State, AutoPong, Limits) ->
			(	Representation == _Representation_ ->
				true
			;	domain_error(http_websocket_handle, WebSocket)
			)
		;	existence_error(http_websocket_handle, WebSocket)
		).

	handle_identifier(WebSocket, _HandleId) :-
		var(WebSocket),
		instantiation_error.
	handle_identifier(http_websocket_handle(HandleId), HandleId) :-
		integer(HandleId),
		!.
	handle_identifier(WebSocket, _HandleId) :-
		domain_error(http_websocket_handle, WebSocket).

	default_option(transport(default)).
	default_option(auto_pong(on)).
	default_option(max_payload_length(Length)) :-
		default_session_option(read, max_payload_length(Length)).
	default_option(max_message_length(Length)) :-
		default_session_option(read, max_message_length(Length)).

	valid_option(transport(Transport)) :-
		(	Transport == default ->
			true
		;	callable(Transport),
			current_object(Transport),
			conforms_to_protocol(Transport, http_transport_protocol)
		).
	valid_option(protocol(Protocol)) :-
		atom(Protocol).
	valid_option(version(Version)) :-
		Version == http(1, 1).
	valid_option(key(Key)) :-
		(	Key == none ->
			true
		;	atom(Key),
			catch(base64::parse(atom(Key), Bytes), error(domain_error(base64_source, _), _), fail),
			length(Bytes, 16),
			base64::generate(atom(CanonicalKey), Bytes),
			Key == CanonicalKey
		).
	valid_option(initial_messages(Messages)) :-
		catch(^^prepare_initial_messages(Messages, _), _, fail).
	valid_option(auto_pong(AutoPong)) :-
		valid_service_option(loop, auto_pong(AutoPong)).
	valid_option(keepalive_interval(Interval)) :-
		valid_service_option(loop, keepalive_interval(Interval)).
	valid_option(idle_timeout(Timeout)) :-
		valid_service_option(loop, idle_timeout(Timeout)).
	valid_option(max_payload_length(Length)) :-
		valid_service_option(loop, max_payload_length(Length)).
	valid_option(max_message_length(Length)) :-
		valid_service_option(loop, max_message_length(Length)).
	valid_option(fragment_size(Size)) :-
		valid_session_option(write, fragment_size(Size)).
	valid_option(headers(Headers)) :-
		http_client::valid_option(headers(Headers)).
	valid_option(query(Query)) :-
		http_client::valid_option(query(Query)).
	valid_option(protocols(Protocols)) :-
		http_client::valid_option(protocols(Protocols)).
	valid_option(connection_options(ConnectionOptions)) :-
		http_client::valid_option(connection_options(ConnectionOptions)).
	valid_option(properties(Properties)) :-
		http_client::valid_option(properties(Properties)).

	check_websocket_options(Names, Options) :-
		^^check_options(Options),
		check_websocket_option_names(Names, Options).

	check_websocket_option_names(Names, Options) :-
		forall(
			(member(Option, Options), functor(Option, Name, _), \+ member(Name, Names)),
			domain_error(option, Option)
		).

	parse_direct_options(Transport, AutoPong, limits(MaxPayloadLength, MaxMessageLength), ForwardedOptions, Options) :-
		^^merge_options(Options, MergedOptions),
		^^option(transport(Transport), MergedOptions),
		^^option(auto_pong(AutoPong), MergedOptions),
		^^option(max_payload_length(MaxPayloadLength), MergedOptions),
		^^option(max_message_length(MaxMessageLength), MergedOptions),
		filter_direct_options(Options, ForwardedOptions).

	parse_transport_options(Transport, InitialMessages, FilteredOptions, Options) :-
		prepare_client_session_options(Options, Options, none, InitialMessages, SessionOptions),
		check_websocket_option_names([
			transport, headers, query, version, protocols, key, connection_options,
			auto_pong, keepalive_interval, idle_timeout, max_payload_length, max_message_length
		], SessionOptions),
		forall(
			(	member(Option, SessionOptions),
				(Option = keepalive_interval(none); Option = idle_timeout(none); Option = max_payload_length(none))
			),
			domain_error(option, Option)
		),
		transport_option(Transport, SessionOptions),
		filter_transport_options(SessionOptions, FilteredOptions).

	prepare_client_session_options(Options, _, _, _, _) :-
		var(Options),
		instantiation_error.
	prepare_client_session_options([Option| Options], AllOptions, Initial0, Initial, Filtered) :-
		!,
		(	nonvar(Option), Option = initial_messages(Messages) ->
			(	catch(^^prepare_initial_messages(Messages, Prepared), _, fail) ->
				true
			;	domain_error(option, Option)
			),
			(	Initial0 == none ->
				Initial1 = Prepared
			;	Initial1 = Initial0
			),
			Filtered = Filtered0
		;	^^check_option(Option),
			Initial1 = Initial0,
			Filtered = [Option| Filtered0]
		),
		prepare_client_session_options(Options, AllOptions, Initial1, Initial, Filtered0).
	prepare_client_session_options([], _, Initial0, Initial, []) :-
		!,
		(	Initial0 == none ->
			Initial = []
		;	Initial = Initial0
		).
	prepare_client_session_options(_, Options, _, _, _) :-
		type_error(list, Options).

	parse_read_override_options(DefaultAutoPong, limits(DefaultMaxPayloadLength, DefaultMaxMessageLength), read_options(AutoPong, limits(MaxPayloadLength, MaxMessageLength)), Options) :-
		check_session_options(read, Options),
		session_option(read, auto_pong(AutoPong), Options, auto_pong(DefaultAutoPong)),
		session_option(read, max_payload_length(MaxPayloadLength), Options, max_payload_length(DefaultMaxPayloadLength)),
		session_option(read, max_message_length(MaxMessageLength), Options, max_message_length(DefaultMaxMessageLength)).

	parse_server_session_options(Transport, AcceptOptions, SessionOptions, Options) :-
		check_websocket_options([
			transport, headers, properties, protocol, auto_pong, keepalive_interval, idle_timeout, max_payload_length, max_message_length
		], Options),
		transport_option(Transport, Options),
		filter_server_session_options(Options, AcceptOptions, SessionOptions).

	transport_option(Transport, Options) :-
		::default_option(transport(DefaultTransport)),
		^^option(transport(Transport), Options, transport(DefaultTransport)).

	resolve_client_transport(URL, default, Transport) :-
		!,
		websocket_url_scheme(URL, Scheme),
		default_transport(Scheme, Transport).
	resolve_client_transport(URL, Transport, Transport) :-
		websocket_url_scheme(URL, Scheme),
		( 	Transport::supported_websocket_scheme(Scheme) ->
			true
		; 	consistency_error(http_websocket_options, scheme(Scheme), transport(Transport))
		).

	resolve_server_transport(default, http_socket_transport) :-
		!.
	resolve_server_transport(Transport, Transport).

	websocket_url_scheme(URL, Scheme) :-
		( 	var(URL) ->
			instantiation_error
		; 	url(atom)::parse(URL, Components) ->
			true
		; 	domain_error(http_client_websocket_url, URL)
		),
		( 	member(scheme(Scheme), Components) ->
			validate_websocket_scheme(Scheme)
		; 	domain_error(http_client_websocket_url, missing_scheme)
		).

	validate_websocket_scheme(Scheme) :-
		( 	websocket_scheme(Scheme) ->
			true
		; 	domain_error(http_client_websocket_scheme, Scheme)
		).

	websocket_scheme(ws).
	websocket_scheme(wss).

	default_transport(ws, http_socket_transport).
	default_transport(wss, http_process_transport).

	filter_direct_options([], []).
	filter_direct_options([auto_pong(_)| Options], FilteredOptions) :-
		!,
		filter_direct_options(Options, FilteredOptions).
	filter_direct_options([max_payload_length(_)| Options], FilteredOptions) :-
		!,
		filter_direct_options(Options, FilteredOptions).
	filter_direct_options([max_message_length(_)| Options], FilteredOptions) :-
		!,
		filter_direct_options(Options, FilteredOptions).
	filter_direct_options([transport(_)| Options], FilteredOptions) :-
		!,
		filter_direct_options(Options, FilteredOptions).
	filter_direct_options([Option| Options], [Option| FilteredOptions]) :-
		filter_direct_options(Options, FilteredOptions).

	filter_transport_options([], []).
	filter_transport_options([transport(_)| Options], FilteredOptions) :-
		!,
		filter_transport_options(Options, FilteredOptions).
	filter_transport_options([Option| Options], [Option| FilteredOptions]) :-
		filter_transport_options(Options, FilteredOptions).

	filter_server_session_options([], [], []).
	filter_server_session_options([transport(_)| Options], AcceptOptions, SessionOptions) :-
		!,
		filter_server_session_options(Options, AcceptOptions, SessionOptions).
	filter_server_session_options([Option| Options], AcceptOptions, [Option| SessionOptions]) :-
		server_session_option(Option),
		!,
		filter_server_session_options(Options, AcceptOptions, SessionOptions).
	filter_server_session_options([Option| Options], [Option| AcceptOptions], SessionOptions) :-
		filter_server_session_options(Options, AcceptOptions, SessionOptions).

	server_session_option(auto_pong(_)).
	server_session_option(keepalive_interval(_)).
	server_session_option(idle_timeout(_)).
	server_session_option(max_payload_length(_)).
	server_session_option(max_message_length(_)).

	role_read_message(client, Input, Output, State0, State, Message, Options) :-
		^^client_read_prepared_message(Input, Output, State0, State, Message, Options).
	role_read_message(server, Input, Output, State0, State, Message, Options) :-
		^^server_read_prepared_message(Input, Output, State0, State, Message, Options).

	role_write_message(client, Output, State0, State, Prepared, FragmentSize) :-
		^^client_write_prepared_message(Output, State0, State, Prepared, FragmentSize).
	role_write_message(server, Output, State0, State, Prepared, FragmentSize) :-
		^^server_write_prepared_message(Output, State0, State, Prepared, FragmentSize).

	update_or_close_handle(WebSocket, Transport, Connection, State0, State) :-
		(	terminal_state(State) ->
			close_connection_and_unregister(WebSocket, Transport, Connection)
		;	State0 == State ->
			true
		;	update_live_handle(WebSocket, State)
		).

	update_or_close_after_receive(WebSocket, Transport, Connection, State0, State, Message) :-
		(	Message == end_of_file ->
			close_connection_and_unregister(WebSocket, Transport, Connection)
		;	update_or_close_handle(WebSocket, Transport, Connection, State0, State)
		).

	update_live_handle(WebSocket, State) :-
		handle_identifier(WebSocket, HandleId),
		update_handle_state(HandleId, State).

	terminal_state(session_state(_Pending, closed(_SentPayload, _ReceivedPayload))).

	close_handle(WebSocket, Message) :-
		with_handle_state(WebSocket, Role, Transport, Connection, _Response, _ClientInfo, State0, _AutoPong, _Limits),
		default_session_option(write, fragment_size(FragmentSize)),
		Transport::connection_streams(Connection, _Input, Output),
		catch(
			role_write_message(Role, Output, State0, _State, Message, FragmentSize),
			Error,
			( 	close_connection_and_unregister(WebSocket, Transport, Connection),
				throw(Error)
			)
		),
		close_connection_and_unregister(WebSocket, Transport, Connection).

	close_connection_and_unregister(WebSocket, Transport, Connection) :-
		handle_identifier(WebSocket, HandleId),
		retract_handle_state(HandleId, _Outcome),
		catch(Transport::close_connection(Connection), _, true).

	best_effort_close(WebSocket) :-
		(	var(WebSocket) ->
			true
		; 	catch(with_handle_state(WebSocket, _Role, Transport, Connection, _Response, _ClientInfo, _State, _AutoPong, _Limits), _, fail) ->
			close_connection_and_unregister(WebSocket, Transport, Connection)
		;	true
		).

	normalize_outbound_message(Message0, Prepared) :-
		(	nonvar(Message0),
			Message0 = message(_, _),
			catch(^^prepare_message(Message0, Prepared), _, fail) ->
			true
		;	normalize_outbound_message_(Message0, Prepared) ->
			true
		;	domain_error(http_websocket_message, Message0)
		).

	normalize_outbound_message_(text(Text), Message) :-
		^^prepare_message(message(text, Text), Message).
	normalize_outbound_message_(binary(Bytes), Message) :-
		^^prepare_message(message(binary, Bytes), Message).
	normalize_outbound_message_(ping(Bytes), Message) :-
		^^prepare_message(message(ping, Bytes), Message).
	normalize_outbound_message_(pong(Bytes), Message) :-
		^^prepare_message(message(pong, Bytes), Message).
	normalize_outbound_message_(close(Payload), Message) :-
		^^prepare_message(message(close, Payload), Message).
	normalize_outbound_message_(json(JSON), Message) :-
		json_text(JSON, Text),
		^^prepare_message(message(text, Text), Message).
	normalize_outbound_message_(term(Term), Message) :-
		term_text(Term, Text),
		^^prepare_message(message(text, Text), Message).

	normalize_close_message(Payload, Message) :-
		^^prepare_message(message(close, Payload), Message).

	validate_text_representation :-
		Representation = _Representation_,
		(	atom(Representation), json_text_source(Representation, _, _) ->
			true
		;	domain_error(http_websocket_text_representation, Representation)
		).

	json_text_source(atom, Atom, atom(Atom)).
	json_text_source(chars, Chars, chars(Chars)).
	json_text_source(codes, Codes, codes(Codes)).

	json_text(JSON, Text) :-
		json_text_source(_Representation_, Text, Source),
		json_encode(Source, JSON).

	decode_json_text(end_of_file, end_of_file) :-
		!.
	decode_json_text(Text, JSON) :-
		(	json_text_source(_Representation_, Text, Source),
			json_decode(Source, JSON) ->
			true
		;	domain_error(http_websocket_json_text, Text)
		).

	term_text(Term, Text) :-
		write_term_text(_Representation_, Term, Text, [quoted(true), ignore_ops(true), numbervars(true)]).

	write_term_text(atom, Term, Atom, Options) :-
		write_term_to_atom(Term, Atom, Options).
	write_term_text(chars, Term, Chars, Options) :-
		write_term_to_chars(Term, Chars, Options).
	write_term_text(codes, Term, Codes, Options) :-
		write_term_to_codes(Term, Codes, Options).

	read_term_text(atom, Atom, Term) :-
		read_term_from_atom(Atom, Term, []).
	read_term_text(chars, Chars, Term) :-
		read_term_from_chars(Chars, Term, []).
	read_term_text(codes, Codes, Term) :-
		read_term_from_codes(Codes, Term, []).

	decode_term_text(end_of_file, end_of_file) :-
		!.
	decode_term_text(Text, Term) :-
		(	catch(read_term_text(_Representation_, Text, Term0), _, fail) ->
			(	Term0 == end_of_file ->
				domain_error(http_websocket_term_text, Text)
			;	Term = Term0
			)
		;	domain_error(http_websocket_term_text, Text)
		).

	message_text(end_of_file, end_of_file) :-
		!.
	message_text(message(text, Text), Text) :-
		!.
	message_text(Message, _Text) :-
		domain_error(http_websocket_text_message, Message).

	message_binary(end_of_file, end_of_file) :-
		!.
	message_binary(message(binary, Bytes), Bytes) :-
		!.
	message_binary(Message, _Bytes) :-
		domain_error(http_websocket_binary_message, Message).

:- end_object.


:- object(http_websocket,
	extends(http_websocket(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'High-level WebSocket API using atoms for text payloads and close reasons.'
	]).

:- end_object.


:- object(http_websocket_accept_handler(_Options_),
	implements(http_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-06-26,
		comment is 'Internal opening-handshake adapter used by the high-level http_websocket server predicates.',
		parnames is ['Options']
	]).

	handle(Request, Response) :-
		http_server_core::accept_websocket(Request, Response, _Options_).

:- end_object.
