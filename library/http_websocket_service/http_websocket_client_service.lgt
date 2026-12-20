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


:- object(http_websocket_client_service(_HTTPTransport_, _Representation_),
	extends(http_websocket_service(_HTTPTransport_, client, _Representation_))).

	:- info([
		version is 1:3:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'Client-side convenience for callback-driven WebSocket sessions, combining the opening handshake, optional initial outbound messages, and the higher-level session loop.',
		parnames is ['HTTPTransport', 'Representation']
	]).

	:- public(open/4).
	:- mode(open(+atom, +object_identifier, -compound, -compound), one_or_error).
	:- info(open/4, [
		comment is 'Builds a WebSocket opening handshake from the given absolute WebSocket URL supported by the selected transport parameterization, opens the upgraded connection, optionally writes initial outbound messages, then runs one callback-driven client session loop until the close handshake completes or the peer closes the stream.',
		argnames is ['URL', 'Handler', 'Response', 'State'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is neither a variable nor a supported absolute WebSocket URL' - domain_error(http_client_websocket_url, 'URL'),
			'``URL`` uses an unsupported WebSocket scheme' - domain_error(http_client_websocket_scheme, 'Scheme'),
			'The WebSocket server rejects the opening handshake version' - domain_error(http_client_websocket_version_rejection, 'Response'),
			'The WebSocket server rejects authentication' - domain_error(http_client_websocket_authentication_rejection, 'Response'),
			'The WebSocket server redirects the opening handshake' - domain_error(http_client_websocket_redirection_rejection, 'Response'),
			'The WebSocket server rejects the opening handshake' - domain_error(http_client_websocket_rejection, 'Response'),
			'The WebSocket server response is not a valid opening handshake response' - domain_error(http_client_websocket_response, 'Response'),
			'``Handler`` is a variable' - instantiation_error,
			'``Handler`` is not a valid WebSocket service handler' - domain_error(http_websocket_service_handler, 'Handler'),
			'The upgraded connection handle is invalid' - domain_error(http_socket_transport_connection, 'Connection'),
			'The delegated session loop raises a WebSocket session error' - domain_error(http_websocket_session_sequence, 'Frame'),
			'``Handler`` returns an invalid reply' - domain_error(http_websocket_service_handler_reply, 'Reply')
		]
	]).

	:- public(open/5).
	:- mode(open(+atom, +object_identifier, -compound, -compound, +list), one_or_error).
	:- info(open/5, [
		comment is 'Builds a WebSocket opening handshake from the given absolute WebSocket URL supported by the selected transport parameterization, opens the upgraded connection, optionally writes initial outbound messages, then runs one callback-driven client session loop using the given combined handshake and session options.',
		argnames is ['URL', 'Handler', 'Response', 'State', 'Options'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is neither a variable nor a supported absolute WebSocket URL' - domain_error(http_client_websocket_url, 'URL'),
			'``URL`` uses an unsupported WebSocket scheme' - domain_error(http_client_websocket_scheme, 'Scheme'),
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'``Options`` contains an invalid initial message list' - type_error(list, 'Messages'),
			'``Options`` contains an invalid initial message' - domain_error(http_websocket_client_service_initial_message, 'Message'),
			'``Options`` contains an invalid automatic pong setting' - domain_error(http_websocket_client_service_option, auto_pong('Option')),
			'``Options`` contains an invalid client service option' - domain_error(http_websocket_client_service_option, 'Option'),
			'``Options`` contains an invalid WebSocket client option' - domain_error(http_client_websocket_option, 'Option'),
			'``Options`` contains an invalid WebSocket HTTP version' - domain_error(http_client_websocket_version, 'Version'),
			'``Options`` contains reserved WebSocket headers' - domain_error(http_client_websocket_headers, 'Headers'),
			'``Options`` contains an invalid WebSocket service loop option' - domain_error(http_websocket_service_option, 'Option'),
			'Timed session-loop options are not available on this backend' - existence_error(http_websocket_service, timing),
			'The WebSocket server rejects the opening handshake version' - domain_error(http_client_websocket_version_rejection, 'Response'),
			'The WebSocket server rejects authentication' - domain_error(http_client_websocket_authentication_rejection, 'Response'),
			'The WebSocket server redirects the opening handshake' - domain_error(http_client_websocket_redirection_rejection, 'Response'),
			'The WebSocket server rejects the opening handshake' - domain_error(http_client_websocket_rejection, 'Response'),
			'The WebSocket server response is not a valid opening handshake response' - domain_error(http_client_websocket_response, 'Response'),
			'``Handler`` is a variable' - instantiation_error,
			'``Handler`` is not a valid WebSocket service handler' - domain_error(http_websocket_service_handler, 'Handler'),
			'The upgraded connection handle is invalid' - domain_error(http_socket_transport_connection, 'Connection'),
			'The delegated session loop raises a WebSocket session error' - domain_error(http_websocket_session_sequence, 'Frame'),
			'``Handler`` returns an invalid reply' - domain_error(http_websocket_service_handler_reply, 'Reply'),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		],
		remarks is [
			'Repeated options' - 'When the same handshake or session option is given multiple times, the first occurrence is used.',
			'Handshake options' - 'The `headers/1`, `query/1`, `version/1`, `protocols/1`, `key/1`, and `connection_options/1` options are forwarded to `open_websocket/4`. The accepted URL schemes depend on the selected transport parameterization, e.g. `ws://` for `http_socket_transport` and both `ws://` and `wss://` for `http_process_transport`.',
			'Session option ``auto_pong(on|off)``' - 'Controls automatic pong replies during the session loop.',
			'Session option ``initial_messages(Messages)``' - 'Writes the given list of normalized outbound messages before entering the session loop.',
			'Session option ``keepalive_interval(Seconds)``' - 'Schedules empty ping messages when the peer stays silent for the given positive number of seconds. This option requires backend thread support.',
			'Session option ``idle_timeout(Seconds)``' - 'Closes the session with status code ``1001`` and the reason ``idle_timeout`` in the selected text representation after the given positive number of seconds without an inbound message. This option requires backend thread support.',
			'Session option ``max_payload_length(Bytes)``' - 'Rejects inbound frames whose declared payload length is greater than ``Bytes`` before allocating payload storage. Oversized frames are treated as ``1009`` close errors in the session loop. Use a non-negative integer.',
			'Session option ``max_message_length(Bytes)``' - 'Limits the total wire payload of each text or binary message, including all fragments. Oversized messages are treated as ``1009`` close errors.'
		]
	]).

	:- protected(open_prepared_session/7).
	:- mode(open_prepared_session(+object_identifier, +atom, +object_identifier, -compound, -compound, +list, +list), one_or_error).
	:- info(open_prepared_session/7, [
		comment is 'Opens a client session with prepared initial messages using the given transport.',
		argnames is ['Transport', 'URL', 'Handler', 'Response', 'State', 'InitialMessages', 'Options'],
		exceptions is [
			'``URL`` or ``Handler`` is a variable' - instantiation_error,
			'``URL`` is not a supported absolute WebSocket URL' - domain_error(http_client_websocket_url, 'URL'),
			'``URL`` uses an unsupported WebSocket scheme' - domain_error(http_client_websocket_scheme, 'Scheme'),
			'``Transport`` does not support the scheme in ``URL``' - consistency_error(http_client_options, scheme('Scheme'), transport('Transport')),
			'A client session option is invalid' - domain_error(http_websocket_client_service_option, 'Option'),
			'A WebSocket handshake option is invalid' - domain_error(http_client_websocket_option, 'Option'),
			'``Handler`` is neither a variable nor an object identifier' - type_error(object_identifier, 'Handler'),
			'``Handler`` does not conform to the WebSocket service handler protocol' - domain_error(http_websocket_service_handler, 'Handler'),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		],
		remarks is [
			'Propagated exceptions' - 'Exceptions from the opening handshake, writing the initial messages, and the session loop are propagated to the caller.'
		]
	]).

	:- protected(prepare_initial_messages/2).
	:- mode(prepare_initial_messages(+list, -list), one_or_error).
	:- info(prepare_initial_messages/2, [
		comment is 'Validates an initial message list and prepares its wire payloads.',
		argnames is ['Messages', 'Prepared'],
		exceptions is [
			'``Messages`` is a variable' - instantiation_error,
			'``Messages`` is neither a variable nor a proper list' - type_error(list, 'Messages'),
			'An element of ``Messages`` is not a valid WebSocket message' - domain_error(http_websocket_client_service_initial_message, 'Message')
		]
	]).

	:- uses(_HTTPTransport_, [
		close_connection/1, connection_streams/3
	]).

	:- uses(list, [
		member/2, valid/1 as proper_list/1
	]).

	:- uses(user, [
		setup_call_cleanup/3
	]).

	open(URL, Handler, Response, State) :-
		open(URL, Handler, Response, State, []).

	open(URL, Handler, Response, State, Options) :-
		^^validate_text_representation,
		check_open_options(Options),
		(	member(initial_messages(InitialMessages0), Options) ->
			prepare_initial_messages(InitialMessages0, InitialMessages)
		;	InitialMessages = []
		),
		open_prepared_session(URL, Handler, Response, State, InitialMessages, Options).

	open_prepared_session(Transport, URL, Handler, Response, State, InitialMessages, Options) :-
		% Run the handler callbacks in the context of the selected service.
		http_websocket_client_service(Transport, _Representation_)::open_prepared_session(URL, Handler, Response, State, InitialMessages, Options).

	open_prepared_session(URL, Handler, Response, State, InitialMessages, Options) :-
		parse_session_options(SessionOptions, WebSocketOptions, Options),
		http_client::open_websocket(URL, Connection, Response, [transport(_HTTPTransport_)| WebSocketOptions]),
		setup_call_cleanup(
			^^initial_state(State0),
			(	write_initial_messages(Connection, State0, State1, InitialMessages),
				^^run_session_connection(Connection, handler_replies(Handler), State1, State, SessionOptions)
			),
			catch(close_connection(Connection), _, true)
		).

	parse_session_options(SessionOptions, WebSocketOptions, Options) :-
		(	member(auto_pong(AutoPong0), Options) ->
			validate_auto_pong(AutoPong0, AutoPong)
		;	once(::default_option(loop, auto_pong(AutoPong)))
		),
		(	member(keepalive_interval(Keepalive0), Options) ->
			validate_interval_option(keepalive_interval, Keepalive0, KeepaliveInterval)
		;	::default_option(loop, keepalive_interval(KeepaliveInterval))
		),
		(	member(idle_timeout(IdleTimeout0), Options) ->
			validate_interval_option(idle_timeout, IdleTimeout0, IdleTimeout)
		;	::default_option(loop, idle_timeout(IdleTimeout))
		),
		(	member(max_payload_length(MaxPayloadLength0), Options) ->
			^^validate_non_negative_integer_option(http_websocket_client_service_option, max_payload_length, MaxPayloadLength0, MaxPayloadLength)
		;	::default_option(loop, max_payload_length(MaxPayloadLength))
		),
		(	member(max_message_length(MaxMessageLength), Options) ->
			(	MaxMessageLength == none ->
				true
			;	^^validate_non_negative_integer_option(http_websocket_client_service_option, max_message_length, MaxMessageLength, _)
			)
		;	::default_option(loop, max_message_length(MaxMessageLength))
		),
		SessionOptions = [
			max_message_length(MaxMessageLength), max_payload_length(MaxPayloadLength),
			idle_timeout(IdleTimeout), keepalive_interval(KeepaliveInterval), auto_pong(AutoPong)
		],
		filter_websocket_open_options(Options, WebSocketOptions).

	check_open_options(Options) :-
		(	var(Options) ->
			instantiation_error
		;	proper_list(Options) ->
			true
		;	type_error(list, Options)
		).

	prepare_initial_messages(Messages0, Messages) :-
		(	var(Messages0) ->
			instantiation_error
		;	proper_list(Messages0) ->
			prepare_initial_message_list(Messages0, Messages)
		;	type_error(list, Messages0)
		).

	prepare_initial_message_list([], []).
	prepare_initial_message_list([Message| Messages0], [Prepared| Messages]) :-
		(	catch(^^prepare_message(Message, Prepared), _, fail) ->
			true
		;	domain_error(http_websocket_client_service_initial_message, Message)
		),
		prepare_initial_message_list(Messages0, Messages).

	validate_auto_pong(on, on) :-
		!.
	validate_auto_pong(off, off) :-
		!.
	validate_auto_pong(Option, _AutoPong) :-
		domain_error(http_websocket_client_service_option, auto_pong(Option)).

	validate_interval_option(_Name, Interval, Interval) :-
		number(Interval),
		Interval > 0,
		!.
	validate_interval_option(Name, Interval, _ValidatedInterval) :-
		Option =.. [Name, Interval],
		domain_error(http_websocket_client_service_option, Option).

	filter_websocket_open_options([], []).
	filter_websocket_open_options([initial_messages(_)| Options], FilteredOptions) :-
		!,
		filter_websocket_open_options(Options, FilteredOptions).
	filter_websocket_open_options([auto_pong(_)| Options], FilteredOptions) :-
		!,
		filter_websocket_open_options(Options, FilteredOptions).
	filter_websocket_open_options([keepalive_interval(_)| Options], FilteredOptions) :-
		!,
		filter_websocket_open_options(Options, FilteredOptions).
	filter_websocket_open_options([idle_timeout(_)| Options], FilteredOptions) :-
		!,
		filter_websocket_open_options(Options, FilteredOptions).
	filter_websocket_open_options([max_payload_length(_)| Options], FilteredOptions) :-
		!,
		filter_websocket_open_options(Options, FilteredOptions).
	filter_websocket_open_options([max_message_length(_)| Options], FilteredOptions) :-
		!,
		filter_websocket_open_options(Options, FilteredOptions).
	filter_websocket_open_options([Option| Options], [Option| FilteredOptions]) :-
		filter_websocket_open_options(Options, FilteredOptions).

	write_initial_messages(_Connection, State, State, []) :-
		!.
	write_initial_messages(Connection, State0, State, Messages) :-
		connection_streams(Connection, _Input, Output),
		write_initial_message_list(Output, State0, State, Messages).

	write_initial_message_list(_Output, State, State, []) :-
		!.
	write_initial_message_list(Output, State0, State, [Message| Messages]) :-
		::default_option(write, fragment_size(FragmentSize)),
		^^write_prepared_message(Output, State0, State1, Message, FragmentSize),
		write_initial_message_list(Output, State1, State, Messages).

:- end_object.


:- object(http_websocket_client_service(Transport),
	extends(http_websocket_client_service(Transport, atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'WebSocket client service using atom text and the selected transport.',
		parnames is ['Transport']
	]).

:- end_object.

:- object(http_websocket_client_service,
	extends(http_websocket_client_service(http_socket_transport, atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'By default, the client-side convenience for callback-driven WebSocket sessions with atom text representation, combining the opening handshake, optional initial outbound messages, and the higher-level session loop, uses the ``http_socket_transport`` library.'
	]).

:- end_object.
