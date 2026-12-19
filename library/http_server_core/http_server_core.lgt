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


:- object(http_server_core(_Representation_),
	imports(http_message_helpers)).

	:- info([
		version is 1:4:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Portable stream-based HTTP server orchestration predicates.',
		parameters is [
			'Representation' - 'Decoded HTTP body text representation. Valid values are atom, chars, and codes.'
		]
	]).

	:- public(read_request/2).
	:- mode(read_request(+stream, --compound), zero_or_one).
	:- info(read_request/2, [
		comment is 'Reads exactly one HTTP request from a binary stream and returns it as a normalized request term. Fails on clean end-of-file before reading any bytes.',
		argnames is ['Input', 'Request']
	]).

	:- public(write_response/2).
	:- mode(write_response(+stream, +compound), one_or_error).
	:- info(write_response/2, [
		comment is 'Writes exactly one normalized HTTP response term to a binary stream. File-backed responses are copied from disk incrementally. For a deferred body, writes and flushes the headers and each produced chunk before asking for the next chunk. The caller closes the output stream after a close-delimited response.',
		argnames is ['Output', 'Response'],
		exceptions is [
			'``Output`` is invalid for the delegated HTTP response generator' - domain_error(http_sink, stream('Output')),
			'``Response`` is not a valid normalized HTTP response term' - domain_error(http_response, 'Response'),
			'The response body file range is outside the file contents' - domain_error(http_body_file_range, file('File', 'Offset', 'Length')),
			'The response cannot be serialized as wire bytes' - representation_error(byte)
		]
	]).

	:- public(dispatch/3).
	:- mode(dispatch(+object_identifier, +compound, -compound), one_or_error).
	:- info(dispatch/3, [
		comment is 'Dispatches a normalized HTTP request to a handler object implementing the http_handler_protocol protocol. Handler failures, exceptions, or invalid responses are converted to an internal server error response.',
		argnames is ['Handler', 'Request', 'Response'],
		exceptions is []
	]).

	:- public(serve/3).
	:- mode(serve(+stream, +stream, +object_identifier), zero_or_one).
	:- info(serve/3, [
		comment is 'Reads one request from a binary input stream, dispatches it to a handler object, and writes one response to a binary output stream. HEAD requests suppress response body bytes on the wire while preserving the generated response headers. Malformed requests are converted to bad request responses.',
		argnames is ['Input', 'Output', 'Handler']
	]).

	:- public(serve_connection/3).
	:- mode(serve_connection(+stream, +stream, +object_identifier), one_or_error).
	:- info(serve_connection/3, [
		comment is 'Repeatedly reads requests from a binary input stream, dispatches them to a handler object, and writes responses to a binary output stream until end-of-file, a ``101 Switching Protocols`` response, or connection-close semantics terminate the connection. HEAD requests suppress response body bytes on the wire while preserving the generated response headers.',
		argnames is ['Input', 'Output', 'Handler'],
		exceptions is [
			'``Handler`` does not conform to the HTTP handler protocol' - domain_error(http_handler_protocol, 'Handler'),
			'``Output`` is invalid for the delegated HTTP response generator' - domain_error(http_sink, stream('Output')),
			'The generated response is not a valid normalized HTTP response term' - domain_error(http_response, 'Response'),
			'The response body file range is outside the file contents' - domain_error(http_body_file_range, file('File', 'Offset', 'Length'))
		]
	]).

	:- public(accept_websocket/3).
	:- mode(accept_websocket(+compound, --compound, +list), one_or_error).
	:- info(accept_websocket/3, [
		comment is 'Validates a normalized WebSocket opening-handshake request and builds a matching ``101 Switching Protocols`` response. The ``protocol(Protocol)`` option can be used to select a single offered subprotocol.',
		argnames is ['Request', 'Response', 'Options'],
		exceptions is [
			'``Options`` contains an invalid WebSocket acceptance option' - domain_error(http_server_core_websocket_option, 'Option'),
			'``Options`` contains reserved WebSocket handshake headers' - domain_error(http_server_core_websocket_headers, 'Headers'),
			'``Options`` contains reserved WebSocket handshake properties' - domain_error(http_server_core_websocket_properties, 'Properties'),
			'``Request`` is not a valid normalized WebSocket opening-handshake request' - domain_error(http_server_core_websocket_request, 'Request'),
			'``Options`` selects a subprotocol not offered by ``Request``' - domain_error(http_server_core_websocket_protocol, 'Protocol'),
			'The generated WebSocket response is not a valid normalized HTTP response term' - domain_error(http_response, 'Response')
		],
		remarks is [
			'Repeated options' - 'When the same WebSocket acceptance option is given multiple times, the first occurrence is used.'
		]
	]).

	:- public(serve_websocket/4).
	:- mode(serve_websocket(+stream, +stream, +object_identifier, --compound), one_or_error).
	:- info(serve_websocket/4, [
		comment is 'Reads one request from a binary input stream, dispatches it to a handler object, writes one response to a binary output stream, and returns ``accepted(Request, Response)`` when the exchange completed with a valid WebSocket opening-handshake response. Malformed requests and non-upgrade responses are written to the stream and reported as ``rejected(Response)``. Clean end-of-file before any bytes are read is reported as ``end_of_file``.',
		argnames is ['Input', 'Output', 'Handler', 'Outcome'],
		exceptions is [
			'``Handler`` does not conform to the HTTP handler protocol' - domain_error(http_handler_protocol, 'Handler'),
			'``Output`` is invalid for the delegated HTTP response generator' - domain_error(http_sink, stream('Output')),
			'The generated response is not a valid normalized HTTP response term' - domain_error(http_response, 'Response'),
			'The response body file range is outside the file contents' - domain_error(http_body_file_range, file('File', 'Offset', 'Length'))
		]
	]).

	:- public(accept_sse/3).
	:- mode(accept_sse(+compound, --compound, +list), one_or_error).
	:- info(accept_sse/3, [
		comment is 'Validates a normalized Server-Sent Events request and builds a matching streamed ``200`` ``text/event-stream`` response with an empty declared body. The response headers and body are written by ``serve_sse/4`` without Content-Length or Transfer-Encoding framing so that the caller can continue writing an indeterminate-length event stream on the same connection.',
		argnames is ['Request', 'Response', 'Options'],
		exceptions is [
			'``Options`` contains an invalid SSE acceptance option' - domain_error(http_server_core_sse_option, 'Option'),
			'``Options`` contains reserved SSE response headers' - domain_error(http_server_core_sse_headers, 'Headers'),
			'``Request`` is not a valid normalized SSE request' - domain_error(http_server_core_sse_request, 'Request'),
			'The generated SSE response is not a valid normalized HTTP response term' - domain_error(http_response, 'Response')
		]
	]).

	:- public(serve_sse/4).
	:- mode(serve_sse(+stream, +stream, +object_identifier, --compound), one_or_error).
	:- info(serve_sse/4, [
		comment is 'Reads one request from a binary input stream, dispatches it to a handler object, writes one response to a binary output stream, and returns ``accepted(Request, Response)`` when the exchange completed with a valid streamed ``200`` ``text/event-stream`` response. Malformed requests and non-streaming responses are written to the stream and reported as ``rejected(Response)``. Clean end-of-file before any bytes are read is reported as ``end_of_file``.',
		argnames is ['Input', 'Output', 'Handler', 'Outcome'],
		exceptions is [
			'``Handler`` does not conform to the HTTP handler protocol' - domain_error(http_handler_protocol, 'Handler'),
			'``Output`` is invalid for the delegated HTTP response generator' - domain_error(http_sink, stream('Output')),
			'The generated response is not a valid normalized HTTP response term' - domain_error(http_response, 'Response'),
			'The response cannot be serialized as wire bytes' - representation_error(byte)
		]
	]).

	:- uses(list, [
		append/2, append/3, length/2, member/2, memberchk/2, reverse/2, valid/1 as proper_list/1
	]).

	:- uses(http_websocket_handshake, [
		websocket_accept/2
	]).

	accept_websocket(Request, Response, Options) :-
		parse_accept_websocket_options(Options, Headers, Properties0, ProtocolOption),
		validate_accept_websocket_headers(Headers),
		validate_accept_websocket_properties(Properties0),
		validate_websocket_request(Request, Version, Key, OfferedProtocols),
		select_websocket_protocol(ProtocolOption, OfferedProtocols, SelectedProtocol),
		websocket_accept(Key, Accept),
		websocket_response_properties(Properties0, Accept, SelectedProtocol, Properties),
		http_core::response(Version, status(101, 'Switching Protocols'), Headers, empty, Properties, Response).

	accept_sse(Request, Response, Options) :-
		parse_accept_sse_options(Options, Headers0, Properties),
		validate_accept_sse_headers(Headers0),
		validate_sse_request(Request, Version),
		sse_response_headers(Headers0, Headers),
		http_core::response(Version, status(200, 'OK'), Headers, empty, Properties, Response).

	read_request(Input, Request) :-
		read_line_bytes(Input, line(LineBytes)),
		read_header_block(Input, HeaderBytes, Headers),
		read_request_body(Input, Headers, BodyBytes, Trailers, WireBody),
		(	http_core::parse_request_line(codes(LineBytes), RequestLine),
			http_core(_Representation_)::parse_request(parts(RequestLine, Headers, BodyBytes, Trailers), Request) ->
			true
		;	append([LineBytes, [0'\r,0'\n], HeaderBytes, [0'\r,0'\n]| WireBody], Bytes),
			domain_error(http_request_stream, malformed_request(Bytes))
		).

	write_response(Output, Response) :-
		http_core::body(Response, content(_, stream(Producer, State))),
		!,
		response_stream_step(write_response_head(Output, Response), Producer, State),
		(	response_uses_chunked_wire_body(Response) ->
			Framing = chunked
		;	Framing = close_delimited
		),
		write_response_stream(Output, Response, Framing, Producer, State).
	write_response(Output, Response) :-
		file_backed_response(Response, File, Offset, Length),
		\+ response_uses_chunked_wire_body(Response),
		!,
		http_core::generate_response_headers(stream(Output), Response),
		write_file_bytes(Output, File, Offset, Length),
		flush_output(Output).
	write_response(Output, Response) :-
		http_core(_Representation_)::generate_response(stream(Output), Response),
		flush_output(Output).

	dispatch(Handler, Request, Response) :-
		validate_handler(Handler),
		http_core::version(Request, Version),
		(	catch(Handler::handle(Request, Candidate), _, fail) ->
			validate_handler_response(Version, Candidate, Response)
		;	internal_server_error_response(Version, Response)
		).

	validate_handler_response(Version, Candidate, Response) :-
		(	http_core::is_response(Candidate) ->
			Response = Candidate
		;	http_core::close_replaced_response(Candidate, none),
			internal_server_error_response(Version, Response)
		).

	serve(Input, Output, Handler) :-
		validate_handler(Handler),
		try_read_request(Input, Result),
		(	Result = request(Request) ->
			dispatch(Handler, Request, Response),
			write_response_for_request(Output, Request, Response)
		;	Result = error(Response),
			write_response(Output, Response)
		).

	serve_connection(Input, Output, Handler) :-
		validate_handler(Handler),
		serve_connection_loop(Input, Output, Handler).

	serve_websocket(Input, Output, Handler, Outcome) :-
		validate_handler(Handler),
		try_read_request(Input, Result),
		serve_websocket_result(Result, Output, Handler, Outcome).

	serve_sse(Input, Output, Handler, Outcome) :-
		validate_handler(Handler),
		try_read_request(Input, Result),
		serve_sse_result(Result, Output, Handler, Outcome).

	parse_accept_websocket_options(Options, Headers, Properties, ProtocolOption) :-
		check_accept_websocket_options(Options),
		accept_websocket_option(Options, headers, [], Headers),
		accept_websocket_option(Options, properties, [], Properties),
		accept_websocket_option(Options, protocol, none, ProtocolOption).

	accept_websocket_option([], _Name, Default, Default).
	accept_websocket_option([Option| _Options], Name, _Default, Value) :-
		Option =.. [Name, Value],
		!.
	accept_websocket_option([_Option| Options], Name, Default, Value) :-
		accept_websocket_option(Options, Name, Default, Value).

	check_accept_websocket_options([]).
	check_accept_websocket_options([Option| Options]) :-
		check_accept_websocket_option(Option),
		check_accept_websocket_options(Options).

	check_accept_websocket_option(headers(Headers)) :-
		proper_list(Headers),
		!.
	check_accept_websocket_option(properties(Properties)) :-
		proper_list(Properties),
		!.
	check_accept_websocket_option(protocol(Protocol)) :-
		atom(Protocol),
		!.
	check_accept_websocket_option(Option) :-
		domain_error(http_server_core_websocket_option, Option).

	validate_accept_websocket_headers(Headers) :-
		(	member(Name-_, Headers),
			member(Name, [connection, upgrade, sec_websocket_key, sec_websocket_version, sec_websocket_accept, sec_websocket_protocol, sec_websocket_extensions]) ->
			domain_error(http_server_core_websocket_headers, Headers)
		;	true
		).

	validate_accept_websocket_properties(Properties) :-
		(	member(Property, Properties),
			functor(Property, Functor, _Arity),
			member(Functor, [connection, upgrade, websocket_key, websocket_version, websocket_accept, websocket_protocol, websocket_extensions]) ->
			domain_error(http_server_core_websocket_properties, Properties)
		;	true
		).

	validate_websocket_request(Request, Version, Key, OfferedProtocols) :-
		(	valid_websocket_request(Request, Version, Key, OfferedProtocols) ->
			true
		;	domain_error(http_server_core_websocket_request, Request)
		).

	valid_websocket_request(Request, Version, Key, OfferedProtocols) :-
		http_core::method(Request, get),
		http_core::version(Request, Version),
		websocket_http_version(Version),
		websocket_host_header(Request),
		http_core::body(Request, empty),
		^^message_connection_tokens(Request, ConnectionTokens),
		memberchk(upgrade, ConnectionTokens),
		message_upgrade_tokens(Request, UpgradeTokens),
		memberchk(websocket, UpgradeTokens),
		message_websocket_key(Request, Key),
		message_websocket_version(Request, 13),
		(	message_websocket_protocols(Request, OfferedProtocols) ->
			true
		;	OfferedProtocols = []
		).

	websocket_host_header(Request) :-
		(	http_core::property(Request, host(_Host)) ->
			true
		;	http_core::property(Request, host(_Host, _Port)) ->
			true
		;	http_core::header(Request, host, host(_Host))
		;	http_core::header(Request, host, host(_Host, _Port))
		).

	websocket_http_version(Version) :-
		Version == http(1, 1),
		!.

	select_websocket_protocol(none, _OfferedProtocols, none) :-
		!.
	select_websocket_protocol(Protocol, OfferedProtocols, Protocol) :-
		OfferedProtocols \== [],
		member(Protocol, OfferedProtocols),
		!.
	select_websocket_protocol(Protocol, _OfferedProtocols, _SelectedProtocol) :-
		domain_error(http_server_core_websocket_protocol, Protocol).

	websocket_response_properties(Properties0, Accept, none, [connection([upgrade]), upgrade([websocket]), websocket_accept(Accept)| Properties0]) :-
		!.
	websocket_response_properties(Properties0, Accept, Protocol, [connection([upgrade]), upgrade([websocket]), websocket_accept(Accept), websocket_protocol([Protocol])| Properties0]) :-
		Protocol \== none.

	message_upgrade_tokens(Message, Tokens) :-
		(	http_core::property(Message, upgrade(Tokens)) ->
			true
		;	http_core::header(Message, upgrade, Tokens)
		),
		!.

	message_websocket_key(Message, Key) :-
		(	^^message_header_values(Message, sec_websocket_key, Values), Values \== [] ->
			Values = [Key]
		;	http_core::property(Message, websocket_key(Key)) ->
			true
		;	http_core::header(Message, sec_websocket_key, Key)
		),
		!.

	message_websocket_version(Message, Version) :-
		(	http_core::property(Message, websocket_version(Version)) ->
			true
		;	http_core::header(Message, sec_websocket_version, Version)
		),
		!.

	message_websocket_protocols(Message, Protocols) :-
		(	http_core::property(Message, websocket_protocol(Protocols)) ->
			true
		;	http_core::header(Message, sec_websocket_protocol, Protocols)
		),
		!.

	message_response_websocket_protocols(Message, Protocols) :-
		(	^^message_header_values(Message, sec_websocket_protocol, Values), Values \== [] ->
			Values = [Protocols]
		;	http_core::property(Message, websocket_protocol(Protocols))
		),
		!.

	response_websocket_protocol_present(Message) :-
		^^message_header_values(Message, sec_websocket_protocol, Values),
		Values \== [],
		!.
	response_websocket_protocol_present(Message) :-
		http_core::property(Message, websocket_protocol(_Protocols)).

	serve_websocket_result(end_of_file, _Output, _Handler, end_of_file).
	serve_websocket_result(error(Response), Output, _Handler, rejected(Response)) :-
		write_response(Output, Response).
	serve_websocket_result(request(Request), Output, Handler, Outcome) :-
		dispatch_websocket(Handler, Request, Response),
		write_response_for_request(Output, Request, Response),
		(	valid_websocket_upgrade_response(Request, Response) ->
			Outcome = accepted(Request, Response)
		;	Outcome = rejected(Response)
		).

	dispatch_websocket(Handler, Request, Response) :-
		validate_handler(Handler),
		http_core::version(Request, Version),
		catch(
			(	Handler::handle(Request, Candidate),
				validate_handler_response(Version, Candidate, Response)
			),
			Error,
			(	websocket_handler_error_response(Error, Request, Response) ->
				true
			;	internal_server_error_response(Version, Response)
			)
		).

	websocket_handler_error_response(error(domain_error(http_server_core_websocket_request, Request), _Context), _OriginalRequest, Response) :-
		unsupported_websocket_version(Request),
		!,
		upgrade_required_response(Response).
	websocket_handler_error_response(error(domain_error(http_server_core_websocket_request, _Request), _Context), _OriginalRequest, Response) :-
		bad_request_response(http_server_core_websocket_request, Response).

	unsupported_websocket_version(Request) :-
		message_websocket_version(Request, Version),
		Version =\= 13.

	upgrade_required_response(Response) :-
		error_body('Upgrade Required', Body),
		http_core::response(http(1, 1), status(426, 'Upgrade Required'), [], Body, [websocket_version(13)], Response).

	parse_accept_sse_options(Options, Headers, Properties) :-
		check_accept_sse_options(Options),
		accept_sse_option(Options, headers, [], Headers),
		accept_sse_option(Options, properties, [], Properties).

	accept_sse_option([], _Name, Default, Default).
	accept_sse_option([Option| _Options], Name, _Default, Value) :-
		Option =.. [Name, Value],
		!.
	accept_sse_option([_Option| Options], Name, Default, Value) :-
		accept_sse_option(Options, Name, Default, Value).

	check_accept_sse_options([]).
	check_accept_sse_options([Option| Options]) :-
		check_accept_sse_option(Option),
		check_accept_sse_options(Options).

	check_accept_sse_option(headers(Headers)) :-
		proper_list(Headers),
		!.
	check_accept_sse_option(properties(Properties)) :-
		proper_list(Properties),
		!.
	check_accept_sse_option(Option) :-
		domain_error(http_server_core_sse_option, Option).

	validate_accept_sse_headers(Headers) :-
		(	member(Name-_, Headers),
			member(Name, [content_type, cache_control]) ->
			domain_error(http_server_core_sse_headers, Headers)
		;	true
		).

	validate_sse_request(Request, Version) :-
		(	valid_sse_request(Request, Version) ->
			true
		;	domain_error(http_server_core_sse_request, Request)
		).

	valid_sse_request(Request, Version) :-
		http_core::method(Request, get),
		http_core::version(Request, Version),
		sse_http_version(Version).

	sse_http_version(http(1, 1)) :-
		!.

	sse_response_headers(Headers0, [content_type-media_type('text/event-stream', [charset-'UTF-8']), cache_control-'no-cache'| Headers0]).

	serve_sse_result(end_of_file, _Output, _Handler, end_of_file).
	serve_sse_result(error(Response), Output, _Handler, rejected(Response)) :-
		write_response(Output, Response).
	serve_sse_result(request(Request), Output, Handler, Outcome) :-
		dispatch_sse(Handler, Request, Response),
		(	valid_sse_accept_response(Response) ->
			write_sse_response(Output, Response),
			Outcome = accepted(Request, Response)
		;	write_response_for_request(Output, Request, Response),
			Outcome = rejected(Response)
		).

	dispatch_sse(Handler, Request, Response) :-
		validate_handler(Handler),
		http_core::version(Request, Version),
		catch(
			(	Handler::handle(Request, Candidate),
				validate_handler_response(Version, Candidate, Response)
			),
			Error,
			(	sse_handler_error_response(Error, Response) ->
				true
			;	internal_server_error_response(Version, Response)
			)
		).

	sse_handler_error_response(error(domain_error(http_server_core_sse_request, _Request), _Context), Response) :-
		bad_request_response(http_server_core_sse_request, Response).

	valid_sse_accept_response(Response) :-
		http_core::status(Response, status(200, _ReasonPhrase)),
		http_core::body(Response, empty),
		http_core::header(Response, content_type, media_type('text/event-stream', _Parameters)).

	write_sse_response(Output, Response) :-
		Response = response(Version, Status, Headers, _Body, _Properties),
		http_core::generate_status_line(codes(StatusLineCodes), status_line(Version, Status)),
		http_core::generate_headers(codes(HeaderCodes), Headers),
		append(StatusLineCodes, HeaderCodes, PrefixCodes),
		append(PrefixCodes, [0'\r, 0'\n], Bytes),
		(	type::valid(list(byte), Bytes) ->
			true
		;	representation_error(byte)
		),
		write_bytes(Bytes, Output),
		flush_output(Output).

	valid_websocket_upgrade_response(Request, Response) :-
		http_core::status(Response, status(101, _ReasonPhrase)),
		http_core::body(Response, empty),
		^^message_connection_tokens(Response, ConnectionTokens),
		memberchk(upgrade, ConnectionTokens),
		message_upgrade_tokens(Response, UpgradeTokens),
		memberchk(websocket, UpgradeTokens),
		message_websocket_key(Request, Key),
		websocket_accept(Key, Accept),
		message_websocket_accept(Response, Accept),
		\+ message_websocket_extensions(Response, _Extensions),
		valid_websocket_protocol_response(Request, Response).

	valid_websocket_protocol_response(Request, Response) :-
		message_websocket_protocols(Request, OfferedProtocols),
		!,
		(	message_response_websocket_protocols(Response, [SelectedProtocol]) ->
			memberchk(SelectedProtocol, OfferedProtocols)
		;	\+ response_websocket_protocol_present(Response)
		).
	valid_websocket_protocol_response(_Request, Response) :-
		\+ response_websocket_protocol_present(Response).

	message_websocket_accept(Message, Accept) :-
		(	^^message_header_values(Message, sec_websocket_accept, Values), Values \== [] ->
			Values = [Accept]
		;	http_core::property(Message, websocket_accept(Accept)) ->
			true
		;	http_core::header(Message, sec_websocket_accept, Accept)
		),
		!.

	message_websocket_extensions(Message, Extensions) :-
		(	http_core::property(Message, websocket_extensions(Extensions)) ->
			true
		;	http_core::header(Message, sec_websocket_extensions, Extensions)
		),
		!.

	serve_connection_loop(Input, Output, Handler) :-
		try_read_request(Input, Result),
		(	Result == end_of_file ->
			true
		;	Result = error(Response0) ->
			apply_connection_action(close, Response0, Response),
			write_response(Output, Response)
		;	Result = request(Request),
			dispatch(Handler, Request, Response0),
			connection_action(Request, Response0, Action),
			apply_connection_action(Action, Response0, Response),
			write_response_for_request(Output, Request, Response),
			(	Action == keep_alive ->
				serve_connection_loop(Input, Output, Handler)
			;	true
			)
		).

	write_response_for_request(Output, Request, Response) :-
		head_request(Request),
		!,
		(	http_core::body(Response, content(_, stream(Producer, State))) ->
			response_stream_step(write_response_head(Output, Response), Producer, State),
			http_core::close_response_stream(Producer, State)
		;	write_response_head(Output, Response)
		).
	write_response_for_request(Output, _Request, Response) :-
		write_response(Output, Response).

	head_request(Request) :-
		http_core::method(Request, head).

	write_response_head(Output, Response) :-
		http_core::generate_response_headers(stream(Output), Response),
		flush_output(Output).

	try_read_request(Input, Result) :-
		catch(
			(	read_request(Input, Request) ->
				Result = request(Request)
			;	Result = end_of_file
			),
			Error,
			request_read_error(Error, Result)
		).

	request_read_error(error(domain_error(http_request_stream, unexpected_end_of_file), _), end_of_file) :-
		!.
	request_read_error(Error, error(Response)) :-
		bad_request_response(Error, Response).

	connection_action(_Request, Response, upgrade) :-
		switching_protocols_response(Response),
		!.

	connection_action(_Request, Response, close) :-
		^^message_has_connection_token(Response, close),
		!.
	connection_action(_Request, Response, close) :-
		http_core::body(Response, content(_, stream(_, _))),
		\+ response_uses_chunked_wire_body(Response),
		!.
	connection_action(Request, _Response, keep_alive) :-
		request_keep_alive(Request),
		!.
	connection_action(_Request, _Response, close).

	request_keep_alive(Request) :-
		^^request_persistent(Request).

	switching_protocols_response(Response) :-
		http_core::status(Response, status(101, _ReasonPhrase)).

	apply_connection_action(upgrade, Response, Response) :-
		!.

	apply_connection_action(Action, Response0, Response) :-
		Response0 = response(Version, _Status, _Headers, _Body, _Properties),
		^^message_connection_tokens(Response0, Tokens0),
		remove_persistence_tokens(Tokens0, Tokens1),
		connection_action_tokens(Action, Version, Tokens1, Tokens),
		rewrite_response_connection_tokens(Response0, Tokens, Response).

	connection_action_tokens(keep_alive, Version, Tokens0, Tokens) :-
		(	^^version_persistent_by_default(Version) ->
			Tokens = Tokens0
		;	ensure_token('keep-alive', Tokens0, Tokens)
		).
	connection_action_tokens(close, Version, Tokens0, Tokens) :-
		(	^^version_persistent_by_default(Version) ->
			ensure_token(close, Tokens0, Tokens)
		;	Tokens = Tokens0
		).

	remove_persistence_tokens([], []).
	remove_persistence_tokens([close| Tokens], FilteredTokens) :-
		!,
		remove_persistence_tokens(Tokens, FilteredTokens).
	remove_persistence_tokens(['keep-alive'| Tokens], FilteredTokens) :-
		!,
		remove_persistence_tokens(Tokens, FilteredTokens).
	remove_persistence_tokens([Token| Tokens], [Token| FilteredTokens]) :-
		remove_persistence_tokens(Tokens, FilteredTokens).

	ensure_token(Token, Tokens, Tokens) :-
		member(Token, Tokens),
		!.
	ensure_token(Token, Tokens0, Tokens) :-
		append(Tokens0, [Token], Tokens).

	rewrite_response_connection_tokens(response(Version, Status, Headers0, Body, Properties0), Tokens, Response) :-
		remove_connection_headers(Headers0, Headers),
		remove_connection_properties(Properties0, Properties1),
		(	Tokens == [] ->
			Properties = Properties1
		;	Properties = [connection(Tokens)| Properties1]
		),
		http_core::response(Version, Status, Headers, Body, Properties, Response).

	remove_connection_headers(Headers, FilteredHeaders) :-
		remove_connection_headers(Headers, [], ReversedHeaders),
		reverse(ReversedHeaders, FilteredHeaders).

	remove_connection_headers([], Headers, Headers).
	remove_connection_headers([connection-_Tokens| Headers], Acc, FilteredHeaders) :-
		!,
		remove_connection_headers(Headers, Acc, FilteredHeaders).
	remove_connection_headers([Header| Headers], Acc, FilteredHeaders) :-
		remove_connection_headers(Headers, [Header| Acc], FilteredHeaders).

	remove_connection_properties(Properties, FilteredProperties) :-
		remove_connection_properties(Properties, [], ReversedProperties),
		reverse(ReversedProperties, FilteredProperties).

	remove_connection_properties([], Properties, Properties).
	remove_connection_properties([connection(_Tokens)| Properties], Acc, FilteredProperties) :-
		!,
		remove_connection_properties(Properties, Acc, FilteredProperties).
	remove_connection_properties([Property| Properties], Acc, FilteredProperties) :-
		remove_connection_properties(Properties, [Property| Acc], FilteredProperties).

	read_header_block(Input, HeaderBytes, Headers) :-
		read_header_block_bytes(Input, HeaderBytes, []),
		http_core::parse_headers(codes(HeaderBytes), Headers).

	read_header_block_bytes(Input, Bytes0, Bytes) :-
		read_line_bytes(Input, LineResult),
		(	LineResult == end_of_file ->
			domain_error(http_request_stream, unexpected_end_of_file)
		;	LineResult = line(LineBytes),
			read_header_block_line(Input, LineBytes, Bytes0, Bytes)
		).

	read_header_block_line(_Input, [], Bytes, Bytes) :-
		!.
	read_header_block_line(Input, LineBytes, Bytes0, Bytes) :-
		append(LineBytes, [0'\r,0'\n| Bytes1], Bytes0),
		read_header_block_bytes(Input, Bytes1, Bytes).

	read_request_body(Input, Headers, BodyBytes, Trailers, WireBody) :-
		(	member(transfer_encoding-Encodings, Headers) ->
			read_transfer_body(Input, Encodings, BodyBytes, Trailers, WireBody)
		;	member(content_length-Length, Headers) ->
			read_exact_bytes(Input, Length, BodyBytes),
			Trailers = [],
			WireBody = [BodyBytes]
		;	BodyBytes = [],
			Trailers = [],
			WireBody = []
		).

	read_transfer_body(Input, [chunked], BodyBytes, Trailers, WireBody) :-
		!,
		read_chunks(Input, Chunks, Trailers, WireBody),
		append(Chunks, BodyBytes).
	read_transfer_body(_Input, Encodings, _BodyBytes, _Trailers, _WireBody) :-
		domain_error(http_request_stream, unsupported_transfer_encoding(Encodings)).

	read_chunks(Input, Chunks, Trailers, WireBody) :-
		(	read_line_bytes(Input, line(SizeLineBytes)) ->
			true
		;	domain_error(http_request_stream, unexpected_end_of_file)
		),
		(	http_core::parse_chunk_size_line(SizeLineBytes, Size) ->
			true
		;	domain_error(http_request_stream, malformed_chunk_size(SizeLineBytes))
		),
		% Keep the original framing in pieces for diagnostics without copying the payload.
		WireBody = [SizeLineBytes, [0'\r,0'\n]| Remainder],
		(	Size =:= 0 ->
			Chunks = [],
			read_header_block(Input, TrailerBytes, Trailers),
			Remainder = [TrailerBytes, [0'\r,0'\n]]
		;	read_exact_bytes(Input, Size, Chunk),
			read_crlf(Input),
			Chunks = [Chunk| Rest],
			Remainder = [Chunk, [0'\r,0'\n]| Next],
			read_chunks(Input, Rest, Trailers, Next)
		).

	read_exact_bytes(Input, Length, Bytes) :-
		integer(Length),
		Length >= 0,
		!,
		read_exact_bytes(Input, Length, Bytes, []).
	read_exact_bytes(_Input, Length, _Bytes) :-
		domain_error(non_negative_integer, Length).

	read_exact_bytes(_Input, 0, Bytes, Bytes) :-
		!.
	read_exact_bytes(Input, Length, [Byte| Bytes0], Bytes) :-
		get_byte(Input, Byte),
		(	Byte =:= -1 ->
			domain_error(http_request_stream, unexpected_end_of_file)
		;	NextLength is Length - 1,
			read_exact_bytes(Input, NextLength, Bytes0, Bytes)
		).

	read_crlf(Input) :-
		get_byte(Input, CarriageReturn),
		get_byte(Input, LineFeed),
		(	(CarriageReturn =:= -1; LineFeed =:= -1) ->
			domain_error(http_request_stream, unexpected_end_of_file)
		;	CarriageReturn =:= 0'\r,
			LineFeed =:= 0'\n ->
			true
		;	domain_error(http_request_stream, invalid_line_ending(CarriageReturn, LineFeed))
		).

	read_line_bytes(Input, Result) :-
		get_byte(Input, Byte),
		(	Byte =:= -1 ->
			Result = end_of_file
		;	read_line_bytes(Input, Byte, [], Result)
		).

	read_line_bytes(_Input, -1, _Acc, _Result) :-
		domain_error(http_request_stream, unexpected_end_of_file).
	read_line_bytes(Input, Byte, Acc, Result) :-
		(	Byte =:= 0'\r ->
			get_byte(Input, NextByte),
			(	NextByte =:= -1 ->
				domain_error(http_request_stream, unexpected_end_of_file)
			;	NextByte =:= 0'\n ->
				reverse(Acc, Bytes),
				Result = line(Bytes)
			;	domain_error(http_request_stream, invalid_line_ending(Byte, NextByte))
			)
		;	Byte =:= 0'\n ->
			domain_error(http_request_stream, bare_line_feed)
		;	get_byte(Input, NextByte),
			read_line_bytes(Input, NextByte, [Byte| Acc], Result)
		).

	file_backed_response(Response, File, Offset, Length) :-
		http_core::body(Response, content(_MediaType, file(File, Offset, Length))).

	response_uses_chunked_wire_body(Response) :-
		http_core::property(Response, transfer_encoding([chunked])),
		!.
	response_uses_chunked_wire_body(Response) :-
		% HTTP validation accepts only chunked coding, in either text or token-list form.
		http_core::header(Response, transfer_encoding, _).

	write_response_stream(Output, Response, Framing, Producer, State) :-
		response_stream_step(Producer::next_chunk(State, Result), Producer, State),
		(	Result == end_of_file ->
			response_stream_step(finish_response_stream(Output, Response, Framing), Producer, State),
			http_core::close_response_stream(Producer, State)
		;	nonvar(Result), Result = chunk(Bytes, NextState) ->
			response_stream_step(write_response_chunk(Output, Framing, Bytes), Producer, NextState),
			write_response_stream(Output, Response, Framing, Producer, NextState)
		;	response_stream_step(domain_error(http_response_stream_chunk, Result), Producer, State)
		).

	:- meta_predicate(response_stream_step(0, *, *)).

	response_stream_step(Goal, Producer, State) :-
		catch(
			(	call(Goal) ->
				true
			;	domain_error(http_response_stream_chunk, Producer)
			),
			Error,
			(	catch(http_core::close_response_stream(Producer, State), _, true),
				throw(Error)
			)
		).

	write_response_chunk(_Output, _Framing, Bytes) :-
		Bytes == [],
		!.
	write_response_chunk(Output, Framing, Bytes) :-
		(	nonvar(Bytes), proper_list(Bytes) ->
			write_framed_response_chunk(Output, Framing, Bytes),
			flush_output(Output)
		;	domain_error(http_response_stream_chunk, Bytes)
		).

	write_framed_response_chunk(Output, chunked, Bytes) :-
		!,
		length(Bytes, Length),
		http_core::generate_chunk_size_line(Length, Line),
		write_bytes(Line, Output),
		write_bytes(Bytes, Output),
		write_bytes([0'\r, 0'\n], Output).
	write_framed_response_chunk(Output, close_delimited, Bytes) :-
		write_bytes(Bytes, Output).

	finish_response_stream(Output, Response, chunked) :-
		!,
		(	http_core::property(Response, trailers(Trailers)) ->
			http_core::generate_headers(codes(TrailerBytes), Trailers)
		;	TrailerBytes = []
		),
		write_bytes([0'0, 0'\r, 0'\n| TrailerBytes], Output),
		write_bytes([0'\r, 0'\n], Output),
		flush_output(Output).
	finish_response_stream(_Output, _Response, close_delimited).

	write_file_bytes(Output, File, Offset, Length) :-
		open(File, read, Input, [type(binary)]),
		catch(
			(	skip_file_bytes(Input, Offset, file(File, Offset, Length)),
				copy_file_bytes(Input, Output, Length, file(File, Offset, Length))
			),
			Error,
			(close(Input), throw(Error))
		),
		close(Input).

	skip_file_bytes(_Input, 0, _FileBody) :-
		!.
	skip_file_bytes(Input, Remaining, FileBody) :-
		get_byte(Input, Byte),
		(	Byte =:= -1 ->
			domain_error(http_body_file_range, FileBody)
		;	NextRemaining is Remaining - 1,
			skip_file_bytes(Input, NextRemaining, FileBody)
		).

	copy_file_bytes(_Input, _Output, 0, _FileBody) :-
		!.
	copy_file_bytes(Input, Output, Remaining, FileBody) :-
		get_byte(Input, Byte),
		(	Byte =:= -1 ->
			domain_error(http_body_file_range, FileBody)
		;	put_byte(Output, Byte),
			NextRemaining is Remaining - 1,
			copy_file_bytes(Input, Output, NextRemaining, FileBody)
		).

	write_bytes([], _Output).
	write_bytes([Byte| Bytes], Output) :-
		put_byte(Output, Byte),
		write_bytes(Bytes, Output).

	validate_handler(Handler) :-
		(	conforms_to_protocol(Handler, http_handler_protocol) ->
			true
		;	domain_error(http_handler_protocol, Handler)
		).

	bad_request_response(_Error, Response) :-
		error_response(http(1, 1), 400, 'Bad Request', 'Bad Request', Response).

	internal_server_error_response(Version, Response) :-
		error_response(Version, 500, 'Internal Server Error', 'Internal Server Error', Response).

	error_response(Version, Code, Reason, Message, Response) :-
		error_body(Message, Body),
		http_core::response(Version, status(Code, Reason), [], Body, [], Response).

	error_body(Message, content('text/plain', text(Text))) :-
		^^validate_text_representation(_Representation_),
		string(_Representation_)::atom_string(Message, Text).

:- end_object.


:- object(http_server_core,
	extends(http_server_core(atom))).

	:- info([
		version is 1:2:2,
		author is 'Paulo Moura',
		date is 2026-12-17,
		comment is 'Stream-based HTTP server predicates using atoms for decoded body text.'
	]).

:- end_object.
