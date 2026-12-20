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


:- protocol(http_sse_service_handler_protocol).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Protocol implemented by callback-driven http_sse client and server session handlers.'
	]).

	:- public(handle/2).
	:- mode(handle(+compound, -atom), one).
	:- info(handle/2, [
		comment is 'Called by ``open_session/4-5`` for each event dispatched on a client session, in arrival order. ``Continue`` must be unified with ``continue`` to keep listening for further events (reconnecting with the last received event id if the connection drops) or with ``stop`` to end the session.',
		argnames is ['Event', 'Continue']
	]).

	:- public(next/4).
	:- mode(next(+term, -term, -list, -atom), one).
	:- info(next/4, [
		comment is 'Returns the next batch of outbound SSE records for ``serve_once/5-6`` or a body built using ``response_body/3``. The initial state is ``[]`` for ``serve_once/5-6``. ``Messages`` must be a list of terms valid for ``send/2``. Set ``Continue`` to ``continue`` to write the records and request another batch with the updated state, or to ``stop`` to write the records and finish the response.',
		argnames is ['State0', 'State', 'Messages', 'Continue']
	]).

	:- public(close_stream/1).
	:- mode(close_stream(+term), one_or_error).
	:- info(close_stream/1, [
		comment is 'Optional cleanup callback for deferred bodies built using ``response_body/3``. Releases resources held by the latest handler state when the HTTP response finishes, aborts, or is discarded. May receive the initial state, including for HEAD.',
		argnames is ['State']
	]).

:- end_protocol.


:- object(http_sse(_Representation_),
	implements(http_response_stream_protocol),
	imports((options, http_text_helpers))).

	:- info([
		version is 1:4:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'High-level Server-Sent Events (SSE) predicates for opening client connections, accepting server connections, exchanging events, and running common client and server session loops.',
		parameters is [
			'Representation' - 'Representation of event data and outbound comments. Valid values are atom, chars, and codes.'
		],
		see_also is [http_sse_service_handler_protocol]
	]).

	% direct API

	:- public(open/2).
	:- mode(open(+atom, --compound), one_or_error).
	:- info(open/2, [
		comment is 'Opens a client SSE connection to the given absolute ``http://`` or ``https://`` URL and returns an opaque handle managed by this object. Equivalent to ``open/3`` with an empty options list.',
		argnames is ['URL', 'SSE'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is neither a variable nor a supported absolute SSE URL' - domain_error(http_client_sse_url, 'URL'),
			'``URL`` is a supported absolute SSE URL but uses an unsupported SSE scheme' - domain_error(http_client_sse_scheme, 'Scheme'),
			'The SSE server response is not a ``200`` ``text/event-stream`` response' - domain_error(http_client_sse_response, 'Response')
		]
	]).

	:- public(open/3).
	:- mode(open(+atom, --compound, +list), one_or_error).
	:- info(open/3, [
		comment is 'Opens a client SSE connection to the given URL and returns an opaque handle. The ``transport/1`` option selects the transport, with ``transport(default)`` deriving it from the URL scheme (``http`` uses ``http_socket_transport`` and ``https`` uses ``http_process_transport``). The ``max_field_length/1`` option bounds the length, in bytes, of any single field line read from the connection (default ``none``, meaning unbounded). Remaining options, including ``headers/1``, ``query/1``, ``version/1``, ``connection_options/1``, and ``last_event_id/1`` (used to populate an initial ``Last-Event-ID`` request header and the handle ``last_event_id/1`` property), are forwarded to ``http_client::open_sse/4``.',
		argnames is ['URL', 'SSE', 'Options'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is neither a variable nor a supported absolute SSE URL' - domain_error(http_client_sse_url, 'URL'),
			'``URL`` is a supported absolute SSE URL but uses an unsupported SSE scheme' - domain_error(http_client_sse_scheme, 'Scheme'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'The SSE server response is not a ``200`` ``text/event-stream`` response' - domain_error(http_client_sse_response, 'Response'),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(open/5).
	:- mode(open(+atom, +atom, +compound, --compound, +list), one_or_error).
	:- info(open/5, [
		comment is 'Opens a client SSE connection using the specified HTTP method and request body. Uses the same options as open/3 and also accepts request properties.',
		argnames is ['Method', 'URL', 'Body', 'SSE', 'Options'],
		exceptions is [
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(parse_event/2).
	:- mode(parse_event(+text, --compound), zero_or_one).
	:- info(parse_event/2, [
		comment is 'Parses one complete SSE event from text in the configured representation. Fails if the text dispatches no event or contains bytes after the event.',
		argnames is ['Text', 'Event']
	]).

	:- public(generate_event/2).
	:- mode(generate_event(+compound, --text), one_or_error).
	:- info(generate_event/2, [
		comment is 'Generates one SSE record as text in the configured representation using the same event forms as send/2.',
		argnames is ['Event', 'Text']
	]).

	:- public(response_body/3).
	:- mode(response_body(+object_identifier, +term, --compound), one_or_error).
	:- info(response_body/3, [
		comment is 'Builds a deferred ``text/event-stream`` response body. The given handler is called only while the HTTP server is writing the body. For HTTP/1.1, construct the response with the ``transfer_encoding([chunked])`` property.',
		argnames is ['Handler', 'InitialState', 'Body']
	]).

	:- public(accept/3).
	:- mode(accept(+compound, --compound, --compound), one_or_error).
	:- info(accept/3, [
		comment is 'Accepts one incoming SSE request on the given listener using the default response policy and returns an opaque server-side handle together with the accepted client information. Equivalent to ``accept/4`` with an empty options list.',
		argnames is ['Listener', 'SSE', 'ClientInfo'],
		exceptions is [
			'The SSE request does not exist' - existence_error(http_socket_transport_sse_request, end_of_file),
			'The SSE request is not a valid normalized SSE request' - domain_error(http_server_core_sse_request, 'Request')
		]
	]).

	:- public(accept/4).
	:- mode(accept(+compound, --compound, --compound, +list), one_or_error).
	:- info(accept/4, [
		comment is 'Accepts one incoming SSE request on the given listener and returns an opaque server-side handle. The ``transport/1`` and ``max_field_length/1`` options are interpreted as in ``open/3``. The ``retry/1`` option (default ``none``), when not ``none``, writes a ``retry(Milliseconds)`` record, as accepted by ``send/2``, immediately after acceptance, before returning; this is equivalent to, but saves, a first call to ``send_retry/2``. Remaining options, including ``headers/1`` (extra response headers) and ``properties/1`` (extra response properties), are forwarded to ``http_server_core::accept_sse/3``.',
		argnames is ['Listener', 'SSE', 'ClientInfo', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'``Options`` contains reserved SSE response headers' - domain_error(http_server_core_sse_headers, 'Headers'),
			'The SSE request does not exist' - existence_error(http_socket_transport_sse_request, end_of_file),
			'The SSE request is not a valid normalized SSE request' - domain_error(http_server_core_sse_request, 'Request')
		]
	]).

	:- public(send/2).
	:- mode(send(+compound, +term), one_or_error).
	:- info(send/2, [
		comment is 'Writes one outbound SSE record using the opaque handle. Accepts normalized ``event(Type, Data, Id)`` terms (``Type`` and ``Id`` are the atom ``none`` when absent) and the convenience wrappers ``data(Data)``, ``event(Type, Data)``, ``id_data(Id, Data)``, ``comment(Text)``, ``retry(Milliseconds)``, ``json(JSON)``, and ``term(Term)``. Event data and comment text use the selected representation. Equivalent to ``send/3`` with an empty options list.',
		argnames is ['SSE', 'Event'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'``Event`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event')
		]
	]).

	:- public(send/3).
	:- mode(send(+compound, +term, +list), one_or_error).
	:- info(send/3, [
		comment is 'Writes one outbound SSE record using the opaque handle and the given write options. Line endings in event data and comments are normalized to line feeds. The direct API accepts a ``flush(on|off)`` option controlling whether the underlying stream is flushed after writing (default ``on``).',
		argnames is ['SSE', 'Event', 'Options'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'``Event`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option')
		]
	]).

	:- public(receive/2).
	:- mode(receive(+compound, --term), one_or_error).
	:- info(receive/2, [
		comment is 'Reads and dispatches the next SSE event using the opaque handle, following the event stream interpretation algorithm. Comment lines and ``retry`` fields are consumed silently and, for ``retry``, update the handle ``retry/1`` property. Returns ``end_of_file``, and closes and deregisters the handle, when the peer closes the connection before another event is dispatched. Equivalent to ``receive/3`` with an empty options list.',
		argnames is ['SSE', 'Event'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'A field line exceeds the configured maximum length' - domain_error(http_sse_field_length, 'Length'),
			'The event stream contains malformed UTF-8' - syntax_error(http_sse_utf8)
		]
	]).

	:- public(receive/3).
	:- mode(receive(+compound, --term, +list), one_or_error).
	:- info(receive/3, [
		comment is 'Reads the next SSE event using the opaque handle and the given read options. Accepts line feed, carriage return, and carriage return followed by line feed as line endings. The direct API accepts a ``max_field_length(Bytes|none)`` override of the handle default set by ``open/3`` or ``accept/4``.',
		argnames is ['SSE', 'Event', 'Options'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'A field line exceeds the configured maximum length' - domain_error(http_sse_field_length, 'Length'),
			'The event stream contains malformed UTF-8' - syntax_error(http_sse_utf8)
		]
	]).

	:- public(close/1).
	:- mode(close(+compound), one_or_error).
	:- info(close/1, [
		comment is 'Best-effort close of the SSE handle.',
		argnames is ['SSE'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE')
		]
	]).

	:- public(close/2).
	:- mode(close(+compound, +term), one_or_error).
	:- info(close/2, [
		comment is 'Best-effort close of the SSE handle. First attempts to write the given final record, which must be valid for ``send/2``; the handle is closed and deregistered regardless of whether that write succeeds.',
		argnames is ['SSE', 'Event'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``Event`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event')
		]
	]).

	:- public(property/2).
	:- mode(property(+compound, +compound), zero_or_one).
	:- mode(property(+compound, --compound), zero_or_more).
	:- info(property/2, [
		comment is 'Enumerates properties of an open opaque SSE handle. Supported properties are ``role(client|server)``, ``transport(Transport)``, ``response(Response)``, ``connection(Connection)``, ``client_info(ClientInfo)`` (server-side handles only), ``last_event_id(Id|none)``, and ``retry(Milliseconds|none)``.',
		argnames is ['SSE', 'Property']
	]).

	% convenience predicates

	:- public(send_data/2).
	:- mode(send_data(+compound, +text), one_or_error).
	:- info(send_data/2, [
		comment is 'Convenience predicate equivalent to ``send(SSE, data(Data))``.',
		argnames is ['SSE', 'Data'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'``data(Data)`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event')
		]
	]).

	:- public(send_event/3).
	:- mode(send_event(+compound, +atom, +text), one_or_error).
	:- info(send_event/3, [
		comment is 'Convenience predicate equivalent to ``send(SSE, event(Type, Data))``.',
		argnames is ['SSE', 'Type', 'Data'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'``event(Type, Data)`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event')
		]
	]).

	:- public(send_id_data/3).
	:- mode(send_id_data(+compound, +atom, +text), one_or_error).
	:- info(send_id_data/3, [
		comment is 'Convenience predicate equivalent to ``send(SSE, id_data(Id, Data))``.',
		argnames is ['SSE', 'Id', 'Data'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'``send(SSE, id_data(Id, Data))`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event')
		]
	]).

	:- public(send_comment/2).
	:- mode(send_comment(+compound, +text), one_or_error).
	:- info(send_comment/2, [
		comment is 'Sends a comment in the selected text representation. Equivalent to ``send(SSE, comment(Text))``. Commonly used to send an idle keep-alive ping that the peer silently discards.',
		argnames is ['SSE', 'Text'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'``send(SSE, comment(Text))`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event')
		]
	]).

	:- public(send_retry/2).
	:- mode(send_retry(+compound, +integer), one_or_error).
	:- info(send_retry/2, [
		comment is 'Convenience predicate equivalent to ``send(SSE, retry(Milliseconds))``.',
		argnames is ['SSE', 'Milliseconds'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'``send(SSE, retry(Milliseconds))`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event')
		]
	]).

	:- public(send_json/2).
	:- mode(send_json(+compound, +term), one_or_error).
	:- info(send_json/2, [
		comment is 'Convenience predicate that JSON-encodes ``JSON`` and sends it as a data-only event.',
		argnames is ['SSE', 'JSON'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE')
		]
	]).

	:- public(receive_json/2).
	:- mode(receive_json(+compound, --term), one_or_error).
	:- info(receive_json/2, [
		comment is 'Convenience predicate that reads the next dispatched event and JSON-decodes its data.',
		argnames is ['SSE', 'JSON'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'The event data is not valid JSON text' - domain_error(http_sse_json_text, 'Text')
		]
	]).

	:- public(send_term/2).
	:- mode(send_term(+compound, +term), one_or_error).
	:- info(send_term/2, [
		comment is 'Convenience predicate that writes ``Term`` to an atom and sends it as a data-only event.',
		argnames is ['SSE', 'Term'],
		exceptions is [
			'``SSE`` is a variable' - instantiation_error,
			'``SSE`` is neither a variable nor an open opaque SSE handle' - domain_error(http_sse_handle, 'SSE'),
			'``SSE`` is an open opaque SSE handle but refers to a closed opaque SSE handle' - existence_error(http_sse_handle, 'SSE'),
			'``term(Term)`` is not a valid outbound SSE record' - domain_error(http_sse_event, 'Event')
		]
	]).

	:- public(receive_term/2).
	:- mode(receive_term(+compound, --term), one_or_error).
	:- info(receive_term/2, [
		comment is 'Convenience predicate that reads the next dispatched event and reads its data back as a term.',
		argnames is ['SSE', 'Term'],
		exceptions is [
			'The event data does not read back as a term' - domain_error(http_sse_term_text, 'Text')
		]
	]).

	:- public(receive_data/2).
	:- mode(receive_data(+compound, --term), one_or_error).
	:- info(receive_data/2, [
		comment is 'Convenience predicate that reads the next dispatched event and returns just its data.',
		argnames is ['SSE', 'Data'],
		exceptions is [
			'The received record is not a dispatched event' - domain_error(http_sse_event_message, 'Event')
		]
	]).

	% session API

	:- public(open_session/4).
	:- mode(open_session(+atom, +object_identifier, --compound, --compound), one_or_error).
	:- info(open_session/4, [
		comment is 'Convenience wrapper that opens a client SSE connection and runs one callback-driven client session, reconnecting with the last received event id when the connection drops, until the handler signals ``stop`` or reconnection is exhausted. Equivalent to ``open_session/5`` with an empty options list.',
		argnames is ['URL', 'Handler', 'Response', 'State'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is neither a variable nor a supported absolute SSE URL' - domain_error(http_client_sse_url, 'URL'),
			'``URL`` is a supported absolute SSE URL but uses an unsupported SSE scheme' - domain_error(http_client_sse_scheme, 'Scheme'),
			'``Handler`` is a variable' - instantiation_error,
			'``Handler`` is neither a variable nor an existing object' - existence_error(object, 'Handler'),
			'``Handler`` does not conform to ``http_sse_service_handler_protocol``' - domain_error(http_sse_service_handler, 'Handler'),
			'``URL`` is not a supported absolute SSE URL' - domain_error(http_client_sse_url, 'URL'),
			'``URL`` uses an unsupported SSE scheme' - domain_error(http_client_sse_scheme, 'Scheme'),
			'The SSE server response is not a ``200`` ``text/event-stream`` response' - domain_error(http_client_sse_response, 'Response')
		]
	]).

	:- public(open_session/5).
	:- mode(open_session(+atom, +object_identifier, --compound, --compound, +list), one_or_error).
	:- info(open_session/5, [
		comment is 'Convenience wrapper over ``open_session/4`` that also accepts ``reconnect(on|off)`` (default ``on``) and ``max_reconnect_attempts(Count|infinite)`` (default ``infinite``) session loop options, in addition to the direct client options accepted by ``open/3``. Reconnection is attempted immediately, without an inter-attempt delay. ``State`` is unified with ``closed(LastEventId)`` when the session ends.',
		argnames is ['URL', 'Handler', 'Response', 'State', 'Options'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is neither a variable nor a supported absolute SSE URL' - domain_error(http_client_sse_url, 'URL'),
			'``URL`` is a supported absolute SSE URL but uses an unsupported SSE scheme' - domain_error(http_client_sse_scheme, 'Scheme'),
			'``Handler`` is a variable' - instantiation_error,
			'``Handler`` is neither a variable nor an existing object' - existence_error(object, 'Handler'),
			'``Handler`` is an object but does not conform to ``http_sse_service_handler_protocol``' - domain_error(http_sse_service_handler, 'Handler'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option'),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(serve_once/5).
	:- mode(serve_once(+compound, +object_identifier, --compound, --compound, --compound), one_or_error).
	:- info(serve_once/5, [
		comment is 'Convenience wrapper that accepts one incoming SSE request on the given listener using the default response policy and runs one callback-driven server session, repeatedly asking the handler for the next records to write until it signals ``stop``, then closes the connection. Equivalent to ``serve_once/6`` with an empty options list.',
		argnames is ['Listener', 'Handler', 'Response', 'State', 'ClientInfo'],
		exceptions is [
			'``Handler`` is a variable' - instantiation_error,
			'``Handler`` is neither a variable nor an existing object' - existence_error(object, 'Handler'),
			'``Handler`` is an object but does not conform to ``http_sse_service_handler_protocol``' - domain_error(http_sse_service_handler, 'Handler'),
			'The SSE opening request does not exist' - existence_error(http_socket_transport_sse_request, end_of_file),
			'The SSE opening response is invalid' - domain_error(http_socket_transport_sse_response, 'Response'),
			'The delegated HTTP server rejects the response stream' - domain_error(http_response_stream, 'Error')
		]
	]).

	:- public(serve_once/6).
	:- mode(serve_once(+compound, +object_identifier, --compound, --compound, --compound, +list), one_or_error).
	:- info(serve_once/6, [
		comment is 'Convenience wrapper that accepts one incoming SSE request on the given listener and runs one callback-driven server session using the given combined acceptance and direct options, as accepted by ``accept/4``.',
		argnames is ['Listener', 'Handler', 'Response', 'State', 'ClientInfo', 'Options'],
		exceptions is [
			'``Handler`` is a variable' - instantiation_error,
			'``Handler`` is neither a variable nor an existing object' - existence_error(object, 'Handler'),
			'``Handler`` is an object but does not conform to ``http_sse_service_handler_protocol``' - domain_error(http_sse_service_handler, 'Handler'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is not valid for this operation' - domain_error(option, 'Option')
		]
	]).

	% opaque handle state

	:- private(handle_seed_/1).
	:- dynamic(handle_seed_/1).
	:- mode(handle_seed_(?positive_integer), zero_or_one).
	:- info(handle_seed_/1, [
		comment is 'Last allocated opaque SSE handle identifier.',
		argnames is ['HandleId']
	]).

	:- private(handle_state_/9).
	:- dynamic(handle_state_/9).
	:- mode(handle_state_(?positive_integer, ?atom, ?atom, ?object_identifier, ?compound, ?compound, ?term, ?compound, ?term), zero_or_more).
	:- info(handle_state_/9, [
		comment is 'Stored opaque SSE handle state.',
		argnames is [
			'HandleId', 'Representation', 'Role', 'Transport', 'Connection', 'Response', 'ClientInfo', 'ReadState',
			'MaxFieldLength'
		]
	]).

	:- synchronized([
		allocate_handle_id/1, register_handle/9, update_handle_read_state/2, update_handle_retry/2,
		retract_handle_state/2, handle_id_outcome/2
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2, reverse/2
	]).

	:- uses(json, [
		parse/2 as json_decode/2, generate/2 as json_encode/2
	]).

	:- uses(term_io, [
		read_term_from_atom/3, write_term_to_atom/3
	]).

	:- uses(utf_8, [
		bytes_to_codes/2, codes_to_bytes/2
	]).

	% direct API implementation

	open(URL, SSE) :-
		open(URL, SSE, []).

	open(URL, SSE, Options) :-
		open(get, URL, empty, SSE, Options).

	open(Method, URL, Body, SSE, Options) :-
		^^validate_text_representation(_Representation_),
		parse_direct_client_options(Transport0, MaxFieldLength, LastEventIdSeed, ClientOptions, Options),
		resolve_client_transport(URL, Transport0, Transport),
		http_client::open_sse(Method, URL, Body, Connection, Response, [transport(Transport)| ClientOptions]),
		::default_option(retry(Retry)),
		catch(
			register_new_handle(client, Transport, Connection, Response, none, LastEventIdSeed, Retry, MaxFieldLength, SSE),
			Error,
			(	catch(Transport::close_connection(Connection), _, true),
				throw(Error)
			)
		).

	parse_event(Text, Event) :-
		text_to_utf8_bytes(Text, Bytes),
		read_sse_record(none, none, read_state(none, none, false, first(bytes(Bytes))), State, Event),
		Event \== end_of_file,
		(	State = read_state(_, _, _, bytes([])) ->
			true
		;	State = read_state(_, _, true, bytes([10]))
		).

	generate_event(Event, Text) :-
		encode_outbound_event(Event, _, Bytes),
		bytes_to_codes(Bytes, Codes),
		string(_Representation_)::string_codes(Text, Codes).

	response_body(Handler, InitialState, content('text/event-stream', stream(http_sse(_Representation_), event_stream(Handler, InitialState, records([], continue))))) :-
		^^validate_text_representation(_Representation_),
		validate_service_handler(Handler).

	next_chunk(event_stream(Handler, State, batch(Messages, Continue)), Result) :-
		!,
		(	list::valid(Messages), (Continue == continue; Continue == stop) ->
			next_chunk(event_stream(Handler, State, records(Messages, Continue)), Result)
		;	domain_error(http_sse_batch, Handler)
		).
	next_chunk(event_stream(Handler, State, records([Message| Messages], Continue)), chunk(Bytes, event_stream(Handler, State, records(Messages, Continue)))) :-
		!,
		encode_outbound_event(Message, _, Bytes).
	next_chunk(event_stream(_Handler, _State, records([], stop)), end_of_file) :-
		!.
	next_chunk(event_stream(Handler, State0, records([], continue)), chunk([], event_stream(Handler, State, batch(Messages, Continue)))) :-
		% Publish the updated state before encoding any records from the batch.
		(	Handler::next(State0, State, Messages, Continue) ->
			true
		;	domain_error(http_sse_batch, Handler)
		).

	close_stream(event_stream(Handler, State, _)) :-
		(	Handler::predicate_property(close_stream(_), defined_in(_)) ->
			Handler::close_stream(State)
		;	true
		).

	accept(Listener, SSE, ClientInfo) :-
		accept(Listener, SSE, ClientInfo, []).

	accept(Listener, SSE, ClientInfo, Options) :-
		accept_new_server_handle(Listener, Options, SSE, ClientInfo, _Response).

	accept_new_server_handle(Listener, Options, SSE, ClientInfo, Response) :-
		^^validate_text_representation(_Representation_),
		parse_direct_server_options(Transport0, MaxFieldLength, RetryOption, AcceptOptions, Options),
		resolve_server_transport(Transport0, Transport),
		Transport::serve_sse_once(Listener, http_sse_accept_handler(AcceptOptions), Connection, Response, ClientInfo),
		catch(
			register_new_handle(server, Transport, Connection, Response, ClientInfo, none, none, MaxFieldLength, SSE),
			Error1,
			(	catch(Transport::close_connection(Connection), _, true),
				throw(Error1)
			)
		),
		(	RetryOption == none ->
			true
		;	catch(
				send(SSE, retry(RetryOption)),
				Error2,
				(	best_effort_close(SSE),
					throw(Error2)
				)
			)
		).

	send(SSE, Message) :-
		send(SSE, Message, []).

	send(SSE, Message0, Options) :-
		encode_outbound_event(Message0, Message, Bytes),
		parse_write_options(Flush, Options),
		with_handle_state(SSE, _Role, Transport, Connection, _Response, _ClientInfo, _ReadState, _MaxFieldLength),
		Transport::connection_streams(Connection, _Input, Output),
		catch(
			write_sse_record(Output, Bytes, Flush),
			Error,
			(	best_effort_close(SSE),
				throw(Error)
			)
		),
		update_after_send(SSE, Message).

	receive(SSE, Message) :-
		receive(SSE, Message, []).

	receive(SSE, Message, Options) :-
		with_handle_state(SSE, _Role, Transport, Connection, _Response, _ClientInfo, ReadState0, MaxFieldLength0),
		parse_read_override_options(MaxFieldLength0, MaxFieldLength, Options),
		Transport::connection_streams(Connection, Input, _Output),
		catch(
			read_sse_record(Input, MaxFieldLength, ReadState0, ReadState, Message),
			Error,
			(	best_effort_close(SSE),
				throw(Error)
			)
		),
		update_after_receive(SSE, Transport, Connection, ReadState, Message).

	close(SSE) :-
		with_handle_state(SSE, _Role, Transport, Connection, _Response, _ClientInfo, _ReadState, _MaxFieldLength),
		close_connection_and_unregister(SSE, Transport, Connection).

	close(SSE, Message0) :-
		encode_outbound_event(Message0, _Message, Bytes),
		with_handle_state(SSE, _Role, Transport, Connection, _Response, _ClientInfo, _ReadState, _MaxFieldLength),
		Transport::connection_streams(Connection, _Input, Output),
		catch(write_sse_record(Output, Bytes, on), _, true),
		close_connection_and_unregister(SSE, Transport, Connection).

	property(SSE, Property) :-
		property_(Property, SSE).

	property_(role(Role), SSE) :-
		with_handle_state(SSE, Role, _Transport, _Connection, _Response, _ClientInfo, _ReadState, _MaxFieldLength).
	property_(transport(Transport), SSE) :-
		with_handle_state(SSE, _Role, Transport, _Connection, _Response, _ClientInfo, _ReadState, _MaxFieldLength).
	property_(response(Response), SSE) :-
		with_handle_state(SSE, _Role, _Transport, _Connection, Response, _ClientInfo, _ReadState, _MaxFieldLength).
	property_(connection(Connection), SSE) :-
		with_handle_state(SSE, _Role, _Transport, Connection, _Response, _ClientInfo, _ReadState, _MaxFieldLength).
	property_(client_info(ClientInfo), SSE) :-
		with_handle_state(SSE, server, _Transport, _Connection, _Response, ClientInfo, _ReadState, _MaxFieldLength).
	property_(last_event_id(LastEventId), SSE) :-
		with_handle_state(SSE, _Role, _Transport, _Connection, _Response, _ClientInfo, read_state(LastEventId, _Retry, _SkipLF, _Cursor), _MaxFieldLength).
	property_(retry(Retry), SSE) :-
		with_handle_state(SSE, _Role, _Transport, _Connection, _Response, _ClientInfo, read_state(_LastEventId, Retry, _SkipLF, _Cursor), _MaxFieldLength).

	% convenience predicates implementation

	send_data(SSE, Data) :-
		send(SSE, data(Data)).

	send_event(SSE, Type, Data) :-
		send(SSE, event(Type, Data)).

	send_id_data(SSE, Id, Data) :-
		send(SSE, id_data(Id, Data)).

	send_comment(SSE, Text) :-
		send(SSE, comment(Text)).

	send_retry(SSE, Milliseconds) :-
		send(SSE, retry(Milliseconds)).

	send_json(SSE, JSON) :-
		json_text(JSON, Text),
		send(SSE, data(Text)).

	receive_json(SSE, JSON) :-
		receive_data(SSE, Text),
		decode_json_text(Text, JSON).

	send_term(SSE, Term) :-
		term_text(Term, Text),
		send(SSE, data(Text)).

	receive_term(SSE, Term) :-
		receive_data(SSE, Text),
		decode_term_text(Text, Term).

	receive_data(SSE, Data) :-
		receive(SSE, Message),
		event_data(Message, Data).

	event_data(end_of_file, end_of_file) :-
		!.
	event_data(event(_Type, Data, _Id), Data) :-
		!.
	event_data(Message, _Data) :-
		domain_error(http_sse_event_message, Message).

	% session API implementation

	open_session(URL, Handler, Response, State) :-
		open_session(URL, Handler, Response, State, []).

	open_session(URL, Handler, Response, State, Options) :-
		validate_service_handler(Handler),
		parse_session_options(Reconnect, MaxReconnectAttempts, ClientOptions, Options),
		open_session_loop(URL, Handler, Reconnect, MaxReconnectAttempts, ClientOptions, none, Response, State).

	open_session_loop(URL, Handler, Reconnect, MaxReconnectAttempts, ClientOptions0, LastEventId0, Response, FinalState) :-
		merge_last_event_id_option(ClientOptions0, LastEventId0, ClientOptions),
		open(URL, SSE, ClientOptions),
		property(SSE, response(Response)),
		catch(
			run_client_events(SSE, Handler, LastEventId0, LastEventId, Outcome),
			_Error,
			(	LastEventId = LastEventId0,
				Outcome = reconnect
			)
		),
		best_effort_close(SSE),
		(	Outcome == stop ->
			FinalState = closed(LastEventId)
		;	Outcome == reconnect,
			Reconnect == on,
			MaxReconnectAttempts \== 0 ->
			decrement_attempts(MaxReconnectAttempts, MaxReconnectAttempts1),
			open_session_loop(URL, Handler, Reconnect, MaxReconnectAttempts1, ClientOptions0, LastEventId, Response, FinalState)
		;	FinalState = closed(LastEventId)
		).

	decrement_attempts(infinite, infinite) :-
		!.
	decrement_attempts(Count, Count1) :-
		Count1 is Count - 1.

	run_client_events(SSE, Handler, LastEventId0, LastEventId, Outcome) :-
		receive(SSE, Event),
		(	Event == end_of_file ->
			LastEventId = LastEventId0,
			Outcome = reconnect
		;	Event = event(_Type, _Data, LastEventId1),
			Handler::handle(Event, Continue),
			(	Continue == stop ->
				LastEventId = LastEventId1,
				Outcome = stop
			;	run_client_events(SSE, Handler, LastEventId1, LastEventId, Outcome)
			)
		).

	serve_once(Listener, Handler, Response, State, ClientInfo) :-
		serve_once(Listener, Handler, Response, State, ClientInfo, []).

	serve_once(Listener, Handler, Response, State, ClientInfo, Options) :-
		validate_service_handler(Handler),
		accept_new_server_handle(Listener, Options, SSE, ClientInfo, Response),
		catch(
			run_server_session(SSE, Handler, [], State),
			Error,
			(	best_effort_close(SSE),
				throw(Error)
			)
		),
		close(SSE).

	run_server_session(SSE, Handler, State0, State) :-
		Handler::next(State0, State1, Messages, Continue),
		write_sse_messages(SSE, Messages),
		(	Continue == stop ->
			State = State1
		;	run_server_session(SSE, Handler, State1, State)
		).

	write_sse_messages(_SSE, []).
	write_sse_messages(SSE, [Message| Messages]) :-
		send(SSE, Message),
		write_sse_messages(SSE, Messages).

	% opaque handle state management

	allocate_handle_id(HandleId) :-
		(	retract(handle_seed_(CurrentHandleId)) ->
			HandleId is CurrentHandleId + 1
		;	HandleId = 1
		),
		assertz(handle_seed_(HandleId)).

	register_handle(HandleId, Role, Transport, Connection, Response, ClientInfo, LastEventId, Retry, MaxFieldLength) :-
		(	Role == client ->
			http_client_core(_Representation_)::response_body_cursor(Response, Cursor)
		;	Cursor = close_delimited
		),
		assertz(handle_state_(HandleId, _Representation_, Role, Transport, Connection, Response, ClientInfo, read_state(LastEventId, Retry, false, first(Cursor)), MaxFieldLength)).

	update_handle_read_state(HandleId, ReadState) :-
		retract(handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, _OldReadState, MaxFieldLength)),
		assertz(handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, ReadState, MaxFieldLength)).

	update_handle_retry(HandleId, Retry) :-
		retract(handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, read_state(LastEventId, _OldRetry, SkipLF, Cursor), MaxFieldLength)),
		assertz(handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, read_state(LastEventId, Retry, SkipLF, Cursor), MaxFieldLength)).

	retract_handle_state(HandleId, Outcome) :-
		(	retract(handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, ReadState, MaxFieldLength)) ->
			Outcome = handle(Representation, Role, Transport, Connection, Response, ClientInfo, ReadState, MaxFieldLength)
		;	Outcome = missing
		).

	handle_id_outcome(HandleId, Outcome) :-
		(	handle_state_(HandleId, Representation, Role, Transport, Connection, Response, ClientInfo, ReadState, MaxFieldLength) ->
			Outcome = handle(Representation, Role, Transport, Connection, Response, ClientInfo, ReadState, MaxFieldLength)
		;	Outcome = missing
		).

	register_new_handle(Role, Transport, Connection, Response, ClientInfo, LastEventId, Retry, MaxFieldLength, http_sse_handle(HandleId)) :-
		allocate_handle_id(HandleId),
		register_handle(HandleId, Role, Transport, Connection, Response, ClientInfo, LastEventId, Retry, MaxFieldLength).

	with_handle_state(SSE, Role, Transport, Connection, Response, ClientInfo, ReadState, MaxFieldLength) :-
		handle_identifier(SSE, HandleId),
		handle_id_outcome(HandleId, Outcome),
		(	Outcome = handle(Representation, Role, Transport, Connection, Response, ClientInfo, ReadState, MaxFieldLength) ->
			(	Representation == _Representation_ ->
				true
			;	domain_error(http_sse_handle, SSE)
			)
		;	existence_error(http_sse_handle, SSE)
		).

	handle_identifier(SSE, _HandleId) :-
		var(SSE),
		instantiation_error.
	handle_identifier(http_sse_handle(HandleId), HandleId) :-
		integer(HandleId),
		!.
	handle_identifier(SSE, _HandleId) :-
		domain_error(http_sse_handle, SSE).

	update_after_send(SSE, retry(Milliseconds)) :-
		!,
		handle_identifier(SSE, HandleId),
		update_handle_retry(HandleId, Milliseconds).
	update_after_send(_SSE, _Message).

	update_after_receive(SSE, Transport, Connection, _ReadState, end_of_file) :-
		!,
		close_connection_and_unregister(SSE, Transport, Connection).
	update_after_receive(SSE, _Transport, _Connection, ReadState, _Message) :-
		handle_identifier(SSE, HandleId),
		update_handle_read_state(HandleId, ReadState).

	close_connection_and_unregister(SSE, Transport, Connection) :-
		handle_identifier(SSE, HandleId),
		retract_handle_state(HandleId, _Outcome),
		catch(Transport::close_connection(Connection), _, true).

	best_effort_close(SSE) :-
		(	var(SSE) ->
			true
		;	catch(with_handle_state(SSE, _Role, Transport, Connection, _Response, _ClientInfo, _ReadState, _MaxFieldLength), _, fail) ->
			close_connection_and_unregister(SSE, Transport, Connection)
		;	true
		).

	% option parsing and validation

	default_option(transport(default)).
	default_option(max_field_length(none)).
	default_option(last_event_id(none)).
	default_option(retry(none)).
	default_option(flush(on)).
	default_option(reconnect(on)).
	default_option(max_reconnect_attempts(infinite)).

	valid_option(Option) :-
		ground(Option),
		once(valid_sse_option(Option)).

	valid_sse_option(transport(Transport)) :-
		(	Transport == default ->
			true
		;	(atom(Transport); compound(Transport)),
			current_object(Transport),
			conforms_to_protocol(Transport, http_transport_protocol)
		).
	valid_sse_option(max_field_length(Length)) :-
		valid_optional_count(Length, none).
	valid_sse_option(last_event_id(Id)) :-
		valid_event_id(Id).
	valid_sse_option(retry(Milliseconds)) :-
		valid_optional_count(Milliseconds, none).
	valid_sse_option(flush(on)).
	valid_sse_option(flush(off)).
	valid_sse_option(reconnect(on)).
	valid_sse_option(reconnect(off)).
	valid_sse_option(max_reconnect_attempts(Attempts)) :-
		valid_optional_count(Attempts, infinite).
	valid_sse_option(Option) :-
		functor(Option, Name, 1),
		memberchk(Name, [headers, query, version, connection_options, properties]),
		http_client::valid_option(Option).

	valid_optional_count(Value, Default) :-
		(	Value == Default ->
			true
		;	integer(Value),
			Value >= 0
		).

	check_sse_options(Names, Options) :-
		^^check_options(Options),
		forall(
			(member(Option, Options), functor(Option, Name, _), \+ member(Name, Names)),
			domain_error(option, Option)
		).

	parse_direct_client_options(Transport, MaxFieldLength, LastEventIdSeed, ClientOptions, Options) :-
		check_sse_options([transport, max_field_length, last_event_id, headers, query, version, connection_options, properties], Options),
		^^merge_options(Options, MergedOptions),
		^^option(transport(Transport), MergedOptions),
		^^option(max_field_length(MaxFieldLength), MergedOptions),
		^^option(last_event_id(LastEventIdSeed), MergedOptions),
		filter_direct_client_options(Options, ClientOptions).

	parse_direct_server_options(Transport, MaxFieldLength, RetryOption, AcceptOptions, Options) :-
		check_sse_options([transport, max_field_length, retry, headers, properties], Options),
		^^merge_options(Options, MergedOptions),
		^^option(transport(Transport), MergedOptions),
		^^option(max_field_length(MaxFieldLength), MergedOptions),
		^^option(retry(RetryOption), MergedOptions),
		filter_direct_server_options(Options, AcceptOptions).

	parse_write_options(Flush, Options) :-
		check_sse_options([flush], Options),
		::default_option(flush(DefaultFlush)),
		^^option(flush(Flush), Options, flush(DefaultFlush)).

	parse_read_override_options(DefaultMaxFieldLength, MaxFieldLength, Options) :-
		check_sse_options([max_field_length], Options),
		^^option(max_field_length(MaxFieldLength), Options, max_field_length(DefaultMaxFieldLength)).

	parse_session_options(Reconnect, MaxReconnectAttempts, ClientOptions, Options) :-
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		^^option(reconnect(Reconnect), MergedOptions),
		^^option(max_reconnect_attempts(MaxReconnectAttempts), MergedOptions),
		filter_session_options(Options, ClientOptions).

	validate_service_handler(Handler) :-
		(	var(Handler) ->
			instantiation_error
		;	current_object(Handler) ->
			(	conforms_to_protocol(Handler, http_sse_service_handler_protocol) ->
				true
			;	domain_error(http_sse_service_handler, Handler)
			)
		;	existence_error(object, Handler)
		).

	resolve_client_transport(URL, default, Transport) :-
		!,
		sse_url_scheme(URL, Scheme),
		default_sse_transport(Scheme, Transport).
	resolve_client_transport(URL, Transport, Transport) :-
		sse_url_scheme(URL, _Scheme).

	resolve_server_transport(default, http_socket_transport) :-
		!.
	resolve_server_transport(Transport, Transport).

	sse_url_scheme(URL, Scheme) :-
		(	var(URL) ->
			instantiation_error
		;	url(atom)::parse(URL, Components) ->
			true
		;	domain_error(http_client_sse_url, URL)
		),
		(	member(scheme(Scheme), Components) ->
			validate_sse_scheme(Scheme)
		;	domain_error(http_client_sse_url, missing_scheme)
		).

	validate_sse_scheme(Scheme) :-
		(	sse_scheme(Scheme) ->
			true
		;	domain_error(http_client_sse_scheme, Scheme)
		).

	sse_scheme(http).
	sse_scheme(https).

	default_sse_transport(http, http_socket_transport).
	default_sse_transport(https, http_process_transport).

	filter_direct_client_options([], []).
	filter_direct_client_options([transport(_)| Options], FilteredOptions) :-
		!,
		filter_direct_client_options(Options, FilteredOptions).
	filter_direct_client_options([max_field_length(_)| Options], FilteredOptions) :-
		!,
		filter_direct_client_options(Options, FilteredOptions).
	filter_direct_client_options([Option| Options], [Option| FilteredOptions]) :-
		filter_direct_client_options(Options, FilteredOptions).

	filter_direct_server_options([], []).
	filter_direct_server_options([transport(_)| Options], FilteredOptions) :-
		!,
		filter_direct_server_options(Options, FilteredOptions).
	filter_direct_server_options([max_field_length(_)| Options], FilteredOptions) :-
		!,
		filter_direct_server_options(Options, FilteredOptions).
	filter_direct_server_options([retry(_)| Options], FilteredOptions) :-
		!,
		filter_direct_server_options(Options, FilteredOptions).
	filter_direct_server_options([Option| Options], [Option| FilteredOptions]) :-
		filter_direct_server_options(Options, FilteredOptions).

	filter_session_options([], []).
	filter_session_options([reconnect(_)| Options], FilteredOptions) :-
		!,
		filter_session_options(Options, FilteredOptions).
	filter_session_options([max_reconnect_attempts(_)| Options], FilteredOptions) :-
		!,
		filter_session_options(Options, FilteredOptions).
	filter_session_options([Option| Options], [Option| FilteredOptions]) :-
		filter_session_options(Options, FilteredOptions).

	merge_last_event_id_option(ClientOptions, none, ClientOptions) :-
		!.
	merge_last_event_id_option(ClientOptions0, LastEventId, [last_event_id(LastEventId)| FilteredOptions]) :-
		LastEventId \== none,
		filter_last_event_id_option(ClientOptions0, FilteredOptions).

	filter_last_event_id_option([], []).
	filter_last_event_id_option([last_event_id(_)| Options], FilteredOptions) :-
		!,
		filter_last_event_id_option(Options, FilteredOptions).
	filter_last_event_id_option([Option| Options], [Option| FilteredOptions]) :-
		filter_last_event_id_option(Options, FilteredOptions).

	% outbound record normalization

	normalize_outbound_event(Message0, Message) :-
		(	is_sse_record(Message0) ->
			Message = Message0
		;	normalize_outbound_event_(Message0, Message) ->
			true
		;	domain_error(http_sse_event, Message0)
		).

	is_sse_record(event(Type, Data, Id)) :-
		valid_event_type(Type),
		type::valid(_Representation_, Data),
		valid_event_id(Id).
	is_sse_record(comment(Text)) :-
		type::valid(_Representation_, Text).
	is_sse_record(retry(Milliseconds)) :-
		integer(Milliseconds),
		Milliseconds >= 0.

	valid_event_type(none) :-
		!.
	valid_event_type(Type) :-
		atom(Type),
		\+ contains_line_break(Type).

	valid_event_id(none) :-
		!.
	valid_event_id(Id) :-
		atom(Id),
		\+ contains_line_break(Id).

	contains_line_break(Atom) :-
		atom_codes(Atom, Codes),
		(	member(0'\n, Codes)
		;	member(0'\r, Codes)
		),
		!.

	normalize_outbound_event_(data(Data), event(none, Data, none)) :-
		type::valid(_Representation_, Data).
	normalize_outbound_event_(event(Type, Data), event(Type, Data, none)) :-
		valid_event_type(Type),
		type::valid(_Representation_, Data).
	normalize_outbound_event_(id_data(Id, Data), event(none, Data, Id)) :-
		valid_event_id(Id),
		type::valid(_Representation_, Data).
	normalize_outbound_event_(json(JSON), event(none, Text, none)) :-
		json_text(JSON, Text).
	normalize_outbound_event_(term(Term), event(none, Text, none)) :-
		term_text(Term, Text).

	json_text(JSON, Text) :-
		Source =.. [_Representation_, Text],
		json_encode(Source, JSON).

	decode_json_text(end_of_file, end_of_file) :-
		!.
	decode_json_text(Text, JSON) :-
		Source =.. [_Representation_, Text],
		(	json_decode(Source, JSON) ->
			true
		;	domain_error(http_sse_json_text, Text)
		).

	term_text(Term, Text) :-
		write_term_to_atom(Term, Atom, [quoted(true), ignore_ops(true), numbervars(true)]),
		string(_Representation_)::atom_string(Atom, Text).

	decode_term_text(end_of_file, end_of_file) :-
		!.
	decode_term_text(Text, Term) :-
		string(_Representation_)::atom_string(Atom, Text),
		(	catch(read_term_from_atom(Atom, Term0, []), _, fail) ->
			(	Term0 == end_of_file ->
				domain_error(http_sse_term_text, Text)
			;	Term = Term0
			)
		;	domain_error(http_sse_term_text, Text)
		).

	% wire-level writing

	encode_outbound_event(Message0, Message, Bytes) :-
		normalize_outbound_event(Message0, Message),
		(	phrase(sse_record(Message), EncodedBytes) ->
			Bytes = EncodedBytes
		;	domain_error(http_sse_event, Message0)
		).

	sse_record(event(Type, Data, Id)) -->
		sse_field([0'i, 0'd, 0':, 32], Id),
		sse_field([0'e, 0'v, 0'e, 0'n, 0't, 0':, 32], Type),
		{text_to_utf8_bytes(Data, Bytes)},
		sse_lines([0'd, 0'a, 0't, 0'a, 0':, 32], Bytes),
		[0'\n].
	sse_record(comment(Text)) -->
		{text_to_utf8_bytes(Text, Bytes)},
		sse_lines([0':, 32], Bytes),
		[0'\n].
	sse_record(retry(Milliseconds)) -->
		{number_codes(Milliseconds, Codes)},
		sse_line([0'r, 0'e, 0't, 0'r, 0'y, 0':, 32], Codes),
		[0'\n].

	sse_field(_Prefix, none) -->
		!,
		[].
	sse_field(Prefix, Value) -->
		{atom_to_utf8_bytes(Value, Bytes)},
		sse_line(Prefix, Bytes).

	sse_lines(Prefix, Bytes) -->
		{split_sse_line(Bytes, Line, Rest)},
		!,
		sse_line(Prefix, Line),
		sse_lines(Prefix, Rest).
	sse_lines(Prefix, Bytes) -->
		sse_line(Prefix, Bytes).

	split_sse_line([0'\r, 0'\n| Rest], [], Rest) :-
		!.
	split_sse_line([0'\r| Rest], [], Rest) :-
		!.
	split_sse_line([0'\n| Rest], [], Rest) :-
		!.
	split_sse_line([Byte| Bytes], [Byte| Line], Rest) :-
		split_sse_line(Bytes, Line, Rest).

	sse_line(Prefix, Bytes) -->
		sse_bytes(Prefix),
		sse_bytes(Bytes),
		[0'\n].

	sse_bytes([]) -->
		[].
	sse_bytes([Byte| Bytes]) -->
		[Byte],
		sse_bytes(Bytes).

	write_sse_record(Output, Bytes, Flush) :-
		write_sse_bytes(Bytes, Output),
		maybe_flush(Output, Flush).

	maybe_flush(_Output, off) :-
		!.
	maybe_flush(Output, on) :-
		flush_output(Output).

	write_sse_bytes([], _Output).
	write_sse_bytes([Byte| Bytes], Output) :-
		put_byte(Output, Byte),
		write_sse_bytes(Bytes, Output).

	atom_to_utf8_bytes(Atom, Bytes) :-
		atom_codes(Atom, Codes),
		codes_to_bytes(Codes, Bytes).

	text_to_utf8_bytes(Text, Bytes) :-
		string(_Representation_)::string_codes(Text, Codes),
		codes_to_bytes(Codes, Bytes).

	% wire-level reading (the WHATWG event stream interpretation algorithm)

	read_sse_record(Input, MaxFieldLength, ReadState0, ReadState, Message) :-
		read_sse_record_(Input, MaxFieldLength, '', [], ReadState0, ReadState, Message).

	read_sse_record_(Input, MaxFieldLength, Type0, Data0, read_state(LastEventId, Retry, SkipLF0, Cursor0), ReadState, Message) :-
		read_sse_line(Input, MaxFieldLength, SkipLF0, SkipLF, Cursor0, Cursor, LineResult),
		State = read_state(LastEventId, Retry, SkipLF, Cursor),
		(	LineResult == eof ->
			ReadState = State,
			Message = end_of_file
		;	LineResult == blank ->
			(	Data0 == [] ->
				read_sse_record_(Input, MaxFieldLength, '', [], State, ReadState, Message)
			;	reverse(Data0, Lines),
				join_sse_data_lines(Lines, Codes),
				string(_Representation_)::string_codes(Data, Codes),
				(	Type0 == '' -> Type = message ; Type = Type0 ),
				ReadState = State,
				Message = event(Type, Data, LastEventId)
			)
		;	LineResult == comment ->
			read_sse_record_(Input, MaxFieldLength, Type0, Data0, State, ReadState, Message)
		;	LineResult = field(event, Value) ->
			read_sse_record_(Input, MaxFieldLength, Value, Data0, State, ReadState, Message)
		;	LineResult = field(data, Value) ->
			read_sse_record_(Input, MaxFieldLength, Type0, [Value| Data0], State, ReadState, Message)
		;	LineResult = field(id, Value) ->
			(	contains_null(Value) ->
				read_sse_record_(Input, MaxFieldLength, Type0, Data0, State, ReadState, Message)
			;	read_sse_record_(Input, MaxFieldLength, Type0, Data0, read_state(Value, Retry, SkipLF, Cursor), ReadState, Message)
			)
		;	LineResult = field(retry, Value) ->
			atom_codes(Value, Codes),
			(	Codes \== [],
				all_digits(Codes),
				number_codes(Retry1, Codes) ->
				read_sse_record_(Input, MaxFieldLength, Type0, Data0, read_state(LastEventId, Retry1, SkipLF, Cursor), ReadState, Message)
			;	read_sse_record_(Input, MaxFieldLength, Type0, Data0, State, ReadState, Message)
			)
		;	LineResult = field(_OtherField, _Value) ->
			read_sse_record_(Input, MaxFieldLength, Type0, Data0, State, ReadState, Message)
		;	domain_error(http_sse_line_result, LineResult)
		).

	join_sse_data_lines([Line| Lines], Codes) :-
		(	Lines == [] ->
			Codes = Line
		;	append(Line, [0'\n| Rest], Codes),
			join_sse_data_lines(Lines, Rest)
		).

	contains_null(Value) :-
		atom_codes(Value, Codes),
		memberchk(0, Codes).

	all_digits([]).
	all_digits([Code| Codes]) :-
		Code >= 0'0,
		Code =< 0'9,
		all_digits(Codes).

	read_sse_line(Input, MaxFieldLength, SkipLF0, SkipLF, Cursor0, Cursor, LineResult) :-
		read_sse_raw_line(Input, MaxFieldLength, SkipLF0, SkipLF, Cursor0, Cursor, Codes, AtEof),
		(	AtEof == true,
			Codes == [] ->
			LineResult = eof
		;	Codes == [] ->
			LineResult = blank
		;	Codes = [0':| Rest] ->
			decode_sse_utf8(Rest, _),
			LineResult = comment
		;	split_field_codes(Codes, NameCodes, ValueCodes) ->
			codes_to_field_atom(NameCodes, Name),
			strip_leading_space_codes(ValueCodes, ValueStripped),
			sse_field_value(Name, ValueStripped, Value),
			LineResult = field(Name, Value)
		;	codes_to_field_atom(Codes, Name),
			sse_field_value(Name, [], Value),
			LineResult = field(Name, Value)
		).

	sse_field_value(data, Bytes, Codes) :-
		!,
		decode_sse_utf8(Bytes, Codes).
	sse_field_value(_Name, Bytes, Atom) :-
		codes_to_field_atom(Bytes, Atom).

	codes_to_field_atom(Bytes, Atom) :-
		decode_sse_utf8(Bytes, Codes),
		atom_codes(Atom, Codes).

	decode_sse_utf8(Bytes, Codes) :-
		(	bytes_to_codes(Bytes, Codes) ->
			true
		;	syntax_error(http_sse_utf8)
		).

	split_field_codes(Codes, NameCodes, ValueCodes) :-
		append(NameCodes, [0':| ValueCodes], Codes),
		!.

	strip_leading_space_codes([32| Codes], Codes) :-
		!.
	strip_leading_space_codes(Codes, Codes).

	read_sse_raw_line(Input, MaxFieldLength, SkipLF0, SkipLF, Cursor0, Cursor, Codes, AtEof) :-
		read_sse_byte(Input, Cursor0, Cursor1, Byte0),
		(	SkipLF0 == true, Byte0 == 0'\n ->
			read_sse_byte(Input, Cursor1, Cursor2, Byte)
		;	Byte = Byte0,
			Cursor2 = Cursor1
		),
		catch(
			http_client_core(_Representation_)::read_body_line(Input, prefetched([Byte], Cursor2), MaxFieldLength, Cursor, Codes, Terminator),
			error(domain_error(http_response_body_line_length, Limit), _),
			domain_error(http_sse_field_length, Limit)
		),
		% Consume any LF following a CR on the next read.
		(	Terminator == 0'\r -> SkipLF = true ; SkipLF = false ),
		(	Terminator == -1 -> AtEof = true ; AtEof = false ).

	read_sse_byte(Input, first(Cursor0), Cursor, Byte) :-
		!,
		http_client_core(_Representation_)::read_body_byte(Input, Cursor0, Cursor1, FirstByte),
		(	FirstByte == 239 ->
			read_sse_bom_tail(Input, Cursor1, Cursor, Byte)
		;	Byte = FirstByte,
			Cursor = Cursor1
		).
	read_sse_byte(Input, Cursor0, Cursor, Byte) :-
		http_client_core(_Representation_)::read_body_byte(Input, Cursor0, Cursor, Byte).

	read_sse_bom_tail(Input, Cursor0, Cursor, Byte) :-
		http_client_core(_Representation_)::read_body_byte(Input, Cursor0, Cursor1, SecondByte),
		(	SecondByte == 187 ->
			http_client_core(_Representation_)::read_body_byte(Input, Cursor1, Cursor2, ThirdByte),
			(	ThirdByte == 191 ->
				http_client_core(_Representation_)::read_body_byte(Input, Cursor2, Cursor, Byte)
			;	Byte = 239,
				Cursor = prefetched([187, ThirdByte], Cursor2)
			)
		;	Byte = 239,
			Cursor = prefetched([SecondByte], Cursor1)
		).

:- end_object.


:- object(http_sse,
	extends(http_sse(atom))).

	:- info([
		version is 1:3:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Server-Sent Events API using atoms for event data and outbound comments.'
	]).

:- end_object.


:- object(http_sse_accept_handler(_Options_),
	implements(http_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-07-27,
		comment is 'Internal response adapter used by the high-level http_sse server predicates.',
		parnames is ['Options']
	]).

	handle(Request, Response) :-
		http_server_core::accept_sse(Request, Response, _Options_).

:- end_object.
