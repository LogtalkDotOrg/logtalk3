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


:- object(http_websocket_session_read_options,
	imports(options)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Auxiliary object defining the supported read options and default values for HTTP WebSocket sessions.'
	]).

	:- public(merged_options/2).
	:- mode(merged_options(+list(compound), -list(compound)), one).
	:- info(merged_options/2, [
		comment is 'Merges validated read options with the declared default options.',
		argnames is ['UserOptions', 'MergedOptions']
	]).

	valid_option(auto_pong(AutoPong)) :-
		once((AutoPong == on; AutoPong == off)).
	valid_option(max_payload_length(Length)) :-
		valid_length_limit(Length).
	valid_option(max_message_length(Length)) :-
		valid_length_limit(Length).

	valid_length_limit(Length) :-
		(	Length == none ->
			true
		;	integer(Length),
			Length >= 0
		).

	default_option(auto_pong(off)).
	default_option(max_payload_length(none)).
	default_option(max_message_length(none)).

	merged_options(UserOptions, MergedOptions) :-
		^^merge_options(UserOptions, MergedOptions).

:- end_object.


:- object(http_websocket_session_write_options,
	imports(options)).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-08-12,
		comment is 'Auxiliary object defining the supported write options and default values for HTTP WebSocket sessions.'
	]).

	:- public(merged_options/2).
	:- mode(merged_options(+list(compound), -list(compound)), one).
	:- info(merged_options/2, [
		comment is 'Merges validated write options with the declared default options.',
		argnames is ['UserOptions', 'MergedOptions']
	]).

	valid_option(fragment_size(Size)) :-
		(	Size == none ->
			true
		;	integer(Size),
			Size > 0
		).

	default_option(fragment_size(none)).

	merged_options(UserOptions, MergedOptions) :-
		^^merge_options(UserOptions, MergedOptions).

:- end_object.


:- object(http_websocket_session(_Role_, _Representation_),
	extends(http_websocket_messages(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Stateful WebSocket session predicates that build on top of the message layer to surface interleaved control frames, apply role-aware masking policies, and track close-handshake state. The callback-driven session loops are provided by the http_websocket_service library.',
		parameters is [
			'Role' - 'Peer role for masking policy. Possible values are ``client`` and ``server``.',
			'Representation' - 'Text representation to be used for text messages and close reasons. Possible values are ``atom`` (default), ``chars``, and ``codes``.'
		],
		remarks is [
			'Option precedence' - 'When the same read or write option is given multiple times, the first occurrence is used.'
		]
	]).

	:- public(initial_state/1).
	:- mode(initial_state(-compound), one).
	:- info(initial_state/1, [
		comment is 'Returns the initial session state term to be threaded through stateful reads.',
		argnames is ['State']
	]).

	:- public(is_state/1).
	:- mode(is_state(@term), zero_or_one).
	:- info(is_state/1, [
		comment is 'True when the argument is a valid session state term.',
		argnames is ['State']
	]).

	:- public(read_message/4).
	:- mode(read_message(+stream_or_alias, +compound, -compound, -term), one_or_error).
	:- info(read_message/4, [
		comment is 'Reads the next session-level WebSocket message from a binary stream using the given input state. Fragmented text and binary messages are reassembled across calls, interleaved control frames are surfaced immediately, and close-message state transitions are tracked in the returned state.',
		argnames is ['Stream', 'State', 'UpdatedState', 'Message'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'The inbound frame/message sequence violates RFC 6455 session rules' - domain_error(http_websocket_session_sequence, 'Frame'),
			'The inbound frame violates the current peer masking policy' - domain_error(http_websocket_session_masking, 'Frame'),
			'The inbound frame uses unsupported extensions' - domain_error(http_websocket_session_extensions, 'Frame'),
			'The inbound frame is invalid' - domain_error(http_websocket_frame, 'Frame'),
			'The inbound message text is invalid' - domain_error(http_websocket_message_text, 'Payload')
		],
		remarks is [
			'End of file' - 'Returns ``end_of_file`` only when the input state is idle and the stream is already exhausted.',
			'Masking policy' - 'Incoming frame masking is validated against the session role: client sessions expect unmasked inbound frames and server sessions expect masked inbound frames.',
			'Peer close' - 'When a close frame is read, any fragmented data message in progress is discarded. Subsequent reads from the resulting ``close_received/1`` or ``closed/2`` state are rejected.'
		]
	]).

	:- public(read_message/5).
	:- mode(read_message(+stream_or_alias, +stream_or_alias, +compound, -compound, -term), one_or_error).
	:- info(read_message/5, [
		comment is 'Reads the next session-level WebSocket message from a binary input stream using the given state and automatically orchestrates the close handshake on the given binary output stream when a close message is received.',
		argnames is ['Input', 'Output', 'State', 'UpdatedState', 'Message'],
		exceptions is [
			'``Input`` is a variable' - instantiation_error,
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'The inbound frame/message sequence violates RFC 6455 session rules' - domain_error(http_websocket_session_sequence, 'Frame'),
			'The inbound frame violates the current peer masking policy' - domain_error(http_websocket_session_masking, 'Frame'),
			'The inbound frame uses unsupported extensions' - domain_error(http_websocket_session_extensions, 'Frame'),
			'The inbound frame is invalid' - domain_error(http_websocket_frame, 'Frame'),
			'The inbound message text is invalid' - domain_error(http_websocket_message_text, 'Payload')
		],
		remarks is [
			'Close handshake' - 'When a close message is received and no close message has yet been sent for the tracked session state, a matching close message is written automatically on the output stream and the returned state records the completed handshake.'
		]
	]).

	:- public(read_message/6).
	:- mode(read_message(+stream_or_alias, +stream_or_alias, +compound, -compound, -term, +list), one_or_error).
	:- info(read_message/6, [
		comment is 'Reads the next session-level WebSocket message from a binary input stream using the given state, automatically orchestrates the close handshake on the given binary output stream, and applies optional automatic control-message policies.',
		argnames is ['Input', 'Output', 'State', 'UpdatedState', 'Message', 'Options'],
		exceptions is [
			'``Input`` is a variable' - instantiation_error,
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid read option' - domain_error(http_websocket_session_read_option, 'Option'),
			'The inbound frame/message sequence violates RFC 6455 session rules' - domain_error(http_websocket_session_sequence, 'Frame'),
			'The inbound frame violates the current peer masking policy' - domain_error(http_websocket_session_masking, 'Frame'),
			'The inbound frame uses unsupported extensions' - domain_error(http_websocket_session_extensions, 'Frame'),
			'The inbound payload length exceeds the configured limit' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The inbound message length exceeds the configured limit' - domain_error(http_websocket_message_length_limit, 'MessageLength')
		],
		remarks is [
			'Option ``auto_pong(on)``' - 'Automatically writes a pong message with the same payload when a ping message is read while still returning the ping message to the caller.',
			'Option ``auto_pong(off)``' - 'Disables automatic pong replies. This is the default.',
			'Option ``max_payload_length(Bytes)``' - 'Rejects inbound frames whose declared payload length is greater than ``Bytes`` before allocating payload storage. Use a non-negative integer.',
			'Option ``max_message_length(Bytes)``' - 'Limits the total wire payload of each text or binary message, including all fragments. A non-negative integer sets a limit and ``none`` disables it.'
		]
	]).

	:- public(write_message/2).
	:- mode(write_message(+stream_or_alias, +compound), one_or_error).
	:- info(write_message/2, [
		comment is 'Stateless convenience wrapper that writes one validated WebSocket message using the masking policy implied by the session role. Client sessions mask all outgoing frames; server sessions leave them unmasked.',
		argnames is ['Stream', 'Message'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'``Message`` contains invalid text' - domain_error(http_websocket_message_text, 'Text'),
			'The generated outbound frame is invalid' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(write_message/3).
	:- mode(write_message(+stream_or_alias, +compound, +list), one_or_error).
	:- info(write_message/3, [
		comment is 'Stateless convenience wrapper that writes one validated WebSocket message using the masking policy implied by the session role and the given write options.',
		argnames is ['Stream', 'Message', 'Options'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid write option' - domain_error(http_websocket_session_write_option, 'Option'),
			'The generated outbound frame is invalid' - domain_error(http_websocket_frame, 'Frame')
		],
		remarks is [
			'Option ``fragment_size(Size)``' - 'When writing ``text`` or ``binary`` messages, split the payload into frames of at most ``Size`` bytes. Control messages always remain single final frames.'
		]
	]).

	:- public(write_message/4).
	:- mode(write_message(+stream_or_alias, +compound, -compound, +compound), one_or_error).
	:- info(write_message/4, [
		comment is 'Writes one validated WebSocket message using the masking policy implied by the session role and updates the given session state with any close-handshake transition caused by the write.',
		argnames is ['Stream', 'State', 'UpdatedState', 'Message'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'The write violates the current close-handshake state' - domain_error(http_websocket_session_state, 'State')
		],
		remarks is [
			'Closing state' - 'After a peer close is recorded, only the matching close reply may be written. After a local close is recorded, further data messages are rejected.'
		]
	]).

	:- public(write_message/5).
	:- mode(write_message(+stream_or_alias, +compound, -compound, +compound, +list), one_or_error).
	:- info(write_message/5, [
		comment is 'Writes one validated WebSocket message using the masking policy implied by the session role and the given write options while updating the given session state with any close-handshake transition caused by the write.',
		argnames is ['Stream', 'State', 'UpdatedState', 'Message', 'Options'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid write option' - domain_error(http_websocket_session_write_option, 'Option'),
			'The write violates the current close-handshake state' - domain_error(http_websocket_session_state, 'State')
		],
		remarks is [
			'Option ``fragment_size(Size)``' - 'When writing ``text`` or ``binary`` messages, split the payload into frames of at most ``Size`` bytes. Control messages always remain single final frames.'
		]
	]).

	% protected hooks used by the http_websocket_service library session loops

	:- protected(validate_role/0).
	:- mode(validate_role, one_or_error).
	:- info(validate_role/0, [
		comment is 'Validates the session role parameter. Throws a domain error when the role is neither ``client`` nor ``server``.',
		exceptions is [
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_')
		]
	]).

	:- protected(read_session_message/5).
	:- mode(read_session_message(+stream_or_alias, +compound, +term, -compound, -term), one_or_error).
	:- info(read_session_message/5, [
		comment is 'Protected helper that validates the session role and state and reads the next session-level message, returning the updated pending-fragment bookkeeping term and the message. Close-state transitions are left to the caller.',
		argnames is ['Stream', 'State', 'MaxPayloadLength', 'Pending', 'Message'],
		exceptions is [
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'The inbound frame/message sequence violates RFC 6455 session rules' - domain_error(http_websocket_session_sequence, 'Frame'),
			'The inbound frame violates the current peer masking policy' - domain_error(http_websocket_session_masking, 'Frame'),
			'The inbound frame uses unsupported extensions' - domain_error(http_websocket_session_extensions, 'Frame')
		]
	]).

	:- protected(read_limited_session_message/5).
	:- mode(read_limited_session_message(+stream_or_alias, +compound, +compound, -compound, -term), one_or_error).
	:- info(read_limited_session_message/5, [
		comment is 'Reads the next session-level message with frame and message length limits, returning the updated pending-fragment bookkeeping term.',
		argnames is ['Stream', 'State', 'Limits', 'Pending', 'Message'],
		exceptions is [
			'The session role parameter is neither ``client`` nor ``server``' - domain_error(http_websocket_session_role, '_Role_'),
			'``Stream`` or ``State`` is a variable, or a retained fragment is not ground' - instantiation_error,
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'A retained fragment is not a byte list' - domain_error(http_websocket_payload, 'Payload'),
			'The inbound frame sequence is invalid' - domain_error(http_websocket_session_sequence, 'Frame'),
			'The inbound frame violates the peer masking policy' - domain_error(http_websocket_session_masking, 'Frame'),
			'The inbound frame uses unsupported extensions' - domain_error(http_websocket_session_extensions, 'Frame'),
			'The inbound frame is invalid' - domain_error(http_websocket_frame, 'Frame'),
			'The inbound opcode is invalid' - domain_error(http_websocket_opcode, 'Opcode'),
			'The stream ends partway through a frame' - domain_error(http_websocket_byte_sequence, end_of_file),
			'The declared payload length has an invalid encoding' - domain_error(http_websocket_frame_length, 'PayloadLength'),
			'The frame payload length exceeds the configured frame limit' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The cumulative data payload length exceeds the configured message limit' - domain_error(http_websocket_message_length_limit, 'MessageLength'),
			'The inbound text payload or close reason is invalid' - domain_error(http_websocket_message_text, 'TextBytes')
		]
	]).

	:- protected(apply_session_read/6).
	:- mode(apply_session_read(+stream_or_alias, +compound, +atom, +compound, +term, -compound), one_or_error).
	:- info(apply_session_read/6, [
		comment is 'Validates an externally read message or accepts the ``end_of_file`` sentinel, applies close-state and automatic control-message transitions, and returns the updated session state.',
		argnames is ['Output', 'State', 'AutoPong', 'Pending', 'Message', 'UpdatedState'],
		exceptions is [
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'``AutoPong`` is not a supported automatic pong setting' - domain_error(http_websocket_session_read_option, auto_pong('AutoPong')),
			'``Message`` is not ground' - instantiation_error,
			'``Message`` is neither a WebSocket message term nor ``end_of_file``' - domain_error(http_websocket_message, 'Message'),
			'``Message`` has an unsupported message type' - domain_error(http_websocket_message_type, 'Type'),
			'``Message`` has an invalid byte payload' - domain_error(http_websocket_payload, 'Payload'),
			'``Message`` has an invalid close payload' - domain_error(http_websocket_close_payload, 'Payload'),
			'The close status code in ``Message`` is invalid' - domain_error(http_websocket_close_code, 'Code'),
			'The text payload or close reason is not valid text for the selected representation' - domain_error(http_websocket_message_text, 'Text'),
			'A ping, pong, or close payload exceeds 125 bytes' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- protected(current_close_state/2).
	:- mode(current_close_state(+compound, -compound), one).
	:- info(current_close_state/2, [
		comment is 'Protected helper that returns the close-handshake component of a session state term. Open states are reported as ``open``.',
		argnames is ['State', 'CloseState']
	]).

	:- protected(close_handshake_completed/1).
	:- mode(close_handshake_completed(+compound), zero_or_one).
	:- info(close_handshake_completed/1, [
		comment is 'Protected helper that is true when the given session state records a completed close handshake.',
		argnames is ['State']
	]).

	:- protected(best_effort_protocol_error_close/3).
	:- mode(best_effort_protocol_error_close(+stream_or_alias, +compound, +callable), one).
	:- info(best_effort_protocol_error_close/3, [
		comment is 'Protected helper that writes a best-effort close message mapping the given protocol error to its close status code when the session close state still allows it. Write errors are ignored.',
		argnames is ['Output', 'State', 'Error']
	]).

	:- protected(prepare_session_state/2).
	:- mode(prepare_session_state(+compound, -compound), one_or_error).
	:- info(prepare_session_state/2, [
		comment is 'Validates a public session state and measures its retained data.',
		argnames is ['State', 'PreparedState'],
		exceptions is [
			'``State`` is a variable or a retained fragment is not ground' - instantiation_error,
			'``State`` is not a valid WebSocket session state' - domain_error(http_websocket_session_state, 'State'),
			'A retained fragment is not a byte list' - domain_error(http_websocket_payload, 'Payload')
		]
	]).

	:- protected(public_session_state/2).
	:- mode(public_session_state(+compound, -compound), one).
	:- info(public_session_state/2, [
		comment is 'Returns the public form of a prepared session state.',
		argnames is ['PreparedState', 'State']
	]).

	:- protected(read_prepared_message/6).
	:- mode(read_prepared_message(+stream_or_alias, +stream_or_alias, +compound, -compound, -term, +compound), one_or_error).
	:- info(read_prepared_message/6, [
		comment is 'Reads a message using prepared state and resolved read options.',
		argnames is ['Input', 'Output', 'State', 'UpdatedState', 'Message', 'ReadOptions'],
		exceptions is [
			'The read or automatic reply violates the current close-handshake state' - domain_error(http_websocket_session_state, 'State'),
			'The inbound frame sequence is invalid' - domain_error(http_websocket_session_sequence, 'Frame'),
			'The inbound frame violates the peer masking policy' - domain_error(http_websocket_session_masking, 'Frame'),
			'The inbound frame uses unsupported extensions' - domain_error(http_websocket_session_extensions, 'Frame'),
			'The inbound frame is invalid' - domain_error(http_websocket_frame, 'Frame'),
			'The inbound opcode is invalid' - domain_error(http_websocket_opcode, 'Opcode'),
			'The stream ends partway through a frame' - domain_error(http_websocket_byte_sequence, end_of_file),
			'The declared payload length has an invalid encoding' - domain_error(http_websocket_frame_length, 'PayloadLength'),
			'The frame payload length exceeds the configured frame limit' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The cumulative data payload length exceeds the configured message limit' - domain_error(http_websocket_message_length_limit, 'MessageLength'),
			'The inbound text payload or close reason is invalid' - domain_error(http_websocket_message_text, 'TextBytes'),
			'The masking-key hook returns a non-ground key for an automatic reply' - instantiation_error,
			'The masking-key hook returns an invalid key for an automatic reply' - domain_error(http_websocket_masking_key, 'Key')
		]
	]).

	:- protected(read_prepared_session_message/5).
	:- mode(read_prepared_session_message(+stream_or_alias, +compound, +compound, -term, -term), one_or_error).
	:- info(read_prepared_session_message/5, [
		comment is 'Reads a session message using prepared state and resolved limits.',
		argnames is ['Input', 'State', 'Limits', 'Pending', 'Message'],
		exceptions is [
			'The inbound frame sequence is invalid' - domain_error(http_websocket_session_sequence, 'Frame'),
			'The inbound frame violates the peer masking policy' - domain_error(http_websocket_session_masking, 'Frame'),
			'The inbound frame uses unsupported extensions' - domain_error(http_websocket_session_extensions, 'Frame'),
			'The inbound frame is invalid' - domain_error(http_websocket_frame, 'Frame'),
			'The inbound opcode is invalid' - domain_error(http_websocket_opcode, 'Opcode'),
			'The stream ends partway through a frame' - domain_error(http_websocket_byte_sequence, end_of_file),
			'The declared payload length has an invalid encoding' - domain_error(http_websocket_frame_length, 'PayloadLength'),
			'The frame payload length exceeds the configured frame limit' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The cumulative data payload length exceeds the configured message limit' - domain_error(http_websocket_message_length_limit, 'MessageLength'),
			'The inbound text payload or close reason is invalid' - domain_error(http_websocket_message_text, 'TextBytes')
		]
	]).

	:- protected(apply_prepared_session_read/6).
	:- mode(apply_prepared_session_read(+stream_or_alias, +compound, +atom, +term, +term, -compound), one_or_error).
	:- info(apply_prepared_session_read/6, [
		comment is 'Applies the effects of a read to prepared session state.',
		argnames is ['Output', 'State', 'AutoPong', 'Pending', 'Message', 'UpdatedState'],
		exceptions is [
			'The automatic reply violates the current close-handshake state' - domain_error(http_websocket_session_state, 'State'),
			'The masking-key hook returns a non-ground key for an automatic reply' - instantiation_error,
			'The masking-key hook returns an invalid key for an automatic reply' - domain_error(http_websocket_masking_key, 'Key')
		]
	]).

	:- protected(write_prepared_message/5).
	:- mode(write_prepared_message(+stream_or_alias, +compound, -compound, +compound, +term), one_or_error).
	:- info(write_prepared_message/5, [
		comment is 'Writes a prepared outbound message using prepared session state and the resolved fragment size.',
		argnames is ['Output', 'State', 'UpdatedState', 'PreparedMessage', 'FragmentSize'],
		exceptions is [
			'The write violates the current close-handshake state' - domain_error(http_websocket_session_state, 'State'),
			'The masking-key hook returns a non-ground key' - instantiation_error,
			'The masking-key hook returns an invalid key' - domain_error(http_websocket_masking_key, 'Key'),
			'The frame length exceeds the maximum encodable length' - domain_error(http_websocket_frame_length, 'PayloadLength')
		]
	]).

	:- protected(best_effort_prepared_error_close/3).
	:- mode(best_effort_prepared_error_close(+stream_or_alias, +compound, +term), one).
	:- info(best_effort_prepared_error_close/3, [
		comment is 'Attempts a protocol-error close using prepared session state and ignores errors from preparing or writing the reply.',
		argnames is ['Output', 'State', 'Error']
	]).

	:- protected(generate_masking_key/1).
	:- mode(generate_masking_key(-list(byte)), one).
	:- info(generate_masking_key/1, [
		comment is 'Protected hook that returns the four-byte masking key to use for outgoing client frames. The default implementation delegates to ``crypto::random_bytes/2``.',
		argnames is ['Key']
	]).

	:- uses(list, [
		append/3, length/2, memberchk/2, reverse/2
	]).

	:- uses(crypto, [
		random_bytes/2
	]).

	initial_state(session_state(idle)).

	is_state(State) :-
		catch(validate_state(State, _Pending, _Close), _, fail).

	read_message(Stream, State0, State, Message) :-
		(	var(Stream) ->
			instantiation_error
		;	validate_role,
			validate_state(State0, Pending0, Close0),
			read_message_state(Stream, Pending0, Close0, limits(none, none), Pending, Close, Message),
			output_state(Pending, Close, PreparedState),
			public_session_state(PreparedState, State)
		).

	read_message(Input, Output, State0, State, Message) :-
		read_message(Input, Output, State0, State, Message, []).

	read_message(Input, Output, State0, State, Message, Options) :-
		(	var(Input) ->
			instantiation_error
		;	var(Output) ->
			instantiation_error
		;	validate_role,
			parse_read_options(Options, AutoPong, Limits),
			prepare_session_state(State0, Prepared0),
			read_prepared_message(Input, Output, Prepared0, Prepared, Message, read_options(AutoPong, Limits)),
			public_session_state(Prepared, State)
		).

	write_message(Stream, Message) :-
		write_message(Stream, Message, []).

	write_message(Stream, Message, Options) :-
		(	var(Stream) ->
			instantiation_error
		;	validate_role,
			parse_write_options(Options, FragmentSize),
			^^prepare_message(Message, Prepared),
			write_prepared_message(Stream, session_state(idle), _State, Prepared, FragmentSize)
		).

	write_message(Stream, State0, State, Message) :-
		write_message(Stream, State0, State, Message, []).

	write_message(Stream, State0, State, Message, Options) :-
		(	var(Stream) ->
			instantiation_error
		;	validate_role,
			prepare_session_state(State0, Prepared0),
			parse_write_options(Options, FragmentSize),
			^^prepare_message(Message, PreparedMessage),
			write_prepared_message(Stream, Prepared0, PreparedState, PreparedMessage, FragmentSize),
			public_session_state(PreparedState, State)
		).

	validate_role :-
		(	_Role_ == client ->
			true
		;	_Role_ == server ->
			true
		;	domain_error(http_websocket_session_role, _Role_)
		).

	validate_state(State0, Pending, Close) :-
		(	var(State0) ->
			instantiation_error
		;	State0 == session_state(idle) ->
			Pending = idle,
			Close = open
		;	State0 = session_state(Pending0) ->
			validate_pending_state(Pending0, Pending),
			Close = open
		;	State0 = session_state(Pending0, Close0) ->
			validate_pending_state(Pending0, Pending),
			validate_close_state(Close0, Close)
		;	domain_error(http_websocket_session_state, State0)
		).

	validate_pending_state(idle, idle) :-
		!.
	validate_pending_state(fragment(Type, Chunks), fragment(Type, Chunks, Length)) :-
		!,
		validate_pending_fragment(Type, Chunks, Length).
	validate_pending_state(Pending0, _Pending) :-
		domain_error(http_websocket_session_state, session_state(Pending0)).

	validate_pending_fragment(Type, Chunks, Length) :-
		(	(Type == text; Type == binary),
			Chunks = [_| _],
			pending_chunks_length(Chunks, 0, Length) ->
			true
		;	domain_error(http_websocket_session_state, session_state(fragment(Type, Chunks)))
		).

	validate_close_state(open, open) :-
		!.
	validate_close_state(close_sent(Payload0), close_sent(Payload)) :-
		!,
		normalize_close_state_payload(Payload0, Payload).
	validate_close_state(close_received(Payload0), close_received(Payload)) :-
		!,
		normalize_close_state_payload(Payload0, Payload).
	validate_close_state(closed(SentPayload0, ReceivedPayload0), closed(SentPayload, ReceivedPayload)) :-
		!,
		normalize_close_state_payload(SentPayload0, SentPayload),
		normalize_close_state_payload(ReceivedPayload0, ReceivedPayload).
	validate_close_state(CloseState, _Close) :-
		domain_error(http_websocket_session_state, session_state(idle, CloseState)).

	normalize_close_state_payload(Payload0, Payload) :-
		(	catch(^^encode_message(message(close, Payload0), message(close, Payload), _Opcode, _PayloadBytes), _, fail) ->
			true
		;	domain_error(http_websocket_session_state, session_state(idle, Payload0))
		).

	output_state(Pending, open, session_state(Pending)) :-
		!.
	output_state(Pending, Close, session_state(Pending, Close)).

	prepare_session_state(State0, Prepared) :-
		validate_state(State0, Pending, Close),
		output_state(Pending, Close, Prepared).

	public_session_state(Prepared, State) :-
		session_state_parts(Prepared, Pending0, Close),
		public_pending_state(Pending0, Pending),
		output_state(Pending, Close, State).

	public_pending_state(idle, idle).
	public_pending_state(fragment(Type, Chunks), fragment(Type, Chunks)).
	public_pending_state(fragment(Type, Chunks, _Length), fragment(Type, Chunks)).

	session_state_parts(session_state(Pending), Pending, open) :-
		!.
	session_state_parts(session_state(Pending, Close), Pending, Close).

	read_session_message(Stream, State0, MaxPayloadLength, Pending, Message) :-
		read_limited_session_message(Stream, State0, limits(MaxPayloadLength, none), Pending, Message).

	read_limited_session_message(Stream, State0, Limits, Pending, Message) :-
		validate_role,
		prepare_session_state(State0, Prepared),
		read_prepared_session_message(Stream, Prepared, Limits, Pending0, Message),
		public_pending_state(Pending0, Pending).

	read_prepared_message(Input, Output, State0, State, Message, read_options(AutoPong, Limits)) :-
		session_state_parts(State0, Pending0, Close0),
		read_message_state(Input, Pending0, Close0, Limits, Pending, Close1, Message),
		maybe_auto_control_message(Output, Pending, Close1, Message, AutoPong, none, Close),
		output_state(Pending, Close, State).

	read_prepared_session_message(Stream, State, Limits, Pending, Message) :-
		session_state_parts(State, Pending0, _Close),
		read_pending_message(Stream, Pending0, Limits, Pending, Message).

	apply_session_read(Output, State0, AutoPong, Pending0, Message, State) :-
		validate_state(State0, _Pending, Close0),
		(	http_websocket_session_read_options::valid_option(auto_pong(AutoPong)) ->
			true
		;	domain_error(http_websocket_session_read_option, auto_pong(AutoPong))
		),
		(	Message == end_of_file ->
			output_state(Pending0, Close0, State)
		;	AutoPong == on, nonvar(Message), Message = message(Type, Payload), Type == ping ->
			^^prepare_message(message(pong, Payload), Prepared),
			write_prepared_message_state(Output, Pending0, Close0, Prepared, none, Close),
			output_state(Pending0, Close, State)
		;	nonvar(Message), Message = message(Type, _), Type == close ->
			^^prepare_message(Message, PreparedClose),
			PreparedClose = prepared(Normalized, _, _),
			apply_read_transition(Output, Close0, AutoPong, Pending0, Normalized, PreparedClose, State)
		;	^^encode_message(Message, Normalized, _Opcode, _Bytes),
			apply_read_transition(Output, Close0, AutoPong, Pending0, Normalized, none, State)
		).

	apply_prepared_session_read(Output, State0, AutoPong, Pending0, Message, State) :-
		current_close_state(State0, Close0),
		apply_read_transition(Output, Close0, AutoPong, Pending0, Message, none, State).

	apply_read_transition(Output, Close0, AutoPong, Pending0, Message, PreparedClose, State) :-
		pending_after_read(Pending0, Message, Pending),
		update_close_state_after_read(Close0, Message, Close1),
		maybe_auto_control_message(Output, Pending, Close1, Message, AutoPong, PreparedClose, Close),
		output_state(Pending, Close, State).

	current_close_state(session_state(_Pending), open) :-
		!.
	current_close_state(session_state(_Pending, Close), Close).

	close_handshake_completed(session_state(_Pending, closed(_SentPayload, _ReceivedPayload))).

	best_effort_protocol_error_close(Output, State0, Error) :-
		(	protocol_error_close_payload(Error, _) ->
			prepare_session_state(State0, PreparedState),
			best_effort_prepared_error_close(Output, PreparedState, Error)
		;	true
		).

	best_effort_prepared_error_close(Output, State0, Error) :-
		(	protocol_error_close_payload(Error, Payload),
			current_close_state(State0, Close),
			protocol_error_close_state(Close) ->
			catch(
				(	^^prepare_message(message(close, Payload), Prepared),
					write_prepared_message(Output, State0, _State, Prepared, none)
				),
				_,
				true
			)
		;	true
		).

	protocol_error_close_state(open).
	protocol_error_close_state(close_received(_Payload)).

	protocol_error_close_payload(error(domain_error(http_websocket_session_sequence, _Frame), _Context), status(1002)).
	protocol_error_close_payload(error(domain_error(http_websocket_session_masking, _Frame), _Context), status(1002)).
	protocol_error_close_payload(error(domain_error(http_websocket_session_extensions, _Frame), _Context), status(1002)).
	protocol_error_close_payload(error(domain_error(http_websocket_frame, _Frame), _Context), status(1002)).
	protocol_error_close_payload(error(domain_error(http_websocket_opcode, _Opcode), _Context), status(1002)).
	protocol_error_close_payload(error(domain_error(http_websocket_byte_sequence, _Bytes), _Context), status(1002)).
	protocol_error_close_payload(error(domain_error(http_websocket_frame_length, _Length), _Context), status(1002)).
	protocol_error_close_payload(error(domain_error(http_websocket_close_payload, _Payload), _Context), status(1002)).
	protocol_error_close_payload(error(domain_error(http_websocket_message_text, _Payload), _Context), status(1007)).
	protocol_error_close_payload(error(domain_error(http_websocket_payload_length_limit, _PayloadLength), _Context), status(1009)).
	protocol_error_close_payload(error(domain_error(http_websocket_message_length_limit, _MessageLength), _Context), status(1009)).

	read_message_state(Stream, Pending0, Close0, Limits, Pending, Close, Message) :-
		validate_read_close_state(Pending0, Close0),
		read_pending_message(Stream, Pending0, Limits, Pending0b, Message),
		pending_after_read(Pending0b, Message, Pending),
		update_close_state_after_read(Close0, Message, Close).

	validate_read_close_state(_Pending0, open) :-
		!.
	validate_read_close_state(_Pending0, close_sent(_Payload)) :-
		!.
	validate_read_close_state(Pending0, Close0) :-
		output_state(Pending0, Close0, PreparedState),
		public_session_state(PreparedState, State),
		domain_error(http_websocket_session_state, State).

	pending_after_read(_Pending0, message(close, _Payload), idle) :-
		!.
	pending_after_read(Pending0, _Message, Pending0).

	update_close_state_after_read(Close0, end_of_file, Close0) :-
		!.
	update_close_state_after_read(Close0, message(close, Payload), Close) :-
		!,
		next_close_state_after_read(Close0, Payload, Close).
	update_close_state_after_read(Close0, _Message, Close0).

	next_close_state_after_read(open, Payload, close_received(Payload)) :-
		!.
	next_close_state_after_read(close_sent(SentPayload), Payload, closed(SentPayload, Payload)) :-
		!.
	next_close_state_after_read(close_received(Payload), _NewPayload, close_received(Payload)) :-
		!.
	next_close_state_after_read(closed(SentPayload, ReceivedPayload), _Payload, closed(SentPayload, ReceivedPayload)).

	pending_chunks_length(Chunks, Length0, Length) :-
		(	Chunks == [] ->
			Length = Length0
		;	nonvar(Chunks),
			Chunks = [Chunk| Rest],
			^^normalize_frame(frame(final, binary, Chunk, []), _Frame, no, [], ChunkLength),
			Length1 is Length0 + ChunkLength,
			pending_chunks_length(Rest, Length1, Length)
		).

	read_pending_message(Stream, idle, Limits, Pending, Message) :-
		!,
		^^read_message_frame(Stream, Limits, 0, Frame, Length),
		read_idle_frame(Frame, Stream, Limits, Length, Pending, Message).
	read_pending_message(Stream, fragment(Type, Chunks, Length), Limits, Pending, Message) :-
		Limits = limits(_, MaxMessageLength),
		(	MaxMessageLength \== none, Length > MaxMessageLength ->
			domain_error(http_websocket_message_length_limit, Length)
		;	read_fragmented_message(Stream, Type, Chunks, Limits, Length, Pending, Message)
		).

	read_idle_frame(end_of_file, _Stream, _Limits, _Length, idle, end_of_file) :-
		!.
	read_idle_frame(Frame, Stream, Limits, Length, Pending, Message) :-
		Frame = frame(Final, Opcode, Payload, Properties),
		validate_incoming_frame(Frame, Properties),
		(	Opcode == continuation ->
			domain_error(http_websocket_session_sequence, Frame)
		;	Final == final ->
			Pending = idle,
			^^decode_frame_payload(Opcode, Payload, Message)
		;	read_fragmented_message(Stream, Opcode, [Payload], Limits, Length, Pending, Message)
		).

	read_fragmented_message(Stream, Type, Chunks, Limits, Length0, Pending, Message) :-
		^^read_message_frame(Stream, Limits, Length0, Frame, Length),
		read_fragment_frame(Frame, Stream, Type, Chunks, Limits, Length, Pending, Message).

	read_fragment_frame(end_of_file, _Stream, _Type, _Chunks, _Limits, _Length, _Pending, _Message) :-
		domain_error(http_websocket_session_sequence, end_of_file).
	read_fragment_frame(Frame, Stream, Type, Chunks, Limits, Length, Pending, Message) :-
		Frame = frame(Final, Opcode, Payload, Properties),
		validate_incoming_frame(Frame, Properties),
		(	Opcode == continuation ->
			(	Payload == [] ->
				Chunks1 = Chunks
			;	Chunks1 = [Payload| Chunks]
			),
			(	Final == final ->
				reverse(Chunks1, OrderedChunks),
				append_chunks(OrderedChunks, Bytes, []),
				Pending = idle,
				^^decode_frame_payload(Type, Bytes, Message)
			;	read_fragmented_message(Stream, Type, Chunks1, Limits, Length, Pending, Message)
			)
		;	data_opcode(Opcode) ->
			domain_error(http_websocket_session_sequence, Frame)
		;	Pending = fragment(Type, Chunks, Length),
			^^decode_frame_payload(Opcode, Payload, Message)
		).

	validate_incoming_frame(Frame, Properties) :-
		(	memberchk(reserved_bits(_), Properties) ->
			domain_error(http_websocket_session_extensions, Frame)
		;	validate_incoming_frame_masking(Frame, Properties)
		).

	validate_incoming_frame_masking(Frame, Properties) :-
		(	memberchk(masking_key(_), Properties) ->
			PeerRole = server
		;	PeerRole = client
		),
		(	_Role_ == PeerRole ->
			true
		;	domain_error(http_websocket_session_masking, Frame)
		).

	parse_read_options(Options, AutoPong, limits(MaxPayloadLength, MaxMessageLength)) :-
		check_read_options(Options),
		http_websocket_session_read_options::merged_options(Options, MergedOptions),
		http_websocket_session_read_options::option(auto_pong(AutoPong), MergedOptions),
		http_websocket_session_read_options::option(max_payload_length(MaxPayloadLength), MergedOptions),
		http_websocket_session_read_options::option(max_message_length(MaxMessageLength), MergedOptions).

	check_read_options(Options) :-
		catch(
			http_websocket_session_read_options::check_options(Options),
			error(domain_error(option, Option), _),
			domain_error(http_websocket_session_read_option, Option)
		).

	parse_write_options(Options, FragmentSize) :-
		check_write_options(Options),
		http_websocket_session_write_options::merged_options(Options, MergedOptions),
		http_websocket_session_write_options::option(fragment_size(FragmentSize), MergedOptions).

	check_write_options(Options) :-
		catch(
			http_websocket_session_write_options::check_options(Options),
			error(domain_error(option, Option), _),
			domain_error(http_websocket_session_write_option, Option)
		).

	write_prepared_message(Stream, State0, State, Prepared, FragmentSize) :-
		session_state_parts(State0, Pending, Close0),
		write_prepared_message_state(Stream, Pending, Close0, Prepared, FragmentSize, Close),
		output_state(Pending, Close, State).

	write_prepared_message_state(Stream, Pending, Close0, prepared(Message, PayloadBytes, Length), FragmentSize, Close) :-
		validate_write_close_state(Pending, Close0, Message),
		Message = message(Opcode, _),
		write_encoded_message(Stream, Opcode, PayloadBytes, Length, FragmentSize),
		flush_output(Stream),
		update_close_state_after_write(Close0, Message, Close).

	validate_write_close_state(_Pending0, open, _Message) :-
		!.
	validate_write_close_state(_Pending0, close_sent(_SentPayload), message(Type, _MessagePayload)) :-
		\+ data_opcode(Type),
		!.
	validate_write_close_state(_Pending0, close_received(_ReceivedPayload), message(close, _Payload)) :-
		!.
	validate_write_close_state(Pending0, Close0, _Message) :-
		output_state(Pending0, Close0, PreparedState),
		public_session_state(PreparedState, State),
		domain_error(http_websocket_session_state, State).

	update_close_state_after_write(Close0, message(close, Payload), Close) :-
		!,
		next_close_state_after_write(Close0, Payload, Close).
	update_close_state_after_write(Close0, _Message, Close0).

	next_close_state_after_write(open, Payload, close_sent(Payload)) :-
		!.
	next_close_state_after_write(close_received(ReceivedPayload), Payload, closed(Payload, ReceivedPayload)) :-
		!.
	next_close_state_after_write(close_sent(SentPayload), _Payload, close_sent(SentPayload)) :-
		!.
	next_close_state_after_write(closed(SentPayload, ReceivedPayload), _Payload, closed(SentPayload, ReceivedPayload)).

	maybe_auto_control_message(Output, Pending, close_received(Payload), message(close, _MessagePayload), _AutoPong, PreparedClose, Close) :-
		!,
		(	PreparedClose = prepared(message(close, Payload), _, _) ->
			Prepared = PreparedClose
		;	^^prepare_message(message(close, Payload), Prepared)
		),
		write_prepared_message_state(Output, Pending, close_received(Payload), Prepared, none, Close).
	maybe_auto_control_message(Output, Pending, Close0, message(ping, Payload), on, _PreparedClose, Close) :-
		!,
		length(Payload, Length),
		write_prepared_message_state(Output, Pending, Close0, prepared(message(pong, Payload), Payload, Length), none, Close).
	maybe_auto_control_message(_Output, _Pending, Close, _Message, _AutoPong, _PreparedClose, Close).

	write_encoded_message(Stream, Opcode, Payload, Length, FragmentSize) :-
		(	data_opcode(Opcode),
			FragmentSize \== none,
			Length > FragmentSize ->
			take_payload_chunk(Payload, FragmentSize, Chunk, Rest),
			write_session_frame(Stream, more, Opcode, Chunk, FragmentSize),
			Remaining is Length - FragmentSize,
			write_encoded_message_continuations(Stream, Rest, Remaining, FragmentSize)
		;	write_session_frame(Stream, final, Opcode, Payload, Length)
		).

	write_encoded_message_continuations(Stream, Payload, Length, FragmentSize) :-
		(	Length > FragmentSize ->
			take_payload_chunk(Payload, FragmentSize, Chunk, Rest),
			write_session_frame(Stream, more, continuation, Chunk, FragmentSize),
			Remaining is Length - FragmentSize,
			write_encoded_message_continuations(Stream, Rest, Remaining, FragmentSize)
		;	write_session_frame(Stream, final, continuation, Payload, Length)
		).

	data_opcode(text).
	data_opcode(binary).

	write_session_frame(Stream, Final, Opcode, Payload, Length) :-
		(	_Role_ == client ->
			::generate_masking_key(Key),
			(	ground(Key) ->
				^^validate_masking_key(Key)
			;	instantiation_error
			)
		;	Key = no
		),
		^^write_frame_data(Stream, Final, Opcode, Payload, Key, [], Length).

	generate_masking_key(Key) :-
		random_bytes(4, Key).

	take_payload_chunk(Rest, 0, [], Rest) :-
		!.
	take_payload_chunk([Byte| Bytes], Remaining, [Byte| Chunk], Rest) :-
		NextRemaining is Remaining - 1,
		take_payload_chunk(Bytes, NextRemaining, Chunk, Rest).

	append_chunks([], Bytes, Bytes).
	append_chunks([Chunk| Chunks], Bytes0, Bytes) :-
		append(Chunk, Bytes1, Bytes0),
		append_chunks(Chunks, Bytes1, Bytes).

:- end_object.


:- object(http_websocket_client_session,
	extends(http_websocket_session(client, atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-06-26,
		comment is 'Stateful WebSocket session predicates for client-side use with atom text representation.'
	]).

:- end_object.


:- object(http_websocket_server_session,
	extends(http_websocket_session(server, atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-06-26,
		comment is 'Stateful WebSocket session predicates for server-side use with atom text representation.'
	]).

:- end_object.
