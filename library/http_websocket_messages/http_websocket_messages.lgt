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


:- object(http_websocket_messages(_Representation_),
	extends(protected::http_websocket_frames),
	imports(options)).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-16,
		comment is 'Transport-neutral WebSocket message predicates built on top of the http_websocket frame layer.',
		remarks is [
			'Fragmentation model' - 'This layer reassembles fragmented text and binary messages only when all continuation frames arrive contiguously. Interleaved control frames during fragmented messages raise ``http_websocket_message_sequence``. Use ``http_websocket_session`` for RFC 6455 live-stream processing that must surface interleaved control frames while reassembling data messages.'
		],
		parameters is [
			'Representation' - 'Selects atoms (``atom``), lists of characters (``chars``), or lists of character codes (``codes``) for text payloads and close reasons.'
		]
	]).

	:- public(message/3).
	:- mode(message(+atom, ++term, -compound), one_or_error).
	:- info(message/3, [
		comment is 'Constructs a validated normalized WebSocket message term from the message type atom and payload term.',
		argnames is ['Type', 'Payload', 'Message'],
		exceptions is [
			'``Type`` or ``Payload`` is not ground' - instantiation_error,
			'``Type`` is not a supported WebSocket message type' - domain_error(http_websocket_message_type, 'Type'),
			'``Payload`` for a binary, ping, or pong message is not a valid byte list' - domain_error(http_websocket_payload, 'Payload'),
			'``Payload`` is not a valid WebSocket close payload' - domain_error(http_websocket_close_payload, 'Payload'),
			'The close status code in ``Payload`` is invalid' - domain_error(http_websocket_close_code, 'Code'),
			'The text payload or close reason is not valid text for the selected representation' - domain_error(http_websocket_message_text, 'Text'),
			'A ping, pong, or close payload exceeds 125 bytes' - domain_error(http_websocket_frame, 'Frame')
		],
		remarks is [
			'Type ``text``' - 'Payload is text in the selected text representation.',
			'Type ``binary``' - 'Payload is a list of bytes.',
			'Type ``ping`` or ``pong``' - 'Payload is a list of bytes.',
			'Type ``close``' - 'Payload is one of ``empty``, ``status(Code)``, or ``status(Code, Reason)``. An empty reason is normalized to ``status(Code)``.'
		]
	]).

	:- public(is_message/1).
	:- mode(is_message(@term), zero_or_one).
	:- info(is_message/1, [
		comment is 'True when the argument is a valid normalized WebSocket message term.',
		argnames is ['Message']
	]).

	:- public(read_message/2).
	:- mode(read_message(+stream_or_alias, -term), one_or_error).
	:- info(read_message/2, [
		comment is 'Reads one WebSocket message from a binary stream. Continuation frames are reassembled for text and binary messages when they arrive contiguously. Returns ``end_of_file`` when the stream is already exhausted.',
		argnames is ['Stream', 'Message'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'The inbound frames do not form a valid normalized WebSocket message sequence' - domain_error(http_websocket_message_sequence, 'Frame'),
			'The inbound frame is invalid' - domain_error(http_websocket_frame, 'Frame'),
			'The inbound message payload is invalid' - domain_error(http_websocket_message, 'Message'),
			'The inbound message text is invalid for the selected text representation' - domain_error(http_websocket_message_text, 'Text'),
			'The inbound payload length exceeds the default limit' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The inbound message length exceeds the default limit' - domain_error(http_websocket_message_length_limit, 'MessageLength')
		],
		remarks is [
			'Read limits' - 'Uses the declared ``max_payload_length/1`` and ``max_message_length/1`` defaults.',
			'Interleaved control frames' - 'Control frames interleaved in the middle of a fragmented data message are not surfaced by this simplified layer and instead raise ``http_websocket_message_sequence``. Use ``http_websocket_session`` when interleaved control frames must be handled while a fragmented message is in progress.'
		]
	]).

	:- public(read_message/3).
	:- mode(read_message(+stream_or_alias, -term, +list), one_or_error).
	:- info(read_message/3, [
		comment is 'Reads one WebSocket message, optionally limiting individual frame payloads and the total size of each text or binary message.',
		argnames is ['Stream', 'Message', 'Options'],
		remarks is [
			'Limits' - 'Use a non-negative integer or ``none`` (the default) for ``max_payload_length/1`` and ``max_message_length/1``. Limits are in wire payload bytes.'
		],
		exceptions is [
			'The inbound message length exceeds the configured limit' - domain_error(http_websocket_message_length_limit, 'MessageLength')
		]
	]).

	:- public(write_message/2).
	:- mode(write_message(+stream_or_alias, ++compound), one_or_error).
	:- info(write_message/2, [
		comment is 'Writes one validated WebSocket message as a single final frame to a binary stream and flushes the stream.',
		argnames is ['Stream', 'Message'],
		exceptions is [
			'``Stream`` is a variable or ``Message`` is not ground' - instantiation_error,
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'``Message`` has an unsupported message type' - domain_error(http_websocket_message_type, 'Type'),
			'``Message`` has an invalid close payload' - domain_error(http_websocket_close_payload, 'Payload'),
			'``Message`` has invalid text for the selected text representation' - domain_error(http_websocket_message_text, 'Text')
		]
	]).

	:- public(type/2).
	:- mode(type(++compound, -atom), one_or_error).
	:- info(type/2, [
		comment is 'Returns the type atom of a validated WebSocket message term.',
		argnames is ['Message', 'Type'],
		exceptions is [
			'``Message`` is not ground' - instantiation_error,
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'``Message`` has an unsupported message type' - domain_error(http_websocket_message_type, 'Type')
		]
	]).

	:- public(payload/2).
	:- mode(payload(++compound, -term), one_or_error).
	:- info(payload/2, [
		comment is 'Returns the normalized payload of a validated WebSocket message term.',
		argnames is ['Message', 'Payload'],
		exceptions is [
			'``Message`` is not ground' - instantiation_error,
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'``Message`` has an unsupported message type' - domain_error(http_websocket_message_type, 'Type')
		]
	]).

	:- protected(encode_message/4).
	:- mode(encode_message(++compound, -compound, -atom, -list(byte)), one_or_error).
	:- info(encode_message/4, [
		comment is 'Protected helper that normalizes a WebSocket message term and returns the normalized term together with the corresponding frame opcode and payload bytes.',
		argnames is ['Message', 'NormalizedMessage', 'Opcode', 'PayloadBytes'],
		exceptions is [
			'``Message`` is not ground' - instantiation_error,
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'``Message`` has an unsupported message type' - domain_error(http_websocket_message_type, 'Type'),
			'``Message`` has an invalid close payload' - domain_error(http_websocket_close_payload, 'Payload'),
			'The close status code in ``Message`` is invalid' - domain_error(http_websocket_close_code, 'Code'),
			'``Message`` has invalid text for the selected text representation' - domain_error(http_websocket_message_text, 'Text')
		]
	]).

	:- protected(prepare_message/2).
	:- mode(prepare_message(++compound, -compound), one_or_error).
	:- info(prepare_message/2, [
		comment is 'Validates and prepares an outbound message, retaining the normalized message, payload bytes, and payload length.',
		argnames is ['Message', 'Prepared'],
		exceptions is [
			'``Message`` is not ground' - instantiation_error,
			'``Message`` is not a WebSocket message term' - domain_error(http_websocket_message, 'Message'),
			'``Message`` has an unsupported message type' - domain_error(http_websocket_message_type, 'Type'),
			'The binary, ping, or pong payload is not a byte list' - domain_error(http_websocket_payload, 'Payload'),
			'The close payload is invalid' - domain_error(http_websocket_close_payload, 'Payload'),
			'The close status code is invalid' - domain_error(http_websocket_close_code, 'Code'),
			'The text payload or close reason is invalid for the selected text representation' - domain_error(http_websocket_message_text, 'Text'),
			'A ping, pong, or close payload exceeds 125 bytes' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- protected(decode_message/3).
	:- mode(decode_message(+atom, +list(byte), -compound), one_or_error).
	:- info(decode_message/3, [
		comment is 'Protected helper that decodes payload bytes for the given message type atom into a normalized WebSocket message term.',
		argnames is ['Type', 'PayloadBytes', 'Message'],
		exceptions is [
			'``Type`` or ``PayloadBytes`` is a variable' - instantiation_error,
			'``Type`` is neither a variable nor a supported WebSocket message type' - domain_error(http_websocket_message_type, 'Type'),
			'``PayloadBytes`` is neither a variable nor a valid byte list' - domain_error(http_websocket_payload, 'PayloadBytes'),
			'A close payload has just one byte, or a ping, pong, or close payload exceeds 125 bytes' - domain_error(http_websocket_frame, 'Frame'),
			'``PayloadBytes`` contains an invalid close code' - domain_error(http_websocket_close_code, 'Code'),
			'``PayloadBytes`` does not decode to valid text for the selected text representation' - domain_error(http_websocket_message_text, 'PayloadBytes')
		]
	]).

	:- protected(decode_frame_payload/3).
	:- mode(decode_frame_payload(+atom, +list(byte), -compound), one_or_error).
	:- info(decode_frame_payload/3, [
		comment is 'Decodes a payload already validated by the frame reader.',
		argnames is ['Opcode', 'PayloadBytes', 'Message'],
		exceptions is [
			'The text payload or close reason is invalid for the selected text representation' - domain_error(http_websocket_message_text, 'TextBytes')
		]
	]).

	:- protected(read_message_frame/5).
	:- mode(read_message_frame(+stream_or_alias, +compound, +integer, -term, -integer), one_or_error).
	:- info(read_message_frame/5, [
		comment is 'Reads a frame within the given frame and message limits. When a message limit is configured, tracks the cumulative length of its data frames.',
		argnames is ['Stream', 'Limits', 'PreviousLength', 'Frame', 'MessageLength'],
		exceptions is [
			'The stream ends partway through a frame' - domain_error(http_websocket_byte_sequence, end_of_file),
			'The inbound opcode is invalid' - domain_error(http_websocket_opcode, 'Opcode'),
			'The declared payload length has an invalid encoding' - domain_error(http_websocket_frame_length, 'PayloadLength'),
			'The frame payload length exceeds the configured frame limit' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The data frame payload length exceeds the default data limit' - domain_error(http_websocket_data_payload_length_limit, 'PayloadLength'),
			'The cumulative data payload length exceeds the configured message limit' - domain_error(http_websocket_message_length_limit, 'MessageLength'),
			'The inbound control frame is invalid' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- protected(validate_text_representation/0).
	:- mode(validate_text_representation, one_or_error).
	:- info(validate_text_representation/0, [
		comment is 'Checks the representation parameter before starting a session.',
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither ``atom``, ``chars``, nor ``codes``' - domain_error(http_websocket_text_representation, 'Representation')
		]
	]).

	:- protected(atom_text/2).
	:- mode(atom_text(+atom, -term), one).
	:- info(atom_text/2, [
		comment is 'Converts an atom to the selected WebSocket payload representation.',
		argnames is ['Atom', 'Text']
	]).

	:- uses(list, [
		append/3, length/2, memberchk/2, reverse/2
	]).

	valid_option(max_payload_length(Length)) :-
		^^valid_option(max_payload_length(Length)).
	valid_option(max_message_length(Length)) :-
		^^valid_length_limit(Length).

	default_option(max_payload_length(Length)) :-
		^^default_option(max_payload_length(Length)).
	default_option(max_message_length(none)).

	validate_text_representation :-
		(	var(_Representation_) ->
			instantiation_error
		;	_Representation_ == atom ->
			true
		;	_Representation_ == chars ->
			true
		;	_Representation_ == codes ->
			true
		;	domain_error(http_websocket_text_representation, _Representation_)
		).

	atom_text(Atom, Text) :-
		atom_codes(Atom, Codes),
		string(_Representation_)::string_codes(Text0, Codes),
		Text = Text0.

	message(Type, Payload, Message) :-
		(	\+ ground(Type-Payload) ->
			instantiation_error
		;	message_frame(message(Type, Payload), NormalizedPayload, Frame, none),
			(	Frame = invalid(Domain, Culprit) ->
				domain_error(Domain, Culprit)
			;	Message = message(Type, NormalizedPayload)
			)
		).

	is_message(Message) :-
		ground(Message),
		catch(message_frame(Message, _, frame(_, _, _, _), none), _, fail).

	read_message(Stream, Message) :-
		(	var(Stream) ->
			instantiation_error
		;	::default_option(max_payload_length(MaxPayloadLength)),
			::default_option(max_message_length(MaxMessageLength)),
			read_limited_message(Stream, limits(MaxPayloadLength, MaxMessageLength), Message)
		).

	read_message(Stream, Message, Options) :-
		(	var(Stream) ->
			instantiation_error
		;	^^check_options(Options),
			^^merge_options(Options, MergedOptions),
			^^option(max_payload_length(MaxPayloadLength), MergedOptions),
			^^option(max_message_length(MaxMessageLength), MergedOptions),
			read_limited_message(Stream, limits(MaxPayloadLength, MaxMessageLength), Message)
		).

	read_limited_message(Stream, Limits, Message) :-
		read_message_frame(Stream, Limits, 0, Frame, Length),
		read_frame_message(Frame, Stream, Limits, Length, Message).

	write_message(Stream, Message) :-
		(	(var(Stream); \+ ground(Message)) ->
			instantiation_error
		;	message_frame(Message, _NormalizedPayload, Frame, Length),
			(	Frame = invalid(Domain, Culprit) ->
				domain_error(Domain, Culprit)
			;	Frame = frame(final, Opcode, Bytes, []),
				^^write_frame_data(Stream, final, Opcode, Bytes, no, [], Length),
				flush_output(Stream)
			)
		).

	type(Message, Type) :-
		(	\+ ground(Message) ->
			instantiation_error
		;	message_frame(Message, _NormalizedPayload, Frame, none),
			(	Frame = invalid(Domain, Culprit) ->
				domain_error(Domain, Culprit)
			;	Frame = frame(final, Type, _, [])
			)
		).

	payload(Message, Payload) :-
		(	\+ ground(Message) ->
			instantiation_error
		;	message_frame(Message, NormalizedPayload, Frame, none),
			(	Frame = invalid(Domain, Culprit) ->
				domain_error(Domain, Culprit)
			;	Payload = NormalizedPayload
			)
		).

	encode_message(Message0, Message, Opcode, PayloadBytes) :-
		(	\+ ground(Message0) ->
			instantiation_error
		;	message_frame(Message0, NormalizedPayload, Frame, none),
			(	Frame = invalid(Domain, Culprit) ->
				domain_error(Domain, Culprit)
			;	Frame = frame(final, Opcode, PayloadBytes, []),
				Message = message(Opcode, NormalizedPayload)
			)
		).

	prepare_message(Message0, prepared(Message, Bytes, Length)) :-
		(	\+ ground(Message0) ->
			instantiation_error
		;	message_frame(Message0, Payload, Frame, Length),
			(	Frame = invalid(Domain, Culprit) ->
				domain_error(Domain, Culprit)
			;	Frame = frame(final, Opcode, Bytes, []),
				Message = message(Opcode, Payload)
			)
		).

	decode_message(Type, _PayloadBytes, _Message) :-
		var(Type),
		instantiation_error.
	decode_message(Type, _PayloadBytes, _Message) :-
		\+ supported_message_type(Type),
		domain_error(http_websocket_message_type, Type).
	decode_message(_Type, PayloadBytes, _Message) :-
		var(PayloadBytes),
		instantiation_error.
	decode_message(_Type, PayloadBytes, _Message) :-
		\+ type::valid(list(byte), PayloadBytes),
		domain_error(http_websocket_payload, PayloadBytes).
	decode_message(text, PayloadBytes, Message) :-
		!,
		decode_data_message(text, PayloadBytes, Message).
	decode_message(binary, PayloadBytes, Message) :-
		!,
		decode_data_message(binary, PayloadBytes, Message).
	decode_message(Type, PayloadBytes, Message) :-
		(Type == ping; Type == pong),
		!,
		(	length(PayloadBytes, Length), Length > 125 ->
			domain_error(http_websocket_frame, frame(final, Type, PayloadBytes, _))
		;	Message = message(Type, PayloadBytes)
		).
	decode_message(close, PayloadBytes, Message) :-
		!,
		(	PayloadBytes == [] ->
			Message = message(close, empty)
		;	PayloadBytes = [Byte0, Byte1| ReasonBytes] ->
			Code is (Byte0 << 8) \/ Byte1,
			(	\+ ^^valid_close_code(Code) ->
				domain_error(http_websocket_close_code, Code)
			;	length(PayloadBytes, Length), Length =< 125 ->
				close_status_message(Code, ReasonBytes, Message)
			;	domain_error(http_websocket_frame, frame(final, close, PayloadBytes, _))
			)
		;	domain_error(http_websocket_frame, frame(final, close, PayloadBytes, _))
		).

	read_frame_message(end_of_file, _Stream, _Limits, _Length, end_of_file) :-
		!.
	read_frame_message(Frame, Stream, Limits, Length, Message) :-
		Frame = frame(Final, Opcode, PayloadBytes, _Properties),
		(	Opcode == continuation ->
			domain_error(http_websocket_message_sequence, Frame)
		;	Final == final ->
			decode_frame_payload(Opcode, PayloadBytes, Message)
		;	read_continuation_payload(Stream, [PayloadBytes], Limits, Length, Bytes),
			decode_frame_payload(Opcode, Bytes, Message)
		).

	read_continuation_payload(Stream, Chunks0, Limits, Length0, PayloadBytes) :-
		read_message_frame(Stream, Limits, Length0, Frame, Length),
		(	Frame = frame(Final, continuation, Chunk, _Properties) ->
			(	Chunk == [] ->
				Chunks1 = Chunks0
			;	Chunks1 = [Chunk| Chunks0]
			),
			(	Final == final ->
				reverse(Chunks1, Chunks),
				append_chunks(Chunks, PayloadBytes, [])
			;	read_continuation_payload(Stream, Chunks1, Limits, Length, PayloadBytes)
			)
		;	domain_error(http_websocket_message_sequence, Frame)
		).

	read_message_frame(Stream, limits(MaxPayloadLength, none), Length0, Frame, Length) :-
		!,
		^^default_option(max_data_payload_length(MaxDataPayloadLength)),
		^^read_frame_data(Stream, MaxPayloadLength, MaxDataPayloadLength, Frame, FrameLength),
		data_message_length(Frame, FrameLength, Length0, Length).
	read_message_frame(Stream, limits(MaxPayloadLength, MaxMessageLength), Length0, Frame, Length) :-
		Remaining is MaxMessageLength - Length0,
		catch(
			^^read_frame_data(Stream, MaxPayloadLength, Remaining, Frame, FrameLength),
			error(domain_error(http_websocket_data_payload_length_limit, RejectedLength), _),
			(	MessageLength is Length0 + RejectedLength,
				domain_error(http_websocket_message_length_limit, MessageLength)
			)
		),
		data_message_length(Frame, FrameLength, Length0, Length).

	data_message_length(Frame, FrameLength, Length0, Length) :-
		(	Frame = frame(_, Opcode, _, _),
			(Opcode == text; Opcode == binary; Opcode == continuation) ->
			Length is Length0 + FrameLength
		;	Length = Length0
		).

	decode_frame_payload(text, Payload, Message) :-
		!,
		decode_data_message(text, Payload, Message).
	decode_frame_payload(close, Payload, Message) :-
		!,
		close_payload_message(Payload, Message).
	decode_frame_payload(Opcode, Payload, message(Opcode, Payload)).

	append_chunks([], Bytes, Bytes).
	append_chunks([Chunk| Chunks], Bytes0, Bytes) :-
		append(Chunk, Bytes1, Bytes0),
		append_chunks(Chunks, Bytes1, Bytes).

	decode_data_message(text, PayloadBytes, message(text, Text)) :-
		bytes_text(PayloadBytes, Text).
	decode_data_message(binary, PayloadBytes, message(binary, PayloadBytes)).

	close_payload_message([], message(close, empty)) :-
		!.
	close_payload_message([Byte0, Byte1| ReasonBytes], Message) :-
		Code is (Byte0 << 8) \/ Byte1,
		close_status_message(Code, ReasonBytes, Message).

	close_status_message(Code, [], Message) :-
		!,
		Message = message(close, status(Code)).
	close_status_message(Code, ReasonBytes, message(close, status(Code, Reason))) :-
		bytes_text(ReasonBytes, Reason).

	message_frame(Message, Payload, Frame, Length) :-
		(	Message = message(Type, Payload0) ->
			(	supported_message_type(Type) ->
				message_payload_frame(Type, Payload0, Payload, Frame, Length)
			;	Frame = invalid(http_websocket_message_type, Type)
			)
		;	Frame = invalid(http_websocket_message, Message)
		).

	supported_message_type(Type) :-
		memberchk(Type, [text, binary, ping, pong, close]).

	message_payload_frame(text, Text, Text, Frame, Length) :-
		!,
		(	text_bytes(Text, Bytes) ->
			payload_frame(text, Bytes, Frame, Length)
		;	Frame = invalid(http_websocket_message_text, Text)
		).
	message_payload_frame(close, Payload0, Payload, Frame, Length) :-
		!,
		close_message_frame(Payload0, Payload, Frame, Length).
	message_payload_frame(Type, Payload, Payload, Frame, Length) :-
		payload_frame(Type, Payload, Frame, Length).

	close_message_frame(Payload, _NormalizedPayload, Frame, _Length) :-
		(Payload = status(Code); Payload = status(Code, _)),
		\+ ^^valid_close_code(Code),
		!,
		Frame = invalid(http_websocket_close_code, Code).
	close_message_frame(empty, empty, Frame, Length) :-
		!,
		payload_frame(close, [], Frame, Length).
	close_message_frame(status(Code), status(Code), Frame, Length) :-
		!,
		close_status_frame(Code, [], Frame, Length).
	close_message_frame(status(Code, Reason), Payload, Frame, Length) :-
		!,
		(	text_bytes(Reason, ReasonBytes) ->
			close_status_frame(Code, ReasonBytes, Frame, Length),
			(	ReasonBytes == [] ->
				Payload = status(Code)
			;	Payload = status(Code, Reason)
			)
		;	Frame = invalid(http_websocket_message_text, Reason)
		).
	close_message_frame(Payload, _, invalid(http_websocket_close_payload, Payload), _Length).

	close_status_frame(Code, ReasonBytes, Frame, Length) :-
		Byte0 is Code >> 8,
		Byte1 is Code /\ 0xFF,
		payload_frame(close, [Byte0, Byte1| ReasonBytes], Frame, Length).

	payload_frame(Type, Bytes, Frame, Length) :-
		catch(
			^^normalize_frame(frame(final, Type, Bytes, []), Frame, no, [], Length),
			error(domain_error(Domain, Culprit), _),
			Frame = invalid(Domain, Culprit)
		).

	text_bytes(Text, Bytes) :-
		type::valid(_Representation_, Text),
		string(_Representation_)::string_codes(Text, Codes),
		utf_8::codes_to_bytes(Codes, Bytes).

	bytes_text(Bytes, Text) :-
		(	utf_8::bytes_to_codes(Bytes, Codes),
			string(_Representation_)::string_codes(Text0, Codes),
			Text = Text0 ->
			true
		;	domain_error(http_websocket_message_text, Bytes)
		).

:- end_object.


:- object(http_websocket_messages,
	extends(http_websocket_messages(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Transport-neutral WebSocket message predicates using atoms for text messages and close reasons.'
	]).

:- end_object.
