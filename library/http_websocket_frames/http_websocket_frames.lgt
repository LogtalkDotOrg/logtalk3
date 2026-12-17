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


:- object(http_websocket_frames,
	imports((options, http_websocket_close_codes))).

	:- info([
		version is 1:3:1,
		author is 'Paulo Moura',
		date is 2026-12-17,
		comment is 'Transport-neutral WebSocket frame predicates for constructing, parsing, generating, reading, and writing normalized frame terms.'
	]).

	:- uses(list, [
		length/2, member/2, memberchk/2
	]).

	:- uses(reader, [
		file_to_bytes/2
	]).

	:- uses(type, [
		valid/2
	]).

	:- public(frame/5).
	:- mode(frame(+atom, +atom, +list(byte), +list(compound), -compound), one_or_error).
	:- info(frame/5, [
		comment is 'Constructs a validated normalized WebSocket frame term from the fragmentation state atom, opcode atom, payload bytes, and frame properties.',
		argnames is ['Final', 'Opcode', 'Payload', 'Properties', 'Frame'],
		exceptions is [
			'``Final`` is not a valid WebSocket final flag' - domain_error(http_websocket_final, 'Final'),
			'``Opcode`` is not a valid WebSocket opcode' - domain_error(http_websocket_opcode, 'Opcode'),
			'``Payload`` is a variable or a partial list' - instantiation_error,
			'``Payload`` is not a valid WebSocket payload byte list' - domain_error(http_websocket_payload, 'Payload'),
			'``Properties`` is a variable or a partial list' - instantiation_error,
			'``Properties`` is not a valid WebSocket frame property list' - domain_error(http_websocket_properties, 'Properties'),
			'A frame property is invalid' - domain_error(http_websocket_property, 'Property'),
			'A masking key is invalid' - domain_error(http_websocket_masking_key, 'Key'),
			'Reserved bits are invalid' - domain_error(http_websocket_reserved_bits, 'Bits'),
			'The frame violates WebSocket frame semantics' - domain_error(http_websocket_frame, 'Frame')
		],
		remarks is [
			'Final atoms' - 'Use ``final`` for FIN=1 and ``more`` for FIN=0.',
			'Opcode atoms' - 'Supported opcodes are ``continuation``, ``text``, ``binary``, ``close``, ``ping``, and ``pong``.',
			'Property ``masking_key(Key)``' - 'Requests masking on the wire using a list of four mask bytes.',
			'Property ``reserved_bits(Bits)``' - 'Preserves reserved bits as an ordered list containing any of ``rsv1``, ``rsv2``, and ``rsv3``.'
		]
	]).

	:- public(is_frame/1).
	:- mode(is_frame(@term), zero_or_one).
	:- info(is_frame/1, [
		comment is 'True when the argument is a valid normalized WebSocket frame term.',
		argnames is ['Frame']
	]).

	:- public(parse/2).
	:- mode(parse(++compound, -term), one_or_error).
	:- info(parse/2, [
		comment is 'Parses one WebSocket frame from a source term. Supported sources are ``bytes(Bytes)``, ``codes(Bytes)``, ``file(File)``, and ``stream(Stream)``. Empty sources return ``end_of_file``.',
		argnames is ['Source', 'Frame'],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a valid WebSocket frame source term' - domain_error(http_websocket_source, 'Source'),
			'The source bytes are not a valid WebSocket byte sequence' - domain_error(http_websocket_byte_sequence, 'Bytes'),
			'The source bytes contain an invalid WebSocket opcode' - domain_error(http_websocket_opcode, 'Opcode'),
			'The source bytes contain an invalid WebSocket frame length' - domain_error(http_websocket_frame_length, 'PayloadLength'),
			'The source bytes do not encode a valid normalized WebSocket frame' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(generate/2).
	:- mode(generate(++compound, +compound), one_or_error).
	:- info(generate/2, [
		comment is 'Generates one validated WebSocket frame to a sink term. Supported sinks are ``bytes(Bytes)``, ``codes(Bytes)``, ``file(File)``, and ``stream(Stream)``.',
		argnames is ['Sink', 'Frame'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is neither a variable nor a valid WebSocket frame sink term' - domain_error(http_websocket_sink, 'Sink'),
			'``Frame`` is not a valid normalized WebSocket frame term' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(read_frame/2).
	:- mode(read_frame(+stream_or_alias, -term), one_or_error).
	:- info(read_frame/2, [
		comment is 'Reads one WebSocket frame from a binary stream without requiring end-of-file. Returns ``end_of_file`` when the stream is already exhausted.',
		argnames is ['Stream', 'Frame'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'The inbound bytes are not a valid WebSocket byte sequence' - domain_error(http_websocket_byte_sequence, 'Bytes'),
			'The declared payload length has an invalid encoding' - domain_error(http_websocket_frame_length, 'PayloadLength'),
			'The inbound payload length exceeds the configured limit' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The inbound bytes do not encode a valid normalized WebSocket frame' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(read_frame/3).
	:- mode(read_frame(+stream_or_alias, -term, +list), one_or_error).
	:- info(read_frame/3, [
		comment is 'Reads one WebSocket frame from a binary stream using the given read options. Returns ``end_of_file`` when the stream is already exhausted.',
		argnames is ['Stream', 'Frame', 'Options'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The inbound payload length exceeds the configured limit' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The inbound data payload length exceeds the configured data limit' - domain_error(http_websocket_data_payload_length_limit, 'PayloadLength'),
			'The inbound bytes are not a valid WebSocket byte sequence' - domain_error(http_websocket_byte_sequence, 'Bytes'),
			'The declared payload length has an invalid encoding' - domain_error(http_websocket_frame_length, 'PayloadLength'),
			'The inbound bytes do not encode a valid normalized WebSocket frame' - domain_error(http_websocket_frame, 'Frame')
		],
		remarks is [
			'Repeated options' - 'When the same read option is given multiple times, the first occurrence is used.',
			'Option ``max_payload_length(Bytes)``' - 'Rejects frames whose declared payload length is greater than ``Bytes`` before allocating payload storage. Use a non-negative integer.',
			'Option ``max_data_payload_length(Bytes)``' - 'Applies an additional payload limit to text, binary, and continuation frames. Use a non-negative integer.'
		]
	]).

	:- public(write_frame/2).
	:- mode(write_frame(+stream_or_alias, +compound), one_or_error).
	:- info(write_frame/2, [
		comment is 'Writes one validated WebSocket frame to a binary stream and flushes the stream.',
		argnames is ['Stream', 'Frame'],
		exceptions is [
			'``Stream`` is a variable' - instantiation_error,
			'``Frame`` is not a valid normalized WebSocket frame term' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(final/2).
	:- mode(final(+compound, -atom), one_or_error).
	:- info(final/2, [
		comment is 'Returns the fragmentation state atom of a validated WebSocket frame term.',
		argnames is ['Frame', 'Final'],
		exceptions is [
			'``Frame`` is not a valid normalized WebSocket frame term' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(opcode/2).
	:- mode(opcode(+compound, -atom), one_or_error).
	:- info(opcode/2, [
		comment is 'Returns the opcode atom of a validated WebSocket frame term.',
		argnames is ['Frame', 'Opcode'],
		exceptions is [
			'``Frame`` is not a valid normalized WebSocket frame term' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(payload/2).
	:- mode(payload(+compound, -list(byte)), one_or_error).
	:- info(payload/2, [
		comment is 'Returns the payload byte list of a validated WebSocket frame term.',
		argnames is ['Frame', 'Payload'],
		exceptions is [
			'``Frame`` is not a valid normalized WebSocket frame term' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(properties/2).
	:- mode(properties(+compound, -list(compound)), one_or_error).
	:- info(properties/2, [
		comment is 'Returns the normalized property list of a validated WebSocket frame term.',
		argnames is ['Frame', 'Properties'],
		exceptions is [
			'``Frame`` is not a valid normalized WebSocket frame term' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- public(property/2).
	:- mode(property(+compound, ?compound), zero_or_one_or_error).
	:- info(property/2, [
		comment is 'True when the validated WebSocket frame term contains the given property. When the property argument is a variable, properties can be enumerated on backtracking.',
		argnames is ['Frame', 'Property'],
		exceptions is [
			'``Frame`` is not a valid normalized WebSocket frame term' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- protected(read_frame_data/5).
	:- mode(read_frame_data(+stream_or_alias, +term, +term, -term, -integer), one_or_error).
	:- info(read_frame_data/5, [
		comment is 'Reads a frame using resolved payload limits and returns the decoded payload length. The length is zero at end of file.',
		argnames is ['Stream', 'FrameLimit', 'DataLimit', 'Frame', 'PayloadLength'],
		exceptions is [
			'The stream ends partway through a frame' - domain_error(http_websocket_byte_sequence, end_of_file),
			'The inbound opcode is invalid' - domain_error(http_websocket_opcode, 'Opcode'),
			'The declared payload length has an invalid encoding' - domain_error(http_websocket_frame_length, 'PayloadLength'),
			'The payload length exceeds ``FrameLimit``' - domain_error(http_websocket_payload_length_limit, 'PayloadLength'),
			'The data payload length exceeds ``DataLimit``' - domain_error(http_websocket_data_payload_length_limit, 'PayloadLength'),
			'The inbound control frame is invalid' - domain_error(http_websocket_frame, 'Frame')
		]
	]).

	:- protected(write_frame_data/7).
	:- mode(write_frame_data(+stream_or_alias, +atom, +atom, +list(byte), +term, +list(atom), +integer), one_or_error).
	:- info(write_frame_data/7, [
		comment is 'Writes validated frame data to a stream buffer.',
		argnames is ['Stream', 'Final', 'Opcode', 'Payload', 'MaskingKey', 'ReservedBits', 'PayloadLength'],
		exceptions is [
			'``PayloadLength`` exceeds the maximum encodable frame length' - domain_error(http_websocket_frame_length, 'PayloadLength')
		]
	]).

	:- protected(normalize_frame/5).
	:- mode(normalize_frame(+compound, -compound, -term, -list(atom), ?term), one_or_error).
	:- info(normalize_frame/5, [
		comment is 'Validates and normalizes a frame and returns the wire metadata. Pass ``none`` to omit the payload length.',
		argnames is ['Frame', 'NormalizedFrame', 'MaskingKey', 'ReservedBits', 'PayloadLength'],
		exceptions is [
			'``Frame`` is a variable, or its payload or properties are not ground' - instantiation_error,
			'``Frame`` is not a frame term or violates WebSocket frame semantics' - domain_error(http_websocket_frame, 'Frame'),
			'The final flag is invalid' - domain_error(http_websocket_final, 'Final'),
			'The opcode is invalid' - domain_error(http_websocket_opcode, 'Opcode'),
			'The payload is not a byte list' - domain_error(http_websocket_payload, 'Payload'),
			'The frame properties do not form a valid property list' - domain_error(http_websocket_properties, 'Properties'),
			'A property is invalid or repeated' - domain_error(http_websocket_property, 'Property'),
			'A masking key is invalid' - domain_error(http_websocket_masking_key, 'Key'),
			'Reserved bits are invalid' - domain_error(http_websocket_reserved_bits, 'Bits')
		]
	]).

	:- protected(validate_masking_key/1).
	:- mode(validate_masking_key(+term), one_or_error).
	:- info(validate_masking_key/1, [
		comment is 'Checks that a masking key contains four bytes.',
		argnames is ['Key'],
		exceptions is [
			'``Key`` does not contain exactly four bytes' - domain_error(http_websocket_masking_key, 'Key')
		]
	]).

	:- protected(valid_length_limit/1).
	:- mode(valid_length_limit(@term), zero_or_one).
	:- info(valid_length_limit/1, [
		comment is 'Succeeds if the length limit is a non-negative integer or ``none``.',
		argnames is ['Length']
	]).

	valid_option(max_payload_length(Length)) :-
		valid_length_limit(Length).
	valid_option(max_data_payload_length(Length)) :-
		valid_length_limit(Length).

	valid_length_limit(Length) :-
		(	Length == none ->
			true
		;	integer(Length),
			Length >= 0
		).

	default_option(max_payload_length(none)).
	default_option(max_data_payload_length(none)).

	frame(Final, Opcode, Payload, Properties0, Frame) :-
		(	\+ ground(Payload) ->
			instantiation_error
		;	normalize_frame(frame(Final, Opcode, Payload, Properties0), Frame, _MaskingKey, _ReservedBits)
		).

	is_frame(Frame) :-
		catch(normalize_frame(Frame, _NormalizedFrame, _MaskingKey, _ReservedBits), _, fail).

	parse(Source, Frame) :-
		(	var(Source) ->
			instantiation_error
		;	Source = file(File) ->
			file_to_bytes(File, Bytes),
			parse_bytes(Bytes, Frame)
		;	Source = stream(Stream) ->
			read_frame(Stream, Frame)
		;	Source = bytes(Bytes) ->
			parse_bytes(Bytes, Frame)
		;	Source = codes(Bytes) ->
			parse_bytes(Bytes, Frame)
		;	domain_error(http_websocket_source, Source)
		).

	generate(Sink, Frame) :-
		normalize_frame(Frame, NormalizedFrame, MaskingKey, ReservedBits, PayloadLength),
		phrase(encode_frame(NormalizedFrame, MaskingKey, ReservedBits, PayloadLength), Bytes),
		bytes_to_sink(Sink, Bytes).

	read_frame(Stream, Frame) :-
		read_frame(Stream, Frame, []).

	read_frame(Stream, Frame, Options) :-
		(	var(Stream) ->
			instantiation_error
		;	parse_read_frame_options(Options, MaxPayloadLength, MaxDataPayloadLength),
			read_frame_data(Stream, MaxPayloadLength, MaxDataPayloadLength, Frame, _PayloadLength)
		).

	read_frame_data(Stream, MaxPayloadLength, MaxDataPayloadLength, Frame, PayloadLength) :-
		get_byte(Stream, Byte0),
		(	Byte0 =:= -1 ->
			Frame = end_of_file,
			PayloadLength = 0
		;	read_required_byte(Stream, Byte1),
			decode_first_byte(Byte0, Final, Opcode, ReservedBits),
			MaskFlag is (Byte1 >> 7) /\ 0x01,
			LengthCode is Byte1 /\ 0x7F,
			validate_frame_header(Final, Opcode, PayloadBytes, LengthCode),
			read_payload_length(Stream, LengthCode, PayloadLength),
			validate_payload_length_limit(http_websocket_payload_length_limit, MaxPayloadLength, PayloadLength),
			validate_data_payload_length(Opcode, MaxDataPayloadLength, PayloadLength),
			read_masking_key(MaskFlag, Stream, MaskingKey),
			read_required_bytes(PayloadLength, Stream, PayloadBytes0),
			mask_or_unmask_payload(MaskingKey, PayloadBytes0, PayloadBytes),
			properties_from_components(ReservedBits, MaskingKey, Properties),
			validate_frame_payload(Opcode, PayloadBytes),
			Frame = frame(Final, Opcode, PayloadBytes, Properties)
		).

	parse_read_frame_options(Options, MaxPayloadLength, MaxDataPayloadLength) :-
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		^^option(max_payload_length(MaxPayloadLength), MergedOptions),
		^^option(max_data_payload_length(MaxDataPayloadLength), MergedOptions).

	validate_data_payload_length(Opcode, MaxDataPayloadLength, PayloadLength) :-
		(	control_opcode(Opcode) ->
			true
		;	validate_payload_length_limit(http_websocket_data_payload_length_limit, MaxDataPayloadLength, PayloadLength)
		).

	validate_payload_length_limit(_Domain, none, _PayloadLength) :-
		!.
	validate_payload_length_limit(_Domain, MaxPayloadLength, PayloadLength) :-
		PayloadLength =< MaxPayloadLength,
		!.
	validate_payload_length_limit(Domain, _MaxPayloadLength, PayloadLength) :-
		domain_error(Domain, PayloadLength).

	write_frame(Stream, Frame) :-
		(	var(Stream) ->
			instantiation_error
		;	normalize_frame(Frame, frame(Final, Opcode, Payload, _), MaskingKey, ReservedBits, PayloadLength),
			write_frame_data(Stream, Final, Opcode, Payload, MaskingKey, ReservedBits, PayloadLength),
			flush_output(Stream)
		).

	write_frame_data(Stream, Final, Opcode, Payload, MaskingKey, ReservedBits, PayloadLength) :-
		payload_length_encoding(PayloadLength, LengthCode, ExtendedLengthBytes),
		first_byte(Final, Opcode, ReservedBits, Byte0),
		(	MaskingKey == no ->
			Byte1 = LengthCode,
			MaskBytes = []
		;	Byte1 is 0x80 \/ LengthCode,
			MaskBytes = MaskingKey
		),
		put_byte(Stream, Byte0),
		put_byte(Stream, Byte1),
		write_bytes(ExtendedLengthBytes, Stream),
		write_bytes(MaskBytes, Stream),
		(	MaskingKey == no ->
			write_bytes(Payload, Stream)
		;	write_masked_bytes(Payload, MaskingKey, 0, Stream)
		).

	write_masked_bytes([], _Key, _Index, _Stream).
	write_masked_bytes([Byte| Bytes], [Key0, Key1, Key2, Key3], Index, Stream) :-
		masking_byte(Index, Key0, Key1, Key2, Key3, KeyByte),
		MaskedByte is xor(Byte, KeyByte),
		put_byte(Stream, MaskedByte),
		NextIndex is (Index + 1) mod 4,
		write_masked_bytes(Bytes, [Key0, Key1, Key2, Key3], NextIndex, Stream).

	final(Frame, Final) :-
		normalize_frame(Frame, frame(Final, _Opcode, _Payload, _Properties), _MaskingKey, _ReservedBits).

	opcode(Frame, Opcode) :-
		normalize_frame(Frame, frame(_Final, Opcode, _Payload, _Properties), _MaskingKey, _ReservedBits).

	payload(Frame, Payload) :-
		normalize_frame(Frame, frame(_Final, _Opcode, Payload, _Properties), _MaskingKey, _ReservedBits).

	properties(Frame, Properties) :-
		normalize_frame(Frame, frame(_Final, _Opcode, _Payload, Properties), _MaskingKey, _ReservedBits).

	property(Frame, Property) :-
		normalize_frame(Frame, frame(_Final, _Opcode, _Payload, Properties), _MaskingKey, _ReservedBits),
		(	var(Property) ->
			member(Property, Properties)
		;	memberchk(Property, Properties)
		).

	parse_bytes(Bytes, Frame) :-
		(	valid(list(byte), Bytes) ->
			parse_valid_bytes(Bytes, Frame)
		;	domain_error(http_websocket_byte_sequence, Bytes)
		).

	parse_valid_bytes([], end_of_file) :-
		!.
	parse_valid_bytes(Bytes, Frame) :-
		decode_frame(Frame, Bytes, Rest),
		Rest = [],
		!.
	parse_valid_bytes(Bytes, _Frame) :-
		domain_error(http_websocket_byte_sequence, Bytes).

	normalize_frame(Frame0, Frame, MaskingKey, ReservedBits) :-
		normalize_frame(Frame0, Frame, MaskingKey, ReservedBits, none).

	normalize_frame(Frame0, Frame, MaskingKey, ReservedBits, PayloadLength) :-
		(	var(Frame0) ->
			instantiation_error
		;	Frame0 = frame(Final, Opcode, Payload, Properties0) ->
			validate_final(Final),
			validate_opcode(Opcode),
			validate_payload(Payload, PayloadLength),
			normalize_properties(Properties0, Properties, MaskingKey, ReservedBits),
			validate_frame_header(Final, Opcode, Payload, PayloadLength),
			validate_frame_payload(Opcode, Payload),
			Frame = frame(Final, Opcode, Payload, Properties)
		;	domain_error(http_websocket_frame, Frame0)
		).

	validate_final(final) :-
		!.
	validate_final(more) :-
		!.
	validate_final(Final) :-
		domain_error(http_websocket_final, Final).

	validate_opcode(continuation) :-
		!.
	validate_opcode(text) :-
		!.
	validate_opcode(binary) :-
		!.
	validate_opcode(close) :-
		!.
	validate_opcode(ping) :-
		!.
	validate_opcode(pong) :-
		!.
	validate_opcode(Opcode) :-
		domain_error(http_websocket_opcode, Opcode).

	validate_payload(Payload, PayloadLength) :-
		(	valid_payload_bytes(Payload, PayloadLength) ->
			true
		;	ground(Payload) ->
			domain_error(http_websocket_payload, Payload)
		;	instantiation_error
		).

	valid_payload_bytes(Payload, PayloadLength) :-
		PayloadLength == none,
		!,
		valid(list(byte), Payload).
	valid_payload_bytes(Payload, PayloadLength) :-
		valid(list(byte, PayloadLength), Payload).

	normalize_properties(Properties0, Properties, MaskingKey, ReservedBits) :-
		(	\+ ground(Properties0) ->
			instantiation_error
		;	extract_properties(Properties0, no, [], MaskingKey, ReservedBits) ->
			properties_from_components(ReservedBits, MaskingKey, Properties)
		;	domain_error(http_websocket_properties, Properties)
		).

	extract_properties([], MaskingKey, ReservedBits, MaskingKey, ReservedBits).
	extract_properties([Property| Properties], MaskingKey0, ReservedBits0, MaskingKey, ReservedBits) :-
		parse_property(Property, MaskingKey0, ReservedBits0, MaskingKey1, ReservedBits1),
		extract_properties(Properties, MaskingKey1, ReservedBits1, MaskingKey, ReservedBits).

	parse_property(masking_key(Key), no, ReservedBits, Key, ReservedBits) :-
		!,
		validate_masking_key(Key).
	parse_property(masking_key(_Key), _MaskingKey, _ReservedBits, _NewMaskingKey, _NewReservedBits) :-
		domain_error(http_websocket_property, masking_key).
	parse_property(reserved_bits(Bits0), MaskingKey, [], MaskingKey, Bits) :-
		!,
		validate_reserved_bits(Bits0, Bits).
	parse_property(reserved_bits(_Bits), _MaskingKey, _ReservedBits, _NewMaskingKey, _NewReservedBits) :-
		domain_error(http_websocket_property, reserved_bits).
	parse_property(Property, _MaskingKey, _ReservedBits, _NewMaskingKey, _NewReservedBits) :-
		domain_error(http_websocket_property, Property).

	validate_masking_key(Key) :-
		(	valid(list(byte, 4), Key) ->
			true
		;	domain_error(http_websocket_masking_key, Key)
		).

	validate_reserved_bits(Bits0, Bits) :-
		(	\+ ground(Bits0) ->
			instantiation_error
		;	validate_reserved_bits_list(Bits0, []) ->
			canonical_reserved_bits(Bits0, Bits)
		;	domain_error(http_websocket_reserved_bits, Bits)
		).

	validate_reserved_bits_list([], _Seen).
	validate_reserved_bits_list([Bit| Bits], Seen) :-
		valid_reserved_bit(Bit),
		(	member(Bit, Seen) ->
			domain_error(http_websocket_reserved_bits, [Bit| Bits])
		;	validate_reserved_bits_list(Bits, [Bit| Seen])
		).

	valid_reserved_bit(rsv1).
	valid_reserved_bit(rsv2).
	valid_reserved_bit(rsv3).

	canonical_reserved_bits(Bits0, Bits) :-
		(	member(rsv1, Bits0) ->
			Bits = [rsv1| Bits1]
		;	Bits = Bits1
		),
		(	member(rsv2, Bits0) ->
			Bits1 = [rsv2| Bits2]
		;	Bits1 = Bits2
		),
		(	member(rsv3, Bits0) ->
			Bits2 = [rsv3| Bits3]
		;	Bits2 = Bits3
		),
		Bits3 = [].

	% An extended length code already exceeds the control-frame payload limit.
	validate_frame_header(Final, Opcode, Payload, PayloadLength) :-
		(	control_opcode(Opcode) ->
			(	Final == final,
				(	PayloadLength == none ->
					length(Payload, Length)
				;	Length = PayloadLength
				),
				Length =< 125,
				\+ (Opcode == close, Length =:= 1) ->
				true
			;	domain_error(http_websocket_frame, frame(Final, Opcode, Payload, _))
			)
		;	true
		).

	control_opcode(close).
	control_opcode(ping).
	control_opcode(pong).

	validate_frame_payload(close, Payload) :-
		!,
		(	Payload == [] ->
			true
		;	Payload = [Byte0, Byte1| _],
			Code is (Byte0 << 8) \/ Byte1,
			^^valid_close_code(Code) ->
			true
		;	domain_error(http_websocket_frame, frame(final, close, Payload, _))
		).
	validate_frame_payload(_Opcode, _Payload).

	properties_from_components(ReservedBits, MaskingKey, Properties) :-
		(	ReservedBits == [] ->
			Properties = Properties0
		;	Properties = [reserved_bits(ReservedBits)| Properties0]
		),
		(	MaskingKey == no ->
			Properties0 = []
		;	Properties0 = [masking_key(MaskingKey)]
		).

	decode_frame(Frame, [Byte0, Byte1| Input], Rest) :-
		decode_first_byte(Byte0, Final, Opcode, ReservedBits),
		MaskFlag is (Byte1 >> 7) /\ 0x01,
		LengthCode is Byte1 /\ 0x7F,
		validate_frame_header(Final, Opcode, PayloadBytes, LengthCode),
		decode_payload_length(LengthCode, PayloadLength, Input, AfterLength),
		phrase(decode_masking_key(MaskFlag, MaskingKey), AfterLength, AfterKey),
		payload_bytes(PayloadLength, PayloadBytes0, AfterKey, Rest),
		mask_or_unmask_payload(MaskingKey, PayloadBytes0, PayloadBytes),
		properties_from_components(ReservedBits, MaskingKey, Properties),
		validate_frame_payload(Opcode, PayloadBytes),
		Frame = frame(Final, Opcode, PayloadBytes, Properties).

	encode_frame(frame(Final, Opcode, PayloadBytes, _Properties), MaskingKey, ReservedBits, PayloadLength) -->
		{ 	payload_length_encoding(PayloadLength, LengthCode, ExtendedLengthBytes),
			first_byte(Final, Opcode, ReservedBits, Byte0),
			masking_encoding(MaskingKey, PayloadBytes, MaskBytes, EncodedPayloadBytes),
			Byte1 is MaskBytes /\ 0x80 \/ LengthCode
		},
		[Byte0, Byte1],
		bytes(ExtendedLengthBytes),
		masking_key_bytes(MaskingKey),
		bytes(EncodedPayloadBytes).

	decode_payload_length(LengthCode, PayloadLength, Input, Rest) :-
		extended_length_size(LengthCode, Size),
		payload_bytes(Size, LengthBytes, Input, Rest),
		payload_length(LengthCode, LengthBytes, PayloadLength).

	decode_masking_key(0, no) -->
		[].
	decode_masking_key(1, [Byte0, Byte1, Byte2, Byte3]) -->
		[Byte0, Byte1, Byte2, Byte3].

	payload_bytes(0, [], Rest, Rest) :-
		!.
	payload_bytes(Count, [Byte| Bytes], [Byte| Input], Rest) :-
		NextCount is Count - 1,
		payload_bytes(NextCount, Bytes, Input, Rest).

	bytes([]) -->
		[].
	bytes([Byte| Bytes]) -->
		[Byte],
		bytes(Bytes).

	masking_key_bytes(no) -->
		[].
	masking_key_bytes([Byte0, Byte1, Byte2, Byte3]) -->
		[Byte0, Byte1, Byte2, Byte3].

	decode_first_byte(Byte0, Final, Opcode, ReservedBits) :-
		(	Byte0 /\ 0x80 =:= 0x80 ->
			Final = final
		;	Final = more
		),
		OpcodeCode is Byte0 /\ 0x0F,
		(	opcode_atom(OpcodeCode, Opcode) ->
			byte_reserved_bits(Byte0, ReservedBits)
		;	domain_error(http_websocket_opcode, OpcodeCode)
		).

	byte_reserved_bits(Byte0, ReservedBits) :-
		(	Byte0 /\ 0x40 =:= 0x40 ->
			ReservedBits = [rsv1| ReservedBits1]
		;	ReservedBits = ReservedBits1
		),
		(	Byte0 /\ 0x20 =:= 0x20 ->
			ReservedBits1 = [rsv2| ReservedBits2]
		;	ReservedBits1 = ReservedBits2
		),
		(	Byte0 /\ 0x10 =:= 0x10 ->
			ReservedBits2 = [rsv3]
		;	ReservedBits2 = []
		).

	first_byte(Final, Opcode, ReservedBits, Byte0) :-
		final_bit(Final, FinalBit),
		reserved_bits_mask(ReservedBits, ReservedBitsMask),
		opcode_code(Opcode, OpcodeCode),
		Byte0 is FinalBit \/ ReservedBitsMask \/ OpcodeCode.

	final_bit(final, 0x80).
	final_bit(more, 0x00).

	reserved_bits_mask(ReservedBits, Mask) :-
		(	member(rsv1, ReservedBits) ->
			Mask0 = 0x40
		;	Mask0 = 0x00
		),
		(	member(rsv2, ReservedBits) ->
			Mask1 is Mask0 \/ 0x20
		;	Mask1 = Mask0
		),
		(	member(rsv3, ReservedBits) ->
			Mask is Mask1 \/ 0x10
		;	Mask = Mask1
		).

	opcode_atom(0x0, continuation).
	opcode_atom(0x1, text).
	opcode_atom(0x2, binary).
	opcode_atom(0x8, close).
	opcode_atom(0x9, ping).
	opcode_atom(0xA, pong).

	opcode_code(continuation, 0x0).
	opcode_code(text, 0x1).
	opcode_code(binary, 0x2).
	opcode_code(close, 0x8).
	opcode_code(ping, 0x9).
	opcode_code(pong, 0xA).

	payload_length_encoding(PayloadLength, LengthCode, ExtendedLengthBytes) :-
		(	PayloadLength =< 125 ->
			LengthCode = PayloadLength,
			ExtendedLengthBytes = []
		;	PayloadLength =< 0xFFFF ->
			LengthCode = 126,
			Byte0 is (PayloadLength >> 8) /\ 0xFF,
			Byte1 is PayloadLength /\ 0xFF,
			ExtendedLengthBytes = [Byte0, Byte1]
		;	encode_extended_payload_length(7, PayloadLength, LengthBytes, []) ->
			LengthCode = 127,
			ExtendedLengthBytes = LengthBytes
		;	domain_error(http_websocket_frame_length, PayloadLength)
		).

	encode_extended_payload_length(0, HighByte, [HighByte| Bytes], Bytes) :-
		!,
		% RFC 6455 requires the high bit of the eight-byte length to be zero.
		HighByte < 0x80.
	encode_extended_payload_length(Count, Length, Bytes, Tail) :-
		Byte is Length /\ 0xFF,
		RemainingLength is Length >> 8,
		RemainingCount is Count - 1,
		encode_extended_payload_length(RemainingCount, RemainingLength, Bytes, [Byte| Tail]).

	masking_encoding(no, PayloadBytes, 0x00, PayloadBytes).
	masking_encoding([Byte0, Byte1, Byte2, Byte3], PayloadBytes, 0x80, EncodedPayloadBytes) :-
		mask_or_unmask_payload([Byte0, Byte1, Byte2, Byte3], PayloadBytes, EncodedPayloadBytes).

	mask_or_unmask_payload(no, PayloadBytes, PayloadBytes).
	mask_or_unmask_payload([Byte0, Byte1, Byte2, Byte3], PayloadBytes, ResultBytes) :-
		mask_bytes(PayloadBytes, [Byte0, Byte1, Byte2, Byte3], 0, ResultBytes).

	mask_bytes([], _MaskingKey, _Index, []).
	mask_bytes([Byte| Bytes], [Key0, Key1, Key2, Key3], Index, [MaskedByte| MaskedBytes]) :-
		masking_byte(Index, Key0, Key1, Key2, Key3, MaskByte),
		MaskedByte is xor(Byte, MaskByte),
		NextIndex is (Index + 1) mod 4,
		mask_bytes(Bytes, [Key0, Key1, Key2, Key3], NextIndex, MaskedBytes).

	masking_byte(0, Key0, _Key1, _Key2, _Key3, Key0).
	masking_byte(1, _Key0, Key1, _Key2, _Key3, Key1).
	masking_byte(2, _Key0, _Key1, Key2, _Key3, Key2).
	masking_byte(3, _Key0, _Key1, _Key2, Key3, Key3).

	read_payload_length(Stream, LengthCode, PayloadLength) :-
		extended_length_size(LengthCode, Size),
		read_required_bytes(Size, Stream, LengthBytes),
		payload_length(LengthCode, LengthBytes, PayloadLength).

	extended_length_size(126, 2) :-
		!.
	extended_length_size(127, 8) :-
		!.
	extended_length_size(_LengthCode, 0).

	payload_length(LengthCode, [], LengthCode) :-
		!.
	payload_length(126, [Byte0, Byte1], PayloadLength) :-
		PayloadLength is (Byte0 << 8) \/ Byte1,
		(	PayloadLength >= 126 ->
			true
		;	domain_error(http_websocket_frame_length, PayloadLength)
		).
	payload_length(127, LengthBytes, PayloadLength) :-
		LengthBytes = [HighByte| _],
		(	current_prolog_flag(bounded, true) ->
			current_prolog_flag(max_integer, MaxInteger)
		;	MaxInteger = unbounded
		),
		(	decode_extended_payload_length(LengthBytes, MaxInteger, 0, PayloadLength) ->
			(	HighByte < 0x80, PayloadLength >= 65536 ->
				true
			;		domain_error(http_websocket_frame_length, PayloadLength)
			)
		;	domain_error(http_websocket_frame_length, LengthBytes)
		).

	decode_extended_payload_length([], _MaxInteger, Length, Length).
	decode_extended_payload_length([Byte| Bytes], MaxInteger, Length0, Length) :-
		% Check whether appending this byte would overflow a bounded integer.
		(	MaxInteger == unbounded ->
			true
		;	Length0 =< (MaxInteger - Byte) >> 8
		),
		Length1 is (Length0 << 8) \/ Byte,
		decode_extended_payload_length(Bytes, MaxInteger, Length1, Length).

	read_masking_key(0, _Stream, no).
	read_masking_key(1, Stream, MaskingKey) :-
		read_required_bytes(4, Stream, MaskingKey).

	read_required_byte(Stream, Byte) :-
		get_byte(Stream, Byte),
		(	Byte =:= -1 ->
			domain_error(http_websocket_byte_sequence, end_of_file)
		;	true
		).

	read_required_bytes(0, _Stream, []) :-
		!.
	read_required_bytes(Count, Stream, [Byte| Bytes]) :-
		Count > 0,
		get_byte(Stream, Byte),
		(	Byte =:= -1 ->
			domain_error(http_websocket_byte_sequence, end_of_file)
		;	NextCount is Count - 1,
			read_required_bytes(NextCount, Stream, Bytes)
		).

	bytes_to_sink(Sink, Bytes) :-
		(	var(Sink) ->
			instantiation_error
		;	Sink = file(File) ->
			open(File, write, Stream, [type(binary)]),
			write_bytes(Bytes, Stream),
			close(Stream)
		;	Sink = stream(Stream) ->
			write_bytes(Bytes, Stream),
			flush_output(Stream)
		;	Sink = bytes(Bytes) ->
			true
		;	Sink = codes(Bytes) ->
			true
		;	domain_error(http_websocket_sink, Sink)
		).

	write_bytes([], _Stream).
	write_bytes([Byte| Bytes], Stream) :-
		put_byte(Stream, Byte),
		write_bytes(Bytes, Stream).

:- end_object.
