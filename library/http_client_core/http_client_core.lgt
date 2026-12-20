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


:- object(http_client_core(_Representation_),
	imports(http_message_helpers)).

	:- info([
		version is 1:4:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'Portable stream-based HTTP client core predicates.',
		parameters is [
			'Representation' - 'Decoded HTTP body text representation. Valid values are atom, chars, and codes.'
		],
		remarks is [
			'Binary streams' - 'All stream predicates expect binary input and output streams.',
			'Per-message primitives' - 'The ``write_request/2``, ``read_response/2``, and ``exchange/4`` predicates process a single HTTP exchange.',
			'Connection sequence' - 'The ``exchange_sequence/4`` predicate performs sequential exchanges on the same stream pair while HTTP persistence rules allow it.'
		]
	]).

	:- public(write_request/2).
	:- mode(write_request(+stream, +compound), one_or_error).
	:- info(write_request/2, [
		comment is 'Writes exactly one normalized HTTP request term to a binary stream, copying file-backed bodies and multipart file parts from disk.',
		argnames is ['Output', 'Request'],
		exceptions is [
			'``Request`` is not a valid normalized HTTP request term' - domain_error(http_request, 'Request'),
			'The generated request violates normalized HTTP request semantics' - domain_error(http_header_semantics, 'Header'),
			'The generated request properties violate normalized HTTP request semantics' - domain_error(http_property_semantics, 'Property'),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked]))
		]
	]).

	:- public(read_response/2).
	:- mode(read_response(+stream, --compound), zero_or_one).
	:- info(read_response/2, [
		comment is 'Reads exactly one HTTP response from a binary stream and returns it as a normalized response term. Fails on clean end-of-file before reading any bytes. Responses may be status-bodyless, Content-Length framed, Transfer-Encoding chunked, or close-delimited by end-of-file. Close-delimited responses are annotated with a ``body_framing(close_delimited)`` property.',
		argnames is ['Input', 'Response'],
		exceptions is [
			'The response headers or chunk trailers are malformed' - domain_error(http_response_stream, malformed_headers('Bytes')),
			'The input stream does not contain a valid normalized HTTP response message' - domain_error(http_response_stream, malformed_response('Bytes'))
		]
	]).

	:- public(read_response_head/2).
	:- mode(read_response_head(+stream, --compound), one_or_error).
	:- info(read_response_head/2, [
		comment is 'Reads one HTTP response head, leaving the stream positioned at the first body byte. The returned response has an empty body and records a positive Content-Length as an omitted_body_length/1 property. Use response_body_cursor/2 and read_body_byte/4 to consume the body incrementally.',
		argnames is ['Input', 'Response'],
		exceptions is [
			'The input stream ends before a status line is read' - domain_error(http_response_stream, unexpected_end_of_file),
			'The input stream does not contain a valid normalized HTTP response status line' - domain_error(http_response_stream, malformed_status_line('Bytes')),
			'The response headers are malformed' - domain_error(http_response_stream, malformed_headers('Bytes')),
			'The input stream contains an invalid response line ending' - domain_error(http_response_stream, invalid_line_ending('CarriageReturn', 'LineFeed')),
			'The input stream contains a bare line feed' - domain_error(http_response_stream, bare_line_feed)
		]
	]).

	:- public(read_response_entity/3).
	:- mode(read_response_entity(+stream, +compound, --compound), one_or_error).
	:- info(read_response_entity/3, [
		comment is 'Reads the complete entity from the binary stream after read_response_head/2 and returns the normalized response with its body and framing metadata.',
		argnames is ['Input', 'Head', 'Response'],
		exceptions is [
			'The chunk trailers are malformed' - domain_error(http_response_stream, malformed_headers('Bytes'))
		]
	]).

	:- public(response_body_cursor/2).
	:- mode(response_body_cursor(+compound, -term), one_or_error).
	:- info(response_body_cursor/2, [
		comment is 'Determines the initial incremental body reader state from a normalized response head.',
		argnames is ['Response', 'Cursor']
	]).

	:- public(read_body_byte/4).
	:- mode(read_body_byte(+term, +term, -term, -integer), one_or_error).
	:- info(read_body_byte/4, [
		comment is 'Reads the next entity byte using the current body framing state and returns the updated state. Returns -1 at the end of the body.',
		argnames is ['Input', 'Cursor0', 'Cursor', 'Byte'],
		exceptions is [
			'The chunk trailers are malformed' - domain_error(http_response_stream, malformed_headers('Bytes'))
		]
	]).

	:- public(read_body_line/6).
	:- mode(read_body_line(+term, +term, +term, -term, -list(byte), -integer), one_or_error).
	:- info(read_body_line/6, [
		comment is 'Reads entity bytes up to the next CR, LF, or end of body. Returns the terminator separately as its byte value or -1. Does not read past the terminator. The limit is ``none`` or the maximum number of bytes before the terminator. A cursor can be wrapped in ``prefetched(Bytes, Cursor)`` to replay previously read bytes. A ``bytes(Bytes)`` cursor reads from memory.',
		argnames is ['Input', 'Cursor0', 'Limit', 'Cursor', 'Bytes', 'Terminator'],
		exceptions is [
			'The chunk trailers are malformed' - domain_error(http_response_stream, malformed_headers('Bytes')),
			'The line exceeds its byte limit' - domain_error(http_response_body_line_length, 'Limit')
		]
	]).

	:- public(exchange/4).
	:- mode(exchange(+stream, +stream, +compound, --compound), one_or_error).
	:- info(exchange/4, [
		comment is 'Writes one normalized request to a binary output stream and reads its final response or protocol switch, skipping interim responses. A response_file(Path) request property saves a successful response body to a file and returns a file-backed response. A response_body(raw) request property keeps buffered response bodies as raw bytes.',
		argnames is ['Input', 'Output', 'Request', 'Response'],
		exceptions is [
			'``Request`` is not a valid normalized HTTP request term' - domain_error(http_request, 'Request'),
			'The generated request violates normalized HTTP request semantics' - domain_error(http_header_semantics, 'Header'),
			'The generated request properties violate normalized HTTP request semantics' - domain_error(http_property_semantics, 'Property'),
			'The input stream ends before a complete response is read' - domain_error(http_response_stream, unexpected_end_of_file),
			'The input stream does not contain a valid normalized HTTP response status line' - domain_error(http_response_stream, malformed_status_line('Bytes')),
			'The response headers or chunk trailers are malformed' - domain_error(http_response_stream, malformed_headers('Bytes')),
			'The input stream contains an unsupported response transfer encoding' - domain_error(http_response_stream, unsupported_transfer_encoding('Encodings')),
			'The input stream contains an invalid response line ending' - domain_error(http_response_stream, invalid_line_ending('CarriageReturn', 'LineFeed')),
			'The input stream contains a bare line feed' - domain_error(http_response_stream, bare_line_feed),
			'The input stream does not contain a valid normalized HTTP response message' - domain_error(http_response_stream, malformed_response('Bytes')),
			'The response declares an invalid content length' - domain_error(non_negative_integer, 'Length'),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked]))
		]
	]).

	:- public(exchange_sequence/4).
	:- mode(exchange_sequence(+stream, +stream, ++list(compound), --list(compound)), one_or_error).
	:- info(exchange_sequence/4, [
		comment is 'Performs a sequence of request-response exchanges on the same binary stream pair. If additional requests remain when HTTP persistence rules require connection closure, an error is thrown.',
		argnames is ['Input', 'Output', 'Requests', 'Responses'],
		exceptions is [
			'``Requests`` is not a valid list of normalized HTTP request terms' - domain_error(http_client_connection, 'Requests'),
			'A request in ``Requests`` is not a valid normalized HTTP request term' - domain_error(http_request, 'Request'),
			'HTTP persistence requires the connection to close while requests remain to be exchanged' - domain_error(http_client_connection, remaining_requests('Requests'))
		]
	]).

	:- uses(list, [
		append/2, append/3, member/2, memberchk/2
	]).

	write_request(Output, Request) :-
		http_core(_Representation_)::generate_request(stream(Output), Request),
		flush_output(Output).

	read_response(Input, Response) :-
		read_response(Input, memory, decoded, Response).

	read_response(Input, Destination, BodyMode, Response) :-
		read_status_line(Input, LineBytes, StatusLine),
		StatusLine = status_line(_, Status),
		read_header_block(Input, HeaderBytes, Headers),
		(	Destination = file(Path), downloadable_response(Status) ->
			save_response(Input, Path, StatusLine, Headers, Response)
		;	read_buffered_response(Input, StatusLine, LineBytes, Headers, HeaderBytes, BodyMode, Response)
		).

	read_buffered_response(Input, StatusLine, LineBytes, Headers, HeaderBytes, BodyMode, Response) :-
		StatusLine = status_line(_, Status),
		read_response_body(Input, Status, Headers, BodyBytes, Trailers, BodyFraming, WireBody),
		(	BodyMode == raw ->
			Entity = raw(BodyBytes)
		;	Entity = BodyBytes
		),
		(	http_core(_Representation_)::parse_response(parts(StatusLine, Headers, Entity, Trailers), Response0) ->
			attach_body_framing_property(BodyFraming, Response0, Response)
		;	append([LineBytes, [0'\r,0'\n], HeaderBytes, [0'\r,0'\n]| WireBody], Bytes),
			domain_error(http_response_stream, malformed_response(Bytes))
		).

	exchange(Input, Output, Request, Response) :-
		write_request(Output, Request),
		(	read_response_for_request(Input, Request, Response) ->
			true
		;	domain_error(http_response_stream, unexpected_end_of_file)
		).

	exchange_sequence(Input, Output, Requests, Responses) :-
		validate_request_sequence(Requests),
		exchange_sequence_requests(Requests, Input, Output, Responses).

	exchange_sequence_requests([], _Input, _Output, []).
	exchange_sequence_requests([Request| Requests], Input, Output, [Response| Responses]) :-
		exchange(Input, Output, Request, Response),
		(	Requests == [] ->
			Responses = []
		;	^^connection_persistent(Request, Response) ->
			exchange_sequence_requests(Requests, Input, Output, Responses)
		;	domain_error(http_client_connection, remaining_requests(Requests))
		).

	validate_request_sequence(Requests) :-
		(	var(Requests) ->
			domain_error(http_client_connection, Requests)
		;	Requests == [] ->
			true
		;	Requests = [Request| Rest] ->
			validate_request(Request),
			validate_request_sequence(Rest)
		;	domain_error(http_client_connection, Requests)
		).

	validate_request(Request) :-
		(	http_core::is_request(Request) ->
			true
		;	domain_error(http_request, Request)
		).

	read_response_for_request(Input, Request, Response) :-
		http_core::method(Request, Method),
		(	http_core::property(Request, response_file(Path)) ->
			Destination = file(Path)
		;	Destination = memory
		),
		(	http_core::property(Request, response_body(raw)) ->
			BodyMode = raw
		;	BodyMode = decoded
		),
		read_exchange_response(Input, Method, Destination, BodyMode, Response).

	read_exchange_response(Input, Method, Destination, BodyMode, Response) :-
		(	Method == head ->
			read_head_response(Input, Candidate)
		;	read_response(Input, Destination, BodyMode, Candidate)
		),
		(	^^interim_response(Candidate) ->
			read_exchange_response(Input, Method, Destination, BodyMode, Response)
		;	Response = Candidate
		).

	downloadable_response(status(Code, _)) :-
		200 =< Code, Code < 300,
		Code =\= 204,
		Code =\= 205.

	save_response(Input, Path, StatusLine, Headers, Response) :-
		StatusLine = status_line(Version, Status),
		build_stream_response_head(Version, Status, Headers, _),
		os::decompose_file_name(Path, Directory, _),
		uuid(atom)::uuid_v4(Id),
		atom_concat('.http-download-', Id, TemporaryName),
		os::path_concat(Directory, TemporaryName, Temporary),
		(	catch(
				(	write_download(Input, Headers, Temporary, Length, Trailers, BodyFraming),
					http_core(_Representation_)::parse_response(parts(StatusLine, Headers, file(Path, 0, Length), Trailers), Response0),
					attach_body_framing_property(BodyFraming, Response0, Response),
					os::rename_file(Temporary, Path)
				),
				Error,
				(	discard_download(Temporary),
					throw(Error)
				)
			) ->
			true
		;	discard_download(Temporary),
			fail
		).

	write_download(Input, Headers, Temporary, Length, Trailers, BodyFraming) :-
		open(Temporary, write, Output, [type(binary)]),
		(	catch(
				copy_response_body(Input, Headers, Output, Length, Trailers, BodyFraming),
				Error,
				(catch(close(Output), _, true), throw(Error))
			) ->
			close(Output)
		;	close(Output),
			fail
		).

	discard_download(Temporary) :-
		catch(os::delete_file(Temporary), _, true).

	copy_response_body(Input, Headers, Output, Length, Trailers, BodyFraming) :-
		(	member(transfer_encoding-_, Headers) ->
			copy_response_chunks(Input, Output, 0, Length, Trailers),
			BodyFraming = none
		;	member(content_length-Length, Headers) ->
			copy_response_bytes(Input, Output, Length),
			Trailers = [],
			BodyFraming = none
		;	copy_response_to_eof(Input, Output, 0, Length),
			Trailers = [],
			BodyFraming = close_delimited
		).

	copy_response_chunks(Input, Output, Length0, Length, Trailers) :-
		read_chunk_size(Input, _, Size),
		(	Size =:= 0 ->
			read_header_block(Input, _, Trailers),
			Length = Length0
		;	copy_response_bytes(Input, Output, Size),
			read_crlf(Input),
			Length1 is Length0 + Size,
			copy_response_chunks(Input, Output, Length1, Length, Trailers)
		).

	copy_response_bytes(_Input, _Output, 0) :-
		!.
	copy_response_bytes(Input, Output, Remaining) :-
		read_required_byte(Input, Byte),
		put_byte(Output, Byte),
		Next is Remaining - 1,
		copy_response_bytes(Input, Output, Next).

	copy_response_to_eof(Input, Output, Length0, Length) :-
		get_byte(Input, Byte),
		(	Byte =:= -1 ->
			Length = Length0
		;	put_byte(Output, Byte),
			Length1 is Length0 + 1,
			copy_response_to_eof(Input, Output, Length1, Length)
		).

	read_head_response(Input, Response) :-
		read_status_line(Input, _, status_line(Version, Status)),
		read_header_block(Input, _, Headers),
		build_head_response(Version, Status, Headers, Response).

	build_head_response(Version, Status, Headers0, Response) :-
		(	member(content_length-Length, Headers0) ->
			strip_head_content_length_headers(Headers0, Length, Headers),
			(	member(transfer_encoding-Encodings, Headers) ->
				domain_error(http_header_semantics, transfer_encoding(Encodings))
			;	Properties = [body_omitted(head), omitted_body_length(Length)]
			)
		;	Headers = Headers0,
			Properties = [body_omitted(head)]
		),
		http_core::response(Version, Status, Headers, empty, Properties, Response).

	strip_head_content_length_headers([], _, []).
	strip_head_content_length_headers([content_length-Length0| Headers0], Length, Headers) :-
		!,
		(	Length0 == Length ->
			strip_head_content_length_headers(Headers0, Length, Headers)
		;	domain_error(http_header_semantics, duplicate(content_length))
		).
	strip_head_content_length_headers([Header| Headers0], Length, [Header| Headers]) :-
		strip_head_content_length_headers(Headers0, Length, Headers).

	read_response_head(Input, Response) :-
		(	read_status_line(Input, _, status_line(Version, Status)) ->
			true
		;	domain_error(http_response_stream, unexpected_end_of_file)
		),
		read_header_block(Input, _, Headers),
		build_stream_response_head(Version, Status, Headers, Response).

	build_stream_response_head(Version, Status, Headers, Response) :-
		(	\+ status_without_body(Status),
			memberchk(content_length-Length, Headers),
			Length > 0 ->
			build_head_response(Version, Status, Headers, Response)
		;	http_core::response(Version, Status, Headers, empty, [], Response)
		).

	read_response_entity(Input, response(Version, Status, HeadHeaders, empty, Properties), Response) :-
		(	member(omitted_body_length(Length), Properties) ->
			Headers = [content_length-Length| HeadHeaders]
		;	Headers = HeadHeaders
		),
		read_response_body(Input, Status, Headers, BodyBytes, Trailers, BodyFraming, _WireBody),
		(	http_core(_Representation_)::parse_response(parts(status_line(Version, Status), Headers, BodyBytes, Trailers), Response0) ->
			attach_body_framing_property(BodyFraming, Response0, Response)
		;	domain_error(http_response_stream, malformed_response_body(Status, BodyBytes))
		).

	response_body_cursor(Response, Cursor) :-
		http_core::status(Response, Status),
		(	status_without_body(Status) ->
			Cursor = done
		;	http_core::header(Response, transfer_encoding, Encodings) ->
			(	Encodings == [chunked] ->
				Cursor = chunk_size
			;	domain_error(http_response_stream, unsupported_transfer_encoding(Encodings))
			)
		;	http_core::header(Response, content_length, Length) ->
			Cursor = fixed(Length)
		;	http_core::property(Response, omitted_body_length(OmittedLength)) ->
			Cursor = fixed(OmittedLength)
		;	Cursor = close_delimited
		).

	read_body_byte(_Input, done, done, -1) :-
		!.
	read_body_byte(_Input, bytes([]), bytes([]), -1) :-
		!.
	read_body_byte(_Input, bytes([Byte| Bytes]), bytes(Bytes), Byte) :-
		!.
	read_body_byte(Input, prefetched([], Cursor0), Cursor, Byte) :-
		!,
		read_body_byte(Input, Cursor0, Cursor, Byte).
	read_body_byte(_Input, prefetched([Byte], Cursor), Cursor, Byte) :-
		!.
	read_body_byte(_Input, prefetched([Byte| Bytes], Cursor), prefetched(Bytes, Cursor), Byte) :-
		!.
	read_body_byte(Input, close_delimited, close_delimited, Byte) :-
		!,
		get_byte(Input, Byte).
	read_body_byte(Input, fixed(Length), Cursor, Byte) :-
		!,
		(	Length =:= 0 ->
			Cursor = done,
			Byte = -1
		;	read_required_byte(Input, Byte),
			Remaining is Length - 1,
			Cursor = fixed(Remaining)
		).
	read_body_byte(Input, chunk_size, Cursor, Byte) :-
		!,
		read_chunk_size(Input, _, Size),
		(	Size =:= 0 ->
			read_header_block(Input, _, _),
			Cursor = done,
			Byte = -1
		;	read_body_byte(Input, chunk(Size), Cursor, Byte)
		).
	read_body_byte(Input, chunk(Length), Cursor, Byte) :-
		(	Length =:= 0 ->
			read_crlf(Input),
			read_body_byte(Input, chunk_size, Cursor, Byte)
		;	read_required_byte(Input, Byte),
			Remaining is Length - 1,
			Cursor = chunk(Remaining)
		).

	read_body_line(Input, Cursor0, Limit, Cursor, Bytes, Terminator) :-
		read_body_byte(Input, Cursor0, Cursor1, Byte),
		read_body_line_(Byte, Input, Cursor1, Limit, 0, Cursor, Bytes, Terminator).

	read_body_line_(Byte, Input, Cursor0, Limit, Count, Cursor, Bytes, Terminator) :-
		(	(Byte == -1; Byte == 0'\r; Byte == 0'\n) ->
			Cursor = Cursor0,
			Bytes = [],
			Terminator = Byte
		;	(	Limit \== none, Count >= Limit ->
				domain_error(http_response_body_line_length, Limit)
			;	true
			),
			NextCount is Count + 1,
			Bytes = [Byte| Rest],
			read_body_byte(Input, Cursor0, Cursor1, NextByte),
			read_body_line_(NextByte, Input, Cursor1, Limit, NextCount, Cursor, Rest, Terminator)
		).

	read_status_line(Input, Bytes, StatusLine) :-
		read_line_bytes(Input, line(Bytes)),
		(	http_core::parse_status_line(codes(Bytes), StatusLine) ->
			true
		;	append(Bytes, [0'\r,0'\n], LineWithCRLF),
			domain_error(http_response_stream, malformed_status_line(LineWithCRLF))
		).

	attach_body_framing_property(none, Response, Response) :-
		!.
	attach_body_framing_property(close_delimited, response(Version, Status, Headers, Body, Properties), Response) :-
		Response = response(Version, Status, Headers, Body, [body_framing(close_delimited)| Properties]).

	read_header_block(Input, HeaderBytes, Headers) :-
		read_header_block_bytes(Input, HeaderBytes, []),
		(	http_core::parse_headers(codes(HeaderBytes), Headers) ->
			true
		;	domain_error(http_response_stream, malformed_headers(HeaderBytes))
		).

	read_header_block_bytes(Input, Bytes0, Bytes) :-
		read_line_bytes(Input, LineResult),
		(	LineResult == end_of_file ->
			domain_error(http_response_stream, unexpected_end_of_file)
		;	LineResult = line(LineBytes),
			read_header_block_line(Input, LineBytes, Bytes0, Bytes)
		).

	read_header_block_line(_Input, [], Bytes, Bytes) :-
		!.
	read_header_block_line(Input, LineBytes, Bytes0, Bytes) :-
		append(LineBytes, [0'\r, 0'\n| Bytes1], Bytes0),
		read_header_block_bytes(Input, Bytes1, Bytes).

	read_response_body(_Input, Status, _Headers, [], [], none, []) :-
		status_without_body(Status),
		!.
	read_response_body(Input, _Status, Headers, BodyBytes, Trailers, none, WireBody) :-
		member(transfer_encoding-Encodings, Headers),
		!,
		read_transfer_body(Input, Encodings, BodyBytes, Trailers, WireBody).
	read_response_body(Input, _Status, Headers, BodyBytes, [], none, [BodyBytes]) :-
		member(content_length-Length, Headers),
		!,
		read_exact_bytes(Input, Length, BodyBytes).
	read_response_body(Input, _Status, _Headers, BodyBytes, [], close_delimited, [BodyBytes]) :-
		read_remaining_bytes(Input, BodyBytes).

	status_without_body(status(Code, _Reason)) :-
		(	Code >= 100, Code < 200 ->
			true
		;	memberchk(Code, [204, 304])
		).

	read_transfer_body(Input, [chunked], BodyBytes, Trailers, WireBody) :-
		!,
		read_chunks(Input, Chunks, Trailers, WireBody),
		append(Chunks, BodyBytes).
	read_transfer_body(_Input, Encodings, _BodyBytes, _Trailers, _WireBody) :-
		domain_error(http_response_stream, unsupported_transfer_encoding(Encodings)).

	read_chunks(Input, Chunks, Trailers, WireBody) :-
		read_chunk_size(Input, SizeLineBytes, Size),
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

	read_chunk_size(Input, SizeLineBytes, Size) :-
		(	read_line_bytes(Input, line(SizeLineBytes)) ->
			true
		;	domain_error(http_response_stream, unexpected_end_of_file)
		),
		(	http_core::parse_chunk_size_line(SizeLineBytes, Size) ->
			true
		;	domain_error(http_response_stream, malformed_chunk_size(SizeLineBytes))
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
		read_required_byte(Input, Byte),
		NextLength is Length - 1,
		read_exact_bytes(Input, NextLength, Bytes0, Bytes).

	read_required_byte(Input, Byte) :-
		get_byte(Input, Byte),
		(	Byte =:= -1 ->
			domain_error(http_response_stream, unexpected_end_of_file)
		;	true
		).

	read_remaining_bytes(Input, Bytes) :-
		get_byte(Input, Byte),
		read_remaining_bytes(Byte, Input, Bytes).

	read_remaining_bytes(-1, _Input, []) :-
		!.
	read_remaining_bytes(Byte, Input, [Byte| Bytes]) :-
		get_byte(Input, NextByte),
		read_remaining_bytes(NextByte, Input, Bytes).

	read_crlf(Input) :-
		get_byte(Input, CarriageReturn),
		get_byte(Input, LineFeed),
		(	CarriageReturn =:= 0'\r,
			LineFeed =:= 0'\n ->
			true
		;	domain_error(http_response_stream, invalid_line_ending(CarriageReturn, LineFeed))
		).

	read_line_bytes(Input, Result) :-
		get_byte(Input, Byte),
		(	Byte =:= -1 ->
			Result = end_of_file
		;	read_line_bytes(Byte, Input, Bytes),
			Result = line(Bytes)
		).

	read_line_bytes(0'\r, Input, []) :-
		!,
		get_byte(Input, Byte),
		(	Byte =:= 0'\n ->
			true
		;	domain_error(http_response_stream, invalid_line_ending(0'\r, Byte))
		).
	read_line_bytes(0'\n, _Input, _) :-
		domain_error(http_response_stream, bare_line_feed).
	read_line_bytes(-1, _Input, _) :-
		domain_error(http_response_stream, unexpected_end_of_file).
	read_line_bytes(Byte, Input, [Byte| Bytes]) :-
		get_byte(Input, NextByte),
		read_line_bytes(NextByte, Input, Bytes).

:- end_object.


:- object(http_client_core,
	extends(http_client_core(atom))).

	:- info([
		version is 1:4:0,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'Stream-based HTTP client predicates using atoms for decoded body text.'
	]).

:- end_object.
