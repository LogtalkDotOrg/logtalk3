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


:- category(authenticated_channel_binary,
	complements(crypto)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-22,
		comment is 'Binary framing of authenticated channel offers, responses, and encrypted records for versions 1 to 3. Requires unbounded integers.',
		see_also is [authenticated_channel, byte_order, x509]
	]).

	:- public(authenticated_channel_encode/2).
	:- mode(authenticated_channel_encode(@compound, -list(byte)), zero_or_one_or_error).
	:- info(authenticated_channel_encode/2, [
		comment is 'Encodes one public authenticated channel message as a binary frame. Fails for pending or channel states, malformed messages, and unsupported versions or suites.',
		argnames is ['Message', 'Bytes'],
		see_also is [authenticated_channel_decode/2, authenticated_channel_decode/3],
		exceptions is [
			'``Message`` is not ground' - instantiation_error,
			'``Message`` is ground but not a compound term' - type_error(compound, 'Message')
		]
	]).

	:- public(authenticated_channel_decode/2).
	:- mode(authenticated_channel_decode(@list(byte), -compound), zero_or_one_or_error).
	:- info(authenticated_channel_decode/2, [
		comment is 'Decodes exactly one public authenticated channel message. Fails for incomplete or malformed frames and trailing bytes. The caller must authenticate the decoded message using the corresponding channel operation.',
		argnames is ['Bytes', 'Message'],
		see_also is [authenticated_channel_encode/2, authenticated_channel_decode/3],
		exceptions is [
			'``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(authenticated_channel_decode/3).
	:- mode(authenticated_channel_decode(@list(byte), -compound, -list(byte)), zero_or_one_or_error).
	:- info(authenticated_channel_decode/3, [
		comment is 'Decodes the first complete frame and returns the remaining bytes. Fails for an incomplete or malformed first frame. Decoding does not authenticate the message.',
		argnames is ['Bytes', 'Message', 'Rest'],
		see_also is [authenticated_channel_decode/2, authenticated_channel_frame_size/2],
		exceptions is [
			'``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(authenticated_channel_frame_size/2).
	:- mode(authenticated_channel_frame_size(@list(byte), -positive_integer), zero_or_one_or_error).
	:- info(authenticated_channel_frame_size/2, [
		comment is 'Checks an eight-byte frame header and returns the declared total size in bytes, including the header. Fails for unsupported headers or impossible lengths. Enforce local size limits before reading the payload.',
		argnames is ['Header', 'Size'],
		see_also is [authenticated_channel_decode/2, authenticated_channel_decode/3],
		exceptions is [
			'``Header`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Header`` is neither a partial list nor a list' - type_error(list(byte), 'Header'),
			'An element ``Byte`` of the ``Header`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``Header`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- uses(byte_order, [
		bytes_to_integer/5, integer_to_bytes/5
	]).

	:- uses(list, [
		append/3, length/2, take/4
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	authenticated_channel_encode(Message, Bytes) :-
		context(Context),
		check(ground(compound), Message, Context),
		once(layout(Version, Kind, Message, Fields)),
		payload(Fields, Body),
		length(Body, Size),
		Size =< 0xffffffff,
		integer_to_bytes(big, 4, Size, Length, Body),
		Bytes = [76,67,Version,Kind| Length].

	authenticated_channel_decode(Bytes, Message) :-
		context(Context),
		check(list(byte), Bytes, Context),
		header(Bytes, Body, Size, Decoded, Fields),
		length(Body, Actual),
		Actual =:= Size,
		payload(Fields, Body),
		Message = Decoded.

	authenticated_channel_decode(Bytes, Message, Rest) :-
		context(Context),
		check(list(byte), Bytes, Context),
		header(Bytes, Data, Size, Decoded, Fields),
		take(Size, Data, Body, Tail),
		payload(Fields, Body),
		Message = Decoded,
		Rest = Tail.

	authenticated_channel_frame_size(Header, Size) :-
		context(Context),
		check(list(byte), Header, Context),
		header(Header, [], Length, _, _),
		Size is Length + 8.

	% LC, channel version, message kind, and big-endian payload length
	header([76,67,Version,Kind| Bytes], Body, Size, Message, Fields) :-
		bytes_to_integer(big, 4, Bytes, Size, Body),
		once(layout(Version, Kind, Message, Fields)),
		payload_size(Fields, Size).

	% each version fixes its suite. Only public message terms have a
	% layout. The certificate handshake shares the version 3 record layout
	layout(1, 1, authenticated_channel_offer(1,I,P,S), [32-I,32-P,64-S]).
	layout(1, 2, authenticated_channel_response(1,R,P,S), [32-R,32-P,64-S]).
	layout(1, 3, authenticated_channel_message(1,N,C), record(1,N,[],C)).
	layout(2, 1, authenticated_channel_offer(2,xwing,I,P,S), [32-I,1216-P,64-S]).
	layout(2, 2, authenticated_channel_response(2,xwing,R,C,S,T), [32-R,1120-C,64-S,32-T]).
	layout(2, 3, authenticated_channel_message(2,xwing,N,T,C), record(2,N,T,C)).
	layout(3, 1, authenticated_channel_offer(3,xwing,mldsa65_ed25519,I,P,S), [1984-I,1216-P,3373-S]).
	layout(3, 2, authenticated_channel_response(3,xwing,mldsa65_ed25519,R,C,S,T), [1984-R,1120-C,3373-S,32-T]).
	layout(3, 3, authenticated_channel_message(3,xwing,mldsa65_ed25519,N,T,C), record(3,N,T,C)).
	layout(3, 4, authenticated_channel_offer(3,xwing,mldsa65_ed25519,x509,Path,P,S), certificates(Path,[1216-P,3373-S])).
	layout(3, 5, authenticated_channel_response(3,xwing,mldsa65_ed25519,x509,R,C,S,T), [1984-R,1120-C,3373-S,32-T]).

	% reject impossible sizes using just the header, before consuming
	% any attacker-supplied payload length
	payload_size([], Size) :-
		Size =:= 0.
	payload_size([Width-_| Fields], Size) :-
		Remaining is Size - Width,
		payload_size(Fields, Remaining).
	payload_size(certificates(_, [Key-_,Signature-_]), Size) :-
		Size >= 1 + 4 + 1 + Key + Signature.
	payload_size(record(Version,_,_,_), Size) :-
		(	Version == 1 -> Size >= 8 + 16 ; Size >= 8 + 1 + 16 ).

	payload([], []).
	payload([Width-Field| Fields], Bytes) :-
		fixed(Width, Field, Bytes, Rest),
		payload(Fields, Rest).
	payload(certificates(Path, Fields), [Count| Bytes]) :-
		(	var(Path) ->
			Count > 0
		;	valid(list, Path),
			length(Path, Count),
			Count > 0, Count =< 255
		),
		certificates(Count, Path, Bytes, Rest),
		payload(Fields, Rest).
	payload(record(Version,Counter,Confirmation,Ciphertext), Bytes) :-
		(	var(Counter) ->
			bytes_to_integer(little, 8, Bytes, Counter, Rest)
		;	integer(Counter), Counter >= 0,
			integer_to_bytes(little, 8, Counter, Bytes, Rest)
		),
		% the channel reserves the all-ones value for exhaustion
		Counter < 0xffffffffffffffff,
		(	Version == 1 ->
			Rest = Ciphertext
		;	Rest = [Length| Data],
			confirmation(Counter, Confirmation, Length),
			fixed(Length, Confirmation, Data, Ciphertext)
		),
		% the last 16 bytes are the Poly1305 authentication tag
		valid(list(byte), Ciphertext),
		take(16, Ciphertext, _, _).

	fixed(Width, Field, Bytes, Rest) :-
		(	var(Bytes) ->
			valid(list(byte, Width), Field),
			append(Field, Rest, Bytes)
		;	take(Width, Bytes, Field, Rest)
		).

	% only the first initiator record carries a confirmation tag
	confirmation(_, [], 0) :-
		!.
	confirmation(0, [_| _], 32).

	certificates(0, [], Rest, Rest) :-
		!.
	certificates(Count, [DER| Path], Bytes, Rest) :-
		(	var(DER) ->
			bytes_to_integer(big, 4, Bytes, Size, Data),
			Size > 0,
			take(Size, Data, DER, Tail)
		;	valid(list(byte), DER),
			length(DER, Size),
			Size > 0, Size =< 0xffffffff,
			integer_to_bytes(big, 4, Size, Bytes, Data),
			append(DER, Tail, Data)
		),
		catch(x509::parse(DER, _), error(domain_error(x509_byte_sequence, _), _), fail),
		Next is Count - 1,
		certificates(Next, Path, Tail, Rest).

:- end_category.
