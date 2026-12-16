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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-16,
		comment is 'Unit tests for the "http_websocket_messages" library.'
	]).

	:- uses(http_websocket_messages, [
		message/3, is_message/1, read_message/2, read_message/3, write_message/2, type/2, payload/2
	]).

	cover(http_websocket_messages(_)).
	cover(http_websocket_messages).

	cleanup :-
		^^clean_file('test_http_websocket_messages.tmp').

	% message/3 tests

	test(http_websocket_messages_message_3_01, deterministic(Message == message(text, hello))) :-
		message(text, hello, Message).

	test(http_websocket_messages_message_3_02, deterministic(Message == message(text, [0'H, 0'i]))) :-
		http_websocket_messages(codes)::message(text, [0'H, 0'i], Message).

	test(http_websocket_messages_message_3_03, deterministic(Message == message(text, ['H', i]))) :-
		http_websocket_messages(chars)::message(text, ['H', i], Message).

	test(http_websocket_messages_message_3_04, deterministic(Message == message(text, []))) :-
		http_websocket_messages(codes)::message(text, [], Message).

	test(http_websocket_messages_message_3_05, ball(error(domain_error(http_websocket_message_text, chars([a])), logtalk(message(text, chars([a]), _), _)))) :-
		http_websocket_messages(chars)::message(text, chars([a]), _).

	test(http_websocket_messages_message_3_06, ball(error(domain_error(http_websocket_message_text, codes([0'a])), logtalk(message(close, status(1000, codes([0'a])), _), _)))) :-
		http_websocket_messages(codes)::message(close, status(1000, codes([0'a])), _).

	test(http_websocket_messages_message_3_partial_text, ball(error(instantiation_error, logtalk(message(text, [a| _], _), _)))) :-
		http_websocket_messages(chars)::message(text, [a| _], _).

	test(http_websocket_messages_message_3_partial_binary, error(instantiation_error)) :-
		message(binary, [0| _], _).

	test(http_websocket_messages_message_3_partial_ping, error(instantiation_error)) :-
		message(ping, [_], _).

	test(http_websocket_messages_message_3_partial_pong, error(instantiation_error)) :-
		message(pong, [_], _).

	test(http_websocket_messages_message_3_variable_close, error(instantiation_error)) :-
		message(close, _, _).

	test(http_websocket_messages_message_3_partial_close_reason, error(instantiation_error)) :-
		http_websocket_messages(codes)::message(close, status(1000, [0'a, _]), _).

	test(http_websocket_messages_message_3_empty_close_reason, deterministic(Message == message(close, status(1000)))) :-
		message(close, status(1000, ''), Message).

	test(http_websocket_messages_message_3_close_code_overflow, ball(error(domain_error(http_websocket_close_code, 66536), logtalk(message(close, status(66536), _), _)))) :-
		message(close, status(66536), _).

	test(http_websocket_messages_message_3_reserved_close_code, ball(error(domain_error(http_websocket_close_code, 1004), logtalk(message(close, status(1004), _), _)))) :-
		message(close, status(1004), _).

	test(http_websocket_messages_message_3_reserved_close_code_with_reason, ball(error(domain_error(http_websocket_close_code, 1015), logtalk(message(close, status(1015, bye), _), _)))) :-
		message(close, status(1015, bye), _).

	test(http_websocket_messages_message_3_unassigned_close_code, error(domain_error(http_websocket_close_code, 2999))) :-
		message(close, status(2999), _).

	test(http_websocket_messages_message_3_close_code_above_range, error(domain_error(http_websocket_close_code, 5000))) :-
		message(close, status(5000), _).

	test(http_websocket_messages_message_3_application_close_code, deterministic(Message == message(close, status(3000, bye)))) :-
		message(close, status(3000, bye), Message).

	% is_message/1 tests

	test(http_websocket_messages_is_message_1_01, fail) :-
		is_message(message(close, status(1005))).

	% read_message/2 tests

	test(http_websocket_messages_read_message_2_01, deterministic) :-
		http_websocket_frames::frame(final, text, [0'h, 0'e, 0'l, 0'l, 0'o], [], Frame),
		write_frames_file('test_http_websocket_messages.tmp', [Frame]),
		open_file_read_message('test_http_websocket_messages.tmp', Message),
		type(Message, text),
		payload(Message, hello).

	test(http_websocket_messages_read_message_2_02, deterministic(Message == message(text, hello))) :-
		http_websocket_frames::frame(more, text, [0'h, 0'e], [], Frame1),
		http_websocket_frames::frame(final, continuation, [0'l, 0'l, 0'o], [], Frame2),
		write_frames_file('test_http_websocket_messages.tmp', [Frame1, Frame2]),
		open_file_read_message('test_http_websocket_messages.tmp', Message).

	test(http_websocket_messages_read_message_2_03, deterministic(Message == message(binary, [1, 2, 3, 4]))) :-
		http_websocket_frames::frame(more, binary, [1, 2], [], Frame1),
		http_websocket_frames::frame(final, continuation, [3, 4], [], Frame2),
		write_frames_file('test_http_websocket_messages.tmp', [Frame1, Frame2]),
		open_file_read_message('test_http_websocket_messages.tmp', Message).

	test(http_websocket_messages_read_message_2_04, deterministic(Message == message(close, status(1000, bye)))) :-
		http_websocket_frames::frame(final, close, [0x03, 0xE8, 0'b, 0'y, 0'e], [], Frame),
		write_frames_file('test_http_websocket_messages.tmp', [Frame]),
		open_file_read_message('test_http_websocket_messages.tmp', Message).

	test(http_websocket_messages_read_message_2_05, error(domain_error(http_websocket_message_sequence, _))) :-
		http_websocket_frames::frame(more, text, [0'H], [], Frame1),
		http_websocket_frames::frame(final, ping, [0'!], [], Frame2),
		write_frames_file('test_http_websocket_messages.tmp', [Frame1, Frame2]),
		open_file_read_message('test_http_websocket_messages.tmp', _Message).

	test(http_websocket_messages_read_message_2_06, error(domain_error(http_websocket_message_text, [0xC3, 0x28]))) :-
		http_websocket_frames::frame(final, text, [0xC3, 0x28], [], Frame),
		write_frames_file('test_http_websocket_messages.tmp', [Frame]),
		open_file_read_message('test_http_websocket_messages.tmp', _Message).

	% write_message/2 tests

	test(http_websocket_messages_write_message_2_01, deterministic) :-
		message(text, hello, Message),
		^^file_path('test_http_websocket_messages.tmp', File),
		open(File, write, Output, [type(binary)]),
		write_message(Output, Message),
		close(Output),
		open(File, read, Input, [type(binary)]),
		http_websocket_frames::read_frame(Input, Frame),
		close(Input),
		http_websocket_frames::opcode(Frame, text),
		http_websocket_frames::payload(Frame, [0'h, 0'e, 0'l, 0'l, 0'o]).

	test(http_websocket_messages_write_message_2_02, deterministic(PayloadBytes == [0x03, 0xE8, 0'b, 0'y, 0'e])) :-
		message(close, status(1000, bye), Message),
		^^file_path('test_http_websocket_messages.tmp', File),
		open(File, write, Output, [type(binary)]),
		write_message(Output, Message),
		close(Output),
		open(File, read, Input, [type(binary)]),
		http_websocket_frames::read_frame(Input, Frame),
		close(Input),
		http_websocket_frames::opcode(Frame, close),
		http_websocket_frames::payload(Frame, PayloadBytes).

	test(http_websocket_messages_round_trip_close_reason, deterministic(Message == message(close, status(1000, [b, y, e])))) :-
		^^file_path('test_http_websocket_messages.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_messages(codes)::write_message(Output, message(close, status(1000, [0'b, 0'y, 0'e]))),
		close(Output),
		open(File, read, Input, [type(binary)]),
		http_websocket_messages(chars)::read_message(Input, Message),
		close(Input).

	test(http_websocket_messages_write_message_2_partial_payload, ball(error(instantiation_error, logtalk(write_message(_, message(text, _)), _)))) :-
		current_output(Stream),
		write_message(Stream, message(text, _)).

	test(http_websocket_messages_write_message_2_invalid_byte_list, ball(error(domain_error(http_websocket_payload, [256]), logtalk(write_message(_, message(binary, [256])), _)))) :-
		current_output(Stream),
		write_message(Stream, message(binary, [256])).

	% type/2 tests

	test(http_websocket_messages_type_2_01, deterministic(Type == binary)) :-
		type(message(binary, [0, 255]), Type).

	test(http_websocket_messages_type_2_02, deterministic(Type == text)) :-
		http_websocket_messages(chars)::type(message(text, [h, i]), Type).

	test(http_websocket_messages_type_2_variable_message, ball(error(instantiation_error, logtalk(type(_, _), _)))) :-
		type(_, _).

	test(http_websocket_messages_type_2_variable_type, ball(error(instantiation_error, logtalk(type(message(_, hello), _), _)))) :-
		type(message(_, hello), _).

	test(http_websocket_messages_type_2_partial_payload, ball(error(instantiation_error, logtalk(type(message(binary, [0| _]), _), _)))) :-
		type(message(binary, [0| _]), _).

	test(http_websocket_messages_type_2_invalid_message, ball(error(domain_error(http_websocket_message, binary([0])), logtalk(type(binary([0]), _), _)))) :-
		type(binary([0]), _).

	test(http_websocket_messages_type_2_unsupported_type, ball(error(domain_error(http_websocket_message_type, continuation), logtalk(type(message(continuation, []), _), _)))) :-
		type(message(continuation, []), _).

	test(http_websocket_messages_type_2_invalid_byte_list, ball(error(domain_error(http_websocket_payload, [256]), logtalk(type(message(binary, [256]), _), _)))) :-
		type(message(binary, [256]), _).

	% payload/2 tests

	test(http_websocket_messages_payload_2_01, deterministic(Payload == hello)) :-
		payload(message(text, hello), Payload).

	test(http_websocket_messages_payload_2_02, deterministic(Payload == status(1000, [0'b, 0'y, 0'e]))) :-
		http_websocket_messages(codes)::payload(message(close, status(1000, [0'b, 0'y, 0'e])), Payload).

	test(http_websocket_messages_payload_2_variable_message, ball(error(instantiation_error, logtalk(payload(_, _), _)))) :-
		payload(_, _).

	test(http_websocket_messages_payload_2_variable_type, ball(error(instantiation_error, logtalk(payload(message(_, hello), _), _)))) :-
		payload(message(_, hello), _).

	test(http_websocket_messages_payload_2_partial_close_reason, ball(error(instantiation_error, logtalk(payload(message(close, status(1000, [0'b, _])), _), _)))) :-
		http_websocket_messages(codes)::payload(message(close, status(1000, [0'b, _])), _).

	test(http_websocket_messages_payload_2_invalid_message, ball(error(domain_error(http_websocket_message, text(hello)), logtalk(payload(text(hello), _), _)))) :-
		payload(text(hello), _).

	test(http_websocket_messages_payload_2_unsupported_type, ball(error(domain_error(http_websocket_message_type, continuation), logtalk(payload(message(continuation, []), _), _)))) :-
		payload(message(continuation, []), _).

	test(http_websocket_messages_payload_2_invalid_text, ball(error(domain_error(http_websocket_message_text, [0'h]), logtalk(payload(message(text, [0'h]), _), _)))) :-
		payload(message(text, [0'h]), _).

	test(http_websocket_messages_payload_2_invalid_close_code, ball(error(domain_error(http_websocket_close_code, 1005), logtalk(payload(message(close, status(1005)), _), _)))) :-
		payload(message(close, status(1005)), _).

	test(http_websocket_messages_payload_2_empty_close_reason, deterministic(Payload == status(1000))) :-
		http_websocket_messages(chars)::payload(message(close, status(1000, [])), Payload).

	test(http_websocket_messages_payload_2_nonmatching_text, fail) :-
		payload(message(text, hello), goodbye).

	% encode_message/4 tests

	test(http_websocket_messages_encode_message_4_empty_close_reason, deterministic(Message-Opcode-Bytes == message(close, status(1000))-close-[3, 232])) :-
		http_websocket_messages(codes) << encode_message(message(close, status(1000, [])), Message, Opcode, Bytes).

	test(http_websocket_messages_encode_message_4_negative_close_code, error(domain_error(http_websocket_close_code, -64536))) :-
		http_websocket_messages(codes) << encode_message(message(close, status(-64536, [0'b])), _, _, _).

	% decode_message/3 tests

	test(http_websocket_messages_decode_message_3_text, deterministic(Message == message(text, [a]))) :-
		http_websocket_messages(chars) << decode_message(text, [0'a], Message).

	test(http_websocket_messages_decode_message_3_binary, deterministic(Message == message(binary, [0, 255]))) :-
		http_websocket_messages(atom) << decode_message(binary, [0, 255], Message).

	test(http_websocket_messages_decode_message_3_variable_text_payload, subsumes(error(instantiation_error, logtalk(decode_message(text, _, _), _)), Error)) :-
		http_websocket_messages(atom) << catch(decode_message(text, _, _), Error, true).

	test(http_websocket_messages_decode_message_3_variable_binary_payload, error(instantiation_error)) :-
		http_websocket_messages(atom) << decode_message(binary, _, _).

	test(http_websocket_messages_decode_message_3_invalid_text_byte, error(domain_error(http_websocket_payload, [256]))) :-
		http_websocket_messages(atom) << decode_message(text, [256], _).

	test(http_websocket_messages_decode_message_3_invalid_binary_byte, error(domain_error(http_websocket_payload, [256]))) :-
		http_websocket_messages(atom) << decode_message(binary, [256], _).

	test(http_websocket_messages_decode_message_3_improper_binary_payload, subsumes(error(domain_error(http_websocket_payload, [0| invalid]), logtalk(decode_message(binary, [0| invalid], _), _)), Error)) :-
		http_websocket_messages(atom) << catch(decode_message(binary, [0| invalid], _), Error, true).

	test(http_websocket_messages_decode_message_3_invalid_utf8, error(domain_error(http_websocket_message_text, [0xC3, 0x28]))) :-
		http_websocket_messages(atom) << decode_message(text, [0xC3, 0x28], _).

	test(http_websocket_messages_decode_message_3_unsupported_type, error(domain_error(http_websocket_message_type, continuation))) :-
		http_websocket_messages(atom) << decode_message(continuation, _, _).

	test(http_websocket_messages_decode_message_3_maximum_ping_payload, deterministic(Message == message(ping, Bytes))) :-
		findall(255, integer::between(1, 125, _), Bytes),
		http_websocket_messages(atom) << decode_message(ping, Bytes, Message).

	test(http_websocket_messages_decode_message_3_maximum_pong_payload, deterministic(Message == message(pong, Bytes))) :-
		findall(0, integer::between(1, 125, _), Bytes),
		http_websocket_messages(atom) << decode_message(pong, Bytes, Message).

	test(http_websocket_messages_decode_message_3_oversized_ping_payload, subsumes(error(domain_error(http_websocket_frame, frame(final, ping, _, _)), logtalk(decode_message(ping, _, _), _)), Error)) :-
		findall(0, integer::between(1, 126, _), Bytes),
		http_websocket_messages(atom) << catch(decode_message(ping, Bytes, _), Error, true).

	test(http_websocket_messages_decode_message_3_oversized_pong_payload, error(domain_error(http_websocket_frame, frame(final, pong, _, _)))) :-
		findall(0, integer::between(1, 126, _), Bytes),
		http_websocket_messages(atom) << decode_message(pong, Bytes, _).

	test(http_websocket_messages_decode_message_3_variable_ping_payload, subsumes(error(instantiation_error, logtalk(decode_message(ping, _, _), _)), Error)) :-
		http_websocket_messages(atom) << catch(decode_message(ping, _, _), Error, true).

	test(http_websocket_messages_decode_message_3_invalid_pong_payload, subsumes(error(domain_error(http_websocket_payload, [256]), logtalk(decode_message(pong, [256], _), _)), Error)) :-
		http_websocket_messages(atom) << catch(decode_message(pong, [256], _), Error, true).

	test(http_websocket_messages_decode_message_3_empty_close, deterministic(Message == message(close, empty))) :-
		http_websocket_messages(atom) << decode_message(close, [], Message).

	test(http_websocket_messages_decode_message_3_close_reason, deterministic(Message == message(close, status(1000, [0'a])))) :-
		http_websocket_messages(codes) << decode_message(close, [3, 232, 0'a], Message).

	test(http_websocket_messages_decode_message_3_maximum_close_payload, deterministic(Message == message(close, status(1000, ReasonBytes)))) :-
		findall(0'a, integer::between(1, 123, _), ReasonBytes),
		http_websocket_messages(codes) << decode_message(close, [3, 232| ReasonBytes], Message).

	test(http_websocket_messages_decode_message_3_oversized_close_payload, error(domain_error(http_websocket_frame, frame(final, close, _, _)))) :-
		findall(0'a, integer::between(1, 124, _), ReasonBytes),
		http_websocket_messages(codes) << decode_message(close, [3, 232| ReasonBytes], _).

	test(http_websocket_messages_decode_message_3_reserved_close_code, subsumes(error(domain_error(http_websocket_close_code, 1005), logtalk(decode_message(close, [3, 237], _), _)), Error)) :-
		http_websocket_messages(atom) << catch(decode_message(close, [3, 237], _), Error, true).

	test(http_websocket_messages_decode_message_3_close_code_below_range, error(domain_error(http_websocket_close_code, 999))) :-
		http_websocket_messages(atom) << decode_message(close, [3, 231], _).

	test(http_websocket_messages_decode_message_3_close_code_above_range, error(domain_error(http_websocket_close_code, 5000))) :-
		http_websocket_messages(codes) << decode_message(close, [19, 136, 0'a], _).

	test(http_websocket_messages_decode_message_3_short_close_payload, error(domain_error(http_websocket_frame, frame(final, close, [3], _)))) :-
		http_websocket_messages(atom) << decode_message(close, [3], _).

	test(http_websocket_messages_decode_message_3_invalid_close_bytes, error(domain_error(http_websocket_payload, [3, 237, 256]))) :-
		http_websocket_messages(atom) << decode_message(close, [3, 237, 256], _).

	test(http_websocket_messages_default_read_options, deterministic(Defaults == [max_payload_length(none), max_message_length(none)])) :-
		http_websocket_messages::default_options(Defaults).

	test(http_websocket_messages_read_message_2_default_payload_limit, error(domain_error(http_websocket_payload_length_limit, 3))) :-
		write_frames_file('test_http_websocket_messages.tmp', [frame(final, binary, [1, 2, 3], [])]),
		open_file_read_message('test_http_websocket_messages.tmp', limited_http_websocket_messages::read_message(Input, _), Input).

	test(http_websocket_messages_read_message_2_default_message_limit, error(domain_error(http_websocket_message_length_limit, 4))) :-
		write_frames_file('test_http_websocket_messages.tmp', [
			frame(more, binary, [1, 2], []),
			frame(final, continuation, [3, 4], [])
		]),
		open_file_read_message('test_http_websocket_messages.tmp', limited_http_websocket_messages::read_message(Input, _), Input).

	test(http_websocket_messages_read_message_3_nonground_option, error(domain_error(option, max_message_length(_)))) :-
		read_message(unused_stream, _, [max_message_length(_)]).

	test(http_websocket_messages_read_message_3_length_at_limit, deterministic(Message == message(binary, [1, 2, 3]))) :-
		write_frames_file('test_http_websocket_messages.tmp', [
			frame(more, binary, [1, 2], []),
			frame(more, continuation, [], []),
			frame(more, continuation, [3], []),
			frame(final, continuation, [], [])
		]),
		open_file_read_message('test_http_websocket_messages.tmp', read_message(Input, Message, [max_payload_length(2), max_message_length(3)]), Input).

	test(http_websocket_messages_read_message_3_length_above_limit, error(domain_error(http_websocket_message_length_limit, 3))) :-
		write_frames_file('test_http_websocket_messages.tmp', [
			frame(more, binary, [1, 2], []),
			frame(final, continuation, [3], [])
		]),
		open_file_read_message('test_http_websocket_messages.tmp', read_message(Input, _, [max_payload_length(2), max_message_length(2)]), Input).

	% auxiliary predicates

	write_frames_file(Path, Frames) :-
		^^file_path(Path, File),
		open(File, write, Output, [type(binary)]),
		( 	catch(
				write_frames(Frames, Output),
				Error,
				(	catch(close(Output), _, true),
					throw(Error)
				)
			) ->
			close(Output)
		; 	catch(close(Output), _, true),
			fail
		).

	write_frames([], _Output).
	write_frames([Frame| Frames], Output) :-
		http_websocket_frames::write_frame(Output, Frame),
		write_frames(Frames, Output).

	open_file_read_message(Path, Message) :-
		open_file_read_message(Path, read_message(Input, Message), Input).

	:- meta_predicate(open_file_read_message(*, 0, *)).
	open_file_read_message(Path, Goal, Input) :-
		^^file_path(Path, File),
		open(File, read, Input, [type(binary)]),
		( 	catch(
				call(Goal),
				Error,
				(	catch(close(Input), _, true),
					throw(Error)
				)
			) ->
			close(Input)
		; 	catch(close(Input), _, true),
			fail
		).

:- end_object.
