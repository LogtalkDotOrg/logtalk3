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
		version is 1:5:0,
		author is 'Paulo Moura',
		date is 2026-12-16,
		comment is 'Unit tests for the "http_websocket_session" library.'
	]).

	:- uses(list, [
		length/2, member/2
	]).

	cover(http_websocket_session(_, _)).
	cover(http_websocket_client_session).
	cover(http_websocket_server_session).

	setup :-
		cleanup.

	cleanup :-
		^^clean_file('test_http_websocket_session.tmp'),
		^^clean_file('test_http_websocket_session_reply.tmp').

	test(http_websocket_session_initial_state_1_01, deterministic(State == session_state(idle))) :-
		http_websocket_server_session::initial_state(State).

	test(http_websocket_session_is_state_1_01, deterministic) :-
		http_websocket_server_session::is_state(session_state(fragment(text, [[0'h, 0'e]]), close_received(status(1000)))).

	test(http_websocket_session_read_message_4_01, deterministic) :-
		http_websocket_frames::frame(final, text, [0'h, 0'e, 0'l, 0'l, 0'o], [masking_key([1, 2, 3, 4])], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_server_session::initial_state(State0),
		open_file_read_stateful_message('test_http_websocket_session.tmp', http_websocket_server_session, State0, State, Message),
		^^assertion(State == session_state(idle)),
		^^assertion(Message == message(text, hello)).

	test(http_websocket_session_read_message_4_default_payload_limit, error(domain_error(http_websocket_payload_length_limit, 3))) :-
		http_websocket_frames::frame(final, binary, [1, 2, 3], [masking_key([1, 2, 3, 4])], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		limited_http_websocket_server_session::initial_state(State),
		open_file_read_stateful_message('test_http_websocket_session.tmp', limited_http_websocket_server_session, State, _, _).

	test(http_websocket_session_read_message_4_default_message_limit, error(domain_error(http_websocket_message_length_limit, 4))) :-
		State = session_state(fragment(binary, [[3, 4], [1, 2]])),
		limited_http_websocket_server_session::read_message(unused_input, State, _, _).

	test(http_websocket_session_read_session_message_5_default_message_limit, error(domain_error(http_websocket_message_length_limit, 4))) :-
		State = session_state(fragment(binary, [[3, 4], [1, 2]])),
		limited_http_websocket_server_session::read_with_payload_limit(unused_input, State, 2, _, _).

	test(http_websocket_session_read_message_4_02, deterministic) :-
		http_websocket_frames::frame(more, text, [0'h, 0'e], [masking_key([1, 2, 3, 4])], Frame1),
		http_websocket_frames::frame(final, ping, [0'!], [masking_key([5, 6, 7, 8])], Frame2),
		http_websocket_frames::frame(final, continuation, [0'l, 0'l, 0'o], [masking_key([9, 10, 11, 12])], Frame3),
		write_frames_file('test_http_websocket_session.tmp', [Frame1, Frame2, Frame3]),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, read, Input, [type(binary)]),
		http_websocket_server_session::initial_state(State0),
		http_websocket_server_session::read_message(Input, State0, State1, Message1),
		http_websocket_server_session::read_message(Input, State1, State2, Message2),
		close(Input),
		^^assertion(State0 == session_state(idle)),
		^^assertion(State1 == session_state(fragment(text, [[0'h, 0'e]]))),
		^^assertion(State2 == session_state(idle)),
		^^assertion(Message1 == message(ping, [0'!])),
		^^assertion(Message2 == message(text, hello)).

	test(http_websocket_session_read_message_4_03, deterministic) :-
		http_websocket_frames::frame(more, binary, [1, 2], [], Frame1),
		http_websocket_frames::frame(final, close, [0x03, 0xE8], [], Frame2),
		http_websocket_frames::frame(final, continuation, [3, 4], [], Frame3),
		write_frames_file('test_http_websocket_session.tmp', [Frame1, Frame2, Frame3]),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, read, Input, [type(binary)]),
		http_websocket_client_session::initial_state(State0),
		http_websocket_client_session::read_message(Input, State0, State1, Message1),
		catch(http_websocket_client_session::read_message(Input, State1, _State2, _Message2), Error, true),
		close(Input),
		^^assertion(State1 == session_state(idle, close_received(status(1000)))),
		^^assertion(Message1 == message(close, status(1000))),
		^^assertion(Error = error(domain_error(http_websocket_session_state, session_state(idle, close_received(status(1000)))), _)).

	test(http_websocket_session_read_message_4_04, error(domain_error(http_websocket_session_masking, _))) :-
		http_websocket_frames::frame(final, text, [0'h], [], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_server_session::initial_state(State0),
		open_file_read_stateful_message('test_http_websocket_session.tmp', http_websocket_server_session, State0, _State, _Message).

	test(http_websocket_session_read_message_4_05, error(domain_error(http_websocket_session_masking, _))) :-
		http_websocket_frames::frame(final, text, [0'h], [masking_key([1, 2, 3, 4])], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_client_session::initial_state(State0),
		open_file_read_stateful_message('test_http_websocket_session.tmp', http_websocket_client_session, State0, _State, _Message).

	test(http_websocket_session_read_message_4_06, deterministic) :-
		http_websocket_client_session::message(close, status(1001), SentMessage),
		^^file_path('test_http_websocket_session_reply.tmp', ReplyFile),
		open(ReplyFile, write, ReplyOutput, [type(binary)]),
		http_websocket_client_session::initial_state(State0),
		http_websocket_client_session::write_message(ReplyOutput, State0, State1, SentMessage),
		close(ReplyOutput),
		http_websocket_frames::frame(final, close, [0x03, 0xE8], [], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, read, Input, [type(binary)]),
		http_websocket_client_session::read_message(Input, State1, State2, Message),
		close(Input),
		^^assertion(State1 == session_state(idle, close_sent(status(1001)))),
		^^assertion(State2 == session_state(idle, closed(status(1001), status(1000)))),
		^^assertion(Message == message(close, status(1000))).

	test(http_websocket_session_read_message_4_07, error(domain_error(http_websocket_session_extensions, _))) :-
		http_websocket_frames::frame(final, text, [0'h], [masking_key([1, 2, 3, 4]), reserved_bits([rsv1])], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_server_session::initial_state(State0),
		open_file_read_stateful_message('test_http_websocket_session.tmp', http_websocket_server_session, State0, _State, _Message).

	test(http_websocket_session_read_message_4_08, error(domain_error(http_websocket_session_extensions, _))) :-
		http_websocket_frames::frame(final, text, [0'h], [reserved_bits([rsv2])], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_client_session::initial_state(State0),
		open_file_read_stateful_message('test_http_websocket_session.tmp', http_websocket_client_session, State0, _State, _Message).

	test(http_websocket_session_write_message_2_01, deterministic) :-
		http_websocket_client_session::message(text, hello, Message),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_client_session::write_message(Output, Message),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_frames::opcode(Frame, text),
		http_websocket_frames::final(Frame, final),
		http_websocket_frames::payload(Frame, [0'h, 0'e, 0'l, 0'l, 0'o]),
		http_websocket_frames::property(Frame, masking_key(_)).

	test(http_websocket_session_write_message_2_02, deterministic) :-
		fixed_masking_key_http_websocket_client_session::message(text, hello, Message),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		fixed_masking_key_http_websocket_client_session::write_message(Output, Message),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_frames::opcode(Frame, text),
		http_websocket_frames::final(Frame, final),
		http_websocket_frames::payload(Frame, [0'h, 0'e, 0'l, 0'l, 0'o]),
		http_websocket_frames::property(Frame, masking_key([1, 2, 3, 4])).

	test(http_websocket_session_write_message_3_01, deterministic) :-
		http_websocket_server_session::message(text, hello, Message),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_server_session::write_message(Output, Message, [fragment_size(2)]),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', [Frame1, Frame2, Frame3]),
		http_websocket_frames::opcode(Frame1, text),
		http_websocket_frames::final(Frame1, more),
		http_websocket_frames::payload(Frame1, [0'h, 0'e]),
		\+ http_websocket_frames::property(Frame1, masking_key(_)),
		http_websocket_frames::opcode(Frame2, continuation),
		http_websocket_frames::final(Frame2, more),
		http_websocket_frames::payload(Frame2, [0'l, 0'l]),
		\+ http_websocket_frames::property(Frame2, masking_key(_)),
		http_websocket_frames::opcode(Frame3, continuation),
		http_websocket_frames::final(Frame3, final),
		http_websocket_frames::payload(Frame3, [0'o]),
		\+ http_websocket_frames::property(Frame3, masking_key(_)).

	test(http_websocket_session_write_message_3_02, deterministic) :-
		http_websocket_client_session::message(binary, [1, 2, 3, 4], Message),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_client_session::write_message(Output, Message, [fragment_size(2)]),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', [Frame1, Frame2]),
		http_websocket_frames::opcode(Frame1, binary),
		http_websocket_frames::final(Frame1, more),
		http_websocket_frames::payload(Frame1, [1, 2]),
		http_websocket_frames::property(Frame1, masking_key(_)),
		http_websocket_frames::opcode(Frame2, continuation),
		http_websocket_frames::final(Frame2, final),
		http_websocket_frames::payload(Frame2, [3, 4]),
		http_websocket_frames::property(Frame2, masking_key(_)).

	test(http_websocket_session_write_message_3_03, deterministic) :-
		http_websocket_client_session::message(ping, [0'!], Message),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_client_session::write_message(Output, Message, [fragment_size(1)]),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_frames::opcode(Frame, ping),
		http_websocket_frames::final(Frame, final),
		http_websocket_frames::payload(Frame, [0'!]),
		http_websocket_frames::property(Frame, masking_key(_)).

	test(http_websocket_session_write_message_3_04, deterministic) :-
		http_websocket_server_session::message(text, '', Message),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_server_session::write_message(Output, Message, [fragment_size(2)]),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_frames::opcode(Frame, text),
		http_websocket_frames::final(Frame, final),
		http_websocket_frames::payload(Frame, []),
		\+ http_websocket_frames::property(Frame, masking_key(_)).

	test(http_websocket_session_write_message_3_05, deterministic) :-
		http_websocket_client_session::message(binary, [], Message),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_client_session::write_message(Output, Message, [fragment_size(2)]),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', [Frame]),
		http_websocket_frames::opcode(Frame, binary),
		http_websocket_frames::final(Frame, final),
		http_websocket_frames::payload(Frame, []),
		http_websocket_frames::property(Frame, masking_key(_)).

	test(http_websocket_session_write_message_4_01, deterministic) :-
		http_websocket_client_session::message(close, status(1000, bye), Message),
		http_websocket_client_session::initial_state(State0),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_client_session::write_message(Output, State0, State, Message),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', [Frame]),
		^^assertion(State == session_state(idle, close_sent(status(1000, bye)))),
		http_websocket_frames::opcode(Frame, close),
		http_websocket_frames::final(Frame, final),
		http_websocket_frames::payload(Frame, [0x03, 0xE8, 0'b, 0'y, 0'e]),
		http_websocket_frames::property(Frame, masking_key(_)).

	test(http_websocket_session_write_message_4_02, deterministic) :-
		http_websocket_client_session::message(text, hello, Message),
		State0 = session_state(idle, close_received(status(1000))),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		catch(http_websocket_client_session::write_message(Output, State0, _State, Message), Error, true),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', Frames),
		^^assertion(subsumes_term(error(domain_error(http_websocket_session_state, session_state(idle, close_received(status(1000)))), _), Error)),
		^^assertion(Frames == []).

	test(http_websocket_session_write_message_4_03, deterministic) :-
		http_websocket_client_session::message(text, hello, Message),
		State0 = session_state(idle, close_sent(status(1000))),
		^^file_path('test_http_websocket_session.tmp', File),
		open(File, write, Output, [type(binary)]),
		catch(http_websocket_client_session::write_message(Output, State0, _State, Message), Error, true),
		close(Output),
		read_frames_file('test_http_websocket_session.tmp', Frames),
		^^assertion(subsumes_term(error(domain_error(http_websocket_session_state, session_state(idle, close_sent(status(1000)))), _), Error)),
		^^assertion(Frames == []).

	test(http_websocket_session_read_message_5_01, deterministic) :-
		http_websocket_frames::frame(final, close, [0x03, 0xE8, 0'b, 0'y, 0'e], [masking_key([1, 2, 3, 4])], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		^^file_path('test_http_websocket_session.tmp', File),
		^^file_path('test_http_websocket_session_reply.tmp', ReplyFile),
		open(File, read, Input, [type(binary)]),
		open(ReplyFile, write, Output, [type(binary)]),
		http_websocket_server_session::initial_state(State0),
		http_websocket_server_session::read_message(Input, Output, State0, State, Message),
		close(Input),
		close(Output),
		read_frames_file('test_http_websocket_session_reply.tmp', [ReplyFrame]),
		^^assertion(State == session_state(idle, closed(status(1000, bye), status(1000, bye)))),
		^^assertion(Message == message(close, status(1000, bye))),
		http_websocket_frames::opcode(ReplyFrame, close),
		http_websocket_frames::final(ReplyFrame, final),
		http_websocket_frames::payload(ReplyFrame, [0x03, 0xE8, 0'b, 0'y, 0'e]),
		\+ http_websocket_frames::property(ReplyFrame, masking_key(_)).

	test(http_websocket_session_read_message_5_02, deterministic) :-
		http_websocket_frames::frame(more, text, [0'h, 0'e], [masking_key([1, 2, 3, 4])], Frame1),
		http_websocket_frames::frame(final, close, [0x03, 0xE8], [masking_key([5, 6, 7, 8])], Frame2),
		http_websocket_frames::frame(final, continuation, [0'l, 0'l, 0'o], [masking_key([9, 10, 11, 12])], Frame3),
		write_frames_file('test_http_websocket_session.tmp', [Frame1, Frame2, Frame3]),
		^^file_path('test_http_websocket_session.tmp', File),
		^^file_path('test_http_websocket_session_reply.tmp', ReplyFile),
		open(File, read, Input, [type(binary)]),
		open(ReplyFile, write, Output, [type(binary)]),
		http_websocket_server_session::initial_state(State0),
		http_websocket_server_session::read_message(Input, Output, State0, State, Message),
		close(Input),
		close(Output),
		read_frames_file('test_http_websocket_session_reply.tmp', [ReplyFrame]),
		^^assertion(State == session_state(idle, closed(status(1000), status(1000)))),
		^^assertion(Message == message(close, status(1000))),
		http_websocket_frames::opcode(ReplyFrame, close),
		http_websocket_frames::final(ReplyFrame, final),
		http_websocket_frames::payload(ReplyFrame, [0x03, 0xE8]),
		\+ http_websocket_frames::property(ReplyFrame, masking_key(_)).

	test(http_websocket_session_read_message_6_01, deterministic) :-
		http_websocket_frames::frame(more, text, [0'h, 0'e], [masking_key([1, 2, 3, 4])], Frame1),
		http_websocket_frames::frame(final, ping, [0'!], [masking_key([5, 6, 7, 8])], Frame2),
		http_websocket_frames::frame(final, continuation, [0'l, 0'l, 0'o], [masking_key([9, 10, 11, 12])], Frame3),
		write_frames_file('test_http_websocket_session.tmp', [Frame1, Frame2, Frame3]),
		^^file_path('test_http_websocket_session.tmp', File),
		^^file_path('test_http_websocket_session_reply.tmp', ReplyFile),
		open(File, read, Input, [type(binary)]),
		open(ReplyFile, write, Output, [type(binary)]),
		http_websocket_server_session::initial_state(State0),
		http_websocket_server_session::read_message(Input, Output, State0, State1, Message1, [auto_pong(on)]),
		http_websocket_server_session::read_message(Input, Output, State1, State2, Message2, [auto_pong(on)]),
		close(Input),
		close(Output),
		read_frames_file('test_http_websocket_session_reply.tmp', [ReplyFrame]),
		^^assertion(State1 == session_state(fragment(text, [[0'h, 0'e]]))),
		^^assertion(State2 == session_state(idle)),
		^^assertion(Message1 == message(ping, [0'!])),
		^^assertion(Message2 == message(text, hello)),
		http_websocket_frames::opcode(ReplyFrame, pong),
		http_websocket_frames::final(ReplyFrame, final),
		http_websocket_frames::payload(ReplyFrame, [0'!]),
		\+ http_websocket_frames::property(ReplyFrame, masking_key(_)).

	test(http_websocket_session_read_message_6_02, error(domain_error(http_websocket_payload_length_limit, 1))) :-
		http_websocket_frames::frame(final, text, [0'h], [masking_key([1, 2, 3, 4])], Frame),
		write_frames_file('test_http_websocket_session.tmp', [Frame]),
		^^file_path('test_http_websocket_session.tmp', File),
		^^file_path('test_http_websocket_session_reply.tmp', ReplyFile),
		open(File, read, Input, [type(binary)]),
		open(ReplyFile, write, Output, [type(binary)]),
		http_websocket_server_session::initial_state(State0),
		catch(http_websocket_server_session::read_message(Input, Output, State0, _State, _Message, [max_payload_length(0)]), Error, true),
		close(Input),
		close(Output),
		throw(Error).

	test(http_websocket_session_message_length_across_control_at_limit, deterministic(Message == message(text, hi))) :-
		read_message_after_ping(2, Message).

	test(http_websocket_session_message_length_across_control_above_limit, error(domain_error(http_websocket_message_length_limit, 2))) :-
		read_message_after_ping(1, _).

	test(http_websocket_session_lower_limit_on_pending_state, error(domain_error(http_websocket_message_length_limit, 3))) :-
		% The tighter limit rejects the pending data before a stream read.
		State = session_state(fragment(binary, [[3], [1, 2]])),
		http_websocket_server_session::read_message(unused_input, unused_output, State, _, _, [max_message_length(2)]).

	test(http_websocket_session_read_rejects_write_option, error(domain_error(http_websocket_session_read_option, fragment_size(2)))) :-
		http_websocket_server_session::initial_state(State),
		http_websocket_server_session::read_message(unused_input, unused_output, State, _, _, [fragment_size(2)]).

	test(http_websocket_session_write_rejects_read_option, error(domain_error(http_websocket_session_write_option, auto_pong(on)))) :-
		http_websocket_server_session::write_message(unused_output, message(text, hello), [auto_pong(on)]).

	test(http_websocket_session_option_sets, deterministic) :-
		Session = http_websocket_session(server, atom),
		Session::default_options(read, Read),
		Session::default_options(write, Write),
		^^assertion(Read == [auto_pong(off), max_payload_length(none), max_message_length(none)]),
		^^assertion(Write == [fragment_size(none)]),
		Session::option(read, auto_pong(AutoPong), Read),
		^^assertion(AutoPong == off).

	test(http_websocket_session_valid_option, deterministic) :-
		Session = http_websocket_session(server, atom),
		Session::valid_option(read, auto_pong(on)),
		Session::valid_option(read, max_payload_length(2)),
		Session::valid_option(read, max_message_length(3)),
		Session::valid_option(write, fragment_size(2)).

	test(http_websocket_session_public_write_checks_message, error(domain_error(http_websocket_message, prepared(message(binary, [256]), [256], 1)))) :-
		http_websocket_server_session::write_message(unused_output, prepared(message(binary, [256]), [256], 1)).

	test(http_websocket_session_apply_read_rejects_invalid_auto_pong, error(domain_error(http_websocket_session_read_option, auto_pong(invalid)))) :-
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), invalid, idle, end_of_file, _).

	test(http_websocket_session_apply_read_rejects_variable_auto_pong, error(domain_error(http_websocket_session_read_option, auto_pong(_)))) :-
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), _, idle, message(ping, [256]), _).

	test(http_websocket_session_apply_read_rejects_invalid_text_when_auto_pong_off, error(domain_error(http_websocket_message_text, 42))) :-
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), off, idle, message(text, 42), _).

	test(http_websocket_session_apply_read_rejects_nonground_message, error(instantiation_error)) :-
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), off, idle, message(binary, [_]), _).

	test(http_websocket_session_apply_read_rejects_variable_close_type, error(instantiation_error)) :-
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), off, idle, message(_, status(1000)), _).

	test(http_websocket_session_apply_read_rejects_variable_ping_type, error(instantiation_error)) :-
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), on, idle, message(_, [65]), _).

	test(http_websocket_session_apply_read_rejects_invalid_close_reply, error(domain_error(http_websocket_close_code, 1005))) :-
		State = session_state(idle, close_sent(status(1000))),
		http_websocket_session(server, atom) << apply_session_read(unused_output, State, off, idle, message(close, status(1005)), _).

	test(http_websocket_session_apply_read_normalizes_close_reply, deterministic(State == session_state(idle, closed(status(1000), status(1001))))) :-
		Pending = fragment(text, [[65]]),
		State0 = session_state(Pending, close_sent(status(1000))),
		http_websocket_session(server, atom) << apply_session_read(unused_output, State0, off, Pending, message(close, status(1001, '')), State).

	test(http_websocket_session_apply_read_echoes_close_payload, deterministic, [cleanup(catch(close(Output), _, true))]) :-
		Pending = fragment(text, [[65]]),
		Payload = status(1000, [b, y, e]),
		^^file_path('test_http_websocket_session_reply.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_session(server, chars) << apply_session_read(Output, session_state(Pending), off, Pending, message(close, Payload), State),
		read_frames_file('test_http_websocket_session_reply.tmp', Frames),
		^^assertion(Frames == [frame(final, close, [0x03, 0xE8, 0'b, 0'y, 0'e], [])]),
		^^assertion(State == session_state(idle, closed(Payload, Payload))).

	test(http_websocket_session_apply_read_replies_with_recorded_close_payload, deterministic, [cleanup(catch(close(Output), _, true))]) :-
		RecordedPayload = status(1001, [o, k]),
		IncomingPayload = status(1001, [b, y, e]),
		State0 = session_state(idle, close_received(RecordedPayload)),
		^^file_path('test_http_websocket_session_reply.tmp', File),
		open(File, write, Output, [type(binary)]),
		http_websocket_session(server, chars) << apply_session_read(Output, State0, off, idle, message(close, IncomingPayload), State),
		read_frames_file('test_http_websocket_session_reply.tmp', Frames),
		^^assertion(Frames == [frame(final, close, [0x03, 0xE9, 0'o, 0'k], [])]),
		^^assertion(State == session_state(idle, closed(RecordedPayload, RecordedPayload))).

	test(http_websocket_session_apply_read_accepts_end_of_file, deterministic(State == session_state(idle))) :-
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), off, idle, end_of_file, State).

	test(http_websocket_session_apply_read_rejects_non_byte_ping, error(domain_error(http_websocket_payload, [256]))) :-
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), on, idle, message(ping, [256]), _).

	test(http_websocket_session_apply_read_rejects_oversized_ping, error(domain_error(http_websocket_frame, frame(final, pong, _, _)))) :-
		length(Slots, 126),
		findall(0, member(_, Slots), Bytes),
		http_websocket_session(server, atom) << apply_session_read(unused_output, session_state(idle), on, idle, message(ping, Bytes), _).

	test(http_websocket_session_data_payload_limit_closes_with_1009, deterministic, [cleanup(catch(close(Output), _, true))]) :-
		^^file_path('test_http_websocket_session_reply.tmp', File),
		open(File, write, Output, [type(binary)]),
		Error = error(domain_error(http_websocket_data_payload_length_limit, 3), context),
		http_websocket_session(server, atom) << best_effort_protocol_error_close(Output, session_state(idle), Error),
		read_frames_file('test_http_websocket_session_reply.tmp', Frames),
		^^assertion(Frames == [frame(final, close, [0x03, 0xF1], [])]).

	% auxiliary predicates

	read_message_after_ping(Limit, Message) :-
		Key = [masking_key([1, 2, 3, 4])],
		write_frames_file('test_http_websocket_session.tmp', [
			frame(more, text, [0'h], Key),
			frame(more, continuation, [], Key),
			frame(final, ping, [1, 2, 3], Key),
			frame(final, continuation, [0'i], Key)
		]),
		^^file_path('test_http_websocket_session.tmp', File),
		^^file_path('test_http_websocket_session_reply.tmp', ReplyFile),
		open(File, read, Input, [type(binary)]),
		open(ReplyFile, write, Output, [type(binary)]),
		Options = [max_payload_length(3), max_message_length(Limit)],
		http_websocket_server_session::initial_state(State0),
		catch(
			(	http_websocket_server_session::read_message(Input, Output, State0, State1, message(ping, [1, 2, 3]), Options),
				^^assertion(State1 == session_state(fragment(text, [[0'h]]))),
				http_websocket_server_session::read_message(Input, Output, State1, _State, Message, Options)
			),
			Error,
			true
		),
		close(Input),
		close(Output),
		(	var(Error) ->
			true
		;	throw(Error)
		).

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

	read_frames_file(Path, Frames) :-
		^^file_path(Path, File),
		open(File, read, Input, [type(binary)]),
		( 	catch(
				read_frames(Input, Frames),
				Error,
				(	catch(close(Input), _, true),
					throw(Error)
				)
			) ->
			close(Input)
		; 	catch(close(Input), _, true),
			fail
		).

	read_frames(Input, Frames) :-
		http_websocket_frames::read_frame(Input, Frame),
		(	Frame == end_of_file ->
			Frames = []
		;	Frames = [Frame| Rest],
			read_frames(Input, Rest)
		).

	open_file_read_stateful_message(Path, Session, State0, State, Message) :-
		^^file_path(Path, File),
		open(File, read, Input, [type(binary)]),
		( 	catch(
				Session::read_message(Input, State0, State, Message),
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
