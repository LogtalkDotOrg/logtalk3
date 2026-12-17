:- encoding('UTF-8').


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


:- object(tests_unicode,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-17,
		comment is 'Tests for the "json_rpc" library requiring full Unicode support.'
	]).

	cover(json_rpc).

	cleanup :-
		^^clean_file('test_json_rpc_framed_unicode.tmp').

	test(json_rpc_write_read_framed_message_unicode, true(Method == '😀')) :-
		json_rpc::notification('😀', [], Notification),
		^^file_path('test_json_rpc_framed_unicode.tmp', File),
		open_utf8_file(File, write, Output),
		json_rpc::write_framed_message(Output, Notification),
		close(Output),
		open_utf8_file(File, read, Input),
		json_rpc::read_framed_message(Input, ReadMsg),
		close(Input),
		json_rpc::method(ReadMsg, Method).

	:- if(current_logtalk_flag(prolog_dialect, sicstus)).
		open_utf8_file(File, Mode, Stream) :-
			open(File, Mode, Stream, [encoding('UTF-8')]).
	:- else.
		open_utf8_file(File, Mode, Stream) :-
			open(File, Mode, Stream).
	:- endif.

:- end_object.
