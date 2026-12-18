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
		version is 0:1:0,
		author is 'Paulo Moura',
		date is 2026-12-18,
		comment is 'Unit tests for the "tutor" tool.'
	]).

	:- uses(user, [
		atomic_list_concat/3
	]).

	test(tutor_file_prefix, true(Assertion), [cleanup((^^clean_text_output, ^^clean_file('tutor_log.txt')))]) :-
		^^file_path('tutor_log.txt', File),
		^^create_text_file(File, ''),
		^^set_text_output(tutor_output, ''),
		logtalk::print_message(warning(tutor_test(File)), lgtunit, tests_run_differ_from_tests_total(1, 2)),
		atomic_list_concat([
			'FILE number of tests run is 1 but the number of defined tests is 2',
			'FILE A number of tests run different from the total number of defined tests',
			'FILE usually implies bugs in the implementation of basic Prolog control',
			'FILE constructs by the used backend system.',
			'FILE ', ''
		], '\n', Expected),
		^^text_file_assertion(File, Expected, Assertion).

	:- multifile(logtalk::message_prefix_stream/4).
	:- dynamic(logtalk::message_prefix_stream/4).
	logtalk::message_prefix_stream(warning(tutor_test(_)), lgtunit, 'CONSOLE ', tutor_output).

	:- multifile(logtalk::message_prefix_file/6).
	:- dynamic(logtalk::message_prefix_file/6).
	logtalk::message_prefix_file(warning(tutor_test(File)), lgtunit, 'FILE ', File, append, []).

:- end_object.
