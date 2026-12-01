%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2025 Paulo Moura <pmoura@logtalk.org>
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
		version is 2:2:0,
		author is 'Paulo Moura',
		date is 2026-12-01,
		comment is 'Unit tests for the "process" library.'
	]).

	:- uses(process, [
		create/3, wait/2, wait/3, kill/1, kill/2, quote/3
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	:- uses(list, [
		member/2
	]).

	cover(process).

	:- if(os::operating_system_type(windows)).

		% Windows tests

		test(process_create_3_01, true(ground(Pid)), [cleanup(catch(kill(Pid), _, true))]) :-
			create('cmd.exe', ['/c', 'echo', 'hello'], [process(Pid)]).

		test(process_create_3_02, true, [cleanup(catch(close(Out), _, true))]) :-
			create('cmd.exe', ['/c', 'echo', 'hello'], [stdout(Out)]).

		test(process_create_3_03, true, [cleanup(catch(close(Out), _, true))]) :-
			create('cmd.exe', ['/c', 'echo', 'hello'], [stdout(Out), type(text)]).

		test(process_create_3_04, true, [cleanup(catch(close(Out), _, true))]) :-
			create('cmd.exe', ['/c', 'echo', '42'], [stdout(Out), type(binary)]).

		test(process_wait_2_01, true((Status == exit(0) ; Status == 0))) :-
			create('cmd.exe', ['/c', 'echo', 'hello'], [process(Pid)]),
			wait(Pid, Status).

		test(process_wait_2_02, true((Status \== exit(0), Status \== 0))) :-
			create('cmd.exe', ['/c', 'dir', 'non_existant'], [process(Pid)]),
			wait(Pid, Status).

		test(process_kill_1_01, true) :-
			create('cmd.exe', ['/c', 'ping', '-n', '10', 'localhost'], [process(Pid)]),
			kill(Pid).

		test(process_kill_2_01, true) :-
			create('cmd.exe', ['/c', 'ping', '-n', '10', 'localhost'], [process(Pid)]),
			kill(Pid, sigkill).

		test(process_kill_2_02, true) :-
			create('cmd.exe', ['/c', 'ping', '-n', '10', 'localhost'], [process(Pid)]),
			kill(Pid, 9).

	:- else.

		% POSIX tests

		test(process_create_3_01, true(ground(Pid)), [cleanup(catch(kill(Pid), _, true))]) :-
			create('/bin/echo', ['hello'], [process(Pid)]).

		test(process_create_3_02, true, [cleanup(catch(close(Out), _, true))]) :-
			create('/bin/echo', ['hello'], [stdout(Out)]).

		test(process_create_3_03, true, [cleanup(catch(close(Out), _, true))]) :-
			create('/bin/echo', ['hello'], [stdout(Out), type(text)]).

		test(process_create_3_04, true, [cleanup(catch(close(Out), _, true))]) :-
			create('/bin/echo', ['42'], [stdout(Out), type(binary)]).

		test(process_wait_2_01, true((Status == exit(0) ; Status == 0))) :-
			create('/bin/echo', ['hello'], [process(Pid)]),
			wait(Pid, Status).

		test(process_wait_2_02, true((Status \== exit(0), Status \== 0))) :-
			create('/bin/ls', ['non_existant'], [process(Pid)]),
			wait(Pid, Status).

		test(process_kill_1_01, true) :-
			create('/bin/sleep', ['10'], [process(Pid)]),
			kill(Pid).

		test(process_kill_2_01, true) :-
			create('/bin/sleep', ['10'], [process(Pid)]),
			kill(Pid, sigkill).

		test(process_kill_2_02, true) :-
			create('/bin/sleep', ['10'], [process(Pid)]),
			kill(Pid, 9).

	:- endif.

	test(process_wait_3_exit_codes, all(check_exit_code(Code))) :-
		member(Code, [0, 1, 10, 20, 30]).

	test(process_wait_3_unknown_status, true) :-
		process << normalize_status(unrecognized(status), Status),
		assertion(Status == unknown(unrecognized(status))).

	test(process_wait_3_conflicting_status, false) :-
		process << normalize_status(exit(0), unknown(exit(0))).

	test(process_wait_3_killed, true, [condition(\+ os::operating_system_type(windows))]) :-
		create('/bin/sleep', ['10'], [process(Pid)]),
		kill(Pid, sigkill),
		wait(Pid, _, ExitStatus),
		assertion(ExitStatus == killed(9)).

	test(process_create_stdout_contents, true(Char == a)) :-
		(	os::operating_system_type(windows) ->
			create('cmd.exe', ['/c', 'echo', 'a'], [stdout(Out), process(Pid)])
		;	create('/bin/echo', ['a'], [stdout(Out), process(Pid)])
		),
		get_char(Out, Char),
		wait(Pid, _).

	test(process_quote_posix_literal, deterministic(Quoted == '\'a\'"\'"\'b;$()\'')) :-
		quote(posix, 'a\'b;$()', Quoted).

	test(process_quote_windows_literal, deterministic(Quoted == '\'a\'\'b;$()\'')) :-
		quote(windows, 'a\'b;$()', Quoted).

	test(process_quote_posix_single_quote, deterministic(Quoted == '\'a\'"\'"\' b\'')) :-
		quote(posix, 'a\' b', Quoted).

	test(process_quote_windows_single_quote, deterministic(Quoted == '\'a\'\' b\'')) :-
		quote(windows, 'a\' b', Quoted).

	test(process_quote_posix_atom_unquoted, deterministic(Quoted == '\'abc\'')) :-
		quote(posix, abc, Quoted).

	test(process_quote_windows_atom_unquoted, deterministic(Quoted == '\'abc\'')) :-
		quote(windows, abc, Quoted).

	test(process_quote_unbound_platform, error(instantiation_error)) :-
		quote(_, abc, _).

	test(process_quote_unbound_argument, error(instantiation_error)) :-
		quote(posix, _, _).

	test(process_quote_non_atom_platform, error(type_error(atom, 42))) :-
		quote(42, abc, _).

	test(process_quote_non_atom_argument, error(type_error(atom, 42))) :-
		quote(posix, 42, _).

	test(process_quote_null, error(domain_error(shell_argument, _))) :-
		atom_codes(Argument, [97,0,98]),
		quote(posix, Argument, _).

	test(process_quote_invalid_platform, error(domain_error(shell_platform, plan9))) :-
		quote(plan9, abc, _).

	% auxiliary predicates

		check_exit_code(Code) :-
			{atomic_concat('exit ', Code, Command)},
			(	os::operating_system_type(windows) ->
				create('cmd.exe', ['/d', '/c', Command], [process(Pid)])
			;	create('/bin/sh', ['-c', Command], [process(Pid)])
			),
			wait(Pid, _, ExitStatus),
			assertion(ExitStatus == exit(Code)).

:- end_object.
