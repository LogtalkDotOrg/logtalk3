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
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-22,
		comment is 'Unit tests for the secure_random object.'
	]).

	cover(secure_random).

	test(secure_random_bytes_zero, deterministic(Bytes == [])) :-
		secure_random::bytes(0, Bytes).

	test(secure_random_bytes_variable, error(instantiation_error)) :-
		secure_random::bytes(_, _).

	test(secure_random_bytes_non_integer, error(type_error(integer, ten))) :-
		secure_random::bytes(ten, _).

	test(secure_random_bytes_negative, error(domain_error(non_negative_integer, -1))) :-
		secure_random::bytes(-1, _).

	test(secure_random_source, deterministic) :-
		(	secure_random::available ->
			secure_random::source(Source),
			expected_source(Source)
		;	\+ secure_random::source(_),
			catch(secure_random::bytes(1, _), error(Error, _), true),
			^^assertion(Error == resource_error(secure_random))
		).

	test(secure_random_bytes_one, deterministic, [condition(secure_random::available)]) :-
		secure_random::bytes(1, [Byte]),
		type::valid(byte, Byte).

	test(secure_random_bytes_many, deterministic, [condition(secure_random::available)]) :-
		secure_random::bytes(1025, Bytes),
		type::valid(list(byte, 1025), Bytes).

	test(secure_random_bytes_fresh, deterministic, [condition(secure_random::available)]) :-
		secure_random::bytes(32, First),
		secure_random::bytes(32, Second),
		First \== Second.

	:- if(\+ os::operating_system_type(windows)).

		test(secure_random_short_read, deterministic) :-
			^^file_path('test_output_secure_random.bin', Path),
			open(Path, write, Output, [type(binary)]),
			put_byte(Output, 255),
			close(Output),
			open(Path, read, Input, [type(binary)]),
			(	secure_random << read_bytes(2, Input, _) -> Result = success ; Result = failure ),
			close(Input),
			^^assertion(Result == failure).

		cleanup :-
			^^clean_file('test_output_secure_random.bin').

	:- endif.

	expected_source(Source) :-
		(	os::operating_system_type(windows) ->
			current_logtalk_flag(prolog_dialect, Dialect),
			(	list::memberchk(Dialect, [swi, trealla]) ->
				Source == crypto_n_random_bytes
			;	Source == powershell
			)
		;	Source == dev_urandom
		).

:- end_object.
