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


:- object(secure_random).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-22,
		comment is 'Cryptographically secure random bytes from the operating system or a trusted backend provider.',
		see_also is [random, fast_random, backend_random]
	]).

	:- public(bytes/2).
	:- mode(bytes(+non_negative_integer, -list(byte)), one_or_error).
	:- info(bytes/2, [
		comment is 'Returns exactly Count secure random bytes. A zero count returns the empty list without accessing a provider.',
		argnames is ['Count', 'Bytes'],
		exceptions is [
			'``Count`` is a variable' - instantiation_error,
			'``Count`` is neither a variable nor an integer' - type_error(integer, 'Count'),
			'``Count`` is a negative integer' - domain_error(non_negative_integer, 'Count'),
			'``Count`` is positive and the provider cannot supply the requested number of secure random bytes' - resource_error(secure_random)
		]
	]).

	:- public(available/0).
	:- mode(available, zero_or_one).
	:- info(available/0, [
		comment is 'Succeeds if a secure random byte can be obtained now.'
	]).

	:- public(source/1).
	:- mode(source(-atom), zero_or_one).
	:- info(source/1, [
		comment is 'Returns the provider that supplied a probe byte. Possible values are dev_urandom, crypto_n_random_bytes, and powershell. Fails if no provider is available.',
		argnames is ['Source']
	]).

	bytes(Count, Bytes) :-
		context(Context),
		type::check(non_negative_integer, Count, Context),
		(	Count =:= 0 ->
			Bytes = []
		;	generate(Count, Random, _) ->
			Bytes = Random
		;	resource_error(secure_random)
		).

	available :-
		source(_).

	source(Source) :-
		generate(1, _, Source).

	generate(Count, Bytes, Source) :-
		catch(provider(Count, Bytes, Source), _, fail).

	:- if(os::operating_system_type(windows)).

		% Select by dialect. Other backends may emulate this predicate
		% using an ordinary seedable pseudo-random number generator.
		:- if(current_logtalk_flag(prolog_dialect, swi)).

			provider(Count, Bytes, crypto_n_random_bytes) :-
				(	{current_predicate(crypto:crypto_n_random_bytes/2)} ->
					true
				;	{use_module(library(crypto), [])}
				),
				{crypto:crypto_n_random_bytes(Count, Bytes)}.

		:- elif(current_logtalk_flag(prolog_dialect, trealla)).

			provider(Count, Bytes, crypto_n_random_bytes) :-
				{crypto_n_random_bytes(Count, Bytes)}.

		:- elif(current_object(process)).

			provider(Count, Bytes, powershell) :-
				os::resolve_command_path('pwsh.exe', PowerShell),
				object_property(secure_random, file(_, Library)),
				atom_concat(Library, 'scripts/secure_random.ps1', Script),
				os::internal_os_path(Script, ScriptPath),
				process_path(PowerShell, Executable),
				process_path(ScriptPath, File),
				number_codes(Count, Codes),
				atom_codes(Argument, Codes),
				Arguments = ['-NoLogo', '-NoProfile', '-NonInteractive', '-File', File, Argument],
				process::create(Executable, Arguments, [stdout(Stream), process(PID)]),
				% Close the output pipe and reap the child even for malformed output.
				catch(read(Stream, Bytes), _, Bytes = []),
				catch(close(Stream), _, true),
				process::wait(PID, _, exit(0)),
				type::valid(list(byte, Count), Bytes).

			:- if(current_logtalk_flag(prolog_dialect, gnu)).

				% GNU Prolog passes both paths through a shell.
				process_path(Path, Quoted) :-
					\+ sub_atom(Path, _, _, _, '"'),
					\+ sub_atom(Path, _, _, _, '%'),
					\+ sub_atom(Path, _, _, _, '!'),
					atom_concat('"', Path, Prefix),
					atom_concat(Prefix, '"', Quoted).

			:- else.

				process_path(Path, Path).

			:- endif.

		:- else.

			provider(_, _, _) :-
				fail.

		:- endif.

	:- else.

		provider(Count, Bytes, dev_urandom) :-
			open('/dev/urandom', read, Stream, [type(binary)]),
			(	catch(read_bytes(Count, Stream, Bytes), _, fail) ->
				close(Stream)
			;	close(Stream),
				fail
			).

		read_bytes(0, _, []) :-
			!.
		read_bytes(Count, Stream, [Byte| Bytes]) :-
			get_byte(Stream, Byte),
			Byte >= 0,
			Next is Count - 1,
			read_bytes(Next, Stream, Bytes).

	:- endif.

:- end_object.
