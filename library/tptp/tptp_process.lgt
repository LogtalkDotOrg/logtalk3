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


:- object(tptp_process).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-04,
		comment is 'Isolated operating-system process transport for TPTP prover CLIs.'
	]).

	:- public(run/7).
	:- mode(run(+atom, +list(atom), +compound, -list(code), -list(code), -term, -compound), one_or_error).
	:- info(run/7, [
		comment is 'Runs a prover using an owned workspace and separate UTF-8 output files, returning after cleanup.',
		argnames is ['Executable', 'Arguments', 'Source', 'Codes', 'Diagnostics', 'RawStatus', 'NormalizedStatus'],
		exceptions is [
			'An input argument is not ground' - instantiation_error,
			'``Executable`` or an element of ``Arguments`` is not an atom' - type_error(atom, 'Argument'),
			'``Arguments`` is not a list of atoms' - type_error(list(atom), 'Arguments'),
			'A launcher argument contains a null character' - domain_error(shell_argument, 'Argument'),
			'``Source`` is neither ``file(Path)`` nor ``codes(Codes)``' - domain_error(tptp_process_source, 'Source'),
			'A launcher dependency does not exist' - existence_error(command, 'Command'),
			'A source, capture file, or owned directory is missing' - existence_error(source_sink, 'Path'),
			'A source, capture file, or owned directory cannot be accessed or removed' - permission_error('Action', source_sink, 'Path'),
			'A character sequence is not valid UTF-8' - representation_error(utf_8),
			'A launcher operation fails' - tptp_transport('Stage', 'Status', 'Details')
		]
	]).

	:- uses(type, [
		check/3
	]).

	:- uses(list, [
		member/2, append/3
	]).

	:- uses(os, [
		absolute_file_name/2, delete_directory/1, delete_file/1, directory_exists/1,
		file_exists/1, operating_system_type/1, resolve_command_path/2,
		temporary_directory/1, working_directory/1
	]).

	:- uses(process, [
		create/3, kill/1, wait/2, wait/3, quote/3
	]).

	:- uses(reader, [
		stream_to_bytes/2, stream_to_codes/2, file_to_bytes/2
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	:- uses(utf_8, [
		bytes_to_codes/2, codes_to_bytes/2
	]).

	run(Executable, Arguments, Source, Codes, Diagnostics, RawStatus, NormalizedStatus) :-
		context(Context),
		check(ground, Executable-Arguments-Source, Context),
		check(atom, Executable, Context),
		check(list(atom), Arguments, Context),
		quote(posix, Executable, _),
		forall(member(Argument, Arguments), quote(posix, Argument, _)),
		check_source(Source),
		platform(Platform),
		create_workspace(Platform, Directory, Context),
		catch(
			(	run_in_workspace(
					Platform, Directory, Executable, Arguments, Source,
					Codes, Diagnostics, RawStatus, NormalizedStatus,
					Context
				) ->
				remove_workspace(Directory)
			;	remove_workspace(Directory),
				transport_error(execution, unknown, [], Context)
			),
			Error,
			(	catch(remove_workspace(Directory), _, true),
				throw(Error)
			)
		).

	check_source(file(Path)) :-
		!,
		context(Context),
		check(atom, Path, Context),
		quote(posix, Path, _).
	check_source(codes(Codes)) :-
		!,
		context(Context),
		check(codes, Codes, Context).
	check_source(Source) :-
		domain_error(tptp_process_source, Source).

	platform(Platform) :-
		(	operating_system_type(windows) ->
			Platform = windows
		;	Platform = posix
		).

	create_workspace(Platform, Directory, Context) :-
		temporary_directory(Temporary),
		absolute_file_name(Temporary, Base),
		allocation_command(Platform, Base, Shell, Arguments),
		control_process(Shell, Arguments, Bytes, Errors, _, Status, Context),
		(	Status == exit(0),
			Errors == [] ->
			utf8_codes(Bytes, Codes),
			path_line(Codes, PathCodes),
			atom_codes(Directory, PathCodes),
			(	Directory \== '', directory_exists(Directory) ->
				true
			;	transport_error(allocation, Status, Codes, Context)
			)
		;	transport_error(allocation, Status, Bytes-Errors, Context)
		).

	allocation_command(posix, Base, '/bin/sh', Arguments) :-
		resolve_command(mktemp, Mktemp),
		script_path('scripts/tptp_process.sh', Script),
		Arguments = [Script, allocate, Mktemp, Base].
	allocation_command(windows, Base, Shell, Arguments) :-
		powershell_command(allocate, [Base], Shell, Arguments).

	run_in_workspace(
		Platform, Directory, Executable, Arguments, Source,
		Codes, Diagnostics, RawStatus, NormalizedStatus,
		Context
	) :-
		input_path(Source, Directory, InputPath),
		atom_concat(Directory, '/stdout.txt', OutputPath),
		atom_concat(Directory, '/stderr.txt', ErrorPath),
		append(Arguments, [InputPath], ProverArguments),
		execution_command(
			Platform, Executable, ProverArguments, OutputPath, ErrorPath,
			Shell, ShellArguments
		),
		control_process(
			Shell, ShellArguments, LauncherOutput, LauncherError,
			RawStatus, NormalizedStatus,
			Context
		),
		(	LauncherOutput == [],
			LauncherError == [] ->
			read_utf8(OutputPath, Codes),
			read_utf8(ErrorPath, Diagnostics)
		;	transport_error(
				launcher, NormalizedStatus, LauncherOutput-LauncherError, Context
			)
		).

	input_path(file(Path), _, Absolute) :-
		absolute_file_name(Path, Absolute).
	input_path(codes(Codes), Directory, Path) :-
		atom_concat(Directory, '/problem.p', Path),
		(	codes_to_bytes(Codes, Bytes) ->
			true
		;	representation_error(utf_8)
		),
		open(Path, write, Stream, [type(binary)]),
		catch(
			(	write_bytes(Bytes, Stream),
				close(Stream)
			),
			Error,
			(	catch(close(Stream), _, true),
				throw(Error)
			)
		).

	execution_command(
		posix, Executable, Arguments, Output, Error, '/bin/sh', ShellArguments
	) :-
		script_path('scripts/tptp_process.sh', Script),
		ShellArguments = [Script, run, Output, Error, Executable| Arguments].
	execution_command(
		windows, Executable, Arguments, Output, Error, Shell, ShellArguments
	) :-
		working_directory(Working),
		Parameters = [Output, Error, Working, Executable| Arguments],
		powershell_command(run, Parameters, Shell, ShellArguments).

	powershell_command(Operation, Parameters, Shell, Arguments) :-
		resolve_command(pwsh, Shell),
		script_path('scripts/tptp_process.ps1', Script),
		Arguments = [
			'-NoProfile', '-NonInteractive', '-ExecutionPolicy', 'Bypass',
			'-File', Script, Operation| Parameters
		].

	control_process(
		Shell, Arguments, OutputBytes, ErrorBytes, RawStatus, Status, Context
	) :-
		process_arguments(Shell, Arguments, ProcessShell, ProcessArguments),
		(	create(
				ProcessShell, ProcessArguments,
				[process(Pid), stdin(Input), stdout(Output), stderr(Error), type(binary)]
			) ->
			true
		;	transport_error(spawn, unknown, [], Context)
		),
		catch(
			(	close(Input),
				control_bytes(Output, OutputBytes),
				close(Output),
				control_bytes(Error, ErrorBytes),
				close(Error)
			),
			Exception,
			(	catch(close(Input), _, true),
				catch(close(Output), _, true),
				catch(close(Error), _, true),
				catch(terminate_owned_process(Pid), _, true),
				catch(wait(Pid, _), _, true),
				throw(Exception)
			)
		),
		wait(Pid, RawStatus, Status).

	terminate_owned_process(Pid) :-
		(	operating_system_type(windows) ->
			resolve_command(taskkill, Taskkill),
			number_codes(Pid, PidCodes),
			atom_codes(PidAtom, PidCodes),
			process_arguments(
				Taskkill, ['/F', '/T', '/PID', PidAtom],
				ProcessTaskkill, Arguments
			),
			create(
				ProcessTaskkill, Arguments,
				[process(Killer), stdin(Input), stdout(Output), stderr(Error)]
			),
			catch(
				(	close(Input),
					control_bytes(Output, _),
					close(Output),
					control_bytes(Error, _),
					close(Error)
				),
				Exception,
				(	catch(close(Input), _, true),
					catch(close(Output), _, true),
					catch(close(Error), _, true),
					catch(ignore(kill(Killer)), _, true),
					catch(wait(Killer, _), _, true),
					throw(Exception)
				)
			),
			wait(Killer, _)
		;	ignore(kill(Pid))
		).

	control_bytes(Stream, Bytes) :-
		(	stream_property(Stream, type(binary)) ->
			stream_to_bytes(Stream, Bytes)
		;	stream_to_codes(Stream, Codes),
			(	codes_to_bytes(Codes, Bytes) ->
				true
			;	representation_error(utf_8)
			)
		).

	:- if(current_logtalk_flag(prolog_dialect, gnu)).
		process_arguments(Shell, Arguments, QuotedShell, QuotedArguments) :-
			platform(Platform),
			(	Platform == posix ->
				quote(posix, Shell, QuotedShell),
				posix_arguments(Arguments, QuotedArguments)
			;	atom_concat('"', Shell, Prefix),
				atom_concat(Prefix, '"', QuotedShell),
				QuotedArguments = Arguments
			).

		posix_arguments([], []).
		posix_arguments([Argument| Arguments], [Quoted| QuotedArguments]) :-
			quote(posix, Argument, Quoted),
			posix_arguments(Arguments, QuotedArguments).
	:- else.
		process_arguments(Shell, Arguments, Shell, Arguments).
	:- endif.

	script_path(Name, Path) :-
		object_property(tptp_process, file(_, Directory)),
		atom_concat(Directory, Name, Path).

	resolve_command(Command, Path) :-
		(	resolve_command_path(Command, Path) ->
			true
		;	existence_error(command, Command)
		).

	read_utf8(Path, Codes) :-
		file_to_bytes(Path, Bytes),
		utf8_codes(Bytes, Codes).

	utf8_codes(Bytes, Codes) :-
		(	bytes_to_codes(Bytes, Codes) ->
			true
		;	representation_error(utf_8)
		).

	path_line(Codes, Path) :-
		(	append(Path, [13,10], Codes) ->
			true
		;	append(Path, [10], Codes) ->
			true
		;	Path = Codes
		).

	write_bytes([], _).
	write_bytes([Byte| Bytes], Stream) :-
		put_byte(Stream, Byte),
		write_bytes(Bytes, Stream).

	remove_workspace(Directory) :-
		remove_capture_files(['problem.p', 'stdout.txt', 'stderr.txt'], Directory),
		delete_directory(Directory).

	remove_capture_files([], _).
	remove_capture_files([Name| Names], Directory) :-
		atomic_list_concat([Directory, '/', Name], Path),
		(	file_exists(Path) ->
			delete_file(Path)
		;	true
		),
		remove_capture_files(Names, Directory).

	transport_error(Stage, Status, Details, Context) :-
		throw(error(tptp_transport(Stage, Status, Details), Context)).

:- end_object.
