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


:- object(tptp_vampire,
	implements(tptp_prover_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Vampire command-line adapter for TPTP problem solving.'
	]).

	:- uses(list, [
		append/2, memberchk/2
	]).

	name(vampire).

	default_executable(vampire).

	arguments(Options, Arguments) :-
		memberchk(time_limit(TimeLimit), Options),
		memberchk(memory_limit(MemoryLimit), Options),
		memberchk(proof(Proof), Options),
		memberchk(arguments(UserArguments), Options),
		time_limit_argument(TimeLimit, TimeArguments),
		positive_limit_argument('--memory_limit', MemoryLimit, MemoryArguments),
		proof_arguments(Proof, ProofArguments),
		append([['--input_syntax', tptp, '--output_mode', szs| ProofArguments], TimeArguments, MemoryArguments, UserArguments], Arguments).

	positive_limit_argument(_, 0, []) :-
		!.
	positive_limit_argument(Option, Limit, [Option, LimitAtom]) :-
		number_codes(Limit, Codes),
		atom_codes(LimitAtom, Codes).

	time_limit_argument(Limit, ['--time_limit', LimitAtom]) :-
		number_codes(Limit, Codes),
		atom_codes(LimitAtom, Codes).

	proof_arguments(true, ['--proof', tptp]).
	proof_arguments(false, ['--proof', off]).

	% Vampire exits with code 1 when it fails to find a proof or reaches a limit
	termination(exit(0), Status, Termination) :-
		!,
		(	resource_status(Status) ->
			Termination = resource_limit
		;	Termination = completed
		).
	termination(exit(1), Status, Termination) :-
		(	resource_status(Status) ->
			Termination = resource_limit
		;	unsuccessful_status(Status),
			Termination = completed
		),
		!.
	% some backends cannot report the exit code of the process but a
	% resource limit is also reported in the prover output
	termination(unknown(_), Status, Termination) :-
		!,
		(	resource_status(Status) ->
			Termination = resource_limit
		;	Termination = interrupted
		).
	termination(killed(_), _, interrupted) :-
		!.
	termination(Status, _, _) :-
		domain_error(tptp_process_status, Status).

	unsuccessful_status('GaveUp').
	unsuccessful_status('Incomplete').
	unsuccessful_status('Unknown').

	% Vampire does not print an SZS status line when it reaches a limit
	missing_status(Codes, ProcessStatus, Status) :-
		(	ProcessStatus = exit(1)
		;	ProcessStatus = unknown(_)
		),
		atom_codes(Output, Codes),
		(	sub_atom(Output, _, _, _, 'Termination reason: Time limit') ->
			Status = 'Timeout'
		;	sub_atom(Output, _, _, _, 'Termination reason: Memory limit') ->
			Status = 'MemoryOut'
		;	fail
		).

	resource_status('Timeout').
	resource_status('MemoryOut').
	resource_status('ResourceOut').

:- end_object.
