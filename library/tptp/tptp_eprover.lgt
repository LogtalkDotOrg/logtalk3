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


:- object(tptp_eprover,
	implements(tptp_prover_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-04,
		comment is 'E prover command-line adapter for TPTP problem solving.'
	]).

	:- uses(list, [
		append/2, memberchk/2
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	name(eprover).

	default_executable(eprover).

	arguments(Options, Arguments) :-
		memberchk(time_limit(TimeLimit), Options),
		memberchk(memory_limit(MemoryLimit), Options),
		memberchk(proof(Proof), Options),
		memberchk(arguments(UserArguments), Options),
		positive_limit_argument('--cpu-limit', TimeLimit, TimeArguments),
		positive_limit_argument('--memory-limit', MemoryLimit, MemoryArguments),
		proof_arguments(Proof, ProofArguments),
		append([['--tstp-format', '--auto-schedule', '--silent'| ProofArguments], TimeArguments, MemoryArguments, UserArguments], Arguments).

	positive_limit_argument(_, 0, []) :-
		!.
	positive_limit_argument(Option, Limit, [Argument]) :-
		atomic_list_concat([Option, '=', Limit], Argument).

	proof_arguments(true, ['--proof-object=1']).
	proof_arguments(false, ['--proof-object=0']).

	termination(exit(0), Status, Termination) :-
		!,
		(	resource_status(Status) ->
			Termination = resource_limit
		;	Termination = completed
		).
	termination(exit(9), Status, resource_limit) :-
		(	resource_status(Status)
		;	Status == 'GaveUp'
		),
		!.
	termination(unknown(_), _, interrupted) :-
		!.
	termination(killed(_), _, interrupted) :-
		!.
	termination(Status, _, _) :-
		domain_error(tptp_process_status, Status).

	resource_status('Timeout').
	resource_status('MemoryOut').
	resource_status('ResourceOut').

:- end_object.
