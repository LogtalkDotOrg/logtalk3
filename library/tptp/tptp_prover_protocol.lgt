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


:- protocol(tptp_prover_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Protocol for TPTP prover command-line adapters.'
	]).

	:- public(name/1).
	:- mode(name(-atom), one).
	:- info(name/1, [
		comment is 'Returns the public backend name.',
		argnames is ['Name']
	]).

	:- public(default_executable/1).
	:- mode(default_executable(-atom), one).
	:- info(default_executable/1, [
		comment is 'Returns the default executable name.',
		argnames is ['Executable']
	]).

	:- public(arguments/2).
	:- mode(arguments(+list(compound), -list(atom)), one_or_error).
	:- info(arguments/2, [
		comment is 'Translates merged public options into prover arguments, excluding the input path.',
		argnames is ['Options', 'Arguments'],
		exceptions is [
			'The adapter cannot translate an option combination' - domain_error(tptp_prover_option, 'Option')
		]
	]).

	:- public(missing_status/3).
	:- mode(missing_status(+list(code), +compound, -atom), zero_or_one).
	:- info(missing_status/3, [
		comment is 'Derives an SZS status from the prover output and process status when the output contains no SZS status line (e.g., a resource limit reached by a prover that does not report it). Fails if no status can be derived.',
		argnames is ['Codes', 'ProcessStatus', 'Status']
	]).

	:- public(termination/3).
	:- mode(termination(+compound, +atom, -atom), one_or_error).
	:- info(termination/3, [
		comment is 'Normalizes the process status and SZS status into a termination category. Prover exit codes other than zero are accepted when they are consistent with the SZS status (e.g., a prover exiting with a non-zero code after a resource limit or when reporting a satisfiable problem).',
		argnames is ['ProcessStatus', 'Status', 'Termination'],
		exceptions is [
			'``ProcessStatus`` or ``Status`` is not ground' - instantiation_error,
			'The process status is fatal or inconsistent with the SZS status' - domain_error(tptp_process_status, 'ProcessStatus')
		]
	]).

:- end_protocol.
