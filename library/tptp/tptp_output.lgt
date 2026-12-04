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


:- object(tptp_output).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-04,
		comment is 'Decodes TPTP prover stdout, stderr, SZS status, and TSTP proof data.'
	]).

	:- public(decode/8).
	:- mode(decode(+object, +list(code), +term, +compound, +list(code), +list(compound), +boolean, -compound), one_or_error).
	:- info(decode/8, [
		comment is 'Decodes a prover run into a collected ``tptp_result(Status, Problem, Proof, Properties)`` term.',
		argnames is ['Backend', 'Codes', 'RawStatus', 'NormalizedStatus', 'Diagnostics', 'SourceMap', 'ProofRequested', 'Result'],
		exceptions is [
			'An input argument is not ground' - instantiation_error,
			'``Codes`` or ``Diagnostics`` is not a list of character codes' - type_error(codes, 'Codes'),
			'``SourceMap`` is not a list' - type_error(list, 'SourceMap'),
			'``ProofRequested`` is not a boolean' - domain_error(tptp_output, proof-'ProofRequested'),
			'No SZS status line is present' - domain_error(tptp_output, status-missing),
			'The process status is fatal or inconsistent' - domain_error(tptp_process_status, 'Status'),
			'Requested proof output is not valid TPTP/TSTP syntax' - syntax_error(tptp('Line', 'Column', 'Message'))
		]
	]).

	:- uses(type, [
		check/3
	]).

	decode(
		Backend, Codes, RawStatus, NormalizedStatus,
		Diagnostics, SourceMap, ProofRequested, Result
	) :-
		context(Context),
		check(ground, Backend-RawStatus-NormalizedStatus-SourceMap-ProofRequested, Context),
		check(codes, Codes, Context),
		check(codes, Diagnostics, Context),
		check(list, SourceMap, Context),
		(	ProofRequested == true ->
			true
		;	ProofRequested == false ->
			true
		;	domain_error(tptp_output, proof-ProofRequested)
		),
		!,
		Facade = tptp,
		(	Facade::szs_status(codes(Codes), Status, Problem) ->
			true
		;	domain_error(tptp_output, status-missing)
		),
		(	Facade::szs_class(Status, Class) ->
			true
		;	Class = unknown
		),
		Backend::termination(NormalizedStatus, Status, Termination),
		(	ProofRequested == true ->
			Facade::parse(codes(Codes), Items),
			(	Items == [] ->
				Proof = none
			;	Proof = Items
			)
		;	Proof = none
		),
		Backend::name(Prover),
		Result = tptp_result(Status, Problem, Proof, [
			prover(Prover),
			szs_class(Class),
			raw_status(RawStatus),
			process_status(NormalizedStatus),
			termination(Termination),
			diagnostics(Diagnostics),
			source_map(SourceMap),
			raw_output(Codes)
		]).

:- end_object.
