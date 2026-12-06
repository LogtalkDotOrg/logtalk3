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
		date is 2026-12-06,
		comment is 'Decodes TPTP prover stdout, stderr, SZS status, and TSTP proof data. Only the proof-like ``Proof``, ``Derivation``, ``Refutation``, and ``CNFRefutation`` output blocks are parsed as proofs; saturations and models are not proofs.'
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

	:- uses(list, [
		append/3, reverse/2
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
		;	Backend::missing_status(Codes, NormalizedStatus, Status) ->
			Problem = none
		;	domain_error(tptp_output, status-missing)
		),
		(	Facade::szs_class(Status, Class) ->
			true
		;	Class = unknown
		),
		Backend::termination(NormalizedStatus, Status, Termination),
		(	ProofRequested == true ->
			proof_codes(Codes, ProofCodes),
			Facade::parse(codes(ProofCodes), Items),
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

	% prover outputs with "% SZS output start/end" markers only contain a
	% proof in the proof-like blocks; other blocks (e.g., saturations and
	% models) are not proofs; outputs without markers are parsed as a whole
	proof_codes(Codes, ProofCodes) :-
		output_lines(Codes, Lines),
		(	output_blocks(Lines, Blocks),
			Blocks \== [] ->
			proof_blocks(Blocks, ProofCodes)
		;	ProofCodes = Codes
		).

	proof_blocks([], []).
	proof_blocks([Name-Block| Blocks], ProofCodes) :-
		(	proof_block(Name) ->
			append(Block, ProofCodes0, ProofCodes)
		;	ProofCodes = ProofCodes0
		),
		proof_blocks(Blocks, ProofCodes0).

	proof_block('Proof').
	proof_block('Derivation').
	proof_block('Refutation').
	proof_block('CNFRefutation').

	output_blocks([], []).
	output_blocks([Line| Lines], Blocks) :-
		(	prefix_rest('% SZS output start ', Line, Rest) ->
			block_name(Rest, Name),
			block_lines(Lines, Block, Lines1),
			Blocks = [Name-Block| Blocks1],
			output_blocks(Lines1, Blocks1)
		;	output_blocks(Lines, Blocks)
		).

	block_lines([], [], []).
	block_lines([Line| Lines], Block, Rest) :-
		(	prefix_rest('% SZS output end', Line, _) ->
			Block = [],
			Rest = Lines
		;	block_lines(Lines, Block0, Rest),
			append(Line, [10| Block0], Block)
		).

	% the first word, without a trailing period (as in Vampire "Saturation.")
	block_name(Codes, Name) :-
		word_codes(Codes, WordCodes),
		(	append(NameCodes, [46], WordCodes) ->
			true
		;	NameCodes = WordCodes
		),
		atom_codes(Name, NameCodes).

	word_codes([], []).
	word_codes([Code| Codes], Word) :-
		(	Code =:= 32 ->
			Word = []
		;	Word = [Code| Word0],
			word_codes(Codes, Word0)
		).

	prefix_rest(Prefix, Codes, Rest) :-
		atom_codes(Prefix, PrefixCodes),
		append(PrefixCodes, Rest, Codes).

	% lines without their line terminator (a carriage return is dropped)
	output_lines(Codes, Lines) :-
		output_lines(Codes, [], Lines).

	output_lines([], Line, Lines) :-
		(	Line == [] ->
			Lines = []
		;	reverse(Line, Reversed),
			Lines = [Reversed]
		).
	output_lines([Code| Codes], Line, Lines) :-
		(	Code =:= 10 ->
			reverse(Line, Reversed),
			Lines = [Reversed| Lines0],
			output_lines(Codes, [], Lines0)
		;	Code =:= 13 ->
			output_lines(Codes, Line, Lines)
		;	output_lines(Codes, [Code| Line], Lines)
		).

:- end_object.
