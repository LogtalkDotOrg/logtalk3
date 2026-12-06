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


:- protocol(tptp_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'TPTP and TSTP parser, generator, and process-backed Vampire and E proving protocol.',
		remarks is [
			'Items' - 'A TPTP file is represented as a list of items: ``annotated(Language, Name, Role, Formula, Annotations)`` with ``Language`` one of ``thf``, ``tff``, ``tcf``, ``fof``, ``cnf``, or ``tpi``; ``Name`` an atom or a non-negative integer; ``Role`` an atom; and ``Annotations`` equal to ``none``, ``source(Source)``, or ``source(Source, UsefulInfo)``. Include directives and comments use ``include(File, Names)`` and ``comment(Kind, Text)``.',
			'Terms' - 'Common terms use ``var(Name)``, ``fun(Symbol, Arguments)``, ``integer(Integer)``, ``rational(Numerator, Denominator)``, ``real(Text)``, and ``distinct_object(Text)``. Defined and system words keep their dollar signs. TXF terms additionally use ``tuple(Items)``, ``conditional(Condition, Then, Else)``, and ``let(Declarations, Definitions, Body)``; let declarations use ``typing(Atom, Type)`` and definitions use ``assignment(Left, Right)``.',
			'First-order formulas' - 'FOF and TFF formulas use ``atom/2``, ``equal/2``, ``not_equal/2``, ``not/1``, ``and/1``, ``or/1``, ``implies/2``, ``implied_by/2``, ``equiv/2``, ``xor/2``, ``nor/2``, ``nand/2``, ``forall/2``, and ``exists/2``. A CNF clause is a literal or an ``or(Literals)`` term. TCF supports a typed ``forall/2`` over a clause or a ``typing/2`` formula.',
			'Higher-order formulas' - 'THF adds ``apply(Function, Argument)``, ``lambda(Variables, Body)``, ``choice(Variables, Body)``, ``description(Variables, Body)``, ``typing(Atom, Type)``, ``subtype(Left, Right)``, ``definition(Left, Right)``, ``sequent(Left, Right)``, and ``connective(Symbol)``. Application nesting records associativity.',
			'Types' - 'Types use ``fun(Name, Arguments)``, ``var(Name)``, ``tuple_type(Types)``, ``mapping(ArgumentTypes, ResultType)``, ``product(Types)``, ``union(Left, Right)``, ``apply(Type, Argument)``, ``forall_type(Variables, Type)``, and ``exists_type(Variables, Type)``. A type annotation uses ``type(Symbol, Type)``.',
			'General terms' - 'The source and useful information use terms, lists, ``colon/2``, and ``formula_data(Language, Formula)`` for ``$thf(...)``, ``$tff(...)``, ``$fof(...)``, ``$cnf(...)``, and ``$fot(...)``.',
			'Proofs' - 'The proof of a collected result is the list of items in the proof-like blocks of the prover output (``Proof``, ``Derivation``, ``Refutation``, and ``CNFRefutation``) or ``none`` when there is no such block (e.g., for saturations and models of satisfiable problems) or when proofs are not requested.',
			'Unsupported' - 'Non-classical NTF/NHF/NXF constructs and unrelated TPTP syntax extensions are not supported.'
		]
	]).

	:- public(parse/2).
	:- mode(parse(++compound, --list(compound)), one_or_error).
	:- info(parse/2, [
		comment is 'Parses the TPTP source read from the given source (``codes(List)``, ``chars(List)``, ``atom(Atom)``, ``stream(Stream)``, or ``file(Path)``) into a list of items. Comments are discarded.',
		argnames is ['Source', 'Items'],
		exceptions is [
			'``Source`` is not a ground term' - instantiation_error,
			'``Source`` is not a valid source' - domain_error(tptp_source, 'Source'),
			'A source component has an invalid type' - type_error('Type', 'Term'),
			'A source component has an invalid value' - domain_error('Kind', 'Term'),
			'A source file does not exist or cannot be opened' - existence_error(source_sink, 'Path'),
			'The source is not valid TPTP syntax' - syntax_error(tptp('Line', 'Column', 'Message'))
		]
	]).

	:- public(parse/3).
	:- mode(parse(++compound, --list(compound), ++list(compound)), one_or_error).
	:- info(parse/3, [
		comment is 'Parses the TPTP source into a list of items using the given options. The ``comments(Boolean)`` option (default ``false``) returns the comments between statements as ``comment/2`` items.',
		argnames is ['Source', 'Items', 'Options'],
		exceptions is [
			'``Source`` is not a ground term' - instantiation_error,
			'``Source`` is not a valid source' - domain_error(tptp_source, 'Source'),
			'A source component has an invalid type' - type_error('Type', 'Term'),
			'A source component has an invalid value' - domain_error('Kind', 'Term'),
			'A source file does not exist or cannot be opened' - existence_error(source_sink, 'Path'),
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The source is not valid TPTP syntax' - syntax_error(tptp('Line', 'Column', 'Message'))
		]
	]).

	:- public(parse_formula/3).
	:- mode(parse_formula(+atom, ++compound, --compound), one_or_error).
	:- info(parse_formula/3, [
		comment is 'Parses a single THF, TFF, TCF, FOF, or TPI formula, or a CNF clause, read from the given source without an annotated formula wrapper.',
		argnames is ['Language', 'Source', 'Formula'],
		exceptions is [
			'``Language`` or ``Source`` is not ground' - instantiation_error,
			'``Language`` is unsupported' - domain_error(tptp_language, 'Language'),
			'``Source`` is not a valid source' - domain_error(tptp_source, 'Source'),
			'A source component has an invalid type or value' - type_error('Type', 'Term'),
			'The source is not valid TPTP formula syntax' - syntax_error(tptp('Line', 'Column', 'Message'))
		]
	]).

	:- public(generate/2).
	:- mode(generate(+compound, ++list(compound)), one_or_error).
	:- info(generate/2, [
		comment is 'Generates the TPTP source for a list of items using the representation specified in the first argument (``codes(List)``, ``chars(List)``, ``atom(Atom)``, ``stream(Stream)``, or ``file(Path)``).',
		argnames is ['Sink', 'Items'],
		exceptions is [
			'``Sink`` or ``Items`` is not ground' - instantiation_error,
			'``Sink`` is not a valid sink' - domain_error(tptp_sink, 'Sink'),
			'``Items`` is not a list' - type_error(list, 'Items'),
			'An item or one of its components is not valid' - domain_error('Kind', 'Term')
		]
	]).

	:- public(generate_formula/2).
	:- mode(generate_formula(+compound, ++compound), one_or_error).
	:- info(generate_formula/2, [
		comment is 'Generates the TPTP source for a single formula, clause, term, or type (without any annotated formula wrapper).',
		argnames is ['Sink', 'Formula'],
		exceptions is [
			'``Sink`` is not a valid sink' - domain_error(tptp_sink, 'Sink'),
			'``Formula`` is not ground' - instantiation_error,
			'The formula, clause, term, or type is invalid' - domain_error('Kind', 'Term')
		]
	]).

	:- public(solve/2).
	:- mode(solve(++compound, -compound), one_or_error).
	:- info(solve/2, [
		comment is 'Solves a TPTP source using Vampire with default options and returns a collected SZS/proof result. Select E with solve/3 and ``prover(eprover)``.',
		argnames is ['Source', 'Result'],
		exceptions is [
			'``Source`` is not a ground term' - instantiation_error,
			'``Source`` is not a supported source or provider object' - domain_error(tptp_source, 'Source'),
			'A source item, origin, component, or path has an invalid type or value' - type_error('Type', 'Term'),
			'A source file does not exist or cannot be opened' - existence_error(source_sink, 'Path'),
			'The selected executable or a launcher dependency does not exist' - existence_error(command, 'Command'),
			'An owned file or directory cannot be removed' - permission_error(delete, source_sink, 'Path'),
			'A character sequence is not valid UTF-8' - representation_error(utf_8),
			'A transport operation fails' - tptp_transport('Stage', 'Status', 'Details'),
			'Prover output or process metadata is invalid or inconsistent' - tptp_prover_error('Formal', 'Status', 'Diagnostics', 'SourceMap')
		]
	]).

	:- public(solve/3).
	:- mode(solve(++compound, -compound, +list(compound)), one_or_error).
	:- info(solve/3, [
		comment is 'Solves a TPTP source using the given prover, executable, resource-limit, proof, and backend-argument options.',
		argnames is ['Source', 'Result', 'Options'],
		exceptions is [
			'``Source`` is not a ground term' - instantiation_error,
			'``Source`` is not a supported source or provider object' - domain_error(tptp_source, 'Source'),
			'A source item, origin, component, or path has an invalid type or value' - type_error('Type', 'Term'),
			'A source file does not exist or cannot be opened' - existence_error(source_sink, 'Path'),
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The selected executable or a launcher dependency does not exist' - existence_error(command, 'Command'),
			'An owned file or directory cannot be removed' - permission_error(delete, source_sink, 'Path'),
			'A character sequence is not valid UTF-8' - representation_error(utf_8),
			'A transport operation fails' - tptp_transport('Stage', 'Status', 'Details'),
			'Prover output or process metadata is invalid or inconsistent' - tptp_prover_error('Formal', 'Status', 'Diagnostics', 'SourceMap')
		]
	]).

	:- public(proof/2).
	:- mode(proof(+compound, -compound), zero_or_more).
	:- info(proof/2, [
		comment is 'Enumerates TSTP proof items from a collected prover result.',
		argnames is ['Result', 'Item']
	]).

	:- public(result_property/2).
	:- mode(result_property(+compound, ?compound), zero_or_more).
	:- info(result_property/2, [
		comment is 'Enumerates the status and stored properties of a collected prover result.',
		argnames is ['Result', 'Property']
	]).

	:- public(print_result/1).
	:- mode(print_result(+compound), one_or_error).
	:- info(print_result/1, [
		comment is 'Prints a concise SZS status and, when available, proof summary.',
		argnames is ['Result'],
		exceptions is [
			'``Result`` is not a valid collected TPTP prover result' - domain_error(tptp_result, 'Result'),
			'The current output stream does not allow writing' - permission_error(output, stream, 'Stream')
		]
	]).

	:- public(szs_status/3).
	:- mode(szs_status(++compound, -atom, -atom), zero_or_one).
	:- info(szs_status/3, [
		comment is 'Extracts the first SZS status (e.g., ``Theorem``, ``Unsatisfiable``, ``CounterSatisfiable``, or ``GaveUp``) and the problem name (or ``none``) from theorem prover output read from the given source (using the format of the ``% SZS status Status for Problem`` comment lines). Fails if there is no SZS status line.',
		argnames is ['Source', 'Status', 'Problem']
	]).

	:- public(szs_class/2).
	:- mode(szs_class(+atom, -atom), zero_or_one).
	:- info(szs_class/2, [
		comment is 'Classifies an SZS status as ``success`` (e.g., ``Theorem``, ``Unsatisfiable``, ``Satisfiable``, ``CounterSatisfiable``) or ``no_success`` (e.g., ``GaveUp``, ``Timeout``, ``Unknown``). Fails for unknown statuses.',
		argnames is ['Status', 'Class']
	]).

	:- public(inference/4).
	:- mode(inference(+nonvar, -atom, -list, -list), zero_or_one).
	:- info(inference/4, [
		comment is 'Decomposes the source of a derived formula in a TSTP proof, ``inference(Rule, Info, Parents)``, returning the rule, the information list (general terms), and the list of parents. A parent is a formula name when it is a name (optionally followed by a colon and a general term); otherwise, it is the parent general term (e.g., ``fun(theory, [fun(equality, [])])``). Fails if the source is not an inference record.',
		argnames is ['Source', 'Rule', 'Info', 'Parents']
	]).

:- end_protocol.
