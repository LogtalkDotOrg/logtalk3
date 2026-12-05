%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(evidence_distance_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for distances and similarities between mass functions.',
		see_also is [mass_function_protocol, combination_rule_protocol]
	]).

	:- public(distance/3).
	:- mode(distance(+mass_function, +mass_function, -number), one_or_error).
	:- info(distance/3, [
		comment is 'Computes distance using default options.',
		argnames is ['MassFunction1', 'MassFunction2', 'Distance'],
		exceptions is [
			'An operand is insufficiently instantiated' - instantiation_error,
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction'),
			'The operands use different frames' - consistency_error(mass_function_frame, 'Frame1', 'Frame2'),
			'Floating-point distance computation produces an invalid value' - domain_error(evidence_distance, 'Value')
		]
	]).

	:- public(distance/4).
	:- mode(distance(+mass_function, +mass_function, -number, +list(compound)), one_or_error).
	:- info(distance/4, [
		comment is 'Computes distance using tolerance and alignment options.',
		argnames is ['MassFunction1', 'MassFunction2', 'Distance', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'An option is unsupported' - domain_error(option, 'Option'),
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction'),
			'The operands use different frames' - consistency_error(mass_function_frame, 'Frame1', 'Frame2'),
			'The computed distance is invalid' - domain_error(evidence_distance, 'Value')
		]
	]).

	:- public(similarity/3).
	:- mode(similarity(+mass_function, +mass_function, -number), one_or_error).
	:- info(similarity/3, [
		comment is 'Computes normalized similarity using default options.',
		argnames is ['MassFunction1', 'MassFunction2', 'Similarity'],
		exceptions is [
			'An operand is insufficiently instantiated' - instantiation_error,
			'An operand or frame is invalid' - domain_error(mass_function, 'Term')
		]
	]).

	:- public(similarity/4).
	:- mode(similarity(+mass_function, +mass_function, -number, +list(compound)), one_or_error).
	:- info(similarity/4, [
		comment is 'Computes normalized similarity using the given options.',
		argnames is ['MassFunction1', 'MassFunction2', 'Similarity', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'An option is unsupported' - domain_error(option, 'Option'),
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction'),
			'The operands use different frames' - consistency_error(mass_function_frame, 'Frame1', 'Frame2'),
			'The computed distance is invalid' - domain_error(evidence_distance, 'Value')
		]
	]).

:- end_protocol.
