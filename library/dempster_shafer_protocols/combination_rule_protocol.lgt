%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(combination_rule_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for Dempster-Shafer combination rules.',
		see_also is [mass_function_protocol, dempster_rule, conjunctive_rule]
	]).

	:- public(combine/3).
	:- mode(combine(+mass_function, +mass_function, -mass_function), one_or_error).
	:- info(combine/3, [
		comment is 'Combines two mass functions defined on the same frame using default options.',
		argnames is ['MassFunction1', 'MassFunction2', 'MassFunction'],
		exceptions is [
			'An operand is insufficiently instantiated' - instantiation_error,
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction'),
			'The operands use different frames' - consistency_error(mass_function_frame, 'Frame1', 'Frame2'),
			'The rule cannot process the computed conflict' - domain_error(combination, 'Term')
		]
	]).

	:- public(combine/4).
	:- mode(combine(+mass_function, +mass_function, -mass_function, +list(compound)), one_or_error).
	:- info(combine/4, [
		comment is 'Combines two mass functions defined on the same frame using the given options.',
		argnames is ['MassFunction1', 'MassFunction2', 'MassFunction', 'Options'],
		exceptions is [
			'An operand or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'An option is unsupported' - domain_error(option, 'Option'),
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction'),
			'The rule cannot process the computed conflict' - domain_error(combination, 'Conflict')
		]
	]).

	:- public(combine_all/2).
	:- mode(combine_all(+list(mass_function), -mass_function), one_or_error).
	:- info(combine_all/2, [
		comment is 'Combines a non-empty list of mass functions on the same frame using default options.',
		argnames is ['MassFunctions', 'MassFunction'],
		exceptions is [
			'``MassFunctions`` or an element is insufficiently instantiated' - instantiation_error,
			'``MassFunctions`` is not a list' - type_error(list, 'MassFunctions'),
			'``MassFunctions`` is empty' - domain_error(non_empty_list, 'MassFunctions'),
			'An element or frame is invalid' - domain_error(mass_function, 'Term')
		]
	]).

	:- public(combine_all/3).
	:- mode(combine_all(+list(mass_function), -mass_function, +list(compound)), one_or_error).
	:- info(combine_all/3, [
		comment is 'Combines a non-empty list of mass functions on the same frame using the given options.',
		argnames is ['MassFunctions', 'MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``MassFunctions`` or ``Options`` is not a list' - type_error(list, 'List'),
			'An option is not compound' - type_error(compound, 'Option'),
			'``MassFunctions`` is empty' - domain_error(non_empty_list, 'MassFunctions'),
			'An option is unsupported' - domain_error(option, 'Option'),
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(conflict/3).
	:- mode(conflict(+mass_function, +mass_function, -number), one_or_error).
	:- info(conflict/3, [
		comment is 'Returns the aggregate pairwise empty-intersection mass before rule-specific normalization.',
		argnames is ['MassFunction1', 'MassFunction2', 'Conflict'],
		exceptions is [
			'An operand is insufficiently instantiated' - instantiation_error,
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction'),
			'The operands use different frames' - consistency_error(mass_function_frame, 'Frame1', 'Frame2')
		]
	]).

	:- public(conflict/4).
	:- mode(conflict(+mass_function, +mass_function, -number, +list(compound)), one_or_error).
	:- info(conflict/4, [
		comment is 'Returns pairwise conflict using the given options.',
		argnames is ['MassFunction1', 'MassFunction2', 'Conflict', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'An option is unsupported' - domain_error(option, 'Option'),
			'An operand is not a valid mass function' - domain_error(mass_function, 'MassFunction'),
			'The operands use different frames' - consistency_error(mass_function_frame, 'Frame1', 'Frame2')
		]
	]).

:- end_protocol.
