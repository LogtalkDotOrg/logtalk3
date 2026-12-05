%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(partial_decision_rule_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for partial-order evidence decisions that preserve nondominated alternatives.',
		see_also is [decision_rule_protocol, interval_dominance_decision_rule]
	]).

	:- public(dominates/3).
	:- mode(dominates(+mass_function, +ground, +ground), zero_or_one).
	:- info(dominates/3, [
		comment is 'True when the first hypothesis strictly dominates the second using default options.',
		argnames is ['MassFunction', 'Hypothesis1', 'Hypothesis2']
	]).

	:- public(dominates/4).
	:- mode(dominates(+mass_function, +ground, +ground, +list(compound)), zero_or_one).
	:- info(dominates/4, [
		comment is 'Tests strict dominance using the given tolerance and interval options.',
		argnames is ['MassFunction', 'Hypothesis1', 'Hypothesis2', 'Options']
	]).

	:- public(nondominated/2).
	:- mode(nondominated(+mass_function, -list(ground)), one_or_error).
	:- info(nondominated/2, [
		comment is 'Returns all hypotheses not strictly dominated by another frame hypothesis.',
		argnames is ['MassFunction', 'Hypotheses'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` or a frame hypothesis is invalid' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(nondominated/3).
	:- mode(nondominated(+mass_function, -list(ground), +list(compound)), one_or_error).
	:- info(nondominated/3, [
		comment is 'Returns the nondominated hypotheses using the given options.',
		argnames is ['MassFunction', 'Hypotheses', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is malformed or unsupported' - domain_error(option, 'Option'),
			'``MassFunction`` is invalid' - domain_error(mass_function, 'MassFunction')
		]
	]).

:- end_protocol.
