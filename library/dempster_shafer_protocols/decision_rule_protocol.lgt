%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(decision_rule_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for decisions derived from Dempster-Shafer mass functions.'
	]).

	:- public(rank/3).
	:- mode(rank(+mass_function, -list(pair), +list(compound)), one_or_error).
	:- info(rank/3, [
		comment is 'Ranks hypotheses as ``Hypothesis-Score`` pairs using the given options.',
		argnames is ['MassFunction', 'Ranking', 'Options'],
		exceptions is [
			'``MassFunction`` or ``Options`` is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'An option is unsupported' - domain_error(option, 'Option'),
			'``MassFunction`` is invalid' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(decide/3).
	:- mode(decide(+mass_function, -ground, +list(compound)), one_or_error).
	:- info(decide/3, [
		comment is 'Selects a hypothesis using the ranking, tie, and rejection options.',
		argnames is ['MassFunction', 'Hypothesis', 'Options'],
		exceptions is [
			'``MassFunction`` or ``Options`` is insufficiently instantiated' - instantiation_error,
			'An option is malformed or unsupported' - domain_error(option, 'Option'),
			'All leading scores are tied when ``tie_break(error)`` is selected' - domain_error(decision_tie, 'Hypotheses'),
			'No hypothesis meets ``minimum_score/1``' - domain_error(rejected_mass_function, 'Score')
		]
	]).

:- end_protocol.
