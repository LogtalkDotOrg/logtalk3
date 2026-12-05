%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(dempster_shafer_problog_adapter).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Dempster-Shafer adapter for ProbLog query distributions.'
	]).

	:- public(problog_result_mass/2).
	:- mode(problog_result_mass(+compound, -mass_function), one_or_error).
	:- info(problog_result_mass/2, [
		comment is 'Converts a collected ProbLog query-probability distribution into a Bayesian mass function.',
		argnames is ['Result', 'MassFunction'],
		exceptions is [
			'``Result`` is insufficiently instantiated' - instantiation_error,
			'``Result`` is not a valid collected ProbLog result' - domain_error(problog_result, 'Result'),
			'The result contains no usable atomic query/probability distribution' - domain_error(problog_distribution, 'Result'),
			'The probabilities do not define a valid Bayesian mass function' - domain_error(mass, 'Probability')
		]
	]).

	problog_result_mass(Result, MassFunction) :-
		findall(
			Query-Probability,
			(
				problog::probability(Result, Query, Probability),
				atom(Query)
			),
			Probabilities
		),
		(	Probabilities == [] ->
			domain_error(problog_distribution, Result)
		;	dempster_shafer::bayesian(Probabilities, MassFunction)
		).

:- end_object.
