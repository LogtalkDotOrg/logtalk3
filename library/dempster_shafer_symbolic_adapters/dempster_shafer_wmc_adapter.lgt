%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(dempster_shafer_wmc_adapter).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Dempster-Shafer adapter for weighted model counting results.'
	]).

	:- public(wmc_result_support/4).
	:- mode(wmc_result_support(+list(ground), +list(ground), +compound, -mass_function), one_or_error).
	:- info(wmc_result_support/4, [
		comment is 'Converts a WMC result value into simple support for a subset of a supplied frame.',
		argnames is ['Subset', 'Frame', 'Result', 'MassFunction'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Result`` is not a valid collected WMC result or has no value' - domain_error(wmc_result, 'Result'),
			'The WMC value is not in ``[0,1]``' - domain_error(unit_interval_probability, 'Value'),
			'The subset or frame is not a valid mass-function input' - domain_error(mass_function, 'Term')
		]
	]).

	wmc_result_support(Subset, Frame, Result, MassFunction) :-
		wmc::value(Result, Value),
		(	number(Value), Value >= 0.0, Value =< 1.0 ->
			true
		;	domain_error(unit_interval_probability, Value)
		),
		dempster_shafer::simple_support(Subset, Value, Frame, MassFunction).

:- end_object.
