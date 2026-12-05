%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- category(combination_rule_common,
	implements(combination_rule_protocol),
	extends(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Shared option processing and list combination support for combination rules.'
	]).

	:- protected(check_combination_input/2).
	:- mode(check_combination_input(+mass_function, +list(compound)), one_or_error).
	:- info(check_combination_input/2, [
		comment is 'Checks one mass function accepted by the importing combination rule.',
		argnames is ['MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'An option is unsupported' - domain_error(option, 'Option'),
			'The mass function is invalid' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- uses(list, [
		valid/1 as is_list/1
	]).

	combine(MassFunction1, MassFunction2, MassFunction) :-
		::combine(MassFunction1, MassFunction2, MassFunction, []).

	combine_all([MassFunction| MassFunctions], Combined) :-
		is_list([MassFunction| MassFunctions]),
		!,
		::combine_all([MassFunction| MassFunctions], Combined, []).
	combine_all(MassFunctions, _Combined) :-
		(	var(MassFunctions) ->
			instantiation_error
		;	MassFunctions == [] ->
			domain_error(non_empty_list, MassFunctions)
		;	type_error(list, MassFunctions)
		).

	combine_all([MassFunction| MassFunctions], Combined, UserOptions) :-
		is_list([MassFunction| MassFunctions]),
		!,
		^^check_options(UserOptions),
		::check_combination_input(MassFunction, UserOptions),
		combine_all_(MassFunctions, MassFunction, Combined, UserOptions).
	combine_all(MassFunctions, _Combined, _UserOptions) :-
		(	var(MassFunctions) ->
			instantiation_error
		;	MassFunctions == [] ->
			domain_error(non_empty_list, MassFunctions)
		;	type_error(list, MassFunctions)
		).

	combine_all_([], Combined, Combined, _Options).
	combine_all_([MassFunction| MassFunctions], Combined0, Combined, Options) :-
		::combine(Combined0, MassFunction, Combined1, Options),
		combine_all_(MassFunctions, Combined1, Combined, Options).

	conflict(MassFunction1, MassFunction2, Conflict) :-
		::conflict(MassFunction1, MassFunction2, Conflict, []).

	valid_option(tolerance(Tolerance)) :-
		number(Tolerance),
		Tolerance > 0.0.

	default_option(tolerance(1.0e-9)).

:- end_category.
