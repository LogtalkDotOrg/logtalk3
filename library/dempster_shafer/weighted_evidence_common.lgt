%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- category(weighted_evidence_common,
	extends(combination_rule_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Shared list-wide weighted averaging followed by repeated Dempster combination.'
	]).

	:- protected(source_weights/3).
	:- mode(source_weights(+list(mass_function), -list(number), +list(compound)), one_or_error).
	:- info(source_weights/3, [
		comment is 'Computes one normalized source weight for every evidence term.',
		argnames is ['MassFunctions', 'Weights', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'The source list is empty' - domain_error(non_empty_list, 'MassFunctions'),
			'An option is unsupported' - domain_error(option, 'Option'),
			'An evidence-distance computation fails for incompatible mass functions' - consistency_error(mass_function_frame, 'Frame1', 'Frame2')
		]
	]).

	:- uses(avltree, [
		as_list/2 as dictionary_as_list/2, insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3,
		new/1 as dictionary_new/1, update/4 as dictionary_update/4
	]).

	:- uses(list, [
		length/2, valid/1 as is_list/1
	]).

	combine(MassFunction1, MassFunction2, MassFunction) :-
		::combine_all([MassFunction1, MassFunction2], MassFunction).

	combine(MassFunction1, MassFunction2, MassFunction, Options) :-
		::combine_all([MassFunction1, MassFunction2], MassFunction, Options).

	combine_all(MassFunctions, Combined) :-
		::combine_all(MassFunctions, Combined, []).

	combine_all(MassFunctions, Combined, UserOptions) :-
		(	var(MassFunctions) ->
			instantiation_error
		;	MassFunctions == [] ->
			domain_error(non_empty_list, MassFunctions)
		;	is_list(MassFunctions) ->
			combine_all_rule(MassFunctions, Combined, UserOptions)
		;	type_error(list, MassFunctions)
		).

	combine_all_rule([MassFunction| MassFunctions], Combined, UserOptions) :-
		is_list([MassFunction| MassFunctions]),
		dempster_shafer::operation_tolerance([MassFunction| MassFunctions], Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		weighted_average([MassFunction| MassFunctions], Average, Options, Weights, Diagnostics),
		length([MassFunction| MassFunctions], Count),
		combine_repeated(Average, Average, Count, Combined, Options),
		put_weighted_diagnostics(Diagnostics, Weights).

	conflict(MassFunction1, MassFunction2, Conflict, UserOptions) :-
		dempster_shafer::operation_tolerance(MassFunction1, MassFunction2, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		weighted_average([MassFunction1, MassFunction2], Average, Options, _Weights, _Diagnostics),
		dempster_rule::conflict(Average, Average, Conflict, Options).

	check_combination_input(MassFunction, Options) :-
		dempster_shafer::operation_tolerance(MassFunction, MassFunction, Tolerance, Options),
		dempster_shafer::check_mass_function(MassFunction, [tolerance(Tolerance)]).

	weighted_average(MassFunctions, Average, Options, Weights, diagnostics(Weights, FocalElements)) :-
		check_input_mass_functions(MassFunctions, Options),
		weighted_frame(MassFunctions, Frame, World),
		::source_weights(MassFunctions, Weights, Options),
		dictionary_new(Dictionary0),
		weighted_average_pairs(MassFunctions, Weights, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, FocalElements),
		^^option(tolerance(Tolerance), Options),
		dempster_shafer::new(Frame, FocalElements, Average, [tolerance(Tolerance), world(World)]).

	check_input_mass_functions([], _Options).
	check_input_mass_functions([MassFunction| MassFunctions], Options) :-
		dempster_shafer::check_mass_function(MassFunction, Options),
		check_input_mass_functions(MassFunctions, Options).

	weighted_frame([MassFunction| MassFunctions], Frame, World) :-
		dempster_shafer::frame(MassFunction, Frame),
		dempster_shafer::world(MassFunction, World),
		weighted_frame_(MassFunctions, Frame, World).

	weighted_frame_([], _Frame, _World).
	weighted_frame_([MassFunction| MassFunctions], Frame, World) :-
		dempster_shafer::frame(MassFunction, OtherFrame),
		dempster_shafer::world(MassFunction, OtherWorld),
		(	Frame == OtherFrame ->
			true
		;	consistency_error(mass_function_frame, Frame, OtherFrame)
		),
		(	World == OtherWorld ->
			true
		;	consistency_error(mass_function_world, World, OtherWorld)
		),
		weighted_frame_(MassFunctions, Frame, World).

	weighted_average_pairs([], [], Dictionary, Dictionary).
	weighted_average_pairs([MassFunction| MassFunctions], [Weight| Weights], Dictionary0, Dictionary) :-
		dempster_shafer::focal_elements(MassFunction, FocalElements),
		weighted_focals(FocalElements, Weight, Dictionary0, Dictionary1),
		weighted_average_pairs(MassFunctions, Weights, Dictionary1, Dictionary).

	weighted_focals([], _Weight, Dictionary, Dictionary).
	weighted_focals([FocalSet-Mass| FocalElements], Weight, Dictionary0, Dictionary) :-
		Contribution is Weight * Mass,
		(	Contribution > 0.0 ->
			accumulate_mass(FocalSet, Contribution, Dictionary0, Dictionary1)
		;	Dictionary1 = Dictionary0
		),
		weighted_focals(FocalElements, Weight, Dictionary1, Dictionary).

	combine_repeated(Average, _Evidence, 1, Average, _Options) :-
		!.
	combine_repeated(Combined0, Evidence, Count, Combined, Options) :-
		dempster_rule::combine(Combined0, Evidence, Combined1, Options),
		Next is Count - 1,
		combine_repeated(Combined1, Evidence, Next, Combined, Options).

	put_weighted_diagnostics(_Diagnostics, _Weights).

	accumulate_mass(Key, Mass, Dictionary0, Dictionary) :-
		(	dictionary_lookup(Key, Previous, Dictionary0) ->
			Updated is Previous + Mass,
			dictionary_update(Dictionary0, Key, Updated, Dictionary)
		;	dictionary_insert(Dictionary0, Key, Mass, Dictionary)
		).

:- end_category.
