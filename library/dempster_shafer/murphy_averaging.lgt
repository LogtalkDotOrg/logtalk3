%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(murphy_averaging,
	imports(combination_rule_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Murphy averaging followed by Dempster combination for high-conflict evidence.'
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

	combine_all(MassFunctions, MassFunction) :-
		::combine_all(MassFunctions, MassFunction, []).

	combine_all([MassFunction| MassFunctions], Combined, UserOptions) :-
		is_list([MassFunction| MassFunctions]),
		!,
		dempster_shafer::operation_tolerance([MassFunction| MassFunctions], Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		dempster_shafer::check_mass_function(MassFunction, Options),
		average_mass_functions([MassFunction| MassFunctions], Average, Options),
		length([MassFunction| MassFunctions], Count),
		combine_repeated(Average, Average, Count, Combined, Options).
	combine_all(MassFunctions, _Combined, _UserOptions) :-
		(	var(MassFunctions) ->
			instantiation_error
		;	MassFunctions == [] ->
			domain_error(non_empty_list, MassFunctions)
		;	type_error(list, MassFunctions)
		).

	conflict(MassFunction1, MassFunction2, Conflict, Options) :-
		dempster_shafer::operation_tolerance(MassFunction1, MassFunction2, Tolerance, Options),
		EffectiveOptions = [tolerance(Tolerance)],
		average_mass_functions([MassFunction1, MassFunction2], Average, EffectiveOptions),
		dempster_rule::conflict(Average, Average, Conflict, EffectiveOptions).

	check_combination_input(MassFunction, Options) :-
		dempster_shafer::operation_tolerance(MassFunction, MassFunction, Tolerance, Options),
		dempster_shafer::check_mass_function(MassFunction, [tolerance(Tolerance)]).

	average_mass_functions(MassFunctions, Average, Options) :-
		length(MassFunctions, Count),
		check_input_mass_functions(MassFunctions, Options),
		average_frame(MassFunctions, Frame, World),
		average_pairs(MassFunctions, Count, Frame, World, Average, Options).

	check_input_mass_functions([], _Options).
	check_input_mass_functions([MassFunction| MassFunctions], Options) :-
		dempster_shafer::check_mass_function(MassFunction, Options),
		check_input_mass_functions(MassFunctions, Options).

	average_frame([MassFunction| MassFunctions], Frame, World) :-
		dempster_shafer::frame(MassFunction, Frame),
		dempster_shafer::world(MassFunction, World),
		average_frame_(MassFunctions, Frame, World).

	average_frame_([], _Frame, _World).
	average_frame_([MassFunction| MassFunctions], Frame, World) :-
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
		average_frame_(MassFunctions, Frame, World).

	average_pairs(MassFunctions, Count, Frame, World, Average, Options) :-
		dictionary_new(Dictionary0),
		average_pairs_(MassFunctions, Count, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, FocalElements),
		^^option(tolerance(Tolerance), Options),
		dempster_shafer::new(Frame, FocalElements, Average, [tolerance(Tolerance), world(World)]).

	average_pairs_([], _Count, Dictionary, Dictionary).
	average_pairs_([MassFunction| MassFunctions], Count, Dictionary0, Dictionary) :-
		dempster_shafer::focal_elements(MassFunction, FocalElements),
		add_average_focals(FocalElements, Count, Dictionary0, Dictionary1),
		average_pairs_(MassFunctions, Count, Dictionary1, Dictionary).

	add_average_focals([], _Count, Dictionary, Dictionary).
	add_average_focals([FocalSet-Mass| FocalElements], Count, Dictionary0, Dictionary) :-
		Contribution is Mass / Count,
		accumulate_mass(FocalSet, Contribution, Dictionary0, Dictionary1),
		add_average_focals(FocalElements, Count, Dictionary1, Dictionary).

	combine_repeated(Average, _Evidence, 1, Average, _Options) :-
		!.
	combine_repeated(Combined0, Evidence, Count, Combined, Options) :-
		Count > 1,
		dempster_rule::combine(Combined0, Evidence, Combined1, Options),
		Next is Count - 1,
		combine_repeated(Combined1, Evidence, Next, Combined, Options).

	accumulate_mass(Key, Mass, Dictionary0, Dictionary) :-
		(	dictionary_lookup(Key, Previous, Dictionary0) ->
			Updated is Previous + Mass,
			dictionary_update(Dictionary0, Key, Updated, Dictionary)
		;	dictionary_insert(Dictionary0, Key, Mass, Dictionary)
		).

:- end_object.
