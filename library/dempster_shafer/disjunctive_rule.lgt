%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(disjunctive_rule,
	imports(combination_rule_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Disjunctive Dempster-Shafer combination rule for sources where at least one is reliable.'
	]).

	:- uses(avltree, [
		as_list/2 as dictionary_as_list/2,
		insert/4 as dictionary_insert/4,
		lookup/3 as dictionary_lookup/3,
		new/1 as dictionary_new/1,
		update/4 as dictionary_update/4
	]).

	:- uses(set, [
		union/3
	]).

	combine(MassFunction1, MassFunction2, MassFunction, UserOptions) :-
		dempster_shafer::operation_tolerance(MassFunction1, MassFunction2, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		rule_inputs(MassFunction1, MassFunction2, Options, Frame, FocalElements1, FocalElements2),
		result_world(MassFunction1, MassFunction2, World),
		dictionary_new(Dictionary0),
		accumulate_product_pairs(FocalElements1, FocalElements2, Dictionary0, Dictionary),
		dictionary_as_list(Dictionary, Combined),
		dempster_shafer::new(Frame, Combined, MassFunction, [tolerance(Tolerance), world(World)]).

	conflict(MassFunction1, MassFunction2, 0.0, UserOptions) :-
		rule_conflict(MassFunction1, MassFunction2, UserOptions).

	rule_conflict(MassFunction1, MassFunction2, UserOptions) :-
		dempster_shafer::operation_tolerance(MassFunction1, MassFunction2, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		rule_inputs(MassFunction1, MassFunction2, Options, _Frame, _FocalElements1, _FocalElements2).

	result_world(MassFunction1, MassFunction2, World) :-
		dempster_shafer::world(MassFunction1, World1),
		dempster_shafer::world(MassFunction2, World2),
		(	(World1 == open ; World2 == open) ->
			World = open
		;	World = closed
		).

	rule_inputs(MassFunction1, MassFunction2, Options, Frame, FocalElements1, FocalElements2) :-
		dempster_shafer::check_mass_function(MassFunction1, Options),
		dempster_shafer::check_mass_function(MassFunction2, Options),
		dempster_shafer::frame(MassFunction1, Frame),
		dempster_shafer::frame(MassFunction2, Frame2),
		(	Frame == Frame2 ->
			true
		;	consistency_error(mass_function_frame, Frame, Frame2)
		),
		dempster_shafer::focal_elements(MassFunction1, FocalElements1),
		dempster_shafer::focal_elements(MassFunction2, FocalElements2).

	check_combination_input(MassFunction, Options) :-
		dempster_shafer::operation_tolerance(MassFunction, MassFunction, Tolerance, Options),
		dempster_shafer::check_mass_function(MassFunction, [tolerance(Tolerance)]).

	accumulate_product_pairs([], _FocalElements, Dictionary, Dictionary).
	accumulate_product_pairs([FocalSet1-Mass1| FocalElements1], FocalElements2, Dictionary0, Dictionary) :-
		accumulate_product_pairs_with(FocalElements2, FocalSet1, Mass1, Dictionary0, Dictionary1),
		accumulate_product_pairs(FocalElements1, FocalElements2, Dictionary1, Dictionary).

	accumulate_product_pairs_with([], _FocalSet1, _Mass1, Dictionary, Dictionary).
	accumulate_product_pairs_with([FocalSet2-Mass2| FocalElements2], FocalSet1, Mass1, Dictionary0, Dictionary) :-
		union(FocalSet1, FocalSet2, Union),
		Product is Mass1 * Mass2,
		accumulate_mass(Union, Product, Dictionary0, Dictionary1),
		accumulate_product_pairs_with(FocalElements2, FocalSet1, Mass1, Dictionary1, Dictionary).

	accumulate_mass(Key, Mass, Dictionary0, Dictionary) :-
		(	dictionary_lookup(Key, Previous, Dictionary0) ->
			Updated is Previous + Mass,
			dictionary_update(Dictionary0, Key, Updated, Dictionary)
		;	dictionary_insert(Dictionary0, Key, Mass, Dictionary)
		).

:- end_object.
