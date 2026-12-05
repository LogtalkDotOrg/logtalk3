%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(dempster_rule,
	imports(combination_rule_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Dempster normalized conjunctive combination rule.'
	]).

	:- uses(avltree, [
		as_list/2 as dictionary_as_list/2,
		insert/4 as dictionary_insert/4,
		lookup/3 as dictionary_lookup/3,
		new/1 as dictionary_new/1,
		update/4 as dictionary_update/4
	]).

	:- uses(set, [
		intersection/3
	]).

	combine(MassFunction1, MassFunction2, MassFunction, UserOptions) :-
		combine_rule(MassFunction1, MassFunction2, MassFunction, UserOptions).

	combine_rule(MassFunction1, MassFunction2, MassFunction, UserOptions) :-
		dempster_shafer::operation_tolerance(MassFunction1, MassFunction2, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		rule_inputs(MassFunction1, MassFunction2, Options, Frame, FocalElements1, FocalElements2),
		dictionary_new(Dictionary0),
		accumulate_product_pairs(FocalElements1, FocalElements2, Dictionary0, Dictionary),
		(	dictionary_lookup([], Conflict, Dictionary) ->
			true
		;	Conflict = 0.0
		),
		RemainingMass is 1.0 - Conflict,
		(	RemainingMass =< Tolerance ->
			domain_error(dempster_total_conflict, Conflict)
		;	true
		),
		dictionary_as_list(Dictionary, Combined0),
		normalize_nonconflicting(Combined0, RemainingMass, Tolerance, Combined),
		dempster_shafer::new(Frame, Combined, MassFunction, [tolerance(Tolerance), world(closed)]).

	conflict(MassFunction1, MassFunction2, Conflict, UserOptions) :-
		rule_conflict(MassFunction1, MassFunction2, Conflict, UserOptions).

	rule_conflict(MassFunction1, MassFunction2, Conflict, UserOptions) :-
		dempster_shafer::operation_tolerance(MassFunction1, MassFunction2, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		rule_inputs(MassFunction1, MassFunction2, Options, _Frame, FocalElements1, FocalElements2),
		conflict_(FocalElements1, FocalElements2, 0.0, Conflict).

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
		intersection(FocalSet1, FocalSet2, Intersection),
		Product is Mass1 * Mass2,
		accumulate_mass(Intersection, Product, Dictionary0, Dictionary1),
		accumulate_product_pairs_with(FocalElements2, FocalSet1, Mass1, Dictionary1, Dictionary).

	normalize_nonconflicting([], _RemainingMass, _Tolerance, []).
	normalize_nonconflicting([[]-_| Combined], RemainingMass, Tolerance, Normalized) :-
		!,
		normalize_nonconflicting(Combined, RemainingMass, Tolerance, Normalized).
	normalize_nonconflicting([FocalSet-Mass| Combined], RemainingMass, Tolerance, [FocalSet-NormalizedMass| Normalized]) :-
		NormalizedMass0 is Mass / RemainingMass,
		(	NormalizedMass0 > 1.0,
			NormalizedMass0 =< 1.0 + Tolerance ->
			NormalizedMass = 1.0
		;	NormalizedMass = NormalizedMass0
		),
		normalize_nonconflicting(Combined, RemainingMass, Tolerance, Normalized).

	conflict_([], _FocalElements, Conflict, Conflict).
	conflict_([FocalSet1-Mass1| FocalElements1], FocalElements2, Conflict0, Conflict) :-
		conflict_with(FocalElements2, FocalSet1, Mass1, Conflict0, Conflict1),
		conflict_(FocalElements1, FocalElements2, Conflict1, Conflict).

	conflict_with([], _FocalSet1, _Mass1, Conflict, Conflict).
	conflict_with([FocalSet2-Mass2| FocalElements2], FocalSet1, Mass1, Conflict0, Conflict) :-
		intersection(FocalSet1, FocalSet2, Intersection),
		(	Intersection == [] ->
			Conflict1 is Conflict0 + Mass1 * Mass2
		;	Conflict1 = Conflict0
		),
		conflict_with(FocalElements2, FocalSet1, Mass1, Conflict1, Conflict).

	accumulate_mass(Key, Mass, Dictionary0, Dictionary) :-
		(	dictionary_lookup(Key, Previous, Dictionary0) ->
			Updated is Previous + Mass,
			dictionary_update(Dictionary0, Key, Updated, Dictionary)
		;	dictionary_insert(Dictionary0, Key, Mass, Dictionary)
		).

:- end_object.
