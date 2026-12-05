%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(joussel_distance,
	implements(evidence_distance_protocol),
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Jousselme-style mass-function distance using Jaccard focal-set overlap.'
	]).

	:- uses(list, [
		append/3, length/2
	]).

	:- uses(set, [
		intersection/3, union/3
	]).

	distance(MassFunction1, MassFunction2, Distance) :-
		distance(MassFunction1, MassFunction2, Distance, []).

	distance(MassFunction1, MassFunction2, Distance, UserOptions) :-
		dempster_shafer::operation_tolerance(MassFunction1, MassFunction2, Tolerance, UserOptions),
		Options = [tolerance(Tolerance)],
		dempster_shafer::check_mass_function(MassFunction1, Options),
		dempster_shafer::check_mass_function(MassFunction2, Options),
		dempster_shafer::frame(MassFunction1, Frame),
		dempster_shafer::frame(MassFunction2, OtherFrame),
		(	Frame == OtherFrame ->
			true
		;	consistency_error(mass_function_frame, Frame, OtherFrame)
		),
		dempster_shafer::focal_elements(MassFunction1, FocalElements1),
		dempster_shafer::focal_elements(MassFunction2, FocalElements2),
		focal_keys(FocalElements1, Keys1),
		focal_keys(FocalElements2, Keys2),
		append(Keys1, Keys2, AllKeys0),
		sort(AllKeys0, AllKeys),
		quadratic_form(AllKeys, AllKeys, MassFunction1, MassFunction2, 0.0, Form),
		Value0 is 0.5 * Form,
		(	Value0 >= -Tolerance ->
			true
		;	domain_error(evidence_distance, Value0)
		),
		Distance0 is sqrt(max(Value0, 0.0)),
		(	Distance0 > 1.0,
			Distance0 =< 1.0 + Tolerance ->
			Distance = 1.0
		;	Distance = Distance0
		).

	similarity(MassFunction1, MassFunction2, Similarity) :-
		similarity(MassFunction1, MassFunction2, Similarity, []).

	similarity(MassFunction1, MassFunction2, Similarity, Options) :-
		distance(MassFunction1, MassFunction2, Distance, Options),
		Similarity is 1.0 - Distance.

	focal_keys([], []).
	focal_keys([FocalSet-_| FocalElements], [FocalSet| Keys]) :-
		focal_keys(FocalElements, Keys).

	quadratic_form([], _Keys, _MassFunction1, _MassFunction2, Form, Form).
	quadratic_form([Subset1| Subsets], Keys, MassFunction1, MassFunction2, Form0, Form) :-
		dempster_shafer::mass(MassFunction1, Subset1, Mass1),
		dempster_shafer::mass(MassFunction2, Subset1, Mass2),
		Difference1 is Mass1 - Mass2,
		quadratic_row(Keys, Subset1, Difference1, MassFunction1, MassFunction2, 0.0, Row),
		Form1 is Form0 + Difference1 * Row,
		quadratic_form(Subsets, Keys, MassFunction1, MassFunction2, Form1, Form).

	quadratic_row([], _Subset1, _Difference1, _MassFunction1, _MassFunction2, Row, Row).
	quadratic_row([Subset2| Subsets], Subset1, Difference1, MassFunction1, MassFunction2, Row0, Row) :-
		dempster_shafer::mass(MassFunction1, Subset2, Mass1),
		dempster_shafer::mass(MassFunction2, Subset2, Mass2),
		Difference2 is Mass1 - Mass2,
		focal_overlap(Subset1, Subset2, Overlap),
		Row1 is Row0 + Overlap * Difference2,
		quadratic_row(Subsets, Subset1, Difference1, MassFunction1, MassFunction2, Row1, Row).

	focal_overlap([], [], 1.0) :-
		!.
	focal_overlap(Subset1, Subset2, Overlap) :-
		intersection(Subset1, Subset2, Intersection),
		union(Subset1, Subset2, Union),
		length(Intersection, IntersectionSize),
		length(Union, UnionSize),
		Overlap is IntersectionSize / UnionSize.

	valid_option(tolerance(Tolerance)) :-
		number(Tolerance),
		Tolerance > 0.0.

	default_option(tolerance(1.0e-9)).

:- end_object.
