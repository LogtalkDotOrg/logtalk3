%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(dempster_shafer_sat_adapter).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Dempster-Shafer adapter for collected SAT witnesses.'
	]).

	:- public(sat_result_mass/2).
	:- mode(sat_result_mass(+compound, -mass_function), one_or_error).
	:- info(sat_result_mass/2, [
		comment is 'Converts a collected SAT witness into a categorical mass function whose focal set contains the true literals.',
		argnames is ['Result', 'MassFunction'],
		exceptions is [
			'``Result`` is insufficiently instantiated' - instantiation_error,
			'``Result`` is not a valid collected SAT result' - domain_error(sat_result, 'Result'),
			'The result has no witness or contains an invalid literal' - domain_error(sat_witness, 'Result'),
			'The constructed focal set is invalid as a mass function' - domain_error(mass_function, 'Term')
		]
	]).

	sat_result_mass(Result, MassFunction) :-
		findall(
			Literal,
			sat::literal(Result, Literal),
			Literals
		),
		(	Literals == [] ->
			domain_error(sat_witness, Result)
		;	true
		),
		literal_frame_and_focal(Literals, Frame0, FocalSet0),
		sort(Frame0, Frame),
		sort(FocalSet0, FocalSet),
		dempster_shafer::new(Frame, [FocalSet-1.0], MassFunction).

	literal_frame_and_focal([], [], []).
	literal_frame_and_focal([+Term| Literals], [Term| Frame], [Term| FocalSet]) :-
		!,
		literal_frame_and_focal(Literals, Frame, FocalSet).
	literal_frame_and_focal([-Term| Literals], [Term| Frame], FocalSet) :-
		!,
		literal_frame_and_focal(Literals, Frame, FocalSet).
	literal_frame_and_focal([Literal| _Literals], _Frame, _FocalSet) :-
		domain_error(sat_literal, Literal).

:- end_object.
