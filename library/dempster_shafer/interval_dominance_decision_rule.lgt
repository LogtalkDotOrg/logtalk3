%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(interval_dominance_decision_rule,
	implements(partial_decision_rule_protocol),
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Partial-order decision rule based on strict belief-plausibility interval dominance.'
	]).

	dominates(MassFunction, Hypothesis1, Hypothesis2) :-
		dominates(MassFunction, Hypothesis1, Hypothesis2, []).

	dominates(MassFunction, Hypothesis1, Hypothesis2, Options) :-
		dempster_shafer::interval_dominance(
			MassFunction, Hypothesis1, Hypothesis2, Options
		).

	nondominated(MassFunction, Hypotheses) :-
		nondominated(MassFunction, Hypotheses, []).

	nondominated(MassFunction, Hypotheses, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		dempster_shafer::frame(MassFunction, Frame),
		nondominated_(Frame, Frame, MassFunction, Options, Hypotheses).

	nondominated_([], _Frame, _MassFunction, _Options, []).
	nondominated_([Hypothesis| Hypotheses], Frame, MassFunction, Options, Nondominated) :-
		(	dominated_by(Hypothesis, Frame, MassFunction, Options) ->
			Nondominated = Rest
		;	Nondominated = [Hypothesis| Rest]
		),
		nondominated_(Hypotheses, Frame, MassFunction, Options, Rest).

	dominated_by(Hypothesis, [Other| Others], MassFunction, Options) :-
		(	Other \== Hypothesis,
			dominates(MassFunction, Other, Hypothesis, Options) ->
			true
		;	dominated_by(Hypothesis, Others, MassFunction, Options)
		).

	valid_option(tolerance(Tolerance)) :-
		number(Tolerance),
		Tolerance > 0.0.

	default_option(tolerance(1.0e-9)).

:- end_object.
