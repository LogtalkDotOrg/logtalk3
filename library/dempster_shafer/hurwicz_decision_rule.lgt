%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(hurwicz_decision_rule,
	imports(decision_rule_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Hurwicz decision rule interpolating singleton belief and plausibility.'
	]).

	hypothesis_scores(MassFunction, Scores, Options) :-
		^^option(optimism(Optimism), Options),
		dempster_shafer::frame(MassFunction, Frame),
		hypothesis_scores_(Frame, MassFunction, Optimism, Scores).

	hypothesis_scores_([], _MassFunction, _Optimism, []).
	hypothesis_scores_([Hypothesis| Hypotheses], MassFunction, Optimism, [Hypothesis-Score| Scores]) :-
		dempster_shafer::belief([Hypothesis], MassFunction, Belief),
		dempster_shafer::plausibility([Hypothesis], MassFunction, Plausibility),
		Score is Optimism * Plausibility + (1.0 - Optimism) * Belief,
		hypothesis_scores_(Hypotheses, MassFunction, Optimism, Scores).

	valid_option(optimism(Optimism)) :-
		number(Optimism),
		Optimism >= 0.0,
		Optimism =< 1.0.
	valid_option(tie_break(TieBreak)) :-
		once((TieBreak == first; TieBreak == error)).
	valid_option(minimum_score(Minimum)) :-
		number(Minimum),
		Minimum >= 0.0,
		Minimum =< 1.0.
	valid_option(tolerance(Tolerance)) :-
		number(Tolerance),
		Tolerance > 0.0.

	default_option(optimism(0.5)).
	default_option(tie_break(first)).
	default_option(minimum_score(0.0)).
	default_option(tolerance(1.0e-9)).

:- end_object.
