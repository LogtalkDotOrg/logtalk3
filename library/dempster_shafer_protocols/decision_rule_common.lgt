%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- category(decision_rule_common,
	implements(decision_rule_protocol),
	extends(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Shared option handling and deterministic ranking for decision rules.'
	]).

	:- protected(hypothesis_scores/3).
	:- mode(hypothesis_scores(+mass_function, -list(pair), +list(compound)), one_or_error).
	:- info(hypothesis_scores/3, [
		comment is 'Returns one score for every hypothesis in canonical frame order.',
		argnames is ['MassFunction', 'Scores', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'The mass function is invalid' - domain_error(mass_function, 'MassFunction'),
			'An option is unsupported' - domain_error(option, 'Option')
		]
	]).

	rank(MassFunction, Ranking, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		::hypothesis_scores(MassFunction, Scores, Options),
		score_keys(Scores, Keys),
		keysort(Keys, SortedKeys),
		ranking_from_keys(SortedKeys, Ranking),
		apply_ranking_options(Ranking, Options).

	decide(MassFunction, Hypothesis, UserOptions) :-
		::rank(MassFunction, Ranking, UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(minimum_score(Minimum), Options),
		^^option(tie_break(TieBreak), Options),
		^^option(tolerance(Tolerance), Options),
		Ranking = [Hypothesis-Score| _],
		(	Score >= Minimum ->
			true
		;	domain_error(rejected_mass_function, Score)
		),
		(	TieBreak == first ->
			true
		;	top_hypotheses(Ranking, Score, Tolerance, TopHypotheses),
			(	TopHypotheses == [Hypothesis] ->
				true
			;	domain_error(decision_tie, TopHypotheses)
			)
		).

	apply_ranking_options(_Ranking, _Options).

	score_keys([], []).
	score_keys([Hypothesis-Score| Scores], [Negative-Hypothesis| Keys]) :-
		Negative is -Score,
		score_keys(Scores, Keys).

	ranking_from_keys([], []).
	ranking_from_keys([Negative-Hypothesis| Keys], [Hypothesis-Score| Ranking]) :-
		Score is -Negative,
		ranking_from_keys(Keys, Ranking).

	top_hypotheses([], _Score, _Tolerance, []).
	top_hypotheses([Hypothesis-OtherScore| Ranking], Score, Tolerance, TopHypotheses) :-
		(	abs(OtherScore - Score) =< Tolerance ->
			TopHypotheses = [Hypothesis| Rest],
			top_hypotheses(Ranking, Score, Tolerance, Rest)
		;	TopHypotheses = []
		),
		!.

	valid_option(tie_break(TieBreak)) :-
		once((TieBreak == first; TieBreak == error)).
	valid_option(minimum_score(Minimum)) :-
		number(Minimum),
		Minimum >= 0.0,
		Minimum =< 1.0.
	valid_option(tolerance(Tolerance)) :-
		number(Tolerance),
		Tolerance > 0.0.

	default_option(tie_break(first)).
	default_option(minimum_score(0.0)).
	default_option(tolerance(1.0e-9)).

:- end_category.
