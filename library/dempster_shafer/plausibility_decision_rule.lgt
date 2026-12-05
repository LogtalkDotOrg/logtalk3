%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(plausibility_decision_rule,
	imports(decision_rule_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Decision rule that ranks hypotheses by singleton plausibility.'
	]).

	hypothesis_scores(MassFunction, Scores, _Options) :-
		dempster_shafer::frame(MassFunction, Frame),
		hypothesis_scores_(Frame, MassFunction, Scores).

	hypothesis_scores_([], _MassFunction, []).
	hypothesis_scores_([Hypothesis| Hypotheses], MassFunction, [Hypothesis-Score| Scores]) :-
		dempster_shafer::plausibility([Hypothesis], MassFunction, Score),
		hypothesis_scores_(Hypotheses, MassFunction, Scores).

:- end_object.
