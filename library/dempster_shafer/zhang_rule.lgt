%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(zhang_rule,
	imports(weighted_evidence_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Zhang-style weighted evidence rule using Deng credibility corrected by Deng entropy.'
	]).

	:- uses(list, [
		length/2
	]).

	source_weights(MassFunctions, Weights, Options) :-
		numbered_sources(MassFunctions, 1, Indexed),
		length(Indexed, Count),
		(	Count =:= 1 ->
			Weights = [1.0]
		;	adjusted_supports(Indexed, Indexed, Options, Adjusted),
			normalize_supports(Adjusted, Count, Weights)
		).

	numbered_sources([], _Index, []).
	numbered_sources([MassFunction| MassFunctions], Index, [Index-MassFunction| Indexed]) :-
		Next is Index + 1,
		numbered_sources(MassFunctions, Next, Indexed).

	adjusted_supports([], _AllIndexed, _Options, []).
	adjusted_supports([Index-MassFunction| Indexed], AllIndexed, Options, [Adjusted| AdjustedList]) :-
		source_support(AllIndexed, Index, MassFunction, Options, 0.0, Support),
		information_quantity(MassFunction, Information),
		Adjusted is Support * Information,
		adjusted_supports(Indexed, AllIndexed, Options, AdjustedList).

	source_support([], _Index, _MassFunction, _Options, Support, Support).
	source_support([OtherIndex-Other| Indexed], Index, MassFunction, Options, Support0, Support) :-
		(	Index =:= OtherIndex ->
			Support1 = Support0
		;	joussel_distance::similarity(MassFunction, Other, Similarity, Options),
			Support1 is Support0 + Similarity
		),
		source_support(Indexed, Index, MassFunction, Options, Support1, Support).

	information_quantity(MassFunction, Information) :-
		dempster_shafer::focal_elements(MassFunction, FocalElements),
		information_quantity_(FocalElements, 0.0, Information).

	information_quantity_([], Information, Information).
	information_quantity_([[]-_| FocalElements], Information0, Information) :-
		!,
		information_quantity_(FocalElements, Information0, Information).
	information_quantity_([FocalSet-Mass| FocalElements], Information0, Information) :-
		length(FocalSet, Size),
		Capacity is 2.0 ** Size - 1.0,
		Contribution is -Mass * log(Mass / Capacity) / log(2.0),
		Information1 is Information0 + Contribution,
		information_quantity_(FocalElements, Information1, Information).

	normalize_supports(Supports, Count, Weights) :-
		sum_list(Supports, Total),
		(	Total > 0.0 ->
			normalize_supports_(Supports, Total, Weights)
		;	Uniform is 1.0 / Count,
			uniform_weights(Count, Uniform, Weights)
		).

	normalize_supports_([], _Total, []).
	normalize_supports_([Support| Supports], Total, [Weight| Weights]) :-
		Weight is Support / Total,
		normalize_supports_(Supports, Total, Weights).

	sum_list([], 0.0).
	sum_list([Number| Numbers], Sum) :-
		sum_list(Numbers, TailSum),
		Sum is Number + TailSum.

	uniform_weights(0, _Weight, []).
	uniform_weights(Count, Weight, [Weight| Weights]) :-
		Next is Count - 1,
		uniform_weights(Next, Weight, Weights).

:- end_object.
