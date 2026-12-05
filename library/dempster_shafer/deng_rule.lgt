%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(deng_rule,
	imports(weighted_evidence_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Deng weighted evidence rule using Joussel distance credibility and repeated Dempster combination.'
	]).

	:- uses(list, [
		length/2
	]).

	:- uses(numberlist, [
		sum/2
	]).

	source_weights(MassFunctions, Weights, Options) :-
		numbered_sources(MassFunctions, 1, Indexed),
		length(Indexed, Count),
		(	Count =:= 1 ->
			Weights = [1.0]
		;	supports(Indexed, Indexed, Options, Supports),
			normalize_supports(Supports, Count, Weights)
		).

	numbered_sources([], _Index, []).
	numbered_sources([MassFunction| MassFunctions], Index, [Index-MassFunction| Indexed]) :-
		Next is Index + 1,
		numbered_sources(MassFunctions, Next, Indexed).

	supports([], _Indexed, _Options, []).
	supports([Index-MassFunction| Indexed], AllIndexed, Options, [Support| Supports]) :-
		source_support(AllIndexed, Index, MassFunction, Options, 0.0, Support),
		supports(Indexed, AllIndexed, Options, Supports).

	source_support([], _Index, _MassFunction, _Options, Support, Support).
	source_support([OtherIndex-Other| Indexed], Index, MassFunction, Options, Support0, Support) :-
		(	Index =:= OtherIndex ->
			Support1 = Support0
		;	joussel_distance::similarity(MassFunction, Other, Similarity, Options),
			Support1 is Support0 + Similarity
		),
		source_support(Indexed, Index, MassFunction, Options, Support1, Support).

	normalize_supports(Supports, Count, Weights) :-
		sum(Supports, Total),
		(	Total > 0.0 ->
			normalize_supports_(Supports, Total, Weights)
		;	Uniform is 1.0 / Count,
			uniform_weights(Count, Uniform, Weights)
		).

	normalize_supports_([], _Total, []).
	normalize_supports_([Support| Supports], Total, [Weight| Weights]) :-
		Weight is Support / Total,
		normalize_supports_(Supports, Total, Weights).

	uniform_weights(0, _Weight, []) :-
		!.
	uniform_weights(Count, Weight, [Weight| Weights]) :-
		Next is Count - 1,
		uniform_weights(Next, Weight, Weights).

:- end_object.
