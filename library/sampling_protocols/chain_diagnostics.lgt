%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%  Licensed under the Apache License, Version 2.0 (the "License");
%  you may not use this file except in compliance with the License.
%  You may obtain a copy of the License at
%
%      http://www.apache.org/licenses/LICENSE-2.0
%
%  Unless required by applicable law or agreed to in writing, software
%  distributed under the License is distributed on an "AS IS" BASIS,
%  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%  See the License for the specific language governing permissions and
%  limitations under the License.
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(chain_diagnostics,
	implements(chain_diagnostics_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Markov chain Monte Carlo convergence and efficiency diagnostics. Means, variances, autocorrelations, and ranks are computed using the ``sample`` object of the ``statistics`` library, normal quantiles use the ``univariate_distributions`` library, and coordinate extraction uses the ``linear_algebra`` library.',
		see_also is [chain_diagnostics_protocol, sample, linear_algebra, univariate_distributions(_)]
	]).

	:- uses(list, [
		append/2, drop/3, length/2, take/3
	]).

	:- uses(linear_algebra, [
		matrix_column/3
	]).

	:- uses(sample, [
		arithmetic_mean/2, autocorrelation/3, autocovariance/3, median/2, ranks/2,
		standard_deviation/2, variance/2
	]).

	:- uses(univariate_distributions(fast_random), [
		standard_normal_quantile/2
	]).

	dimension_values(Samples, Index, Series) :-
		Samples = [State| _],
		length(State, Dimension),
		Index >= 1,
		Index =< Dimension,
		matrix_column(Samples, Index, Series).

	effective_sample_size(Series, ESS) :-
		length(Series, N),
		(	N < 4 ->
			ESS is float(N)
		;	non_degenerate(Series) ->
			integrated_ess(single(Series), N, N, ESS)
		;	ESS = 1.0
		).

	effective_sample_size_chains(Chains, ESS) :-
		Chains = [_| _],
		shortest_length(Chains, 0, N),
		N >= 4,
		take_all(Chains, N, Truncated),
		length(Truncated, M),
		chain_moments(Truncated, Within, BetweenOverLength, Means),
		VariancePlus is (N - 1.0) / N * Within + BetweenOverLength,
		arithmetic_mean(Means, Mean),
		(	VariancePlus > 1.0e-18 * max(1.0, Mean * Mean) ->
			Total is M * N,
			integrated_ess(pooled(Truncated, Within, VariancePlus), N, Total, ESS)
		;	ESS = 1.0
		).

	% Geyer's initial positive sequence estimator of the integrated
	% autocorrelation time; N is the (per chain) series length and Total
	% the total number of draws
	integrated_ess(Source, N, Total, ESS) :-
		geyer_pairs(Source, N, 0, 1.0e300, 0.0, SumGamma),
		Tau0 is 2.0 * SumGamma - 1.0,
		MinTau is log(10.0) / log(Total),
		Tau is max(Tau0, MinTau),
		ESS is Total / Tau.

	% sum the monotone non-increasing pair sums of consecutive
	% autocorrelations while they are positive
	geyer_pairs(Source, N, K, PreviousGamma, Sum0, Sum) :-
		Lag is 2 * K,
		NextLag is Lag + 1,
		(	NextLag < N ->
			(	Lag =:= 0 ->
				Rho0 = 1.0
			;	rho(Source, Lag, Rho0)
			),
			rho(Source, NextLag, Rho1),
			Gamma0 is Rho0 + Rho1,
			(	Gamma0 > 0.0 ->
				Gamma is min(Gamma0, PreviousGamma),
				Sum1 is Sum0 + Gamma,
				NextK is K + 1,
				geyer_pairs(Source, N, NextK, Gamma, Sum1, Sum)
			;	Sum = Sum0
			)
		;	Sum = Sum0
		).

	rho(single(Series), Lag, Rho) :-
		autocorrelation(Series, Lag, Rho).
	rho(pooled(Chains, Within, VariancePlus), Lag, Rho) :-
		autocovariances(Chains, Lag, Autocovariances),
		arithmetic_mean(Autocovariances, Autocovariance),
		Rho is 1.0 - (Within - Autocovariance) / VariancePlus.

	autocovariances([], _, []).
	autocovariances([Series| Chains], Lag, [Autocovariance| Autocovariances]) :-
		autocovariance(Series, Lag, Autocovariance),
		autocovariances(Chains, Lag, Autocovariances).

	non_degenerate(Series) :-
		variance(Series, Variance),
		arithmetic_mean(Series, Mean),
		Variance > 1.0e-18 * max(1.0, Mean * Mean).

	mcse([Value1, Value2| Values], MCSE) :-
		Series = [Value1, Value2| Values],
		standard_deviation(Series, StandardDeviation),
		effective_sample_size(Series, ESS),
		MCSE is StandardDeviation / sqrt(ESS).

	r_hat(Chains, RHat) :-
		Chains = [_, _| _],
		shortest_length(Chains, 0, Length),
		Length >= 2,
		take_all(Chains, Length, Truncated),
		r_hat_from_chains(Truncated, Length, RHat).

	split_r_hat(Chains, RHat) :-
		split_chains(Chains, Splits, Half),
		r_hat_from_chains(Splits, Half, RHat).

	rank_normalized_split_r_hat(Chains, RHat) :-
		split_chains(Chains, Splits, Half),
		rank_normalize(Splits, Half, Normalized),
		r_hat_from_chains(Normalized, Half, Bulk),
		append(Splits, Draws),
		median(Draws, Median),
		fold_chains(Splits, Median, Folded),
		rank_normalize(Folded, Half, FoldedNormalized),
		r_hat_from_chains(FoldedNormalized, Half, Tail),
		largest(Bulk, Tail, RHat).

	% potential scale reduction factor of chains with the same length
	r_hat_from_chains(Chains, Length, RHat) :-
		chain_moments(Chains, Within, BetweenOverLength, _),
		VariancePlus is (Length - 1.0) / Length * Within + BetweenOverLength,
		(	Within > 1.0e-300 ->
			RHat is sqrt(VariancePlus / Within)
		;	BetweenOverLength > 1.0e-300 ->
			RHat = positive_infinity
		;	RHat = 1.0
		).

	% within-chain variance (mean of the chain variances), variance of the chain
	% means (the between-chain variance over the chain length), and chain means
	chain_moments(Chains, Within, BetweenOverLength, Means) :-
		chain_statistics(Chains, Variances, Means),
		arithmetic_mean(Variances, Within),
		(	Means = [_, _| _] ->
			variance(Means, BetweenOverLength)
		;	BetweenOverLength = 0.0
		).

	chain_statistics([], [], []).
	chain_statistics([Series| Chains], [Variance| Variances], [Mean| Means]) :-
		variance(Series, Variance),
		arithmetic_mean(Series, Mean),
		chain_statistics(Chains, Variances, Means).

	shortest_length([], Length, Length).
	shortest_length([Series| Chains], Length0, Length) :-
		length(Series, SeriesLength),
		(	Length0 =:= 0 ->
			Length1 = SeriesLength
		;	Length1 is min(Length0, SeriesLength)
		),
		shortest_length(Chains, Length1, Length).

	take_all([], _, []).
	take_all([Series| Chains], Length, [Truncated| TruncatedChains]) :-
		take(Length, Series, Truncated),
		take_all(Chains, Length, TruncatedChains).

	% split each chain (truncated to the shortest chain length) into its first
	% and last halves
	split_chains(Chains, Splits, Half) :-
		Chains = [_| _],
		shortest_length(Chains, 0, Length),
		Length >= 4,
		Half is Length // 2,
		Skip is Length - Half,
		split_chains(Chains, Half, Skip, Splits).

	split_chains([], _, _, []).
	split_chains([Series| Chains], Half, Skip, [First, Second| Splits]) :-
		take(Half, Series, First),
		drop(Skip, Series, Rest),
		take(Half, Rest, Second),
		split_chains(Chains, Half, Skip, Splits).

	% replace the draws by their normal scores computed from their pooled
	% fractional ranks (Blom-style offset used by Vehtari et al. 2021)
	rank_normalize(Chains, Length, Normalized) :-
		append(Chains, Draws),
		ranks(Draws, Ranks),
		length(Draws, Total),
		normal_scores(Ranks, Total, Scores),
		chunks(Scores, Length, Normalized).

	normal_scores([], _, []).
	normal_scores([Rank| Ranks], Total, [Score| Scores]) :-
		Probability is (Rank - 0.375) / (Total + 0.25),
		standard_normal_quantile(Probability, Score),
		normal_scores(Ranks, Total, Scores).

	chunks([], _, []).
	chunks([Value| Values], Length, [Chunk| Chunks]) :-
		take(Length, [Value| Values], Chunk),
		drop(Length, [Value| Values], Rest),
		chunks(Rest, Length, Chunks).

	fold_chains([], _, []).
	fold_chains([Series| Chains], Median, [Folded| FoldedChains]) :-
		fold_series(Series, Median, Folded),
		fold_chains(Chains, Median, FoldedChains).

	fold_series([], _, []).
	fold_series([Value| Values], Median, [Folded| FoldedValues]) :-
		Folded is abs(Value - Median),
		fold_series(Values, Median, FoldedValues).

	largest(positive_infinity, _, positive_infinity) :-
		!.
	largest(_, positive_infinity, positive_infinity) :-
		!.
	largest(Value1, Value2, Largest) :-
		Largest is max(Value1, Value2).

	split_r_hats(ChainsSamples, RHats) :-
		per_coordinate(split, ChainsSamples, RHats).

	r_hats(ChainsSamples, RHats) :-
		per_coordinate(classic, ChainsSamples, RHats).

	rank_normalized_split_r_hats(ChainsSamples, RHats) :-
		per_coordinate(rank_normalized, ChainsSamples, RHats).

	per_coordinate(Diagnostic, [Samples| ChainsSamples], Values) :-
		Samples = [State| _],
		length(State, Dimension),
		per_coordinate(1, Dimension, Diagnostic, [Samples| ChainsSamples], Values).

	per_coordinate(Index, Dimension, Diagnostic, ChainsSamples, Values) :-
		(	Index > Dimension ->
			Values = []
		;	coordinate_series(ChainsSamples, Index, Chains),
			diagnostic(Diagnostic, Chains, Value),
			Values = [Value| Rest],
			NextIndex is Index + 1,
			per_coordinate(NextIndex, Dimension, Diagnostic, ChainsSamples, Rest)
		).

	diagnostic(split, Chains, Value) :-
		split_r_hat(Chains, Value).
	diagnostic(classic, Chains, Value) :-
		r_hat(Chains, Value).
	diagnostic(rank_normalized, Chains, Value) :-
		rank_normalized_split_r_hat(Chains, Value).

	coordinate_series([], _, []).
	coordinate_series([Samples| ChainsSamples], Index, [Series| Chains]) :-
		matrix_column(Samples, Index, Series),
		coordinate_series(ChainsSamples, Index, Chains).

	summary([State| States], Summary) :-
		length(State, Dimension),
		summary(1, Dimension, [State| States], Summary).

	summary(Index, Dimension, Samples, Summary) :-
		(	Index > Dimension ->
			Summary = []
		;	matrix_column(Samples, Index, Series),
			series_summary(Series, Index, Term),
			Summary = [Term| Rest],
			NextIndex is Index + 1,
			summary(NextIndex, Dimension, Samples, Rest)
		).

	series_summary(Series, Index, summary(Index, Mean, StandardDeviation, ESS, MCSE)) :-
		arithmetic_mean(Series, Mean),
		effective_sample_size(Series, ESS),
		(	mcse(Series, MCSE) ->
			standard_deviation(Series, StandardDeviation)
		;	StandardDeviation = 0.0,
			MCSE = 0.0
		).

:- end_object.
