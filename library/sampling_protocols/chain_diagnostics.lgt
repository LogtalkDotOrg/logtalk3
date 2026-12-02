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
		comment is 'Markov chain Monte Carlo convergence and efficiency diagnostics. Means, variances, and autocorrelations are computed using the ``sample`` object of the ``statistics`` library and coordinate extraction uses the ``linear_algebra`` library.',
		see_also is [chain_diagnostics_protocol, sample, linear_algebra]
	]).

	:- uses(list, [
		drop/3, length/2, take/3
	]).

	:- uses(linear_algebra, [
		matrix_column/3
	]).

	:- uses(sample, [
		arithmetic_mean/2, autocorrelation/3, standard_deviation/2, variance/2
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
			geyer_pairs(Series, N, 0, 1.0e300, 0.0, SumGamma),
			Tau0 is 2.0 * SumGamma - 1.0,
			MinTau is log(10.0) / log(N),
			Tau is max(Tau0, MinTau),
			ESS is N / Tau
		;	ESS = 1.0
		).

	% Geyer's initial positive sequence: sum the monotone non-increasing
	% pair sums of consecutive autocorrelations while they are positive
	geyer_pairs(Series, N, K, PreviousGamma, Sum0, Sum) :-
		Lag is 2 * K,
		NextLag is Lag + 1,
		(	NextLag < N ->
			(	Lag =:= 0 ->
				Rho0 = 1.0
			;	autocorrelation(Series, Lag, Rho0)
			),
			autocorrelation(Series, NextLag, Rho1),
			Gamma0 is Rho0 + Rho1,
			(	Gamma0 > 0.0 ->
				Gamma is min(Gamma0, PreviousGamma),
				Sum1 is Sum0 + Gamma,
				NextK is K + 1,
				geyer_pairs(Series, N, NextK, Gamma, Sum1, Sum)
			;	Sum = Sum0
			)
		;	Sum = Sum0
		).

	non_degenerate(Series) :-
		variance(Series, Variance),
		arithmetic_mean(Series, Mean),
		Variance > 1.0e-18 * max(1.0, Mean * Mean).

	mcse([Value1, Value2| Values], MCSE) :-
		Series = [Value1, Value2| Values],
		standard_deviation(Series, StandardDeviation),
		effective_sample_size(Series, ESS),
		MCSE is StandardDeviation / sqrt(ESS).

	split_r_hat(Chains, RHat) :-
		shortest_length(Chains, 0, Length0),
		Length0 >= 4,
		Half is Length0 // 2,
		Skip is Length0 - Half,
		split_chains(Chains, Half, Skip, Splits),
		split_statistics(Splits, Variances, Means),
		arithmetic_mean(Variances, Within),
		variance(Means, BetweenOverLength),
		VariancePlus is (Half - 1) / Half * Within + BetweenOverLength,
		(	Within > 1.0e-300 ->
			RHat is sqrt(VariancePlus / Within)
		;	BetweenOverLength > 1.0e-300 ->
			RHat = positive_infinity
		;	RHat = 1.0
		).

	shortest_length([], Length, Length).
	shortest_length([Series| Chains], Length0, Length) :-
		length(Series, SeriesLength),
		(	Length0 =:= 0 ->
			Length1 = SeriesLength
		;	Length1 is min(Length0, SeriesLength)
		),
		shortest_length(Chains, Length1, Length).

	split_chains([], _, _, []).
	split_chains([Series| Chains], Half, Skip, [First, Second| Splits]) :-
		take(Half, Series, First),
		drop(Skip, Series, Rest),
		take(Half, Rest, Second),
		split_chains(Chains, Half, Skip, Splits).

	split_statistics([], [], []).
	split_statistics([Split| Splits], [Variance| Variances], [Mean| Means]) :-
		variance(Split, Variance),
		arithmetic_mean(Split, Mean),
		split_statistics(Splits, Variances, Means).

	split_r_hats([Samples| ChainsSamples], RHats) :-
		Samples = [State| _],
		length(State, Dimension),
		split_r_hats(1, Dimension, [Samples| ChainsSamples], RHats).

	split_r_hats(Index, Dimension, ChainsSamples, RHats) :-
		(	Index > Dimension ->
			RHats = []
		;	coordinate_series(ChainsSamples, Index, Chains),
			split_r_hat(Chains, RHat),
			RHats = [RHat| Rest],
			NextIndex is Index + 1,
			split_r_hats(NextIndex, Dimension, ChainsSamples, Rest)
		).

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
