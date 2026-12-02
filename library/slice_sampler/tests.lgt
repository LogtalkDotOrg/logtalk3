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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Unit tests for the "slice_sampler" library. Statistical tests use fixed seeds and tolerances of several standard errors.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2
	]).

	:- uses(integer, [
		between/3
	]).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2, nth1/3
	]).

	cover(slice_sampler(_, _)).
	cover(slice_sampler(_)).

	% coordinate-wise updates

	test(slice_standard_normal_coordinatewise, true((abs(Mean1) < 0.1, abs(Mean3) < 0.1, abs(Variance2 - 1.0) < 0.15, Rate =~= 1.0))) :-
		pooled_samples(slice_sampler(standard_normal_target), [5.0, -5.0, 5.0], 8, 1, [samples(150), burn_in(10)], Samples, Rate, _),
		moments(Samples, 1, Mean1, _),
		moments(Samples, 2, _, Variance2),
		moments(Samples, 3, Mean3, _).

	test(slice_correlated_normal_coordinatewise, true((abs(Correlation - 0.9) < 0.1, abs(Mean1) < 0.3, abs(Mean2) < 0.3, abs(Variance1 - 1.0) < 0.3))) :-
		pooled_samples(slice_sampler(correlated_normal_target), [0.0, 0.0], 8, 2, [samples(120), burn_in(20)], Samples, _, _),
		correlation_and_moments(Samples, Correlation, Mean1, Mean2, Variance1).

	test(slice_bimodal_mixture_visits_both_modes, true((abs(Mean) < 1.0, abs(Variance - 10.0) < 2.5, abs(Positive - 0.5) < 0.12))) :-
		pooled_samples(slice_sampler(gaussian_mixture_target), [3.0], 8, 3, [samples(200), burn_in(10), step_size(4.0)], Samples, _, _),
		moments(Samples, 1, Mean, Variance),
		fraction_above(Samples, 1, 0.0, Positive).

	test(slice_banana_target, true((abs(Mean1) < 0.5, abs(Mean2) < 0.5, abs(Variance1 - 4.0) < 1.2))) :-
		pooled_samples(slice_sampler(banana_target), [0.0, -2.0], 8, 4, [samples(150), burn_in(30), step_size(2.0)], Samples, _, _),
		moments(Samples, 1, Mean1, Variance1),
		moments(Samples, 2, Mean2, _).

	% support given by failure and by negative_infinity (see the target)

	test(slice_truncated_support, true((abs(Mean - 0.8428) < 0.1, Minimum >= 0.0, Maximum =< 3.0))) :-
		pooled_samples(slice_sampler(truncated_exponential_target), [1.0], 8, 5, [samples(200), burn_in(10), step_size(1.5)], Samples, _, _),
		moments(Samples, 1, Mean, _),
		chain_diagnostics::dimension_values(Samples, 1, Series),
		numberlist::min(Series, Minimum),
		numberlist::max(Series, Maximum).

	test(slice_truncated_support_small_width, true(abs(Mean - 0.8428) < 0.1)) :-
		pooled_samples(slice_sampler(truncated_exponential_target), [1.0], 8, 6, [samples(150), burn_in(10), step_size(0.2), max_steps(30)], Samples, _, _),
		moments(Samples, 1, Mean, _).

	% stepping-out limits, scans, and per-coordinate widths

	test(slice_max_steps_one, true((abs(Mean1) < 0.15, abs(Variance1 - 1.0) < 0.2, memberchk(max_steps(1), Diagnostics)))) :-
		pooled_samples(slice_sampler(standard_normal_target), [0.0], 8, 7, [samples(200), burn_in(10), max_steps(1), step_size(2.0)], Samples, _, Diagnostics),
		moments(Samples, 1, Mean1, Variance1).

	test(slice_random_scan, true((abs(Correlation - 0.9) < 0.12, memberchk(scan(random), Diagnostics)))) :-
		pooled_samples(slice_sampler(correlated_normal_target), [0.0, 0.0], 8, 8, [samples(120), burn_in(20), scan(random)], Samples, _, Diagnostics),
		correlation_and_moments(Samples, Correlation, _, _, _).

	test(slice_per_coordinate_step_size, true((abs(Mean2) < 0.15, abs(Variance2 - 1.0) < 0.2, memberchk(step_size([0.5, 3.0]), Diagnostics)))) :-
		pooled_samples(slice_sampler(standard_normal_target), [0.0, 0.0], 8, 9, [samples(150), burn_in(10), step_size([0.5, 3.0])], Samples, _, Diagnostics),
		moments(Samples, 2, Mean2, Variance2).

	% hyperrectangle updates

	test(slice_standard_normal_hyperrectangle, true((abs(Mean1) < 0.15, abs(Mean2) < 0.15, abs(Variance1 - 1.0) < 0.2, memberchk(update(hyperrectangle), Diagnostics)))) :-
		pooled_samples(slice_sampler(standard_normal_target), [3.0, -3.0], 8, 10, [samples(150), burn_in(20), update(hyperrectangle), step_size(3.0)], Samples, _, Diagnostics),
		moments(Samples, 1, Mean1, Variance1),
		moments(Samples, 2, Mean2, _).

	test(slice_correlated_normal_hyperrectangle, true((abs(Correlation - 0.9) < 0.12, abs(Mean1) < 0.3, abs(Variance1 - 1.0) < 0.35))) :-
		pooled_samples(slice_sampler(correlated_normal_target), [0.0, 0.0], 8, 11, [samples(120), burn_in(20), update(hyperrectangle), step_size(3.0)], Samples, _, _),
		correlation_and_moments(Samples, Correlation, Mean1, _, Variance1).

	test(slice_truncated_support_hyperrectangle, true((abs(Mean - 0.8428) < 0.1, Maximum =< 3.0))) :-
		pooled_samples(slice_sampler(truncated_exponential_target), [1.0], 8, 12, [samples(200), burn_in(10), update(hyperrectangle), step_size(1.5)], Samples, _, _),
		moments(Samples, 1, Mean, _),
		chain_diagnostics::dimension_values(Samples, 1, Series),
		numberlist::max(Series, Maximum).

	% diagnostics

	test(slice_diagnostics_coordinatewise, true((Rate =~= 1.0, memberchk(sampler(slice_sampler), Diagnostics), memberchk(update(coordinatewise), Diagnostics), memberchk(scan(systematic), Diagnostics), memberchk(max_steps(10), Diagnostics), memberchk(step_size([1.0, 1.0]), Diagnostics), memberchk(density_evaluations(Evaluations), Diagnostics), memberchk(average_evaluations_per_update(Average), Diagnostics), memberchk(shrinkage_limit_reached(0), Diagnostics), memberchk(final_log_density(_), Diagnostics), Evaluations > 0, Average > 1.0))) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(50), burn_in(10), seed(13)]),
		slice_sampler(correlated_normal_target)::acceptance_rate(Chain, Rate),
		slice_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics).

	test(slice_diagnostics_hyperrectangle, true((memberchk(update(hyperrectangle), Diagnostics), \+ memberchk(scan(_), Diagnostics), \+ memberchk(max_steps(_), Diagnostics), memberchk(density_evaluations(_), Diagnostics)))) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(50), burn_in(10), update(hyperrectangle), seed(14)]),
		slice_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics).

	test(slice_shrinkage_limit_coordinatewise, true((memberchk(shrinkage_limit_reached(Hits), Diagnostics), Hits =:= 3, Values == [0.0]))) :-
		one_shot_target::reset,
		slice_sampler(one_shot_target)::sample([0.0], Chain, [samples(3), burn_in(0), seed(15)]),
		slice_sampler(one_shot_target)::diagnostics(Chain, Diagnostics),
		slice_sampler(one_shot_target)::samples(Chain, Samples),
		sort(Samples, [Values]).

	test(slice_shrinkage_limit_hyperrectangle, true((memberchk(shrinkage_limit_reached(Hits), Diagnostics), Hits =:= 3, Values == [0.0, 0.0]))) :-
		one_shot_target::reset,
		slice_sampler(one_shot_target)::sample([0.0, 0.0], Chain, [samples(3), burn_in(0), update(hyperrectangle), seed(16)]),
		slice_sampler(one_shot_target)::diagnostics(Chain, Diagnostics),
		slice_sampler(one_shot_target)::samples(Chain, Samples),
		sort(Samples, [Values]).

	% reproducibility, chains, and streaming

	test(slice_seed_reproducible_coordinatewise, deterministic(Samples1 == Samples2)) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, [samples(30), burn_in(5), seed(21)]),
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, [samples(30), burn_in(5), seed(21)]),
		slice_sampler(correlated_normal_target)::samples(Chain1, Samples1),
		slice_sampler(correlated_normal_target)::samples(Chain2, Samples2).

	test(slice_seed_reproducible_hyperrectangle, deterministic(Samples1 == Samples2)) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, [samples(30), burn_in(5), update(hyperrectangle), seed(22)]),
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, [samples(30), burn_in(5), update(hyperrectangle), seed(22)]),
		slice_sampler(correlated_normal_target)::samples(Chain1, Samples1),
		slice_sampler(correlated_normal_target)::samples(Chain2, Samples2).

	test(slice_multiple_chains_converge, true((RHats = [RHat1, RHat2], RHat1 < 1.1, RHat2 < 1.1, ESS > 50.0))) :-
		independent_chains(slice_sampler(correlated_normal_target), [[-5.0, 5.0], [0.0, 0.0], [5.0, -5.0]], 23, [samples(300), burn_in(30)], ChainsSamples),
		chain_diagnostics::rank_normalized_split_r_hats(ChainsSamples, RHats),
		coordinate_chains(ChainsSamples, 1, Chains),
		chain_diagnostics::effective_sample_size_chains(Chains, ESS).

	test(slice_streaming, true((State = [_, _], Sample = [_, _], memberchk(density_evaluations(_), Diagnostics)))) :-
		slice_sampler(correlated_normal_target)::start([0.0, 0.0], [burn_in(10), seed(24)], Stream0),
		slice_sampler(correlated_normal_target)::next_sample(Stream0, Stream1, State),
		slice_sampler(correlated_normal_target)::next_sample(Stream1, Stream, Sample),
		slice_sampler(correlated_normal_target)::stream_diagnostics(Stream, Diagnostics).

	test(slice_streaming_before_first_update, true((memberchk(density_evaluations(0), Diagnostics), memberchk(average_evaluations_per_update(Average), Diagnostics), Average =~= 0.0))) :-
		slice_sampler(standard_normal_target)::start([0.0], [burn_in(0), seed(25)], Stream),
		slice_sampler(standard_normal_target)::stream_diagnostics(Stream, Diagnostics).

	test(slice_valid_chain, true) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(20), burn_in(5), seed(26)]),
		slice_sampler(correlated_normal_target)::valid_chain(Chain).

	test(slice_explicit_random_generator, deterministic(Samples1 == Samples2)) :-
		slice_sampler(correlated_normal_target, random(xoshiro128pp))::sample([0.0, 0.0], Chain1, [samples(20), burn_in(5), seed(27)]),
		slice_sampler(correlated_normal_target, random(xoshiro128pp))::sample([0.0, 0.0], Chain2, [samples(20), burn_in(5), seed(27)]),
		slice_sampler(correlated_normal_target, random(xoshiro128pp))::samples(Chain1, Samples1),
		slice_sampler(correlated_normal_target, random(xoshiro128pp))::samples(Chain2, Samples2).

	% options and errors

	test(slice_invalid_update, error(domain_error(option, update(foo)))) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [update(foo)]).

	test(slice_invalid_scan, error(domain_error(option, scan(foo)))) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [scan(foo)]).

	test(slice_invalid_max_steps, error(domain_error(option, max_steps(0)))) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [max_steps(0)]).

	test(slice_invalid_step_size, error(domain_error(option, step_size(-1)))) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [step_size(-1)]).

	test(slice_step_size_dimension_mismatch, error(domain_error(step_size_dimension, 2))) :-
		slice_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [step_size([1.0])]).

	test(slice_initial_state_outside_support, error(domain_error(target_support, [-1.0]))) :-
		slice_sampler(truncated_exponential_target)::sample([-1.0], _, []).

	test(slice_initial_state_outside_support_negative_infinity, error(domain_error(target_support, [4.0]))) :-
		slice_sampler(truncated_exponential_target)::sample([4.0], _, []).

	% auxiliary predicates

	% Each chain is run inside a failure-driven loop (findall/3) so that the memory
	% used by the chain is reclaimed on backtracking (some backends don't reclaim
	% it while a single deterministic goal runs, making the cost of long running
	% tests grow faster than linearly), only keeping the samples (and acceptance
	% rate). Chains use different seeds. Several short independent chains started
	% from the same state are run and their samples pooled.
	pooled_samples(Sampler, InitialState, ChainCount, Seed, Options, Samples, Rate, Diagnostics) :-
		findall(
			Index-(ChainSamples-ChainRate-ChainDiagnostics),
			(	between(1, ChainCount, Index),
				ChainSeed is Seed * 1000 + Index,
				Sampler::sample(InitialState, Chain, [seed(ChainSeed)| Options]),
				Sampler::samples(Chain, ChainSamples),
				Sampler::acceptance_rate(Chain, ChainRate),
				Sampler::diagnostics(Chain, ChainDiagnostics)
			),
			Results
		),
		Results = [_-(_-_-Diagnostics)| _],
		pool_results(Results, Samples, Rates),
		sample::arithmetic_mean(Rates, Rate).

	independent_chains(Sampler, InitialStates, Seed, Options, ChainsSamples) :-
		length(InitialStates, Count),
		findall(
			ChainSamples,
			(	between(1, Count, Index),
				nth1(Index, InitialStates, InitialState),
				ChainSeed is Seed * 1000 + Index,
				Sampler::sample(InitialState, Chain, [seed(ChainSeed)| Options]),
				Sampler::samples(Chain, ChainSamples)
			),
			ChainsSamples
		).

	pool_results([], [], []).
	pool_results([_-(ChainSamples-ChainRate-_)| Results], Samples, [ChainRate| Rates]) :-
		pool_results(Results, RemainingSamples, Rates),
		append(ChainSamples, RemainingSamples, Samples).

	coordinate_chains([], _, []).
	coordinate_chains([Samples| ChainsSamples], Index, [Series| Chains]) :-
		chain_diagnostics::dimension_values(Samples, Index, Series),
		coordinate_chains(ChainsSamples, Index, Chains).

	moments(Samples, Index, Mean, Variance) :-
		chain_diagnostics::dimension_values(Samples, Index, Series),
		sample::arithmetic_mean(Series, Mean),
		sample::variance(Series, Variance).

	correlation_and_moments(Samples, Correlation, Mean1, Mean2, Variance1) :-
		chain_diagnostics::dimension_values(Samples, 1, Xs),
		chain_diagnostics::dimension_values(Samples, 2, Ys),
		sample::correlation(Xs, Ys, Correlation),
		sample::arithmetic_mean(Xs, Mean1),
		sample::arithmetic_mean(Ys, Mean2),
		sample::variance(Xs, Variance1).

	fraction_above(Samples, Index, Threshold, Fraction) :-
		length(Samples, Total),
		findall(x, (member(State, Samples), nth1(Index, State, Value), Value > Threshold), Matches),
		length(Matches, Count),
		Fraction is Count / Total.

:- end_object.
