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
		date is 2026-12-03,
		comment is 'Unit tests for the "gibbs_sampler" library. Statistical tests use fixed seeds and tolerances of several standard errors.'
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

	cover(gibbs_sampler(_, _)).
	cover(gibbs_sampler(_)).

	% exact conditionals, coordinate-wise updates

	test(gibbs_correlated_normal_coordinatewise, true((abs(Correlation - 0.9) < 0.1, abs(Mean1) < 0.3, abs(Mean2) < 0.3, abs(Variance1 - 1.0) < 0.3, Rate =~= 1.0))) :-
		pooled_samples(gibbs_sampler(correlated_normal_target), [0.0, 0.0], 10, 1, [samples(600), burn_in(50)], Samples, Rate, _),
		correlation_and_moments(Samples, Correlation, Mean1, Mean2, Variance1).

	test(gibbs_standard_normal_any_dimension, true((abs(Mean1) < 0.1, abs(Mean3) < 0.1, abs(Variance2 - 1.0) < 0.15))) :-
		pooled_samples(gibbs_sampler(standard_normal_target), [5.0, -5.0, 5.0], 8, 2, [samples(500), burn_in(20)], Samples, _, _),
		moments(Samples, 1, Mean1, _),
		moments(Samples, 2, _, Variance2),
		moments(Samples, 3, Mean3, _).

	test(gibbs_beta_binomial_target_blocks, true((abs(MeanP - 0.4) < 0.05, abs(MeanK - 4.0) < 0.4, memberchk(blocks([[1], [2]]), Diagnostics)))) :-
		pooled_samples(gibbs_sampler(beta_binomial_target), [0.5, 5], 40, 3, [samples(150), burn_in(20)], Samples, _, Diagnostics),
		moments(Samples, 1, MeanP, _),
		moments(Samples, 2, MeanK, _).

	test(gibbs_discrete_target, true((abs(Frequency0 - 0.318) < 0.05, abs(Frequency1 - 0.364) < 0.05, abs(Frequency2 - 0.318) < 0.05))) :-
		pooled_samples(gibbs_sampler(discrete_pair_target), [1, 1], 16, 4, [samples(500), burn_in(20)], Samples, _, _),
		value_frequency(Samples, 1, 0, Frequency0),
		value_frequency(Samples, 1, 1, Frequency1),
		value_frequency(Samples, 1, 2, Frequency2).

	% blocked updates

	test(gibbs_blocked_joint_update, true((abs(Correlation - 0.9) < 0.05, abs(Mean1) < 0.1, abs(Variance1 - 1.0) < 0.1, memberchk(blocks([[1, 2]]), Diagnostics)))) :-
		pooled_samples(gibbs_sampler(correlated_normal_target), [3.0, -3.0], 8, 5, [samples(500), burn_in(10), blocks([[1, 2]])], Samples, _, Diagnostics),
		correlation_and_moments(Samples, Correlation, Mean1, _, Variance1).

	test(gibbs_blocked_discrete_joint_update, true(abs(Frequency - 4.0/22.0) < 0.03)) :-
		pooled_samples(gibbs_sampler(discrete_pair_target), [1, 1], 12, 6, [samples(500), burn_in(10), blocks([[1, 2]])], Samples, _, _),
		pair_frequency(Samples, 0, 0, Frequency).

	test(gibbs_blocks_option_overrides_target_blocks, true((memberchk(blocks([[2], [1]]), Diagnostics), abs(MeanP - 0.4) < 0.06))) :-
		pooled_samples(gibbs_sampler(beta_binomial_target), [0.5, 5], 40, 7, [samples(150), burn_in(20), blocks([[2], [1]])], Samples, _, Diagnostics),
		moments(Samples, 1, MeanP, _).

	test(gibbs_partial_blocks_leave_coordinates_unchanged, deterministic(Values == [7.0])) :-
		gibbs_sampler(standard_normal_target)::sample([0.0, 7.0], Chain, [samples(20), burn_in(5), blocks([[1]]), seed(8)]),
		gibbs_sampler(standard_normal_target)::samples(Chain, Samples),
		findall(Value, (member(State, Samples), nth1(2, State, Value)), Values0),
		sort(Values0, Values).

	% random scan

	test(gibbs_random_scan, true((abs(Correlation - 0.9) < 0.1, memberchk(scan(random), Diagnostics)))) :-
		pooled_samples(gibbs_sampler(correlated_normal_target), [0.0, 0.0], 10, 9, [samples(600), burn_in(50), scan(random)], Samples, _, Diagnostics),
		correlation_and_moments(Samples, Correlation, _, _, _).

	% Metropolis-within-Gibbs

	test(gibbs_metropolis_within_gibbs, true((abs(Correlation - 0.9) < 0.12, abs(Mean1) < 0.5, Rate > 0.3, Rate < 0.99, memberchk(conditionals(metropolis), Diagnostics), memberchk(final_log_density(_), Diagnostics)))) :-
		pooled_samples(gibbs_sampler(correlated_normal_target), [0.0, 0.0], 20, 10, [samples(500), burn_in(100), conditionals(metropolis), step_size(1.0)], Samples, Rate, Diagnostics),
		correlation_and_moments(Samples, Correlation, Mean1, _, _).

	test(gibbs_metropolis_within_gibbs_blocks, true((abs(Correlation - 0.9) < 0.12, Rate > 0.2))) :-
		pooled_samples(gibbs_sampler(correlated_normal_target), [0.0, 0.0], 20, 11, [samples(500), burn_in(100), conditionals(metropolis), blocks([[1, 2]]), step_size([0.7, 0.7])], Samples, Rate, _),
		correlation_and_moments(Samples, Correlation, _, _, _).

	test(gibbs_metropolis_within_gibbs_truncated_support, true((abs(Mean - 0.8428) < 0.15, Rate < 1.0))) :-
		pooled_samples(gibbs_sampler(truncated_exponential_target), [1.0], 8, 12, [samples(500), burn_in(100), conditionals(metropolis), step_size(1.5)], Samples, Rate, _),
		moments(Samples, 1, Mean, _).

	% reproducibility, chains, and streaming

	test(gibbs_seed_reproducible, deterministic(Samples1 == Samples2)) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, [samples(30), burn_in(5), seed(21)]),
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, [samples(30), burn_in(5), seed(21)]),
		gibbs_sampler(correlated_normal_target)::samples(Chain1, Samples1),
		gibbs_sampler(correlated_normal_target)::samples(Chain2, Samples2).

	test(gibbs_multiple_chains_converge, true((length(RHats, 2), RHats = [RHat1, RHat2], RHat1 < 1.1, RHat2 < 1.1))) :-
		independent_chains(gibbs_sampler(correlated_normal_target), [[-5.0, 5.0], [0.0, 0.0], [5.0, -5.0]], 13, [samples(2000), burn_in(200)], ChainsSamples),
		chain_diagnostics::split_r_hats(ChainsSamples, RHats).

	test(gibbs_streaming, true((State = [_, _], Sample = [_, _]))) :-
		gibbs_sampler(correlated_normal_target)::start([0.0, 0.0], Stream0, [burn_in(10), seed(14)]),
		gibbs_sampler(correlated_normal_target)::next_sample(Stream0, Stream1, State),
		gibbs_sampler(correlated_normal_target)::next_sample(Stream1, _, Sample).

	test(gibbs_valid_chain, true) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(20), burn_in(5), seed(15)]),
		gibbs_sampler(correlated_normal_target)::valid_chain(Chain).

	test(gibbs_explicit_random_generator, deterministic(Samples1 == Samples2)) :-
		gibbs_sampler(correlated_normal_target, random(xoshiro128pp))::sample([0.0, 0.0], Chain1, [samples(20), burn_in(5), seed(16)]),
		gibbs_sampler(correlated_normal_target, random(xoshiro128pp))::sample([0.0, 0.0], Chain2, [samples(20), burn_in(5), seed(16)]),
		gibbs_sampler(correlated_normal_target, random(xoshiro128pp))::samples(Chain1, Samples1),
		gibbs_sampler(correlated_normal_target, random(xoshiro128pp))::samples(Chain2, Samples2).

	% options and errors

	test(gibbs_invalid_scan, error(domain_error(option, scan(foo)))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [scan(foo)]).

	test(gibbs_invalid_conditionals, error(domain_error(option, conditionals(foo)))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [conditionals(foo)]).

	test(gibbs_invalid_step_size, error(domain_error(option, step_size(-1)))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [step_size(-1)]).

	test(gibbs_invalid_blocks_option, error(domain_error(option, blocks(foo)))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [blocks(foo)]).

	test(gibbs_invalid_blocks_empty_block, error(domain_error(option, blocks([[1], []])))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [blocks([[1], []])]).

	test(gibbs_blocks_out_of_range, error(domain_error(blocks, [[1], [3]]))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [blocks([[1], [3]])]).

	test(gibbs_target_blocks_out_of_range, error(domain_error(blocks, [[1], [2]]))) :-
		gibbs_sampler(beta_binomial_target)::sample([0.5], _, []).

	test(gibbs_conditional_sampling_failure, error(domain_error(conditional_sample, [1]))) :-
		gibbs_sampler(discrete_pair_target)::sample([0.5, 0.5], _, [samples(5), burn_in(0)]).

	test(gibbs_exact_conditionals_not_supported, error(domain_error(conditional_target, truncated_exponential_target))) :-
		gibbs_sampler(truncated_exponential_target)::sample([1.0], _, [samples(5)]).

	test(gibbs_metropolis_initial_state_outside_support, error(domain_error(target_support, [-1.0]))) :-
		gibbs_sampler(truncated_exponential_target)::sample([-1.0], _, [conditionals(metropolis)]).

	test(gibbs_step_size_dimension_mismatch, error(domain_error(step_size_dimension, 2))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [conditionals(metropolis), step_size([1.0])]).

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

	value_frequency(Samples, Index, Value, Frequency) :-
		length(Samples, Total),
		findall(x, (member(State, Samples), nth1(Index, State, Value)), Matches),
		length(Matches, Count),
		Frequency is Count / Total.

	pair_frequency(Samples, X, Y, Frequency) :-
		length(Samples, Total),
		findall(x, member([X, Y], Samples), Matches),
		length(Matches, Count),
		Frequency is Count / Total.

:- end_object.
