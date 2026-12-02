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
		comment is 'Unit tests for the "gibbs_sampler" library. Statistical tests use fixed seeds and tolerances of several standard errors.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2
	]).

	:- uses(list, [
		length/2, member/2, memberchk/2, nth1/3
	]).

	cover(gibbs_sampler(_, _)).
	cover(gibbs_sampler(_)).

	% exact conditionals, coordinate-wise updates

	test(gibbs_correlated_normal_coordinatewise, true((abs(Correlation - 0.9) < 0.1, abs(Mean1) < 0.3, abs(Mean2) < 0.3, abs(Variance1 - 1.0) < 0.3, Rate =~= 1.0))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(6000), burn_in(300), seed(1)]),
		gibbs_sampler(correlated_normal_target)::acceptance_rate(Chain, Rate),
		correlation_and_moments(Chain, Correlation, Mean1, Mean2, Variance1).

	test(gibbs_standard_normal_any_dimension, true((abs(Mean1) < 0.1, abs(Mean3) < 0.1, abs(Variance2 - 1.0) < 0.15))) :-
		gibbs_sampler(standard_normal_target)::sample([5.0, -5.0, 5.0], Chain, [samples(4000), burn_in(50), seed(2)]),
		moments(Chain, 1, Mean1, _),
		moments(Chain, 2, _, Variance2),
		moments(Chain, 3, Mean3, _).

	test(gibbs_beta_binomial_target_blocks, true((abs(MeanP - 0.4) < 0.05, abs(MeanK - 4.0) < 0.4, memberchk(blocks([[1], [2]]), Diagnostics)))) :-
		gibbs_sampler(beta_binomial_target)::sample([0.5, 5], Chain, [samples(6000), burn_in(200), seed(3)]),
		gibbs_sampler(beta_binomial_target)::diagnostics(Chain, Diagnostics),
		moments(Chain, 1, MeanP, _),
		moments(Chain, 2, MeanK, _).

	test(gibbs_discrete_target, true((abs(Frequency0 - 0.318) < 0.05, abs(Frequency1 - 0.364) < 0.05, abs(Frequency2 - 0.318) < 0.05))) :-
		gibbs_sampler(discrete_pair_target)::sample([1, 1], Chain, [samples(8000), burn_in(100), seed(4)]),
		gibbs_sampler(discrete_pair_target)::samples(Chain, Samples),
		value_frequency(Samples, 1, 0, Frequency0),
		value_frequency(Samples, 1, 1, Frequency1),
		value_frequency(Samples, 1, 2, Frequency2).

	% blocked updates

	test(gibbs_blocked_joint_update, true((abs(Correlation - 0.9) < 0.05, abs(Mean1) < 0.1, abs(Variance1 - 1.0) < 0.1, memberchk(blocks([[1, 2]]), Diagnostics)))) :-
		gibbs_sampler(correlated_normal_target)::sample([3.0, -3.0], Chain, [samples(4000), burn_in(10), blocks([[1, 2]]), seed(5)]),
		gibbs_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics),
		correlation_and_moments(Chain, Correlation, Mean1, _, Variance1).

	test(gibbs_blocked_discrete_joint_update, true(abs(Frequency - 4.0/22.0) < 0.03)) :-
		gibbs_sampler(discrete_pair_target)::sample([1, 1], Chain, [samples(6000), burn_in(10), blocks([[1, 2]]), seed(6)]),
		gibbs_sampler(discrete_pair_target)::samples(Chain, Samples),
		pair_frequency(Samples, 0, 0, Frequency).

	test(gibbs_blocks_option_overrides_target_blocks, true((memberchk(blocks([[2], [1]]), Diagnostics), abs(MeanP - 0.4) < 0.06))) :-
		gibbs_sampler(beta_binomial_target)::sample([0.5, 5], Chain, [samples(6000), burn_in(200), blocks([[2], [1]]), seed(7)]),
		gibbs_sampler(beta_binomial_target)::diagnostics(Chain, Diagnostics),
		moments(Chain, 1, MeanP, _).

	test(gibbs_partial_blocks_leave_coordinates_unchanged, deterministic(Values == [7.0])) :-
		gibbs_sampler(standard_normal_target)::sample([0.0, 7.0], Chain, [samples(20), burn_in(5), blocks([[1]]), seed(8)]),
		gibbs_sampler(standard_normal_target)::samples(Chain, Samples),
		findall(Value, (member(State, Samples), nth1(2, State, Value)), Values0),
		sort(Values0, Values).

	% random scan

	test(gibbs_random_scan, true((abs(Correlation - 0.9) < 0.1, memberchk(scan(random), Diagnostics)))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(6000), burn_in(300), scan(random), seed(9)]),
		gibbs_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics),
		correlation_and_moments(Chain, Correlation, _, _, _).

	% Metropolis-within-Gibbs

	test(gibbs_metropolis_within_gibbs, true((abs(Correlation - 0.9) < 0.12, abs(Mean1) < 0.5, Rate > 0.3, Rate < 0.99, memberchk(conditionals(metropolis), Diagnostics), memberchk(final_log_density(_), Diagnostics)))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(10000), burn_in(500), conditionals(metropolis), step_size(1.0), seed(10)]),
		gibbs_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics),
		gibbs_sampler(correlated_normal_target)::acceptance_rate(Chain, Rate),
		correlation_and_moments(Chain, Correlation, Mean1, _, _).

	test(gibbs_metropolis_within_gibbs_blocks, true((abs(Correlation - 0.9) < 0.12, Rate > 0.2))) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(10000), burn_in(500), conditionals(metropolis), blocks([[1, 2]]), step_size([0.7, 0.7]), seed(11)]),
		gibbs_sampler(correlated_normal_target)::acceptance_rate(Chain, Rate),
		correlation_and_moments(Chain, Correlation, _, _, _).

	test(gibbs_metropolis_within_gibbs_truncated_support, true((abs(Mean - 0.8428) < 0.15, Rate < 1.0))) :-
		gibbs_sampler(truncated_exponential_target)::sample([1.0], Chain, [samples(4000), burn_in(300), conditionals(metropolis), step_size(1.5), seed(12)]),
		gibbs_sampler(truncated_exponential_target)::acceptance_rate(Chain, Rate),
		moments(Chain, 1, Mean, _).

	% reproducibility, chains, and streaming

	test(gibbs_seed_reproducible, deterministic(Samples1 == Samples2)) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, [samples(30), burn_in(5), seed(21)]),
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, [samples(30), burn_in(5), seed(21)]),
		gibbs_sampler(correlated_normal_target)::samples(Chain1, Samples1),
		gibbs_sampler(correlated_normal_target)::samples(Chain2, Samples2).

	test(gibbs_multiple_chains_converge, true((length(RHats, 2), RHats = [RHat1, RHat2], RHat1 < 1.1, RHat2 < 1.1))) :-
		gibbs_sampler(correlated_normal_target)::sample_chains([[-5.0, 5.0], [0.0, 0.0], [5.0, -5.0]], Chains, [samples(2000), burn_in(200), seed(13)]),
		chains_samples(Chains, ChainsSamples),
		chain_diagnostics::split_r_hats(ChainsSamples, RHats).

	test(gibbs_streaming, true((State = [_, _], Sample = [_, _]))) :-
		gibbs_sampler(correlated_normal_target)::start([0.0, 0.0], [burn_in(10), seed(14)], Stream0),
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

	moments(Chain, Index, Mean, Variance) :-
		gibbs_sampler(standard_normal_target)::samples(Chain, Samples),
		chain_diagnostics::dimension_values(Samples, Index, Series),
		sample::arithmetic_mean(Series, Mean),
		sample::variance(Series, Variance).

	correlation_and_moments(Chain, Correlation, Mean1, Mean2, Variance1) :-
		gibbs_sampler(standard_normal_target)::samples(Chain, Samples),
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

	chains_samples([], []).
	chains_samples([Chain| Chains], [Samples| ChainsSamples]) :-
		gibbs_sampler(standard_normal_target)::samples(Chain, Samples),
		chains_samples(Chains, ChainsSamples).

:- end_object.
