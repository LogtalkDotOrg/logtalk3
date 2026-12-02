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
		comment is 'Unit tests for the "metropolis_hastings_sampler" library. Statistical tests use fixed seeds and tolerances of several standard errors.'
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

	cover(metropolis_hastings_sampler(_, _)).
	cover(metropolis_hastings_sampler(_)).
	cover(metropolis_hastings_common).

	% random walk kernel

	test(mh_random_walk_standard_normal, true((abs(Mean) < 0.25, abs(Variance - 1.0) < 0.35, Rate > 0.3, Rate < 0.65))) :-
		pooled_samples(metropolis_hastings_sampler(standard_normal_target), [0.0], 8, 1, [samples(500), burn_in(100), step_size(2.4)], Samples, Rate, _),
		moments(Samples, 1, Mean, Variance).

	test(mh_random_walk_correlated_normal, true((abs(Correlation - 0.9) < 0.12, abs(Mean1) < 0.4, abs(Mean2) < 0.4))) :-
		pooled_samples(metropolis_hastings_sampler(correlated_normal_target), [0.0, 0.0], 10, 2, [samples(800), burn_in(200), step_size(0.8)], Samples, _, _),
		chain_diagnostics::dimension_values(Samples, 1, Xs),
		chain_diagnostics::dimension_values(Samples, 2, Ys),
		sample::correlation(Xs, Ys, Correlation),
		sample::arithmetic_mean(Xs, Mean1),
		sample::arithmetic_mean(Ys, Mean2).

	test(mh_random_walk_per_coordinate_step_size, true((memberchk(step_size([0.5, 1.5]), Diagnostics), abs(Mean) < 0.5))) :-
		pooled_samples(metropolis_hastings_sampler(standard_normal_target), [0.0, 0.0], 6, 3, [samples(500), burn_in(100), step_size([0.5, 1.5])], Samples, _, Diagnostics),
		moments(Samples, 2, Mean, _).

	test(mh_random_walk_uniform_noise, true((abs(Mean) < 0.3, abs(Variance - 1.0) < 0.4))) :-
		pooled_samples(metropolis_hastings_sampler(standard_normal_target), [0.0], 8, 4, [samples(500), burn_in(100), step_size(3.0), proposal_distribution(uniform)], Samples, _, _),
		moments(Samples, 1, Mean, Variance).

	test(mh_random_walk_student_t_noise, true((abs(Mean) < 0.3, abs(Variance - 1.0) < 0.4))) :-
		pooled_samples(metropolis_hastings_sampler(standard_normal_target), [0.0], 8, 5, [samples(500), burn_in(100), step_size(1.5), proposal_distribution(student_t(3))], Samples, _, _),
		moments(Samples, 1, Mean, Variance).

	test(mh_random_walk_truncated_support, true((all_between(Samples, 0.0, 3.0), abs(Mean - 0.8428) < 0.15, Rate < 1.0))) :-
		pooled_samples(metropolis_hastings_sampler(truncated_exponential_target), [1.0], 8, 6, [samples(500), burn_in(100), step_size(1.5)], Samples, Rate, _),
		moments(Samples, 1, Mean, _).

	% independent kernel

	test(mh_independent_bimodal, true((abs(Mean) < 0.8, Fraction > 0.35, Fraction < 0.65))) :-
		pooled_samples(metropolis_hastings_sampler(gaussian_mixture_target), [0.0], 12, 7, [samples(500), burn_in(100), kernel(independent), step_size(4.0)], Samples, _, _),
		positive_fraction(Samples, Fraction),
		moments(Samples, 1, Mean, _).

	test(mh_independent_proposal_center, true((memberchk(proposal_center([1.0]), Diagnostics), abs(Mean) < 0.8))) :-
		pooled_samples(metropolis_hastings_sampler(gaussian_mixture_target), [1.0], 6, 8, [samples(500), burn_in(100), kernel(independent), step_size(4.0), proposal_center([1.0])], Samples, _, Diagnostics),
		moments(Samples, 1, Mean, _).

	% MALA kernel

	test(mh_mala_standard_normal, true((abs(Mean) < 0.25, abs(Variance - 1.0) < 0.3, Rate > 0.7))) :-
		pooled_samples(metropolis_hastings_sampler(standard_normal_target), [0.0], 8, 9, [samples(500), burn_in(100), kernel(mala), step_size(1.0)], Samples, Rate, _),
		moments(Samples, 1, Mean, Variance).

	test(mh_mala_banana, true((abs(MeanY) < 0.8, abs(MeanX) < 0.9, memberchk(kernel(mala), Diagnostics)))) :-
		pooled_samples(metropolis_hastings_sampler(banana_target), [0.0, 0.0], 10, 10, [samples(600), burn_in(200), kernel(mala), step_size(0.6)], Samples, _, Diagnostics),
		moments(Samples, 1, MeanX, _),
		moments(Samples, 2, MeanY, _).

	test(mh_mala_non_differentiable_target, error(domain_error(differentiable_target, gaussian_mixture_target))) :-
		metropolis_hastings_sampler(gaussian_mixture_target)::sample([0.0], _, [kernel(mala), samples(10)]).

	test(mh_mala_initial_state_outside_support, error(domain_error(target_support, [5.0]))) :-
		metropolis_hastings_sampler(truncated_exponential_target)::sample([5.0], _, [kernel(mala), samples(10)]).

	% custom proposals

	test(mh_custom_symmetric_discrete, true((abs(Frequency0 - 0.318) < 0.07, abs(Frequency1 - 0.364) < 0.07, abs(Frequency2 - 0.318) < 0.07, memberchk(kernel(custom), Diagnostics)))) :-
		pooled_samples(metropolis_hastings_sampler(discrete_pair_target), [1, 1], 16, 11, [samples(500), burn_in(100), proposal(integer_walk_proposal)], Samples, _, Diagnostics),
		value_frequency(Samples, 1, 0, Frequency0),
		value_frequency(Samples, 1, 1, Frequency1),
		value_frequency(Samples, 1, 2, Frequency2).

	test(mh_custom_asymmetric_proposal_ratio, true((abs(Mean - 1.0) < 0.2, abs(Variance - 1.0) < 0.4))) :-
		pooled_samples(metropolis_hastings_sampler(exponential_target), [1.0], 16, 12, [samples(500), burn_in(100), proposal(log_walk_proposal)], Samples, _, _),
		moments(Samples, 1, Mean, Variance).

	% reproducibility

	test(mh_seed_reproducible, deterministic(Samples1 == Samples2)) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain1, [samples(50), burn_in(10), seed(21)]),
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain2, [samples(50), burn_in(10), seed(21)]),
		metropolis_hastings_sampler(standard_normal_target)::samples(Chain1, Samples1),
		metropolis_hastings_sampler(standard_normal_target)::samples(Chain2, Samples2).

	test(mh_seed_different, deterministic(Samples1 \== Samples2)) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain1, [samples(50), burn_in(10), seed(21)]),
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain2, [samples(50), burn_in(10), seed(22)]),
		metropolis_hastings_sampler(standard_normal_target)::samples(Chain1, Samples1),
		metropolis_hastings_sampler(standard_normal_target)::samples(Chain2, Samples2).

	test(mh_explicit_random_generator, deterministic(Samples1 == Samples2)) :-
		metropolis_hastings_sampler(standard_normal_target, random(xoshiro128pp))::sample([0.0], Chain1, [samples(30), burn_in(10), seed(5)]),
		metropolis_hastings_sampler(standard_normal_target, random(xoshiro128pp))::sample([0.0], Chain2, [samples(30), burn_in(10), seed(5)]),
		metropolis_hastings_sampler(standard_normal_target, random(xoshiro128pp))::samples(Chain1, Samples1),
		metropolis_hastings_sampler(standard_normal_target, random(xoshiro128pp))::samples(Chain2, Samples2).

	% multiple chains and streaming

	test(mh_multiple_chains_converge, true((RHat < 1.1, length(Chains, 3)))) :-
		independent_chains(metropolis_hastings_sampler(standard_normal_target), [[-5.0], [0.0], [5.0]], 13, [samples(2000), burn_in(500), step_size(2.4)], Chains),
		chains_series(Chains, ChainsSeries),
		chain_diagnostics::split_r_hat(ChainsSeries, RHat).

	test(mh_streaming, true((length(Samples, 200), Rate > 0.2, Rate < 0.9))) :-
		metropolis_hastings_sampler(standard_normal_target)::start([0.0], [burn_in(100), step_size(2.4), seed(14)], Stream0),
		stream_samples(200, Stream0, Stream, Samples),
		metropolis_hastings_sampler(standard_normal_target)::stream_diagnostics(Stream, Diagnostics),
		memberchk(acceptance_rate(Rate), Diagnostics).

	% chain and diagnostics

	test(mh_chain_diagnostics, true((memberchk(sampler(metropolis_hastings_sampler), Diagnostics), memberchk(kernel(random_walk), Diagnostics), memberchk(dimension(2), Diagnostics), memberchk(final_log_density(LogDensity), Diagnostics), float(LogDensity)))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0, 1.0], Chain, [samples(20), burn_in(5), seed(15)]),
		metropolis_hastings_sampler(standard_normal_target)::diagnostics(Chain, Diagnostics).

	test(mh_valid_chain, true) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain, [samples(20), burn_in(5), seed(15)]),
		metropolis_hastings_sampler(standard_normal_target)::valid_chain(Chain).

	test(mh_summary_effective_sample_size, true((ESS > 100.0, ESS < 4000.0, abs(Mean) < 0.3))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain, [samples(2000), burn_in(200), step_size(2.4), seed(16)]),
		metropolis_hastings_sampler(standard_normal_target)::summary(Chain, [summary(1, Mean, _, ESS, _)]).

	% options and errors

	test(mh_invalid_kernel, error(domain_error(option, kernel(foo)))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], _, [kernel(foo)]).

	test(mh_invalid_step_size_zero, error(domain_error(option, step_size(0)))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], _, [step_size(0)]).

	test(mh_invalid_step_size_list, error(domain_error(option, step_size([1.0, -1.0])))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0, 0.0], _, [step_size([1.0, -1.0])]).

	test(mh_step_size_dimension_mismatch, error(domain_error(step_size_dimension, 1))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], _, [step_size([1.0, 2.0])]).

	test(mh_invalid_proposal_distribution, error(domain_error(option, proposal_distribution(student_t(0))))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], _, [proposal_distribution(student_t(0))]).

	test(mh_invalid_proposal_center, error(domain_error(option, proposal_center([])))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], _, [kernel(independent), proposal_center([])]).

	test(mh_proposal_center_dimension_mismatch, error(domain_error(proposal_center_dimension, 1))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], _, [kernel(independent), proposal_center([0.0, 0.0])]).

	test(mh_initial_state_outside_support_failure, error(domain_error(target_support, [-1.0]))) :-
		metropolis_hastings_sampler(truncated_exponential_target)::sample([-1.0], _, [samples(10)]).

	test(mh_initial_state_outside_support_negative_infinity, error(domain_error(target_support, [4.0]))) :-
		metropolis_hastings_sampler(truncated_exponential_target)::sample([4.0], _, [samples(10)]).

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

	% one chain per initial state returned as a list of chains (each a list of samples)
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

	all_between([], _, _).
	all_between([[Value]| Samples], Lower, Upper) :-
		Value >= Lower,
		Value =< Upper,
		all_between(Samples, Lower, Upper).

	positive_fraction(Samples, Fraction) :-
		length(Samples, Total),
		findall(x, (list::member([Value], Samples), Value > 0.0), Positives),
		length(Positives, Count),
		Fraction is Count / Total.

	value_frequency(Samples, Index, Value, Frequency) :-
		length(Samples, Total),
		findall(x, (list::member(State, Samples), list::nth1(Index, State, Value)), Matches),
		length(Matches, Count),
		Frequency is Count / Total.

	chains_series([], []).
	chains_series([Samples| ChainsSamples], [Series| ChainsSeries]) :-
		chain_diagnostics::dimension_values(Samples, 1, Series),
		chains_series(ChainsSamples, ChainsSeries).

	stream_samples(0, Stream, Stream, []) :-
		!.
	stream_samples(Count, Stream0, Stream, [Sample| Samples]) :-
		metropolis_hastings_sampler(standard_normal_target)::next_sample(Stream0, Stream1, Sample),
		Remaining is Count - 1,
		stream_samples(Remaining, Stream1, Stream, Samples).

:- end_object.
