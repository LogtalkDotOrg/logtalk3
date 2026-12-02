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

	:- uses(list, [
		length/2, memberchk/2
	]).

	cover(metropolis_hastings_sampler(_, _)).
	cover(metropolis_hastings_sampler(_)).
	cover(metropolis_hastings_common).

	% random walk kernel

	test(mh_random_walk_standard_normal, true((abs(Mean) < 0.25, abs(Variance - 1.0) < 0.35, Rate > 0.3, Rate < 0.65))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain, [samples(4000), burn_in(500), step_size(2.4), seed(1)]),
		metropolis_hastings_sampler(standard_normal_target)::acceptance_rate(Chain, Rate),
		moments(Chain, 1, Mean, Variance).

	test(mh_random_walk_correlated_normal, true((abs(Correlation - 0.9) < 0.12, abs(Mean1) < 0.4, abs(Mean2) < 0.4))) :-
		metropolis_hastings_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(8000), burn_in(500), step_size(0.8), seed(2)]),
		metropolis_hastings_sampler(correlated_normal_target)::samples(Chain, Samples),
		chain_diagnostics::dimension_values(Samples, 1, Xs),
		chain_diagnostics::dimension_values(Samples, 2, Ys),
		sample::correlation(Xs, Ys, Correlation),
		sample::arithmetic_mean(Xs, Mean1),
		sample::arithmetic_mean(Ys, Mean2).

	test(mh_random_walk_per_coordinate_step_size, true((memberchk(step_size([0.5, 1.5]), Diagnostics), abs(Mean) < 0.5))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0, 0.0], Chain, [samples(3000), burn_in(300), step_size([0.5, 1.5]), seed(3)]),
		metropolis_hastings_sampler(standard_normal_target)::diagnostics(Chain, Diagnostics),
		moments(Chain, 2, Mean, _).

	test(mh_random_walk_uniform_noise, true((abs(Mean) < 0.3, abs(Variance - 1.0) < 0.4))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain, [samples(4000), burn_in(500), step_size(3.0), proposal_distribution(uniform), seed(4)]),
		moments(Chain, 1, Mean, Variance).

	test(mh_random_walk_student_t_noise, true((abs(Mean) < 0.3, abs(Variance - 1.0) < 0.4))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain, [samples(4000), burn_in(500), step_size(1.5), proposal_distribution(student_t(3)), seed(5)]),
		moments(Chain, 1, Mean, Variance).

	test(mh_random_walk_truncated_support, true((all_between(Samples, 0.0, 3.0), abs(Mean - 0.8428) < 0.15, Rate < 1.0))) :-
		metropolis_hastings_sampler(truncated_exponential_target)::sample([1.0], Chain, [samples(4000), burn_in(300), step_size(1.5), seed(6)]),
		metropolis_hastings_sampler(truncated_exponential_target)::samples(Chain, Samples),
		metropolis_hastings_sampler(truncated_exponential_target)::acceptance_rate(Chain, Rate),
		moments(Chain, 1, Mean, _).

	% independent kernel

	test(mh_independent_bimodal, true((abs(Mean) < 0.8, Fraction > 0.35, Fraction < 0.65))) :-
		metropolis_hastings_sampler(gaussian_mixture_target)::sample([0.0], Chain, [samples(6000), burn_in(500), kernel(independent), step_size(4.0), seed(7)]),
		metropolis_hastings_sampler(gaussian_mixture_target)::samples(Chain, Samples),
		positive_fraction(Samples, Fraction),
		moments(Chain, 1, Mean, _).

	test(mh_independent_proposal_center, true((memberchk(proposal_center([1.0]), Diagnostics), abs(Mean) < 0.8))) :-
		metropolis_hastings_sampler(gaussian_mixture_target)::sample([1.0], Chain, [samples(3000), burn_in(300), kernel(independent), step_size(4.0), proposal_center([1.0]), seed(8)]),
		metropolis_hastings_sampler(gaussian_mixture_target)::diagnostics(Chain, Diagnostics),
		moments(Chain, 1, Mean, _).

	% MALA kernel

	test(mh_mala_standard_normal, true((abs(Mean) < 0.25, abs(Variance - 1.0) < 0.3, Rate > 0.7))) :-
		metropolis_hastings_sampler(standard_normal_target)::sample([0.0], Chain, [samples(4000), burn_in(300), kernel(mala), step_size(1.0), seed(9)]),
		metropolis_hastings_sampler(standard_normal_target)::acceptance_rate(Chain, Rate),
		moments(Chain, 1, Mean, Variance).

	test(mh_mala_banana, true((abs(MeanY) < 0.8, abs(MeanX) < 0.9, memberchk(kernel(mala), Diagnostics)))) :-
		metropolis_hastings_sampler(banana_target)::sample([0.0, 0.0], Chain, [samples(6000), burn_in(500), kernel(mala), step_size(0.6), seed(10)]),
		metropolis_hastings_sampler(banana_target)::diagnostics(Chain, Diagnostics),
		moments(Chain, 1, MeanX, _),
		moments(Chain, 2, MeanY, _).

	test(mh_mala_non_differentiable_target, error(domain_error(differentiable_target, gaussian_mixture_target))) :-
		metropolis_hastings_sampler(gaussian_mixture_target)::sample([0.0], _, [kernel(mala), samples(10)]).

	test(mh_mala_initial_state_outside_support, error(domain_error(target_support, [5.0]))) :-
		metropolis_hastings_sampler(truncated_exponential_target)::sample([5.0], _, [kernel(mala), samples(10)]).

	% custom proposals

	test(mh_custom_symmetric_discrete, true((abs(Frequency0 - 0.318) < 0.07, abs(Frequency1 - 0.364) < 0.07, abs(Frequency2 - 0.318) < 0.07, memberchk(kernel(custom), Diagnostics)))) :-
		metropolis_hastings_sampler(discrete_pair_target)::sample([1, 1], Chain, [samples(8000), burn_in(300), proposal(integer_walk_proposal), seed(11)]),
		metropolis_hastings_sampler(discrete_pair_target)::samples(Chain, Samples),
		metropolis_hastings_sampler(discrete_pair_target)::diagnostics(Chain, Diagnostics),
		value_frequency(Samples, 1, 0, Frequency0),
		value_frequency(Samples, 1, 1, Frequency1),
		value_frequency(Samples, 1, 2, Frequency2).

	test(mh_custom_asymmetric_proposal_ratio, true((abs(Mean - 1.0) < 0.2, abs(Variance - 1.0) < 0.4))) :-
		metropolis_hastings_sampler(exponential_target)::sample([1.0], Chain, [samples(8000), burn_in(500), proposal(log_walk_proposal), seed(12)]),
		moments(Chain, 1, Mean, Variance).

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
		metropolis_hastings_sampler(standard_normal_target)::sample_chains([[-5.0], [0.0], [5.0]], Chains, [samples(2000), burn_in(500), step_size(2.4), seed(13)]),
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

	moments(Chain, Index, Mean, Variance) :-
		metropolis_hastings_sampler(standard_normal_target)::samples(Chain, Samples),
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
	chains_series([Chain| Chains], [Series| ChainsSeries]) :-
		metropolis_hastings_sampler(standard_normal_target)::samples(Chain, Samples),
		chain_diagnostics::dimension_values(Samples, 1, Series),
		chains_series(Chains, ChainsSeries).

	stream_samples(0, Stream, Stream, []) :-
		!.
	stream_samples(Count, Stream0, Stream, [Sample| Samples]) :-
		metropolis_hastings_sampler(standard_normal_target)::next_sample(Stream0, Stream1, Sample),
		Remaining is Count - 1,
		stream_samples(Remaining, Stream1, Stream, Samples).

:- end_object.
