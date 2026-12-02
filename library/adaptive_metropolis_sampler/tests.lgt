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
		comment is 'Unit tests for the "adaptive_metropolis_sampler" library, including cross-sampler comparison tests. Statistical tests use fixed seeds and tolerances of several standard errors.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2
	]).

	:- uses(list, [
		length/2, member/2, memberchk/2, nth1/3
	]).

	cover(adaptive_metropolis_sampler(_, _)).
	cover(adaptive_metropolis_sampler(_)).

	% Haario adaptive Metropolis

	test(am_haario_learns_covariance, true((abs(Variance - 2.832) < 1.0, Correlation > 0.8, Correlation < 0.97, abs(Variance2 - Variance) < 0.8, memberchk(adaptation(haario), Diagnostics)))) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(2000), burn_in(2000), step_size(0.05), seed(1)]),
		adaptive_metropolis_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics),
		memberchk(proposal_covariance([[Variance, Covariance], [_, Variance2]]), Diagnostics),
		Correlation is Covariance / sqrt(Variance * Variance2).

	test(am_haario_improves_poorly_scaled_random_walk, true((AdaptiveESS > 3.0 * PlainESS, AdaptiveRate > 0.1, AdaptiveRate < 0.6))) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], AdaptiveChain, [samples(2000), burn_in(1500), step_size(0.05), seed(2)]),
		metropolis_hastings_sampler(correlated_normal_target)::sample([0.0, 0.0], PlainChain, [samples(2000), burn_in(1500), step_size(0.05), seed(2)]),
		adaptive_metropolis_sampler(correlated_normal_target)::acceptance_rate(AdaptiveChain, AdaptiveRate),
		adaptive_metropolis_sampler(correlated_normal_target)::summary(AdaptiveChain, [summary(1, _, _, AdaptiveESS, _)| _]),
		metropolis_hastings_sampler(correlated_normal_target)::summary(PlainChain, [summary(1, _, _, PlainESS, _)| _]).

	test(am_haario_correlated_normal_moments, true((abs(Correlation - 0.9) < 0.1, abs(Mean1) < 0.35, abs(Mean2) < 0.35))) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(6000), burn_in(1500), step_size(0.5), seed(3)]),
		correlation_and_means(Chain, Correlation, Mean1, Mean2).

	test(am_haario_banana, true((abs(MeanX) < 1.0, abs(MeanY) < 1.0))) :-
		adaptive_metropolis_sampler(banana_target)::sample([0.0, 0.0], Chain, [samples(8000), burn_in(2000), step_size(0.5), seed(4)]),
		moments(Chain, 1, MeanX, _),
		moments(Chain, 2, MeanY, _).

	test(am_haario_truncated_support, true((all_between(Samples, 0.0, 3.0), abs(Mean - 0.8428) < 0.15))) :-
		adaptive_metropolis_sampler(truncated_exponential_target)::sample([1.0], Chain, [samples(4000), burn_in(1000), step_size(1.0), seed(5)]),
		adaptive_metropolis_sampler(truncated_exponential_target)::samples(Chain, Samples),
		moments(Chain, 1, Mean, _).

	test(am_haario_adaptation_stops_after_burn_in, true(memberchk(chain_length(1001), Diagnostics))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], Chain, [samples(500), burn_in(1000), seed(6)]),
		adaptive_metropolis_sampler(standard_normal_target)::diagnostics(Chain, Diagnostics).

	test(am_haario_adapt_during_sampling, true(memberchk(chain_length(1501), Diagnostics))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], Chain, [samples(500), burn_in(1000), adapt_during_sampling(true), seed(6)]),
		adaptive_metropolis_sampler(standard_normal_target)::diagnostics(Chain, Diagnostics).

	test(am_haario_no_burn_in_no_adaptation, true((memberchk(chain_length(1), Diagnostics), memberchk(proposal_covariance([[Variance]]), Diagnostics), Variance =~= 0.0025))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], Chain, [samples(100), burn_in(0), step_size(0.05), seed(7)]),
		adaptive_metropolis_sampler(standard_normal_target)::diagnostics(Chain, Diagnostics).

	% robust adaptive Metropolis

	test(am_ram_acceptance_rate_and_moments, true((Rate > 0.15, Rate < 0.35, abs(Correlation - 0.9) < 0.12, abs(Mean1) < 0.4, memberchk(adaptation(ram), Diagnostics)))) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(6000), burn_in(3000), step_size(0.05), adaptation(ram), seed(8)]),
		adaptive_metropolis_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics),
		adaptive_metropolis_sampler(correlated_normal_target)::acceptance_rate(Chain, Rate),
		correlation_and_means(Chain, Correlation, Mean1, _).

	test(am_ram_custom_target_acceptance, true((Rate > 0.3, Rate < 0.6))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0, 0.0], Chain, [samples(3000), burn_in(3000), step_size(0.05), adaptation(ram), target_acceptance(0.44), seed(9)]),
		adaptive_metropolis_sampler(standard_normal_target)::acceptance_rate(Chain, Rate).

	test(am_ram_truncated_support, true((all_between(Samples, 0.0, 3.0), abs(Mean - 0.8428) < 0.15))) :-
		adaptive_metropolis_sampler(truncated_exponential_target)::sample([1.0], Chain, [samples(4000), burn_in(1000), adaptation(ram), seed(10)]),
		adaptive_metropolis_sampler(truncated_exponential_target)::samples(Chain, Samples),
		moments(Chain, 1, Mean, _).

	test(am_ram_frozen_after_burn_in, true(Factor1 == Factor2)) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], Chain1, [samples(10), burn_in(200), adaptation(ram), seed(11)]),
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], Chain2, [samples(300), burn_in(200), adaptation(ram), seed(11)]),
		adaptive_metropolis_sampler(standard_normal_target)::diagnostics(Chain1, Diagnostics1),
		adaptive_metropolis_sampler(standard_normal_target)::diagnostics(Chain2, Diagnostics2),
		memberchk(proposal_cholesky_factor(Factor1), Diagnostics1),
		memberchk(proposal_cholesky_factor(Factor2), Diagnostics2).

	% global scale adaptation

	test(am_scaling_acceptance_rate, true((Rate > 0.15, Rate < 0.35, abs(Mean) < 0.3, memberchk(adaptation(scaling), Diagnostics), memberchk(proposal_scale(Scale), Diagnostics), Scale > 1.0))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], Chain, [samples(4000), burn_in(2500), step_size(0.05), adaptation(scaling), seed(12)]),
		adaptive_metropolis_sampler(standard_normal_target)::diagnostics(Chain, Diagnostics),
		adaptive_metropolis_sampler(standard_normal_target)::acceptance_rate(Chain, Rate),
		moments(Chain, 1, Mean, _).

	test(am_scaling_adapt_during_sampling, true(memberchk(adapt_during_sampling(true), Diagnostics))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], Chain, [samples(200), burn_in(100), adaptation(scaling), adapt_during_sampling(true), seed(13)]),
		adaptive_metropolis_sampler(standard_normal_target)::diagnostics(Chain, Diagnostics).

	% cross-sampler comparison on the same target

	test(am_cross_sampler_comparison, true(forall(member(Sampler, [adaptive_haario, adaptive_ram, adaptive_scaling, metropolis_hastings, metropolis_hastings_mala, gibbs]), agrees_with_target(Sampler)))) :-
		true.

	% reproducibility, chains, and streaming

	test(am_seed_reproducible, deterministic(Samples1 == Samples2)) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, [samples(30), burn_in(60), seed(21)]),
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, [samples(30), burn_in(60), seed(21)]),
		adaptive_metropolis_sampler(correlated_normal_target)::samples(Chain1, Samples1),
		adaptive_metropolis_sampler(correlated_normal_target)::samples(Chain2, Samples2).

	test(am_multiple_chains_converge, true((length(RHats, 2), RHats = [RHat1, RHat2], RHat1 < 1.1, RHat2 < 1.1))) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample_chains([[-5.0, 5.0], [0.0, 0.0], [5.0, -5.0]], Chains, [samples(2000), burn_in(1000), step_size(0.5), seed(14)]),
		chains_samples(Chains, ChainsSamples),
		chain_diagnostics::split_r_hats(ChainsSamples, RHats).

	test(am_streaming, true((Sample = [_, _], memberchk(adaptation(haario), Diagnostics)))) :-
		adaptive_metropolis_sampler(correlated_normal_target)::start([0.0, 0.0], [burn_in(100), seed(15)], Stream0),
		adaptive_metropolis_sampler(correlated_normal_target)::next_sample(Stream0, Stream, Sample),
		adaptive_metropolis_sampler(correlated_normal_target)::stream_diagnostics(Stream, Diagnostics).

	test(am_valid_chain, true) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(20), burn_in(60), seed(16)]),
		adaptive_metropolis_sampler(correlated_normal_target)::valid_chain(Chain).

	test(am_explicit_random_generator, deterministic(Samples1 == Samples2)) :-
		adaptive_metropolis_sampler(correlated_normal_target, random(xoshiro128pp))::sample([0.0, 0.0], Chain1, [samples(20), burn_in(60), seed(17)]),
		adaptive_metropolis_sampler(correlated_normal_target, random(xoshiro128pp))::sample([0.0, 0.0], Chain2, [samples(20), burn_in(60), seed(17)]),
		adaptive_metropolis_sampler(correlated_normal_target, random(xoshiro128pp))::samples(Chain1, Samples1),
		adaptive_metropolis_sampler(correlated_normal_target, random(xoshiro128pp))::samples(Chain2, Samples2).

	% options and errors

	test(am_invalid_adaptation, error(domain_error(option, adaptation(foo)))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [adaptation(foo)]).

	test(am_invalid_step_size, error(domain_error(option, step_size(0)))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [step_size(0)]).

	test(am_invalid_adaptation_start, error(domain_error(option, adaptation_start(1)))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [adaptation_start(1)]).

	test(am_invalid_adaptation_interval, error(domain_error(option, adaptation_interval(0)))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [adaptation_interval(0)]).

	test(am_invalid_adaptation_epsilon, error(domain_error(option, adaptation_epsilon(0)))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [adaptation_epsilon(0)]).

	test(am_invalid_target_acceptance, error(domain_error(option, target_acceptance(1.5)))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [target_acceptance(1.5)]).

	test(am_invalid_adaptation_decay, error(domain_error(option, adaptation_decay(0.4)))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [adaptation_decay(0.4)]).

	test(am_invalid_adapt_during_sampling, error(domain_error(option, adapt_during_sampling(maybe)))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [adapt_during_sampling(maybe)]).

	test(am_step_size_dimension_mismatch, error(domain_error(step_size_dimension, 1))) :-
		adaptive_metropolis_sampler(standard_normal_target)::sample([0.0], _, [step_size([1.0, 2.0])]).

	test(am_initial_state_outside_support, error(domain_error(target_support, [-1.0]))) :-
		adaptive_metropolis_sampler(truncated_exponential_target)::sample([-1.0], _, []).

	% auxiliary predicates

	moments(Chain, Index, Mean, Variance) :-
		adaptive_metropolis_sampler(standard_normal_target)::samples(Chain, Samples),
		chain_diagnostics::dimension_values(Samples, Index, Series),
		sample::arithmetic_mean(Series, Mean),
		sample::variance(Series, Variance).

	correlation_and_means(Chain, Correlation, Mean1, Mean2) :-
		adaptive_metropolis_sampler(standard_normal_target)::samples(Chain, Samples),
		chain_diagnostics::dimension_values(Samples, 1, Xs),
		chain_diagnostics::dimension_values(Samples, 2, Ys),
		sample::correlation(Xs, Ys, Correlation),
		sample::arithmetic_mean(Xs, Mean1),
		sample::arithmetic_mean(Ys, Mean2).

	all_between([], _, _).
	all_between([[Value]| Samples], Lower, Upper) :-
		Value >= Lower,
		Value =< Upper,
		all_between(Samples, Lower, Upper).

	chains_samples([], []).
	chains_samples([Chain| Chains], [Samples| ChainsSamples]) :-
		adaptive_metropolis_sampler(standard_normal_target)::samples(Chain, Samples),
		chains_samples(Chains, ChainsSamples).

	% all samplers must recover the moments of the correlated normal target
	agrees_with_target(Sampler) :-
		run_sampler(Sampler, Chain),
		correlation_and_means(Chain, Correlation, Mean1, Mean2),
		abs(Correlation - 0.9) < 0.12,
		abs(Mean1) < 0.4,
		abs(Mean2) < 0.4.

	run_sampler(adaptive_haario, Chain) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(6000), burn_in(1500), step_size(0.5), seed(31)]).
	run_sampler(adaptive_ram, Chain) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(6000), burn_in(2000), step_size(0.5), adaptation(ram), seed(32)]).
	run_sampler(adaptive_scaling, Chain) :-
		adaptive_metropolis_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(8000), burn_in(1500), step_size(0.5), adaptation(scaling), seed(33)]).
	run_sampler(metropolis_hastings, Chain) :-
		metropolis_hastings_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(8000), burn_in(500), step_size(0.8), seed(34)]).
	run_sampler(metropolis_hastings_mala, Chain) :-
		metropolis_hastings_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(8000), burn_in(500), kernel(mala), step_size(0.5), seed(35)]).
	run_sampler(gibbs, Chain) :-
		gibbs_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(6000), burn_in(300), seed(36)]).

:- end_object.
