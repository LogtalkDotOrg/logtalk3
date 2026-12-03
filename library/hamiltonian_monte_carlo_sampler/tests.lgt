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
		comment is 'Unit tests for the "hamiltonian_monte_carlo_sampler" library. Statistical tests use fixed seeds and tolerances of several standard errors.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2
	]).

	:- uses(integer, [
		between/3
	]).

	:- uses(list, [
		append/3, length/2, memberchk/2, nth1/3
	]).

	cover(hamiltonian_monte_carlo_common).
	cover(hamiltonian_monte_carlo_sampler(_, _)).
	cover(hamiltonian_monte_carlo_sampler(_)).

	% metrics

	test(hmc_metric_identity, deterministic(Metric == diagonal([1.0, 1.0, 1.0]))) :-
		helper_hamiltonian_sampler::metric(identity, 3, none, Metric).

	test(hmc_metric_identity_ignores_inverse_mass_matrix, deterministic(Metric == diagonal([1.0, 1.0]))) :-
		helper_hamiltonian_sampler::metric(identity, 2, [[4.0, 0.0], [0.0, 2.0]], Metric).

	test(hmc_metric_diagonal_default, deterministic((Metric == diagonal([1.0, 1.0]), InverseMass == [[1.0, 0.0], [0.0, 1.0]]))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, none, Metric),
		helper_hamiltonian_sampler::inverse(Metric, InverseMass).

	test(hmc_metric_diagonal_given, deterministic((Metric == diagonal([4.0, 0.25]), InverseMass =~= [[4.0, 0.0], [0.0, 0.25]]))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[4.0, 0.0], [0.0, 0.25]], Metric),
		helper_hamiltonian_sampler::inverse(Metric, InverseMass).

	test(hmc_metric_diagonal_given_integers, deterministic(Metric == diagonal([4, 1]))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[4, 0.0], [0.0, 1]], Metric).

	test(hmc_metric_dense_default, deterministic((InverseMass =~= [[1.0, 0.0], [0.0, 1.0]], Factor =~= [[1.0, 0.0], [0.0, 1.0]]))) :-
		helper_hamiltonian_sampler::metric(dense, 2, none, Metric),
		Metric = dense(_, Factor),
		helper_hamiltonian_sampler::inverse(Metric, InverseMass).

	test(hmc_metric_dense_given, deterministic((InverseMass == [[2.0, 0.5], [0.5, 1.0]], Factor =~= [[1.4142135623730951, 0.0], [0.35355339059327373, 0.9354143466934853]]))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[2.0, 0.5], [0.5, 1.0]], Metric),
		Metric = dense(_, Factor),
		helper_hamiltonian_sampler::inverse(Metric, InverseMass).

	test(hmc_metric_diagonal_dimension_mismatch, error(domain_error(inverse_mass_matrix_dimension, 3))) :-
		helper_hamiltonian_sampler::metric(diagonal, 3, [[1.0, 0.0], [0.0, 2.0]], _).

	test(hmc_metric_diagonal_not_positive, error(domain_error(inverse_mass_matrix, [[1.0, 0.0], [0.0, -2.0]]))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[1.0, 0.0], [0.0, -2.0]], _).

	test(hmc_metric_diagonal_not_diagonal, error(domain_error(inverse_mass_matrix, [[1.0, 0.5], [0.5, 1.0]]))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[1.0, 0.5], [0.5, 1.0]], _).

	test(hmc_metric_diagonal_integer_off_diagonal_entries, error(domain_error(inverse_mass_matrix, [[4, 0], [0, 1]]))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[4, 0], [0, 1]], _).

	test(hmc_metric_diagonal_vector_invalid, error(domain_error(inverse_mass_matrix, [1.0, 2.0]))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [1.0, 2.0], _).

	test(hmc_metric_dense_dimension_mismatch, error(domain_error(inverse_mass_matrix_dimension, 2))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[1.0]], _).

	test(hmc_metric_dense_not_square, error(domain_error(inverse_mass_matrix_dimension, 2))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0]], _).

	test(hmc_metric_dense_invalid, error(domain_error(inverse_mass_matrix, [1.0, 2.0]))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [1.0, 2.0], _).

	test(hmc_metric_dense_empty_rows, error(domain_error(inverse_mass_matrix, [[], []]))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[], []], _).

	test(hmc_metric_dense_invalid_row, error(domain_error(inverse_mass_matrix, [[1.0, 0.0], [0.0, a]]))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[1.0, 0.0], [0.0, a]], _).

	test(hmc_metric_dense_not_positive_definite, error(domain_error(positive_definite_matrix, _))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[1.0, 2.0], [2.0, 1.0]], _).

	% kinetic energy

	test(hmc_kinetic_energy_identity, deterministic(Energy =~= 2.5)) :-
		helper_hamiltonian_sampler::metric(identity, 2, none, Metric),
		helper_hamiltonian_sampler::kinetic(Metric, [1.0, 2.0], Energy).

	test(hmc_kinetic_energy_diagonal, deterministic(Energy =~= 2.5)) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[4.0, 0.0], [0.0, 0.25]], Metric),
		helper_hamiltonian_sampler::kinetic(Metric, [1.0, 2.0], Energy).

	test(hmc_kinetic_energy_dense, deterministic(Energy =~= 2.0)) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[2.0, 0.5], [0.5, 1.0]], Metric),
		helper_hamiltonian_sampler::kinetic(Metric, [1.0, 1.0], Energy).

	test(hmc_kinetic_energy_dense_diagonal_consistent, deterministic(Energy1 =~= Energy2)) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[4.0, 0.0], [0.0, 0.25]], Metric1),
		helper_hamiltonian_sampler::metric(dense, 2, [[4.0, 0.0], [0.0, 0.25]], Metric2),
		helper_hamiltonian_sampler::kinetic(Metric1, [0.7, -1.3], Energy1),
		helper_hamiltonian_sampler::kinetic(Metric2, [0.7, -1.3], Energy2).

	% momentum draws

	test(hmc_momentum_diagonal_variances, true((abs(Variance1 - 0.25) < 0.05, abs(Variance2 - 4.0) < 0.6))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[4.0, 0.0], [0.0, 0.25]], Metric),
		momentum_draws(1500, Metric, Draws),
		coordinate_variance(Draws, 1, Variance1),
		coordinate_variance(Draws, 2, Variance2).

	test(hmc_momentum_dense_covariance, true((abs(Variance1 - 0.5714) < 0.1, abs(Variance2 - 1.1429) < 0.15, abs(Covariance + 0.2857) < 0.1))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[2.0, 0.5], [0.5, 1.0]], Metric),
		momentum_draws(1500, Metric, Draws),
		coordinate_variance(Draws, 1, Variance1),
		coordinate_variance(Draws, 2, Variance2),
		chain_diagnostics::dimension_values(Draws, 1, Xs),
		chain_diagnostics::dimension_values(Draws, 2, Ys),
		sample::covariance(Xs, Ys, Covariance).

	% target gradient

	test(hmc_target_gradient_valid, deterministic(Gradient == [-1.0, -2.0])) :-
		helper_hamiltonian_sampler::gradient(standard_normal_target, [1.0, 2.0], Gradient).

	test(hmc_target_gradient_target_fails, false) :-
		helper_hamiltonian_sampler::gradient(truncated_exponential_target, [3.5], _).

	test(hmc_target_gradient_not_a_number, false) :-
		helper_hamiltonian_sampler::gradient(broken_gradient_target, [1.0], _).

	test(hmc_target_gradient_wrong_length, false) :-
		helper_hamiltonian_sampler::gradient(broken_gradient_target, [2.0], _).

	% leapfrog integration

	% the exact solution of the standard normal dynamics is a rotation in the (q, p) plane
	test(hmc_leapfrog_standard_normal_rotation, true((abs(Q - ExpectedQ) < 0.002, abs(P - ExpectedP) < 0.002))) :-
		helper_hamiltonian_sampler::metric(identity, 1, none, Metric),
		standard_normal_target::log_density_gradient([1.0], Gradient0),
		helper_hamiltonian_sampler::integrate(standard_normal_target, Metric, 0.1, 10, [1.0], [0.5], Gradient0, [Q], [P], _),
		ExpectedQ is cos(1.0) + 0.5 * sin(1.0),
		ExpectedP is -sin(1.0) + 0.5 * cos(1.0).

	% halving the step size divides the energy error by about four
	test(hmc_leapfrog_energy_error_second_order, true((Ratio > 3.5, Ratio < 4.5))) :-
		energy_error(0.2, 5, Error1),
		energy_error(0.1, 10, Error2),
		Ratio is Error1 / Error2.

	test(hmc_leapfrog_reversible_diagonal, deterministic((State =~= [0.4, -0.9], Momentum =~= [0.3, -0.8]))) :-
		helper_hamiltonian_sampler::metric(diagonal, 2, [[2.0, 0.0], [0.0, 0.5]], Metric),
		reversible_trajectory(Metric, [0.4, -0.9], [0.3, -0.8], State, Momentum).

	test(hmc_leapfrog_reversible_dense, deterministic((State =~= [0.4, -0.9], Momentum =~= [0.3, -0.8]))) :-
		helper_hamiltonian_sampler::metric(dense, 2, [[2.0, 0.5], [0.5, 1.0]], Metric),
		reversible_trajectory(Metric, [0.4, -0.9], [0.3, -0.8], State, Momentum).

	test(hmc_leapfrog_fails_outside_support, false) :-
		helper_hamiltonian_sampler::metric(identity, 1, none, Metric),
		truncated_exponential_target::log_density_gradient([1.0], Gradient0),
		helper_hamiltonian_sampler::integrate(truncated_exponential_target, Metric, 1.0, 5, [1.0], [4.0], Gradient0, _, _, _).

	% Hamiltonian proposals

	test(hmc_proposal_small_step, true((abs(LogAlpha) < 0.01, State = [_, _], Gradient = [_, _]))) :-
		helper_hamiltonian_sampler::metric(identity, 2, none, Metric),
		correlated_normal_target::log_density([0.5, 0.2], LogDensity0),
		correlated_normal_target::log_density_gradient([0.5, 0.2], Gradient0),
		helper_hamiltonian_sampler::proposal(correlated_normal_target, Metric, 0.05, 10, [0.5, 0.2], LogDensity0, [0.3, -0.4], Gradient0, State, LogDensity, Gradient, LogAlpha),
		number(LogDensity).

	test(hmc_proposal_unstable_step_diverges, false) :-
		helper_hamiltonian_sampler::metric(identity, 1, none, Metric),
		standard_normal_target::log_density([0.5], LogDensity0),
		helper_hamiltonian_sampler::proposal(standard_normal_target, Metric, 3.0, 20, [0.5], LogDensity0, [100.0], [-0.5], _, _, _, _).

	test(hmc_proposal_outside_support_diverges, false) :-
		helper_hamiltonian_sampler::metric(identity, 1, none, Metric),
		truncated_exponential_target::log_density([1.0], LogDensity0),
		helper_hamiltonian_sampler::proposal(truncated_exponential_target, Metric, 1.0, 3, [1.0], LogDensity0, [4.0], [-1.0], _, _, _, _).

	% the outcome depends on whether the backend raises an evaluation error
	% (the trajectory fails) or uses floating-point infinity; it must not throw
	test(hmc_proposal_arithmetic_overflow_does_not_throw, true) :-
		helper_hamiltonian_sampler::metric(identity, 2, none, Metric),
		funnel_target::log_density([0.0, 0.0], LogDensity0),
		funnel_target::log_density_gradient([0.0, 0.0], Gradient0),
		(	helper_hamiltonian_sampler::proposal(funnel_target, Metric, 1.0, 1, [0.0, 0.0], LogDensity0, [800.0, 0.0], Gradient0, _, _, _, _) ->
			true
		;	true
		).

	% initial step size heuristic

	test(hmc_find_step_size_standard_normal, deterministic((StepSize =~= 0.5, Evaluations =:= 2))) :-
		helper_hamiltonian_sampler::metric(identity, 2, none, Metric),
		standard_normal_target::log_density([0.5, 0.5], LogDensity),
		standard_normal_target::log_density_gradient([0.5, 0.5], Gradient),
		random(xoshiro128pp)::randomize(1),
		helper_hamiltonian_sampler::step_size(standard_normal_target, random(xoshiro128pp), Metric, [0.5, 0.5], LogDensity, Gradient, 1.0, StepSize, Evaluations).

	test(hmc_find_step_size_doubles, true((StepSize > 4.0, Evaluations > 2))) :-
		helper_hamiltonian_sampler::metric(diagonal, 1, [[0.01]], Metric),
		standard_normal_target::log_density([0.5], LogDensity),
		standard_normal_target::log_density_gradient([0.5], Gradient),
		random(xoshiro128pp)::randomize(2),
		helper_hamiltonian_sampler::step_size(standard_normal_target, random(xoshiro128pp), Metric, [0.5], LogDensity, Gradient, 1.0, StepSize, Evaluations).

	test(hmc_find_step_size_failed_trial_steps, true(StepSize < 1.0)) :-
		helper_hamiltonian_sampler::metric(identity, 1, none, Metric),
		truncated_exponential_target::log_density([2.99], LogDensity),
		truncated_exponential_target::log_density_gradient([2.99], Gradient),
		random(xoshiro128pp)::randomize(3),
		helper_hamiltonian_sampler::step_size(truncated_exponential_target, random(xoshiro128pp), Metric, [2.99], LogDensity, Gradient, 1.0, StepSize, _).

	% sampling

	test(hmc_standard_normal, true((abs(Mean1) < 0.15, abs(Mean3) < 0.15, abs(Variance2 - 1.0) < 0.25, Rate > 0.7, memberchk(divergences(0), Diagnostics), memberchk(inverse_mass_matrix([[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]]), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(standard_normal_target), [5.0, -5.0, 5.0], 8, 1, [samples(80), burn_in(20), adaptation(false), step_size(0.8), steps(5)], Samples, Rate, Diagnostics),
		moments(Samples, 1, Mean1, _),
		moments(Samples, 2, _, Variance2),
		moments(Samples, 3, Mean3, _).

	test(hmc_correlated_normal_identity_metric, true((abs(Correlation - 0.9) < 0.12, abs(Mean1) < 0.4, abs(Variance1 - 1.0) < 0.4, Rate > 0.7, memberchk(mass_matrix(identity), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(correlated_normal_target), [0.0, 0.0], 8, 2, [samples(80), burn_in(20), adaptation(false), step_size(0.25), steps(10), mass_matrix(identity)], Samples, Rate, Diagnostics),
		correlation_and_moments(Samples, Correlation, Mean1, _, Variance1).

	test(hmc_correlated_normal_dense_metric, true((abs(Correlation - 0.9) < 0.12, abs(Mean1) < 0.4, abs(Variance1 - 1.0) < 0.4, Rate > 0.7, memberchk(mass_matrix(dense), Diagnostics), memberchk(inverse_mass_matrix([[1.0, 0.9], [0.9, 1.0]]), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(correlated_normal_target), [0.0, 0.0], 8, 3, [samples(80), burn_in(20), adaptation(false), step_size(0.9), steps(4), mass_matrix(dense), inverse_mass_matrix([[1.0, 0.9], [0.9, 1.0]])], Samples, Rate, Diagnostics),
		correlation_and_moments(Samples, Correlation, Mean1, _, Variance1).

	test(hmc_diagonal_inverse_mass_matrix, true((abs(Mean1) < 0.2, abs(Variance2 - 1.0) < 0.3, memberchk(inverse_mass_matrix([[2.0, 0.0], [0.0, 0.5]]), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(standard_normal_target), [2.0, -2.0], 8, 4, [samples(80), burn_in(20), adaptation(false), step_size(0.7), steps(5), inverse_mass_matrix([[2.0, 0.0], [0.0, 0.5]])], Samples, _, Diagnostics),
		moments(Samples, 1, Mean1, _),
		moments(Samples, 2, _, Variance2).

	test(hmc_banana_target, true((abs(Mean1) < 0.6, abs(Variance1 - 4.0) < 1.5, abs(Variance2 - 2.28) < 1.0, Rate > 0.8))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(banana_target), [0.0, 0.0], 8, 5, [samples(80), burn_in(20), adaptation(false), step_size(0.15), steps(10)], Samples, Rate, _),
		moments(Samples, 1, Mean1, Variance1),
		moments(Samples, 2, _, Variance2).

	% the trajectories leaving the support are divergent and rejected
	test(hmc_truncated_support, true((abs(Mean - 0.8428) < 0.15, Minimum >= 0.0, Maximum =< 3.0, Divergences > 0))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(truncated_exponential_target), [1.0], 8, 6, [samples(80), burn_in(20), adaptation(false), step_size(0.1), steps(10)], Samples, _, Diagnostics),
		memberchk(divergences(Divergences), Diagnostics),
		moments(Samples, 1, Mean, _),
		chain_diagnostics::dimension_values(Samples, 1, Series),
		numberlist::min(Series, Minimum),
		numberlist::max(Series, Maximum).

	test(hmc_funnel_large_step_size_divergences, true((Divergences > 0, Rate < 0.9))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(funnel_target), [0.0, 0.0], 3, 7, [samples(80), burn_in(20), adaptation(false), step_size(1.0), steps(10)], _, Rate, Diagnostics),
		memberchk(divergences(Divergences), Diagnostics).

	test(hmc_jitter, true((abs(Mean1) < 0.2, abs(Variance2 - 1.0) < 0.3, memberchk(jitter(0.5), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(standard_normal_target), [0.0, 0.0], 8, 8, [samples(80), burn_in(20), adaptation(false), step_size(0.8), steps(5), jitter(0.5)], Samples, _, Diagnostics),
		moments(Samples, 1, Mean1, _),
		moments(Samples, 2, _, Variance2).

	test(hmc_single_leapfrog_step, true((abs(Mean1) < 0.3, abs(Variance1 - 1.0) < 0.3, abs(Variance2 - 1.0) < 0.3, memberchk(steps(1), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(standard_normal_target), [0.0, 0.0], 8, 9, [samples(150), burn_in(20), adaptation(false), step_size(0.5), steps(1)], Samples, _, Diagnostics),
		moments(Samples, 1, Mean1, Variance1),
		moments(Samples, 2, _, Variance2).

	test(hmc_heuristic_step_size, true((memberchk(step_size(StepSize), Diagnostics), StepSize =~= 0.5, memberchk(gradient_evaluations(203), Diagnostics), Rate > 0.5))) :-
		hamiltonian_monte_carlo_sampler(standard_normal_target)::sample([0.5, 0.5], Chain, [samples(30), burn_in(10), steps(5), seed(1)]),
		hamiltonian_monte_carlo_sampler(standard_normal_target)::acceptance_rate(Chain, Rate),
		hamiltonian_monte_carlo_sampler(standard_normal_target)::diagnostics(Chain, Diagnostics).

	% diagnostics

	test(hmc_diagnostics, true((memberchk(sampler(hamiltonian_monte_carlo_sampler), Diagnostics), memberchk(step_size(0.25), Diagnostics), memberchk(steps(10), Diagnostics), memberchk(jitter(0.0), Diagnostics), memberchk(mass_matrix(diagonal), Diagnostics), memberchk(inverse_mass_matrix([[1.0, 0.0], [0.0, 1.0]]), Diagnostics), memberchk(divergences(0), Diagnostics), memberchk(mean_accept_stat(MeanAccept), Diagnostics), MeanAccept > 0.8, MeanAccept =< 1.0, memberchk(gradient_evaluations(601), Diagnostics), memberchk(final_log_density(_), Diagnostics)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(50), burn_in(10), step_size(0.25), seed(11)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics).

	test(hmc_stream_diagnostics_before_first_iteration, true((memberchk(mean_accept_stat(MeanAccept), Diagnostics), MeanAccept =~= 0.0, memberchk(gradient_evaluations(1), Diagnostics)))) :-
		hamiltonian_monte_carlo_sampler(standard_normal_target)::start([0.0], Stream, [burn_in(0), step_size(0.5), seed(12)]),
		hamiltonian_monte_carlo_sampler(standard_normal_target)::stream_diagnostics(Stream, Diagnostics).

	% comparison with random walk Metropolis-Hastings, reproducibility, chains, and streaming

	test(hmc_multiple_chains_converge_and_mix_better_than_random_walk, true((RHats = [RHat1, RHat2], RHat1 < 1.1, RHat2 < 1.1, ESS > 100.0, ESS > 5.0 * RandomWalkESS))) :-
		Inits = [[-5.0, 5.0], [0.0, 0.0], [5.0, -5.0], [3.0, 3.0]],
		independent_chains(hamiltonian_monte_carlo_sampler(correlated_normal_target), Inits, 13, [samples(100), burn_in(20), adaptation(false), step_size(0.25), steps(10)], ChainsSamples),
		chain_diagnostics::rank_normalized_split_r_hats(ChainsSamples, RHats),
		coordinate_chains(ChainsSamples, 1, Chains),
		chain_diagnostics::effective_sample_size_chains(Chains, ESS),
		independent_chains(metropolis_hastings_sampler(correlated_normal_target), Inits, 13, [samples(100), burn_in(20), step_size(0.5), kernel(random_walk)], RandomWalkChainsSamples),
		coordinate_chains(RandomWalkChainsSamples, 1, RandomWalkChains),
		chain_diagnostics::effective_sample_size_chains(RandomWalkChains, RandomWalkESS).

	test(hmc_seed_reproducible, deterministic(Samples1 == Samples2)) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, [samples(20), burn_in(5), seed(21)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, [samples(20), burn_in(5), seed(21)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::samples(Chain1, Samples1),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::samples(Chain2, Samples2).

	test(hmc_seed_reproducible_jitter_dense, deterministic(Samples1 == Samples2)) :-
		Options = [samples(20), burn_in(5), jitter(0.3), mass_matrix(dense), seed(22)],
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, Options),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, Options),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::samples(Chain1, Samples1),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::samples(Chain2, Samples2).

	test(hmc_streaming, true((State = [_, _], Sample = [_, _], memberchk(gradient_evaluations(_), Diagnostics)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::start([0.0, 0.0], Stream0, [burn_in(10), seed(24)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::next_sample(Stream0, Stream1, State),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::next_sample(Stream1, Stream, Sample),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::stream_diagnostics(Stream, Diagnostics).

	test(hmc_valid_chain, true) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(20), burn_in(5), seed(26)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::valid_chain(Chain).

	test(hmc_explicit_random_generator, deterministic(Samples1 == Samples2)) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target, random(xoshiro128pp))::sample([0.0, 0.0], Chain1, [samples(20), burn_in(5), seed(27)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target, random(xoshiro128pp))::sample([0.0, 0.0], Chain2, [samples(20), burn_in(5), seed(27)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target, random(xoshiro128pp))::samples(Chain1, Samples1),
		hamiltonian_monte_carlo_sampler(correlated_normal_target, random(xoshiro128pp))::samples(Chain2, Samples2).

	% options and errors

	test(hmc_invalid_steps, error(domain_error(option, steps(0)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [steps(0)]).

	test(hmc_invalid_step_size, error(domain_error(option, step_size(-1)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [step_size(-1)]).

	test(hmc_invalid_step_size_list, error(domain_error(option, step_size([0.1, 0.2])))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [step_size([0.1, 0.2])]).

	test(hmc_invalid_jitter, error(domain_error(option, jitter(1.0)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [jitter(1.0)]).

	test(hmc_invalid_negative_jitter, error(domain_error(option, jitter(-0.1)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [jitter(-0.1)]).

	test(hmc_invalid_mass_matrix, error(domain_error(option, mass_matrix(foo)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [mass_matrix(foo)]).

	test(hmc_invalid_inverse_mass_matrix_option, error(domain_error(option, inverse_mass_matrix(foo)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [inverse_mass_matrix(foo)]).

	test(hmc_invalid_inverse_mass_matrix_option_vector, error(domain_error(option, inverse_mass_matrix([2.0, 0.5])))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [inverse_mass_matrix([2.0, 0.5])]).

	test(hmc_inverse_mass_matrix_dimension_mismatch, error(domain_error(inverse_mass_matrix_dimension, 2))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [inverse_mass_matrix([[1.0]])]).

	test(hmc_inverse_mass_matrix_not_positive_definite, error(domain_error(positive_definite_matrix, _))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [mass_matrix(dense), inverse_mass_matrix([[1.0, 2.0], [2.0, 1.0]])]).

	test(hmc_target_not_differentiable, error(domain_error(differentiable_target, non_differentiable_target))) :-
		hamiltonian_monte_carlo_sampler(non_differentiable_target)::sample([0.0], _, [step_size(0.1)]).

	test(hmc_initial_state_outside_support, error(domain_error(target_support, [-1.0]))) :-
		hamiltonian_monte_carlo_sampler(truncated_exponential_target)::sample([-1.0], _, [step_size(0.1)]).

	test(hmc_initial_gradient_unavailable, error(domain_error(target_support, [3.0]))) :-
		hamiltonian_monte_carlo_sampler(broken_gradient_target)::sample([3.0], _, [step_size(0.1)]).

	% adaptation: schedule of the slow windows (Stan's windowed adaptation)

	test(hmc_adaptation_schedule_default, deterministic(Schedule == schedule(25, 99, 75, 50))) :-
		helper_hamiltonian_sampler::schedule(1000, 75, 50, 25, Schedule).

	test(hmc_adaptation_schedule_proportional_buffers, deterministic(Schedule == schedule(75, 89, 15, 10))) :-
		helper_hamiltonian_sampler::schedule(100, 75, 50, 25, Schedule).

	test(hmc_adaptation_schedule_minimum_warmup, deterministic(Schedule == schedule(15, 17, 3, 2))) :-
		helper_hamiltonian_sampler::schedule(20, 75, 50, 25, Schedule).

	test(hmc_adaptation_schedule_too_short_warmup, false) :-
		helper_hamiltonian_sampler::schedule(19, 75, 50, 25, _).

	% the window ends were computed using an independent implementation of the Stan algorithm
	test(hmc_adaptation_window_ends_1000, deterministic(Ends == [99, 149, 249, 449, 949])) :-
		window_ends(1000, 75, 50, 25, Ends).

	test(hmc_adaptation_window_ends_300, deterministic(Ends == [99, 149, 249])) :-
		window_ends(300, 75, 50, 25, Ends).

	test(hmc_adaptation_window_ends_150, deterministic(Ends == [99])) :-
		window_ends(150, 75, 50, 25, Ends).

	test(hmc_adaptation_window_ends_100, deterministic(Ends == [89])) :-
		window_ends(100, 75, 50, 25, Ends).

	test(hmc_adaptation_window_ends_custom_buffers, deterministic(Ends == [29, 99])) :-
		window_ends(120, 10, 20, 20, Ends).

	test(hmc_adaptation_in_window, deterministic) :-
		helper_hamiltonian_sampler::schedule(1000, 75, 50, 25, Schedule),
		\+ helper_hamiltonian_sampler::in_window(Schedule, 74, 1000),
		helper_hamiltonian_sampler::in_window(Schedule, 75, 1000),
		helper_hamiltonian_sampler::in_window(Schedule, 949, 1000),
		\+ helper_hamiltonian_sampler::in_window(Schedule, 950, 1000).

	% adaptation: dual averaging (reference values computed using an independent implementation of the algorithm)

	test(hmc_dual_averaging_default_parameters, true((StepSizes =~= [5.99698051017693, 3.1206252788913043, 4.376298321252852, 3.257195287655276, 3.1970365958094833, 5.651451413837281, 3.038652426044546, 3.5386357229037366], Final =~= 3.7501441611694806))) :-
		dual_averaging_run(0.5, 0.8, 0.05, 10, 0.75, [0.9, 0.5, 0.95, 0.7, 0.8, 0.99, 0.6, 0.85], StepSizes, Final).

	% acceptance statistics above one are truncated to one
	test(hmc_dual_averaging_custom_parameters, true((StepSizes =~= [4.723665527410148, 8.170699996465268, 4.687094424044307], Final =~= 5.601751717372521))) :-
		dual_averaging_run(1.0, 0.65, 0.1, 5, 0.6, [0.2, 1.3, 0.4], StepSizes, Final).

	% adaptation: metric estimation from the draws of a window

	test(hmc_window_metric_diagonal, true((Metric = diagonal(Variances), Variances =~= [0.27681818181818174, 0.47772727272727267]))) :-
		helper_hamiltonian_sampler::metric(identity, 2, none, Metric0),
		helper_hamiltonian_sampler::window_metric(diagonal, [[0.5, 1.0], [1.5, -0.5], [1.0, 2.0], [0.0, 0.5], [2.0, 1.5], [1.2, 0.0]], Metric0, Metric).

	test(hmc_window_metric_dense, true((Metric = dense(Matrix, _), Matrix =~= [[0.2768181818181818, 0.010909090909090919], [0.010909090909090919, 0.47772727272727267]]))) :-
		helper_hamiltonian_sampler::metric(identity, 2, none, Metric0),
		helper_hamiltonian_sampler::window_metric(dense, [[0.5, 1.0], [1.5, -0.5], [1.0, 2.0], [0.0, 0.5], [2.0, 1.5], [1.2, 0.0]], Metric0, Metric).

	test(hmc_window_metric_constant_draws_are_regularized, true((Metric = diagonal([V1, V2]), V1 > 0.0, V2 > 0.0))) :-
		helper_hamiltonian_sampler::metric(identity, 2, none, Metric0),
		helper_hamiltonian_sampler::window_metric(diagonal, [[1.0, 2.0], [1.0, 2.0], [1.0, 2.0]], Metric0, Metric).

	% adaptation: sampling

	test(hmc_adaptation_recovers_from_unstable_step_size, true((StepSize > 0.5, StepSize < 2.0, Rate > 0.7, Rate < 0.99, abs(MeanAccept - 0.8) < 0.12, Divergences > 0, memberchk(adaptation(true), Diagnostics), memberchk(metric_updates(0), Diagnostics), memberchk(target_acceptance(0.8), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(standard_normal_target), [0.0, 0.0], 8, 20, [samples(60), burn_in(150), steps(5), step_size(2.5), mass_matrix(identity)], _, Rate, Diagnostics),
		memberchk(step_size(StepSize), Diagnostics),
		memberchk(mean_accept_stat(MeanAccept), Diagnostics),
		memberchk(divergences(Divergences), Diagnostics).

	test(hmc_adaptation_higher_target_acceptance_gives_smaller_step_size, true(StepSize95 < StepSize60)) :-
		hamiltonian_monte_carlo_sampler(standard_normal_target)::sample([0.0, 0.0], Chain95, [samples(30), burn_in(150), steps(5), mass_matrix(identity), target_acceptance(0.95), seed(21)]),
		hamiltonian_monte_carlo_sampler(standard_normal_target)::diagnostic(Chain95, step_size(StepSize95)),
		hamiltonian_monte_carlo_sampler(standard_normal_target)::sample([0.0, 0.0], Chain60, [samples(30), burn_in(150), steps(5), mass_matrix(identity), target_acceptance(0.6), seed(21)]),
		hamiltonian_monte_carlo_sampler(standard_normal_target)::diagnostic(Chain60, step_size(StepSize60)).

	test(hmc_adaptation_diagonal_metric_recovers_scales, true((Ratio1 > 0.4, Ratio1 < 2.5, Ratio2 > 0.4, Ratio2 < 2.5, Ratio3 > 0.4, Ratio3 < 2.5, memberchk(metric_updates(3), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(scaled_normal_target), [0.0, 0.0, 0.0], 4, 22, [samples(30), burn_in(300), steps(8)], _, _, Diagnostics),
		memberchk(inverse_mass_matrix([[V1, _, _], [_, V2, _], [_, _, V3]]), Diagnostics),
		Ratio1 is V1 / 0.01,
		Ratio2 is V2 / 1.0,
		Ratio3 is V3 / 100.0.

	test(hmc_adaptation_diagonal_metric_improves_mixing, true(ESS > 2.0 * FixedESS)) :-
		Inits = [[0.0, 0.0, 0.0], [1.0, 1.0, 1.0], [-1.0, 2.0, 3.0], [2.0, -1.0, -5.0]],
		independent_chains(hamiltonian_monte_carlo_sampler(scaled_normal_target), Inits, 23, [samples(150), burn_in(300), steps(8)], ChainsSamples),
		coordinate_chains(ChainsSamples, 3, Chains),
		chain_diagnostics::effective_sample_size_chains(Chains, ESS),
		independent_chains(hamiltonian_monte_carlo_sampler(scaled_normal_target), Inits, 23, [samples(150), burn_in(20), steps(8), adaptation(false), mass_matrix(identity), step_size(0.15)], FixedChainsSamples),
		coordinate_chains(FixedChainsSamples, 3, FixedChains),
		chain_diagnostics::effective_sample_size_chains(FixedChains, FixedESS).

	test(hmc_adaptation_dense_metric_recovers_covariance, true((V11 > 0.5, V11 < 2.0, V22 > 0.5, V22 < 2.0, abs(Correlation - 0.9) < 0.1, memberchk(metric_updates(3), Diagnostics)))) :-
		pooled_samples(hamiltonian_monte_carlo_sampler(correlated_normal_target), [0.0, 0.0], 4, 24, [samples(30), burn_in(300), steps(6), mass_matrix(dense)], _, _, Diagnostics),
		memberchk(inverse_mass_matrix([[V11, V12], [_, V22]]), Diagnostics),
		Correlation is V12 / sqrt(V11 * V22).

	test(hmc_adaptation_metric_updates_follow_windows, true((Updates1 =:= 1, Updates2 =:= 2))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, [samples(5), burn_in(100), steps(4), seed(25)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostic(Chain1, metric_updates(Updates1)),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, [samples(5), burn_in(200), steps(4), seed(25)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostic(Chain2, metric_updates(Updates2)).

	test(hmc_adaptation_identity_metric_is_not_adapted, true((abs(StepSize - 0.3) > 0.001, InverseMass == [[1.0, 0.0], [0.0, 1.0]], Updates =:= 0, Adapted == true))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(5), burn_in(100), steps(4), step_size(0.3), mass_matrix(identity), seed(26)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics),
		memberchk(step_size(StepSize), Diagnostics),
		memberchk(inverse_mass_matrix(InverseMass), Diagnostics),
		memberchk(metric_updates(Updates), Diagnostics),
		memberchk(adaptation(Adapted), Diagnostics).

	test(hmc_adaptation_fixed_after_burn_in, true((StepSize1 =:= StepSize2, InverseMass1 == InverseMass2, Updates1 =:= Updates2))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, [samples(1), burn_in(100), steps(4), seed(27)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostics(Chain1, Diagnostics1),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, [samples(40), burn_in(100), steps(4), seed(27)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostics(Chain2, Diagnostics2),
		memberchk(step_size(StepSize1), Diagnostics1),
		memberchk(inverse_mass_matrix(InverseMass1), Diagnostics1),
		memberchk(metric_updates(Updates1), Diagnostics1),
		memberchk(step_size(StepSize2), Diagnostics2),
		memberchk(inverse_mass_matrix(InverseMass2), Diagnostics2),
		memberchk(metric_updates(Updates2), Diagnostics2).

	test(hmc_adaptation_disabled_keeps_initial_values, true((memberchk(step_size(0.4), Diagnostics), memberchk(inverse_mass_matrix([[2.0, 0.0], [0.0, 0.5]]), Diagnostics), memberchk(adaptation(false), Diagnostics), memberchk(metric_updates(0), Diagnostics)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(5), burn_in(100), steps(4), step_size(0.4), inverse_mass_matrix([[2.0, 0.0], [0.0, 0.5]]), adaptation(false), seed(28)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics).

	test(hmc_adaptation_requires_minimum_burn_in, true((memberchk(step_size(0.4), Diagnostics), memberchk(adaptation(false), Diagnostics), memberchk(metric_updates(0), Diagnostics)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(5), burn_in(19), steps(4), step_size(0.4), seed(29)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics).

	test(hmc_adaptation_streaming, true((memberchk(adaptation(true), Diagnostics), memberchk(metric_updates(1), Diagnostics), Sample = [_, _]))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::start([0.0, 0.0], Stream0, [burn_in(40), steps(4), seed(30)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::next_sample(Stream0, Stream, Sample),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::stream_diagnostics(Stream, Diagnostics).

	test(hmc_adaptation_custom_parameters, true((memberchk(metric_updates(2), Diagnostics), memberchk(target_acceptance(0.7), Diagnostics)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain, [samples(5), burn_in(120), steps(4), target_acceptance(0.7), adaptation_gamma(0.1), adaptation_t0(5), adaptation_kappa(0.6), adaptation_init_buffer(10), adaptation_term_buffer(20), adaptation_base_window(20), seed(31)]),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::diagnostics(Chain, Diagnostics).

	test(hmc_adaptation_seed_reproducible, deterministic(Samples1 == Samples2)) :-
		Options = [samples(10), burn_in(60), steps(4), mass_matrix(dense), seed(32)],
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain1, Options),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], Chain2, Options),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::samples(Chain1, Samples1),
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::samples(Chain2, Samples2).

	% adaptation options

	test(hmc_invalid_adaptation, error(domain_error(option, adaptation(maybe)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [adaptation(maybe)]).

	test(hmc_invalid_target_acceptance_upper, error(domain_error(option, target_acceptance(1.0)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [target_acceptance(1.0)]).

	test(hmc_invalid_target_acceptance_lower, error(domain_error(option, target_acceptance(0)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [target_acceptance(0)]).

	test(hmc_invalid_adaptation_gamma, error(domain_error(option, adaptation_gamma(0)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [adaptation_gamma(0)]).

	test(hmc_invalid_adaptation_t0, error(domain_error(option, adaptation_t0(-1)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [adaptation_t0(-1)]).

	test(hmc_invalid_adaptation_kappa, error(domain_error(option, adaptation_kappa(1.5)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [adaptation_kappa(1.5)]).

	test(hmc_invalid_adaptation_init_buffer, error(domain_error(option, adaptation_init_buffer(-1)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [adaptation_init_buffer(-1)]).

	test(hmc_invalid_adaptation_term_buffer, error(domain_error(option, adaptation_term_buffer(0)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [adaptation_term_buffer(0)]).

	test(hmc_invalid_adaptation_base_window, error(domain_error(option, adaptation_base_window(1)))) :-
		hamiltonian_monte_carlo_sampler(correlated_normal_target)::sample([0.0, 0.0], _, [adaptation_base_window(1)]).

	% auxiliary predicates

	% 0-based warm-up iteration counters at the end of the slow adaptation windows
	window_ends(NumWarmup, InitialBuffer, TerminalBuffer, BaseWindow, Ends) :-
		helper_hamiltonian_sampler::schedule(NumWarmup, InitialBuffer, TerminalBuffer, BaseWindow, Schedule),
		window_ends(0, NumWarmup, Schedule, Ends).

	window_ends(Counter, NumWarmup, Schedule, Ends) :-
		(	Counter >= NumWarmup ->
			Ends = []
		;	helper_hamiltonian_sampler::window_end(Schedule, Counter) ->
			helper_hamiltonian_sampler::advance(Schedule, NumWarmup, Counter, NextSchedule),
			NextCounter is Counter + 1,
			Ends = [Counter| Rest],
			window_ends(NextCounter, NumWarmup, NextSchedule, Rest)
		;	NextCounter is Counter + 1,
			window_ends(NextCounter, NumWarmup, Schedule, Ends)
		).

	% step sizes returned by successive dual averaging updates and the final step size
	dual_averaging_run(StepSize0, TargetAcceptance, Gamma, T0, Kappa, AcceptStats, StepSizes, Final) :-
		helper_hamiltonian_sampler::dual_start(StepSize0, Dual0),
		dual_run(AcceptStats, TargetAcceptance, Gamma, T0, Kappa, Dual0, StepSizes, Final).

	dual_run([], _, _, _, _, Dual, [], Final) :-
		helper_hamiltonian_sampler::dual_final(Dual, Final).
	dual_run([AcceptStat| AcceptStats], TargetAcceptance, Gamma, T0, Kappa, Dual0, [StepSize| StepSizes], Final) :-
		helper_hamiltonian_sampler::dual_update(Dual0, TargetAcceptance, Gamma, T0, Kappa, AcceptStat, StepSize, Dual),
		dual_run(AcceptStats, TargetAcceptance, Gamma, T0, Kappa, Dual, StepSizes, Final).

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
		append(ChainSamples, RemainingSamples, Samples),
		pool_results(Results, RemainingSamples, Rates).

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

	coordinate_variance(Samples, Index, Variance) :-
		chain_diagnostics::dimension_values(Samples, Index, Series),
		sample::variance(Series, Variance).

	momentum_draws(Count, Metric, Draws) :-
		random(xoshiro128pp)::randomize(7),
		findall(
			Momentum,
			(	between(1, Count, _),
				helper_hamiltonian_sampler::momentum(random(xoshiro128pp), Metric, Momentum)
			),
			Draws
		).

	% absolute energy error of a trajectory of the standard normal target
	energy_error(StepSize, Steps, Error) :-
		helper_hamiltonian_sampler::metric(identity, 1, none, Metric),
		standard_normal_target::log_density_gradient([1.0], Gradient0),
		helper_hamiltonian_sampler::integrate(standard_normal_target, Metric, StepSize, Steps, [1.0], [0.5], Gradient0, [Q], [P], _),
		Error is abs(0.5 * Q * Q + 0.5 * P * P - 0.625).

	% integrates forward, flips the momentum, integrates back, and flips it again
	reversible_trajectory(Metric, State0, Momentum0, State, Momentum) :-
		correlated_normal_target::log_density_gradient(State0, Gradient0),
		helper_hamiltonian_sampler::integrate(correlated_normal_target, Metric, 0.1, 7, State0, Momentum0, Gradient0, State1, Momentum1, Gradient1),
		negate(Momentum1, Flipped),
		helper_hamiltonian_sampler::integrate(correlated_normal_target, Metric, 0.1, 7, State1, Flipped, Gradient1, State, Momentum2, _),
		negate(Momentum2, Momentum).

	negate([], []).
	negate([Value| Values], [Negated| Negateds]) :-
		Negated is -Value,
		negate(Values, Negateds).

:- end_object.
