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


% Posterior distribution of the mean and of the (log) standard deviation of
% a normal distribution given a list of observations. The state is the list
% [Mu, LogSigma], which is unconstrained (the standard deviation is sigma =
% exp(LogSigma) > 0), as required by gradient-based samplers. Priors:
% Mu ~ Normal(0, 10^2) and LogSigma ~ Normal(0, 1). The log-density is
% unnormalized, which is all that MCMC samplers need.

:- object(normal_posterior(_Data_),
	implements((target_protocol, differentiable_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Unnormalized log-posterior (with analytic gradient) of the mean and log standard deviation of a normal distribution given a list of observations.',
		parameters is [
			'Data' - 'List of observations (numbers).'
		]
	]).

	log_density([Mu, LogSigma], LogDensity) :-
		sufficient_statistics(_Data_, N, Sum, SumOfSquares),
		Variance is exp(2.0 * LogSigma),
		SquaredErrors is SumOfSquares - 2.0 * Mu * Sum + N * Mu * Mu,
		LogDensity is -N * LogSigma - 0.5 * SquaredErrors / Variance - 0.5 * Mu * Mu / 100.0 - 0.5 * LogSigma * LogSigma.

	log_density_gradient([Mu, LogSigma], [GradientMu, GradientLogSigma]) :-
		sufficient_statistics(_Data_, N, Sum, SumOfSquares),
		Variance is exp(2.0 * LogSigma),
		SquaredErrors is SumOfSquares - 2.0 * Mu * Sum + N * Mu * Mu,
		GradientMu is (Sum - N * Mu) / Variance - Mu / 100.0,
		GradientLogSigma is -N + SquaredErrors / Variance - LogSigma.

	sufficient_statistics(Data, N, Sum, SumOfSquares) :-
		sufficient_statistics(Data, 0, 0.0, 0.0, N, Sum, SumOfSquares).

	sufficient_statistics([], N, Sum, SumOfSquares, N, Sum, SumOfSquares).
	sufficient_statistics([Value| Values], N0, Sum0, SumOfSquares0, N, Sum, SumOfSquares) :-
		N1 is N0 + 1,
		Sum1 is Sum0 + Value,
		SumOfSquares1 is SumOfSquares0 + Value * Value,
		sufficient_statistics(Values, N1, Sum1, SumOfSquares1, N, Sum, SumOfSquares).

:- end_object.


:- object(mcmc).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Example of using the Markov chain Monte Carlo samplers (random walk Metropolis-Hastings, MALA, adaptive Metropolis, Metropolis-within-Gibbs, slice sampling, and Hamiltonian Monte Carlo) to infer the mean and standard deviation of a normal distribution from a small data set. All samplers share the same target object.'
	]).

	:- public(run/0).
	:- mode(run, one).
	:- info(run/0, [
		comment is 'Runs all the samplers and prints a posterior summary for each one followed by the exact posterior summary for reference.'
	]).

	:- public(run/1).
	:- mode(run(+atom), one).
	:- info(run/1, [
		comment is 'Runs a sampler (one of the names enumerated by ``sampler/4``) using the default options and prints its posterior summary.',
		argnames is ['Name']
	]).

	:- public(run/2).
	:- mode(run(+atom, +list(compound)), one).
	:- info(run/2, [
		comment is 'Runs a sampler (one of the names enumerated by ``sampler/4``) using the given options (e.g. ``samples(N)``, ``burn_in(N)``, and ``seed(S)``) and prints its posterior summary.',
		argnames is ['Name', 'Options']
	]).

	:- public(sample/3).
	:- mode(sample(+atom, +list(compound), -compound), one).
	:- info(sample/3, [
		comment is 'Runs a sampler (one of the names enumerated by ``sampler/4``) returning the chain. The given options take precedence over the default sampler options.',
		argnames is ['Name', 'Options', 'Chain']
	]).

	:- public(sampler/4).
	:- mode(sampler(?atom, ?object_identifier, ?list(compound), ?atom), zero_or_more).
	:- info(sampler/4, [
		comment is 'Enumerates, by backtracking, the available samplers: name, sampler object, sampler specific options, and description.',
		argnames is ['Name', 'Sampler', 'Options', 'Description']
	]).

	:- public(convergence/0).
	:- mode(convergence, one).
	:- info(convergence/0, [
		comment is 'Runs Hamiltonian Monte Carlo from several over-dispersed initial states and prints the rank-normalized split R-hat and the pooled effective sample size of each coordinate.'
	]).

	:- public(convergence/1).
	:- mode(convergence(+list(compound)), one).
	:- info(convergence/1, [
		comment is 'Same as ``convergence/0`` but using the given options (e.g. ``samples(N)``, ``burn_in(N)``, and ``seed(S)``).',
		argnames is ['Options']
	]).

	:- public(data/1).
	:- mode(data(-list(number)), one).
	:- info(data/1, [
		comment is 'Observations used by the example.',
		argnames is ['Data']
	]).

	:- public(reference/3).
	:- mode(reference(?atom, ?float, ?float), zero_or_more).
	:- info(reference/3, [
		comment is 'Posterior mean and standard deviation of each coordinate computed by numerical integration on a fine grid (used to validate the samplers).',
		argnames is ['Coordinate', 'Mean', 'StandardDeviation']
	]).

	:- uses(format, [
		format/2
	]).

	:- uses(list, [
		append/3, member/2
	]).

	:- uses(chain_diagnostics, [
		dimension_values/3, effective_sample_size_chains/2, rank_normalized_split_r_hats/2
	]).

	data([1.3, 1.91, 1.32, 1.25, 0.76, 1.33, 2.39, 1.84, 2.33, 1.7, 1.82, 1.65, 0.17, 2.18, 1.91, 1.9, 0.15, 0.1, 0.79, 1.13]).

	% values computed using a 1401x801 grid over [-2,5]x[-2.5,1.5]
	reference(mu, 1.3961, 0.1676).
	reference(log_sigma, -0.3165, 0.1655).

	sampler(random_walk, metropolis_hastings_sampler(Target), [kernel(random_walk), step_size(0.3)], 'Metropolis-Hastings (Gaussian random walk)') :-
		target(Target).
	sampler(mala, metropolis_hastings_sampler(Target), [kernel(mala), step_size(0.2)], 'Metropolis-adjusted Langevin algorithm') :-
		target(Target).
	sampler(adaptive, adaptive_metropolis_sampler(Target), [adaptation(haario)], 'Adaptive Metropolis (Haario et al.)') :-
		target(Target).
	sampler(gibbs, gibbs_sampler(Target), [conditionals(metropolis), step_size(0.4)], 'Metropolis-within-Gibbs (coordinate-wise)') :-
		target(Target).
	sampler(slice, slice_sampler(Target), [step_size(0.5)], 'Slice sampling (coordinate-wise)') :-
		target(Target).
	% the step size and the diagonal mass matrix are adapted during burn-in; the
	% jitter randomizes the step size to avoid periodic trajectories that would
	% otherwise cause strongly correlated draws for this near-Gaussian posterior
	sampler(hmc, hamiltonian_monte_carlo_sampler(Target), [jitter(0.2)], 'Hamiltonian Monte Carlo (dual averaging and diagonal mass matrix adaptation)') :-
		target(Target).

	target(normal_posterior(Data)) :-
		data(Data).

	initial_state([0.0, 0.0]).

	default_options([samples(200), burn_in(100), seed(42)]).

	sample(Name, Options, Chain) :-
		sampler(Name, Sampler, SamplerOptions, _),
		default_options(DefaultOptions),
		append(Options, SamplerOptions, Options0),
		append(Options0, DefaultOptions, AllOptions),
		initial_state(Initial),
		Sampler::sample(Initial, Chain, AllOptions).

	run :-
		forall(
			sampler(Name, _, _, _),
			run(Name)
		),
		print_reference.

	run(Name) :-
		run(Name, []).

	run(Name, Options) :-
		sampler(Name, Sampler, _, Description),
		sample(Name, Options, Chain),
		format('~w~n', [Description]),
		Sampler::acceptance_rate(Chain, AcceptanceRate),
		format('  acceptance rate: ~3f~n', [AcceptanceRate]),
		Sampler::summary(Chain, Summary),
		print_summary(Summary).

	print_summary([]) :-
		nl.
	print_summary([summary(Index, Mean, StandardDeviation, ESS, _)| Summary]) :-
		coordinate_name(Index, Name),
		format('  ~w: mean ~4f, std ~4f, ESS ~1f~n', [Name, Mean, StandardDeviation, ESS]),
		print_summary(Summary).

	print_reference :-
		format('Exact posterior (numerical integration)~n', []),
		forall(
			reference(Name, Mean, StandardDeviation),
			format('  ~w: mean ~4f, std ~4f~n', [Name, Mean, StandardDeviation])
		).

	coordinate_name(1, mu).
	coordinate_name(2, log_sigma).

	convergence :-
		convergence([]).

	convergence(Options) :-
		sampler(hmc, Sampler, SamplerOptions, _),
		default_options(DefaultOptions),
		append(Options, SamplerOptions, Options0),
		append(Options0, DefaultOptions, AllOptions),
		Initials = [[-3.0, -1.0], [0.0, 0.0], [4.0, 1.0], [8.0, 1.5]],
		Sampler::sample_chains(Initials, Chains, AllOptions),
		findall(
			Samples,
			(member(Chain, Chains), Sampler::samples(Chain, Samples)),
			ChainsSamples
		),
		rank_normalized_split_r_hats(ChainsSamples, RHats),
		format('Hamiltonian Monte Carlo with ~d chains from over-dispersed initial states~n', [4]),
		print_convergence(RHats, 1, ChainsSamples).

	print_convergence([], _, _).
	print_convergence([RHat| RHats], Index, ChainsSamples) :-
		findall(
			Series,
			(member(Samples, ChainsSamples), dimension_values(Samples, Index, Series)),
			ChainsSeries
		),
		effective_sample_size_chains(ChainsSeries, ESS),
		coordinate_name(Index, Name),
		format('  ~w: split R-hat ~4f, pooled ESS ~1f~n', [Name, RHat, ESS]),
		NextIndex is Index + 1,
		print_convergence(RHats, NextIndex, ChainsSamples).

:- end_object.
