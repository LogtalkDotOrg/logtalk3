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
		comment is 'Unit tests for the "mcmc" example.'
	]).

	cover(normal_posterior(_)).
	cover(mcmc).

	:- uses(list, [
		length/2
	]).

	test(mcmc_samplers, true(Names == [random_walk, mala, adaptive, gibbs, slice, hmc])) :-
		findall(Name, mcmc::sampler(Name, _, _, _), Names).

	test(mcmc_target_gradient, true) :-
		mcmc::data(Data),
		Target = normal_posterior(Data),
		Point = [1.0, 0.2],
		Target::log_density_gradient(Point, Gradient),
		numerical_gradient(Target, Point, 1, Numerical),
		close_lists(Gradient, Numerical).

	test(mcmc_random_walk_posterior, true) :-
		check_posterior(random_walk).

	test(mcmc_mala_posterior, true) :-
		check_posterior(mala).

	test(mcmc_adaptive_posterior, true) :-
		check_posterior(adaptive).

	test(mcmc_gibbs_posterior, true) :-
		check_posterior(gibbs).

	test(mcmc_slice_posterior, true) :-
		check_posterior(slice).

	test(mcmc_hmc_posterior, true) :-
		check_posterior(hmc).

	test(mcmc_chains_are_valid, true) :-
		forall(
			mcmc::sampler(Name, Sampler, _, _),
			(	mcmc::sample(Name, [samples(50), burn_in(30)], Chain),
				Sampler::valid_chain(Chain),
				Sampler::samples(Chain, Samples),
				length(Samples, 50)
			)
		).

	test(mcmc_seeded_chains_are_reproducible, true(Samples1 == Samples2)) :-
		mcmc::sampler(hmc, Sampler, _, _),
		mcmc::sample(hmc, [samples(30), burn_in(30), seed(7)], Chain1),
		mcmc::sample(hmc, [samples(30), burn_in(30), seed(7)], Chain2),
		Sampler::samples(Chain1, Samples1),
		Sampler::samples(Chain2, Samples2).

	test(mcmc_run, true) :-
		^^suppress_text_output,
		forall(
			mcmc::sampler(Name, _, _, _),
			mcmc::run(Name, [samples(50), burn_in(30)])
		).

	test(mcmc_convergence, true) :-
		^^suppress_text_output,
		mcmc::convergence([samples(100), burn_in(100)]).

	% auxiliary predicates

	check_posterior(Name) :-
		mcmc::sampler(Name, Sampler, _, _),
		mcmc::sample(Name, [samples(400), burn_in(200)], Chain),
		Sampler::summary(Chain, [summary(1, MuMean, _, _, _), summary(2, LogSigmaMean, _, _, _)]),
		mcmc::reference(mu, MuReference, _),
		mcmc::reference(log_sigma, LogSigmaReference, _),
		abs(MuMean - MuReference) < 0.12,
		abs(LogSigmaMean - LogSigmaReference) < 0.12,
		Sampler::acceptance_rate(Chain, AcceptanceRate),
		AcceptanceRate > 0.0,
		AcceptanceRate =< 1.0.

	close_lists([], []).
	close_lists([Value1| Values1], [Value2| Values2]) :-
		^^approximately_equal(Value1, Value2, 1.0e-5),
		close_lists(Values1, Values2).

	numerical_gradient(_, Point, Index, []) :-
		length(Point, Length),
		Index > Length,
		!.
	numerical_gradient(Target, Point, Index, [Derivative| Derivatives]) :-
		shift_coordinate(Point, Index, 1.0e-6, Plus),
		shift_coordinate(Point, Index, -1.0e-6, Minus),
		Target::log_density(Plus, LogDensityPlus),
		Target::log_density(Minus, LogDensityMinus),
		Derivative is (LogDensityPlus - LogDensityMinus) / 2.0e-6,
		NextIndex is Index + 1,
		numerical_gradient(Target, Point, NextIndex, Derivatives).

	shift_coordinate([Value| Values], 1, Delta, [Shifted| Values]) :-
		!,
		Shifted is Value + Delta.
	shift_coordinate([Value| Values], Index, Delta, [Value| Shifted]) :-
		NextIndex is Index - 1,
		shift_coordinate(Values, NextIndex, Delta, Shifted).

:- end_object.
