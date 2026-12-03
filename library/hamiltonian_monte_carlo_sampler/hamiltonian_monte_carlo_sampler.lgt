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


:- object(hamiltonian_monte_carlo_sampler(_Target_, _Random_),
	imports(hamiltonian_monte_carlo_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Hamiltonian Monte Carlo sampler with a fixed number of leapfrog steps, optional step size jitter, and identity, diagonal, or dense metrics. During burn-in, the step size is adapted using dual averaging and the diagonal or dense metric is estimated from the draws in windows of increasing size (as in Stan). Parameterized by a target object implementing the ``target_protocol`` and ``differentiable_target_protocol`` protocols and by a random number generator object (e.g. ``fast_random(xoshiro128pp)``) implementing the ``sampling_protocol`` protocol and the ``randomize/1`` predicate.',
		parameters is [
			'Target' - 'Target object implementing the ``target_protocol`` and ``differentiable_target_protocol`` protocols.',
			'Random' - 'Random number generator object implementing the ``sampling_protocol`` protocol and providing the ``randomize/1`` predicate.'
		],
		see_also is [
			sampler_protocol, target_protocol, differentiable_target_protocol, metropolis_hastings_sampler(_, _),
			slice_sampler(_, _), chain_diagnostics
		]
	]).

	:- uses(list, [
		length/2
	]).

	:- uses(type, [
		valid/2
	]).

	kernel_start(State, kernel(State, LogDensity, Gradient, 0, 0, Config, stats(0, 0.0, Evaluations), Adaptation), Options) :-
		(	conforms_to_protocol(_Target_, differentiable_target_protocol) ->
			true
		;	domain_error(differentiable_target, _Target_)
		),
		length(State, Dimension),
		^^check_initial_state(_Target_, State, LogDensity),
		(	^^target_gradient(_Target_, State, Gradient) ->
			true
		;	domain_error(target_support, State)
		),
		^^option(mass_matrix(Kind), Options),
		(	^^option(inverse_mass_matrix(InverseMass), Options) ->
			true
		;	InverseMass = none
		),
		^^build_metric(Kind, Dimension, InverseMass, Metric),
		^^option(steps(Steps), Options),
		^^option(jitter(Jitter), Options),
		(	^^option(step_size(StepSize), Options) ->
			Evaluations = 1
		;	^^find_step_size(_Target_, _Random_, Metric, State, LogDensity, Gradient, 1.0, StepSize, Count),
			Evaluations is Count + 1
		),
		^^option(target_acceptance(TargetAcceptance), Options),
		Config = config(StepSize, Steps, Jitter, Kind, Metric, TargetAcceptance),
		^^option(adaptation(Adapt), Options),
		(	Adapt == true,
			^^option(burn_in(BurnIn), Options),
			adaptation_parameters(Options, TargetAcceptance, Parameters),
			^^adaptation_start(Kind, BurnIn, Parameters, StepSize, Adaptation0) ->
			Adaptation = active(Adaptation0)
		;	Adaptation = none
		).

	adaptation_parameters(Options, TargetAcceptance, parameters(TargetAcceptance, Gamma, T0, Kappa, InitialBuffer, TerminalBuffer, BaseWindow)) :-
		^^option(adaptation_gamma(Gamma), Options),
		^^option(adaptation_t0(T0), Options),
		^^option(adaptation_kappa(Kappa), Options),
		^^option(adaptation_init_buffer(InitialBuffer), Options),
		^^option(adaptation_term_buffer(TerminalBuffer), Options),
		^^option(adaptation_base_window(BaseWindow), Options).

	kernel_step(_Iteration, Phase, kernel(State0, LogDensity0, Gradient0, Accepted0, Proposals0, Config0, Stats0, Adaptation0), kernel(State, LogDensity, Gradient, Accepted, Proposals, Config, Stats, Adaptation), _Options) :-
		Config0 = config(StepSize0, Steps, Jitter, Kind, Metric0, TargetAcceptance),
		Stats0 = stats(Divergences0, AcceptSum0, Evaluations0),
		Proposals is Proposals0 + 1,
		Evaluations1 is Evaluations0 + Steps,
		(	Jitter > 0 ->
			_Random_::uniform(U),
			TrajectoryStepSize is StepSize0 * (1.0 + Jitter * (2.0 * U - 1.0))
		;	TrajectoryStepSize = StepSize0
		),
		^^draw_momentum(_Random_, Metric0, Momentum),
		(	^^hamiltonian_proposal(_Target_, Metric0, TrajectoryStepSize, Steps, State0, LogDensity0, Momentum, Gradient0, Proposed, LogDensity1, Gradient1, LogAlpha) ->
			Divergences = Divergences0,
			^^acceptance_probability(LogAlpha, AcceptStat),
			AcceptSum is AcceptSum0 + AcceptStat,
			(	^^metropolis_accept(_Random_, LogAlpha) ->
				State = Proposed,
				LogDensity = LogDensity1,
				Gradient = Gradient1,
				Accepted is Accepted0 + 1
			;	State = State0,
				LogDensity = LogDensity0,
				Gradient = Gradient0,
				Accepted = Accepted0
			)
		;	Divergences is Divergences0 + 1,
			AcceptStat = 0.0,
			AcceptSum = AcceptSum0,
			State = State0,
			LogDensity = LogDensity0,
			Gradient = Gradient0,
			Accepted = Accepted0
		),
		(	Phase == burn_in,
			Adaptation0 = active(Adaptation1) ->
			^^adaptation_step(_Target_, _Random_, Adaptation1, AcceptStat, State, LogDensity, Gradient, Metric0, StepSize, Metric, Adaptation2, Extra),
			Config = config(StepSize, Steps, Jitter, Kind, Metric, TargetAcceptance),
			Evaluations is Evaluations1 + Extra,
			(	Adaptation2 = finished(Updates) ->
				Adaptation = done(Updates)
			;	Adaptation = active(Adaptation2)
			)
		;	Config = Config0,
			Evaluations = Evaluations1,
			Adaptation = Adaptation0
		),
		Stats = stats(Divergences, AcceptSum, Evaluations).

	kernel_state(kernel(State, _, _, _, _, _, _, _), State).

	kernel_counts(kernel(_, _, _, Accepted, Proposals, _, _, _), Accepted, Proposals).

	kernel_diagnostics(kernel(_, LogDensity, _, _, Proposals, config(StepSize, Steps, Jitter, Kind, Metric, TargetAcceptance), stats(Divergences, AcceptSum, Evaluations), Adaptation), Diagnostics) :-
		(	Proposals =:= 0 ->
			MeanAccept = 0.0
		;	MeanAccept is AcceptSum / Proposals
		),
		^^inverse_mass(Metric, InverseMass),
		adaptation_diagnostics(Adaptation, Adapted, Updates),
		Diagnostics = [
			sampler(hamiltonian_monte_carlo_sampler), step_size(StepSize), steps(Steps), jitter(Jitter),
			mass_matrix(Kind), inverse_mass_matrix(InverseMass), divergences(Divergences),
			mean_accept_stat(MeanAccept), gradient_evaluations(Evaluations),
			adaptation(Adapted), target_acceptance(TargetAcceptance), metric_updates(Updates),
			final_log_density(LogDensity)
		].

	adaptation_diagnostics(none, false, 0).
	adaptation_diagnostics(done(Updates), true, Updates).

	random_generator(_Random_).

	sampler_default_option(steps(10)).
	sampler_default_option(jitter(0.0)).
	sampler_default_option(mass_matrix(diagonal)).
	sampler_default_option(adaptation(true)).
	sampler_default_option(target_acceptance(0.8)).
	sampler_default_option(adaptation_gamma(0.05)).
	sampler_default_option(adaptation_t0(10)).
	sampler_default_option(adaptation_kappa(0.75)).
	sampler_default_option(adaptation_init_buffer(75)).
	sampler_default_option(adaptation_term_buffer(50)).
	sampler_default_option(adaptation_base_window(25)).

	sampler_valid_option(steps(Steps)) :-
		integer(Steps),
		Steps >= 1.
	sampler_valid_option(step_size(StepSize)) :-
		number(StepSize),
		StepSize > 0.
	sampler_valid_option(jitter(Jitter)) :-
		number(Jitter),
		Jitter >= 0,
		Jitter < 1.
	sampler_valid_option(mass_matrix(Kind)) :-
		(	Kind == identity
		;	Kind == diagonal
		;	Kind == dense
		),
		!.
	sampler_valid_option(inverse_mass_matrix(InverseMass)) :-
		valid(non_empty_list(non_empty_list(number)), InverseMass).
	sampler_valid_option(adaptation(Boolean)) :-
		(	Boolean == true
		;	Boolean == false
		),
		!.
	sampler_valid_option(target_acceptance(TargetAcceptance)) :-
		number(TargetAcceptance),
		TargetAcceptance > 0,
		TargetAcceptance < 1.
	sampler_valid_option(adaptation_gamma(Gamma)) :-
		number(Gamma),
		Gamma > 0.
	sampler_valid_option(adaptation_t0(T0)) :-
		number(T0),
		T0 > 0.
	sampler_valid_option(adaptation_kappa(Kappa)) :-
		number(Kappa),
		Kappa > 0,
		Kappa =< 1.
	sampler_valid_option(adaptation_init_buffer(InitialBuffer)) :-
		integer(InitialBuffer),
		InitialBuffer >= 0.
	sampler_valid_option(adaptation_term_buffer(TerminalBuffer)) :-
		integer(TerminalBuffer),
		TerminalBuffer >= 1.
	sampler_valid_option(adaptation_base_window(BaseWindow)) :-
		integer(BaseWindow),
		BaseWindow >= 2.

:- end_object.


:- object(hamiltonian_monte_carlo_sampler(_Target_),
	extends(hamiltonian_monte_carlo_sampler(_Target_, fast_random(xoshiro128pp)))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Hamiltonian Monte Carlo sampler using the Xoshiro128++ random number generator via ``fast_random(xoshiro128pp)``.',
		parameters is [
			'Target' - 'Target object implementing the ``target_protocol`` and ``differentiable_target_protocol`` protocols.'
		],
		see_also is [hamiltonian_monte_carlo_sampler(_, _), differentiable_target_protocol]
	]).

:- end_object.
