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


:- object(metropolis_hastings_sampler(_Target_, _Random_),
	imports(metropolis_hastings_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Metropolis-Hastings Markov chain Monte Carlo sampler with random walk, independent, and Metropolis-adjusted Langevin (MALA) kernels, and custom proposals. Parameterized by a target object implementing the ``target_protocol`` protocol and by a random number generator object (e.g. ``fast_random(xoshiro128pp)``) implementing the ``sampling_protocol`` protocol and the ``randomize/1`` predicate.',
		parameters is [
			'Target' - 'Target object implementing the ``target_protocol`` protocol (and the ``differentiable_target_protocol`` protocol for the MALA kernel).',
			'Random' - 'Random number generator object implementing the ``sampling_protocol`` protocol and providing the ``randomize/1`` predicate.'
		],
		remarks is [
			'Kernels' - 'The ``kernel(Kernel)`` option selects the transition kernel: ``random_walk`` (default; symmetric noise added to the current state), ``independent`` (proposals drawn independently of the current state from a normal distribution centered at the ``proposal_center(Center)`` option, by default the initial state), or ``mala`` (Metropolis-adjusted Langevin algorithm; requires a target implementing the ``differentiable_target_protocol`` protocol).',
			'Custom proposals' - 'The ``proposal(Object)`` option sets a custom proposal object implementing the ``proposal_protocol`` protocol, overriding the ``kernel(Kernel)`` option. Use it e.g. for discrete targets.',
			'Step size' - 'The ``step_size(StepSize)`` option sets the proposal scale as either a positive number or a list of positive numbers, one per state coordinate (default: ``1.0``). It is the standard deviation of the normal noise (or the half-width of the uniform noise) for the random walk and independent kernels, and the Langevin step for the MALA kernel.',
			'Random walk noise' - 'The ``proposal_distribution(Distribution)`` option sets the noise distribution of the random walk kernel: ``normal`` (default), ``uniform``, or ``student_t(DegreesOfFreedom)`` (heavy-tailed).',
			'Target support' - 'Proposals for which the target log-density fails or is the atom ``negative_infinity`` are rejected. The initial state must be inside the support of the target.',
			'Reproducibility' - 'Use the ``seed(Seed)`` option to get reproducible chains.'
		],
		see_also is [sampler_protocol, target_protocol, differentiable_target_protocol, proposal_protocol, adaptive_metropolis_sampler(_, _), gibbs_sampler(_, _), chain_diagnostics]
	]).

	:- uses(list, [
		length/2
	]).

	kernel_start(Options, State, kernel(State, LogDensity, Gradient, 0, 0, Config)) :-
		length(State, Dimension),
		^^check_initial_state(_Target_, State, LogDensity),
		^^option(step_size(StepSize), Options),
		^^step_scales(StepSize, Dimension, Scales),
		kernel_config(Options, Dimension, Scales, State, Config),
		(	Config = mala(_) ->
			(	_Target_::log_density_gradient(State, Gradient) ->
				true
			;	domain_error(target_support, State)
			)
		;	Gradient = []
		).

	kernel_config(Options, Dimension, Scales, State, Config) :-
		(	^^option(proposal(Proposal), Options) ->
			Config = custom(Proposal)
		;	^^option(kernel(random_walk), Options) ->
			^^option(proposal_distribution(Distribution), Options),
			Config = random_walk(Distribution, Scales)
		;	^^option(kernel(independent), Options) ->
			(	^^option(proposal_center(Center), Options) ->
				(	length(Center, Dimension) ->
					true
				;	domain_error(proposal_center_dimension, Dimension)
				)
			;	Center = State
			),
			Config = independent(Center, Scales)
		;	conforms_to_protocol(_Target_, differentiable_target_protocol) ->
			Config = mala(Scales)
		;	domain_error(differentiable_target, _Target_)
		).

	kernel_step(_Options, _Iteration, _Phase, kernel(State0, LogDensity0, Gradient0, Accepted0, Proposals0, Config), kernel(State, LogDensity, Gradient, Accepted, Proposals, Config)) :-
		Proposals is Proposals0 + 1,
		transition(Config, State0, LogDensity0, Gradient0, State, LogDensity, Gradient, Increment),
		Accepted is Accepted0 + Increment.

	% random walk with symmetric noise
	transition(random_walk(Distribution, Scales), State0, LogDensity0, Gradient, State, LogDensity, Gradient, Increment) :-
		^^random_walk_propose(_Random_, Distribution, Scales, State0, Proposed),
		(	^^target_log_density(_Target_, Proposed, LogDensity1),
			LogAlpha is LogDensity1 - LogDensity0,
			^^metropolis_accept(_Random_, LogAlpha) ->
			State = Proposed,
			LogDensity = LogDensity1,
			Increment = 1
		;	State = State0,
			LogDensity = LogDensity0,
			Increment = 0
		).
	% independent proposals from a normal distribution
	transition(independent(Center, Scales), State0, LogDensity0, Gradient, State, LogDensity, Gradient, Increment) :-
		^^random_walk_propose(_Random_, normal, Scales, Center, Proposed),
		(	^^target_log_density(_Target_, Proposed, LogDensity1),
			independent_log_ratio(State0, Proposed, Center, Scales, 0.0, LogRatio),
			LogAlpha is LogDensity1 - LogDensity0 + LogRatio,
			^^metropolis_accept(_Random_, LogAlpha) ->
			State = Proposed,
			LogDensity = LogDensity1,
			Increment = 1
		;	State = State0,
			LogDensity = LogDensity0,
			Increment = 0
		).
	% Metropolis-adjusted Langevin algorithm
	transition(mala(Scales), State0, LogDensity0, Gradient0, State, LogDensity, Gradient, Increment) :-
		langevin_propose(State0, Gradient0, Scales, Proposed),
		(	^^target_log_density(_Target_, Proposed, LogDensity1),
			_Target_::log_density_gradient(Proposed, Gradient1),
			langevin_log_ratio(State0, Gradient0, Proposed, Gradient1, Scales, 0.0, LogRatio),
			LogAlpha is LogDensity1 - LogDensity0 + LogRatio,
			^^metropolis_accept(_Random_, LogAlpha) ->
			State = Proposed,
			LogDensity = LogDensity1,
			Gradient = Gradient1,
			Increment = 1
		;	State = State0,
			LogDensity = LogDensity0,
			Gradient = Gradient0,
			Increment = 0
		).
	% custom proposal
	transition(custom(Proposal), State0, LogDensity0, Gradient, State, LogDensity, Gradient, Increment) :-
		Proposal::propose(State0, _Random_, Proposed),
		(	^^target_log_density(_Target_, Proposed, LogDensity1),
			(	Proposal::log_proposal_ratio(State0, Proposed, LogRatio) ->
				true
			;	LogRatio = 0.0
			),
			LogAlpha is LogDensity1 - LogDensity0 + LogRatio,
			^^metropolis_accept(_Random_, LogAlpha) ->
			State = Proposed,
			LogDensity = LogDensity1,
			Increment = 1
		;	State = State0,
			LogDensity = LogDensity0,
			Increment = 0
		).

	% log(q(State | Proposed) / q(Proposed | State)) for independent normal proposals
	independent_log_ratio([], [], [], [], LogRatio, LogRatio).
	independent_log_ratio([Value| Values], [Proposed| Proposals], [Center| Centers], [Scale| Scales], LogRatio0, LogRatio) :-
		LogRatio1 is LogRatio0 + ((Proposed - Center) ** 2 - (Value - Center) ** 2) / (2.0 * Scale * Scale),
		independent_log_ratio(Values, Proposals, Centers, Scales, LogRatio1, LogRatio).

	langevin_propose([], [], [], []).
	langevin_propose([Value| Values], [Gradient| Gradients], [Scale| Scales], [Proposed| Proposals]) :-
		_Random_::standard_normal(Noise),
		Proposed is Value + 0.5 * Scale * Scale * Gradient + Scale * Noise,
		langevin_propose(Values, Gradients, Scales, Proposals).

	% log(q(State | Proposed) / q(Proposed | State)) for Langevin proposals
	langevin_log_ratio([], [], [], [], [], LogRatio, LogRatio).
	langevin_log_ratio([Value| Values], [Gradient| Gradients], [Proposed| Proposals], [ProposedGradient| ProposedGradients], [Scale| Scales], LogRatio0, LogRatio) :-
		Variance is Scale * Scale,
		Forward is Proposed - Value - 0.5 * Variance * Gradient,
		Backward is Value - Proposed - 0.5 * Variance * ProposedGradient,
		LogRatio1 is LogRatio0 + (Forward * Forward - Backward * Backward) / (2.0 * Variance),
		langevin_log_ratio(Values, Gradients, Proposals, ProposedGradients, Scales, LogRatio1, LogRatio).

	kernel_state(kernel(State, _, _, _, _, _), State).

	kernel_counts(kernel(_, _, _, Accepted, Proposals, _), Accepted, Proposals).

	kernel_diagnostics(kernel(_, LogDensity, _, _, _, Config), [sampler(metropolis_hastings_sampler), kernel(Kernel), final_log_density(LogDensity)| Extra]) :-
		config_diagnostics(Config, Kernel, Extra).

	config_diagnostics(random_walk(Distribution, Scales), random_walk, [step_size(Scales), proposal_distribution(Distribution)]).
	config_diagnostics(independent(Center, Scales), independent, [step_size(Scales), proposal_center(Center)]).
	config_diagnostics(mala(Scales), mala, [step_size(Scales)]).
	config_diagnostics(custom(Proposal), custom, [proposal(Proposal)]).

	random_generator(_Random_).

	sampler_default_option(kernel(random_walk)).
	sampler_default_option(step_size(1.0)).
	sampler_default_option(proposal_distribution(normal)).

	sampler_valid_option(kernel(Kernel)) :-
		(	Kernel == random_walk
		;	Kernel == independent
		;	Kernel == mala
		),
		!.
	sampler_valid_option(step_size(StepSize)) :-
		^^valid_step_size(StepSize).
	sampler_valid_option(proposal_distribution(Distribution)) :-
		^^valid_proposal_distribution(Distribution).
	sampler_valid_option(proposal_center(Center)) :-
		Center = [_| _],
		type::valid(list(number), Center).
	sampler_valid_option(proposal(Proposal)) :-
		callable(Proposal).

:- end_object.


:- object(metropolis_hastings_sampler(_Target_),
	extends(metropolis_hastings_sampler(_Target_, fast_random(xoshiro128pp)))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Metropolis-Hastings sampler using the Xoshiro128++ random number generator via ``fast_random(xoshiro128pp)``.',
		parameters is [
			'Target' - 'Target object implementing the ``target_protocol`` protocol.'
		],
		see_also is [metropolis_hastings_sampler(_, _), target_protocol]
	]).

:- end_object.
