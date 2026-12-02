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


:- object(adaptive_metropolis_sampler(_Target_, _Random_),
	imports(metropolis_hastings_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Adaptive random walk Metropolis sampler. Parameterized by a target object implementing the ``target_protocol`` protocol and by a random number generator object (e.g. ``fast_random(xoshiro128pp)``) implementing the ``sampling_protocol`` protocol and the ``randomize/1`` predicate. Supports the Haario et al. adaptive Metropolis algorithm (proposal covariance learned from the chain history), the Vihola robust adaptive Metropolis algorithm (shape adapted towards a target acceptance rate), and a global proposal scale adaptation towards a target acceptance rate.',
		parameters is [
			'Target' - 'Target object implementing the ``target_protocol`` protocol.',
			'Random' - 'Random number generator object implementing the ``sampling_protocol`` protocol and providing the ``randomize/1`` predicate.'
		],
		remarks is [
			'Adaptation' - 'The ``adaptation(Adaptation)`` option selects the adaptation scheme: ``haario`` (default; proposals are drawn from a multivariate normal with covariance ``2.38^2/d`` times the sample covariance of the chain plus ``epsilon`` times the identity), ``ram`` (robust adaptive Metropolis: the Cholesky factor of the proposal covariance is updated at every iteration using rank-one updates and downdates so that the acceptance rate approaches the ``target_acceptance(Rate)`` option, by default ``0.234``), or ``scaling`` (a single global scale multiplying the ``step_size(StepSize)`` option is adapted towards the target acceptance rate).',
			'Initial proposal' - 'The ``step_size(StepSize)`` option (a positive number or a list with one positive number per state coordinate; default: ``1.0``) sets the initial proposal standard deviations.',
			'Adaptation schedule' - 'The ``haario`` covariance is accumulated from the first iteration but only used from iteration ``adaptation_start(Count)`` (default: ``50``) and then updated every ``adaptation_interval(Count)`` iterations (default: ``25``), using ``adaptation_epsilon(Epsilon)`` (default: ``1.0e-6``). The ``ram`` and ``scaling`` schemes use step sizes ``n^-Gamma`` where ``Gamma`` is the ``adaptation_decay(Gamma)`` option (default: ``0.66``; must be in the interval ``(0.5, 1]``).',
			'Validity of the chain' - 'By default adaptation only takes place during burn-in (``adapt_during_sampling(false)``), so the samples are drawn from a fixed-kernel Markov chain with the target as its invariant distribution. Set ``adapt_during_sampling(true)`` to keep adapting during sampling (the adaptation is diminishing but the chain is then not Markov). Without burn-in there is no adaptation unless this option is true.',
			'Target support' - 'Proposals for which the target log-density fails or is the atom ``negative_infinity`` are rejected. The initial state must be inside the support of the target.',
			'Dependencies' - 'Reuses the ``linear_algebra`` library (rank-one Cholesky updates and downdates, covariance accumulation) and the ``multivariate_distributions`` library (covariance factorization reuse for multivariate normal proposals).'
		],
		see_also is [sampler_protocol, target_protocol, metropolis_hastings_sampler(_, _), gibbs_sampler(_, _), linear_algebra, multivariate_distributions(_)]
	]).

	:- uses(linear_algebra, [
		add_matrices/3, add_scaled_outer_product/4, add_vectors/3, cholesky_downdate/3, cholesky_update/3,
		diagonal_matrix/2, euclidean_norm/2, matrix_vector_product/3, new_matrix/4, scale_matrix/3,
		scale_vector/3, shift_matrix_diagonal/3, subtract_vectors/3, transpose_matrix/2
	]).

	:- uses(list, [
		length/2
	]).

	kernel_start(Options, State, kernel(State, LogDensity, 0, 0, Config, Adaptation)) :-
		length(State, Dimension),
		^^check_initial_state(_Target_, State, LogDensity),
		^^option(step_size(StepSize), Options),
		^^step_scales(StepSize, Dimension, Scales),
		^^option(adaptation(Mode), Options),
		^^option(adaptation_start(Start), Options),
		^^option(adaptation_interval(Interval), Options),
		^^option(adaptation_epsilon(Epsilon), Options),
		^^option(target_acceptance(TargetAcceptance), Options),
		^^option(adaptation_decay(Decay), Options),
		^^option(adapt_during_sampling(DuringSampling), Options),
		Config = config(Mode, Dimension, Scales, Start, Interval, Epsilon, TargetAcceptance, Decay, DuringSampling),
		initial_adaptation(Mode, Dimension, Scales, State, Adaptation).

	initial_adaptation(haario, Dimension, Scales, State, haario(1, State, ZeroMatrix, Factorization, Covariance)) :-
		new_matrix(Dimension, Dimension, 0.0, ZeroMatrix),
		squares(Scales, Variances),
		diagonal_matrix(Variances, Covariance),
		multivariate_distributions(_Random_)::multivariate_normal_factorization(Covariance, Factorization).
	initial_adaptation(ram, _, Scales, _, ram(CholeskyFactor)) :-
		diagonal_matrix(Scales, CholeskyFactor).
	initial_adaptation(scaling, _, _, _, scaling(0.0)).

	squares([], []).
	squares([Value| Values], [Square| Squares]) :-
		Square is Value * Value,
		squares(Values, Squares).

	kernel_step(_Options, Iteration, Phase, kernel(State0, LogDensity0, Accepted0, Proposals0, Config, Adaptation0), kernel(State, LogDensity, Accepted, Proposals, Config, Adaptation)) :-
		Proposals is Proposals0 + 1,
		Config = config(Mode, _, _, _, _, _, _, _, DuringSampling),
		(	(	Phase == burn_in
			;	DuringSampling == true
			) ->
			Adapting = true
		;	Adapting = false
		),
		adaptive_step(Mode, Adapting, Iteration, Config, State0, LogDensity0, Adaptation0, State, LogDensity, Increment, Adaptation),
		Accepted is Accepted0 + Increment.

	% Haario et al. adaptive Metropolis
	adaptive_step(haario, Adapting, _, Config, State0, LogDensity0, haario(Count0, Mean0, M2_0, Factorization0, Covariance0), State, LogDensity, Increment, Adaptation) :-
		multivariate_distributions(_Random_)::multivariate_normal_from_factorization(State0, Factorization0, Proposed),
		metropolis_move(State0, LogDensity0, Proposed, State, LogDensity, Increment, _),
		(	Adapting == true ->
			Config = config(_, Dimension, _, Start, Interval, Epsilon, _, _, _),
			Count is Count0 + 1,
			subtract_vectors(State, Mean0, Delta),
			Scale is Count0 / Count,
			InverseCount is 1.0 / Count,
			scale_vector(Delta, InverseCount, MeanDelta),
			add_vectors(Mean0, MeanDelta, Mean),
			add_scaled_outer_product(Delta, Scale, M2_0, M2),
			(	Count >= Start,
				(Count - Start) mod Interval =:= 0 ->
				proposal_covariance(M2, Count, Dimension, Epsilon, Covariance),
				multivariate_distributions(_Random_)::multivariate_normal_factorization(Covariance, Factorization)
			;	Covariance = Covariance0,
				Factorization = Factorization0
			),
			Adaptation = haario(Count, Mean, M2, Factorization, Covariance)
		;	Adaptation = haario(Count0, Mean0, M2_0, Factorization0, Covariance0)
		).
	% Vihola robust adaptive Metropolis
	adaptive_step(ram, Adapting, Iteration, Config, State0, LogDensity0, ram(CholeskyFactor0), State, LogDensity, Increment, Adaptation) :-
		length(State0, Dimension),
		standard_normals(Dimension, Noise),
		matrix_vector_product(CholeskyFactor0, Noise, Displacement),
		add_vectors(State0, Displacement, Proposed),
		metropolis_move(State0, LogDensity0, Proposed, State, LogDensity, Increment, Alpha),
		(	Adapting == true ->
			Config = config(_, _, _, _, _, _, TargetAcceptance, Decay, _),
			Rate is min(1.0, Dimension * Iteration ** (-Decay)),
			Change is Rate * (Alpha - TargetAcceptance),
			euclidean_norm(Noise, Norm),
			robust_update(Change, Norm, Displacement, CholeskyFactor0, CholeskyFactor)
		;	CholeskyFactor = CholeskyFactor0
		),
		Adaptation = ram(CholeskyFactor).
	% global scale adaptation
	adaptive_step(scaling, Adapting, Iteration, Config, State0, LogDensity0, scaling(LogScale0), State, LogDensity, Increment, scaling(LogScale)) :-
		Config = config(_, _, Scales, _, _, _, TargetAcceptance, Decay, _),
		Scale is exp(LogScale0),
		scale_vector(Scales, Scale, ScaledScales),
		^^random_walk_propose(_Random_, normal, ScaledScales, State0, Proposed),
		metropolis_move(State0, LogDensity0, Proposed, State, LogDensity, Increment, Alpha),
		(	Adapting == true ->
			Rate is Iteration ** (-Decay),
			LogScale is LogScale0 + Rate * (Alpha - TargetAcceptance)
		;	LogScale = LogScale0
		).

	% Metropolis accept/reject step also returning the acceptance probability
	metropolis_move(State0, LogDensity0, Proposed, State, LogDensity, Increment, Alpha) :-
		(	^^target_log_density(_Target_, Proposed, LogDensity1) ->
			LogAlpha is LogDensity1 - LogDensity0,
			Alpha is exp(min(0.0, max(LogAlpha, -700.0))),
			(	^^metropolis_accept(_Random_, LogAlpha) ->
				State = Proposed,
				LogDensity = LogDensity1,
				Increment = 1
			;	State = State0,
				LogDensity = LogDensity0,
				Increment = 0
			)
		;	State = State0,
			LogDensity = LogDensity0,
			Increment = 0,
			Alpha = 0.0
		).

	standard_normals(0, []) :-
		!.
	standard_normals(Count, [Noise| Noises]) :-
		_Random_::standard_normal(Noise),
		Remaining is Count - 1,
		standard_normals(Remaining, Noises).

	% proposal covariance: 2.38^2/d * (sample covariance + epsilon * identity)
	proposal_covariance(M2, Count, Dimension, Epsilon, Covariance) :-
		Factor is 2.38 * 2.38 / Dimension,
		SampleScale is Factor / (Count - 1),
		scale_matrix(M2, SampleScale, Scaled),
		Shift is Factor * Epsilon,
		shift_matrix_diagonal(Scaled, Shift, Shifted),
		% symmetrize to discard floating-point asymmetries
		transpose_matrix(Shifted, Transposed),
		add_matrices(Shifted, Transposed, Sum),
		scale_matrix(Sum, 0.5, Covariance).

	% S * S^T is updated to S * (I + Change * U * U^T / |U|^2) * S^T; the
	% downdate is skipped when it would make the factor not positive definite
	robust_update(Change, Norm, Displacement, CholeskyFactor0, CholeskyFactor) :-
		(	Change > 0.0,
			Norm > 0.0 ->
			Coefficient is sqrt(Change) / Norm,
			scale_vector(Displacement, Coefficient, Vector),
			cholesky_update(CholeskyFactor0, Vector, CholeskyFactor)
		;	Change < 0.0,
			Norm > 0.0 ->
			Coefficient is sqrt(-Change) / Norm,
			scale_vector(Displacement, Coefficient, Vector),
			catch(cholesky_downdate(CholeskyFactor0, Vector, CholeskyFactor), error(domain_error(positive_definite_downdate, _), _), CholeskyFactor = CholeskyFactor0)
		;	CholeskyFactor = CholeskyFactor0
		).

	kernel_state(kernel(State, _, _, _, _, _), State).

	kernel_counts(kernel(_, _, Accepted, Proposals, _, _), Accepted, Proposals).

	kernel_diagnostics(kernel(_, LogDensity, _, _, config(Mode, _, Scales, Start, Interval, Epsilon, TargetAcceptance, Decay, DuringSampling), Adaptation), [sampler(adaptive_metropolis_sampler), adaptation(Mode), final_log_density(LogDensity), step_size(Scales), adapt_during_sampling(DuringSampling)| Extra]) :-
		adaptation_diagnostics(Adaptation, Start, Interval, Epsilon, TargetAcceptance, Decay, Extra).

	adaptation_diagnostics(haario(Count, Mean, _, _, Covariance), Start, Interval, Epsilon, _, _, [adaptation_start(Start), adaptation_interval(Interval), adaptation_epsilon(Epsilon), chain_length(Count), chain_mean(Mean), proposal_covariance(Covariance)]).
	adaptation_diagnostics(ram(CholeskyFactor), _, _, _, TargetAcceptance, Decay, [target_acceptance(TargetAcceptance), adaptation_decay(Decay), proposal_cholesky_factor(CholeskyFactor)]).
	adaptation_diagnostics(scaling(LogScale), _, _, _, TargetAcceptance, Decay, [target_acceptance(TargetAcceptance), adaptation_decay(Decay), proposal_scale(Scale)]) :-
		Scale is exp(LogScale).

	random_generator(_Random_).

	sampler_default_option(adaptation(haario)).
	sampler_default_option(step_size(1.0)).
	sampler_default_option(adaptation_start(50)).
	sampler_default_option(adaptation_interval(25)).
	sampler_default_option(adaptation_epsilon(1.0e-6)).
	sampler_default_option(target_acceptance(0.234)).
	sampler_default_option(adaptation_decay(0.66)).
	sampler_default_option(adapt_during_sampling(false)).

	sampler_valid_option(adaptation(Adaptation)) :-
		(	Adaptation == haario
		;	Adaptation == ram
		;	Adaptation == scaling
		),
		!.
	sampler_valid_option(step_size(StepSize)) :-
		^^valid_step_size(StepSize).
	sampler_valid_option(adaptation_start(Start)) :-
		integer(Start),
		Start >= 2.
	sampler_valid_option(adaptation_interval(Interval)) :-
		integer(Interval),
		Interval >= 1.
	sampler_valid_option(adaptation_epsilon(Epsilon)) :-
		number(Epsilon),
		Epsilon > 0.
	sampler_valid_option(target_acceptance(Rate)) :-
		number(Rate),
		Rate > 0,
		Rate < 1.
	sampler_valid_option(adaptation_decay(Decay)) :-
		number(Decay),
		Decay > 0.5,
		Decay =< 1.
	sampler_valid_option(adapt_during_sampling(Boolean)) :-
		(	Boolean == true
		;	Boolean == false
		),
		!.

:- end_object.


:- object(adaptive_metropolis_sampler(_Target_),
	extends(adaptive_metropolis_sampler(_Target_, fast_random(xoshiro128pp)))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Adaptive Metropolis sampler using the Xoshiro128++ random number generator via ``fast_random(xoshiro128pp)``.',
		parameters is [
			'Target' - 'Target object implementing the ``target_protocol`` protocol.'
		],
		see_also is [adaptive_metropolis_sampler(_, _), target_protocol]
	]).

:- end_object.
