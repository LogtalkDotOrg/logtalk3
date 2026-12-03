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


:- category(hamiltonian_monte_carlo_common,
	extends(sampler_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Shared predicates for Hamiltonian Monte Carlo samplers: metrics (inverse mass matrices), momentum draws, kinetic energy, leapfrog integration, the Hamiltonian proposal, the step size heuristic, and the burn-in adaptation of the step size (dual averaging) and of the metric (windowed estimation). All random draws use a random number generator object passed as an argument.',
		see_also is [sampler_common, differentiable_target_protocol]
	]).

	:- protected(build_metric/4).
	:- mode(build_metric(+atom, +positive_integer, +term, -compound), one_or_error).
	:- info(build_metric/4, [
		comment is 'Builds a metric from the kind of mass matrix (``identity``, ``diagonal``, or ``dense``), the state dimension, and the inverse mass matrix or the atom ``none`` for the identity matrix. The inverse mass matrix is a square matrix (list of lists); for the ``diagonal`` kind it must be a diagonal matrix with positive diagonal entries and ``0.0`` off-diagonal entries and for the ``identity`` kind it is ignored. A metric is a term ``diagonal(InverseDiagonal)`` or ``dense(InverseMatrix, CholeskyFactor)`` where the Cholesky factor is the lower-triangular factor of the inverse mass matrix.',
		argnames is ['Kind', 'Dimension', 'InverseMass', 'Metric'],
		exceptions is [
			'The inverse mass matrix is not a list of lists of numbers, or (diagonal kind) is not a diagonal matrix with positive entries' - domain_error(inverse_mass_matrix, 'InverseMass'),
			'The inverse mass matrix is not a square matrix with the state dimension' - domain_error(inverse_mass_matrix_dimension, 'Dimension'),
			'The dense inverse mass matrix is not positive definite' - domain_error(positive_definite_matrix, 'InverseMass')
		]
	]).

	:- protected(inverse_mass/2).
	:- mode(inverse_mass(+compound, -list(list(number))), one).
	:- info(inverse_mass/2, [
		comment is 'Returns the inverse mass matrix of a metric as a matrix (list of lists); for diagonal metrics it is a diagonal matrix.',
		argnames is ['Metric', 'InverseMass']
	]).

	:- protected(draw_momentum/3).
	:- mode(draw_momentum(+object_identifier, +compound, -list(float)), one).
	:- info(draw_momentum/3, [
		comment is 'Draws a momentum vector from the zero-mean normal distribution whose covariance is the mass matrix (the inverse of the inverse mass matrix of the metric).',
		argnames is ['Random', 'Metric', 'Momentum']
	]).

	:- protected(kinetic_energy/3).
	:- mode(kinetic_energy(+compound, +list(number), -float), one).
	:- info(kinetic_energy/3, [
		comment is 'Kinetic energy of a momentum vector: half of the product of the momentum by the inverse mass matrix times the momentum.',
		argnames is ['Metric', 'Momentum', 'Energy']
	]).

	:- protected(target_gradient/3).
	:- mode(target_gradient(+object_identifier, +list(number), -list(number)), zero_or_one).
	:- info(target_gradient/3, [
		comment is 'Evaluates the gradient of the log-density of a target at a state. Fails when the target fails or when the gradient is not a list of finite numbers with the same length as the state.',
		argnames is ['Target', 'State', 'Gradient']
	]).

	:- protected(leapfrog/10).
	:- mode(leapfrog(+object_identifier, +compound, +positive_number, +positive_integer, +list(number), +list(number), +list(number), -list(number), -list(number), -list(number)), zero_or_one).
	:- info(leapfrog/10, [
		comment is 'Integrates the Hamiltonian dynamics using the given number of leapfrog steps starting from a state, momentum, and log-density gradient, returning the final state, momentum, and gradient. Fails when the gradient cannot be computed at some step.',
		argnames is ['Target', 'Metric', 'StepSize', 'Steps', 'State0', 'Momentum0', 'Gradient0', 'State', 'Momentum', 'Gradient']
	]).

	:- protected(hamiltonian_proposal/12).
	:- mode(hamiltonian_proposal(+object_identifier, +compound, +positive_number, +positive_integer, +list(number), +float, +list(number), +list(number), -list(number), -float, -list(number), -float), zero_or_one).
	:- info(hamiltonian_proposal/12, [
		comment is 'Computes a Hamiltonian proposal: integrates the dynamics and returns the proposed state, its log-density and gradient, and the log acceptance ratio (the negated change in the total energy). Fails for divergent trajectories: when the gradient or log-density cannot be computed, when an arithmetic evaluation error occurs, or when the energy increases by more than 1000.',
		argnames is ['Target', 'Metric', 'StepSize', 'Steps', 'State0', 'LogDensity0', 'Momentum0', 'Gradient0', 'State', 'LogDensity', 'Gradient', 'LogAlpha']
	]).

	:- protected(find_step_size/9).
	:- mode(find_step_size(+object_identifier, +object_identifier, +compound, +list(number), +float, +list(number), +positive_number, -positive_number, -positive_integer), one).
	:- info(find_step_size/9, [
		comment is 'Heuristic to find a reasonable step size (Hoffman and Gelman, 2014): starting from the given step size, doubles or halves it until the acceptance probability of a single leapfrog step crosses ``0.5``. Also returns the number of gradient evaluations used.',
		argnames is ['Target', 'Random', 'Metric', 'State', 'LogDensity', 'Gradient', 'InitialStepSize', 'StepSize', 'Evaluations']
	]).

	:- protected(adaptation_schedule/5).
	:- mode(adaptation_schedule(+integer, +non_negative_integer, +positive_integer, +positive_integer, -compound), zero_or_one).
	:- info(adaptation_schedule/5, [
		comment is 'Computes the initial schedule of the windowed adaptation (Stan) given the number of warm-up (burn-in) iterations and the sizes of the initial buffer, terminal buffer, and base window. When the buffers and window do not fit in the warm-up, the initial buffer is 15% and the terminal buffer 10% of it and the first window uses the remaining iterations. Fails for fewer than 20 warm-up iterations. The schedule is a term ``schedule(WindowSize, NextWindowEnd, InitialBuffer, TerminalBuffer)``.',
		argnames is ['NumWarmup', 'InitialBuffer', 'TerminalBuffer', 'BaseWindow', 'Schedule']
	]).

	:- protected(schedule_in_window/3).
	:- mode(schedule_in_window(+compound, +non_negative_integer, +integer), zero_or_one).
	:- info(schedule_in_window/3, [
		comment is 'True when the given 0-based warm-up iteration counter is inside a slow adaptation window, i.e. after the initial buffer and before the terminal buffer.',
		argnames is ['Schedule', 'Counter', 'NumWarmup']
	]).

	:- protected(schedule_window_end/2).
	:- mode(schedule_window_end(+compound, +non_negative_integer), zero_or_one).
	:- info(schedule_window_end/2, [
		comment is 'True when the given 0-based warm-up iteration counter is the last iteration of the current slow adaptation window.',
		argnames is ['Schedule', 'Counter']
	]).

	:- protected(schedule_advance/4).
	:- mode(schedule_advance(+compound, +integer, +non_negative_integer, -compound), one).
	:- info(schedule_advance/4, [
		comment is 'Computes the schedule after the end of a slow adaptation window: the next window is twice as large unless it would leave no room for a following window of the same size, in which case it extends up to the terminal buffer.',
		argnames is ['Schedule0', 'NumWarmup', 'Counter', 'Schedule']
	]).

	:- protected(dual_averaging_start/2).
	:- mode(dual_averaging_start(+positive_number, -compound), one).
	:- info(dual_averaging_start/2, [
		comment is 'Starts (or restarts) the dual averaging step size adaptation (Nesterov, 2009; Hoffman and Gelman, 2014) shrinking towards ``log(10*StepSize)``.',
		argnames is ['StepSize', 'DualAveraging']
	]).

	:- protected(dual_averaging_update/8).
	:- mode(dual_averaging_update(+compound, +number, +number, +number, +number, +number, -positive_number, -compound), one).
	:- info(dual_averaging_update/8, [
		comment is 'Updates the dual averaging state with the acceptance statistic of an iteration given the target acceptance statistic, the regularization scale (gamma), the iteration offset (t0), and the decay exponent (kappa), returning the step size to use for the next iteration (the logarithm of the step size is clamped to the interval [-50, 50]).',
		argnames is ['DualAveraging0', 'TargetAcceptance', 'Gamma', 'T0', 'Kappa', 'AcceptStat', 'StepSize', 'DualAveraging']
	]).

	:- protected(dual_averaging_step_size/2).
	:- mode(dual_averaging_step_size(+compound, -positive_number), one).
	:- info(dual_averaging_step_size/2, [
		comment is 'Final step size of the dual averaging: the exponential of the averaged iterates.',
		argnames is ['DualAveraging', 'StepSize']
	]).

	:- protected(window_metric/4).
	:- mode(window_metric(+atom, +list(list(number)), +compound, -compound), one).
	:- info(window_metric/4, [
		comment is 'Estimates a new metric from the draws of a slow adaptation window: the regularized sample variances (``diagonal`` kind) or covariance matrix (``dense`` kind). The regularization shrinks the estimate towards a small multiple of the identity matrix as in Stan: ``n/(n+5) * estimate + 1e-3 * 5/(n+5) * identity``. The previous metric is returned when the dense estimate is not positive definite.',
		argnames is ['Kind', 'Draws', 'Metric0', 'Metric']
	]).

	:- protected(adaptation_start/5).
	:- mode(adaptation_start(+atom, +integer, +compound, +positive_number, -compound), zero_or_one).
	:- info(adaptation_start/5, [
		comment is 'Starts the burn-in adaptation of the step size (dual averaging) and, except for the ``identity`` metric kind, of the metric (windowed estimation). The parameters are a term ``parameters(TargetAcceptance, Gamma, T0, Kappa, InitialBuffer, TerminalBuffer, BaseWindow)``. Fails when there are fewer than 20 burn-in iterations.',
		argnames is ['Kind', 'NumWarmup', 'Parameters', 'StepSize', 'Adaptation']
	]).

	:- protected(adaptation_step/12).
	:- mode(adaptation_step(+object_identifier, +object_identifier, +compound, +number, +list(number), +float, +list(number), +compound, -positive_number, -compound, -compound, -non_negative_integer), one).
	:- info(adaptation_step/12, [
		comment is 'Advances the adaptation after a burn-in iteration given its acceptance statistic and the resulting state, log-density, and gradient: updates the step size using dual averaging and, at the end of a slow window, the metric (restarting the dual averaging from a step size found using the current state). Returns the new step size and metric, the adaptation state (a term ``finished(MetricUpdates)`` after the last burn-in iteration, when the final step size is the dual averaging final step size), and the number of gradient evaluations used.',
		argnames is ['Target', 'Random', 'Adaptation0', 'AcceptStat', 'State', 'LogDensity', 'Gradient', 'Metric0', 'StepSize', 'Metric', 'Adaptation', 'Evaluations']
	]).

	:- uses(linear_algebra, [
		add_scaled_vector/4, cholesky_decomposition/2, diagonal_matrix/2, dot_product/3,
		matrix_column/3, matrix_diagonal/2, matrix_vector_product/3, shift_matrix_diagonal/3,
		solve_upper_triangular/3, transpose_matrix/2
	]).

	:- uses(list, [
		length/2
	]).

	:- uses(type, [
		valid/2
	]).

	build_metric(identity, Dimension, _, diagonal(Ones)) :-
		!,
		ones(Dimension, Ones).
	build_metric(diagonal, Dimension, InverseMass, diagonal(InverseDiagonal)) :-
		!,
		(	InverseMass == none ->
			ones(Dimension, InverseDiagonal)
		;	valid_matrix(InverseMass) ->
			(	square_matrix(InverseMass, Dimension) ->
				matrix_diagonal(InverseMass, InverseDiagonal),
				diagonal_matrix(InverseDiagonal, Expected),
				(	^^valid_step_size(InverseDiagonal),
					InverseMass == Expected ->
					true
				;	domain_error(inverse_mass_matrix, InverseMass)
				)
			;	domain_error(inverse_mass_matrix_dimension, Dimension)
			)
		;	domain_error(inverse_mass_matrix, InverseMass)
		).
	build_metric(dense, Dimension, InverseMass, dense(InverseMatrix, CholeskyFactor)) :-
		(	InverseMass == none ->
			ones(Dimension, Ones),
			diagonal_matrix(Ones, InverseMatrix)
		;	valid_matrix(InverseMass) ->
			(	square_matrix(InverseMass, Dimension) ->
				InverseMatrix = InverseMass
			;	domain_error(inverse_mass_matrix_dimension, Dimension)
			)
		;	domain_error(inverse_mass_matrix, InverseMass)
		),
		cholesky_decomposition(InverseMatrix, CholeskyFactor).

	ones(0, []) :-
		!.
	ones(Count, [1.0| Ones]) :-
		Remaining is Count - 1,
		ones(Remaining, Ones).

	valid_matrix(Matrix) :-
		valid(non_empty_list(non_empty_list(number)), Matrix).

	square_matrix(Matrix, Dimension) :-
		length(Matrix, Dimension),
		row_lengths(Matrix, Dimension).

	row_lengths([], _).
	row_lengths([Row| Rows], Dimension) :-
		length(Row, Dimension),
		row_lengths(Rows, Dimension).

	inverse_mass(diagonal(InverseDiagonal), InverseMatrix) :-
		diagonal_matrix(InverseDiagonal, InverseMatrix).
	inverse_mass(dense(InverseMatrix, _), InverseMatrix).

	draw_momentum(Random, Metric, Momentum) :-
		momentum_from_noise(Metric, Random, Momentum).

	% first argument indexing on the metric avoids leaving choice points
	momentum_from_noise(diagonal(InverseDiagonal), Random, Momentum) :-
		length(InverseDiagonal, Dimension),
		univariate_distributions(Random)::standard_normal_samples(Dimension, Noise),
		scale_noise(Noise, InverseDiagonal, Momentum).
	momentum_from_noise(dense(InverseMatrix, CholeskyFactor), Random, Momentum) :-
		length(InverseMatrix, Dimension),
		univariate_distributions(Random)::standard_normal_samples(Dimension, Noise),
		% the inverse mass matrix is L * L^T so the momentum is L^-T * noise
		transpose_matrix(CholeskyFactor, UpperFactor),
		solve_upper_triangular(UpperFactor, Noise, Momentum).

	scale_noise([], [], []).
	scale_noise([Noise| Noises], [InverseMass| InverseMasses], [Momentum| Momenta]) :-
		Momentum is Noise / sqrt(InverseMass),
		scale_noise(Noises, InverseMasses, Momenta).

	velocity(diagonal(InverseDiagonal), Momentum, Velocity) :-
		multiply(InverseDiagonal, Momentum, Velocity).
	velocity(dense(InverseMatrix, _), Momentum, Velocity) :-
		matrix_vector_product(InverseMatrix, Momentum, Velocity).

	multiply([], [], []).
	multiply([Value1| Values1], [Value2| Values2], [Product| Products]) :-
		Product is Value1 * Value2,
		multiply(Values1, Values2, Products).

	kinetic_energy(Metric, Momentum, Energy) :-
		velocity(Metric, Momentum, Velocity),
		dot_product(Momentum, Velocity, Product),
		Energy is 0.5 * Product.

	target_gradient(Target, State, Gradient) :-
		Target::log_density_gradient(State, Gradient),
		length(State, Dimension),
		length(Gradient, Dimension),
		finite_numbers(Gradient).

	finite_numbers([]).
	finite_numbers([Number| Numbers]) :-
		^^finite_number(Number),
		finite_numbers(Numbers).

	leapfrog(Target, Metric, StepSize, Steps, State0, Momentum0, Gradient0, State, Momentum, Gradient) :-
		(	Steps =:= 0 ->
			State = State0,
			Momentum = Momentum0,
			Gradient = Gradient0
		;	HalfStep is StepSize / 2.0,
			add_scaled_vector(Gradient0, HalfStep, Momentum0, HalfMomentum),
			velocity(Metric, HalfMomentum, Velocity),
			add_scaled_vector(Velocity, StepSize, State0, State1),
			target_gradient(Target, State1, Gradient1),
			add_scaled_vector(Gradient1, HalfStep, HalfMomentum, Momentum1),
			RemainingSteps is Steps - 1,
			leapfrog(Target, Metric, StepSize, RemainingSteps, State1, Momentum1, Gradient1, State, Momentum, Gradient)
		).

	hamiltonian_proposal(Target, Metric, StepSize, Steps, State0, LogDensity0, Momentum0, Gradient0, State, LogDensity, Gradient, LogAlpha) :-
		kinetic_energy(Metric, Momentum0, Kinetic0),
		catch(
			proposal_ratio(Target, Metric, StepSize, Steps, State0, LogDensity0, Kinetic0, Momentum0, Gradient0, State, LogDensity, Gradient, LogAlpha),
			error(evaluation_error(_), _),
			fail
		).

	proposal_ratio(Target, Metric, StepSize, Steps, State0, LogDensity0, Kinetic0, Momentum0, Gradient0, State, LogDensity, Gradient, LogAlpha) :-
		leapfrog(Target, Metric, StepSize, Steps, State0, Momentum0, Gradient0, State, Momentum, Gradient),
		^^target_log_density(Target, State, LogDensity),
		kinetic_energy(Metric, Momentum, Kinetic),
		LogAlpha is LogDensity - LogDensity0 + Kinetic0 - Kinetic,
		LogAlpha =:= LogAlpha,
		LogAlpha >= -1000.0.

	find_step_size(Target, Random, Metric, State, LogDensity, Gradient, StepSize0, StepSize, Evaluations) :-
		draw_momentum(Random, Metric, Momentum),
		trial_log_ratio(Target, Metric, StepSize0, State, LogDensity, Momentum, Gradient, LogRatio),
		(	LogRatio > -0.6931471805599453 ->
			Direction = 1.0
		;	Direction = -1.0
		),
		search_step_size(60, Direction, Target, Metric, StepSize0, State, LogDensity, Momentum, Gradient, StepSize, 1, Count),
		Evaluations is Count + 1.

	% the search stops when the acceptance probability of a leapfrog step
	% crosses 0.5 (or after a bounded number of doublings or halvings)
	search_step_size(Remaining, Direction, Target, Metric, StepSize0, State, LogDensity, Momentum, Gradient, StepSize, Count0, Count) :-
		StepSize1 is StepSize0 * 2.0 ** Direction,
		trial_log_ratio(Target, Metric, StepSize1, State, LogDensity, Momentum, Gradient, LogRatio),
		(	Direction * LogRatio > -Direction * 0.6931471805599453,
			Remaining > 1 ->
			NextRemaining is Remaining - 1,
			Count1 is Count0 + 1,
			search_step_size(NextRemaining, Direction, Target, Metric, StepSize1, State, LogDensity, Momentum, Gradient, StepSize, Count1, Count)
		;	StepSize = StepSize1,
			Count = Count0
		).

	% a failed trial step is a rejection (a very negative log ratio)
	trial_log_ratio(Target, Metric, StepSize, State, LogDensity, Momentum, Gradient, LogRatio) :-
		(	hamiltonian_proposal(Target, Metric, StepSize, 1, State, LogDensity, Momentum, Gradient, _, _, _, LogRatio0) ->
			LogRatio = LogRatio0
		;	LogRatio = -1.0e300
		).

	adaptation_schedule(NumWarmup, InitialBuffer0, TerminalBuffer0, BaseWindow0, schedule(BaseWindow, NextWindow, InitialBuffer, TerminalBuffer)) :-
		NumWarmup >= 20,
		(	InitialBuffer0 + BaseWindow0 + TerminalBuffer0 > NumWarmup ->
			InitialBuffer is truncate(0.15 * NumWarmup),
			TerminalBuffer is truncate(0.1 * NumWarmup),
			BaseWindow is NumWarmup - (InitialBuffer + TerminalBuffer)
		;	InitialBuffer = InitialBuffer0,
			TerminalBuffer = TerminalBuffer0,
			BaseWindow = BaseWindow0
		),
		NextWindow is InitialBuffer + BaseWindow - 1.

	schedule_in_window(schedule(_, _, InitialBuffer, TerminalBuffer), Counter, NumWarmup) :-
		Counter >= InitialBuffer,
		Counter < NumWarmup - TerminalBuffer.

	schedule_window_end(schedule(_, NextWindow, _, _), Counter) :-
		Counter =:= NextWindow.

	schedule_advance(schedule(WindowSize0, NextWindow0, InitialBuffer, TerminalBuffer), NumWarmup, Counter, schedule(WindowSize, NextWindow, InitialBuffer, TerminalBuffer)) :-
		LastWindowEnd is NumWarmup - TerminalBuffer - 1,
		(	NextWindow0 =:= LastWindowEnd ->
			WindowSize = WindowSize0,
			NextWindow = NextWindow0
		;	WindowSize is 2 * WindowSize0,
			Candidate is Counter + WindowSize,
			(	Candidate =:= LastWindowEnd ->
				NextWindow = Candidate
			;	% the window after the next one must also fit before the terminal buffer
				Candidate + 2 * WindowSize >= LastWindowEnd + 1 ->
				NextWindow = LastWindowEnd
			;	NextWindow = Candidate
			)
		).

	dual_averaging_start(StepSize, dual(Mu, 0.0, 0.0, 0)) :-
		Mu is log(10.0 * StepSize).

	dual_averaging_update(dual(Mu, AverageX0, AverageS0, Count0), TargetAcceptance, Gamma, T0, Kappa, AcceptStat0, StepSize, dual(Mu, AverageX, AverageS, Count)) :-
		Count is Count0 + 1,
		AcceptStat is min(1.0, AcceptStat0),
		Eta is 1.0 / (Count + T0),
		AverageS is (1.0 - Eta) * AverageS0 + Eta * (TargetAcceptance - AcceptStat),
		X is Mu - AverageS * sqrt(Count) / Gamma,
		XEta is Count ** (-float(Kappa)),
		AverageX is (1.0 - XEta) * AverageX0 + XEta * X,
		StepSize is exp(max(-50.0, min(50.0, X))).

	dual_averaging_step_size(dual(_, AverageX, _, _), StepSize) :-
		StepSize is exp(max(-50.0, min(50.0, AverageX))).

	window_metric(Kind, Draws, Metric0, Metric) :-
		Draws = [Draw| _],
		length(Draws, Count),
		length(Draw, Dimension),
		Scale is Count / (Count + 5.0),
		Shift is 1.0e-3 * (5.0 / (Count + 5.0)),
		columns(1, Dimension, Draws, Columns),
		window_metric(Kind, Columns, Dimension, Scale, Shift, Metric0, Metric).

	window_metric(diagonal, Columns, _, Scale, Shift, _, diagonal(Variances)) :-
		regularized_variances(Columns, Scale, Shift, Variances).
	window_metric(dense, Columns, Dimension, Scale, Shift, Metric0, Metric) :-
		covariance_rows(Columns, Columns, Scale, Rows),
		shift_matrix_diagonal(Rows, Shift, Covariance),
		catch(
			build_metric(dense, Dimension, Covariance, Metric),
			error(domain_error(positive_definite_matrix, _), _),
			Metric = Metric0
		).

	columns(Index, Dimension, Draws, Columns) :-
		(	Index > Dimension ->
			Columns = []
		;	matrix_column(Draws, Index, Column),
			Columns = [Column| Rest],
			NextIndex is Index + 1,
			columns(NextIndex, Dimension, Draws, Rest)
		).

	regularized_variances([], _, _, []).
	regularized_variances([Column| Columns], Scale, Shift, [Variance| Variances]) :-
		sample::variance(Column, Estimate),
		Variance is Scale * Estimate + Shift,
		regularized_variances(Columns, Scale, Shift, Variances).

	covariance_rows([], _, _, []).
	covariance_rows([Column| Columns], AllColumns, Scale, [Row| Rows]) :-
		covariance_row(AllColumns, Column, Scale, Row),
		covariance_rows(Columns, AllColumns, Scale, Rows).

	covariance_row([], _, _, []).
	covariance_row([OtherColumn| OtherColumns], Column, Scale, [Value| Values]) :-
		sample::covariance(Column, OtherColumn, Covariance),
		Value is Scale * Covariance,
		covariance_row(OtherColumns, Column, Scale, Values).

	adaptation_start(Kind, NumWarmup, Parameters, StepSize, adapt(Kind, NumWarmup, Parameters, 0, Schedule, Dual, [], 0)) :-
		Parameters = parameters(_, _, _, _, InitialBuffer, TerminalBuffer, BaseWindow),
		adaptation_schedule(NumWarmup, InitialBuffer, TerminalBuffer, BaseWindow, Schedule),
		dual_averaging_start(StepSize, Dual).

	adaptation_step(Target, Random, adapt(Kind, NumWarmup, Parameters, Counter, Schedule0, Dual0, Draws0, Updates0), AcceptStat, State, LogDensity, Gradient, Metric0, StepSize, Metric, Adaptation, Evaluations) :-
		Parameters = parameters(TargetAcceptance, Gamma, T0, Kappa, _, _, _),
		dual_averaging_update(Dual0, TargetAcceptance, Gamma, T0, Kappa, AcceptStat, StepSize1, Dual1),
		(	Kind \== identity,
			schedule_in_window(Schedule0, Counter, NumWarmup) ->
			Draws1 = [State| Draws0]
		;	Draws1 = Draws0
		),
		(	Kind \== identity,
			schedule_window_end(Schedule0, Counter) ->
			schedule_advance(Schedule0, NumWarmup, Counter, Schedule),
			window_metric(Kind, Draws1, Metric0, Metric),
			Updates is Updates0 + 1,
			find_step_size(Target, Random, Metric, State, LogDensity, Gradient, StepSize1, StepSize2, Evaluations),
			dual_averaging_start(StepSize2, Dual),
			Draws = [],
			StepSize3 = StepSize2
		;	Schedule = Schedule0,
			Metric = Metric0,
			Updates = Updates0,
			Dual = Dual1,
			Draws = Draws1,
			StepSize3 = StepSize1,
			Evaluations = 0
		),
		NextCounter is Counter + 1,
		(	NextCounter =:= NumWarmup ->
			dual_averaging_step_size(Dual, StepSize),
			Adaptation = finished(Updates)
		;	StepSize = StepSize3,
			Adaptation = adapt(Kind, NumWarmup, Parameters, NextCounter, Schedule, Dual, Draws, Updates)
		).

:- end_category.
