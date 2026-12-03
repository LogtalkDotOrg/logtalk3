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


% exposes the protected predicates provided by the
% hamiltonian_monte_carlo_common category

:- object(helper_hamiltonian_sampler,
	imports(hamiltonian_monte_carlo_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Test sampler exposing the protected predicates of the "hamiltonian_monte_carlo_common" category.'
	]).

	:- public(metric/4).
	metric(Kind, Dimension, InverseMass, Metric) :-
		^^build_metric(Kind, Dimension, InverseMass, Metric).

	:- public(inverse/2).
	inverse(Metric, InverseMass) :-
		^^inverse_mass(Metric, InverseMass).

	:- public(momentum/3).
	momentum(Random, Metric, Momentum) :-
		^^draw_momentum(Random, Metric, Momentum).

	:- public(kinetic/3).
	kinetic(Metric, Momentum, Energy) :-
		^^kinetic_energy(Metric, Momentum, Energy).

	:- public(gradient/3).
	gradient(Target, State, Gradient) :-
		^^target_gradient(Target, State, Gradient).

	:- public(integrate/10).
	integrate(Target, Metric, StepSize, Steps, State0, Momentum0, Gradient0, State, Momentum, Gradient) :-
		^^leapfrog(Target, Metric, StepSize, Steps, State0, Momentum0, Gradient0, State, Momentum, Gradient).

	:- public(proposal/12).
	proposal(Target, Metric, StepSize, Steps, State0, LogDensity0, Momentum0, Gradient0, State, LogDensity, Gradient, LogAlpha) :-
		^^hamiltonian_proposal(Target, Metric, StepSize, Steps, State0, LogDensity0, Momentum0, Gradient0, State, LogDensity, Gradient, LogAlpha).

	:- public(step_size/9).
	step_size(Target, Random, Metric, State, LogDensity, Gradient, InitialStepSize, StepSize, Evaluations) :-
		^^find_step_size(Target, Random, Metric, State, LogDensity, Gradient, InitialStepSize, StepSize, Evaluations).

	:- public(schedule/5).
	schedule(NumWarmup, InitialBuffer, TerminalBuffer, BaseWindow, Schedule) :-
		^^adaptation_schedule(NumWarmup, InitialBuffer, TerminalBuffer, BaseWindow, Schedule).

	:- public(in_window/3).
	in_window(Schedule, Counter, NumWarmup) :-
		^^schedule_in_window(Schedule, Counter, NumWarmup).

	:- public(window_end/2).
	window_end(Schedule, Counter) :-
		^^schedule_window_end(Schedule, Counter).

	:- public(advance/4).
	advance(Schedule0, NumWarmup, Counter, Schedule) :-
		^^schedule_advance(Schedule0, NumWarmup, Counter, Schedule).

	:- public(dual_start/2).
	dual_start(StepSize, Dual) :-
		^^dual_averaging_start(StepSize, Dual).

	:- public(dual_update/8).
	dual_update(Dual0, TargetAcceptance, Gamma, T0, Kappa, AcceptStat, StepSize, Dual) :-
		^^dual_averaging_update(Dual0, TargetAcceptance, Gamma, T0, Kappa, AcceptStat, StepSize, Dual).

	:- public(dual_final/2).
	dual_final(Dual, StepSize) :-
		^^dual_averaging_step_size(Dual, StepSize).

	:- public(window_metric/4).
	window_metric(Kind, Draws, Metric0, Metric) :-
		^^window_metric(Kind, Draws, Metric0, Metric).

:- end_object.


% target whose gradient is only valid for some states

:- object(broken_gradient_target,
	implements((target_protocol, differentiable_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Target with invalid gradients (not a number and wrong length) used to test the handling of gradient errors.'
	]).

	log_density(_, 0.0).

	log_density_gradient([0.0], [0.0]).
	log_density_gradient([1.0], [foo]).
	log_density_gradient([2.0], [1.0, 2.0]).

:- end_object.


% target that does not provide gradients

:- object(non_differentiable_target,
	implements(target_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Target that does not implement the "differentiable_target_protocol" protocol.'
	]).

	log_density([X], LogDensity) :-
		LogDensity is -0.5 * X * X.

:- end_object.
