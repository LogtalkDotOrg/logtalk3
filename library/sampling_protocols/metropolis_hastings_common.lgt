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


:- category(metropolis_hastings_common,
	extends(sampler_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Shared predicates for Metropolis-Hastings samplers: the log-space accept step, target log-density evaluation, step size handling, and random walk proposals. All random draws use a random number generator object passed as an argument.',
		see_also is [sampler_common, target_protocol, proposal_protocol]
	]).

	:- uses(list, [
		length/2
	]).

	:- protected(metropolis_accept/2).
	:- mode(metropolis_accept(+object_identifier, +number), zero_or_one).
	:- info(metropolis_accept/2, [
		comment is 'Accept step of the Metropolis-Hastings algorithm. Succeeds when a proposal with the given log acceptance ratio is accepted, i.e. with probability ``min(1, exp(LogAlpha))``. Always succeeds for non-negative ratios and always fails for ratios below -700.',
		argnames is ['Random', 'LogAlpha']
	]).

	:- protected(target_log_density/3).
	:- mode(target_log_density(+object_identifier, +list(number), -float), zero_or_one).
	:- info(target_log_density/3, [
		comment is 'Evaluates the log-density of a target at a state. Fails when the target fails or returns the atom ``negative_infinity`` (state outside the support) or when the log-density is not finite.',
		argnames is ['Target', 'State', 'LogDensity']
	]).

	:- protected(check_initial_state/3).
	:- mode(check_initial_state(+object_identifier, +list(number), -float), one_or_error).
	:- info(check_initial_state/3, [
		comment is 'Evaluates the log-density of a target at an initial state. Throws a ``domain_error(target_support, State)`` error when the state is outside the support of the target.',
		argnames is ['Target', 'State', 'LogDensity']
	]).

	:- protected(step_scales/3).
	:- mode(step_scales(+nonvar, +positive_integer, -list(positive_number)), one_or_error).
	:- info(step_scales/3, [
		comment is 'Expands a step size, either a positive number or a list of positive numbers (one per state coordinate), into a list of scales with the given dimension.',
		argnames is ['StepSize', 'Dimension', 'Scales'],
		exceptions is [
			'``StepSize`` is a list whose length is not the state dimension' - domain_error(step_size_dimension, 'Dimension')
		]
	]).

	:- protected(valid_step_size/1).
	:- mode(valid_step_size(@term), zero_or_one).
	:- info(valid_step_size/1, [
		comment is 'True when the argument is a positive number or a non-empty list of positive numbers.',
		argnames is ['StepSize']
	]).

	:- protected(random_walk_propose/5).
	:- mode(random_walk_propose(+object_identifier, +compound, +list(positive_number), +list(number), -list(float)), one).
	:- info(random_walk_propose/5, [
		comment is 'Draws a symmetric random walk proposal by adding independent noise scaled per coordinate. The distribution is one of ``normal``, ``uniform`` (uniform in ``[-Scale, Scale]``), or ``student_t(DegreesOfFreedom)``.',
		argnames is ['Random', 'Distribution', 'Scales', 'State', 'Proposed']
	]).

	:- protected(valid_proposal_distribution/1).
	:- mode(valid_proposal_distribution(@term), zero_or_one).
	:- info(valid_proposal_distribution/1, [
		comment is 'True when the argument is a valid random walk proposal distribution.',
		argnames is ['Distribution']
	]).

	metropolis_accept(Random, LogAlpha) :-
		(	LogAlpha >= 0.0 ->
			true
		;	LogAlpha > -700.0,
			Probability is exp(LogAlpha),
			Random::maybe(Probability)
		).

	target_log_density(Target, State, LogDensity) :-
		Target::log_density(State, LogDensity0),
		number(LogDensity0),
		LogDensity is float(LogDensity0),
		LogDensity =:= LogDensity,
		abs(LogDensity) =< 1.7976931348623157e308.

	check_initial_state(Target, State, LogDensity) :-
		(	target_log_density(Target, State, LogDensity) ->
			true
		;	domain_error(target_support, State)
		).

	step_scales(StepSize, Dimension, Scales) :-
		(	number(StepSize) ->
			Scale is float(StepSize),
			scales(Dimension, Scale, Scales)
		;	length(StepSize, Dimension) ->
			float_scales(StepSize, Scales)
		;	domain_error(step_size_dimension, Dimension)
		).

	scales(0, _, []) :-
		!.
	scales(Count, Scale, [Scale| Scales]) :-
		Remaining is Count - 1,
		scales(Remaining, Scale, Scales).

	float_scales([], []).
	float_scales([Scale0| Scales0], [Scale| Scales]) :-
		Scale is float(Scale0),
		float_scales(Scales0, Scales).

	valid_step_size(StepSize) :-
		(	number(StepSize) ->
			StepSize > 0
		;	StepSize = [_| _],
			valid_step_sizes(StepSize)
		).

	valid_step_sizes([]).
	valid_step_sizes([StepSize| StepSizes]) :-
		number(StepSize),
		StepSize > 0,
		valid_step_sizes(StepSizes).

	random_walk_propose(Random, Distribution, Scales, State, Proposed) :-
		random_walk(State, Scales, Distribution, Random, Proposed).

	random_walk([], [], _, _, []).
	random_walk([Value| Values], [Scale| Scales], Distribution, Random, [Proposed| Proposals]) :-
		noise(Distribution, Random, Noise),
		Proposed is Value + Scale * Noise,
		random_walk(Values, Scales, Distribution, Random, Proposals).

	noise(normal, Random, Noise) :-
		Random::standard_normal(Noise).
	noise(uniform, Random, Noise) :-
		Random::random(Uniform),
		Noise is 2.0 * Uniform - 1.0.
	noise(student_t(DegreesOfFreedom), Random, Noise) :-
		Random::standard_t(DegreesOfFreedom, Noise).

	valid_proposal_distribution(normal).
	valid_proposal_distribution(uniform).
	valid_proposal_distribution(student_t(DegreesOfFreedom)) :-
		integer(DegreesOfFreedom),
		DegreesOfFreedom >= 1.

:- end_category.
