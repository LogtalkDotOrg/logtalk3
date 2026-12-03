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


% deterministic kernel: adds the value of the "step" option to the first
% coordinate at each iteration and "accepts" the even iterations

:- object(counting_sampler,
	imports(sampler_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Deterministic test sampler used to test the shared sampler predicates.'
	]).

	kernel_start(State, kernel(State, 0, 0), _Options).

	kernel_step(Iteration, _Phase, kernel([Value| Values], Accepted0, Proposals0), kernel([NewValue| Values], Accepted, Proposals), Options) :-
		^^option(step(Step), Options),
		NewValue is Value + Step,
		Proposals is Proposals0 + 1,
		(	Iteration mod 2 =:= 0 ->
			Accepted is Accepted0 + 1
		;	Accepted = Accepted0
		).

	kernel_state(kernel(State, _, _), State).

	kernel_counts(kernel(_, Accepted, Proposals), Accepted, Proposals).

	kernel_diagnostics(kernel(_, _, _), [sampler(counting_sampler)]).

	random_generator(fast_random(xoshiro128pp)).

	sampler_default_option(step(1.0)).

	sampler_valid_option(step(Step)) :-
		number(Step).

:- end_object.


% random kernel: adds a uniform random value to the first coordinate

:- object(noise_sampler,
	imports(sampler_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Random test sampler used to test seeding and multiple chains.'
	]).

	kernel_start(State, kernel(State, 0, 0), _Options).

	kernel_step(_Iteration, _Phase, kernel([Value| Values], Accepted0, Proposals0), kernel([NewValue| Values], Accepted, Proposals), _Options) :-
		fast_random(xoshiro128pp)::random(Noise),
		NewValue is Value + Noise,
		Accepted is Accepted0 + 1,
		Proposals is Proposals0 + 1.

	kernel_state(kernel(State, _, _), State).

	kernel_counts(kernel(_, Accepted, Proposals), Accepted, Proposals).

	kernel_diagnostics(kernel(_, _, _), [sampler(noise_sampler)]).

	random_generator(fast_random(xoshiro128pp)).

:- end_object.


% exposes the protected helpers provided by the sampler_common category

:- object(helper_sampler,
	imports(sampler_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Test sampler exposing the protected helper predicates of the "sampler_common" category.'
	]).

	:- public(density/3).
	density(Target, State, LogDensity) :-
		^^target_log_density(Target, State, LogDensity).

	:- public(initial/3).
	initial(Target, State, LogDensity) :-
		^^check_initial_state(Target, State, LogDensity).

	:- public(scales/3).
	scales(StepSize, Dimension, Scales) :-
		^^step_scales(StepSize, Dimension, Scales).

	:- public(valid_size/1).
	valid_size(StepSize) :-
		^^valid_step_size(StepSize).

	:- public(accept/2).
	accept(Random, LogAlpha) :-
		^^metropolis_accept(Random, LogAlpha).

	:- public(finite/1).
	finite(Number) :-
		^^finite_number(Number).

	:- public(probability/2).
	probability(LogAlpha, Probability) :-
		^^acceptance_probability(LogAlpha, Probability).

:- end_object.
