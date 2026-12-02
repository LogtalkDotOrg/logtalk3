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


:- object(slice_sampler(_Target_, _Random_),
	imports(sampler_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Slice sampler (Neal, 2003) with coordinate-wise stepping-out and shrinkage updates or multivariate hyperrectangle updates. Parameterized by a target object implementing the ``target_protocol`` protocol and by a random number generator object (e.g. ``fast_random(xoshiro128pp)``) implementing the ``sampling_protocol`` protocol and the ``randomize/1`` predicate. One iteration of the chain updates all the state coordinates.',
		parameters is [
			'Target' - 'Target object implementing the ``target_protocol`` protocol.',
			'Random' - 'Random number generator object implementing the ``sampling_protocol`` protocol and providing the ``randomize/1`` predicate.'
		],
		see_also is [
			sampler_protocol, target_protocol, gibbs_sampler(_, _), metropolis_hastings_sampler(_, _),
			chain_diagnostics
		]
	]).

	:- uses(list, [
		length/2, nth1/3, nth1/4
	]).

	% safeguard against targets whose slice cannot be sampled (e.g., due to
	% floating-point rounding); the current state is kept when it's reached
	shrinkage_limit(1000).

	kernel_start(Options, State, kernel(State, LogDensity, 0, stats(0, 0), config(Update, Scan, MaxSteps, Widths, Indexes))) :-
		length(State, Dimension),
		^^check_initial_state(_Target_, State, LogDensity),
		^^option(step_size(StepSize), Options),
		^^step_scales(StepSize, Dimension, Widths),
		^^option(update(Update), Options),
		^^option(scan(Scan), Options),
		^^option(max_steps(MaxSteps), Options),
		indexes(1, Dimension, Indexes).

	indexes(Index, Dimension, Indexes) :-
		(	Index > Dimension ->
			Indexes = []
		;	Indexes = [Index| Rest],
			NextIndex is Index + 1,
			indexes(NextIndex, Dimension, Rest)
		).

	kernel_step(_Options, _Iteration, _Phase, kernel(State0, LogDensity0, Updates0, Stats0, Config), kernel(State, LogDensity, Updates, Stats, Config)) :-
		Config = config(Update, Scan, MaxSteps, Widths, Indexes),
		(	Update == coordinatewise ->
			(	Scan == random ->
				_Random_::permutation(Indexes, Order)
			;	Order = Indexes
			),
			update_coordinates(Order, MaxSteps, Widths, State0, LogDensity0, State, LogDensity, Stats0, Stats),
			length(Indexes, Count),
			Updates is Updates0 + Count
		;	update_hyperrectangle(Widths, State0, LogDensity0, State, LogDensity, Stats0, Stats),
			Updates is Updates0 + 1
		).

	% coordinate-wise updates (Neal, 2003, figures 3 and 5)

	update_coordinates([], _, _, State, LogDensity, State, LogDensity, Stats, Stats).
	update_coordinates([Index| Indexes], MaxSteps, Widths, State0, LogDensity0, State, LogDensity, Stats0, Stats) :-
		nth1(Index, State0, Value0),
		nth1(Index, Widths, Width),
		new_slice_level(LogDensity0, LogY),
		_Random_::uniform(U),
		Left0 is Value0 - Width * U,
		Right0 is Left0 + Width,
		Steps is MaxSteps - 1,
		_Random_::between(0, Steps, LeftSteps),
		RightSteps is Steps - LeftSteps,
		Stats0 = stats(Evaluations0, Hits0),
		NegativeWidth is -Width,
		step_out(LeftSteps, Index, LogY, State0, NegativeWidth, Left0, Left, Evaluations0, Evaluations1),
		step_out(RightSteps, Index, LogY, State0, Width, Right0, Right, Evaluations1, Evaluations2),
		shrink_interval(1, Index, LogY, State0, Value0, LogDensity0, Left, Right, State1, LogDensity1, Evaluations2, Evaluations, Hits0, Hits),
		Stats1 = stats(Evaluations, Hits),
		update_coordinates(Indexes, MaxSteps, Widths, State1, LogDensity1, State, LogDensity, Stats1, Stats).

	new_slice_level(LogDensity, LogY) :-
		_Random_::standard_exponential(Exponential),
		LogY is LogDensity - Exponential.

	step_out(Steps, Index, LogY, State, Delta, Bound0, Bound, Evaluations0, Evaluations) :-
		(	Steps > 0 ->
			Evaluations1 is Evaluations0 + 1,
			(	coordinate_in_slice(Index, Bound0, LogY, State, _, _) ->
				Bound1 is Bound0 + Delta,
				RemainingSteps is Steps - 1,
				step_out(RemainingSteps, Index, LogY, State, Delta, Bound1, Bound, Evaluations1, Evaluations)
			;	Bound = Bound0,
				Evaluations = Evaluations1
			)
		;	Bound = Bound0,
			Evaluations = Evaluations0
		).

	shrink_interval(Count, Index, LogY, State0, Value0, LogDensity0, Left, Right, State, LogDensity, Evaluations0, Evaluations, Hits0, Hits) :-
		shrinkage_limit(Limit),
		(	Count > Limit ->
			State = State0,
			LogDensity = LogDensity0,
			Evaluations = Evaluations0,
			Hits is Hits0 + 1
		;	_Random_::uniform(U),
			Value is Left + U * (Right - Left),
			Evaluations1 is Evaluations0 + 1,
			(	coordinate_in_slice(Index, Value, LogY, State0, LogDensity1, State1) ->
				State = State1,
				LogDensity = LogDensity1,
				Evaluations = Evaluations1,
				Hits = Hits0
			;	Value < Value0 ->
				NextCount is Count + 1,
				shrink_interval(NextCount, Index, LogY, State0, Value0, LogDensity0, Value, Right, State, LogDensity, Evaluations1, Evaluations, Hits0, Hits)
			;	NextCount is Count + 1,
				shrink_interval(NextCount, Index, LogY, State0, Value0, LogDensity0, Left, Value, State, LogDensity, Evaluations1, Evaluations, Hits0, Hits)
			)
		).

	coordinate_in_slice(Index, Value, LogY, State0, LogDensity, State) :-
		replace_value(Index, Value, State0, State),
		^^target_log_density(_Target_, State, LogDensity),
		LogY =< LogDensity.

	replace_value(Index, Value, State0, State) :-
		nth1(Index, State0, _, Rest),
		nth1(Index, State, Value, Rest).

	% multivariate hyperrectangle updates (Neal, 2003, section 5.1)

	update_hyperrectangle(Widths, State0, LogDensity0, State, LogDensity, stats(Evaluations0, Hits0), stats(Evaluations, Hits)) :-
		new_slice_level(LogDensity0, LogY),
		random_box(Widths, State0, Lefts, Rights),
		shrink_box(1, LogY, State0, LogDensity0, Lefts, Rights, State, LogDensity, Evaluations0, Evaluations, Hits0, Hits).

	random_box([], [], [], []).
	random_box([Width| Widths], [Value| Values], [Left| Lefts], [Right| Rights]) :-
		_Random_::uniform(U),
		Left is Value - Width * U,
		Right is Left + Width,
		random_box(Widths, Values, Lefts, Rights).

	shrink_box(Count, LogY, State0, LogDensity0, Lefts, Rights, State, LogDensity, Evaluations0, Evaluations, Hits0, Hits) :-
		shrinkage_limit(Limit),
		(	Count > Limit ->
			State = State0,
			LogDensity = LogDensity0,
			Evaluations = Evaluations0,
			Hits is Hits0 + 1
		;	sample_box(Lefts, Rights, Proposed),
			Evaluations1 is Evaluations0 + 1,
			(	^^target_log_density(_Target_, Proposed, LogDensity1),
				LogY =< LogDensity1 ->
				State = Proposed,
				LogDensity = LogDensity1,
				Evaluations = Evaluations1,
				Hits = Hits0
			;	contract_box(Proposed, State0, Lefts, Rights, NewLefts, NewRights),
				NextCount is Count + 1,
				shrink_box(NextCount, LogY, State0, LogDensity0, NewLefts, NewRights, State, LogDensity, Evaluations1, Evaluations, Hits0, Hits)
			)
		).

	sample_box([], [], []).
	sample_box([Left| Lefts], [Right| Rights], [Value| Values]) :-
		_Random_::uniform(U),
		Value is Left + U * (Right - Left),
		sample_box(Lefts, Rights, Values).

	% shrink each side of the box towards the current state
	contract_box([], [], [], [], [], []).
	contract_box([Value| Values], [Value0| Values0], [Left| Lefts], [Right| Rights], [NewLeft| NewLefts], [NewRight| NewRights]) :-
		(	Value < Value0 ->
			NewLeft = Value,
			NewRight = Right
		;	NewLeft = Left,
			NewRight = Value
		),
		contract_box(Values, Values0, Lefts, Rights, NewLefts, NewRights).

	kernel_state(kernel(State, _, _, _, _), State).

	kernel_counts(kernel(_, _, Updates, _, _), Updates, Updates).

	kernel_diagnostics(kernel(_, LogDensity, Updates, stats(Evaluations, Hits), config(Update, Scan, MaxSteps, Widths, _)), Diagnostics) :-
		(	Updates =:= 0 ->
			Average = 0.0
		;	Average is Evaluations / Updates
		),
		(	Update == coordinatewise ->
			Diagnostics = [sampler(slice_sampler), update(Update), scan(Scan), max_steps(MaxSteps)| Extra]
		;	Diagnostics = [sampler(slice_sampler), update(Update)| Extra]
		),
		Extra = [step_size(Widths), density_evaluations(Evaluations), average_evaluations_per_update(Average), shrinkage_limit_reached(Hits), final_log_density(LogDensity)].

	random_generator(_Random_).

	sampler_default_option(update(coordinatewise)).
	sampler_default_option(scan(systematic)).
	sampler_default_option(max_steps(10)).
	sampler_default_option(step_size(1.0)).

	sampler_valid_option(update(Update)) :-
		(	Update == coordinatewise
		;	Update == hyperrectangle
		),
		!.
	sampler_valid_option(scan(Scan)) :-
		(	Scan == systematic
		;	Scan == random
		),
		!.
	sampler_valid_option(max_steps(MaxSteps)) :-
		integer(MaxSteps),
		MaxSteps >= 1.
	sampler_valid_option(step_size(StepSize)) :-
		^^valid_step_size(StepSize).

:- end_object.


:- object(slice_sampler(_Target_),
	extends(slice_sampler(_Target_, fast_random(xoshiro128pp)))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Slice sampler using the Xoshiro128++ random number generator via ``fast_random(xoshiro128pp)``.',
		parameters is [
			'Target' - 'Target object implementing the ``target_protocol`` protocol.'
		],
		see_also is [slice_sampler(_, _), target_protocol]
	]).

:- end_object.
