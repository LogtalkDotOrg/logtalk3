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


:- object(gibbs_sampler(_Target_, _Random_),
	imports(metropolis_hastings_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Gibbs sampler with coordinate-wise and blocked updates. Parameterized by a target object implementing the ``conditional_target_protocol`` protocol and by a random number generator object (e.g. ``fast_random(xoshiro128pp)``) implementing the ``sampling_protocol`` protocol and the ``randomize/1`` predicate. One iteration of the chain is a sweep updating all blocks.',
		parameters is [
			'Target' - 'Target object implementing the ``conditional_target_protocol`` protocol (and the ``target_protocol`` protocol for Metropolis-within-Gibbs updates).',
			'Random' - 'Random number generator object implementing the ``sampling_protocol`` protocol and providing the ``randomize/1`` predicate.'
		],
		remarks is [
			'Blocks' - 'A block is a list of 1-based state coordinate indexes updated together (blocked Gibbs). The blocks are set using the ``blocks(Blocks)`` option, otherwise the target ``blocks/1`` predicate, otherwise each coordinate is its own block. Coordinates not in any block are never updated. Blocks are not automatically chosen.',
			'Exact conditionals' - 'With the default ``conditionals(exact)`` option, each block is updated by sampling from its full conditional distribution using the target ``sample_conditional/4`` predicate (every update is accepted). Discrete conditionals can be implemented using the ``categorical/2`` predicate of the random number generator.',
			'Metropolis-within-Gibbs' - 'With the ``conditionals(metropolis)`` option, each block is updated using a random walk Metropolis step with the ``step_size(StepSize)`` scale (default: ``1.0``) targeting the full conditional distribution, which only requires the target ``log_density/2`` predicate. The acceptance rate is then the fraction of accepted block updates.',
			'Scan order' - 'The ``scan(Scan)`` option selects the order in which the blocks are updated in each sweep: ``systematic`` (default; always in the same order) or ``random`` (a new random permutation of the blocks in every sweep).',
			'Reproducibility' - 'Use the ``seed(Seed)`` option to get reproducible chains.'
		],
		see_also is [sampler_protocol, conditional_target_protocol, target_protocol, metropolis_hastings_sampler(_, _), chain_diagnostics]
	]).

	:- uses(list, [
		length/2, nth1/3, nth1/4
	]).

	kernel_start(Options, State, kernel(State, LogDensity, 0, 0, config(Scan, Conditionals, Blocks, Scales))) :-
		length(State, Dimension),
		^^option(conditionals(Conditionals), Options),
		(	Conditionals == exact,
			\+ conforms_to_protocol(_Target_, conditional_target_protocol) ->
			domain_error(conditional_target, _Target_)
		;	true
		),
		initial_blocks(Options, Dimension, Blocks),
		^^option(scan(Scan), Options),
		(	Conditionals == metropolis ->
			^^check_initial_state(_Target_, State, LogDensity),
			^^option(step_size(StepSize), Options),
			^^step_scales(StepSize, Dimension, Scales)
		;	LogDensity = none,
			Scales = []
		).

	initial_blocks(Options, Dimension, Blocks) :-
		(	^^option(blocks(Blocks0), Options) ->
			true
		;	conforms_to_protocol(_Target_, conditional_target_protocol),
			_Target_::blocks(Blocks0) ->
			true
		;	singleton_blocks(1, Dimension, Blocks0)
		),
		(	valid_blocks(Blocks0, Dimension) ->
			Blocks = Blocks0
		;	domain_error(blocks, Blocks0)
		).

	singleton_blocks(Index, Dimension, Blocks) :-
		(	Index > Dimension ->
			Blocks = []
		;	Blocks = [[Index]| Rest],
			NextIndex is Index + 1,
			singleton_blocks(NextIndex, Dimension, Rest)
		).

	valid_blocks(Blocks, Dimension) :-
		nonvar(Blocks),
		Blocks = [_| _],
		valid_blocks_(Blocks, Dimension).

	valid_blocks_([], _).
	valid_blocks_([Block| Blocks], Dimension) :-
		nonvar(Block),
		Block = [_| _],
		valid_indexes(Block, Dimension),
		valid_blocks_(Blocks, Dimension).

	% the dimension is "none" when checking only the structure of the blocks
	valid_indexes([], _).
	valid_indexes([Index| Indexes], Dimension) :-
		integer(Index),
		Index >= 1,
		(	Dimension == none ->
			true
		;	Index =< Dimension
		),
		valid_indexes(Indexes, Dimension).

	kernel_step(_Options, _Iteration, _Phase, kernel(State0, LogDensity0, Accepted0, Proposals0, Config), kernel(State, LogDensity, Accepted, Proposals, Config)) :-
		Config = config(Scan, Conditionals, Blocks, Scales),
		(	Scan == random ->
			_Random_::permutation(Blocks, Order)
		;	Order = Blocks
		),
		update_blocks(Order, Conditionals, Scales, State0, LogDensity0, Accepted0, Proposals0, State, LogDensity, Accepted, Proposals).

	update_blocks([], _, _, State, LogDensity, Accepted, Proposals, State, LogDensity, Accepted, Proposals).
	update_blocks([Block| Blocks], Conditionals, Scales, State0, LogDensity0, Accepted0, Proposals0, State, LogDensity, Accepted, Proposals) :-
		Proposals1 is Proposals0 + 1,
		update_block(Conditionals, Block, Scales, State0, LogDensity0, State1, LogDensity1, Increment),
		Accepted1 is Accepted0 + Increment,
		update_blocks(Blocks, Conditionals, Scales, State1, LogDensity1, Accepted1, Proposals1, State, LogDensity, Accepted, Proposals).

	update_block(exact, Block, _, State0, LogDensity, State, LogDensity, 1) :-
		(	_Target_::sample_conditional(Block, State0, _Random_, Values) ->
			replace_values(Block, Values, State0, State)
		;	domain_error(conditional_sample, Block)
		).
	update_block(metropolis, Block, Scales, State0, LogDensity0, State, LogDensity, Increment) :-
		block_values(Block, State0, Values0),
		block_values(Block, Scales, BlockScales),
		^^random_walk_propose(_Random_, normal, BlockScales, Values0, Values),
		replace_values(Block, Values, State0, Proposed),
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

	block_values([], _, []).
	block_values([Index| Indexes], List, [Value| Values]) :-
		nth1(Index, List, Value),
		block_values(Indexes, List, Values).

	replace_values([], [], State, State).
	replace_values([Index| Indexes], [Value| Values], State0, State) :-
		nth1(Index, State0, _, Rest),
		nth1(Index, State1, Value, Rest),
		replace_values(Indexes, Values, State1, State).

	kernel_state(kernel(State, _, _, _, _), State).

	kernel_counts(kernel(_, _, Accepted, Proposals, _), Accepted, Proposals).

	kernel_diagnostics(kernel(_, LogDensity, _, _, config(Scan, Conditionals, Blocks, Scales)), [sampler(gibbs_sampler), scan(Scan), conditionals(Conditionals), blocks(Blocks)| Extra]) :-
		(	Conditionals == metropolis ->
			Extra = [step_size(Scales), final_log_density(LogDensity)]
		;	Extra = []
		).

	random_generator(_Random_).

	sampler_default_option(scan(systematic)).
	sampler_default_option(conditionals(exact)).
	sampler_default_option(step_size(1.0)).

	sampler_valid_option(scan(Scan)) :-
		(	Scan == systematic
		;	Scan == random
		),
		!.
	sampler_valid_option(conditionals(Conditionals)) :-
		(	Conditionals == exact
		;	Conditionals == metropolis
		),
		!.
	sampler_valid_option(step_size(StepSize)) :-
		^^valid_step_size(StepSize).
	sampler_valid_option(blocks(Blocks)) :-
		valid_blocks(Blocks, none).

:- end_object.


:- object(gibbs_sampler(_Target_),
	extends(gibbs_sampler(_Target_, fast_random(xoshiro128pp)))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Gibbs sampler using the Xoshiro128++ random number generator via ``fast_random(xoshiro128pp)``.',
		parameters is [
			'Target' - 'Target object implementing the ``conditional_target_protocol`` protocol.'
		],
		see_also is [gibbs_sampler(_, _), conditional_target_protocol]
	]).

:- end_object.
