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


:- category(sampler_common,
	implements(sampler_protocol),
	extends(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Shared predicates for Markov chain Monte Carlo samplers: option handling, target log-density evaluation and initial state checking, step size handling, the log-space Metropolis accept step, the burn-in and thinning driver loop, chain construction and validation, streaming chains, summaries, and export. Samplers import this category and define a transition kernel using the protected kernel predicates.',
		see_also is [sampler_protocol, chain_diagnostics]
	]).

	:- protected(kernel_start/3).
	:- mode(kernel_start(+list(number), -compound, +list(compound)), one_or_error).
	:- info(kernel_start/3, [
		comment is 'Creates the initial kernel for an initial state. Throws an error if the initial state is not valid for the target.',
		argnames is ['State', 'Kernel', 'Options'],
		exceptions is [
			'``State`` is outside the support of the target' - domain_error(target_support, 'State'),
			'The sampler target or options are not valid for the sampler' - domain_error('Domain', 'Culprit')
		]
	]).

	:- protected(kernel_step/5).
	:- mode(kernel_step(+positive_integer, +atom, +compound, -compound, +list(compound)), one).
	:- info(kernel_step/5, [
		comment is 'Advances a kernel by one iteration. The iteration is a 1-based counter and the phase is either ``burn_in`` or ``sampling``.',
		argnames is ['Iteration', 'Phase', 'Kernel0', 'Kernel', 'Options']
	]).

	:- protected(kernel_state/2).
	:- mode(kernel_state(+compound, -list(number)), one).
	:- info(kernel_state/2, [
		comment is 'Returns the current state of a kernel.',
		argnames is ['Kernel', 'State']
	]).

	:- protected(kernel_counts/3).
	:- mode(kernel_counts(+compound, -non_negative_integer, -non_negative_integer), one).
	:- info(kernel_counts/3, [
		comment is 'Returns the number of accepted and attempted proposals so far.',
		argnames is ['Kernel', 'Accepted', 'Proposals']
	]).

	:- protected(kernel_diagnostics/2).
	:- mode(kernel_diagnostics(+compound, -list(compound)), one).
	:- info(kernel_diagnostics/2, [
		comment is 'Returns the sampler-specific diagnostics of a kernel. Must include a ``sampler(Name)`` term.',
		argnames is ['Kernel', 'Diagnostics']
	]).

	:- protected(random_generator/1).
	:- mode(random_generator(-object_identifier), one).
	:- info(random_generator/1, [
		comment is 'Returns the random number generator object used by the sampler.',
		argnames is ['Random']
	]).

	:- protected(sampler_default_option/1).
	:- mode(sampler_default_option(?compound), zero_or_more).
	:- info(sampler_default_option/1, [
		comment is 'Enumerates the default values of the sampler-specific options.',
		argnames is ['Option']
	]).

	:- protected(sampler_valid_option/1).
	:- mode(sampler_valid_option(@compound), zero_or_one).
	:- info(sampler_valid_option/1, [
		comment is 'True when the argument is a valid sampler-specific option.',
		argnames is ['Option']
	]).

	:- protected(target_log_density/3).
	:- mode(target_log_density(+object_identifier, +list(number), -float), zero_or_one).
	:- info(target_log_density/3, [
		comment is 'Evaluates the log-density of a target at a state. Fails when the target fails or returns the atom ``negative_infinity`` (state outside the support) or when the log-density is not finite.',
		argnames is ['Target', 'State', 'LogDensity']
	]).

	:- protected(finite_number/1).
	:- mode(finite_number(@term), zero_or_one).
	:- info(finite_number/1, [
		comment is 'True when the argument is a finite number, i.e. a number that is neither infinite nor not-a-number.',
		argnames is ['Number']
	]).

	:- protected(check_initial_state/3).
	:- mode(check_initial_state(+object_identifier, +list(number), -float), one_or_error).
	:- info(check_initial_state/3, [
		comment is 'Evaluates the log-density of a target at an initial state. Throws a ``domain_error(target_support, State)`` error when the state is outside the support of the target.',
		argnames is ['Target', 'State', 'LogDensity'],
		exceptions is [
			'``State`` is outside the support of the target' - domain_error(target_support, 'State')
		]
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

	:- protected(metropolis_accept/2).
	:- mode(metropolis_accept(+object_identifier, +number), zero_or_one).
	:- info(metropolis_accept/2, [
		comment is 'Accept step of Metropolis-type samplers. Succeeds when a proposal with the given log acceptance ratio is accepted, i.e. with probability ``min(1, exp(LogAlpha))``. Always succeeds for non-negative ratios and always fails for ratios below -700.',
		argnames is ['Random', 'LogAlpha']
	]).

	:- protected(acceptance_probability/2).
	:- mode(acceptance_probability(+number, -float), one).
	:- info(acceptance_probability/2, [
		comment is 'Converts a log acceptance ratio into the acceptance probability ``min(1, exp(LogAlpha))``. Ratios below -700 are clamped, i.e. the probability is never smaller than ``exp(-700)``.',
		argnames is ['LogAlpha', 'Probability']
	]).

	:- uses(format, [
		format/2, format/3
	]).

	:- uses(list, [
		length/2, member/2, memberchk/2, reverse/2
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	sample(InitialState, Chain) :-
		sample(InitialState, Chain, []).

	sample(InitialState, Chain, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		check_state(InitialState),
		seed_generator(Options),
		run_chain(InitialState, Chain, Options).

	sample_chains(InitialStates, Chains, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		context(Context),
		check(list(list(number)), InitialStates, Context),
		check_states(InitialStates),
		seed_generator(Options),
		run_chains(InitialStates, Chains, Options).

	run_chains([], [], _).
	run_chains([InitialState| InitialStates], [Chain| Chains], Options) :-
		run_chain(InitialState, Chain, Options),
		run_chains(InitialStates, Chains, Options).

	check_states([]).
	check_states([State| States]) :-
		check_state(State),
		check_states(States).

	check_state(State) :-
		context(Context),
		check(list(number), State, Context),
		(	State == [] ->
			domain_error(non_empty_list, State)
		;	true
		).

	seed_generator(Options) :-
		(	^^option(seed(Seed), Options) ->
			::random_generator(Random),
			Random::randomize(Seed)
		;	true
		).

	run_chain(InitialState, chain(Samples, Options, Diagnostics), Options) :-
		^^option(samples(Count), Options),
		^^option(burn_in(BurnIn), Options),
		^^option(thinning(Thinning), Options),
		::kernel_start(InitialState, Kernel0, Options),
		iterate(BurnIn, burn_in, 0, Kernel0, Iteration1, Kernel1, Options),
		::kernel_counts(Kernel1, Accepted0, Proposals0),
		collect(Count, Thinning, Iteration1, Kernel1, Kernel, [], ReversedSamples, Options),
		reverse(ReversedSamples, Samples),
		::kernel_counts(Kernel, Accepted, Proposals),
		::kernel_state(Kernel, FinalState),
		::kernel_diagnostics(Kernel, KernelDiagnostics),
		acceptance_rate(Accepted0, Proposals0, Accepted, Proposals, Rate),
		length(InitialState, Dimension),
		Diagnostics = [
			dimension(Dimension),
			samples(Count),
			burn_in(BurnIn),
			thinning(Thinning),
			acceptance_rate(Rate),
			final_state(FinalState)
			| KernelDiagnostics
		].

	acceptance_rate(Accepted0, Proposals0, Accepted, Proposals, Rate) :-
		Attempted is Proposals - Proposals0,
		(	Attempted > 0 ->
			Rate is float(Accepted - Accepted0) / Attempted
		;	Rate = 0.0
		).

	iterate(0, _, Iteration, Kernel, Iteration, Kernel, _) :-
		!.
	iterate(Count, Phase, Iteration0, Kernel0, Iteration, Kernel, Options) :-
		Iteration1 is Iteration0 + 1,
		::kernel_step(Iteration1, Phase, Kernel0, Kernel1, Options),
		Remaining is Count - 1,
		iterate(Remaining, Phase, Iteration1, Kernel1, Iteration, Kernel, Options).

	collect(0, _, _, Kernel, Kernel, Samples, Samples, _) :-
		!.
	collect(Count, Thinning, Iteration0, Kernel0, Kernel, Samples0, Samples, Options) :-
		iterate(Thinning, sampling, Iteration0, Kernel0, Iteration, Kernel1, Options),
		::kernel_state(Kernel1, State),
		Remaining is Count - 1,
		collect(Remaining, Thinning, Iteration, Kernel1, Kernel, [State| Samples0], Samples, Options).

	start(InitialState, stream(Options, Iteration, Kernel, Accepted, Proposals), UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		check_state(InitialState),
		seed_generator(Options),
		^^option(burn_in(BurnIn), Options),
		::kernel_start(InitialState, Kernel0, Options),
		iterate(BurnIn, burn_in, 0, Kernel0, Iteration, Kernel, Options),
		::kernel_counts(Kernel, Accepted, Proposals).

	next_sample(stream(Options, Iteration0, Kernel0, Accepted, Proposals), stream(Options, Iteration, Kernel, Accepted, Proposals), Sample) :-
		^^option(thinning(Thinning), Options),
		iterate(Thinning, sampling, Iteration0, Kernel0, Iteration, Kernel, Options),
		::kernel_state(Kernel, Sample).

	stream_diagnostics(stream(Options, Iteration, Kernel, Accepted0, Proposals0), Diagnostics) :-
		::kernel_counts(Kernel, Accepted, Proposals),
		::kernel_state(Kernel, State),
		::kernel_diagnostics(Kernel, KernelDiagnostics),
		acceptance_rate(Accepted0, Proposals0, Accepted, Proposals, Rate),
		^^option(burn_in(BurnIn), Options),
		SamplingIterations is Iteration - BurnIn,
		Diagnostics = [
			iterations(Iteration),
			sampling_iterations(SamplingIterations),
			acceptance_rate(Rate),
			final_state(State)
			| KernelDiagnostics
		].

	samples(chain(Samples, _, _), Samples).

	diagnostics(chain(_, _, Diagnostics), Diagnostics).

	diagnostic(chain(_, _, Diagnostics), Diagnostic) :-
		member(Diagnostic, Diagnostics).

	acceptance_rate(chain(_, _, Diagnostics), Rate) :-
		memberchk(acceptance_rate(Rate), Diagnostics).

	chain_options(chain(_, Options, _), Options).

	check_chain(Chain) :-
		(	var(Chain) ->
			instantiation_error
		;	valid_chain_term(Chain) ->
			true
		;	domain_error(chain, Chain)
		).

	valid_chain(Chain) :-
		nonvar(Chain),
		valid_chain_term(Chain).

	valid_chain_term(chain(Samples, Options, Diagnostics)) :-
		valid(list(list(number)), Samples),
		Samples = [State| _],
		length(State, Dimension),
		Dimension > 0,
		valid_samples_dimension(Samples, Dimension),
		valid(list(compound), Options),
		catch(::check_options(Options), _, fail),
		valid(list(compound), Diagnostics),
		memberchk(sampler(_), Diagnostics),
		memberchk(dimension(Dimension), Diagnostics),
		memberchk(acceptance_rate(Rate), Diagnostics),
		float(Rate).

	valid_samples_dimension([], _).
	valid_samples_dimension([State| States], Dimension) :-
		length(State, Dimension),
		valid_samples_dimension(States, Dimension).

	summary(chain(Samples, _, _), Summary) :-
		chain_diagnostics::summary(Samples, Summary).

	export_to_clauses(Chain, Functor, [Clause]) :-
		Chain =.. [_| Arguments],
		Clause =.. [Functor| Arguments].

	export_to_file(Chain, Functor, File) :-
		export_to_clauses(Chain, Functor, [Clause]),
		open(File, write, Stream),
		format(Stream, '% Markov chain Monte Carlo chain exported by ~q~n', [Functor]),
		write_canonical(Stream, Clause),
		write(Stream, '.'),
		nl(Stream),
		close(Stream).

	print_chain(Chain) :-
		check_chain(Chain),
		Chain = chain(_, Options, Diagnostics),
		format('Markov chain Monte Carlo chain~n', []),
		format('==============================~n~n', []),
		format('Options: ~w~n~n', [Options]),
		format('Diagnostics: ~w~n~n', [Diagnostics]),
		format('Posterior summary (coordinate, mean, standard deviation, ESS, MCSE):~n', []),
		summary(Chain, Summary),
		print_summary(Summary).

	print_summary([]).
	print_summary([summary(Index, Mean, StandardDeviation, ESS, MCSE)| Summary]) :-
		format('~w: ~6f ~6f ~1f ~6f~n', [Index, Mean, StandardDeviation, ESS, MCSE]),
		print_summary(Summary).

	target_log_density(Target, State, LogDensity) :-
		Target::log_density(State, LogDensity0),
		number(LogDensity0),
		LogDensity is float(LogDensity0),
		finite_number(LogDensity).

	% a number minus itself is zero only for finite numbers (infinities and NaN
	% give NaN), which avoids relying on a backend-specific largest float value
	finite_number(Number) :-
		number(Number),
		Number - Number =:= 0.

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

	metropolis_accept(Random, LogAlpha) :-
		(	LogAlpha >= 0.0 ->
			true
		;	LogAlpha > -700.0,
			Probability is exp(LogAlpha),
			Random::maybe(Probability)
		).

	acceptance_probability(LogAlpha, Probability) :-
		Probability is exp(min(0.0, max(LogAlpha, -700.0))).

	default_option(samples(1000)).
	default_option(burn_in(500)).
	default_option(thinning(1)).
	default_option(Option) :-
		::sampler_default_option(Option).

	valid_option(samples(Count)) :-
		integer(Count),
		Count >= 1.
	valid_option(burn_in(Count)) :-
		integer(Count),
		Count >= 0.
	valid_option(thinning(Count)) :-
		integer(Count),
		Count >= 1.
	valid_option(seed(Seed)) :-
		integer(Seed),
		Seed >= 1.
	valid_option(Option) :-
		::sampler_valid_option(Option).

:- end_category.
