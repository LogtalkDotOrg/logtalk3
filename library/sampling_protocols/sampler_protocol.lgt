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


:- protocol(sampler_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Protocol for Markov chain Monte Carlo samplers. A state is a non-empty list of numbers. A chain is a compound term holding the samples (a list of states in chronological order), the effective options, and a list of diagnostics.',
		see_also is [target_protocol, differentiable_target_protocol, conditional_target_protocol, proposal_protocol, chain_diagnostics_protocol]
	]).

	:- public(sample/3).
	:- mode(sample(+list(number), -compound, +list(compound)), one_or_error).
	:- info(sample/3, [
		comment is 'Runs a Markov chain from the given initial state using the specified options and returns the chain. The initial state must be inside the support of the target.',
		argnames is ['InitialState', 'Chain', 'Options'],
		exceptions is [
			'``InitialState`` is a variable' - instantiation_error,
			'``InitialState`` is neither a variable nor a list of numbers' - type_error(list(number), 'InitialState'),
			'``InitialState`` is an empty list' - domain_error(non_empty_list, 'InitialState'),
			'``InitialState`` is outside the support of the target' - domain_error(target_support, 'InitialState'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		],
		remarks is [
			'``samples(N)`` option' - 'Number of samples to collect after burn-in and thinning (default: ``1000``).',
			'``burn_in(N)`` option' - 'Number of initial iterations to discard (default: ``500``).',
			'``thinning(N)`` option' - 'Keep one sample every ``N`` iterations (default: ``1``).',
			'``seed(S)`` option' - 'Positive integer seed used to initialize the random number generator for reproducible chains (default: none). The random number generator object must implement the ``randomize/1`` predicate.'
		]
	]).

	:- public(sample/2).
	:- mode(sample(+list(number), -compound), one_or_error).
	:- info(sample/2, [
		comment is 'Runs a Markov chain from the given initial state using default options and returns the chain.',
		argnames is ['InitialState', 'Chain'],
		exceptions is [
			'``InitialState`` is a variable' - instantiation_error,
			'``InitialState`` is neither a variable nor a list of numbers' - type_error(list(number), 'InitialState'),
			'``InitialState`` is an empty list' - domain_error(non_empty_list, 'InitialState'),
			'``InitialState`` is outside the support of the target' - domain_error(target_support, 'InitialState')
		]
	]).

	:- public(sample_chains/3).
	:- mode(sample_chains(+list(list(number)), -list(compound), +list(compound)), one_or_error).
	:- info(sample_chains/3, [
		comment is 'Runs one chain for each initial state in a list (e.g. over-dispersed starting points) using the specified options. The random number generator is seeded at most once (before the first chain) so that chains starting from the same state still differ.',
		argnames is ['InitialStates', 'Chains', 'Options'],
		exceptions is [
			'``InitialStates`` is a variable' - instantiation_error,
			'``InitialStates`` is neither a variable nor a list of lists of numbers' - type_error(list(list(number)), 'InitialStates'),
			'An initial state is an empty list' - domain_error(non_empty_list, 'State'),
			'An initial state is outside the support of the target' - domain_error(target_support, 'State'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(start/3).
	:- mode(start(+list(number), -compound, +list(compound)), one_or_error).
	:- info(start/3, [
		comment is 'Starts an incremental (streaming) chain from the given initial state, running the burn-in iterations. Use ``next_sample/3`` to draw samples one at a time from long or unbounded chains without storing them. The ``samples(N)`` option is ignored.',
		argnames is ['InitialState', 'Stream', 'Options'],
		exceptions is [
			'``InitialState`` is a variable' - instantiation_error,
			'``InitialState`` is neither a variable nor a list of numbers' - type_error(list(number), 'InitialState'),
			'``InitialState`` is an empty list' - domain_error(non_empty_list, 'InitialState'),
			'``InitialState`` is outside the support of the target' - domain_error(target_support, 'InitialState'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(next_sample/3).
	:- mode(next_sample(+compound, -compound, -list(number)), one).
	:- info(next_sample/3, [
		comment is 'Advances a streaming chain by ``thinning`` iterations and returns the updated stream and the new sample.',
		argnames is ['Stream0', 'Stream', 'Sample']
	]).

	:- public(stream_diagnostics/2).
	:- mode(stream_diagnostics(+compound, -list(compound)), one).
	:- info(stream_diagnostics/2, [
		comment is 'Returns the diagnostics of a streaming chain accumulated so far (e.g. the acceptance rate since the burn-in ended).',
		argnames is ['Stream', 'Diagnostics']
	]).

	:- public(samples/2).
	:- mode(samples(+compound, -list(list(number))), one).
	:- info(samples/2, [
		comment is 'Returns the list of samples (states) of a chain in chronological order.',
		argnames is ['Chain', 'Samples']
	]).

	:- public(diagnostics/2).
	:- mode(diagnostics(+compound, -list(compound)), one).
	:- info(diagnostics/2, [
		comment is 'Returns the diagnostics and metadata of a chain in a representation-independent way. Common diagnostics are ``sampler(Name)``, ``dimension(Dimension)``, ``samples(Count)``, ``burn_in(Count)``, ``thinning(Count)``, ``acceptance_rate(Rate)``, and ``final_state(State)``. Samplers add their own diagnostics.',
		argnames is ['Chain', 'Diagnostics']
	]).

	:- public(diagnostic/2).
	:- mode(diagnostic(+compound, ?compound), zero_or_more).
	:- info(diagnostic/2, [
		comment is 'Tests or enumerates individual diagnostics terms of a chain.',
		argnames is ['Chain', 'Diagnostic']
	]).

	:- public(acceptance_rate/2).
	:- mode(acceptance_rate(+compound, -float), one).
	:- info(acceptance_rate/2, [
		comment is 'Returns the proposal acceptance rate of a chain computed over the sampling phase (excluding burn-in).',
		argnames is ['Chain', 'Rate']
	]).

	:- public(chain_options/2).
	:- mode(chain_options(+compound, -list(compound)), one).
	:- info(chain_options/2, [
		comment is 'Returns the effective options used to run a chain.',
		argnames is ['Chain', 'Options']
	]).

	:- public(check_chain/1).
	:- mode(check_chain(@compound), one_or_error).
	:- info(check_chain/1, [
		comment is 'Checks that a chain term is structurally valid. Throws an exception when the term is not a valid chain.',
		argnames is ['Chain'],
		exceptions is [
			'``Chain`` is a variable' - instantiation_error,
			'``Chain`` is neither a variable nor a valid chain' - domain_error(chain, 'Chain')
		]
	]).

	:- public(valid_chain/1).
	:- mode(valid_chain(@compound), zero_or_one).
	:- info(valid_chain/1, [
		comment is 'True when a chain term is structurally valid. Succeeds iff ``check_chain/1`` succeeds without throwing an exception.',
		argnames is ['Chain']
	]).

	:- public(summary/2).
	:- mode(summary(+compound, -list(compound)), one).
	:- info(summary/2, [
		comment is 'Computes per-coordinate posterior summaries of a chain as a list of ``summary(Index, Mean, StandardDeviation, ESS, MCSE)`` terms (see the ``chain_diagnostics_protocol`` protocol).',
		argnames is ['Chain', 'Summary']
	]).

	:- public(export_to_clauses/3).
	:- mode(export_to_clauses(+compound, +callable, -list(clause)), one).
	:- info(export_to_clauses/3, [
		comment is 'Converts a chain into a list with a single ``Functor(Samples, Options, Diagnostics)`` predicate clause. ``Functor`` is the functor for the generated clause.',
		argnames is ['Chain', 'Functor', 'Clauses']
	]).

	:- public(export_to_file/3).
	:- mode(export_to_file(+compound, +callable, +atom), one).
	:- info(export_to_file/3, [
		comment is 'Exports a chain to a file. ``Functor`` is the functor for the generated ``Functor(Samples, Options, Diagnostics)`` predicate clause.',
		argnames is ['Chain', 'Functor', 'File']
	]).

	:- public(print_chain/1).
	:- mode(print_chain(+compound), one).
	:- info(print_chain/1, [
		comment is 'Prints a chain summary (options, diagnostics, and per-coordinate posterior summaries) to the current output stream in a human-readable format.',
		argnames is ['Chain']
	]).

:- end_protocol.
