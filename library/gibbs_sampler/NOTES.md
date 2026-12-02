
________________________________________________________________________

This file is part of Logtalk <https://logtalk.org/>  
SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>  
SPDX-License-Identifier: Apache-2.0

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
________________________________________________________________________


`gibbs_sampler`
===============

This library implements Gibbs sampling, including coordinate-wise and
blocked updates, for drawing samples from multivariate distributions when
sampling from the full conditional distributions is easier than sampling from
the joint distribution. It provides the parametric object
`gibbs_sampler(Target, Random)` where `Target` is an object implementing the
`conditional_target_protocol` protocol from the `sampling_protocols` library
and `Random` is one of the random number generator objects supported by the
`random` library. A convenience object `gibbs_sampler(Target)` is also
provided using the Xoshiro128++ random number generator
(`fast_random(xoshiro128pp)`).

A state is a list of numbers; discrete variables are represented as integers
and handled by the target conditionals (e.g. using the `categorical/2`
predicate of the random number generator objects). One iteration of the chain
is a sweep updating all blocks. A block is a list of 1-based state coordinate
indexes that are updated together. The blocks are, in order of precedence, the
value of the `blocks(Blocks)` option, the blocks returned by the target
`blocks/1` predicate, or one block per coordinate. Coordinates not in any
block are never updated. Automatic blocking is not
supported. The `scan(Scan)` option selects the order of the block updates in
each sweep: `systematic` (default; always in the same order) or `random` (a new
random permutation of the blocks in every sweep).

By default (`conditionals(exact)`), each block is updated by sampling from its
full conditional distribution using the target `sample_conditional/4`
predicate and all updates are accepted. When the target only defines
`log_density/2`, the `conditionals(metropolis)` option selects
Metropolis-within-Gibbs: each block is updated using a random walk Metropolis
step (with the `step_size(StepSize)` option, a positive number or a list of
positive numbers, one per state coordinate; default: `1.0`) targeting its full
conditional distribution. The acceptance rate is then the fraction of accepted
block updates.

Common options (`samples/1`, `burn_in/1`, `thinning/1`, and `seed/1`), chain
accessors, diagnostics (effective sample size, Monte Carlo standard error, and
split R-hat), multiple chains, and streaming chains are provided by the
`sampling_protocols` library. Use the `seed(Seed)` option to get reproducible
chains.


API documentation
-----------------

Open the [../../apis/library_index.html#gibbs-sampler](../../apis/library_index.html#gibbs-sampler)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(gibbs_sampler(loader)).


Testing
-------

To test this library predicates, load the `tester.lgt` file:

	| ?- logtalk_load(gibbs_sampler(tester)).


Usage
-----

Define a target whose full conditionals can be sampled. For example, a
bivariate normal distribution with zero means, unit variances, and
correlation 0.8:

	:- object(my_target,
		implements(conditional_target_protocol)).

		sample_conditional([1], [_, Y], Random, [X]) :-
			Random::standard_normal(Noise),
			X is 0.8 * Y + 0.6 * Noise.
		sample_conditional([2], [X, _], Random, [Y]) :-
			Random::standard_normal(Noise),
			Y is 0.8 * X + 0.6 * Noise.

	:- end_object.

Draw samples using a reproducible seed:

	| ?- gibbs_sampler(my_target)::sample(
	         [0.0, 0.0], Chain, [samples(2000), burn_in(200), seed(42)]
	     ).

Print the chain summary:

	| ?- gibbs_sampler(my_target)::sample([0.0, 0.0], Chain, [seed(42)]),
	     gibbs_sampler(my_target)::print_chain(Chain).

A conditional for the block with both coordinates (blocked Gibbs) can be
added to the target and selected using the `blocks/1` option:

	| ?- gibbs_sampler(my_target)::sample(
	         [0.0, 0.0], Chain, [blocks([[1, 2]])]
	     ).

For a target that only defines the `log_density/2` predicate (and implements
the `target_protocol` protocol), use Metropolis-within-Gibbs updates:

	| ?- gibbs_sampler(my_other_target)::sample(
	         [0.0, 0.0], Chain, [conditionals(metropolis), step_size(1.0)]
	     ).


Limitations
-----------

- The full conditional distributions must be provided by the target; they
  are not derived from the joint distribution. Targets without tractable
  conditionals must use the Metropolis-within-Gibbs updates, which need the
  target `log_density/2` predicate.
- Blocks are not chosen automatically. They are not required to partition the
  state coordinates: coordinates not in any block are never updated, and
  overlapping blocks are accepted without any check.
- Metropolis-within-Gibbs updates use a normal random walk with a fixed step
  size and evaluate the log-density of the full state for every block update.
  They are therefore not suitable for discrete (integer) coordinates, which
  must use exact conditionals.
- The `random` scan option uses a new random permutation of all the blocks in
  every sweep; it does not select a single random block per iteration.
- An iteration of the chain is a full sweep over the blocks, so the thinning
  and burn-in options count sweeps, and the acceptance rate counts block
  updates (and is always `1.0` for exact conditionals).
- The `seed(S)` option requires a random number generator object providing
  the `randomize/1` predicate. See also the limitations of the
  `sampling_protocols` library.
