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


`slice_sampler`
===============

This library implements slice sampling (Neal, 2003) for drawing samples from
distributions known only up to a normalizing constant. It provides the
parametric object `slice_sampler(Target, Random)` where `Target` is an object
implementing the `target_protocol` protocol from the `sampling_protocols`
library (only the `log_density/2` predicate is used; no gradient is needed)
and `Random` is one of the random number generator objects supported by the
`random` library. A convenience object `slice_sampler(Target)` is also
provided using the Xoshiro128++ random number generator
(`fast_random(xoshiro128pp)`).


API documentation
-----------------

Open the [../../apis/library_index.html#slice-sampler](../../apis/library_index.html#slice-sampler)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(slice_sampler(loader)).


Testing
-------

To test this library predicates, load the `tester.lgt` file:

	| ?- logtalk_load(slice_sampler(tester)).


Representation
--------------

A state is a list of numbers. Each update draws an auxiliary slice level
below the log-density of the current state and then samples a new state
uniformly from the slice, i.e. from the set of states whose log-density is
above the level. Every update moves the chain, so all updates are accepted
and the acceptance rate is always `1.0`. Unlike random walk Metropolis,
the step size is only an initial guess of the scale of the target and an
inadequate value affects the cost of an update but not its correctness.
States outside the support of the target (the target `log_density/2`
predicate fails or returns `negative_infinity`) are outside every slice.
One iteration of the chain updates all the state coordinates.


Options
-------

The `update(Update)` option selects the kind of update:

- `coordinatewise` (default) - each coordinate is updated in turn, with the
  other coordinates fixed. The slice along the coordinate is found by
  *stepping out* an interval of width `w` placed randomly around the current
  value, expanding it in steps of `w` until both ends are outside the slice
  or the limit set by `max_steps(M)` is reached, and sampled by *shrinkage*:
  a value is drawn uniformly from the interval and, if outside the slice, the
  interval is shrunk towards the current value. The `scan(Scan)` option
  selects the order of the coordinate updates in each iteration:
  `systematic` (default) or `random` (a new random permutation in every
  iteration).

- `hyperrectangle` - all the coordinates are updated jointly. A hyperrectangle
  with sides of width `w_i` is placed randomly around the current state and a
  new state is drawn uniformly from it; if outside the slice, every side is
  shrunk towards the current state. This variant requires a single log-density
  evaluation per proposal and does not need an order of updates but, as it
  does not step out, the step sizes must not be much smaller than the scale
  of the target in any direction. Its cost grows quickly with the dimension
  and with the correlation between coordinates; the `scan(Scan)` and
  `max_steps(M)` options are ignored.

Other options:

- `step_size(StepSize)` - the interval or hyperrectangle width, a positive
  number or a list of positive numbers, one per state coordinate (default:
  `1.0`).

- `max_steps(M)` - the maximum number of stepping-out expansions per
  coordinate update, a positive integer (default: `10`). The number allowed
  to the left of the initial interval is chosen uniformly at random and the
  rest is allowed to the right. With `max_steps(1)` there is no stepping out
  and the interval width must be larger than the width of the slice.

Common options (`samples/1`, `burn_in/1`, `thinning/1`, and `seed/1`), chain
accessors, diagnostics (effective sample size, Monte Carlo standard error,
and classic, split, and rank-normalized split R-hat), multiple chains, and
streaming chains are provided by the `sampling_protocols` library. Use the
`seed(Seed)` option to get reproducible chains.

The chain diagnostics include `update/1`, `scan/1` and `max_steps/1` (for
coordinate-wise updates), `step_size/1`, `density_evaluations/1` (the total
number of target log-density evaluations, including the burn-in iterations),
`average_evaluations_per_update/1` (the average number of evaluations per
coordinate update or per iteration for the hyperrectangle updates, a measure
of the sampler cost), `shrinkage_limit_reached/1`, and `final_log_density/1`.
Each shrinkage loop is limited to 1000 iterations as a safeguard against
targets whose slice cannot be sampled (e.g., because of floating-point
rounding or a non-deterministic log-density); when the limit is reached, the
current state is kept and the counter in the `shrinkage_limit_reached/1`
diagnostic is incremented. A non-zero value signals a problem with the
target.


Usage
-----

Define a target by implementing the `target_protocol` protocol. For example,
an unnormalized bimodal density:

	:- object(my_target,
		implements(target_protocol)).

		log_density([X], LogDensity) :-
			LogDensity is log(exp(-0.5 * (X - 3.0)**2) + exp(-0.5 * (X + 3.0)**2)).

	:- end_object.

Draw samples using a reproducible seed (the step size should be of the order
of the distance between the modes so that the sampler can move between them):

	| ?- slice_sampler(my_target)::sample(
	         [0.0], Chain, [samples(2000), burn_in(200), step_size(4.0), seed(42)]
	     ).

Print the chain summary:

	| ?- slice_sampler(my_target)::sample([0.0], Chain, [seed(42)]),
	     slice_sampler(my_target)::print_chain(Chain).

Use hyperrectangle updates and the random number generator `random(xoshiro256pp)`:

	| ?- slice_sampler(my_other_target, random(xoshiro256pp))::sample(
	         [0.0, 0.0], Chain, [update(hyperrectangle), step_size(3.0)]
	     ).

Run several chains from over-dispersed starting points and check their
convergence using the rank-normalized split R-hat:

	| ?- slice_sampler(my_other_target)::sample_chains(
	         [[-5.0, 5.0], [0.0, 0.0], [5.0, -5.0]], Chains, [samples(500), burn_in(50), seed(1)]
	     ),
	     findall(Samples, (list::member(Chain, Chains), slice_sampler(my_other_target)::samples(Chain, Samples)), ChainsSamples),
	     chain_diagnostics::rank_normalized_split_r_hats(ChainsSamples, RHats).


Limitations
-----------

- The step size (interval or hyperrectangle width) is fixed; there is no
  adaptation of the widths during burn-in. A width much smaller than the scale
  of the target increases the number of density evaluations needed to step out
  and a width much larger increases the number of shrinkage steps.
- The stepping-out procedure is limited by `max_steps(M)`; the doubling
  procedure of Neal (2003) is not implemented. Targets with widely different
  scales per coordinate should use a per-coordinate `step_size(StepSize)`.
- The slice along a coordinate is assumed to be a single interval or to be
  well approximated by stepping out. For multimodal targets, the modes are
  only connected when the interval includes them (e.g., by using a large
  enough step size and number of steps).
- The hyperrectangle updates do not step out and are inefficient for
  strongly correlated or high-dimensional targets; there is no support for
  updating blocks of coordinates, for slice sampling along random
  directions, or for elliptical slice sampling.
- Targets must be continuous: coordinates are real numbers and a discrete
  (integer) coordinate cannot be updated.
- The slice level is computed from the log-density, so the target must
  return finite log-densities inside its support (and fail or return
  `negative_infinity` outside it). The log-density is evaluated for the full
  state, so every coordinate update costs a full target evaluation.
- An iteration of the chain updates all the coordinates, so the thinning and
  burn-in options count iterations and the acceptance rate is always `1.0`.
- The `seed(S)` option requires a random number generator object providing
  the `randomize/1` predicate. See also the limitations of the
  `sampling_protocols` library.
