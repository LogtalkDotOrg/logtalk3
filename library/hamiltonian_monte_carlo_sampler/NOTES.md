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


`hamiltonian_monte_carlo_sampler`
=================================

This library implements Hamiltonian Monte Carlo (HMC) for drawing samples
from continuous distributions known only up to a normalizing constant when
the gradient of the log-density is available. It provides the parametric
object `hamiltonian_monte_carlo_sampler(Target, Random)` where `Target` is an
object implementing the `target_protocol` and `differentiable_target_protocol`
protocols from the `sampling_protocols` library (the `log_density/2` and
`log_density_gradient/2` predicates) and `Random` is one of the random number
generator objects supported by the `random` library. A convenience object
`hamiltonian_monte_carlo_sampler(Target)` is also provided using the
Xoshiro128++ random number generator (`fast_random(xoshiro128pp)`).


API documentation
-----------------

Open the [../../apis/library_index.html#hamiltonian-monte-carlo-sampler](../../apis/library_index.html#hamiltonian-monte-carlo-sampler)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(hamiltonian_monte_carlo_sampler(loader)).


Testing
-------

To test this library predicates, load the `tester.lgt` file:

	| ?- logtalk_load(hamiltonian_monte_carlo_sampler(tester)).

The tests include a comparison with the random walk Metropolis-Hastings
sampler and load the `metropolis_hastings_sampler` library.


Representation
--------------

A state is a list of numbers. Each iteration draws a momentum from a normal
distribution whose covariance is the mass matrix, simulates the Hamiltonian
dynamics using `steps(L)` leapfrog steps of size `step_size(E)`, and accepts
the end point of the trajectory with probability `min(1, exp(-Delta H))`,
where `Delta H` is the change in the total energy (the negated log-density
plus the kinetic energy). Long trajectories allow distant, weakly correlated
proposals with high acceptance rates, which makes HMC much more efficient
than random walk Metropolis for smooth targets. The sampler follows the
design of Stan but uses a fixed number of leapfrog steps (the No-U-Turn
sampler is not provided).


Options
-------

Common options (`samples/1`, `burn_in/1`, `thinning/1`, and `seed/1`), chain
accessors, diagnostics (effective sample size, Monte Carlo standard error,
and classic, split, and rank-normalized split R-hat), multiple chains, and
streaming chains are provided by the `sampling_protocols` library. Use the
`seed(Seed)` option to get reproducible chains.

Metric
------

The kinetic energy is defined by the inverse mass matrix, which is selected
by the `mass_matrix(Kind)` option:

- `identity` - unit mass matrix.

- `diagonal` (default) - diagonal mass matrix.

- `dense` - full mass matrix, which accounts for correlations between
  coordinates (it uses the Cholesky factorization of the inverse mass
  matrix).

The `inverse_mass_matrix(Matrix)` option sets the initial inverse mass
matrix. It is always a square matrix (a list of lists) with the dimension of
the state. For the `diagonal` kind, it must be a diagonal matrix with
positive diagonal entries and `0.0` off-diagonal entries. For the `dense`
kind, it must be positive definite. The option is ignored for the `identity`
kind and the default is the identity matrix. As the inverse mass matrix
should approximate the covariance of the target, a good value makes the
sampler move equally fast along all the directions.

Step size and trajectory length
-------------------------------

The leapfrog `step_size(E)` and the number of steps `steps(L)` (default: 10)
determine the length of the trajectories. When no step size is given, a
reasonable value is found using the heuristic of Hoffman and Gelman (2014)
at the initial state: starting from a step size of `1.0`, it is doubled or
halved until the acceptance probability of a single leapfrog step crosses
`0.5`. The `jitter(J)` option (default: `0.0`; `0.0 =< J < 1.0`) randomizes
the step size of each trajectory by a factor between `1-J` and `1+J` to avoid
periodic trajectories that may happen for a fixed step size and number of
steps.

A trajectory is divergent when the gradient or the log-density cannot be
computed at some point (the target fails, the gradient is not a list of
finite numbers with the state length, or an arithmetic evaluation error
occurs) or when the total energy increases by more than 1000. Divergent
trajectories are always rejected (the chain stays at the current state) and
counted in the `divergences/1` diagnostic. This includes trajectories that
leave a bounded support where the gradient fails, so targets with hard
boundaries show divergences that are not a sign of problems with the
sampler. Persistent divergences in other targets are a sign that the step
size is too large for some region of the target (as in Neal's funnel).

Adaptation
----------

By default (`adaptation(true)`), the burn-in iterations are used to adapt
the step size and, for the `diagonal` and `dense` kinds, the inverse mass
matrix using the algorithms of Stan:

- The step size is adapted using the dual averaging algorithm of Nesterov
  (2009) as described by Hoffman and Gelman (2014) towards the target mean
  acceptance statistic `target_acceptance(Delta)` (default: `0.8`; higher
  values give smaller step sizes and fewer divergences) with the parameters
  `adaptation_gamma(Gamma)` (default: `0.05`), `adaptation_t0(T0)` (default:
  `10`), and `adaptation_kappa(Kappa)` (default: `0.75`). The step size
  at the end of the burn-in is the one given by the averaged iterates and
  it is not changed during sampling.

- The inverse mass matrix is estimated from the draws of slow adaptation
  windows: an initial fast interval of `adaptation_init_buffer(N)` iterations
  (default: `75`) where only the step size is adapted, a sequence of windows
  that double in size starting with `adaptation_base_window(N)` iterations
  (default: `25`), and a final fast interval of `adaptation_term_buffer(N)`
  iterations (default: `50`) where only the step size is adapted again. At
  the end of each window, the inverse mass matrix is set to the sample
  variance (`diagonal`) or the sample covariance (`dense`) of the window,
  regularized by shrinking it towards a small multiple of the identity matrix
  as in Stan (`n/(n+5)*estimate + 1e-3*5/(n+5)*I`). The step size is then
  re-initialized (using the heuristic above starting from the current step
  size) and the dual averaging restarts. When the covariance estimated for the
  `dense` kind is not positive definite, the previous metric is kept.
  The last window is extended up to the final interval so, e.g., 1000
  burn-in iterations with the default parameters use windows of 25, 50, 100,
  200, and 500 iterations.

When the burn-in is too short for the default intervals, the initial and final
intervals are 15% and 10% of the burn-in and the first window uses the
remaining iterations. There is no adaptation when there are fewer than 20
burn-in iterations (the `adaptation(true)` option is then ignored and the
step size and inverse mass matrix keep their initial values). Use
`adaptation(false)` to run with the given (or heuristically found) step size
and inverse mass matrix; the initial `inverse_mass_matrix(Matrix)` value is
overwritten at the end of the first window when the adaptation is enabled.
Use a burn-in of at least several hundred iterations to get a good estimate
of the inverse mass matrix.

Diagnostics
-----------

The chain diagnostics (see the `diagnostics/2` and `diagnostic/2` predicates)
include `step_size/1`, `steps/1`, `jitter/1`, `mass_matrix/1` (the kind),
`inverse_mass_matrix/1` (the final matrix; a diagonal matrix for the `identity`
and `diagonal` kinds), `divergences/1` (the number of divergent trajectories
including those of the burn-in), `mean_accept_stat/1` (the mean acceptance
probability over all iterations including the burn-in, which is the quantity
that the adaptation drives towards `target_acceptance/1`; the acceptance rate
over the sampling iterations is reported by the usual `acceptance_rate/2`
predicate and is typically higher), `gradient_evaluations/1`,
`adaptation/1` (true when the adaptation was done), `target_acceptance/1`,
`metric_updates/1` (the number of times that the inverse mass matrix was
estimated), and `final_log_density/1`. The number of gradient evaluations is
an upper bound: each iteration counts `steps(L)` evaluations even when a
divergent trajectory fails earlier.


Usage
-----

Define a target by implementing the `target_protocol` and
`differentiable_target_protocol` protocols. For example, a bivariate normal
distribution with zero means, unit variances, and correlation 0.8:

	:- object(my_target,
		implements((target_protocol, differentiable_target_protocol))).

		log_density([X, Y], LogDensity) :-
			LogDensity is -(X*X - 1.6*X*Y + Y*Y) / (2*0.36).

		log_density_gradient([X, Y], [GradientX, GradientY]) :-
			GradientX is -(X - 0.8*Y) / 0.36,
			GradientY is -(Y - 0.8*X) / 0.36.

	:- end_object.

Draw samples using a reproducible seed (the step size and the inverse mass
matrix are adapted during the burn-in; use a burn-in long enough for the
adaptation):

	| ?- hamiltonian_monte_carlo_sampler(my_target)::sample(
	         [0.0, 0.0], Chain, [samples(1000), burn_in(500), seed(42)]
	     ).

Print the chain summary and check the adapted step size and divergences:

	| ?- hamiltonian_monte_carlo_sampler(my_target)::sample([0.0, 0.0], Chain, [seed(42)]),
	     hamiltonian_monte_carlo_sampler(my_target)::print_chain(Chain),
	     hamiltonian_monte_carlo_sampler(my_target)::diagnostic(Chain, step_size(StepSize)),
	     hamiltonian_monte_carlo_sampler(my_target)::diagnostic(Chain, divergences(Divergences)).

Use a dense metric to account for the correlation between the coordinates:

	| ?- hamiltonian_monte_carlo_sampler(my_target)::sample(
	         [0.0, 0.0], Chain, [mass_matrix(dense), burn_in(500)]
	     ).

Run without adaptation using a given step size, number of steps, and diagonal
inverse mass matrix:

	| ?- hamiltonian_monte_carlo_sampler(my_target)::sample(
	         [0.0, 0.0], Chain,
	         [adaptation(false), step_size(0.3), steps(8), inverse_mass_matrix([[2.0, 0.0], [0.0, 0.5]])]
	     ).

Run several chains from over-dispersed starting points and check their
convergence using the rank-normalized split R-hat:

	| ?- hamiltonian_monte_carlo_sampler(my_target)::sample_chains(
	         [[-5.0, 5.0], [0.0, 0.0], [5.0, -5.0]], Chains, [samples(500), burn_in(500), seed(1)]
	     ),
	     findall(Samples, (list::member(Chain, Chains), hamiltonian_monte_carlo_sampler(my_target)::samples(Chain, Samples)), ChainsSamples),
	     chain_diagnostics::rank_normalized_split_r_hats(ChainsSamples, RHats).

A wrong gradient silently biases the chain and cannot be detected by the
sampler. Check the gradient of the target against finite differences of the
log-density before using it (the tests of the `sampling_protocols` library
include such a check for the test targets).


Limitations
-----------

- The target must provide the gradient of the log-density; there are no
  automatic derivatives. Targets must be continuous: coordinates are real
  numbers and discrete (integer) coordinates are not supported.
- The number of leapfrog steps is fixed (optionally with a step size jitter);
  the No-U-Turn sampler (NUTS) and dynamic trajectory lengths are not
  provided. A poor choice of the number of steps may waste gradient
  evaluations or give correlated draws.
- There is a single step size for all coordinates; differences in scale
  between coordinates are handled by the diagonal or dense inverse mass
  matrix.
- The adaptation only happens during burn-in and requires at least 20 burn-in
  iterations (several hundred are recommended for the inverse mass matrix).
  The step size and the inverse mass matrix are fixed during sampling. The
  initial step size heuristic uses a single leapfrog step at the initial
  state and may return a value that is too large for other regions of the
  target; the adaptation corrects it during the burn-in.
- The `dense` kind requires a positive definite inverse mass matrix and its
  cost grows with the cube of the dimension for the Cholesky factorization
  and with the square of the dimension for each leapfrog step. As the
  library uses lists, it is best suited to low and moderate dimensional
  problems and to targets whose gradient is relatively expensive to evaluate.
- Divergent trajectories are rejected and counted but not otherwise handled.
  This includes the trajectories that leave the support of a target with
  hard boundaries (where the gradient fails). Hamiltonian Monte Carlo is not
  suitable for targets with discontinuous log-densities.
- The number of gradient evaluations reported is an upper bound (see the
  diagnostics section).
- The `seed(S)` option requires a random number generator object providing
  the `randomize/1` predicate. See also the limitations of the
  `sampling_protocols` library.
