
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


`adaptive_metropolis_sampler`
=============================

This library implements adaptive random walk Metropolis samplers, which tune
their proposal distribution while the chain runs. This avoids the manual
tuning of the proposal scale and shape required by the plain
`metropolis_hastings_sampler` library, which is critical for targets with
strongly correlated or differently scaled coordinates. It provides the
parametric object `adaptive_metropolis_sampler(Target, Random)` where `Target`
is an object implementing the `target_protocol` protocol from the
`sampling_protocols` library and `Random` is one of the random number
generator objects supported by the `random` library. A convenience object
`adaptive_metropolis_sampler(Target)` is also provided using the Xoshiro128++
random number generator (`fast_random(xoshiro128pp)`).

The adaptation scheme is selected using the `adaptation(Adaptation)` option:

- `haario` (default) - adaptive Metropolis of Haario, Saksman, and Tamminen.
  Proposals are drawn from a multivariate normal distribution with covariance
  `2.38^2/d` times the sample covariance of the chain plus `epsilon` times the
  identity (the `adaptation_epsilon(Epsilon)` option, default: `1.0e-6`). The
  covariance is accumulated recursively from the first
  iteration (using `add_scaled_outer_product/4` from the `linear_algebra`
  library) and used from iteration `adaptation_start(Count)` (default: `50`),
  being refreshed every `adaptation_interval(Count)` iterations (default: `25`).
  The covariance factorization is reused between refreshes (using the
  `multivariate_distributions` library), so the cost of the eigendecomposition
  is paid only when the covariance is updated.
- `ram` - robust adaptive Metropolis of Vihola. The Cholesky factor of the
  proposal covariance is updated at every iteration by a rank-one update or
  downdate (using `cholesky_update/3` and `cholesky_downdate/3` from the
  `linear_algebra` library) so that the acceptance rate approaches the
  `target_acceptance(Rate)` option (default: `0.234`). The adaptation step
  sizes are `n^-Gamma` where `Gamma` is the `adaptation_decay(Gamma)` option
  (default: `0.66`; must be in the interval `(0.5, 1]`).
- `scaling` - a single global scale multiplying the `step_size(StepSize)`
  option (the initial proposal standard deviations) is adapted towards the
  target acceptance rate (the `target_acceptance(Rate)` option, default:
  `0.234`). The adaptation step sizes are also `n^-Gamma`, where `Gamma` is
  the `adaptation_decay(Gamma)` option.

The initial proposal standard deviations are set using the `step_size(StepSize)`
option, which is either a positive number or a list of positive numbers (one
per state coordinate; default: `1.0`).

By default, the adaptation only takes place during burn-in (the
`adapt_during_sampling(false)` option), so the returned samples are drawn from
a Markov chain with a fixed kernel having the target as invariant distribution.
Choose a burn-in long enough for the adaptation to converge (at least a few
times `adaptation_start(Count)` for the `haario` scheme). Without burn-in there
is no adaptation unless the `adapt_during_sampling(true)` option is used. Use
`adapt_during_sampling(true)` to keep adapting during sampling (the adaptation
is diminishing but the chain is then not Markov).

Proposals for which the target log-density fails or is the atom
`negative_infinity` are rejected, which allows targets with bounded support.
The initial state must be inside the support of the target.
The final adapted proposal (covariance, Cholesky factor, or scale) is returned
in the chain diagnostics. Common options (`samples/1`, `burn_in/1`,
`thinning/1`, and `seed/1`), chain accessors, diagnostics (effective sample
size, Monte Carlo standard error, and split R-hat), multiple chains, and
streaming chains are provided by the `sampling_protocols` library.

This library reuses the `linear_algebra` library (rank-one Cholesky updates
and downdates, covariance accumulation), the `univariate_distributions`
library (standard normal draws), and the `multivariate_distributions` library
(covariance factorization reuse for multivariate normal proposals).


API documentation
-----------------

Open the [../../apis/library_index.html#adaptive-metropolis-sampler](../../apis/library_index.html#adaptive-metropolis-sampler)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(adaptive_metropolis_sampler(loader)).


Testing
-------

To test this library predicates, load the `tester.lgt` file:

	| ?- logtalk_load(adaptive_metropolis_sampler(tester)).

The tests include cross-sampler comparison tests that load the
`metropolis_hastings_sampler` and `gibbs_sampler` libraries.


Usage
-----

Define a target object. Its `log_density/2` predicate receives a state (a
list of numbers) and computes the unnormalized log-density (here, a
strongly correlated bivariate normal):

	:- object(my_target,
		implements(target_protocol)).

		log_density([X, Y], LogDensity) :-
			LogDensity is -(X*X - 1.8*X*Y + Y*Y) / 0.38.

	:- end_object.

Draw samples using the default (Haario) adaptation, starting from a
deliberately small proposal scale and using the first 2000 iterations for
adaptation:

	| ?- adaptive_metropolis_sampler(my_target)::sample(
	         [0.0, 0.0], Chain,
	         [samples(2000), burn_in(2000), step_size(0.05), seed(42)]
	     ).

Inspect the acceptance rate, the posterior summary, and the learned proposal
covariance:

	| ?- adaptive_metropolis_sampler(my_target)::sample([0.0, 0.0], Chain, [burn_in(2000), seed(42)]),
	     adaptive_metropolis_sampler(my_target)::acceptance_rate(Chain, Rate),
	     adaptive_metropolis_sampler(my_target)::summary(Chain, Summary),
	     adaptive_metropolis_sampler(my_target)::diagnostic(Chain, proposal_covariance(Covariance)).

Use the robust adaptive Metropolis algorithm with a custom target acceptance
rate:

	| ?- adaptive_metropolis_sampler(my_target)::sample(
	         [0.0, 0.0], Chain,
	         [adaptation(ram), target_acceptance(0.3), burn_in(3000)]
	     ).


Limitations
-----------

- Only random walk proposals (Gaussian, with an adapted covariance or scale)
  are supported. Gradient information is not used and there is no support for
  discrete (integer) states.
- The adaptation needs a burn-in long enough to converge. When the burn-in is
  shorter than `adaptation_start(Count)` (or is zero), the `haario` scheme
  never uses the learned covariance. The returned chain is only a valid
  Markov chain when the adaptation is restricted to burn-in (the default);
  with `adapt_during_sampling(true)` the chain is not Markovian, although the
  adaptation is diminishing.
- The proposal learned from the chain history can be a poor choice for
  multimodal targets (when the chain has not visited all the modes) and for
  targets with strongly non-elliptical or heavy-tailed shapes. The `haario`
  scheme uses a fixed `2.38^2/d` scaling.
- The `haario` scheme recomputes an eigendecomposition of the proposal
  covariance every `adaptation_interval(Count)` iterations (cubic cost in the
  state dimension) and the `ram` scheme costs quadratic time in the
  dimension per iteration. Matrices are represented as lists, so the library is
  best suited to low and moderate dimensional problems.
- In the `ram` scheme, downdates of the Cholesky factor that would make it not
  positive definite are skipped.
- The initial state must be inside the support of the target and the
  `seed(S)` option requires a random number generator object providing the
  `randomize/1` predicate. See also the limitations of the
  `sampling_protocols` library.
