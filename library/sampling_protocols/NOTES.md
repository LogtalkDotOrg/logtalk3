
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


`sampling_protocols`
====================

This library provides protocols, shared code, diagnostics, and test targets
used in the implementation of Markov chain Monte Carlo (MCMC) samplers. It
follows the same design as the `clustering_protocols` library: concrete
algorithms are implemented in separate libraries that implement the
protocols and import the shared categories:

- `metropolis_hastings_sampler` - random walk, independent, and Metropolis
  adjusted Langevin (MALA) kernels
- `gibbs_sampler` - coordinate-wise and blocked Gibbs sampling
- `adaptive_metropolis_sampler` - Haario, robust adaptive Metropolis, and
  global scale adaptation

These samplers draw from complex, typically unnormalized, target
distributions. They consume random numbers and must not be confused with the
`sampling_protocol` protocol of the `random` library, which provides
predicates for sampling standard parametric distributions (normal, beta,
gamma, etc.) and is implemented by the random number generator objects.
The samplers are parametric on the target and on a random number generator
object (e.g. `fast_random(xoshiro128pp)`) and reuse the `random`,
`univariate_distributions`, `multivariate_distributions`, `statistics`, and
`linear_algebra` libraries instead of reimplementing their functionality.


API documentation
-----------------

Open the [../../apis/library_index.html#sampling-protocols](../../apis/library_index.html#sampling-protocols)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(sampling_protocols(loader)).


Testing
-------

To run the library smoke tests, load the `tester.lgt` file:

	| ?- logtalk_load(sampling_protocols(tester)).


States, targets, and chains
---------------------------

A state is a non-empty list of numbers. Discrete variables are represented as
integers.

Targets are objects. A target implements the `target_protocol` protocol and
defines `log_density/2`, which computes the (possibly unnormalized) log-density
at a state. The predicate must fail or return the atom `negative_infinity` for
states outside the support of the target; samplers reject proposals in both
cases. Targets can optionally implement:

- `differentiable_target_protocol` - `log_density_gradient/2`, required by
  gradient-based kernels such as MALA (and, in the future, HMC/NUTS);
- `conditional_target_protocol` - blocks of coordinates and exact sampling
  from full conditional distributions, required by Gibbs samplers;
- `proposal_protocol` - custom proposal distributions (a separate object) for
  Metropolis-Hastings samplers.

Samplers implement the `sampler_protocol` protocol. A chain is returned as a
`chain(Samples, Options, Diagnostics)` term holding the samples (in
chronological order), the effective options, and a list of diagnostics. The
chain accessors (`samples/2`, `diagnostics/2`, `acceptance_rate/2`,
`chain_options/2`, ...), validation (`check_chain/1`, `valid_chain/1`),
summaries (`summary/2`), export (`export_to_clauses/3`, `export_to_file/3`),
and printing (`print_chain/1`) are provided by the `sampler_common` category.
Besides running a complete chain, samplers support running multiple chains
(`sample_chains/3`) and incremental (streaming) chains for long chains
(`start/3` and `next_sample/3`).

Common options are `samples(N)`, `burn_in(N)`, `thinning(N)`, and `seed(S)`.
Runs are reproducible when a seed is given (the random number generator
object must implement `randomize/1`, as `random(_)` and `fast_random(_)` do).


Diagnostics
-----------

The `chain_diagnostics` object implements the `chain_diagnostics_protocol`
protocol and provides the effective sample size (Geyer's initial positive
sequence estimator), the Monte Carlo standard error, the split R-hat
convergence diagnostic for multiple chains, and per-coordinate summaries.
Means, variances, and autocorrelations are computed using the `statistics`
library.


Implementing a sampler
----------------------

A sampler is an object that imports the `sampler_common` category (or the
`metropolis_hastings_common` category for Metropolis-Hastings samplers) and
defines a transition kernel using the protected predicates `kernel_start/3`,
`kernel_step/5`, `kernel_state/2`, `kernel_counts/3`, `kernel_diagnostics/2`,
and `random_generator/1`. A kernel is an opaque term created by
`kernel_start/3` and advanced by `kernel_step/5`. It must keep track of the
current state and of the number of accepted and attempted proposals. Sampler
specific options are defined using the
`sampler_default_option/1` and `sampler_valid_option/1` predicates. The
category takes care of option checking, seeding, burn-in, thinning, the
acceptance rate over the sampling phase, and all the chain handling. The
category also provides protected helpers shared by all samplers:
`target_log_density/3` (evaluates a target log-density, treating failure,
`negative_infinity`, and non-finite values as outside the support),
`check_initial_state/3` (throws `domain_error(target_support, State)` when the
initial state is outside the support), and `step_scales/3` and
`valid_step_size/1` (for the `step_size(StepSize)` options that are either a
positive number or a list of positive numbers, one per state coordinate). The
`metropolis_hastings_common` category adds the log-space accept step and the
random walk proposals.


Test targets
------------

Several test targets with known analytic properties are included in the
`test_targets` directory:

- `standard_normal_target.lgt` - standard normal target of any dimension with
  gradient and exact conditionals.

- `correlated_normal_target.lgt` - bivariate normal target with correlation 0.9
  with gradient and exact conditionals for the blocks `[1]`, `[2]`, and `[1,2]`.

- `gaussian_mixture_target.lgt` - univariate bimodal mixture of two normal
  distributions with means -3 and 3 (log-densities computed using the
  `univariate_distributions` library).

- `banana_target.lgt` - bivariate banana-shaped target with gradient.

- `funnel_target.lgt` - Neal's funnel target with gradient.

- `truncated_exponential_target.lgt` - exponential target truncated to
  `[0, 3]` exercising both support conventions (failure and
  `negative_infinity`).

- `discrete_pair_target.lgt` - discrete bivariate target over `{0,1,2}^2` with
  exact conditionals sampled using `random::categorical/2`, plus an integer
  random walk proposal (`integer_walk_proposal`).

- `beta_binomial_target.lgt` - conjugate beta-binomial model with exact
  conditionals only (Gibbs).


Limitations
-----------

- A state is a flat list of numbers. Structured, constrained, or mixed
  discrete and continuous states must be encoded as such lists (e.g. using
  integers for discrete variables and unconstrained transformations for
  bounded variables); the library does not provide automatic transformations.
- Samplers run sequentially. Multiple chains (`sample_chains/3`) are run one
  after the other and are not parallelized.
- The `seed(S)` option requires a random number generator object providing
  the `randomize/1` predicate (e.g. `random(_)` and `fast_random(_)`; the
  `backend_random` object does not). Chains are reproducible for a given
  backend but are not guaranteed to be identical across backends due to
  floating-point differences.
- The effective sample size is estimated per coordinate and per chain using
  Geyer's initial positive sequence estimator; there are no multivariate,
  bulk, or tail effective sample size estimators. The split R-hat is not
  rank-normalized and requires at least four samples per chain. Computing the
  autocorrelations costs time proportional to the chain length times the
  number of lags used by the estimator.
- Diagnostics and summaries require the samples to be stored in the chain;
  streaming chains (`start/3` and `next_sample/3`) only expose the current
  sample and the acceptance rate.
- Only Markov chain Monte Carlo samplers based on Metropolis-Hastings and
  Gibbs kernels are currently available. Hamiltonian Monte Carlo (and
  NUTS), slice sampling, parallel tempering, and sequential Monte Carlo
  samplers are not yet provided.
- The samplers are implemented in portable code using lists, so they are
  best suited to low and moderate dimensional problems and to targets whose
  log-density is relatively expensive to evaluate.
