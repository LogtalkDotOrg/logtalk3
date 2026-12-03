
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
- `slice_sampler` - coordinate-wise and hyperrectangle slice sampling
- `hamiltonian_monte_carlo_sampler` - Hamiltonian Monte Carlo with dual
  averaging step size adaptation and diagonal or dense mass matrix adaptation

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
  gradient-based kernels such as MALA and Hamiltonian Monte Carlo;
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
protocol. Means, variances, autocovariances, and ranks are computed using the
`statistics` library and normal quantiles using the `univariate_distributions`
library. A *series* is the list of draws of a single coordinate (use
`dimension_values/3` to extract it from a list of samples, e.g. to plot a
trace); the `*_hats/2` variants take the samples of each chain (lists of
states) and return one value per coordinate.

Single chain diagnostics:

- `effective_sample_size/2` - Geyer's initial positive sequence estimator of
  the integrated autocorrelation time.

- `mcse/2` - Monte Carlo standard error of the mean.

- `summary/2` - per-coordinate mean, standard deviation, effective sample
  size, and Monte Carlo standard error.

Multiple chain diagnostics (the chains are truncated to the length of the
shortest one):

- `effective_sample_size_chains/2` - pooled effective sample size using the
  multiple-chain estimator of Vehtari et al. (2021) as implemented in Stan.
  It combines the within-chain autocovariances with the between-chain
  variance, so chains stuck in different regions yield a small value even
  when each chain mixes well locally. For a single chain it is close to, but
  not identical to, `effective_sample_size/2`. Requires at least four draws
  per chain.

- `r_hat/2` and `r_hats/2` - classic Gelman-Rubin potential scale reduction
  factor. Requires at least two chains and two draws per chain. It cannot
  detect trends within a chain; prefer the split variants.

- `split_r_hat/2` and `split_r_hats/2` - split R-hat; each chain is split in
  two halves that are treated as separate chains, which also detects
  non-stationary chains and works with a single chain. Requires at least four
  draws per chain.

- `rank_normalized_split_r_hat/2` and `rank_normalized_split_r_hats/2` -
  rank-normalized split R-hat of Vehtari et al. (2021). The pooled draws are
  replaced by normal scores of their average ranks and the maximum of the
  split R-hat of the scores (location differences) and of the split R-hat of
  the scores of the draws folded around the median (scale and tail
  differences) is returned. Being rank-based, it is invariant under monotone
  transformations and well defined for heavy-tailed targets. Requires at
  least four draws per chain. This is the recommended convergence check:
  values below `1.01` are recommended and values above `1.1` indicate that the
  chains have not converged.

When the within-chain variance is zero but the chain means differ (e.g.
chains stuck at different points), the R-hat predicates return the atom
`positive_infinity`; when all the draws are equal, they return `1.0` and the
effective sample size is `1.0`. The autocorrelations of a series, e.g. for
autocorrelation plots, can be computed using the `autocorrelations/3`
predicate of the `statistics` library.

Typical usage with several chains started from over-dispersed initial states:

	| ?- Sampler::sample_chains([[-5.0], [0.0], [5.0]], Chains, [samples(500)]),
	     findall(
             Samples,
             (list::member(Chain, Chains), Sampler::samples(Chain, Samples)),
             ChainsSamples
         ),
	     chain_diagnostics::rank_normalized_split_r_hats(ChainsSamples, RHats),
	     findall(
             Series,
             (   list::member(Samples, ChainsSamples),
                 chain_diagnostics::dimension_values(Samples, 1, Series)
             ),
             ChainsSeries
         ),
	     chain_diagnostics::effective_sample_size_chains(ChainsSeries, ESS).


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
positive number or a list of positive numbers, one per state coordinate),
`finite_number/1` (true for numbers that are neither infinite nor NaN, without
depending on backend-specific float limits), and
`metropolis_accept/2` and `acceptance_probability/2` (the log-space Metropolis
accept step and the conversion of a log acceptance ratio into a probability,
for adaptation schemes). The `metropolis_hastings_common` category adds the
random walk proposals and the `hamiltonian_monte_carlo_common` category of the
`hamiltonian_monte_carlo_sampler` library adds leapfrog integration, metrics,
and the adaptation predicates.


Test targets
------------

Several test targets with known analytic properties are included in the
`test_targets` directory:

- `standard_normal_target.lgt` - standard normal target of any dimension with
  gradient and exact conditionals.

- `scaled_normal_target.lgt` - trivariate normal target with independent
  coordinates and widely different standard deviations (0.1, 1.0, and 10.0)
  with gradient; used to test step size and diagonal mass matrix adaptation.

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
- The effective sample size is estimated per coordinate using Geyer's initial
  positive sequence estimator (pooled across chains when using
  `effective_sample_size_chains/2`); there are no multivariate, bulk, or tail
  effective sample size estimators. Computing the autocorrelations costs time
  proportional to the chain length times the number of lags used by the
  estimator. The rank-normalized split R-hat pools and ranks all the draws of
  a coordinate and requires at least four samples per chain.
- Diagnostics and summaries require the samples to be stored in the chain;
  streaming chains (`start/3` and `next_sample/3`) only expose the current
  sample and the acceptance rate.
- Only Markov chain Monte Carlo samplers based on Metropolis-Hastings,
  Gibbs, slice sampling, and Hamiltonian Monte Carlo kernels are currently
  available. The No-U-Turn sampler (NUTS), parallel tempering, and
  sequential Monte Carlo samplers are not yet provided.
- The samplers are implemented in portable code using lists, so they are
  best suited to low and moderate dimensional problems and to targets whose
  log-density is relatively expensive to evaluate.
