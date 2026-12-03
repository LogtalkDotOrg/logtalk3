---
jupyter:
  jupytext:
    text_representation:
      extension: .md
      format_name: markdown
      format_version: '1.3'
      jupytext_version: 1.16.7
  kernelspec:
    display_name: Logtalk
    language: logtalk
    name: logtalk_kernel
---

<!--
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
-->

# mcmc

This example illustrates the Markov chain Monte Carlo (MCMC) sampling
libraries: `metropolis_hastings_sampler`, `adaptive_metropolis_sampler`,
`gibbs_sampler`, `slice_sampler`, and `hamiltonian_monte_carlo_sampler`. They
all implement the same `sampler_protocol` protocol and draw samples from a
target object implementing the `target_protocol` protocol, which is what
allows using the same target with every sampler.

The example infers the mean `mu` and the standard deviation `sigma` of a
normal distribution from 20 observations. The sampled state is `[Mu,
LogSigma]` where `LogSigma = log(sigma)`, which makes the state unconstrained.
The priors are `Mu ~ Normal(0, 10^2)` and `LogSigma ~ Normal(0, 1)`. The
`normal_posterior(Data)` parametric object defines the unnormalized
log-posterior (`log_density/2`) and its gradient (`log_density_gradient/2`),
which is only required by the gradient-based samplers (MALA and Hamiltonian
Monte Carlo). Because the posterior of this small model can be computed by
numerical integration on a grid, the example prints the exact posterior mean
and standard deviation to compare with the sampler results.

Each sampler is a parametric object on the target (and, optionally, on a
random number generator object; the default is `fast_random(xoshiro128pp)`).
The `mcmc::sampler/4` predicate enumerates the samplers and their
sampler-specific options. The common options `samples/1`, `burn_in/1`, and
`seed/1` can be passed to `mcmc::sample/3`; the default seed makes the runs
reproducible (for a given backend).

Print Logtalk, Prolog backend, and kernel versions (if running as a notebook):

```logtalk
%versions
```

Start by loading the example:

```logtalk
logtalk_load(mcmc(loader)).
```

Run all the samplers (a short run of 200 samples after 100 burn-in iterations
each, which takes a few seconds) and compare the posterior summaries
(coordinate mean, standard deviation, and effective sample size) with the
exact values:

```logtalk
mcmc::run.
```

<!--
Metropolis-Hastings (Gaussian random walk)
  acceptance rate: 0.240
  mu: mean 1.4069, std 0.1551, ESS 30.2
  log_sigma: mean -0.3864, std 0.1393, ESS 25.2

Metropolis-adjusted Langevin algorithm
  acceptance rate: 0.775
  mu: mean 1.3508, std 0.1809, ESS 64.9
  log_sigma: mean -0.3135, std 0.1673, ESS 72.7

Adaptive Metropolis (Haario et al.)
  acceptance rate: 0.310
  mu: mean 1.3309, std 0.1909, ESS 52.6
  log_sigma: mean -0.2676, std 0.1497, ESS 21.6

Metropolis-within-Gibbs (coordinate-wise)
  acceptance rate: 0.465
  mu: mean 1.4174, std 0.1381, ESS 70.1
  log_sigma: mean -0.3376, std 0.1605, ESS 59.7

Slice sampling (coordinate-wise)
  acceptance rate: 1.000
  mu: mean 1.4057, std 0.1992, ESS 144.9
  log_sigma: mean -0.3164, std 0.1639, ESS 52.0

Hamiltonian Monte Carlo (dual averaging and diagonal mass matrix adaptation)
  acceptance rate: 0.965
  mu: mean 1.3723, std 0.1664, ESS 67.2
  log_sigma: mean -0.3276, std 0.1763, ESS 31.2

Exact posterior (numerical integration)
  mu: mean 1.3961, std 0.1676
  log_sigma: mean -0.3165, std 0.1655

true.
-->

The exact numbers depend on the backend (floating-point arithmetic). Given the
short chains, the sampler means are only expected to be roughly close to the
exact values; use longer chains (see below) for more accurate estimates. Note
the differences in effective sample size (ESS) for the same number of samples:
the more informative a kernel is (using the gradient or an exact slice), the
less correlated the draws.

Run a single sampler, e.g. the Metropolis-adjusted Langevin algorithm, using
custom (longer) chains:

```logtalk
mcmc::run(mala, [samples(1000), burn_in(200), seed(7)]).
```

Get the chain itself and use the sampler object to inspect it. A chain holds
the samples, the effective options, and the diagnostics:

```logtalk
mcmc::sample(random_walk, [samples(500)], Chain),
mcmc::sampler(random_walk, Sampler, _, _),
Sampler::samples(Chain, Samples),
Sampler::diagnostics(Chain, Diagnostics).
```

Run several Hamiltonian Monte Carlo chains starting from over-dispersed
initial states and compute the rank-normalized split R-hat convergence
diagnostic (values below `1.01` are recommended; with these short chains,
values somewhat above are expected) and the pooled effective sample size
using the `chain_diagnostics` object:

```logtalk
mcmc::convergence.
```

<!--
Hamiltonian Monte Carlo with 4 chains from over-dispersed initial states
  mu: split R-hat 1.0161, pooled ESS 402.6
  log_sigma: split R-hat 1.0251, pooled ESS 245.9

true.
-->

## Notes

- The Hamiltonian Monte Carlo sampler uses the `jitter(0.2)` option to
  randomize the step size. For this near-Gaussian posterior, a fixed step size
  and number of leapfrog steps can produce nearly periodic trajectories and
  strongly correlated draws.
- The Gibbs sampler uses Metropolis-within-Gibbs (`conditionals(metropolis)`)
  because the conditional distributions of this model are not available in
  closed form. Targets with exact full conditionals can implement the
  `conditional_target_protocol` protocol and use exact Gibbs updates.
- To use a different model, define a new target object implementing the
  `target_protocol` protocol (and the `differentiable_target_protocol`
  protocol for MALA and Hamiltonian Monte Carlo) and add it to the
  `mcmc::sampler/4` predicate. A wrong gradient silently biases the chains;
  the example tests check the gradient of the target using finite differences.
