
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


`metropolis_hastings_sampler`
=============================

This library implements the Metropolis-Hastings family of Markov chain Monte
Carlo (MCMC) samplers for drawing samples from complex, typically
unnormalized, target distributions such as Bayesian posteriors. It provides
the parametric object `metropolis_hastings_sampler(Target, Random)` where
`Target` is an object implementing the `target_protocol` protocol from the
`sampling_protocols` library and `Random` is one of the random number
generator objects supported by the `random` library. A convenience object
`metropolis_hastings_sampler(Target)` is also provided using the Xoshiro128++
random number generator (`fast_random(xoshiro128pp)`).

Supported transition kernels (selected using the `kernel(Kernel)` option):

- `random_walk` (default) - symmetric noise added to the current state. The
  noise distribution is selected using the `proposal_distribution(Distribution)`
  option: `normal` (default), `uniform` (uniform in `[-Scale, Scale]`), or
  `student_t(DegreesOfFreedom)` (heavy-tailed).
- `independent` - proposals drawn independently of the current state from a
  normal distribution centered at the `proposal_center(Center)` option (by
  default the initial state).
- `mala` - Metropolis-adjusted Langevin algorithm. Requires a target also
  implementing the `differentiable_target_protocol` protocol.

Custom (possibly asymmetric) proposals can be defined using objects
implementing the `proposal_protocol` protocol and selected using the
`proposal(Object)` option, which overrides the `kernel(Kernel)` option. Use
them e.g. for discrete targets.

The proposal scale is set using the `step_size(StepSize)` option, which is
either a positive number or a list of positive numbers (one per state
coordinate; default: `1.0`). It is the standard deviation of the normal noise
(or the half-width of the uniform noise) for the random walk and independent
kernels, and the Langevin step for the MALA kernel. Common options
(`samples/1`, `burn_in/1`, `thinning/1`, and `seed/1`) are described in the
`sampling_protocols` library documentation. Use the `seed(Seed)` option to get
reproducible chains.
Proposals for which the target log-density fails or is the atom
`negative_infinity` are rejected, which allows targets with bounded support.
The initial state must be inside the support of the target.
The accept step reuses `maybe/1` from the random number generator object.

The sampler interface is the `sampler_protocol` protocol: `sample/2-3` for
complete chains, `sample_chains/3` for multiple chains (e.g. to compute the
split R-hat convergence diagnostic), and `start/3` plus `next_sample/3` for
incremental chains. Chain diagnostics (acceptance rate, effective sample size,
Monte Carlo standard error, and split R-hat) are available using the
`summary/2` and `acceptance_rate/2` predicates and the `chain_diagnostics`
object.


API documentation
-----------------

Open the [../../apis/library_index.html#metropolis-hastings-sampler](../../apis/library_index.html#metropolis-hastings-sampler)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(metropolis_hastings_sampler(loader)).


Testing
-------

To test this library predicates, load the `tester.lgt` file:

	| ?- logtalk_load(metropolis_hastings_sampler(tester)).


Usage
-----

Define a target object. Its `log_density/2` predicate receives a state (a
list of numbers) and computes the unnormalized log-density (here, a standard
normal in two dimensions):

	:- object(my_target,
		implements(target_protocol)).

		log_density([X, Y], LogDensity) :-
			LogDensity is -0.5 * (X*X + Y*Y).

	:- end_object.

Draw samples using a random walk kernel with a reproducible seed:

	| ?- metropolis_hastings_sampler(my_target)::sample(
	         [0.0, 0.0], Chain,
	         [samples(2000), burn_in(500), step_size(1.5), seed(42)]
	     ).

Inspect the chain:

	| ?- metropolis_hastings_sampler(my_target)::sample([0.0, 0.0], Chain, [seed(42)]),
	     metropolis_hastings_sampler(my_target)::acceptance_rate(Chain, Rate),
	     metropolis_hastings_sampler(my_target)::summary(Chain, Summary).

	| ?- metropolis_hastings_sampler(my_target)::sample([0.0, 0.0], Chain, [seed(42)]),
	     metropolis_hastings_sampler(my_target)::print_chain(Chain).

Use the Metropolis-adjusted Langevin algorithm with a target that also
implements the `differentiable_target_protocol` protocol:

	| ?- metropolis_hastings_sampler(my_differentiable_target)::sample(
	         [0.0, 0.0], Chain, [kernel(mala), step_size(0.5)]
	     ).

Run multiple chains from over-dispersed initial states and compute the split
R-hat convergence diagnostic of every coordinate:

	| ?- metropolis_hastings_sampler(my_target)::sample_chains(
	         [[-5.0, 0.0], [0.0, 0.0], [5.0, 0.0]], Chains,
	         [samples(1000), seed(1)]
	     ),
	     findall(
	         Samples,
	         (list::member(Chain, Chains), metropolis_hastings_sampler(my_target)::samples(Chain, Samples)),
	         ChainsSamples
	     ),
	     chain_diagnostics::split_r_hats(ChainsSamples, RHats).


Limitations
-----------

- The proposal scale is fixed for the whole run. Poorly scaled proposals lead
  to low acceptance rates or highly autocorrelated chains. Use the
  `adaptive_metropolis_sampler` library for automatic tuning.
- The random walk and independent kernels use diagonal proposal scales; there
  is no support for correlated proposals or for a mass matrix in the MALA
  kernel. The independent kernel only supports a normal proposal.
- The `student_t(DegreesOfFreedom)` proposal noise requires an integer number
  of degrees of freedom.
- The MALA kernel requires the target to provide the log-density gradient;
  there are no automatic derivatives.
- Targets with discrete (integer) states need a custom proposal that keeps
  the proposed states inside the support; the built-in kernels propose
  real-valued states.
- Random walk kernels may mix poorly between well separated modes of
  multimodal targets, and the initial state must be inside the support of the
  target.
- The `seed(S)` option requires a random number generator object providing
  the `randomize/1` predicate. See also the limitations of the
  `sampling_protocols` library.
