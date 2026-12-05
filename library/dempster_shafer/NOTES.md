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


`dempster_shafer`
=================

Portable Dempster-Shafer belief functions using a sparse focal-element
representation. The library does not enumerate the power set of a frame.

Mass functions are opaque terms. Construct and inspect them only through the
`dempster_shafer` API. Internally, frames and focal sets use canonical ordered
lists and only non-zero focal elements are retained. This avoids the integer
width limits that make bitmask implementations non-portable.


API documentation
-----------------

Open the [../../apis/library_index.html#dempster_shafer](../../apis/library_index.html#dempster_shafer)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(dempster_shafer(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(dempster_shafer(tester)).


Constructing mass functions
---------------------------

The frame is a non-empty set of canonical ground terms. Atoms remain the
common case, while compound ground hypotheses such as variable assignments
are also supported. Focal sets and the frame are accepted in arbitrary order
and canonicalized internally:

	| ?- dempster_shafer::simple_support(
	         [a,b], 0.7, [a,b,c], M1
	     ),
	     dempster_shafer::simple_support(
	         [b,c], 0.6, [a,b,c], M2
	     ),
	     dempster_rule::combine(M1, M2, M),
	     dempster_shafer::interval([b], M, Interval).
	Interval = 0.6-0.6.

The default numeric tolerance is `1.0e-9` and can be replaced using the
`tolerance/1` option in the option-taking arity of a predicate. The effective
tolerance is stored with each mass function.

The ordinary constructors are closed-world. The unnormalized
`conjunctive_rule` produces an open-world mass function in which empty-set mass
records conflict.


Core operations
---------------

- `belief/3`
- `plausibility/3`
- `commonality/3`
- `doubt/3`
- `interval/3`
- `discount/3` and `discount/4`
- `condition/3` and `condition/4`
- `pignistic/2` and `pignistic/3`

`dempster_rule` implements normalized Dempster combination and raises
`domain_error(dempster_total_conflict, Conflict)` instead of dividing by zero.
`conjunctive_rule` implements Smets' unnormalized conjunctive rule.

Additional combination rules include `disjunctive_rule`, `yager_rule`,
`dubois_prade_rule`, and `murphy_averaging`. The
`pignistic_decision_rule` and `plausibility_decision_rule` objects implement
deterministic rankings with configurable tie and minimum-score options.

The library also provides pignistic and plausibility transforms,
generalized Hartley nonspecificity, discord, strife, aggregate uncertainty,
discounting, conditioning, frame marginalization/coarsening, vacuous
extension, Bayesian approximation, and bounded focal-element summarization.

For small explicitly bounded frames, `belief_table/3` and
`commonality_table/3` use fast subset-lattice zeta transforms. The inverse
operations `mass_from_belief/4` and `mass_from_commonality/4` use Möbius
transforms to reconstruct a closed-world mass function. Defaults bound the
frame to 12 hypotheses and the lattice to 65536 subsets; these checks occur
before powerset allocation.

Advanced policies
-----------------

- `contextual_discount/4` accepts a disjoint partition of
  `Context-Reliability` pairs. The ordinary full-frame discount is its
  single-context special case.
- `hurwicz_decision_rule` interpolates singleton belief and plausibility
  using an `optimism/1` option.
- `interval_dominance_decision_rule` returns nondominated alternatives under
  strict belief-plausibility interval dominance.
- `joussel_distance` implements the Jaccard-aligned focal-set distance
  protocol.
- `deng_rule` computes source credibility from pairwise Joussel similarities,
  averages the evidence, and applies repeated Dempster combination.
- `zhang_rule` uses the same credibility pipeline with a Deng-entropy evidence
  quantity correction.


Optional integrations
---------------------

The base loader is independent of machine-learning and symbolic-reasoning
libraries. Use the optional loaders only when required:

- `dempster_shafer_classifiers(loader)` adds concrete evidential classifier
  implementations. The bundled `evidential_knn_classifier` accepts standard
  `classification_protocols` datasets and exposes mass functions in addition
  to ordinary predictions and pignistic probabilities.
- `dempster_shafer_symbolic_adapters(loader)` adds adapters for SAT witnesses, WMC
  support values, ProbLog query distributions, and bounded exact ATMS
  probability-of-provability calculations.
- `dempster_shafer_valuation_networks(loader)` adds compact multi-variable
  valuations, join-tree construction, collect/distribute message passing,
  exact local marginals, and diagnostics.

The ATMS adapter enumerates active-assumption assignments. Its
`maximum_assignments/1` option defaults to 65536 and is enforced before the
enumeration begins.


Limitations
-----------

Mass functions use floating-point arithmetic and therefore depend on the
documented tolerance for validation, normalization, conflict, and
equivalence. Sparse focal storage avoids the power set, but repeated
combination, high-conflict policy preprocessing, or a large focal structure
can still produce substantial intermediate growth; use the provided
summarization or Bayesian approximation explicitly when bounds are needed.
The full belief/commonality lattice transforms are intentionally opt-in and
bounded; direct focal-only queries remain the default for larger frames.

Combination rules and decision criteria encode different assumptions. The
library does not select a mathematically appropriate rule automatically, and
non-associative or order-sensitive policies should be used through their
documented list-wide operations rather than arbitrary incremental folding.
Open-world measures and normalized closed-world measures are distinct and
are rejected where the selected operation requires a different world model.

