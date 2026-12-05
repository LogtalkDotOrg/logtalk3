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


`dempster_shafer_protocols`
===========================

Protocols for Dempster-Shafer mass functions, evidence combination rules, and
decision rules. The core concrete implementations are provided by the
`dempster_shafer` library; classifier and symbolic integrations are
implemented by dedicated libraries.

Mass functions are opaque terms. Protocol conformers access their frame,
focal elements, and metadata through declared predicates instead of relying
on the concrete compound-term representation.


API documentation
-----------------

Open the [../../apis/library_index.html#dempster_shafer_protocols](../../apis/library_index.html#dempster_shafer_protocols)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(dempster_shafer_protocols(loader)).


Protocols
---------

- `mass_function_protocol` defines construction, validation, accessor, and
  tolerance-aware equivalence predicates. Frames contain canonical ground
  terms, so atoms remain simple hypotheses while compound assignment
  hypotheses are also supported.
- `combination_rule_protocol` defines pairwise and list combination plus
  explicit conflict reporting.
- `decision_rule_protocol` defines ranked and selected decisions.
- `partial_decision_rule_protocol` defines interval-dominance relations and
  non-dominated alternatives.
- `evidence_distance_protocol` defines mass-function distances and
  similarities for weighted evidence rules.

Classifier-specific contracts are defined in the `dempster_shafer_classifiers`
library.

Valuation and join-tree protocols are defined in the
`dempster_shafer_valuation_networks` library because they define the
specialized factor and local-computation subsystem.

Categories
----------

- `combination_rule_common` supplies option handling and list combination;
  concrete rules only need to define the option-taking `combine/4` and
  `conflict/4` predicates.

- `decision_rule_common` supplies deterministic score ordering, tie handling,
  minimum-score rejection, and option validation.


Limitations
-----------

This umbrella library defines interfaces and reusable categories; it does not
itself implement numerical evidence algorithms, triangulation, or a
classifier. Protocol conformance establishes the public predicate contract
but does not guarantee equal accuracy, complexity, determinism, or semantic
assumptions for independent implementations.

The mass-function access contract is representation-independent at the
object level, while individual concrete rules may still target the canonical
term representation exported by `dempster_shafer`. New storage backends should
also supply an explicit provider or conversion boundary rather than relying
on another implementation's private opaque term.

