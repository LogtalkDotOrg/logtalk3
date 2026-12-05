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


`dempster_shafer_valuation_networks`
===================================

Optional clique-local Dempster-Shafer computations over multi-variable
factors. The library implements opaque valuations, deterministic join-tree
construction, collect/distribute message passing, exact marginals, and
bounded conversion to ordinary ground-term mass functions.

This library owns `valuation_protocol`, `valuation_combination_protocol`,
and `join_tree_protocol` in addition to their concrete implementations.


API documentation
-----------------

Open the [../../apis/library_index.html#dempster_shafer_valuation_networks](../../apis/library_index.html#dempster_shafer_valuation_networks)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(dempster_shafer_valuation_networks(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(dempster_shafer_valuation_networks(tester)).


Valuations
----------

The `dempster_shafer_valuation` object represents a clique-local factor with:

- an ordered variable scope;
- finite variable domains;
- a sparse list of Cartesian product constraints and masses;
- an explicit `contradiction` focal constraint for open-world conflict.

Combination intersects per-variable allowed sets and retains conflict as an
unnormalized mass. Projection accumulates duplicate constraints. Conversion
to an ordinary mass function is guarded by `maximum_local_assignments/1` and
uses canonical `assignment(...)` ground terms.


Join trees
----------

The `dempster_shafer_join_tree` object:

- builds a deterministic interaction graph from factor scopes;
- triangulates using min-fill, min-degree, or input-order elimination;
- constructs a maximum-separator spanning tree;
- validates the running-intersection property;
- assigns each factor to one covering clique;
- performs collect/distribute Shafer-Shenoy-style message passing using
  unnormalized conjunctive evidence;
- normalizes only the requested final marginal.

Query results can remain open-world (`conjunctive_rule`) or be Dempster-
normalized (`dempster_rule`). Diagnostics report clique and separator counts,
largest clique size, factor count, calibration state, and directed-message
count.


Scaling
-------

Only clique-local Cartesian sets are materialized. A 20-variable chain is
tested with clique size two without constructing the `2^20` joint-domain
frame. The `maximum_clique_size/1` and valuation conversion bounds fail
before unsafe local expansion.


Limitations
-----------

Local computation is exact only for supported finite valuations and uses
floating-point masses with the inherited tolerance semantics. The
triangulation order and join-tree shape are heuristic; they need not minimize
tree width, message count, or focal growth. A valid query scope must be
covered by a clique, and local conversion rejects the operation if a
configured clique or assignment bound would be exceeded.

Valuations compact Cartesian focal constraints, but arbitrary non-product
mass functions cannot always be compressed losslessly. Import rejects such
focal sets instead of silently over-approximating them. Internal messages use
unnormalized conjunctive combination, so total conflict remains explicit until
final query normalization. Focal growth is monitored but automatic pruning or
approximate valuation messages are not provided.
