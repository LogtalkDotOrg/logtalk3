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


`jtms`
======

This library implements a single-context Justification-based Truth Maintenance
System (JTMS). It maintains ordinary nodes, assumption nodes, contradiction
nodes, IN/OUT belief status, two-list justifications, and selected supports.
A justification has an IN-list and an OUT-list: it is valid when every node in
the first list is IN and every node in the second list is OUT.


API documentation
-----------------

Open the [../../apis/library_index.html#jtms](../../apis/library_index.html#jtms)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(jtms(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(jtms(tester)).

The test suite covers premise and conditional support, OUT-list defaults,
assumption enabling and disabling, dependency propagation, grounded positive
cycles, even negative cycles, rejection of odd negative cycles, contradictions,
option-driven contradiction resolution, strict justification identity,
retraction, reconstruction, state persistence, argument errors, unfounded sets
sustained by blocked defaults, and randomized update sequences that check
stability, support validity, and support groundedness after every update.

To run the separate performance benchmark suite, load
`tester_performance.lgt` in a fresh Logtalk session:

	| ?- logtalk_load(jtms(tester_performance)).

The benchmark reports CPU time for long chains, many alternative supports,
default-revision fanout, large retraction batches, repeated duplicate
insertion, selected-support tracing, conflict fanout, and repeated
contradiction resolution. Values are diagnostic and are not test thresholds.


API and state
-------------

The `jtms` object uses functional state:

	| ?- jtms::new(S0),
	     jtms::create_assumption(bird, S0, Bird, S1),
	     jtms::create_node(flies, S1, Flies, S2),
	     jtms::justify(Flies, [Bird], [], rule, S2, S3),
	     jtms::status(Flies, S3, out),
	     jtms::enable_assumption(Bird, S3, S4),
	     jtms::status(Flies, S4, in).

Node identifiers are opaque and scoped to a state lineage. State threading
supports multiple independent JTMS instances without global counters or
backend-specific dynamic databases. Earlier states remain usable after any
update.

Ordinary and contradiction nodes start OUT. Assumption nodes also start disabled
and OUT. `enable_assumption/3` makes an assumption IN with intrinsic
`assumption` support; `disable_assumption/3` removes that support and rebuilds
grounded status throughout the state. A disabled assumption can still become IN
through an ordinary justification.

Every assumption enabling, assumption disabling, justification, and retraction
predicate also has an option-aware form with `Options` as its final argument.
The short form calls this form with `[]`. For example, `justify/6` uses the
defaults implemented by `justify/7`. The node creation predicates and `clear/2`
cannot activate a contradiction and have no option-aware form.

The first rule is an unconditional premise:

	| ?- jtms::new(S0),
	     jtms::create_node(weather_fine, S0, Fine, S1),
	     jtms::justify(Fine, [], [], fact, S1, S2),
	     jtms::support(Fine, S2, justification(Fine, [], [], fact)).

A default justification uses its OUT-list:

	| ?- jtms::new(S0),
	     jtms::create_assumption(penguin, S0, Penguin, S1),
	     jtms::create_node(flies, S1, Flies, S2),
	     jtms::justify(Flies, [], [Penguin], default_bird_flies, S2, S3),
	     jtms::in(Flies, S3),
	     jtms::enable_assumption(Penguin, S3, S4),
	     jtms::out(Flies, S4).

Every IN node has one selected current support. The support is either
`assumption` for an enabled assumption or a stored justification. `support/3` returns the
selected support only for IN nodes. `why/3` returns every direct stored
justification for a node in insertion order, including invalid justifications.
`valid/2` tests whether a complete justification term currently has valid IN-
and OUT-list conditions.


Justifications and identity
---------------------------

Justifications are represented by
`justification(Consequent, InNodes, OutNodes, Info)`. The IN-list and OUT-list
are each sorted and deduplicated. The same node cannot occur in both lists.
Every referenced node must be known when a justification is added. Unbound
or malformed node arguments (including node lists and justification targets)
throw an instantiation or type error; well-formed but unknown nodes make the
update fail.

The complete justification term, including `Info`, is matched using strict
term identity (`==/2`). Variables are therefore not used as wildcard targets.
Distinct rules whose `Info` terms later become identical remain as separate
stored occurrences and can be handled by the batch retraction predicate.

Duplicate insertion is suppressed if the complete canonical term is already
stored. Missing targets and repeated batch requests have no additional effect.
Stored justifications and `why/3` retain insertion order.


Truth maintenance and supports
------------------------------

Status changes propagate through reverse dependency indexes for IN-list and
OUT-list references. An ordinary node is IN when at least one stored
justification is valid and does not depend on the node itself, and the node is
OUT otherwise. A justification depends on the node itself when following the
selected supports of its IN-list nodes reaches the node. When several
justifications are eligible, the first one in insertion order is selected as the
current support. Selected supports are therefore always acyclic and every IN
node is grounded in enabled assumptions or in justifications with empty
IN-lists.

Unsupported positive cycles remain OUT:

	| ?- jtms::new(S0),
	     jtms::create_node(a, S0, A, S1),
	     jtms::create_node(b, S1, B, S2),
	     jtms::justify(A, [B], [], a_from_b, S2, S3),
	     jtms::justify(B, [A], [], b_from_a, S3, S4),
	     jtms::out(A, S4),
	     jtms::out(B, S4).

Adding an independent support grounds and propagates through such a cycle.
Removing that support rebuilds grounded status so that the cycle does not
retain stale belief. The same applies to cycles that were previously sustained
through a default: when an OUT-list node blocks the default, a node that is only
supported by a cycle through itself becomes OUT.

Nonmonotonic OUT-list dependencies are propagated in both directions. For
example, enabling a blocker changes a previously valid default to OUT; disabling
the blocker restores it to IN. Worklist evaluation is deterministic by node
identifier and insertion order.

Cycles with an odd number of OUT-list dependencies are rejected when inserted.
Such a structural cycle has no stable Boolean assignment under the JTMS
equations. Even negative cycles are accepted when the resulting context is
stable. Oscillating revision detected by the worklist also fails the update
without changing the input state.


Options
-------

Every state update that can activate a contradiction has an option-aware form
whose final argument is an options list. The short predicate form delegates to
the option-aware form with the default empty options list. The supported
options are:

- `auto_resolve(Boolean)` controls whether an option-aware update resolves
  active contradictions before returning. The default is
  `auto_resolve(false)`. With `auto_resolve(true)`, resolution continues until
  the state is consistent or the configured limit/unresolved policy applies.
- `resolution_policy(Policy)` selects the enabled assumption to retract from an
  active contradiction's selected support graph. The default policy is
  `newest_enabled`, which uses assumption enablement order:

  - `newest_enabled` selects the most recently enabled candidate;
  - `oldest_enabled` selects the least recently enabled candidate;
  - `lowest_id` selects the candidate with the lowest node identifier;
  - `highest_id` selects the candidate with the highest node identifier;
  - `preferred(Assumptions)` selects the first listed assumption that is also
    a candidate. Resolution fails (or is ignored when configured) if none is
    a candidate.

- `resolution_limit(Limit)` sets the maximum number of contradiction
  resolutions performed by one call that can repeat resolution. The default
  is `resolution_limit(32)`. `Limit` must be a non-negative integer.
- `on_unresolved(Policy)` controls what happens when no selected assumption can
  be retracted or when the resolution limit is reached. The default is
  `on_unresolved(fail)`, which makes the predicate fail and leaves the input
  state usable. `on_unresolved(ignore)` instead returns the last rebuilt state
  even when a contradiction remains.

Options are represented using the `options` library conventions. Invalid
option lists and option values throw the documented instantiation, type, or
domain errors. When an option is repeated, the first occurrence takes
precedence.


Contradictions
-------------

A contradiction node is created with `create_contradiction/4` and otherwise
uses ordinary JTMS justification and status rules. `consistent/1` is false
while any contradiction node is IN:

	| ?- jtms::new(S0),
	     jtms::create_node(a, S0, A, S1),
	     jtms::create_contradiction(false, S1, Bottom, S2),
	     jtms::justify(A, [], [], premise, S2, S3),
	     jtms::justify(Bottom, [A], [], conflict, S3, S4),
	     \+ jtms::consistent(S4).

The short predicate forms do not resolve contradictions automatically.
The option-aware forms accept `auto_resolve(true)` to perform minimal
dependency-directed backtracking after an update. A contradiction can also be
resolved explicitly:

	| ?- jtms::new(S0),
	     jtms::create_assumption(a, S0, A, S1),
	     jtms::enable_assumption(A, S1, S2),
	     jtms::create_contradiction(false, S2, Bottom, S3),
	     jtms::justify(Bottom, [A], [], conflict, S3, S4),
	     jtms::contradiction_assumptions(Bottom, S4, [A]),
	     jtms::resolve_contradiction(
	         Bottom,
	         S4,
	         S5,
	         [resolution_policy(newest_enabled)]
	     ),
	     jtms::out(A, S5),
	     jtms::consistent(S5).

`contradiction_assumptions/3` follows the selected support graph from an active
contradiction through IN-list nodes and returns its enabled assumptions. As
selected supports are acyclic, positive cycles never hide the assumptions that
ground the contradiction. The
OUT-list conditions explain why a justification is valid but do not identify
an enabled assumption to retract. The available policies are
`newest_enabled` (the default), `oldest_enabled`, `lowest_id`, `highest_id`,
and `preferred(Assumptions)`. Enablement order is threaded in the functional
state; re-enabling an assumption makes it the newest choice again.

`resolve_contradiction/4` disables one selected assumption and leaves any
remaining contradictions for the caller. `resolve_contradictions/3` and
`auto_resolve(true)` repeat in contradiction node-ID order. The
`resolution_limit/1` option bounds this loop (the default is 32).
`on_unresolved(fail)` is the default; `on_unresolved(ignore)` returns the last
rebuilt state even if a contradiction remains. Resolution fails when the
selected support has no enabled assumption, as with an unconditional
contradiction or a default whose blocking node is simply OUT.

This policy does not learn or store nogoods. Enabling an assumption again can
recreate the contradiction, at which point another explicit or automatic
resolution pass is required.


Retraction
----------

`retract_justification/6` removes one matching occurrence of a canonical
justification. It matches the complete term by strict identity and removes the
most recently added occurrence if variable aliasing has made multiple stored
rules identical.

`retract_justifications/3` removes every matching occurrence in one pass.
`retract_node/3` and `retract_nodes/3` remove the requested nodes and all
justifications that use them as consequent or antecedent. Other nodes are
retained, even if they lose all support. `retract_batch/4` combines node and
justification targets and rebuilds derived state at most once. The option-aware
forms (`retract_justification/7`, `retract_justifications/4`,
`retract_node/4`, `retract_nodes/4`, and `retract_batch/5`) accept the same
automatic resolution options as updates.

Missing and duplicate targets are ignored. If no effective target exists, the
input state is returned unchanged. Removed identifiers are not reused in a
descendant state. `clear/2` starts a new state with `node(0)` as the next
identifier.

Effective removals rebuild all statuses and supports from surviving enabled
assumptions and stored justifications. This grounds positive cycles again,
restores defaults invalidated by blockers, and discards stale reverse
dependency entries. Additions remain incremental unless an IN-to-OUT
transition requires a rebuild to guarantee grounded support.


Limitations
-----------

- The library maintains one deterministic JTMS context. It does not enumerate
  contexts or stable models.
- Contradiction resolution is a minimal selected-support policy. It does not
  learn nogoods, enumerate alternative support policies, or remember a prior
  retraction.
- Even negative cycles with more than one stable assignment can make the
  worklist oscillate when an update changes which assignment applies (for
  example, disabling an assumption that currently decides the cycle). Such an
  update fails and leaves the input state unchanged instead of choosing one of
  the assignments.
- Odd nonmonotonic dependency cycles are rejected. Applications requiring
  arbitrary cyclic stable-model selection should use or implement a suitable
  nonmonotonic reasoning system.
- Support selection and reverse dependency collections use functional
  AVL-tree dictionary and list operations over threaded state. Large fanout,
  many alternative justifications, and frequent effective retractions can
  require substantial propagation or full reconstruction work.
- Node identifiers are local to a state lineage. Equal identifiers in
  independently created states must not be mixed.
