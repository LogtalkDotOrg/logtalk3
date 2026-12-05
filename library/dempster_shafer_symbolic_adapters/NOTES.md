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


`dempster_shafer_symbolic_adapters`
===================================

Optional adapters connecting Dempster-Shafer mass functions with symbolic
reasoning and probabilistic inference results.


API documentation
-----------------

Open the [../../apis/library_index.html#dempster_shafer_symbolic_adapters](../../apis/library_index.html#dempster_shafer_symbolic_adapters)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(dempster_shafer_symbolic_adapters(loader)).

The `loader.lgt` file loads all adapters, which is not common in practice.
Typically, an application will only load the adapters it requires.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(dempster_shafer_symbolic_adapters(tester)).


Adapters
--------

This library currently provides adapters for the `atms`, `problog`, `sat`, and
`wmc` libraries:

- `dempster_shafer_atms_adapter` for bounded exact ATMS
  probability-of-provability calculations;
- `dempster_shafer_sat_adapter` for SAT witness conversion;
- `dempster_shafer_wmc_adapter` for WMC result values as simple support;
- `dempster_shafer_problog_adapter` for ProbLog query distributions as
  Bayesian mass functions.

Loading an adapter must be preceded by loading the backend library. For
example, load `atms(loader)` before calling using `dempster_shafer_atms_adapter`.


Limitations
-----------

These adapters consume already-collected backend results; they do not execute
ATMS justifications, SAT/WMC solvers, or ProbLog programs. The corresponding
backend library must be loaded before its adapter is called. The shared loader
defines the adapter objects but deliberately does not load all four backend
libraries.

Conversions are boundary mappings, not semantic inference engines. The SAT
adapter interprets the witness literals as a supplied focal hypothesis, the
WMC adapter expects a normalized value suitable for a unit support mass, and
the ProbLog adapter requires a mutually exclusive atomic query distribution
whose probabilities sum to one. The ATMS bridge is exact only within the
configured assignment bound and scales exponentially with the number of
assumptions.
