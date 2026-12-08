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


`rdf_tests`
===========

This library implements a runner for the W3C RDF test suites
(<https://github.com/w3c/rdf-tests>), driven by their manifests, and bundles a
pinned copy of the N-Triples, N-Quads, Turtle, TriG, and RDF/XML test suites for
RDF 1.1 and RDF 1.2. The manifests (which are Turtle documents) are parsed using
the `turtle` library. The runner supports the following test types:

- positive syntax tests (the document must be parsed without errors);
- negative syntax tests (parsing the document must throw a syntax error);
- evaluation tests (the graph or dataset produced by parsing the document must
  be isomorphic to the expected graph or dataset, which is compared using the
  `rdf_isomorphism` library); the expected results of the RDF/XML tests are
  N-Triples documents;
- N-Triples and N-Quads canonicalization tests (the document produced by
  serializing the parsed statements must be equal to the expected canonical
  document).

Tests of other types are skipped.


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-tests](../../apis/library_index.html#rdf-tests)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_tests(loader)).

The library also loads the `rdf_graph`, `rdf_isomorphism`, `turtle`, `trig`,
`n_triples`, `n_quads`, and `rdf_xml` libraries.


Testing
-------

To test this library (and, indirectly, the parsers), load its `tester.lgt`
file:

	| ?- logtalk_load(rdf_tests(tester)).

The tests run the bundled test suites and check the number of passed tests.


Usage
-----

Run all the tests of a manifest (the path of the manifest file must be
absolute) and get a summary:

	| ?- rdf_tests::run('/path/to/rdf_tests/test_files/rdf12/rdf-turtle/manifest.ttl', Results),
	     rdf_tests::summary(Results, Passed, Failed, Skipped),
	     rdf_tests::failures(Results, Failures).
	Passed = 109,
	Failed = 0,
	Skipped = 0,
	Failures = [].

The `Results` list contains `Test-Outcome` pairs, where `Test` is the test IRI
and `Outcome` is `pass`, `fail(Reason)`, or `skip(Reason)`. The `tests/2` and
`run_test/2` predicates can be used to list the tests of a manifest and to run
a single test.

The relative IRIs of the test documents are resolved using the base IRI given by
the `mf:assumedTestBase` property of the manifests, as required by the
tests that check IRI resolution.


Test files
----------

The `test_files` directory contains the files of the following test suites,
copied from the `w3c/rdf-tests` repository (commit
`5d724d7c47aa213e62d396e914093b80c734fb34`, 2026-12-04), without the
`reports` directories and the archives (see also the `SOURCE.txt` file):

- `rdf11/rdf-n-triples`, `rdf11/rdf-n-quads`, `rdf11/rdf-turtle`,
  `rdf11/rdf-trig`, and `rdf11/rdf-xml` (RDF 1.1);
- `rdf12/rdf-n-triples`, `rdf12/rdf-n-quads`, `rdf12/rdf-turtle`,
  `rdf12/rdf-trig`, and `rdf12/rdf-xml` (RDF 1.2).

These test suites are distributed under both the W3C Test Suite License and the
W3C 3-clause BSD License (see the `test_files/LICENSE.md` file). The RDF 1.2
specifications are still being finalized (Working Drafts and Candidate
Recommendations), which means that the tests may change. To update the test
files, copy the new versions of the test suite directories and update the
commit hash in the `SOURCE.txt` file and in this file.


Limitations
-----------

- The manifest paths are converted to `file` IRIs by the `path_iri/2` predicate
  (and back by `iri_path/2`), which handles POSIX paths and drive letter paths
  (with either slashes or backslashes) and percent-encodes the characters not
  allowed in IRIs. Running the test suites on Windows has not been tested.
- The W3C test documents are UTF-8 encoded and the runner reads them as UTF-8
  on the backends that support selecting the encoding when opening a file
  (see the `rdf_syntax` library). The bundled test suites are therefore only
  run (by the library tests) on backends with full Unicode support (e.g.,
  they are not run on GNU Prolog and ECLiPSe).
- The test suites of other RDF-related specifications (e.g., the semantics,
  JSON-LD, and SPARQL test suites) are not supported.
- The test results are not reported using the W3C EARL vocabulary.
