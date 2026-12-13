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


`rdf_isomorphism`
=================

This library implements isomorphism checking for RDF graphs and datasets. Two
graphs (or datasets) are isomorphic when there is a bijection between their
blank nodes that maps one into the other. This is the equality used for
comparing the results of parsing RDF documents with the expected results (e.g.,
in the W3C RDF test suites) and for checking that serializing and parsing a
graph preserves it.

The library provides a single `rdf_isomorphism` object. Graphs are
represented by lists of triples (`t(Subject, Predicate, Object)`) and datasets
by lists of quads (`q(Subject, Predicate, Object, Graph)`), as returned by the
`triples/2` and `quads/2` predicates of the RDF graph and dataset stores.
Statements are handled as sets: the order of the statements and duplicated
statements are irrelevant. The `rdf_dataset` library provides predicates that
compare datasets (including the empty named graphs) using this library.


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-isomorphism](../../apis/library_index.html#rdf-isomorphism)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_isomorphism(loader)).

The library also loads the `dictionaries` and `rdf` libraries.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(rdf_isomorphism(tester)).


Algorithm
---------

The blank nodes of both sets of statements are colored jointly. The initial
color is the same for all blank nodes. The colors are then refined until the
number of colors stabilizes: the new color of a blank node is determined by
its current color and by the sorted list of statements where it occurs, with
the blank node itself and all other blank nodes abstracted by their current
colors. If the two sets of statements end up with different distributions of
colors, they are not isomorphic. If every color is used by a single blank node
of each set, the bijection is determined by the colors. Otherwise, the search
individualizes one blank node of the first set (from the smallest class of
indistinguishable blank nodes), tries in turn each blank node of the second
set with the same color, and refines the colors again. Every candidate
bijection is verified by renaming the blank nodes of the first set and
comparing the result with the second set, which means that the result is
always correct.

Statements without blank nodes are compared directly. Blank nodes in the
subject and object positions, in the graph name position of quads, and inside
triple terms (RDF 1.2) are all handled.


Usage
-----

`rdf_isomorphism(Representation)` selects `atom`, `chars`, or `codes` for literal
lexical forms. The non-parametric `rdf_isomorphism` object uses atoms.

### Checking isomorphism

The `isomorphic/2` predicate succeeds when the two lists of statements are
isomorphic:

	| ?- rdf_isomorphism::isomorphic(
	         [t(bnode(a), iri(p), iri(o1)), t(bnode(a), iri(p), iri(o2))],
	         [t(bnode(b), iri(p), iri(o2)), t(bnode(b), iri(p), iri(o1))]
	     ).
	yes

A blank node cannot be mapped to two different blank nodes:

	| ?- rdf_isomorphism::isomorphic(
	         [t(bnode(a), iri(p), iri(o1)), t(bnode(a), iri(p), iri(o2))],
	         [t(bnode(b), iri(p), iri(o1)), t(bnode(c), iri(p), iri(o2))]
	     ).
	no

### Getting the blank node bijection

The `isomorphism/3` predicate also returns the bijection as a list of
`bnode(Label1)-bnode(Label2)` pairs, sorted by the first blank node:

	| ?- rdf_isomorphism::isomorphism(
	         [t(iri('http://example.org/s'), iri('http://example.org/p'), bnode(a)), t(bnode(a), iri('http://example.org/q'), bnode(b))],
	         [t(bnode(y), iri('http://example.org/q'), bnode(x)), t(iri('http://example.org/s'), iri('http://example.org/p'), bnode(y))],
	         Bijection
	     ).
	Bijection = [bnode(a)-bnode(y), bnode(b)-bnode(x)].

When the graphs have automorphisms (e.g., indistinguishable blank nodes),
only the first bijection found is returned.

### Using graph stores

Use the `triples/2` predicate of the graph store to get the statements:

	| ?- rdf_graph::triples(Graph1, Triples1),
	     rdf_graph::triples(Graph2, Triples2),
	     rdf_isomorphism::isomorphic(Triples1, Triples2).

### Comparing literals by value

By default, literals are compared as terms, which means that literals with the
same value but different lexical forms are different. With the
`normalize_literals(true)` option, typed literals with datatypes supported by
the `xsd_datatypes` library are mapped to the literal with the canonical
lexical form (using the `canonical_literal/2` predicate of the `rdf` library)
before comparing:

	| ?- rdf_isomorphism::isomorphic(
	         [t(iri(s), iri(p), literal('01', 'http://www.w3.org/2001/XMLSchema#integer'))],
	         [t(iri(s), iri(p), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))],
	         [normalize_literals(true)]
	     ).
	true.

The `isomorphic/3` and `isomorphism/4` predicates accept this option. Literals
that are ill-typed or have other datatypes are compared as they are.

### Invalid statements

The statements must be ground and well-formed triples or quads. Otherwise an
exception is thrown:

	| ?- rdf_isomorphism::isomorphic([foo], []).
	ERROR: domain_error(rdf_statement, foo)


Notes
-----

- The color refinement plus individualization search is exponential in the
  worst case, as the graph isomorphism problem is not known to be solvable in
  polynomial time. This case only happens for graphs with large classes of
  blank nodes that cannot be distinguished by their neighborhoods (e.g.,
  highly regular graphs with many blank nodes), which is not typical of
  real-world RDF data. The common cases (blank nodes distinguished by their
  neighbors, or with few and small symmetric classes) are handled without
  backtracking.


Limitations
-----------

- The statements are compared as terms by default: this library does not check
  the lexical validity of the terms (see the `rdf` library). Two literals with
  the same value but different lexical forms are different terms unless the
  `normalize_literals(true)` option is used (which only handles the datatypes
  supported by the `xsd_datatypes` library).
- No canonical labeling is computed. See the `rdf_canonicalization` library
  for the RDFC-1.0 canonicalization algorithm.
- The two sets of statements are fully loaded in memory and the sets of
  statements are sorted as lists, which makes the library unsuitable for
  streaming comparison of very large graphs.
