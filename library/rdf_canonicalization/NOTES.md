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


`rdf_canonicalization`
======================

This library implements the W3C RDF Dataset Canonicalization algorithm
RDFC-1.0 for RDF graphs and datasets. Canonicalization deterministically
relabels the blank nodes of a dataset (as `c14n0`, `c14n1`, etc.) such that
two datasets are isomorphic (i.e., they are the same modulo the labels of the
blank nodes) if and only if their canonical forms are identical. The canonical
form is a sorted list of quads or, equivalently, a canonical N-Quads document.
Canonical forms are useful for comparing, hashing, and digitally signing RDF
datasets.

The library provides a single `rdf_canonicalization` object. Graphs are
represented by lists of triples (`t(Subject, Predicate, Object)`) and datasets
by lists of quads (`q(Subject, Predicate, Object, Graph)`), as returned by the
`triples/2` and `quads/2` predicates of the RDF graph and dataset stores and
by the RDF parsers. Triples are handled as quads in the default graph.
Statements are handled as a set: the order of the statements and duplicated
statements are irrelevant.


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-canonicalization](../../apis/library_index.html#rdf-canonicalization)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_canonicalization(loader)).

The library also loads the `types`, `dictionaries`, `hashes`, and `rdf`
libraries. As the `hashes` library only provides the SHA-2 hash functions on
backend Prolog compilers that support unbounded integer arithmetic, this
library is not available on backends with bounded integers (e.g., GNU Prolog).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(rdf_canonicalization(tester)).

The tests include the examples of the RDFC-1.0 specification and a subset of
the RDFC-1.0 tests of the W3C RDF Dataset Canonicalization test suite (see the
`test_files/SOURCE.txt` file for the repository commit and license of the
test files): evaluation tests that compare the canonical N-Quads with the
expected ones, issued identifiers map tests, a SHA-384 test, and a poison
(negative) test. Other tests check that isomorphic datasets have the same
canonical form, that canonicalization is idempotent, that the result is
isomorphic to the input (using the `rdf_isomorphism` library), the canonical
N-Quads escapes, and the error cases. The tests that require full Unicode
support are only run when the `unicode` flag is set to `full`.


Algorithm
---------

The library follows the steps of the specification
(https://www.w3.org/TR/rdf-canon/):

1. A *blank node to quads map* is created from the quads of the input dataset
   (after removing duplicated quads).
2. The *first degree hash* of each blank node is computed (Hash First Degree
   Quads): the quads where the blank node occurs are serialized in canonical
   N-Quads form with the blank node written as `_:a` and all other blank nodes
   written as `_:z`, sorted in code point order, concatenated, and hashed.
3. Blank nodes with a unique first degree hash are issued canonical identifiers
   in the order of their hashes (Issue Identifier algorithm).
4. For each first degree hash shared by several blank nodes (in hash order),
   the *N-degree hash* of each blank node without a canonical identifier is
   computed (Hash N-Degree Quads, using Hash Related Blank Node): for each
   group of related blank nodes with the same related hash, all permutations
   of the group are tried, temporary identifiers are issued, the algorithm
   recurses on the newly reached blank nodes, and the permutation with the
   shortest path (in code point order) is chosen. The blank nodes are then
   issued canonical identifiers following the order of the N-degree hashes
   and of the temporary identifiers.
5. The quads are relabeled with the canonical identifiers, serialized in
   canonical N-Quads form, and sorted in code point order of the lines.

The hash input is the UTF-8 encoding of the text to hash and the hash output is
the lowercase hexadecimal digest. The `sha256` (default) and `sha384` objects of
the `hashes` library are supported. The canonical N-Quads form follows Appendix
A of the specification: a single space between terms, no datatype for
`xsd:string` literals, the `\b`, `\t`, `\n`, `\f`, `\r`, `\"`, and `\\` escapes
in literals, `\uXXXX` escapes (with uppercase hexadecimal digits) for the other
control characters, DEL, and characters that are not XML 1.1 characters, and
all other characters written as they are. Literals are not normalized (two
literals with the same value but different lexical forms are different).

The permutations of a group of related blank nodes are generated in
lexicographic order and permutations that only differ in the order of
identical labels (which would give the same path) are not repeated.


Usage
-----

`rdf_canonicalization(Representation)` selects `atom`, `chars`, or `codes` for literal
lexical forms. The non-parametric `rdf_canonicalization` object uses atoms.

### Canonical N-Quads

The `canonical_form/2` predicate returns the canonical N-Quads document as an
atom:

	| ?- rdf_canonicalization::canonical_form(
	         [t(bnode(x), iri('http://example.org/p'), bnode(y)),
	          t(iri('http://example.org/s'), iri('http://example.org/q'), bnode(x))],
	         Text
	     ), write(Text).
	<http://example.org/s> <http://example.org/q> _:c14n1 .
	_:c14n1 <http://example.org/p> _:c14n0 .
	yes

### Canonical quads

The `canonicalize/2` predicate returns the list of quads with the blank nodes
relabeled, sorted in the same order as the canonical N-Quads lines:

	| ?- rdf_canonicalization::canonicalize(
	         [t(bnode(x), iri('http://example.org/p'), bnode(y)),
	          t(iri('http://example.org/s'), iri('http://example.org/q'), bnode(x))],
	         Canonical
	     ).
	Canonical = [
	    q(iri('http://example.org/s'), iri('http://example.org/q'), bnode(c14n1), default),
	    q(bnode(c14n1), iri('http://example.org/p'), bnode(c14n0), default)
	].

### Issued identifiers

The `issued_identifiers/2` predicate returns the issued identifiers map as a
list of `OldLabel-NewLabel` pairs of atoms, in the order of issuance:

	| ?- rdf_canonicalization::issued_identifiers(
	         [t(bnode(x), iri('http://example.org/p'), bnode(y)),
	          t(iri('http://example.org/s'), iri('http://example.org/q'), bnode(x))],
	         Pairs
	     ).
	Pairs = [y-c14n0, x-c14n1].

### Comparing datasets

Isomorphic datasets have the same canonical form, no matter the labels of
their blank nodes or the order of their statements:

	| ?- rdf_canonicalization::canonical_form(
	         [t(bnode(a), iri('http://example.org/p'), bnode(b)),
	          t(bnode(b), iri('http://example.org/p'), bnode(a)),
	          t(bnode(a), iri('http://example.org/name'), literal('A', 'http://www.w3.org/2001/XMLSchema#string'))],
	         Text1
	     ),
	     rdf_canonicalization::canonical_form(
	         [t(bnode(n2), iri('http://example.org/name'), literal('A', 'http://www.w3.org/2001/XMLSchema#string')),
	          t(bnode(n1), iri('http://example.org/p'), bnode(n2)),
	          t(bnode(n2), iri('http://example.org/p'), bnode(n1))],
	         Text2
	     ),
	     Text1 == Text2.
	yes

The canonical form of a dataset of quads (e.g., parsed from an N-Quads
document) is isomorphic to the dataset (the `rdf_isomorphism` library compares
statements as they are, so triples and quads cannot be mixed):

	| ?- n_quads::parse(file('test_files/test016-in.nq'), Quads, [bnode_labels(keep)]),
	     rdf_canonicalization::canonicalize(Quads, Canonical),
	     rdf_isomorphism::isomorphic(Quads, Canonical).
	yes

The `canonical_form/2` predicate can be used with the result of a parser to
get the canonical N-Quads document of a file:

	| ?- n_quads::parse(file('test_files/test016-in.nq'), Quads, [bnode_labels(keep)]),
	     rdf_canonicalization::canonical_form(Quads, Text), write(Text).
	<http://example.org/test> <http://example.org/vocab#A> _:c14n0 .
	<http://example.org/test> <http://example.org/vocab#B> _:c14n0 .
	<http://example.org/test> <http://example.org/vocab#embed> _:c14n0 .
	yes

### Options

The predicates with an extra argument accept the following options:

- `hash(Algorithm)`: the hash algorithm, `sha256` (default) or `sha384`. The
  canonical labels may be different for different hash algorithms:

		| ?- Diamond = [
		         t(iri('http://example.org/test'), iri('http://example.org/A'), bnode(e0)),
		         t(iri('http://example.org/test'), iri('http://example.org/B'), bnode(e1)),
		         t(bnode(e0), iri('http://example.org/next'), bnode(e2)),
		         t(bnode(e1), iri('http://example.org/next'), bnode(e2))
		     ],
		     rdf_canonicalization::issued_identifiers(Diamond, Pairs1),
		     rdf_canonicalization::issued_identifiers(Diamond, Pairs2, [hash(sha384)]).
		Pairs1 = [e1-c14n0, e0-c14n1, e2-c14n2],
		Pairs2 = [e0-c14n0, e1-c14n1, e2-c14n2].

- `poison_limit(Limit)`: the maximum number of calls to the Hash N-Degree Quads
  algorithm (including the recursive calls) when computing the N-degree hash of
  each blank node (default: 1000). When exceeded, a `resource_error(poison_limit)`
  exception is thrown. See the "Limitations" section.

		| ?- rdf_canonicalization::canonical_form(
		         [t(bnode(a), iri(p), bnode(b)), t(bnode(b), iri(p), bnode(a))],
		         _,
		         [poison_limit(1)]
		     ).
		ERROR: resource_error(poison_limit)

### Invalid statements and options

The statements must be ground and well-formed triples or quads, and the
options must be valid. Otherwise an exception is thrown:

	| ?- rdf_canonicalization::canonical_form([foo], _).
	ERROR: domain_error(rdf_statement, foo)

	| ?- rdf_canonicalization::canonical_form([], _, [hash(md5)]).
	ERROR: domain_error(option, hash(md5))


Limitations
-----------

- The RDFC-1.0 algorithm is specified for RDF 1.1 datasets. The RDF 1.2
  canonicalization specification is not final. This library handles RDF 1.2
  triple terms by treating blank nodes inside triple terms as blank nodes of
  the statement where the triple term occurs (with the position of the subject
  or object component that contains the triple term) and by serializing triple
  terms as `<<( Subject Predicate Object )>>` and directional language-tagged
  strings as `"text"@tag--dir`. The canonical labels of datasets with triple
  terms containing blank nodes may differ from the ones of future
  implementations of the RDF 1.2 version of the algorithm.
- Canonicalization is exponential in the worst case: datasets with many blank
  nodes that cannot be distinguished by their first degree information (e.g.,
  cliques) require trying all permutations of related blank nodes. The
  `poison_limit(Limit)` option bounds the number of calls to the Hash N-Degree
  Quads algorithm made for each blank node (the limit is per blank node, thus
  datasets with many blank nodes with shared first degree hashes but easy to
  distinguish are not rejected) and throws a `resource_error(poison_limit)`
  exception when exceeded. The default value is intended for typical datasets;
  increase it for datasets that are known to be safe but hard to canonicalize.
- When a dataset has automorphisms (blank nodes that cannot be distinguished
  by any means) the specification does not define which of them gets the
  lowest canonical identifier. The canonical forms are the same but the issued
  identifiers map may differ from the ones of other implementations.
- The hash functions are provided by the `hashes` library, which implements
  them in Logtalk. Canonicalizing large datasets can therefore be slow. The
  library requires backends with unbounded integer arithmetic.
- Terms are not validated (e.g., IRIs, labels, and language tags are not
  checked for lexical validity; see the `rdf` library) and literals are not
  normalized, as required by the specification. IRIs are written as they are
  in the canonical N-Quads form.
- Blank node labels in the statements are not required to be valid N-Quads
  labels but they are replaced by canonical labels in the result.


Standards
---------

- [RDF Dataset Canonicalization](https://www.w3.org/TR/rdf-canon/) (RDFC-1.0),
  W3C Recommendation
- [RDF 1.1 N-Quads](https://www.w3.org/TR/n-quads/) (canonical form of
  N-Quads, as defined in Appendix A of RDFC-1.0)
- [FIPS PUB 180-4: Secure Hash Standard](https://csrc.nist.gov/pubs/fips/180-4/upd1/final)
  (SHA-256 and SHA-384)
- [RDF Dataset Canonicalization test suite](https://w3c.github.io/rdf-canon/tests/)
