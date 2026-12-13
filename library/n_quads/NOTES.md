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


`n_quads`
=========

This library implements an N-Quads parser and serializer. It supports RDF 1.1
N-Quads and RDF 1.2 N-Quads (the `VERSION` directive, triple terms, and
directional language-tagged strings). The `n_quads` object implements the
`rdf_parser_protocol` and `rdf_serializer_protocol` protocols. Statements are
quads `q(Subject, Predicate, Object, Graph)` where the graph is `default` for
statements without a graph label, or an IRI or blank node term.

The library reuses the document grammar of the `n_triples` library. The
parser is tested using the W3C RDF 1.1 and RDF 1.2 N-Quads test suites (see
the `rdf_tests` library).


API documentation
-----------------

Open the [../../apis/library_index.html#n-quads](../../apis/library_index.html#n-quads)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(n_quads(loader)).

The library also loads the `n_triples` and `rdf_syntax` libraries.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(n_quads(tester)).


Usage
-----

`n_quads(Representation)` selects `atom`, `chars`, or `codes` for literal
lexical forms. The non-parametric `n_quads` object uses atoms.

The usage is the same as for the `n_triples` library. The options and sources
are the ones defined by the `rdf_parser_protocol` and `rdf_serializer_protocol`
protocols:

	| ?- n_quads::parse(atom('<http://example.org/s> <http://example.org/p> <http://example.org/o> <http://example.org/g> .\n'), Quads).
	Quads = [q(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o'), iri('http://example.org/g'))].

The graph label is optional and quads without it are in the default graph.
Blank node labels have the scope of the whole document, i.e., the same label
in different graphs denotes the same blank node. The serializer also accepts
triples (written as quads in the default graph).

Lists of quads can be loaded into datasets using the `rdf_dataset` library:

	| ?- n_quads::parse(file('data.nq'), Quads), rdf_dataset::new(Quads, Dataset).


Limitations
-----------

- See the limitations of the `n_triples` and `rdf_syntax` libraries.
