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


`trig`
======

This library implements a TriG parser and serializer. It supports RDF 1.1 TriG
and RDF 1.2 TriG (version directives, triple terms, reifying triples,
annotations, and directional language-tagged strings). The `trig` object
implements the `rdf_parser_protocol` and `rdf_serializer_protocol` protocols.
Statements are quads `q(Subject, Predicate, Object, Graph)` as defined by the
`rdf` library, where the graph is `default` for the statements in the default
graph and an IRI or blank node term for the statements in named graphs.

TriG extends Turtle with graph blocks: `{ ... }` (the default graph),
`Name { ... }`, and `GRAPH Name { ... }`, where the name is an IRI, a prefixed
name, a blank node label, or `[]`. The TriG grammar extends the Turtle grammar
(see the `turtle` library), which means that the parser supports all the
Turtle constructs inside and outside graph blocks.

The parser is tested using the W3C RDF 1.1 and RDF 1.2 TriG test suites (see
the `rdf_tests` library).


API documentation
-----------------

Open the [../../apis/library_index.html#trig](../../apis/library_index.html#trig)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(trig(loader)).

The library also loads the `turtle` and `rdf_syntax` libraries.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(trig(tester)).


Usage
-----

`trig(Representation)` selects `atom`, `chars`, or `codes` for literal
lexical forms. The non-parametric `trig` object uses atoms.

### Parsing

The sources, options, and errors are the ones defined by the
`rdf_parser_protocol` protocol (see also the `turtle` library):

	| ?- trig::parse(atom('@prefix ex: <http://example.org/> .\nex:s ex:p ex:o .\nex:g { ex:s ex:p ex:o2 }\nGRAPH [] { ex:s ex:q 1 }\n'), Quads).
	Quads = [
	    q(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o'), default),
	    q(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o2'), iri('http://example.org/g')),
	    q(iri('http://example.org/s'), iri('http://example.org/q'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), bnode(b1))
	].

Blank node labels have the scope of the whole document: the same label in
different graphs denotes the same blank node.

The list of quads returned by the `parse/2-3` predicates cannot represent named
graphs with no triples. The `parse_to/3` predicate sends the statements to a
handler object as they are found. Handler objects implementing the
`rdf_handler_protocol` protocol receive a `graph(Name)` event for each named
graph block (including the empty blocks), before the statements of the block.
Handlers that do not define the `graph/1` predicate simply do not receive the
graph events.

### Serializing

	| ?- trig::serialize(atom(Atom), [q(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o'), iri('http://example.org/g'))], [prefixes([ex-'http://example.org/'])]).
	Atom = '@prefix ex: <http://example.org/> .\n\n<http://example.org/g> {\nex:s ex:p ex:o .\n}\n'.

The statements are grouped by graph in the standard order of the graph names
(the default graph first), keeping the order of the statements of each graph.
The triples of the default graph are written first as in Turtle (triples are
also accepted and are serialized in the default graph) and the other graphs
are written as `Name { ... }` blocks using the plain (default) or the pretty
Turtle serializer for the triples of each graph, which supports the options of
the `turtle` library (`prefixes/1`, `base/1`, `pretty/1`, `directive_style/1`,
`order/1`, and `version/1`). The graph names are written using full IRIs.

The `empty_graphs(Names)` option, where `Names` is a list of IRI or blank node
terms, adds named graphs with no triples to the document so that datasets with
empty named graphs (see the `rdf_dataset` library) can be round-tripped:

	| ?- trig::serialize(atom(Atom), [q(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o'), iri('http://example.org/g'))], [empty_graphs([iri('http://example.org/empty')]), prefixes([ex-'http://example.org/'])]).
	Atom = '@prefix ex: <http://example.org/> .\n\n<http://example.org/g> {\nex:s ex:p ex:o .\n}\n<http://example.org/empty> {\n}\n'.

When using the pretty serializer, blank nodes that occur in more than one graph
(including as graph names) cannot be abbreviated as `[ ... ]` property lists or
collections (as the abbreviated blank nodes would not be shared with the other
graphs). In that case, the plain serializer is used for all the graphs.

### RDF versions

The version options and directives, and the syntax errors, are the ones of the
`turtle` library.


Limitations
-----------

- The graph blocks use the same limitations as the `turtle` library parser:
  the whole document is read into memory (a list of code points) before parsing
  and syntax errors are fatal.
- The serializer writes graph names using full IRIs (without prefixed names or
  relative IRIs) and does not indent the statements inside graph blocks.
- The serializer generates the whole document as a list of code points before
  writing it to the sink.
- The pretty serializer groups the statements of each graph separately: the
  graphs are written in the standard order of their names and a graph is never
  written more than once.
- See also the limitations of the `turtle` and `rdf_syntax` libraries.


Standards
---------

- RDF 1.1 TriG
- RDF 1.2 TriG (Working Draft)
