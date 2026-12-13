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


`n_triples`
===========

This library implements an N-Triples parser and serializer. It supports RDF
1.1 N-Triples and RDF 1.2 N-Triples (the `VERSION` directive, triple terms,
and directional language-tagged strings). The `n_triples` object implements the
`rdf_parser_protocol` and `rdf_serializer_protocol` protocols. Statements are
triples `t(Subject, Predicate, Object)` as defined by the `rdf` library.

The parser is tested using the W3C RDF 1.1 and RDF 1.2 N-Triples test suites
(see the `rdf_tests` library).


API documentation
-----------------

Open the [../../apis/library_index.html#n-triples](../../apis/library_index.html#n-triples)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(n_triples(loader)).

The library also loads the `rdf_syntax` library.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(n_triples(tester)).


Usage
-----

`n_triples(Representation)` selects `atom`, `chars`, or `codes` for literal
lexical forms. The non-parametric `n_triples` object uses atoms.

### Parsing

Documents can be parsed from files, streams, and lists of codes, characters,
or atoms (using `file(Path)`, `stream(Stream)`, `codes(Codes)`,
`chars(Chars)`, and `atom(Atom)` sources):

	| ?- n_triples::parse(atom('<http://example.org/s> <http://example.org/p> "hello"@en .\n_:b <http://example.org/p> <http://example.org/o> .\n'), Triples).
	Triples = [
	    t(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(hello, en)),
	    t(bnode(b1), iri('http://example.org/p'), iri('http://example.org/o'))
	].

The `parse/3` predicate accepts the options described in the
`rdf_parser_protocol` protocol: `version/1`, `bnode_prefix/1`,
`bnode_labels/1`, `validate_iris/1`, and `validate_datatypes/1` (the `base/1`
option is accepted but not used as N-Triples does not resolve relative IRIs).
Syntax errors are reported with the line and column:

	| ?- n_triples::parse(atom('<http://example.org/s> <http://example.org/p>\n'), Triples).
	ERROR: syntax_error(rdf(1, 46, expected an object))

Large documents can be processed without building the list of statements by
using the `parse_to/3` predicate with a handler object implementing the
`rdf_handler_protocol` protocol. When parsing files and streams, the
documents are read and parsed one line at a time, which allows processing
documents larger than the available memory. Likewise, the serializer writes
files and streams in chunks of statements.

### Serializing

	| ?- n_triples::serialize(atom(Atom), [t(bnode(b1), iri('http://example.org/p'), lang_literal(hello, en))]).
	Atom = '_:b1 <http://example.org/p> "hello"@en .\n'.

The statements are written in the given order, one per line (or sorted when
using the `order(sorted)` option), using the canonical form of N-Triples. The
`version('1.2')` option adds a version directive. By default, the output is
valid RDF 1.1 N-Triples unless the statements use triple terms or directional
language-tagged strings. Triples in the default graph (`q/4` terms with the
`default` graph) are also accepted; quads in named graphs are not (see the
`n_quads` library).

### RDF versions

The effective version is the one set using the `version/1` option or, when
`auto`, the one declared by the last `VERSION` directive of the document
(`"1.1"`, `"1.2"`, or `"1.2-basic"`). With version `'1.1'`, triple terms and
directional language-tagged strings are syntax errors. With version
`'1.2-basic'`, triple terms are syntax errors.


Syntax notes
------------

- The old RDF-star syntax extensions (`<< s p o >>` triples as subjects and
  objects) are not supported in N-Triples (they were replaced by triple terms
  in RDF 1.2).
- Unicode surrogates and numeric escape sequences denoting them are errors, as
  required by the specification.
- IRIs are validated as per RFC 3987 using the `iri` library, which means that
  IRIs without a scheme (relative IRIs) are syntax errors, as required by the
  specification. Use the `validate_iris(false)` option to accept any IRI that
  is syntactically valid in N-Triples.


Limitations
-----------

- See the limitations of the `rdf_syntax` library.
