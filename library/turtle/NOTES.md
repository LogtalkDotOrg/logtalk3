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


`turtle`
========

This library implements a Turtle parser and serializer. It supports RDF 1.1
Turtle and RDF 1.2 Turtle (version directives, triple terms, reifying triples,
annotations, and directional language-tagged strings). The `turtle` object
implements the `rdf_parser_protocol` and `rdf_serializer_protocol` protocols.
Statements are triples `t(Subject, Predicate, Object)` as defined by the `rdf`
library.

The parser is tested using the W3C RDF 1.1 and RDF 1.2 Turtle test suites (see
the `rdf_tests` library).


API documentation
-----------------

Open the [../../apis/library_index.html#turtle](../../apis/library_index.html#turtle)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(turtle(loader)).

The library also loads the `rdf_syntax` library.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(turtle(tester)).


Usage
-----

`turtle(Representation)` selects `atom`, `chars`, or `codes` for literal
lexical forms. The non-parametric `turtle` object uses atoms.

### Parsing

The sources, options, and errors are the ones defined by the
`rdf_parser_protocol` protocol (see also the `n_triples` library):

	| ?- turtle::parse(atom('@prefix ex: <http://example.org/> .\nex:s a ex:C ; ex:p 1, "x"@en ; ex:q [ ex:r ex:o ] .\n'), Triples).
	Triples = [
	    t(iri('http://example.org/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://example.org/C')),
	    t(iri('http://example.org/s'), iri('http://example.org/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')),
	    t(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(x, en)),
	    t(bnode(b1), iri('http://example.org/r'), iri('http://example.org/o')),
	    t(iri('http://example.org/s'), iri('http://example.org/q'), bnode(b1))
	].

Relative IRIs are resolved using the base IRI set by `@base` and `BASE`
directives or by the `base/1` option (as per RFC 3986 section 5.2, without
normalization). When using the `parse_to/3` predicate, the handler also
receives `base/1` and `prefix/2` events for these directives. The
`@prefix`, `@base`, and `@version` directives are case-sensitive and end with
a full stop. The SPARQL-style `PREFIX`, `BASE`, and `VERSION` directives are
case-insensitive and do not.

RDF 1.2 reifying triples and annotations are expanded into explicit
`rdf:reifies` statements whose object is a triple term:

	| ?- turtle::parse(atom('@prefix : <http://example.org/> .\n:s :p :o ~ :r {| :q 1 |} .\n'), Triples).
	Triples = [
	    t(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o')),
	    t(iri('http://example.org/r'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o'))),
	    t(iri('http://example.org/r'), iri('http://example.org/q'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))
	].

The effective version is the one set using the `version/1` option or, when
`auto`, the one declared by the last version directive (`"1.1"`, `"1.2"`, or
`"1.2-basic"`). With version `'1.1'`, the RDF 1.2 constructs are syntax errors.
With version `'1.2-basic'`, triple terms, reifying triples, and annotations are
syntax errors.

### Serializing

By default, the serializer writes the statements in the given order (or sorted
using the `order(sorted)` option), one per line, using full IRIs. With the
`prefixes/1` option, prefix declarations are written and IRIs are abbreviated
(local names are written using the escapes of the Turtle `PN_LOCAL` production
whenever possible). With the `base/1` option, a base declaration is written and
IRIs are relativized when possible:

	| ?- turtle::serialize(atom(Atom), [t(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o'))], [prefixes([ex-'http://example.org/'])]).
	Atom = '@prefix ex: <http://example.org/> .\n\nex:s ex:p ex:o .\n'.

By default, the prefix and base declarations use the Turtle style (`@prefix`
and `@base`, ending with a full stop). Use the `directive_style(sparql)` option
to write them using the SPARQL style (`PREFIX` and `BASE`):

	| ?- turtle::serialize(atom(Atom), [t(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o'))], [prefixes([ex-'http://example.org/']), directive_style(sparql)]).
	Atom = 'PREFIX ex: <http://example.org/>\n\nex:s ex:p ex:o .\n'.

With the `pretty(true)` option, the statements are grouped by subject and
predicate, `rdf:type` is written as `a`, numbers and booleans are written
without quotes, strings with line breaks are written as long strings
(`"""..."""`), blank nodes that occur exactly once as an object (and not in a
triple term) are written as `[ ... ]` property lists, and well-formed
collections are written as `( ... )`:

	| ?- turtle::serialize(atom(Atom), Triples, [pretty(true), prefixes([ex-'http://example.org/'])]).
	@prefix ex: <http://example.org/> .

	ex:s a ex:C ;
	    ex:p 1, "x"@en ;
	    ex:q [ ex:r ex:o ] ;
	    ex:l ( 1 2 ) .

In pretty mode, the reifying statements (`rdf:reifies`) of asserted triples are
also written using the RDF 1.2 annotation syntax: `~ Reifier` for reifiers
that are IRIs or blank nodes with other uses, `{| ... |}` annotation blocks
for blank node reifiers that reify a single triple and occur nowhere else (a
bare `~` when they have no other statements):

	| ?- Reifies = iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'),
	     S = iri('http://example.org/s'), P = iri('http://example.org/p'), O = iri('http://example.org/o'),
	     turtle::serialize(atom(Atom), [t(S, P, O), t(bnode(r), Reifies, triple_term(S, P, O)), t(bnode(r), iri('http://example.org/q'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], [pretty(true), prefixes([ex-'http://example.org/'])]).
	Atom = '@prefix ex: <http://example.org/> .\n\nex:s ex:p ex:o {| ex:q 1 |} .\n'.

The `version('1.2')` option adds a version directive.

The other reifying statements are written using the reifying triple syntax as
the subject when the reifier has other statements (omitting the reifier when it
is a blank node used nowhere else):

	| ?- Reifies = iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'),
	     S = iri('http://example.org/s'), P = iri('http://example.org/p'), O = iri('http://example.org/o'),
	     turtle::serialize(atom(Atom), [t(bnode(r), Reifies, triple_term(S, P, O)), t(bnode(r), iri('http://example.org/q'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], [pretty(true), prefixes([ex-'http://example.org/'])]).
	Atom = '@prefix ex: <http://example.org/> .\n\n<< ex:s ex:p ex:o >> ex:q 1 .\n'.


Serializer notes
----------------

- Blank nodes that cannot be abbreviated (e.g., because they are in cycles or
  occur more than once) are written using the `_:label` syntax.
- Local names that cannot be written using the escapes of the `PN_LOCAL`
  production (e.g., local names with spaces, which are not valid in IRIs) are
  not abbreviated: the IRIs are written in full.
- The numeric and boolean abbreviations are only used for lexical forms that
  match the Turtle numeric and boolean tokens exactly (other lexical forms are
  written using the quoted form with the datatype).


Limitations
-----------

- The pretty serializer writes reifying statements using the annotation syntax
  (`~ Reifier` and `{| ... |}`) only when the reified triple is also
  asserted (and not about `rdf:first` and `rdf:rest` triples); the other
  reifying statements are written using the reifying triple syntax
  (`<< s p o ~ r >>`) only as the subject of the statements of the reifier and
  only for the first reifying statement of the reifier. Reifiers with no other
  statements (and reifiers that are inlined as `[ ... ]` property lists) are
  written as explicit `rdf:reifies` triples.
- The pretty serializer does not wrap long lines.
- The parser does not normalize IRIs or literals and does not check that
  prefixed names expand to valid IRIs when the `validate_iris(false)` option is
  used.
- See also the limitations of the `rdf_syntax` library.
