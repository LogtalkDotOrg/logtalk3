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


`rdf_xml`
=========

This library implements an RDF/XML parser. It supports the RDF 1.1 XML Syntax
(all the node element and property element forms, `rdf:parseType` values,
`rdf:li`, `rdf:ID` reification, `xml:base`, `xml:lang`, and `rdf:datatype`) and
the RDF 1.2 XML Syntax (triple terms using `rdf:parseType="Triple"`,
annotations using `rdf:annotation` and `rdf:annotationNodeID`, directional
language-tagged strings using `its:dir`, and version announcements using
`rdf:version`). The `rdf_xml` object implements the `rdf_parser_protocol`
protocol. Statements are triples `t(Subject, Predicate, Object)` as defined by
the `rdf` library. There is currently no serializer.

The parser is tested using the W3C RDF 1.1 and RDF 1.2 RDF/XML test suites (see
the `rdf_tests` library). The RDF 1.2 XML Syntax is still a Working Draft (25
October 2026), which means that the behavior of the RDF 1.2 constructs may
change before the specification is finalized.


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-xml](../../apis/library_index.html#rdf-xml)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_xml(loader)).

The library also loads the `rdf_syntax` library.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(rdf_xml(tester)).


Usage
-----

`rdf_xml(Representation)` selects `atom`, `chars`, or `codes` for literal
lexical forms. The non-parametric `rdf_xml` object uses atoms.

The sources, options, and errors are the ones defined by the
`rdf_parser_protocol` protocol (see also the `turtle` library):

	| ?- rdf_xml::parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://example.org/">\n  <ex:Person rdf:about="http://example.org/alice">\n    <ex:name xml:lang="en">Alice</ex:name>\n    <ex:knows rdf:resource="http://example.org/bob"/>\n  </ex:Person>\n</rdf:RDF>'), Triples).
	Triples = [
	    t(iri('http://example.org/alice'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://example.org/Person')),
	    t(iri('http://example.org/alice'), iri('http://example.org/name'), lang_literal('Alice', en)),
	    t(iri('http://example.org/alice'), iri('http://example.org/knows'), iri('http://example.org/bob'))
	].

Relative IRIs are resolved using the `xml:base` attributes and the `base/1`
option, which sets the base IRI of the document (as per RFC 3986 section 5.2,
without normalization). Relative IRIs with no base IRI are syntax errors unless
the `validate_iris(false)` option is used. Syntax errors, including the
well-formedness errors of the XML document, are reported as
`syntax_error(rdf(Line, Column, Message))` errors. When using the `parse_to/3`
predicate, the handler receives the statements after the whole document is
read.

### RDF versions

The effective version is the one set using the `version/1` option or, when
`auto` (default), the one announced by the `rdf:version` attribute of the
nearest enclosing element (RDF 1.1 when there is no announcement). The
supported values are `'1.1'`, `'1.2'`, and `'1.2-basic'`. The handling of the
RDF 1.2 constructs follows the specification and the W3C tests:

- Annotations (`rdf:annotation` and `rdf:annotationNodeID`) are expanded into
  `rdf:reifies` statements whose object is a triple term. They are accepted
  unless the version is `'1.1'` or `'1.2-basic'`.
- Triple terms (`rdf:parseType="Triple"`) require version `'1.2'`: the property
  element is ignored when the version is not announced and is a syntax error
  when the version is `'1.1'` or `'1.2-basic'`.
- The `its:dir` attribute is only recognized when the version is `'1.2'` or
  `'1.2-basic'`; the direction is only used for literals with a language tag.

For example:

	| ?- rdf_xml::parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://example.org/" rdf:version="1.2"><rdf:Description rdf:about="http://example.org/s"><ex:p rdf:annotation="http://example.org/r">v</ex:p></rdf:Description></rdf:RDF>'), Triples).
	Triples = [
	    t(iri('http://example.org/s'), iri('http://example.org/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string')),
	    t(iri('http://example.org/r'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://example.org/s'), iri('http://example.org/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string')))
	].

### XML literals

The lexical form of the literals of `rdf:parseType="Literal"` property
elements (and of any other `rdf:parseType` value) is the exclusive XML
canonical form (without comments) of the content of the element, with the
`rdf:XMLLiteral` datatype.


Limitations
-----------

- The parser reads the whole document into a tree before translating it into
  triples; the memory used is proportional to the size of the document.
- The XML reader supports the subset of XML required by RDF/XML: UTF-8 (or
  US-ASCII) documents, namespaces, character and predefined entity
  references, CDATA sections, comments, processing instructions, and DOCTYPE
  declarations whose internal subset declares general internal entities
  (limited to 10000 expansions). Other declarations in the internal subset are
  skipped (e.g., attribute defaults are not applied). External entities,
  parameter entities, and external DTD subsets are not supported, and the
  documents are not validated.
- The positions of the errors found after the expansion of an entity are not
  accurate.
- Unicode normalization (NFC) of the literals is not performed.
- Unqualified attributes in node and property elements are syntax errors.
