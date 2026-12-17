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


`rdf_json_ld`
=============

This library implements a JSON-LD 1.1 parser and serializer for RDF
statements: the "Deserialize JSON-LD to RDF" (toRDF) and "Serialize RDF as
JSON-LD" (fromRDF) algorithms of the
[JSON-LD 1.1 Processing Algorithms and API](https://www.w3.org/TR/json-ld11-api/)
specification. The `rdf_json_ld` object implements the `rdf_parser_protocol`
and `rdf_serializer_protocol` protocols. Statements are quads
`q(Subject, Predicate, Object, Graph)` as defined by the `rdf` library, where
the graph is `default` for the statements in the default graph and an IRI or
blank node term for the statements in named graphs (triples are also accepted
by the serializer).

The library is a thin adapter over the `json_ld` library: JSON-LD documents are
parsed using the `json_ld::parse/2` predicate and expanded and flattened using
the `json_ld::flatten/4` predicate and the statements are generated from the
node objects of the flattened document; when serializing, the RDF statements
are converted into an expanded JSON-LD document that is optionally compacted
using the `json_ld::compact/4` predicate and written using the
`json_ld::generate/2` predicate. Source and sink
handling, option validation, blank node scoping, handler events, and syntax
errors with line and column are provided by the `rdf_syntax` library.

The fromRDF and toRDF algorithms were tested using the W3C JSON-LD 1.1
`fromRdf` and `toRdf` test suites (all the JSON-LD 1.1 tests pass).


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-json-ld](../../apis/library_index.html#rdf-json-ld)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_json_ld(loader)).

The library also loads the `json_ld` and `rdf_syntax` libraries.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(rdf_json_ld(tester)).

To run the bundled W3C `toRdf` and `fromRdf` suites, load the separate
`tester_w3c.lgt` driver on a backend with full Unicode support:

	| ?- logtalk_load(rdf_json_ld(tester_w3c)).

The driver shares the manifests, fixture loader, and JSON comparison code in
the `json_ld` library. It resolves fixture IRIs locally and skips cases that
require JSON-LD 1.0 mode. The `toRdf` evaluation cases compare RDF datasets
by isomorphism. The `rdf_json_ld_w3c::run/2` predicate returns individual
results for `toRdf` or `fromRdf`.


Usage
-----

`rdf_json_ld(Representation)` selects `atom`, `chars`, or `codes` for RDF
literal lexical forms. The non-parametric `rdf_json_ld` object uses atoms.

### Parsing (toRDF)

The sources (`file(Path)`, `stream(Stream)`, `codes(Codes)`, `chars(Chars)`,
and `atom(Atom)`), options, handler events, and errors are the ones defined
by the `rdf_parser_protocol` protocol:

	| ?- rdf_json_ld::parse(atom('{"@context":{"@vocab":"http://example.org/"},"@id":"http://example.org/alice","@type":"Person","name":"Alice","knows":{"@id":"http://example.org/bob"}}'), Quads).
	Quads = [
	    q(iri('http://example.org/alice'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://example.org/Person'), default),
	    q(iri('http://example.org/alice'), iri('http://example.org/name'), literal('Alice', 'http://www.w3.org/2001/XMLSchema#string'), default),
	    q(iri('http://example.org/alice'), iri('http://example.org/knows'), iri('http://example.org/bob'), default)
	].

The conversion of JSON-LD to RDF follows the specification:

- Relative IRIs that are left unresolved by the `json_ld` library (which
  resolves them using the `base(IRI)` option and the `@base` keyword) are
  dropped, together with the statements where they occur.
- `@type` entries are converted to `rdf:type` statements.
- Value objects are converted to literals: strings to `xsd:string` literals,
  booleans to `xsd:boolean` literals, numbers with no fractional part (and an
  absolute value less than 10^21) to canonical `xsd:integer` literals, the
  other numbers to canonical `xsd:double` literals (e.g. `'2.5E0'`; numbers
  with the `xsd:double` datatype are always converted to doubles),
  `@language` to language-tagged literals with the language tag in lowercase,
  and `@type` to typed literals. Invalid language tags and relative datatype
  IRIs are not well-formed and the statement is dropped.
- `@type: @json` values are converted to `rdf:JSON` literals whose lexical
  form is generated using the `json::generate_canonical/2` predicate (JSON
  Canonicalization Scheme, RFC 8785).
- Lists are converted to `rdf:first` and `rdf:rest` chains of fresh blank
  nodes (the empty list is `rdf:nil`).
- Named graphs are converted to quads with the graph name, which can be an IRI
  or a blank node. Parsers report them to handlers using the `graph/1` event.
- Blank node labels in the document are renamed (using the prefix given by the
  `bnode_prefix/1` option) or kept (`bnode_labels(keep)`). The `json_ld`
  library renames the blank nodes when flattening the document (using `b0`,
  `b1`, ...), which means that the labels of the JSON-LD document are not
  preserved by the `keep` mode.
- Blank node predicates are dropped unless the `produce_generalized_rdf(true)`
  option is used.

In addition to the options defined by the `rdf_parser_protocol` protocol
(`base/1`, `bnode_prefix/1`, `bnode_labels/1`, `validate_iris/1`, ...), the
parser supports the following options:

- `produce_generalized_rdf(Boolean)`: when `true`, statements with blank node
  predicates are returned (although they are not well-formed RDF); default is
  `false`.
- `rdf_direction(Direction)`: how to represent the base direction of strings
  (see below).
- `processing_mode(Mode)`: `'1.1'` (default) or `'1.0'`.
- `document_loader(Loader)`: how remote contexts are loaded by the `json_ld`
  library: `default` (default) or an object implementing a
  `load(URL, Document)` or `load(URL, Document, Metadata)` predicate (see the
  `json_ld` library).
- `expand_context(Context)`: context applied before the context of the
  document.

The `base(IRI)`, `processing_mode/1`, `document_loader/1`, and
`expand_context/1` options are passed to the `json_ld` library. The
`processing_mode/1` and `document_loader/1` options are also supported by the
serializer (when compacting using a context).

### Base directions

JSON-LD 1.1 value objects can have a `@direction` entry. The `rdf_direction/1`
option, which is used by both the parser and the serializer, selects how it is
represented in RDF:

- `none` (default): as specified by the JSON-LD 1.1 API, the direction of a
  value object is ignored when parsing.
- `rdf_1_2`: when parsing, a value object with both `@language` and
  `@direction` is converted to a `dir_lang_literal(Lexical, Language,
  Direction)` term (RDF 1.2). The direction of a value object with no language
  is ignored (there is no RDF 1.2 representation for it).
- `i18n_datatype`: literals with the datatype
  `https://www.w3.org/ns/i18n#Language_Direction` (e.g.
  `https://www.w3.org/ns/i18n#en_rtl` or `https://www.w3.org/ns/i18n#_ltr`).
- `compound_literal`: blank nodes with `rdf:value`, `rdf:language`, and
  `rdf:direction` properties.

When serializing, `dir_lang_literal/3` terms are always written using
`@language` and `@direction` entries, independently of the `rdf_direction/1`
option.

### Serializing (fromRDF)

The sinks (`file(Path)`, `stream(Stream)`, `codes(Codes)`, `chars(Chars)`, and
`atom(Atom)`) and errors are the ones defined by the `rdf_serializer_protocol`
protocol:

	| ?- trig::parse(atom('@prefix ex: <http://example.org/> . ex:alice a ex:Person ; ex:name "Alice" ; ex:age 42 ; ex:knows ex:bob .'), Quads),
	     rdf_json_ld::serialize(atom(Atom), Quads, [use_native_types(true), context({'@vocab'-'http://example.org/'})]).
	Atom = '{"@context":{"@vocab":"http://example.org/"},"@id":"http://example.org/alice","@type":"http://example.org/Person","age":42,"knows":{"@id":"http://example.org/bob"},"name":"Alice"}'.

Statements are converted to an expanded JSON-LD document (a list of node
objects) as specified by the algorithm. Named graphs are represented as node
objects with `@id` and `@graph` entries in the default graph. Triple terms
cannot be represented in JSON-LD and are rejected with a
`domain_error(rdf_statement, Statement)` error. The `base/1`, `prefixes/1`,
`pretty/1`, and `directive_style/1` options are ignored (the `base/1` option is
only used when compacting). The supported options
are:

- `use_native_types(Boolean)`: when `true`, `xsd:boolean`, `xsd:integer`, and
  `xsd:double` literals with valid lexical forms are converted to JSON native
  values; default is `false`.
- `use_rdf_type(Boolean)`: when `true`, `rdf:type` statements are written as
  ordinary properties instead of `@type` entries; default is `false`.
- `context(Context)`: a JSON-LD context (with or without the `@context` key)
  or a remote context IRI used to compact the generated document using the
  `json_ld::compact/4` predicate, which adds the `@context` entry and handles
  the `@graph` entry. By default, the expanded document is written. The
  `base/1` option, if given, is passed to the compaction (which relativizes
  IRIs against it).
- `processing_mode(Mode)` and `document_loader(Loader)`: see above.
- `ordered(Boolean)`: when `true` (default), node objects, properties, and
  types are sorted by their IRI or blank node label (which is deterministic and
  independent of the order of the statements); otherwise they are in order of
  first occurrence in the statements. The values of a property are always in
  order of first occurrence.
- `rdf_direction(Direction)`: see above.
- `order(Order)` and `version(Version)`, as defined by the
  `rdf_serializer_protocol` protocol.

Lists are detected as in the specification: blank nodes with exactly one
`rdf:first` and one `rdf:rest` property (and, optionally, the type `rdf:List`),
referenced once, forming a chain ending in `rdf:nil`, are converted to `@list`
objects. All the other usages of `rdf:nil` as an object are converted to empty
lists. Literals with the `rdf:JSON` datatype are parsed using the
`json_ld::parse/2` predicate and written as `@type: @json` values.

### Using other RDF libraries

The `rdf_json_ld` object can be combined with the other RDF syntax libraries
(`turtle`, `trig`, `n_quads`, `n_triples`, and `rdf_xml`) as parsers and
serializers use the same statements:

	| ?- trig::parse(file('data.trig'), Quads), rdf_json_ld::serialize(file('data.jsonld'), Quads).

	| ?- rdf_json_ld::parse(file('data.jsonld'), Quads), trig::serialize(file('data.trig'), Quads).

Lists of quads can also be loaded into datasets (see the `rdf_dataset`
library) or graphs (see the `rdf_graph` library) and datasets can be
serialized again:

	| ?- rdf_json_ld::parse(file('data.jsonld'), Quads), rdf_dataset::new(Quads, Dataset).

	| ?- rdf_dataset::quads(Dataset, Quads), rdf_json_ld::serialize(file('out.jsonld'), Quads).

	| ?- rdf_json_ld::parse(file('data.jsonld'), Quads), rdf_graph::new(Quads, Graph).

Use the `rdf_isomorphism` library to compare the statements of documents with
generated blank node labels.

### Normalization

The `json_ld` library does not implement JSON-LD normalization. The
specification defines it as the conversion of the document to RDF followed by
the RDFC-1.0 canonicalization of the resulting dataset, which can be done by
combining this library with the `rdf_canonicalization` library:

	| ?- rdf_json_ld::parse(atom('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","q":{"@id":"_:x","p":"v"}}'), Quads),
	     rdf_canonicalization::canonical_form(Quads, Text).
	Text = '<http://e/s> <http://e/q> _:c14n0 .\n_:c14n0 <http://e/p> "v" .\n'.

Documents that represent the same RDF dataset (e.g. expanded and compacted
documents, or documents using different blank node labels) result in the same
canonical N-Quads text, which can be used to compare or hash them.


Limitations
-----------

- The `json_ld` library is used as is for parsing, expanding, flattening, and
  compacting. Named graphs with no nodes are dropped when expanding (as
  specified), which means that parsers never report empty named graphs to
  handlers.
- JSON-LD terms use curly objects and `Key-Value` pairs. Data strings use the
  selected representation.
- Following the specification (and JavaScript-based processors, which cannot
  distinguish `1.0` from `1`), floats with an integral value are converted to
  `xsd:integer` literals: an `xsd:double` literal written as a native JSON
  number is read back as an `xsd:integer` when its value is integral. Integers
  with an absolute value greater than or equal to 10^21 are converted using
  floats (which depend on the precision of the backend).
- Documents are read into memory and the serializer generates the whole
  document as a list of code points before writing it to the sink. The
  output is compact JSON text (without indentation).
- See also the limitations of the `json_ld` and `rdf_syntax` libraries.


Standards
---------

- JSON-LD 1.1
- JSON-LD 1.1 Processing Algorithms and API
- JSON Canonicalization Scheme (RFC 8785), used for `rdf:JSON` literals
- RDF Dataset Canonicalization (RDFC-1.0), for the normalization example
