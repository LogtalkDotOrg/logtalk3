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


`rdf_syntax`
============

This library provides the common code of the RDF syntax parsers and
serializers (the `n_triples`, `n_quads`, `turtle`, `trig`, `rdf_xml`, and
`rdf_json_ld` libraries).
It is not meant to be used directly by applications. The library defines:

- `rdf_lexical` - object with the lexical grammar rules shared by the
  syntaxes (escape sequences, IRI references, string literals, blank node
  labels, language tags with optional initial text directions, and the
  character classes of the Turtle grammar) that process lists of code points.
- `rdf_parser_common` - category implementing the `rdf_parser_protocol`
  protocol predicates (`parse/2`, `parse/3`, and `parse_to/3`): source
  handling, option processing, handler events, conversion of syntax errors
  (with line and column), term construction (using the `rdf` library
  constructors), and blank node scoping.
- `rdf_serializer_common` - category implementing the
  `rdf_serializer_protocol` protocol predicates (`serialize/2` and
  `serialize/3`): sink handling, option processing, statement validation,
  version selection, ordering, and writing of terms using the N-Triples
  syntax.
- `rdf_options` - category extending the `options` library category that
  defines the default and valid options of the parsers and serializers. The
  parser and serializer categories extend it, which means that the objects
  that implement a syntax provide the `options` library predicates (e.g.,
  `check_options/1`, `option/2-3`, and `default_options/1`). The options that
  do not apply to parsing or serializing are ignored, except for the `'1.2-basic'`
  version, which the serializers reject.
- `rdf_files` - object with predicates for opening and reading files as UTF-8.

The categories are imported by the objects that implement a syntax, which
only need to define the syntax-specific predicates (a document grammar for
parsers and a document writer for serializers). Parsers that support options
besides the ones in the parser configuration (e.g., the `rdf_json_ld` library)
can define the `parse_document/5` predicate, which also receives the list of
merged options, instead of the `parse_document/4` predicate.


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-syntax](../../apis/library_index.html#rdf-syntax)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_syntax(loader)).

The library also loads the `options`, `dictionaries`, `reader`, and `rdf`
libraries.

The parametric syntax objects select literal lexical forms using `atom`,
`chars`, or `codes`, e.g. `n_triples(codes)` and `turtle(codes)`. Their
non-parametric counterparts use atoms. Use the same literal representation in
a parser, graph or store, and serializer. On backends without Unicode support,
UTF-8 conversion is performed explicitly for syntax character codes.
Prefixed names and blank-node labels are classified as Unicode code points and
retained as UTF-8 octets in their resulting atoms on those backends.
For `codes(Codes)` document sources and sinks on a backend without Unicode
support, the syntax code lists contain UTF-8 octets; literal lexical forms
selected by `Representation = codes` contain Unicode scalar values. These
are separate representations.

On GNU Prolog, use a binary stream for a `stream(Stream)` source that may
contain raw U+0000. Files are opened appropriately by the parsers. Text
streams cannot return U+0000 using that backend's character input predicates.


Testing
-------

This library is tested through the tests of the `n_triples`, `n_quads`, and
`turtle` libraries, which also measure the clause coverage of this library.


Parser design
-------------

Parsers for line-oriented syntaxes (N-Triples and N-Quads) read documents from
files and streams one line at a time, as a statement, a comment, or a version
directive never spans lines, and thus run in bounded memory when using the
`parse_to/3` predicate (apart from the memory used by the blank node scope
state). The other parsers (and the line-oriented parsers when reading from
atoms, lists of characters, or lists of codes) read the whole document into a
list of code points and process it
using deterministic recursive descent rules (definite clause grammars) with
at most two code points of lookahead. Syntax errors are reported by throwing
`syntax_error(rdf(Line, Column, Message))` errors. Line and column numbers
(starting at 1) are computed only when an error is found, by counting the
consumed code points (a carriage return followed by a line feed counts as a
single line break); the line numbers are the same when parsing documents one
line at a time. For errors in tokens (e.g., an invalid IRI, an invalid
language tag, or an unterminated string), the position is the start of the
token. For other errors (e.g., a missing full stop), the position is the one
where the error is detected.

Statements are either collected in a list (the `parse/2-3` predicates) or
sent to a handler object (the `parse_to/3` predicate) as soon as they are
found. Blank node labels are scoped to the document: by default, labeled blank
nodes are renamed and blank nodes without a label are generated using the
`bnode_prefix/1` option (`b` by default) followed by a counter. With the
`bnode_labels(keep)` option, the labels found in the document are used
unchanged and the generated labels skip the labels found so far in the
document. It is a syntax error to use a label that clashes with a label
already generated (e.g., for a blank node written as `[]` in Turtle).


Encoding
--------

Files use the `encoding('UTF-8')` stream option when the backend supports it.
Line break translations are disabled using `eol(lf)` when supported. On
backends without Unicode support, syntax input and output use native octets,
and the parsers and serializers explicitly convert UTF-8 for literal text
when a character-list or code-list representation is selected. Streams use
the encoding set by the application when opening them. For these selected
representations, malformed UTF-8 is reported as a syntax error, including in
comments and other parts of a document outside literal text.


Serializer design
-----------------

Serializers validate the statements, select the effective RDF version, optionally
sort the statements, generate the list of code points of the document, and
write it to the sink. When writing to files and streams, the N-Triples and
N-Quads serializers and the plain Turtle serializer generate and write the
document in chunks of statements, which avoids building the list of code points
of the whole document. Literal lexical forms are written using the escapes of
the canonical form of N-Triples and literals with the `xsd:string` datatype are
written without the datatype.


Limitations
-----------

- The statements to serialize are given as a list, which is fully in memory,
  and the statements collected by the `parse/2-3` predicates are also fully in
  memory. The Turtle parser (and the parsers when reading from atoms, lists
  of characters, or lists of codes) reads the whole source into a list of code
  points before parsing (a Turtle statement can span the whole document), and
  the pretty Turtle serializer (which groups statements) generates the whole
  document as a list of code points before writing it to the sink.
- Atom-based text remains subject to the backend's atom and character
  limitations. On backends with limited Unicode support, these limitations
  also apply to RDF identifiers, which are represented as atoms.
- Syntax errors are fatal: parsers do not recover from errors and do not
  report more than one error.
