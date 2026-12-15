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


`rdf_protocols`
===============

This library defines the protocols shared by the libraries implementing the
Resource Description Framework (RDF) 1.1 and 1.2 abstract data model and
its concrete syntaxes:

- `rdf_term_protocol` - terms, triples, and quads
- `rdf_vocabulary_protocol` - vocabularies (sets of terms with a common
  namespace)
- `rdf_graph_protocol` - immutable graphs
- `rdf_dataset_protocol` - immutable datasets (a default graph plus named
  graphs)
- `rdf_store_protocol` - mutable stores (quads kept in the predicates of an
  object)
- `rdf_store_atomic_protocol` - synchronized store snapshots, grouped changes,
  and transactions
- `rdf_store_estimate_protocol` - optional cardinality estimates for store
  patterns
- `rdf_store_backend_protocol` - storage primitives of the mutable stores
- `rdf_facts_protocol` - conversion of statements to and from plain Prolog
  facts
- `rdf_handler_protocol` - parsing events handler (for streaming)
- `rdf_parser_protocol` - syntax parsers
- `rdf_serializer_protocol` - syntax serializers

The protocols are independent of the concrete syntaxes and of the graph
and dataset representations. They specify that the parser and serializer
predicates take and return plain lists of statements, and that graphs and
datasets are created from (and converted to) these lists. This avoids
dependencies between the libraries implementing parsers and serializers and
the libraries implementing graph and dataset stores. This library only
defines the protocols and does not provide any implementation of them.

RDF 1.2 is still a work in progress at the W3C. The protocols include the
RDF 1.2 features (triple terms, directional language-tagged strings, and the
RDF version) and may be adjusted when the specifications become W3C
Recommendations.


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-protocols](../../apis/library_index.html#rdf-protocols)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_protocols(loader)).


Term representation
-------------------

Terms are ground compound terms with IRIs, blank node labels, datatype IRIs,
and language tags represented by atoms. Literal lexical forms use the text
representation selected by the implementation: atoms, character lists, or
Unicode scalar code lists. All lexical forms in a graph or store must use the
same representation. The default is atoms. On backends that cannot represent
U+0000 in atoms, select codes to represent text containing that character:

| Term | Representation |
|---|---|
| IRI | `iri(IRI)` |
| Blank node | `bnode(Label)` |
| Literal with a datatype (including `xsd:string`) | `literal(Lexical, Datatype)` |
| Language-tagged string (`rdf:langString`) | `lang_literal(Lexical, Tag)` with a lowercase tag |
| Directional language-tagged string (`rdf:dirLangString`; RDF 1.2) | `dir_lang_literal(Lexical, Tag, Direction)` with direction `ltr` or `rtl` |
| Triple term (RDF 1.2; only as an object) | `triple_term(Subject, Predicate, Object)` |
| Triple | `t(Subject, Predicate, Object)` |
| Quad | `q(Subject, Predicate, Object, Graph)` with graph `default`, an IRI, or a blank node |

Using a distinct functor for each kind of term (instead of overloading atoms)
makes terms unambiguous and usable as dictionary keys. Literal text has the representation selected for the graph or store. The term protocol specifies a single place for
checking the position rules: no literals as subjects or predicates, no blank
nodes as predicates, and triple terms only as objects. A graph with no triple
terms and no directional language-tagged strings is an RDF 1.1 graph; the
`rdf_version/2` predicates specified by the protocols return the minimum
version required by terms, statements, graphs, and datasets.


Conventions
-----------

The conventions specified by the protocols are:

- Predicates that update an immutable graph or dataset take the graph or
  dataset as first argument and return the updated one as last argument,
  following the `graphs` and `dictionaries` libraries.
- Parser and serializer predicates use the same source and sink terms of the
  `json` library: `file(Path)`, `stream(Stream)`, `codes(List)`,
  `chars(List)`, and `atom(Atom)`.
- Syntax errors are reported by throwing `syntax_error(rdf(Line, Column, Message))`.
- Streaming parser predicates send events to a handler object implementing
  the handler protocol. Handlers can be, for example, mutable stores (see the
  `rdf_store` library) that
  update their state when a statement is found. Parsers of syntaxes with graph
  blocks (e.g., TriG) also send the names of the graphs (including empty ones).
- Graphs and datasets are converted to and from lists of plain Prolog facts
  using the `as_facts/2-3` and `from_facts/2-3` predicates (and stores using the
  `as_facts/1-2` and `add_facts/1-2` predicates), which use the options specified
  by the facts protocol (`shape/1`, `functor/1`, `terms/1`, `triple_terms/1`,
  `graph/1`, `graph_facts/1`, and `other_facts/1`).
