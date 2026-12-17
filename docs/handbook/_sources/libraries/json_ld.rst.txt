.. _library_json_ld:

``json_ld``
===========

The ``json_ld`` library provides predicates for parsing, generating,
expanding, compacting, flattening, and framing JSON-LD 1.1 (JSON-based
Serialization for Linked Data) documents based on the W3C
Recommendations found at:

| https://www.w3.org/TR/json-ld11/
| https://www.w3.org/TR/json-ld11-api/
| https://www.w3.org/TR/json-ld11-framing/

This library builds on top of the ``json`` library for JSON parsing and
generation, and uses the same representation choices for JSON data. It
includes parametric objects whose parameters allow selecting the
representation for parsed JSON objects (``curly`` or ``list``), JSON
text strings (``atom``, ``chars``, or ``codes``) and JSON pairs
(``dash``, ``equal``, or ``colon``).

The conversion between JSON-LD and RDF is provided by the
``rdf_json_ld`` library, which implements the RDF parser and serializer
protocols using this library.

API documentation
-----------------

Open the
`../../apis/library_index.html#json-ld <../../apis/library_index.html#json-ld>`__
link in a web browser.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(json_ld(loader)).

The library also loads the ``json``, ``iri``, ``dictionaries``,
``options``, and ``os`` libraries.

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(json_ld(tester)).

To run the bundled W3C expansion, compaction, flattening, and framing
suites, load the separate ``tester_w3c.lgt`` driver on a backend with
full Unicode support:

::

   | ?- logtalk_load(json_ld(tester_w3c)).

The driver reads the manifests and fixtures from ``test_files/w3c`` and
resolves remote fixture IRIs locally. It checks JSON-LD 1.1 mode and
skips tests that require 1.0 mode. The ``json_ld_w3c::run/2`` predicate
returns the individual results for ``expand``, ``compact``, ``flatten``,
or ``frame``. The upstream revisions and license notice are recorded
alongside the fixtures.

Parsing
-------

JSON-LD documents can be parsed from various sources using the
``parse/2`` predicate. Since JSON-LD is a superset of JSON, any valid
JSON-LD document is also valid JSON:

::

   | ?- json_ld::parse(file('document.jsonld'), Term).

   | ?- json_ld::parse(atom('{"@context": {"name": "http://schema.org/name"}, "name": "Manu Sporny"}'), Term).

Generating
----------

JSON-LD documents can be generated from Logtalk terms using the
``generate/2`` predicate:

::

   | ?- json_ld::generate(atom(Atom), {'@context'-{name-'http://schema.org/name'}, name-'Manu Sporny'}).

Expansion
---------

Expansion is the process of removing the context and representing all
properties and types as full IRIs. This is useful for processing JSON-LD
data in a context-independent way:

::

   | ?- json_ld::parse(atom('{"@context": {"name": "http://schema.org/name"}, "name": "Manu Sporny"}'), Doc),
        json_ld::expand(Doc, Expanded).
   Doc = {'@context'-{name-'http://schema.org/name'}, name-'Manu Sporny'},
   Expanded = [{'http://schema.org/name'-[{'@value'-'Manu Sporny'}]}]
   yes

The ``expand/3`` predicate takes a list of options. The supported
options are described in the protocol documentation and include
``base(IRI)``, ``expand_context(Context)``, ``processing_mode(Mode)``,
``ordered(Boolean)``, and ``document_loader(Loader)``.

Compaction
----------

Compaction is the process of applying a context to shorten IRIs to terms
or compact IRIs. The library implements the JSON-LD 1.1 compaction
algorithm (including the inverse context and term selection that takes
into account containers, types, languages, base directions, reverse
properties, and indexes). The document to be compacted is expanded first
and the result includes the context:

::

   | ?- json_ld::compact(
            {'@id'-'http://example.org/a', 'http://schema.org/name'-[{'@value'-'Manu Sporny'}]},
            {'@context'-{name-'http://schema.org/name'}},
            Compacted).
   Compacted = {'@context'-{name-'http://schema.org/name'}, '@id'-'http://example.org/a', name-'Manu Sporny'}
   yes

The ``compact/4`` predicate takes a list of options, including
``compact_arrays(Boolean)`` and ``compact_to_relative(Boolean)``.

Flattening
----------

Flattening uses node map generation to collect node objects into an
expanded flat array, with nested node objects replaced by references.
Blank node identifiers are generated for nodes that don't have an
``@id`` and existing blank node identifiers are relabeled consistently.
Nodes are sorted by their identifiers and nodes that have no properties
other than ``@id`` are not included in the output:

::

   | ?- json_ld::parse(atom('{"@context":{"knows":"http://xmlns.com/foaf/0.1/knows"},"@id":"http://example.org/john","knows":{"@id":"http://example.org/jane","knows":{"@id":"http://example.org/john"}}}'), Doc),
        json_ld::flatten(Doc, Flattened).

The ``flatten/3-4`` predicates compact the flattened document using a
given context (the result is an object with a ``@graph`` entry).

Framing
-------

Framing selects and shapes nodes from a JSON-LD document using a frame.
The ``frame/3-4`` predicates expand the input document and the frame,
merge the graphs of the input document (unless the frame has a top-level
``@graph`` entry), match nodes by ``@id``, ``@type``, and property
patterns (wildcards, match none, value patterns, and node patterns),
embed referenced nodes according to the framing flags, and compact the
result using the context of the frame:

::

   | ?- json_ld::frame(
            {'@context'-{name-'http://schema.org/name'}, '@id'-'http://example.org/alice', name-'Alice'},
            {'@context'-{name-'http://schema.org/name'}, '@id'-'http://example.org/alice'},
            Framed).

The supported framing options are ``embed(Embed)`` (``true``, ``false``,
``'@always'``, ``'@once'``, or ``'@never'``), ``explicit(Boolean)``,
``require_all(Boolean)``, ``omit_default(Boolean)``,
``omit_graph(Boolean)``, and ``prune_blank_node_identifiers(Boolean)``.
Each of the first four options can also be set per frame using the
corresponding framing keyword.

Remote documents and contexts
-----------------------------

Contexts referenced by IRI (including the contexts in the ``@import``
entry of a context) are loaded using the ``document_loader/1`` option.
By default, ``file:`` URLs and plain file paths are read from the file
system, and ``http:`` and ``https:`` URLs are fetched using the ``curl``
command-line tool (that must be in the path). Relative context
references are resolved against the base IRI given using the ``base/1``
option, if any.

The ``expand/2-3``, ``compact/3-4``, ``flatten/2-4``, and ``frame/3-4``
predicates also accept a document, a context, or a frame given as
``url(URL)``. The document is then loaded using the same loader. The
final URL of the document (after redirects) is used as the base IRI,
unless the ``base/1`` option is given. For HTTP(S) URLs, the response
headers are processed as specified by the JSON-LD 1.1 API:

- responses with the ``application/ld+json`` media type are used as they
  are;
- responses with the ``application/json`` media type or a media type
  with the ``+json`` suffix can link a context using a ``Link`` header
  with the ``http://www.w3.org/ns/json-ld#context`` relation; the
  context is applied before the context of the document (a response with
  more than one context link is an error);
- for other media types, a ``Link`` header with the ``alternate``
  relation and the ``application/ld+json`` type is followed (once);
  other responses are an error.

For example:

::

   | ?- json_ld::compact(url('http://example.org/doc.json'), url('http://example.org/context.jsonld'), Compacted).

Applications can override the loader using an object that implements a
``load/3`` predicate that takes the URL and returns the parsed document
and a list of metadata terms (``document_url(URL)``,
``content_type(MediaType)``, and ``context_url(URL)``), or a ``load/2``
predicate that only returns the document. This is useful for caching and
for avoiding network access. For example:

::

   :- object(my_loader).

       :- public(load/2).
       load('http://example.org/context', {'@context'-{name-'http://schema.org/name'}}).

   :- end_object.

Using it in a query:

::

   | ?- json_ld::expand({'@context'-'http://example.org/context', name-'Manu'}, [document_loader(my_loader)], Expanded).

Cycles in remote contexts are detected. Loading failures result in
``json_ld_loading_remote_context_failed`` or
``json_ld_loading_document_failed`` domain errors.

Implemented features
--------------------

The library implements the JSON-LD 1.1 context processing, expansion,
node map generation, flattening, compaction, and framing algorithms. The
implementation passes the W3C expansion, compaction, flattening, and
framing test suites for the JSON-LD 1.1 processing mode (and the
``rdf_json_ld`` library passes the ``toRdf`` and ``fromRdf`` test
suites). The tests for the JSON-LD 1.0 processing mode and the HTML
tests are not applicable to this library, and the RDF conversion tests
are applicable to the ``rdf_json_ld`` library. In particular:

**Context processing:**

- Local contexts, context arrays, ``null`` contexts, remote contexts,
  and ``@import``
- Vocabulary mapping (``@vocab``), including compact IRI and relative
  values
- Base IRI (``@base``), resolved using the ``iri`` library
- Default language (``@language``) and default base direction
  (``@direction``)
- Term definitions: IRI mappings, compact IRIs, keyword aliases,
  ``@type`` mappings (``@id``, ``@vocab``, ``@json``, ``@none``, and
  datatype IRIs), ``@reverse``, ``@container`` (``@list``, ``@set``,
  ``@index``, ``@language``, ``@id``, ``@type``, ``@graph``, and their
  valid combinations), ``@index``, ``@language``, ``@direction``,
  ``@nest``, ``@prefix``, and scoped contexts (``@context``)
- Property-scoped and type-scoped contexts, including non-propagated
  contexts (``@propagate``)
- Protected terms (``@protected``) and the protected term redefinition
  rules
- Validation of the context entries and of the term definitions
- Processing modes (``processing_mode('1.0')`` rejects the JSON-LD 1.1
  features)

**Expansion:**

- Node objects, value objects, list objects, set objects, graph objects,
  ``@included``, ``@reverse``, ``@nest``, ``@index``, and ``@json``
  literals
- Language maps, index maps (including property-valued indexes), id
  maps, type maps, and graph containers
- Lists of lists
- Validation of value objects, typed values, language-tagged strings,
  lists, sets, and reverse properties
- Frame expansion (used by framing)

**Compaction:**

- Inverse context creation and term selection
- IRI compaction (terms, compact IRIs, ``@vocab``, and relative IRIs)
  and value compaction
- Compaction of lists, sets, graphs, nested properties, reverse
  properties, language maps, index maps, id maps, type maps, and graph
  maps
- Context injection and the ``@graph`` wrapping of multiple nodes

**Flattening and framing:**

- Node map generation with named graphs and deterministic blank node
  relabeling
- Flattening with optional compaction
- Framing with ``@id``, ``@type``, property, value, and list patterns,
  nested frames, ``@included`` frames, defaults, ``@reverse``,
  ``@embed``, ``@explicit``, ``@requireAll``, ``@omitDefault``, merged
  graphs, named graphs, and blank node pruning

Representation
--------------

JSON-LD documents are represented using the same term conventions as the
``json`` library. The JSON-LD keywords (``@context``, ``@id``,
``@type``, etc.) are represented as atoms in the parsed terms. For
example:

+----------------------------------------------------+-----------------------------------------------------------+
| JSON-LD                                            | term (default)                                            |
+====================================================+===========================================================+
| {"@id":                                            | {'@id'-'`http://example.org/'} <http://example.org/'}>`__ |
| "`http://example.org/"} <http://example.org/"}>`__ |                                                           |
+----------------------------------------------------+-----------------------------------------------------------+
| {"@type": "Person"}                                | {'@type'-'Person'}                                        |
+----------------------------------------------------+-----------------------------------------------------------+
| {"@value": "hello", "@language": "en"}             | {'@value'-hello, '@language'-en}                          |
+----------------------------------------------------+-----------------------------------------------------------+
| {"@list": [1, 2, 3]}                               | {'@list'-[1, 2, 3]}                                       |
+----------------------------------------------------+-----------------------------------------------------------+
| {"@graph": [...]}                                  | {'@graph'-[...]}                                          |
+----------------------------------------------------+-----------------------------------------------------------+

As with the ``json`` library, objects can be represented using curly
terms (default) or list terms, and pairs can use dash, equal, or colon
notation. String values can be represented as atoms (default), lists of
characters, or lists of codes.

For code-list strings supplied to the processing operations, codes are
Unicode scalar values. On backends without Unicode support, file and
stream parsing and generation, and the default document loader, convert
UTF-8 explicitly when using character-list or code-list strings. Streams
use native octets in this case; code-list and character-list document
sources and sinks continue to use Unicode scalar codes and characters,
respectively.

Implementation
--------------

The ``json_ld`` objects convert the terms given by the application to a
canonical representation (that doesn't depend on the parameters) used by
the internal objects that implement the algorithms, and convert the
results back. The internal objects (``json_ld_utils``,
``json_ld_contexts``, ``json_ld_expansion``, ``json_ld_node_maps``,
``json_ld_compaction``, ``json_ld_framing``, ``json_ld_terms``, and
``json_ld_loader``) are not part of the public API.

Limitations
-----------

- The ``<script>`` elements of HTML documents are not supported (HTML
  documents are only supported when an alternate ``application/ld+json``
  document is linked using an HTTP ``Link`` header). Documents loaded
  using ``curl`` are not cached.
- IRI validation and resolution use the ``iri`` library. Relative IRI
  references that cannot be resolved are kept as they are.
- The expansion, compaction, flattening, and framing predicates take
  JSON-LD documents. In particular, the expanded form of a document
  where a keyword-like IRI is mapped to a ``null`` ``@id`` (as generated
  by the expansion algorithm) is not a valid JSON-LD document and cannot
  be expanded again.
- Normalization (canonicalization) is not implemented by this library.
  See the ``rdf_json_ld`` library for the use of the
  ``rdf_canonicalization`` library to canonicalize the RDF dataset
  obtained from a JSON-LD document.
- Language tags are normalized to lowercase.
