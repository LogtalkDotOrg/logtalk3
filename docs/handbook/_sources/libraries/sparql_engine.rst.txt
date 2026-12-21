.. _library_sparql_engine:

``sparql_engine``
=================

This library evaluates SPARQL queries and executes updates on local
``rdf_store`` objects. It provides partial support for SPARQL 1.0
queries, SPARQL 1.1 queries and updates, and the SPARQL 1.2 Query and
Update Working Drafts. The library is under development and does not yet
fully conform to any of these versions. See the
`Limitations <#limitations>`__ section for details.

To submit queries to a remote SPARQL endpoint, use the ``sparql_client``
library.

API documentation
-----------------

Open the
`../../apis/library_index.html#sparql-engine <../../apis/library_index.html#sparql-engine>`__
link in a web browser after generating the API documentation.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(sparql_engine(loader)).

To load the engine with `HTTP graph retrieval <#http-graph-retrieval>`__
for both queries and updates, load the ``http_loader.lgt`` file:

::

   | ?- logtalk_load(sparql_engine(http_loader)).

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(sparql_engine(tester)).

The default test driver runs the engine unit tests, tests the
conformance runner using local fixtures, and reports clause coverage.
The HTTP transport tests use mock responses. Neither test driver
requires a network connection.

Test files
~~~~~~~~~~

The ``test_files`` directory contains the SPARQL 1.0, 1.1, and 1.2 test
suites from
`w3c/rdf-tests <https://github.com/w3c/rdf-tests/tree/dfc065739624865bf58f1aa608bfdbc8b0850345/sparql>`__
(commit ``dfc065739624865bf58f1aa608bfdbc8b0850345``, 2026-12-19). The
``sparql10``, ``sparql11``, and ``sparql12`` directories omit
implementation reports and page templates. The separate ``conformance``
directory contains Logtalk tests for the manifest runner.

The ``manifest.ttl`` file includes the syntax, evaluation, and results
tests. The upstream ``manifest-all.ttl`` file also includes SPARQL 1.1
tests outside the local engine's scope, such as federation and protocol
tests.

The W3C suites are distributed under both the W3C Test Suite License and
the W3C 3-clause BSD License (see
`LICENSE.md <test_files/LICENSE.md>`__). The SPARQL 1.0 suite also
includes its original `license notice <test_files/sparql10/LICENSE>`__.

The SPARQL 1.2 tests may change as the specifications evolve. To refresh
the suites, copy the three suite directories, both top-level manifests,
and the ``.gitattributes`` files from the same revision, preserving the
original line endings. Update the revision in
`SOURCE.txt <test_files/SOURCE.txt>`__ and here, then check the expected
test counts and outcomes in ``tests_w3c.lgt``.

Running the W3C conformance suites
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

To run all the syntax, query evaluation, update evaluation, and result
serialization tests in the `bundled SPARQL 1.0, 1.1, and 1.2 engine
manifests <#test-files>`__, load the separate ``tester_conformance.lgt``
driver.

::

   | ?- logtalk_load(sparql_engine(tester_conformance)).

You can also run this driver from the ``library/sparql_engine``
directory using the ``logtalk_tester`` script. For example, to use
SICStus Prolog, run

::

   $ logtalk_tester -p sicstus -n tester_conformance

The conformance driver loads the engine and tests in optimal mode
without collecting coverage. It groups the 1,699 checks by SPARQL
version and test category. It verifies the number of results in each
group and the exact test IRIs and outcomes of the `known numeric lexical
form mismatches <#numeric-lexical-forms>`__.

On XVM 12.2.1, the ``atom_codes/2`` predicate maps both ``U+00E9`` and
the sequence ``U+0065 U+0301`` to the same atom (``é``). The SPARQL 1.0
``i18n/normalization-1`` test requires these sequences to identify
distinct predicate IRIs. The driver expects a result mismatch on
backends that merge them. Using ``sparql_conformance(codes)`` preserves
query text and literal lexical forms as code lists, but the RDF
libraries always represent IRIs as atoms.

The runner still reports these mismatches as failures. A group fails if
a mismatch disappears, changes, or occurs in another test.

XVM 12.2.1 can also raise an internal error while running the SPARQL
update tests in optimal mode.

Running individual W3C test manifests
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

To run the SPARQL 1.0 ``ASK`` tests, load the conformance runner and use
the ``logtalk::expand_library_path/2`` predicate to locate the group's
manifest.

::

   | ?- logtalk_load(sparql_engine(conformance_loader)).

   | ?- logtalk::expand_library_path(sparql_engine('test_files/sparql10/ask/manifest.ttl'), Manifest),
        sparql_conformance(codes)::query_tests(Manifest, Results).

Use the top-level manifest to run a category of tests across all three
versions. For example, the following goal lists any syntax tests that
did not pass.

::

   | ?- logtalk::expand_library_path(sparql_engine('test_files/manifest.ttl'), Manifest),
        findall(Test-Outcome, (
            sparql_conformance(codes)::syntax_tests(Manifest, Results),
            list::member(Test-Outcome, Results),
            Outcome \== passed
        ), Failures).

To select one version, use ``test_files/sparql10/manifest.ttl``,
``test_files/sparql11/manifest.ttl``, or
``test_files/sparql12/manifest.ttl``. Each predicate takes the absolute
path to a manifest and returns a list of ``Test-Outcome`` pairs for the
selected category.

======================== =======================
Predicate                Tests
======================== =======================
``syntax_tests/2``       Query and update syntax
``query_tests/2``        Query evaluation
``update_tests/2``       Update evaluation
``results_tests/2``      CSV serialization
``json_results_tests/2`` JSON serialization
``xml_results_tests/2``  XML serialization
``tsv_results_tests/2``  TSV serialization
======================== =======================

The examples use code lists because some test literals contain U+0000.
The ``sparql_conformance`` object uses atoms for RDF literal lexical
forms. The ``sparql_conformance(chars)`` and
``sparql_conformance(codes)`` objects use character lists and code
lists, respectively. The runner shares test stores between tests. Run
manifests sequentially within each process.

The runner follows included manifests and reads Turtle, TriG, N-Triples,
N-Quads, and RDF/XML input. Syntax, query, and update tests use the
version declared by the manifest when it is ``1.1``, ``1.2-basic``, or
``1.2``. An explicit ``VERSION`` directive in a test takes precedence.

- Query evaluation tests accept XML, JSON, TSV, and RDF result sets. The
  runner checks SELECT variable lists and checks solution order when an
  RDF result set contains indexes. It reports unsupported formats
  separately.
- For a single DELETE/INSERT operation, the runner allows a named graph
  emptied by the operation to remain present when the expected dataset
  omits it. The runner checks explicit graph creation and removal
  strictly.
- The CSV, TSV, JSON, and XML serialization tests parse the output and
  compare it with the expected results, including blank node identity.
  For CSV triple terms, the runner also compares blank nodes in
  recursively encoded components.

Numeric lexical forms
~~~~~~~~~~~~~~~~~~~~~

The runner reports ``failed(numeric_lexical)`` when SELECT results match
only after canonicalizing numeric literals of the same datatype. This
preserves the `W3C test-suite
requirement <https://www.w3.org/2009/sparql/docs/tests/>`__ to compare
identical literal nodes.

Some W3C SPARQL 1.1 expected results use numeric lexical forms that
differ from the XPath string value of the calculated result. For
example,
```cast-float.srx`` <test_files/sparql11/cast/cast-float.srx>`__ expects
``"0E0"^^xsd:float`` for ``xsd:float("0.0")``, while the XPath string
value of positive zero is ``"0"``. The same fixture expects
``"0"^^xsd:float`` for ``xsd:float("0")``, although both casts have the
same value. These forms denote the same numeric value but are different
RDF terms, so strict result comparison reports a mismatch. The
implementation follows the `SPARQL mapping of XPath results to RDF
literals <https://www.w3.org/TR/sparql11-query/#operandDataTypes>`__ and
the `XPath string-value
rules <https://www.w3.org/TR/2010/REC-xpath-functions-20101214/#casting-to-strings>`__.
Stored literals retain their original lexical forms. The TSV
serialization fixture ``csvtsv03.tsv`` also writes ``1.0e6`` for a
stored literal whose lexical form is ``1.0E6``. The two spellings are
different RDF terms.

The following table shows one mismatch for each of the nine SPARQL 1.1
query evaluation tests that reported ``failed(numeric_lexical)``.

+--------------------------------+----------------+----------------+-----------------+
| Test                           | Example        | Actual lexical | Datatype        |
|                                | expected       | form           |                 |
|                                | lexical form   |                |                 |
+================================+================+================+=================+
| ``aggregates/agg-sum-02``      | ``3.21E4``     | ``32100``      | ``xsd:double``  |
+--------------------------------+----------------+----------------+-----------------+
| ``aggregates/agg-avg-02``      | ``2.0``        | ``2``          | ``xsd:decimal`` |
+--------------------------------+----------------+----------------+-----------------+
| ``aggregates/agg-err-02``      | ``2.5E0``      | ``2.5``        | ``xsd:double``  |
+--------------------------------+----------------+----------------+-----------------+
| ``cast/cast-float``            | ``0E0``        | ``0``          | ``xsd:float``   |
+--------------------------------+----------------+----------------+-----------------+
| ``cast/cast-double``           | ``0E0``        | ``0``          | ``xsd:double``  |
+--------------------------------+----------------+----------------+-----------------+
| ``cast/cast-decimal``          | ``1.0``        | ``1``          | ``xsd:decimal`` |
+--------------------------------+----------------+----------------+-----------------+
| ``csv-tsv-res/tsv03``          | ``1.0e6``      | ``1.0E6``      | ``xsd:double``  |
+--------------------------------+----------------+----------------+-----------------+
| ``functions/plus-1-corrected`` | ``3.0``        | ``3``          | ``xsd:decimal`` |
+--------------------------------+----------------+----------------+-----------------+
| ``functions/coalesce01``       | ``2.0``        | ``2``          | ``xsd:decimal`` |
+--------------------------------+----------------+----------------+-----------------+

Some cases contain multiple differing lexical forms. All nine count as
failures under strict RDF-term comparison. The same differences also
appear in the XML serialization tests for eight cases and in the TSV
serialization test for ``tsv03``.

Usage
-----

Query and update text
~~~~~~~~~~~~~~~~~~~~~

The ``sparql(Representation)`` object selects the representation of
query text, update text, and RDF literal lexical forms. Use a store
configured with the same RDF representation. The default ``sparql``
object uses atoms.

You can pass a query or an update request as a single text or a list of
lines. The same input forms work with an external base IRI, a supplied
date and time, and the optional HTTP transport.

+----------------+--------------------------+--------------------------+
| Representation | Whole query              | List of lines            |
+================+==========================+==========================+
| ``atom``       | Atom                     | List of atoms            |
+----------------+--------------------------+--------------------------+
| ``chars``      | List of characters       | List of character lists  |
+----------------+--------------------------+--------------------------+
| ``codes``      | List of backend          | List of character code   |
|                | character codes          | lists                    |
+----------------+--------------------------+--------------------------+

For example, the following update adds a label and the query retrieves
it from the same store.

::

   | ?- create_object(Store, [imports(rdf_store_dynamic)], [], []),
        sparql::update(Store, [
            'PREFIX ex: <http://example.org/>',
            'INSERT DATA {',
            '    ex:item ex:label "Example"@en .',
            '}'
        ]),
        sparql::query(Store, [
            'PREFIX ex: <http://example.org/>',
            'SELECT ?label WHERE {',
            '    ex:item ex:label ?label .',
            '}'
        ], Result),
        abolish_object(Store).

   Result = select([[label-lang_literal('Example', en)]]).

The parser inserts one newline (LF) between consecutive lines and adds
none after the last line. It preserves indentation and blank lines,
including inside long string literals. A ``#`` comment ends at the line
boundary. All lines must use the selected representation. An empty list
denotes empty text, which is a valid update with no operations and an
invalid query.

Queries
~~~~~~~

The ``sparql::query(Store, Text, Result)`` predicate parses and
evaluates subsets of the SELECT, ASK, CONSTRUCT, and DESCRIBE query
forms. The parser supports VERSION, BASE and PREFIX declarations, basic
triple patterns, GRAPH, OPTIONAL, UNION, MINUS, selected FILTER
expressions, BIND, inline and trailing VALUES, property paths,
subqueries, SELECT expressions, COUNT, SUM, AVG, MIN, MAX, SAMPLE,
GROUP_CONCAT, GROUP BY variables and aliased expressions, HAVING,
DISTINCT, REDUCED, ORDER BY expressions, LIMIT, OFFSET, FROM, and FROM
NAMED.

Use the ``sparql::query(Store, Text, Base, Result)`` predicate to supply
an absolute base IRI for resolving relative references. A BASE
declaration in the query can override it.

========== ===============================
Query form Result
========== ===============================
SELECT     ``select(Solutions)``
ASK        ``ask(true)`` or ``ask(false)``
CONSTRUCT  ``construct(Triples)``
DESCRIBE   ``describe(Triples)``
========== ===============================

Each solution is a list of ``Name-Value`` pairs. Variable names are
atoms without the leading ``?`` or ``$``. The DESCRIBE implementation
returns the outgoing triples of each described resource in the default
graph.

The ``sparql`` object resolves FROM and FROM NAMED against named graphs
in the supplied store. FROM merges the selected graphs into the default
graph, keeping blank nodes from different graphs distinct. FROM NAMED
selects the named graphs available to GRAPH patterns. A missing graph
contributes no triples. See `HTTP graph
retrieval <#http-graph-retrieval>`__ to retrieve graph documents from
the network.

Supported expressions include ``SUBSTR``, ``UCASE``, ``LCASE``,
``ENCODE_FOR_URI``, the literal ``q`` flag for ``REGEX`` and
``REPLACE``, and functions for directional language-tagged strings and
triple terms. The engine implements a subset of the XPath datatype
constructors, including range checks for XSD integer-derived types. The
parser accepts IRI-named extension calls. Calls with ``DISTINCT`` and
calls to IRIs other than supported datatype constructors produce
expression errors.

In grouped queries, ORDER BY uses an implicit SAMPLE aggregate for
ungrouped variables from the query pattern, including references in
correlated EXISTS and NOT EXISTS patterns.

Updates
~~~~~~~

The ``sparql::update(Store, Text)`` predicate parses the entire request
before executing any operation. It supports CREATE, CLEAR, DROP, ADD,
COPY, MOVE, INSERT DATA, DELETE DATA, DELETE WHERE, and DELETE and
INSERT templates with WHERE. The WITH clause selects a target graph.
USING and USING NAMED select source graphs from the store in the same
way as FROM and FROM NAMED.

If the store implements ``rdf_store_atomic_protocol``, the engine runs
the request as a single transaction. Each operation sees the changes
made by earlier operations in the request. If the request fails or
raises an exception, the store discards the working state. For graph
management and LOAD, ``SILENT`` allows the request to continue after an
operation error. Rollback errors still propagate.

Parsing and algebra
~~~~~~~~~~~~~~~~~~~

The ``sparql_parser(Representation)::parse(Text, Query)`` predicate
translates a query into a query form and an algebra term. The
``parse/3`` predicate also accepts an external base IRI. The
``parse_update/2`` predicate translates an update request into a list of
operations. All three predicates accept the `query and update
text <#query-and-update-text>`__ representations described above. The
``parse_result_term/2`` predicate takes a single TSV field.

The ``sparql::evaluate(Store, Query, Result)`` predicate accepts a
parsed or programmatically constructed query. The
``sparql_algebra::evaluate(Store, Algebra, Solutions)`` predicate
evaluates an algebra term against the default graph. The ``evaluate/4``
predicate takes the active graph as its second argument. The
``sparql_algebra(Representation)`` object selects the RDF literal
representation.

Use ``var(Name)`` to represent a variable in an algebra term. The parser
translates blank node labels in query patterns to internal variables and
excludes them from ``SELECT *`` using ``visible(Algebra)``. Other
supported terms include the following.

- ``bgp(Patterns)``, ``table(Solutions)``, and
  ``table(Variables, Solutions)``
- ``join(Left, Right)``, ``union(Left, Right)``, ``minus(Left, Right)``,
  ``left_join(Left, Right)``, and ``left_join(Left, Right, Expression)``
- ``graph(Graph, Algebra)`` and ``graph_12(Graph, Algebra)``
- ``filter(Expression, Algebra)`` and
  ``extend(Variable, Expression, Algebra)``
- ``aggregate(Grouping, Aggregates, Algebra)``,
  ``project(Variables, Algebra)``, ``distinct(Algebra)``, and
  ``order(Conditions, Algebra)``
- ``slice(Offset, Limit, Algebra)``, where ``none`` means no upper bound

The engine uses cardinality estimates to order basic graph patterns when
the store or dataset view implements ``rdf_store_estimate_protocol``. On
backends supporting threads, the ``sparql`` object's ``query/3``,
``query/4``, ``query_at/4``, ``query_at/5``, and ``evaluate/3``
predicates use one indexed snapshot if the store implements
``rdf_store_atomic_protocol``. On single-threaded backends, they
evaluate the original store directly. Direct calls to ``sparql_algebra``
do not automatically capture a store-wide snapshot.

Serializing results
~~~~~~~~~~~~~~~~~~~

The ``sparql_results::serialize(Format, Result, Text)`` predicate
serializes ASK and SELECT results as JSON or XML. It also serializes
SELECT results as CSV or TSV. Use ``json``, ``xml``, ``csv``, or ``tsv``
as the format. The ``sparql_results(Representation)`` object uses the
selected representation for both literal lexical forms and serialized
text.

For SELECT, supply ``select(Variables, Solutions)``. The variable list
determines the columns and their order. The
``sparql_parser(Representation)::select_variables(Query, Variables)``
predicate extracts this list from a parsed SELECT query and preserves
explicit projection order.

Supplying the current date and time
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The ``sparql::query_at(Store, Text, DateTime, Result)`` and
``sparql::update_at(Store, Text, DateTime)`` predicates use the supplied
value for every ``NOW()`` call in the request. Supply a normalized
``dateTime(Year, Month, Day, Hours, Minutes, Seconds, Offset)`` value
with an explicit time zone offset in minutes. The caller is responsible
for the current instant and its offset.

::

   | ?- create_object(Store, [imports(rdf_store_dynamic)], [], []),
        sparql::query_at(Store, 'SELECT (NOW() AS ?now) WHERE {}',
            dateTime(2026, 7, 1, 12, 0, 0, 120), Result),
        abolish_object(Store).

The ``sparql::query_at(Store, Text, Base, DateTime, Result)`` predicate
also accepts an external base IRI. The
``sparql_algebra::with_current_datetime/3`` predicate provides the same
preparation for programmatically constructed terms. The implicit time
zone for dateTime values without a time zone remains UTC even when the
supplied value has a different offset.

HTTP graph retrieval
~~~~~~~~~~~~~~~~~~~~

The `optional HTTP loader <#loading>`__ requires a backend supported by
``http_client``. It loads two objects that retrieve RDF documents for
local evaluation. Both support Turtle, N-Triples, and RDF/XML responses
using their standard media types.

- The ``sparql_query_http::query(Store, Text, Result)`` predicate
  retrieves the documents named by FROM and FROM NAMED. The supplied
  store is unchanged.
- The ``sparql_update_http::execute(Store, Text)`` predicate retrieves
  documents for LOAD, USING, and USING NAMED. The regular
  ``sparql::update/2`` predicate reports an error for LOAD unless SILENT
  is specified.

The ``sparql_query_http(Representation)`` and
``sparql_update_http(Representation)`` objects accept the same text
representations as ``sparql(Representation)``.

With ``VERSION "1.2"`` or ``VERSION "1.2-basic"``, LOAD without an INTO
GRAPH clause also accepts TriG and N-Quads datasets. The engine merges
their default and named graphs into the store, preserves empty named
graphs in TriG, and allocates fresh blank nodes for each document. LOAD
with INTO GRAPH accepts graph documents only.

SPARQL versions
~~~~~~~~~~~~~~~

SPARQL 1.1 query and update parsing supports codepoint escapes in
keywords, names, punctuation, string literals, and IRI references.
SPARQL 1.2 restricts these escapes to string literals and IRI
references.

Effective boolean values follow SPARQL 1.1 by default. A
``VERSION "1.2"`` or ``VERSION "1.2-basic"`` directive selects the
SPARQL 1.2 rules for expressions. For SPARQL 1.2, equality returns false
for valid literals from the supported disjoint string, boolean, numeric,
language-tagged, and directional-string value spaces. Triple-term
equality combines component comparisons using the three-valued logical
AND rules. For ``EXISTS`` and ``NOT EXISTS``, those versions also carry
the current solution into nested graph patterns, including ``VALUES``
and subqueries. The ``1.2-basic`` profile rejects triple-term and
reification syntax. An explicit ``VERSION "1.1"`` also rejects
directional literals and the SPARQL 1.2 triple-term and
directional-string functions. For SPARQL 1.2 queries, a ``GRAPH``
variable can bind to an IRI or a blank node graph name. SPARQL 1.1
queries only bind IRI graph names.

Limitations
-----------

- Support for query forms, expressions, aggregates, grouping, property
  paths, algebra operators, and updates is incomplete. Federated
  ``SERVICE`` queries are unsupported.
- Strict RDF-term comparison reports `numeric lexical form
  mismatches <#numeric-lexical-forms>`__ in the W3C SPARQL 1.1 tests
  even when the numeric values agree.
- CSV serialization loses RDF term type information and can be
  ambiguous.
- Stores without ``rdf_store_atomic_protocol`` can retain changes from
  earlier operations if a later operation fails. Even with transactional
  stores, the original state cannot be guaranteed if both commit and
  rollback fail.
- Query snapshots and transaction working copies take more time and
  memory as the store grows. On threaded backends, transactional updates
  hold the store lock throughout the request, including HTTP document
  retrieval.
- The backend's integer range limits floating-point to decimal
  conversions and some calculations in ``xsd_datatypes``. Integer
  overflow is possible. Digest functions require enough range for the
  32-bit word arithmetic in the ``hashes`` library.
- On backends without Unicode support, IRI and blank node label atoms
  use explicitly encoded UTF-8 octets. Query and update code lists also
  use UTF-8 octets, while RDF literal code lists use Unicode scalar
  values.
- On backends that cannot represent U+0000 in atoms, including ECLiPSe
  and GNU Prolog, use ``codes`` for queries, updates, stores, and
  results containing such literals.
- The default ``NOW()`` implementation is not SPARQL-conformant. The
  ``os::date_time/7`` predicate supplies no time zone offset, so the
  engine returns a date and time without one. Comparisons assume UTC for
  values without an offset and can give incorrect results when the local
  time differs from UTC. See `Supplying the current date and
  time <#supplying-the-current-date-and-time>`__ for how to provide an
  explicit offset.

Standards
---------

- `SPARQL Query Language for RDF
  (1.0) <https://www.w3.org/TR/2008/REC-rdf-sparql-query-20080115/>`__
- `SPARQL 1.1 Query Language <https://www.w3.org/TR/sparql11-query/>`__
- `SPARQL 1.1 Update <https://www.w3.org/TR/sparql11-update/>`__
- SPARQL query results in
  `JSON <https://www.w3.org/TR/sparql11-results-json/>`__,
  `XML <https://www.w3.org/TR/rdf-sparql-XMLres/>`__, and `CSV and
  TSV <https://www.w3.org/TR/sparql11-results-csv-tsv/>`__
- `SPARQL 1.2 Query Language <https://www.w3.org/TR/sparql12-query/>`__
  and `SPARQL 1.2 Update <https://www.w3.org/TR/sparql12-update/>`__
  (W3C Working Drafts dated 20 December 2026)
