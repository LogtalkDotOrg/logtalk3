.. _library_rdf:

``rdf``
=======

This library implements the Resource Description Framework (RDF) 1.1 and
RDF 1.2 abstract data model terms, triples, and quads, as specified by
the ``rdf_term_protocol`` protocol of the ``rdf_protocols`` library,
plus objects for the standard RDF, RDF Schema, XML Schema datatypes, and
OWL 2 vocabularies and a category with RDF types for type-checking and
generating arbitrary terms:

- ``rdf`` - term constructors, type-checking predicates, accessors, and
  comparison
- ``rdf_vocabulary``, ``rdfs_vocabulary``, ``xsd_vocabulary``, and
  ``owl_vocabulary`` - vocabulary objects implementing the
  ``rdf_vocabulary_protocol`` protocol
- ``rdf_types`` - category adding RDF types to the ``type`` library
  object
- ``rdf_facts`` - conversion of statements to and from plain Prolog
  facts

RDF 1.2 is still a work in progress at the W3C. This library supports
the RDF 1.2 triple terms and directional language-tagged strings and may
be adjusted when the specifications become W3C Recommendations.

API documentation
-----------------

Open the
`../../apis/library_index.html#rdf <../../apis/library_index.html#rdf>`__
link in a web browser.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(rdf(loader)).

The library also loads the ``options``, ``rdf_protocols``, ``iri``, and
``xsd_datatypes`` libraries.

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(rdf(tester)).

Term representation
-------------------

See the ``rdf_protocols`` library documentation for the representation
of terms, triples, and quads. In summary, IRIs, blank nodes, literals,
and triple terms are represented by the ground terms ``iri(IRI)``,
``bnode(Label)``, ``literal(Lexical, Datatype)``,
``lang_literal(Lexical, Tag)``,
``dir_lang_literal(Lexical, Tag, Direction)``, and
``triple_term(Subject, Predicate, Object)``, with all arguments (except
the nested terms of triple terms and literal lexical forms) represented
by atoms. On backends without Unicode support, IRI and blank-node label
atoms use explicitly encoded UTF-8 octets; constructors decode these
octets for lexical validation. The ``rdf(Representation)`` object
selects the representation of every literal lexical form: ``atom``,
``chars``, or ``codes``. Codes are Unicode scalar values. The ``rdf``
object is an alias for ``rdf(atom)``. In particular, select ``codes``
when literal text must contain U+0000 on a backend that cannot represent
it in atoms. The ``rdf_text(Representation)`` object converts between a
selected representation and character codes. Triples are
``t(Subject, Predicate, Object)`` terms and quads are
``q(Subject, Predicate, Object, Graph)`` terms.

Usage
-----

Constructing terms
~~~~~~~~~~~~~~~~~~

The constructors validate their arguments and throw standard errors when
they are invalid:

::

   | ?- rdf::new_iri('http://example.org/a', Term).
   Term = iri('http://example.org/a').

   | ?- rdf::new_iri('a/b', Term).
   ERROR: domain_error(iri, 'a/b')

   | ?- rdf::new_literal('12', 'http://www.w3.org/2001/XMLSchema#integer', Term).
   Term = literal('12', 'http://www.w3.org/2001/XMLSchema#integer').

   | ?- rdf::new_lang_literal(chat, 'FR-ca', Term).
   Term = lang_literal(chat, 'fr-ca').

   | ?- rdf::new_dir_lang_literal(salam, ar, rtl, Term).
   Term = dir_lang_literal(salam, ar, rtl).

The datatype of literals created using the ``new_literal/3`` predicate
cannot be ``rdf:langString`` or ``rdf:dirLangString``. Lexical forms are
not checked against the datatypes by the constructors. Use the
``well_typed_literal/1`` predicate to check literals with datatypes
supported by the ``xsd_datatypes`` library:

::

   | ?- rdf::well_typed_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#integer')).
   false.

The ``canonical_literal/2`` predicate maps a well-typed literal with a
datatype supported by the ``xsd_datatypes`` library to the literal with
the canonical lexical form of the corresponding value (and fails
otherwise):

::

   | ?- rdf::canonical_literal(literal('01', 'http://www.w3.org/2001/XMLSchema#integer'), Canonical).
   Canonical = literal('1', 'http://www.w3.org/2001/XMLSchema#integer').

The ``same_value/2`` predicate compares two literals by value (using the
``equal/4`` predicate of the ``xsd_datatypes`` library) when they are
well-typed literals with supported datatypes; all other literals are the
same value only when they are the same term:

::

   | ?- rdf::same_value(literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), literal('1.0', 'http://www.w3.org/2001/XMLSchema#decimal')).
   true.

Checking terms and statements
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The type-checking predicates only check the term structure (including
the position rules), which makes them cheap enough for validating
statements before adding them to a graph or dataset: literals cannot be
subjects or predicates, blank nodes cannot be predicates, and triple
terms (RDF 1.2) can only be objects:

::

   | ?- rdf::well_formed_triple(t(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(hello, en))).
   true.

   | ?- rdf::well_formed_triple(t(lang_literal(hello, en), iri('http://example.org/p'), iri('http://example.org/o'))).
   false.

   | ?- rdf::well_formed_quad(q(iri('http://example.org/s'), iri('http://example.org/p'), iri('http://example.org/o'), default)).
   true.

The ``valid_term/1``, ``valid_triple/1``, and ``valid_quad/1``
predicates also check the lexical validity of the terms (valid IRIs and
blank node labels, well-formed lowercase language tags, and well-typed
literals), which is useful for terms created without using the
constructors:

::

   | ?- rdf::valid_triple(t(iri('http://example.org/s'), iri('http://example.org/p'), literal('abc', 'http://www.w3.org/2001/XMLSchema#integer'))).
   false.

   | ?- rdf::valid_triple(t(iri('http://example.org/s'), iri('http://example.org/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))).
   true.

Accessors, comparison, and RDF version
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

::

   | ?- rdf::datatype(lang_literal(chat, fr), Datatype).
   Datatype = 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString'.

   | ?- rdf::compare_terms(Order, bnode(b), iri('http://example.org/a')).
   Order = (<).

   | ?- rdf::rdf_version(t(iri(s), iri(p), triple_term(iri(a), iri(p), iri(o))), Version).
   Version = '1.2'.

The ``compare_terms/3`` predicate orders terms as follows: blank nodes,
then IRIs, then literals, then triple terms. This order is independent
of the term representation, unlike the standard order of terms.

Vocabularies
~~~~~~~~~~~~

The vocabulary objects provide the namespace and the IRIs of the terms
of the RDF (including the RDF 1.2 ``rdf:reifies`` property and
``rdf:dirLangString`` datatype), RDF Schema, XML Schema datatypes, and
OWL 2 vocabularies:

::

   | ?- rdf_vocabulary::iri(type, IRI).
   IRI = 'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'.

   | ?- rdfs_vocabulary::term(subClassOf, Term).
   Term = iri('http://www.w3.org/2000/01/rdf-schema#subClassOf').

   | ?- xsd_vocabulary::iri(LocalName, 'http://www.w3.org/2001/XMLSchema#integer').
   LocalName = integer.

   | ?- owl_vocabulary::namespace(Namespace).
   Namespace = 'http://www.w3.org/2002/07/owl#'.

The ``rdf_vocabulary`` object also provides the container membership
properties (``rdf:_1``, ``rdf:_2``, ...) using the
``container_membership_property/2`` predicate (in both directions):

::

   | ?- rdf_vocabulary::container_membership_property(3, IRI).
   IRI = 'http://www.w3.org/1999/02/22-rdf-syntax-ns#_3'.

Types and arbitrary terms
~~~~~~~~~~~~~~~~~~~~~~~~~

The ``rdf_types`` category adds the ``rdf_iri``, ``rdf_bnode``,
``rdf_literal``, ``rdf_dir_lang_literal``, ``rdf_triple_term``,
``rdf_term``, ``rdf_triple``, and ``rdf_quad`` types to the ``type``
object for type-checking and for generating arbitrary terms (e.g. for
property-based testing with ``lgtunit``):

::

   | ?- type::check(rdf_triple, t(iri('http://example.org/s'), iri('http://example.org/p'), bnode(b1))).
   true.

   | ?- type::arbitrary(rdf_triple, Triple).
   Triple = t(iri('http://example.org/r123'), iri('http://example.org/r456'), bnode(b789)).

The types and generators that can contain literals also accept a
representation argument, for example ``rdf_literal(codes)`` or
``rdf_quad(chars)``. The original unparameterized types and generators
use atom lexical forms.

The ``rdf_literal``, ``rdf_term``, ``rdf_triple``, and ``rdf_quad``
generators only create RDF 1.1 terms. Use the ``rdf_dir_lang_literal``
and ``rdf_triple_term`` types to generate RDF 1.2 terms.

Statements as facts
~~~~~~~~~~~~~~~~~~~

The ``rdf_facts(Representation)`` object selects the literal lexical
form representation; ``rdf_facts`` defaults to atoms.

The ``rdf_facts`` object converts lists of statements (triples and
quads) to and from lists of plain Prolog facts, making RDF data
available to code that expects facts (e.g., Datalog, Souffle, or ASP
programs, tabled predicates, or user predicates) and importing the facts
computed by that code. The facts are never asserted by these predicates.
The ``rdf_graph``, ``rdf_dataset``, and ``rdf_store`` libraries use this
object to define their ``as_facts`` and ``from_facts`` (``add_facts``
for stores) predicates, which are usually more convenient:

::

   | ?- rdf_facts::statements_to_facts([t(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(hello, en))], Facts, []).
   Facts = [triple(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(hello, en))].

   | ?- rdf_facts::facts_to_statements([triple(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(hello, en))], Statements, []).
   Statements = [t(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(hello, en))].

The facts are returned sorted and without duplicates. The behavior is
selected using options (see the ``rdf_facts_protocol`` protocol):

+--------------------------+-----------------+----------------+----------------------+
| Option                   | Values          | Default        | Description          |
+==========================+=================+================+======================+
| ``shape(Shape)``         | ``triple``,     | ``triple``     | ``triple(S, P, O)``  |
|                          | ``quad``        |                | facts for the        |
|                          |                 |                | statements in a      |
|                          |                 |                | single graph or      |
|                          |                 |                | ``quad(S, P, O, G)`` |
|                          |                 |                | facts (with          |
|                          |                 |                | ``default`` for the  |
|                          |                 |                | default graph)       |
+--------------------------+-----------------+----------------+----------------------+
| ``functor(Name)``        | atom            | ``default``    | name of the facts    |
|                          |                 |                | (``default`` means   |
|                          |                 |                | ``triple`` or        |
|                          |                 |                | ``quad``, depending  |
|                          |                 |                | on the shape)        |
+--------------------------+-----------------+----------------+----------------------+
| ``terms(Encoding)``      | ``structured``, | ``structured`` | terms as they are or |
|                          | ``flat``        |                | every term as an     |
|                          |                 |                | atom                 |
+--------------------------+-----------------+----------------+----------------------+
| ``triple_terms(Mode)``   | ``nested``,     | ``nested``     | RDF 1.2 triple terms |
|                          | ``reified``     |                | kept inline or       |
|                          |                 |                | replaced by          |
|                          |                 |                | identifiers          |
+--------------------------+-----------------+----------------+----------------------+
| ``graph(Graph)``         | ``default``,    | ``default``    | graph exported or    |
|                          | IRI or blank    |                | imported using       |
|                          | node            |                | triple facts         |
+--------------------------+-----------------+----------------+----------------------+
| ``graph_facts(Boolean)`` | ``true``,       | ``false``      | ``graph(Name)``      |
|                          | ``false``       |                | facts for named      |
|                          |                 |                | graphs, including    |
|                          |                 |                | empty ones (quad     |
|                          |                 |                | facts)               |
+--------------------------+-----------------+----------------+----------------------+
| ``other_facts(Mode)``    | ``error``,      | ``error``      | what to do with      |
|                          | ``ignore``      |                | unexpected facts     |
|                          |                 |                | when importing       |
+--------------------------+-----------------+----------------+----------------------+

The ``flat`` encoding represents terms by atoms in the N-Triples syntax,
which is what engines whose constants are atoms or symbols need. The
atoms can be read by the ``n_triples`` parser:

::

   | ?- rdf_facts::statements_to_facts([q(bnode(b1), iri('http://example.org/p'), lang_literal(hello, en), iri('http://example.org/g'))], Facts, [shape(quad), terms(flat)]).
   Facts = [quad('_:b1', '<http://example.org/p>', '"hello"@en', '<http://example.org/g>')].

RDF 1.2 triple terms can be kept inline (``nested``, the default) or,
for engines that cannot represent or join on nested terms, replaced by
identifiers (``reified``) with their components written in
``triple_term/4`` facts. The identifier is the atom representing the
triple term in the flat encoding, which means that equal triple terms
have the same identifier in different conversions:

::

   | ?- rdf_facts::statements_to_facts([t(iri(s), iri(p), triple_term(iri(a), iri(b), iri(c)))], Facts, [terms(flat), triple_terms(reified)]).
   Facts = [triple('<s>', '<p>', '<<( <a> <b> <c> )>>'), triple_term('<<( <a> <b> <c> )>>', '<a>', '<b>', '<c>')].

When importing facts, any atom can be used as a triple term identifier
provided that there is a ``triple_term/4`` fact for it. The
``other_facts(ignore)`` option allows importing lists of facts that
include facts of other predicates (e.g., the result of running a
program).

Limitations
-----------

- The type-checking predicates (``is_term/1``, ``well_formed_triple/1``,
  etc.) only check the term structure. The lexical validity of IRIs,
  blank node labels, and language tags is checked by the constructors
  and by the ``valid_term/1``, ``valid_triple/1``, and ``valid_quad/1``
  predicates. Terms created without using the constructors may thus
  contain invalid IRIs or labels unless checked.
- IRIs must be absolute IRIs valid as per RFC 3987 (using the ``iri``
  library). Relative IRIs must be resolved before creating IRI terms.
- Blank node labels must be valid in both the N-Triples and Turtle
  syntaxes. Labels containing a colon, which are valid in N-Triples
  only, are rejected.
- Language tags are only checked to be syntactically well-formed (a
  sequence of letters followed by zero or more hyphen-separated
  sequences of letters and digits). There are no checks of the subtags
  against the IANA language subtag registry and no tag normalization
  other than conversion to lowercase (ASCII letters only).
- Lexical forms are never checked by the constructors against the
  character restrictions of any syntax. Serializers are responsible for
  escaping.
- Terms (and the ``compare_terms/3`` predicate) compare literals by
  lexical form (e.g. ``1`` and ``01`` are different integer literals).
  Use the ``same_value/2`` predicate to compare literals by value, and
  the ``canonical_literal/2`` predicate to map literals to their
  canonical lexical form. There is no ordering of literals by value.
- The ``compare_terms/3`` predicate uses the standard order of atoms for
  IRIs, labels, datatypes, and language tags, and orders lexical forms
  by their text.
- The vocabulary objects list the terms of the W3C specifications but
  not the RDF/XML syntax terms and the deprecated terms. The container
  membership properties (``rdf:_1``, ``rdf:_2``, ...) are only available
  using the ``container_membership_property/2`` predicate of the
  ``rdf_vocabulary`` object.
- The generators of arbitrary terms create IRIs and labels from a small
  range of integers and are not intended to produce large or diverse
  graphs.
- The flat encoding of terms in facts does not map literals to Prolog
  numbers or booleans (which would lose the datatype and the lexical
  form). Terms that cannot be read back from their flat representation
  are rejected when exporting (``domain_error(rdf_flat_term, Term)``):
  blank nodes with an empty label or a label containing a space (which
  separates the terms in the N-Triples syntax; the constructors never
  create such labels) and language tags that are not a sequence of
  letters, digits, and hyphens starting with a letter (or that end with
  a base direction). When importing, language tags are converted to
  lowercase.
- The identifiers of reified triple terms are looked up in lists:
  importing facts with a very large number of ``triple_term/4`` facts is
  quadratic.

Standards
---------

- RDF 1.1 Concepts and Abstract Syntax
- RDF 1.2 Concepts and Abstract Syntax (Candidate Recommendation)
- RDF 1.1 N-Triples and Turtle (blank node labels)
- RFC 3987: Internationalized Resource Identifiers (IRIs)
