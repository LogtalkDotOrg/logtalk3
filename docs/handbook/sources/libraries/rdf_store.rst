.. _library_rdf_store:

``rdf_store``
=============

This library implements mutable RDF stores, as specified by the
``rdf_store_protocol`` protocol of the ``rdf_protocols`` library. A
store holds a set of well-formed quads (see the ``rdf`` library) and is
an object: its state is kept in the dynamic predicates of the object,
which is the opposite of the immutable ``rdf_graph`` and ``rdf_dataset``
libraries, where each update returns a new graph or dataset. Stores are
meant for large or long-lived data, for loading documents using the
streaming interface of the parsers, and for application state that is
updated over time.

API documentation
-----------------

Open the
`../../apis/library_index.html#rdf-store <../../apis/library_index.html#rdf-store>`__
link in a web browser.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(rdf_store(loader)).

The library also loads the ``rdf`` and ``rdf_protocols`` libraries.

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(rdf_store(tester)).

Usage
-----

A store is defined by importing a storage category:

::

   :- object(kb,
       imports(rdf_store_dynamic)).
   :- end_object.

The object can also be created dynamically:

::

   | ?- create_object(kb, [imports(rdf_store_dynamic)], [], []).

The object importing the storage category does not need to be dynamic:
only the predicates used to store the quads are dynamic. There can be
any number of stores, each one an object.

Statements are triples ``t(Subject, Predicate, Object)`` (which denote
quads in the default graph) and quads
``q(Subject, Predicate, Object, Graph)``, where the graph is ``default``
or an IRI or blank node term:

::

   | ?- kb::add(t(iri(alice), iri(knows), iri(bob))).
   yes

   | ?- kb::add(q(iri(alice), iri(name), literal('Alice', 'http://www.w3.org/2001/XMLSchema#string'), iri(people))).
   yes

   | ?- kb::size(Size).
   Size = 2.

The ``add_all/1`` predicate adds a list of statements: the list is
checked before any statement is added, so the store is unchanged if it
contains an invalid statement. The ``contains/1`` predicate tests if a
ground statement is in the store.

The ``match/1`` predicate enumerates, by backtracking, the statements
that unify with a pattern. A triple pattern only matches the default
graph. When the graph position of a quad pattern is unbound, it ranges
over the default graph and all the named graphs:

::

   | ?- findall(Graph, kb::match(q(iri(alice), _, _, Graph)), Graphs).
   Graphs = [default, iri(people)].

The ``quads/1`` and ``triples/2`` predicates return sorted lists, and
the ``subjects/1``, ``predicates/1``, ``objects/1``, ``bnodes/1``, and
``graph_names/1`` predicates return sorted sets. The statements are
removed using the ``remove/1``, ``remove_all/1``, ``remove_matching/1``,
``remove_graph/1``, and ``clear/0`` predicates:

::

   | ?- kb::remove_matching(q(iri(alice), _, _, _)), kb::size(Size).
   Size = 0.

The logical update view is assumed: the solutions of a ``match/1`` call
are not affected by updates made after the call started. It is therefore
safe to remove the statements being enumerated:

::

   | ?- findall(Quad, (Quad = q(_, _, _, _), kb::match(Quad), kb::remove(Quad)), Quads).

Named graphs
~~~~~~~~~~~~

As in the ``rdf_dataset`` library, named graphs are first-class. The
``add_graph/1`` predicate adds a (possibly empty) named graph, the
``has_graph/1`` predicate tests if a named graph exists, and a named
graph remains in the store when its last quad is removed. Use the
``remove_graph/1`` predicate to remove a named graph and its quads (for
the default graph, it only removes its quads). Empty graphs are listed
by the ``graph_names/1`` predicate but do not count for the store size.

Loading documents
~~~~~~~~~~~~~~~~~

Stores implement the ``rdf_handler_protocol`` protocol: any parser can
be used to stream the statements of a document into a store, without
building the list of statements in memory:

::

   | ?- n_triples::parse_to(file('data.nt'), kb, []).

   | ?- turtle::parse_to(file('data.ttl'), kb, [base('http://example.org/')]).

   | ?- trig::parse_to(file('data.trig'), kb, []).

Blank nodes in different documents are different blank nodes even if
they have the same label. When a blank node label of a document is
already in use in the store, the blank node is renamed by appending an
underscore and a number to the label (the same renaming used by the
``merge/3`` predicates of the ``rdf_graph`` and ``rdf_dataset``
libraries), and the same renaming is used for all the occurrences of the
label in the document, including in triple terms and as graph names.
Loading the same document twice therefore doubles the number of blank
nodes:

::

   | ?- n_triples::parse_to(atom('_:a <http://e/p> <http://e/o> .\n'), kb, [bnode_labels(keep)]),
        n_triples::parse_to(atom('_:a <http://e/p> <http://e/o> .\n'), kb, [bnode_labels(keep)]),
        kb::bnodes(BNodes).
   BNodes = [bnode(a), bnode(a_1)].

The ``add/1`` and ``add_all/1`` predicates never rename blank nodes: the
same label denotes the same blank node.

The statements are added as they are found and are not removed when a
syntax error is found. To load a document all or nothing, parse it into
a list of statements and use the ``add_all/1`` predicate:

::

   | ?- turtle::parse(file('data.ttl'), Statements), kb::add_all(Statements).

Facts
~~~~~

The ``as_facts/1-2`` predicates convert the store to a sorted list of
facts and the ``add_facts/1-2`` predicates add the statements
represented by a list of facts to the store (the facts are not asserted
by ``as_facts/1-2``; see the ``rdf_graph``, ``rdf_dataset``, and ``rdf``
libraries documentation for the options). By default, the facts are
``quad(Subject, Predicate, Object, Graph)`` facts:

::

   | ?- kb::clear, kb::add(t(iri(alice), iri(knows), iri(bob))), kb::as_facts(Facts).
   Facts = [quad(iri(alice), iri(knows), iri(bob), default)].

   | ?- kb::as_facts(Facts, [shape(triple), terms(flat)]).
   Facts = [triple('<alice>', '<knows>', '<bob>')].

   | ?- kb::add_facts([triple('<alice>', '<name>', '"Alice"')], [shape(triple), terms(flat)]).
   true.

The facts are converted and checked before any statement is added, which
means that the store is unchanged when an error is found. As with the
``add_all/1`` predicate, blank nodes are not renamed (the same label
denotes the same blank node). There is no ``from_facts`` predicate
because a store is not a term that can be returned.

Graphs, datasets, and serialization
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The store interoperates with the other RDF libraries using lists of
statements, which avoids dependencies between the libraries:

::

   | ?- kb::triples(default, Triples), rdf_graph::new(Triples, Graph).

   | ?- kb::quads(Quads), rdf_dataset::new(Quads, Dataset).

   | ?- kb::quads(Quads), n_quads::serialize(file('out.nq'), Quads, []).

   | ?- rdf_dataset::quads(Dataset, Quads), kb::add_all(Quads).

Stores can be compared with graphs and datasets modulo blank node
renaming using the ``rdf_isomorphism`` library, and canonicalized using
the ``rdf_canonicalization`` library.

Transactions
~~~~~~~~~~~~

The ``transaction/1`` predicate calls a closure with a working store
containing the original quads and named graphs. It commits the working
state if the closure succeeds and discards it if the closure fails or
throws an exception. The working store is only available during the
closure. The closure must use the supplied working store, not the
original store. The ``snapshot/2`` predicate returns a consistent list
of quads and named graph names, including empty graphs. The
``apply_changes/2`` predicate applies a list of deletions followed by
insertions with rollback on error.

Concurrency
~~~~~~~~~~~

Store updates and deterministic ``rdf_store_protocol`` reads share a
mutex. On backends supporting threads, the ``match/1`` predicate
collects matching quads under the same synchronization and enumerates
the snapshot after synchronization ends. On single-threaded backends, it
enumerates the storage directly. Separate read calls can still observe
different store states.

Storages
--------

The ``rdf_store_common`` category implements the ``rdf_store_protocol``,
``rdf_store_atomic_protocol``, and ``rdf_handler_protocol`` protocols
(validating the statements, discarding duplicates, creating named
graphs, renaming blank nodes, and synchronizing the updates) on top of a
small set of storage primitives specified by the
``rdf_store_backend_protocol`` protocol. A storage option is a category
that extends ``rdf_store_common`` and defines these primitives:

+----------------------------------+----------------------------------+
| Primitive                        | Purpose                          |
+==================================+==================================+
| ``store_insert/4``,              | insert a quad that is not in the |
| ``store_delete/4``               | store, delete a quad that is     |
+----------------------------------+----------------------------------+
| ``store_lookup/4``               | enumerate the quads that unify   |
|                                  | with a pattern                   |
+----------------------------------+----------------------------------+
| ``store_count/1``                | number of quads                  |
+----------------------------------+----------------------------------+
| ``store_insert_graph/1``,        | recorded named graphs            |
| ``store_delete_graph/1``,        |                                  |
| ``store_graph/1``                |                                  |
+----------------------------------+----------------------------------+
| ``store_bnode_in_use/1``         | test if a blank node label       |
|                                  | occurs in the store              |
+----------------------------------+----------------------------------+
| ``store_clear/0``                | remove everything                |
+----------------------------------+----------------------------------+

The common code guarantees ground and well-formed arguments, no
duplicates, and no concurrent updates, which keeps new storages small.
The library provides the ``rdf_store_dynamic`` storage, which is also
the one to use in most cases.

The ``rdf_store_dynamic`` storage
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Import ``rdf_store_dynamic(Representation)`` to select ``atom``,
``chars``, or ``codes`` literal lexical forms. The non-parametric
``rdf_store_dynamic`` uses atoms. All statements in a store must use the
selected representation.

The quads are kept in four dynamic predicates (indexes) of the importing
object: subject-predicate-object, predicate-object-subject,
object-subject-predicate, and graph-subject-predicate-object. The first
argument of the clauses of each index is an atomic key derived from the
leading term of the index (the atom inside an IRI or blank node term,
the lexical form or a hash of a literal, ``default`` for the default
graph, and a fixed atom for triple terms), which makes first-argument
indexing effective in all backend Prolog compilers (in particular in
those that do not index compound terms deeply). The full terms are also
stored and unified when matching, so the key is only an indexing hint
and terms with the same key (e.g., an IRI and a blank node with the same
atom) cost a few extra candidates but never wrong answers. The store
maintains a count for each leading key and uses the smallest count to
select an index. It implements the optional
``rdf_store_estimate_protocol``, allowing query engines to use these
counts as approximate pattern cardinalities. Estimates are not
synchronized with updates and can reflect an intermediate state.

Persistent data structures (e.g., the dictionaries of the ``rdf_graph``
and ``rdf_dataset`` libraries or the ``tries`` library) are not good
storages for mutable stores: they would have to be kept in a single
dynamic fact, and every update would copy part of (or, for tries,
rebuild a path in) the structure and replace the fact. For large stores,
use the immutable libraries when the program can thread the graph or
dataset, and the ``rdf_store_dynamic`` storage when it cannot.

Limitations
-----------

- Storage is in memory only and does not provide persistence. The
  ``transaction/1`` predicate evaluates a closure against a temporary
  store and commits its contents under the store synchronization. If
  commit and rollback both fail, it reports both errors and the original
  state cannot be guaranteed.
- The ``apply_changes/2`` predicate snapshots all quads and named graphs
  before applying changes, using time and memory proportional to the
  store size.
- A transaction holds the store synchronization while its closure runs
  and copies the store for its working state. Commit applies only the
  changed statements and graph names. Avoid calling the original store
  from the closure, which would attempt to reacquire the same
  synchronization.
- A store loads one document at a time (the blank node renaming state is
  kept in the store): concurrent loads into the same store must be
  serialized by the caller.
- The prefixes, base IRI, and RDF version events sent by the parsers are
  ignored. Use the ``rdf_version/1`` predicate to compute the version
  required by the quads in a store.
- The ``rdf_store_dynamic`` storage selects a single index per lookup.
  Counts are per leading key across all graphs and may overestimate a
  specific pattern. The size of a graph (``size/2``) is computed by
  enumerating its quads.
- On backends supporting threads, the ``match/1`` predicate collects its
  matching quads before enumerating them, using memory proportional to
  the matches.
- Blank node labels, IRIs, and other terms are not validated lexically
  (only the term structure is checked, as in the ``rdf_graph`` and
  ``rdf_dataset`` libraries).
