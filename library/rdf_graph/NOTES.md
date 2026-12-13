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


`rdf_graph`
===========

This library implements immutable RDF graphs, as specified by the
`rdf_graph_protocol` protocol of the `rdf_protocols` library. A graph is
a set of well-formed triples (see the `rdf` library). Graph representations
are opaque terms that must only be accessed using the library predicates.

The graphs are implemented by the `rdf_graph(Dictionary)` parametric object
where the parameter is the dictionary object (see the `dictionaries` library)
used to represent the graph indexes. A non-parametric `rdf_graph` object using
the `avltree` dictionary is also provided. Using the `uses/2` directive with a
parameter variable allows switching between dictionary implementations without
code changes:

	:- uses(rdf_graph(avltree), [
        add/3, match/2, size/2
    ]).


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-graph](../../apis/library_index.html#rdf-graph)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_graph(loader)).

The library also loads the `dictionaries`, `graphs`, `options`, `sets`, and
`rdf` libraries.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(rdf_graph(tester)).


Representation
--------------

A graph is represented by a term that holds the number of triples and three
indexes implemented using nested dictionaries whose leaves are ordered sets:

| Index | Maps |
|---|---|
| `SPO` | subject to predicate to objects |
| `POS` | predicate to object to subjects |
| `OSP` | object to subject to predicates |

The `match/2` predicate selects the index from the ground positions of the
triple pattern, which makes the lookup of the ground positions logarithmic
(for balanced tree dictionaries) with no need for the Prolog backend to
support multi-argument indexing. Indexes never contain empty entries. As the
dictionaries order keys by the standard order of terms, the `triples/2`,
`subjects/2`, `predicates/2`, and `objects/2` predicates return sorted lists
without any extra sorting.

Triples must be ground, as dictionary keys must be ground terms, and
well-formed as per the `rdf` library `well_formed_triple/1` predicate.


Usage
-----

`rdf_graph(Dictionary, Representation)` selects the dictionary and the literal
lexical form representation (`atom`, `chars`, or `codes`). The existing
`rdf_graph(Dictionary)` and `rdf_graph` objects use atoms. Use a single literal
representation throughout a graph or dataset.

### Creating and updating graphs

	| ?- rdf_graph::new(Graph0),
	     rdf_graph::add(Graph0, t(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(hello, en)), Graph1),
	     rdf_graph::add(Graph1, t(iri('http://example.org/s'), iri('http://example.org/p'), bnode(b1)), Graph),
	     rdf_graph::size(Graph, Size).
	Size = 2.

The `new/2` predicate creates a graph from a list of triples. Adding a triple
that is already in the graph returns the same graph. Adding a triple that is
not ground or not well-formed throws an exception:

	| ?- rdf_graph::new([t(literal(a, b), iri(p), iri(o))], Graph).
	ERROR: domain_error(rdf_triple, t(literal(a, b), iri(p), iri(o)))

### Querying graphs

The `match/2` predicate enumerates, by backtracking, the triples that unify
with a pattern with any unbound positions:

	| ?- rdf_graph::new([t(iri(s1), iri(p), iri(o1)), t(iri(s1), iri(p), iri(o2)), t(iri(s2), iri(p), iri(o1))], Graph),
	     findall(Object, rdf_graph::match(Graph, t(iri(s1), iri(p), Object)), Objects).
	Objects = [iri(o1), iri(o2)].

	| ?- rdf_graph::new([t(iri(s1), iri(p), iri(o1)), t(iri(s1), iri(p), iri(o2)), t(iri(s2), iri(p), iri(o1))], Graph),
	     findall(Subject, rdf_graph::match(Graph, t(Subject, iri(p), iri(o1))), Subjects).
	Subjects = [iri(s1), iri(s2)].

Patterns can contain partially bound triple terms (RDF 1.2).

### Set operations

The `union/3` predicate assumes that blank nodes with the same label in both
graphs are the same blank node. The `merge/3` predicate implements the RDF
merge: the blank nodes of the second graph that also occur in the first graph
are renamed using fresh labels (the original label followed by an underscore
and a number):

	| ?- rdf_graph::new([t(bnode(b), iri(p), iri(o))], Graph1),
	     rdf_graph::new([t(bnode(b), iri(p), iri(o2))], Graph2),
	     rdf_graph::merge(Graph1, Graph2, Merge),
	     rdf_graph::triples(Merge, Triples).
	Triples = [t(bnode(b), iri(p), iri(o)), t(bnode(b_1), iri(p), iri(o2))].

### Analyzing graphs as directed graphs

The `as_directed_graph/2-3` predicates project a graph into an unweighted
directed graph of the `graphs` library (using the same dictionary object) with
an edge from the subject to the object of each selected triple. This allows
using the predicates of that library for analyzing the graph, e.g., detecting
cycles in a class hierarchy, computing transitive closures, or finding connected
components:

	| ?- rdf_graph::new([
	         t(iri(a), iri(sub), iri(b)), t(iri(b), iri(sub), iri(c)),
	         t(iri(c), iri(sub), iri(a)), t(iri(a), iri(label), lang_literal(x, en))
	     ], Graph),
	     rdf_graph::as_directed_graph(Graph, DirectedGraph, [predicates([iri(sub)])]),
	     unweighted_directed_graph(avltree)::has_cycle(DirectedGraph),
	     unweighted_directed_graph(avltree)::edges(DirectedGraph, Edges).
	Edges = [iri(a)-iri(b), iri(b)-iri(c), iri(c)-iri(a)].

The available options are `predicates(Predicates)` (a list of IRIs; all
predicates by default), `include_literals(Boolean)` (`false` by default), and
`include_bnodes(Boolean)` (`true` by default). Triples with a triple term as
object are never selected. The `from_directed_graph/3` predicate converts a
directed graph back into a graph using the given predicate IRI for all edges:

	| ?- unweighted_directed_graph(avltree)::new([], [iri(a)-iri(b)], DirectedGraph),
	     rdf_graph::from_directed_graph(DirectedGraph, iri(p), Graph),
	     rdf_graph::triples(Graph, Triples).
	Triples = [t(iri(a), iri(p), iri(b))].

### RDF version

The `rdf_version/2` predicate returns the minimum RDF version required by the
graph: `'1.2'` if the graph contains a triple term or a directional
language-tagged string and `'1.1'` otherwise.

### Facts

The `as_facts/2-3` predicates convert a graph to a sorted list of facts and the
`from_facts/2-3` predicates create a graph from a list of facts. The facts are
not asserted: they are meant to be used with code that expects facts (e.g., a
Datalog, Souffle, or ASP program, a tabled predicate, or user predicates) and
to import the facts computed by that code. By default, the facts are
`triple(Subject, Predicate, Object)` facts with the terms as they are. The
options (see the `rdf` library documentation for the full list) select quad
facts, the name of the facts, flat terms (every term an atom in the N-Triples
syntax, as needed by engines whose constants are atoms or symbols), and how RDF 1.2
triple terms are represented:

	| ?- rdf_graph::new([t(iri(s), iri(p), lang_literal(hello, en))], Graph),
	     rdf_graph::as_facts(Graph, Facts).
	Facts = [triple(iri(s), iri(p), lang_literal(hello, en))].

	| ?- rdf_graph::new([t(iri(s), iri(p), lang_literal(hello, en))], Graph),
	     rdf_graph::as_facts(Graph, Facts, [terms(flat), functor(rdf)]).
	Facts = [rdf('<s>', '<p>', '"hello"@en')].

	| ?- rdf_graph::from_facts([rdf('<s>', '<p>', '"hello"@en')], Graph, [terms(flat), functor(rdf)]),
	     rdf_graph::triples(Graph, Triples).
	Triples = [t(iri(s), iri(p), lang_literal(hello, en))].

For example, RDFS entailment can be computed using the `datalog` library and
the flat facts (the rules are `triple/3` rules over the flat atoms of the
`rdfs:subClassOf` and `rdf:type` IRIs):

	| ?- rdf_graph::as_facts(Graph, Facts, [terms(flat)]),
	     forall(member(Fact, Facts), datalog::assert_fact(Fact)),
	     SubClassOf = '<http://www.w3.org/2000/01/rdf-schema#subClassOf>',
	     Type = '<http://www.w3.org/1999/02/22-rdf-syntax-ns#type>',
	     datalog::add_rule(subclass, triple(A, SubClassOf, C), [triple(A, SubClassOf, B), triple(B, SubClassOf, C)]),
	     datalog::add_rule(type, triple(X, Type, C), [triple(X, Type, B), triple(B, SubClassOf, C)]),
	     datalog::materialize,
	     datalog::facts(Entailed),
	     rdf_graph::from_facts(Entailed, Entailment, [terms(flat)]).

A graph has no named graphs: quad facts can only be imported when their graph
is `default`. Use the `rdf_dataset` library for data with named graphs.


Limitations
-----------

- The directed graph projection is lossy: edges do not carry predicates, so
  triples with the same subject and object but different predicates are
  represented by a single edge, and the selection options are the only way to
  distinguish predicates. It is meant for analysis and not for storage.
- All the `dictionaries` library dictionaries are supported and tested.
- Graph representations depend on the dictionary object. Graphs created using
  different dictionaries cannot be mixed in the same operation.
- The `union/3` and `merge/3` predicates add the triples of the smaller graph
  to the larger graph, and the `difference/3` predicate either removes the
  triples of the second graph from the first graph or keeps the triples of the
  first graph not contained in the second graph (whichever is smaller). The
  cost is proportional to the size of the smaller graph (times the cost of
  a dictionary update) but they are still not optimized for very large graphs.
- Named graphs are not supported. See the `rdf_dataset` library for quads
  support.
- The `merge/3` fresh blank node labels are deterministic, which is useful for
  testing but means that the merge is not a source of globally unique blank
  node labels.
