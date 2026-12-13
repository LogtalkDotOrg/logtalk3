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


`rdf_dataset`
=============

This library implements immutable RDF datasets: a default graph plus zero or
more named graphs whose names are IRI or blank node terms. Datasets are
implemented by the `rdf_dataset(Dictionary)` parametric object, which
implements the `rdf_dataset_protocol` protocol, where the parameter is the
dictionary object (see the `dictionaries` library) used to represent the
named graphs and the graph indexes. A non-parametric `rdf_dataset` object using
the `avltree` dictionary is also provided. Statements are quads
`q(Subject, Predicate, Object, Graph)` where the graph is `default` for the
default graph.

Each graph is represented using the `rdf_graph(Dictionary)` object, which
means that dataset operations use the three indexes of the graphs (see the
`rdf_graph` library) and that the quads of a graph are sorted by the standard
order of terms.


API documentation
-----------------

Open the [../../apis/library_index.html#rdf-dataset](../../apis/library_index.html#rdf-dataset)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(rdf_dataset(loader)).

The library also loads the `dictionaries`, `graphs`, `sets`, `types`, and `rdf`
libraries (through the `rdf_graph` and `rdf_isomorphism` libraries).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(rdf_dataset(tester)).


Usage
-----

`rdf_dataset(Dictionary, Representation)` selects the dictionary and the literal
lexical form representation (`atom`, `chars`, or `codes`). The existing
`rdf_dataset(Dictionary)` and `rdf_dataset` objects use atoms. Use a single literal
representation throughout a graph or dataset.

	| ?- rdf_dataset::new([
	         q(iri(s), iri(p), iri(o), default),
	         q(iri(s), iri(p), iri(o), iri(g1)),
	         q(iri(s), iri(q), iri(o), iri(g1))
	     ], Dataset),
	     rdf_dataset::size(Dataset, Size),
	     rdf_dataset::graph_names(Dataset, Names),
	     rdf_dataset::triples(Dataset, iri(g1), Triples).
	Size = 3,
	Names = [iri(g1)],
	Triples = [t(iri(s), iri(p), iri(o)), t(iri(s), iri(q), iri(o))].

The `match/2` predicate enumerates the quads that unify with a pattern. When
the graph position is unbound, it ranges over the default graph and all the
named graphs:

	| ?- findall(Graph, rdf_dataset::match(Dataset, q(iri(s), iri(p), iri(o), Graph)), Graphs).
	Graphs = [default, iri(g1)].

Datasets can be loaded from N-Quads documents (see the `n_quads` library) and
the statements of a dataset can be written using the `n_quads` serializer:

	| ?- n_quads::parse(file('data.nq'), Quads), rdf_dataset::new(Quads, Dataset).

	| ?- rdf_dataset::quads(Dataset, Quads), n_quads::serialize(file('out.nq'), Quads).

The `union/3`, `merge/3`, and `difference/3` predicates apply the graph
operations to the default graphs and to the named graphs with the same name.
The `merge/3` predicate renames apart the blank nodes of the second dataset
that also occur in the first dataset (in any graph, including as graph names)
using the same renaming for all the graphs:

	| ?- rdf_dataset::new([q(bnode(b), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), iri(g))], D1),
	     rdf_dataset::new([q(bnode(b), iri(p), iri(o2), default), q(iri(s), iri(p), iri(o), iri(g))], D2),
	     rdf_dataset::merge(D1, D2, Merge),
	     rdf_dataset::quads(Merge, Quads).
	Quads = [q(bnode(b), iri(p), iri(o), default), q(bnode(b_1), iri(p), iri(o2), default), q(iri(s), iri(p), iri(o), iri(g))].

### Empty named graphs

Named graphs are first-class: the `add_graph/3` predicate adds a (possibly
empty) named graph, the `has_graph/2` predicate tests if a named graph exists,
and a named graph remains in the dataset when its last triple is removed. Use
the `remove_graph/3` predicate to remove a named graph. Empty graphs are listed
by the `graph_names/2` predicate but do not count for the dataset size:

	| ?- rdf_dataset::new(D0), rdf_dataset::add_graph(D0, iri(g), D),
	     rdf_dataset::graph_names(D, Names), rdf_dataset::size(D, Size),
	     rdf_dataset::has_graph(D, iri(g)).
	Names = [iri(g)],
	Size = 0.

### Isomorphism

The `isomorphic/2-3` and `isomorphism/3-4` predicates compare two datasets
modulo a renaming of blank nodes, including blank node graph names, and also
compare the empty named graphs (the options are the ones of the
`rdf_isomorphism` library):

	| ?- rdf_dataset::new([q(bnode(a), iri(p), iri(o), bnode(g))], D1),
	     rdf_dataset::new([q(bnode(x), iri(p), iri(o), bnode(h))], D2),
	     rdf_dataset::isomorphism(D1, D2, Bijection).
	Bijection = [bnode(a)-bnode(x), bnode(g)-bnode(h)].

### Facts

The `as_facts/2-3` predicates convert a dataset to a sorted list of facts and the
`from_facts/2-3` predicates create a dataset from a list of facts (the facts are
not asserted; see the `rdf_graph` and `rdf` libraries documentation). By default,
the facts are `quad(Subject, Predicate, Object, Graph)` facts for all the graphs
(`default` is the graph of the default graph):

	| ?- rdf_dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), iri(g))], Dataset),
	     rdf_dataset::as_facts(Dataset, Facts).
	Facts = [quad(iri(s), iri(p), iri(o), default), quad(iri(s), iri(p), iri(o), iri(g))].

With the `shape(triple)` option, the facts are the triples of a single graph (the
default graph unless selected using the `graph/1` option), which is also the
graph that receives the triples when importing facts:

	| ?- rdf_dataset::new([q(iri(s), iri(p), iri(o), default), q(iri(s), iri(p), iri(o), iri(g))], Dataset),
	     rdf_dataset::as_facts(Dataset, Facts, [shape(triple), graph(iri(g))]).
	Facts = [triple(iri(s), iri(p), iri(o))].

Empty named graphs have no quads and are lost unless the `graph_facts(true)`
option is used, which adds a `graph(Name)` fact for every named graph and
creates the named graphs when importing:

	| ?- rdf_dataset::new(Dataset0), rdf_dataset::add_graph(Dataset0, iri(g), Dataset),
	     rdf_dataset::as_facts(Dataset, Facts, [graph_facts(true)]).
	Facts = [graph(iri(g))].


Limitations
-----------

- Dataset representations depend on the dictionary object: datasets created
  using different dictionaries cannot be mixed in the same operation.
- There is no mutable variant (see the `rdf_store` library for mutable
  stores).
- The isomorphism predicates represent the empty named graphs using pseudo
  quads that use the `urn:x-logtalk:rdf_dataset:empty_graph` IRI, which is
  reserved for this purpose.
- See also the limitations of the `rdf_graph` library.
