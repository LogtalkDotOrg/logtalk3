%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%  Licensed under the Apache License, Version 2.0 (the "License");
%  you may not use this file except in compliance with the License.
%  You may obtain a copy of the License at
%
%      http://www.apache.org/licenses/LICENSE-2.0
%
%  Unless required by applicable law or agreed to in writing, software
%  distributed under the License is distributed on an "AS IS" BASIS,
%  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%  See the License for the specific language governing permissions and
%  limitations under the License.
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- category(rdf_store_dynamic(_Representation_),
	extends(rdf_store_common(_Representation_)),
	implements(rdf_store_estimate_protocol)).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'Mutable RDF store using dynamic predicates of the importing object (which can be a static or a dynamic object) to store the quads. Import this category to define a store.',
		remarks is [
			'Indexes' - 'The quads are stored in four indexes (subject-predicate-object, predicate-object-subject, object-subject-predicate, and graph-subject-predicate-object) represented by dynamic predicates whose first argument is an atomic key derived from the leading term of the index: the atom inside an IRI or blank node term, the lexical form or a hash of a literal, ``default`` for the default graph, and a fixed atom for triple terms. The full terms are also stored and unified when matching, which makes the keys only an indexing hint: terms with the same key (e.g., an IRI and a blank node with the same atom) cost extra candidates but never wrong answers. Using atomic keys makes first-argument indexing effective on all backends, including those that do not index compound terms deeply.',
			'Index selection' - 'Lookups select the bound leading key with the smallest recorded cardinality. The counts also support approximate pattern estimates for query planning. Estimates are not synchronized with updates and can reflect an intermediate state.',
			'Update view' - 'The indexes are updated one after the other. The common category synchronizes store protocol reads with updates so that they do not observe a partially updated index.'
		],
		see_also is [rdf_store_common, rdf_store_protocol]
	]).

	:- private(spo_/5).
	:- dynamic(spo_/5).
	:- mode(spo_(?atomic, ?term, ?term, ?term, ?term), zero_or_more).
	:- info(spo_/5, [
		comment is 'Subject index: key of the subject, subject, predicate, object, and graph.',
		argnames is ['Key', 'Subject', 'Predicate', 'Object', 'Graph']
	]).

	:- private(pos_/5).
	:- dynamic(pos_/5).
	:- mode(pos_(?atomic, ?term, ?term, ?term, ?term), zero_or_more).
	:- info(pos_/5, [
		comment is 'Predicate index: key of the predicate, predicate, object, subject, and graph.',
		argnames is ['Key', 'Predicate', 'Object', 'Subject', 'Graph']
	]).

	:- private(osp_/5).
	:- dynamic(osp_/5).
	:- mode(osp_(?atomic, ?term, ?term, ?term, ?term), zero_or_more).
	:- info(osp_/5, [
		comment is 'Object index: key of the object, object, subject, predicate, and graph.',
		argnames is ['Key', 'Object', 'Subject', 'Predicate', 'Graph']
	]).

	:- private(gsp_/5).
	:- dynamic(gsp_/5).
	:- mode(gsp_(?atomic, ?term, ?term, ?term, ?term), zero_or_more).
	:- info(gsp_/5, [
		comment is 'Graph index: key of the graph, graph, subject, predicate, and object.',
		argnames is ['Key', 'Graph', 'Subject', 'Predicate', 'Object']
	]).

	:- private(graph_/2).
	:- dynamic(graph_/2).
	:- mode(graph_(?atomic, ?term), zero_or_more).
	:- info(graph_/2, [
		comment is 'Recorded named graphs: key of the graph and graph name.',
		argnames is ['Key', 'Graph']
	]).

	:- private(count_/1).
	:- dynamic(count_/1).
	:- mode(count_(?integer), zero_or_one).
	:- info(count_/1, [
		comment is 'Number of quads in the store (no clause when the store has never been updated).',
		argnames is ['Count']
	]).

	:- private(index_count_/2).
	:- dynamic(index_count_/2).
	:- mode(index_count_(?atom, ?integer), zero_or_one).
	:- info(index_count_/2, [
		comment is 'Approximate cardinality for an indexed leading key.',
		argnames is ['Key', 'Count']
	]).

	store_insert(Subject, Predicate, Object, Graph) :-
		term_key(Subject, SubjectKey),
		term_key(Predicate, PredicateKey),
		term_key(Object, ObjectKey),
		term_key(Graph, GraphKey),
		::assertz(spo_(SubjectKey, Subject, Predicate, Object, Graph)),
		::assertz(pos_(PredicateKey, Predicate, Object, Subject, Graph)),
		::assertz(osp_(ObjectKey, Object, Subject, Predicate, Graph)),
		::assertz(gsp_(GraphKey, Graph, Subject, Predicate, Object)),
		index_count_update(subject, SubjectKey, 1),
		index_count_update(predicate, PredicateKey, 1),
		index_count_update(object, ObjectKey, 1),
		index_count_update(graph, GraphKey, 1),
		count_update(1).

	store_delete(Subject, Predicate, Object, Graph) :-
		term_key(Subject, SubjectKey),
		term_key(Predicate, PredicateKey),
		term_key(Object, ObjectKey),
		term_key(Graph, GraphKey),
		::retractall(spo_(SubjectKey, Subject, Predicate, Object, Graph)),
		::retractall(pos_(PredicateKey, Predicate, Object, Subject, Graph)),
		::retractall(osp_(ObjectKey, Object, Subject, Predicate, Graph)),
		::retractall(gsp_(GraphKey, Graph, Subject, Predicate, Object)),
		index_count_update(subject, SubjectKey, -1),
		index_count_update(predicate, PredicateKey, -1),
		index_count_update(object, ObjectKey, -1),
		index_count_update(graph, GraphKey, -1),
		count_update(-1).

	store_lookup(Subject, Predicate, Object, Graph) :-
		term_key(Subject, SubjectKey),
		term_key(Object, ObjectKey),
		term_key(Predicate, PredicateKey),
		term_key(Graph, GraphKey),
		lookup_index(SubjectKey, PredicateKey, ObjectKey, GraphKey, Index),
		(	Index == subject ->
			::spo_(SubjectKey, Subject, Predicate, Object, Graph)
		;	Index == object ->
			::osp_(ObjectKey, Object, Subject, Predicate, Graph)
		;	Index == predicate ->
			::pos_(PredicateKey, Predicate, Object, Subject, Graph)
		;	Index == graph ->
			::gsp_(GraphKey, Graph, Subject, Predicate, Object)
		;	::spo_(_, Subject, Predicate, Object, Graph)
		).

	lookup_index(SubjectKey, PredicateKey, ObjectKey, GraphKey, Index) :-
		findall(Count-Kind, (
			(Kind-Key = subject-SubjectKey; Kind-Key = predicate-PredicateKey; Kind-Key = object-ObjectKey; Kind-Key = graph-GraphKey),
			nonvar(Key),
			index_count(Kind, Key, Count)
		), Counts),
		(	Counts == [] ->
			Index = all
		;	keysort(Counts, [_-Index| _])
		).

	store_count(Count) :-
		(	::count_(Count0) ->
			Count = Count0
		;	Count = 0
		).

	estimate(t(Subject, Predicate, Object), Estimate) :-
		estimate_quad(Subject, Predicate, Object, default, Estimate).
	estimate(q(Subject, Predicate, Object, Graph), Estimate) :-
		estimate_quad(Subject, Predicate, Object, Graph, Estimate).

	estimate_quad(Subject, Predicate, Object, Graph, Estimate) :-
		findall(Count, (
			(Kind-Term = subject-Subject; Kind-Term = predicate-Predicate; Kind-Term = object-Object; Kind-Term = graph-Graph),
			nonvar(Term),
			term_key(Term, Key),
			nonvar(Key),
			index_count(Kind, Key, Count)
		), Counts),
		(	Counts = [First| Remaining] ->
			minimum_count(Remaining, First, Estimate)
		;	store_count(Estimate)
		).

	minimum_count([], Minimum, Minimum).
	minimum_count([Count| Counts], Current, Minimum) :-
		Next is min(Count, Current),
		minimum_count(Counts, Next, Minimum).

	index_count(Kind, Key, Count) :-
		atom_concat(Kind, ':', Prefix),
		atom_concat(Prefix, Key, IndexKey),
		(	::index_count_(IndexKey, Found) -> Count = Found; Count = 0 ).

	index_count_update(Kind, Key, Delta) :-
		atom_concat(Kind, ':', Prefix),
		atom_concat(Prefix, Key, IndexKey),
		(	::index_count_(IndexKey, Previous) ->
			Count is Previous + Delta,
			(	Count =:= 0 ->
				true
			;	::assertz(index_count_(IndexKey, Count))
			),
			::retractall(index_count_(IndexKey, Previous))
		;	::assertz(index_count_(IndexKey, Delta))
		).

	store_insert_graph(Graph) :-
		term_key(Graph, Key),
		::assertz(graph_(Key, Graph)).

	store_delete_graph(Graph) :-
		term_key(Graph, Key),
		::retractall(graph_(Key, Graph)).

	store_graph(Graph) :-
		(	ground(Graph) ->
			term_key(Graph, Key),
			once(::graph_(Key, Graph))
		;	::graph_(_, Graph)
		).

	store_bnode_in_use(Label) :-
		(	::spo_(Label, bnode(Label), _, _, _) ->
			true
		;	::osp_(Label, bnode(Label), _, _, _) ->
			true
		;	::gsp_(Label, bnode(Label), _, _, _) ->
			true
		;	::graph_(Label, bnode(Label)) ->
			true
		;	nested_bnode_in_use(Label)
		).

	store_clear :-
		::retractall(spo_(_, _, _, _, _)),
		::retractall(pos_(_, _, _, _, _)),
		::retractall(osp_(_, _, _, _, _)),
		::retractall(gsp_(_, _, _, _, _)),
		::retractall(graph_(_, _)),
		::retractall(index_count_(_, _)),
		::retractall(count_(_)).

	% the new count is asserted before the old one is retracted so that
	% readers always find a count
	count_update(Delta) :-
		(	::count_(Count0) ->
			Count is Count0 + Delta,
			::assertz(count_(Count)),
			::retractall(count_(Count0))
		;	::assertz(count_(Delta))
		).

	% the key is only an indexing hint and is left unbound for unbound terms
	term_key(Term, Key) :-
		(	var(Term) ->
			true
		;	Term = iri(Key0) ->
			Key = Key0
		;	Term = bnode(Key0) ->
			Key = Key0
		;	Term = literal(Text, _) ->
			literal_key(Text, Key)
		;	Term = lang_literal(Text, _) ->
			literal_key(Text, Key)
		;	Term = dir_lang_literal(Text, _, _) ->
			literal_key(Text, Key)
		;	Term = triple_term(_, _, _) ->
			Key = '$triple_term'
		;	Term == default ->
			Key = default
		;	Key = '$other'
		).

	literal_key(Text, Key) :-
		(	\+ ground(Text) ->
			true
		;	atom(Text) ->
			Key = Text
		;	rdf_text(_Representation_)::to_codes(Text, Codes),
			literal_hash(Codes, 5381, Hash),
			number_codes(Hash, HashCodes),
			atom_codes(HashAtom, HashCodes),
			atom_concat('$literal_', HashAtom, Key)
		).

	literal_hash([], Hash, Hash).
	literal_hash([Code| Codes], Hash0, Hash) :-
		Hash1 is (Hash0 * 33 + Code) mod 1000003,
		literal_hash(Codes, Hash1, Hash).

	% triple terms are only found in the object position
	nested_bnode_in_use(Label) :-
		::osp_('$triple_term', Object, _, _, _),
		nested_bnode(Object, Label),
		!.

	nested_bnode(bnode(Label), Label).
	nested_bnode(triple_term(Subject, _, _), Label) :-
		nested_bnode(Subject, Label).
	nested_bnode(triple_term(_, _, Object), Label) :-
		nested_bnode(Object, Label).

:- end_category.


:- category(rdf_store_dynamic,
	extends(rdf_store_dynamic(atom))).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Dynamic RDF store using atom lexical forms.'
	]).

:- end_category.
