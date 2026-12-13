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


:- object(rdf_isomorphism(_Representation_),
	imports(options)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'RDF graph and dataset isomorphism checking: two sets of statements are isomorphic when there is a bijection between their blank nodes that maps one set into the other.',
		remarks is [
			'Statements' - 'Graphs are represented by lists of triples (``t(Subject, Predicate, Object)``) and datasets by lists of quads (``q(Subject, Predicate, Object, Graph)``), as returned by the ``triples/2`` and ``quads/2`` predicates of the graph and dataset stores. Statements are handled as sets: the order of the statements and duplicated statements are irrelevant.',
			'Blank nodes' - 'Blank nodes occurring in subject, object, and graph name positions, including blank nodes inside triple terms, are renamed by the bijection. Statements without blank nodes must be equal in both sets.',
			'Algorithm' - 'The blank nodes of both sets are jointly colored by iterated refinement of signatures made of the color of the blank node and of the sorted statements where it occurs (with the blank node itself and the other blank nodes abstracted by their colors). Sets with different color distributions are not isomorphic. When the refinement stabilizes with blank nodes that cannot be distinguished, the search individualizes one blank node of the first set, tries each blank node with the same color of the second set, and refines again. Each candidate bijection is verified before being returned.'
		],
		see_also is [rdf_graph(_), rdf]
	]).

	:- uses(avltree, [
		as_dictionary/2 as dictionary_from_pairs/2, as_list/2 as dictionary_pairs/2,
		lookup/3 as dictionary_lookup/3, update/4 as dictionary_update/4
	]).

	:- uses(list, [
		append/3, length/2, member/2, msort/2
	]).

	:- uses(pairs, [
		group_sorted_by_key/2, keys/2, transpose/2, values/2
	]).

	:- uses(rdf(_Representation_), [
		well_formed_quad/1, well_formed_triple/1
	]).

	:- public(isomorphic/2).
	:- mode(isomorphic(+list(compound), +list(compound)), zero_or_one_or_error).
	:- info(isomorphic/2, [
		comment is 'True iff the two lists of statements (triples or quads) are isomorphic.',
		argnames is ['Statements1', 'Statements2'],
		exceptions is [
			'``Statements1`` or ``Statements2`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements1`` or ``Statements2`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements1`` or ``Statements2`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements1`` or ``Statements2`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement')
		]
	]).

	:- public(isomorphic/3).
	:- mode(isomorphic(+list(compound), +list(compound), +list(compound)), zero_or_one_or_error).
	:- info(isomorphic/3, [
		comment is 'True iff the two lists of statements (triples or quads) are isomorphic. Supported options: ``normalize_literals(Boolean)`` (default ``false``) to compare literals by value: when ``true``, typed literals with datatypes recognized by the ``rdf`` library are replaced by the literal with the canonical lexical form before comparing (ill-typed literals and literals with other datatypes are compared as they are).',
		argnames is ['Statements1', 'Statements2', 'Options'],
		exceptions is [
			'``Statements1`` or ``Statements2`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements1`` or ``Statements2`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements1`` or ``Statements2`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements1`` or ``Statements2`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(isomorphism/3).
	:- mode(isomorphism(+list(compound), +list(compound), -list(pair)), zero_or_one_or_error).
	:- info(isomorphism/3, [
		comment is 'True iff the two lists of statements (triples or quads) are isomorphic. The bijection is returned as a list of ``bnode(Label1)-bnode(Label2)`` pairs, sorted by the first blank node, mapping the blank nodes of the first list of statements into the blank nodes of the second list of statements. Blank nodes that do not occur in the statements are not represented. Only the first bijection found is returned.',
		argnames is ['Statements1', 'Statements2', 'Bijection'],
		exceptions is [
			'``Statements1`` or ``Statements2`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements1`` or ``Statements2`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements1`` or ``Statements2`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements1`` or ``Statements2`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement')
		]
	]).

	:- public(isomorphism/4).
	:- mode(isomorphism(+list(compound), +list(compound), -list(pair), +list(compound)), zero_or_one_or_error).
	:- info(isomorphism/4, [
		comment is 'True iff the two lists of statements (triples or quads) are isomorphic. The bijection is returned as in the ``isomorphism/3`` predicate. Supported options: see the ``isomorphic/3`` predicate.',
		argnames is ['Statements1', 'Statements2', 'Bijection', 'Options'],
		exceptions is [
			'``Statements1`` or ``Statements2`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements1`` or ``Statements2`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'An element ``Statement`` of ``Statements1`` or ``Statements2`` is not ground' - instantiation_error,
			'An element ``Statement`` of ``Statements1`` or ``Statements2`` is ground but not a well-formed triple or quad' - domain_error(rdf_statement, 'Statement'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- uses(type, [
		check/3
	]).

	isomorphic(Statements1, Statements2) :-
		isomorphism(Statements1, Statements2, _, []).

	isomorphic(Statements1, Statements2, Options) :-
		isomorphism(Statements1, Statements2, _, Options).

	isomorphism(Statements1, Statements2, Bijection) :-
		isomorphism(Statements1, Statements2, Bijection, []).

	isomorphism(Statements1, Statements2, Bijection, Options) :-
		context(Context),
		check(list, Statements1, Context),
		check(list, Statements2, Context),
		^^check_options(Options),
		^^merge_options(Options, Merged),
		^^option(normalize_literals(Normalize), Merged),
		check_statements(Statements1),
		check_statements(Statements2),
		normalize_statements(Normalize, Statements1, Normalized1),
		normalize_statements(Normalize, Statements2, Normalized2),
		sort(Normalized1, Sorted1),
		sort(Normalized2, Sorted2),
		split_statements(Sorted1, Ground1, Blank1),
		split_statements(Sorted2, Ground2, Blank2),
		Ground1 == Ground2,
		length(Blank1, Length),
		length(Blank2, Length),
		blank_node_incidences(Blank1, Incidences1),
		blank_node_incidences(Blank2, Incidences2),
		length(Incidences1, Count),
		length(Incidences2, Count),
		initial_colors(Incidences1, Colors1),
		initial_colors(Incidences2, Colors2),
		refine(Incidences1, Colors1, Incidences2, Colors2, 1, Colors3, Colors4, NumberOfColors),
		keys(Blank1, Statements3),
		keys(Blank2, Statements4),
		sort(Statements4, Target),
		search(Colors3, Colors4, NumberOfColors, Incidences1, Incidences2, Statements3, Target, Pairs),
		!,
		bnode_pairs(Pairs, Bijection).

	% options (see the options library)

	default_option(normalize_literals(false)).

	valid_option(normalize_literals(Boolean)) :-
		once((Boolean == true; Boolean == false)).

	% literals with the same value but different lexical forms are mapped to the same literal
	normalize_statements(false, Statements, Statements).
	normalize_statements(true, Statements0, Statements) :-
		normalize_statements_(Statements0, Statements).

	normalize_statements_([], []).
	normalize_statements_([Statement0| Statements0], [Statement| Statements]) :-
		Statement0 =.. [Functor| Terms0],
		normalize_terms(Terms0, Terms),
		Statement =.. [Functor| Terms],
		normalize_statements_(Statements0, Statements).

	normalize_terms([], []).
	normalize_terms([Term0| Terms0], [Term| Terms]) :-
		normalize_term(Term0, Term),
		normalize_terms(Terms0, Terms).

	normalize_term(literal(Lexical, Datatype), Term) :-
		!,
		(	rdf(_Representation_)::canonical_literal(literal(Lexical, Datatype), Canonical) ->
			Term = Canonical
		;	Term = literal(Lexical, Datatype)
		).
	normalize_term(triple_term(Subject0, Predicate, Object0), triple_term(Subject, Predicate, Object)) :-
		!,
		normalize_term(Subject0, Subject),
		normalize_term(Object0, Object).
	normalize_term(Term, Term).

	check_statements([]).
	check_statements([Statement| Statements]) :-
		(	\+ ground(Statement) ->
			instantiation_error
		;	(	well_formed_triple(Statement) ->
				true
			;	well_formed_quad(Statement) ->
				true
			;	domain_error(rdf_statement, Statement)
			)
		),
		check_statements(Statements).

	% statements with blank nodes are paired with the labels of their blank nodes
	split_statements([], [], []).
	split_statements([Statement| Statements], Ground, Blank) :-
		Statement =.. [_| Terms],
		terms_bnodes(Terms, [], Labels0),
		sort(Labels0, Labels),
		(	Labels == [] ->
			Ground = [Statement| Ground1],
			Blank = Blank1
		;	Ground = Ground1,
			Blank = [Statement-Labels| Blank1]
		),
		split_statements(Statements, Ground1, Blank1).

	terms_bnodes([], Labels, Labels).
	terms_bnodes([Term| Terms], Labels0, Labels) :-
		term_bnodes(Term, Labels0, Labels1),
		terms_bnodes(Terms, Labels1, Labels).

	term_bnodes(bnode(Label), Labels, [Label| Labels]) :-
		!.
	term_bnodes(triple_term(Subject, Predicate, Object), Labels0, Labels) :-
		!,
		terms_bnodes([Subject, Predicate, Object], Labels0, Labels).
	term_bnodes(_, Labels, Labels).

	% a list of Label-Statements pairs, sorted by label, with the statements where each blank node occurs
	blank_node_incidences(Blank, Incidences) :-
		findall(Label-Statement, (member(Statement-Labels, Blank), member(Label, Labels)), Pairs),
		group_sorted_by_key(Pairs, Incidences).

	initial_colors(Incidences, Colors) :-
		initial_color_pairs(Incidences, Pairs),
		dictionary_from_pairs(Pairs, Colors).

	initial_color_pairs([], []).
	initial_color_pairs([Label-_| Incidences], [Label-0| Pairs]) :-
		initial_color_pairs(Incidences, Pairs).

	% refines the colors of both sets of blank nodes until the number of colors
	% stabilizes; fails if the distributions of colors are different
	refine(Incidences1, Colors1, Incidences2, Colors2, NumberOfColors0, Colors3, Colors4, NumberOfColors) :-
		signatures(Incidences1, Colors1, Signatures1),
		signatures(Incidences2, Colors2, Signatures2),
		values(Signatures1, Values1),
		values(Signatures2, Values2),
		append(Values1, Values2, Values),
		sort(Values, Unique),
		length(Unique, NumberOfColors1),
		numbered(Unique, 0, Numbered),
		dictionary_from_pairs(Numbered, Ids),
		new_colors(Signatures1, Ids, Pairs1),
		new_colors(Signatures2, Ids, Pairs2),
		values(Pairs1, Distribution1),
		values(Pairs2, Distribution2),
		msort(Distribution1, Distribution),
		msort(Distribution2, Distribution),
		dictionary_from_pairs(Pairs1, Colors5),
		dictionary_from_pairs(Pairs2, Colors6),
		(	NumberOfColors1 =:= NumberOfColors0 ->
			Colors3 = Colors5,
			Colors4 = Colors6,
			NumberOfColors = NumberOfColors1
		;	refine(Incidences1, Colors5, Incidences2, Colors6, NumberOfColors1, Colors3, Colors4, NumberOfColors)
		).

	numbered([], _, []).
	numbered([Signature| Signatures], Id0, [Signature-Id0| Numbered]) :-
		Id1 is Id0 + 1,
		numbered(Signatures, Id1, Numbered).

	new_colors([], _, []).
	new_colors([Label-Signature| Signatures], Ids, [Label-Id| Pairs]) :-
		dictionary_lookup(Signature, Id, Ids),
		new_colors(Signatures, Ids, Pairs).

	signatures([], _, []).
	signatures([Label-Statements| Incidences], Colors, [Label-(Color-Abstractions)| Signatures]) :-
		dictionary_lookup(Label, Color, Colors),
		abstract_statements(Statements, Label, Colors, Abstractions0),
		msort(Abstractions0, Abstractions),
		signatures(Incidences, Colors, Signatures).

	abstract_statements([], _, _, []).
	abstract_statements([Statement| Statements], Label, Colors, [Abstraction| Abstractions]) :-
		Statement =.. [Functor| Terms0],
		abstract_terms(Terms0, Label, Colors, Terms),
		Abstraction =.. [Functor| Terms],
		abstract_statements(Statements, Label, Colors, Abstractions).

	abstract_terms([], _, _, []).
	abstract_terms([Term0| Terms0], Label, Colors, [Term| Terms]) :-
		abstract_term(Term0, Label, Colors, Term),
		abstract_terms(Terms0, Label, Colors, Terms).

	abstract_term(bnode(Other), Label, Colors, Term) :-
		!,
		(	Other == Label ->
			Term = self
		;	dictionary_lookup(Other, Color, Colors),
			Term = color(Color)
		).
	abstract_term(triple_term(Subject0, Predicate, Object0), Label, Colors, triple_term(Subject, Predicate, Object)) :-
		!,
		abstract_term(Subject0, Label, Colors, Subject),
		abstract_term(Object0, Label, Colors, Object).
	abstract_term(Term, _, _, Term).

	% the colors are stable: either the colors are discrete and the bijection is
	% verified or a blank node of the first set is individualized
	search(Colors1, Colors2, NumberOfColors, Incidences1, Incidences2, Statements, Target, Pairs) :-
		color_classes(Colors1, Classes1),
		color_classes(Colors2, Classes2),
		(	discrete(Classes1) ->
			label_pairs(Classes1, Classes2, Pairs),
			verify(Statements, Pairs, Target)
		;	smallest_class(Classes1, Color, [Label1| _]),
			member(Color-Labels2, Classes2),
			member(Label2, Labels2),
			dictionary_update(Colors1, Label1, NumberOfColors, Colors3),
			dictionary_update(Colors2, Label2, NumberOfColors, Colors4),
			NumberOfColors1 is NumberOfColors + 1,
			refine(Incidences1, Colors3, Incidences2, Colors4, NumberOfColors1, Colors5, Colors6, NumberOfColors2),
			search(Colors5, Colors6, NumberOfColors2, Incidences1, Incidences2, Statements, Target, Pairs)
		).

	% a list of Color-Labels pairs sorted by color
	color_classes(Colors, Classes) :-
		dictionary_pairs(Colors, Pairs),
		transpose(Pairs, Inverted),
		group_sorted_by_key(Inverted, Classes).

	discrete([]).
	discrete([_-[_]| Classes]) :-
		discrete(Classes).

	smallest_class(Classes, Color, Labels) :-
		non_singleton_classes(Classes, [Class| Candidates]),
		smallest_class_(Candidates, Class, Color-Labels).

	non_singleton_classes([], []).
	non_singleton_classes([Color-Labels| Classes], NonSingletons) :-
		(	Labels = [_] ->
			NonSingletons = NonSingletons1
		;	NonSingletons = [Color-Labels| NonSingletons1]
		),
		non_singleton_classes(Classes, NonSingletons1).

	smallest_class_([], Class, Class).
	smallest_class_([Color-Labels| Classes], Color0-Labels0, Class) :-
		length(Labels, Length),
		length(Labels0, Length0),
		(	Length < Length0 ->
			smallest_class_(Classes, Color-Labels, Class)
		;	smallest_class_(Classes, Color0-Labels0, Class)
		).

	label_pairs([], [], []).
	label_pairs([_-[Label1]| Classes1], [_-[Label2]| Classes2], [Label1-Label2| Pairs]) :-
		label_pairs(Classes1, Classes2, Pairs).

	verify(Statements, Pairs, Target) :-
		dictionary_from_pairs(Pairs, Mapping),
		rename_statements(Statements, Mapping, Renamed0),
		sort(Renamed0, Renamed),
		Renamed == Target.

	rename_statements([], _, []).
	rename_statements([Statement0| Statements0], Mapping, [Statement| Statements]) :-
		Statement0 =.. [Functor| Terms0],
		rename_terms(Terms0, Mapping, Terms),
		Statement =.. [Functor| Terms],
		rename_statements(Statements0, Mapping, Statements).

	rename_terms([], _, []).
	rename_terms([Term0| Terms0], Mapping, [Term| Terms]) :-
		rename_term(Term0, Mapping, Term),
		rename_terms(Terms0, Mapping, Terms).

	rename_term(bnode(Label0), Mapping, bnode(Label)) :-
		!,
		dictionary_lookup(Label0, Label, Mapping).
	rename_term(triple_term(Subject0, Predicate, Object0), Mapping, triple_term(Subject, Predicate, Object)) :-
		!,
		rename_term(Subject0, Mapping, Subject),
		rename_term(Object0, Mapping, Object).
	rename_term(Term, _, Term).

	bnode_pairs(Pairs0, Pairs) :-
		keysort(Pairs0, Pairs1),
		bnode_pairs_(Pairs1, Pairs).

	bnode_pairs_([], []).
	bnode_pairs_([Label1-Label2| Pairs0], [bnode(Label1)-bnode(Label2)| Pairs]) :-
		bnode_pairs_(Pairs0, Pairs).

:- end_object.


:- object(rdf_isomorphism,
	extends(rdf_isomorphism(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF isomorphism using atom lexical forms.'
	]).

:- end_object.
