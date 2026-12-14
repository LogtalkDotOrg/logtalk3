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


:- object(rdf(_Representation_),
	implements(rdf_term_protocol)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF 1.1 and RDF 1.2 terms, triples, and quads constructors, type-checking predicates, accessors, and comparison.',
		parameters is ['Representation' - 'Literal lexical form representation: atom, chars, or codes.'],
		remarks is [
			'Constructors' - 'The constructors check the lexical validity of their arguments: IRIs must be valid as per RFC 3987 (using the ``iri`` library), blank node labels must be valid as per the N-Triples and Turtle ``BLANK_NODE_LABEL`` production, and language tags must be syntactically well-formed as per the N-Triples and Turtle ``LANGTAG`` production (there are no checks of the subtags against the IANA language subtag registry).',
			'Type-checking predicates' - 'The ``is_term/1``, ``is_iri/1``, ``is_bnode/1``, ``is_literal/1``, ``is_triple_term/1``, ``well_formed_triple/1``, and ``well_formed_quad/1`` predicates only check the term structure, including the position rules (but not the lexical validity of IRIs, labels, or language tags), which makes them cheap enough to be used when updating graphs and datasets. Use the ``valid_term/1``, ``valid_triple/1``, and ``valid_quad/1`` predicates to also check the lexical validity of terms created without using the constructors.',
			'Literals' - 'Lexical forms are not validated against their datatypes by the constructors. Use the ``well_typed_literal/1`` predicate to check literals with datatypes supported by the ``xsd_datatypes`` library, and the ``canonical_literal/2`` predicate to map them to their canonical lexical form.',
			'Lowercase language tags' - 'Language tags are converted to lowercase (ASCII letters only) by the constructors, as language tags are case-insensitive.',
			'Total order' - 'The ``compare_terms/3`` predicate uses the standard order of atoms for IRIs, labels, datatypes, and language tags, and orders lexical forms by their text.'
		]
	]).

	:- uses(rdf_vocabulary, [
		iri/2 as vocabulary_iri/2
	]).

	:- uses(xsd_vocabulary, [
		iri/2 as xsd_iri/2
	]).

	:- uses(xsd_datatypes(_Representation_), [
		datatype_iri/2 as xsd_datatype_iri/2, canonical/3 as xsd_canonical/3, equal/4 as xsd_equal/4, valid/2 as xsd_valid/2
	]).

	:- uses(type, [
		check/3
	]).

	:- uses(list, [
		length/2
	]).

	new_iri(IRI, iri(IRI)) :-
		context(Context),
		check(atom, IRI, Context),
		(	valid_iri(IRI) ->
			true
		;	domain_error(iri, IRI)
		).

	new_bnode(Label, bnode(Label)) :-
		context(Context),
		check(atom, Label, Context),
		(	native_atom_codes(Label, Codes),
			bnode_label(Codes) ->
			true
		;	domain_error(bnode_label, Label)
		).

	new_literal(Lexical, literal(Text, Datatype)) :-
		context(Context),
		normalize_lexical(Lexical, Text, Context),
		xsd_iri(string, Datatype).

	new_literal(Lexical, Datatype, literal(Text, Datatype)) :-
		context(Context),
		normalize_lexical(Lexical, Text, Context),
		check(atom, Datatype, Context),
		(	valid_iri(Datatype) ->
			true
		;	domain_error(iri, Datatype)
		),
		(	language_datatype(Datatype) ->
			domain_error(literal_datatype, Datatype)
		;	true
		).

	new_lang_literal(Lexical, Tag, lang_literal(Text, LowercaseTag)) :-
		context(Context),
		normalize_lexical(Lexical, Text, Context),
		check(atom, Tag, Context),
		lowercase_language_tag(Tag, LowercaseTag).

	new_dir_lang_literal(Lexical, Tag, Direction, dir_lang_literal(Text, LowercaseTag, Direction)) :-
		context(Context),
		normalize_lexical(Lexical, Text, Context),
		check(atom, Tag, Context),
		check(atom, Direction, Context),
		lowercase_language_tag(Tag, LowercaseTag),
		(	direction(Direction) ->
			true
		;	domain_error(base_direction, Direction)
		).

	normalize_lexical(Lexical, Lexical, Context) :-
		(	var(Lexical) ->
			throw(error(instantiation_error, Context))
		;	rdf_text(_Representation_)::valid(Lexical) ->
			true
		;	_Representation_ == atom ->
			check(atom, Lexical, Context)
		;	throw(error(type_error(_Representation_, Lexical), Context))
		).

	new_triple_term(Subject, Predicate, Object, triple_term(Subject, Predicate, Object)) :-
		(	ground(t(Subject, Predicate, Object)) ->
			true
		;	instantiation_error
		),
		(	well_formed_triple(t(Subject, Predicate, Object)) ->
			true
		;	domain_error(rdf_triple, t(Subject, Predicate, Object))
		).

	is_term(Term) :-
		nonvar(Term),
		term_type_(Term, _),
		!.

	is_iri(Term) :-
		nonvar(Term),
		Term = iri(IRI),
		atom(IRI).

	is_bnode(Term) :-
		nonvar(Term),
		Term = bnode(Label),
		atom(Label).

	is_literal(Term) :-
		nonvar(Term),
		term_type_(Term, literal),
		!.

	is_triple_term(Term) :-
		nonvar(Term),
		Term = triple_term(Subject, Predicate, Object),
		well_formed_triple(t(Subject, Predicate, Object)).

	well_typed_literal(Term) :-
		is_literal(Term),
		(	Term = literal(Lexical, Datatype),
			xsd_datatype_iri(Name, Datatype) ->
			xsd_valid(Name, Lexical)
		;	true
		).

	same_value(Literal1, Literal2) :-
		is_literal(Literal1),
		is_literal(Literal2),
		(	Literal1 == Literal2 ->
			true
		;	Literal1 = literal(Lexical1, Datatype1),
			Literal2 = literal(Lexical2, Datatype2),
			xsd_datatype_iri(Name1, Datatype1),
			xsd_datatype_iri(Name2, Datatype2),
			xsd_equal(Name1, Lexical1, Name2, Lexical2)
		).

	canonical_literal(literal(Lexical, Datatype), literal(Canonical, Datatype)) :-
		xsd_datatype_iri(Name, Datatype),
		xsd_canonical(Name, Lexical, Canonical).

	well_formed_triple(Triple) :-
		nonvar(Triple),
		Triple = t(Subject, Predicate, Object),
		(	is_iri(Subject) -> true
		;	is_bnode(Subject)
		),
		is_iri(Predicate),
		is_term(Object).

	well_formed_quad(Quad) :-
		nonvar(Quad),
		Quad = q(Subject, Predicate, Object, Graph),
		well_formed_triple(t(Subject, Predicate, Object)),
		(	Graph == default -> true
		;	is_iri(Graph) -> true
		;	is_bnode(Graph)
		).

	term_type(Term, Type) :-
		nonvar(Term),
		term_type_(Term, Type),
		!.

	valid_term(Term) :-
		nonvar(Term),
		valid_term_(Term).

	valid_term_(iri(IRI)) :-
		atom(IRI),
		valid_iri(IRI).
	valid_term_(bnode(Label)) :-
		atom(Label),
		native_atom_codes(Label, Codes),
		bnode_label(Codes).
	valid_term_(literal(Lexical, Datatype)) :-
		rdf_text(_Representation_)::valid(Lexical),
		atom(Datatype),
		\+ language_datatype(Datatype),
		valid_iri(Datatype),
		well_typed_literal(literal(Lexical, Datatype)).
	valid_term_(lang_literal(Lexical, Tag)) :-
		rdf_text(_Representation_)::valid(Lexical),
		valid_language_tag(Tag).
	valid_term_(dir_lang_literal(Lexical, Tag, Direction)) :-
		rdf_text(_Representation_)::valid(Lexical),
		valid_language_tag(Tag),
		direction(Direction).
	valid_term_(triple_term(Subject, Predicate, Object)) :-
		valid_triple(t(Subject, Predicate, Object)).

	valid_iri(IRI) :-
		native_atom_codes(IRI, Codes),
		iri(codes)::valid(Codes).

	native_atom_codes(Atom, Codes) :-
		atom_codes(Atom, NativeCodes),
		rdf_text(codes)::from_native_codes(NativeCodes, Codes).

	valid_language_tag(Tag) :-
		atom(Tag),
		atom_codes(Tag, Codes),
		language_tag_codes(Codes),
		downcase_codes(Codes, Codes).

	valid_triple(Triple) :-
		well_formed_triple(Triple),
		Triple = t(Subject, Predicate, Object),
		valid_term_(Subject),
		valid_term_(Predicate),
		valid_term_(Object).

	valid_quad(Quad) :-
		well_formed_quad(Quad),
		Quad = q(Subject, Predicate, Object, Graph),
		valid_triple(t(Subject, Predicate, Object)),
		(	Graph == default ->
			true
		;	valid_term_(Graph)
		).

	term_type_(iri(IRI), iri) :-
		atom(IRI).
	term_type_(bnode(Label), bnode) :-
		atom(Label).
	term_type_(literal(Lexical, Datatype), literal) :-
		rdf_text(_Representation_)::valid(Lexical),
		atom(Datatype),
		\+ language_datatype(Datatype).
	term_type_(lang_literal(Lexical, Tag), literal) :-
		rdf_text(_Representation_)::valid(Lexical),
		atom(Tag).
	term_type_(dir_lang_literal(Lexical, Tag, Direction), literal) :-
		rdf_text(_Representation_)::valid(Lexical),
		atom(Tag),
		direction(Direction).
	term_type_(triple_term(Subject, Predicate, Object), triple_term) :-
		well_formed_triple(t(Subject, Predicate, Object)).

	lexical_form(Term, Lexical) :-
		nonvar(Term),
		lexical_form_(Term, Lexical).

	lexical_form_(literal(Lexical, _), Lexical).
	lexical_form_(lang_literal(Lexical, _), Lexical).
	lexical_form_(dir_lang_literal(Lexical, _, _), Lexical).

	datatype(Term, Datatype) :-
		nonvar(Term),
		datatype_(Term, Datatype).

	datatype_(literal(_, Datatype), Datatype).
	datatype_(lang_literal(_, _), Datatype) :-
		vocabulary_iri(langString, Datatype).
	datatype_(dir_lang_literal(_, _, _), Datatype) :-
		vocabulary_iri(dirLangString, Datatype).

	language_tag(Term, Tag) :-
		nonvar(Term),
		language_tag_(Term, Tag).

	language_tag_(lang_literal(_, Tag), Tag).
	language_tag_(dir_lang_literal(_, Tag, _), Tag).

	base_direction(Term, Direction) :-
		nonvar(Term),
		Term = dir_lang_literal(_, _, Direction).

	compare_terms(Order, Term1, Term2) :-
		term_rank(Term1, Rank1),
		term_rank(Term2, Rank2),
		(	Rank1 < Rank2 ->
			Order0 = (<)
		;	Rank1 > Rank2 ->
			Order0 = (>)
		;	compare_same_rank(Rank1, Term1, Term2, Order0)
		),
		Order = Order0.

	% blank nodes < IRIs < literals < triple terms
	term_rank(Term, Rank) :-
		term_type(Term, Type),
		rank(Type, Rank).

	rank(bnode, 1).
	rank(iri, 2).
	rank(literal, 3).
	rank(triple_term, 4).

	compare_same_rank(1, bnode(Label1), bnode(Label2), Order) :-
		compare(Order, Label1, Label2).
	compare_same_rank(2, iri(IRI1), iri(IRI2), Order) :-
		compare(Order, IRI1, IRI2).
	compare_same_rank(3, Literal1, Literal2, Order) :-
		literal_key(Literal1, Key1),
		literal_key(Literal2, Key2),
		compare(Order, Key1, Key2).
	compare_same_rank(4, triple_term(Subject1, Predicate1, Object1), triple_term(Subject2, Predicate2, Object2), Order) :-
		compare_terms(SubjectOrder, Subject1, Subject2),
		(	SubjectOrder \== (=) ->
			Order = SubjectOrder
		;	compare_terms(PredicateOrder, Predicate1, Predicate2),
			(	PredicateOrder \== (=) ->
				Order = PredicateOrder
			;	compare_terms(Order, Object1, Object2)
			)
		).

	literal_key(literal(Lexical, Datatype), key(Codes, 1, Datatype, '')) :-
		rdf_text(_Representation_)::to_codes(Lexical, Codes).
	literal_key(lang_literal(Lexical, Tag), key(Codes, 2, Tag, '')) :-
		rdf_text(_Representation_)::to_codes(Lexical, Codes).
	literal_key(dir_lang_literal(Lexical, Tag, Direction), key(Codes, 3, Tag, Direction)) :-
		rdf_text(_Representation_)::to_codes(Lexical, Codes).

	rdf_version(Statement, Version) :-
		(	needs_rdf_12(Statement) ->
			Version = '1.2'
		;	Version = '1.1'
		).

	needs_rdf_12(Term) :-
		compound(Term),
		(	functor(Term, triple_term, 3) ->
			true
		;	functor(Term, dir_lang_literal, 3) ->
			true
		;	Term =.. [_| Arguments],
			any_needs_rdf_12(Arguments)
		).

	any_needs_rdf_12([Argument| Arguments]) :-
		(	needs_rdf_12(Argument) ->
			true
		;	any_needs_rdf_12(Arguments)
		).

	% auxiliary predicates

	direction(ltr).
	direction(rtl).

	language_datatype(Datatype) :-
		(	vocabulary_iri(langString, Datatype) ->
			true
		;	vocabulary_iri(dirLangString, Datatype)
		).

	% N-Triples and Turtle BLANK_NODE_LABEL:
	% (PN_CHARS_U | [0-9]) ((PN_CHARS | '.')* PN_CHARS)?
	bnode_label([Code| Codes]) :-
		(	pn_chars_u(Code) -> true
		;	ascii_digit(Code)
		),
		bnode_label_rest(Codes).

	bnode_label_rest([]).
	bnode_label_rest([Code| Codes]) :-
		(	Code == 0'. ->
			Codes = [_| _],
			bnode_label_rest(Codes)
		;	pn_chars(Code),
			bnode_label_rest(Codes)
		).

	pn_chars_base(Code) :-
		(	Code >= 0'A, Code =< 0'Z -> true
		;	Code >= 0'a, Code =< 0'z -> true
		;	Code >= 0xC0, Code =< 0xD6 -> true
		;	Code >= 0xD8, Code =< 0xF6 -> true
		;	Code >= 0xF8, Code =< 0x2FF -> true
		;	Code >= 0x370, Code =< 0x37D -> true
		;	Code >= 0x37F, Code =< 0x1FFF -> true
		;	Code >= 0x200C, Code =< 0x200D -> true
		;	Code >= 0x2070, Code =< 0x218F -> true
		;	Code >= 0x2C00, Code =< 0x2FEF -> true
		;	Code >= 0x3001, Code =< 0xD7FF -> true
		;	Code >= 0xF900, Code =< 0xFDCF -> true
		;	Code >= 0xFDF0, Code =< 0xFFFD -> true
		;	Code >= 0x10000, Code =< 0xEFFFF
		).

	pn_chars_u(Code) :-
		(	pn_chars_base(Code) -> true
		;	Code == 0'_
		).

	pn_chars(Code) :-
		(	pn_chars_u(Code) -> true
		;	Code == 0'- -> true
		;	ascii_digit(Code) -> true
		;	Code == 0xB7 -> true
		;	Code >= 0x300, Code =< 0x36F -> true
		;	Code >= 0x203F, Code =< 0x2040
		).

	% well-formed language tags (BCP 47 section 2.2.9, without checking the registered subtag structure):
	% a primary subtag with 2 to 8 letters (or a single x or i letter followed by other subtags)
	% followed by subtags with 1 to 8 letters or digits
	lowercase_language_tag(Tag, LowercaseTag) :-
		atom_codes(Tag, Codes),
		(	language_tag_codes(Codes) ->
			downcase_codes(Codes, LowercaseCodes),
			atom_codes(LowercaseTag, LowercaseCodes)
		;	domain_error(language_tag, Tag)
		).

	language_tag_codes(Codes) :-
		language_subtags(Codes, [Primary| Subtags]),
		primary_subtag(Primary, Subtags),
		language_subtags_ok(Subtags).

	language_subtags(Codes, [Subtag| Subtags]) :-
		language_subtag(Codes, Subtag, Rest),
		(	Rest == [] ->
			Subtags = []
		;	Rest = [0'-| Rest1],
			language_subtags(Rest1, Subtags)
		).

	language_subtag([Code| Codes], [Code| Subtag], Rest) :-
		Code \== 0'-,
		!,
		language_subtag(Codes, Subtag, Rest).
	language_subtag(Rest, [], Rest).

	primary_subtag(Subtag, Subtags) :-
		all_ascii_alpha(Subtag),
		length(Subtag, Length),
		(	Length >= 2,
			Length =< 8 ->
			true
		;	Length =:= 1,
			Subtag = [Code],
			(Code == 0'x ; Code == 0'X ; Code == 0'i ; Code == 0'I),
			Subtags \== []
		).

	language_subtags_ok([]).
	language_subtags_ok([Subtag| Subtags]) :-
		length(Subtag, Length),
		Length >= 1,
		Length =< 8,
		all_ascii_alpha_numeric(Subtag),
		language_subtags_ok(Subtags).

	all_ascii_alpha([]).
	all_ascii_alpha([Code| Codes]) :-
		ascii_alpha(Code),
		all_ascii_alpha(Codes).

	all_ascii_alpha_numeric([]).
	all_ascii_alpha_numeric([Code| Codes]) :-
		ascii_alpha_numeric(Code),
		all_ascii_alpha_numeric(Codes).

	downcase_codes([], []).
	downcase_codes([Code| Codes], [Downcased| DowncasedCodes]) :-
		(	Code >= 0'A, Code =< 0'Z ->
			Downcased is Code + 32
		;	Downcased = Code
		),
		downcase_codes(Codes, DowncasedCodes).

	ascii_alpha(Code) :-
		(	Code >= 0'a, Code =< 0'z -> true
		;	Code >= 0'A, Code =< 0'Z
		).

	ascii_digit(Code) :-
		Code >= 0'0,
		Code =< 0'9.

	ascii_alpha_numeric(Code) :-
		(	ascii_alpha(Code) -> true
		;	ascii_digit(Code)
		).

:- end_object.


:- object(rdf,
	extends(rdf(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF terms using atom literal lexical forms.',
		see_also is [rdf(_)]
	]).

:- end_object.
