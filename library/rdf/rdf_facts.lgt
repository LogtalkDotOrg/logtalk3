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


:- object(rdf_facts(_Representation_),
	implements(rdf_facts_protocol),
	imports(options)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'Conversion of RDF statements to and from plain Prolog facts. Used by the ``rdf_graph``, ``rdf_dataset``, and ``rdf_store`` libraries to define their ``as_facts`` and ``from_facts`` predicates.',
		remarks is [
			'Flat encoding' - 'The flat encoding represents terms by atoms using the N-Triples syntax. The encoder and the decoder are implemented here (and not by the N-Triples serializer and parser, which are defined by libraries that depend on the ``rdf`` library) but use the same escape sequences.',
			'Blank node labels' - 'The flat encoding rejects (by throwing a ``domain_error(rdf_flat_term, Term)`` error) the terms that its decoder cannot read back: blank nodes with an empty label or a label containing a space (which separates the terms) and language tags that are not valid or that would be decoded as a tag with a base direction.',
			'Language tags' - 'The decoder of the flat encoding converts language tags to lowercase.'
		],
		see_also is [rdf_facts_protocol, rdf]
	]).

	:- uses(list, [
		append/3, member/2
	]).

	:- uses(rdf(_Representation_), [
		is_bnode/1, is_iri/1, well_formed_quad/1, well_formed_triple/1
	]).

	:- uses(type, [
		check/3
	]).

	% statements to facts

	statements_to_facts(Statements, Facts, UserOptions) :-
		context(Context),
		check(list, Statements, Context),
		(	ground(Statements) ->
			true
		;	instantiation_error
		),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(shape(Shape), Options),
		^^option(functor(Functor), Options),
		^^option(terms(Terms), Options),
		^^option(triple_terms(TripleTerms), Options),
		^^option(graph(Graph), Options),
		^^option(graph_facts(GraphFacts), Options),
		functor_name(Functor, Shape, Name),
		statements_parts(Statements, Quads, Markers),
		encode_quads(Quads, Shape, Name, Terms, TripleTerms, Graph, Facts0, Facts1),
		(	Shape == quad,
			GraphFacts == true ->
			graph_names(Quads, Markers, GraphNames),
			graph_facts(GraphNames, Terms, Facts1, [])
		;	Facts1 = []
		),
		sort(Facts0, Facts).

	functor_name(Functor, Shape, Name) :-
		(	Functor \== default ->
			Name = Functor
		;	Shape == triple ->
			Name = triple
		;	Name = quad
		).

	% separates and checks the statements: quads (triples are quads in the
	% default graph) and graph(Name) markers for (empty) named graphs
	statements_parts([], [], []).
	statements_parts([Statement| Statements], Quads, Markers) :-
		(	Statement = t(Subject, Predicate, Object) ->
			(	well_formed_triple(Statement) ->
				Quads = [q(Subject, Predicate, Object, default)| Quads1]
			;	domain_error(rdf_triple, Statement)
			),
			Markers = Markers1
		;	Statement = q(_, _, _, _) ->
			(	well_formed_quad(Statement) ->
				Quads = [Statement| Quads1]
			;	domain_error(rdf_quad, Statement)
			),
			Markers = Markers1
		;	Statement = graph(Name),
			(	is_iri(Name) ->
				true
			;	is_bnode(Name)
			) ->
			Quads = Quads1,
			Markers = [Name| Markers1]
		;	domain_error(rdf_statement, Statement)
		),
		statements_parts(Statements, Quads1, Markers1).

	% facts are accumulated using difference lists
	encode_quads([], _, _, _, _, _, Facts, Facts).
	encode_quads([Quad| Quads], Shape, Name, Terms, TripleTerms, Graph, Facts, Tail) :-
		Quad = q(Subject, Predicate, Object, QuadGraph),
		(	Shape == triple ->
			(	QuadGraph == Graph ->
				encode_term(Subject, Terms, Subject1),
				encode_term(Predicate, Terms, Predicate1),
				encode_object(Object, Terms, TripleTerms, Object1, Facts1, Facts2),
				Fact =.. [Name, Subject1, Predicate1, Object1],
				Facts = [Fact| Facts1]
			;	Facts = Facts2
			)
		;	encode_term(Subject, Terms, Subject1),
			encode_term(Predicate, Terms, Predicate1),
			encode_object(Object, Terms, TripleTerms, Object1, Facts1, Facts2),
			encode_graph(QuadGraph, Terms, QuadGraph1),
			Fact =.. [Name, Subject1, Predicate1, Object1, QuadGraph1],
			Facts = [Fact| Facts1]
		),
		encode_quads(Quads, Shape, Name, Terms, TripleTerms, Graph, Facts2, Tail).

	encode_graph(Graph, Terms, Encoded) :-
		(	Graph == default ->
			Encoded = default
		;	encode_term(Graph, Terms, Encoded)
		).

	encode_term(Term, Terms, Encoded) :-
		(	Terms == flat ->
			term_atom(Term, Encoded)
		;	Encoded = Term
		).

	% in the reified mode, triple terms are replaced by their identifiers
	% (the atoms representing them in the flat encoding) and their components
	% are returned as triple_term/4 facts
	encode_object(Object, Terms, TripleTerms, Encoded, Facts, Tail) :-
		(	TripleTerms == reified,
			Object = triple_term(Subject, Predicate, Object0) ->
			term_atom(Object, Id),
			encode_term(Subject, Terms, Subject1),
			encode_term(Predicate, Terms, Predicate1),
			encode_object(Object0, Terms, TripleTerms, Object1, Facts1, Tail),
			Encoded = Id,
			Facts = [triple_term(Id, Subject1, Predicate1, Object1)| Facts1]
		;	encode_term(Object, Terms, Encoded),
			Facts = Tail
		).

	graph_names(Quads, Markers, GraphNames) :-
		quads_graph_names(Quads, Markers, GraphNames0),
		sort(GraphNames0, GraphNames).

	quads_graph_names([], GraphNames, GraphNames).
	quads_graph_names([q(_, _, _, Graph)| Quads], GraphNames0, GraphNames) :-
		(	Graph == default ->
			GraphNames1 = GraphNames0
		;	GraphNames1 = [Graph| GraphNames0]
		),
		quads_graph_names(Quads, GraphNames1, GraphNames).

	graph_facts([], _, Facts, Facts).
	graph_facts([GraphName| GraphNames], Terms, [graph(Encoded)| Facts], Tail) :-
		encode_term(GraphName, Terms, Encoded),
		graph_facts(GraphNames, Terms, Facts, Tail).

	% facts to statements

	facts_to_statements(Facts, Statements, UserOptions) :-
		context(Context),
		check(list, Facts, Context),
		(	ground(Facts) ->
			true
		;	instantiation_error
		),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(shape(Shape), Options),
		^^option(functor(Functor), Options),
		^^option(terms(Terms), Options),
		^^option(triple_terms(TripleTerms), Options),
		^^option(graph(Graph), Options),
		^^option(graph_facts(GraphFacts), Options),
		^^option(other_facts(OtherFacts), Options),
		functor_name(Functor, Shape, Name),
		(	TripleTerms == reified ->
			triple_term_pairs(Facts, Pairs)
		;	Pairs = []
		),
		decode_facts(Facts, config(Shape, Name, Terms, TripleTerms, Graph, GraphFacts, OtherFacts, Pairs), Statements0),
		sort(Statements0, Statements).

	% the triple_term/4 facts indexed by their identifiers
	triple_term_pairs(Facts, Pairs) :-
		triple_term_pairs_(Facts, Pairs0),
		sort(Pairs0, Pairs),
		unique_identifiers(Pairs).

	triple_term_pairs_([], []).
	triple_term_pairs_([Fact| Facts], Pairs) :-
		(	Fact = triple_term(Id, _, _, _) ->
			(	atom(Id) ->
				Pairs = [Id-Fact| Pairs1]
			;	domain_error(rdf_fact, Fact)
			)
		;	Pairs = Pairs1
		),
		triple_term_pairs_(Facts, Pairs1).

	unique_identifiers([]).
	unique_identifiers([Id-_| Pairs]) :-
		(	Pairs = [Id-Fact2| _] ->
			domain_error(rdf_fact, Fact2)
		;	unique_identifiers(Pairs)
		).

	decode_facts([], _, []).
	decode_facts([Fact| Facts], Config, Statements) :-
		decode_fact(Fact, Config, Result),
		(	Result == skip ->
			Statements = Statements1
		;	Statements = [Result| Statements1]
		),
		decode_facts(Facts, Config, Statements1).

	decode_fact(Fact, Config, Result) :-
		Config = config(Shape, Name, Terms, TripleTerms, Graph, GraphFacts, OtherFacts, Pairs),
		(	main_fact(Fact, Shape, Name, Args) ->
			decode_statement(Args, Shape, Terms, TripleTerms, Graph, Pairs, Fact, Result)
		;	GraphFacts == true,
			Shape == quad,
			Fact = graph(GraphName0) ->
			decode_term(GraphName0, Terms, GraphName, Fact),
			(	is_iri(GraphName) ->
				Result = graph(GraphName)
			;	is_bnode(GraphName) ->
				Result = graph(GraphName)
			;	domain_error(rdf_fact, Fact)
			)
		;	TripleTerms == reified,
			Fact = triple_term(_, _, _, _) ->
			Result = skip
		;	OtherFacts == ignore ->
			Result = skip
		;	domain_error(rdf_fact, Fact)
		).

	main_fact(Fact, Shape, Name, Args) :-
		compound(Fact),
		Fact =.. [Name| Args],
		(	Shape == triple ->
			Args = [_, _, _]
		;	Args = [_, _, _, _]
		).

	decode_statement(Args, Shape, Terms, TripleTerms, Graph, Pairs, Fact, Statement) :-
		Args = [Subject0, Predicate0, Object0| Rest],
		decode_term(Subject0, Terms, Subject, Fact),
		decode_term(Predicate0, Terms, Predicate, Fact),
		decode_object(Object0, Terms, TripleTerms, Pairs, [], Object, Fact),
		(	Shape == triple ->
			QuadGraph = Graph
		;	Rest = [QuadGraph0],
			(	QuadGraph0 == default ->
				QuadGraph = default
			;	decode_term(QuadGraph0, Terms, QuadGraph, Fact)
			)
		),
		(	well_formed_quad(q(Subject, Predicate, Object, QuadGraph)) ->
			true
		;	domain_error(rdf_fact, Fact)
		),
		(	Shape == triple,
			QuadGraph == default ->
			Statement = t(Subject, Predicate, Object)
		;	Statement = q(Subject, Predicate, Object, QuadGraph)
		).

	decode_term(Term0, Terms, Term, _) :-
		(	Terms == structured ->
			Term = Term0
		;	atom(Term0),
			decode_atom(Term0, Term1) ->
			Term = Term1
		;	domain_error(rdf_flat_term, Term0)
		).

	% in the reified mode, an atom in an object position is the identifier of
	% a triple term when there is a triple_term/4 fact for it; the Path
	% argument is used to detect triple terms defined in terms of themselves
	decode_object(Object0, Terms, TripleTerms, Pairs, Path, Object, Fact) :-
		(	TripleTerms == reified,
			atom(Object0) ->
			(	member(Object0-TripleTermFact, Pairs) ->
				(	member(Object0, Path) ->
					domain_error(rdf_fact, TripleTermFact)
				;	TripleTermFact = triple_term(_, Subject0, Predicate0, Object1),
					decode_term(Subject0, Terms, Subject, TripleTermFact),
					decode_term(Predicate0, Terms, Predicate, TripleTermFact),
					decode_object(Object1, Terms, TripleTerms, Pairs, [Object0| Path], Object2, TripleTermFact),
					(	well_formed_triple(t(Subject, Predicate, Object2)) ->
						Object = triple_term(Subject, Predicate, Object2)
					;	domain_error(rdf_fact, TripleTermFact)
					)
				)
			;	Terms == flat,
				decode_atom(Object0, Object3) ->
				Object = Object3
			;	existence_error(rdf_triple_term, Object0)
			)
		;	decode_term(Object0, Terms, Object, Fact)
		).

	% options

	default_option(shape(triple)).
	default_option(functor(default)).
	default_option(terms(structured)).
	default_option(triple_terms(nested)).
	default_option(graph(default)).
	default_option(graph_facts(false)).
	default_option(other_facts(error)).

	valid_option(shape(Shape)) :-
		once((Shape == triple; Shape == quad)).
	valid_option(functor(Functor)) :-
		atom(Functor),
		Functor \== triple_term.
	valid_option(terms(Terms)) :-
		once((Terms == structured; Terms == flat)).
	valid_option(triple_terms(Mode)) :-
		once((Mode == nested; Mode == reified)).
	valid_option(graph(Graph)) :-
		nonvar(Graph),
		(	Graph == default ->
			true
		;	is_iri(Graph) ->
			true
		;	is_bnode(Graph)
		).
	valid_option(graph_facts(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(other_facts(Mode)) :-
		once((Mode == error; Mode == ignore)).

	% flat encoding of terms (N-Triples syntax)

	term_atom(Term, Atom) :-
		check_flat_term(Term),
		phrase(flat_term(Term), Codes),
		atom_codes(Atom, Codes).

	% the terms that the decoder cannot read back are rejected: blank node
	% labels must not be empty or contain spaces (which separate the terms)
	% and language tags and base directions must be the ones it recognizes
	check_flat_term(Term) :-
		(	Term = triple_term(Subject, Predicate, Object) ->
			check_flat_term(Subject),
			check_flat_term(Predicate),
			check_flat_term(Object)
		;	flat_representable(Term) ->
			true
		;	domain_error(rdf_flat_term, Term)
		).

	flat_representable(Term) :-
		(	Term = bnode(Label) ->
			atom_codes(Label, Codes),
			Codes \== [],
			\+ member(32, Codes)
		;	Term = lang_literal(_, Tag) ->
			atom_codes(Tag, Codes),
			language_tag(Codes, _, none)
		;	Term = dir_lang_literal(_, Tag, Direction) ->
			atom_codes(Tag, Codes),
			language_tag(Codes, _, none),
			once((Direction == ltr; Direction == rtl))
		;	true
		).

	flat_term(iri(IRI)) -->
		[0'<],
		iri_text(IRI),
		[0'>].
	flat_term(bnode(Label)) -->
		[0'_, 0':],
		atom_text(Label).
	flat_term(literal(Lexical, Datatype)) -->
		lexical_form(Lexical),
		(	{Datatype == 'http://www.w3.org/2001/XMLSchema#string'} ->
			[]
		;	[0'^, 0'^, 0'<],
			iri_text(Datatype),
			[0'>]
		).
	flat_term(lang_literal(Lexical, Tag)) -->
		lexical_form(Lexical),
		[0'@],
		atom_text(Tag).
	flat_term(dir_lang_literal(Lexical, Tag, Direction)) -->
		lexical_form(Lexical),
		[0'@],
		atom_text(Tag),
		[0'-, 0'-],
		atom_text(Direction).
	flat_term(triple_term(Subject, Predicate, Object)) -->
		[0'<, 0'<, 0'(, 32],
		flat_term(Subject),
		[32],
		flat_term(Predicate),
		[32],
		flat_term(Object),
		[32, 0'), 0'>, 0'>].

	atom_text(Atom) -->
		{atom_codes(Atom, Codes)},
		codes_text(Codes).

	codes_text([]) -->
		[].
	codes_text([Code| Codes]) -->
		[Code],
		codes_text(Codes).

	iri_text(IRI) -->
		{atom_codes(IRI, Codes)},
		iri_codes_text(Codes).

	iri_codes_text([]) -->
		[].
	iri_codes_text([Code| Codes]) -->
		(	{Code =< 0x20 ; Code == 0x7F ; iri_forbidden(Code)} ->
			uchar(Code)
		;	[Code]
		),
		iri_codes_text(Codes).

	iri_forbidden(0'<).
	iri_forbidden(0'>).
	iri_forbidden(0'").
	iri_forbidden(0'{).
	iri_forbidden(0'}).
	iri_forbidden(0'|).
	iri_forbidden(0'^).
	iri_forbidden(0'`).
	iri_forbidden(0'\\).

	lexical_form(Lexical) -->
		[0'"],
		{rdf_text(_Representation_)::to_native_codes(Lexical, Codes)},
		lexical_codes_text(Codes),
		[0'"].

	lexical_codes_text([]) -->
		[].
	lexical_codes_text([Code| Codes]) -->
		lexical_code_text(Code),
		lexical_codes_text(Codes).

	lexical_code_text(Code) -->
		(	{Code == 0'\b} ->
			[0'\\, 0'b]
		;	{Code == 0'\t} ->
			[0'\\, 0't]
		;	{Code == 0'\n} ->
			[0'\\, 0'n]
		;	{Code == 0'\f} ->
			[0'\\, 0'f]
		;	{Code == 0'\r} ->
			[0'\\, 0'r]
		;	{Code == 0'"} ->
			[0'\\, 0'"]
		;	{Code == 0'\\} ->
			[0'\\, 0'\\]
		;	{Code < 0x20 ; Code == 0x7F ; Code == 0xFFFE ; Code == 0xFFFF} ->
			uchar(Code)
		;	[Code]
		).

	% numeric escape sequence with four uppercase hexadecimal digits
	uchar(Code) -->
		[0'\\, 0'u],
		hex_digit(Code, 12),
		hex_digit(Code, 8),
		hex_digit(Code, 4),
		hex_digit(Code, 0).

	hex_digit(Code, Shift) -->
		{	Digit is (Code >> Shift) /\ 0xF,
			(	Digit < 10 ->
				Hex is 0'0 + Digit
			;	Hex is 0'A + Digit - 10
			)
		},
		[Hex].

	% decoding of the flat encoding; fails if the atom is not a term

	decode_atom(Atom, Term) :-
		atom_codes(Atom, Codes),
		once(phrase(parse_term(Term), Codes)).

	parse_term(triple_term(Subject, Predicate, Object)) -->
		[0'<, 0'<, 0'(, 32],
		!,
		parse_term(Subject),
		[32],
		parse_term(Predicate),
		[32],
		parse_term(Object),
		[32, 0'), 0'>, 0'>].
	parse_term(iri(IRI)) -->
		[0'<],
		!,
		decode_iri_codes(Codes),
		[0'>],
		{atom_codes(IRI, Codes)}.
	parse_term(bnode(Label)) -->
		[0'_, 0':],
		!,
		non_space_codes(Codes),
		{Codes \== [], atom_codes(Label, Codes)}.
	parse_term(Term) -->
		[0'"],
		decode_lexical_codes(Codes),
		[0'"],
		{rdf_text(_Representation_)::from_native_codes(Codes, Lexical)},
		decode_literal_suffix(Lexical, Term).

	decode_literal_suffix(Lexical, Term) -->
		(	[0'^, 0'^, 0'<] ->
			decode_iri_codes(Codes),
			[0'>],
			{atom_codes(Datatype, Codes), Term = literal(Lexical, Datatype)}
		;	[0'@] ->
			non_space_codes(Codes),
			{language_tag(Codes, Tag, Direction)},
			(	{Direction == none} ->
				{Term = lang_literal(Lexical, Tag)}
			;	{Term = dir_lang_literal(Lexical, Tag, Direction)}
			)
		;	{Term = literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')}
		).

	non_space_codes([Code| Codes]) -->
		[Code],
		{Code =\= 32},
		!,
		non_space_codes(Codes).
	non_space_codes([]) -->
		[].

	% IRI references can only contain escaped forbidden characters
	decode_iri_codes([Code| Codes]) -->
		[Code0],
		{Code0 =\= 0'>},
		!,
		(	{Code0 =:= 0'\\} ->
			decode_uchar(Code)
		;	{Code0 > 0x20, Code0 =\= 0x7F, \+ iri_forbidden(Code0), Code = Code0}
		),
		decode_iri_codes(Codes).
	decode_iri_codes([]) -->
		[].

	decode_lexical_codes(Decoded) -->
		[Code0],
		{Code0 =\= 0'"},
		!,
		(	{Code0 =:= 0'\\} ->
			decode_escape(Code),
			{escaped_native_codes(Code, Prefix)}
		;	{Prefix = [Code0]}
		),
		decode_lexical_codes(Codes),
		{append(Prefix, Codes, Decoded)}.
	decode_lexical_codes([]) -->
		[].

	:- if(current_logtalk_flag(unicode, unsupported)).

		escaped_native_codes(Code, Codes) :-
			utf_8_character_set::codes_to_bytes([Code], Codes).

	:- else.

		escaped_native_codes(Code, [Code]).

	:- endif.

	decode_escape(Code) -->
		[Escape],
		(	{simple_escape(Escape, Code)} ->
			[]
		;	{Escape == 0'u} ->
			decode_hex(4, 0, Code)
		;	{Escape == 0'U},
			decode_hex(8, 0, Code)
		).

	decode_uchar(Code) -->
		[Escape],
		(	{Escape == 0'u} ->
			decode_hex(4, 0, Code)
		;	{Escape == 0'U},
			decode_hex(8, 0, Code)
		).

	simple_escape(0't, 0'\t).
	simple_escape(0'b, 0'\b).
	simple_escape(0'n, 0'\n).
	simple_escape(0'r, 0'\r).
	simple_escape(0'f, 0'\f).
	simple_escape(0'", 0'").
	simple_escape(0'\\, 0'\\).
	simple_escape(0'\', 0'\').

	decode_hex(0, Code, Code) -->
		{Code =< 0x10FFFF, \+ (Code >= 0xD800, Code =< 0xDFFF)},
		[].
	decode_hex(N, Code0, Code) -->
		[Digit],
		{	N > 0,
			hex_value(Digit, Value),
			N1 is N - 1,
			Code1 is Code0 * 16 + Value
		},
		decode_hex(N1, Code1, Code).

	hex_value(Digit, Value) :-
		(	Digit >= 0'0, Digit =< 0'9 ->
			Value is Digit - 0'0
		;	Digit >= 0'a, Digit =< 0'f ->
			Value is Digit - 0'a + 10
		;	Digit >= 0'A, Digit =< 0'F,
			Value is Digit - 0'A + 10
		).

	% language tag and optional base direction (always converted to lowercase)
	language_tag(Codes, Tag, Direction) :-
		lowercase_tag(Codes, LowercaseCodes),
		(	append(TagCodes, [0'-, 0'-, 0'l, 0't, 0'r], LowercaseCodes) ->
			Direction = ltr
		;	append(TagCodes, [0'-, 0'-, 0'r, 0't, 0'l], LowercaseCodes) ->
			Direction = rtl
		;	TagCodes = LowercaseCodes,
			Direction = none
		),
		TagCodes = [First| _],
		tag_letter(First),
		atom_codes(Tag, TagCodes).

	tag_letter(Code) :-
		(	Code >= 0'a, Code =< 0'z ->
			true
		;	Code >= 0'A, Code =< 0'Z
		).

	lowercase_tag([], []).
	lowercase_tag([Code| Codes], [Lowercase| Lowercases]) :-
		tag_code(Code, Lowercase),
		lowercase_tag(Codes, Lowercases).

	tag_code(Code, Lowercase) :-
		(	Code >= 0'A, Code =< 0'Z ->
			Lowercase is Code + 32
		;	Code >= 0'a, Code =< 0'z ->
			Lowercase = Code
		;	Code >= 0'0, Code =< 0'9 ->
			Lowercase = Code
		;	Code =:= 0'-,
			Lowercase = Code
		).

:- end_object.


:- object(rdf_facts,
	extends(rdf_facts(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF fact conversion using atom lexical forms.'
	]).

:- end_object.
