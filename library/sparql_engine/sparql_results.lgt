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


:- object(sparql_results(_Representation_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL query result serialization.',
		parameters is ['Representation' - 'Representation of literal lexical forms and serialized text: atom, chars, or codes.']
	]).

	:- public(serialize/3).
	:- mode(serialize(+atom, +compound, -nonvar), zero_or_one_or_error).
	:- info(serialize/3, [
		comment is 'Serializes SELECT or ASK results as JSON or XML, or SELECT results as CSV or TSV. SELECT results are supplied as select(Variables, Solutions), with each solution a list of Name-Value pairs.',
		argnames is ['Format', 'Result', 'Text'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	serialize(json, Result, Text) :-
		json_result(Result, Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).
	serialize(csv, select(Variables, Solutions), Text) :-
		phrase(table(csv, Variables, Solutions), Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).
	serialize(tsv, select(Variables, Solutions), Text) :-
		phrase(table(tsv, Variables, Solutions), Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).
	serialize(xml, Result, Text) :-
		phrase(xml_document(Result), Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).

	json_result(ask(Boolean), Codes) :-
		json_boolean(Boolean, JSONBoolean),
		json(list, dash, atom)::generate(codes(Codes), json([head-json([]), boolean-JSONBoolean])).
	json_result(select(Variables, Solutions), Codes) :-
		json_bindings(Solutions, Variables, Bindings),
		json_atoms(Variables, JSONVariables),
		JSON = json([head-json([vars-JSONVariables]), results-json([bindings-Bindings])]),
		json(list, dash, atom)::generate(codes(Codes), JSON).

	xml_document(Result) -->
		atom_text('<?xml version="1.0" encoding="UTF-8"?>\n<sparql xmlns="http://www.w3.org/2005/sparql-results#"'),
		(	{directional_result(Result)} ->
			atom_text(' xmlns:its="http://www.w3.org/2005/11/its" its:version="2.0"')
		;	[]
		),
		atom_text('>'),
		xml_result(Result),
		atom_text('</sparql>\n').

	directional_result(select(Variables, Solutions)) :-
		member(Solution, Solutions),
		member(Name-Term, Solution),
		memberchk(Name, Variables),
		contains_direction(Term),
		!.

	contains_direction(dir_lang_literal(_, _, _)).
	contains_direction(triple_term(Subject, _, _)) :-
		contains_direction(Subject).
	contains_direction(triple_term(_, _, Object)) :-
		contains_direction(Object).

	xml_result(ask(Boolean)) -->
		{memberchk(Boolean, [true, false])},
		atom_text('<head/><boolean>'),
		atom_text(Boolean),
		atom_text('</boolean>').
	xml_result(select(Variables, Solutions)) -->
		atom_text('<head>'),
		xml_variables(Variables),
		atom_text('</head><results>'),
		xml_rows(Solutions, Variables),
		atom_text('</results>').

	xml_variables([]) -->
		[].
	xml_variables([Variable| Variables]) -->
		atom_text('<variable name="'),
		xml_atom(Variable),
		atom_text('"/>'),
		xml_variables(Variables).

	xml_rows([], _) -->
		[].
	xml_rows([Solution| Solutions], Variables) -->
		atom_text('<result>'),
		xml_bindings(Variables, Solution),
		atom_text('</result>'),
		xml_rows(Solutions, Variables).

	xml_bindings([], _) -->
		[].
	xml_bindings([Variable| Variables], Solution) -->
		(	{member(Variable-Term, Solution)} ->
			xml_binding(Variable, Term)
		;	[]
		),
		xml_bindings(Variables, Solution).

	xml_binding(Variable, Term) -->
		atom_text('<binding name="'),
		xml_atom(Variable),
		atom_text('">'),
		xml_term(Term),
		atom_text('</binding>').

	xml_term(iri(IRI)) -->
		atom_text('<uri>'),
		xml_atom(IRI),
		atom_text('</uri>').
	xml_term(bnode(Label)) -->
		atom_text('<bnode>'),
		xml_atom(Label),
		atom_text('</bnode>').
	xml_term(literal(Lexical, Datatype)) -->
		atom_text('<literal datatype="'),
		xml_atom(Datatype),
		atom_text('">'),
		xml_literal_text(Lexical),
		atom_text('</literal>').
	xml_term(lang_literal(Lexical, Language)) -->
		atom_text('<literal xml:lang="'),
		xml_atom(Language),
		atom_text('">'),
		xml_literal_text(Lexical),
		atom_text('</literal>').
	xml_term(dir_lang_literal(Lexical, Language, Direction)) -->
		atom_text('<literal xml:lang="'),
		xml_atom(Language),
		atom_text('" its:dir="'),
		xml_atom(Direction),
		atom_text('">'),
		xml_literal_text(Lexical),
		atom_text('</literal>').
	xml_term(triple_term(Subject, Predicate, Object)) -->
		atom_text('<triple><subject>'),
		xml_term(Subject),
		atom_text('</subject><predicate>'),
		xml_term(Predicate),
		atom_text('</predicate><object>'),
		xml_term(Object),
		atom_text('</object></triple>').

	xml_atom(Text) -->
		{native_atom_codes(Text, Codes)},
		xml_codes(Codes).

	xml_literal_text(Text) -->
		{rdf_text(_Representation_)::to_codes(Text, Codes)},
		xml_codes(Codes).

	xml_codes([]) -->
		[].
	xml_codes([Code| Codes]) -->
		xml_code(Code),
		xml_codes(Codes).

	xml_code(0'&) -->
		!,
		atom_text('&amp;').
	xml_code(0'<) -->
		!,
		atom_text('&lt;').
	xml_code(0'>) -->
		!,
		atom_text('&gt;').
	xml_code(0'") -->
		!,
		atom_text('&quot;').
	xml_code(0'\t) -->
		!,
		atom_text('&#x9;').
	xml_code(0'\n) -->
		!,
		atom_text('&#xA;').
	xml_code(0'\r) -->
		!,
		atom_text('&#xD;').
	xml_code(Code) -->
		{(	Code =< 0xD7FF ->
			0x20 =< Code
		;	Code =< 0xFFFD ->
			0xE000 =< Code
		;	0x10000 =< Code, Code =< 0x10FFFF
		)},
		[Code].

	table(Format, Variables, Solutions) -->
		header(Variables, Format),
		line_ending(Format),
		rows(Solutions, Format, Variables).

	header([], _) -->
		[].
	header([Variable| Variables], Format) -->
		header_field(Format, Variable),
		header_rest(Variables, Format).

	header_rest([], _) -->
		[].
	header_rest([Variable| Variables], Format) -->
		separator(Format),
		header_field(Format, Variable),
		header_rest(Variables, Format).

	header_field(csv, Variable) -->
		{native_atom_codes(Variable, Codes)},
		csv_field(Codes).
	header_field(tsv, Variable) -->
		[0'?],
		atom_text(Variable).

	rows([], _, _) -->
		[].
	rows([Solution| Solutions], Format, Variables) -->
		row(Variables, Format, Solution),
		line_ending(Format),
		rows(Solutions, Format, Variables).

	row([], _, _) -->
		[].
	row([Variable| Variables], Format, Solution) -->
		binding_field(Format, Variable, Solution),
		row_rest(Variables, Format, Solution).

	row_rest([], _, _) -->
		[].
	row_rest([Variable| Variables], Format, Solution) -->
		separator(Format),
		binding_field(Format, Variable, Solution),
		row_rest(Variables, Format, Solution).

	binding_field(Format, Variable, Solution) -->
		(	{member(Variable-Term, Solution)} ->
			term_field(Format, Term)
		;	[]
		).

	separator(csv) -->
		[0',].
	separator(tsv) -->
		[0'\t].

	line_ending(csv) -->
		[0'\r, 0'\n].
	line_ending(tsv) -->
		[0'\n].

	term_field(csv, Term) -->
		{csv_term(Term, Codes)},
		csv_field(Codes).
	term_field(tsv, Term) -->
		tsv_term(Term).

	csv_term(iri(IRI), Codes) :-
		native_atom_codes(IRI, Codes).
	csv_term(bnode(Label), [0'_, 0':| Codes]) :-
		native_atom_codes(Label, Codes).
	csv_term(literal(Lexical, _), Codes) :-
		rdf_text(_Representation_)::to_codes(Lexical, Codes).
	csv_term(lang_literal(Lexical, _), Codes) :-
		rdf_text(_Representation_)::to_codes(Lexical, Codes).
	csv_term(dir_lang_literal(Lexical, _, _), Codes) :-
		rdf_text(_Representation_)::to_codes(Lexical, Codes).
	csv_term(triple_term(Subject, Predicate, Object), Codes) :-
		phrase(csv_triple_term(Subject, Predicate, Object), Codes).

	csv_triple_term(Subject, Predicate, Object) -->
		atom_text('<<( '),
		csv_triple_component(Subject),
		[0' ],
		csv_triple_component(Predicate),
		[0' ],
		csv_triple_component(Object),
		atom_text(' )>>').

	csv_triple_component(iri(IRI)) -->
		{native_atom_codes(IRI, Codes)},
		csv_field(Codes).
	csv_triple_component(bnode(Label)) -->
		{native_atom_codes(Label, LabelCodes)},
		csv_field([0'_, 0':| LabelCodes]).
	csv_triple_component(literal(Lexical, _)) -->
		csv_triple_literal(Lexical).
	csv_triple_component(lang_literal(Lexical, _)) -->
		csv_triple_literal(Lexical).
	csv_triple_component(dir_lang_literal(Lexical, _, _)) -->
		csv_triple_literal(Lexical).
	csv_triple_component(triple_term(Subject, Predicate, Object)) -->
		{phrase(csv_triple_term(Subject, Predicate, Object), Codes)},
		csv_field(Codes).

	csv_triple_literal(Lexical) -->
		[0'"],
		{rdf_text(_Representation_)::to_codes(Lexical, Codes)},
		csv_escaped(Codes),
		[0'"].

	csv_field(Codes) -->
		(	{csv_quoted(Codes)} ->
			[0'"],
			csv_escaped(Codes),
			[0'"]
		;	codes_text(Codes)
		).

	csv_quoted(Codes) :-
		member(Code, Codes),
		member(Code, [0'", 0',, 0'\r, 0'\n]),
		!.

	csv_escaped([]) -->
		[].
	csv_escaped([0'"| Codes]) -->
		!,
		[0'", 0'"],
		csv_escaped(Codes).
	csv_escaped([Code| Codes]) -->
		[Code],
		csv_escaped(Codes).

	tsv_term(iri(IRI)) -->
		[0'<],
		tsv_iri(IRI),
		[0'>].
	tsv_term(bnode(Label)) -->
		[0'_, 0':],
		atom_text(Label).
	tsv_term(literal(Lexical, Datatype)) -->
		tsv_literal(Lexical),
		(	{Datatype == 'http://www.w3.org/2001/XMLSchema#string'} ->
			[]
		;	[0'^, 0'^, 0'<],
			tsv_iri(Datatype),
			[0'>]
		).
	tsv_term(lang_literal(Lexical, Language)) -->
		tsv_literal(Lexical),
		[0'@],
		atom_text(Language).
	tsv_term(dir_lang_literal(Lexical, Language, Direction)) -->
		tsv_literal(Lexical),
		[0'@],
		atom_text(Language),
		atom_text('--'),
		atom_text(Direction).
	tsv_term(triple_term(Subject, Predicate, Object)) -->
		atom_text('<<( '),
		tsv_term(Subject),
		[0' ],
		tsv_term(Predicate),
		[0' ],
		tsv_term(Object),
		atom_text(' )>>').

	tsv_iri(IRI) -->
		{native_atom_codes(IRI, Codes)},
		tsv_iri_codes(Codes).

	tsv_iri_codes([]) -->
		[].
	tsv_iri_codes([Code| Codes]) -->
		(	{Code =< 0x20; Code == 0x7f; memberchk(Code, [0'<, 0'>, 0'", 0'{, 0'}, 0'|, 0'^, 0'`, 0'\\])} ->
			unicode_escape(Code)
		;	[Code]
		),
		tsv_iri_codes(Codes).

	tsv_literal(Lexical) -->
		[0'"],
		{rdf_text(_Representation_)::to_codes(Lexical, Codes)},
		tsv_literal_codes(Codes),
		[0'"].

	tsv_literal_codes([]) -->
		[].
	tsv_literal_codes([Code| Codes]) -->
		tsv_literal_code(Code),
		tsv_literal_codes(Codes).

	tsv_literal_code(0'\t) -->
		!,
		[0'\\, 0't].
	tsv_literal_code(0'\n) -->
		!,
		[0'\\, 0'n].
	tsv_literal_code(0'\r) -->
		!,
		[0'\\, 0'r].
	tsv_literal_code(0'\b) -->
		!,
		[0'\\, 0'b].
	tsv_literal_code(0'\f) -->
		!,
		[0'\\, 0'f].
	tsv_literal_code(0'") -->
		!,
		[0'\\, 0'"].
	tsv_literal_code(0'\\) -->
		!,
		[0'\\, 0'\\].
	tsv_literal_code(Code) -->
		{Code < 0x20; Code == 0x7f},
		!,
		unicode_escape(Code).
	tsv_literal_code(Code) -->
		[Code].

	unicode_escape(Code) -->
		[0'\\, 0'u],
		hex_digit(Code, 12),
		hex_digit(Code, 8),
		hex_digit(Code, 4),
		hex_digit(Code, 0).

	hex_digit(Code, Shift) -->
		{	Digit is (Code >> Shift) /\ 15,
			(	Digit < 10 ->
				Hex is 0'0 + Digit
			;	Hex is 0'A + Digit - 10
			)
		},
		[Hex].

	atom_text(Atom) -->
		{native_atom_codes(Atom, Codes)},
		codes_text(Codes).

	native_atom_codes(Atom, Codes) :-
		atom_codes(Atom, NativeCodes),
		rdf_text(codes)::from_native_codes(NativeCodes, Codes).

	codes_text([]) -->
		[].
	codes_text([Code| Codes]) -->
		[Code],
		codes_text(Codes).

	json_boolean(true, @true).
	json_boolean(false, @false).

	json_bindings([], _, []).
	json_bindings([Solution| Solutions], Variables, [json(Pairs)| Bindings]) :-
		json_solution(Variables, Solution, Pairs),
		json_bindings(Solutions, Variables, Bindings).

	json_solution([], _, []).
	json_solution([Name| Names], Solution, Pairs) :-
		(	member(Name-Term, Solution) ->
			json_term(Term, JSON),
			json_atom(Name, JSONName),
			Pairs = [JSONName-JSON| Tail]
		;	Pairs = Tail
		),
		json_solution(Names, Solution, Tail).

	json_term(iri(IRI), json([type-uri, value-JSONIRI])) :-
		json_atom(IRI, JSONIRI).
	json_term(bnode(Label), json([type-bnode, value-JSONLabel])) :-
		json_atom(Label, JSONLabel).
	json_term(literal(Text, Datatype), json([type-literal, value-JSONText, datatype-JSONDatatype])) :-
		json_text(Text, JSONText),
		json_atom(Datatype, JSONDatatype).
	json_term(lang_literal(Text, Language), json([type-literal, value-JSONText, 'xml:lang'-Language])) :-
		json_text(Text, JSONText).
	json_term(dir_lang_literal(Text, Language, Direction), json([type-literal, value-JSONText, 'xml:lang'-Language, 'its:dir'-Direction])) :-
		json_text(Text, JSONText).
	json_term(triple_term(Subject, Predicate, Object), json([type-triple, value-json([subject-SubjectJSON, predicate-PredicateJSON, object-ObjectJSON])])) :-
		json_term(Subject, SubjectJSON),
		json_term(Predicate, PredicateJSON),
		json_term(Object, ObjectJSON).

	json_atoms([], []).
	json_atoms([Atom| Atoms], [JSONAtom| JSONAtoms]) :-
		json_atom(Atom, JSONAtom),
		json_atoms(Atoms, JSONAtoms).

	json_atom(Atom, codes(Codes)) :-
		native_atom_codes(Atom, Codes).

	json_text(Text, codes(Codes)) :-
		rdf_text(_Representation_)::to_codes(Text, Codes).

:- end_object.


:- object(sparql_results,
	extends(sparql_results(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL query result serialization using atoms.'
	]).

:- end_object.
