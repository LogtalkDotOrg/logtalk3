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


:- category(n_statements_grammar).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Document grammar shared by the N-Triples and N-Quads parsers (RDF 1.1 and RDF 1.2, including the version directive, triple terms, and directional language-tagged strings). The importing objects must also import the ``rdf_parser_common`` category and define the ``quads/0`` predicate, which is true when the statements can have a graph label.',
		remarks is [
			'Version' - 'The effective version is the one selected by the ``version/1`` option (unless ``auto``) or otherwise the one declared by the last version directive in the document. In version ``''1.1''``, triple terms and directional language tags are errors. In version ``''1.2-basic''``, triple terms are errors.'
		]
	]).

	:- protected(quads/0).
	:- mode(quads, zero_or_one).
	:- info(quads/0, [
		comment is 'True if statements can have a graph label (N-Quads).'
	]).

	:- protected(parse_statements/4).
	:- mode(parse_statements(+list(integer), +compound, +compound, -compound), one).
	:- info(parse_statements/4, [
		comment is 'Parses the statements of a document using the given parser configuration and output state.',
		argnames is ['Codes', 'Config', 'Out0', 'Out']
	]).

	:- protected(statements_start/3).
	:- mode(statements_start(+compound, +compound, -compound), one).
	:- info(statements_start/3, [
		comment is 'Creates the initial parser state for parsing the lines of a document one at a time using the given parser configuration and output state.',
		argnames is ['Config', 'Out0', 'State']
	]).

	:- protected(statements_line/4).
	:- mode(statements_line(+list(integer), +compound, +compound, -compound), one).
	:- info(statements_line/4, [
		comment is 'Parses a chunk of a document with complete lines (a statement, a comment, or a version directive never spans lines) updating the parser state. Throws an internal syntax error when the chunk is not valid.',
		argnames is ['Codes', 'Config', 'State0', 'State']
	]).

	:- protected(statements_end/2).
	:- mode(statements_end(+compound, -compound), one).
	:- info(statements_end/2, [
		comment is 'Returns the output state from the parser state at the end of a document parsed one line at a time.',
		argnames is ['State', 'Out']
	]).

	:- uses(rdf_lexical, [
		bad//1, blank_node_label//1, hspaces//0, iriref//1, lang_dir//2, skip_comment//0, skip_to_eol//0,
		string_literal//2, string_literal_codes//2
	]).

	:- uses(list, [
		memberchk/2
	]).

	:- private(peek//1).
	:- mode_non_terminal(peek(-integer), zero_or_one).
	:- info(peek//1, [
		comment is 'Returns the next code point without consuming it. Fails at the end of the document.',
		argnames is ['Code']
	]).

	:- private(iri_node//2).
	:- mode_non_terminal(iri_node(+compound, -compound), one).
	:- info(iri_node//2, [
		comment is 'Parses an IRI reference and constructs an IRI term.',
		argnames is ['Config', 'Term']
	]).

	:- private(bnode_node//4).
	:- mode_non_terminal(bnode_node(+compound, -compound, +compound, -compound), one).
	:- info(bnode_node//4, [
		comment is 'Parses a blank node label and constructs a blank node term, updating the blank node scope state.',
		argnames is ['Config', 'Term', 'BN0', 'BN']
	]).

	:- private(literal//3).
	:- mode_non_terminal(literal(+compound, +atom, -compound), one).
	:- info(literal//3, [
		comment is 'Parses a literal and constructs a literal term.',
		argnames is ['Config', 'Version', 'Literal']
	]).

	parse_statements(Codes, Config, Out0, Out) :-
		statements_start(Config, Out0, State0),
		statements_line(Codes, Config, State0, State),
		statements_end(State, Out).

	statements_start(Config, Out0, st(Version, BN, Out)) :-
		Config = config(Version, _, _, _, _, _),
		::new_bnode_state(BN),
		(	Version == auto ->
			Out = Out0
		;	::emit_version(Version, Out0, Out)
		).

	statements_line(Codes, Config, State0, State) :-
		(	phrase(lines(Config, State0, State), Codes) ->
			true
		;	throw(rdf_syntax_error('syntax error', Codes))
		).

	statements_end(st(_, _, Out), Out).

	% lines

	lines(Config, State0, State) -->
		hspaces,
		lines_(Config, State0, State).

	lines_(_, State, State) -->
		eos,
		!.
	lines_(Config, State0, State) -->
		[Code],
		{Code == 0'\n ; Code == 0'\r},
		!,
		lines(Config, State0, State).
	lines_(Config, State0, State) -->
		[0'#],
		!,
		skip_to_eol,
		lines(Config, State0, State).
	lines_(Config, State0, State) -->
		[0'V, 0'E, 0'R, 0'S, 0'I, 0'O, 0'N],
		!,
		version_directive(Config, State0, State1),
		lines(Config, State1, State).
	lines_(Config, State0, State) -->
		statement(Config, State0, State1),
		lines(Config, State1, State).

	peek(Code) -->
		call(lookahead(Code)).

	lookahead(Code, [Code| Codes], [Code| Codes]).

	% the version directive does not end with a full stop
	version_directive(Config, st(Version0, BN, Out0), st(Version, BN, Out)) -->
		hspaces,
		[0'"],
		!,
		string_literal(0'", Label),
		declared_version(Label, Config, Version0, Version),
		{::emit_version(Label, Out0, Out)},
		end_of_line.
	version_directive(_, _, _) -->
		bad('invalid version directive').

	declared_version(Label, config(ConfigVersion, _, _, _, _, _), Version0, Version) -->
		{memberchk(Label, ['1.1', '1.2', '1.2-basic'])},
		!,
		{	ConfigVersion == auto ->
			Version = Label
		;	Version = Version0
		}.
	declared_version(_, _, _, _) -->
		bad('unsupported RDF version').

	end_of_line -->
		hspaces,
		(	skip_comment
		;	[]
		),
		(	eos
		;	[Code],
			{Code == 0'\n ; Code == 0'\r}
		),
		!.
	end_of_line -->
		bad('unexpected content after statement').

	% statements

	statement(Config, st(Version, BN0, Out0), st(Version, BN, Out)) -->
		subject(Config, Subject, BN0, BN1),
		hspaces,
		predicate(Config, Predicate),
		hspaces,
		object(Config, Version, Object, BN1, BN2),
		hspaces,
		graph_label(Config, Graph, BN2, BN),
		(	[0'.]
		;	bad('expected a full stop')
		),
		!,
		{	(	::quads ->
				Statement = q(Subject, Predicate, Object, Graph)
			;	Statement = t(Subject, Predicate, Object)
			),
			::emit_statement(Statement, Out0, Out)
		},
		end_of_line.

	graph_label(Config, Graph, BN0, BN) -->
		{::quads},
		peek(Code),
		{Code == 0'< ; Code == 0'_},
		!,
		graph_name(Code, Config, Graph, BN0, BN),
		hspaces.
	graph_label(_, default, BN, BN) -->
		[].

	graph_name(0'<, Config, Graph, BN, BN) -->
		::token(iri_node(Config, Graph)).
	graph_name(0'_, Config, Graph, BN0, BN) -->
		::token(bnode_node(Config, Graph, BN0, BN)).

	subject(Config, Subject, BN0, BN) -->
		peek(Code),
		!,
		subject(Code, Config, Subject, BN0, BN).
	subject(_, _, _, _) -->
		bad('expected a subject').

	subject(0'<, Config, Subject, BN, BN) -->
		!,
		::token(iri_node(Config, Subject)).
	subject(0'_, Config, Subject, BN0, BN) -->
		!,
		::token(bnode_node(Config, Subject, BN0, BN)).
	subject(_, _, _, _, _) -->
		bad('expected a subject').

	predicate(Config, Predicate) -->
		peek(0'<),
		!,
		::token(iri_node(Config, Predicate)).
	predicate(_, _) -->
		bad('expected a predicate').

	object(Config, Version, Object, BN0, BN) -->
		peek(Code),
		!,
		object(Code, Config, Version, Object, BN0, BN).
	object(_, _, _, _, _) -->
		bad('expected an object').

	object(0'<, Config, Version, Object, BN0, BN) -->
		[0'<, 0'<, 0'(],
		!,
		triple_term(Config, Version, Object, BN0, BN).
	object(0'<, Config, _, Object, BN, BN) -->
		!,
		::token(iri_node(Config, Object)).
	object(0'_, Config, _, Object, BN0, BN) -->
		!,
		::token(bnode_node(Config, Object, BN0, BN)).
	object(0'", Config, Version, Object, BN, BN) -->
		!,
		::token(literal(Config, Version, Object)).
	object(_, _, _, _, _, _) -->
		bad('expected an object').

	triple_term(Config, Version, Term, BN0, BN) -->
		{Version == auto ; Version == '1.2'},
		!,
		triple_term_(Config, Term, BN0, BN).
	triple_term(_, Version, _, _, _) -->
		{triple_term_message(Version, Message)},
		bad(Message).

	triple_term_message('1.1', 'triple terms require RDF 1.2').
	triple_term_message('1.2-basic', 'triple terms are not allowed in RDF 1.2 basic').

	triple_term_(Config, Term, BN0, BN) -->
		hspaces,
		subject(Config, Subject, BN0, BN1),
		hspaces,
		predicate(Config, Predicate),
		hspaces,
		object(Config, auto, Object, BN1, BN),
		hspaces,
		(	[0'), 0'>, 0'>]
		;	bad('expected )>>')
		),
		!,
		::make_triple_term(Subject, Predicate, Object, Term).

	iri_node(Config, Term) -->
		iriref(IRI),
		::make_iri(IRI, Config, Term).

	bnode_node(Config, Term, BN0, BN) -->
		blank_node_label(Label),
		{::labeled_bnode(Label, Config, BN0, BN, Term)}.

	literal(Config, Version, Literal) -->
		[0'"],
		string_literal_codes(0'", Codes),
		literal_suffix(Config, Version, parsed_codes(Codes), Literal).

	literal_suffix(Config, Version, Lexical, Literal) -->
		hspaces,
		peek(0'@),
		!,
		lang_dir(Tag, Direction),
		(	{Direction == none} ->
			::make_lang_literal(Lexical, Tag, Config, Literal)
		;	{Version == '1.1'} ->
			bad('directional language-tagged strings require RDF 1.2')
		;	::make_dir_lang_literal(Lexical, Tag, Direction, Config, Literal)
		).
	literal_suffix(Config, _, Lexical, Literal) -->
		hspaces,
		[0'^, 0'^],
		!,
		hspaces,
		iriref(Datatype),
		::make_iri(Datatype, Config, _),
		::make_literal(Lexical, Datatype, Config, Literal).
	literal_suffix(Config, _, Lexical, Literal) -->
		::make_literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string', Config, Literal).

:- end_category.
