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


:- category(rdf_serializer_common(_Representation_),
	implements(rdf_serializer_protocol),
	extends(rdf_options)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'Common code for RDF syntax serializers: sink handling, option processing, statement validation, version selection, ordering, and writing of terms using the N-Triples syntax (also valid in Turtle and N-Quads). Serializers import this category and define the ``syntax/1``, ``normalize_statement/2``, and ``document_codes/3`` predicates.',
		remarks is [
			'Version' - 'The effective version is the minimum version required by the statements when the ``version/1`` option is ``auto``. Serializers announce the version of the document (using the syntax version directive) only when the ``version/1`` option explicitly selects ``''1.2''``, which means that the default output of N-Triples and N-Quads serializers is in the canonical form (which must not include a version directive).',
			'Term syntax' - 'Literal lexical forms are written using the canonical N-Triples escapes. Literals with the ``xsd:string`` datatype are written without the datatype.',
			'Encoding' - 'Files use UTF-8 stream encoding when supported. On backends without Unicode support, literal text in character-list and code-list representations is explicitly encoded as UTF-8. Streams use the encoding set by the application.'
		]
	]).

	:- protected(normalize_statement/2).
	:- mode(normalize_statement(+compound, -compound), zero_or_one).
	:- info(normalize_statement/2, [
		comment is 'Converts a well-formed statement into the statement form supported by the syntax. Fails if the statement is not supported.',
		argnames is ['Statement', 'Normalized']
	]).

	:- protected(document_codes/3).
	:- mode(document_codes(+list(compound), +compound, -list(integer)), one).
	:- info(document_codes/3, [
		comment is 'Generates the list of code points of a document for a list of normalized statements using the given configuration, ``config(Order, Version, Announce, Base, Prefixes, Pretty, DirectiveStyle)``, where ``Announce`` is a boolean.',
		argnames is ['Statements', 'Config', 'Codes']
	]).

	:- protected(incremental/1).
	:- mode(incremental(+compound), zero_or_one).
	:- info(incremental/1, [
		comment is 'True iff documents are generated incrementally, in chunks of statements, for the given configuration when writing to files and streams (instead of generating the whole document as a list of code points). Serializers that support incremental generation define this predicate and the ``chunk_codes/4`` predicate.',
		argnames is ['Config']
	]).

	:- protected(chunk_codes/4).
	:- mode(chunk_codes(+atom, +list(compound), +compound, -list(integer)), one).
	:- info(chunk_codes/4, [
		comment is 'Generates the list of code points for a chunk of normalized statements of an incrementally generated document. The first argument is ``first`` for the first chunk, which includes the document header (e.g. declarations), and ``rest`` for the other chunks. The first chunk can have no statements.',
		argnames is ['Position', 'Statements', 'Config', 'Codes']
	]).

	:- protected(nt_term//1).
	:- mode_non_terminal(nt_term(+compound), one).
	:- info(nt_term//1, [
		comment is 'Generates the N-Triples representation of a term.',
		argnames is ['Term']
	]).

	:- protected(nt_literal//1).
	:- mode_non_terminal(nt_literal(+atom), one).
	:- info(nt_literal//1, [
		comment is 'Generates a quoted and escaped literal lexical form.',
		argnames is ['Lexical']
	]).

	:- protected(literal_code//1).
	:- mode_non_terminal(literal_code(+integer), one).
	:- info(literal_code//1, [
		comment is 'Generates the canonical N-Triples representation of a code point of a literal lexical form (using the escape sequences).',
		argnames is ['Code']
	]).

	:- protected(atom_text//1).
	:- mode_non_terminal(atom_text(+atom), one).
	:- info(atom_text//1, [
		comment is 'Generates the code points of an atom.',
		argnames is ['Atom']
	]).

	:- uses(list, [
		member/2
	]).

	:- uses(type, [
		check/3
	]).

	serialize(Sink, Statements) :-
		serialize(Sink, Statements, []).

	serialize(Sink, Statements, Options) :-
		rdf_text(_Representation_)::check_representation,
		check_sink(Sink),
		context(Context),
		check(list, Statements, Context),
		^^check_options(Options),
		normalize_statements(Statements, Normalized),
		^^merge_options(Options, Merged),
		^^option(order(Order), Merged),
		^^option(version(Version0), Merged),
		(	Version0 == '1.2-basic' ->
			domain_error(option, version('1.2-basic'))
		;	true
		),
		^^option(base(Base), Merged, base(none)),
		^^option(prefixes(Prefixes), Merged),
		^^option(pretty(Pretty), Merged),
		^^option(directive_style(Style), Merged),
		required_version(Normalized, Required),
		(	Version0 == '1.1',
			Required == '1.2' ->
			first_statement_requiring_12(Normalized, Statement),
			domain_error(rdf_statement, Statement)
		;	Version0 == auto ->
			Version = Required
		;	Version = Version0
		),
		(	Version0 == '1.2' ->
			Announce = true
		;	Announce = false
		),
		(	Order == sorted ->
			sort(Normalized, Ordered)
		;	Ordered = Normalized
		),
		write_document(Sink, Ordered, config(Order, Version, Announce, Base, Prefixes, Pretty, Style)).

	% files and streams are written incrementally when supported by the serializer
	write_document(Sink, Statements, Config) :-
		(	(	Sink = file(_)
			;	Sink = stream(_)
			),
			::incremental(Config) ->
			write_chunks(Sink, Statements, Config)
		;	::document_codes(Statements, Config, Codes),
			write_sink(Sink, Codes)
		).

	write_chunks(file(File), Statements, Config) :-
		context(Context),
		check(atom, File, Context),
		rdf_files::open_file(File, write, Stream),
		catch(
			write_chunks_(Statements, Config, Stream),
			Error,
			(	catch(close(Stream), _, true),
				throw(Error)
			)
		),
		close(Stream).
	write_chunks(stream(Stream), Statements, Config) :-
		(	var(Stream) ->
			instantiation_error
		;	write_chunks_(Statements, Config, Stream)
		).

	write_chunks_(Statements, Config, Stream) :-
		take_chunk(Statements, 256, Chunk, Rest),
		::chunk_codes(first, Chunk, Config, Codes),
		write_codes(Codes, Stream),
		write_remaining_chunks(Rest, Config, Stream).

	write_remaining_chunks([], _, _) :-
		!.
	write_remaining_chunks(Statements, Config, Stream) :-
		take_chunk(Statements, 256, Chunk, Rest),
		::chunk_codes(rest, Chunk, Config, Codes),
		write_codes(Codes, Stream),
		write_remaining_chunks(Rest, Config, Stream).

	take_chunk([], _, [], []) :-
		!.
	take_chunk(Statements, 0, [], Statements) :-
		!.
	take_chunk([Statement| Statements], N, [Statement| Chunk], Rest) :-
		N1 is N - 1,
		take_chunk(Statements, N1, Chunk, Rest).

	normalize_statements([], []).
	normalize_statements([Statement| Statements], [Normalized| Rest]) :-
		(	var(Statement) ->
			instantiation_error
		;	\+ ground(Statement) ->
			instantiation_error
		;	::normalize_statement(Statement, Normalized) ->
			true
		;	domain_error(rdf_statement, Statement)
		),
		normalize_statements(Statements, Rest).

	required_version(Statements, Version) :-
		(	first_statement_requiring_12(Statements, _) ->
			Version = '1.2'
		;	Version = '1.1'
		).

	first_statement_requiring_12([Statement| Statements], Required) :-
		(	rdf(_Representation_)::rdf_version(Statement, '1.2') ->
			Required = Statement
		;	first_statement_requiring_12(Statements, Required)
		).

	% sinks

	check_sink(Sink) :-
		(	var(Sink) ->
			instantiation_error
		;	\+ compound(Sink) ->
			type_error(compound, Sink)
		;	functor(Sink, Functor, 1),
			member(Functor, [file, stream, codes, chars, atom]) ->
			true
		;	domain_error(rdf_sink, Sink)
		).

	write_sink(file(File), Codes) :-
		context(Context),
		check(atom, File, Context),
		rdf_files::open_file(File, write, Stream),
		catch(
			write_codes(Codes, Stream),
			Error,
			(	catch(close(Stream), _, true),
				throw(Error)
			)
		),
		close(Stream).
	write_sink(stream(Stream), Codes) :-
		(	var(Stream) ->
			instantiation_error
		;	write_codes(Codes, Stream)
		).
	write_sink(codes(Codes), Codes).
	write_sink(chars(Chars), Codes) :-
		codes_to_chars(Codes, Chars).
	write_sink(atom(Atom), Codes) :-
		atom_codes(Atom, Codes).

	write_codes([], _).
	write_codes([Code| Codes], Stream) :-
		put_code(Stream, Code),
		write_codes(Codes, Stream).

	codes_to_chars([], []).
	codes_to_chars([Code| Codes], [Char| Chars]) :-
		char_code(Char, Code),
		codes_to_chars(Codes, Chars).

	% terms using the N-Triples syntax

	nt_term(iri(IRI)) -->
		[0'<],
		iri_codes(IRI),
		[0'>].
	nt_term(bnode(Label)) -->
		[0'_, 0':],
		atom_text(Label).
	nt_term(literal(Lexical, Datatype)) -->
		nt_literal(Lexical),
		(	{Datatype == 'http://www.w3.org/2001/XMLSchema#string'} ->
			[]
		;	[0'^, 0'^, 0'<],
			iri_codes(Datatype),
			[0'>]
		).
	nt_term(lang_literal(Lexical, Tag)) -->
		nt_literal(Lexical),
		[0'@],
		atom_text(Tag).
	nt_term(dir_lang_literal(Lexical, Tag, Direction)) -->
		nt_literal(Lexical),
		[0'@],
		atom_text(Tag),
		[0'-, 0'-],
		atom_text(Direction).
	nt_term(triple_term(Subject, Predicate, Object)) -->
		[0'<, 0'<, 0'(, 32],
		nt_term(Subject),
		[32],
		nt_term(Predicate),
		[32],
		nt_term(Object),
		[32, 0'), 0'>, 0'>].

	atom_text(Atom) -->
		{atom_codes(Atom, Codes)},
		codes_text(Codes).

	codes_text([]) -->
		[].
	codes_text([Code| Codes]) -->
		[Code],
		codes_text(Codes).

	iri_codes(IRI) -->
		{atom_codes(IRI, Codes)},
		iri_codes_(Codes).

	iri_codes_([]) -->
		[].
	iri_codes_([Code| Codes]) -->
		(	{Code =< 0x20 ; Code == 0x7F ; iri_forbidden(Code)} ->
			uchar(Code)
		;	[Code]
		),
		iri_codes_(Codes).

	iri_forbidden(0'<).
	iri_forbidden(0'>).
	iri_forbidden(0'").
	iri_forbidden(0'{).
	iri_forbidden(0'}).
	iri_forbidden(0'|).
	iri_forbidden(0'^).
	iri_forbidden(0'`).
	iri_forbidden(0'\\).

	nt_literal(Lexical) -->
		[0'"],
		{rdf_text(_Representation_)::to_native_codes(Lexical, Codes)},
		literal_codes(Codes),
		[0'"].

	literal_codes([]) -->
		[].
	literal_codes([Code| Codes]) -->
		literal_code(Code),
		literal_codes(Codes).

	literal_code(0'\b) --> !, [0'\\, 0'b].
	literal_code(0'\t) --> !, [0'\\, 0't].
	literal_code(0'\n) --> !, [0'\\, 0'n].
	literal_code(0'\f) --> !, [0'\\, 0'f].
	literal_code(0'\r) --> !, [0'\\, 0'r].
	literal_code(0'") --> !, [0'\\, 0'"].
	literal_code(0'\\) --> !, [0'\\, 0'\\].
	literal_code(Code) -->
		{current_logtalk_flag(unicode, bmp), Code > 0xFFFF},
		!,
		uchar_long(Code).
	literal_code(Code) -->
		{Code < 0x20 ; Code == 0x7F ; Code == 0xFFFE ; Code == 0xFFFF},
		!,
		uchar(Code).
	literal_code(Code) -->
		[Code].

	% numeric escape sequence with four uppercase hexadecimal digits
	uchar(Code) -->
		[0'\\, 0'u],
		hex_digit(Code, 12),
		hex_digit(Code, 8),
		hex_digit(Code, 4),
		hex_digit(Code, 0).

	uchar_long(Code) -->
		[0'\\, 0'U],
		hex_digit(Code, 28),
		hex_digit(Code, 24),
		hex_digit(Code, 20),
		hex_digit(Code, 16),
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

:- end_category.


:- category(rdf_serializer_common,
	extends(rdf_serializer_common(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF syntax support using atom lexical forms.'
	]).

:- end_category.
