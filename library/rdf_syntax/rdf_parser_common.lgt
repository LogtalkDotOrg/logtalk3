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


:- category(rdf_parser_common(_Representation_),
	implements(rdf_parser_protocol),
	extends(rdf_options)).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'Common code for RDF syntax parsers: source handling, option processing, term construction, blank node scoping, handler events, and conversion of syntax errors. Parsers import this category and define the ``syntax/1`` and ``parse_document/4`` predicates.',
		remarks is [
			'Parsing predicate' - 'The ``parse_document(Codes, Config, Out0, Out)`` predicate defined by the parsers receives the document codes (without a leading byte order mark), the parser configuration (``config(Version, Base, BNodePrefix, BNodeLabels, ValidateIRIs, ValidateDatatypes)``), and the output state, which must be updated using the ``emit_*`` predicates. On backends without Unicode support, document codes are UTF-8 octets. Syntax errors are reported by throwing ``rdf_syntax_error(Message, Rest)`` exceptions where ``Rest`` is the remaining document codes.',
			'Positions' - 'Line and column numbers (starting at 1) are computed only when an error is found, by counting the code points consumed. A carriage return followed by a line feed counts as a single line break.',
			'Encoding' - 'Files use UTF-8 stream encoding when supported. On backends without Unicode support, UTF-8 literal text is converted explicitly for character-list and code-list representations. Streams use the encoding set by the application.'
		]
	]).

	:- protected(parse_document/4).
	:- mode(parse_document(+list(integer), +compound, +compound, -compound), one).
	:- info(parse_document/4, [
		comment is 'Parses a document, given as a list of code points, sending the statements and events to the output state.',
		argnames is ['Codes', 'Config', 'Out0', 'Out']
	]).

	:- protected(parse_document/5).
	:- mode(parse_document(+list(integer), +compound, +list(compound), +compound, -compound), one).
	:- info(parse_document/5, [
		comment is 'Parses a document, given as a list of code points, sending the statements and events to the output state. The additional argument is the list of merged options (user options plus the defaults), allowing parsers that support options besides the ones in the parser configuration to access them. By default, calls the ``parse_document/4`` predicate.',
		argnames is ['Codes', 'Config', 'Options', 'Out0', 'Out']
	]).

	:- protected(line_oriented/0).
	:- mode(line_oriented, zero_or_one).
	:- info(line_oriented/0, [
		comment is 'True iff the syntax is line-oriented: statements never span lines, which allows parsing documents read from files and streams one line at a time (in bounded memory) using the ``lines_start/3``, ``lines_chunk/4``, and ``lines_end/2`` predicates instead of the ``parse_document/4`` predicate.'
	]).

	:- protected(lines_start/3).
	:- mode(lines_start(+compound, +compound, -compound), one).
	:- info(lines_start/3, [
		comment is 'Creates the initial parser state for parsing a line-oriented document one line at a time using the given parser configuration and output state.',
		argnames is ['Config', 'Out0', 'State']
	]).

	:- protected(lines_chunk/4).
	:- mode(lines_chunk(+list(integer), +compound, +compound, -compound), one).
	:- info(lines_chunk/4, [
		comment is 'Parses a line of a line-oriented document (a list of code points including the line terminator, if any) updating the parser state. Throws an internal syntax error when the line is not valid.',
		argnames is ['Codes', 'Config', 'State0', 'State']
	]).

	:- protected(lines_end/2).
	:- mode(lines_end(+compound, -compound), one).
	:- info(lines_end/2, [
		comment is 'Returns the output state from the parser state at the end of a line-oriented document.',
		argnames is ['State', 'Out']
	]).

	:- protected(emit_statement/3).
	:- mode(emit_statement(+compound, +compound, -compound), one).
	:- info(emit_statement/3, [
		comment is 'Collects a statement or sends it to the handler object (depending on the output state).',
		argnames is ['Statement', 'Out0', 'Out']
	]).

	:- protected(emit_version/3).
	:- mode(emit_version(+atom, +compound, -compound), one).
	:- info(emit_version/3, [
		comment is 'Sends a declared version event to the handler object, if any.',
		argnames is ['Version', 'Out0', 'Out']
	]).

	:- protected(emit_base/3).
	:- mode(emit_base(+atom, +compound, -compound), one).
	:- info(emit_base/3, [
		comment is 'Sends a base IRI declaration event to the handler object, if any.',
		argnames is ['IRI', 'Out0', 'Out']
	]).

	:- protected(emit_prefix/4).
	:- mode(emit_prefix(+atom, +atom, +compound, -compound), one).
	:- info(emit_prefix/4, [
		comment is 'Sends a prefix declaration event to the handler object, if any.',
		argnames is ['Prefix', 'Namespace', 'Out0', 'Out']
	]).

	:- protected(make_iri/5).
	:- mode(make_iri(+atom, +compound, -compound, +list(integer), -list(integer)), one).
	:- info(make_iri/5, [
		comment is 'Constructs an IRI term (validating it unless disabled by the parser configuration). Threads the remaining code points, used for reporting errors, as a non-terminal. Throws an internal syntax error when the IRI is invalid.',
		argnames is ['IRI', 'Config', 'Term', 'Rest0', 'Rest']
	]).

	:- protected(native_iri_valid/1).
	:- mode(native_iri_valid(+atom), zero_or_one).
	:- info(native_iri_valid/1, [
		comment is 'Checks an IRI atom using the native document text encoding.',
		argnames is ['IRI']
	]).

	:- protected(native_iri_resolve/3).
	:- mode(native_iri_resolve(+atom, +atom, -atom), zero_or_one).
	:- info(native_iri_resolve/3, [
		comment is 'Resolves an IRI reference using the native document text encoding.',
		argnames is ['Base', 'Reference', 'IRI']
	]).

	:- protected(make_literal/6).
	:- mode(make_literal(+atom, +atom, +compound, -compound, +list(integer), -list(integer)), one).
	:- info(make_literal/6, [
		comment is 'Constructs a typed literal term (checking it is well-typed if enabled by the parser configuration). Threads the remaining code points, used for reporting errors, as a non-terminal. Throws an internal syntax error when the literal is invalid.',
		argnames is ['Lexical', 'Datatype', 'Config', 'Term', 'Rest0', 'Rest']
	]).

	:- protected(make_lang_literal/6).
	:- mode(make_lang_literal(+atom, +atom, +compound, -compound, +list(integer), -list(integer)), one).
	:- info(make_lang_literal/6, [
		comment is 'Constructs a language-tagged literal term. Threads the remaining code points, used for reporting errors, as a non-terminal. Throws an internal syntax error when the language tag is invalid.',
		argnames is ['Lexical', 'Tag', 'Config', 'Term', 'Rest0', 'Rest']
	]).

	:- protected(make_dir_lang_literal/7).
	:- mode(make_dir_lang_literal(+atom, +atom, +atom, +compound, -compound, +list(integer), -list(integer)), one).
	:- info(make_dir_lang_literal/7, [
		comment is 'Constructs a directional language-tagged literal term. Threads the remaining code points, used for reporting errors, as a non-terminal. Throws an internal syntax error when the language tag or the direction is invalid.',
		argnames is ['Lexical', 'Tag', 'Direction', 'Config', 'Term', 'Rest0', 'Rest']
	]).

	:- protected(make_triple_term/6).
	:- mode(make_triple_term(+compound, +compound, +compound, -compound, +list(integer), -list(integer)), one).
	:- info(make_triple_term/6, [
		comment is 'Constructs a triple term. Threads the remaining code points, used for reporting errors, as a non-terminal. Throws an internal syntax error when the triple is not well-formed.',
		argnames is ['Subject', 'Predicate', 'Object', 'Term', 'Rest0', 'Rest']
	]).

	:- protected(labeled_bnode/5).
	:- mode(labeled_bnode(+atom, +compound, +compound, -compound, -compound), one).
	:- info(labeled_bnode/5, [
		comment is 'Maps a blank node label in the document to a blank node term, updating the blank node scope state.',
		argnames is ['Label', 'Config', 'State0', 'State', 'Term']
	]).

	:- protected(fresh_bnode/4).
	:- mode(fresh_bnode(+compound, +compound, -compound, -compound), one).
	:- info(fresh_bnode/4, [
		comment is 'Generates a fresh blank node term, updating the blank node scope state.',
		argnames is ['Config', 'State0', 'State', 'Term']
	]).

	:- protected(token//1).
	:- meta_non_terminal(token(0)).
	:- mode_non_terminal(token(+callable), one).
	:- info(token//1, [
		comment is 'Parses a token. A syntax error thrown while parsing the token is reported at the start of the token.',
		argnames is ['NonTerminal']
	]).

	:- protected(new_bnode_state/1).
	:- mode(new_bnode_state(-compound), one).
	:- info(new_bnode_state/1, [
		comment is 'Creates a new blank node scope state.',
		argnames is ['State']
	]).

	:- uses(avltree, [
		insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3, new/1 as dictionary_new/1
	]).

	:- uses(list, [
		length/2, member/2, reverse/2
	]).

	:- uses(reader, [
		line_to_codes/3, stream_to_codes/2
	]).

	:- uses(type, [
		check/3
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	parse(Source, Statements) :-
		parse(Source, Statements, []).

	parse(Source, Statements, Options) :-
		rdf_text(_Representation_)::check_representation,
		check_source(Source),
		^^check_options(Options),
		run(Source, none, out(none, Reversed), Options),
		reverse(Reversed, Statements).

	parse_to(Source, Handler, Options) :-
		rdf_text(_Representation_)::check_representation,
		check_source(Source),
		(	var(Handler) ->
			instantiation_error
		;	\+ callable(Handler) ->
			type_error(object_identifier, Handler)
		;	true
		),
		^^check_options(Options),
		(	current_object(Handler) ->
			true
		;	existence_error(object, Handler)
		),
		run(Source, Handler, _, Options).

	parse_document(Codes, Config, _, Out0, Out) :-
		::parse_document(Codes, Config, Out0, Out).

	run(Source, Handler, Out, Options) :-
		^^merge_options(Options, Merged),
		^^option(version(Version), Merged),
		^^option(base(Base), Merged, base(none)),
		^^option(bnode_prefix(Prefix), Merged),
		^^option(bnode_labels(Labels), Merged),
		^^option(validate_iris(ValidateIRIs), Merged),
		^^option(validate_datatypes(ValidateDatatypes), Merged),
		Config = config(Version, Base, Prefix, Labels, ValidateIRIs, ValidateDatatypes),
		(	::line_oriented,
			line_source(Source, Stream, Opened) ->
			run_lines(Stream, Opened, Config, Handler, Out)
		;	run_document(Source, Config, Merged, Handler, Out)
		).

	run_document(Source, Config, Merged, Handler, Out) :-
		source_codes(Source, Codes0),
		strip_byte_order_mark(Codes0, Codes),
		check_utf8(Codes, 1),
		(	Handler == none ->
			true
		;	Handler::begin
		),
		catch(
			::parse_document(Codes, Config, Merged, out(Handler, []), Out),
			Ball,
			(	syntax_ball(Ball, Message, Rest) ->
				error_position(Codes, Rest, Line, Column),
				syntax_error(rdf(Line, Column, Message))
			;	throw(Ball)
			)
		),
		(	Handler == none ->
			true
		;	Handler::end
		).

	% line-oriented syntaxes are parsed one line at a time when reading from files and streams
	line_source(file(File), Stream, true) :-
		context(Context),
		check(atom, File, Context),
		open_line_file(File, Stream).
	line_source(stream(Stream), Stream, false) :-
		(	var(Stream) ->
			instantiation_error
		;	true
		).

	run_lines(Stream, Opened, Config, Handler, Out) :-
		catch(
			(	(	Handler == none ->
					true
				;	Handler::begin
				),
				::lines_start(Config, out(Handler, []), State0),
				read_lines(Stream, Opened, 1, true, Config, State0, State),
				::lines_end(State, Out),
				(	Handler == none ->
					true
				;	Handler::end
				)
			),
			Ball,
			(	close_source(Opened, Stream),
				throw(Ball)
			)
		),
		close_source(Opened, Stream).

	close_source(true, Stream) :-
		catch(close(Stream), _, true).
	close_source(false, _).

	read_lines(Stream, Opened, Line, First, Config, State0, State) :-
		read_source_line(Stream, Opened, Codes0),
		(	Codes0 == [] ->
			State = State0
		;	(	First == true ->
				strip_byte_order_mark(Codes0, Codes)
			;	Codes = Codes0
			),
			check_utf8(Codes, Line),
			catch(
				::lines_chunk(Codes, Config, State0, State1),
				Ball,
				(	syntax_ball(Ball, Message, Rest) ->
					error_position(Codes, Rest, _, Column),
					syntax_error(rdf(Line, Column, Message))
				;	throw(Ball)
				)
			),
			Line1 is Line + 1,
			read_lines(Stream, Opened, Line1, false, Config, State1, State)
		).

	check_utf8(Codes, Line) :-
		(	_Representation_ \== atom,
			current_logtalk_flag(unicode, unsupported),
			\+ utf_8_character_set::bytes_to_codes(Codes, _) ->
			utf8_prefix(Codes, Prefix),
			length(Prefix, Length),
			position(Length, Prefix, Line, 1, ErrorLine, Column),
			syntax_error(rdf(ErrorLine, Column, 'invalid UTF-8'))
		;	true
		).

	utf8_prefix(Bytes, [Code| Codes]) :-
		utf8_scalar(Bytes, Rest, Code),
		!,
		utf8_prefix(Rest, Codes).
	utf8_prefix(_, []).

	utf8_scalar([Byte| Bytes], Bytes, Byte) :-
		Byte =< 0x7F,
		!.
	utf8_scalar([First, Second| Bytes], Bytes, Code) :-
		utf_8_character_set::bytes_to_codes([First, Second], [Code]).
	utf8_scalar([First, Second, Third| Bytes], Bytes, Code) :-
		utf_8_character_set::bytes_to_codes([First, Second, Third], [Code]).
	utf8_scalar([First, Second, Third, Fourth| Bytes], Bytes, Code) :-
		utf_8_character_set::bytes_to_codes([First, Second, Third, Fourth], [Code]).

	strip_byte_order_mark([0xFEFF| Codes], Codes) :-
		!.
	:- if(current_logtalk_flag(unicode, unsupported)).
		strip_byte_order_mark([0xEF, 0xBB, 0xBF| Codes], Codes) :-
			!.
	:- endif.
	strip_byte_order_mark(Codes, Codes).

	:- if(current_logtalk_flag(prolog_dialect, gnu)).

		open_line_file(File, Stream) :-
			open(File, read, Stream, [type(binary)]).

		read_source_line(Stream, true, Codes) :-
			!,
			once(reader::line_to_bytes(Stream, Codes, [])).
		read_source_line(Stream, false, Codes) :-
			(	stream_property(Stream, type(binary)) ->
				once(reader::line_to_bytes(Stream, Codes, []))
			;	line_to_codes(Stream, Codes, [])
			).

	:- else.

		open_line_file(File, Stream) :-
			rdf_files::open_file(File, read, Stream).

		read_source_line(Stream, _, Codes) :-
			line_to_codes(Stream, Codes, []).

	:- endif.

	% an error thrown while parsing a token is not changed by enclosing tokens
	syntax_ball(rdf_syntax_error(Message, Rest), Message, Rest).
	syntax_ball(rdf_token_error(Message, Rest), Message, Rest).

	% source handling

	check_source(Source) :-
		(	var(Source) ->
			instantiation_error
		;	\+ compound(Source) ->
			type_error(compound, Source)
		;	functor(Source, Functor, 1),
			member(Functor, [file, stream, codes, chars, atom]) ->
			true
		;	domain_error(rdf_source, Source)
		).

	source_codes(file(File), Codes) :-
		context(Context),
		check(atom, File, Context),
		rdf_files::file_to_codes(File, Codes).
	source_codes(stream(Stream), Codes) :-
		(	var(Stream) ->
			instantiation_error
		;	true
		),
		read_source_stream(Stream, Codes).
	source_codes(codes(Codes), Codes) :-
		context(Context),
		check(list(character_code), Codes, Context).
	source_codes(chars(Chars), Codes) :-
		context(Context),
		check(list(character), Chars, Context),
		chars_to_codes(Chars, Codes).
	source_codes(atom(Atom), Codes) :-
		context(Context),
		check(atom, Atom, Context),
		atom_codes(Atom, Codes).

	:- if(current_logtalk_flag(prolog_dialect, gnu)).

		read_source_stream(Stream, Codes) :-
			(	stream_property(Stream, type(binary)) ->
				reader::stream_to_bytes(Stream, Codes)
			;	stream_to_codes(Stream, Codes)
			).

	:- else.

		read_source_stream(Stream, Codes) :-
			stream_to_codes(Stream, Codes).

	:- endif.

	chars_to_codes([], []).
	chars_to_codes([Char| Chars], [Code| Codes]) :-
		char_code(Char, Code),
		chars_to_codes(Chars, Codes).

	% line and column of the position where the remaining code points start
	error_position(Codes, Rest, Line, Column) :-
		length(Codes, Length),
		length(Rest, RestLength),
		Count is Length - RestLength,
		position(Count, Codes, 1, 1, Line, Column).

	position(0, _, Line, Column, Line, Column) :-
		!.
	position(_, [], Line, Column, Line, Column) :-
		!.
	position(Count, [Code| Codes], Line0, Column0, Line, Column) :-
		Count1 is Count - 1,
		(	Code == 0'\n ->
			Line1 is Line0 + 1,
			Column1 = 1
		;	Code == 0'\r ->
			(	Codes = [0'\n| _] ->
				Line1 = Line0,
				Column1 is Column0 + 1
			;	Line1 is Line0 + 1,
				Column1 = 1
			)
		;	current_logtalk_flag(unicode, unsupported),
			Code >= 0x80, Code =< 0xBF ->
			Line1 = Line0,
			Column1 = Column0
		;	Line1 = Line0,
			Column1 is Column0 + 1
		),
		position(Count1, Codes, Line1, Column1, Line, Column).

	% handler events and statements

	token(NonTerminal, Start, Rest) :-
		catch(
			phrase(NonTerminal, Start, Rest),
			rdf_syntax_error(Message, _),
			throw(rdf_token_error(Message, Start))
		).

	% handler events and statements

	emit_statement(Statement, out(Handler, Statements0), out(Handler, Statements)) :-
		(	Handler == none ->
			Statements = [Statement| Statements0]
		;	Handler::statement(Statement),
			Statements = Statements0
		).

	emit_version(Version, Out, Out) :-
		Out = out(Handler, _),
		(	Handler == none ->
			true
		;	Handler::version(Version)
		).

	emit_base(IRI, Out, Out) :-
		Out = out(Handler, _),
		(	Handler == none ->
			true
		;	Handler::base(IRI)
		).

	emit_prefix(Prefix, Namespace, Out, Out) :-
		Out = out(Handler, _),
		(	Handler == none ->
			true
		;	Handler::prefix(Prefix, Namespace)
		).

	% term construction; the remaining code points are used for reporting errors

	make_iri(IRI, config(_, _, _, _, ValidateIRIs, _), Term, Rest, Rest) :-
		(	ValidateIRIs == false ->
			Term = iri(IRI)
		;	::native_iri_valid(IRI) ->
			Term = iri(IRI)
		;	throw(rdf_syntax_error('invalid IRI', Rest))
		).

	native_iri_valid(IRI) :-
		atom_codes(IRI, NativeCodes),
		rdf_text(codes)::from_native_codes(NativeCodes, Codes),
		iri(codes)::valid(Codes).

	native_iri_resolve(Base, Reference, IRI) :-
		atom_codes(Base, NativeBaseCodes),
		atom_codes(Reference, NativeReferenceCodes),
		rdf_text(codes)::from_native_codes(NativeBaseCodes, BaseCodes),
		rdf_text(codes)::from_native_codes(NativeReferenceCodes, ReferenceCodes),
		iri(codes)::resolve(BaseCodes, ReferenceCodes, IRICodes),
		rdf_text(codes)::to_native_codes(IRICodes, NativeIRICodes),
		atom_codes(IRI, NativeIRICodes).

	make_literal(Lexical, Datatype, Config, Term, Rest, Rest) :-
		Config = config(_, _, _, _, _, ValidateDatatypes),
		make_term((input_lexical(Lexical, Text), rdf(_Representation_)::new_literal(Text, Datatype, Term)), Rest),
		(	ValidateDatatypes == true,
			\+ rdf(_Representation_)::well_typed_literal(Term) ->
			throw(rdf_syntax_error('ill-typed literal', Rest))
		;	true
		).

	make_lang_literal(Lexical, Tag, _, Term, Rest, Rest) :-
		make_term((input_lexical(Lexical, Text), rdf(_Representation_)::new_lang_literal(Text, Tag, Term)), Rest).

	make_dir_lang_literal(Lexical, Tag, Direction, _, Term, Rest, Rest) :-
		make_term((input_lexical(Lexical, Text), rdf(_Representation_)::new_dir_lang_literal(Text, Tag, Direction, Term)), Rest).

	input_lexical(parsed_codes(Codes), Text) :-
		!,
		rdf_text(_Representation_)::from_native_codes(Codes, Text).
	input_lexical(parsed_unicode(Codes), Text) :-
		!,
		(	_Representation_ == atom,
			current_logtalk_flag(unicode, unsupported) ->
			utf_8_character_set::codes_to_bytes(Codes, Bytes),
			atom_codes(Text, Bytes)
		;	rdf_text(_Representation_)::from_codes(Codes, Text)
		).
	input_lexical(Lexical, Text) :-
		atom_codes(Lexical, Codes),
		rdf_text(_Representation_)::from_native_codes(Codes, Text).

	make_triple_term(Subject, Predicate, Object, Term, Rest, Rest) :-
		make_term(rdf(_Representation_)::new_triple_term(Subject, Predicate, Object, Term), Rest).

	:- meta_predicate(make_term(0, *)).

	make_term(Goal, Rest) :-
		catch(
			(	Goal ->
				true
			;	throw(rdf_syntax_error('invalid term', Rest))
			),
			error(Error, _),
			(	error_message(Error, Message),
				throw(rdf_syntax_error(Message, Rest))
			)
		).

	error_message(domain_error(Type, _), Message) :-
		!,
		(	type_message(Type, Message) ->
			true
		;	Message = 'invalid term'
		).
	error_message(_, 'invalid term').

	type_message(iri, 'invalid IRI').
	type_message(language_tag, 'invalid language tag').
	type_message(base_direction, 'invalid initial text direction').
	type_message(bnode_label, 'invalid blank node label').
	type_message(literal_datatype, 'invalid literal datatype').
	type_message(rdf_triple, 'invalid triple term').

	% blank node scoping; the blank node scope state (bn/2) can be a parser state s(Version, Base, Prefixes, BNodes, Out)
	% argument, as used by the Turtle parser

	new_bnode_state(bn(Dictionary, 0)) :-
		dictionary_new(Dictionary).

	labeled_bnode(Label, Config, s(Version, Base, Prefixes, BN0, Out), s(Version, Base, Prefixes, BN, Out), Term) :-
		!,
		labeled_bnode(Label, Config, BN0, BN, Term).
	labeled_bnode(Label, config(_, _, Prefix, Labels, _, _), bn(Dictionary0, Counter0), bn(Dictionary, Counter), Term) :-
		(	Labels == keep ->
			(	dictionary_lookup(Label, Status, Dictionary0) ->
				(	Status == generated ->
					throw(rdf_syntax_error('blank node label clashes with a generated blank node label', []))
				;	Dictionary = Dictionary0
				)
			;	dictionary_insert(Dictionary0, Label, kept, Dictionary)
			),
			Term = bnode(Label),
			Counter = Counter0
		;	dictionary_lookup(Label, Term, Dictionary0) ->
			Dictionary = Dictionary0,
			Counter = Counter0
		;	Counter is Counter0 + 1,
			atomic_list_concat([Prefix, Counter], Fresh),
			Term = bnode(Fresh),
			dictionary_insert(Dictionary0, Label, Term, Dictionary)
		).

	fresh_bnode(Config, s(Version, Base, Prefixes, BN0, Out), s(Version, Base, Prefixes, BN, Out), Term) :-
		!,
		fresh_bnode(Config, BN0, BN, Term).
	fresh_bnode(config(_, _, Prefix, Labels, _, _), bn(Dictionary0, Counter0), bn(Dictionary, Counter), bnode(Label)) :-
		fresh_label(Prefix, Labels, Counter0, Dictionary0, Counter, Dictionary, Label).

	% when keeping the labels of the document, labels already used by the document are skipped
	fresh_label(Prefix, Labels, Counter0, Dictionary0, Counter, Dictionary, Label) :-
		Counter1 is Counter0 + 1,
		atomic_list_concat([Prefix, Counter1], Candidate),
		(	Labels \== keep ->
			Counter = Counter1,
			Dictionary = Dictionary0,
			Label = Candidate
		;	dictionary_lookup(Candidate, _, Dictionary0) ->
			fresh_label(Prefix, Labels, Counter1, Dictionary0, Counter, Dictionary, Label)
		;	Counter = Counter1,
			dictionary_insert(Dictionary0, Candidate, generated, Dictionary),
			Label = Candidate
		).

:- end_category.


:- category(rdf_parser_common,
	extends(rdf_parser_common(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF syntax support using atom lexical forms.'
	]).

:- end_category.
