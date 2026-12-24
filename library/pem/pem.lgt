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


:- object(pem).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Parser and generator for PEM textual encodings (RFC 7468). Labels are atoms and payloads are opaque byte lists.',
		see_also is [base64]
	]).

	:- public(parse/3).
	:- mode(parse(@compound, -atom, -list(byte)), one_or_error).
	:- info(parse/3, [
		comment is 'Parses exactly one PEM block from an ``atom(Atom)``, ``chars(Chars)``, ``codes(Codes)``, ``file(Path)``, or ``stream(Stream)`` source.',
		argnames is ['Source', 'Label', 'Bytes'],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Source`` is ``atom(Atom)`` and ``Atom`` is a variable' - instantiation_error,
			'``Source`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Source`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Source`` is ``chars(Chars)`` and ``Chars`` is a partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Source`` is ``codes(Codes)`` and ``Codes`` is a partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Source`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Source`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support input' - type_error(stream_or_alias(input), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Source`` is a compound term with an unsupported functor or arity' - domain_error(pem_source, 'Source'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'The text does not contain exactly one well-formed PEM block' - representation_error(pem),
			'The payload is not canonical Base64 after whitespace removal' - representation_error(base64)
		]
	]).

	:- public(parse_all/2).
	:- mode(parse_all(@compound, -list(compound)), one_or_error).
	:- info(parse_all/2, [
		comment is 'Reads one or more PEM blocks from the same sources as ``parse/3``, returning a list of ``pem(Label, Bytes)`` terms in input order.',
		argnames is ['Source', 'Blocks'],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Source`` is ``atom(Atom)`` and ``Atom`` is a variable' - instantiation_error,
			'``Source`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Source`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Source`` is ``chars(Chars)`` and ``Chars`` is a partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Source`` is ``codes(Codes)`` and ``Codes`` is a partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Source`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Source`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support input' - type_error(stream_or_alias(input), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Source`` is a compound term with an unsupported functor or arity' - domain_error(pem_source, 'Source'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'The text is empty or contains malformed PEM blocks' - representation_error(pem),
			'A payload is not canonical Base64 after whitespace removal' - representation_error(base64)
		]
	]).

	:- public(generate/3).
	:- mode(generate(+compound, @atom, @list(byte)), zero_or_one_or_error).
	:- info(generate/3, [
		comment is 'Encodes one PEM block with 64-character Base64 lines and a final newline to an ``atom(Atom)``, ``chars(Chars)``, ``codes(Codes)``, ``file(Path)``, or ``stream(Stream)`` sink. Fails if the generated PEM differs from the text supplied in the sink.',
		argnames is ['Sink', 'Label', 'Bytes'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Sink`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Sink`` is ``chars(Chars)`` and ``Chars`` is a non-variable partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Sink`` is ``codes(Codes)`` and ``Codes`` is a non-variable partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Label`` is a variable' - instantiation_error,
			'``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Sink`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Sink`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support output' - type_error(stream_or_alias(output), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Label`` is neither a variable nor an atom' - type_error(atom, 'Label'),
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Sink`` is a compound term with an unsupported functor or arity' - domain_error(pem_sink, 'Sink'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'``Label`` is an atom but not a valid PEM label' - domain_error(pem_label, 'Label'),
			'An integer ``Byte`` in ``Bytes`` is outside the byte range' - domain_error(byte, 'Byte'),
			'``Bytes`` is empty' - domain_error(pem_payload, []),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'A directory in ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream')
		]
	]).

	:- public(generate_all/2).
	:- mode(generate_all(+compound, @list(compound)), zero_or_one_or_error).
	:- info(generate_all/2, [
		comment is 'Writes a non-empty list of ``pem(Label, Bytes)`` terms in order to any sink supported by ``generate/3``. Validates all blocks before writing. Fails if the generated PEM differs from the text supplied in the sink.',
		argnames is ['Sink', 'Blocks'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Sink`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Sink`` is ``chars(Chars)`` and ``Chars`` is a non-variable partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Sink`` is ``codes(Codes)`` and ``Codes`` is a non-variable partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Blocks`` is a partial list or a list with an element ``Block`` which is a variable' - instantiation_error,
			'In a ``pem(Label, Bytes)`` element of ``Blocks``, ``Label`` is a variable' - instantiation_error,
			'In a ``pem(Label, Bytes)`` element of ``Blocks``, ``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Sink`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Sink`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support output' - type_error(stream_or_alias(output), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Blocks`` is neither a partial list nor a list' - type_error(list(compound), 'Blocks'),
			'An element ``Block`` of the ``Blocks`` list is neither a variable nor a compound term' - type_error(compound, 'Block'),
			'``Label`` is neither a variable nor an atom' - type_error(atom, 'Label'),
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Sink`` is a compound term with an unsupported functor or arity' - domain_error(pem_sink, 'Sink'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'``Blocks`` is empty or contains a compound term other than ``pem(Label, Bytes)``' - domain_error(pem_blocks, 'Blocks'),
			'``Label`` is an atom but not a valid PEM label' - domain_error(pem_label, 'Label'),
			'An integer ``Byte`` in ``Bytes`` is outside the byte range' - domain_error(byte, 'Byte'),
			'``Bytes`` is empty' - domain_error(pem_payload, []),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'A directory in ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream')
		]
	]).

	:- uses(list, [
		append/3
	]).

	:- uses(type, [
		check/3
	]).

	:- multifile(type::type/1).
	type::type(pem_sink).

	:- multifile(type::check/2).
	type::check(pem_sink, Sink) :-
		type::check(compound, Sink),
		(	Sink = atom(Atom) ->
			type::check(var_or(atom), Atom)
		;	Sink = chars(Chars) ->
			type::check(var_or(chars), Chars)
		;	Sink = codes(Codes) ->
			type::check(var_or(codes), Codes)
		;	Sink = file(Path) ->
			type::check(atom, Path)
		;	Sink = stream(Stream) ->
			type::check(nonvar, Stream),
			type::check(stream_or_alias(output), Stream),
			type::check(stream_or_alias(type(text)), Stream)
		;	throw(domain_error(pem_sink, Sink))
		).

	parse(Source, Label, Bytes) :-
		context(Context),
		check(compound, Source, Context),
		parse_blocks(Source, Blocks, Context),
		(	Blocks = [pem(ParsedLabel, ParsedBytes)] ->
			Label = ParsedLabel,
			Bytes = ParsedBytes
		;	representation_error(pem)
		).

	parse_all(Source, Blocks) :-
		context(Context),
		check(compound, Source, Context),
		parse_blocks(Source, Blocks, Context).

	generate(Sink, Label, Bytes) :-
		context(Context),
		check(pem_sink, Sink, Context),
		encode_block(Label, Bytes, Codes, [], Context),
		write_sink(Sink, Codes).

	generate_all(Sink, Blocks) :-
		context(Context),
		check(pem_sink, Sink, Context),
		check(list(compound), Blocks, Context),
		(	Blocks = [_| _],
			encode_blocks(Blocks, Codes, Context) ->
			write_sink(Sink, Codes)
		;	domain_error(pem_blocks, Blocks)
		).

	parse_blocks(Source, Blocks, Context) :-
		(	source_codes(Source, Codes, Context) ->
			skip_space(Codes, Start),
			(	catch(
					read_blocks(Start, Parsed),
					error(representation_error(base64), _),
					throw(error(representation_error(base64), Context))
				) ->
				Blocks = Parsed
			;	throw(error(representation_error(pem), Context))
			)
		;	throw(error(domain_error(pem_source, Source), Context))
		).

	% parse complete lines so boundaries cannot occur inside a payload
	read_blocks(Codes, [pem(Label, Bytes)| Blocks]) :-
		line(Codes, Header, Body),
		boundary('-----BEGIN ', Header, LabelCodes),
		valid_label(LabelCodes),
		read_body(Body, LabelCodes, Base64, Rest),
		Base64 = [_| _],
		decode(Base64, Bytes),
		atom_codes(Label, LabelCodes),
		skip_space(Rest, Next),
		(	Next == [] ->
			Blocks = []
		;	read_blocks(Next, Blocks)
		).

	boundary(Prefix, Line, Label) :-
		atom_codes(Prefix, Start),
		append(Start, Rest, Line),
		append(Label, [45,45,45,45,45| Tail], Rest),
		!,
		skip_space(Tail, []).

	line([], [], []).
	line([13,10| Rest], [], Rest) :-
		!.
	line([13| Rest], [], Rest) :-
		!.
	line([10| Rest], [], Rest) :-
		!.
	line([Code| Codes], [Code| Line], Rest) :-
		line(Codes, Line, Rest).

	read_body([45| Codes], Label, [], Rest) :-
		!,
		line([45| Codes], Footer, Rest),
		boundary('-----END ', Footer, Label).
	read_body([Code| Codes], Label, Base64, Rest) :-
		line([Code| Codes], Line, Next),
		strip_space(Line, Base64, Tail),
		read_body(Next, Label, Tail, Rest).

	skip_space([Code| Codes], Rest) :-
		space(Code),
		!,
		skip_space(Codes, Rest).
	skip_space(Rest, Rest).

	strip_space([], Tail, Tail).
	strip_space([Code| Codes], Text, Tail) :-
		(	space(Code) ->
			strip_space(Codes, Text, Tail)
		;	Text = [Code| Rest],
			strip_space(Codes, Rest, Tail)
		).

	space(32).
	space(Code) :-
		9 =< Code, Code =< 13.

	% re-encoding checks padding placement and unused bits, including
	% padding in a non-final quartet; keep payloads out of syntax errors
	decode(Codes, Bytes) :-
		(	catch(base64::parse(codes(Codes), Bytes), error(domain_error(base64_source, _), _), fail),
			base64::generate(codes(Canonical), Bytes),
			Canonical == Codes ->
			true
		;	representation_error(base64)
		).

	% non-empty, uppercase printable ASCII labels with a single space
	% or hyphen between runs of label characters
	valid_label([Code| Codes]) :-
		label_character(Code),
		label_rest(Codes).

	label_rest([]).
	label_rest([32| Codes]) :-
		!,
		valid_label(Codes).
	label_rest([45| Codes]) :-
		!,
		valid_label(Codes).
	label_rest([Code| Codes]) :-
		label_character(Code),
		label_rest(Codes).

	label_character(Code) :-
		Code >= 33, Code =< 126, Code =\= 45,
		\+ (Code >= 0'a, Code =< 0'z).

	% build the complete text before opening a file or writing a stream
	encode_blocks([], [], _).
	encode_blocks([pem(Label, Bytes)| Blocks], Codes, Context) :-
		encode_block(Label, Bytes, Codes, Next, Context),
		encode_blocks(Blocks, Next, Context).

	encode_block(Label, Bytes, Codes, Tail, Context) :-
		check(atom, Label, Context),
		check(list(byte), Bytes, Context),
		atom_codes(Label, LabelCodes),
		(	valid_label(LabelCodes) ->
			true
		;	throw(error(domain_error(pem_label, Label), Context))
		),
		(	Bytes == [] ->
			throw(error(domain_error(pem_payload, []), Context))
		;	true
		),
		base64::generate(codes(Base64), Bytes),
		write_boundary('-----BEGIN ', LabelCodes, Codes, Body),
		wrap(Base64, 64, Body, End),
		write_boundary('-----END ', LabelCodes, End, Tail).

	write_boundary(Prefix, Label, Codes, Tail) :-
		atom_codes(Prefix, Start),
		append(Start, Rest, Codes),
		append(Label, [45,45,45,45,45,10| Tail], Rest).

	wrap([], _, [10| Tail], Tail) :-
		!.
	wrap(Codes, 0, [10| Rest], Tail) :-
		!, wrap(Codes, 64, Rest, Tail).
	wrap([Code| Codes], N, [Code| Rest], Tail) :-
		Next is N - 1,
		wrap(Codes, Next, Rest, Tail).

	source_codes(atom(Atom), Codes, Context) :-
		check(atom, Atom, Context),
		atom_codes(Atom, Codes).
	source_codes(chars(Chars), Codes, Context) :-
		check(chars, Chars, Context),
		chars_to_codes(Chars, Codes).
	source_codes(codes(Codes), Codes, Context) :-
		check(codes, Codes, Context).
	source_codes(file(Path), Codes, Context) :-
		check(atom, Path, Context),
		reader::file_to_codes(Path, Codes).
	source_codes(stream(Stream), Codes, Context) :-
		check(nonvar, Stream, Context),
		check(stream_or_alias(input), Stream, Context),
		check(stream_or_alias(type(text)), Stream, Context),
		reader::stream_to_codes(Stream, Codes).

	write_sink(atom(Atom), Codes) :-
		atom_codes(Atom, Codes).
	write_sink(chars(Chars), Codes) :-
		codes_to_chars(Codes, Chars).
	write_sink(codes(Codes), Codes).
	write_sink(file(Path), Codes) :-
		open(Path, write, Stream),
		catch(write_codes(Codes, Stream), Error, (close(Stream), throw(Error))),
		close(Stream).
	write_sink(stream(Stream), Codes) :-
		write_codes(Codes, Stream).

	chars_to_codes([], []).
	chars_to_codes([Char| Chars], [Code| Codes]) :-
		char_code(Char, Code),
		chars_to_codes(Chars, Codes).

	codes_to_chars([], []).
	codes_to_chars([Code| Codes], [Char| Chars]) :-
		char_code(Char, Code),
		codes_to_chars(Codes, Chars).

	write_codes([], _).
	write_codes([Code| Codes], Stream) :-
		put_code(Stream, Code),
		write_codes(Codes, Stream).

:- end_object.
