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


:- object(rdf_lexical).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Lexical grammar rules shared by the RDF and SPARQL parsers. The rules process Unicode code points, or UTF-8 octets on backends without Unicode support, and throw ``rdf_syntax_error(Message, Rest)`` exceptions, where ``Rest`` is the remaining input. The ``rdf_parser_common`` category converts these exceptions into syntax errors with line and column.',
		remarks is [
			'Escape sequences' - 'Numeric escape sequences (``\\uXXXX`` and ``\\UXXXXXXXX``) that denote surrogates or code points above U+10FFFF are errors.',
			'Blank node labels' - 'Trailing full stops are not part of blank node labels.'
		]
	]).

	:- public(bad//1).
	:- mode_non_terminal(bad(+atom), one).
	:- info(bad//1, [
		comment is 'Throws a syntax error with the given message at the current position.',
		argnames is ['Message']
	]).

	:- public(hspaces//0).
	:- mode_non_terminal(hspaces, one).
	:- info(hspaces//0, [
		comment is 'Skips spaces and tabs.'
	]).

	:- public(skip_comment//0).
	:- mode_non_terminal(skip_comment, one).
	:- info(skip_comment//0, [
		comment is 'Skips a comment (a number sign and the following code points up to but not including the end of the line).'
	]).

	:- public(skip_to_eol//0).
	:- mode_non_terminal(skip_to_eol, one).
	:- info(skip_to_eol//0, [
		comment is 'Skips code points up to but not including the end of the line.'
	]).

	:- public(iriref//1).
	:- mode_non_terminal(iriref(-atom), one).
	:- info(iriref//1, [
		comment is 'Parses an IRI reference between angle brackets (resolving the numeric escape sequences).',
		argnames is ['IRI']
	]).

	:- public(string_literal//2).
	:- mode_non_terminal(string_literal(+integer, -nonvar), one).
	:- info(string_literal//2, [
		comment is 'Parses the rest of a single-line string literal (after the opening quote) delimited by the given quote code point, resolving the escape sequences.',
		argnames is ['Quote', 'String']
	]).

	:- public(long_string_literal//2).
	:- mode_non_terminal(long_string_literal(+integer, -nonvar), one).
	:- info(long_string_literal//2, [
		comment is 'Parses the rest of a long string literal (after the three opening quotes) delimited by the given quote code point repeated three times, resolving the escape sequences.',
		argnames is ['Quote', 'String']
	]).

	:- public(string_literal_codes//2).
	:- mode_non_terminal(string_literal_codes(+integer, -list(integer)), one).
	:- info(string_literal_codes//2, [
		comment is 'Parses a string literal to RDF syntax character codes.',
		argnames is ['Quote', 'Codes']
	]).

	:- public(long_string_literal_codes//2).
	:- mode_non_terminal(long_string_literal_codes(+integer, -list(integer)), one).
	:- info(long_string_literal_codes//2, [
		comment is 'Parses a long string literal to RDF syntax character codes.',
		argnames is ['Quote', 'Codes']
	]).

	:- public(blank_node_label//1).
	:- mode_non_terminal(blank_node_label(-atom), one).
	:- info(blank_node_label//1, [
		comment is 'Parses a blank node label (including the underscore and colon prefix) returning the label without the prefix.',
		argnames is ['Label']
	]).

	:- public(pn_prefix//1).
	:- mode_non_terminal(pn_prefix(-list(integer)), zero_or_one).
	:- info(pn_prefix//1, [
		comment is 'Parses the prefix part of a prefixed name as a list of code points.',
		argnames is ['Codes']
	]).

	:- public(pn_local//1).
	:- mode_non_terminal(pn_local(-list(integer)), one).
	:- info(pn_local//1, [
		comment is 'Parses the local part of a prefixed name as code points, resolving local escapes and retaining percent escapes.',
		argnames is ['Codes']
	]).

	:- public(lang_dir//2).
	:- mode_non_terminal(lang_dir(-atom, -atom), one).
	:- info(lang_dir//2, [
		comment is 'Parses a language tag with an optional initial text direction (including the at sign prefix) returning the language tag (in the original case) and the direction (``none`` when absent).',
		argnames is ['Tag', 'Direction']
	]).

	:- public(escape//1).
	:- mode_non_terminal(escape(-integer), one).
	:- info(escape//1, [
		comment is 'Parses an escape sequence in a string (after the reverse solidus) returning the code point.',
		argnames is ['Code']
	]).

	:- public(name_run//1).
	:- mode_non_terminal(name_run(-list(integer)), one).
	:- info(name_run//1, [
		comment is 'Parses a possibly empty sequence of code points that can occur in names (including full stops).',
		argnames is ['Codes']
	]).

	:- public(push_back//1).
	:- mode_non_terminal(push_back(+list(integer)), one).
	:- info(push_back//1, [
		comment is 'Pushes code points back to the beginning of the remaining input.',
		argnames is ['Codes']
	]).

	:- public(pn_chars_base/1).
	:- mode(pn_chars_base(+integer), zero_or_one).
	:- info(pn_chars_base/1, [
		comment is 'True iff the code point matches the ``PN_CHARS_BASE`` production of the Turtle grammar.',
		argnames is ['Code']
	]).

	:- public(native_character//2).
	:- mode_non_terminal(native_character(-integer, -list(integer)), zero_or_one).
	:- info(native_character//2, [
		comment is 'Consumes one character from the input, returning its Unicode code point and the list of consumed input codes. On backends without Unicode support, the input codes are UTF-8 octets; otherwise, the list contains the code point.',
		argnames is ['Code', 'NativeCodes']
	]).

	:- public(pn_chars_u/1).
	:- mode(pn_chars_u(+integer), zero_or_one).
	:- info(pn_chars_u/1, [
		comment is 'True iff the code point matches the ``PN_CHARS_U`` production of the Turtle grammar.',
		argnames is ['Code']
	]).

	:- public(pn_chars/1).
	:- mode(pn_chars(+integer), zero_or_one).
	:- info(pn_chars/1, [
		comment is 'True iff the code point matches the ``PN_CHARS`` production of the Turtle grammar.',
		argnames is ['Code']
	]).

	:- public(hex_value/2).
	:- mode(hex_value(+integer, -integer), zero_or_one).
	:- info(hex_value/2, [
		comment is 'Value of a hexadecimal digit code point.',
		argnames is ['Code', 'Value']
	]).

	:- public(alpha/1).
	:- mode(alpha(+integer), zero_or_one).
	:- info(alpha/1, [
		comment is 'True iff the code point is an ASCII letter.',
		argnames is ['Code']
	]).

	:- public(digit/1).
	:- mode(digit(+integer), zero_or_one).
	:- info(digit/1, [
		comment is 'True iff the code point is an ASCII digit.',
		argnames is ['Code']
	]).

	:- uses(list, [
		append/3, memberchk/2, reverse/2
	]).

	% throws a syntax error at the current position
	bad(Message) -->
		call(throw_syntax_error(Message)).

	throw_syntax_error(Message, Rest, _) :-
		throw(rdf_syntax_error(Message, Rest)).

	% spaces and tabs
	hspaces -->
		[Code],
		{Code == 0' ; Code == 0'\t},
		!,
		hspaces.
	hspaces -->
		[].

	% a comment up to but not including the end of line
	skip_comment -->
		[0'#],
		skip_to_eol.

	skip_to_eol -->
		[Code],
		{Code \== 0'\n, Code \== 0'\r},
		!,
		skip_to_eol.
	skip_to_eol -->
		[].

	push_back(Codes) -->
		call(prepend_codes(Codes)).

	prepend_codes(Codes, Rest, Full) :-
		append(Codes, Rest, Full).

	% IRIREF without the escape sequences resolved to anything but code points; the result is an atom
	iriref(IRI) -->
		[0'<],
		iriref_codes(Codes),
		{atom_codes(IRI, Codes)}.

	iriref_codes(Codes) -->
		[Code],
		!,
		iriref_codes(Code, Codes).
	iriref_codes(_) -->
		bad('unterminated IRI').

	iriref_codes(0'>, []) -->
		!.
	iriref_codes(0'\\, Codes) -->
		!,
		iriref_escape(Code),
		iriref_codes(Rest),
		{escaped_codes(Code, Rest, Codes)}.
	iriref_codes(Code, [Code| Codes]) -->
		{	Code > 0x20,
			Code \== 0'<, Code \== 0'", Code \== 0'{, Code \== 0'},
			Code \== 0'|, Code \== 0'^, Code \== 0'`
		},
		!,
		iriref_codes(Codes).
	iriref_codes(_, _) -->
		bad('invalid character in IRI').

	iriref_escape(Code) -->
		[Letter],
		{Letter == 0'u ; Letter == 0'U},
		!,
		numeric_escape(Letter, Code0),
		(	{Code0 > 0x20, Code0 \== 0'<, Code0 \== 0'>, Code0 \== 0'", Code0 \== 0'{, Code0 \== 0'},
			 Code0 \== 0'|, Code0 \== 0'^, Code0 \== 0'`, Code0 \== 0'\\} ->
			{Code = Code0}
		;	bad('invalid character in IRI')
		).
	iriref_escape(_) -->
		bad('invalid escape sequence in IRI').

	numeric_escape(0'u, Code) -->
		!,
		hex_digits(4, 0, Code0),
		valid_code_point(Code0, Code).
	numeric_escape(0'U, Code) -->
		hex_digits(8, 0, Code0),
		valid_code_point(Code0, Code).

	hex_digits(0, Value, Value) -->
		!.
	hex_digits(N, Value0, Value) -->
		[Code],
		{hex_value(Code, Digit)},
		!,
		{Value1 is Value0 * 16 + Digit, M is N - 1},
		hex_digits(M, Value1, Value).
	hex_digits(_, _, _) -->
		bad('invalid numeric escape sequence').

	valid_code_point(Code0, Code) -->
		{	Code0 < 0xD800
		;	Code0 > 0xDFFF, Code0 =< 0x10FFFF
		},
		!,
		{Code = Code0}.
	valid_code_point(_, _) -->
		bad('invalid Unicode code point in numeric escape sequence').

	hex_value(Code, Value) :-
		(	Code >= 0'0, Code =< 0'9 ->
			Value is Code - 0'0
		;	Code >= 0'a, Code =< 0'f ->
			Value is Code - 0'a + 10
		;	Code >= 0'A, Code =< 0'F,
			Value is Code - 0'A + 10
		).

	% escape sequence in strings (after the reverse solidus)
	escape(Code) -->
		[Letter],
		{Letter == 0'u ; Letter == 0'U},
		!,
		numeric_escape(Letter, Code).
	escape(Code) -->
		[Letter],
		{echar(Letter, Code)},
		!.
	escape(_) -->
		bad('invalid escape sequence in string').

	echar(0't, 0'\t).
	echar(0'b, 0'\b).
	echar(0'n, 0'\n).
	echar(0'r, 0'\r).
	echar(0'f, 0'\f).
	echar(0'", 0'").
	echar(39, 39).
	echar(0'\\, 0'\\).

	% single-line string literals delimited by the given quote code (after the opening quote)
	string_literal(Quote, String) -->
		string_codes(Quote, Codes),
		{atom_codes(String, Codes)}.

	string_literal_codes(Quote, Codes) -->
		string_codes(Quote, Codes).

	string_codes(Quote, Codes) -->
		[Code],
		!,
		string_codes(Code, Quote, Codes).
	string_codes(_, _) -->
		bad('unterminated string literal').

	string_codes(Quote, Quote, []) -->
		!.
	string_codes(0'\\, Quote, Codes) -->
		!,
		escape(Code),
		string_codes(Quote, Rest),
		{escaped_codes(Code, Rest, Codes)}.
	string_codes(Code, _, _) -->
		{Code == 0'\n ; Code == 0'\r},
		!,
		bad('line break in string literal').
	string_codes(Code, Quote, [Code| Codes]) -->
		string_codes(Quote, Codes).

	% long string literals delimited by the given quote code repeated three times (after the opening quotes)
	long_string_literal(Quote, String) -->
		long_string_codes(Quote, Codes),
		{atom_codes(String, Codes)}.

	long_string_literal_codes(Quote, Codes) -->
		long_string_codes(Quote, Codes).

	long_string_codes(Quote, Codes) -->
		[Code],
		!,
		long_string_codes(Code, Quote, Codes).
	long_string_codes(_, _) -->
		bad('unterminated long string literal').

	long_string_codes(Quote, Quote, Codes) -->
		[Quote, Quote],
		!,
		{Codes = []}.
	long_string_codes(0'\\, Quote, Codes) -->
		!,
		escape(Code),
		long_string_codes(Quote, Rest),
		{escaped_codes(Code, Rest, Codes)}.
	long_string_codes(Code, Quote, [Code| Codes]) -->
		long_string_codes(Quote, Codes).

	:- if(current_logtalk_flag(unicode, unsupported)).

		escaped_codes(Code, Rest, Codes) :-
			utf_8_character_set::codes_to_bytes([Code], Bytes),
			append(Bytes, Rest, Codes).

	:- else.

		escaped_codes(Code, Rest, [Code| Rest]).

	:- endif.

	% the blank node label without the leading underscore and colon
	blank_node_label(Label) -->
		[0'_, 0':],
		native_character(Code, InitialCodes),
		{pn_chars_u(Code) ; digit(Code)},
		!,
		name_run(Codes0),
		{	append(InitialCodes, Codes0, AllCodes),
			trailing_dots(AllCodes, Codes, Dots)
		},
		push_back(Dots),
		{atom_codes(Label, Codes)}.
	blank_node_label(_) -->
		bad('invalid blank node label').

	pn_prefix(Codes) -->
		native_character(Code, InitialCodes),
		{pn_chars_base(Code)},
		name_run(Codes0),
		{	trailing_dots(Codes0, RemainingCodes, Dots),
			append(InitialCodes, RemainingCodes, Codes)
		},
		push_back(Dots).

	pn_local(Codes) -->
		local_start,
		!,
		local_items(Items0),
		{	reverse(Items0, Reversed0),
			leading_plain_dots(Reversed0, Dots, Reversed),
			reverse(Reversed, Items),
			local_codes(Items, Codes)
		},
		push_back(Dots).
	pn_local([]) -->
		[].

	local_start -->
		call(local_start_codes).

	local_start_codes(Input, Input) :-
		phrase(native_character(Code, _), Input, _),
		(pn_chars_u(Code); digit(Code); Code == 0':; Code == 0'%; Code == 0'\\).

	local_items([Item| Items]) -->
		local_item(Item),
		!,
		local_items(Items).
	local_items([]) -->
		[].

	local_item(percent(High, Low)) -->
		[0'%, High, Low],
		{hex_value(High, _), hex_value(Low, _)},
		!.
	local_item(escaped(Code)) -->
		[0'\\, Code],
		{memberchk(Code, [0'_, 0'~, 0'., 0'-, 0'!, 0'$, 0'&, 39, 0'(, 0'), 0'*, 0'+, 0',, 0';, 0'=, 0'/, 0'?, 0'#, 0'@, 0'%])},
		!.
	local_item(Item) -->
		native_character(Code, NativeCodes),
		{pn_chars(Code); Code == 0'.; Code == 0':},
		{	NativeCodes = [Code] ->
			Item = Code
		;	Item = native_codes(NativeCodes)
		},
		!.

	leading_plain_dots([Item| Items0], [0'.| Dots], Items) :-
		Item == 0'.,
		!,
		leading_plain_dots(Items0, Dots, Items).
	leading_plain_dots(Items, [], Items).

	local_codes([], []).
	local_codes([Item| Items], Codes) :-
		(	Item = percent(High, Low) ->
			Codes = [0'%, High, Low| Remaining]
		;	Item = escaped(Code) ->
			Codes = [Code| Remaining]
		;	Item = native_codes(NativeCodes) ->
			append(NativeCodes, Remaining, Codes)
		;	Codes = [Item| Remaining]
		),
		local_codes(Items, Remaining).

	% a possibly empty sequence of PN_CHARS and full stop codes
	name_run(Codes) -->
		native_character(Code, NativeCodes),
		{Code == 0'. ; pn_chars(Code)},
		!,
		name_run(Remaining),
		{append(NativeCodes, Remaining, Codes)}.
	name_run([]) -->
		[].

	:- if(current_logtalk_flag(unicode, unsupported)).

		native_character(Code, [Code]) -->
			[Code],
			{Code < 0x80},
			!.
		native_character(Code, [First| Continuations]) -->
			[First],
			{	First >= 0xC2, First =< 0xDF ->
					Count = 1
			;	First >= 0xE0, First =< 0xEF ->
					Count = 2
			;	First >= 0xF0, First =< 0xF4,
					Count = 3
			},
			utf8_continuations(Count, Continuations),
			{utf_8_character_set::bytes_to_codes([First| Continuations], [Code])}.

		utf8_continuations(0, []) -->
			!,
			[].
		utf8_continuations(Count, [Byte| Bytes]) -->
			[Byte],
			{NextCount is Count - 1},
			utf8_continuations(NextCount, Bytes).

	:- else.

		native_character(Code, [Code]) -->
			[Code].

	:- endif.

	% splits a trailing sequence of full stops from a name
	trailing_dots(Codes0, Codes, Dots) :-
		reverse(Codes0, Reversed0),
		leading_dots(Reversed0, Dots, Reversed),
		reverse(Reversed, Codes).

	leading_dots([0'.| Codes0], [0'.| Dots], Codes) :-
		!,
		leading_dots(Codes0, Dots, Codes).
	leading_dots(Codes, [], Codes).

	% language tag (original case) and optional initial text direction (``none`` when absent), without the at sign
	lang_dir(Tag, Direction) -->
		[0'@],
		[Code],
		{alpha(Code)},
		!,
		alpha_run(Codes),
		lang_subtags(Subtags, Direction),
		{append([Code| Codes], Subtags, TagCodes), atom_codes(Tag, TagCodes)}.
	lang_dir(_, _) -->
		bad('invalid language tag').

	lang_subtags(Subtags, Direction) -->
		[0'-],
		!,
		lang_subtag(Subtags, Direction).
	lang_subtags([], none) -->
		[].

	lang_subtag([], Direction) -->
		[0'-],
		!,
		direction_name(Direction).
	lang_subtag([0'-, Code| Codes], Direction) -->
		[Code],
		{alpha(Code) ; digit(Code)},
		!,
		alnum_run(Codes0),
		lang_subtags(Subtags, Direction),
		{append(Codes0, Subtags, Codes)}.
	lang_subtag(_, _) -->
		bad('invalid language tag').

	direction_name(Direction) -->
		[Code],
		{alpha(Code)},
		!,
		alpha_run(Codes),
		{atom_codes(Direction, [Code| Codes])}.
	direction_name(_) -->
		bad('invalid initial text direction').

	alpha_run([Code| Codes]) -->
		[Code],
		{alpha(Code)},
		!,
		alpha_run(Codes).
	alpha_run([]) -->
		[].

	alnum_run([Code| Codes]) -->
		[Code],
		{alpha(Code) ; digit(Code)},
		!,
		alnum_run(Codes).
	alnum_run([]) -->
		[].

	alpha(Code) :-
		(	Code >= 0'a, Code =< 0'z
		;	Code >= 0'A, Code =< 0'Z
		),
		!.

	digit(Code) :-
		Code >= 0'0,
		Code =< 0'9.

	pn_chars_u(Code) :-
		(	Code == 0'_ ->
			true
		;	pn_chars_base(Code)
		).

	pn_chars(Code) :-
		(	pn_chars_u(Code) ->
			true
		;	Code == 0'- ->
			true
		;	digit(Code) ->
			true
		;	Code == 0xB7 ->
			true
		;	Code >= 0x0300, Code =< 0x036F ->
			true
		;	Code >= 0x203F, Code =< 0x2040
		).

	pn_chars_base(Code) :-
		(	Code >= 0'A, Code =< 0'Z ->
			true
		;	Code >= 0'a, Code =< 0'z ->
			true
		;	Code < 0xC0 ->
			fail
		;	Code >= 0xC0, Code =< 0xD6 ->
			true
		;	Code >= 0xD8, Code =< 0xF6 ->
			true
		;	Code >= 0xF8, Code =< 0x02FF ->
			true
		;	Code >= 0x0370, Code =< 0x037D ->
			true
		;	Code >= 0x037F, Code =< 0x1FFF ->
			true
		;	Code >= 0x200C, Code =< 0x200D ->
			true
		;	Code >= 0x2070, Code =< 0x218F ->
			true
		;	Code >= 0x2C00, Code =< 0x2FEF ->
			true
		;	Code >= 0x3001, Code =< 0xD7FF ->
			true
		;	Code >= 0xF900, Code =< 0xFDCF ->
			true
		;	Code >= 0xFDF0, Code =< 0xFFFD ->
			true
		;	Code >= 0x10000, Code =< 0xEFFFF
		).

:- end_object.
