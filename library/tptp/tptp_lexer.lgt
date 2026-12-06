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


:- object(tptp_lexer).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Lexer for the TPTP language: converts character codes into a list of ``token(Type, Value, Line, Column)`` terms ending with a ``token(end, none, Line, Column)`` term. Token types are ``word`` (lower words and single quoted atoms), ``variable`` (upper words), ``dollar`` (defined and system words, including the dollar signs), ``distinct`` (distinct objects), ``integer``, ``rational`` (value ``Numerator/Denominator``), ``real`` (value is the lexical form as an atom), ``punctuation`` (operators and punctuation), and ``comment`` (value ``Kind-Text`` where kind is ``line`` or ``block``).'
	]).

	:- public(tokens/2).
	:- mode(tokens(+list(code), -list(compound)), one_or_error).
	:- info(tokens/2, [
		comment is 'Converts character codes into tokens.',
		argnames is ['Codes', 'Tokens'],
		exceptions is [
			'``Codes`` is not a list of character codes' - type_error(codes, 'Codes'),
			'A character cannot start a token, a quoted atom or distinct object is empty, a number has leading zeros, a rational has a zero denominator, or a quoted atom, distinct object, or block comment is not terminated' - syntax_error(tptp('Line', 'Column', 'Message'))
		]
	]).

	:- uses(list, [
		append/3, length/2
	]).

	:- uses(type, [
		check/3
	]).

	tokens(Codes, Tokens) :-
		context(Context),
		check(codes, Codes, Context),
		scan(Codes, 1, 1, Tokens).

	scan([], Line, Column, [token(end, none, Line, Column)]).
	scan([Code| Codes], Line, Column, Tokens) :-
		scan(Code, Codes, Line, Column, Tokens).

	% white space
	scan(10, Codes, Line, _, Tokens) :-
		!,
		Line1 is Line + 1,
		scan(Codes, Line1, 1, Tokens).
	scan(Code, Codes, Line, Column, Tokens) :-
		blank(Code),
		!,
		Column1 is Column + 1,
		scan(Codes, Line, Column1, Tokens).
	% line comments
	scan(37, Codes, Line, Column, [token(comment, line-Text, Line, Column)| Tokens]) :-
		!,
		take_line(Codes, TextCodes, Rest),
		atom_codes(Text, TextCodes),
		scan(Rest, Line, Column, Tokens).
	% block comments
	scan(47, [42| Codes], Line, Column, [token(comment, block-Text, Line, Column)| Tokens]) :-
		!,
		take_block(Codes, TextCodes, Rest, Line, Column),
		atom_codes(Text, TextCodes),
		advance([47, 42| TextCodes], Line, Column, Line1, Column1),
		Column2 is Column1 + 2,
		scan(Rest, Line1, Column2, Tokens).
	% single quoted atoms
	scan(39, Codes, Line, Column, [token(word, Atom, Line, Column)| Tokens]) :-
		!,
		read_quoted(Codes, 39, Taken, Raw, Rest, Line, Column),
		(	Taken == [] ->
			syntax_error(tptp(Line, Column, empty_quoted_atom))
		;	true
		),
		atom_codes(Atom, Taken),
		advance([39| Raw], Line, Column, Line1, Column1),
		scan(Rest, Line1, Column1, Tokens).
	% distinct objects
	scan(34, Codes, Line, Column, [token(distinct, Atom, Line, Column)| Tokens]) :-
		!,
		read_quoted(Codes, 34, Taken, Raw, Rest, Line, Column),
		(	Taken == [] ->
			syntax_error(tptp(Line, Column, empty_distinct_object))
		;	true
		),
		atom_codes(Atom, Taken),
		advance([34| Raw], Line, Column, Line1, Column1),
		scan(Rest, Line1, Column1, Tokens).
	% defined and system words
	scan(36, Codes, Line, Column, [token(dollar, Atom, Line, Column)| Tokens]) :-
		!,
		(	Codes = [36, Lower| Codes1],
			lower(Lower) ->
			word_chars(Codes1, Chars, Rest),
			Word = [36, 36, Lower| Chars]
		;	Codes = [Lower| Codes1],
			lower(Lower) ->
			word_chars(Codes1, Chars, Rest),
			Word = [36, Lower| Chars]
		;	syntax_error(tptp(Line, Column, invalid_dollar_word))
		),
		atom_codes(Atom, Word),
		length(Word, Length),
		Column1 is Column + Length,
		scan(Rest, Line, Column1, Tokens).
	% numbers (a sign is only part of a number if followed by a digit)
	scan(Sign, [Digit| Codes], Line, Column, [Token| Tokens]) :-
		( Sign =:= 43 ; Sign =:= 45 ),
		digit(Digit),
		!,
		number_token([Sign, Digit| Codes], Line, Column, Token, Raw, Rest),
		length(Raw, Length),
		Column1 is Column + Length,
		scan(Rest, Line, Column1, Tokens).
	scan(Digit, Codes, Line, Column, [Token| Tokens]) :-
		digit(Digit),
		!,
		number_token([Digit| Codes], Line, Column, Token, Raw, Rest),
		length(Raw, Length),
		Column1 is Column + Length,
		scan(Rest, Line, Column1, Tokens).
	% lower words
	scan(Code, Codes, Line, Column, [token(word, Atom, Line, Column)| Tokens]) :-
		lower(Code),
		!,
		word_chars(Codes, Chars, Rest),
		atom_codes(Atom, [Code| Chars]),
		length(Chars, Length),
		Column1 is Column + Length + 1,
		scan(Rest, Line, Column1, Tokens).
	% upper words (variables)
	scan(Code, Codes, Line, Column, [token(variable, Atom, Line, Column)| Tokens]) :-
		upper(Code),
		!,
		word_chars(Codes, Chars, Rest),
		atom_codes(Atom, [Code| Chars]),
		length(Chars, Length),
		Column1 is Column + Length + 1,
		scan(Rest, Line, Column1, Tokens).
	% operators and punctuation
	scan(Code, Codes, Line, Column, [token(punctuation, Atom, Line, Column)| Tokens]) :-
		punctuation([Code| Codes], Atom, Length, Rest),
		!,
		Column1 is Column + Length,
		scan(Rest, Line, Column1, Tokens).
	scan(Code, _, Line, Column, _) :-
		atom_codes(Character, [Code]),
		syntax_error(tptp(Line, Column, unexpected_character(Character))).

	% longest match first
	punctuation([64, 64, 43| Rest], '@@+', 3, Rest) :- !.
	punctuation([64, 64, 45| Rest], '@@-', 3, Rest) :- !.
	punctuation([45, 45, 62| Rest], '-->', 3, Rest) :- !.
	punctuation([60, 126, 62| Rest], '<~>', 3, Rest) :- !.
	punctuation([60, 61, 62| Rest], '<=>', 3, Rest) :- !.
	punctuation([64, 43| Rest], '@+', 2, Rest) :- !.
	punctuation([64, 45| Rest], '@-', 2, Rest) :- !.
	punctuation([64, 61| Rest], '@=', 2, Rest) :- !.
	punctuation([33, 33| Rest], '!!', 2, Rest) :- !.
	punctuation([63, 63| Rest], '??', 2, Rest) :- !.
	punctuation([63, 42| Rest], '?*', 2, Rest) :- !.
	punctuation([60, 60| Rest], '<<', 2, Rest) :- !.
	punctuation([61, 61| Rest], '==', 2, Rest) :- !.
	punctuation([58, 61| Rest], ':=', 2, Rest) :- !.
	punctuation([60, 61| Rest], '<=', 2, Rest) :- !.
	punctuation([61, 62| Rest], '=>', 2, Rest) :- !.
	punctuation([126, 124| Rest], '~|', 2, Rest) :- !.
	punctuation([126, 38| Rest], '~&', 2, Rest) :- !.
	punctuation([33, 61| Rest], '!=', 2, Rest) :- !.
	punctuation([33, 62| Rest], '!>', 2, Rest) :- !.
	punctuation([Code| Rest], Atom, 1, Rest) :-
		single_punctuation(Code, Atom).

	single_punctuation(40, '(').
	single_punctuation(41, ')').
	single_punctuation(91, '[').
	single_punctuation(93, ']').
	single_punctuation(44, ',').
	single_punctuation(46, '.').
	single_punctuation(58, ':').
	single_punctuation(126, '~').
	single_punctuation(38, '&').
	single_punctuation(124, '|').
	single_punctuation(61, '=').
	single_punctuation(33, '!').
	single_punctuation(63, '?').
	single_punctuation(62, '>').
	single_punctuation(60, '<').
	single_punctuation(42, '*').
	single_punctuation(94, '^').
	single_punctuation(64, '@').
	single_punctuation(43, '+').
	single_punctuation(45, '-').

	blank(9).
	blank(13).
	blank(32).

	lower(Code) :-
		Code >= 97, Code =< 122.

	upper(Code) :-
		Code >= 65, Code =< 90.

	digit(Code) :-
		Code >= 48, Code =< 57.

	word_char(Code) :-
		(	lower(Code) -> true
		;	upper(Code) -> true
		;	digit(Code) -> true
		;	Code =:= 95
		).

	word_chars([Code| Codes], [Code| Chars], Rest) :-
		word_char(Code),
		!,
		word_chars(Codes, Chars, Rest).
	word_chars(Rest, [], Rest).

	take_line([], [], []).
	take_line([10| Rest], [], [10| Rest]) :-
		!.
	take_line([Code| Codes], [Code| Text], Rest) :-
		take_line(Codes, Text, Rest).

	take_block([], _, _, Line, Column) :-
		syntax_error(tptp(Line, Column, unterminated_block_comment)).
	take_block([42, 47| Rest], [], Rest, _, _) :-
		!.
	take_block([Code| Codes], [Code| Text], Rest, Line, Column) :-
		take_block(Codes, Text, Rest, Line, Column).

	% a quoted atom or distinct object: only the quote and backslash can be escaped
	read_quoted([], _, _, _, _, Line, Column) :-
		syntax_error(tptp(Line, Column, unterminated_quoted_text)).
	read_quoted([Quote| Rest], Quote, [], [Quote], Rest, _, _) :-
		!.
	read_quoted([92, Escaped| Codes], Quote, [Escaped| Taken], [92, Escaped| Raw], Rest, Line, Column) :-
		( Escaped =:= Quote ; Escaped =:= 92 ),
		!,
		read_quoted(Codes, Quote, Taken, Raw, Rest, Line, Column).
	read_quoted([Code| Codes], Quote, [Code| Taken], [Code| Raw], Rest, Line, Column) :-
		read_quoted(Codes, Quote, Taken, Raw, Rest, Line, Column).

	advance([], Line, Column, Line, Column).
	advance([Code| Codes], Line0, Column0, Line, Column) :-
		(	Code =:= 10 ->
			Line1 is Line0 + 1,
			Column1 = 1
		;	Line1 = Line0,
			Column1 is Column0 + 1
		),
		advance(Codes, Line1, Column1, Line, Column).

	% numbers: integers, rationals (N/D), and reals (with a fraction and/or an exponent)
	number_token(Codes, Line, Column, Token, Raw, Rest) :-
		sign(Codes, SignCodes, Codes1),
		digits(Codes1, IntegerDigits, Codes2),
		(	Codes2 = [47, Digit| Codes3],
			digit(Digit) ->
			digits([Digit| Codes3], DenominatorDigits, Rest),
			no_leading_zeros(IntegerDigits, Line, Column),
			no_leading_zeros(DenominatorDigits, Line, Column),
			append(SignCodes, IntegerDigits, NumeratorCodes),
			number_codes(Numerator, NumeratorCodes),
			number_codes(Denominator, DenominatorDigits),
			(	Denominator > 0 ->
				true
			;	syntax_error(tptp(Line, Column, invalid_rational_denominator))
			),
			Token = token(rational, Numerator/Denominator, Line, Column),
			append(NumeratorCodes, [47| DenominatorDigits], Raw)
		;	Codes2 = [46, Digit| Codes3],
			digit(Digit) ->
			digits([Digit| Codes3], FractionDigits, Codes4),
			exponent(Codes4, ExponentCodes, Rest),
			no_leading_zeros(IntegerDigits, Line, Column),
			append(SignCodes, IntegerDigits, Prefix),
			append(Prefix, [46| FractionDigits], Prefix1),
			append(Prefix1, ExponentCodes, Raw),
			atom_codes(Text, Raw),
			Token = token(real, Text, Line, Column)
		;	exponent(Codes2, ExponentCodes, Rest),
			ExponentCodes \== [] ->
			append(SignCodes, IntegerDigits, Prefix),
			append(Prefix, ExponentCodes, Raw),
			atom_codes(Text, Raw),
			Token = token(real, Text, Line, Column)
		;	Rest = Codes2,
			no_leading_zeros(IntegerDigits, Line, Column),
			append(SignCodes, IntegerDigits, Raw),
			integer_value(Raw, Value, Line, Column),
			Token = token(integer, Value, Line, Column)
		).

	% integers, numerators, denominators, and integer parts of decimal
	% fractions are zero or start with a non-zero digit
	no_leading_zeros([48, _| _], Line, Column) :-
		syntax_error(tptp(Line, Column, leading_zeros)).
	no_leading_zeros(_, _, _).

	sign([43| Codes], [], Codes) :-
		!.
	sign([45| Codes], [45], Codes) :-
		!.
	sign(Codes, [], Codes).

	digits([Code| Codes], [Code| Digits], Rest) :-
		digit(Code),
		!,
		digits(Codes, Digits, Rest).
	digits(Rest, [], Rest).

	% an optional exponent: e or E, an optional sign, and digits
	exponent([E| Codes], [101| Exponent], Rest) :-
		( E =:= 101 ; E =:= 69 ),
		(	Codes = [Sign, Digit| Codes1],
			( Sign =:= 43 ; Sign =:= 45 ),
			digit(Digit) ->
			digits([Digit| Codes1], Digits, Rest),
			(	Sign =:= 45 ->
				Exponent = [45| Digits]
			;	Exponent = [43| Digits]
			)
		;	Codes = [Digit| Codes1],
			digit(Digit),
			digits([Digit| Codes1], Digits, Rest),
			Exponent = Digits
		),
		!.
	exponent(Rest, [], Rest).

	integer_value(Codes, Value, _, _) :-
		catch(number_codes(Value, Codes), _, fail),
		!.
	integer_value(_, _, Line, Column) :-
		syntax_error(tptp(Line, Column, integer_out_of_range)).

:- end_object.
