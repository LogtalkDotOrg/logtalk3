%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org> and
%  Jacinto Dávila <jdavila@optimusprime.ai>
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


:- object(json(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_),
	implements(json_protocol)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura and Jacinto Dávila',
		date is 2026-12-09,
		comment is 'JSON parser and generator.',
		parameters is [
			'ObjectRepresentation' - 'Object representation to be used when decoding JSON objects. Possible values are ``curly`` (default) and ``list``.',
			'PairRepresentation' - 'Pair representation to be used when decoding JSON objects. Possible values are ``dash`` (default), ``equal``, and ``colon``.',
			'StringRepresentation' - 'Text representation to be used when decoding JSON strings. Possible values are ``atom`` (default), ``chars``, and ``codes``.'
		]
	]).

	:- uses(reader, [
		file_to_codes/2, line_to_codes/2, stream_to_codes/2
	]).

	parse(Source, _) :-
		var(Source),
		instantiation_error.
	parse(file(File), JSON) :-
		file_to_codes(File, Codes),
		!,
		(	phrase(json(JSON), Codes) ->
			true
		;	domain_error(json, file(File))
		).
	parse(stream(Stream), JSON) :-
		stream_to_codes(Stream, Codes),
		!,
		(	phrase(json(JSON), Codes) ->
			true
		;	domain_error(json, stream(Stream))
		).
	parse(line(Stream), JSON) :-
		line_to_codes(Stream, Codes),
		!,
		(	phrase(json(JSON), Codes) ->
			true
		;	domain_error(json, line(Stream))
		).
	parse(codes(Codes), JSON) :-
		!,
		(	phrase(json(JSON), Codes) ->
			true
		;	domain_error(json, codes(Codes))
		).
	parse(chars(Chars), JSON) :-
		chars_to_codes(Chars, Codes),
		!,
		(	phrase(json(JSON), Codes) ->
			true
		;	domain_error(json, chars(Chars))
		).
	parse(atom(Atom), JSON) :-
		atom_codes(Atom, Codes),
		!,
		(	phrase(json(JSON), Codes) ->
			true
		;	domain_error(json, atom(Atom))
		).
	parse(Source, _) :-
		domain_error(json_source, Source).

	generate(Sink, Term) :-
		generate_sink(Sink, Term, encode).

	generate_canonical(Sink, Term) :-
		generate_sink(Sink, Term, canonical).

	generate_sink(Sink, _, _) :-
		var(Sink),
		instantiation_error.
	generate_sink(file(File), Term, Mode) :-
		( 	generate_codes(Mode, Term, Codes) ->
			open(File, write, Stream),
			( 	catch(
					write_codes(Codes, Stream),
					Error,
					( 	catch(close(Stream), _, true),
						throw(Error)
					)
				) ->
				close(Stream)
			; 	catch(close(Stream), _, true),
				fail
			)
		; 	domain_error(json_term, Term)
		),
		!.
	generate_sink(stream(Stream), Term, Mode) :-
		( 	generate_codes(Mode, Term, Codes) ->
			write_codes(Codes, Stream)
		; 	domain_error(json_term, Term)
		),
		!.
	generate_sink(codes(Codes), Term, Mode) :-
		( 	generate_codes(Mode, Term, Codes) ->
			true
		; 	domain_error(json_term, Term)
		),
		!.
	generate_sink(chars(Chars), Term, Mode) :-
		( 	generate_codes(Mode, Term, Codes) ->
			codes_to_chars(Codes, Chars)
		; 	domain_error(json_term, Term)
		),
		!.
	generate_sink(atom(Atom), Term, Mode) :-
		( 	generate_codes(Mode, Term, Codes) ->
			atom_codes(Atom, Codes)
		; 	domain_error(json_term, Term)
		),
		!.
	generate_sink(Sink, _, _) :-
		domain_error(json_sink, Sink).

	generate_codes(encode, Term, Codes) :-
		phrase(encode(Term), Codes).
	generate_codes(canonical, Term, Codes) :-
		phrase(canonical(Term), Codes).

	json(JSON) -->
		json_white_space, [Code], json_value(Code, JSON), json_white_space.

	json_value(0'", String) -->
		json_string(String).
	json_value(0'0, Number) -->
		json_number(0'0, Number).
	json_value(0'1, Number) -->
		json_number(0'1, Number).
	json_value(0'2, Number) -->
		json_number(0'2, Number).
	json_value(0'3, Number) -->
		json_number(0'3, Number).
	json_value(0'4, Number) -->
		json_number(0'4, Number).
	json_value(0'5, Number) -->
		json_number(0'5, Number).
	json_value(0'6, Number) -->
		json_number(0'6, Number).
	json_value(0'7, Number) -->
		json_number(0'7, Number).
	json_value(0'8, Number) -->
		json_number(0'8, Number).
	json_value(0'9, Number) -->
		json_number(0'9, Number).
	json_value(0'-, Number) -->
		json_number(0'-, Number).
	json_value(0't, @true) -->
		[0'r, 0'u, 0'e].
	json_value(0'f, @false) -->
		[0'a, 0'l, 0's, 0'e].
	json_value(0'n, @null) -->
		[0'u, 0'l, 0'l].
	json_value(0'{, Object) -->
		json_white_space, json_object(_ObjectRepresentation_, Object).
	json_value(0'[, Array) -->
		json_white_space, json_array(Array).

	json_object(curly, {}) -->
		[0'}], !.
	json_object(curly, {Pairs}) -->
		json_object_pairs(curly, Pairs), [0'}].
	json_object(list, json([])) -->
		[0'}], !.
	json_object(list, json(Pairs)) -->
		json_object_pairs(list, Pairs), [0'}].

	% avoid parsing the last element twice
	json_object_pairs(curly, Pairs) -->
		json_object_pair(_PairRepresentation_, Pair),
		(	[0',] ->
			{Pairs = (Pair, Rest)},
			json_object_pairs(curly, Rest)
		;	{Pairs = Pair}
		).
	json_object_pairs(list, [Pair| Pairs]) -->
		json_object_pair(_PairRepresentation_, Pair),
		(	[0',] ->
			json_object_pairs(list, Pairs)
		;	{Pairs = []}
		).

	json_object_pair(dash, Key-Value) -->
		json_white_space, [0'"], json_string(Key), json_white_space, [0':], json(Value).
	json_object_pair(equal, Key=Value) -->
		json_white_space, [0'"], json_string(Key), json_white_space, [0':], json(Value).
	json_object_pair(colon, ':'(Key,Value)) -->
		json_white_space, [0'"], json_string(Key), json_white_space, [0':], json(Value).

	json_array([]) -->
		[0']], !.
	json_array(Elements) -->
		json_array_elements(Elements), [0']].

	% avoid parsing the last element twice
	json_array_elements([Element| Elements]) -->
		json(Element),
		(	[0',] ->
			json_array_elements(Elements)
		;	{Elements = []}
		).

	json_white_space -->
		[Code], {white_space_code(Code)}, !, json_white_space.
	json_white_space -->
		[].

	white_space_code(32).
	white_space_code(0'\t).
	white_space_code(0'\n).
	white_space_code(0'\r).

	json_string(String) -->
		[Code], json_string(Code, Codes),
		{json_string_to_string_term(_StringRepresentation_, Codes, String)}.

	% neither " nor \ alone nor the whitespace characters are
	% allowed inside a string according to the standard
	json_string(0'\\, [Code| Codes]) -->
		!, java_string_escape(Code), [Next], json_string(Next, Codes).
	json_string(0'", []) -->
		!.
	json_string(Code, _) -->
		{control_character_code(Code)}, !, {fail}.
	json_string(Code, [Code| Codes]) -->
		{unicode_scalar_value(Code)},
		[Next], json_string(Next, Codes).

	java_string_escape(Code) -->
		[0'u, H1, H2, H3, H4], !,
		{is_hex(H1), is_hex(H2), is_hex(H3), is_hex(H4), number_codes(Escape, [0'0, 0'x, H1, H2, H3, H4])},
		unicode_escape(Escape, Code).
	java_string_escape(Code) -->
		[Code0], {valid_escape_code(Code0, Code)}.

	unicode_escape(High, Code) -->
		{55296 =< High, High =< 56319}, !,
		[0'\\, 0'u, H1, H2, H3, H4],
		{is_hex(H1), is_hex(H2), is_hex(H3), is_hex(H4), number_codes(Low, [0'0, 0'x, H1, H2, H3, H4]), 56320 =< Low, Low =< 57343,
			Code is 65536 + (High - 55296) * 1024 + Low - 56320}.
	unicode_escape(Code, _) -->
		{56320 =< Code, Code =< 57343}, !, {fail}.
	unicode_escape(Code, Code) -->
		[].

	% see https://www.json.org/json-en.html
	valid_escape_code(0'",  34).
	valid_escape_code(0'\\, 92).
	valid_escape_code(0'/,  47).
	valid_escape_code(0'b,   8).
	valid_escape_code(0'f,  12).
	valid_escape_code(0'n,  10).
	valid_escape_code(0'r,  13).
	valid_escape_code(0't,   9).

	json_number(Code, Number) -->
		json_integer(Code, Codes, Tail0),
		json_fractional(Tail0, Tail),
		json_exponent(Tail),
		{catch(number_codes(Number, Codes), _, fail)}.

	json_integer(0'-, [0'-| Codes], Tail) -->
		!, json_digit(Digit), json_integer_digits(Digit, Codes, Tail).
	json_integer(Digit, Codes, Tail) -->
		json_integer_digits(Digit, Codes, Tail).

	json_integer_digits(0'0, [0'0| Tail], Tail) -->
		!.
	json_integer_digits(Digit, [Digit| Digits], Tail) -->
		{0'1 =< Digit, Digit =< 0'9},
		json_digits(Digits, Tail).

	json_fractional([0'., Digit| Digits], Tail) -->
		[0'.], !, json_digit(Digit), json_digits(Digits, Tail).
	json_fractional([0'., 0'0| Tail], Tail), [Code] -->
		[Code], {Code == 0'E; Code == 0'e}, !.
	json_fractional(Tail, Tail) -->
		[].

	json_exponent([E| Codes]) -->
		[E], {E == 0'E; E == 0'e}, !,
		json_exponent_sign(Codes, [Digit| Digits]), json_digit(Digit), json_digits(Digits, []).
	json_exponent([]) -->
		[].

	json_exponent_sign([0'+| Tail], Tail) --> [0'+], !.
	json_exponent_sign([0'-| Tail], Tail) --> [0'-], !.
	json_exponent_sign(Tail, Tail) --> [].

	json_digit(Digit) -->
		[Digit], {0'0 =< Digit, Digit =< 0'9}.

	json_digits([Digit| Digits], Tail) -->
		json_digit(Digit), !, json_digits(Digits, Tail).
	json_digits(Tail, Tail) -->
		[].

	json_string_to_string_term(atom, Codes, Atom) :-
		atom_codes(Atom, Codes).
	json_string_to_string_term(chars, Codes, chars(Chars)) :-
		codes_to_chars(Codes, Chars).
	json_string_to_string_term(codes, Codes, codes(Codes)).

	encode(Term) -->
		{var(Term), instantiation_error}.

	encode(Number) -->
		{number(Number)},
		!,
		{number_codes(Number, [Code| Codes])}, codes([Code| Codes]).

	encode(@Literal) -->
		!, {atom(Literal)}, encode_literal(Literal).

	encode({}) -->
		{_ObjectRepresentation_ == curly}, !, [0'{, 0'}].
	encode({Pairs}) -->
		{_ObjectRepresentation_ == curly}, !, [0'{], encode_pairs(Pairs), [0'}].
	encode(json([])) -->
		{_ObjectRepresentation_ == list}, !, [0'{, 0'}].
	encode(json(Pairs)) -->
		{_ObjectRepresentation_ == list}, !, [0'{], encode_pairs(Pairs), [0'}].

	encode([]) -->
		!, [0'[, 0']].
	encode([Head| Tail]) -->
		!, [0'[], encode_array(Tail, Head), [0']].

	encode(chars(Chars)) -->
		!, {chars_to_codes(Chars, Codes)}, [0'"], encode_string(Codes), [0'"].
	encode(codes(Codes)) -->
		!, [0'"], encode_string(Codes), [0'"].
	encode(Atom) -->
		{atom(Atom)},
		{atom_codes(Atom, Codes)}, [0'"], encode_string(Codes), [0'"].

	encode_literal(true) -->
		[0't, 0'r, 0'u, 0'e].
	encode_literal(false) -->
		[0'f, 0'a, 0'l, 0's, 0'e].
	encode_literal(null) -->
		[0'n, 0'u, 0'l, 0'l].

	encode_pairs((Pair, Pairs)) -->
		!, encode_pair(Pair), [0',], encode_pairs(Pairs).
	encode_pairs([Pair| Pairs]) -->
		!, encode_pairs(Pairs, Pair).
	encode_pairs([]) -->
		!, [].
	encode_pairs(Pair) -->
		encode_pair(Pair).

	encode_pairs([], Pair) -->
		!, encode_pair(Pair).
	encode_pairs([Next| Pairs], Pair) -->
		!, encode_pair(Pair), [0',], encode_pairs(Pairs, Next).

	encode_array([Next| Tail], Head) -->
		encode(Head), [0',], encode_array(Tail, Next).
	encode_array([], Head) -->
		encode(Head).

	encode_pair(Key-Value) -->
		encode_key(Key), [0':], encode(Value).
	encode_pair(Key=Value) -->
		encode_key(Key), [0':], encode(Value).
	encode_pair(':'(Key,Value)) -->
		encode_key(Key), [0':], encode(Value).

	encode_key(chars(Chars)) -->
		!, {chars_to_codes(Chars, Codes)}, [0'"], encode_string(Codes), [0'"].
	encode_key(codes(Codes)) -->
		!, [0'"], encode_string(Codes), [0'"].
	encode_key(Atom) -->
		{atom(Atom)}, !,
		{atom_codes(Atom, Codes)}, [0'"], encode_string(Codes), [0'"].

	encode_string([]) -->
		[].
	encode_string([Code| Codes]) -->
		encode_string(Code, Codes).

	encode_string(0'", Codes) -->
		!, [0'\\, 0'"], encode_string(Codes).
	encode_string(0'\\, Codes) -->
		!, [0'\\, 0'\\], encode_string(Codes).
	encode_string( 8, Codes) -->
		!, [0'\\, 0'b], encode_string(Codes).
	encode_string(12, Codes) -->
		!, [0'\\, 0'f], encode_string(Codes).
	encode_string(10, Codes) -->
		!, [0'\\, 0'n], encode_string(Codes).
	encode_string(13, Codes) -->
		!, [0'\\, 0'r], encode_string(Codes).
	encode_string( 9, Codes) -->
		!, [0'\\, 0't], encode_string(Codes).
	encode_string(Code, Codes) -->
		{control_character_code(Code), High is Code // 16, Low is Code mod 16, hex_digit(High, H1), hex_digit(Low, H2)},
		!, [0'\\, 0'u, 0'0, 0'0, H1, H2], encode_string(Codes).
	encode_string(Code, Codes) -->
		{unicode_scalar_value(Code)},
		[Code], encode_string(Codes).

	% RFC 8785 (JSON Canonicalization Scheme) generation

	canonical(Term) -->
		{var(Term), instantiation_error}.

	canonical(Number) -->
		{integer(Number)},
		!,
		{number_codes(Number, Codes)}, codes(Codes).
	canonical(Number) -->
		{float(Number)},
		!,
		{canonical_float_codes(Number, Codes)}, codes(Codes).

	canonical(@Literal) -->
		!, {atom(Literal)}, encode_literal(Literal).

	canonical({}) -->
		{_ObjectRepresentation_ == curly}, !, [0'{, 0'}].
	canonical({Pairs}) -->
		{_ObjectRepresentation_ == curly}, !, canonical_object(Pairs).
	canonical(json([])) -->
		{_ObjectRepresentation_ == list}, !, [0'{, 0'}].
	canonical(json(Pairs)) -->
		{_ObjectRepresentation_ == list}, !, canonical_object(Pairs).

	canonical([]) -->
		!, [0'[, 0']].
	canonical([Head| Tail]) -->
		!, [0'[], canonical(Head), canonical_array_tail(Tail), [0']].

	canonical(chars(Chars)) -->
		!, {chars_to_codes(Chars, Codes)}, [0'"], canonical_string(Codes), [0'"].
	canonical(codes(Codes)) -->
		!, [0'"], canonical_string(Codes), [0'"].
	canonical(Atom) -->
		{atom(Atom)},
		{atom_codes(Atom, Codes)}, [0'"], canonical_string(Codes), [0'"].

	canonical_array_tail([]) -->
		[].
	canonical_array_tail([Element| Elements]) -->
		[0',], canonical(Element), canonical_array_tail(Elements).

	canonical_object(Pairs) -->
		{canonical_members(Pairs, Members0), sort_members(Members0, Members)},
		[0'{], canonical_member_list(Members), [0'}].

	canonical_member_list([]) -->
		[].
	canonical_member_list([Member| Members]) -->
		canonical_member(Member), canonical_member_tail(Members).

	canonical_member_tail([]) -->
		[].
	canonical_member_tail([Member| Members]) -->
		[0',], canonical_member(Member), canonical_member_tail(Members).

	canonical_member(_-(Codes-Value)) -->
		[0'"], canonical_string(Codes), [0'"], [0':], canonical(Value).

	% members are keyed by the UTF-16 code units of their names as
	% required by RFC 8785 for sorting
	canonical_members(Pairs, _) :-
		var(Pairs),
		instantiation_error.
	canonical_members((Pair, Pairs), [Member| Members]) :-
		!,
		canonical_member_key(Pair, Member),
		canonical_members(Pairs, Members).
	canonical_members([], []) :-
		!.
	canonical_members([Pair| Pairs], [Member| Members]) :-
		!,
		canonical_member_key(Pair, Member),
		canonical_members(Pairs, Members).
	canonical_members(Pair, [Member]) :-
		canonical_member_key(Pair, Member).

	canonical_member_key(Pair, Units-(Codes-Value)) :-
		canonical_pair(Pair, Key, Value),
		canonical_key_codes(Key, Codes),
		utf_16_code_units(Codes, Units).

	canonical_pair(Pair, _, _) :-
		var(Pair),
		instantiation_error.
	canonical_pair(Key-Value, Key, Value).
	canonical_pair(Key=Value, Key, Value).
	canonical_pair(':'(Key,Value), Key, Value).

	canonical_key_codes(chars(Chars), Codes) :-
		!,
		chars_to_codes(Chars, Codes).
	canonical_key_codes(codes(Codes), Codes) :-
		!.
	canonical_key_codes(Atom, Codes) :-
		atom(Atom),
		atom_codes(Atom, Codes).

	% stable merge sort; the standard order of terms is not relied upon
	% as backends differ in how they compare lists
	sort_members([], []) :-
		!.
	sort_members([Member], [Member]) :-
		!.
	sort_members(Members, Sorted) :-
		length(Members, Length),
		Half is Length // 2,
		split_list(Half, Members, Left, Right),
		sort_members(Left, SortedLeft),
		sort_members(Right, SortedRight),
		merge_members(SortedLeft, SortedRight, Sorted).

	merge_members([], Right, Right).
	merge_members([Left| Lefts], Rights, Merged) :-
		merge_members(Rights, Left, Lefts, Merged).

	merge_members([], Left, Lefts, [Left| Lefts]).
	merge_members([Right| Rights], Left, Lefts, Merged) :-
		Left = LeftUnits-_,
		Right = RightUnits-_,
		(	code_units_precede(RightUnits, LeftUnits) ->
			Merged = [Right| Merged1],
			merge_members(Rights, Left, Lefts, Merged1)
		;	Merged = [Left| Merged1],
			merge_members(Lefts, [Right| Rights], Merged1)
		).

	code_units_precede([], [_| _]).
	code_units_precede([Unit1| Units1], [Unit2| Units2]) :-
		(	Unit1 < Unit2 ->
			true
		;	Unit1 =:= Unit2,
			code_units_precede(Units1, Units2)
		).

	utf_16_code_units([], []).
	utf_16_code_units([Code| Codes], Units) :-
		(	Code > 0xFFFF ->
			Offset is Code - 0x10000,
			High is 0xD800 + Offset // 1024,
			Low is 0xDC00 + Offset mod 1024,
			Units = [High, Low| Units1]
		;	Units = [Code| Units1]
		),
		utf_16_code_units(Codes, Units1).

	canonical_string([]) -->
		[].
	canonical_string([Code| Codes]) -->
		canonical_character(Code), canonical_string(Codes).

	canonical_character(0'") -->
		!, [0'\\, 0'"].
	canonical_character(0'\\) -->
		!, [0'\\, 0'\\].
	canonical_character(8) -->
		!, [0'\\, 0'b].
	canonical_character(12) -->
		!, [0'\\, 0'f].
	canonical_character(10) -->
		!, [0'\\, 0'n].
	canonical_character(13) -->
		!, [0'\\, 0'r].
	canonical_character(9) -->
		!, [0'\\, 0't].
	canonical_character(Code) -->
		{control_character_code(Code), High is Code // 16, Low is Code mod 16, lowercase_hex_digit(High, H1), lowercase_hex_digit(Low, H2)},
		!, [0'\\, 0'u, 0'0, 0'0, H1, H2].
	canonical_character(Code) -->
		{unicode_scalar_value(Code)},
		[Code].

	% numbers follow the ECMAScript Number::toString algorithm; the exact
	% decimal expansion of the float is computed using integer arithmetic
	% and the shortest digit sequence that round-trips is found by rounding
	% it to an increasing number of digits; this avoids depending on how
	% a backend prints floats
	canonical_float_codes(Float, Codes) :-
		Magnitude is abs(Float),
		(	Magnitude =:= 0 ->
			Codes = [0'0]
		;	exact_decimal_digits(Magnitude, ExactDigits, Point),
			length(ExactDigits, Length),
			shortest_digits(1, Length, ExactDigits, Point, Magnitude, ShortestDigits, ShortestPoint),
			length(ShortestDigits, ShortestLength),
			(	Float < 0 ->
				Negative = true
			;	Negative = false
			),
			phrase(ecmascript_number(Negative, ShortestDigits, ShortestLength, ShortestPoint), Codes)
		).

	% the value is 0.Digits * 10^Point and Digits has no leading or trailing zeros
	exact_decimal_digits(Magnitude, Digits, Point) :-
		binary_decomposition(Magnitude, Mantissa, Exponent),
		number_codes(Mantissa, MantissaCodes),
		codes_to_digits(MantissaCodes, [], ReversedMantissa),
		(	Exponent >= 0 ->
			multiply_digits(Exponent, 2, 29, ReversedMantissa, ReversedDigits),
			Scale = 0
		;	Scale is -Exponent,
			multiply_digits(Scale, 5, 12, ReversedMantissa, ReversedDigits)
		),
		length(ReversedDigits, Length),
		Point is Length - Scale,
		digits_to_codes(ReversedDigits, [], Codes),
		strip_trailing_zeros(Codes, Digits).

	% Magnitude = Mantissa * 2^Exponent with Mantissa an integer; scaling a
	% float by two is exact
	binary_decomposition(Magnitude, Mantissa, Exponent) :-
		scale_down(Magnitude, 0, Scaled, Exponent0),
		scale_up(Scaled, Exponent0, Integral, Exponent),
		Mantissa is truncate(Integral).

	scale_down(Float0, Exponent0, Float, Exponent) :-
		(	Float0 >= 9007199254740992.0 ->
			Float1 is Float0 / 2,
			Exponent1 is Exponent0 + 1,
			scale_down(Float1, Exponent1, Float, Exponent)
		;	Float = Float0,
			Exponent = Exponent0
		).

	scale_up(Float0, Exponent0, Float, Exponent) :-
		(	Float0 =:= truncate(Float0) ->
			Float = Float0,
			Exponent = Exponent0
		;	Float1 is Float0 * 2,
			Exponent1 is Exponent0 - 1,
			scale_up(Float1, Exponent1, Float, Exponent)
		).

	% decimal digits are kept least significant first
	codes_to_digits([], Digits, Digits).
	codes_to_digits([Code| Codes], Digits0, Digits) :-
		Digit is Code - 0'0,
		codes_to_digits(Codes, [Digit| Digits0], Digits).

	digits_to_codes([], Codes, Codes).
	digits_to_codes([Digit| Digits], Codes0, Codes) :-
		Code is Digit + 0'0,
		digits_to_codes(Digits, [Code| Codes0], Codes).

	% multiplies by Base^Count in chunks small enough to avoid integer overflow
	multiply_digits(Count, Base, MaximumChunk, Digits0, Digits) :-
		(	Count =:= 0 ->
			Digits = Digits0
		;	Chunk is min(Count, MaximumChunk),
			integer_power(Chunk, Base, 1, Factor),
			multiply_digits_with_carry(Digits0, Factor, 0, Digits1),
			Remaining is Count - Chunk,
			multiply_digits(Remaining, Base, MaximumChunk, Digits1, Digits)
		).

	integer_power(Count, Base, Product0, Product) :-
		(	Count =:= 0 ->
			Product = Product0
		;	Product1 is Product0 * Base,
			Count1 is Count - 1,
			integer_power(Count1, Base, Product1, Product)
		).

	multiply_digits_with_carry([], _, Carry, Digits) :-
		(	Carry =:= 0 ->
			Digits = []
		;	Digit is Carry mod 10,
			Carry1 is Carry // 10,
			Digits = [Digit| Digits1],
			multiply_digits_with_carry([], 0, Carry1, Digits1)
		).
	multiply_digits_with_carry([Digit0| Digits0], Factor, Carry0, [Digit| Digits]) :-
		Product is Digit0 * Factor + Carry0,
		Digit is Product mod 10,
		Carry is Product // 10,
		multiply_digits_with_carry(Digits0, Factor, Carry, Digits).

	shortest_digits(Count, Length, Digits, Point, Magnitude, ShortestDigits, ShortestPoint) :-
		(	Count >= Length ->
			ShortestDigits = Digits,
			ShortestPoint = Point
		;	round_digits(Count, Digits, Point, RoundedDigits, RoundedPoint),
			round_trips(RoundedDigits, RoundedPoint, Magnitude) ->
			ShortestDigits = RoundedDigits,
			ShortestPoint = RoundedPoint
		;	Count < 17 ->
			Next is Count + 1,
			shortest_digits(Next, Length, Digits, Point, Magnitude, ShortestDigits, ShortestPoint)
		;	round_digits(Count, Digits, Point, ShortestDigits, ShortestPoint)
		).

	strip_trailing_zeros([], []).
	strip_trailing_zeros([Digit| Digits], Stripped) :-
		strip_trailing_zeros(Digits, Rest),
		(	Rest == [], Digit == 0'0 ->
			Stripped = []
		;	Stripped = [Digit| Rest]
		).

	% the nearest candidate is tried first (ties go to the even digit)
	round_digits(Count, Digits, Point, RoundedDigits, RoundedPoint) :-
		split_list(Count, Digits, Prefix, [Next| Following]),
		number_codes(Integer, Prefix),
		(	round_up_nearest(Next, Following, Integer) ->
			(	round_up(Count, Integer, Point, RoundedDigits, RoundedPoint)
			;	round_down(Prefix, Point, RoundedDigits, RoundedPoint)
			)
		;	(	round_down(Prefix, Point, RoundedDigits, RoundedPoint)
			;	round_up(Count, Integer, Point, RoundedDigits, RoundedPoint)
			)
		).

	round_up_nearest(Next, Following, Integer) :-
		(	Next =:= 0'5, Following == [] ->
			Integer mod 2 =:= 1
		;	Next >= 0'5
		).

	round_down(Prefix, Point, RoundedDigits, Point) :-
		strip_trailing_zeros(Prefix, RoundedDigits).

	round_up(Count, Integer0, Point, RoundedDigits, RoundedPoint) :-
		Integer is Integer0 + 1,
		number_codes(Integer, Incremented),
		length(Incremented, IncrementedLength),
		(	IncrementedLength > Count ->
			RoundedPoint is Point + 1
		;	RoundedPoint = Point
		),
		strip_trailing_zeros(Incremented, RoundedDigits).

	split_list(Count, Digits, Prefix, Rest) :-
		(	Count =:= 0 ->
			Prefix = [],
			Rest = Digits
		;	Digits = [Digit| Digits1],
			Prefix = [Digit| Prefix1],
			Count1 is Count - 1,
			split_list(Count1, Digits1, Prefix1, Rest)
		).

	round_trips([Digit| Digits], Point, Magnitude) :-
		Exponent is Point - 1,
		number_codes(Exponent, ExponentCodes),
		(	Digits == [] ->
			Fraction = [0'0]
		;	Fraction = Digits
		),
		append_codes([Digit, 0'.| Fraction], [0'e| ExponentCodes], Codes),
		catch(number_codes(Candidate, Codes), _, fail),
		Candidate =:= Magnitude.

	ecmascript_number(Negative, Digits, Length, Point) -->
		(	{Negative == true} ->
			[0'-]
		;	[]
		),
		ecmascript_digits(Digits, Length, Point).

	ecmascript_digits(Digits, Length, Point) -->
		(	{Length =< Point, Point =< 21} ->
			codes(Digits), {Zeros is Point - Length}, zeros(Zeros)
		;	{0 < Point, Point =< 21} ->
			{split_list(Point, Digits, IntegerDigits, FractionDigits)},
			codes(IntegerDigits), [0'.], codes(FractionDigits)
		;	{-6 < Point, Point =< 0} ->
			{Zeros is -Point}, [0'0, 0'.], zeros(Zeros), codes(Digits)
		;	{Digits = [Digit| Rest], Exponent is Point - 1},
			[Digit],
			(	{Rest == []} ->
				[]
			;	[0'.], codes(Rest)
			),
			[0'e],
			(	{Exponent < 0} ->
				[0'-]
			;	[0'+]
			),
			{Magnitude is abs(Exponent), number_codes(Magnitude, ExponentCodes)},
			codes(ExponentCodes)
		).

	zeros(Count) -->
		(	{Count =:= 0} ->
			[]
		;	[0'0], {Count1 is Count - 1}, zeros(Count1)
		).

	append_codes([], Codes, Codes).
	append_codes([Code| Codes0], Codes1, [Code| Codes]) :-
		append_codes(Codes0, Codes1, Codes).

	lowercase_hex_digit(Value, Code) :-
		( 	Value < 10 ->
			Code is 0'0 + Value
		; 	Code is 0'a + Value - 10
		).

	codes([]) -->
		[].
	codes([Code| Codes]) -->
		[Code], codes(Codes).

	% auxiliary predicates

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

	is_hex(Code) :-
		(	0'0 =< Code, Code =< 0'9
		;	0'a =< Code, Code =< 0'f
		;	0'A =< Code, Code =< 0'F
		),
		!.

	control_character_code(Code) :-
		0 =< Code, Code =< 31.

	unicode_scalar_value(Code) :-
		(	0 =< Code, Code =< 0xD7FF ->
			true
		;	0xE000 =< Code, Code =< 0x10FFFF
		).

	hex_digit(Value, Code) :-
		( 	Value < 10 ->
			Code is 0'0 + Value
		; 	Code is 0'A + Value - 10
		).

:- end_object.


:- object(json(StringRepresentation),
	extends(json(curly, dash, StringRepresentation))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2022-11-14,
		comment is 'JSON parser and generator. Uses curly terms for parsed JSON objects and dashes for parsed JSON pairs.',
		parameters is [
			'StringRepresentation' - 'Text representation to be used when decoding JSON strings. Possible values are ``atom`` (default), ``chars``, and ``codes``.'
		]
	]).

:- end_object.


:- object(json,
	extends(json(curly, dash, atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura and Jacinto Dávila',
		date is 2022-11-14,
		comment is 'JSON parser and generator. Uses curly terms for parsed JSON objects, dashes for parsed JSON pairs, and atoms for parsed JSON strings.'
	]).

:- end_object.
