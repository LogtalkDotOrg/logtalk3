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


:- object(der).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'ASN.1 Distinguished Encoding Rules (DER) codec for common universal types and tagged values. Implements the schema-independent checks described in the library notes.'
	]).

	:- public(parse/2).
	:- mode(parse(@list(byte), -ground), one_or_error).
	:- info(parse/2, [
		comment is 'Decodes exactly one DER value. Returns character strings and times as code lists. Rejects trailing bytes.',
		argnames is ['Bytes', 'Term'],
		exceptions is [
			'``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Bytes`` is a list of bytes but not a single supported DER encoding' - domain_error(der_byte_sequence, 'Bytes')
		]
	]).

	:- public(parse/3).
	:- mode(parse(@list(byte), -ground, -list(byte)), one_or_error).
	:- info(parse/3, [
		comment is 'Decodes one DER value from the start of Bytes and returns the unconsumed byte list. Returns character strings and times as code lists.',
		argnames is ['Bytes', 'Term', 'Rest'],
		exceptions is [
			'``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Bytes`` is a list of bytes that does not start with a supported DER encoding' - domain_error(der_byte_sequence, 'Bytes')
		]
	]).

	:- public(generate/2).
	:- mode(generate(@ground, -list(byte)), one_or_error).
	:- info(generate/2, [
		comment is 'Encodes one ground ASN.1 value as a DER byte list. Character string and time arguments accept atoms or character code lists. SET OF elements are sorted by their complete encodings.',
		argnames is ['Term', 'Bytes'],
		exceptions is [
			'``Term`` is not ground' - instantiation_error,
			'``Term`` is ground but not a supported DER representation' - domain_error(der_term, 'Term')
		]
	]).

	:- uses(list, [
		append/3, last/2, length/2, member/2, memberchk/2, take/4
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	parse(Bytes, Term) :-
		context(Context),
		parse(Bytes, Value, Tail, Context),
		(	Tail == [] ->
			Term = Value
		;	domain_error(der_byte_sequence, Bytes)
		).

	parse(Bytes, Term, Rest) :-
		context(Context),
		parse(Bytes, Term, Rest, Context).

	parse(Bytes, Term, Rest, Context) :-
		check(list(byte), Bytes, Context),
		length(Bytes, Size),
		(	decode(Bytes, Size, Value, Tail, _) ->
			Term = Value,
			Rest = Tail
		;	throw(error(domain_error(der_byte_sequence, Bytes), Context))
		).

	generate(Term, Bytes) :-
		(	\+ ground(Term) ->
			instantiation_error
		;	encode(Term, Encoding, [], _) ->
			Bytes = Encoding
		;	domain_error(der_term, Term)
		).

	% Compute sizes while building the contents as difference lists.
	% A nested SEQUENCE need not copy each child for every enclosing tag.
	encode(Term, Bytes, Tail, Size) :-
		contents(Term, Flags, Number, Body, Tail, Count),
		identifier(Flags, Number, Bytes, AfterTag, TagSize),
		encode_length(Count, AfterTag, Body, LengthSize),
		Size is TagSize + LengthSize + Count.

	contents(sequence(Elements), 32, 16, Body, Tail, Count) :-
		!,
		encode_children(Elements, Body, Tail, Count).
	contents(set_of(Elements), 32, 17, Body, Tail, Count) :-
		!,
		encode_set(Elements, Pairs, Count),
		keysort(Pairs, Sorted),
		join_set(Sorted, Body, Tail).
	contents(tagged(Class, Number, Form), Flags, Number, Body, Tail, Count) :-
		!,
		tag_class(Class, Base),
		integer(Number), Number >= 0,
		(	Form = constructed(Elements) ->
			Flags is Base + 32,
			encode_children(Elements, Body, Tail, Count)
		;	Form = primitive(Data),
			valid(list(byte), Data),
			Flags = Base,
			length(Data, Count),
			append(Data, Tail, Body)
		).
	contents(Term, 0, Number, Body, Tail, Count) :-
		encode_primitive(Term, Number, Data),
		length(Data, Count),
		append(Data, Tail, Body).

	encode_children([], Tail, Tail, 0).
	encode_children([Term| Terms], Bytes, Tail, Count) :-
		encode(Term, Bytes, Next, Size),
		encode_children(Terms, Next, Tail, Remaining),
		Count is Size + Remaining.

	% keysort/2 preserves duplicate elements. A complete DER encoding
	% cannot be a proper prefix of another encoding.
	encode_set([], [], 0).
	encode_set([Term| Terms], [Bytes-Size| Pairs], Count) :-
		encode(Term, Bytes, [], Size),
		encode_set(Terms, Pairs, Remaining),
		Count is Size + Remaining.

	join_set([], Tail, Tail).
	join_set([Bytes-_| Pairs], Body, Tail) :-
		append(Bytes, Next, Body),
		join_set(Pairs, Next, Tail).

	tag_class(application, 64).
	tag_class(context, 128).
	tag_class(private, 192).

	identifier(Flags, Number, [First| Bytes], Tail, Size) :-
		(	Number < 31 ->
			First is Flags + Number,
			Bytes = Tail,
			Size = 1
		;	First is Flags + 31,
			base128(Number, Digits),
			length(Digits, N),
			Size is N + 1,
			append(Digits, Tail, Bytes)
		).

	encode_length(Count, [First| Bytes], Tail, Size) :-
		(	Count < 128 ->
			First = Count,
			Bytes = Tail,
			Size = 1
		;	unsigned_bytes(Count, [], Digits),
			length(Digits, N),
			N < 127,
			First is 128 + N,
			Size is N + 1,
			append(Digits, Tail, Bytes)
		).

	% pass the enclosing content length down to each child; never
	% allocate a list of a size taken from an unchecked length field
	decode([First| Bytes], Available, Term, Tail, Left) :-
		Available >= 2,
		Flags is First /\ 224,
		Low is First /\ 31,
		(	Low =:= 31 ->
			MaxDigits is Available - 2,
			read_base128(Bytes, MaxDigits, Number, AfterTag, Digits),
			Number >= 31,
			Remaining is Available - 1 - Digits
		;	Number = Low,
			AfterTag = Bytes,
			Remaining is Available - 1
		),
		read_length(AfterTag, Remaining, Count, Data, Left),
		decode_contents(Flags, Number, Data, Count, Term, Tail).

	read_length([First| Bytes], Available, Count, Data, Left) :-
		Available > 0,
		(	First < 128 ->
			Count = First,
			Data = Bytes,
			Left is Available - 1 - Count
		;	First > 128, First < 255,
			N is First - 128,
			N < Available,
			Bytes = [Leading| _], Leading > 0,
			Limit is Available - 1 - N,
			read_size(N, Bytes, 0, Limit, Count, Data),
			Count >= 128,
			Left is Limit - Count
		),
		Left >= 0.

	read_size(0, Bytes, Count, _, Count, Bytes) :-
		!.
	read_size(N, [Byte| Bytes], Acc, Limit, Count, Data) :-
		Byte =< Limit,
		Acc =< (Limit - Byte) // 256,
		Next is Acc * 256 + Byte,
		Remaining is N - 1,
		read_size(Remaining, Bytes, Next, Limit, Count, Data).

	decode_contents(0, Number, Data, Count, Term, Tail) :-
		take(Count, Data, Bytes, Tail),
		decode_primitive(Number, Bytes, Term).
	decode_contents(32, 16, Data, Count, sequence(Terms), Tail) :-
		decode_children(Count, Data, Terms, Tail).
	decode_contents(32, 17, Data, Count, set_of(Terms), Tail) :-
		decode_set(Count, Data, [], Terms, Tail).
	decode_contents(Flags, Number, Data, Count, tagged(Class, Number, Form), Tail) :-
		Base is Flags /\ 192,
		tag_class(Class, Base),
		(	Flags =:= Base ->
			Form = primitive(Bytes),
			take(Count, Data, Bytes, Tail)
		;	Form = constructed(Terms),
			decode_children(Count, Data, Terms, Tail)
		).

	decode_children(0, Tail, [], Tail) :-
		!.
	decode_children(Count, Data, [Term| Terms], Tail) :-
		decode(Data, Count, Term, Next, Left),
		decode_children(Left, Next, Terms, Tail).

	decode_set(0, Tail, _, [], Tail) :-
		!.
	decode_set(Count, Data, Previous, [Term| Terms], Tail) :-
		decode(Data, Count, Term, Next, Left),
		Size is Count - Left,
		take(Size, Data, Encoding, _),
		(	Previous == [] ->
			true
		;	Previous @=< Encoding
		),
		decode_set(Left, Next, Encoding, Terms, Tail).

	% universal primitive encodings. Keep strings as character codes
	% and opaque binary values as bytes, without interning input atoms
	encode_primitive(integer(N), 2, Bytes) :-
		!,
		integer(N), signed_bytes(N, Bytes).
	encode_primitive(integer_bytes(Bytes), 2, Bytes) :-
		!,
		valid(list(byte), Bytes), minimal_integer(Bytes).
	encode_primitive(unsigned_integer(Bytes), 2, Data) :-
		!,
		valid(list(byte), Bytes),
		Bytes = [_| _],
		strip_zeros(Bytes, Magnitude),
		positive_bytes(Magnitude, Data).
	encode_primitive(enumerated(N), 10, Bytes) :-
		!,
		integer(N), N >= 0, signed_bytes(N, Bytes).
	encode_primitive(oid([A,B| Arcs]), 6, Bytes) :-
		!,
		integer(A), A >= 0, A =< 2,
		integer(B), B >= 0,
		(	A =:= 2 ->
			true
		;	B < 40
		),
		accumulate(A, 40, B, First),
		encode_arcs([First| Arcs], Bytes).
	encode_primitive(relative_oid(Arcs), 13, Bytes) :-
		!,
		Arcs = [_| _],
		encode_arcs(Arcs, Bytes).
	encode_primitive(utf8_string(Text), 12, Bytes) :-
		!,
		text_codes(Text, Codes),
		utf_8::codes_to_bytes(Codes, Bytes).
	encode_primitive(Term, Number, Bytes) :-
		primitive(Number, Bytes, Term).

	decode_primitive(2, Bytes, Term) :-
		minimal_integer(Bytes),
		(	signed_value(Bytes, Value) ->
			Term = integer(Value)
		;	Term = integer_bytes(Bytes)
		).
	decode_primitive(10, Bytes, enumerated(N)) :-
		minimal_integer(Bytes),
		signed_value(Bytes, N), N >= 0.
	decode_primitive(6, Bytes, oid([A,B| Arcs])) :-
		read_base128(Bytes, unbounded, First, Rest, _),
		(	First < 40 ->
			A = 0, B = First
		;	First < 80 ->
			A = 1, B is First - 40
		;	A = 2, B is First - 80
		),
		decode_arcs(Rest, Arcs).
	decode_primitive(13, Bytes, relative_oid(Arcs)) :-
		Bytes = [_| _],
		decode_arcs(Bytes, Arcs).
	decode_primitive(12, Bytes, utf8_string(Codes)) :-
		utf_8::bytes_to_codes(Bytes, Codes).
	decode_primitive(Number, Bytes, Term) :-
		primitive(Number, Bytes, Term).

	primitive(1, [0], boolean(false)).
	primitive(1, [255], boolean(true)).
	primitive(3, [Unused| Bytes], bit_string(Unused, Bytes)) :-
		integer(Unused), Unused >= 0, Unused < 8,
		valid(list(byte), Bytes),
		(	Bytes == [] ->
			Unused =:= 0
		;	last(Bytes, Last),
			0 =:= Last /\ ((1 << Unused) - 1)
		).
	primitive(4, Bytes, octet_string(Bytes)) :-
		valid(list(byte), Bytes).
	primitive(5, [], null).
	primitive(18, Codes, numeric_string(Text)) :-
		text_codes(Text, Codes),
		valid_string(Codes, numeric).
	primitive(19, Codes, printable_string(Text)) :-
		text_codes(Text, Codes),
		valid_string(Codes, printable).
	primitive(22, Codes, ia5_string(Text)) :-
		text_codes(Text, Codes),
		valid_string(Codes, ia5).
	primitive(23, Codes, utc_time(Text)) :-
		text_codes(Text, Codes),
		Codes = [A,B| Rest],
		two_digits(A, B, Short),
		(	Short < 50 ->
			Year is 2000 + Short
		;	Year is 1900 + Short
		),
		date_time(Year, Rest, [90]).
	primitive(24, Codes, generalized_time(Text)) :-
		text_codes(Text, Codes),
		Codes = [A,B,C,D| Rest],
		two_digits(A, B, Century),
		two_digits(C, D, Short),
		Year is Century * 100 + Short,
		date_time(Year, Rest, Suffix),
		time_suffix(Suffix).
	primitive(26, Codes, visible_string(Text)) :-
		text_codes(Text, Codes),
		valid_string(Codes, visible).

	% Decoding always returns codes. Some backends also classify [] as an atom.
	text_codes(Text, Codes) :-
		(	Text \== [], atom(Text) ->
			atom_codes(Text, Codes)
		;	Codes = Text
		).

	% INTEGER uses the shortest signed two's-complement representation
	minimal_integer([_]) :-
		!.
	minimal_integer([A,B| _]) :-
		\+ (A =:= 0, B < 128),
		\+ (A =:= 255, B >= 128).

	strip_zeros([0,X| Xs], Bytes) :-
		!, strip_zeros([X| Xs], Bytes).
	strip_zeros(Bytes, Bytes).

	signed_bytes(N, Bytes) :-
		(	N >= 0 ->
			unsigned_bytes(N, [], Magnitude),
			positive_bytes(Magnitude, Bytes)
		;	Complement is -1 - N,
			unsigned_bytes(Complement, [], Magnitude),
			positive_bytes(Magnitude, Positive),
			complement(Positive, Bytes)
		).

	unsigned_bytes(N, Acc, Bytes) :-
		(	N < 256 ->
			Bytes = [N| Acc]
		;	Byte is N mod 256,
			Q is N // 256,
			unsigned_bytes(Q, [Byte| Acc], Bytes)
		).

	positive_bytes([First| Rest], Bytes) :-
		(	First >= 128 ->
			Bytes = [0,First| Rest]
		;	Bytes = [First| Rest]
		).

	complement([], []).
	complement([X| Xs], [Y| Ys]) :-
		Y is 255 - X,
		complement(Xs, Ys).

	signed_value([First| Rest], Value) :-
		(	First < 128 ->
			magnitude(Rest, First, Value)
		;	complement([First| Rest], Bytes),
			magnitude(Bytes, 0, Positive),
			Value is -1 - Positive
		).

	magnitude([], Value, Value).
	magnitude([Byte| Bytes], Acc, Value) :-
		accumulate(Acc, 256, Byte, Next),
		magnitude(Bytes, Next, Value).

	% fail before overflow on bounded backends; large INTEGER values
	% can still be passed around losslessly as signed integer_bytes/1
	:- if(current_prolog_flag(bounded, true)).
		accumulate(Acc, Base, Digit, Value) :-
			current_prolog_flag(max_integer, Max),
			Acc =< (Max - Digit) // Base,
			Value is Acc * Base + Digit.
	:- else.
		accumulate(Acc, Base, Digit, Value) :-
			Value is Acc * Base + Digit.
	:- endif.

	% OID subidentifiers and high tag numbers use big-endian groups
	% of seven bits; the initial combined OID arc can span many bytes
	encode_arcs([], []).
	encode_arcs([Arc| Arcs], Bytes) :-
		integer(Arc), Arc >= 0,
		base128(Arc, Digits),
		append(Digits, Tail, Bytes),
		encode_arcs(Arcs, Tail).

	decode_arcs([], []).
	decode_arcs([Byte| Bytes], [Arc| Arcs]) :-
		read_base128([Byte| Bytes], unbounded, Arc, Rest, _),
		decode_arcs(Rest, Arcs).

	base128(N, Bytes) :-
		Last is N mod 128,
		Q is N // 128,
		base128(Q, [Last], Bytes).

	base128(0, Bytes, Bytes) :-
		!.
	base128(N, Acc, Bytes) :-
		Byte is 128 + N mod 128,
		Q is N // 128,
		base128(Q, [Byte| Acc], Bytes).

	% OID contents are already isolated. For a high tag, reserve at
	% least one length byte inside the enclosing value.
	read_base128([Byte| Bytes], Limit, Value, Rest, Size) :-
		Byte =\= 128,
		read_digits([Byte| Bytes], Limit, 0, 0, Value, Rest, Size).

	read_digits([Byte| Bytes], Limit, Acc, N, Value, Rest, Size) :-
		N \== Limit,
		Digit is Byte mod 128,
		accumulate(Acc, 128, Digit, Next),
		Count is N + 1,
		(	Byte < 128 ->
			Value = Next, Rest = Bytes, Size = Count
		;	read_digits(Bytes, Limit, Next, Count, Value, Rest, Size)
		).

	valid_string([], _).
	valid_string([Code| Codes], Type) :-
		integer(Code),
		character(Type, Code),
		valid_string(Codes, Type).

	character(ia5, Code) :-
		Code >= 0, Code =< 127.
	character(visible, Code) :-
		Code >= 32, Code =< 126.
	character(numeric, Code) :-
		(	Code =:= 32 ->
			true
		;	digit(Code)
		).
	character(printable, Code) :-
		(	Code >= 65, Code =< 90 -> true
		;	Code >= 97, Code =< 122 -> true
		;	digit(Code) -> true
		;	memberchk(Code, [32,39,40,41,43,44,45,46,47,58,61,63])
		).

	% DER times use UTC, include seconds, and end with Z;
	% only GeneralizedTime can include fractional seconds
	date_time(Year, [A,B,C,D,E,F,G,H,I,J| Rest], Rest) :-
		two_digits(A, B, Month), Month >= 1, Month =< 12,
		two_digits(C, D, Day), Day >= 1,
		month_days(Month, Year, Days), Day =< Days,
		two_digits(E, F, Hour), Hour < 24,
		two_digits(G, H, Minute), Minute < 60,
		two_digits(I, J, Second), Second < 60.

	month_days(2, Year, Days) :-
		!,
		(	0 =:= Year mod 400 ->
			Days = 29
		;	0 =:= Year mod 4, 0 =\= Year mod 100 ->
			Days = 29
		;	Days = 28
		).
	month_days(Month, _, Days) :-
		(	member(Month, [4,6,9,11]) ->
			Days = 30
		;	Days = 31
		).

	time_suffix([90]) :-
		!.
	time_suffix([46| Digits]) :-
		fraction(Digits).

	fraction([Code, 90]) :-
		!,
		digit(Code),
		Code =\= 48.
	fraction([Code| Codes]) :-
		digit(Code),
		fraction(Codes).

	two_digits(A, B, N) :-
		digit(A), digit(B),
		N is (A - 48) * 10 + B - 48.

	digit(Code) :-
		integer(Code),
		48 =< Code, Code =< 57.

:- end_object.
