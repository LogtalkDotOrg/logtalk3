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


% derived from the "regular_expressions" library; XPath-specific changes are local

:- object(xpath_regex_engine(_Representation_),
	implements(regular_expression_protocol),
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'XPath-specific internal regex engine adapted from regular_expressions.',
		parameters is [
			'Representation' - '``atom``, ``chars``, or ``codes``; applies to patterns, subjects, and returned text.'
		]
	]).

	:- uses(list, [
		append/3, length/2, member/2
	]).

	matches(Pattern, Text) :-
		matches(Pattern, Text, []).

	matches(Pattern, Text, Options) :-
		context(Context),
		prepare(Pattern, Text, Expression, Codes, Count, Origin, Options, Context),
		initial_captures(Count, Captures),
		once(match(Expression, Codes, 0, Captures, _, [], _, Origin)).

	search(Pattern, Text, Start, Length, Captures) :-
		search(Pattern, Text, Start, Length, Captures, []).

	search(Pattern, Text, Start, Length, Captures, Options) :-
		context(Context),
		prepare(Pattern, Text, Expression, Codes, Count, Origin, Options, Context),
		once(search_codes(Expression, Codes, 0, Count, Start, End, RawCaptures, _, Origin)),
		Length is End - Start,
		convert_captures(RawCaptures, Captures).

	search_named(Pattern, Text, Start, Length, Captures, NamedCaptures) :-
		search_named(Pattern, Text, Start, Length, Captures, NamedCaptures, []).

	search_named(Pattern, Text, Start, Length, Captures, NamedCaptures, Options) :-
		context(Context),
		prepare(Pattern, Text, Expression, Codes, Count, Origin, Options, Context),
		once(search_codes(Expression, Codes, 0, Count, Start, End, RawCaptures, _, Origin)),
		Length is End - Start,
		convert_captures(RawCaptures, Captures),
		named_groups(Expression, Names),
		named_capture_values(Names, Captures, NamedCaptures).

	find_all(Pattern, Text, Matches) :-
		find_all(Pattern, Text, Matches, []).

	find_all(Pattern, Text, Matches, Options) :-
		context(Context),
		prepare(Pattern, Text, Expression, Codes, Count, Origin, Options, Context),
		find_all_codes(Expression, Codes, 0, Count, Matches, Origin).

	find_all_named(Pattern, Text, Matches) :-
		find_all_named(Pattern, Text, Matches, []).

	find_all_named(Pattern, Text, NamedMatches, Options) :-
		context(Context),
		prepare(Pattern, Text, Expression, Codes, Count, Origin, Options, Context),
		find_all_codes(Expression, Codes, 0, Count, Matches, Origin),
		named_groups(Expression, Names),
		named_match_values(Matches, Names, NamedMatches).

	split(Pattern, Text, Parts) :-
		split(Pattern, Text, Parts, []).

	split(Pattern, Text, Parts, Options) :-
		context(Context),
		prepare(Pattern, Text, Expression, Codes, Count, Origin, Options, Context),
		find_all_codes(Expression, Codes, 0, Count, Matches, Origin),
		split_matches(Matches, Codes, 0, Parts).

	replace(Pattern, Text, Replacement, Result) :-
		replace(Pattern, Text, Replacement, Result, []).

	replace(Pattern, Text, Replacement, Result, Options) :-
		context(Context),
		prepare(Pattern, Text, Expression, Codes, Count, Origin, Options, Context),
		text_codes(Replacement, ReplacementCodes, Context),
		find_all_codes(Expression, Codes, 0, Count, Matches, Origin),
		(	Matches == [] ->
			ResultCodes = Codes
		;	(	phrase(replacement_template(Template), ReplacementCodes) ->
				true
			;	throw(error(domain_error(replacement, Replacement), Context))
			),
			named_groups(Expression, Names),
			once(replace_matches(Matches, Codes, 0, Template, Names, ResultCodes, Context))
		),
		codes_text(ResultCodes, Result).

	prepare(Pattern, Text, Expression, Codes, Count, Origin, UserOptions, Context) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(dotall(DotAll), Options),
		^^option(case_insensitive(CaseInsensitive), Options),
		^^option(multiline(Multiline), Options),
		^^option(newline(DefaultNewline), Options),
		^^option(bsr(DefaultBsr), Options),
		text_codes(Pattern, PatternCodes, Context),
		text_codes(Text, Codes, Context),
		(	phrase(pattern(Tree, DefaultNewline, Newline, DefaultBsr, Bsr), PatternCodes),
			number_groups(Tree, NumberedExpression, 0, Count, flags(DotAll, CaseInsensitive, Multiline, Newline)),
			named_groups(NumberedExpression, Names),
			unique_group_names(Names),
			resolve_backreferences(NumberedExpression, ResolvedExpression, Names, Count),
			compile_lookbehinds(ResolvedExpression, Expression, ResolvedExpression) ->
			(	explicit_newline(Expression) ->
				Explicit = true
			;	Explicit = false
			),
			(	requires_subject_index(Expression) ->
				length(Codes, TextLength),
				build_suffix_index(TextLength, 0, Codes, _, Index)
			;	Index = none
			),
			Origin = origin(Codes, Newline, Explicit, Index, Bsr)
		;	throw(error(domain_error(regular_expression, Pattern), Context))
		).

	default_option(case_insensitive(false)).
	default_option(dotall(false)).
	default_option(multiline(false)).
	default_option(newline(lf)).
	default_option(bsr(unicode)).

	valid_option(case_insensitive(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(dotall(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(multiline(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(newline(Convention)) :-
		atom(Convention),
		newline_convention(Convention).
	valid_option(bsr(Convention)) :-
		once((Convention == unicode; Convention == anycrlf)).

	newline_convention(lf).
	newline_convention(cr).
	newline_convention(crlf).
	newline_convention(anycrlf).
	newline_convention(any).
	newline_convention(nul).

	text_codes(Text, _, Context) :-
		var(Text),
		throw(error(instantiation_error, Context)).
	text_codes(Text, Codes, Context) :-
		(	var(_Representation_) ->
			throw(error(instantiation_error, Context))
		;	_Representation_ == atom ->
			atom_codes(Text, Codes)
		;	_Representation_ == chars ->
			chars_to_codes(Text, Codes)
		;	_Representation_ == codes ->
			Text = Codes
		;	throw(error(domain_error(text_representation, _Representation_), Context))
		).

	codes_text(Codes, Text) :-
		(	_Representation_ == atom ->
			atom_codes(Text, Codes)
		;	_Representation_ == chars ->
			codes_to_chars(Codes, Text)
		;	Text = Codes
		).

	% PCRE2 permits newline and BSR settings at the start of a pattern.
	pattern(Expression, DefaultNewline, Newline, DefaultBsr, Bsr) -->
		pattern_prefixes(DefaultNewline, Newline, DefaultBsr, Bsr),
		expression(Expression).

	pattern_prefixes(_, Newline, CurrentBsr, Bsr) -->
		newline_prefix(Next),
		!,
		pattern_prefixes(Next, Newline, CurrentBsr, Bsr).
	pattern_prefixes(CurrentNewline, Newline, _, Bsr) -->
		bsr_prefix(Next),
		!,
		pattern_prefixes(CurrentNewline, Newline, Next, Bsr).
	pattern_prefixes(Newline, Newline, Bsr, Bsr) -->
		[].

	bsr_prefix(unicode) -->
		[0'(, 0'*, 0'B, 0'S, 0'R, 0'_, 0'U, 0'N, 0'I, 0'C, 0'O, 0'D, 0'E, 0')].
	bsr_prefix(anycrlf) -->
		[0'(, 0'*, 0'B, 0'S, 0'R, 0'_, 0'A, 0'N, 0'Y, 0'C, 0'R, 0'L, 0'F, 0')].

	newline_prefix(cr) -->
		[0'(, 0'*, 0'C, 0'R, 0')].
	newline_prefix(lf) -->
		[0'(, 0'*, 0'L, 0'F, 0')].
	newline_prefix(crlf) -->
		[0'(, 0'*, 0'C, 0'R, 0'L, 0'F, 0')].
	newline_prefix(anycrlf) -->
		[0'(, 0'*, 0'A, 0'N, 0'Y, 0'C, 0'R, 0'L, 0'F, 0')].
	newline_prefix(any) -->
		[0'(, 0'*, 0'A, 0'N, 0'Y, 0')].
	newline_prefix(nul) -->
		[0'(, 0'*, 0'N, 0'U, 0'L, 0')].

	expression(Expression) -->
		sequence(Sequence),
		alternatives(Sequence, Expression).

	alternatives(Left, Expression) -->
		[0'|],
		!,
		sequence(Right),
		alternatives(alt(Left, Right), Expression).
	alternatives(Left, Left) -->
		[].

	sequence(Expression) -->
		pieces(Pieces),
		{sequence_tree(Pieces, Expression)}.

	pieces([Piece| RemainingPieces]) -->
		piece(Piece),
		!,
		pieces(RemainingPieces).
	pieces([]) -->
		[].

	sequence_tree([], empty).
	sequence_tree([Piece| RemainingPieces], seq(Piece, Rest)) :-
		sequence_tree(RemainingPieces, Rest).

	piece(Expression) -->
		element(Element),
		quantifier(Element, Quantified),
		quantifier_mode(Quantified, Expression).

	quantifier_mode(rep(Element, Minimum, Maximum), lazy_rep(Element, Minimum, Maximum)) -->
		[0'?],
		!.
	quantifier_mode(rep(Element, Minimum, Maximum), possessive_rep(Element, Minimum, Maximum)) -->
		[0'+],
		!.
	quantifier_mode(Expression, Expression) -->
		[].

	quantifier(Element, rep(Element, 0, infinite)) -->
		[0'*],
		!.
	quantifier(Element, rep(Element, 1, infinite)) -->
		[0'+],
		!.
	quantifier(Element, rep(Element, 0, 1)) -->
		[0'?],
		!.
	quantifier(Element, rep(Element, Minimum, Maximum)) -->
		[0'{],
		!,
		count_natural(Minimum),
		bounds(Minimum, Maximum),
		[0'}].
	quantifier(Element, Element) -->
		[].

	bounds(Minimum, Minimum) -->
		[].
	bounds(_, infinite) -->
		[0',],
		[].
	bounds(Minimum, Maximum) -->
		[0',],
		count_natural(Maximum),
		{count_geq(Maximum, Minimum)}.

	count_natural(Number) -->
		natural_digits(Digits),
		{digits_count(Digits, Number)}.

	natural_digits([Digit| Digits]) -->
		digit(Digit),
		natural_digits_rest(Digits).

	natural_digits_rest([Digit| Digits]) -->
		digit(Digit),
		!,
		natural_digits_rest(Digits).
	natural_digits_rest([]) -->
		[].

	digits_count([0| Digits], Number) :-
		Digits \== [],
		!,
		digits_count(Digits, Number).
	digits_count(Digits, Number) :-
		length(Digits, Length),
		(	Length =< 3 ->
			small_digits(Digits, 0, Number)
		;	Number = big(Digits)
		).

	small_digits([], Number, Number).
	small_digits([Digit| Digits], Accumulator, Number) :-
		Next is Accumulator * 10 + Digit,
		small_digits(Digits, Next, Number).

	count_geq(big(First), big(Second)) :-
		!,
		length(First, LA),
		length(Second, LB),
		(	LA > LB ->
			true
		;	LA =:= LB,
			count_digits_geq(First, Second)
		).
	count_geq(big(_), _) :-
		!.
	count_geq(_, big(_)) :-
		!,
		fail.
	count_geq(First, Second) :-
		First >= Second.

	count_digits_geq([], []).
	count_digits_geq([First| _], [Second| _]) :-
		First > Second,
		!.
	count_digits_geq([First| FirstTail], [First| SecondTail]) :-
		count_digits_geq(FirstTail, SecondTail).

	count_positive(big(_)) :-
		!.
	count_positive(Number) :-
		Number > 0.

	count_decrement(big(Digits), Number) :-
		!,
		reverse_digits(Digits, Reversed),
		decrement_digits(Reversed, Result),
		reverse_digits(Result, Forward),
		digits_count(Forward, Number).
	count_decrement(Number, Next) :-
		Next is Number - 1.

	decrement_digits([0| Digits], [9| Remaining]) :-
		!,
		decrement_digits(Digits, Remaining).
	decrement_digits([Digit| Digits], [Next| Digits]) :-
		Next is Digit - 1.

	reverse_digits(Digits, Reversed) :-
		reverse_digits(Digits, [], Reversed).

	reverse_digits([], Accumulator, Accumulator).
	reverse_digits([Digit| Digits], Accumulator, Reversed) :-
		reverse_digits(Digits, [Digit| Accumulator], Reversed).

	natural(Number) -->
		digit(Digit),
		digits(Digit, Number).

	digits(Accumulator, Number) -->
		digit(Digit),
		!,
		{Next is Accumulator * 10 + Digit},
		digits(Next, Number).
	digits(Number, Number) -->
		[].

	digit(Digit) -->
		[Code],
		{	0'0 =< Code, Code =< 0'9,
			Digit is Code - 0'0
		}.

	capture_name(Name) -->
		[First],
		{name_start(First)},
		name_characters(Rest),
		{	Codes = [First| Rest],
			length(Codes, Length),
			Length =< 128,
			atom_codes(Name, Codes)
		}.

	name_characters([Code| Codes]) -->
		[Code],
		{name_character(Code)},
		!,
		name_characters(Codes).
	name_characters([]) -->
		[].

	name_start(Code) :-
		0'A =< Code,
		Code =< 0'Z.
	name_start(Code) :-
		0'a =< Code,
		Code =< 0'z.
	name_start(0'_).

	name_character(Code) :-
		name_start(Code),
		!.
	name_character(Code) :-
		0'0 =< Code,
		Code =< 0'9.

	element(lookbehind(positive, Expression)) -->
		[0'(, 0'?, 0'<, 0'=],
		!,
		expression(Expression),
		[0')].
	element(lookbehind(negative, Expression)) -->
		[0'(, 0'?, 0'<, 0'!],
		!,
		expression(Expression),
		[0')].
	element(named_group(Name, Expression)) -->
		[0'(, 0'?, 0'<],
		!,
		capture_name(Name),
		[0'>],
		expression(Expression),
		[0')].
	element(named_group(Name, Expression)) -->
		[0'(, 0'?, 0'P, 0'<],
		!,
		capture_name(Name),
		[0'>],
		expression(Expression),
		[0')].
	element(named_group(Name, Expression)) -->
		[0'(, 0'?, 39],
		!,
		capture_name(Name),
		[39],
		expression(Expression),
		[0')].
	element(lookahead(positive, Expression)) -->
		[0'(, 0'?, 0'=],
		!,
		expression(Expression),
		[0')].
	element(lookahead(negative, Expression)) -->
		[0'(, 0'?, 0'!],
		!,
		expression(Expression),
		[0')].
	element(ScopedExpression) -->
		[0'(, 0'?],
		scoped_modifiers(Modifiers),
		[0':],
		!,
		expression(Expression),
		[0')],
		{scoped_expression(Modifiers, Expression, ScopedExpression)}.
	element(Expression) -->
		[0'(, 0'?, 0':],
		!,
		expression(Expression),
		[0')].
	element(group(Expression)) -->
		[0'(],
		!,
		expression(Expression),
		[0')].
	element(any) -->
		[0'.],
		!.
	element(bos) -->
		[0'^],
		!.
	element(eos) -->
		[0'$],
		!.
	element(set(negative, Items)) -->
		[0'[, 0'^],
		!,
		set_items(Items),
		[0']].
	element(set(positive, Items)) -->
		[0'[],
		!,
		set_items(Items),
		[0']].
	element(backreference(Reference)) -->
		[0'\\, 0'g, 0'{],
		!,
		backreference_identifier(Reference),
		[0'}].
	element(newline_escape) -->
		[0'\\, 0'R],
		!.
	element(word_boundary(Polarity)) -->
		[0'\\, Code],
		{word_boundary_polarity(Code, Polarity)},
		!.
	element(set(positive, [Property])) -->
		unicode_property_escape(Property),
		!.
	element(char(Code)) -->
		explicit_character_code(Code),
		!.
	element(Expression) -->
		[0'\\],
		!,
		[Code],
		{escaped_element(Code, Expression)}.
	element(char(Code)) -->
		[Code],
		{\+ meta(Code)}.

	scoped_modifiers([modifier(Code, true)| Modifiers]) -->
		[Code],
		{scoped_modifier(Code)},
		!,
		scoped_enabled_modifiers(Modifiers).
	scoped_modifiers(Modifiers) -->
		[0'-],
		scoped_disabled_modifiers(Modifiers).

	scoped_enabled_modifiers([modifier(Code, true)| Modifiers]) -->
		[Code],
		{scoped_modifier(Code)},
		!,
		scoped_enabled_modifiers(Modifiers).
	scoped_enabled_modifiers(Modifiers) -->
		[0'-],
		!,
		scoped_disabled_modifiers(Modifiers).
	scoped_enabled_modifiers([]) -->
		[].

	scoped_disabled_modifiers([modifier(Code, false)| Modifiers]) -->
		[Code],
		{scoped_modifier(Code)},
		!,
		scoped_disabled_modifiers(Modifiers).
	scoped_disabled_modifiers([]) -->
		[].

	scoped_modifier(0'i).
	scoped_modifier(0'm).
	scoped_modifier(0's).

	scoped_expression([], Expression, Expression).
	scoped_expression([modifier(Code, Enabled)| Modifiers], Expression, ScopedExpression) :-
		scoped_expression(Modifiers, Expression, InnerExpression),
		scoped_expression(Code, Enabled, InnerExpression, ScopedExpression).

	scoped_expression(0'i, true,  Expression, caseless(Expression)).
	scoped_expression(0'i, false, Expression, caseless_off(Expression)).
	scoped_expression(0'm, true,  Expression, multiline(Expression)).
	scoped_expression(0'm, false, Expression, multiline_off(Expression)).
	scoped_expression(0's, true,  Expression, dotall(Expression)).
	scoped_expression(0's, false, Expression, dotall_off(Expression)).

	backreference_identifier(Reference) -->
		backreference_number(Reference),
		!.
	backreference_identifier(named(Name)) -->
		capture_name(Name).

	backreference_number(relative(Offset)) -->
		[0'-],
		!,
		natural(Magnitude),
		{Magnitude > 0, Offset is -Magnitude}.
	backreference_number(relative(Offset)) -->
		[0'+],
		!,
		natural(Offset),
		{Offset > 0}.
	backreference_number(absolute(Number)) -->
		natural(Number),
		{Number > 0}.

	% Only braced octal and hexadecimal character-code escapes are accepted.
	explicit_character_code(Code) -->
		[0'\\, Escape, 0'{],
		{character_code_base(Escape, Base)},
		!,
		base_number(Base, Code),
		[0'}],
		{valid_character_code(Code)}.

	character_code_base(0'o, 8).
	character_code_base(0'x, 16).

	base_number(Base, Number) -->
		base_digit(Base, Digit),
		base_digits(Base, Digit, Number).

	base_digits(Base, Accumulator, Number) -->
		base_digit(Base, Digit),
		!,
		{Next is Accumulator * Base + Digit, Next =< 1114111},
		base_digits(Base, Next, Number).
	base_digits(_, Number, Number) -->
		[].

	base_digit(Base, Digit) -->
		[Code],
		{hexadecimal_digit(Code, Digit), Digit < Base}.

	hexadecimal_digit(Code, Digit) :-
		0'0 =< Code,
		Code =< 0'9,
		!,
		Digit is Code - 0'0.
	hexadecimal_digit(Code, Digit) :-
		0'a =< Code,
		Code =< 0'f,
		!,
		Digit is Code - 0'a + 10.
	hexadecimal_digit(Code, Digit) :-
		0'A =< Code,
		Code =< 0'F,
		Digit is Code - 0'A + 10.

	valid_character_code(Code) :-
		Code =< 1114111,
		catch(char_code(_, Code), _, fail).

	meta(0'|).
	meta(0')).
	meta(0'*).
	meta(0'+).
	meta(0'?).
	meta(0'{).
	meta(0'}).
	meta(0']).

	escapable(Code) :-
		meta(Code),
		!.
	escapable(0'^).
	escapable(0'$).
	escapable(0'.).
	escapable(0'[).
	escapable(0'\\).

	escaped_element(Code, set(Polarity, [class(Name)])) :-
		shorthand(Code, Polarity, Name),
		!.
	escaped_element(0'A, absolute_start) :-
		!.
	escaped_element(0'z, absolute_end) :-
		!.
	escaped_element(0'Z, absolute_end_before_newline) :-
		!.
	escaped_element(Code, char(CharacterCode)) :-
		escaped_control(Code, CharacterCode),
		!.
	escaped_element(Code, char(Code)) :-
		escapable(Code).

	escaped_control(0'a, 7).
	escaped_control(0'e, 27).
	escaped_control(0'f, 12).
	escaped_control(0'n, 10).
	escaped_control(0'r, 13).
	escaped_control(0't, 9).

	shorthand(0'd, positive, digit).
	shorthand(0'D, negative, digit).
	shorthand(0'w, positive, word).
	shorthand(0'W, negative, word).
	shorthand(0's, positive, space).
	shorthand(0'S, negative, space).
	shorthand(0'h, positive, horizontal_space).
	shorthand(0'H, negative, horizontal_space).
	shorthand(0'v, positive, vertical_space).
	shorthand(0'V, negative, vertical_space).

	word_boundary_polarity(0'b, positive).
	word_boundary_polarity(0'B, negative).

	unicode_property_escape(unicode_category(Polarity, Category)) -->
		[0'\\, Escape],
		{unicode_property_polarity(Escape, Polarity)},
		!,
		[0'{],
		unicode_category_name(Category),
		[0'}].

	unicode_property_polarity(0'p, positive).
	unicode_property_polarity(0'P, negative).

	unicode_category_name(Category) -->
		[First],
		{ascii_lower(First, LowerFirst)},
		unicode_category_name_tail(LowerFirst, Category).

	unicode_category_name_tail(First, Category) -->
		[Second],
		{	ascii_lower(Second, LowerSecond),
			atom_codes(Category, [First, LowerSecond]),
			valid_unicode_category(Category)
		},
		!.
	unicode_category_name_tail(First, Category) -->
		{atom_codes(Category, [First]), valid_unicode_category(Category)}.

	valid_unicode_category(c).
	valid_unicode_category(cc).
	valid_unicode_category(cf).
	valid_unicode_category(cn).
	valid_unicode_category(co).
	valid_unicode_category(cs).
	valid_unicode_category(l).
	valid_unicode_category(lc).
	valid_unicode_category(ll).
	valid_unicode_category(lm).
	valid_unicode_category(lo).
	valid_unicode_category(lt).
	valid_unicode_category(lu).
	valid_unicode_category(m).
	valid_unicode_category(mc).
	valid_unicode_category(me).
	valid_unicode_category(mn).
	valid_unicode_category(n).
	valid_unicode_category(nd).
	valid_unicode_category(nl).
	valid_unicode_category(no).
	valid_unicode_category(p).
	valid_unicode_category(pc).
	valid_unicode_category(pd).
	valid_unicode_category(pe).
	valid_unicode_category(pf).
	valid_unicode_category(pi).
	valid_unicode_category(po).
	valid_unicode_category(ps).
	valid_unicode_category(s).
	valid_unicode_category(sc).
	valid_unicode_category(sk).
	valid_unicode_category(sm).
	valid_unicode_category(so).
	valid_unicode_category(z).
	valid_unicode_category(zl).
	valid_unicode_category(zp).
	valid_unicode_category(zs).

	set_items([Item| Items]) -->
		set_first_item(Item),
		set_rest(Item, Items).

	% A closing bracket or hyphen can start a class and can also start a range.
	set_first_item(Item) -->
		[0']],
		!,
		set_range_or_char(0'], Item).
	set_first_item(Item) -->
		[0'-],
		!,
		set_range_or_char(0'-, Item).
	set_first_item(Item) -->
		set_item(Item).

	set_rest(Previous, [Item| Items]) -->
		set_following_item(Previous, Item),
		!,
		set_rest(Item, Items).
	set_rest(_, []) -->
		[].

	% A hyphen immediately after a range can be a literal or a new range start.
	set_following_item(range(_, _), Item) -->
		[0'-],
		!,
		set_range_or_char(0'-, Item).
	set_following_item(_, char(0'-)) -->
		[0'-],
		set_closing_bracket_ahead,
		!.
	set_following_item(_, Item) -->
		set_item(Item).

	set_closing_bracket_ahead, [0']] -->
		[0']].

	set_item(class(negative, Name)) -->
		[0'[, 0':, 0'^],
		!,
		class_name(Name),
		[0':, 0']].
	set_item(class(Name)) -->
		[0'[, 0':],
		!,
		class_name(Name),
		[0':, 0']].
	set_item(Property) -->
		unicode_property_escape(Property),
		!.
	set_item(shorthand(Polarity, Name)) -->
		[0'\\, Code],
		{shorthand(Code, Polarity, Name)},
		!.
	set_item(range(FirstCode, LastCode)) -->
		set_char(FirstCode),
		[0'-],
		set_range_end(LastCode),
		{FirstCode =< LastCode},
		!.
	set_item(char(FirstCode)) -->
		set_char(FirstCode).

	set_range_or_char(FirstCode, range(FirstCode, LastCode)) -->
		[0'-],
		set_range_end(LastCode),
		{FirstCode =< LastCode},
		!.
	set_range_or_char(Code, char(Code)) -->
		[].

	set_range_end(0'-) -->
		[0'-],
		!.
	set_range_end(Code) -->
		set_char(Code).

	set_char(Code) -->
		explicit_character_code(Code),
		!.
	set_char(Code) -->
		[0'\\],
		!,
		[Escape],
		{\+ shorthand(Escape, _, _), \+ character_code_base(Escape, _), \+ unicode_property_polarity(Escape, _), escaped_set_char(Escape, Code)}.
	set_char(Code) -->
		[Code],
		{Code =\= 0'], Code =\= 0'-}.

	escaped_set_char(0'b, 8) :-
		!.
	escaped_set_char(Escape, Code) :-
		escaped_control(Escape, Code),
		!.
	escaped_set_char(Code, Code) :-
		\+ ascii_alphanumeric(Code).

	ascii_alphanumeric(Code) :-
		0'0 =< Code,
		Code =< 0'9.
	ascii_alphanumeric(Code) :-
		0'A =< Code,
		Code =< 0'Z.
	ascii_alphanumeric(Code) :-
		0'a =< Code,
		Code =< 0'z.

	class_name(Name) -->
		class_name_codes(Codes),
		{atom_codes(Name, Codes), posix_class(Name)}.

	class_name_codes([Code| Codes]) -->
		[Code],
		{Code >= 0'a, Code =< 0'z},
		!,
		class_name_codes(Codes).
	class_name_codes([]) -->
		[].

	posix_class(alnum).
	posix_class(alpha).
	posix_class(ascii).
	posix_class(blank).
	posix_class(cntrl).
	posix_class(digit).
	posix_class(graph).
	posix_class(lower).
	posix_class(print).
	posix_class(punct).
	posix_class(space).
	posix_class(upper).
	posix_class(word).
	posix_class(xdigit).

	number_groups(dotall(Expression), NumberedExpression, InitialCount, Count, flags(_, CaseInsensitive, Multiline, Newline)) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, flags(true, CaseInsensitive, Multiline, Newline)).
	number_groups(dotall_off(Expression), NumberedExpression, InitialCount, Count, flags(_, CaseInsensitive, Multiline, Newline)) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, flags(false, CaseInsensitive, Multiline, Newline)).
	number_groups(caseless(Expression), NumberedExpression, InitialCount, Count, flags(DotAll, _, Multiline, Newline)) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, flags(DotAll, true, Multiline, Newline)).
	number_groups(caseless_off(Expression), NumberedExpression, InitialCount, Count, flags(DotAll, _, Multiline, Newline)) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, flags(DotAll, false, Multiline, Newline)).
	number_groups(multiline(Expression), NumberedExpression, InitialCount, Count, flags(DotAll, CaseInsensitive, _, Newline)) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, flags(DotAll, CaseInsensitive, true, Newline)).
	number_groups(multiline_off(Expression), NumberedExpression, InitialCount, Count, flags(DotAll, CaseInsensitive, _, Newline)) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, flags(DotAll, CaseInsensitive, false, Newline)).
	number_groups(bos, line_start(Newline), Count, Count, flags(_, _, true, Newline)) :-
		!.
	number_groups(eos, line_end(Newline), Count, Count, flags(_, _, true, Newline)) :-
		!.
	number_groups(eos, subject_end(Newline), Count, Count, flags(_, _, false, Newline)) :-
		!.
	number_groups(absolute_start, bos, Count, Count, _) :-
		!.
	number_groups(absolute_end_before_newline, subject_end(Newline), Count, Count, flags(_, _, _, Newline)) :-
		!.
	number_groups(any, any_dotall, Count, Count, flags(true, _, _, _)) :-
		!.
	number_groups(any, any_newline(Newline), Count, Count, flags(false, _, _, Newline)) :-
		!.
	number_groups(char(Code), char_caseless(Code), Count, Count, flags(_, true, _, _)) :-
		!.
	number_groups(set(Polarity, Items), set_caseless(Polarity, CaselessItems), Count, Count, flags(_, true, _, _)) :-
		!,
		CaselessItems = Items.
	number_groups(backreference(relative(Offset)), backreference(absolute(Number), CaseInsensitive), Count, Count, flags(_, CaseInsensitive, _, _)) :-
		!,
		(	Offset > 0 ->
			Number is Count + Offset
		;	Number is Count + Offset + 1
		),
		Number > 0.
	number_groups(backreference(Reference), backreference(Reference, CaseInsensitive), Count, Count, flags(_, CaseInsensitive, _, _)) :-
		!.
	number_groups(named_group(Name, Expression), named_group(Name, Count, NumberedExpression), InitialCount, FinalCount, Mode) :-
		!,
		Count is InitialCount + 1,
		number_groups(Expression, NumberedExpression, Count, FinalCount, Mode).
	number_groups(group(Expression), group(Count, NumberedExpression), InitialCount, FinalCount, Mode) :-
		!,
		Count is InitialCount + 1,
		number_groups(Expression, NumberedExpression, Count, FinalCount, Mode).
	number_groups(lookahead(Polarity, Expression), lookahead(Polarity, NumberedExpression), InitialCount, Count, Mode) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, Mode).
	number_groups(lookbehind(Polarity, Expression), lookbehind(Polarity, NumberedExpression), InitialCount, Count, Mode) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, Mode).
	number_groups(seq(LeftExpression, RightExpression), seq(NumberedLeft, NumberedRight), InitialCount, Count, Mode) :-
		!,
		number_groups(LeftExpression, NumberedLeft, InitialCount, IntermediateCount, Mode),
		number_groups(RightExpression, NumberedRight, IntermediateCount, Count, Mode).
	number_groups(alt(LeftExpression, RightExpression), alt(NumberedLeft, NumberedRight), InitialCount, Count, Mode) :-
		!,
		number_groups(LeftExpression, NumberedLeft, InitialCount, IntermediateCount, Mode),
		number_groups(RightExpression, NumberedRight, IntermediateCount, Count, Mode).
	number_groups(rep(Expression, Minimum, Maximum), rep(NumberedExpression, Minimum, Maximum), InitialCount, Count, Mode) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, Mode).
	number_groups(lazy_rep(Expression, Minimum, Maximum), lazy_rep(NumberedExpression, Minimum, Maximum), InitialCount, Count, Mode) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, Mode).
	number_groups(possessive_rep(Expression, Minimum, Maximum), possessive_rep(NumberedExpression, Minimum, Maximum), InitialCount, Count, Mode) :-
		!,
		number_groups(Expression, NumberedExpression, InitialCount, Count, Mode).
	number_groups(Expression, Expression, Count, Count, _).

	caseless_set_items([], []).
	caseless_set_items([unicode_category(Polarity, Category)| Items], [unicode_category(Polarity, CaselessCategory)| CaselessItems]) :-
		!,
		(	(Category == lu; Category == ll; Category == lt) ->
			CaselessCategory = lc
		;	CaselessCategory = Category
		),
		caseless_set_items(Items, CaselessItems).
	caseless_set_items([class(negative, Name)| Items], [class(negative, CaselessName)| CaselessItems]) :-
		!,
		(	(Name == lower; Name == upper) ->
			CaselessName = alpha
		;	CaselessName = Name
		),
		caseless_set_items(Items, CaselessItems).
	caseless_set_items([Item| Items], [Item| CaselessItems]) :-
		caseless_set_items(Items, CaselessItems).

	% Names and forward references can only be checked after numbering all groups.
	resolve_backreferences(backreference(absolute(Number), Case), backreference(Number, Case), _, Count) :-
		!,
		0 < Number,
		Number =< Count.
	resolve_backreferences(backreference(named(Name), Case), backreference(Number, Case), Names, _) :-
		!,
		group_name_number(Name, Names, Number).
	resolve_backreferences(named_group(Name, Number, Expression), named_group(Name, Number, Resolved), Names, Count) :-
		!,
		resolve_backreferences(Expression, Resolved, Names, Count).
	resolve_backreferences(group(Number, Expression), group(Number, Resolved), Names, Count) :-
		!,
		resolve_backreferences(Expression, Resolved, Names, Count).
	resolve_backreferences(lookahead(Polarity, Expression), lookahead(Polarity, Resolved), Names, Count) :-
		!,
		resolve_backreferences(Expression, Resolved, Names, Count).
	resolve_backreferences(lookbehind(Polarity, Expression), lookbehind(Polarity, Resolved), Names, Count) :-
		!,
		resolve_backreferences(Expression, Resolved, Names, Count).
	resolve_backreferences(seq(Left, Right), seq(ResolvedLeft, ResolvedRight), Names, Count) :-
		!,
		resolve_backreferences(Left, ResolvedLeft, Names, Count),
		resolve_backreferences(Right, ResolvedRight, Names, Count).
	resolve_backreferences(alt(Left, Right), alt(ResolvedLeft, ResolvedRight), Names, Count) :-
		!,
		resolve_backreferences(Left, ResolvedLeft, Names, Count),
		resolve_backreferences(Right, ResolvedRight, Names, Count).
	resolve_backreferences(rep(Expression, Minimum, Maximum), rep(Resolved, Minimum, Maximum), Names, Count) :-
		!,
		resolve_backreferences(Expression, Resolved, Names, Count).
	resolve_backreferences(lazy_rep(Expression, Minimum, Maximum), lazy_rep(Resolved, Minimum, Maximum), Names, Count) :-
		!,
		resolve_backreferences(Expression, Resolved, Names, Count).
	resolve_backreferences(possessive_rep(Expression, Minimum, Maximum), possessive_rep(Resolved, Minimum, Maximum), Names, Count) :-
		!,
		resolve_backreferences(Expression, Resolved, Names, Count).
	resolve_backreferences(Expression, Expression, _, _).

	% Compile each lookbehind after resolving references, so its possible
	% lengths can include the lengths of referenced capture groups.
	compile_lookbehinds(Expression, Compiled, Root) :-
		compile_lookbehinds(Expression, Compiled, Root, []).

	compile_lookbehinds(lookbehind(Polarity, Expression), lookbehind(Polarity, Compiled, Branches), Root, Open) :-
		!,
		compile_lookbehinds(Expression, Compiled, Root, Open),
		lookbehind_branches(Compiled, Root, Open, Branches, []),
		valid_lookbehind_lengths(Branches).
	compile_lookbehinds(named_group(Name, Number, Expression), named_group(Name, Number, Compiled), Root, Open) :-
		!,
		compile_lookbehinds(Expression, Compiled, Root, [Number| Open]).
	compile_lookbehinds(group(Number, Expression), group(Number, Compiled), Root, Open) :-
		!,
		compile_lookbehinds(Expression, Compiled, Root, [Number| Open]).
	compile_lookbehinds(lookahead(Polarity, Expression), lookahead(Polarity, Compiled), Root, Open) :-
		!,
		compile_lookbehinds(Expression, Compiled, Root, Open).
	compile_lookbehinds(seq(Left, Right), seq(CompiledLeft, CompiledRight), Root, Open) :-
		!,
		compile_lookbehinds(Left, CompiledLeft, Root, Open),
		compile_lookbehinds(Right, CompiledRight, Root, Open).
	compile_lookbehinds(alt(Left, Right), alt(CompiledLeft, CompiledRight), Root, Open) :-
		!,
		compile_lookbehinds(Left, CompiledLeft, Root, Open),
		compile_lookbehinds(Right, CompiledRight, Root, Open).
	compile_lookbehinds(rep(Expression, Minimum, Maximum), rep(Compiled, Minimum, Maximum), Root, Open) :-
		!,
		compile_lookbehinds(Expression, Compiled, Root, Open).
	compile_lookbehinds(lazy_rep(Expression, Minimum, Maximum), lazy_rep(Compiled, Minimum, Maximum), Root, Open) :-
		!,
		compile_lookbehinds(Expression, Compiled, Root, Open).
	compile_lookbehinds(possessive_rep(Expression, Minimum, Maximum), possessive_rep(Compiled, Minimum, Maximum), Root, Open) :-
		!,
		compile_lookbehinds(Expression, Compiled, Root, Open).
	compile_lookbehinds(Expression, Expression, _, _).

	lookbehind_branches(alt(Left, Right), Root, Open, Branches, Tail) :-
		!,
		lookbehind_branches(Left, Root, Open, Branches, Middle),
		lookbehind_branches(Right, Root, Open, Middle, Tail).
	lookbehind_branches(Expression, Root, Open, [branch(Expression, Minimum, Maximum)| Tail], Tail) :-
		expression_lengths(Expression, Root, Open, Minimum, Maximum).

	valid_lookbehind_lengths(Branches) :-
		(	variable_lookbehind_branch(Branches) ->
			Limit = 255
		;	Limit = 65535
		),
		lookbehind_lengths_within(Branches, Limit).

	variable_lookbehind_branch([branch(_, Minimum, Maximum)| _]) :-
		Minimum =\= Maximum,
		!.
	variable_lookbehind_branch([_| Branches]) :-
		variable_lookbehind_branch(Branches).

	lookbehind_lengths_within([], _).
	lookbehind_lengths_within([branch(_, _, Maximum)| Branches], Limit) :-
		Maximum =< Limit,
		lookbehind_lengths_within(Branches, Limit).

	expression_lengths(empty, _, _, 0, 0).
	expression_lengths(char(_), _, _, 1, 1).
	expression_lengths(char_caseless(_), _, _, 1, 1).
	expression_lengths(any_dotall, _, _, 1, 1).
	expression_lengths(any_newline(_), _, _, 1, 1).
	expression_lengths(newline_escape, _, _, 1, 2).
	expression_lengths(set(_, _), _, _, 1, 1).
	expression_lengths(set_caseless(_, _), _, _, 1, 1).
	expression_lengths(bos, _, _, 0, 0).
	expression_lengths(absolute_end, _, _, 0, 0).
	expression_lengths(subject_end(_), _, _, 0, 0).
	expression_lengths(line_start(_), _, _, 0, 0).
	expression_lengths(line_end(_), _, _, 0, 0).
	expression_lengths(word_boundary(_), _, _, 0, 0).
	expression_lengths(lookahead(_, _), _, _, 0, 0).
	expression_lengths(lookbehind(_, _, _), _, _, 0, 0).
	expression_lengths(lookbehind(_, _), _, _, 0, 0).
	expression_lengths(group(_, Expression), Root, Seen, Minimum, Maximum) :-
		expression_lengths(Expression, Root, Seen, Minimum, Maximum).
	expression_lengths(named_group(_, _, Expression), Root, Seen, Minimum, Maximum) :-
		expression_lengths(Expression, Root, Seen, Minimum, Maximum).
	expression_lengths(backreference(Number, _), Root, Seen, Minimum, Maximum) :-
		\+ member(Number, Seen),
		once(capture_expression(Root, Number, Expression)),
		expression_lengths(Expression, Root, [Number| Seen], Minimum, Maximum).
	expression_lengths(seq(Left, Right), Root, Seen, Minimum, Maximum) :-
		expression_lengths(Left, Root, Seen, LeftMin, LeftMax),
		expression_lengths(Right, Root, Seen, RightMin, RightMax),
		Minimum is LeftMin + RightMin,
		Maximum is LeftMax + RightMax.
	expression_lengths(alt(Left, Right), Root, Seen, Minimum, Maximum) :-
		expression_lengths(Left, Root, Seen, LeftMin, LeftMax),
		expression_lengths(Right, Root, Seen, RightMin, RightMax),
		Minimum is min(LeftMin, RightMin),
		Maximum is max(LeftMax, RightMax).
	expression_lengths(rep(Expression, RepeatMin, RepeatMax), Root, Seen, Minimum, Maximum) :-
		repetition_lengths(Expression, RepeatMin, RepeatMax, Root, Seen, Minimum, Maximum).
	expression_lengths(lazy_rep(Expression, RepeatMin, RepeatMax), Root, Seen, Minimum, Maximum) :-
		repetition_lengths(Expression, RepeatMin, RepeatMax, Root, Seen, Minimum, Maximum).
	expression_lengths(possessive_rep(Expression, RepeatMin, RepeatMax), Root, Seen, Minimum, Maximum) :-
		repetition_lengths(Expression, RepeatMin, RepeatMax, Root, Seen, Minimum, Maximum).

	repetition_lengths(Expression, RepeatMin, RepeatMax, Root, Seen, Minimum, Maximum) :-
		expression_lengths(Expression, Root, Seen, ItemMin, ItemMax),
		Minimum is RepeatMin * ItemMin,
		(	RepeatMax == infinite ->
			ItemMax =:= 0,
			Maximum = 0
		;	Maximum is RepeatMax * ItemMax
		).

	capture_expression(group(Number, Expression), Wanted, Found) :-
		(	Number == Wanted ->
			Found = Expression
		;	capture_expression(Expression, Wanted, Found)
		).
	capture_expression(named_group(_, Number, Expression), Wanted, Found) :-
		(	Number == Wanted ->
			Found = Expression
		;	capture_expression(Expression, Wanted, Found)
		).
	capture_expression(lookahead(_, Expression), Wanted, Found) :-
		capture_expression(Expression, Wanted, Found).
	capture_expression(lookbehind(_, Expression), Wanted, Found) :-
		capture_expression(Expression, Wanted, Found).
	capture_expression(seq(Left, _), Wanted, Found) :-
		capture_expression(Left, Wanted, Found).
	capture_expression(seq(_, Right), Wanted, Found) :-
		capture_expression(Right, Wanted, Found).
	capture_expression(alt(Left, _), Wanted, Found) :-
		capture_expression(Left, Wanted, Found).
	capture_expression(alt(_, Right), Wanted, Found) :-
		capture_expression(Right, Wanted, Found).
	capture_expression(rep(Expression, _, _), Wanted, Found) :-
		capture_expression(Expression, Wanted, Found).
	capture_expression(lazy_rep(Expression, _, _), Wanted, Found) :-
		capture_expression(Expression, Wanted, Found).
	capture_expression(possessive_rep(Expression, _, _), Wanted, Found) :-
		capture_expression(Expression, Wanted, Found).

	requires_subject_index(word_boundary(_)).
	requires_subject_index(lookbehind(_, _, _)).
	requires_subject_index(group(_, Expression)) :-
		requires_subject_index(Expression).
	requires_subject_index(named_group(_, _, Expression)) :-
		requires_subject_index(Expression).
	requires_subject_index(lookahead(_, Expression)) :-
		requires_subject_index(Expression).
	requires_subject_index(seq(Left, _)) :-
		requires_subject_index(Left).
	requires_subject_index(seq(_, Right)) :-
		requires_subject_index(Right).
	requires_subject_index(alt(Left, _)) :-
		requires_subject_index(Left).
	requires_subject_index(alt(_, Right)) :-
		requires_subject_index(Right).
	requires_subject_index(rep(Expression, _, _)) :-
		requires_subject_index(Expression).
	requires_subject_index(lazy_rep(Expression, _, _)) :-
		requires_subject_index(Expression).
	requires_subject_index(possessive_rep(Expression, _, _)) :-
		requires_subject_index(Expression).

	% Index subject suffixes for lookbehind and word-boundary assertions.
	build_suffix_index(0, _, Codes, Codes, empty) :-
		!.
	build_suffix_index(Count, Start, Codes, Rest, node(Position, Suffix, Left, Right)) :-
		LeftCount is Count // 2,
		RightCount is Count - LeftCount - 1,
		Position is Start + LeftCount,
		build_suffix_index(LeftCount, Start, Codes, Suffix, Left),
		Suffix = [_| Next],
		NextPosition is Position + 1,
		build_suffix_index(RightCount, NextPosition, Next, Rest, Right).

	indexed_suffix(node(Position, Suffix, Left, Right), Target, Result) :-
		(	Target =:= Position ->
			Result = Suffix
		;	Target < Position ->
			indexed_suffix(Left, Target, Result)
		;	indexed_suffix(Right, Target, Result)
		).

	named_groups(Expression, Names) :-
		named_groups(Expression, Names, []).

	named_groups(named_group(Name, Number, Expression), [Name-Number| Names], Tail) :-
		!,
		named_groups(Expression, Names, Tail).
	named_groups(group(_, Expression), Names, Tail) :-
		!,
		named_groups(Expression, Names, Tail).
	named_groups(lookahead(_, Expression), Names, Tail) :-
		!,
		named_groups(Expression, Names, Tail).
	named_groups(lookbehind(_, Expression, _), Names, Tail) :-
		!,
		named_groups(Expression, Names, Tail).
	named_groups(lookbehind(_, Expression), Names, Tail) :-
		!,
		named_groups(Expression, Names, Tail).
	named_groups(seq(Left, Right), Names, Tail) :-
		!,
		named_groups(Left, Names, Middle),
		named_groups(Right, Middle, Tail).
	named_groups(alt(Left, Right), Names, Tail) :-
		!,
		named_groups(Left, Names, Middle),
		named_groups(Right, Middle, Tail).
	named_groups(rep(Expression, _, _), Names, Tail) :-
		!,
		named_groups(Expression, Names, Tail).
	named_groups(lazy_rep(Expression, _, _), Names, Tail) :-
		!,
		named_groups(Expression, Names, Tail).
	named_groups(possessive_rep(Expression, _, _), Names, Tail) :-
		!,
		named_groups(Expression, Names, Tail).
	named_groups(_, Tail, Tail).

	unique_group_names([]).
	unique_group_names([Name-_| Names]) :-
		\+ group_name_number(Name, Names, _),
		unique_group_names(Names).

	group_name_number(Name, [Name-Number| _], Number) :-
		!.
	group_name_number(Name, [_| Names], Number) :-
		group_name_number(Name, Names, Number).

	named_capture_values([], _, []).
	named_capture_values([Name-Number| Names], Captures, [Name-Capture| NamedCaptures]) :-
		capture_value(Number, Captures, Capture),
		named_capture_values(Names, Captures, NamedCaptures).

	capture_value(1, [Capture| _], Capture) :-
		!.
	capture_value(Number, [_| Captures], Capture) :-
		Next is Number - 1,
		capture_value(Next, Captures, Capture).

	named_match_values([], _, []).
	named_match_values([match(Start, Length, Text, Captures)| Matches], Names,
			[match(Start, Length, Text, Captures, NamedCaptures)| NamedMatches]) :-
		named_capture_values(Names, Captures, NamedCaptures),
		named_match_values(Matches, Names, NamedMatches).

	initial_captures(0, []) :-
		!.
	initial_captures(Count, [unmatched|RemainingCaptures]) :-
		RemainingCount is Count - 1,
		initial_captures(RemainingCount, RemainingCaptures).

	put_capture(1, Capture, [_|RemainingCaptures], [Capture|RemainingCaptures]) :-
		!.
	put_capture(Number, Capture, [ExistingCapture|RemainingCaptures], [ExistingCapture|UpdatedCaptures]) :-
		PreviousNumber is Number - 1,
		put_capture(PreviousNumber, Capture, RemainingCaptures, UpdatedCaptures).

	convert_captures([], []).
	convert_captures([unmatched|RemainingCaptures], [unmatched|ConvertedCaptures]) :-
		!,
		convert_captures(RemainingCaptures, ConvertedCaptures).
	convert_captures([capture(Start, Length, Codes)|RemainingCaptures], [capture(Start, Length, Text)|ConvertedCaptures]) :-
		codes_text(Codes, Text),
		convert_captures(RemainingCaptures, ConvertedCaptures).

	% match(Tree, Input, Position, Captures0, Captures, Rest, End, Origin).
	match(empty, Input, Position, Captures, Captures, Input, Position, _).
	match(char(Code), [Code|Input], Position, Captures, Captures, Input, End, _) :-
		End is Position + 1.
	match(char_caseless(Code), [SubjectCode|Input], Position, Captures, Captures, Input, End, _) :-
		xpath_case_equal(Code, SubjectCode),
		End is Position + 1.
	% XPath treats an unparticipating capture as the empty string.
	match(backreference(Number, CaseInsensitive), Input, Position, Captures, Captures, Rest, End, _) :-
		capture_value(Number, Captures, Capture),
		(	Capture == unmatched ->
			Rest = Input,
			End = Position
		;
			Capture = capture(_, Length, Codes),
			match_backreference(Codes, Input, Rest, CaseInsensitive),
			End is Position + Length
		).
	match(any_newline(Convention), [Code| Input], Position, Captures, Captures, Input, End, _) :-
		\+ newline_sequence(Convention, [Code| Input], _),
		End is Position + 1.
	match(any_dotall, [_|Input], Position, Captures, Captures, Input, End, _) :-
		End is Position + 1.
	% Commit to CRLF before checking the requested rest or end position.
	match(newline_escape, [13, 10| Input], Position, Captures, Captures, Rest, End, _) :-
		!,
		Rest = Input,
		End is Position + 2.
	match(newline_escape, [Code| Input], Position, Captures, Captures, Input, End, origin(_, _, _, _, Bsr)) :-
		bsr_newline(Bsr, Code),
		End is Position + 1.
	match(bos, Input, 0, Captures, Captures, Input, 0, _).
	match(absolute_end, [], Position, Captures, Captures, [], Position, _).
	match(subject_end(_), [], Position, Captures, Captures, [], Position, _).
	match(subject_end(Convention), Input, Position, Captures, Captures, Input, Position, _) :-
		newline_sequence(Convention, Input, []).
	match(line_start(_), Input, 0, Captures, Captures, Input, 0, _).
	match(line_start(Convention), [Code| Input], Position, Captures, Captures, [Code| Input], Position, origin(Original, _, _, _, _)) :-
		Position > 0,
		previous_newline(Convention, Position, Original, [Code| Input]).
	match(line_end(_), [], Position, Captures, Captures, [], Position, _).
	match(line_end(Convention), Input, Position, Captures, Captures, Input, Position, _) :-
		newline_sequence(Convention, Input, _).
	match(word_boundary(positive), Input, Position, Captures, Captures, Input, Position, Origin) :-
		word_boundary(Input, Position, Origin).
	match(word_boundary(negative), Input, Position, Captures, Captures, Input, Position, Origin) :-
		\+ word_boundary(Input, Position, Origin).
	match(set(positive, Set), [Code|Input], Position, Captures, Captures, Input, End, _) :-
		member_set(Code, Set),
		End is Position + 1.
	match(set(negative, Set), [Code|Input], Position, Captures, Captures, Input, End, _) :-
		\+ member_set(Code, Set),
		End is Position + 1.
	match(set_caseless(positive, Set), [Code|Input], Position, Captures, Captures, Input, End, _) :-
		member_set_caseless(Code, Set),
		End is Position + 1.
	match(set_caseless(negative, Set), [Code|Input], Position, Captures, Captures, Input, End, _) :-
		\+ member_set_caseless(Code, Set),
		End is Position + 1.
	match(seq(Expression, NextExpression), Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		match(Expression, Input, Position, InitialCaptures, IntermediateCaptures, IntermediateInput, IntermediatePosition, Origin),
		match(NextExpression, IntermediateInput, IntermediatePosition, IntermediateCaptures, Captures, Rest, End, Origin).
	match(alt(Expression, _), Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		match(Expression, Input, Position, InitialCaptures, Captures, Rest, End, Origin).
	match(alt(_, NextExpression), Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		match(NextExpression, Input, Position, InitialCaptures, Captures, Rest, End, Origin).
	match(named_group(_, GroupNumber, Expression), Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		match(group(GroupNumber, Expression), Input, Position, InitialCaptures, Captures, Rest, End, Origin).
	match(group(GroupNumber, Expression), Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		match(Expression, Input, Position, InitialCaptures, IntermediateCaptures, Rest, End, Origin),
		once(append(Part, Rest, Input)),
		Length is End - Position,
		put_capture(GroupNumber, capture(Position, Length, Part), IntermediateCaptures, Captures).
	match(lookahead(positive, Expression), Input, Position, InitialCaptures, Captures, Input, Position, Origin) :-
		once(match(Expression, Input, Position, InitialCaptures, Captures, _, _, Origin)).
	match(lookahead(negative, Expression), Input, Position, Captures, Captures, Input, Position, Origin) :-
		\+ match(Expression, Input, Position, Captures, _, _, _, Origin).
	match(lookbehind(positive, _, Branches), Input, Position, InitialCaptures, Captures, Input, Position, Origin) :-
		once(match_lookbehind(Branches, Input, Position, InitialCaptures, Captures, Origin)).
	match(lookbehind(negative, _, Branches), Input, Position, Captures, Captures, Input, Position, Origin) :-
		\+ match_lookbehind(Branches, Input, Position, Captures, _, Origin).
	match(rep(Expression, Minimum, Maximum), Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		repeat_match(Expression, Minimum, Maximum, Input, Position, InitialCaptures, Captures, Rest, End, Origin).
	match(lazy_rep(Expression, Minimum, Maximum), Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		lazy_repeat_match(Expression, Minimum, Maximum, Input, Position, InitialCaptures, Captures, Rest, End, Origin).
	match(possessive_rep(Expression, Minimum, Maximum), Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		once(repeat_match(Expression, Minimum, Maximum, Input, Position, InitialCaptures, Captures, Rest, End, Origin)).

	word_boundary(Input, Position, origin(_, _, _, Index, _)) :-
		(	Input = [Next| _], class_member(word, Next) ->
			NextWord = true
		;	NextWord = false
		),
		(	Position > 0,
			PreviousPosition is Position - 1,
			indexed_suffix(Index, PreviousPosition, [Previous| _]),
			class_member(word, Previous) ->
			PreviousWord = true
		;	PreviousWord = false
		),
		PreviousWord \== NextWord.

	match_lookbehind([branch(Expression, Minimum, Maximum)| _], Input, Position, InitialCaptures, Captures, Origin) :-
		AvailableMax is min(Maximum, Position),
		lookbehind_distance(AvailableMax, Minimum, Distance),
		Start is Position - Distance,
		(	Distance =:= 0 ->
			StartInput = Input
		;	Origin = origin(_, _, _, Index, _),
			indexed_suffix(Index, Start, StartInput)
		),
		match(Expression, StartInput, Start, InitialCaptures, Captures, Input, Position, Origin).
	match_lookbehind([_| Branches], Input, Position, InitialCaptures, Captures, Origin) :-
		match_lookbehind(Branches, Input, Position, InitialCaptures, Captures, Origin).

	lookbehind_distance(Maximum, Minimum, Maximum) :-
		Maximum >= Minimum.
	lookbehind_distance(Maximum, Minimum, Distance) :-
		Maximum > Minimum,
		Next is Maximum - 1,
		lookbehind_distance(Next, Minimum, Distance).

	match_backreference([], Input, Input, _).
	match_backreference([Code| Codes], [Code| Input], Rest, false) :-
		!,
		match_backreference(Codes, Input, Rest, false).
	match_backreference([Code| Codes], [SubjectCode| Input], Rest, true) :-
		xpath_case_equal(Code, SubjectCode),
		match_backreference(Codes, Input, Rest, true).

	% XPath case variants compare full upper- or lower-case strings. Only
	% explicit characters and ranges expand under the i flag; categories
	% and other character-class escapes retain their original meaning.
	member_set_caseless(Code, Set) :-
		member_set(Code, Set),
		!.
	member_set_caseless(Code, Set) :-
		xpath_case_variant(Code, Other),
		member_literal_set(Other, Set),
		!.

	member_literal_set(Code, [char(Code)| _]) :-
		!.
	member_literal_set(Code, [range(Low, High)| _]) :-
		Low =< Code,
		Code =< High,
		!.
	member_literal_set(Code, [_| Items]) :-
		member_literal_set(Code, Items).

	xpath_case_equal(Code, Code) :-
		!.
	xpath_case_equal(First, Second) :-
		xpath_case_values(First, FirstLower, FirstUpper),
		xpath_case_values(Second, SecondLower, SecondUpper),
		(FirstLower == SecondLower; FirstUpper == SecondUpper).

	xpath_case_values(Code, Lower, Upper) :-
		(	unicode_data_lower_case_mapping(Code, LowerMapping) ->
			Lower = LowerMapping
		;	Lower = [Code]
		),
		(	unicode_data_upper_case_mapping(Code, UpperMapping) ->
			Upper = UpperMapping
		;	Upper = [Code]
		).

	% A matching mapping can belong to a character whose own mapping is
	% unchanged, so include singleton mappings themselves as candidates.
	xpath_case_variant(Code, Other) :-
		xpath_case_values(Code, Lower, Upper),
		(	unicode_data_lower_case_mapping(Other, Lower)
		;	unicode_data_upper_case_mapping(Other, Upper)
		;	Lower = [Other]
		;	Upper = [Other]
		),
		xpath_case_equal(Code, Other).

	:- include(unicode_data(unicode_character_data)).

	ascii_lower(Code, Lower) :-
		(	0'A =< Code, Code =< 0'Z ->
			Lower is Code + 32
		;	Lower = Code
		).

	ascii_other_case(Code, Other) :-
		0'A =< Code,
		Code =< 0'Z,
		!,
		Other is Code + 32.
	ascii_other_case(Code, Other) :-
		0'a =< Code,
		Code =< 0'z,
		Other is Code - 32.

	member_set(Code, [char(Code)| _]) :-
		!.
	member_set(Code, [range(FirstCode, LastCode)| _]) :-
		FirstCode =< Code,
		Code =< LastCode,
		!.
	member_set(Code, [class(Name)| _]) :-
		class_member(Name, Code),
		!.
	member_set(Code, [class(negative, Name)| _]) :-
		\+ class_member(Name, Code),
		!.
	member_set(Code, [shorthand(positive, Name)| _]) :-
		class_member(Name, Code),
		!.
	member_set(Code, [shorthand(negative, Name)| _]) :-
		\+ class_member(Name, Code),
		!.
	member_set(Code, [unicode_category(positive, Category)| _]) :-
		unicode_category_match(Code, Category),
		!.
	member_set(Code, [unicode_category(negative, Category)| _]) :-
		\+ unicode_category_match(Code, Category),
		!.
	member_set(Code, [_|RemainingItems]) :-
		member_set(Code, RemainingItems).

	unicode_category_match(Code, Category) :-
		(	unicode_category(Code, Specific) ->
			true
		;	55296 =< Code,
			Code =< 57343 ->
			Specific = 'Cs'
		;	Specific = 'Cn'
		),
		atom_codes(Specific, [First, Second]),
		ascii_lower(First, LowerFirst),
		ascii_lower(Second, LowerSecond),
		unicode_category_matches(Category, LowerFirst, LowerSecond).

	unicode_category_matches(lc, 0'l, Second) :-
		!,
		once((Second == 0'u; Second == 0'l; Second == 0't)).
	unicode_category_matches(Category, First, Second) :-
		atom_codes(Category, Codes),
		(	Codes = [First] ->
			true
		;	Codes = [First, Second]
		).

	% The traditional shorthand and POSIX classes use ASCII on every backend.
	class_member(alnum, Code) :-
		class_member(alpha, Code),
		!.
	class_member(alnum, Code) :-
		class_member(digit, Code).
	class_member(alpha, Code) :-
		class_member(lower, Code),
		!.
	class_member(alpha, Code) :-
		class_member(upper, Code).
	class_member(ascii, Code) :-
		0 =< Code,
		Code =< 127.
	class_member(blank, 9).
	class_member(blank, 32).
	class_member(cntrl, Code) :-
		0 =< Code,
		Code =< 31.
	class_member(cntrl, 127).
	class_member(digit, Code) :-
		0'0 =< Code,
		Code =< 0'9.
	class_member(graph, Code) :-
		33 =< Code,
		Code =< 126.
	class_member(lower, Code) :-
		0'a =< Code,
		Code =< 0'z.
	class_member(print, Code) :-
		32 =< Code,
		Code =< 126.
	class_member(punct, Code) :-
		class_member(graph, Code),
		\+ class_member(alnum, Code).
	class_member(space, Code) :-
		9 =< Code,
		Code =< 13.
	class_member(space, 32).
	class_member(horizontal_space, 9).
	class_member(horizontal_space, 32).
	class_member(horizontal_space, 160).
	class_member(horizontal_space, 5760).
	class_member(horizontal_space, 6158).
	class_member(horizontal_space, Code) :-
		8192 =< Code,
		Code =< 8202.
	class_member(horizontal_space, 8239).
	class_member(horizontal_space, 8287).
	class_member(horizontal_space, 12288).
	class_member(vertical_space, Code) :-
		unicode_newline(Code).
	class_member(upper, Code) :-
		0'A =< Code,
		Code =< 0'Z.
	class_member(word, Code) :-
		class_member(alnum, Code),
		!.
	class_member(word, 0'_).
	class_member(xdigit, Code) :-
		class_member(digit, Code),
		!.
	class_member(xdigit, Code) :-
		0'a =< Code,
		Code =< 0'f.
	class_member(xdigit, Code) :-
		0'A =< Code,
		Code =< 0'F.

	% Bounded repetitions can continue after an empty match; unbounded ones
	% stop once their minimum is met to avoid repeating forever.
	repeat_match(Expression, Minimum, Maximum, Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		Maximum \== 0,
		match(Expression, Input, Position, InitialCaptures, IntermediateCaptures, IntermediateInput, IntermediatePosition, Origin),
		(	count_positive(Minimum) ->
			count_decrement(Minimum, NextMinimum)
		;	NextMinimum = 0
		),
		(	Maximum == infinite ->
			NextMaximum = infinite
		;	count_decrement(Maximum, NextMaximum)
		),
		(	IntermediatePosition > Position ->
			repeat_match(Expression, NextMinimum, NextMaximum, IntermediateInput, IntermediatePosition, IntermediateCaptures, Captures, Rest, End, Origin)
		;	InitialCaptures == IntermediateCaptures,
			fast_count_skip(NextMinimum, NextMaximum, FastMinimum, FastMaximum),
			safe_empty_repeat(Expression, Input, Position, InitialCaptures, Origin) ->
			repeat_match(Expression, FastMinimum, FastMaximum, IntermediateInput, IntermediatePosition, IntermediateCaptures, Captures, Rest, End, Origin)
		;	(count_positive(NextMinimum); NextMaximum \== infinite, count_positive(NextMaximum)) ->
			repeat_match(Expression, NextMinimum, NextMaximum, IntermediateInput, IntermediatePosition, IntermediateCaptures, Captures, Rest, End, Origin)
		;	Captures = IntermediateCaptures,
			Rest = IntermediateInput,
			End = IntermediatePosition
		).
	repeat_match(_, 0, _, Input, Position, Captures, Captures, Input, Position, _).

	% Try the minimum first, then consume more on backtracking.
	lazy_repeat_match(_, 0, _, Input, Position, Captures, Captures, Input, Position, _).
	lazy_repeat_match(Expression, Minimum, Maximum, Input, Position, InitialCaptures, Captures, Rest, End, Origin) :-
		Maximum \== 0,
		match(Expression, Input, Position, InitialCaptures, IntermediateCaptures, IntermediateInput, IntermediatePosition, Origin),
		(	count_positive(Minimum) ->
			count_decrement(Minimum, NextMinimum)
		;	NextMinimum = 0
		),
		(	Maximum == infinite ->
			NextMaximum = infinite
		;	count_decrement(Maximum, NextMaximum)
		),
		(	IntermediatePosition > Position ->
			lazy_repeat_match(Expression, NextMinimum, NextMaximum, IntermediateInput, IntermediatePosition, IntermediateCaptures, Captures, Rest, End, Origin)
		;	InitialCaptures == IntermediateCaptures,
			fast_count_skip(NextMinimum, NextMaximum, FastMinimum, FastMaximum),
			safe_empty_repeat(Expression, Input, Position, InitialCaptures, Origin) ->
			lazy_repeat_match(Expression, FastMinimum, FastMaximum, IntermediateInput, IntermediatePosition, IntermediateCaptures, Captures, Rest, End, Origin)
		;	(count_positive(NextMinimum); NextMaximum \== infinite, count_positive(NextMaximum)) ->
			lazy_repeat_match(Expression, NextMinimum, NextMaximum, IntermediateInput, IntermediatePosition, IntermediateCaptures, Captures, Rest, End, Origin)
		;	Captures = IntermediateCaptures,
			Rest = IntermediateInput,
			End = IntermediatePosition
		).

	% Skip only when the repeated expression has no alternative transition to
	% another position or capture state at this input position.
	safe_empty_repeat(Expression, Input, Position, Captures, Origin) :-
		\+ (
			match(Expression, Input, Position, Captures, AlternativeCaptures, _, AlternativePosition, Origin),
			(AlternativePosition =\= Position; AlternativeCaptures \== Captures)
		).

	% Empty repetitions with unchanged captures can be skipped when a count
	% exceeds a portable machine integer; retain the remaining upper bound.
	fast_count_skip(big(_), infinite, 0, infinite) :-
		!.
	fast_count_skip(big(Minimum), big(Maximum), 0, Difference) :-
		!,
		reverse_digits(Maximum, MaxR),
		reverse_digits(Minimum, MinR),
		subtract_digits(MaxR, MinR, 0, ResultR),
		reverse_digits(ResultR, Result),
		digits_count(Result, Difference).
	fast_count_skip(0, big(_), 0, 0).

	subtract_digits([], [], 0, []).
	subtract_digits([First| FirstTail], [], Borrow, [Digit| Digits]) :-
		!,
		Difference is First - Borrow,
		(	Difference < 0 ->
			Digit is Difference + 10,
			NextBorrow = 1
		;	Digit = Difference,
			NextBorrow = 0
		),
		subtract_digits(FirstTail, [], NextBorrow, Digits).
	subtract_digits([First| FirstTail], [Second| SecondTail], Borrow, [Digit| Digits]) :-
		Difference is First - Second - Borrow,
		(	Difference < 0 ->
			Digit is Difference + 10,
			NextBorrow = 1
		;	Digit = Difference,
			NextBorrow = 0
		),
		subtract_digits(FirstTail, SecondTail, NextBorrow, Digits).

	% CRLF is recognized as one newline in the conventions that include it.
	newline_sequence(lf, [10| Tail], Tail).
	newline_sequence(cr, [13| Tail], Tail).
	newline_sequence(crlf, [13, 10| Tail], Tail).
	newline_sequence(anycrlf, [13, 10| Tail], Rest) :-
		!,
		Rest = Tail.
	newline_sequence(anycrlf, [13| Tail], Tail).
	newline_sequence(anycrlf, [10| Tail], Tail).
	newline_sequence(any, [13, 10| Tail], Rest) :-
		!,
		Rest = Tail.
	newline_sequence(any, [Code| Tail], Tail) :-
		unicode_newline(Code).
	newline_sequence(nul, [0| Tail], Tail).

	unicode_newline(10).
	unicode_newline(11).
	unicode_newline(12).
	unicode_newline(13).
	unicode_newline(133).
	unicode_newline(8232).
	unicode_newline(8233).

	bsr_newline(unicode, Code) :-
		unicode_newline(Code).
	bsr_newline(anycrlf, 10).
	bsr_newline(anycrlf, 13).

	previous_newline(Convention, Position, Origin, Input) :-
		PreviousPosition is Position - 1,
		offset_tail_(PreviousPosition, Origin, [Previous| _]),
		(	Previous == 13, Input = [10| _],
			(Convention == anycrlf; Convention == any) ->
			true
		;	Previous == 10,
			PreviousPosition > 0,
			BeforePrevious is PreviousPosition - 1,
			offset_tail_(BeforePrevious, Origin, [13| _]),
			newline_sequence(Convention, [13, 10| Input], Input) ->
			true
		;	newline_sequence(Convention, [Previous| Input], Input)
		).

	% PCRE2 may retry inside CRLF when a pattern explicitly mentions CR or LF.
	explicit_newline(char(10)).
	explicit_newline(char(13)).
	explicit_newline(char_caseless(10)).
	explicit_newline(char_caseless(13)).
	explicit_newline(set(Polarity, Items)) :-
		explicit_newline_set(Polarity, Items).
	explicit_newline(set_caseless(Polarity, Items)) :-
		explicit_newline_set(Polarity, Items).
	explicit_newline(group(_, Expression)) :-
		explicit_newline(Expression).
	explicit_newline(named_group(_, _, Expression)) :-
		explicit_newline(Expression).
	explicit_newline(lookahead(_, Expression)) :-
		explicit_newline(Expression).
	explicit_newline(lookbehind(_, Expression, _)) :-
		explicit_newline(Expression).
	explicit_newline(seq(Left, _)) :-
		explicit_newline(Left).
	explicit_newline(seq(_, Right)) :-
		explicit_newline(Right).
	explicit_newline(alt(Left, _)) :-
		explicit_newline(Left).
	explicit_newline(alt(_, Right)) :-
		explicit_newline(Right).
	explicit_newline(rep(Expression, _, _)) :-
		explicit_newline(Expression).
	explicit_newline(lazy_rep(Expression, _, _)) :-
		explicit_newline(Expression).
	explicit_newline(possessive_rep(Expression, _, _)) :-
		explicit_newline(Expression).

	% PCRE2 compiles a singleton negated character as a non-matching character,
	% rather than an explicit match for that character.
	explicit_newline_set(negative, [char(_)]) :-
		!,
		fail.
	explicit_newline_set(negative, [range(Code, Code)]) :-
		!,
		fail.
	explicit_newline_set(_, Items) :-
		explicit_newline_item(Items),
		!.

	explicit_newline_item([char(10)| _]).
	explicit_newline_item([char(13)| _]).
	explicit_newline_item([range(10, _)| _]).
	explicit_newline_item([range(13, _)| _]).
	explicit_newline_item([range(_, 10)| _]).
	explicit_newline_item([range(_, 13)| _]).
	explicit_newline_item([_| Items]) :-
		explicit_newline_item(Items).

	search_codes(Expression, Codes, Position, Count, Start, End, Captures, Rest, Origin) :-
		initial_captures(Count, Initial),
		(	match(Expression, Codes, Position, Initial, Captures, Rest, End, Origin),
			Start = Position
		;	advance_search(Codes, Position, Origin, Tail, Next),
			search_codes(Expression, Tail, Next, Count, Start, End, Captures, Rest, Origin)
		).

	advance_search([13, 10| Tail], Position, origin(_, Convention, false, _, _), Tail, NextPosition) :-
		crlf_convention(Convention),
		!,
		NextPosition is Position + 2.
	advance_search([_| Tail], Position, _, Tail, NextPosition) :-
		NextPosition is Position + 1.

	crlf_convention(crlf).
	crlf_convention(anycrlf).
	crlf_convention(any).

	find_all_codes(Expression, Codes, Position, Count, Matches, Origin) :-
		find_all_codes(Expression, Codes, Position, Count, Matches, Origin, normal).

	find_all_codes(Expression, Codes, Position, Count, Matches, Origin, Mode) :-
		(	next_match(Mode, Expression, Codes, Position, Count, Start, End, RawCaptures, Rest, Origin) ->
			Length is End - Start,
			offset_tail(Codes, Start - Position, AtMatch),
			once(append(Matched, Rest, AtMatch)),
			codes_text(Matched, Text),
			convert_captures(RawCaptures, Captures),
			Matches = [match(Start, Length, Text, Captures)|More],
			(	Length > 0 ->
				find_all_codes(Expression, Rest, End, Count, More, Origin, normal)
			;	find_all_codes(Expression, Rest, End, Count, More, Origin, nonempty)
			)
		;	Matches = []
		).

	next_match(normal, Expression, Codes, Position, Count, Start, End, Captures, Rest, Origin) :-
		search_codes(Expression, Codes, Position, Count, Start, End, Captures, Rest, Origin).
	next_match(nonempty, Expression, Codes, Position, Count, Start, End, Captures, Rest, Origin) :-
		initial_captures(Count, Initial),
		(	match(Expression, Codes, Position, Initial, Captures, Rest, End, Origin), End > Position ->
			Start = Position
		;	advance_after_empty(Codes, Position, Origin, Tail, NextPosition),
			search_codes(Expression, Tail, NextPosition, Count, Start, End, Captures, Rest, Origin)
		).

	advance_after_empty([13, 10| Tail], Position, origin(_, Convention, _, _, _), Tail, NextPosition) :-
		crlf_convention(Convention),
		!,
		NextPosition is Position + 2.
	advance_after_empty([_| Tail], Position, _, Tail, NextPosition) :-
		NextPosition is Position + 1.

	split_matches([], Codes, _, [Text]) :-
		codes_text(Codes, Text).
	split_matches([match(Start, Length, _, _)| Matches], Codes, Position, [Text| Parts]) :-
		Before is Start - Position,
		offset_tail_(Before, Codes, AtMatch),
		once(append(Prefix, AtMatch, Codes)),
		codes_text(Prefix, Text),
		offset_tail_(Length, AtMatch, Rest),
		Next is Start + Length,
		split_matches(Matches, Rest, Next, Parts).

	% Parse replacements only when a match exists, as with PCRE substitution.
	replacement_template([Token| Tokens]) -->
		replacement_token(Token),
		!,
		replacement_template(Tokens).
	replacement_template([]) -->
		[].

	replacement_token(Token) -->
		[0'$],
		!,
		replacement_dollar(Token).
	replacement_token(literal(Code)) -->
		[Code],
		{Code =\= 0'$}.

	replacement_dollar(literal(0'$)) -->
		[0'$],
		!.
	replacement_dollar(reference(0)) -->
		[0'&],
		!.
	replacement_dollar(Token) -->
		[0'{],
		!,
		replacement_identifier(Token),
		[0'}].
	replacement_dollar(named_reference(Name)) -->
		[0'<],
		!,
		capture_name(Name),
		[0'>].
	replacement_dollar(Token) -->
		replacement_identifier(Token).

	replacement_identifier(reference(Number)) -->
		natural(Number),
		!.
	replacement_identifier(named_reference(Name)) -->
		capture_name(Name).

	replace_matches([], Codes, _, _, _, Codes, _).
	replace_matches([match(Start, Length, MatchedText, Captures)| Matches], Codes, Position, Template, Names, Result, Context) :-
		Before is Start - Position,
		offset_tail_(Before, Codes, AtMatch),
		once(append(Prefix, AtMatch, Codes)),
		offset_tail_(Length, AtMatch, Rest),
		Next is Start + Length,
		text_codes(MatchedText, MatchCodes, Context),
		expand_replacement(Template, MatchCodes, Captures, Names, Replacement, Context),
		append(Replacement, RemainingResult, ReplacedRest),
		append(Prefix, ReplacedRest, Result),
		replace_matches(Matches, Rest, Next, Template, Names, RemainingResult, Context).

	expand_replacement([], _, _, _, [], _).
	expand_replacement([literal(Code)| Tokens], MatchCodes, Captures, Names, [Code| Codes], Context) :-
		!,
		expand_replacement(Tokens, MatchCodes, Captures, Names, Codes, Context).
	expand_replacement([reference(Number)| Tokens], MatchCodes, Captures, Names, Codes, Context) :-
		!,
		(	Number =:= 0 ->
			CapturedCodes = MatchCodes
		;	capture_text(Number, Number, Captures, CapturedText, Context),
			text_codes(CapturedText, CapturedCodes, Context)
		),
		expand_replacement(Tokens, MatchCodes, Captures, Names, RemainingCodes, Context),
		append(CapturedCodes, RemainingCodes, Codes).
	expand_replacement([named_reference(Name)| Tokens], MatchCodes, Captures, Names, Codes, Context) :-
		(	group_name_number(Name, Names, Number) ->
			capture_text(Number, Name, Captures, CapturedText, Context)
		;	throw(error(existence_error(capture_group, Name), Context))
		),
		text_codes(CapturedText, CapturedCodes, Context),
		expand_replacement(Tokens, MatchCodes, Captures, Names, RemainingCodes, Context),
		append(CapturedCodes, RemainingCodes, Codes).

	capture_text(_, Number, [], _, Context) :-
		throw(error(existence_error(capture_group, Number), Context)).
	capture_text(1, Number, [unmatched| _], _, Context) :-
		throw(error(domain_error(matched_capture, Number), Context)).
	capture_text(1, _, [capture(_, _, Text)| _], Text, _) :-
		!.
	capture_text(Index, Number, [_| Captures], Text, Context) :-
		Index > 1,
		NextIndex is Index - 1,
		capture_text(NextIndex, Number, Captures, Text, Context).

	offset_tail(List, OffsetExpression, Tail) :-
		Offset is OffsetExpression,
		offset_tail_(Offset, List, Tail).

	offset_tail_(0, List, List) :-
		!.
	offset_tail_(Offset, [_|List], Tail) :-
		PreviousOffset is Offset - 1,
		offset_tail_(PreviousOffset, List, Tail).

	:- if(current_logtalk_flag(prolog_dialect, shumway)).

		unicode_category(Code, Category) :-
			{unicode_property(Code, category(Category))}.

	:- elif(current_logtalk_flag(prolog_dialect, swi)).

		{:- use_module(library(unicode), [])}.

		unicode_category(Code, Category) :-
			{unicode:unicode_property(Code, category(Category))}.

	:- elif(current_logtalk_flag(prolog_dialect, trealla)).

		{:- use_module(library(unicode), [])}.

		unicode_category(Code, Category) :-
			{unicode:unicode_property(Code, category(Category))}.

	:- elif(current_logtalk_flag(prolog_dialect, xvm)).

		unicode_category(Code, Category) :-
			{unicode_property(Code, category(Category))}.

	:- else.

		unicode_category(_, _) :-
			context(Context),
			throw(error(resource_error(unicode_regex_categories), Context)).

	:- endif.

	chars_to_codes([], []).
	chars_to_codes([Character| Characters], [Code| Codes]) :-
		char_code(Character, Code),
		chars_to_codes(Characters, Codes).

	codes_to_chars([], []).
	codes_to_chars([Code| Codes], [Character| Characters]) :-
		char_code(Character, Code),
		codes_to_chars(Codes, Characters).

:- end_object.
