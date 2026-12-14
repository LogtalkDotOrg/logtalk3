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


:- object(xpath(_Representation_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'XPath 2.0 regular expression functions.',
		parameters is [
			'Representation' - 'Text representation: ``atom``, ``chars``, or ``codes``.'
		]
	]).

	:- public(matches/2).
	:- mode(matches(+text, +text), zero_or_one_or_error).
	:- info(matches/2, [
		comment is 'True when the input contains a pattern match.',
		argnames is ['Input', 'Pattern'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable not one of the atoms ``atom``, ``chars``,  or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Input`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Input`` is ground but not an atom' - type_error(atom, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is ground but not a list' - type_error(chars, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Pattern`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Pattern`` is ground but not an atom' - type_error(atom, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is ground but not a list' - type_error(chars, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'Unicode-aware case matching is required but unavailable' - resource_error(xpath_regex(unicode_case_matching)),
			'Unicode block or name matching is required but unavailable' - resource_error(xpath_regex(unicode_regex_categories)),
			'Unicode general-category matching is required but unavailable' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(matches/3).
	:- mode(matches(+text, +text, +text), zero_or_one_or_error).
	:- info(matches/3, [
		comment is 'True when the input contains a pattern match using the flags.',
		argnames is ['Input', 'Pattern', 'Flags'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable not one of the atoms ``atom``, ``chars``,  or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Input`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Input`` is ground but not an atom' - type_error(atom, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is ground but not a list' - type_error(chars, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Pattern`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Pattern`` is ground but not an atom' - type_error(atom, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is ground but not a list' - type_error(chars, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Flags`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Flags`` is ground but not an atom' - type_error(atom, 'Flags'),
			'``Representation`` is ``chars`` and ``Flags`` is ground but not a list' - type_error(chars, 'Flags'),
			'``Representation`` is ``chars`` and ``Flags`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Flags`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'Unicode-aware case matching is required but unavailable' - resource_error(xpath_regex(unicode_case_matching)),
			'Unicode block or name matching is required but unavailable' - resource_error(xpath_regex(unicode_regex_categories)),
			'Unicode general-category matching is required but unavailable' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(replace/4).
	:- mode(replace(+text, +text, +text, -text), one_or_error).
	:- info(replace/4, [
		comment is 'Replace non-overlapping matches.',
		argnames is ['Input', 'Pattern', 'Replacement', 'Result'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable not one of the atoms ``atom``, ``chars``,  or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Input`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Input`` is ground but not an atom' - type_error(atom, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is ground but not a list' - type_error(chars, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Pattern`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Pattern`` is ground but not an atom' - type_error(atom, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is ground but not a list' - type_error(chars, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Replacement`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Replacement`` is ground but not an atom' - type_error(atom, 'Replacement'),
			'``Representation`` is ``chars`` and ``Replacement`` is ground but not a list' - type_error(chars, 'Replacement'),
			'``Representation`` is ``chars`` and ``Replacement`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Replacement`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'Unicode-aware case matching is required but unavailable' - resource_error(xpath_regex(unicode_case_matching)),
			'Unicode block or name matching is required but unavailable' - resource_error(xpath_regex(unicode_regex_categories)),
			'Unicode general-category matching is required but unavailable' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(replace/5).
	:- mode(replace(+text, +text, +text, +text, -text), one_or_error).
	:- info(replace/5, [
		comment is 'Replace non-overlapping matches using the flags.',
		argnames is ['Input', 'Pattern', 'Replacement', 'Flags', 'Result'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable not one of the atoms ``atom``, ``chars``,  or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Input`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Input`` is ground but not an atom' - type_error(atom, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is ground but not a list' - type_error(chars, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Pattern`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Pattern`` is ground but not an atom' - type_error(atom, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is ground but not a list' - type_error(chars, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Replacement`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Replacement`` is ground but not an atom' - type_error(atom, 'Replacement'),
			'``Representation`` is ``chars`` and ``Replacement`` is ground but not a list' - type_error(chars, 'Replacement'),
			'``Representation`` is ``chars`` and ``Replacement`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Replacement`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Flags`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Flags`` is ground but not an atom' - type_error(atom, 'Flags'),
			'``Representation`` is ``chars`` and ``Flags`` is ground but not a list' - type_error(chars, 'Flags'),
			'``Representation`` is ``chars`` and ``Flags`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Flags`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'Unicode-aware case matching is required but unavailable' - resource_error(xpath_regex(unicode_case_matching)),
			'Unicode block or name matching is required but unavailable' - resource_error(xpath_regex(unicode_regex_categories)),
			'Unicode general-category matching is required but unavailable' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(tokenize/3).
	:- mode(tokenize(+text, +text, -list(text)), one_or_error).
	:- info(tokenize/3, [
		comment is 'Split the input at pattern matches.',
		argnames is ['Input', 'Pattern', 'Tokens'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable not one of the atoms ``atom``, ``chars``,  or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Input`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Input`` is ground but not an atom' - type_error(atom, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is ground but not a list' - type_error(chars, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Pattern`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Pattern`` is ground but not an atom' - type_error(atom, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is ground but not a list' - type_error(chars, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'Unicode-aware case matching is required but unavailable' - resource_error(xpath_regex(unicode_case_matching)),
			'Unicode block or name matching is required but unavailable' - resource_error(xpath_regex(unicode_regex_categories)),
			'Unicode general-category matching is required but unavailable' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(tokenize/4).
	:- mode(tokenize(+text, +text, +text, -list(text)), one_or_error).
	:- info(tokenize/4, [
		comment is 'Split the input at pattern matches using the flags.',
		argnames is ['Input', 'Pattern', 'Flags', 'Tokens'],
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable not one of the atoms ``atom``, ``chars``,  or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Input`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Input`` is ground but not an atom' - type_error(atom, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is ground but not a list' - type_error(chars, 'Input'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Input`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Pattern`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Pattern`` is ground but not an atom' - type_error(atom, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is ground but not a list' - type_error(chars, 'Pattern'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Pattern`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'``Flags`` is not ground' - instantiation_error,
			'``Representation`` is ``atom`` and ``Flags`` is ground but not an atom' - type_error(atom, 'Flags'),
			'``Representation`` is ``chars`` and ``Flags`` is ground but not a list' - type_error(chars, 'Flags'),
			'``Representation`` is ``chars`` and ``Flags`` is a list with an element ``Element`` which is not an atom' - type_error(atom, 'Element'),
			'``Representation`` is ``chars`` and ``Flags`` is a list with an element ``Element`` which is an atom but not a character' - domain_error(character, 'Element'),
			'Unicode-aware case matching is required but unavailable' - resource_error(xpath_regex(unicode_case_matching)),
			'Unicode block or name matching is required but unavailable' - resource_error(xpath_regex(unicode_regex_categories)),
			'Unicode general-category matching is required but unavailable' - resource_error(unicode_regex_categories)
		]
	]).

	:- uses(list, [
		append/3, length/2
	]).

	matches(Input, Pattern) :-
		context(Context),
		empty_text(Flags),
		matches(Input, Pattern, Flags, Context).

	matches(Input, Pattern, Flags) :-
		context(Context),
		matches(Input, Pattern, Flags, Context).

	matches(Input, Pattern, Flags, Context) :-
		prepare(Input, Pattern, Flags, Codes, Regex, Context, Options),
		regex_search(Regex, Codes, Options).

	replace(Input, Pattern, Replacement, Result) :-
		context(Context),
		empty_text(Flags),
		replace(Input, Pattern, Replacement, Flags, Result, Context).

	replace(Input, Pattern, Replacement, Flags, Result) :-
		context(Context),
		replace(Input, Pattern, Replacement, Flags, Result, Context).

	replace(Input, Pattern, Replacement, Flags, Result, Context) :-
		prepare(Input, Pattern, Flags, Codes, Regex, Context, Options),
		text_codes(Replacement, ReplacementCodes, Context),
		(	phrase(replacement(Template), ReplacementCodes) ->
			true
		;	xpath_error(forx0004)
		),
		(	regex_search(Regex, [], Options) ->
			xpath_error(forx0003)
		;	true
		),
		regex_find_all(Regex, Codes, Options, Matches),
		replace_matches(Matches, Codes, 0, Template, ResultCodes),
		codes_text(_Representation_, ResultCodes, Result).

	tokenize(Input, Pattern, Tokens) :-
		context(Context),
		empty_text(Flags),
		tokenize(Input, Pattern, Flags, Tokens, Context).

	tokenize(Input, Pattern, Flags, Tokens) :-
		context(Context),
		tokenize(Input, Pattern, Flags, Tokens, Context).

	tokenize(Input, Pattern, Flags, Tokens, Context) :-
		prepare(Input, Pattern, Flags, Codes, Regex, Context, Options),
		(	regex_search(Regex, [], Options) ->
			xpath_error(forx0003)
		;	true
		),
		(	Codes == [] ->
			Tokens = []
		;	regex_find_all(Regex, Codes, Options, Matches),
			split_matches(Matches, Codes, 0, Tokens)
		).

	split_matches([], Codes, _, [Text]) :-
		codes_text(_Representation_, Codes, Text).
	split_matches([match(Start, Length, _, _)| Matches], Codes, Position, [Text| Tokens]) :-
		Skip is Start - Position,
		take(Skip, Codes, Prefix, AtMatch),
		take(Length, AtMatch, _, Remaining),
		codes_text(_Representation_, Prefix, Text),
		Next is Start + Length,
		split_matches(Matches, Remaining, Next, Tokens).

	regex_search(Regex, Codes, Options) :-
		regex_engine(Regex, Codes, Options, Engine),
		catch(
			Engine::search(Regex, Codes, _, _, _, Options),
			error(domain_error(regular_expression, _), _),
			xpath_error(forx0002)
		).

	regex_find_all(Regex, Codes, Options, Matches) :-
		regex_engine(Regex, Codes, Options, Engine),
		catch(
			Engine::find_all(Regex, Codes, Matches, Options),
			error(domain_error(regular_expression, _), _),
			xpath_error(forx0002)
		).

	regex_engine(Regex, Codes, _, xpath_regex_engine(codes)) :-
		\+ current_logtalk_flag(unicode, full),
		(non_ascii(Codes); non_ascii(Regex)),
		!.
	regex_engine(_, _, Options, xpath_regex_engine(codes)) :-
		member_code(case_insensitive(true), Options),
		!.
	regex_engine(Regex, _, _, xpath_regex_engine(codes)) :-
		has_engine_backreference(Regex),
		!.
	regex_engine(Regex, _, _, xpath_regex_engine(codes)) :-
		has_large_count(Regex),
		!.
	regex_engine(_, _, _, regular_expression(codes)).

	has_large_count([0'{| Codes]) :-
		phrase(count_spec(Minimum, Maximum), Codes, _),
		(	length(Minimum, MinimumLength),
			MinimumLength > 3
		;	Maximum = bounded(Digits),
			length(Digits, MaximumLength),
			MaximumLength > 3
		),
		!.
	has_large_count([_| Codes]) :-
		has_large_count(Codes).

	has_engine_backreference([0'\\,0'g,0'{| _]) :-
		!.
	has_engine_backreference([0'\\, _| Codes]) :-
		!,
		has_engine_backreference(Codes).
	has_engine_backreference([_| Codes]) :-
		has_engine_backreference(Codes).

	prepare(Input, Pattern, Flags, Codes, Regex, Context, Options) :-
		text_codes(Input, Codes, Context),
		text_codes(Pattern, PatternCodes, Context),
		text_codes(Flags, FlagCodes, Context),
		flags(FlagCodes, false, false, false, false, IgnoreCase, DotAll, Multiline, Extended),
		(	IgnoreCase == true,
			(non_ascii(Codes); non_ascii(PatternCodes)),
			\+ current_logtalk_flag(unicode, full) ->
			throw(error(resource_error(xpath_regex(unicode_case_matching)), Context))
		;	true
		),
		(	Extended == true ->
			strip_space(PatternCodes, Clean)
		;	Clean = PatternCodes
		),
		validate_properties(Clean),
		(	(has_block(Clean); has_name_escape(Clean)),
			\+ current_logtalk_flag(unicode, full) ->
			throw(error(resource_error(xpath_regex(unicode_regex_categories)), Context))
		;	true
		),
		(	phrase(expression, Clean) ->
			true
		;	xpath_error(forx0002)
		),
		length(Codes, InputLength),
		Cap is InputLength + 1,
		limit_literal_counts(Clean, Cap, Limited),
		translate_backreferences(Limited, References),
		translate_dot(References, DotAll, Dots),
		translate_classes(Dots, Classes),
		translate_anchors(Classes, Multiline, Regex),
		Options = [case_insensitive(IgnoreCase), dotall(DotAll), multiline(Multiline)].

	flags([], IgnoreCase, DotAll, Multiline, Extended, IgnoreCase, DotAll, Multiline, Extended).
	flags([0'i| Rest], _, DotAll, Multiline, Extended, ResultIgnoreCase, ResultDotAll, ResultMultiline, ResultExtended) :-
		!,
		flags(Rest, true, DotAll, Multiline, Extended, ResultIgnoreCase, ResultDotAll, ResultMultiline, ResultExtended).
	flags([0's| Rest], IgnoreCase, _, Multiline, Extended, ResultIgnoreCase, ResultDotAll, ResultMultiline, ResultExtended) :-
		!,
		flags(Rest, IgnoreCase, true, Multiline, Extended, ResultIgnoreCase, ResultDotAll, ResultMultiline, ResultExtended).
	flags([0'm| Rest], IgnoreCase, DotAll, _, Extended, ResultIgnoreCase, ResultDotAll, ResultMultiline, ResultExtended) :-
		!,
		flags(Rest, IgnoreCase, DotAll, true, Extended, ResultIgnoreCase, ResultDotAll, ResultMultiline, ResultExtended).
	flags([0'x| Rest], IgnoreCase, DotAll, Multiline, _, ResultIgnoreCase, ResultDotAll, ResultMultiline, ResultExtended) :-
		!,
		flags(Rest, IgnoreCase, DotAll, Multiline, true, ResultIgnoreCase, ResultDotAll, ResultMultiline, ResultExtended).
	flags([_| _], _, _, _, _, _, _, _, _) :-
		xpath_error(forx0001).

	% This grammar admits only the common, checked subset of the two dialects.
	expression -->
		branch,
		alternatives.

	alternatives -->
		[0'|],
		!,
		branch,
		alternatives.
	alternatives -->
		[].

	branch -->
		piece,
		!,
		branch.
	branch -->
		[].

	piece -->
		atom_pattern,
		quantifier.

	atom_pattern -->
		[0'(],
		expression,
		[0')].
	atom_pattern -->
		[0'\\, Digit],
		{0'1 =< Digit, Digit =< 0'9},
		more_digits(_).
	atom_pattern -->
		block_escape.
	atom_pattern -->
		category_escape.
	atom_pattern -->
		[0'[],
		class_body,
		[0']].
	atom_pattern -->
		[0'.].
	atom_pattern -->
		[0'^].
	atom_pattern -->
		[0'$].
	atom_pattern -->
		[0'\\, Code],
		{(	escaped_literal(Code)
		;	shorthand(Code, _)
		;	name_escape(Code, _, _)
		)}.
	atom_pattern -->
		[Code],
		{literal(Code)}.

	class_body -->
		[0'^],
		!,
		class_items.
	class_body -->
		class_items.

	class_items -->
		class_item,
		class_more.

	class_more -->
		class_subtraction,
		!.
	class_more -->
		class_item,
		!,
		class_more.
	class_more -->
		[].

	class_subtraction -->
		[0'-, 0'[],
		class_body,
		[0']].

	class_item -->
		block_escape.
	class_item -->
		category_escape.
	class_item -->
		[0'\\, Code],
		{(	escaped_literal(Code)
		;	class_shorthand(Code, _)
		;	name_escape(Code, _, _)
		;	Code =:= 0'w
		;	Code =:= 0'W
		)}.
	class_item -->
		[Code],
		{Code =\= 0'[, Code =\= 0'], Code =\= 0'\\}.

	validate_properties([]).
	validate_properties([0'\\, Polarity| Rest]) :-
		(	Polarity =:= 0'p
		;	Polarity =:= 0'P
		),
		!,
		(	Rest = [0'{| Codes],
			property_tail(Codes, Name, Tail),
			valid_property(Name) ->
			validate_properties(Tail)
		;	xpath_error(forx0002)
		).
	validate_properties([0'\\, _| Codes]) :-
		!,
		validate_properties(Codes).
	validate_properties([_| Codes]) :-
		validate_properties(Codes).

	property_tail([0'}| Codes], [], Codes) :-
		!.
	property_tail([Code| Codes], [Code| Name], Rest) :-
		property_tail(Codes, Name, Rest).

	valid_property([0'I,0's| Name]) :-
		!,
		atom_codes(Block, Name),
		block(Block, _).
	valid_property(Name) :-
		category(Name).

	block_escape -->
		[0'\\, Polarity, 0'{, 0'I, 0's],
		{Polarity =:= 0'p; Polarity =:= 0'P},
		block_name(Name),
		[0'}],
		{block(Name, _)}.

	block_name(Name) -->
		block_chars(Codes),
		{atom_codes(Name, Codes)}.

	block_chars([Code| Codes]) -->
		[Code],
		{block_char(Code)},
		!,
		block_chars_rest(Codes).

	block_chars_rest([Code| Codes]) -->
		[Code],
		{block_char(Code)},
		!,
		block_chars_rest(Codes).
	block_chars_rest([]) -->
		[].

	block_char(Code) :-
		Code >= 0'A,
		Code =< 0'Z.
	block_char(Code) :-
		Code >= 0'a,
		Code =< 0'z.
	block_char(Code) :-
		Code >= 0'0,
		Code =< 0'9.
	block_char(0'-).

	has_block([0'\\, Polarity, 0'{, 0'I, 0's| _]) :-
		(Polarity =:= 0'p; Polarity =:= 0'P),
		!.
	has_block([0'\\, _| Codes]) :-
		!,
		has_block(Codes).
	has_block([_| Codes]) :-
		has_block(Codes).

	has_name_escape([0'\\, Code| _]) :-
		name_escape(Code, _, _),
		!.
	has_name_escape([0'\\, _| Codes]) :-
		!,
		has_name_escape(Codes).
	has_name_escape([_| Codes]) :-
		has_name_escape(Codes).

	name_escape(0'i, initial, 0'p).
	name_escape(0'I, initial, 0'P).
	name_escape(0'c, name, 0'p).
	name_escape(0'C, name, 0'P).

	category_escape -->
		[0'\\, Polarity, 0'{],
		{Polarity =:= 0'p; Polarity =:= 0'P},
		category_name,
		[0'}].

	category_name -->
		[First, Second],
		{category([First, Second])},
		!.
	category_name -->
		[First],
		{category([First])}.

	category(Codes) :-
		atom_codes(Name, Codes),
		category_atom(Name).

	category_atom('L').
	category_atom('Lu').
	category_atom('Ll').
	category_atom('Lt').
	category_atom('Lm').
	category_atom('Lo').
	category_atom('M').
	category_atom('Mn').
	category_atom('Mc').
	category_atom('Me').
	category_atom('N').
	category_atom('Nd').
	category_atom('Nl').
	category_atom('No').
	category_atom('P').
	category_atom('Pc').
	category_atom('Pd').
	category_atom('Ps').
	category_atom('Pe').
	category_atom('Pi').
	category_atom('Pf').
	category_atom('Po').
	category_atom('Z').
	category_atom('Zs').
	category_atom('Zl').
	category_atom('Zp').
	category_atom('S').
	category_atom('Sm').
	category_atom('Sc').
	category_atom('Sk').
	category_atom('So').
	category_atom('C').
	category_atom('Cc').
	category_atom('Cf').
	category_atom('Co').
	category_atom('Cn').

	quantifier -->
		[Code],
		{Code =:= 0'*; Code =:= 0'+; Code =:= 0'?},
		!,
		reluctant.
	quantifier -->
		[0'{],
		digits(Minimum),
		count_max(Minimum),
		[0'}],
		!,
		reluctant.
	quantifier -->
		[].

	count_max(_) -->
		[0',],
		digits(_),
		!.
	count_max(_) -->
		[0',],
		!.
	count_max(_) -->
		[].

	reluctant -->
		[0'?],
		!.
	reluctant -->
		[].

	literal(Code) :-
		\+ member_code(Code, [0'.,0'\\,0'(,0'),0'|,0'*,0'+,0'?,0'[,0'],0'{,0'},0'^,0'$]).

	escaped_literal(Code) :-
		member_code(Code, [0'n,0'r,0't,0'\\,0'|,0'.,0'?,0'*,0'+,0'(,0'),0'{,0'},0'$,0'-,0'[,0'],0'^]).

	member_code(Code, [Code| _]) :-
		!.
	member_code(Code, [_| Rest]) :-
		member_code(Code, Rest).

	% Backreferences use the internal matcher, which implements XPath empty
	% capture semantics for alternatives and zero-occurrence repetitions.
	translate_backreferences(Codes, Output) :-
		rewrite_backreferences(Codes, outside, 0, [], [], Output).

	rewrite_backreferences([], _, _, _, _, []).
	rewrite_backreferences([0'\\, Digit| Codes], outside, Count, Stack, Closed, Output) :-
		Digit >= 0'1,
		Digit =< 0'9,
		!,
		phrase(more_digits(Digits), Codes, Rest),
		group_number([Digit| Digits], Count, Number, Suffix),
		(	member_code(Number, Closed) ->
			true
		;	xpath_error(forx0002)
		),
		number_codes(Number, NumberCodes),
		append([0'\\,0'g,0'{| NumberCodes], [0'}| Suffix], Reference),
		append(Reference, Tail, Output),
		rewrite_backreferences(Rest, outside, Count, Stack, Closed, Tail).
	rewrite_backreferences([0'\\, Code| Codes], State, Count, Stack, Closed, [0'\\, Code| Output]) :-
		!,
		rewrite_backreferences(Codes, State, Count, Stack, Closed, Output).
	rewrite_backreferences([0'[| Codes], outside, Count, Stack, Closed, [0'[| Output]) :-
		!,
		rewrite_backreferences(Codes, inside, Count, Stack, Closed, Output).
	rewrite_backreferences([0']| Codes], inside, Count, Stack, Closed, [0']| Output]) :-
		!,
		rewrite_backreferences(Codes, outside, Count, Stack, Closed, Output).
	rewrite_backreferences([0'(| Codes], outside, Count, Stack, Closed, [0'(| Output]) :-
		!,
		Next is Count + 1,
		rewrite_backreferences(Codes, outside, Next, [Next| Stack], Closed, Output).
	rewrite_backreferences([0')| Codes], outside, Count, [Number| Stack], Closed, [0')| Output]) :-
		!,
		rewrite_backreferences(Codes, outside, Count, Stack, [Number| Closed], Output).
	rewrite_backreferences([Code| Codes], State, Count, Stack, Closed, [Code| Output]) :-
		rewrite_backreferences(Codes, State, Count, Stack, Closed, Output).

	% A single literal consumes one character. Bounds above input length
	% are equivalent to length+1, avoiding integer overflow on bounded hosts.
	limit_literal_counts(Input, Cap, Output) :-
		limit_literal_counts(Input, Cap, outside, Output).

	limit_literal_counts([], _, _, []).
	limit_literal_counts([0'\\, Polarity, 0'{| Codes], Cap, outside, Output) :-
		(Polarity =:= 0'p; Polarity =:= 0'P),
		!,
		category_tail(Codes, Name, Rest),
		append([0'\\,Polarity,0'{| Name], [0'}], Atom),
		limit_atom_count(Atom, Rest, Cap, Output).
	limit_literal_counts([0'\\, Code| Codes], Cap, outside, Output) :-
		(	escaped_literal(Code)
		;	shorthand(Code, _)
		;	name_escape(Code, _, _)
		),
		!,
		limit_atom_count([0'\\,Code], Codes, Cap, Output).
	limit_literal_counts([0'\\, Code| Codes], Cap, State, [0'\\, Code| Output]) :-
		!,
		limit_literal_counts(Codes, Cap, State, Output).
	limit_literal_counts([0'(| Codes], Cap, outside, Output) :-
		!,
		source_group(Codes, 1, Body, Rest),
		limit_literal_counts(Body, Cap, Processed),
		append([0'(| Processed], [0')], Atom),
		(	phrase(nullable_expression(false), Body) ->
			limit_atom_count(Atom, Rest, Cap, Output)
		;	append(Atom, Tail, Output),
			limit_literal_counts(Rest, Cap, outside, Tail)
		).
	limit_literal_counts([0'[| Codes], Cap, outside, Output) :-
		!,
		source_class(Codes, 1, Body, Rest),
		limit_atom_count([0'[| Body], Rest, Cap, Output).
	limit_literal_counts([Code| Codes], Cap, outside, Output) :-
		(literal(Code); Code =:= 0'.),
		!,
		limit_atom_count([Code], Codes, Cap, Output).
	limit_literal_counts([Code| Codes], Cap, State, [Code| Output]) :-
		limit_literal_counts(Codes, Cap, State, Output).

	% A non-nullable group consumes at least one character on each iteration.
	% Backreferences are conservatively considered nullable.
	nullable_expression(Nullable) -->
		nullable_branch(FirstNullable),
		nullable_alternatives(FirstNullable, Nullable).

	nullable_alternatives(FirstNullable, Nullable) -->
		[0'|],
		!,
		nullable_branch(SecondNullable),
		{nullable_or(FirstNullable, SecondNullable, CombinedNullable)},
		nullable_alternatives(CombinedNullable, Nullable).
	nullable_alternatives(FirstNullable, FirstNullable) -->
		[].

	nullable_branch(Nullable) -->
		nullable_piece(FirstNullable),
		!,
		nullable_branch(SecondNullable),
		{nullable_and(FirstNullable, SecondNullable, Nullable)}.
	nullable_branch(true) -->
		[].

	nullable_piece(Nullable) -->
		nullable_atom(FirstNullable),
		nullable_quantifier(FirstNullable, Nullable).

	nullable_atom(Nullable) -->
		[0'(],
		nullable_expression(Nullable),
		[0')].
	nullable_atom(false) -->
		block_escape.
	nullable_atom(false) -->
		category_escape.
	nullable_atom(false) -->
		[0'[],
		class_body,
		[0']].
	nullable_atom(false) -->
		[0'.].
	nullable_atom(true) -->
		[Code],
		{Code =:= 0'^; Code =:= 0'$}.
	nullable_atom(true) -->
		[0'\\, Digit],
		{Digit >= 0'1, Digit =< 0'9},
		more_digits(_).
	nullable_atom(false) -->
		[0'\\, Code],
		{(	escaped_literal(Code)
		;	shorthand(Code, _)
		;	name_escape(Code, _, _)
		)}.
	nullable_atom(false) -->
		[Code],
		{literal(Code)}.

	nullable_quantifier(_, true) -->
		[Code],
		{Code =:= 0'*; Code =:= 0'?},
		!,
		reluctant.
	nullable_quantifier(FirstNullable, FirstNullable) -->
		[0'+],
		!,
		reluctant.
	nullable_quantifier(FirstNullable, Nullable) -->
		[0'{],
		digits(Minimum),
		count_max(Minimum),
		[0'}],
		!,
		reluctant,
		{(	all_zero_digits(Minimum) ->
				Nullable = true
			;	Nullable = FirstNullable
			)}.
	nullable_quantifier(FirstNullable, FirstNullable) -->
		[].

	all_zero_digits([]).
	all_zero_digits([0'0| Digits]) :-
		all_zero_digits(Digits).

	nullable_or(true, _, true) :-
		!.
	nullable_or(_, true, true) :-
		!.
	nullable_or(false, false, false).

	nullable_and(false, _, false) :-
		!.
	nullable_and(_, false, false) :-
		!.
	nullable_and(true, true, true).

	source_group([0'\\, Code| Codes], Depth, [0'\\, Code| Body], Rest) :-
		!,
		source_group(Codes, Depth, Body, Rest).
	source_group([0'[| Codes], Depth, Body, Rest) :-
		!,
		source_class(Codes, 1, Class, Tail),
		append([0'[| Class], NextBody, Body),
		source_group(Tail, Depth, NextBody, Rest).
	source_group([0'(| Codes], Depth, [0'(| Body], Rest) :-
		!,
		Next is Depth + 1,
		source_group(Codes, Next, Body, Rest).
	source_group([0')| Codes], 1, [], Codes) :-
		!.
	source_group([0')| Codes], Depth, [0')| Body], Rest) :-
		!,
		Next is Depth - 1,
		source_group(Codes, Next, Body, Rest).
	source_group([Code| Codes], Depth, [Code| Body], Rest) :-
		source_group(Codes, Depth, Body, Rest).

	source_class([0'\\, Code| Codes], Depth, [0'\\, Code| Output], Rest) :-
		!,
		source_class(Codes, Depth, Output, Rest).
	source_class([0'[| Codes], Depth, [0'[| Output], Rest) :-
		!,
		Next is Depth + 1,
		source_class(Codes, Next, Output, Rest).
	source_class([0']| Codes], 1, [0']], Codes) :-
		!.
	source_class([0']| Codes], Depth, [0']| Output], Rest) :-
		!,
		Next is Depth - 1,
		source_class(Codes, Next, Output, Rest).
	source_class([Code| Codes], Depth, [Code| Output], Rest) :-
		source_class(Codes, Depth, Output, Rest).

	limit_atom_count(Atom, [0'{| Codes], Cap, Output) :-
		phrase(count_spec(Minimum, Maximum), Codes, Rest),
		!,
		(	Maximum = bounded(High),
			\+ digits_leq(Minimum, High) ->
			xpath_error(forx0002)
		;	true
		),
		cap_digits(Minimum, Cap, MinOut),
		capped_max(Maximum, Cap, MaxOut),
		append(Atom, [0'{| MinOut], Start),
		append(Start, MaxOut, Bound),
		append(Bound, Tail, Output),
		limit_literal_counts(Rest, Cap, outside, Tail).
	limit_atom_count(Atom, Rest, Cap, Output) :-
		append(Atom, Tail, Output),
		limit_literal_counts(Rest, Cap, outside, Tail).

	count_spec(Minimum, exact) -->
		digits(Minimum),
		[0'}].
	count_spec(Minimum, bounded(Maximum)) -->
		digits(Minimum),
		[0',],
		digits(Maximum),
		[0'}].
	count_spec(Minimum, unbounded) -->
		digits(Minimum),
		[0',, 0'}].

	capped_max(exact, _, [0'}]).
	capped_max(unbounded, _, [0',,0'}]).
	capped_max(bounded(Maximum), Cap, [0',| Codes]) :-
		cap_digits(Maximum, Cap, Limited),
		append(Limited, [0'}], Codes).

	cap_digits(Digits, Cap, Result) :-
		(	bounded_digits(Digits, Cap, 0, Number) ->
			number_codes(Number, Result)
		;	number_codes(Cap, Result)
		).

	bounded_digits([], _, Accumulator, Accumulator).
	bounded_digits([DigitValue| Digits], Cap, Accumulator, Result) :-
		Digit is DigitValue - 0'0,
		(	Accumulator < Cap // 10
		;	Accumulator =:= Cap // 10,
			Digit =< Cap mod 10
		),
		Next is Accumulator * 10 + Digit,
		bounded_digits(Digits, Cap, Next, Result).

	digits_leq(First, Second) :-
		trim_zeros(First, FirstDigits),
		trim_zeros(Second, SecondDigits),
		length(FirstDigits, FirstLength),
		length(SecondDigits, SecondLength),
		(	FirstLength < SecondLength
		;	FirstLength =:= SecondLength,
			digits_lex_leq(FirstDigits, SecondDigits)
		).

	trim_zeros([0'0| Digits], Output) :-
		!,
		trim_zeros(Digits, Output).
	trim_zeros(Digits, Digits).

	digits_lex_leq([], []).
	digits_lex_leq([First| _], [Second| _]) :-
		First < Second,
		!.
	digits_lex_leq([First| FirstTail], [First| SecondTail]) :-
		digits_lex_leq(FirstTail, SecondTail).

	% XPath 2.0 excludes LF from the wildcard unless dot-all is set.
	translate_dot(Input, true, Input) :-
		!.
	translate_dot(Input, false, Output) :-
		translate_dot_codes(Input, outside, Output).

	translate_dot_codes([], _, []).
	translate_dot_codes([0'\\, Code| Codes], State, [0'\\, Code| Output]) :-
		!,
		translate_dot_codes(Codes, State, Output).
	translate_dot_codes([0'[| Codes], outside, [0'[| Output]) :-
		!,
		translate_dot_codes(Codes, inside, Output).
	translate_dot_codes([0']| Codes], inside, [0']| Output]) :-
		!,
		translate_dot_codes(Codes, outside, Output).
	translate_dot_codes([0'.| Codes], outside, [0'[,0'^,0'\\,0'n,0']| Output]) :-
		!,
		translate_dot_codes(Codes, outside, Output).
	translate_dot_codes([Code| Codes], State, [Code| Output]) :-
		translate_dot_codes(Codes, State, Output).

	% XPath class subtraction is a one-character intersection. Translate it
	% into a non-capturing group with a negative lookahead.
	translate_classes([], []).
	translate_classes([0'\\, Code| Codes], [0'\\, Code| Output]) :-
		!,
		translate_classes(Codes, Output).
	translate_classes([0'[| Codes], Output) :-
		!,
		translate_class(Codes, Class, Rest),
		append(Class, Tail, Output),
		translate_classes(Rest, Tail).
	translate_classes([Code| Codes], [Code| Output]) :-
		translate_classes(Codes, Output).

	translate_class(Codes, Output, Rest) :-
		class_content(Codes, Base, Sub, Rest),
		class_expression(Base, BaseClass),
		(	Sub == none ->
			Output = BaseClass
		;	append([0'(,0'?,0':,0'(,0'?,0'!| Sub], [0')| BaseClass], Prefix),
			append(Prefix, [0')], Output)
		).

	class_expression([0'^| Base], Expression) :-
		!,
		class_union(Base, Union),
		append([0'(,0'?,0':,0'(,0'?,0'!| Union], [0'),0'(,0'?,0's,0':,0'.,0'),0')], Expression).
	class_expression(Base, Expression) :-
		class_union(Base, Expression).

	class_union(Base, Expression) :-
		(	class_tokens(Base, Tokens), class_ranges_valid(Tokens, first) ->
			true
		;	xpath_error(forx0002)
		),
		class_special_extract(Base, Simple, Specials),
		(	Specials == [] ->
			append([0'[| Simple], [0']], Expression)
		;	special_alternatives(Specials, SpecialExpr),
			(	Simple == [] ->
				Choices = SpecialExpr
			;	append([0'[| Simple], [0'],0'|| SpecialExpr], Choices)
			),
			append([0'(,0'?,0':| Choices], [0')], Expression)
		).

	class_tokens([], []).
	class_tokens([0'\\, Polarity, 0'{| Codes], [set| Tokens]) :-
		(Polarity =:= 0'p; Polarity =:= 0'P),
		!,
		category_tail(Codes, _, Rest),
		class_tokens(Rest, Tokens).
	class_tokens([0'\\, EscapeCode| Codes], [Token| Tokens]) :-
		!,
		(	escaped_literal(EscapeCode) ->
			escaped_code(EscapeCode, Code),
			Token = scalar(Code)
		;	Token = set
		),
		class_tokens(Codes, Tokens).
	class_tokens([0'-| Codes], [dash| Tokens]) :-
		!,
		class_tokens(Codes, Tokens).
	class_tokens([Code| Codes], [scalar(Code)| Tokens]) :-
		class_tokens(Codes, Tokens).

	escaped_code(0'n, 10) :-
		!.
	escaped_code(0'r, 13) :-
		!.
	escaped_code(0't, 9) :-
		!.
	escaped_code(Code, Code).

	class_ranges_valid([], _).
	class_ranges_valid([dash| Rest], first) :-
		!,
		class_ranges_valid(Rest, later).
	class_ranges_valid([dash], later) :-
		!.
	class_ranges_valid([scalar(First), dash, scalar(Second)| Rest], _) :-
		!,
		First =< Second,
		class_ranges_valid(Rest, later).
	class_ranges_valid([scalar(_), dash, set| _], _) :-
		!,
		fail.
	class_ranges_valid([set, dash, _| _], _) :-
		!,
		fail.
	class_ranges_valid([dash| _], later) :-
		!,
		fail.
	class_ranges_valid([_| Rest], _) :-
		class_ranges_valid(Rest, later).

	class_special_extract([], [], []).
	class_special_extract([0'\\, Polarity, 0'{, 0'I, 0's| Codes], Simple, [fixed(Polarity, block(Name))| Specials]) :-
		(Polarity =:= 0'p; Polarity =:= 0'P),
		!,
		category_tail(Codes, NameCodes, Rest),
		atom_codes(Name, NameCodes),
		class_special_extract(Rest, Simple, Specials).
	class_special_extract([0'\\, Code| Codes], Simple, [fixed(Polarity, name(Name))| Specials]) :-
		name_escape(Code, Name, Polarity),
		!,
		class_special_extract(Codes, Simple, Specials).
	class_special_extract([0'\\, Code| Codes], Simple, [word(Code)| Specials]) :-
		(Code =:= 0'w; Code =:= 0'W),
		!,
		class_special_extract(Codes, Simple, Specials).
	class_special_extract([0'\\, Code| Codes], [0'\\, Code| Simple], Specials) :-
		!,
		class_special_extract(Codes, Simple, Specials).
	class_special_extract([Code| Codes], [Code| Simple], Specials) :-
		class_special_extract(Codes, Simple, Specials).

	special_alternatives([Special], Codes) :-
		!,
		special_alternative(Special, Codes).
	special_alternatives([Special| Specials], Codes) :-
		special_alternative(Special, First),
		append(First, [0'|| Rest], Codes),
		special_alternatives(Specials, Rest).

	special_alternative(word(Code), Codes) :-
		shorthand(Code, Atom),
		atom_codes(Atom, Codes).
	special_alternative(fixed(Polarity, Class), Codes) :-
		special_ranges(Class, Ranges),
		block_expression(Polarity, outside, Ranges, Codes).

	special_ranges(block(Name), Ranges) :-
		block(Name, Ranges).
	special_ranges(name(Name), Ranges) :-
		name_ranges(Name, Ranges).

	class_content([0'\\, Code| Codes], [0'\\, Code| Base], Sub, Rest) :-
		!,
		class_content(Codes, Base, Sub, Rest).
	class_content([0'-,0'[| Codes], [], Sub, Rest) :-
		!,
		translate_class(Codes, Sub, [0']| Rest]).
	class_content([0']| Codes], [], none, Codes) :-
		!.
	class_content([Code| Codes], [Code| Base], Sub, Rest) :-
		class_content(Codes, Base, Sub, Rest).

	% PCRE's dollar also matches before a final newline, unlike XPath.
	translate_anchors(Input, Multiline, Output) :-
		translate_anchors(Input, Multiline, outside, Output).

	translate_anchors([], _, _, []).
	translate_anchors([0'\\, Code| Codes], Multiline, State, Output) :-
		name_escape(Code, Name, Polarity),
		!,
		name_ranges(Name, Ranges),
		block_expression(Polarity, State, Ranges, Expression),
		append(Expression, Tail, Output),
		translate_anchors(Codes, Multiline, State, Tail).
	translate_anchors([0'\\, Polarity, 0'{, 0'I, 0's| Codes], Multiline, State, Output) :-
		(Polarity =:= 0'p; Polarity =:= 0'P),
		!,
		category_tail(Codes, NameCodes, Rest),
		atom_codes(Name, NameCodes),
		block(Name, Ranges),
		block_expression(Polarity, State, Ranges, Expression),
		append(Expression, Tail, Output),
		translate_anchors(Rest, Multiline, State, Tail).
	translate_anchors([0'\\, Code, 0'{| Codes], Multiline, outside, Output) :-
		(Code =:= 0'p; Code =:= 0'P),
		!,
		category_tail(Codes, Name, Rest),
		append([0'(,0'?,0'-,0'i,0':,0'\\,Code,0'{| Name], [0'},0')| Tail], Output),
		translate_anchors(Rest, Multiline, outside, Tail).
	translate_anchors([0'\\, Code| Codes], Multiline, outside, Output) :-
		shorthand(Code, Atom),
		!,
		atom_codes(Atom, Replacement),
		append(Replacement, Rest, Output),
		translate_anchors(Codes, Multiline, outside, Rest).
	translate_anchors([0'\\, Code| Codes], Multiline, inside, Output) :-
		class_shorthand(Code, Atom),
		!,
		atom_codes(Atom, Replacement),
		append(Replacement, Rest, Output),
		translate_anchors(Codes, Multiline, inside, Rest).
	translate_anchors([0'\\, Code| Codes], Multiline, outside, Output) :-
		(Code =:= 0'(; Code =:= 0'-),
		!,
		hex_escape(Code, Escape),
		append(Escape, Tail, Output),
		translate_anchors(Codes, Multiline, outside, Tail).
	translate_anchors([0'\\, Code| Codes], Multiline, State, [0'\\, Code| Output]) :-
		!,
		translate_anchors(Codes, Multiline, State, Output).
	translate_anchors([0'[| Codes], Multiline, outside, [0'[| Output]) :-
		!,
		translate_anchors(Codes, Multiline, inside, Output).
	translate_anchors([0']| Codes], Multiline, inside, [0']| Output]) :-
		!,
		translate_anchors(Codes, Multiline, outside, Output).
	translate_anchors([0'$| Codes], false, outside, [0'\\, 0'z| Output]) :-
		!,
		translate_anchors(Codes, false, outside, Output).
	translate_anchors([0'$| Codes], true, outside, Output) :-
		!,
		atom_codes('(?=\\n|(?<!\\n)\\z)', Anchor),
		append(Anchor, Rest, Output),
		translate_anchors(Codes, true, outside, Rest).
	translate_anchors([Code| Codes], Multiline, State, [Code| Output]) :-
		translate_anchors(Codes, Multiline, State, Output).

	category_tail([0'}| Codes], [], Codes) :-
		!.
	category_tail([Code| Codes], [Code| Name], Rest) :-
		category_tail(Codes, Name, Rest).

	block_expression(0'p, State, Ranges, Expression) :-
		positive_block_expression(State, Ranges, Expression).
	block_expression(0'P, State, Ranges, Expression) :-
		negative_block_expression(State, Ranges, Expression).

	positive_block_expression(outside, Ranges, Expression) :-
		range_codes(Ranges, Codes),
		append([0'(,0'?,0'-,0'i,0':,0'[| Codes], [0'],0')], Expression).
	positive_block_expression(inside, Ranges, Codes) :-
		range_codes(Ranges, Codes).

	negative_block_expression(outside, Ranges, Expression) :-
		range_codes(Ranges, Codes),
		append([0'(,0'?,0'-,0'i,0':,0'[,0'^| Codes], [0'],0')], Expression).
	negative_block_expression(inside, Ranges, Codes) :-
		complement_ranges(Ranges, 0, Complement),
		range_codes(Complement, Codes).

	complement_ranges([], Start, Ranges) :-
		(	Start =< 0x10ffff ->
			Ranges = [Start-0x10ffff]
		;	Ranges = []
		).
	complement_ranges([LowerBound-UpperBound| Remaining], Start, Ranges) :-
		Next is UpperBound + 1,
		(	Start < LowerBound ->
			Before is LowerBound - 1,
			Ranges = [Start-Before| Tail]
		;	Ranges = Tail
		),
		complement_ranges(Remaining, Next, Tail).

	range_codes([], []).
	range_codes([LowerBound-UpperBound| Ranges], Codes) :-
		range_endpoint(LowerBound, LowerCodes),
		range_endpoint(UpperBound, UpperCodes),
		append(LowerCodes, [0'-| UpperCodes], One),
		append(One, Rest, Codes),
		range_codes(Ranges, Rest).

	% Some backends cannot construct character atoms for every Unicode scalar.
	% The regex engines also accept literal character codes in a character class.
	range_endpoint(Code, Codes) :-
		(	catch(char_code(_, Code), _, fail) ->
			hex_escape(Code, Codes)
		;	Codes = [Code]
		).

	hex_escape(Number, Codes) :-
		hex_digits(Number, Digits),
		append([0'\\,0'x,0'{| Digits], [0'}], Codes).

	hex_digits(Number, Digits) :-
		(	Number < 16 ->
			hex_digit(Number, Digit),
			Digits = [Digit]
		;	Higher is Number // 16,
			Low is Number mod 16,
			hex_digits(Higher, Prefix),
			hex_digit(Low, Digit),
			append(Prefix, [Digit], Digits)
		).

	hex_digit(Number, Code) :-
		(	Number < 10 ->
			Code is 0'0 + Number
		;	Code is 0'a + Number - 10
		).

	% XML Schema 1.0 Second Edition, Appendix F.1.1, Unicode block table.
	block('BasicLatin', [0x0000-0x007F]).
	block('Latin-1Supplement', [0x0080-0x00FF]).
	block('LatinExtended-A', [0x0100-0x017F]).
	block('LatinExtended-B', [0x0180-0x024F]).
	block('IPAExtensions', [0x0250-0x02AF]).
	block('SpacingModifierLetters', [0x02B0-0x02FF]).
	block('CombiningDiacriticalMarks', [0x0300-0x036F]).
	block('Greek', [0x0370-0x03FF]).
	block('Cyrillic', [0x0400-0x04FF]).
	block('Armenian', [0x0530-0x058F]).
	block('Hebrew', [0x0590-0x05FF]).
	block('Arabic', [0x0600-0x06FF]).
	block('Syriac', [0x0700-0x074F]).
	block('Thaana', [0x0780-0x07BF]).
	block('Devanagari', [0x0900-0x097F]).
	block('Bengali', [0x0980-0x09FF]).
	block('Gurmukhi', [0x0A00-0x0A7F]).
	block('Gujarati', [0x0A80-0x0AFF]).
	block('Oriya', [0x0B00-0x0B7F]).
	block('Tamil', [0x0B80-0x0BFF]).
	block('Telugu', [0x0C00-0x0C7F]).
	block('Kannada', [0x0C80-0x0CFF]).
	block('Malayalam', [0x0D00-0x0D7F]).
	block('Sinhala', [0x0D80-0x0DFF]).
	block('Thai', [0x0E00-0x0E7F]).
	block('Lao', [0x0E80-0x0EFF]).
	block('Tibetan', [0x0F00-0x0FFF]).
	block('Myanmar', [0x1000-0x109F]).
	block('Georgian', [0x10A0-0x10FF]).
	block('HangulJamo', [0x1100-0x11FF]).
	block('Ethiopic', [0x1200-0x137F]).
	block('Cherokee', [0x13A0-0x13FF]).
	block('UnifiedCanadianAboriginalSyllabics', [0x1400-0x167F]).
	block('Ogham', [0x1680-0x169F]).
	block('Runic', [0x16A0-0x16FF]).
	block('Khmer', [0x1780-0x17FF]).
	block('Mongolian', [0x1800-0x18AF]).
	block('LatinExtendedAdditional', [0x1E00-0x1EFF]).
	block('GreekExtended', [0x1F00-0x1FFF]).
	block('GeneralPunctuation', [0x2000-0x206F]).
	block('SuperscriptsandSubscripts', [0x2070-0x209F]).
	block('CurrencySymbols', [0x20A0-0x20CF]).
	block('CombiningMarksforSymbols', [0x20D0-0x20FF]).
	block('LetterlikeSymbols', [0x2100-0x214F]).
	block('NumberForms', [0x2150-0x218F]).
	block('Arrows', [0x2190-0x21FF]).
	block('MathematicalOperators', [0x2200-0x22FF]).
	block('MiscellaneousTechnical', [0x2300-0x23FF]).
	block('ControlPictures', [0x2400-0x243F]).
	block('OpticalCharacterRecognition', [0x2440-0x245F]).
	block('EnclosedAlphanumerics', [0x2460-0x24FF]).
	block('BoxDrawing', [0x2500-0x257F]).
	block('BlockElements', [0x2580-0x259F]).
	block('GeometricShapes', [0x25A0-0x25FF]).
	block('MiscellaneousSymbols', [0x2600-0x26FF]).
	block('Dingbats', [0x2700-0x27BF]).
	block('BraillePatterns', [0x2800-0x28FF]).
	block('CJKRadicalsSupplement', [0x2E80-0x2EFF]).
	block('KangxiRadicals', [0x2F00-0x2FDF]).
	block('IdeographicDescriptionCharacters', [0x2FF0-0x2FFF]).
	block('CJKSymbolsandPunctuation', [0x3000-0x303F]).
	block('Hiragana', [0x3040-0x309F]).
	block('Katakana', [0x30A0-0x30FF]).
	block('Bopomofo', [0x3100-0x312F]).
	block('HangulCompatibilityJamo', [0x3130-0x318F]).
	block('Kanbun', [0x3190-0x319F]).
	block('BopomofoExtended', [0x31A0-0x31BF]).
	block('EnclosedCJKLettersandMonths', [0x3200-0x32FF]).
	block('CJKCompatibility', [0x3300-0x33FF]).
	block('CJKUnifiedIdeographsExtensionA', [0x3400-0x4DB5]).
	block('CJKUnifiedIdeographs', [0x4E00-0x9FFF]).
	block('YiSyllables', [0xA000-0xA48F]).
	block('YiRadicals', [0xA490-0xA4CF]).
	block('HangulSyllables', [0xAC00-0xD7A3]).
	block('PrivateUse', [0xE000-0xF8FF]).
	block('CJKCompatibilityIdeographs', [0xF900-0xFAFF]).
	block('AlphabeticPresentationForms', [0xFB00-0xFB4F]).
	block('ArabicPresentationForms-A', [0xFB50-0xFDFF]).
	block('CombiningHalfMarks', [0xFE20-0xFE2F]).
	block('CJKCompatibilityForms', [0xFE30-0xFE4F]).
	block('SmallFormVariants', [0xFE50-0xFE6F]).
	block('ArabicPresentationForms-B', [0xFE70-0xFEFE]).
	block('Specials', [0xFEFF-0xFEFF, 0xFFF0-0xFFFD]).
	block('HalfwidthandFullwidthForms', [0xFF00-0xFFEF]).

	% XML 1.0 Third Edition productions 4, 84-89, used by XML Schema 1.0.
	name_ranges(initial, [
		0x3a-0x3a, 0x41-0x5a, 0x5f-0x5f, 0x61-0x7a, 0xc0-0xd6, 0xd8-0xf6,
		0xf8-0x131, 0x134-0x13e, 0x141-0x148, 0x14a-0x17e, 0x180-0x1c3, 0x1cd-0x1f0,
		0x1f4-0x1f5, 0x1fa-0x217, 0x250-0x2a8, 0x2bb-0x2c1, 0x386-0x386, 0x388-0x38a,
		0x38c-0x38c, 0x38e-0x3a1, 0x3a3-0x3ce, 0x3d0-0x3d6, 0x3da-0x3da, 0x3dc-0x3dc,
		0x3de-0x3de, 0x3e0-0x3e0, 0x3e2-0x3f3, 0x401-0x40c, 0x40e-0x44f, 0x451-0x45c,
		0x45e-0x481, 0x490-0x4c4, 0x4c7-0x4c8, 0x4cb-0x4cc, 0x4d0-0x4eb, 0x4ee-0x4f5,
		0x4f8-0x4f9, 0x531-0x556, 0x559-0x559, 0x561-0x586, 0x5d0-0x5ea, 0x5f0-0x5f2,
		0x621-0x63a, 0x641-0x64a, 0x671-0x6b7, 0x6ba-0x6be, 0x6c0-0x6ce, 0x6d0-0x6d3,
		0x6d5-0x6d5, 0x6e5-0x6e6, 0x905-0x939, 0x93d-0x93d, 0x958-0x961, 0x985-0x98c,
		0x98f-0x990, 0x993-0x9a8, 0x9aa-0x9b0, 0x9b2-0x9b2, 0x9b6-0x9b9, 0x9dc-0x9dd,
		0x9df-0x9e1, 0x9f0-0x9f1, 0xa05-0xa0a, 0xa0f-0xa10, 0xa13-0xa28, 0xa2a-0xa30,
		0xa32-0xa33, 0xa35-0xa36, 0xa38-0xa39, 0xa59-0xa5c, 0xa5e-0xa5e, 0xa72-0xa74,
		0xa85-0xa8b, 0xa8d-0xa8d, 0xa8f-0xa91, 0xa93-0xaa8, 0xaaa-0xab0, 0xab2-0xab3,
		0xab5-0xab9, 0xabd-0xabd, 0xae0-0xae0, 0xb05-0xb0c, 0xb0f-0xb10, 0xb13-0xb28,
		0xb2a-0xb30, 0xb32-0xb33, 0xb36-0xb39, 0xb3d-0xb3d, 0xb5c-0xb5d, 0xb5f-0xb61,
		0xb85-0xb8a, 0xb8e-0xb90, 0xb92-0xb95, 0xb99-0xb9a, 0xb9c-0xb9c, 0xb9e-0xb9f,
		0xba3-0xba4, 0xba8-0xbaa, 0xbae-0xbb5, 0xbb7-0xbb9, 0xc05-0xc0c, 0xc0e-0xc10,
		0xc12-0xc28, 0xc2a-0xc33, 0xc35-0xc39, 0xc60-0xc61, 0xc85-0xc8c, 0xc8e-0xc90,
		0xc92-0xca8, 0xcaa-0xcb3, 0xcb5-0xcb9, 0xcde-0xcde, 0xce0-0xce1, 0xd05-0xd0c,
		0xd0e-0xd10, 0xd12-0xd28, 0xd2a-0xd39, 0xd60-0xd61, 0xe01-0xe2e, 0xe30-0xe30,
		0xe32-0xe33, 0xe40-0xe45, 0xe81-0xe82, 0xe84-0xe84, 0xe87-0xe88, 0xe8a-0xe8a,
		0xe8d-0xe8d, 0xe94-0xe97, 0xe99-0xe9f, 0xea1-0xea3, 0xea5-0xea5, 0xea7-0xea7,
		0xeaa-0xeab, 0xead-0xeae, 0xeb0-0xeb0, 0xeb2-0xeb3, 0xebd-0xebd, 0xec0-0xec4,
		0xf40-0xf47, 0xf49-0xf69, 0x10a0-0x10c5, 0x10d0-0x10f6, 0x1100-0x1100, 0x1102-0x1103,
		0x1105-0x1107, 0x1109-0x1109, 0x110b-0x110c, 0x110e-0x1112, 0x113c-0x113c, 0x113e-0x113e,
		0x1140-0x1140, 0x114c-0x114c, 0x114e-0x114e, 0x1150-0x1150, 0x1154-0x1155, 0x1159-0x1159,
		0x115f-0x1161, 0x1163-0x1163, 0x1165-0x1165, 0x1167-0x1167, 0x1169-0x1169, 0x116d-0x116e,
		0x1172-0x1173, 0x1175-0x1175, 0x119e-0x119e, 0x11a8-0x11a8, 0x11ab-0x11ab, 0x11ae-0x11af,
		0x11b7-0x11b8, 0x11ba-0x11ba, 0x11bc-0x11c2, 0x11eb-0x11eb, 0x11f0-0x11f0, 0x11f9-0x11f9,
		0x1e00-0x1e9b, 0x1ea0-0x1ef9, 0x1f00-0x1f15, 0x1f18-0x1f1d, 0x1f20-0x1f45, 0x1f48-0x1f4d,
		0x1f50-0x1f57, 0x1f59-0x1f59, 0x1f5b-0x1f5b, 0x1f5d-0x1f5d, 0x1f5f-0x1f7d, 0x1f80-0x1fb4,
		0x1fb6-0x1fbc, 0x1fbe-0x1fbe, 0x1fc2-0x1fc4, 0x1fc6-0x1fcc, 0x1fd0-0x1fd3, 0x1fd6-0x1fdb,
		0x1fe0-0x1fec, 0x1ff2-0x1ff4, 0x1ff6-0x1ffc, 0x2126-0x2126, 0x212a-0x212b, 0x212e-0x212e,
		0x2180-0x2182, 0x3007-0x3007, 0x3021-0x3029, 0x3041-0x3094, 0x30a1-0x30fa, 0x3105-0x312c,
		0x4e00-0x9fa5, 0xac00-0xd7a3
	]).
	name_ranges(name, [
		0x2d-0x2e, 0x30-0x3a, 0x41-0x5a, 0x5f-0x5f, 0x61-0x7a, 0xb7-0xb7,
		0xc0-0xd6, 0xd8-0xf6, 0xf8-0x131, 0x134-0x13e, 0x141-0x148, 0x14a-0x17e,
		0x180-0x1c3, 0x1cd-0x1f0, 0x1f4-0x1f5, 0x1fa-0x217, 0x250-0x2a8, 0x2bb-0x2c1,
		0x2d0-0x2d1, 0x300-0x345, 0x360-0x361, 0x386-0x38a, 0x38c-0x38c, 0x38e-0x3a1,
		0x3a3-0x3ce, 0x3d0-0x3d6, 0x3da-0x3da, 0x3dc-0x3dc, 0x3de-0x3de, 0x3e0-0x3e0,
		0x3e2-0x3f3, 0x401-0x40c, 0x40e-0x44f, 0x451-0x45c, 0x45e-0x481, 0x483-0x486,
		0x490-0x4c4, 0x4c7-0x4c8, 0x4cb-0x4cc, 0x4d0-0x4eb, 0x4ee-0x4f5, 0x4f8-0x4f9,
		0x531-0x556, 0x559-0x559, 0x561-0x586, 0x591-0x5a1, 0x5a3-0x5b9, 0x5bb-0x5bd,
		0x5bf-0x5bf, 0x5c1-0x5c2, 0x5c4-0x5c4, 0x5d0-0x5ea, 0x5f0-0x5f2, 0x621-0x63a,
		0x640-0x652, 0x660-0x669, 0x670-0x6b7, 0x6ba-0x6be, 0x6c0-0x6ce, 0x6d0-0x6d3,
		0x6d5-0x6e8, 0x6ea-0x6ed, 0x6f0-0x6f9, 0x901-0x903, 0x905-0x939, 0x93c-0x94d,
		0x951-0x954, 0x958-0x963, 0x966-0x96f, 0x981-0x983, 0x985-0x98c, 0x98f-0x990,
		0x993-0x9a8, 0x9aa-0x9b0, 0x9b2-0x9b2, 0x9b6-0x9b9, 0x9bc-0x9bc, 0x9be-0x9c4,
		0x9c7-0x9c8, 0x9cb-0x9cd, 0x9d7-0x9d7, 0x9dc-0x9dd, 0x9df-0x9e3, 0x9e6-0x9f1,
		0xa02-0xa02, 0xa05-0xa0a, 0xa0f-0xa10, 0xa13-0xa28, 0xa2a-0xa30, 0xa32-0xa33,
		0xa35-0xa36, 0xa38-0xa39, 0xa3c-0xa3c, 0xa3e-0xa42, 0xa47-0xa48, 0xa4b-0xa4d,
		0xa59-0xa5c, 0xa5e-0xa5e, 0xa66-0xa74, 0xa81-0xa83, 0xa85-0xa8b, 0xa8d-0xa8d,
		0xa8f-0xa91, 0xa93-0xaa8, 0xaaa-0xab0, 0xab2-0xab3, 0xab5-0xab9, 0xabc-0xac5,
		0xac7-0xac9, 0xacb-0xacd, 0xae0-0xae0, 0xae6-0xaef, 0xb01-0xb03, 0xb05-0xb0c,
		0xb0f-0xb10, 0xb13-0xb28, 0xb2a-0xb30, 0xb32-0xb33, 0xb36-0xb39, 0xb3c-0xb43,
		0xb47-0xb48, 0xb4b-0xb4d, 0xb56-0xb57, 0xb5c-0xb5d, 0xb5f-0xb61, 0xb66-0xb6f,
		0xb82-0xb83, 0xb85-0xb8a, 0xb8e-0xb90, 0xb92-0xb95, 0xb99-0xb9a, 0xb9c-0xb9c,
		0xb9e-0xb9f, 0xba3-0xba4, 0xba8-0xbaa, 0xbae-0xbb5, 0xbb7-0xbb9, 0xbbe-0xbc2,
		0xbc6-0xbc8, 0xbca-0xbcd, 0xbd7-0xbd7, 0xbe7-0xbef, 0xc01-0xc03, 0xc05-0xc0c,
		0xc0e-0xc10, 0xc12-0xc28, 0xc2a-0xc33, 0xc35-0xc39, 0xc3e-0xc44, 0xc46-0xc48,
		0xc4a-0xc4d, 0xc55-0xc56, 0xc60-0xc61, 0xc66-0xc6f, 0xc82-0xc83, 0xc85-0xc8c,
		0xc8e-0xc90, 0xc92-0xca8, 0xcaa-0xcb3, 0xcb5-0xcb9, 0xcbe-0xcc4, 0xcc6-0xcc8,
		0xcca-0xccd, 0xcd5-0xcd6, 0xcde-0xcde, 0xce0-0xce1, 0xce6-0xcef, 0xd02-0xd03,
		0xd05-0xd0c, 0xd0e-0xd10, 0xd12-0xd28, 0xd2a-0xd39, 0xd3e-0xd43, 0xd46-0xd48,
		0xd4a-0xd4d, 0xd57-0xd57, 0xd60-0xd61, 0xd66-0xd6f, 0xe01-0xe2e, 0xe30-0xe3a,
		0xe40-0xe4e, 0xe50-0xe59, 0xe81-0xe82, 0xe84-0xe84, 0xe87-0xe88, 0xe8a-0xe8a,
		0xe8d-0xe8d, 0xe94-0xe97, 0xe99-0xe9f, 0xea1-0xea3, 0xea5-0xea5, 0xea7-0xea7,
		0xeaa-0xeab, 0xead-0xeae, 0xeb0-0xeb9, 0xebb-0xebd, 0xec0-0xec4, 0xec6-0xec6,
		0xec8-0xecd, 0xed0-0xed9, 0xf18-0xf19, 0xf20-0xf29, 0xf35-0xf35, 0xf37-0xf37,
		0xf39-0xf39, 0xf3e-0xf47, 0xf49-0xf69, 0xf71-0xf84, 0xf86-0xf8b, 0xf90-0xf95,
		0xf97-0xf97, 0xf99-0xfad, 0xfb1-0xfb7, 0xfb9-0xfb9, 0x10a0-0x10c5, 0x10d0-0x10f6,
		0x1100-0x1100, 0x1102-0x1103, 0x1105-0x1107, 0x1109-0x1109, 0x110b-0x110c, 0x110e-0x1112,
		0x113c-0x113c, 0x113e-0x113e, 0x1140-0x1140, 0x114c-0x114c, 0x114e-0x114e, 0x1150-0x1150,
		0x1154-0x1155, 0x1159-0x1159, 0x115f-0x1161, 0x1163-0x1163, 0x1165-0x1165, 0x1167-0x1167,
		0x1169-0x1169, 0x116d-0x116e, 0x1172-0x1173, 0x1175-0x1175, 0x119e-0x119e, 0x11a8-0x11a8,
		0x11ab-0x11ab, 0x11ae-0x11af, 0x11b7-0x11b8, 0x11ba-0x11ba, 0x11bc-0x11c2, 0x11eb-0x11eb,
		0x11f0-0x11f0, 0x11f9-0x11f9, 0x1e00-0x1e9b, 0x1ea0-0x1ef9, 0x1f00-0x1f15, 0x1f18-0x1f1d,
		0x1f20-0x1f45, 0x1f48-0x1f4d, 0x1f50-0x1f57, 0x1f59-0x1f59, 0x1f5b-0x1f5b, 0x1f5d-0x1f5d,
		0x1f5f-0x1f7d, 0x1f80-0x1fb4, 0x1fb6-0x1fbc, 0x1fbe-0x1fbe, 0x1fc2-0x1fc4, 0x1fc6-0x1fcc,
		0x1fd0-0x1fd3, 0x1fd6-0x1fdb, 0x1fe0-0x1fec, 0x1ff2-0x1ff4, 0x1ff6-0x1ffc, 0x20d0-0x20dc,
		0x20e1-0x20e1, 0x2126-0x2126, 0x212a-0x212b, 0x212e-0x212e, 0x2180-0x2182, 0x3005-0x3005,
		0x3007-0x3007, 0x3021-0x302f, 0x3031-0x3035, 0x3041-0x3094, 0x3099-0x309a, 0x309d-0x309e,
		0x30a1-0x30fa, 0x30fc-0x30fe, 0x3105-0x312c, 0x4e00-0x9fa5, 0xac00-0xd7a3
	]).

	% XML Schema shorthand classes differ from the engine's ASCII classes.
	shorthand(0'd, '\\p{Nd}').
	shorthand(0'D, '\\P{Nd}').
	shorthand(0's, '[ \\t\\n\\r]').
	shorthand(0'S, '[^ \\t\\n\\r]').
	shorthand(0'w, '[^\\p{P}\\p{Z}\\p{C}]').
	shorthand(0'W, '[\\p{P}\\p{Z}\\p{C}]').

	class_shorthand(0'd, '\\p{Nd}').
	class_shorthand(0'D, '\\P{Nd}').
	class_shorthand(0's, ' \\t\\n\\r').
	class_shorthand(0'S, '\\S\\x{b}\\x{c}').

	strip_space(Input, Output) :-
		strip_space(Input, outside, Output).

	strip_space([], _, []).
	strip_space([Code| Codes], outside, Rest) :-
		space(Code),
		!,
		strip_space(Codes, outside, Rest).
	strip_space([0'\\, Code| Codes], State, [0'\\, Code| Rest]) :-
		(State == inside; \+ space(Code)),
		!,
		strip_space(Codes, State, Rest).
	strip_space([0'[| Codes], outside, [0'[| Rest]) :-
		!,
		strip_space(Codes, inside, Rest).
	strip_space([0']| Codes], inside, [0']| Rest]) :-
		!,
		strip_space(Codes, outside, Rest).
	strip_space([Code| Codes], State, [Code| Rest]) :-
		strip_space(Codes, State, Rest).

	space(9).
	space(10).
	space(13).
	space(32).

	non_ascii([Code| _]) :-
		Code > 127,
		!.
	non_ascii([_| Codes]) :-
		non_ascii(Codes).

	replacement([]) -->
		[].
	replacement([char(Code)| Rest]) -->
		[0'\\, Code],
		{Code =:= 0'\\; Code =:= 0'$},
		!,
		replacement(Rest).
	replacement([group(Digits)| Rest]) -->
		[0'$],
		digits(Digits),
		!,
		replacement(Rest).
	replacement([char(Code)| Rest]) -->
		[Code],
		{Code =\= 0'$, Code =\= 0'\\},
		replacement(Rest).

	digits([Digit| Digits]) -->
		[Digit],
		{Digit >= 0'0, Digit =< 0'9},
		more_digits(Digits).

	more_digits([Digit| Digits]) -->
		[Digit],
		{Digit >= 0'0, Digit =< 0'9},
		!,
		more_digits(Digits).
	more_digits([]) -->
		[].

	replace_matches([], Codes, _, _, Codes).
	replace_matches([match(Start, Length, Matched, Captures)| Matches], Codes, Position, Template, Result) :-
		Skip is Start - Position,
		take(Skip, Codes, Prefix, AtMatch),
		take(Length, AtMatch, _, Remaining),
		expand(Template, Matched, Captures, Expanded),
		Next is Start + Length,
		append(Prefix, Expanded, Head),
		append(Head, Tail, Result),
		replace_matches(Matches, Remaining, Next, Template, Tail).

	expand([], _, _, []).
	expand([char(Code)| Template], Match, Captures, [Code| Result]) :-
		!,
		expand(Template, Match, Captures, Result).
	expand([group(Digits)| Template], Match, Captures, Result) :-
		length(Captures, Count),
		group_number(Digits, Count, Number, Suffix),
		(	Number =:= 0 ->
			Part = Match
		;	capture(Number, Captures, Part)
		),
		append(Suffix, Rest, Tail),
		append(Part, Tail, Result),
		expand(Template, Match, Captures, Rest).

	group_number(Digits, Count, Number, Suffix) :-
		Limit is max(Count, 9),
		(	digits_value(Digits, Limit, 0, Value) ->
			Number = Value,
			Suffix = []
		;	last_digit(Digits, Prefix, Last),
			group_number(Prefix, Count, Number, Tail),
			append(Tail, [Last], Suffix)
		).

	last_digit([Digit| Digits], Prefix, Last) :-
		last_digit_rest(Digits, Digit, Prefix, Last).

	last_digit_rest([], Digit, [], Digit).
	last_digit_rest([Next| Digits], Digit, [Digit| Prefix], Last) :-
		last_digit_rest(Digits, Next, Prefix, Last).

	digits_value([], _, Value, Value).
	digits_value([DigitValue| Digits], Limit, Accumulator, Value) :-
		Digit is DigitValue - 0'0,
		Accumulator =< (Limit - Digit) // 10,
		Next is Accumulator * 10 + Digit,
		digits_value(Digits, Limit, Next, Value).

	capture(1, [capture(_, _, Codes)| _], Codes) :-
		!.
	capture(1, [unmatched| _], []) :-
		!.
	capture(Number, [_| RemainingCaptures], Codes) :-
		Number > 1,
		!,
		NextNumber is Number - 1,
		capture(NextNumber, RemainingCaptures, Codes).
	capture(_, [], []).

	take(0, List, [], List) :-
		!.
	take(Number, [Code| Codes], [Code| Prefix], Rest) :-
		NextNumber is Number - 1,
		take(NextNumber, Codes, Prefix, Rest).

	xpath_error(Code) :-
		context(Context),
		throw(error(xpath_error(Code), Context)).

	empty_text(Empty) :-
		codes_text(_Representation_, [], Empty).

	text_codes(Text, _, Context) :-
		var(Text),
		throw(error(instantiation_error, Context)).
	text_codes(Text, Codes, Context) :-
		(	var(_Representation_) ->
			throw(error(instantiation_error, Context))
		;	_Representation_ == atom ->
			type::check(atom, Text, Context),
			atom_codes(Text, Codes)
		;	_Representation_ == codes ->
			(	type::valid(codes, Text) ->
				true
			;	\+ current_logtalk_flag(unicode, full),
				ground(Text),
				utf_8_character_set::codes_to_bytes(Text, _) ->
				true
			;	type::check(codes, Text, Context)
			),
			Codes = Text
		;	_Representation_ == chars ->
			type::check(chars, Text, Context),
			chars_codes(Text, Codes)
		;	throw(error(domain_error(text_representation, _Representation_), Context))
		).

	codes_text(atom, Codes, Atom) :-
		atom_codes(Atom, Codes).
	codes_text(codes, Codes, Codes).
	codes_text(chars, Codes, Chars) :-
		codes_chars(Codes, Chars).

	chars_codes([], []).
	chars_codes([Character| Characters], [Code| Codes]) :-
		char_code(Character, Code),
		chars_codes(Characters, Codes).

	codes_chars([], []).
	codes_chars([Code| Codes], [Character| Characters]) :-
		char_code(Character, Code),
		codes_chars(Codes, Characters).

:- end_object.
