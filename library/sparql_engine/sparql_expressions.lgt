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


:- object(sparql_expressions(_Representation_),
	imports(text_case_folding)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'SPARQL expression evaluation.',
		parameters is ['Representation' - 'Representation of RDF literal lexical forms.']
	]).

	:- public(test/3).
	:- mode(test(+compound, +list(compound), -atom), one).
	:- info(test/3, [
		comment is 'Evaluates a supported filter expression as true, false, or error.',
		argnames is ['Expression', 'Solution', 'Truth']
	]).

	:- public(value/3).
	:- mode(value(+compound, +list(compound), -compound), zero_or_one).
	:- info(value/3, [
		comment is 'Evaluates a supported term expression against a solution mapping. Fails when a variable is unbound.',
		argnames is ['Expression', 'Solution', 'Value']
	]).

	:- public(compare_terms/3).
	:- mode(compare_terms(-atom, +compound, +compound), one).
	:- info(compare_terms/3, [
		comment is 'Compares RDF terms for solution ordering, using value ordering when available and an implementation-defined order for incomparable literal types.',
		argnames is ['Order', 'Left', 'Right']
	]).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2
	]).

	test(bound(Name), Solution, Truth) :-
		!,
		(	member(Name-_, Solution) ->
			Truth = true
		;	Truth = false
		).
	test(same_term(Left, Right), Solution, Truth) :-
		!,
		(	term_value(Left, Solution, LeftValue),
			term_value(Right, Solution, RightValue) ->
			(	LeftValue == RightValue ->
				Truth = true
			;	Truth = false
			)
		;	Truth = error
		).
	test(equal(Left, Right), Solution, Truth) :-
		!,
		(	term_value(Left, Solution, LeftValue),
			term_value(Right, Solution, RightValue) ->
			equal_values(LeftValue, RightValue, Truth)
		;	Truth = error
		).
	test(equal_12(Left, Right), Solution, Truth) :-
		!,
		(	term_value(Left, Solution, LeftValue),
			term_value(Right, Solution, RightValue) ->
			equal_values_12(LeftValue, RightValue, Truth)
		;	Truth = error
		).
	test(not_equal(Left, Right), Solution, Truth) :-
		!,
		test(equal(Left, Right), Solution, EqualTruth),
		truth_not(EqualTruth, Truth).
	test(not_equal_12(Left, Right), Solution, Truth) :-
		!,
		test(equal_12(Left, Right), Solution, EqualTruth),
		truth_not(EqualTruth, Truth).
	test(relate(Relation, Left, Right), Solution, Truth) :-
		!,
		(	term_value(Left, Solution, LeftValue),
			term_value(Right, Solution, RightValue),
			value_order(LeftValue, RightValue, Order) ->
			relation_truth(Relation, Order, Truth)
		;	Truth = error
		).
	test(effective(Term), Solution, Truth) :-
		!,
		(	term_value(Term, Solution, Value) ->
			effective_boolean(Value, Truth)
		;	Truth = error
		).
	test(effective_12(Term), Solution, Truth) :-
		!,
		(	term_value(Term, Solution, Value) ->
			effective_boolean_12(Value, Truth)
		;	Truth = error
		).
	test(regex(Input, Pattern, Flags), Solution, Truth) :-
		!,
		(	term_value(Input, Solution, InputValue),
			term_value(Pattern, Solution, PatternValue),
			term_value(Flags, Solution, FlagsValue),
			string_value(InputValue, InputText),
			plain_string(PatternValue, PatternText),
			plain_string(FlagsValue, FlagsText) ->
			regex_truth(InputText, PatternText, FlagsText, Truth)
		;	Truth = error
		).
	test(in(Left, Arguments), Solution, Truth) :-
		!,
		(	Arguments == [] ->
			Truth = false
		;	term_value(Left, Solution, LeftValue) ->
			in_arguments(sparql11, Arguments, LeftValue, Solution, false, Truth)
		;	Truth = error
		).
	test(in_12(Left, Arguments), Solution, Truth) :-
		!,
		(	Arguments == [] ->
			Truth = false
		;	term_value(Left, Solution, LeftValue) ->
			in_arguments(sparql12, Arguments, LeftValue, Solution, false, Truth)
		;	Truth = error
		).
	test(not(Expression), Solution, Truth) :-
		!,
		test(Expression, Solution, Inner),
		truth_not(Inner, Truth).
	test(and(Left, Right), Solution, Truth) :-
		!,
		test(Left, Solution, LeftTruth),
		test(Right, Solution, RightTruth),
		truth_and(LeftTruth, RightTruth, Truth).
	test(or(Left, Right), Solution, Truth) :-
		!,
		test(Left, Solution, LeftTruth),
		test(Right, Solution, RightTruth),
		truth_or(LeftTruth, RightTruth, Truth).
	test(boolean(Value), _, Value) :-
		(Value == true; Value == false),
		!.
	test(_, _, error).

	in_arguments(_, [], _, _, Truth, Truth).
	in_arguments(Version, [Argument| Arguments], LeftValue, Solution, Previous, Truth) :-
		(	term_value(Argument, Solution, RightValue) ->
			version_equal_values(Version, LeftValue, RightValue, Current)
		;	Current = error
		),
		truth_or(Previous, Current, Combined),
		(	Combined == true ->
			Truth = true
		;	in_arguments(Version, Arguments, LeftValue, Solution, Combined, Truth)
		).

	version_equal_values(sparql11, Left, Right, Truth) :-
		equal_values(Left, Right, Truth).
	version_equal_values(sparql12, Left, Right, Truth) :-
		equal_values_12(Left, Right, Truth).

	term_value(aggregate_expression(_, _, _), _, _) :-
		!,
		fail.
	term_value(positive(Expression), Solution, Value) :-
		!,
		term_value(Expression, Solution, Term),
		numeric_positive(Term, Value).
	term_value(negate(Expression), Solution, Value) :-
		!,
		term_value(Expression, Solution, Term),
		numeric_negation(Term, Value).
	term_value(operation(Operation, Left, Right), Solution, Value) :-
		!,
		term_value(Left, Solution, LeftTerm),
		term_value(Right, Solution, RightTerm),
		numeric_operation(Operation, LeftTerm, RightTerm, Value).
	term_value(boolean_expression(Expression), Solution, literal(Text, 'http://www.w3.org/2001/XMLSchema#boolean')) :-
		!,
		test(Expression, Solution, Truth),
		Truth \== error,
		represented_atom(Truth, Text).
	term_value(function(uuid, []), _, iri(IRI)) :-
		!,
		uuid::uuid_v4(UUID),
		atom_concat('urn:uuid:', UUID, IRI).
	term_value(function(struuid, []), _, literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		!,
		uuid::uuid_v4(UUID),
		represented_atom(UUID, Text).
	term_value(function(rand, []), _, literal(Lexical, 'http://www.w3.org/2001/XMLSchema#double')) :-
		!,
		crypto::random_bytes(7, Bytes),
		random_fraction_bits(Bytes, 0, Bits),
		Value is (Bits >> 3) / 9007199254740992.0,
		xsd_datatypes(_Representation_)::lexical(double, Value, Lexical).
	term_value(function(bnode, []), Solution, bnode(Label)) :-
		!,
		uuid::uuid_v4(UUID),
		(	member('$bnode_scope'(Scope)-true, Solution) ->
			atom_concat('sparql-bnode-', Scope, Prefix0),
			atom_concat(Prefix0, '-', Prefix),
			atom_concat(Prefix, UUID, Label)
		;	atom_concat('sparql-bnode-', UUID, Label)
		).
	term_value(function(bnode, [Argument]), Solution, bnode(Label)) :-
		!,
		term_value(Argument, Solution, Term),
		plain_string(Term, Text),
		memberchk('$bnode_scope'(Scope)-true, Solution),
		string_codes(Text, Codes),
		utf_8_character_set::codes_to_bytes(Codes, Bytes),
		bnode_label_bytes(Bytes, Hexadecimal),
		atom_codes(Suffix, Hexadecimal),
		atom_concat('sparql-bnode-', Scope, Prefix),
		atom_concat(Prefix, '-', Separator),
		atom_concat(Separator, Suffix, Label).
	term_value(function(if, [Condition, Then, Else]), Solution, Value) :-
		!,
		test(effective(Condition), Solution, Truth),
		(	Truth == true ->
			term_value(Then, Solution, Value)
		;	Truth == false,
			term_value(Else, Solution, Value)
		).
	term_value(function(if_12, [Condition, Then, Else]), Solution, Value) :-
		!,
		test(effective_12(Condition), Solution, Truth),
		(	Truth == true ->
			term_value(Then, Solution, Value)
		;	Truth == false,
			term_value(Else, Solution, Value)
		).
	term_value(function(coalesce, Arguments), Solution, Value) :-
		!,
		coalesce(Arguments, Solution, Value).
	term_value(function(concat, Arguments), Solution, Value) :-
		!,
		rdf_text(_Representation_)::from_codes([], Empty),
		concat_arguments(Arguments, Solution, Empty, none, Text, Language),
		concat_literal(Language, Text, Value).
	term_value(function(substr, [Input, Start]), Solution, Value) :-
		!,
		term_value(Input, Solution, InputTerm),
		term_value(Start, Solution, StartTerm),
		substring_value(InputTerm, StartTerm, none, Value).
	term_value(function(substr, [Input, Start, Length]), Solution, Value) :-
		!,
		term_value(Input, Solution, InputTerm),
		term_value(Start, Solution, StartTerm),
		term_value(Length, Solution, LengthTerm),
		substring_value(InputTerm, StartTerm, LengthTerm, Value).
	term_value(function(replace, [Input, Pattern, Replacement]), Solution, Value) :-
		!,
		rdf_text(_Representation_)::from_codes([], Empty),
		replace_value(Input, Pattern, Replacement, literal(Empty, 'http://www.w3.org/2001/XMLSchema#string'), Solution, Value).
	term_value(function(replace, [Input, Pattern, Replacement, Flags]), Solution, Value) :-
		!,
		replace_value(Input, Pattern, Replacement, Flags, Solution, Value).
	term_value(function(strlangdir, [TextExpression, LanguageExpression, DirectionExpression]), Solution, Value) :-
		!,
		term_value(TextExpression, Solution, TextTerm),
		term_value(LanguageExpression, Solution, LanguageTerm),
		term_value(DirectionExpression, Solution, DirectionTerm),
		plain_string(TextTerm, Text),
		plain_string(LanguageTerm, LanguageText),
		plain_string(DirectionTerm, DirectionText),
		lexical_atom(LanguageText, Language),
		lexical_atom(DirectionText, Direction),
		catch(rdf(_Representation_)::new_dir_lang_literal(Text, Language, Direction, Value), error(domain_error(_, _), _), fail).
	term_value(function(triple, [SubjectExpression, PredicateExpression, ObjectExpression]), Solution, Triple) :-
		!,
		term_value(SubjectExpression, Solution, Subject),
		term_value(PredicateExpression, Solution, Predicate),
		term_value(ObjectExpression, Solution, Object),
		Triple = triple_term(Subject, Predicate, Object),
		rdf(_Representation_)::is_triple_term(Triple).
	term_value(function(Name, [Left, Right]), Solution, Value) :-
		!,
		term_value(Left, Solution, LeftTerm),
		term_value(Right, Solution, RightTerm),
		binary_function(Name, LeftTerm, RightTerm, Value).
	term_value(function(Name, [Argument]), Solution, Value) :-
		!,
		term_value(Argument, Solution, Term),
		unary_function(Name, Term, Value).
	term_value(function(_, _), _, _) :-
		!,
		fail.
	term_value(var(Name), Solution, Value) :-
		!,
		memberchk(Name-Value, Solution).
	term_value(triple_term(Subject, Predicate, Object), Solution, Triple) :-
		!,
		term_value(Subject, Solution, ActualSubject),
		term_value(Predicate, Solution, ActualPredicate),
		term_value(Object, Solution, ActualObject),
		Triple = triple_term(ActualSubject, ActualPredicate, ActualObject),
		rdf(_Representation_)::is_triple_term(Triple).
	term_value(Term, _, Term).

	random_fraction_bits([], Bits, Bits).
	random_fraction_bits([Byte| Bytes], Accumulator, Bits) :-
		Next is Accumulator * 256 + Byte,
		random_fraction_bits(Bytes, Next, Bits).

	bnode_label_bytes([], []).
	bnode_label_bytes([Byte| Bytes], [HighCode, LowCode| Codes]) :-
		High is Byte // 16,
		Low is Byte mod 16,
		hexadecimal_digit(High, HighCode),
		hexadecimal_digit(Low, LowCode),
		bnode_label_bytes(Bytes, Codes).

	coalesce([Expression| Expressions], Solution, Value) :-
		(	term_value(Expression, Solution, Result) ->
			Value = Result
		;	coalesce(Expressions, Solution, Value)
		).

	concat_arguments([], _, Text, Language, Text, Language).
	concat_arguments([Argument| Arguments], Solution, Input, Language0, Text, Language) :-
		term_value(Argument, Solution, Term),
		string_component(Term, Component, ComponentLanguage),
		rdf_text(_Representation_)::to_codes(Input, InputCodes),
		rdf_text(_Representation_)::to_codes(Component, ComponentCodes),
		append(InputCodes, ComponentCodes, OutputCodes),
		rdf_text(_Representation_)::from_codes(OutputCodes, Output),
		concat_language(Language0, ComponentLanguage, Language1),
		concat_arguments(Arguments, Solution, Output, Language1, Text, Language).

	concat_language(none, Language, Language) :-
		!.
	concat_language(lang(Language), lang(Language), lang(Language)) :-
		!.
	concat_language(dir(Language, Direction), dir(Language, Direction), dir(Language, Direction)) :-
		!.
	concat_language(_, _, plain).

	concat_literal(lang(Language), Text, lang_literal(Text, Language)) :-
		!.
	concat_literal(dir(Language, Direction), Text, dir_lang_literal(Text, Language, Direction)) :-
		!.
	concat_literal(_, Text, literal(Text, 'http://www.w3.org/2001/XMLSchema#string')).

	substring_value(Input, StartTerm, LengthTerm, Value) :-
		string_component(Input, Text, Language),
		substring_bound(StartTerm, Start),
		(	LengthTerm == none ->
			End = positive_infinity
		;	substring_bound(LengthTerm, Length),
			substring_end(Start, Length, End)
		),
		string_codes(Text, Codes),
		substring_codes(Codes, 1, Start, End, ResultCodes),
		codes_string(ResultCodes, Result),
		concat_literal(Language, Result, Value).

	substring_bound(Term, Bound) :-
		round_numeric(round, Term, literal(Text, Datatype)),
		numeric_type(Datatype, Name),
		xsd_value(Name, Text, Value),
		(	Value = decimal(Integer, 0) ->
			Bound = Integer
		;	Value == negative_zero ->
			Bound = 0
		;	Bound = Value
		).

	substring_end(nan, _, nan) :-
		!.
	substring_end(_, nan, nan) :-
		!.
	substring_end(positive_infinity, negative_infinity, nan) :-
		!.
	substring_end(negative_infinity, positive_infinity, nan) :-
		!.
	substring_end(positive_infinity, _, positive_infinity) :-
		!.
	substring_end(_, positive_infinity, positive_infinity) :-
		!.
	substring_end(negative_infinity, _, negative_infinity) :-
		!.
	substring_end(_, negative_infinity, negative_infinity) :-
		!.
	substring_end(Start, Length, End) :-
		End is Start + Length.

	substring_codes([], _, _, _, []).
	substring_codes([Code| Codes], Position, Start, End, Result) :-
		(	substring_at_or_after(Position, Start), substring_before(Position, End) ->
			Result = [Code| Rest]
		;	Result = Rest
		),
		Next is Position + 1,
		substring_codes(Codes, Next, Start, End, Rest).

	substring_at_or_after(_, negative_infinity) :-
		!.
	substring_at_or_after(Position, Start) :-
		number(Start),
		Position >= Start.

	substring_before(_, positive_infinity) :-
		!.
	substring_before(Position, End) :-
		number(End),
		Position < End.

	replace_value(Input, Pattern, Replacement, Flags, Solution, Value) :-
		term_value(Input, Solution, InputTerm),
		term_value(Pattern, Solution, PatternTerm),
		term_value(Replacement, Solution, ReplacementTerm),
		term_value(Flags, Solution, FlagsTerm),
		string_component(InputTerm, InputText, Language),
		plain_string(PatternTerm, PatternText),
		plain_string(ReplacementTerm, ReplacementText),
		plain_string(FlagsTerm, FlagsText),
		string_codes(InputText, InputCodes),
		regex_arguments(PatternText, FlagsText, PreparedPattern, PreparedFlags, Literal),
		regex_replacement(Literal, ReplacementText, PreparedReplacement),
		catch(xpath(codes)::replace(InputCodes, PreparedPattern, PreparedReplacement, PreparedFlags, ResultCodes), error(xpath_error(_), _), fail),
		codes_string(ResultCodes, Result),
		concat_literal(Language, Result, Value).

	binary_function(strdt, Left, iri(Datatype), Literal) :-
		!,
		plain_string(Left, Text),
		catch(rdf(_Representation_)::new_literal(Text, Datatype, Literal), error(domain_error(_, _), _), fail).
	binary_function(strlang, Left, Right, Literal) :-
		!,
		plain_string(Left, Text),
		plain_string(Right, LanguageText),
		lexical_atom(LanguageText, Language),
		catch(rdf(_Representation_)::new_lang_literal(Text, Language, Literal), error(domain_error(_, _), _), fail).
	binary_function(Function, Left, Right, Result) :-
		(Function == strbefore; Function == strafter),
		!,
		string_component(Left, LeftText, LeftLanguage),
		string_component(Right, RightText, RightLanguage),
		compatible_strings(LeftLanguage, RightLanguage),
		rdf_text(_Representation_)::to_codes(LeftText, LeftCodes),
		rdf_text(_Representation_)::to_codes(RightText, RightCodes),
		(	append(Before, Suffix, LeftCodes),
			append(RightCodes, After, Suffix) ->
			string_slice(Function, Before, After, Codes),
			rdf_text(_Representation_)::from_codes(Codes, Text),
			concat_literal(LeftLanguage, Text, Result)
		;	rdf_text(_Representation_)::from_codes([], Empty),
			Result = literal(Empty, 'http://www.w3.org/2001/XMLSchema#string')
		).
	binary_function(langmatches, Left, Right, literal(Text, 'http://www.w3.org/2001/XMLSchema#boolean')) :-
		!,
		plain_string(Left, LeftText),
		plain_string(Right, RightText),
		rdf_text(_Representation_)::to_codes(LeftText, LeftCodes),
		rdf_text(_Representation_)::to_codes(RightText, RightCodes),
		string_test(langmatches, LeftCodes, RightCodes, Truth),
		represented_atom(Truth, Text).
	binary_function(Function, Left, Right, literal(Text, 'http://www.w3.org/2001/XMLSchema#boolean')) :-
		string_component(Left, LeftText, LeftLanguage),
		string_component(Right, RightText, RightLanguage),
		compatible_strings(LeftLanguage, RightLanguage),
		rdf_text(_Representation_)::to_codes(LeftText, LeftCodes),
		rdf_text(_Representation_)::to_codes(RightText, RightCodes),
		string_test(Function, LeftCodes, RightCodes, Truth),
		represented_atom(Truth, Text).

	string_component(literal(Text, 'http://www.w3.org/2001/XMLSchema#string'), Text, plain).
	string_component(lang_literal(Text, Language), Text, lang(Language)).
	string_component(dir_lang_literal(Text, Language, Direction), Text, dir(Language, Direction)).

	compatible_strings(_, plain).
	compatible_strings(lang(Language), lang(Language)).
	compatible_strings(dir(Language, Direction), dir(Language, Direction)).

	string_slice(strbefore, Before, _, Before).
	string_slice(strafter, _, After, After).

	string_test(strstarts, Left, Right, Truth) :-
		(	append(Right, _, Left) ->
			Truth = true
		;	Truth = false
		).
	string_test(strends, Left, Right, Truth) :-
		(	append(_, Right, Left) ->
			Truth = true
		;	Truth = false
		).
	string_test(contains, Left, Right, Truth) :-
		(	append(_, Suffix, Left),
			append(Right, _, Suffix) ->
			Truth = true
		;	Truth = false
		).
	string_test(langmatches, Left, Right, Truth) :-
		ascii_lower_codes(Left, LowerLeft),
		ascii_lower_codes(Right, LowerRight),
		(	lang_range_match(LowerLeft, LowerRight) ->
			Truth = true
		;	Truth = false
		).

	lang_range_match([_| _], [0'*]) :-
		!.
	lang_range_match(Language, Range) :-
		basic_language_range(Range),
		append(Range, Suffix, Language),
		(Suffix == []; Suffix = [0'-| _]).

	basic_language_range([Code| Codes]) :-
		language_range_character(alpha, Code),
		language_range_subtag(Codes, alpha, 1, Remaining),
		language_range_subtags(Remaining).

	language_range_subtags([]).
	language_range_subtags([0'-| Codes]) :-
		Codes = [Code| Remaining],
		language_range_character(alphanumeric, Code),
		language_range_subtag(Remaining, alphanumeric, 1, Rest),
		language_range_subtags(Rest).

	language_range_subtag([], _, _, []).
	language_range_subtag([Code| Codes], Kind, Length, Remaining) :-
		(	language_range_character(Kind, Code) ->
			Length < 8,
			Next is Length + 1,
			language_range_subtag(Codes, Kind, Next, Remaining)
		;	Remaining = [Code| Codes]
		).

	language_range_character(alpha, Code) :-
		Code >= 0'a,
		Code =< 0'z.
	language_range_character(alphanumeric, Code) :-
		(	Code >= 0'a, Code =< 0'z ->
			true
		;	Code >= 0'0, Code =< 0'9
		).

	ascii_lower_codes([], []).
	ascii_lower_codes([Code| Codes], [Lower| LowerCodes]) :-
		(	Code >= 0'A, Code =< 0'Z ->
			Lower is Code + 32
		;	Lower = Code
		),
		ascii_lower_codes(Codes, LowerCodes).

	unary_function(str, iri(IRI), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		represented_atom(IRI, Text).
	unary_function(subject, triple_term(Subject, _, _), Subject).
	unary_function(predicate, triple_term(_, Predicate, _), Predicate).
	unary_function(object, triple_term(_, _, Object), Object).
	unary_function(str, literal(Text, _), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')).
	unary_function(str, lang_literal(Text, _), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')).
	unary_function(str, dir_lang_literal(Text, _, _), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')).
	unary_function(iri(_), iri(IRI), iri(IRI)).
	unary_function(iri(Base), literal(Text, 'http://www.w3.org/2001/XMLSchema#string'), iri(IRI)) :-
		lexical_atom(Text, Reference),
		native_atom_codes(Reference, ReferenceCodes),
		(	Base == none ->
			iri(codes)::valid(ReferenceCodes),
			IRICodes = ReferenceCodes
		;	native_atom_codes(Base, BaseCodes),
			iri(codes)::resolve(BaseCodes, ReferenceCodes, IRICodes)
		),
		rdf_text(codes)::to_native_codes(IRICodes, NativeIRICodes),
		atom_codes(IRI, NativeIRICodes).
	unary_function(lang, literal(_, _), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		rdf_text(_Representation_)::from_codes([], Text).
	unary_function(lang, lang_literal(_, Language), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		represented_atom(Language, Text).
	unary_function(lang, dir_lang_literal(_, Language, _), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		represented_atom(Language, Text).
	unary_function(langdir, literal(_, _), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		rdf_text(_Representation_)::from_codes([], Text).
	unary_function(langdir, lang_literal(_, _), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		rdf_text(_Representation_)::from_codes([], Text).
	unary_function(langdir, dir_lang_literal(_, _, Direction), literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		represented_atom(Direction, Text).
	unary_function(datatype, literal(_, Datatype), iri(Datatype)).
	unary_function(datatype, lang_literal(_, _), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#langString')).
	unary_function(datatype, dir_lang_literal(_, _, _), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString')).
	unary_function(cast(Datatype), Term, Value) :-
		!,
		xsd_datatypes(_Representation_)::datatype_iri(Name, Datatype),
		(	member(Name, [string, boolean, dateTime]) ->
			true
		;	numeric_type(Datatype, Name)
		),
		cast_value(Name, Term, Cast),
		cast_string_value(Name, Cast, Lexical),
		Value = literal(Lexical, Datatype).
	unary_function(abs, Term, Value) :-
		(	negative_numeric_term(Term) ->
			numeric_negation(Term, Value)
		;	numeric_positive(Term, Value)
		).
	unary_function(ceil, Term, Value) :-
		round_numeric(ceil, Term, Value).
	unary_function(floor, Term, Value) :-
		round_numeric(floor, Term, Value).
	unary_function(round, Term, Value) :-
		round_numeric(round, Term, Value).
	unary_function(year, Term, Value) :-
		date_time_function(year, Term, Value).
	unary_function(month, Term, Value) :-
		date_time_function(month, Term, Value).
	unary_function(day, Term, Value) :-
		date_time_function(day, Term, Value).
	unary_function(hours, Term, Value) :-
		date_time_function(hours, Term, Value).
	unary_function(minutes, Term, Value) :-
		date_time_function(minutes, Term, Value).
	unary_function(seconds, Term, Value) :-
		date_time_function(seconds, Term, Value).
	unary_function(timezone, Term, Value) :-
		date_time_function(timezone, Term, Value).
	unary_function(tz, Term, Value) :-
		date_time_function(tz, Term, Value).
	unary_function(strlen, Term, literal(Lexical, 'http://www.w3.org/2001/XMLSchema#integer')) :-
		string_value(Term, Text),
		string_codes(Text, Codes),
		length(Codes, Length),
		number_codes(Length, LengthCodes),
		rdf_text(_Representation_)::from_codes(LengthCodes, Lexical).
	unary_function(ucase, Term, Value) :-
		convert_case(upper, Term, Value).
	unary_function(lcase, Term, Value) :-
		convert_case(lower, Term, Value).
	unary_function(encode_for_uri, Term, literal(Encoded, 'http://www.w3.org/2001/XMLSchema#string')) :-
		string_value(Term, Text),
		string_codes(Text, Codes),
		utf_8_character_set::codes_to_bytes(Codes, Bytes),
		encode_uri_bytes(Bytes, EncodedCodes),
		rdf_text(_Representation_)::from_codes(EncodedCodes, Encoded).
	unary_function(md5, Term, Value) :-
		hash_function(md5, Term, Value).
	unary_function(sha1, Term, Value) :-
		hash_function(sha1, Term, Value).
	unary_function(sha256, Term, Value) :-
		hash_function(sha256, Term, Value).
	unary_function(sha384, Term, Value) :-
		hash_function(sha384, Term, Value).
	unary_function(sha512, Term, Value) :-
		hash_function(sha512, Term, Value).
	unary_function(is_iri, Term, Value) :-
		term_test_function(is_iri, Term, Value).
	unary_function(is_blank, Term, Value) :-
		term_test_function(is_blank, Term, Value).
	unary_function(is_triple, Term, Value) :-
		term_test_function(is_triple, Term, Value).
	unary_function(is_literal, Term, Value) :-
		term_test_function(is_literal, Term, Value).
	unary_function(haslang, Term, Value) :-
		term_test_function(haslang, Term, Value).
	unary_function(haslangdir, Term, Value) :-
		term_test_function(haslangdir, Term, Value).
	unary_function(is_numeric, Term, Value) :-
		term_test_function(is_numeric, Term, Value).

	convert_case(Mode, Term, Value) :-
		string_component(Term, Text, Language),
		string_codes(Text, Codes),
		::convert_case_codes(Mode, Codes, default_text_normalization, Converted),
		codes_string(Converted, Result),
		concat_literal(Language, Result, Value).

	hash_function(Function, Term, literal(Hexadecimal, 'http://www.w3.org/2001/XMLSchema#string')) :-
		current_object(Function),
		plain_string(Term, Text),
		string_codes(Text, Codes),
		utf_8_character_set::codes_to_bytes(Codes, Bytes),
		Function::hash(Bytes, Hash),
		represented_atom(Hash, Hexadecimal).

	term_test_function(Name, Term, literal(Text, 'http://www.w3.org/2001/XMLSchema#boolean')) :-
		term_test(Name, Term, Truth),
		represented_atom(Truth, Text).

	encode_uri_bytes([], []).
	encode_uri_bytes([Byte| Bytes], Codes) :-
		(	uri_unreserved(Byte) ->
			Codes = [Byte| Rest]
		;	High is Byte // 16,
			Low is Byte mod 16,
			hexadecimal_digit(High, HighCode),
			hexadecimal_digit(Low, LowCode),
			Codes = [0'%, HighCode, LowCode| Rest]
		),
		encode_uri_bytes(Bytes, Rest).

	uri_unreserved(Byte) :-
		Byte >= 0'A, Byte =< 0'Z.
	uri_unreserved(Byte) :-
		Byte >= 0'a, Byte =< 0'z.
	uri_unreserved(Byte) :-
		Byte >= 0'0, Byte =< 0'9.
	uri_unreserved(Byte) :-
		memberchk(Byte, [0'-, 0'., 0'_, 0'~]).

	hexadecimal_digit(Value, Code) :-
		(	Value < 10 ->
			Code is 0'0 + Value
		;	Code is 0'A + Value - 10
		).

	xsd_value(Name, Text, Value) :-
		rdf_text(_Representation_)::valid(Text),
		xsd_datatypes(_Representation_)::value(Name, Text, Value).

	cast_value(string, iri(IRI), Text) :-
		!,
		represented_atom(IRI, Text).
	cast_value(Name, literal(Text, 'http://www.w3.org/2001/XMLSchema#string'), Value) :-
		!,
		rdf_text(_Representation_)::valid(Text),
		(	Name == string ->
			Lexical = Text
		;	collapse_cast_whitespace(Text, Lexical)
		),
		xsd_value(Name, Lexical, Value).
	cast_value(string, literal(Text, Datatype), Value) :-
		!,
		xsd_datatypes(_Representation_)::datatype_iri(Source, Datatype),
		(	numeric_type(Datatype, Source) ->
			true
		;	memberchk(Source, [boolean, dateTime])
		),
		xsd_value(Source, Text, SourceValue),
		cast_string_value(Source, SourceValue, Value).
	cast_value(Name, literal(Text, Datatype), Value) :-
		Datatype == 'http://www.w3.org/2001/XMLSchema#boolean',
		!,
		xsd_value(boolean, Text, Boolean),
		cast_boolean(Name, Boolean, Value).
	cast_value(Name, literal(Text, Datatype), Value) :-
		numeric_type(Datatype, Source),
		!,
		xsd_value(Source, Text, Numeric),
		cast_numeric(Name, Source, Numeric, Value).
	cast_value(dateTime, literal(Text, 'http://www.w3.org/2001/XMLSchema#dateTime'), Value) :-
		xsd_value(dateTime, Text, Value).

	cast_string_value(decimal, decimal(Integer, 0), Text) :-
		!,
		number_codes(Integer, Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).
	cast_string_value(Name, negative_zero, Text) :-
		( Name == float; Name == double ),
		!,
		represented_atom('-0', Text).
	cast_string_value(Name, Value, Text) :-
		( Name == float; Name == double ),
		number(Value),
		!,
		(	Value =:= 0 ->
			represented_atom('0', Text)
		;	Absolute is abs(Value),
			Absolute >= 0.000001,
			Absolute < 1000000 ->
			xsd_datatypes(_Representation_)::lexical(Name, Value, Scientific),
			scientific_decimal_text(Scientific, Text)
		;	xsd_datatypes(_Representation_)::lexical(Name, Value, Text)
		).
	cast_string_value(Name, Value, Text) :-
		xsd_datatypes(_Representation_)::lexical(Name, Value, Text).

	scientific_decimal_text(Scientific, Text) :-
		rdf_text(_Representation_)::to_codes(Scientific, Codes),
		(	Codes = [0'-| Unsigned] ->
			Sign = [0'-]
		;	Unsigned = Codes,
			Sign = []
		),
		Unsigned = [First, 0'.| Mantissa],
		append(Fraction, [0'E| ExponentCodes], Mantissa),
		number_codes(Exponent, ExponentCodes),
		trim_fraction_zeros(Fraction, SignificantFraction),
		Digits = [First| SignificantFraction],
		Position is Exponent + 1,
		decimal_point_codes(Position, Digits, DecimalCodes),
		append(Sign, DecimalCodes, Result),
		rdf_text(_Representation_)::from_codes(Result, Text).

	trim_fraction_zeros(Codes, Trimmed) :-
		(	append(Prefix, [0'0], Codes) ->
			trim_fraction_zeros(Prefix, Trimmed)
		;	Trimmed = Codes
		).

	decimal_point_codes(Position, Digits, Codes) :-
		length(Digits, Length),
		(	Position =< 0 ->
			Count is -Position,
			length(Zeros, Count),
			zero_codes(Zeros),
			append([0'0, 0'.| Zeros], Digits, Codes)
		;	Position >= Length ->
			Count is Position - Length,
			length(Zeros, Count),
			zero_codes(Zeros),
			append(Digits, Zeros, Codes)
		;	length(Integer, Position),
			append(Integer, Fraction, Digits),
			append(Integer, [0'.| Fraction], Codes)
		).

	zero_codes([]).
	zero_codes([0'0| Codes]) :-
		zero_codes(Codes).

	collapse_cast_whitespace(Text, Collapsed) :-
		rdf_text(_Representation_)::to_codes(Text, Codes),
		drop_cast_whitespace(Codes, Remaining),
		collapse_cast_codes(Remaining, Result),
		rdf_text(_Representation_)::from_codes(Result, Collapsed).

	drop_cast_whitespace([Code| Codes], Remaining) :-
		cast_whitespace(Code),
		!,
		drop_cast_whitespace(Codes, Remaining).
	drop_cast_whitespace(Codes, Codes).

	collapse_cast_codes([], []).
	collapse_cast_codes([Code| Codes], Result) :-
		(	cast_whitespace(Code) ->
			drop_cast_whitespace(Codes, Remaining),
			(	Remaining == [] ->
				Result = []
			;	Result = [0' | Tail],
				collapse_cast_codes(Remaining, Tail)
			)
		;	Result = [Code| Tail],
			collapse_cast_codes(Codes, Tail)
		).

	cast_whitespace(0' ).
	cast_whitespace(0'\t).
	cast_whitespace(0'\n).
	cast_whitespace(0'\r).

	cast_boolean(boolean, Boolean, Boolean).
	cast_boolean(Name, Boolean, Integer) :-
		xsd_datatypes(_Representation_)::subtype(Name, integer),
		!,
		(	Boolean == true ->
			Integer = 1
		;	Integer = 0
		).
	cast_boolean(Name, Boolean, Value) :-
		memberchk(Name, [decimal, float, double]),
		(	Boolean == true ->
			Integer = 1
		;	Integer = 0
		),
		xsd_datatypes(_Representation_)::promote_numeric(integer, Integer, Name, Value).

	cast_numeric(boolean, _, Numeric, Boolean) :-
		!,
		numeric_boolean(Numeric, Boolean).
	cast_numeric(Name, _, Numeric, Integer) :-
		xsd_datatypes(_Representation_)::subtype(Name, integer),
		!,
		cast_integer(Numeric, Integer).
	cast_numeric(decimal, Source, Numeric, Decimal) :-
		( Source == float; Source == double ),
		!,
		cast_floating_decimal(Numeric, Decimal).
	cast_numeric(float, double, Numeric, Value) :-
		!,
		xsd_datatypes(_Representation_)::lexical(double, Numeric, Text),
		xsd_value(float, Text, Value).
	cast_numeric(Name, Source, Numeric, Value) :-
		memberchk(Name, [decimal, float, double]),
		xsd_datatypes(_Representation_)::promote_numeric(Source, Numeric, Name, Value).

	cast_floating_decimal(negative_zero, decimal(0, 0)) :-
		!.
	cast_floating_decimal(Numeric, Decimal) :-
		number(Numeric),
		(	Numeric =:= 0 ->
			Decimal = decimal(0, 0)
		;	Absolute is abs(Numeric),
			float_binary_exponent(Absolute, 0, Normalized, Exponent),
			Significand is floor(Normalized * 4503599627370496.0),
			Power is Exponent - 52,
			reduce_float_significand(Significand, Power, Reduced, ReducedPower),
			catch(floating_decimal_parts(Reduced, ReducedPower, Unscaled0, Scale), error(evaluation_error(_), _), fail),
			(	Numeric < 0 ->
				Unscaled is -Unscaled0
			;	Unscaled = Unscaled0
			),
			normalize_decimal_parts(Unscaled, Scale, Decimal)
		).

	reduce_float_significand(Significand, Power, Reduced, ReducedPower) :-
		(	Power < 0, Significand mod 2 =:= 0 ->
			NextSignificand is Significand // 2,
			NextPower is Power + 1,
			reduce_float_significand(NextSignificand, NextPower, Reduced, ReducedPower)
		;	Reduced = Significand,
			ReducedPower = Power
		).

	float_binary_exponent(Value, Exponent, Normalized, ResultExponent) :-
		(	Value >= 2.0 ->
			NextValue is Value / 2.0,
			NextExponent is Exponent + 1,
			float_binary_exponent(NextValue, NextExponent, Normalized, ResultExponent)
		;	Value < 1.0 ->
			NextValue is Value * 2.0,
			NextExponent is Exponent - 1,
			float_binary_exponent(NextValue, NextExponent, Normalized, ResultExponent)
		;	Normalized = Value,
			ResultExponent = Exponent
		).

	floating_decimal_parts(Significand, Power, Unscaled, 0) :-
		Power >= 0,
		!,
		Unscaled is Significand * 2^Power.
	floating_decimal_parts(Significand, Power, Unscaled, Scale) :-
		Scale is -Power,
		Unscaled is Significand * 5^Scale.

	normalize_decimal_parts(Unscaled, Scale, Decimal) :-
		(	Scale > 0, Unscaled mod 10 =:= 0 ->
			Reduced is Unscaled // 10,
			NextScale is Scale - 1,
			normalize_decimal_parts(Reduced, NextScale, Decimal)
		;	Decimal = decimal(Unscaled, Scale)
		).

	cast_integer(decimal(Unscaled, Scale), Integer) :-
		!,
		decimal_integer_fraction(Unscaled, Scale, Absolute, _),
		(	Unscaled < 0 ->
			Integer is -Absolute
		;	Integer = Absolute
		).
	cast_integer(negative_zero, 0) :-
		!.
	cast_integer(Integer, Integer) :-
		integer(Integer),
		!.
	cast_integer(Numeric, Integer) :-
		number(Numeric),
		(	Numeric < 0 ->
			Integer is ceiling(Numeric)
		;	Integer is floor(Numeric)
		).

	string_codes(Text, Codes) :-
		rdf_text(_Representation_)::to_codes(Text, Codes).

	codes_string(Codes, Text) :-
		rdf_text(_Representation_)::from_codes(Codes, Text).

	represented_atom(Atom, Text) :-
		(	_Representation_ == atom,
			current_logtalk_flag(unicode, unsupported) ->
			Text = Atom
		;	native_atom_codes(Atom, Codes),
			rdf_text(_Representation_)::from_codes(Codes, Text)
		).

	lexical_atom(Text, Atom) :-
		(	_Representation_ == atom,
			current_logtalk_flag(unicode, unsupported) ->
			Atom = Text
		;	rdf_text(_Representation_)::to_codes(Text, Codes),
			rdf_text(codes)::to_native_codes(Codes, NativeCodes),
			atom_codes(Atom, NativeCodes)
		).

	native_atom_codes(Atom, Codes) :-
		atom_codes(Atom, NativeCodes),
		rdf_text(codes)::from_native_codes(NativeCodes, Codes).

	negative_numeric_term(literal(Text, Datatype)) :-
		numeric_type(Datatype, Name),
		xsd_value(Name, Text, Value),
		negative_numeric_value(Value).

	negative_numeric_value(negative_zero).
	negative_numeric_value(negative_infinity).
	negative_numeric_value(decimal(Unscaled, _)) :-
		Unscaled < 0.
	negative_numeric_value(Value) :-
		number(Value),
		Value < 0.

	round_numeric(Function, literal(Text, Datatype), literal(ResultText, ResultDatatype)) :-
		numeric_type(Datatype, Name),
		xsd_value(Name, Text, Value),
		xsd_datatypes(_Representation_)::numeric_promotion(Name, Name, ResultName),
		xsd_datatypes(_Representation_)::promote_numeric(Name, Value, ResultName, Promoted),
		round_numeric_value(Function, ResultName, Promoted, Result),
		xsd_datatypes(_Representation_)::datatype_iri(ResultName, ResultDatatype),
		cast_string_value(ResultName, Result, ResultText).

	round_numeric_value(_, integer, Value, Value).
	round_numeric_value(Function, decimal, decimal(Unscaled, Scale), decimal(Rounded, 0)) :-
		decimal_integer_fraction(Unscaled, Scale, Integer, Fraction),
		round_decimal_integer(Function, Unscaled, Integer, Fraction, Rounded).
	round_numeric_value(_, Name, Value, Value) :-
		(Name == float; Name == double),
		(Value == nan; Value == positive_infinity; Value == negative_infinity; Value == negative_zero),
		!.
	round_numeric_value(Function, Name, Value, Rounded) :-
		(Name == float; Name == double),
		number(Value),
		(	abs(Value) >= 4503599627370496.0 ->
			Rounded = Value
		;	round_floating_integer(Function, Value, Integer),
			(	Integer =:= 0, Value < 0 ->
				Rounded = negative_zero
			;	Rounded is float(Integer)
			)
		).

	decimal_integer_fraction(Unscaled, Scale, Integer, Fraction) :-
		Absolute is abs(Unscaled),
		number_codes(Absolute, Codes),
		length(Codes, Length),
		(	Scale =:= 0 ->
			Integer = Absolute,
			Fraction = zero
		;	Scale > Length ->
			Integer = 0,
			Fraction = less
		;	IntegerLength is Length - Scale,
			length(IntegerCodes, IntegerLength),
			append(IntegerCodes, FractionCodes, Codes),
			decimal_integer_codes(IntegerCodes, Integer),
			decimal_fraction_class(FractionCodes, Fraction)
		).

	decimal_integer_codes([], 0) :-
		!.
	decimal_integer_codes(Codes, Integer) :-
		number_codes(Integer, Codes).

	decimal_fraction_class([First| Rest], Class) :-
		(	First < 0'5 ->
			(	First == 0'0,
				all_zero_digits(Rest) ->
				Class = zero
			;	Class = less
			)
		;	First > 0'5 ->
			Class = greater
		;	all_zero_digits(Rest) ->
			Class = half
		;	Class = greater
		).

	all_zero_digits([]).
	all_zero_digits([0'0| Digits]) :-
		all_zero_digits(Digits).

	round_decimal_integer(floor, Unscaled, Integer, Fraction, Rounded) :-
		(	Unscaled < 0 ->
			(	Fraction == zero ->
				Rounded is -Integer
			;	Rounded is -Integer - 1
			)
		;	Rounded = Integer
		).
	round_decimal_integer(ceil, Unscaled, Integer, Fraction, Rounded) :-
		(	Unscaled < 0 ->
			Rounded is -Integer
		;	Fraction == zero ->
			Rounded = Integer
		;	Rounded is Integer + 1
		).
	round_decimal_integer(round, Unscaled, Integer, Fraction, Rounded) :-
		(	Unscaled < 0 ->
			(	Fraction == greater ->
				Rounded is -Integer - 1
			;	Rounded is -Integer
			)
		;	(Fraction == half; Fraction == greater) ->
			Rounded is Integer + 1
		;	Rounded = Integer
		).

	round_floating_integer(floor, Value, Integer) :-
		Integer is floor(Value).
	round_floating_integer(ceil, Value, Integer) :-
		Integer is ceiling(Value).
	round_floating_integer(round, Value, Integer) :-
		Floor is floor(Value),
		(	Value - Floor >= 0.5 ->
			Integer is Floor + 1
		;	Integer = Floor
		).

	date_time_function(Function, literal(Text, Datatype), Value) :-
		xsd_datatypes(_Representation_)::subtype(Datatype, dateTime),
		xsd_value(Datatype, Text, DateTime),
		date_time_result(Function, Text, DateTime, Value).

	date_time_result(year, _, dateTime(Year, _, _, _, _, _, _), Value) :-
		integer_term(Year, Value).
	date_time_result(month, _, dateTime(_, Month, _, _, _, _, _), Value) :-
		integer_term(Month, Value).
	date_time_result(day, _, dateTime(_, _, Day, _, _, _, _), Value) :-
		integer_term(Day, Value).
	date_time_result(hours, Text, _, Value) :-
		date_time_lexical_time(Text, [High, Low, 0':| _]),
		Hour is (High - 0'0) * 10 + Low - 0'0,
		integer_term(Hour, Value).
	date_time_result(minutes, _, dateTime(_, _, _, _, Minutes, _, _), Value) :-
		integer_term(Minutes, Value).
	date_time_result(seconds, _, dateTime(_, _, _, _, _, Seconds, _), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#decimal')) :-
		(	integer(Seconds) ->
			Decimal = decimal(Seconds, 0)
		;	Decimal = Seconds
		),
		cast_string_value(decimal, Decimal, Lexical).
	date_time_result(timezone, _, dateTime(_, _, _, _, _, _, Timezone), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#dayTimeDuration')) :-
		integer(Timezone),
		Seconds is Timezone * 60,
		xsd_datatypes(_Representation_)::lexical(dayTimeDuration, duration(0, Seconds), Lexical).
	date_time_result(tz, Text, _, literal(Timezone, 'http://www.w3.org/2001/XMLSchema#string')) :-
		date_time_lexical_time(Text, Time),
		(	append(_, [0'Z], Time) ->
			Codes = [0'Z]
		;	append(_, [Sign, HourHigh, HourLow, 0':, MinuteHigh, MinuteLow], Time),
			(Sign == 0'+; Sign == 0'-) ->
			Codes = [Sign, HourHigh, HourLow, 0':, MinuteHigh, MinuteLow]
		;	Codes = []
		),
		rdf_text(_Representation_)::from_codes(Codes, Timezone).

	date_time_lexical_time(Text, Time) :-
		rdf_text(_Representation_)::to_codes(Text, Codes),
		append(_, [0'T| Time], Codes).

	integer_term(Integer, literal(Text, 'http://www.w3.org/2001/XMLSchema#integer')) :-
		number_codes(Integer, Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).

	term_test(is_iri, Term, Truth) :-
		term_kind(Term, iri, Truth).
	term_test(is_blank, Term, Truth) :-
		term_kind(Term, bnode, Truth).
	term_test(is_triple, Term, Truth) :-
		(	rdf(_Representation_)::is_triple_term(Term) -> Truth = true; Truth = false ).
	term_test(is_literal, Term, Truth) :-
		(	rdf(_Representation_)::is_literal(Term) ->
			Truth = true
		;	Truth = false
		).
	term_test(haslang, Term, Truth) :-
		(	rdf(_Representation_)::language_tag(Term, _) -> Truth = true; Truth = false ).
	term_test(haslangdir, Term, Truth) :-
		(	rdf(_Representation_)::base_direction(Term, _) -> Truth = true; Truth = false ).
	term_test(is_numeric, Term, Truth) :-
		(	Term = literal(Text, Datatype),
			numeric_type(Datatype, Name),
			xsd_value(Name, Text, _) ->
			Truth = true
		;	Truth = false
		).

	term_kind(Term, Kind, Truth) :-
		(	functor(Term, Kind, 1) ->
			Truth = true
		;	Truth = false
		).

	numeric_positive(literal(Text, Datatype), literal(ResultText, ResultDatatype)) :-
		numeric_type(Datatype, Name),
		xsd_value(Name, Text, Value),
		xsd_datatypes(_Representation_)::numeric_promotion(Name, Name, ResultName),
		xsd_datatypes(_Representation_)::promote_numeric(Name, Value, ResultName, ResultValue),
		xsd_datatypes(_Representation_)::datatype_iri(ResultName, ResultDatatype),
		cast_string_value(ResultName, ResultValue, ResultText).

	numeric_negation(literal(Text, Datatype), literal(ResultText, ResultDatatype)) :-
		numeric_type(Datatype, Name),
		xsd_value(Name, Text, Value),
		xsd_datatypes(_Representation_)::numeric_negate(Name, Value, ResultName, ResultValue),
		xsd_datatypes(_Representation_)::datatype_iri(ResultName, ResultDatatype),
		cast_string_value(ResultName, ResultValue, ResultText).

	numeric_operation(Operation, literal(LeftText, LeftDatatype), literal(RightText, RightDatatype), literal(Text, Datatype)) :-
		numeric_type(LeftDatatype, LeftName),
		numeric_type(RightDatatype, RightName),
		xsd_value(LeftName, LeftText, LeftValue),
		xsd_value(RightName, RightText, RightValue),
		numeric_operation_value(Operation, LeftName, LeftValue, RightName, RightValue, ResultName, ResultValue),
		xsd_datatypes(_Representation_)::datatype_iri(ResultName, Datatype),
		cast_string_value(ResultName, ResultValue, Text).

	numeric_operation_value(add, LeftName, LeftValue, RightName, RightValue, ResultName, ResultValue) :-
		xsd_datatypes(_Representation_)::numeric_add(LeftName, LeftValue, RightName, RightValue, ResultName, ResultValue).
	numeric_operation_value(subtract, LeftName, LeftValue, RightName, RightValue, ResultName, ResultValue) :-
		xsd_datatypes(_Representation_)::numeric_subtract(LeftName, LeftValue, RightName, RightValue, ResultName, ResultValue).
	numeric_operation_value(multiply, LeftName, LeftValue, RightName, RightValue, ResultName, ResultValue) :-
		xsd_datatypes(_Representation_)::numeric_multiply(LeftName, LeftValue, RightName, RightValue, ResultName, ResultValue).
	numeric_operation_value(divide, LeftName, LeftValue, RightName, RightValue, ResultName, ResultValue) :-
		division_digits(LeftValue, RightValue, Digits),
		xsd_datatypes(_Representation_)::numeric_divide(LeftName, LeftValue, RightName, RightValue, Digits, ResultName, ResultValue).

	division_digits(Left, Right, Digits) :-
		(	exact_magnitude(Left, LeftMagnitude),
			exact_magnitude(Right, RightMagnitude) ->
			DesiredDigits is max(18, 18 + RightMagnitude - LeftMagnitude),
			(	current_prolog_flag(bounded, true),
				current_prolog_flag(max_integer, Maximum) ->
				number_codes(Maximum, MaximumCodes),
				length(MaximumCodes, MaximumLength),
				SafeDigits is MaximumLength - 2 + RightMagnitude - LeftMagnitude,
				Digits is max(0, min(DesiredDigits, SafeDigits))
			;	Digits = DesiredDigits
			)
		;	Digits = 0
		).

	exact_magnitude(Value, Magnitude) :-
		integer(Value),
		!,
		magnitude_codes(Value, Codes),
		length(Codes, Magnitude).
	exact_magnitude(decimal(Unscaled, Scale), Magnitude) :-
		magnitude_codes(Unscaled, Codes),
		length(Codes, Length),
		Magnitude is Length - Scale.

	magnitude_codes(Value, Codes) :-
		number_codes(Value, NumberCodes),
		(	NumberCodes = [0'-| Digits] ->
			Codes = Digits
		;	Codes = NumberCodes
		).

	value(term(Term), Solution, Value) :-
		term_value(Term, Solution, Value).
	value(boolean_expression(Expression), Solution, literal(Text, 'http://www.w3.org/2001/XMLSchema#boolean')) :-
		test(Expression, Solution, Truth),
		Truth \== error,
		represented_atom(Truth, Text).

	string_value(literal(Text, 'http://www.w3.org/2001/XMLSchema#string'), Text).
	string_value(lang_literal(Text, _), Text).
	string_value(dir_lang_literal(Text, _, _), Text).

	plain_string(literal(Text, 'http://www.w3.org/2001/XMLSchema#string'), Text).

	effective_boolean(literal(Text, Datatype), Truth) :-
		!,
		(	Datatype == 'http://www.w3.org/2001/XMLSchema#string' ->
			(	string_codes(Text, []) ->
				Truth = false
			;	Truth = true
			)
		;	Datatype == 'http://www.w3.org/2001/XMLSchema#boolean' ->
			(	xsd_value(boolean, Text, Value) ->
				Truth = Value
			;	Truth = false
			)
		;	numeric_type(Datatype, Name) ->
			(	xsd_value(Name, Text, Value) ->
				numeric_boolean(Value, Truth)
			;	Truth = false
			)
		;	Truth = error
		).
	effective_boolean(lang_literal(Text, _), Truth) :-
		!,
		(	string_codes(Text, []) ->
			Truth = false
		;	Truth = true
		).
	effective_boolean(_, error).

	effective_boolean_12(lang_literal(_, _), error) :-
		!.
	effective_boolean_12(dir_lang_literal(_, _, _), error) :-
		!.
	effective_boolean_12(literal(Text, Datatype), error) :-
		(	Datatype == 'http://www.w3.org/2001/XMLSchema#boolean' ->
			\+ xsd_value(boolean, Text, _)
		;	numeric_type(Datatype, Name),
			\+ xsd_value(Name, Text, _)
		),
		!.
	effective_boolean_12(Term, Truth) :-
		effective_boolean(Term, Truth).

	numeric_boolean(nan, false) :-
		!.
	numeric_boolean(negative_zero, false) :-
		!.
	numeric_boolean(decimal(0, _), false) :-
		!.
	numeric_boolean(Value, false) :-
		number(Value),
		Value >= 0,
		Value =< 0,
		!.
	numeric_boolean(_, true).

	equal_values_12(triple_term(LeftSubject, LeftPredicate, LeftObject), triple_term(RightSubject, RightPredicate, RightObject), Truth) :-
		!,
		equal_values_12(LeftSubject, RightSubject, SubjectTruth),
		equal_values_12(LeftPredicate, RightPredicate, PredicateTruth),
		equal_values_12(LeftObject, RightObject, ObjectTruth),
		truth_and(SubjectTruth, PredicateTruth, PrefixTruth),
		truth_and(PrefixTruth, ObjectTruth, Truth).
	equal_values_12(literal(LeftText, 'http://www.w3.org/2001/XMLSchema#boolean'), literal(RightText, 'http://www.w3.org/2001/XMLSchema#boolean'), Truth) :-
		!,
		(	xsd_value(boolean, LeftText, LeftValue),
			xsd_value(boolean, RightText, RightValue) ->
			(	LeftValue == RightValue -> Truth = true; Truth = false )
		;	Truth = error
		).
	equal_values_12(Left, Right, Truth) :-
		(	known_literal_class(Left, LeftClass, LeftValue),
			known_literal_class(Right, RightClass, RightValue),
			LeftClass \== RightClass ->
			(	known_literal_value(LeftValue),
				known_literal_value(RightValue) ->
				Truth = false
			;	Truth = error
			)
		;	unknown_tagged_literal_comparison(Left, Right) ->
			Truth = error
		;	equal_values(Left, Right, Truth)
		).

	unknown_tagged_literal_comparison(literal(_, Datatype), Tagged) :-
		tagged_literal(Tagged),
		\+ xsd_datatypes(_Representation_)::datatype_iri(_, Datatype).
	unknown_tagged_literal_comparison(Tagged, literal(_, Datatype)) :-
		tagged_literal(Tagged),
		\+ xsd_datatypes(_Representation_)::datatype_iri(_, Datatype).

	tagged_literal(lang_literal(_, _)).
	tagged_literal(dir_lang_literal(_, _, _)).

	known_literal_class(literal(Text, Datatype), Class, Value) :-
		(	Datatype == 'http://www.w3.org/2001/XMLSchema#string' ->
			Class = string,
			Value = text(Text)
		;	Datatype == 'http://www.w3.org/2001/XMLSchema#boolean' ->
			Class = boolean,
			Value = typed(boolean, Text)
		;	numeric_type(Datatype, Name),
			Class = numeric,
			Value = typed(Name, Text)
		).
	known_literal_class(lang_literal(Text, _), language, text(Text)).
	known_literal_class(dir_lang_literal(Text, _, _), directional, text(Text)).

	known_literal_value(text(Text)) :-
		rdf_text(_Representation_)::valid(Text).
	known_literal_value(typed(Name, Text)) :-
		xsd_value(Name, Text, _).

	equal_values(triple_term(LeftSubject, LeftPredicate, LeftObject), triple_term(RightSubject, RightPredicate, RightObject), Truth) :-
		!,
		same_component_value(LeftSubject, RightSubject, SubjectTruth),
		same_component_value(LeftPredicate, RightPredicate, PredicateTruth),
		same_component_value(LeftObject, RightObject, ObjectTruth),
		(	member(error, [SubjectTruth, PredicateTruth, ObjectTruth]) ->
			Truth = error
		;	member(false, [SubjectTruth, PredicateTruth, ObjectTruth]) ->
			Truth = false
		;	Truth = true
		).
	equal_values(dir_lang_literal(LeftText, LeftLanguage, LeftDirection), dir_lang_literal(RightText, RightLanguage, RightDirection), Truth) :-
		!,
		(	LeftText == RightText, LeftLanguage == RightLanguage, LeftDirection == RightDirection ->
			Truth = true
		;	Truth = false
		).
	equal_values(dir_lang_literal(_, _, _), Right, false) :-
		rdf(_Representation_)::is_literal(Right),
		!.
	equal_values(Left, dir_lang_literal(_, _, _), false) :-
		rdf(_Representation_)::is_literal(Left),
		!.
	equal_values(lang_literal(LeftText, LeftLanguage), lang_literal(RightText, RightLanguage), Truth) :-
		!,
		( LeftText == RightText, LeftLanguage == RightLanguage ->
			Truth = true
		; Truth = false
		).
	equal_values(lang_literal(_, _), literal(_, _), false) :-
		!.
	equal_values(literal(_, _), lang_literal(_, _), false) :-
		!.
	equal_values(literal(Text, Datatype), literal(Text, Datatype), true) :-
		xsd_datatypes(_Representation_)::datatype_iri(Name, Datatype),
		\+ xsd_value(Name, Text, _),
		!.
	equal_values(literal(LeftText, LeftDatatype), literal(RightText, RightDatatype), Truth) :-
		!,
		(	numeric_type(LeftDatatype, LeftName),
			numeric_type(RightDatatype, RightName) ->
			numeric_equal(LeftName, LeftText, RightName, RightText, Truth)
		;	LeftDatatype == 'http://www.w3.org/2001/XMLSchema#string',
			RightDatatype == LeftDatatype ->
			(	LeftText == RightText ->
				Truth = true
			;	Truth = false
			)
		;	LeftDatatype == 'http://www.w3.org/2001/XMLSchema#boolean',
			RightDatatype == LeftDatatype ->
			(	xsd_value(boolean, LeftText, LeftValue),
				xsd_value(boolean, RightText, RightValue) ->
				(	LeftValue == RightValue ->
					Truth = true
				;	Truth = false
				)
			;	Truth = error
			)
		;	LeftDatatype == 'http://www.w3.org/2001/XMLSchema#dateTime',
			RightDatatype == LeftDatatype ->
			(	datetime_order(LeftText, RightText, Order) ->
				order_equal_truth(Order, Truth)
			;	Truth = error
			)
		;	LeftDatatype == RightDatatype, LeftText == RightText ->
			Truth = true
		;	Truth = error
		).
	equal_values(Left, Right, Truth) :-
		(	Left == Right ->
			Truth = true
		;	rdf(_Representation_)::is_literal(Left), rdf(_Representation_)::is_literal(Right) ->
			Truth = error
		;	Truth = false
		).

	same_component_value(Left, Right, true) :-
		Left == Right,
		!.
	same_component_value(literal(LeftText, LeftDatatype), literal(RightText, RightDatatype), true) :-
		numeric_type(LeftDatatype, LeftName),
		numeric_type(RightDatatype, RightName),
		xsd_value(LeftName, LeftText, nan),
		xsd_value(RightName, RightText, nan),
		!.
	same_component_value(Left, Right, Truth) :-
		equal_values(Left, Right, Truth).

	numeric_type(Datatype, Name) :-
		xsd_datatypes(_Representation_)::datatype_iri(Name, Datatype),
		xsd_datatypes(_Representation_)::numeric_promotion(Name, Name, _).

	numeric_equal(LeftName, LeftText, RightName, RightText, Truth) :-
		(	numeric_order(LeftName, LeftText, RightName, RightText, Order) ->
			order_equal_truth(Order, Truth)
		;	Truth = error
		).

	numeric_order(LeftName, LeftText, RightName, RightText, Order) :-
		xsd_value(LeftName, LeftText, LeftValue),
		xsd_value(RightName, RightText, RightValue),
		xsd_datatypes(_Representation_)::numeric_promotion(LeftName, RightName, Type),
		xsd_datatypes(_Representation_)::promote_numeric(LeftName, LeftValue, Type, PromotedLeft),
		xsd_datatypes(_Representation_)::promote_numeric(RightName, RightValue, Type, PromotedRight),
		(	(PromotedLeft == nan; PromotedRight == nan) ->
			Order = unordered
		;	xsd_datatypes(_Representation_)::lexical(Type, PromotedLeft, LeftLexical),
			xsd_datatypes(_Representation_)::lexical(Type, PromotedRight, RightLexical),
			xsd_datatypes(_Representation_)::compare(Order, Type, LeftLexical, Type, RightLexical)
		).

	order_equal_truth((=), true) :-
		!.
	order_equal_truth(_, false).

	value_order(literal(LeftText, LeftDatatype), literal(RightText, RightDatatype), Order) :-
		(	numeric_type(LeftDatatype, LeftName),
			numeric_type(RightDatatype, RightName) ->
			numeric_order(LeftName, LeftText, RightName, RightText, Order)
		;	LeftDatatype == 'http://www.w3.org/2001/XMLSchema#string',
			RightDatatype == LeftDatatype ->
			rdf_text(_Representation_)::to_codes(LeftText, LeftCodes),
			rdf_text(_Representation_)::to_codes(RightText, RightCodes),
			compare(Order, LeftCodes, RightCodes)
		;	LeftDatatype == 'http://www.w3.org/2001/XMLSchema#boolean',
			RightDatatype == LeftDatatype ->
			rdf_text(_Representation_)::valid(LeftText),
			rdf_text(_Representation_)::valid(RightText),
			xsd_datatypes(_Representation_)::compare(Order, boolean, LeftText, boolean, RightText)
		;	LeftDatatype == 'http://www.w3.org/2001/XMLSchema#dateTime',
			RightDatatype == LeftDatatype,
			datetime_order(LeftText, RightText, Order)
		).

	datetime_order(LeftText, RightText, Order) :-
		xsd_value(dateTime, LeftText, LeftValue),
		xsd_value(dateTime, RightText, RightValue),
		datetime_timezone(LeftValue, LeftAdjusted),
		datetime_timezone(RightValue, RightAdjusted),
		xsd_datatypes(_Representation_)::lexical(dateTime, LeftAdjusted, LeftLexical),
		xsd_datatypes(_Representation_)::lexical(dateTime, RightAdjusted, RightLexical),
		xsd_datatypes(_Representation_)::compare(Order, dateTime, LeftLexical, dateTime, RightLexical).

	datetime_timezone(dateTime(Year, Month, Day, Hour, Minute, Second, none), Adjusted) :-
		!,
		xsd_datatypes(_Representation_)::adjust_datetime_timezone(dateTime(Year, Month, Day, Hour, Minute, Second, none), 0, Adjusted).
	datetime_timezone(Value, Value).

	relation_truth(_, unordered, false) :-
		!.
	relation_truth(less, (<), true) :-
		!.
	relation_truth(less_or_equal, (<), true) :-
		!.
	relation_truth(less_or_equal, (=), true) :-
		!.
	relation_truth(greater, (>), true) :-
		!.
	relation_truth(greater_or_equal, (>), true) :-
		!.
	relation_truth(greater_or_equal, (=), true) :-
		!.
	relation_truth(_, _, false).

	compare_terms(Order, Left, Right) :-
		literal_order_class(Left, LeftClass),
		literal_order_class(Right, RightClass),
		LeftClass \== RightClass,
		!,
		compare(Order, LeftClass, RightClass).
	compare_terms(Order, Left, Right) :-
		value_order(Left, Right, Order),
		Order \== unordered,
		!.
	compare_terms(Order, Left, Right) :-
		rdf(_Representation_)::compare_terms(Order, Left, Right).

	% Keep literals with value-based ordering together so the fallback ordering
	% for incomparable types cannot contradict that ordering.
	literal_order_class(literal(Text, Datatype), Class) :-
		(	numeric_type(Datatype, Name),
			xsd_value(Name, Text, Value),
			Value \== nan ->
			Class = numeric
		;	Datatype == 'http://www.w3.org/2001/XMLSchema#string' ->
			Class = string
		;	Datatype == 'http://www.w3.org/2001/XMLSchema#boolean',
			xsd_value(boolean, Text, _) ->
			Class = boolean
		;	Datatype == 'http://www.w3.org/2001/XMLSchema#dateTime',
			xsd_value(dateTime, Text, _) ->
			Class = datetime
		;	Class = other
		).
	literal_order_class(lang_literal(_, _), other).
	literal_order_class(dir_lang_literal(_, _, _), other).

	regex_truth(Input, Pattern, Flags, Truth) :-
		string_codes(Input, InputCodes),
		regex_arguments(Pattern, Flags, PreparedPattern, PreparedFlags, _),
		catch(
			(	xpath(codes)::matches(InputCodes, PreparedPattern, PreparedFlags) ->
				Truth = true
			;	Truth = false
			),
			error(xpath_error(_), _),
			Truth = error
		).

	regex_arguments(Pattern, Flags, PreparedPattern, PreparedFlags, Literal) :-
		string_codes(Flags, FlagCodes),
		string_codes(Pattern, PatternCodes),
		(	member(0'q, FlagCodes) ->
			Literal = true,
			literal_regex_flags(FlagCodes, PreparedFlags),
			literal_regex_pattern(PatternCodes, PreparedPattern)
		;	Literal = false,
			PreparedPattern = PatternCodes,
			PreparedFlags = FlagCodes
		).

	literal_regex_flags([], []).
	literal_regex_flags([Code| Codes], Flags) :-
		(	(Code =:= 0'q; Code =:= 0'x) ->
			literal_regex_flags(Codes, Flags)
		;	Flags = [Code| Rest],
			literal_regex_flags(Codes, Rest)
		).

	literal_regex_pattern([], []).
	literal_regex_pattern([Code| Codes], Pattern) :-
		(	member(Code, [0'.,0'\\,0'(,0'),0'|,0'*,0'+,0'?,0'[,0'],0'{,0'},0'^,0'$]) ->
			Pattern = [0'\\, Code| Rest]
		;	Pattern = [Code| Rest]
		),
		literal_regex_pattern(Codes, Rest).

	regex_replacement(false, Replacement, Codes) :-
		string_codes(Replacement, Codes).
	regex_replacement(true, Replacement, PreparedReplacement) :-
		string_codes(Replacement, Codes),
		literal_regex_replacement(Codes, PreparedReplacement).

	literal_regex_replacement([], []).
	literal_regex_replacement([Code| Codes], Replacement) :-
		(	(Code =:= 0'\\; Code =:= 0'$) ->
			Replacement = [0'\\, Code| Rest]
		;	Replacement = [Code| Rest]
		),
		literal_regex_replacement(Codes, Rest).

	truth_not(true, false).
	truth_not(false, true).
	truth_not(error, error).

	truth_and(false, _, false) :-
		!.
	truth_and(_, false, false) :-
		!.
	truth_and(true, true, true) :-
		!.
	truth_and(_, _, error).

	truth_or(true, _, true) :-
		!.
	truth_or(_, true, true) :-
		!.
	truth_or(false, false, false) :-
		!.
	truth_or(_, _, error).

:- end_object.


:- object(sparql_expressions,
	extends(sparql_expressions(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'SPARQL expression evaluation using atom literal lexical forms.'
	]).

:- end_object.
