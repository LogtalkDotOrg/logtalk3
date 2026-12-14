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


:- object(xsd_datatypes(_Representation_)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'XML Schema Definition Language (XSD) 1.1 Part 2 datatypes commonly used with RDF, including lexical and value mappings, comparison, numeric promotion, decimal arithmetic, and dateTime timezone adjustment.',
		parameters is [
			'Representation' - 'Lexical forms representation. Valid values are ``atom``, ``codes``, and ``chars``. The representation does not affect the datatype names (always atoms) nor the values (except for string-based datatypes, whose values are text using the same representation).'
		],
		see_also is [iri(_)]
	]).

	:- public(datatype/1).
	:- mode(datatype(?atom), zero_or_more).
	:- info(datatype/1, [
		comment is 'Enumerates, by backtracking, the local names (e.g. ``integer``, ``dateTime``) of the supported datatypes.',
		argnames is ['Name']
	]).

	:- public(datatype_iri/2).
	:- mode(datatype_iri(?atom, ?atom), zero_or_more).
	:- info(datatype_iri/2, [
		comment is 'Relates the local name of a supported datatype with its IRI (e.g. ``integer`` and ``http://www.w3.org/2001/XMLSchema#integer``).',
		argnames is ['Name', 'IRI']
	]).

	:- public(base_type/2).
	:- mode(base_type(+atom, -atom), zero_or_one_or_error).
	:- info(base_type/2, [
		comment is 'Returns the name of the base type of a supported datatype as per the XSD type derivation hierarchy. Primitive datatypes have ``anyAtomicType`` as their base type. The datatype can be given using its local name or its IRI.',
		argnames is ['Datatype', 'BaseType'],
		exceptions is [
			'``Datatype`` is a variable' - instantiation_error,
			'``Datatype`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype')
		]
	]).

	:- public(valid/2).
	:- mode(valid(+atom, ++text), zero_or_one_or_error).
	:- info(valid/2, [
		comment is 'True iff the lexical form is in the lexical space of the datatype. The lexical form is not whitespace-normalized: leading and trailing whitespace is only accepted by the string datatypes (the ``normalizedString`` and ``token`` datatypes do not accept tabs, line feeds, and carriage returns). The datatype can be given using its local name or its IRI.',
		argnames is ['Datatype', 'Lexical'],
		exceptions is [
			'``Datatype`` is a variable' - instantiation_error,
			'``Datatype`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype')
		]
	]).

	:- public(subtype/2).
	:- mode(subtype(+atom, +atom), zero_or_one).
	:- info(subtype/2, [
		comment is 'True when the first supported datatype is the same as, or derived from, the second datatype. The second datatype may also be ``anyAtomicType``. Datatypes may be given by local name or IRI.',
		argnames is ['Datatype', 'Supertype']
	]).

	:- public(numeric_promotion/3).
	:- mode(numeric_promotion(+atom, +atom, -atom), zero_or_one).
	:- info(numeric_promotion/3, [
		comment is 'Returns the common primitive numeric datatype for XPath and SPARQL arithmetic promotion: ``integer``, ``decimal``, ``float``, or ``double``. Fails if either supported datatype is not numeric. Datatypes may be given by local name or IRI.',
		argnames is ['Datatype1', 'Datatype2', 'PromotedDatatype']
	]).

	:- public(promote_numeric/4).
	:- mode(promote_numeric(+atom, @term, +atom, -term), zero_or_one).
	:- info(promote_numeric/4, [
		comment is 'Promotes a normalized numeric value to the specified numeric datatype. Only the identity conversion and promotions from integer to decimal, float, or double, from decimal to float or double, and from float to double are supported. Fails if the value or conversion is invalid.',
		argnames is ['Datatype', 'Value', 'TargetDatatype', 'PromotedValue']
	]).

	:- public(numeric_negate/4).
	:- mode(numeric_negate(+atom, @term, -atom, -term), zero_or_one).
	:- info(numeric_negate/4, [
		comment is 'Negates a normalized numeric value. Integer subtypes yield an integer result; signed zero, infinities, and NaN are preserved according to IEEE 754.',
		argnames is ['Datatype', 'Value', 'ResultDatatype', 'Result']
	]).

	:- public(numeric_add/6).
	:- mode(numeric_add(+atom, @term, +atom, @term, -atom, -term), zero_or_one).
	:- info(numeric_add/6, [
		comment is 'Adds normalized numeric values after numeric promotion.',
		argnames is ['Datatype1', 'Value1', 'Datatype2', 'Value2', 'ResultDatatype', 'Result']
	]).

	:- public(numeric_subtract/6).
	:- mode(numeric_subtract(+atom, @term, +atom, @term, -atom, -term), zero_or_one).
	:- info(numeric_subtract/6, [
		comment is 'Subtracts normalized numeric values after numeric promotion.',
		argnames is ['Datatype1', 'Value1', 'Datatype2', 'Value2', 'ResultDatatype', 'Result']
	]).

	:- public(numeric_multiply/6).
	:- mode(numeric_multiply(+atom, @term, +atom, @term, -atom, -term), zero_or_one).
	:- info(numeric_multiply/6, [
		comment is 'Multiplies normalized numeric values after numeric promotion.',
		argnames is ['Datatype1', 'Value1', 'Datatype2', 'Value2', 'ResultDatatype', 'Result']
	]).

	:- public(numeric_divide/7).
	:- mode(numeric_divide(+atom, @term, +atom, @term, +integer, -atom, -term), zero_or_one).
	:- info(numeric_divide/7, [
		comment is 'Divides normalized numeric values after promotion. Integer division returns decimal. FractionalDigits specifies the decimal result scale and round-half-to-even; it does not affect float or double results. Decimal and integer division by zero fails.',
		argnames is ['Datatype1', 'Value1', 'Datatype2', 'Value2', 'FractionalDigits', 'ResultDatatype', 'Result']
	]).

	:- public(decimal_add/3).
	:- mode(decimal_add(+compound, +compound, -compound), zero_or_one).
	:- info(decimal_add/3, [
		comment is 'Adds two decimal(Unscaled, Scale) values and returns a normalized decimal value.',
		argnames is ['Decimal1', 'Decimal2', 'Result']
	]).

	:- public(decimal_subtract/3).
	:- mode(decimal_subtract(+compound, +compound, -compound), zero_or_one).
	:- info(decimal_subtract/3, [
		comment is 'Subtracts the second decimal(Unscaled, Scale) value from the first and returns a normalized decimal value.',
		argnames is ['Decimal1', 'Decimal2', 'Result']
	]).

	:- public(decimal_multiply/3).
	:- mode(decimal_multiply(+compound, +compound, -compound), zero_or_one).
	:- info(decimal_multiply/3, [
		comment is 'Multiplies two decimal(Unscaled, Scale) values and returns a normalized decimal value.',
		argnames is ['Decimal1', 'Decimal2', 'Result']
	]).

	:- public(decimal_divide/4).
	:- mode(decimal_divide(+compound, +compound, +integer, -compound), zero_or_one).
	:- info(decimal_divide/4, [
		comment is 'Divides two decimal(Unscaled, Scale) values, rounding to the specified number of fractional digits using round-half-to-even. Fails for a zero divisor or invalid arguments.',
		argnames is ['Decimal1', 'Decimal2', 'FractionalDigits', 'Result']
	]).

	:- public(adjust_datetime_timezone/3).
	:- mode(adjust_datetime_timezone(+compound, +term, -compound), zero_or_one).
	:- info(adjust_datetime_timezone/3, [
		comment is 'Changes the timezone of a normalized dateTime value. Timezones are offsets in minutes from -840 to 840, or ``none``. Removing a timezone preserves local fields; adding one to a value without a timezone attaches it without changing the fields.',
		argnames is ['DateTime', 'Timezone', 'AdjustedDateTime']
	]).

	:- public(value/3).
	:- mode(value(+atom, ++text, -term), zero_or_one_or_error).
	:- info(value/3, [
		comment is 'Maps a lexical form to its value in the value space of the datatype. Fails if the lexical form is not in the lexical space of the datatype. The value representation depends on the datatype: ``true`` or ``false`` for ``boolean``; text for the string-based datatypes and ``anyURI``; integers for the integer datatypes; ``decimal(Unscaled, Scale)`` for ``decimal`` (with the scale normalized to have no trailing zeros); floats or the atoms ``positive_infinity``, ``negative_infinity``, ``negative_zero`` and ``nan`` for ``float`` and ``double``; ``duration(Months, Seconds)`` for ``duration``, ``yearMonthDuration``, and ``dayTimeDuration``; ``dateTime(Year, Month, Day, Hour, Minute, Second, Timezone)``, ``date(Year, Month, Day, Timezone)``, ``time(Hour, Minute, Second, Timezone)``, ``g_year_month(Year, Month, Timezone)``, ``g_year(Year, Timezone)``, ``g_month_day(Month, Day, Timezone)``, ``g_month(Month, Timezone)``, and ``g_day(Day, Timezone)`` for the date and time datatypes (with ``dateTimeStamp`` using ``dateTime`` values); and lists of octets for ``hexBinary`` and ``base64Binary``. Seconds are integers or ``decimal(Unscaled, Scale)`` terms (when with a fractional part). Timezones are ``none`` or an offset in minutes. The 24:00:00 end-of-day time is mapped to the next day. The datatype can be given using its local name or its IRI.',
		argnames is ['Datatype', 'Lexical', 'Value'],
		exceptions is [
			'``Datatype`` is a variable' - instantiation_error,
			'``Datatype`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype')
		]
	]).

	:- public(lexical/3).
	:- mode(lexical(+atom, @term, -text), zero_or_one_or_error).
	:- info(lexical/3, [
		comment is 'Maps a value of the datatype (see the ``value/3`` predicate) to its canonical lexical form. Fails if the argument is not a normalized value of the datatype.',
		argnames is ['Datatype', 'Value', 'Lexical'],
		exceptions is [
			'``Datatype`` is a variable' - instantiation_error,
			'``Datatype`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype')
		]
	]).

	:- public(compare/5).
	:- mode(compare(?atom, +atom, ++text, +atom, ++text), zero_or_one_or_error).
	:- info(compare/5, [
		comment is 'Compares the values of two lexical forms in the value space. Fails if any of the lexical forms is not in the lexical space of its datatype, if the datatypes have incomparable value spaces, or if the values are incomparable (the ``nan`` value; date and time values with and without timezone whose order is indeterminate as per the XSD 1.1 rules, i.e. when the order depends on the unspecified timezone offset, which can be at most 14 hours; and ``duration`` values whose order differs across the four XSD reference dates). The comparable value spaces are: the numeric datatypes (integers and decimals are compared exactly; when comparing with ``float`` or ``double`` values, both values are promoted to floating-point numbers; the infinities are the smallest and largest values and negative zero equals zero); the string datatypes (``string``, ``normalizedString``, ``token``, ``language``, ``Name``, ``NCName``, ``NMTOKEN``, ``ID``, ``IDREF``, and ``ENTITY``) and ``anyURI`` (compared using the code point order, which is not defined by XSD); ``boolean`` (``false`` is smaller than ``true``, which is not defined by XSD); ``hexBinary`` and ``base64Binary`` (compared by lexicographic order of their octets, which is not defined by XSD); the duration datatypes (``duration``, ``yearMonthDuration``, and ``dayTimeDuration``, which are partially ordered using the four XSD reference dates); and the date and time datatypes (``dateTime`` and ``dateTimeStamp``, ``date``, ``time``, ``gYearMonth``, ``gYear``, ``gMonthDay``, ``gDay``, and ``gMonth``; values of different datatypes, except ``dateTime`` and ``dateTimeStamp``, are incomparable). The datatypes can be given using their local names or their IRIs.',
		argnames is ['Order', 'Datatype1', 'Lexical1', 'Datatype2', 'Lexical2'],
		exceptions is [
			'``Datatype1`` or ``Datatype2`` is a variable' - instantiation_error,
			'``Datatype1`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype1'),
			'``Datatype2`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype2')
		]
	]).

	:- public(equal/4).
	:- mode(equal(+atom, ++text, +atom, ++text), zero_or_one_or_error).
	:- info(equal/4, [
		comment is 'True iff the values of two lexical forms are equal in the value space. Values are equal when the ``compare/5`` predicate would return ``=`` with the exception of the ``nan`` value, which is equal to itself (as it is a single value). Lexical forms that are not in the lexical space of their datatype, and values of datatypes with different value spaces, are never equal.',
		argnames is ['Datatype1', 'Lexical1', 'Datatype2', 'Lexical2'],
		exceptions is [
			'``Datatype1`` or ``Datatype2`` is a variable' - instantiation_error,
			'``Datatype1`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype1'),
			'``Datatype2`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype2')
		]
	]).

	:- public(canonical/3).
	:- mode(canonical(+atom, ++text, -text), zero_or_one_or_error).
	:- info(canonical/3, [
		comment is 'Maps a lexical form to the canonical lexical form of the corresponding value. Fails if the lexical form is not in the lexical space of the datatype.',
		argnames is ['Datatype', 'Lexical', 'Canonical'],
		exceptions is [
			'``Datatype`` is a variable' - instantiation_error,
			'``Datatype`` is not a supported datatype' - domain_error(xsd_datatype, 'Datatype')
		]
	]).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2, reverse/2
	]).

	% public predicates

	datatype(string).
	datatype(normalizedString).
	datatype(token).
	datatype(language).
	datatype('Name').
	datatype('NCName').
	datatype('NMTOKEN').
	datatype('ID').
	datatype('IDREF').
	datatype('ENTITY').
	datatype(anyURI).
	datatype(boolean).
	datatype(decimal).
	datatype(integer).
	datatype(nonPositiveInteger).
	datatype(negativeInteger).
	datatype(long).
	datatype(int).
	datatype(short).
	datatype(byte).
	datatype(nonNegativeInteger).
	datatype(unsignedLong).
	datatype(unsignedInt).
	datatype(unsignedShort).
	datatype(unsignedByte).
	datatype(positiveInteger).
	datatype(float).
	datatype(double).
	datatype(duration).
	datatype(yearMonthDuration).
	datatype(dayTimeDuration).
	datatype(dateTime).
	datatype(dateTimeStamp).
	datatype(time).
	datatype(date).
	datatype(gYearMonth).
	datatype(gYear).
	datatype(gMonthDay).
	datatype(gDay).
	datatype(gMonth).
	datatype(hexBinary).
	datatype(base64Binary).

	datatype_iri(Name, IRI) :-
		(	nonvar(IRI) ->
			atom_concat('http://www.w3.org/2001/XMLSchema#', Name0, IRI),
			once(datatype(Name0)),
			Name = Name0
		;	nonvar(Name) ->
			once(datatype(Name)),
			atom_concat('http://www.w3.org/2001/XMLSchema#', Name, IRI)
		;	datatype(Name),
			atom_concat('http://www.w3.org/2001/XMLSchema#', Name, IRI)
		).

	base_type(Datatype, BaseType) :-
		datatype_name(Datatype, Name),
		base_type_(Name, BaseType),
		!.

	subtype(Datatype, Supertype) :-
		datatype_name(Datatype, Name),
		supertype_name(Supertype, SupertypeName),
		subtype_name(Name, SupertypeName),
		!.

	supertype_name(Supertype, anyAtomicType) :-
		nonvar(Supertype),
		(	Supertype == anyAtomicType
		;	Supertype == 'http://www.w3.org/2001/XMLSchema#anyAtomicType'
		),
		!.
	supertype_name(Supertype, Name) :-
		datatype_name(Supertype, Name).

	subtype_name(Name, Name).
	subtype_name(Name, Supertype) :-
		base_type_(Name, BaseType),
		BaseType \== anyAtomicType,
		subtype_name(BaseType, Supertype).
	subtype_name(Name, anyAtomicType) :-
		base_type_(Name, _).

	numeric_promotion(Datatype1, Datatype2, PromotedDatatype) :-
		datatype_name(Datatype1, Name1),
		datatype_name(Datatype2, Name2),
		numeric_rank(Name1, Rank1),
		numeric_rank(Name2, Rank2),
		Rank is max(Rank1, Rank2),
		numeric_rank(PromotedDatatype, Rank),
		!.

	numeric_rank(integer, 0).
	numeric_rank(decimal, 1).
	numeric_rank(float, 2).
	numeric_rank(double, 3).
	numeric_rank(Name, 0) :-
		Name \== integer,
		integer_bounds(Name, _, _).

	promote_numeric(Datatype, Value, TargetDatatype, PromotedValue) :-
		datatype_name(Datatype, Name),
		datatype_name(TargetDatatype, TargetName),
		numeric_rank(Name, SourceRank),
		numeric_rank(TargetName, TargetRank),
		TargetRank >= SourceRank,
		(	TargetRank =:= 0 ->
			(TargetName == integer; TargetName == Name)
		;	true
		),
		lexical(Name, Value, _),
		promote_numeric_value(SourceRank, TargetRank, Value, PromotedValue),
		!.

	promote_numeric_value(Rank, Rank, Value, Value) :-
		!.
	promote_numeric_value(0, 1, Integer, decimal(Integer, 0)) :-
		!.
	promote_numeric_value(SourceRank, TargetRank, Value, PromotedValue) :-
		SourceRank =< 1,
		TargetRank >= 2,
		!,
		(	SourceRank =:= 0 ->
			number_codes(Value, Codes)
		;	decimal_codes(Value, Codes)
		),
		(	TargetRank =:= 2 ->
			Kind = float
		;	Kind = double
		),
		phrase(float_lexical(Kind, PromotedValue), Codes).
	promote_numeric_value(2, 3, Value, Value).

	numeric_negate(Datatype, Value, ResultDatatype, Result) :-
		numeric_promotion(Datatype, Datatype, ResultDatatype),
		promote_numeric(Datatype, Value, ResultDatatype, Promoted),
		numeric_negated(ResultDatatype, Promoted, Result),
		!.

	numeric_negated(integer, Value, Result) :-
		Result is -Value.
	numeric_negated(decimal, decimal(Unscaled, Scale), decimal(Result, Scale)) :-
		Result is -Unscaled.
	numeric_negated(float, Value, Result) :-
		floating_negated(Value, Result).
	numeric_negated(double, Value, Result) :-
		floating_negated(Value, Result).

	floating_negated(nan, nan) :-
		!.
	floating_negated(positive_infinity, negative_infinity) :-
		!.
	floating_negated(negative_infinity, positive_infinity) :-
		!.
	floating_negated(negative_zero, 0.0) :-
		!.
	floating_negated(Value, negative_zero) :-
		floating_zero(Value),
		!.
	floating_negated(Value, Result) :-
		Result is -Value.

	numeric_add(Datatype1, Value1, Datatype2, Value2, ResultDatatype, Result) :-
		numeric_binary(add, Datatype1, Value1, Datatype2, Value2, 0, ResultDatatype, Result).

	numeric_subtract(Datatype1, Value1, Datatype2, Value2, ResultDatatype, Result) :-
		numeric_binary(subtract, Datatype1, Value1, Datatype2, Value2, 0, ResultDatatype, Result).

	numeric_multiply(Datatype1, Value1, Datatype2, Value2, ResultDatatype, Result) :-
		numeric_binary(multiply, Datatype1, Value1, Datatype2, Value2, 0, ResultDatatype, Result).

	numeric_divide(Datatype1, Value1, Datatype2, Value2, FractionalDigits, ResultDatatype, Result) :-
		integer(FractionalDigits),
		FractionalDigits >= 0,
		numeric_binary(divide, Datatype1, Value1, Datatype2, Value2, FractionalDigits, ResultDatatype, Result).

	numeric_binary(Operation, Datatype1, Value1, Datatype2, Value2, FractionalDigits, ResultDatatype, Result) :-
		numeric_promotion(Datatype1, Datatype2, CommonDatatype),
		(	Operation == divide, CommonDatatype == integer ->
			ResultDatatype = decimal
		;	ResultDatatype = CommonDatatype
		),
		promote_numeric(Datatype1, Value1, ResultDatatype, Promoted1),
		promote_numeric(Datatype2, Value2, ResultDatatype, Promoted2),
		numeric_binary_values(Operation, ResultDatatype, Promoted1, Promoted2, FractionalDigits, Result),
		!.

	numeric_binary_values(add, integer, Value1, Value2, _, Result) :-
		Result is Value1 + Value2.
	numeric_binary_values(subtract, integer, Value1, Value2, _, Result) :-
		Result is Value1 - Value2.
	numeric_binary_values(multiply, integer, Value1, Value2, _, Result) :-
		Result is Value1 * Value2.
	numeric_binary_values(add, decimal, Value1, Value2, _, Result) :-
		decimal_add(Value1, Value2, Result).
	numeric_binary_values(subtract, decimal, Value1, Value2, _, Result) :-
		decimal_subtract(Value1, Value2, Result).
	numeric_binary_values(multiply, decimal, Value1, Value2, _, Result) :-
		decimal_multiply(Value1, Value2, Result).
	numeric_binary_values(divide, decimal, Value1, Value2, FractionalDigits, Result) :-
		decimal_divide(Value1, Value2, FractionalDigits, Result).
	numeric_binary_values(Operation, Type, Value1, Value2, _, Result) :-
		once((Type == float; Type == double)),
		floating_binary(Operation, Type, Value1, Value2, Result).

	floating_binary(subtract, Type, Value1, Value2, Result) :-
		!,
		floating_negated(Value2, Negated),
		floating_binary(add, Type, Value1, Negated, Result).
	floating_binary(Operation, Type, Value1, Value2, Result) :-
		floating_parts(Value1, Kind1, Sign1, Number1),
		floating_parts(Value2, Kind2, Sign2, Number2),
		floating_result(Operation, Type, Kind1, Sign1, Number1, Kind2, Sign2, Number2, Result).

	floating_parts(nan, nan, positive, 0.0) :-
		!.
	floating_parts(positive_infinity, infinity, positive, 0.0) :-
		!.
	floating_parts(negative_infinity, infinity, negative, 0.0) :-
		!.
	floating_parts(negative_zero, zero, negative, 0.0) :-
		!.
	floating_parts(Value, zero, positive, Value) :-
		floating_zero(Value),
		!.
	floating_parts(Value, finite, Sign, Value) :-
		(	Value < 0.0 ->
			Sign = negative
		;	Sign = positive
		).

	floating_zero(Value) :-
		Value >= 0.0,
		Value =< 0.0.

	floating_result(_, _, nan, _, _, _, _, _, nan) :-
		!.
	floating_result(_, _, _, _, _, nan, _, _, nan) :-
		!.
	floating_result(add, _, infinity, Sign1, _, infinity, Sign2, _, Result) :-
		!,
		(	Sign1 == Sign2 ->
			signed_infinity(Sign1, Result)
		;	Result = nan
		).
	floating_result(add, _, infinity, Sign, _, _, _, _, Result) :-
		!,
		signed_infinity(Sign, Result).
	floating_result(add, _, _, _, _, infinity, Sign, _, Result) :-
		!,
		signed_infinity(Sign, Result).
	floating_result(add, _, zero, Sign1, _, zero, Sign2, _, Result) :-
		!,
		(	Sign1 == negative, Sign2 == negative ->
			Result = negative_zero
		;	Result = 0.0
		).
	floating_result(add, Type, _, _, Number1, _, _, Number2, Result) :-
		!,
		floating_finite(add, Type, Number1, Number2, positive, Result).
	floating_result(multiply, _, Kind1, Sign1, _, Kind2, Sign2, _, Result) :-
		(Kind1 == infinity; Kind2 == infinity),
		!,
		(	(Kind1 == zero; Kind2 == zero) ->
			Result = nan
		;	product_sign(Sign1, Sign2, Sign),
			signed_infinity(Sign, Result)
		).
	floating_result(multiply, _, Kind1, Sign1, _, Kind2, Sign2, _, Result) :-
		(Kind1 == zero; Kind2 == zero),
		!,
		product_sign(Sign1, Sign2, Sign),
		signed_zero(Sign, Result).
	floating_result(multiply, Type, finite, Sign1, Number1, finite, Sign2, Number2, Result) :-
		!,
		product_sign(Sign1, Sign2, Sign),
		floating_finite(multiply, Type, Number1, Number2, Sign, Result).
	floating_result(divide, _, Kind1, _, _, Kind2, _, _, nan) :-
		(Kind1 == zero, Kind2 == zero; Kind1 == infinity, Kind2 == infinity),
		!.
	floating_result(divide, _, Kind1, Sign1, _, Kind2, Sign2, _, Result) :-
		(Kind1 == infinity; Kind2 == zero),
		!,
		product_sign(Sign1, Sign2, Sign),
		signed_infinity(Sign, Result).
	floating_result(divide, _, Kind1, Sign1, _, Kind2, Sign2, _, Result) :-
		(Kind1 == zero; Kind2 == infinity),
		!,
		product_sign(Sign1, Sign2, Sign),
		signed_zero(Sign, Result).
	floating_result(divide, Type, finite, Sign1, Number1, finite, Sign2, Number2, Result) :-
		product_sign(Sign1, Sign2, Sign),
		floating_finite(divide, Type, Number1, Number2, Sign, Result).

	product_sign(Sign, Sign, positive) :-
		!.
	product_sign(_, _, negative).

	signed_infinity(positive, positive_infinity).
	signed_infinity(negative, negative_infinity).

	signed_zero(positive, 0.0).
	signed_zero(negative, negative_zero).

	floating_finite(Operation, Type, Number1, Number2, ZeroSign, Result) :-
		catch(
			floating_calculate(Operation, Number1, Number2, Calculated),
			Error,
			floating_calculation_error(Error, Operation, Number1, Number2, ZeroSign, Calculated)
		),
		(	Calculated == positive_infinity ->
			Result = Calculated
		;	Calculated == negative_infinity ->
			Result = Calculated
		;	Calculated == negative_zero ->
			Result = Calculated
		;	float_limits(double, Maximum, _),
			abs(Calculated) > Maximum ->
			(	Calculated < 0.0 ->
				Result = negative_infinity
			;	Result = positive_infinity
			)
		;	floating_zero(Calculated) ->
			signed_zero(ZeroSign, Result)
		;	Type == float ->
			round_backend_single(Calculated, Result)
		;	Result = Calculated
		).

	floating_calculate(add, Number1, Number2, Result) :-
		Result is Number1 + Number2.
	floating_calculate(multiply, Number1, Number2, Result) :-
		Result is Number1 * Number2.
	floating_calculate(divide, Number1, Number2, Result) :-
		Result is Number1 / Number2.

	floating_calculation_error(error(evaluation_error(float_underflow), _), _, _, _, Sign, Result) :-
		!,
		signed_zero(Sign, Result).
	floating_calculation_error(error(evaluation_error(float_overflow), _), add, Number1, _, _, Result) :-
		!,
		(	Number1 < 0.0 ->
			Result = negative_infinity
		;	Result = positive_infinity
		).
	floating_calculation_error(error(evaluation_error(float_overflow), _), _, _, _, Sign, Result) :-
		!,
		signed_infinity(Sign, Result).
	floating_calculation_error(Error, _, _, _, _, _) :-
		throw(Error).

	% Convert the backend float to its exact binary rational before rounding to
	% single precision; its printed decimal form may lie across a midpoint.
	round_backend_single(Value, Result) :-
		(	Value < 0.0 ->
			Negative = true,
			Magnitude is -Value
		;	Negative = false,
			Magnitude = Value
		),
		(	Magnitude > 3.5e38 ->
			infinity(Negative, Result)
		;	Magnitude < 1.0e-46 ->
			zero(Negative, Result)
		;	normalize_binary_float(Magnitude, 0, Normalized, Exponent),
			Significand is floor(Normalized * 4503599627370496.0),
			Power is Exponent - 52,
			number_codes(Significand, Digits),
			(	Power >= 0 ->
				multiply_digit_codes_power(Digits, 2, Power, DecimalDigits),
				DecimalExponent = 0
			;	Count is -Power,
				multiply_digit_codes_power(Digits, 5, Count, DecimalDigits),
				DecimalExponent = Power
			),
			single_float_value(Negative, DecimalDigits, [], DecimalExponent, Result)
		).

	normalize_binary_float(Value, Exponent, Normalized, ResultExponent) :-
		(	Value >= 2.0 ->
			NextValue is Value / 2.0,
			NextExponent is Exponent + 1,
			normalize_binary_float(NextValue, NextExponent, Normalized, ResultExponent)
		;	Value < 1.0 ->
			NextValue is Value * 2.0,
			NextExponent is Exponent - 1,
			normalize_binary_float(NextValue, NextExponent, Normalized, ResultExponent)
		;	Normalized = Value,
			ResultExponent = Exponent
		).

	multiply_digit_codes_power(Digits, _, 0, Digits) :-
		!.
	multiply_digit_codes_power(Digits, Factor, Count, Result) :-
		reverse(Digits, Reversed),
		multiply_reversed_digit_codes(Reversed, Factor, 0, ReversedProduct),
		reverse(ReversedProduct, Product),
		NextCount is Count - 1,
		multiply_digit_codes_power(Product, Factor, NextCount, Result).

	multiply_reversed_digit_codes([], _, 0, []) :-
		!.
	multiply_reversed_digit_codes([], Factor, Carry, [Code| Codes]) :-
		Code is 0'0 + Carry mod 10,
		NextCarry is Carry // 10,
		multiply_reversed_digit_codes([], Factor, NextCarry, Codes).
	multiply_reversed_digit_codes([Code| Codes], Factor, Carry, [ProductCode| ProductCodes]) :-
		Product is (Code - 0'0) * Factor + Carry,
		ProductCode is 0'0 + Product mod 10,
		NextCarry is Product // 10,
		multiply_reversed_digit_codes(Codes, Factor, NextCarry, ProductCodes).

	base_type_(normalizedString, string).
	base_type_(token, normalizedString).
	base_type_(language, token).
	base_type_('Name', token).
	base_type_('NCName', 'Name').
	base_type_('NMTOKEN', token).
	base_type_('ID', 'NCName').
	base_type_('IDREF', 'NCName').
	base_type_('ENTITY', 'NCName').
	base_type_(integer, decimal).
	base_type_(nonPositiveInteger, integer).
	base_type_(negativeInteger, nonPositiveInteger).
	base_type_(long, integer).
	base_type_(int, long).
	base_type_(short, int).
	base_type_(byte, short).
	base_type_(nonNegativeInteger, integer).
	base_type_(unsignedLong, nonNegativeInteger).
	base_type_(unsignedInt, unsignedLong).
	base_type_(unsignedShort, unsignedInt).
	base_type_(unsignedByte, unsignedShort).
	base_type_(positiveInteger, nonNegativeInteger).
	base_type_(yearMonthDuration, duration).
	base_type_(dayTimeDuration, duration).
	base_type_(dateTimeStamp, dateTime).
	base_type_(Name, anyAtomicType) :-
		primitive(Name).

	primitive(string).
	primitive(anyURI).
	primitive(boolean).
	primitive(decimal).
	primitive(float).
	primitive(double).
	primitive(duration).
	primitive(dateTime).
	primitive(time).
	primitive(date).
	primitive(gYearMonth).
	primitive(gYear).
	primitive(gMonthDay).
	primitive(gDay).
	primitive(gMonth).
	primitive(hexBinary).
	primitive(base64Binary).

	valid(Datatype, Lexical) :-
		datatype_name(Datatype, Name),
		text_codes(Lexical, Codes),
		value_codes(Name, Codes, _),
		!.

	value(Datatype, Lexical, Value) :-
		datatype_name(Datatype, Name),
		text_codes(Lexical, Codes),
		value_codes(Name, Codes, Value0),
		!,
		(	text_datatype(Name) ->
			codes_text(Value0, Value)
		;	Value = Value0
		).

	lexical(Datatype, Value, Lexical) :-
		datatype_name(Datatype, Name),
		(	text_datatype(Name) ->
			text_codes(Value, Value0)
		;	Value0 = Value
		),
		lexical_codes(Name, Value0, Codes),
		% only normalized values of the datatype are accepted
		value_codes(Name, Codes, ReparsedValue),
		ReparsedValue == Value0,
		!,
		codes_text(Codes, Lexical).

	canonical(Datatype, Lexical, Canonical) :-
		value(Datatype, Lexical, Value),
		lexical(Datatype, Value, Canonical),
		!.

	adjust_datetime_timezone(DateTime, Timezone, AdjustedDateTime) :-
		nonvar(Timezone),
		valid_timezone_value(Timezone),
		lexical(dateTime, DateTime, _),
		DateTime = dateTime(Year, Month, Day, Hour, Minute, Second, OriginalTimezone),
		(	Timezone == none ->
			AdjustedDateTime = dateTime(Year, Month, Day, Hour, Minute, Second, none)
		;	OriginalTimezone == none ->
			AdjustedDateTime = dateTime(Year, Month, Day, Hour, Minute, Second, Timezone)
		;	TotalMinutes is Hour * 60 + Minute + Timezone - OriginalTimezone,
			MinuteOfDay is TotalMinutes mod 1440,
			DayOffset is (TotalMinutes - MinuteOfDay) // 1440,
			AdjustedHour is MinuteOfDay // 60,
			AdjustedMinute is MinuteOfDay mod 60,
			shift_date(DayOffset, Year, Month, Day, AdjustedYear, AdjustedMonth, AdjustedDay),
			AdjustedDateTime = dateTime(AdjustedYear, AdjustedMonth, AdjustedDay, AdjustedHour, AdjustedMinute, Second, Timezone)
		),
		!.

	valid_timezone_value(none).
	valid_timezone_value(Timezone) :-
		integer(Timezone),
		Timezone >= -840,
		Timezone =< 840.

	shift_date(0, Year, Month, Day, Year, Month, Day) :-
		!.
	shift_date(Offset, Year, Month, Day, AdjustedYear, AdjustedMonth, AdjustedDay) :-
		(	Offset > 0 ->
			next_day(Year, Month, Day, NextYear, NextMonth, NextDay),
			Remaining is Offset - 1
		;	previous_day(Year, Month, Day, NextYear, NextMonth, NextDay),
			Remaining is Offset + 1
		),
		shift_date(Remaining, NextYear, NextMonth, NextDay, AdjustedYear, AdjustedMonth, AdjustedDay).

	compare(Order, Datatype1, Lexical1, Datatype2, Lexical2) :-
		typed_value(Datatype1, Lexical1, Family, Value1),
		typed_value(Datatype2, Lexical2, Family, Value2),
		family_order(Family, Value1, Value2, Order0),
		!,
		Order = Order0.

	equal(Datatype1, Lexical1, Datatype2, Lexical2) :-
		typed_value(Datatype1, Lexical1, Family, Value1),
		typed_value(Datatype2, Lexical2, Family, Value2),
		family_equal(Family, Value1, Value2),
		!.

	typed_value(Datatype, Lexical, Family, Value) :-
		datatype_name(Datatype, Name),
		text_codes(Lexical, Codes),
		value_codes(Name, Codes, Value),
		!,
		value_family(Name, Family).

	% datatypes in the same family have comparable values
	value_family(Name, Family) :-
		(	text_datatype(Name),
			Name \== anyURI ->
			Family = text
		;	numeric_datatype(Name) ->
			Family = numeric
		;	member(Name, [duration, yearMonthDuration, dayTimeDuration]) ->
			Family = duration
		;	member(Name, [dateTime, dateTimeStamp]) ->
			Family = dateTime
		;	Family = Name
		).

	numeric_datatype(decimal).
	numeric_datatype(float).
	numeric_datatype(double).
	numeric_datatype(Name) :-
		integer_bounds(Name, _, _).

	family_order(numeric, Value1, Value2, Order) :-
		numeric_order(Value1, Value2, Order).
	family_order(text, Codes1, Codes2, Order) :-
		compare_codes(Codes1, Codes2, Order).
	family_order(anyURI, Codes1, Codes2, Order) :-
		compare_codes(Codes1, Codes2, Order).
	family_order(boolean, Value1, Value2, Order) :-
		boolean_rank(Value1, Rank1),
		boolean_rank(Value2, Rank2),
		compare(Order, Rank1, Rank2).
	family_order(hexBinary, Octets1, Octets2, Order) :-
		compare_codes(Octets1, Octets2, Order).
	family_order(base64Binary, Octets1, Octets2, Order) :-
		compare_codes(Octets1, Octets2, Order).
	family_order(duration, Value1, Value2, Order) :-
		duration_order(Value1, Value2, Order).
	family_order(Family, Value1, Value2, Order) :-
		temporal_family(Family),
		temporal_order(Family, Value1, Value2, Order).

	family_equal(numeric, Value1, Value2) :-
		(	Value1 == nan ->
			Value2 == nan
		;	Value2 \== nan,
			numeric_order(Value1, Value2, (=))
		).
	family_equal(text, Codes, Codes).
	family_equal(anyURI, Codes, Codes).
	family_equal(boolean, Value, Value).
	family_equal(hexBinary, Octets, Octets).
	family_equal(base64Binary, Octets, Octets).
	family_equal(duration, Value1, Value2) :-
		duration_order(Value1, Value2, (=)).
	family_equal(Family, Value1, Value2) :-
		temporal_family(Family),
		temporal_order(Family, Value1, Value2, (=)).

	boolean_rank(false, 0).
	boolean_rank(true, 1).

	% lexicographic order
	compare_codes([], [], (=)).
	compare_codes([], [_| _], (<)) :-
		!.
	compare_codes([_| _], [], (>)) :-
		!.
	compare_codes([Code1| Codes1], [Code2| Codes2], Order) :-
		(	Code1 < Code2 ->
			Order = (<)
		;	Code1 > Code2 ->
			Order = (>)
		;	compare_codes(Codes1, Codes2, Order)
		).

	% exact numbers are represented as decimal(Unscaled, Scale) terms
	exact_number(Integer, decimal(Integer, 0)) :-
		integer(Integer),
		!.
	exact_number(decimal(Unscaled, Scale), decimal(Unscaled, Scale)).

	decimal_add(Decimal1, Decimal2, decimal(Unscaled, Scale)) :-
		decimal_operands(Decimal1, Decimal2, Unscaled1, Unscaled2, CommonScale),
		Sum is Unscaled1 + Unscaled2,
		normalize_decimal(Sum, CommonScale, Unscaled, Scale).

	decimal_subtract(Decimal1, Decimal2, decimal(Unscaled, Scale)) :-
		decimal_operands(Decimal1, Decimal2, Unscaled1, Unscaled2, CommonScale),
		Difference is Unscaled1 - Unscaled2,
		normalize_decimal(Difference, CommonScale, Unscaled, Scale).

	decimal_multiply(decimal(Unscaled1, Scale1), decimal(Unscaled2, Scale2), decimal(Unscaled, Scale)) :-
		valid_decimal_components(Unscaled1, Scale1),
		valid_decimal_components(Unscaled2, Scale2),
		Product is Unscaled1 * Unscaled2,
		ProductScale is Scale1 + Scale2,
		normalize_decimal(Product, ProductScale, Unscaled, Scale).

	decimal_divide(decimal(Unscaled1, Scale1), decimal(Unscaled2, Scale2), FractionalDigits, decimal(Unscaled, Scale)) :-
		valid_decimal_components(Unscaled1, Scale1),
		valid_decimal_components(Unscaled2, Scale2),
		integer(FractionalDigits),
		FractionalDigits >= 0,
		Unscaled2 =\= 0,
		ScaleDifference is Scale2 - Scale1,
		(	ScaleDifference >= 0 ->
			Numerator is abs(Unscaled1) * 10^ScaleDifference,
			Denominator is abs(Unscaled2)
		;	Numerator is abs(Unscaled1),
			Denominator is abs(Unscaled2) * 10^(-ScaleDifference)
		),
		Whole is Numerator // Denominator,
		InitialRemainder is Numerator mod Denominator,
		decimal_division_digits(FractionalDigits, Denominator, Whole, InitialRemainder, 0, Quotient, Remainder, ResultScale),
		Complement is Denominator - Remainder,
		(	Remainder > Complement ->
			Rounded is Quotient + 1
		;	Remainder =:= Complement, Quotient mod 2 =:= 1 ->
			Rounded is Quotient + 1
		;	Rounded = Quotient
		),
		(	(Unscaled1 < 0, Unscaled2 > 0; Unscaled1 > 0, Unscaled2 < 0) ->
			Signed is -Rounded
		;	Signed = Rounded
		),
		normalize_decimal(Signed, ResultScale, Unscaled, Scale).

	decimal_division_digits(_, _, Quotient, 0, Scale, Quotient, 0, Scale) :-
		!.
	decimal_division_digits(0, _, Quotient, Remainder, Scale, Quotient, Remainder, Scale) :-
		!.
	decimal_division_digits(Count, Denominator, Quotient0, Remainder0, Scale0, Quotient, Remainder, Scale) :-
		decimal_division_digit(Remainder0, Denominator, Digit, NextRemainder),
		NextQuotient is Quotient0 * 10 + Digit,
		NextCount is Count - 1,
		NextScale is Scale0 + 1,
		decimal_division_digits(NextCount, Denominator, NextQuotient, NextRemainder, NextScale, Quotient, Remainder, Scale).

	decimal_division_digit(Remainder, Denominator, Digit, NextRemainder) :-
		(	current_prolog_flag(bounded, true),
			current_prolog_flag(max_integer, Maximum),
			Remainder > Maximum // 10 ->
			Complement is Denominator - Remainder,
			decimal_division_digit(10, Remainder, Complement, 0, 0, Digit, NextRemainder)
		;	Dividend is Remainder * 10,
			Digit is Dividend // Denominator,
			NextRemainder is Dividend mod Denominator
		).

	decimal_division_digit(0, _, _, Digit, Remainder, Digit, Remainder) :-
		!.
	decimal_division_digit(Count, Increment, Complement, Digit0, Remainder0, Digit, Remainder) :-
		(	Remainder0 >= Complement ->
			NextRemainder is Remainder0 - Complement,
			NextDigit is Digit0 + 1
		;	NextRemainder is Remainder0 + Increment,
			NextDigit = Digit0
		),
		NextCount is Count - 1,
		decimal_division_digit(NextCount, Increment, Complement, NextDigit, NextRemainder, Digit, Remainder).

	decimal_operands(decimal(Unscaled1, Scale1), decimal(Unscaled2, Scale2), Scaled1, Scaled2, Scale) :-
		valid_decimal_components(Unscaled1, Scale1),
		valid_decimal_components(Unscaled2, Scale2),
		Scale is max(Scale1, Scale2),
		Scaled1 is Unscaled1 * 10^(Scale - Scale1),
		Scaled2 is Unscaled2 * 10^(Scale - Scale2).

	valid_decimal_components(Unscaled, Scale) :-
		integer(Unscaled),
		integer(Scale),
		Scale >= 0.

	exact_order(decimal(Unscaled1, Scale1), decimal(Unscaled2, Scale2), Order) :-
		Scaled1 is Unscaled1 * 10^Scale2,
		Scaled2 is Unscaled2 * 10^Scale1,
		compare(Order, Scaled1, Scaled2).

	% infinities are the smallest and largest numbers; nan is not comparable
	numeric_order(Value1, Value2, Order) :-
		numeric_class(Value1, Class1, Number1),
		numeric_class(Value2, Class2, Number2),
		Class1 \== nan,
		Class2 \== nan,
		(	Class1 =\= Class2 ->
			compare(Order, Class1, Class2)
		;	Class1 =:= 0 ->
			finite_order(Number1, Number2, Order)
		;	Order = (=)
		).

	numeric_class(Value, Class, Number) :-
		(	Value == nan ->
			Class = nan
		;	Value == positive_infinity ->
			Class = 1
		;	Value == negative_infinity ->
			Class = -1
		;	Value == negative_zero ->
			Class = 0,
			Number = decimal(0, 0)
		;	float(Value) ->
			Class = 0,
			Number = Value
		;	Class = 0,
			exact_number(Value, Number)
		).

	finite_order(Number1, Number2, Order) :-
		(	Number1 = decimal(_, _),
			Number2 = decimal(_, _) ->
			exact_order(Number1, Number2, Order)
		;	promoted_float(Number1, Float1),
			promoted_float(Number2, Float2),
			(	Float1 < Float2 ->
				Order = (<)
			;	Float1 > Float2 ->
				Order = (>)
			;	Order = (=)
			)
		).

	promoted_float(decimal(Unscaled, Scale), Float) :-
		!,
		Float is float(Unscaled) / 10.0 ** Scale.
	promoted_float(Float, Float).

	% XSD defines duration ordering by adding both values to four reference dates.
	duration_order(duration(Months1, Seconds1), duration(Months2, Seconds2), Order) :-
		duration_reference_order(1696, 9, Months1, Seconds1, Months2, Seconds2, Order),
		duration_reference_order(1697, 2, Months1, Seconds1, Months2, Seconds2, Order),
		duration_reference_order(1903, 3, Months1, Seconds1, Months2, Seconds2, Order),
		duration_reference_order(1903, 7, Months1, Seconds1, Months2, Seconds2, Order).

	duration_reference_order(Year, Month, Months1, Seconds1, Months2, Seconds2, Order) :-
		duration_reference_instant(Year, Month, Months1, Seconds1, Instant1),
		duration_reference_instant(Year, Month, Months2, Seconds2, Instant2),
		exact_order(Instant1, Instant2, Order).

	duration_reference_instant(Year, Month, Months, Seconds, decimal(Unscaled, Scale)) :-
		MonthIndex is Year * 12 + Month - 1 + Months,
		ResultMonth is MonthIndex mod 12 + 1,
		ResultYear is (MonthIndex - MonthIndex mod 12) // 12,
		days_from_civil(ResultYear, ResultMonth, 1, Days),
		exact_number(Seconds, decimal(SecondsUnscaled, Scale)),
		Unscaled is Days * 86400 * 10^Scale + SecondsUnscaled.

	temporal_family(dateTime).
	temporal_family(date).
	temporal_family(time).
	temporal_family(gYearMonth).
	temporal_family(gYear).
	temporal_family(gMonthDay).
	temporal_family(gDay).
	temporal_family(gMonth).

	% values with and without timezone are compared as defined in XSD 1.1: the order is only determined when it
	% holds for all the possible timezone offsets (between -14:00 and +14:00) of the value without timezone
	temporal_order(Family, Value1, Value2, Order) :-
		temporal_fields(Family, Value1, Fields1, Timezone1),
		temporal_fields(Family, Value2, Fields2, Timezone2),
		(	Timezone1 == none,
			Timezone2 == none ->
			instant(Fields1, 0, Instant1),
			instant(Fields2, 0, Instant2),
			exact_order(Instant1, Instant2, Order)
		;	Timezone1 \== none,
			Timezone2 \== none ->
			instant(Fields1, Timezone1, Instant1),
			instant(Fields2, Timezone2, Instant2),
			exact_order(Instant1, Instant2, Order)
		;	Timezone1 == none ->
			instant(Fields1, -840, Latest1),
			instant(Fields1, 840, Earliest1),
			instant(Fields2, Timezone2, Instant2),
			(	exact_order(Latest1, Instant2, (<)) ->
				Order = (<)
			;	exact_order(Earliest1, Instant2, (>)),
				Order = (>)
			)
		;	instant(Fields1, Timezone1, Instant1),
			instant(Fields2, 840, Earliest2),
			instant(Fields2, -840, Latest2),
			(	exact_order(Instant1, Earliest2, (<)) ->
				Order = (<)
			;	exact_order(Instant1, Latest2, (>)),
				Order = (>)
			)
		).

	% the fields of date and time values are mapped to the fields of a date and time (with reference values for the
	% fields that are not present)
	temporal_fields(dateTime, dateTime(Year, Month, Day, Hour, Minute, Second, Timezone), f(Year, Month, Day, Hour, Minute, Second), Timezone).
	temporal_fields(date, date(Year, Month, Day, Timezone), f(Year, Month, Day, 0, 0, 0), Timezone).
	temporal_fields(time, time(Hour, Minute, Second, Timezone), f(1972, 12, 31, Hour, Minute, Second), Timezone).
	temporal_fields(gYearMonth, g_year_month(Year, Month, Timezone), f(Year, Month, 1, 0, 0, 0), Timezone).
	temporal_fields(gYear, g_year(Year, Timezone), f(Year, 1, 1, 0, 0, 0), Timezone).
	temporal_fields(gMonthDay, g_month_day(Month, Day, Timezone), f(1972, Month, Day, 0, 0, 0), Timezone).
	temporal_fields(gDay, g_day(Day, Timezone), f(1972, 12, Day, 0, 0, 0), Timezone).
	temporal_fields(gMonth, g_month(Month, Timezone), f(1972, Month, 1, 0, 0, 0), Timezone).

	% the instant (as an exact number of seconds since 1970-01-01T00:00:00Z) for fields in a timezone given as an
	% offset in minutes
	instant(f(Year, Month, Day, Hour, Minute, Second), Offset, decimal(Unscaled, Scale)) :-
		days_from_civil(Year, Month, Day, Days),
		Seconds is Days * 86400 + Hour * 3600 + Minute * 60 - Offset * 60,
		(	Second = decimal(SecondUnscaled, Scale) ->
			Unscaled is Seconds * 10^Scale + SecondUnscaled
		;	Unscaled is Seconds + Second,
			Scale = 0
		).

	% days since 1970-01-01 in the proleptic Gregorian calendar (year zero is 1 BCE)
	days_from_civil(Year0, Month, Day, Days) :-
		(	Month =< 2 ->
			Year is Year0 - 1
		;	Year = Year0
		),
		Era is (Year - Year mod 400) // 400,
		YearOfEra is Year - Era * 400,
		(	Month > 2 ->
			MonthIndex is Month - 3
		;	MonthIndex is Month + 9
		),
		DayOfYear is (153 * MonthIndex + 2) // 5 + Day - 1,
		DayOfEra is YearOfEra * 365 + YearOfEra // 4 - YearOfEra // 100 + DayOfYear,
		Days is Era * 146097 + DayOfEra - 719468.

	datatype_name(Datatype, Name) :-
		(	var(Datatype) ->
			instantiation_error
		;	atom(Datatype),
			(	atom_concat('http://www.w3.org/2001/XMLSchema#', Local, Datatype) ->
				Name0 = Local
			;	Name0 = Datatype
			),
			datatype(Name0) ->
			Name = Name0
		;	domain_error(xsd_datatype, Datatype)
		).

	text_datatype(string).
	text_datatype(normalizedString).
	text_datatype(token).
	text_datatype(language).
	text_datatype('Name').
	text_datatype('NCName').
	text_datatype('NMTOKEN').
	text_datatype('ID').
	text_datatype('IDREF').
	text_datatype('ENTITY').
	text_datatype(anyURI).

	% lexical-to-value mapping

	value_codes(string, Codes, Codes) :-
		xml_chars(Codes).
	value_codes(normalizedString, Codes, Codes) :-
		xml_chars(Codes),
		no_line_breaks(Codes).
	value_codes(token, Codes, Codes) :-
		xml_chars(Codes),
		no_line_breaks(Codes),
		collapsed_spaces(Codes).
	value_codes(language, Codes, Codes) :-
		language_tag(Codes).
	value_codes('Name', Codes, Codes) :-
		xml_name(Codes, true).
	value_codes('NCName', Codes, Codes) :-
		xml_name(Codes, false).
	value_codes('NMTOKEN', Codes, Codes) :-
		xml_name_token(Codes).
	value_codes('ID', Codes, Codes) :-
		xml_name(Codes, false).
	value_codes('IDREF', Codes, Codes) :-
		xml_name(Codes, false).
	value_codes('ENTITY', Codes, Codes) :-
		xml_name(Codes, false).
	value_codes(anyURI, Codes, Codes) :-
		xml_chars(Codes),
		escape_uri_codes(Codes, EscapedCodes),
		iri(codes)::valid_reference(EscapedCodes).
	value_codes(boolean, Codes, Value) :-
		phrase(boolean_lexical(Value), Codes).
	value_codes(decimal, Codes, Value) :-
		phrase(decimal_lexical(Value), Codes).
	value_codes(float, Codes, Value) :-
		phrase(float_lexical(float, Value), Codes).
	value_codes(double, Codes, Value) :-
		phrase(float_lexical(double, Value), Codes).
	value_codes(duration, Codes, Value) :-
		phrase(duration_lexical(duration, Value), Codes).
	value_codes(yearMonthDuration, Codes, Value) :-
		phrase(duration_lexical(year_month, Value), Codes).
	value_codes(dayTimeDuration, Codes, Value) :-
		phrase(duration_lexical(day_time, Value), Codes).
	value_codes(dateTime, Codes, Value) :-
		phrase(date_time_lexical(Value), Codes).
	value_codes(dateTimeStamp, Codes, Value) :-
		phrase(date_time_lexical(Value), Codes),
		Value = dateTime(_, _, _, _, _, _, Timezone),
		Timezone \== none.
	value_codes(time, Codes, Value) :-
		phrase(time_lexical(Value), Codes).
	value_codes(date, Codes, Value) :-
		phrase(date_lexical(Value), Codes).
	value_codes(gYearMonth, Codes, Value) :-
		phrase(g_year_month_lexical(Value), Codes).
	value_codes(gYear, Codes, Value) :-
		phrase(g_year_lexical(Value), Codes).
	value_codes(gMonthDay, Codes, Value) :-
		phrase(g_month_day_lexical(Value), Codes).
	value_codes(gDay, Codes, Value) :-
		phrase(g_day_lexical(Value), Codes).
	value_codes(gMonth, Codes, Value) :-
		phrase(g_month_lexical(Value), Codes).
	value_codes(hexBinary, Codes, Value) :-
		phrase(hex_binary_lexical(Value), Codes).
	value_codes(base64Binary, Codes, Value) :-
		base64_despace(Codes, Stripped),
		phrase(base64_binary_lexical(Value), Stripped).
	value_codes(Name, Codes, Value) :-
		integer_bounds(Name, Minimum, Maximum),
		phrase(integer_lexical(Value), Codes),
		within_bounds(Minimum, Maximum, Value).

	integer_bounds(integer, none, none).
	integer_bounds(nonPositiveInteger, none, 0).
	integer_bounds(negativeInteger, none, -1).
	integer_bounds(long, Minimum, Maximum) :-
		signed_integer_bounds(63, Minimum, Maximum).
	integer_bounds(int, Minimum, Maximum) :-
		signed_integer_bounds(31, Minimum, Maximum).
	integer_bounds(short, -32768, 32767).
	integer_bounds(byte, -128, 127).
	integer_bounds(nonNegativeInteger, 0, none).
	integer_bounds(unsignedLong, 0, Maximum) :-
		unsigned_integer_maximum(64, Maximum).
	integer_bounds(unsignedInt, 0, Maximum) :-
		unsigned_integer_maximum(32, Maximum).
	integer_bounds(unsignedShort, 0, 65535).
	integer_bounds(unsignedByte, 0, 255).
	integer_bounds(positiveInteger, 1, none).

	signed_integer_bounds(Bits, Minimum, Maximum) :-
		(	current_prolog_flag(bounded, true),
			current_prolog_flag(max_integer, NativeMaximum),
			\+ representable_power_of_two(Bits, NativeMaximum, _) ->
			current_prolog_flag(min_integer, Minimum),
			Maximum = NativeMaximum
		;	Power is 2^Bits,
			Minimum is -Power,
			Maximum is Power - 1
		).

	unsigned_integer_maximum(Bits, Maximum) :-
		(	current_prolog_flag(bounded, true),
			current_prolog_flag(max_integer, NativeMaximum),
			\+ representable_power_of_two(Bits, NativeMaximum, _) ->
			Maximum = NativeMaximum
		;	Maximum is 2^Bits - 1
		).

	representable_power_of_two(Bits, Maximum, Power) :-
		representable_power_of_two(Bits, Maximum, 1, Power).

	representable_power_of_two(0, _, Power, Power) :-
		!.
	representable_power_of_two(Bits, Maximum, Accumulator, Power) :-
		Accumulator =< Maximum // 2,
		NextAccumulator is Accumulator * 2,
		NextBits is Bits - 1,
		representable_power_of_two(NextBits, Maximum, NextAccumulator, Power).

	within_bounds(Minimum, Maximum, Value) :-
		(	Minimum == none ->
			true
		;	Value >= Minimum
		),
		(	Maximum == none ->
			true
		;	Value =< Maximum
		).

	% strings

	% XML 1.0 Char production
	xml_chars([]).
	xml_chars([Code| Codes]) :-
		(	Code >= 0x20, Code =< 0xD7FF -> true
		;	Code == 9 -> true
		;	Code == 10 -> true
		;	Code == 13 -> true
		;	Code >= 0xE000, Code =< 0xFFFD -> true
		;	Code >= 0x10000, Code =< 0x10FFFF
		),
		xml_chars(Codes).

	no_line_breaks([]).
	no_line_breaks([Code| Codes]) :-
		Code \== 9,
		Code \== 10,
		Code \== 13,
		no_line_breaks(Codes).

	% no leading or trailing spaces and no sequences of two or more spaces
	collapsed_spaces([]).
	collapsed_spaces([Code| Codes]) :-
		Code \== 32,
		collapsed_spaces_rest(Codes).

	collapsed_spaces_rest([]).
	collapsed_spaces_rest([Code| Codes]) :-
		(	Code == 32 ->
			Codes = [Next| _],
			Next \== 32,
			collapsed_spaces_rest(Codes)
		;	collapsed_spaces_rest(Codes)
		).

	% XML 1.0 (fifth edition) Name and NCName productions; the Boolean argument
	% tells if colons are allowed
	xml_name([Code| Codes], Colons) :-
		name_start_char(Code, Colons),
		name_chars(Codes, Colons).

	xml_name_token([Code| Codes]) :-
		name_char(Code, true),
		name_chars(Codes, true).

	name_chars([], _).
	name_chars([Code| Codes], Colons) :-
		name_char(Code, Colons),
		name_chars(Codes, Colons).

	name_start_char(Code, Colons) :-
		(	Code == 0': ->
			Colons == true
		;	Code >= 0'A, Code =< 0'Z -> true
		;	Code == 0'_ -> true
		;	Code >= 0'a, Code =< 0'z -> true
		;	Code >= 0xC0, Code =< 0xD6 -> true
		;	Code >= 0xD8, Code =< 0xF6 -> true
		;	Code >= 0xF8, Code =< 0x2FF -> true
		;	Code >= 0x370, Code =< 0x37D -> true
		;	Code >= 0x37F, Code =< 0x1FFF -> true
		;	Code >= 0x200C, Code =< 0x200D -> true
		;	Code >= 0x2070, Code =< 0x218F -> true
		;	Code >= 0x2C00, Code =< 0x2FEF -> true
		;	Code >= 0x3001, Code =< 0xD7FF -> true
		;	Code >= 0xF900, Code =< 0xFDCF -> true
		;	Code >= 0xFDF0, Code =< 0xFFFD -> true
		;	Code >= 0x10000, Code =< 0xEFFFF
		).

	name_char(Code, Colons) :-
		(	name_start_char(Code, Colons) -> true
		;	Code == 0'- -> true
		;	Code == 0'. -> true
		;	Code >= 0'0, Code =< 0'9 -> true
		;	Code == 0xB7 -> true
		;	Code >= 0x300, Code =< 0x36F -> true
		;	Code >= 0x203F, Code =< 0x2040
		).

	% [a-zA-Z]{1,8}(-[a-zA-Z0-9]{1,8})*
	language_tag(Codes) :-
		split_on_hyphens(Codes, [Primary| Subtags]),
		subtag(Primary, alpha),
		all_subtags(Subtags).

	all_subtags([]).
	all_subtags([Subtag| Subtags]) :-
		subtag(Subtag, alphanumeric),
		all_subtags(Subtags).

	subtag(Codes, Kind) :-
		Codes = [_| _],
		length(Codes, Length),
		Length =< 8,
		subtag_codes(Codes, Kind).

	subtag_codes([], _).
	subtag_codes([Code| Codes], Kind) :-
		(	ascii_alpha(Code) -> true
		;	Kind == alphanumeric, ascii_digit(Code)
		),
		subtag_codes(Codes, Kind).

	split_on_hyphens(Codes, [Part| Parts]) :-
		take_until_hyphen(Codes, Part, Rest),
		(	Rest = [_| Rest1] ->
			split_on_hyphens(Rest1, Parts)
		;	Parts = []
		).

	take_until_hyphen([], [], []).
	take_until_hyphen([Code| Codes], Part, Rest) :-
		(	Code == 0'- ->
			Part = [],
			Rest = [Code| Codes]
		;	Part = [Code| Part1],
			take_until_hyphen(Codes, Part1, Rest)
		).

	% the anyURI lexical space is any string that can be made into a valid URI
	% reference by escaping the characters not allowed in IRIs
	escape_uri_codes([], []).
	escape_uri_codes([Code| Codes], Escaped) :-
		(	disallowed_uri_code(Code) ->
			High is Code >> 4,
			Low is Code /\ 0xF,
			hex_digit_code(High, HighCode),
			hex_digit_code(Low, LowCode),
			Escaped = [0'%, HighCode, LowCode| Escaped1]
		;	Escaped = [Code| Escaped1]
		),
		escape_uri_codes(Codes, Escaped1).

	disallowed_uri_code(Code) :-
		(	Code =< 32 -> true
		;	Code == 127 -> true
		;	memberchk(Code, [34, 60, 62, 92, 94, 96, 123, 124, 125])
		).

	% booleans

	boolean_lexical(true) -->
		[0't, 0'r, 0'u, 0'e].
	boolean_lexical(true) -->
		[0'1].
	boolean_lexical(false) -->
		[0'f, 0'a, 0'l, 0's, 0'e].
	boolean_lexical(false) -->
		[0'0].

	% numbers

	digit_codes([Code| Codes]) -->
		[Code],
		{ascii_digit(Code)},
		digit_codes_rest(Codes).

	digit_codes_rest([Code| Codes]) -->
		[Code],
		{ascii_digit(Code)},
		!,
		digit_codes_rest(Codes).
	digit_codes_rest([]) -->
		[].

	sign(true) -->
		[0'-],
		!.
	sign(false) -->
		[0'+],
		!.
	sign(false) -->
		[].

	integer_lexical(Value) -->
		sign(Negative),
		digit_codes(Digits),
		{	number_codes(Magnitude, Digits),
			(	Negative == true ->
				Value is -Magnitude
			;	Value = Magnitude
			)
		}.

	% digit+ ('.' digit*)? | '.' digit+
	unsigned_decimal_numeral(Integer, Fraction) -->
		digit_codes(Integer),
		!,
		(	[0'.] ->
			digit_codes_rest(Fraction)
		;	{Fraction = []}
		).
	unsigned_decimal_numeral([], Fraction) -->
		[0'.],
		digit_codes(Fraction).

	decimal_lexical(Value) -->
		sign(Negative),
		unsigned_decimal_numeral(Integer, Fraction),
		{	append(Integer, Fraction, Digits),
			number_codes(Unscaled0, Digits),
			length(Fraction, Scale0),
			(	Negative == true ->
				Unscaled1 is -Unscaled0
			;	Unscaled1 = Unscaled0
			),
			normalize_decimal(Unscaled1, Scale0, Unscaled, Scale),
			Value = decimal(Unscaled, Scale)
		}.

	normalize_decimal(Unscaled0, Scale0, Unscaled, Scale) :-
		(	Scale0 > 0,
			Unscaled0 mod 10 =:= 0 ->
			Unscaled1 is Unscaled0 // 10,
			Scale1 is Scale0 - 1,
			normalize_decimal(Unscaled1, Scale1, Unscaled, Scale)
		;	Unscaled = Unscaled0,
			Scale = Scale0
		).

	float_lexical(_, nan) -->
		[0'N, 0'a, 0'N],
		!.
	float_lexical(_, positive_infinity) -->
		[0'I, 0'N, 0'F],
		!.
	float_lexical(_, positive_infinity) -->
		[0'+, 0'I, 0'N, 0'F],
		!.
	float_lexical(_, negative_infinity) -->
		[0'-, 0'I, 0'N, 0'F],
		!.
	float_lexical(Kind, Value) -->
		float_numeral(Negative, Integer, Fraction, Exponent),
		{float_value(Kind, Negative, Integer, Fraction, Exponent, Value)}.

	float_numeral(Negative, Integer, Fraction, Exponent) -->
		sign(Negative),
		unsigned_decimal_numeral(Integer, Fraction),
		exponent(Exponent).

	exponent(Exponent) -->
		[Code],
		{Code == 0'e; Code == 0'E},
		sign(Negative),
		digit_codes(Digits),
		!,
		{	number_codes(Magnitude, Digits),
			(	Negative == true ->
				Exponent is -Magnitude
			;	Exponent = Magnitude
			)
		}.
	exponent(0) -->
		[].

	% On unbounded-integer backends, round the decimal lexical value directly
	% to binary32, avoiding double rounding through the backend float format.
	:- if(current_prolog_flag(bounded, false)).

		single_float_value(Negative, Integer, Fraction, Exponent, Value) :-
			append(Integer, Fraction, Digits),
			length(Integer, IntegerLength),
			Position is IntegerLength + Exponent,
			drop_leading_zeros(Digits, Position, Significant, SignificantPosition),
			(	Significant == [] ->
				zero(Negative, Value)
			;	SignificantPosition > 39 ->
				infinity(Negative, Value)
			;	SignificantPosition < -45 ->
				zero(Negative, Value)
			;	length(Fraction, FractionLength),
				Power is Exponent - FractionLength,
				number_codes(Mantissa, Significant),
				(	Power >= 0 ->
					Numerator is Mantissa * 10^Power,
					Denominator = 1
				;	Numerator = Mantissa,
					Denominator is 10^(-Power)
				),
				single_rational(Numerator, Denominator, Negative, Value)
			).

		single_rational(Numerator, Denominator, Negative, Value) :-
			(	single_power_leq(Numerator, Denominator, -126) ->
				single_exponent(Numerator, Denominator, -126, 127, Exponent)
			;	Exponent = -126
			),
			Power is Exponent - 23,
			(	Power < 0 ->
				ScaledNumerator is Numerator * 2^(-Power),
				ScaledDenominator = Denominator
			;	ScaledNumerator = Numerator,
				ScaledDenominator is Denominator * 2^Power
			),
			Quotient is ScaledNumerator // ScaledDenominator,
			Remainder is ScaledNumerator mod ScaledDenominator,
			(	Remainder * 2 > ScaledDenominator ->
				Significand is Quotient + 1
			;	Remainder * 2 =:= ScaledDenominator, Quotient mod 2 =:= 1 ->
				Significand is Quotient + 1
			;	Significand = Quotient
			),
			(	Significand =:= 0 ->
				zero(Negative, Value)
			;	Exponent =:= 127, Significand >= 16777216 ->
				infinity(Negative, Value)
			;	Magnitude is float(Significand) * 2.0 ** Power,
				(	Negative == true ->
					Value is -Magnitude
				;	Value = Magnitude
				)
			).

		single_exponent(_, _, Exponent, Exponent, Exponent) :-
			!.
		single_exponent(Numerator, Denominator, Lower, Upper, Exponent) :-
			Middle is Lower + (Upper - Lower + 1) // 2,
			(	single_power_leq(Numerator, Denominator, Middle) ->
				single_exponent(Numerator, Denominator, Middle, Upper, Exponent)
			;	NextUpper is Middle - 1,
				single_exponent(Numerator, Denominator, Lower, NextUpper, Exponent)
			).

		single_power_leq(Numerator, Denominator, Exponent) :-
			(	Exponent >= 0 ->
				Numerator >= Denominator * 2^Exponent
			;	Numerator * 2^(-Exponent) >= Denominator
			).

	:- else.

		% Decimal digit arithmetic avoids large backend integers when converting
		% to single precision, including values close to rounding midpoints.
		single_float_value(Negative, Integer, Fraction, Exponent, Value) :-
			append(Integer, Fraction, Codes),
			length(Integer, IntegerLength),
			Position is IntegerLength + Exponent,
			drop_leading_zeros(Codes, Position, Significant, SignificantPosition),
			(	Significant == [] ->
				zero(Negative, Value)
			;	SignificantPosition > 39 ->
				infinity(Negative, Value)
			;	SignificantPosition < -45 ->
				zero(Negative, Value)
			;	digit_values(Significant, Digits),
				length(Fraction, FractionLength),
				Power is Exponent - FractionLength,
				(	Power >= 0 ->
					append_zero_digits(Digits, Power, Numerator),
					Denominator = [1]
				;	Numerator = Digits,
					ZeroCount is -Power,
					append_zero_digits([1], ZeroCount, Denominator)
				),
				bounded_single_rational(Numerator, Denominator, Negative, Value)
			).

		digit_values([], []).
		digit_values([Code| Codes], [Digit| Digits]) :-
			Digit is Code - 0'0,
			digit_values(Codes, Digits).

		append_zero_digits(Digits, Count, Result) :-
			length(Zeros, Count),
			zero_digits(Zeros),
			append(Digits, Zeros, Result).

		zero_digits([]).
		zero_digits([0| Digits]) :-
			zero_digits(Digits).

		bounded_single_rational(Numerator, Denominator, Negative, Value) :-
			(	bounded_single_power_leq(Numerator, Denominator, -126) ->
				bounded_single_exponent(Numerator, Denominator, -126, 127, Exponent)
			;	Exponent = -126
			),
			Power is Exponent - 23,
			(	Power < 0 ->
				Shift is -Power,
				big_power_two(Numerator, Shift, ScaledNumerator),
				ScaledDenominator = Denominator
			;	ScaledNumerator = Numerator,
				big_power_two(Denominator, Power, ScaledDenominator)
			),
			big_quotient(ScaledNumerator, ScaledDenominator, 0, 16777216, Quotient),
			big_multiply(ScaledNumerator, 2, TwiceNumerator),
			MidpointFactor is Quotient * 2 + 1,
			big_multiply(ScaledDenominator, MidpointFactor, Midpoint),
			big_compare(TwiceNumerator, Midpoint, RoundingOrder),
			(	RoundingOrder == (>) ->
				Significand is Quotient + 1
			;	RoundingOrder == (=), Quotient mod 2 =:= 1 ->
				Significand is Quotient + 1
			;	Significand = Quotient
			),
			(	Significand =:= 0 ->
				zero(Negative, Value)
			;	Exponent =:= 127, Significand >= 16777216 ->
				infinity(Negative, Value)
			;	Magnitude is float(Significand) * 2.0 ** Power,
				(	Negative == true ->
					Value is -Magnitude
				;	Value = Magnitude
				)
			).

		bounded_single_exponent(_, _, Exponent, Exponent, Exponent) :-
			!.
		bounded_single_exponent(Numerator, Denominator, Lower, Upper, Exponent) :-
			Middle is Lower + (Upper - Lower + 1) // 2,
			(	bounded_single_power_leq(Numerator, Denominator, Middle) ->
				bounded_single_exponent(Numerator, Denominator, Middle, Upper, Exponent)
			;	NextUpper is Middle - 1,
				bounded_single_exponent(Numerator, Denominator, Lower, NextUpper, Exponent)
			).

		bounded_single_power_leq(Numerator, Denominator, Exponent) :-
			(	Exponent >= 0 ->
				big_power_two(Denominator, Exponent, ScaledDenominator),
				big_compare(Numerator, ScaledDenominator, Order)
			;	Power is -Exponent,
				big_power_two(Numerator, Power, ScaledNumerator),
				big_compare(ScaledNumerator, Denominator, Order)
			),
			Order \== (<).

		big_power_two(Digits, 0, Digits) :-
			!.
		big_power_two(Digits, Power, Result) :-
			big_multiply(Digits, 2, NextDigits),
			NextPower is Power - 1,
			big_power_two(NextDigits, NextPower, Result).

		big_quotient(_, _, Quotient, Quotient, Quotient) :-
			!.
		big_quotient(Numerator, Denominator, Lower, Upper, Quotient) :-
			Middle is Lower + (Upper - Lower + 1) // 2,
			big_multiply(Denominator, Middle, Product),
			big_compare(Numerator, Product, Order),
			(	Order \== (<) ->
				big_quotient(Numerator, Denominator, Middle, Upper, Quotient)
			;	NextUpper is Middle - 1,
				big_quotient(Numerator, Denominator, Lower, NextUpper, Quotient)
			).

		big_multiply(Digits, Factor, Product) :-
			reverse(Digits, Reversed),
			big_multiply_digits(Reversed, Factor, 0, ReversedProduct),
			reverse(ReversedProduct, Product).

		big_multiply_digits([], _, 0, []) :-
			!.
		big_multiply_digits([], Factor, Carry, [Digit| Digits]) :-
			Digit is Carry mod 10,
			NextCarry is Carry // 10,
			big_multiply_digits([], Factor, NextCarry, Digits).
		big_multiply_digits([Digit| Digits], Factor, Carry, [ProductDigit| ProductDigits]) :-
			Product is Digit * Factor + Carry,
			ProductDigit is Product mod 10,
			NextCarry is Product // 10,
			big_multiply_digits(Digits, Factor, NextCarry, ProductDigits).

		big_compare(Left, Right, Order) :-
			length(Left, LeftLength),
			length(Right, RightLength),
			(	LeftLength < RightLength ->
				Order = (<)
			;	LeftLength > RightLength ->
				Order = (>)
			;	compare_codes(Left, Right, Order)
			).

	:- endif.

	float_value(float, Negative, Integer, Fraction, Exponent, Value) :-
		!,
		single_float_value(Negative, Integer, Fraction, Exponent, Value).

	% Double values use the backend float parser.
	float_value(Kind, Negative, Integer, Fraction, Exponent, Value) :-
		(	Negative == true ->
			Sign = [0'-]
		;	Sign = []
		),
		(	Integer == [] ->
			IntegerCodes = [0'0]
		;	IntegerCodes = Integer
		),
		(	Fraction == [] ->
			FractionCodes = [0'0]
		;	FractionCodes = Fraction
		),
		number_codes(Exponent, ExponentCodes),
		append(Sign, IntegerCodes, Codes1),
		append(Codes1, [0'.| FractionCodes], Codes2),
		append(Codes2, [0'e| ExponentCodes], Codes),
		float_limits(Kind, Largest, Smallest),
		(	catch(float_in_range(Codes, Largest, Smallest, Negative, Value0), _, fail) ->
			Value = Value0
		;	% Distinguish underflow from overflow using the position of the first
			% significant digit, not just the explicit exponent.
			append(IntegerCodes, FractionCodes, Digits),
			length(IntegerCodes, IntegerLength),
			PointPosition is IntegerLength + Exponent,
			drop_leading_zeros(Digits, PointPosition, SignificantDigits, SignificantPosition),
			(	SignificantDigits == [] ->
				zero(Negative, Value)
			;	SignificantPosition =< 0 ->
				zero(Negative, Value)
			;	infinity(Negative, Value)
			)
		).

	float_in_range(Codes, Largest, Smallest, Negative, Value) :-
		number_codes(Float, Codes),
		(	Float =:= 0 ->
			zero(Negative, Value)
		;	abs(Float) > Largest ->
			infinity(Negative, Value)
		;	abs(Float) < Smallest ->
			zero(Negative, Value)
		;	Value = Float
		).

	float_limits(double, 1.7976931348623157e308, 0.0).

	infinity(true, negative_infinity).
	infinity(false, positive_infinity).

	% negative zero is represented by an atom as some backends do not support it
	zero(true, negative_zero).
	zero(false, 0.0).

	% durations

	duration_lexical(Kind, duration(Months, Seconds)) -->
		sign_minus(Negative),
		[0'P],
		duration_component(0'Y, Kind, years, Years, HasYears),
		duration_component(0'M, Kind, months, MonthsComponent, HasMonths),
		duration_component(0'D, Kind, days, Days, HasDays),
		duration_time_part(Kind, Hours, Minutes, SecondsUnscaled, SecondsScale, HasTime),
		{	(	HasYears == true; HasMonths == true; HasDays == true; HasTime == true ),
			Months0 is Years * 12 + MonthsComponent,
			Scale is 10^SecondsScale,
			Seconds0 is ((Days * 24 + Hours) * 60 + Minutes) * 60 * Scale + SecondsUnscaled,
			(	Negative == true ->
				Months is -Months0,
				Seconds1 is -Seconds0
			;	Months = Months0,
				Seconds1 = Seconds0
			),
			decimal_seconds(Seconds1, SecondsScale, Seconds)
		}.

	% a duration component, which is only allowed for some duration kinds
	duration_component(Designator, Kind, Component, Value, true) -->
		digit_codes(Digits),
		[Designator],
		{allowed_component(Kind, Component)},
		!,
		{number_codes(Value, Digits)}.
	duration_component(_, _, _, 0, false) -->
		[].

	allowed_component(duration, _).
	allowed_component(year_month, years).
	allowed_component(year_month, months).
	allowed_component(day_time, days).
	allowed_component(day_time, hours).
	allowed_component(day_time, minutes).
	allowed_component(day_time, seconds).

	duration_time_part(Kind, Hours, Minutes, SecondsUnscaled, SecondsScale, true) -->
		[0'T],
		!,
		{Kind \== year_month},
		duration_component(0'H, Kind, hours, Hours, HasHours),
		duration_component(0'M, Kind, minutes, Minutes, HasMinutes),
		duration_seconds_component(Kind, SecondsUnscaled, SecondsScale, HasSeconds),
		{(	HasHours == true; HasMinutes == true; HasSeconds == true )}.
	duration_time_part(_, 0, 0, 0, 0, false) -->
		[].

	duration_seconds_component(Kind, Unscaled, Scale, true) -->
		unsigned_decimal_numeral(Integer, Fraction),
		[0'S],
		{allowed_component(Kind, seconds)},
		!,
		{	append(Integer, Fraction, Digits),
			number_codes(Unscaled, Digits),
			length(Fraction, Scale)
		}.
	duration_seconds_component(_, 0, 0, false) -->
		[].

	% unscaled integer and scale to integer or decimal/2 term
	decimal_seconds(Unscaled0, Scale0, Seconds) :-
		normalize_decimal(Unscaled0, Scale0, Unscaled, Scale),
		(	Scale =:= 0 ->
			Seconds = Unscaled
		;	Seconds = decimal(Unscaled, Scale)
		).

	% dates and times

	date_time_lexical(dateTime(Year, Month, Day, Hour, Minute, Second, Timezone)) -->
		year_frag(Year0),
		[0'-],
		month_frag(Month0),
		[0'-],
		day_frag(Day0),
		[0'T],
		time_frag(Hour0, Minute, Second),
		timezone_frag(Timezone),
		{	valid_day(Year0, Month0, Day0),
			(	Hour0 =:= 24 ->
				Hour = 0,
				next_day(Year0, Month0, Day0, Year, Month, Day)
			;	Hour = Hour0,
				Year = Year0,
				Month = Month0,
				Day = Day0
			)
		}.

	date_lexical(date(Year, Month, Day, Timezone)) -->
		year_frag(Year),
		[0'-],
		month_frag(Month),
		[0'-],
		day_frag(Day),
		timezone_frag(Timezone),
		{valid_day(Year, Month, Day)}.

	time_lexical(time(Hour, Minute, Second, Timezone)) -->
		time_frag(Hour0, Minute, Second),
		timezone_frag(Timezone),
		{	(	Hour0 =:= 24 ->
				Hour = 0
			;	Hour = Hour0
			)
		}.

	g_year_month_lexical(g_year_month(Year, Month, Timezone)) -->
		year_frag(Year),
		[0'-],
		month_frag(Month),
		timezone_frag(Timezone).

	g_year_lexical(g_year(Year, Timezone)) -->
		year_frag(Year),
		timezone_frag(Timezone).

	g_month_day_lexical(g_month_day(Month, Day, Timezone)) -->
		[0'-, 0'-],
		month_frag(Month),
		[0'-],
		day_frag(Day),
		timezone_frag(Timezone),
		% February 29th is valid as a recurring date
		{valid_day(4, Month, Day)}.

	g_day_lexical(g_day(Day, Timezone)) -->
		[0'-, 0'-, 0'-],
		day_frag(Day),
		timezone_frag(Timezone).

	g_month_lexical(g_month(Month, Timezone)) -->
		[0'-, 0'-],
		month_frag(Month),
		timezone_frag(Timezone).

	% '-'? ([1-9] digit digit digit+ | '0' digit digit digit)
	year_frag(Year) -->
		sign_minus(Negative),
		digit_codes(Digits),
		{	valid_year_digits(Digits),
			number_codes(Magnitude, Digits),
			(	Negative == true ->
				Year is -Magnitude
			;	Year = Magnitude
			)
		}.

	sign_minus(true) -->
		[0'-],
		!.
	sign_minus(false) -->
		[].

	valid_year_digits([_, _, _, _]) :-
		!.
	valid_year_digits([Code, _, _, _, _| _]) :-
		Code \== 0'0.

	two_digits(Number) -->
		[Code1, Code2],
		{	ascii_digit(Code1),
			ascii_digit(Code2),
			Number is (Code1 - 0'0) * 10 + (Code2 - 0'0)
		}.

	month_frag(Month) -->
		two_digits(Month),
		{Month >= 1, Month =< 12}.

	day_frag(Day) -->
		two_digits(Day),
		{Day >= 1, Day =< 31}.

	% hh:mm:ss(.s+)? or the end-of-day 24:00:00(.0+)?
	time_frag(24, 0, 0) -->
		[0'2, 0'4, 0':, 0'0, 0'0, 0':, 0'0, 0'0],
		(	[0'.],
			zeros ->
			[]
		;	[]
		),
		!.
	time_frag(Hour, Minute, Second) -->
		two_digits(Hour),
		{Hour =< 23},
		[0':],
		two_digits(Minute),
		{Minute =< 59},
		[0':],
		second_frag(Second).

	zeros -->
		[0'0],
		(	zeros ->
			[]
		;	[]
		).

	second_frag(Second) -->
		two_digits(Integer),
		{Integer =< 59},
		(	[0'.],
			digit_codes(Fraction) ->
			{	number_codes(FractionUnscaled, Fraction),
				length(Fraction, Scale),
				Unscaled is Integer * 10^Scale + FractionUnscaled,
				decimal_seconds(Unscaled, Scale, Second)
			}
		;	{Second = Integer}
		).

	timezone_frag(0) -->
		[0'Z],
		!.
	timezone_frag(Offset) -->
		[Code],
		{Code == 0'+; Code == 0'-},
		two_digits(Hours),
		[0':],
		two_digits(Minutes),
		{	Minutes =< 59,
			(	Hours =< 13 -> true
			;	Hours =:= 14, Minutes =:= 0
			),
			(	Code == 0'- ->
				Offset is -(Hours * 60 + Minutes)
			;	Offset is Hours * 60 + Minutes
			)
		},
		!.
	timezone_frag(none) -->
		[].

	valid_day(Year, Month, Day) :-
		days_in_month(Year, Month, Days),
		Day =< Days.

	days_in_month(Year, Month, Days) :-
		(	Month == 2 ->
			(	leap_year(Year) ->
				Days = 29
			;	Days = 28
			)
		;	(	Month == 4; Month == 6; Month == 9; Month == 11 ) ->
			Days = 30
		;	Days = 31
		).

	leap_year(Year) :-
		Year mod 4 =:= 0,
		(	Year mod 100 =\= 0 -> true
		;	Year mod 400 =:= 0
		).

	next_day(Year0, Month0, Day0, Year, Month, Day) :-
		days_in_month(Year0, Month0, Days),
		(	Day0 < Days ->
			Year = Year0,
			Month = Month0,
			Day is Day0 + 1
		;	Day = 1,
			(	Month0 < 12 ->
				Year = Year0,
				Month is Month0 + 1
			;	Year is Year0 + 1,
				Month = 1
			)
		).

	previous_day(Year0, Month0, Day0, Year, Month, Day) :-
		(	Day0 > 1 ->
			Year = Year0,
			Month = Month0,
			Day is Day0 - 1
		;	(	Month0 > 1 ->
				Year = Year0,
				Month is Month0 - 1
			;	Year is Year0 - 1,
				Month = 12
			),
			days_in_month(Year, Month, Day)
		).

	% binary data

	hex_binary_lexical([Octet| Octets]) -->
		[Code1, Code2],
		{	hex_value(Code1, High),
			hex_value(Code2, Low),
			Octet is High * 16 + Low
		},
		!,
		hex_binary_lexical(Octets).
	hex_binary_lexical([]) -->
		[].

	% groups of four characters, with the last group possibly padded; the white
	% space between the characters is removed before parsing
	base64_despace([], []).
	base64_despace([Code| Codes], [Code| Stripped]) :-
		Code =\= 32,
		(	Codes = [32| Codes1],
			(	Code =\= 0'=
			;	Codes1 = [0'=| _]
			) ->
			base64_despace(Codes1, Stripped)
		;	base64_despace(Codes, Stripped)
		).

	base64_binary_lexical([Octet1, Octet2, Octet3| Octets]) -->
		base64_char(A),
		base64_char(B),
		base64_char(C),
		base64_char(D),
		!,
		{	Octet1 is (A << 2) \/ (B >> 4),
			Octet2 is ((B /\ 0xF) << 4) \/ (C >> 2),
			Octet3 is ((C /\ 0x3) << 6) \/ D
		},
		base64_binary_lexical(Octets).
	base64_binary_lexical([Octet]) -->
		base64_char(A),
		base64_char(B),
		[0'=, 0'=],
		{	B /\ 0xF =:= 0,
			Octet is (A << 2) \/ (B >> 4)
		},
		!.
	base64_binary_lexical([Octet1, Octet2]) -->
		base64_char(A),
		base64_char(B),
		base64_char(C),
		[0'=],
		{	C /\ 0x3 =:= 0,
			Octet1 is (A << 2) \/ (B >> 4),
			Octet2 is ((B /\ 0xF) << 4) \/ (C >> 2)
		},
		!.
	base64_binary_lexical([]) -->
		[].

	base64_char(Value) -->
		[Code],
		{base64_value(Code, Value)}.

	base64_value(Code, Value) :-
		(	Code >= 0'A, Code =< 0'Z ->
			Value is Code - 0'A
		;	Code >= 0'a, Code =< 0'z ->
			Value is Code - 0'a + 26
		;	Code >= 0'0, Code =< 0'9 ->
			Value is Code - 0'0 + 52
		;	Code == 0'+ ->
			Value = 62
		;	Code == 0'/,
			Value = 63
		).

	base64_code(Value, Code) :-
		(	Value < 26 ->
			Code is 0'A + Value
		;	Value < 52 ->
			Code is 0'a + Value - 26
		;	Value < 62 ->
			Code is 0'0 + Value - 52
		;	Value =:= 62 ->
			Code = 0'+
		;	Code = 0'/
		).

	% value-to-canonical-lexical mapping; the result is checked by the caller
	% by mapping it back to a value

	lexical_codes(Name, Value, Codes) :-
		(	text_datatype(Name) ->
			Codes = Value
		;	Name == boolean ->
			boolean_codes(Value, Codes)
		;	Name == decimal ->
			decimal_codes(Value, Codes)
		;	( Name == float; Name == double ) ->
			float_codes(Name, Value, Codes)
		;	Name == duration ->
			duration_codes(duration, Value, Codes)
		;	Name == yearMonthDuration ->
			duration_codes(year_month, Value, Codes)
		;	Name == dayTimeDuration ->
			duration_codes(day_time, Value, Codes)
		;	( Name == dateTime; Name == dateTimeStamp ) ->
			date_time_codes(Value, Codes)
		;	Name == time ->
			time_codes(Value, Codes)
		;	Name == date ->
			date_codes(Value, Codes)
		;	Name == gYearMonth ->
			g_year_month_codes(Value, Codes)
		;	Name == gYear ->
			g_year_codes(Value, Codes)
		;	Name == gMonthDay ->
			g_month_day_codes(Value, Codes)
		;	Name == gDay ->
			g_day_codes(Value, Codes)
		;	Name == gMonth ->
			g_month_codes(Value, Codes)
		;	Name == hexBinary ->
			hex_binary_codes(Value, Codes)
		;	Name == base64Binary ->
			base64_binary_codes(Value, Codes)
		;	% integer datatypes
			integer(Value),
			number_codes(Value, Codes)
		).

	boolean_codes(true,  [0't,0'r,0'u,0'e]).
	boolean_codes(false, [0'f,0'a,0'l,0's,0'e]).

	decimal_codes(decimal(Unscaled, Scale), Codes) :-
		integer(Unscaled),
		integer(Scale),
		Scale >= 0,
		(	Unscaled < 0 ->
			Sign = [0'-],
			Magnitude is -Unscaled
		;	Sign = [],
			Magnitude = Unscaled
		),
		number_codes(Magnitude, Digits0),
		Width is Scale + 1,
		pad_codes(Digits0, Width, Digits),
		length(Digits, Length),
		IntegerLength is Length - Scale,
		length(IntegerDigits, IntegerLength),
		append(IntegerDigits, FractionDigits0, Digits),
		(	FractionDigits0 == [] ->
			FractionDigits = [0'0]
		;	FractionDigits = FractionDigits0
		),
		append(Sign, IntegerDigits, Codes1),
		append(Codes1, [0'.| FractionDigits], Codes).

	float_codes(Kind, Value, Codes) :-
		(	Value == positive_infinity ->
			atom_codes('INF', Codes)
		;	Value == negative_infinity ->
			atom_codes('-INF', Codes)
		;	Value == nan ->
			atom_codes('NaN', Codes)
		;	Value == negative_zero ->
			atom_codes('-0.0E0', Codes)
		;	float(Value),
			% the printed form of a float is in the XSD float lexical space
			number_codes(Value, Printed),
			phrase(float_numeral(Negative, Integer, Fraction, Exponent), Printed),
			scientific_codes(Kind, Value, Negative, Integer, Fraction, Exponent, Codes)
		).

	% canonical XSD float representation: one digit, a dot, at least another
	% digit, the letter E, and an exponent; as some backends do not print floats
	% using the shortest digit sequence that reads back as the same float, the
	% shortest digit sequence is searched for
	scientific_codes(Kind, Value, Negative, Integer, Fraction, Exponent, Codes) :-
		(	Negative == true ->
			Sign = [0'-]
		;	Sign = []
		),
		append(Integer, Fraction, Digits0),
		length(Integer, IntegerLength),
		PointPosition0 is IntegerLength + Exponent,
		drop_leading_zeros(Digits0, PointPosition0, Digits1, PointPosition1),
		drop_trailing_zeros(Digits1, Digits2),
		(	Digits2 == [] ->
			Mantissa = [0'0, 0'., 0'0],
			ExponentValue = 0
		;	shortest_digits(Kind, Digits2, PointPosition1, Sign, Value, Digits, PointPosition),
			Digits = [First| Rest],
			(	Rest == [] ->
				Mantissa = [First, 0'., 0'0]
			;	Mantissa = [First, 0'.| Rest]
			),
			ExponentValue is PointPosition - 1
		),
		number_codes(ExponentValue, ExponentCodes),
		append(Sign, Mantissa, Codes1),
		append(Codes1, [0'E| ExponentCodes], Codes).

	shortest_digits(Kind, Digits0, PointPosition0, Sign, Value, Digits, PointPosition) :-
		length(Digits0, Length),
		(	Kind == double, Length < 16 ->
			Digits = Digits0,
			PointPosition = PointPosition0
		;	shortest_digits(Kind, 1, Length, Digits0, PointPosition0, Sign, Value, Digits, PointPosition)
		).

	shortest_digits(Kind, N, Length, Digits0, PointPosition0, Sign, Value, Digits, PointPosition) :-
		(	N < Length,
			round_digits(Digits0, N, PointPosition0, RoundedDigits, RoundedPointPosition),
			digits_float(Kind, Sign, RoundedDigits, RoundedPointPosition, Value) ->
			Digits = RoundedDigits,
			PointPosition = RoundedPointPosition
		;	N < Length ->
			N1 is N + 1,
			shortest_digits(Kind, N1, Length, Digits0, PointPosition0, Sign, Value, Digits, PointPosition)
		;	Digits = Digits0,
			PointPosition = PointPosition0
		).

	% rounds a digit sequence (half up) to the given number of digits
	round_digits(Digits0, N, PointPosition0, Digits, PointPosition) :-
		length(Prefix, N),
		append(Prefix, [Next| _], Digits0),
		(	Next >= 0'5 ->
			reverse(Prefix, ReversedPrefix),
			increment_digits(ReversedPrefix, ReversedIncremented, Carry),
			reverse(ReversedIncremented, Incremented),
			(	Carry == true ->
				PointPosition is PointPosition0 + 1,
				Digits1 = [0'1| Incremented]
			;	PointPosition = PointPosition0,
				Digits1 = Incremented
			)
		;	PointPosition = PointPosition0,
			Digits1 = Prefix
		),
		drop_trailing_zeros(Digits1, Digits).

	increment_digits([], [], true).
	increment_digits([Digit| Digits], Incremented, Carry) :-
		(	Digit == 0'9 ->
			Incremented = [0'0| Incremented1],
			increment_digits(Digits, Incremented1, Carry)
		;	Digit1 is Digit + 1,
			Incremented = [Digit1| Digits],
			Carry = false
		).

	digits_float(Kind, Sign, [First| Rest], PointPosition, Value) :-
		(	Rest == [] ->
			Mantissa = [First, 0'., 0'0]
		;	Mantissa = [First, 0'.| Rest]
		),
		Exponent is PointPosition - 1,
		number_codes(Exponent, ExponentCodes),
		append(Sign, Mantissa, Codes1),
		append(Codes1, [0'e| ExponentCodes], Codes),
		catch(phrase(float_lexical(Kind, Float), Codes), _, fail),
		Float == Value.

	drop_leading_zeros([0'0| Digits0], PointPosition0, Digits, PointPosition) :-
		!,
		PointPosition1 is PointPosition0 - 1,
		drop_leading_zeros(Digits0, PointPosition1, Digits, PointPosition).
	drop_leading_zeros(Digits, PointPosition, Digits, PointPosition).

	drop_trailing_zeros(Digits0, Digits) :-
		reverse(Digits0, Reversed0),
		drop_zeros(Reversed0, Reversed),
		reverse(Reversed, Digits).

	drop_zeros([0'0| Digits0], Digits) :-
		!,
		drop_zeros(Digits0, Digits).
	drop_zeros(Digits, Digits).

	duration_codes(Kind, duration(Months, Seconds), Codes) :-
		integer(Months),
		seconds_scaled(Seconds, Unscaled, Scale),
		(	Months >= 0, Unscaled >= 0 ->
			Sign = [],
			AbsoluteMonths = Months,
			AbsoluteUnscaled = Unscaled
		;	Months =< 0, Unscaled =< 0,
			Sign = [0'-],
			AbsoluteMonths is -Months,
			AbsoluteUnscaled is -Unscaled
		),
		Years is AbsoluteMonths // 12,
		RemainingMonths is AbsoluteMonths mod 12,
		Divisor is 10^Scale,
		Whole is AbsoluteUnscaled // Divisor,
		FractionUnscaled is AbsoluteUnscaled mod Divisor,
		Days is Whole // 86400,
		Remaining is Whole mod 86400,
		Hours is Remaining // 3600,
		Minutes is (Remaining mod 3600) // 60,
		WholeSeconds is Remaining mod 60,
		component_codes(Years, 0'Y, YearsCodes),
		component_codes(RemainingMonths, 0'M, MonthsCodes),
		component_codes(Days, 0'D, DaysCodes),
		component_codes(Hours, 0'H, HoursCodes),
		component_codes(Minutes, 0'M, MinutesCodes),
		(	WholeSeconds =:= 0, FractionUnscaled =:= 0 ->
			SecondsCodes = []
		;	number_codes(WholeSeconds, WholeSecondsCodes),
			(	FractionUnscaled =:= 0 ->
				SecondsCodes0 = WholeSecondsCodes
			;	number_codes(FractionUnscaled, FractionCodes0),
				pad_codes(FractionCodes0, Scale, FractionCodes),
				append(WholeSecondsCodes, [0'.| FractionCodes], SecondsCodes0)
			),
			append(SecondsCodes0, [0'S], SecondsCodes)
		),
		append(HoursCodes, MinutesCodes, TimeCodes0),
		append(TimeCodes0, SecondsCodes, TimeCodes1),
		(	TimeCodes1 == [] ->
			TimeCodes = []
		;	TimeCodes = [0'T| TimeCodes1]
		),
		append(YearsCodes, MonthsCodes, DateCodes0),
		append(DateCodes0, DaysCodes, DateCodes1),
		append(DateCodes1, TimeCodes, Body0),
		(	Body0 == [] ->
			zero_duration_codes(Kind, Body)
		;	Body = Body0
		),
		append(Sign, [0'P| Body], Codes).

	zero_duration_codes(year_month, [0'0, 0'M]).
	zero_duration_codes(duration, [0'T, 0'0, 0'S]).
	zero_duration_codes(day_time, [0'T, 0'0, 0'S]).

	component_codes(Value, Designator, Codes) :-
		(	Value =:= 0 ->
			Codes = []
		;	number_codes(Value, Codes0),
			append(Codes0, [Designator], Codes)
		).

	seconds_scaled(Seconds, Unscaled, Scale) :-
		(	integer(Seconds) ->
			Unscaled = Seconds,
			Scale = 0
		;	Seconds = decimal(Unscaled, Scale),
			integer(Unscaled),
			integer(Scale),
			Scale > 0
		).

	date_time_codes(dateTime(Year, Month, Day, Hour, Minute, Second, Timezone), Codes) :-
		year_codes(Year, YearCodes),
		two_digit_codes(Month, MonthCodes),
		two_digit_codes(Day, DayCodes),
		time_value_codes(Hour, Minute, Second, TimeCodes),
		timezone_codes(Timezone, TimezoneCodes),
		append(YearCodes, [0'-| MonthCodes], Codes1),
		append(Codes1, [0'-| DayCodes], Codes2),
		append(Codes2, [0'T| TimeCodes], Codes3),
		append(Codes3, TimezoneCodes, Codes).

	date_codes(date(Year, Month, Day, Timezone), Codes) :-
		year_codes(Year, YearCodes),
		two_digit_codes(Month, MonthCodes),
		two_digit_codes(Day, DayCodes),
		timezone_codes(Timezone, TimezoneCodes),
		append(YearCodes, [0'-| MonthCodes], Codes1),
		append(Codes1, [0'-| DayCodes], Codes2),
		append(Codes2, TimezoneCodes, Codes).

	time_codes(time(Hour, Minute, Second, Timezone), Codes) :-
		time_value_codes(Hour, Minute, Second, TimeCodes),
		timezone_codes(Timezone, TimezoneCodes),
		append(TimeCodes, TimezoneCodes, Codes).

	g_year_month_codes(g_year_month(Year, Month, Timezone), Codes) :-
		year_codes(Year, YearCodes),
		two_digit_codes(Month, MonthCodes),
		timezone_codes(Timezone, TimezoneCodes),
		append(YearCodes, [0'-| MonthCodes], Codes1),
		append(Codes1, TimezoneCodes, Codes).

	g_year_codes(g_year(Year, Timezone), Codes) :-
		year_codes(Year, YearCodes),
		timezone_codes(Timezone, TimezoneCodes),
		append(YearCodes, TimezoneCodes, Codes).

	g_month_day_codes(g_month_day(Month, Day, Timezone), Codes) :-
		two_digit_codes(Month, MonthCodes),
		two_digit_codes(Day, DayCodes),
		timezone_codes(Timezone, TimezoneCodes),
		append([0'-, 0'-| MonthCodes], [0'-| DayCodes], Codes1),
		append(Codes1, TimezoneCodes, Codes).

	g_day_codes(g_day(Day, Timezone), Codes) :-
		two_digit_codes(Day, DayCodes),
		timezone_codes(Timezone, TimezoneCodes),
		append([0'-, 0'-, 0'-| DayCodes], TimezoneCodes, Codes).

	g_month_codes(g_month(Month, Timezone), Codes) :-
		two_digit_codes(Month, MonthCodes),
		timezone_codes(Timezone, TimezoneCodes),
		append([0'-, 0'-| MonthCodes], TimezoneCodes, Codes).

	year_codes(Year, Codes) :-
		integer(Year),
		(	Year < 0 ->
			Sign = [0'-],
			Magnitude is -Year
		;	Sign = [],
			Magnitude = Year
		),
		number_codes(Magnitude, Digits0),
		pad_codes(Digits0, 4, Digits),
		append(Sign, Digits, Codes).

	two_digit_codes(Number, Codes) :-
		integer(Number),
		Number >= 0,
		number_codes(Number, Codes0),
		pad_codes(Codes0, 2, Codes).

	time_value_codes(Hour, Minute, Second, Codes) :-
		two_digit_codes(Hour, HourCodes),
		two_digit_codes(Minute, MinuteCodes),
		(	integer(Second) ->
			two_digit_codes(Second, SecondCodes)
		;	Second = decimal(Unscaled, Scale),
			integer(Unscaled),
			integer(Scale),
			Scale > 0,
			Divisor is 10^Scale,
			Integer is Unscaled // Divisor,
			Fraction is Unscaled mod Divisor,
			two_digit_codes(Integer, IntegerCodes),
			number_codes(Fraction, FractionCodes0),
			pad_codes(FractionCodes0, Scale, FractionCodes),
			append(IntegerCodes, [0'.| FractionCodes], SecondCodes)
		),
		append(HourCodes, [0':| MinuteCodes], Codes1),
		append(Codes1, [0':| SecondCodes], Codes).

	timezone_codes(Timezone, Codes) :-
		(	Timezone == none ->
			Codes = []
		;	integer(Timezone),
			(	Timezone =:= 0 ->
				Codes = [0'Z]
			;	Timezone < 0 ->
				Magnitude is -Timezone,
				timezone_offset_codes(0'-, Magnitude, Codes)
			;	timezone_offset_codes(0'+, Timezone, Codes)
			)
		).

	timezone_offset_codes(Sign, Minutes, [Sign| Codes]) :-
		Hours is Minutes // 60,
		Remainder is Minutes mod 60,
		two_digit_codes(Hours, HoursCodes),
		two_digit_codes(Remainder, RemainderCodes),
		append(HoursCodes, [0':| RemainderCodes], Codes).

	hex_binary_codes([], []).
	hex_binary_codes([Octet| Octets], [HighCode, LowCode| Codes]) :-
		integer(Octet),
		Octet >= 0,
		Octet =< 255,
		High is Octet >> 4,
		Low is Octet /\ 0xF,
		hex_digit_code(High, HighCode),
		hex_digit_code(Low, LowCode),
		hex_binary_codes(Octets, Codes).

	base64_binary_codes([], []).
	base64_binary_codes([Octet1], Codes) :-
		!,
		valid_octets([Octet1]),
		A is Octet1 >> 2,
		B is (Octet1 /\ 0x3) << 4,
		base64_code(A, CodeA),
		base64_code(B, CodeB),
		Codes = [CodeA, CodeB, 0'=, 0'=].
	base64_binary_codes([Octet1, Octet2], Codes) :-
		!,
		valid_octets([Octet1, Octet2]),
		A is Octet1 >> 2,
		B is ((Octet1 /\ 0x3) << 4) \/ (Octet2 >> 4),
		C is (Octet2 /\ 0xF) << 2,
		base64_code(A, CodeA),
		base64_code(B, CodeB),
		base64_code(C, CodeC),
		Codes = [CodeA, CodeB, CodeC, 0'=].
	base64_binary_codes([Octet1, Octet2, Octet3| Octets], [CodeA, CodeB, CodeC, CodeD| Codes]) :-
		valid_octets([Octet1, Octet2, Octet3]),
		A is Octet1 >> 2,
		B is ((Octet1 /\ 0x3) << 4) \/ (Octet2 >> 4),
		C is ((Octet2 /\ 0xF) << 2) \/ (Octet3 >> 6),
		D is Octet3 /\ 0x3F,
		base64_code(A, CodeA),
		base64_code(B, CodeB),
		base64_code(C, CodeC),
		base64_code(D, CodeD),
		base64_binary_codes(Octets, Codes).

	valid_octets([]).
	valid_octets([Octet| Octets]) :-
		integer(Octet),
		Octet >= 0,
		Octet =< 255,
		valid_octets(Octets).

	% auxiliary predicates

	pad_codes(Codes, Width, Padded) :-
		length(Codes, Length),
		(	Length >= Width ->
			Padded = Codes
		;	Padding is Width - Length,
			zero_codes(Padding, ZeroCodes),
			append(ZeroCodes, Codes, Padded)
		).

	zero_codes(0, []) :-
		!.
	zero_codes(N, [0'0| Codes]) :-
		M is N - 1,
		zero_codes(M, Codes).

	ascii_alpha(Code) :-
		(	Code >= 0'a, Code =< 0'z -> true
		;	Code >= 0'A, Code =< 0'Z
		).

	ascii_digit(Code) :-
		Code >= 0'0,
		Code =< 0'9.

	hex_value(Code, Value) :-
		(	ascii_digit(Code) ->
			Value is Code - 0'0
		;	Code >= 0'a, Code =< 0'f ->
			Value is Code - 0'a + 10
		;	Code >= 0'A, Code =< 0'F,
			Value is Code - 0'A + 10
		).

	hex_digit_code(Value, Code) :-
		(	Value < 10 ->
			Code is 0'0 + Value
		;	Code is 0'A + Value - 10
		).

	% text representation conversion

	text_codes(Text, Codes) :-
		text_codes(_Representation_, Text, Codes).

	text_codes(atom, Atom, Codes) :-
		atom_codes(Atom, Codes).
	text_codes(chars, Chars, Codes) :-
		chars_to_codes(Chars, Codes).
	text_codes(codes, Codes, Codes).

	codes_text(Codes, Text) :-
		codes_text(_Representation_, Codes, Text).

	codes_text(atom, Codes, Atom) :-
		atom_codes(Atom, Codes).
	codes_text(chars, Codes, Chars) :-
		codes_to_chars(Codes, Chars).
	codes_text(codes, Codes, Codes).

	chars_to_codes([], []).
	chars_to_codes([Char| Chars], [Code| Codes]) :-
		char_code(Char, Code),
		chars_to_codes(Chars, Codes).

	codes_to_chars([], []).
	codes_to_chars([Code| Codes], [Char| Chars]) :-
		char_code(Char, Code),
		codes_to_chars(Codes, Chars).

:- end_object.
