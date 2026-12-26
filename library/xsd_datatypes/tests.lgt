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


	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2
	]).

	cover(xsd_datatypes(_)).

	:- uses(list, [
		length/2, member/2
	]).

	% datatype/1, datatype_iri/2, and base_type/2 tests

	test(xsd_datatypes_datatype_1_01, true(Count == 42)) :-
		findall(Name, xsd::datatype(Name), Names),
		length(Names, Count).

	test(xsd_datatypes_datatype_1_02, deterministic) :-
		xsd::datatype(dateTime).

	test(xsd_datatypes_datatype_iri_2_01, deterministic(IRI == 'http://www.w3.org/2001/XMLSchema#integer')) :-
		xsd::datatype_iri(integer, IRI).

	test(xsd_datatypes_datatype_iri_2_02, deterministic(Name == gYearMonth)) :-
		xsd::datatype_iri(Name, 'http://www.w3.org/2001/XMLSchema#gYearMonth').

	test(xsd_datatypes_datatype_iri_2_03, false) :-
		xsd::datatype_iri(_, 'http://www.w3.org/2001/XMLSchema#foo').

	test(xsd_datatypes_base_type_2_01, deterministic(Base == short)) :-
		xsd::base_type(byte, Base).

	test(xsd_datatypes_base_type_2_02, deterministic(Base == anyAtomicType)) :-
		xsd::base_type(decimal, Base).

	test(xsd_datatypes_base_type_2_03, deterministic(Base == decimal)) :-
		xsd::base_type('http://www.w3.org/2001/XMLSchema#integer', Base).

	test(xsd_datatypes_base_type_2_04, deterministic(Base == nonNegativeInteger)) :-
		xsd::base_type(positiveInteger, Base).

	test(xsd_datatypes_base_type_2_05, deterministic(Base == duration)) :-
		xsd::base_type(dayTimeDuration, Base).

	test(xsd_datatypes_base_type_2_06, deterministic) :-
		forall(
			xsd::datatype(Name),
			(	xsd::base_type(Name, Base),
				(	Base == anyAtomicType
				;	xsd::datatype(Base)
				)
			)
		).

	test(xsd_datatypes_base_type_2_07, error(domain_error(xsd_datatype, foo))) :-
		xsd::base_type(foo, _).

	test(xsd_datatypes_subtype_2_01, true) :-
		xsd::subtype(unsignedByte, decimal).

	test(xsd_datatypes_subtype_2_02, true) :-
		xsd::subtype('http://www.w3.org/2001/XMLSchema#int', 'http://www.w3.org/2001/XMLSchema#int').

	test(xsd_datatypes_subtype_2_03, true) :-
		xsd::subtype(dateTimeStamp, 'http://www.w3.org/2001/XMLSchema#anyAtomicType').

	test(xsd_datatypes_subtype_2_04, false) :-
		xsd::subtype(integer, unsignedInt).

	test(xsd_datatypes_subtype_2_05, false) :-
		xsd::subtype(float, decimal).

	test(xsd_datatypes_subtype_2_06, error(domain_error(xsd_datatype, foo))) :-
		xsd::subtype(integer, foo).

	test(xsd_datatypes_subtype_2_07, error(instantiation_error)) :-
		xsd::subtype(_, decimal).

	test(xsd_datatypes_numeric_promotion_3_01, deterministic(Type == integer)) :-
		xsd::numeric_promotion(byte, unsignedInt, Type).

	test(xsd_datatypes_numeric_promotion_3_02, deterministic(Type == decimal)) :-
		xsd::numeric_promotion(integer, decimal, Type).

	test(xsd_datatypes_numeric_promotion_3_03, deterministic(Type == float)) :-
		xsd::numeric_promotion(decimal, float, Type).

	test(xsd_datatypes_numeric_promotion_3_04, deterministic(Type == double)) :-
		xsd::numeric_promotion(double, float, Type).

	test(xsd_datatypes_numeric_promotion_3_05, false) :-
		xsd::numeric_promotion(integer, boolean, _).

	test(xsd_datatypes_numeric_promotion_3_06, error(domain_error(xsd_datatype, foo))) :-
		xsd::numeric_promotion(foo, float, _).

	test(xsd_datatypes_promote_numeric_4_01, deterministic(Result == decimal(12, 0))) :-
		xsd::promote_numeric(byte, 12, decimal, Result).

	test(xsd_datatypes_promote_numeric_4_02, deterministic(Result =~= 1.5)) :-
		xsd::promote_numeric(decimal, decimal(15, 1), double, Result).

	test(xsd_datatypes_promote_numeric_4_03, deterministic(Result == negative_infinity)) :-
		xsd::promote_numeric(float, negative_infinity, double, Result).

	test(xsd_datatypes_promote_numeric_4_04, false) :-
		xsd::promote_numeric(double, 1.0, decimal, _).

	test(xsd_datatypes_promote_numeric_4_05, false) :-
		xsd::promote_numeric(integer, 1000, byte, _).

	test(xsd_datatypes_promote_numeric_4_06, false) :-
		xsd::promote_numeric(byte, 256, double, _).

	test(xsd_datatypes_numeric_negate_integer, deterministic((Type == integer, Result == -5))) :-
		xsd::numeric_negate(unsignedByte, 5, Type, Result).

	test(xsd_datatypes_numeric_negate_negative_zero, deterministic) :-
		xsd::numeric_negate(double, negative_zero, _, Result),
		Result =< 0.0,
		Result >= 0.0.

	test(xsd_datatypes_numeric_negate_nan, deterministic(Result == nan)) :-
		xsd::numeric_negate(float, nan, _, Result).

	test(xsd_datatypes_numeric_add_integer, deterministic((Type == integer, Result == 10))) :-
		xsd::numeric_add(byte, 3, unsignedInt, 7, Type, Result).

	test(xsd_datatypes_numeric_add_decimal, deterministic((Type == decimal, Result == decimal(25, 1)))) :-
		xsd::numeric_add(integer, 1, decimal, decimal(15, 1), Type, Result).

	test(xsd_datatypes_numeric_subtract_decimal, deterministic(Result == decimal(-5, 1))) :-
		xsd::numeric_subtract(integer, 1, decimal, decimal(15, 1), _, Result).

	test(xsd_datatypes_numeric_multiply_integer, deterministic(Result == -12)) :-
		xsd::numeric_multiply(integer, 3, integer, -4, _, Result).

	test(xsd_datatypes_numeric_divide_integer, deterministic((Type == decimal, Result == decimal(5, 1)))) :-
		xsd::numeric_divide(integer, 1, integer, 2, 4, Type, Result).

	test(xsd_datatypes_numeric_divide_decimal_zero, false) :-
		xsd::numeric_divide(integer, 1, integer, 0, 4, _, _).

	test(xsd_datatypes_numeric_infinity_cancel, deterministic(Result == nan)) :-
		xsd::numeric_subtract(double, positive_infinity, double, positive_infinity, _, Result).

	test(xsd_datatypes_numeric_infinity_zero, deterministic(Result == nan)) :-
		xsd::numeric_multiply(float, negative_infinity, float, 0.0, _, Result).

	test(xsd_datatypes_numeric_zero_divide_zero, deterministic(Result == nan)) :-
		xsd::numeric_divide(double, 0.0, double, negative_zero, 4, _, Result).

	test(xsd_datatypes_numeric_finite_divide_zero, deterministic(Result == negative_infinity)) :-
		xsd::numeric_divide(double, 1.0, double, negative_zero, 4, _, Result).

	test(xsd_datatypes_numeric_zero_divide_finite, deterministic(Result == negative_zero)) :-
		xsd::numeric_divide(double, negative_zero, double, 2.0, 4, _, Result).

	test(xsd_datatypes_numeric_add_signed_zero, deterministic(Result == negative_zero)) :-
		xsd::numeric_add(double, negative_zero, double, negative_zero, _, Result).

	test(xsd_datatypes_numeric_float_add_rounding, deterministic) :-
		xsd::value(float, "0.1", Value1),
		xsd::value(float, "0.2", Value2),
		xsd::numeric_add(float, Value1, float, Value2, _, Result),
		Result > 0.3.

	test(xsd_datatypes_numeric_float_divide_rounding, deterministic) :-
		xsd::numeric_divide(float, 1.0, float, 3.0, 18, float, Result),
		Result > 0.3333333333333333.

	test(xsd_datatypes_numeric_divide_invalid_precision, false) :-
		xsd::numeric_divide(double, 1.0, double, 2.0, -1, _, _).

	test(xsd_datatypes_numeric_mixed_promotion, deterministic) :-
		xsd::value(float, "0.1", Value),
		xsd::numeric_add(float, Value, decimal, decimal(2, 1), float, Result),
		Result > 0.3.

	test(xsd_datatypes_numeric_double_overflow, deterministic(Result == positive_infinity)) :-
		xsd::numeric_multiply(double, 1.0e308, double, 2.0, _, Result).

	test(xsd_datatypes_numeric_double_underflow, deterministic(Result == negative_zero)) :-
		xsd::numeric_multiply(double, -1.0e-300, double, 1.0e-300, _, Result).

	test(xsd_datatypes_numeric_nan_propagation, deterministic(Result == nan)) :-
		xsd::numeric_add(double, nan, double, 1.0, _, Result).

	test(xsd_datatypes_numeric_infinity_divide_infinity, deterministic(Result == nan)) :-
		xsd::numeric_divide(double, positive_infinity, double, negative_infinity, 4, _, Result).

	test(xsd_datatypes_numeric_finite_divide_infinity, deterministic(Result == negative_zero)) :-
		xsd::numeric_divide(double, 1.0, double, negative_infinity, 4, _, Result).

	test(xsd_datatypes_numeric_infinity_multiply_finite, deterministic(Result == negative_infinity)) :-
		xsd::numeric_multiply(double, positive_infinity, double, -2.0, _, Result).

	test(xsd_datatypes_numeric_infinity_add_finite, deterministic(Result == negative_infinity)) :-
		xsd::numeric_add(double, -2.0, double, negative_infinity, _, Result).

	test(xsd_datatypes_numeric_zero_opposite_signs, deterministic) :-
		xsd::numeric_add(double, negative_zero, double, 0.0, _, Result),
		Result >= 0.0,
		Result =< 0.0.

	test(xsd_datatypes_numeric_zero_multiply_negative, deterministic) :-
		xsd::numeric_multiply(double, negative_zero, double, -2.0, _, Result),
		Result >= 0.0,
		Result =< 0.0.

	test(xsd_datatypes_numeric_subtract_signed_zero, deterministic(Result == negative_zero)) :-
		xsd::numeric_subtract(double, negative_zero, double, 0.0, _, Result).

	test(xsd_datatypes_numeric_float_overflow, deterministic(Result == positive_infinity)) :-
		xsd::value(float, "3.4e38", Value),
		xsd::numeric_multiply(float, Value, float, 2.0, _, Result).

	test(xsd_datatypes_numeric_float_underflow, deterministic(Result == negative_zero)) :-
		xsd::value(float, "-1.0e-30", Value),
		xsd::numeric_negate(float, Value, _, Positive),
		xsd::numeric_multiply(float, Value, float, Positive, _, Result).

	test(xsd_datatypes_decimal_add_3_01, deterministic(Result == decimal(3, 0))) :-
		xsd::decimal_add(decimal(15, 1), decimal(150, 2), Result).

	test(xsd_datatypes_decimal_subtract_3_01, deterministic(Result == decimal(-25, 2))) :-
		xsd::decimal_subtract(decimal(1, 0), decimal(125, 2), Result).

	test(xsd_datatypes_decimal_multiply_3_01, deterministic(Result == decimal(-375, 2))) :-
		xsd::decimal_multiply(decimal(-15, 1), decimal(25, 1), Result).

	test(xsd_datatypes_decimal_divide_4_01, deterministic(Result == decimal(333, 3))) :-
		xsd::decimal_divide(decimal(1, 0), decimal(3, 0), 3, Result).

	test(xsd_datatypes_decimal_divide_4_02, deterministic(Result == decimal(12, 1))) :-
		xsd::decimal_divide(decimal(125, 2), decimal(1, 0), 1, Result).

	test(xsd_datatypes_decimal_divide_4_03, deterministic(Result == decimal(14, 1))) :-
		xsd::decimal_divide(decimal(135, 2), decimal(1, 0), 1, Result).

	test(xsd_datatypes_decimal_divide_4_04, deterministic(Result == decimal(-14, 1))) :-
		xsd::decimal_divide(decimal(-135, 2), decimal(1, 0), 1, Result).

	test(xsd_datatypes_decimal_divide_4_05, false) :-
		xsd::decimal_divide(decimal(1, 0), decimal(0, 0), 2, _).

	test(xsd_datatypes_decimal_divide_4_06, false) :-
		xsd::decimal_divide(decimal(1, -1), decimal(1, 0), 2, _).

	test(xsd_datatypes_decimal_divide_large_remainder, deterministic(Result == decimal(1, 0)), [condition(current_prolog_flag(bounded, true))]) :-
		current_prolog_flag(max_integer, Maximum),
		Denominator is Maximum // 2,
		Numerator is Denominator - 1,
		xsd::decimal_divide(decimal(Numerator, 0), decimal(Denominator, 0), 2, Result).

	test(xsd_datatypes_decimal_divide_terminating_precision, deterministic(Result == decimal(5, 1))) :-
		xsd::decimal_divide(decimal(1, 0), decimal(2, 0), 50, Result).

	test(xsd_datatypes_decimal_divide_repeating_precision, deterministic(Result == decimal(666666666666666667, 18))) :-
		xsd::decimal_divide(decimal(2, 0), decimal(3, 0), 18, Result).

	test(xsd_datatypes_adjust_datetime_timezone_3_01, deterministic(Result == dateTime(2020, 2, 29, 23, 30, 0, 0))) :-
		xsd::adjust_datetime_timezone(dateTime(2020, 3, 1, 0, 30, 0, 60), 0, Result).

	test(xsd_datatypes_adjust_datetime_timezone_3_02, deterministic(Result == dateTime(2019, 12, 30, 20, 0, 0, -840))) :-
		xsd::adjust_datetime_timezone(dateTime(2020, 1, 1, 0, 0, 0, 840), -840, Result).

	test(xsd_datatypes_adjust_datetime_timezone_3_03, deterministic(Result == dateTime(2020, 1, 1, 10, 0, 0, 120))) :-
		xsd::adjust_datetime_timezone(dateTime(2020, 1, 1, 10, 0, 0, none), 120, Result).

	test(xsd_datatypes_adjust_datetime_timezone_3_04, deterministic(Result == dateTime(2020, 1, 1, 10, 0, 0, none))) :-
		xsd::adjust_datetime_timezone(dateTime(2020, 1, 1, 10, 0, 0, 120), none, Result).

	test(xsd_datatypes_adjust_datetime_timezone_3_05, false) :-
		xsd::adjust_datetime_timezone(dateTime(2020, 1, 1, 10, 0, 0, none), 841, _).

	test(xsd_datatypes_adjust_datetime_timezone_3_06, deterministic(Result == dateTime(2020, 3, 1, 3, 30, decimal(5, 1), 840))) :-
		xsd::adjust_datetime_timezone(dateTime(2020, 2, 28, 23, 30, decimal(5, 1), -840), 840, Result).

	test(xsd_datatypes_adjust_datetime_timezone_3_07, false) :-
		xsd::adjust_datetime_timezone(dateTime(2021, 2, 29, 0, 0, 0, 0), 0, _).

	test(xsd_datatypes_adjust_datetime_timezone_3_08, false) :-
		xsd::adjust_datetime_timezone(dateTime(2020, 1, 1, 0, 0, 0, 0), _, _).

	% error tests

	test(xsd_datatypes_valid_3_01, error(instantiation_error)) :-
		xsd::valid(_, '1').

	test(xsd_datatypes_valid_3_02, error(domain_error(xsd_datatype, foo))) :-
		xsd::valid(foo, '1').

	test(xsd_datatypes_valid_3_03, error(domain_error(xsd_datatype, 'http://www.w3.org/2001/XMLSchema#foo'))) :-
		xsd::valid('http://www.w3.org/2001/XMLSchema#foo', '1').

	test(xsd_datatypes_value_3_04, error(instantiation_error)) :-
		xsd::value(_, '1', _).

	test(xsd_datatypes_lexical_3_05, error(domain_error(xsd_datatype, 1))) :-
		xsd::lexical(1, 1, _).

	test(xsd_datatypes_canonical_3_06, error(instantiation_error)) :-
		xsd::canonical(_, '1', _).

	test(xsd_datatypes_valid_3_07, deterministic) :-
		xsd::valid('http://www.w3.org/2001/XMLSchema#integer', "12").

	% strings

	test(xsd_datatypes_string_4_01, deterministic(Value == "abc")) :-
		xsd::value(string, "abc", Value).

	test(xsd_datatypes_string_4_02, deterministic(Value == "")) :-
		xsd::value(string, "", Value).

	test(xsd_datatypes_string_4_03, deterministic) :-
		xsd::valid(string, "  a\tb\nc\rd  ").

	test(xsd_datatypes_string_4_04, false) :-
		xsd::valid(string, "a\x1\b").

	test(xsd_datatypes_string_4_06, deterministic(Canonical == "a b")) :-
		xsd::canonical(string, "a b", Canonical).

	test(xsd_datatypes_normalized_string_4_07, deterministic) :-
		xsd::valid(normalizedString, "  a  b  ").

	test(xsd_datatypes_normalized_string_4_08, false) :-
		xsd::valid(normalizedString, "a\tb").

	test(xsd_datatypes_normalized_string_4_09, false) :-
		xsd::valid(normalizedString, "a\nb").

	test(xsd_datatypes_normalized_string_4_09b, deterministic(Lexical == "a  b")) :-
		xsd::lexical(normalizedString, "a  b", Lexical).

	test(xsd_datatypes_token_4_10, deterministic) :-
		xsd::valid(token, "a b c").

	test(xsd_datatypes_token_4_11, deterministic) :-
		xsd::valid(token, "").

	test(xsd_datatypes_token_4_12, false) :-
		xsd::valid(token, " a").

	test(xsd_datatypes_token_4_13, false) :-
		xsd::valid(token, "a ").

	test(xsd_datatypes_token_4_14, false) :-
		xsd::valid(token, "a  b").

	test(xsd_datatypes_token_4_15, false) :-
		xsd::valid(token, "a\tb").

	test(xsd_datatypes_token_4_16, false) :-
		xsd::valid(token, " ").

	test(xsd_datatypes_language_4_17, deterministic(Value == "en-US")) :-
		xsd::value(language, "en-US", Value).

	test(xsd_datatypes_language_4_18, deterministic) :-
		xsd::valid(language, "zh-Hant-TW").

	test(xsd_datatypes_language_4_19, deterministic) :-
		xsd::valid(language, "abcdefgh-12345678").

	test(xsd_datatypes_language_4_20, false) :-
		xsd::valid(language, "").

	test(xsd_datatypes_language_4_21, false) :-
		xsd::valid(language, "abcdefghi").

	test(xsd_datatypes_language_4_22, false) :-
		xsd::valid(language, "en-").

	test(xsd_datatypes_language_4_23, false) :-
		xsd::valid(language, "-en").

	test(xsd_datatypes_language_4_24, false) :-
		xsd::valid(language, "e1").

	test(xsd_datatypes_language_4_25, false) :-
		xsd::valid(language, "en_US").

	test(xsd_datatypes_language_4_26, false) :-
		xsd::valid(language, "en-123456789").

	test(xsd_datatypes_any_uri_4_27, deterministic) :-
		xsd::valid(anyURI, "http://example.com/a?b#c").

	test(xsd_datatypes_any_uri_4_28, deterministic) :-
		xsd::valid(anyURI, "").

	test(xsd_datatypes_any_uri_4_29, deterministic) :-
		xsd::valid(anyURI, "../relative/path").

	test(xsd_datatypes_any_uri_4_30, deterministic) :-
		xsd::valid(anyURI, "http://example.com/a b").

	test(xsd_datatypes_any_uri_4_31, deterministic) :-
		xsd::valid(anyURI, "urn:isbn:0451450523").

	test(xsd_datatypes_any_uri_4_32, false) :-
		xsd::valid(anyURI, "http://[::1").

	test(xsd_datatypes_any_uri_4_33, false) :-
		xsd::valid(anyURI, "http://example.com/%zz").

	test(xsd_datatypes_any_uri_4_34, false) :-
		xsd::valid(anyURI, "1http://example.com").

	% booleans

	test(xsd_datatypes_boolean_5_01, deterministic(Value == true)) :-
		xsd::value(boolean, "true", Value).

	test(xsd_datatypes_boolean_5_02, deterministic(Value == true)) :-
		xsd::value(boolean, "1", Value).

	test(xsd_datatypes_boolean_5_03, deterministic(Value == false)) :-
		xsd::value(boolean, "false", Value).

	test(xsd_datatypes_boolean_5_04, deterministic(Value == false)) :-
		xsd::value(boolean, "0", Value).

	test(xsd_datatypes_boolean_5_05, false) :-
		xsd::valid(boolean, "True").

	test(xsd_datatypes_boolean_5_06, false) :-
		xsd::valid(boolean, "yes").

	test(xsd_datatypes_boolean_5_07, false) :-
		xsd::valid(boolean, " true").

	test(xsd_datatypes_boolean_5_08, false) :-
		xsd::valid(boolean, "").

	test(xsd_datatypes_boolean_5_09, deterministic(Canonical == "true")) :-
		xsd::canonical(boolean, "1", Canonical).

	test(xsd_datatypes_boolean_5_10, deterministic(Canonical == "false")) :-
		xsd::canonical(boolean, "0", Canonical).

	test(xsd_datatypes_boolean_5_11, deterministic(Lexical == "true")) :-
		xsd::lexical(boolean, true, Lexical).

	test(xsd_datatypes_boolean_5_12, false) :-
		xsd::lexical(boolean, yes, _).

	% integers

	test(xsd_datatypes_integer_wide_subtypes_small_values, deterministic) :-
		xsd::value(long, "1", 1),
		xsd::value(int, "1", 1),
		xsd::value(unsignedLong, "1", 1),
		xsd::value(unsignedInt, "1", 1).

	test(xsd_datatypes_integer_6_01, deterministic(Value == 7)) :-
		xsd::value(integer, "+007", Value).

	test(xsd_datatypes_integer_6_02, deterministic(Value == 0)) :-
		xsd::value(integer, "-0", Value).

	test(xsd_datatypes_integer_6_04, false) :-
		xsd::valid(integer, "1.0").

	test(xsd_datatypes_integer_6_05, false) :-
		xsd::valid(integer, "").

	test(xsd_datatypes_integer_6_06, false) :-
		xsd::valid(integer, "+").

	test(xsd_datatypes_integer_6_07, false) :-
		xsd::valid(integer, " 1").

	test(xsd_datatypes_integer_6_08, false) :-
		xsd::valid(integer, "1e2").

	test(xsd_datatypes_integer_6_09, false) :-
		xsd::valid(integer, "0x10").

	test(xsd_datatypes_integer_6_10, deterministic(Canonical == "7")) :-
		xsd::canonical(integer, "+007", Canonical).

	test(xsd_datatypes_integer_6_11, deterministic(Canonical == "0")) :-
		xsd::canonical(integer, "-0", Canonical).

	test(xsd_datatypes_integer_6_12, deterministic(Lexical == "-42")) :-
		xsd::lexical(integer, -42, Lexical).

	test(xsd_datatypes_integer_6_13, false) :-
		xsd::lexical(integer, 4.0, _).

	test(xsd_datatypes_integer_6_14, false) :-
		xsd::lexical(integer, abc, _).

	test(xsd_datatypes_integer_6_15, deterministic) :-
		xsd::valid(nonPositiveInteger, "0").

	test(xsd_datatypes_integer_6_16, false) :-
		xsd::valid(nonPositiveInteger, "1").

	test(xsd_datatypes_integer_6_17, deterministic) :-
		xsd::valid(negativeInteger, "-1").

	test(xsd_datatypes_integer_6_18, false) :-
		xsd::valid(negativeInteger, "0").

	test(xsd_datatypes_integer_6_23, deterministic) :-
		xsd::valid(int, "2147483647").

	test(xsd_datatypes_integer_6_24, false) :-
		xsd::valid(int, "2147483648").

	test(xsd_datatypes_integer_6_25, deterministic) :-
		xsd::valid(int, "-2147483648").

	test(xsd_datatypes_integer_6_26, false) :-
		xsd::valid(int, "-2147483649").

	test(xsd_datatypes_integer_6_27, deterministic) :-
		xsd::valid(short, "-32768").

	test(xsd_datatypes_integer_6_28, false) :-
		xsd::valid(short, "32768").

	test(xsd_datatypes_integer_6_29, deterministic) :-
		xsd::valid(byte, "127").

	test(xsd_datatypes_integer_6_30, false) :-
		xsd::valid(byte, "128").

	test(xsd_datatypes_integer_6_31, deterministic) :-
		xsd::valid(byte, "-128").

	test(xsd_datatypes_integer_6_32, false) :-
		xsd::valid(byte, "-129").

	test(xsd_datatypes_integer_6_33, deterministic) :-
		xsd::valid(nonNegativeInteger, "0").

	test(xsd_datatypes_integer_6_34, false) :-
		xsd::valid(nonNegativeInteger, "-1").

	test(xsd_datatypes_integer_6_37, deterministic) :-
		xsd::valid(unsignedInt, "4294967295").

	test(xsd_datatypes_integer_6_38, false) :-
		xsd::valid(unsignedInt, "4294967296").

	test(xsd_datatypes_integer_6_39, deterministic) :-
		xsd::valid(unsignedShort, "65535").

	test(xsd_datatypes_integer_6_40, false) :-
		xsd::valid(unsignedShort, "65536").

	test(xsd_datatypes_integer_6_41, deterministic) :-
		xsd::valid(unsignedByte, "255").

	test(xsd_datatypes_integer_6_42, false) :-
		xsd::valid(unsignedByte, "256").

	test(xsd_datatypes_integer_6_43, false) :-
		xsd::valid(unsignedByte, "-1").

	test(xsd_datatypes_integer_6_44, deterministic) :-
		xsd::valid(positiveInteger, "1").

	test(xsd_datatypes_integer_6_45, false) :-
		xsd::valid(positiveInteger, "0").

	test(xsd_datatypes_integer_6_46, false) :-
		xsd::lexical(byte, 128, _).

	test(xsd_datatypes_integer_6_47, deterministic(Lexical == "127")) :-
		xsd::lexical(byte, 127, Lexical).

	% decimals

	test(xsd_datatypes_decimal_7_01, deterministic(Value == decimal(15, 1))) :-
		xsd::value(decimal, "1.50", Value).

	test(xsd_datatypes_decimal_7_02, deterministic(Value == decimal(0, 0))) :-
		xsd::value(decimal, "-0.0", Value).

	test(xsd_datatypes_decimal_7_03, deterministic(Value == decimal(5, 1))) :-
		xsd::value(decimal, ".5", Value).

	test(xsd_datatypes_decimal_7_04, deterministic(Value == decimal(5, 0))) :-
		xsd::value(decimal, "5.", Value).

	test(xsd_datatypes_decimal_7_05, deterministic(Value == decimal(100, 0))) :-
		xsd::value(decimal, "100", Value).

	test(xsd_datatypes_decimal_7_06, deterministic(Value == decimal(-12345, 3))) :-
		xsd::value(decimal, "-012.345000", Value).

	test(xsd_datatypes_decimal_7_07, deterministic(Value == decimal(1, 3))) :-
		xsd::value(decimal, "+0.001", Value).

	test(xsd_datatypes_decimal_7_08, false) :-
		xsd::valid(decimal, "1e2").

	test(xsd_datatypes_decimal_7_09, false) :-
		xsd::valid(decimal, ".").

	test(xsd_datatypes_decimal_7_10, false) :-
		xsd::valid(decimal, "").

	test(xsd_datatypes_decimal_7_11, false) :-
		xsd::valid(decimal, "1.2.3").

	test(xsd_datatypes_decimal_7_12, false) :-
		xsd::valid(decimal, "1,5").

	test(xsd_datatypes_decimal_7_13, false) :-
		xsd::valid(decimal, "NaN").

	test(xsd_datatypes_decimal_7_14, deterministic(Canonical == "1.5")) :-
		xsd::canonical(decimal, "1.50", Canonical).

	test(xsd_datatypes_decimal_7_15, deterministic(Canonical == "0.0")) :-
		xsd::canonical(decimal, "-0.0", Canonical).

	test(xsd_datatypes_decimal_7_16, deterministic(Canonical == "0.5")) :-
		xsd::canonical(decimal, ".5", Canonical).

	test(xsd_datatypes_decimal_7_17, deterministic(Canonical == "100.0")) :-
		xsd::canonical(decimal, "100", Canonical).

	test(xsd_datatypes_decimal_7_18, deterministic(Canonical == "-12.345")) :-
		xsd::canonical(decimal, "-012.345000", Canonical).

	test(xsd_datatypes_decimal_7_19, deterministic(Canonical == "0.001")) :-
		xsd::canonical(decimal, "+0.001", Canonical).

	test(xsd_datatypes_decimal_7_20, deterministic(Lexical == "-0.05")) :-
		xsd::lexical(decimal, decimal(-5, 2), Lexical).

	test(xsd_datatypes_decimal_7_21, false) :-
		xsd::lexical(decimal, decimal(10, 1), _).

	test(xsd_datatypes_decimal_7_22, false) :-
		xsd::lexical(decimal, 1.5, _).

	test(xsd_datatypes_decimal_7_23, deterministic(Value == decimal(1, 0))) :-
		xsd::value(decimal, "1", Value).

	% floating-point numbers

	test(xsd_datatypes_double_8_01, deterministic(Value =~= 1.5)) :-
		xsd::value(double, "1.5", Value).

	test(xsd_datatypes_double_8_02, deterministic(Value =~= 1000.0)) :-
		xsd::value(double, "1e3", Value).

	test(xsd_datatypes_double_8_03, deterministic(Value =~= -2.5)) :-
		xsd::value(double, "-2.5E0", Value).

	test(xsd_datatypes_double_8_04, deterministic(Value =~= 0.5)) :-
		xsd::value(double, ".5", Value).

	test(xsd_datatypes_double_8_05, deterministic(Value =~= 5.0)) :-
		xsd::value(double, "5.", Value).

	test(xsd_datatypes_double_8_06, deterministic(Value =~= 120.0)) :-
		xsd::value(double, "1.2e+2", Value).

	test(xsd_datatypes_double_8_07, deterministic(Value =~= 0.0)) :-
		xsd::value(double, "0", Value).

	test(xsd_datatypes_double_8_08, deterministic(Value == negative_zero)) :-
		xsd::value(double, "-0", Value).

	test(xsd_datatypes_double_8_08b, deterministic(Lexical == "-0.0E0")) :-
		xsd::value(double, "-0", Value),
		xsd::lexical(double, Value, Lexical).

	test(xsd_datatypes_double_8_08c, deterministic(Value == negative_zero)) :-
		xsd::value(double, "-0.000e5", Value).

	test(xsd_datatypes_double_8_09, deterministic(Value == positive_infinity)) :-
		xsd::value(double, "INF", Value).

	test(xsd_datatypes_double_8_10, deterministic(Value == positive_infinity)) :-
		xsd::value(double, "+INF", Value).

	test(xsd_datatypes_double_8_11, deterministic(Value == negative_infinity)) :-
		xsd::value(double, "-INF", Value).

	test(xsd_datatypes_double_8_12, deterministic(Value == nan)) :-
		xsd::value(double, "NaN", Value).

	test(xsd_datatypes_double_8_13, deterministic(Value == positive_infinity)) :-
		xsd::value(double, "1e999", Value).

	test(xsd_datatypes_double_8_14, deterministic(Value == negative_infinity)) :-
		xsd::value(double, "-1e999", Value).

	test(xsd_datatypes_double_8_15, deterministic(Value =~= 0.0)) :-
		xsd::value(double, "1e-999", Value).

	test(xsd_datatypes_double_8_15b, deterministic(Lexical == "-0.0E0")) :-
		xsd::value(double, "-1e-999", Value),
		xsd::lexical(double, Value, Lexical).

	test(xsd_datatypes_double_8_16, false) :-
		xsd::valid(double, "inf").

	test(xsd_datatypes_double_8_17, false) :-
		xsd::valid(double, "nan").

	test(xsd_datatypes_double_8_18, false) :-
		xsd::valid(double, "+NaN").

	test(xsd_datatypes_double_8_19, false) :-
		xsd::valid(double, "1e").

	test(xsd_datatypes_double_8_20, false) :-
		xsd::valid(double, "e5").

	test(xsd_datatypes_double_8_21, false) :-
		xsd::valid(double, "1.5f").

	test(xsd_datatypes_double_8_22, false) :-
		xsd::valid(double, ".").

	test(xsd_datatypes_double_8_23, false) :-
		xsd::valid(double, "").

	test(xsd_datatypes_double_8_24, false) :-
		xsd::valid(double, "1 e5").

	test(xsd_datatypes_double_8_25, deterministic(Canonical == "1.5E0")) :-
		xsd::canonical(double, "1.5", Canonical).

	test(xsd_datatypes_double_8_26, deterministic(Canonical == "1.0E3")) :-
		xsd::canonical(double, "1000", Canonical).

	test(xsd_datatypes_double_8_27, deterministic(Canonical == "-2.5E-1")) :-
		xsd::canonical(double, "-0.25", Canonical).

	test(xsd_datatypes_double_8_28, deterministic(Canonical == "0.0E0")) :-
		xsd::canonical(double, "0", Canonical).

	test(xsd_datatypes_double_8_29, deterministic(Canonical == "-0.0E0")) :-
		xsd::canonical(double, "-0.0", Canonical).

	test(xsd_datatypes_double_8_30, deterministic(Canonical == "INF")) :-
		xsd::canonical(double, "+INF", Canonical).

	test(xsd_datatypes_double_8_31, deterministic(Canonical == "-INF")) :-
		xsd::canonical(double, "-INF", Canonical).

	test(xsd_datatypes_double_8_32, deterministic(Canonical == "NaN")) :-
		xsd::canonical(double, "NaN", Canonical).

	test(xsd_datatypes_double_8_33, deterministic(Canonical == "1.0E22")) :-
		xsd::canonical(double, "10000000000000000000000", Canonical).

	test(xsd_datatypes_double_8_34, deterministic(Canonical == "1.2345E-7")) :-
		xsd::canonical(double, "0.00000012345", Canonical).

	test(xsd_datatypes_double_8_35, deterministic(Canonical == "1.2E2")) :-
		xsd::canonical(double, "120", Canonical).

	test(xsd_datatypes_double_8_35b, deterministic(Canonical == "3.0000000000000004E-1")) :-
		xsd::canonical(double, "0.30000000000000004", Canonical).

	test(xsd_datatypes_double_8_35c, deterministic(Canonical == "9.999999999999999E-1")) :-
		xsd::canonical(double, "0.9999999999999999", Canonical).

	test(xsd_datatypes_double_8_35d, deterministic(Canonical == "1.0E23")) :-
		xsd::canonical(double, "1e23", Canonical).

	test(xsd_datatypes_double_8_36, deterministic(Lexical == "2.5E0")) :-
		xsd::lexical(double, 2.5, Lexical).

	test(xsd_datatypes_double_8_37, deterministic(Lexical == "INF")) :-
		xsd::lexical(double, positive_infinity, Lexical).

	test(xsd_datatypes_double_8_38, false) :-
		xsd::lexical(double, 1, _).

	test(xsd_datatypes_double_8_39, false) :-
		xsd::lexical(double, foo, _).

	test(xsd_datatypes_float_8_40, deterministic(Value =~= 1.5)) :-
		xsd::value(float, "1.5", Value).

	test(xsd_datatypes_float_round_above_midpoint_portable, deterministic) :-
		xsd::value(float, "1.00000005960464477539062500000000001", Value),
		Value > 1.0.

	test(xsd_datatypes_float_round_midpoint_portable, deterministic) :-
		xsd::value(float, "1.000000059604644775390625", Value),
		Value < 1.000000059604644775390625.

	test(xsd_datatypes_float_subnormal_midpoint, deterministic) :-
		xsd::value(float, "7.00649232162408535461864791644958065640130970938257885878534141944895541342930300743319094181060791015625e-46", Value),
		Value =< 0.0.

	test(xsd_datatypes_float_subnormal_above_midpoint, deterministic) :-
		xsd::value(float, "7.006492321624085354618647916449580656401309709382578858785341419448955413429303007433190941810607910156250000000001e-46", Value),
		Value > 0.0.

	test(xsd_datatypes_float_overflow_midpoint, deterministic(Value == positive_infinity)) :-
		xsd::value(float, "340282356779733661637539395458142568448", Value).

	test(xsd_datatypes_float_below_overflow_midpoint, deterministic) :-
		xsd::value(float, "340282356779733661637539395458142568447", Value),
		float(Value).

	test(xsd_datatypes_float_8_41, deterministic(Value == positive_infinity)) :-
		xsd::value(float, "3.5e38", Value).

	test(xsd_datatypes_float_8_42, deterministic(Value == negative_infinity)) :-
		xsd::value(float, "-3.5e38", Value).

	test(xsd_datatypes_float_8_43, deterministic) :-
		xsd::valid(float, "3.4e38"),
		xsd::value(float, "3.4e38", Value),
		Value \== positive_infinity.

	test(xsd_datatypes_float_8_44, deterministic(Value =~= 0.0)) :-
		xsd::value(float, "1e-46", Value).

	test(xsd_datatypes_float_8_45, deterministic(Canonical == "1.0E-1")) :-
		xsd::canonical(float, "0.1", Canonical).

	test(xsd_datatypes_float_8_46, deterministic(Value == nan)) :-
		xsd::value(float, "NaN", Value).

	test(xsd_datatypes_float_8_47, deterministic(Value =~= 1.0e40)) :-
		xsd::value(double, "1e40", Value).

	test(xsd_datatypes_float_8_48, deterministic(Lexical == "-0.0E0")) :-
		xsd::value(float, "-1e-46", Value),
		xsd::lexical(float, Value, Lexical).

	% durations

	test(xsd_datatypes_duration_9_01, deterministic(Value == duration(14, decimal(2970235, 1)))) :-
		xsd::value(duration, "P1Y2M3DT10H30M23.5S", Value).

	test(xsd_datatypes_duration_9_02, deterministic(Value == duration(0, -86400))) :-
		xsd::value(duration, "-P1D", Value).

	test(xsd_datatypes_duration_9_03, deterministic(Value == duration(0, 0))) :-
		xsd::value(duration, "PT0S", Value).

	test(xsd_datatypes_duration_9_04, deterministic(Value == duration(1, 0))) :-
		xsd::value(duration, "P1M", Value).

	test(xsd_datatypes_duration_9_05, deterministic(Value == duration(0, 60))) :-
		xsd::value(duration, "PT1M", Value).

	test(xsd_datatypes_duration_9_06, deterministic(Value == duration(0, decimal(15, 1)))) :-
		xsd::value(duration, "PT1.5S", Value).

	test(xsd_datatypes_duration_9_07, deterministic(Value == duration(-24, 0))) :-
		xsd::value(duration, "-P2Y", Value).

	test(xsd_datatypes_duration_9_08, deterministic(Value == duration(0, 90061))) :-
		xsd::value(duration, "P1DT1H1M1S", Value).

	test(xsd_datatypes_duration_9_09, deterministic(Value == duration(0, decimal(5, 1)))) :-
		xsd::value(duration, "PT.5S", Value).

	test(xsd_datatypes_duration_9_10, deterministic(Value == duration(0, 5))) :-
		xsd::value(duration, "PT5.S", Value).

	test(xsd_datatypes_duration_9_11, deterministic(Value == duration(0, 0))) :-
		xsd::value(duration, "-P0D", Value).

	test(xsd_datatypes_duration_9_12, false) :-
		xsd::valid(duration, "P").

	test(xsd_datatypes_duration_9_13, false) :-
		xsd::valid(duration, "PT").

	test(xsd_datatypes_duration_9_14, false) :-
		xsd::valid(duration, "P1Y2M3DT").

	test(xsd_datatypes_duration_9_15, false) :-
		xsd::valid(duration, "1Y").

	test(xsd_datatypes_duration_9_16, false) :-
		xsd::valid(duration, "P1D2M").

	test(xsd_datatypes_duration_9_17, false) :-
		xsd::valid(duration, "P-1D").

	test(xsd_datatypes_duration_9_18, false) :-
		xsd::valid(duration, "PT1H1D").

	test(xsd_datatypes_duration_9_19, false) :-
		xsd::valid(duration, "P1.5D").

	test(xsd_datatypes_duration_9_20, false) :-
		xsd::valid(duration, "P1S").

	test(xsd_datatypes_duration_9_21, false) :-
		xsd::valid(duration, "+P1D").

	test(xsd_datatypes_duration_9_22, deterministic(Canonical == "P1Y2M3DT10H30M23.5S")) :-
		xsd::canonical(duration, "P14M3DT37823.5S", Canonical).

	test(xsd_datatypes_duration_9_23, deterministic(Canonical == "P1DT1H1M1S")) :-
		xsd::canonical(duration, "PT25H61S", Canonical).

	test(xsd_datatypes_duration_9_24, deterministic(Canonical == "PT0S")) :-
		xsd::canonical(duration, "P0Y0M0DT0H0M0S", Canonical).

	test(xsd_datatypes_duration_9_25, deterministic(Canonical == "-P1Y")) :-
		xsd::canonical(duration, "-P12M", Canonical).

	test(xsd_datatypes_duration_9_26, deterministic(Canonical == "P1Y")) :-
		xsd::canonical(duration, "P12M", Canonical).

	test(xsd_datatypes_duration_9_27, deterministic(Canonical == "PT0.5S")) :-
		xsd::canonical(duration, "PT.50S", Canonical).

	test(xsd_datatypes_duration_9_28, deterministic(Canonical == "PT0.05S")) :-
		xsd::canonical(duration, "PT0.05S", Canonical).

	test(xsd_datatypes_duration_9_29, deterministic(Canonical == "PT1M")) :-
		xsd::canonical(duration, "PT60S", Canonical).

	test(xsd_datatypes_duration_9_30, deterministic(Lexical == "P1Y")) :-
		xsd::lexical(duration, duration(12, 0), Lexical).

	test(xsd_datatypes_duration_9_31, false) :-
		xsd::lexical(duration, duration(1, -1), _).

	test(xsd_datatypes_duration_9_32, false) :-
		xsd::lexical(duration, duration(0, decimal(10, 1)), _).

	test(xsd_datatypes_duration_9_33, false) :-
		xsd::lexical(duration, 1, _).

	test(xsd_datatypes_year_month_duration_9_34, deterministic(Value == duration(14, 0))) :-
		xsd::value(yearMonthDuration, "P14M", Value).

	test(xsd_datatypes_year_month_duration_9_35, deterministic(Canonical == "P1Y2M")) :-
		xsd::canonical(yearMonthDuration, "P14M", Canonical).

	test(xsd_datatypes_year_month_duration_9_36, deterministic(Canonical == "P0M")) :-
		xsd::canonical(yearMonthDuration, "P0Y", Canonical).

	test(xsd_datatypes_year_month_duration_9_37, deterministic(Canonical == "-P1M")) :-
		xsd::canonical(yearMonthDuration, "-P1M", Canonical).

	test(xsd_datatypes_year_month_duration_9_38, false) :-
		xsd::valid(yearMonthDuration, "P1D").

	test(xsd_datatypes_year_month_duration_9_39, false) :-
		xsd::valid(yearMonthDuration, "P1YT1H").

	test(xsd_datatypes_year_month_duration_9_40, false) :-
		xsd::valid(yearMonthDuration, "PT1H").

	test(xsd_datatypes_year_month_duration_9_41, false) :-
		xsd::lexical(yearMonthDuration, duration(1, 1), _).

	test(xsd_datatypes_day_time_duration_9_42, deterministic(Value == duration(0, 216000))) :-
		xsd::value(dayTimeDuration, "P1DT36H", Value).

	test(xsd_datatypes_day_time_duration_9_43, deterministic(Canonical == "P2DT12H")) :-
		xsd::canonical(dayTimeDuration, "P1DT36H", Canonical).

	test(xsd_datatypes_day_time_duration_9_44, deterministic(Canonical == "PT0S")) :-
		xsd::canonical(dayTimeDuration, "PT0S", Canonical).

	test(xsd_datatypes_day_time_duration_9_45, deterministic(Value == duration(0, decimal(15, 1)))) :-
		xsd::value(dayTimeDuration, "PT1.5S", Value).

	test(xsd_datatypes_day_time_duration_9_46, false) :-
		xsd::valid(dayTimeDuration, "P1Y").

	test(xsd_datatypes_day_time_duration_9_47, false) :-
		xsd::valid(dayTimeDuration, "P1M").

	test(xsd_datatypes_day_time_duration_9_48, false) :-
		xsd::valid(dayTimeDuration, "P0Y").

	test(xsd_datatypes_day_time_duration_9_49, false) :-
		xsd::lexical(dayTimeDuration, duration(1, 0), _).

	test(xsd_datatypes_day_time_duration_9_50, deterministic(Value == duration(0, 1800))) :-
		xsd::value(dayTimeDuration, "PT30M", Value).

	% date and time

	test(xsd_datatypes_date_time_10_01, deterministic(Value == dateTime(2020, 1, 1, 10, 20, decimal(305, 1), 330))) :-
		xsd::value(dateTime, "2020-01-01T10:20:30.500+05:30", Value).

	test(xsd_datatypes_date_time_10_02, deterministic(Value == dateTime(2020, 3, 1, 0, 0, 0, none))) :-
		xsd::value(dateTime, "2020-02-29T24:00:00", Value).

	test(xsd_datatypes_date_time_10_03, deterministic(Value == dateTime(2021, 1, 1, 0, 0, 0, 0))) :-
		xsd::value(dateTime, "2020-12-31T24:00:00Z", Value).

	test(xsd_datatypes_date_time_10_04, deterministic(Value == dateTime(-1, 1, 1, 0, 0, 0, none))) :-
		xsd::value(dateTime, "-0001-01-01T00:00:00", Value).

	test(xsd_datatypes_date_time_10_05, deterministic(Value == dateTime(0, 12, 31, 23, 59, 59, -840))) :-
		xsd::value(dateTime, "0000-12-31T23:59:59-14:00", Value).

	test(xsd_datatypes_date_time_10_06, deterministic(Value == dateTime(12345, 6, 7, 8, 9, 10, none))) :-
		xsd::value(dateTime, "12345-06-07T08:09:10", Value).

	test(xsd_datatypes_date_time_10_07, deterministic(Value == dateTime(2020, 1, 1, 0, 0, 0, 0))) :-
		xsd::value(dateTime, "2020-01-01T00:00:00-00:00", Value).

	test(xsd_datatypes_date_time_10_08, deterministic(Value == dateTime(2020, 1, 2, 0, 0, 0, 0))) :-
		xsd::value(dateTime, "2020-01-01T24:00:00.000Z", Value).

	test(xsd_datatypes_date_time_10_09, deterministic(Value == dateTime(2000, 2, 29, 12, 0, 0, none))) :-
		xsd::value(dateTime, "2000-02-29T12:00:00", Value).

	test(xsd_datatypes_date_time_10_10, false) :-
		xsd::valid(dateTime, "1900-02-29T12:00:00").

	test(xsd_datatypes_date_time_10_11, false) :-
		xsd::valid(dateTime, "2021-02-29T00:00:00").

	test(xsd_datatypes_date_time_10_12, false) :-
		xsd::valid(dateTime, "2020-04-31T00:00:00").

	test(xsd_datatypes_date_time_10_13, false) :-
		xsd::valid(dateTime, "2020-13-01T00:00:00").

	test(xsd_datatypes_date_time_10_14, false) :-
		xsd::valid(dateTime, "2020-00-01T00:00:00").

	test(xsd_datatypes_date_time_10_15, false) :-
		xsd::valid(dateTime, "2020-01-00T00:00:00").

	test(xsd_datatypes_date_time_10_16, false) :-
		xsd::valid(dateTime, "2020-01-01T25:00:00").

	test(xsd_datatypes_date_time_10_17, false) :-
		xsd::valid(dateTime, "2020-01-01T24:00:01").

	test(xsd_datatypes_date_time_10_18, false) :-
		xsd::valid(dateTime, "2020-01-01T24:01:00").

	test(xsd_datatypes_date_time_10_19, false) :-
		xsd::valid(dateTime, "2020-01-01T00:60:00").

	test(xsd_datatypes_date_time_10_20, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:60").

	test(xsd_datatypes_date_time_10_21, false) :-
		xsd::valid(dateTime, "2020-01-01").

	test(xsd_datatypes_date_time_10_22, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00").

	test(xsd_datatypes_date_time_10_23, false) :-
		xsd::valid(dateTime, "2020-01-01T0:00:00").

	test(xsd_datatypes_date_time_10_24, false) :-
		xsd::valid(dateTime, "2020-01-01 00:00:00").

	test(xsd_datatypes_date_time_10_25, false) :-
		xsd::valid(dateTime, "20-01-01T00:00:00").

	test(xsd_datatypes_date_time_10_26, false) :-
		xsd::valid(dateTime, "02020-01-01T00:00:00").

	test(xsd_datatypes_date_time_10_27, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00.").

	test(xsd_datatypes_date_time_10_28, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+14:01").

	test(xsd_datatypes_date_time_10_29, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+15:00").

	test(xsd_datatypes_date_time_10_30, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+0100").

	test(xsd_datatypes_date_time_10_31, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+01:60").

	test(xsd_datatypes_date_time_10_32, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00z").

	test(xsd_datatypes_date_time_10_33, false) :-
		xsd::valid(dateTime, " 2020-01-01T00:00:00").

	test(xsd_datatypes_date_time_10_34, deterministic) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+14:00").

	test(xsd_datatypes_date_time_10_35, deterministic(Canonical == "2020-03-01T00:00:00")) :-
		xsd::canonical(dateTime, "2020-02-29T24:00:00", Canonical).

	test(xsd_datatypes_date_time_10_36, deterministic(Canonical == "2020-01-01T10:20:30.5+05:30")) :-
		xsd::canonical(dateTime, "2020-01-01T10:20:30.500+05:30", Canonical).

	test(xsd_datatypes_date_time_10_37, deterministic(Canonical == "2020-01-01T00:00:00Z")) :-
		xsd::canonical(dateTime, "2020-01-01T00:00:00+00:00", Canonical).

	test(xsd_datatypes_date_time_10_38, deterministic(Canonical == "0001-01-01T00:00:00.001")) :-
		xsd::canonical(dateTime, "0001-01-01T00:00:00.0010", Canonical).

	test(xsd_datatypes_date_time_10_39, deterministic(Canonical == "-0001-01-01T00:00:00")) :-
		xsd::canonical(dateTime, "-0001-01-01T00:00:00", Canonical).

	test(xsd_datatypes_date_time_10_40, deterministic(Canonical == "2020-01-01T00:00:00-05:00")) :-
		xsd::canonical(dateTime, "2020-01-01T00:00:00-05:00", Canonical).

	test(xsd_datatypes_date_time_10_41, deterministic(Lexical == "2020-01-01T00:00:00Z")) :-
		xsd::lexical(dateTime, dateTime(2020, 1, 1, 0, 0, 0, 0), Lexical).

	test(xsd_datatypes_date_time_10_42, false) :-
		xsd::lexical(dateTime, dateTime(2020, 13, 1, 0, 0, 0, none), _).

	test(xsd_datatypes_date_time_10_43, false) :-
		xsd::lexical(dateTime, dateTime(2020, 1, 1, 24, 0, 0, none), _).

	test(xsd_datatypes_date_time_10_44, false) :-
		xsd::lexical(dateTime, dateTime(2020, 1, 1, 0, 0, 0, 900), _).

	test(xsd_datatypes_date_time_stamp_10_45, deterministic(Value == dateTime(2020, 1, 1, 0, 0, 0, 0))) :-
		xsd::value(dateTimeStamp, "2020-01-01T00:00:00Z", Value).

	test(xsd_datatypes_date_time_stamp_10_46, deterministic) :-
		xsd::valid(dateTimeStamp, "2020-01-01T00:00:00+01:00").

	test(xsd_datatypes_date_time_stamp_10_47, false) :-
		xsd::valid(dateTimeStamp, "2020-01-01T00:00:00").

	test(xsd_datatypes_date_time_stamp_10_48, false) :-
		xsd::lexical(dateTimeStamp, dateTime(2020, 1, 1, 0, 0, 0, none), _).

	test(xsd_datatypes_time_10_49, deterministic(Value == time(13, 20, 0, -300))) :-
		xsd::value(time, "13:20:00-05:00", Value).

	test(xsd_datatypes_time_10_50, deterministic(Value == time(0, 0, 0, none))) :-
		xsd::value(time, "24:00:00", Value).

	test(xsd_datatypes_time_10_51, deterministic(Value == time(1, 2, decimal(33, 1), 0))) :-
		xsd::value(time, "01:02:03.30Z", Value).

	test(xsd_datatypes_time_10_52, false) :-
		xsd::valid(time, "24:00:01").

	test(xsd_datatypes_time_10_53, false) :-
		xsd::valid(time, "13:20").

	test(xsd_datatypes_time_10_54, false) :-
		xsd::valid(time, "1:20:00").

	test(xsd_datatypes_time_10_55, false) :-
		xsd::valid(time, "13:20:00.").

	test(xsd_datatypes_time_10_56, deterministic(Canonical == "00:00:00")) :-
		xsd::canonical(time, "24:00:00.000", Canonical).

	test(xsd_datatypes_time_10_57, deterministic(Canonical == "01:02:03.3Z")) :-
		xsd::canonical(time, "01:02:03.30Z", Canonical).

	test(xsd_datatypes_time_10_58, deterministic(Lexical == "10:00:00+01:00")) :-
		xsd::lexical(time, time(10, 0, 0, 60), Lexical).

	test(xsd_datatypes_date_10_59, deterministic(Value == date(2000, 2, 29, 0))) :-
		xsd::value(date, "2000-02-29Z", Value).

	test(xsd_datatypes_date_10_60, deterministic(Value == date(12, 1, 1, none))) :-
		xsd::value(date, "0012-01-01", Value).

	test(xsd_datatypes_date_10_61, deterministic(Value == date(12345, 1, 1, none))) :-
		xsd::value(date, "12345-01-01", Value).

	test(xsd_datatypes_date_10_62, deterministic(Value == date(-10, 5, 6, 840))) :-
		xsd::value(date, "-0010-05-06+14:00", Value).

	test(xsd_datatypes_date_10_63, false) :-
		xsd::valid(date, "2020-02-30").

	test(xsd_datatypes_date_10_64, false) :-
		xsd::valid(date, "1900-02-29").

	test(xsd_datatypes_date_10_65, false) :-
		xsd::valid(date, "2020-1-01").

	test(xsd_datatypes_date_10_66, false) :-
		xsd::valid(date, "2020-01-01T00:00:00").

	test(xsd_datatypes_date_10_67, false) :-
		xsd::valid(date, "12-01-01").

	test(xsd_datatypes_date_10_68, deterministic(Canonical == "2020-01-01")) :-
		xsd::canonical(date, "2020-01-01", Canonical).

	test(xsd_datatypes_date_10_69, deterministic(Canonical == "2000-02-29Z")) :-
		xsd::canonical(date, "2000-02-29+00:00", Canonical).

	test(xsd_datatypes_date_10_70, false) :-
		xsd::lexical(date, date(2021, 2, 29, none), _).

	test(xsd_datatypes_g_year_10_71, deterministic(Value == g_year(2020, none))) :-
		xsd::value(gYear, "2020", Value).

	test(xsd_datatypes_g_year_10_72, deterministic(Value == g_year(-44, 60))) :-
		xsd::value(gYear, "-0044+01:00", Value).

	test(xsd_datatypes_g_year_10_73, deterministic(Value == g_year(10000, 0))) :-
		xsd::value(gYear, "10000Z", Value).

	test(xsd_datatypes_g_year_10_74, false) :-
		xsd::valid(gYear, "20").

	test(xsd_datatypes_g_year_10_75, false) :-
		xsd::valid(gYear, "020000").

	test(xsd_datatypes_g_year_10_76, deterministic(Canonical == "2020-05:00")) :-
		xsd::canonical(gYear, "2020-05:00", Canonical).

	test(xsd_datatypes_g_year_month_10_77, deterministic(Value == g_year_month(2020, 5, 840))) :-
		xsd::value(gYearMonth, "2020-05+14:00", Value).

	test(xsd_datatypes_g_year_month_10_78, deterministic(Value == g_year_month(2020, 5, none))) :-
		xsd::value(gYearMonth, "2020-05", Value).

	test(xsd_datatypes_g_year_month_10_79, false) :-
		xsd::valid(gYearMonth, "2020-13").

	test(xsd_datatypes_g_year_month_10_80, false) :-
		xsd::valid(gYearMonth, "2020-05+14:01").

	test(xsd_datatypes_g_year_month_10_81, false) :-
		xsd::valid(gYearMonth, "2020-5").

	test(xsd_datatypes_g_year_month_10_82, deterministic(Canonical == "2020-05Z")) :-
		xsd::canonical(gYearMonth, "2020-05+00:00", Canonical).

	test(xsd_datatypes_g_month_10_83, deterministic(Value == g_month(5, none))) :-
		xsd::value(gMonth, "--05", Value).

	test(xsd_datatypes_g_month_10_84, deterministic(Value == g_month(12, -300))) :-
		xsd::value(gMonth, "--12-05:00", Value).

	test(xsd_datatypes_g_month_10_85, false) :-
		xsd::valid(gMonth, "--13").

	test(xsd_datatypes_g_month_10_86, false) :-
		xsd::valid(gMonth, "--00").

	test(xsd_datatypes_g_month_10_87, false) :-
		xsd::valid(gMonth, "-05").

	test(xsd_datatypes_g_month_10_88, false) :-
		xsd::valid(gMonth, "--5").

	test(xsd_datatypes_g_month_day_10_89, deterministic(Value == g_month_day(2, 29, none))) :-
		xsd::value(gMonthDay, "--02-29", Value).

	test(xsd_datatypes_g_month_day_10_90, deterministic(Value == g_month_day(12, 31, 0))) :-
		xsd::value(gMonthDay, "--12-31Z", Value).

	test(xsd_datatypes_g_month_day_10_91, false) :-
		xsd::valid(gMonthDay, "--02-30").

	test(xsd_datatypes_g_month_day_10_92, false) :-
		xsd::valid(gMonthDay, "--04-31").

	test(xsd_datatypes_g_month_day_10_93, false) :-
		xsd::valid(gMonthDay, "--13-01").

	test(xsd_datatypes_g_month_day_10_94, false) :-
		xsd::valid(gMonthDay, "--01-00").

	test(xsd_datatypes_g_month_day_10_95, false) :-
		xsd::valid(gMonthDay, "01-01").

	test(xsd_datatypes_g_day_10_96, deterministic(Value == g_day(31, none))) :-
		xsd::value(gDay, "---31", Value).

	test(xsd_datatypes_g_day_10_97, deterministic(Value == g_day(1, 330))) :-
		xsd::value(gDay, "---01+05:30", Value).

	test(xsd_datatypes_g_day_10_98, false) :-
		xsd::valid(gDay, "---32").

	test(xsd_datatypes_g_day_10_99, false) :-
		xsd::valid(gDay, "---00").

	test(xsd_datatypes_g_day_10_100, false) :-
		xsd::valid(gDay, "--31").

	test(xsd_datatypes_g_day_10_101, false) :-
		xsd::valid(gDay, "---1").

	test(xsd_datatypes_g_day_10_102, deterministic(Lexical == "---15Z")) :-
		xsd::lexical(gDay, g_day(15, 0), Lexical).

	test(xsd_datatypes_g_month_10_103, deterministic(Lexical == "--02")) :-
		xsd::lexical(gMonth, g_month(2, none), Lexical).

	test(xsd_datatypes_g_month_day_10_104, deterministic(Lexical == "--02-29")) :-
		xsd::lexical(gMonthDay, g_month_day(2, 29, none), Lexical).

	test(xsd_datatypes_g_year_month_10_105, deterministic(Lexical == "0099-01")) :-
		xsd::lexical(gYearMonth, g_year_month(99, 1, none), Lexical).

	test(xsd_datatypes_g_year_10_106, deterministic(Lexical == "-0001")) :-
		xsd::lexical(gYear, g_year(-1, none), Lexical).

	% binary data

	test(xsd_datatypes_hex_binary_11_01, deterministic(Value == [15, 184])) :-
		xsd::value(hexBinary, "0fB8", Value).

	test(xsd_datatypes_hex_binary_11_02, deterministic(Value == [])) :-
		xsd::value(hexBinary, "", Value).

	test(xsd_datatypes_hex_binary_11_03, deterministic(Value == [0, 255])) :-
		xsd::value(hexBinary, "00ff", Value).

	test(xsd_datatypes_hex_binary_11_04, false) :-
		xsd::valid(hexBinary, "0fB").

	test(xsd_datatypes_hex_binary_11_05, false) :-
		xsd::valid(hexBinary, "0g").

	test(xsd_datatypes_hex_binary_11_06, false) :-
		xsd::valid(hexBinary, "0f B8").

	test(xsd_datatypes_hex_binary_11_07, false) :-
		xsd::valid(hexBinary, "0x0f").

	test(xsd_datatypes_hex_binary_11_08, deterministic(Canonical == "0FB8")) :-
		xsd::canonical(hexBinary, "0fb8", Canonical).

	test(xsd_datatypes_hex_binary_11_09, deterministic(Lexical == "00FF")) :-
		xsd::lexical(hexBinary, [0, 255], Lexical).

	test(xsd_datatypes_hex_binary_11_10, false) :-
		xsd::lexical(hexBinary, [256], _).

	test(xsd_datatypes_hex_binary_11_11, false) :-
		xsd::lexical(hexBinary, [-1], _).

	test(xsd_datatypes_hex_binary_11_12, false) :-
		xsd::lexical(hexBinary, [a], _).

	test(xsd_datatypes_base64_binary_11_13, deterministic(Value == [77, 97, 110])) :-
		xsd::value(base64Binary, "TWFu", Value).

	test(xsd_datatypes_base64_binary_11_14, deterministic(Value == [77, 97])) :-
		xsd::value(base64Binary, "TWE=", Value).

	test(xsd_datatypes_base64_binary_11_15, deterministic(Value == [77])) :-
		xsd::value(base64Binary, "TQ==", Value).

	test(xsd_datatypes_base64_binary_11_16, deterministic(Value == [])) :-
		xsd::value(base64Binary, "", Value).

	test(xsd_datatypes_base64_binary_11_17, deterministic(Value == [251, 255, 190])) :-
		xsd::value(base64Binary, "+/++", Value).

	test(xsd_datatypes_base64_binary_11_18, deterministic(Value == [77, 97, 110, 77])) :-
		xsd::value(base64Binary, "TWFuTQ==", Value).

	test(xsd_datatypes_base64_binary_11_19, false) :-
		xsd::valid(base64Binary, "TQ=").

	test(xsd_datatypes_base64_binary_11_20, false) :-
		xsd::valid(base64Binary, "TQ").

	test(xsd_datatypes_base64_binary_11_21, false) :-
		xsd::valid(base64Binary, "TR==").

	test(xsd_datatypes_base64_binary_11_22, false) :-
		xsd::valid(base64Binary, "TWF=").

	test(xsd_datatypes_base64_binary_11_23, false) :-
		xsd::valid(base64Binary, "TW=u").

	test(xsd_datatypes_base64_binary_11_24, false) :-
		xsd::valid(base64Binary, "=TWF").

	test(xsd_datatypes_base64_binary_11_25, false) :-
		xsd::valid(base64Binary, "TWFu=").

	test(xsd_datatypes_base64_binary_11_26, false) :-
		xsd::valid(base64Binary, "TQ==TQ==").

	test(xsd_datatypes_base64_binary_11_27, false) :-
		xsd::valid(base64Binary, "TW-u").

	test(xsd_datatypes_base64_binary_11_28, deterministic(Lexical == "TWFu")) :-
		xsd::lexical(base64Binary, [77, 97, 110], Lexical).

	test(xsd_datatypes_base64_binary_11_29, deterministic(Lexical == "TWE=")) :-
		xsd::lexical(base64Binary, [77, 97], Lexical).

	test(xsd_datatypes_base64_binary_11_30, deterministic(Lexical == "TQ==")) :-
		xsd::lexical(base64Binary, [77], Lexical).

	test(xsd_datatypes_base64_binary_11_31, false) :-
		xsd::lexical(base64Binary, [300], _).

	test(xsd_datatypes_base64_binary_11_32, deterministic(Canonical == "TWFu")) :-
		xsd::canonical(base64Binary, "TWFu", Canonical).

	test(xsd_datatypes_base64_binary_11_33, deterministic(Value == [77, 97, 110, 77, 97, 110])) :-
		xsd::value(base64Binary, "TWFu TWFu", Value).

	test(xsd_datatypes_base64_binary_11_34, deterministic(Value == [77, 97, 110])) :-
		xsd::value(base64Binary, "T W F u", Value).

	test(xsd_datatypes_base64_binary_11_35, deterministic(Value == [77])) :-
		xsd::value(base64Binary, "T Q = =", Value).

	test(xsd_datatypes_base64_binary_11_36, deterministic(Canonical == "TWFuTWE=")) :-
		xsd::canonical(base64Binary, "TWFu TW E=", Canonical).

	test(xsd_datatypes_base64_binary_11_37, false) :-
		xsd::valid(base64Binary, " TWFu").

	test(xsd_datatypes_base64_binary_11_38, false) :-
		xsd::valid(base64Binary, "TWFu  TWFu").

	test(xsd_datatypes_base64_binary_11_39, false) :-
		xsd::valid(base64Binary, "TQ== ").

	% Name, NCName, NMTOKEN, ID, IDREF, and ENTITY tests

	test(xsd_datatypes_xml_names_13_01, deterministic) :-
		forall(
			member(Datatype, ['Name', 'NCName', 'ID', 'IDREF', 'ENTITY']),
			xsd::valid(Datatype, "_a-b.c1")
		).

	test(xsd_datatypes_xml_names_13_02, deterministic) :-
		xsd::valid('Name', "xs:string").

	test(xsd_datatypes_xml_names_13_03, false) :-
		xsd::valid('NCName', "xs:string").

	test(xsd_datatypes_xml_names_13_04, false) :-
		forall(
			member(Datatype, ['Name', 'NCName', 'ID', 'IDREF', 'ENTITY']),
			xsd::valid(Datatype, "1abc")
		).

	test(xsd_datatypes_xml_names_13_05, false) :-
		xsd::valid('Name', "").

	test(xsd_datatypes_xml_names_13_06, false) :-
		xsd::valid('NMTOKEN', "").

	test(xsd_datatypes_xml_names_13_07, deterministic) :-
		xsd::valid('NMTOKEN', "1abc:-.").

	test(xsd_datatypes_xml_names_13_08, false) :-
		xsd::valid('NMTOKEN', "a b").

	test(xsd_datatypes_xml_names_13_09, false) :-
		xsd::valid('Name', "a b").

	test(xsd_datatypes_xml_names_13_10, false) :-
		xsd::valid('NCName', "-a").

	test(xsd_datatypes_xml_names_13_11, deterministic(Value == "abc")) :-
		xsd::value('NCName', "abc", Value).

	test(xsd_datatypes_xml_names_13_12, deterministic(Canonical == "abc")) :-
		xsd::canonical('IDREF', "abc", Canonical).

	test(xsd_datatypes_xml_names_13_13, deterministic(Base == 'NCName')) :-
		xsd::base_type('ID', Base).

	test(xsd_datatypes_xml_names_13_14, deterministic(Base == token)) :-
		xsd::base_type('NMTOKEN', Base).

	test(xsd_datatypes_xml_names_13_15, deterministic(Base == 'Name')) :-
		xsd::base_type('NCName', Base).

	test(xsd_datatypes_xml_names_13_16, deterministic(IRI == 'http://www.w3.org/2001/XMLSchema#NCName')) :-
		xsd::datatype_iri('NCName', IRI).

	test(xsd_datatypes_xml_names_13_17, deterministic) :-
		xsd::valid('http://www.w3.org/2001/XMLSchema#NMTOKEN', "a:b").

	% compare/5 and equal/4 tests

	test(xsd_datatypes_compare_14_01, deterministic(Order == (<))) :-
		xsd::compare(Order, integer, "1", integer, "2").

	test(xsd_datatypes_compare_14_02, deterministic(Order == (=))) :-
		xsd::compare(Order, decimal, "1.50", decimal, "1.5").

	test(xsd_datatypes_compare_14_03, deterministic(Order == (=))) :-
		xsd::compare(Order, integer, "01", decimal, "1.0").

	test(xsd_datatypes_compare_14_04, deterministic(Order == (=))) :-
		xsd::compare(Order, double, "1.5E0", decimal, "1.5").

	test(xsd_datatypes_compare_14_05, deterministic(Order == (=))) :-
		xsd::compare(Order, decimal, "0.1", double, "0.1E0").

	test(xsd_datatypes_compare_14_06, deterministic(Order == (>))) :-
		xsd::compare(Order, double, "INF", double, "1.0E300").

	test(xsd_datatypes_compare_14_07, deterministic(Order == (<))) :-
		xsd::compare(Order, double, "-INF", decimal, "-123456789.123").

	test(xsd_datatypes_compare_14_08, false) :-
		xsd::compare(_, double, "NaN", double, "NaN").

	test(xsd_datatypes_compare_14_09, false) :-
		xsd::compare(_, double, "NaN", integer, "1").

	test(xsd_datatypes_compare_14_10, deterministic(Order == (=))) :-
		xsd::compare(Order, double, "-0", double, "0").

	test(xsd_datatypes_compare_14_11, deterministic(Order == (=))) :-
		xsd::compare(Order, double, "INF", float, "INF").

	test(xsd_datatypes_compare_14_12, deterministic(Order == (>))) :-
		xsd::compare(Order, decimal, "10.25", integer, "10").

	test(xsd_datatypes_compare_14_13, deterministic(Order == (<))) :-
		xsd::compare(Order, integer, "-5", unsignedByte, "0").

	test(xsd_datatypes_compare_14_14, deterministic(Order == (<))) :-
		xsd::compare(Order, string, "a", string, "ab").

	test(xsd_datatypes_compare_14_15, deterministic(Order == (>))) :-
		xsd::compare(Order, token, "b", normalizedString, "a b").

	test(xsd_datatypes_compare_14_16, deterministic(Order == (=))) :-
		xsd::compare(Order, normalizedString, "x", 'NCName', "x").

	test(xsd_datatypes_compare_14_17, deterministic(Order == (<))) :-
		xsd::compare(Order, boolean, "false", boolean, "1").

	test(xsd_datatypes_compare_14_18, deterministic(Order == (<))) :-
		xsd::compare(Order, hexBinary, "00FF", hexBinary, "0100").

	test(xsd_datatypes_compare_14_19, deterministic(Order == (<))) :-
		xsd::compare(Order, anyURI, "http://a/b", anyURI, "http://a/c").

	test(xsd_datatypes_compare_14_20, false) :-
		xsd::compare(_, integer, "1", string, "1").

	test(xsd_datatypes_compare_14_21, false) :-
		xsd::compare(_, string, "a", anyURI, "a").

	test(xsd_datatypes_compare_14_22, false) :-
		xsd::compare(_, hexBinary, "0F", base64Binary, "Dw==").

	test(xsd_datatypes_compare_14_23, false) :-
		xsd::compare(_, integer, "a", integer, "1").

	test(xsd_datatypes_compare_14_24, false) :-
		xsd::compare(_, integer, "1", integer, "b").

	test(xsd_datatypes_compare_14_25, error(domain_error(xsd_datatype, foo))) :-
		xsd::compare(_, foo, "1", integer, "1").

	test(xsd_datatypes_compare_14_26, error(instantiation_error)) :-
		xsd::compare(_, integer, "1", _, "1").

	test(xsd_datatypes_compare_14_27, deterministic(Order == (=))) :-
		xsd::compare(Order, yearMonthDuration, "P1Y", yearMonthDuration, "P12M").

	test(xsd_datatypes_compare_14_28, deterministic(Order == (=))) :-
		xsd::compare(Order, dayTimeDuration, "PT1H", dayTimeDuration, "PT60M").

	test(xsd_datatypes_compare_14_29, deterministic(Order == (<))) :-
		xsd::compare(Order, dayTimeDuration, "PT1S", dayTimeDuration, "PT1M").

	test(xsd_datatypes_compare_14_30, false) :-
		xsd::compare(_, duration, "P1M", duration, "P30D").

	test(xsd_datatypes_compare_duration_reference_dates_1, deterministic(Order == (<))) :-
		xsd::compare(Order, duration, "P1M", duration, "P32D").

	test(xsd_datatypes_compare_duration_reference_dates_2, deterministic(Order == (>))) :-
		xsd::compare(Order, duration, "P1M", duration, "P27D").

	test(xsd_datatypes_compare_duration_reference_dates_3, deterministic(Order == (>))) :-
		xsd::compare(Order, duration, "-P1M", duration, "-P32D").

	test(xsd_datatypes_compare_duration_reference_dates_4, false) :-
		xsd::compare(_, duration, "P1M", duration, "P31D").

	test(xsd_datatypes_compare_14_31, deterministic(Order == (>))) :-
		xsd::compare(Order, duration, "P1Y", yearMonthDuration, "P11M").

	test(xsd_datatypes_compare_14_32, deterministic(Order == (=))) :-
		xsd::compare(Order, dayTimeDuration, "PT1.50S", dayTimeDuration, "PT1.5S").

	test(xsd_datatypes_compare_14_33, deterministic(Order == (=))) :-
		xsd::compare(Order, dateTime, "2020-01-01T00:00:00Z", dateTime, "2019-12-31T19:00:00-05:00").

	test(xsd_datatypes_compare_14_34, deterministic(Order == (<))) :-
		xsd::compare(Order, dateTime, "2020-01-01T00:00:00Z", dateTime, "2020-01-01T00:00:01Z").

	test(xsd_datatypes_compare_14_35, deterministic(Order == (=))) :-
		xsd::compare(Order, dateTime, "2020-01-01T12:00:00+00:00", dateTimeStamp, "2020-01-01T12:00:00Z").

	test(xsd_datatypes_compare_14_36, false) :-
		xsd::compare(_, dateTime, "2020-01-01T12:00:00", dateTime, "2020-01-01T12:00:00Z").

	test(xsd_datatypes_compare_14_37, deterministic(Order == (<))) :-
		xsd::compare(Order, dateTime, "2020-01-01T00:00:00", dateTime, "2020-01-02T00:00:00Z").

	test(xsd_datatypes_compare_14_38, deterministic(Order == (>))) :-
		xsd::compare(Order, dateTime, "2020-01-03T00:00:00", dateTime, "2020-01-02T00:00:00Z").

	test(xsd_datatypes_compare_14_39, deterministic(Order == (<))) :-
		xsd::compare(Order, dateTime, "2020-01-02T00:00:00Z", dateTime, "2020-01-03T00:00:00").

	test(xsd_datatypes_compare_14_40, deterministic(Order == (>))) :-
		xsd::compare(Order, dateTime, "2020-01-04T00:00:00Z", dateTime, "2020-01-03T00:00:00").

	test(xsd_datatypes_compare_14_41, deterministic(Order == (=))) :-
		xsd::compare(Order, dateTime, "2020-01-01T00:00:00.50Z", dateTime, "2020-01-01T00:00:00.5Z").

	test(xsd_datatypes_compare_14_42, deterministic(Order == (<))) :-
		xsd::compare(Order, dateTime, "2020-01-01T00:00:00.4Z", dateTime, "2020-01-01T00:00:00.45Z").

	test(xsd_datatypes_compare_14_43, deterministic(Order == (=))) :-
		xsd::compare(Order, dateTime, "2020-01-01T24:00:00Z", dateTime, "2020-01-02T00:00:00Z").

	test(xsd_datatypes_compare_14_44, deterministic(Order == (=))) :-
		xsd::compare(Order, date, "2020-01-01Z", date, "2020-01-01+00:00").

	test(xsd_datatypes_compare_14_45, deterministic(Order == (<))) :-
		xsd::compare(Order, date, "2020-02-28", date, "2020-02-29").

	test(xsd_datatypes_compare_14_46, deterministic(Order == (<))) :-
		xsd::compare(Order, date, "2020-02-29", date, "2020-03-01").

	test(xsd_datatypes_compare_14_47, deterministic(Order == (>))) :-
		xsd::compare(Order, date, "0001-01-01", date, "0000-12-31").

	test(xsd_datatypes_compare_14_48, deterministic(Order == (<))) :-
		xsd::compare(Order, date, "-0001-12-31", date, "0000-01-01").

	test(xsd_datatypes_compare_14_49, deterministic(Order == (=))) :-
		xsd::compare(Order, time, "12:00:00Z", time, "07:00:00-05:00").

	test(xsd_datatypes_compare_14_50, deterministic(Order == (>))) :-
		xsd::compare(Order, time, "23:00:00-05:00", time, "03:00:00Z").

	test(xsd_datatypes_compare_14_51, deterministic(Order == (<))) :-
		xsd::compare(Order, gYear, "2019", gYear, "2020").

	test(xsd_datatypes_compare_14_52, deterministic(Order == (<))) :-
		xsd::compare(Order, gYearMonth, "2020-02", gYearMonth, "2020-03").

	test(xsd_datatypes_compare_14_53, deterministic(Order == (<))) :-
		xsd::compare(Order, gMonthDay, "--02-29", gMonthDay, "--03-01").

	test(xsd_datatypes_compare_14_54, deterministic(Order == (<))) :-
		xsd::compare(Order, gDay, "---01", gDay, "---02").

	test(xsd_datatypes_compare_14_55, deterministic(Order == (<))) :-
		xsd::compare(Order, gMonth, "--01", gMonth, "--02").

	test(xsd_datatypes_compare_14_56, false) :-
		xsd::compare(_, date, "2020-01-01", dateTime, "2020-01-01T00:00:00").

	test(xsd_datatypes_compare_14_57, false) :-
		xsd::compare(_, gYear, "2020", gYearMonth, "2020-01").

	test(xsd_datatypes_compare_14_58, deterministic(Order == (<))) :-
		xsd::compare(Order, 'http://www.w3.org/2001/XMLSchema#integer', "1", 'http://www.w3.org/2001/XMLSchema#integer', "2").

	test(xsd_datatypes_equal_15_01, deterministic) :-
		xsd::equal(integer, "01", decimal, "1.00").

	test(xsd_datatypes_equal_15_02, deterministic) :-
		xsd::equal(integer, "255", unsignedByte, "255").

	test(xsd_datatypes_equal_15_03, deterministic) :-
		xsd::equal(double, "NaN", double, "NaN").

	test(xsd_datatypes_equal_15_04, deterministic) :-
		xsd::equal(double, "NaN", float, "NaN").

	test(xsd_datatypes_equal_15_05, false) :-
		xsd::equal(double, "NaN", decimal, "1").

	test(xsd_datatypes_equal_15_06, deterministic) :-
		xsd::equal(double, "-0", decimal, "0").

	test(xsd_datatypes_equal_15_07, false) :-
		xsd::equal(integer, "1", integer, "2").

	test(xsd_datatypes_equal_15_08, deterministic) :-
		xsd::equal(string, "abc", token, "abc").

	test(xsd_datatypes_equal_15_09, false) :-
		xsd::equal(string, "abc", anyURI, "abc").

	test(xsd_datatypes_equal_15_10, deterministic) :-
		xsd::equal(boolean, "1", boolean, "true").

	test(xsd_datatypes_equal_15_11, deterministic) :-
		xsd::equal(hexBinary, "CAFE", hexBinary, "cafe").

	test(xsd_datatypes_equal_15_12, false) :-
		xsd::equal(hexBinary, "0F", base64Binary, "Dw==").

	test(xsd_datatypes_equal_15_13, deterministic) :-
		xsd::equal(base64Binary, "Dw==", base64Binary, "D w = =").

	test(xsd_datatypes_equal_15_14, deterministic) :-
		xsd::equal(duration, "P0Y", dayTimeDuration, "PT0S").

	test(xsd_datatypes_equal_15_15, false) :-
		xsd::equal(duration, "P1M", duration, "P30D").

	test(xsd_datatypes_equal_15_16, deterministic) :-
		xsd::equal(dateTime, "2020-01-01T00:00:00Z", dateTime, "2019-12-31T19:00:00-05:00").

	test(xsd_datatypes_equal_15_17, false) :-
		xsd::equal(dateTime, "2020-01-01T00:00:00", dateTime, "2020-01-01T00:00:00Z").

	test(xsd_datatypes_equal_15_18, deterministic) :-
		xsd::equal(dateTime, "2020-01-01T00:00:00", dateTime, "2020-01-01T00:00:00.0").

	test(xsd_datatypes_equal_15_19, deterministic) :-
		xsd::equal(gYear, "2020Z", gYear, "2020+00:00").

	test(xsd_datatypes_equal_15_20, false) :-
		xsd::equal(integer, "a", integer, "a").

	test(xsd_datatypes_equal_15_21, false) :-
		xsd::equal(date, "2020-01-01", dateTime, "2020-01-01T00:00:00").

	test(xsd_datatypes_equal_15_22, error(domain_error(xsd_datatype, foo))) :-
		xsd::equal(foo, "1", integer, "1").

	% round trips

	test(xsd_datatypes_round_trip_12_01, deterministic) :-
		forall(
			member(Datatype-Lexical, [
				boolean-"true", integer-"-12", int-"123", decimal-"-0.75", double-"1.25E3", float-"-4.5E-2",
				duration-"-P1Y2M3DT4H5M6.7S", yearMonthDuration-"P10Y", dayTimeDuration-"P3DT4H",
				dateTime-"2020-02-29T12:34:56.789-03:30", dateTimeStamp-"2020-02-29T12:34:56Z", time-"12:34:56.7Z",
				date-"2024-02-29", gYearMonth-"2024-02", gYear-"2024", gMonthDay-"--02-29", gDay-"---29", gMonth-"--02",
				hexBinary-"CAFE", base64Binary-"Y2FmZQ==", string-"abc", token-"a b", language-"pt-BR",
				anyURI-"http://example.com/a"
			]),
			(	xsd::canonical(Datatype, Lexical, Canonical),
				Canonical == Lexical,
				xsd::value(Datatype, Lexical, Value),
				xsd::lexical(Datatype, Value, Lexical)
			)
		).

	test(xsd_datatypes_round_trip_12_02, deterministic) :-
		forall(
			member(Lexical, ["1", "-1", "1.5", "0.001", "123456789.123456789", "-0.5"]),
			(	xsd::value(decimal, Lexical, Value),
				xsd::lexical(decimal, Value, Canonical),
				xsd::value(decimal, Canonical, Value)
			)
		).

	test(xsd_datatypes_round_trip_12_03, deterministic) :-
		forall(
			member(Lexical, ["1.5", "0.1", "1e10", "123456.789", "-3.0e-5", "1e300", "2.2250738585072014e-308"]),
			(	xsd::value(double, Lexical, Value),
				xsd::lexical(double, Value, Canonical),
				xsd::value(double, Canonical, Value)
			)
		).
