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
		member/2
	]).

	% datatype/1, datatype_iri/2, and base_type/2 tests

	test(datatype_1_01, true(Count == 36)) :-
		findall(Name, xsd::datatype(Name), Names),
		length(Names, Count).

	test(datatype_1_02, deterministic) :-
		xsd::datatype(dateTime).

	test(datatype_iri_2_01, deterministic(IRI == 'http://www.w3.org/2001/XMLSchema#integer')) :-
		xsd::datatype_iri(integer, IRI).

	test(datatype_iri_2_02, deterministic(Name == gYearMonth)) :-
		xsd::datatype_iri(Name, 'http://www.w3.org/2001/XMLSchema#gYearMonth').

	test(datatype_iri_2_03, false) :-
		xsd::datatype_iri(_, 'http://www.w3.org/2001/XMLSchema#foo').

	test(base_type_2_01, deterministic(Base == short)) :-
		xsd::base_type(byte, Base).

	test(base_type_2_02, deterministic(Base == anyAtomicType)) :-
		xsd::base_type(decimal, Base).

	test(base_type_2_03, deterministic(Base == decimal)) :-
		xsd::base_type('http://www.w3.org/2001/XMLSchema#integer', Base).

	test(base_type_2_04, deterministic(Base == nonNegativeInteger)) :-
		xsd::base_type(positiveInteger, Base).

	test(base_type_2_05, deterministic(Base == duration)) :-
		xsd::base_type(dayTimeDuration, Base).

	test(base_type_2_06, deterministic) :-
		forall(
			xsd::datatype(Name),
			(	xsd::base_type(Name, Base),
				(	Base == anyAtomicType
				;	xsd::datatype(Base)
				)
			)
		).

	test(base_type_2_07, error(domain_error(xsd_datatype, foo))) :-
		xsd::base_type(foo, _).

	% error tests

	test(valid_3_01, error(instantiation_error)) :-
		xsd::valid(_, '1').

	test(valid_3_02, error(domain_error(xsd_datatype, foo))) :-
		xsd::valid(foo, '1').

	test(valid_3_03, error(domain_error(xsd_datatype, 'http://www.w3.org/2001/XMLSchema#foo'))) :-
		xsd::valid('http://www.w3.org/2001/XMLSchema#foo', '1').

	test(value_3_04, error(instantiation_error)) :-
		xsd::value(_, '1', _).

	test(lexical_3_05, error(domain_error(xsd_datatype, 1))) :-
		xsd::lexical(1, 1, _).

	test(canonical_3_06, error(instantiation_error)) :-
		xsd::canonical(_, '1', _).

	test(valid_3_07, deterministic) :-
		xsd::valid('http://www.w3.org/2001/XMLSchema#integer', "12").

	% strings

	test(string_4_01, deterministic(Value == "abc")) :-
		xsd::value(string, "abc", Value).

	test(string_4_02, deterministic(Value == "")) :-
		xsd::value(string, "", Value).

	test(string_4_03, deterministic) :-
		xsd::valid(string, "  a\tb\nc\rd  ").

	test(string_4_04, false) :-
		xsd::valid(string, "a\x1\b").

	test(string_4_06, deterministic(Canonical == "a b")) :-
		xsd::canonical(string, "a b", Canonical).

	test(normalized_string_4_07, deterministic) :-
		xsd::valid(normalizedString, "  a  b  ").

	test(normalized_string_4_08, false) :-
		xsd::valid(normalizedString, "a\tb").

	test(normalized_string_4_09, false) :-
		xsd::valid(normalizedString, "a\nb").

	test(normalized_string_4_09b, deterministic(Lexical == "a  b")) :-
		xsd::lexical(normalizedString, "a  b", Lexical).

	test(token_4_10, deterministic) :-
		xsd::valid(token, "a b c").

	test(token_4_11, deterministic) :-
		xsd::valid(token, "").

	test(token_4_12, false) :-
		xsd::valid(token, " a").

	test(token_4_13, false) :-
		xsd::valid(token, "a ").

	test(token_4_14, false) :-
		xsd::valid(token, "a  b").

	test(token_4_15, false) :-
		xsd::valid(token, "a\tb").

	test(token_4_16, false) :-
		xsd::valid(token, " ").

	test(language_4_17, deterministic(Value == "en-US")) :-
		xsd::value(language, "en-US", Value).

	test(language_4_18, deterministic) :-
		xsd::valid(language, "zh-Hant-TW").

	test(language_4_19, deterministic) :-
		xsd::valid(language, "abcdefgh-12345678").

	test(language_4_20, false) :-
		xsd::valid(language, "").

	test(language_4_21, false) :-
		xsd::valid(language, "abcdefghi").

	test(language_4_22, false) :-
		xsd::valid(language, "en-").

	test(language_4_23, false) :-
		xsd::valid(language, "-en").

	test(language_4_24, false) :-
		xsd::valid(language, "e1").

	test(language_4_25, false) :-
		xsd::valid(language, "en_US").

	test(language_4_26, false) :-
		xsd::valid(language, "en-123456789").

	test(any_uri_4_27, deterministic) :-
		xsd::valid(anyURI, "http://example.com/a?b#c").

	test(any_uri_4_28, deterministic) :-
		xsd::valid(anyURI, "").

	test(any_uri_4_29, deterministic) :-
		xsd::valid(anyURI, "../relative/path").

	test(any_uri_4_30, deterministic) :-
		xsd::valid(anyURI, "http://example.com/a b").

	test(any_uri_4_31, deterministic) :-
		xsd::valid(anyURI, "urn:isbn:0451450523").

	test(any_uri_4_32, false) :-
		xsd::valid(anyURI, "http://[::1").

	test(any_uri_4_33, false) :-
		xsd::valid(anyURI, "http://example.com/%zz").

	test(any_uri_4_34, false) :-
		xsd::valid(anyURI, "1http://example.com").

	% booleans

	test(boolean_5_01, deterministic(Value == true)) :-
		xsd::value(boolean, "true", Value).

	test(boolean_5_02, deterministic(Value == true)) :-
		xsd::value(boolean, "1", Value).

	test(boolean_5_03, deterministic(Value == false)) :-
		xsd::value(boolean, "false", Value).

	test(boolean_5_04, deterministic(Value == false)) :-
		xsd::value(boolean, "0", Value).

	test(boolean_5_05, false) :-
		xsd::valid(boolean, "True").

	test(boolean_5_06, false) :-
		xsd::valid(boolean, "yes").

	test(boolean_5_07, false) :-
		xsd::valid(boolean, " true").

	test(boolean_5_08, false) :-
		xsd::valid(boolean, "").

	test(boolean_5_09, deterministic(Canonical == "true")) :-
		xsd::canonical(boolean, "1", Canonical).

	test(boolean_5_10, deterministic(Canonical == "false")) :-
		xsd::canonical(boolean, "0", Canonical).

	test(boolean_5_11, deterministic(Lexical == "true")) :-
		xsd::lexical(boolean, true, Lexical).

	test(boolean_5_12, false) :-
		xsd::lexical(boolean, yes, _).

	% integers

	test(integer_6_01, deterministic(Value == 7)) :-
		xsd::value(integer, "+007", Value).

	test(integer_6_02, deterministic(Value == 0)) :-
		xsd::value(integer, "-0", Value).

	test(integer_6_04, false) :-
		xsd::valid(integer, "1.0").

	test(integer_6_05, false) :-
		xsd::valid(integer, "").

	test(integer_6_06, false) :-
		xsd::valid(integer, "+").

	test(integer_6_07, false) :-
		xsd::valid(integer, " 1").

	test(integer_6_08, false) :-
		xsd::valid(integer, "1e2").

	test(integer_6_09, false) :-
		xsd::valid(integer, "0x10").

	test(integer_6_10, deterministic(Canonical == "7")) :-
		xsd::canonical(integer, "+007", Canonical).

	test(integer_6_11, deterministic(Canonical == "0")) :-
		xsd::canonical(integer, "-0", Canonical).

	test(integer_6_12, deterministic(Lexical == "-42")) :-
		xsd::lexical(integer, -42, Lexical).

	test(integer_6_13, false) :-
		xsd::lexical(integer, 4.0, _).

	test(integer_6_14, false) :-
		xsd::lexical(integer, abc, _).

	test(integer_6_15, deterministic) :-
		xsd::valid(nonPositiveInteger, "0").

	test(integer_6_16, false) :-
		xsd::valid(nonPositiveInteger, "1").

	test(integer_6_17, deterministic) :-
		xsd::valid(negativeInteger, "-1").

	test(integer_6_18, false) :-
		xsd::valid(negativeInteger, "0").

	test(integer_6_23, deterministic) :-
		xsd::valid(int, "2147483647").

	test(integer_6_24, false) :-
		xsd::valid(int, "2147483648").

	test(integer_6_25, deterministic) :-
		xsd::valid(int, "-2147483648").

	test(integer_6_26, false) :-
		xsd::valid(int, "-2147483649").

	test(integer_6_27, deterministic) :-
		xsd::valid(short, "-32768").

	test(integer_6_28, false) :-
		xsd::valid(short, "32768").

	test(integer_6_29, deterministic) :-
		xsd::valid(byte, "127").

	test(integer_6_30, false) :-
		xsd::valid(byte, "128").

	test(integer_6_31, deterministic) :-
		xsd::valid(byte, "-128").

	test(integer_6_32, false) :-
		xsd::valid(byte, "-129").

	test(integer_6_33, deterministic) :-
		xsd::valid(nonNegativeInteger, "0").

	test(integer_6_34, false) :-
		xsd::valid(nonNegativeInteger, "-1").

	test(integer_6_37, deterministic) :-
		xsd::valid(unsignedInt, "4294967295").

	test(integer_6_38, false) :-
		xsd::valid(unsignedInt, "4294967296").

	test(integer_6_39, deterministic) :-
		xsd::valid(unsignedShort, "65535").

	test(integer_6_40, false) :-
		xsd::valid(unsignedShort, "65536").

	test(integer_6_41, deterministic) :-
		xsd::valid(unsignedByte, "255").

	test(integer_6_42, false) :-
		xsd::valid(unsignedByte, "256").

	test(integer_6_43, false) :-
		xsd::valid(unsignedByte, "-1").

	test(integer_6_44, deterministic) :-
		xsd::valid(positiveInteger, "1").

	test(integer_6_45, false) :-
		xsd::valid(positiveInteger, "0").

	test(integer_6_46, false) :-
		xsd::lexical(byte, 128, _).

	test(integer_6_47, deterministic(Lexical == "127")) :-
		xsd::lexical(byte, 127, Lexical).

	% decimals

	test(decimal_7_01, deterministic(Value == decimal(15, 1))) :-
		xsd::value(decimal, "1.50", Value).

	test(decimal_7_02, deterministic(Value == decimal(0, 0))) :-
		xsd::value(decimal, "-0.0", Value).

	test(decimal_7_03, deterministic(Value == decimal(5, 1))) :-
		xsd::value(decimal, ".5", Value).

	test(decimal_7_04, deterministic(Value == decimal(5, 0))) :-
		xsd::value(decimal, "5.", Value).

	test(decimal_7_05, deterministic(Value == decimal(100, 0))) :-
		xsd::value(decimal, "100", Value).

	test(decimal_7_06, deterministic(Value == decimal(-12345, 3))) :-
		xsd::value(decimal, "-012.345000", Value).

	test(decimal_7_07, deterministic(Value == decimal(1, 3))) :-
		xsd::value(decimal, "+0.001", Value).

	test(decimal_7_08, false) :-
		xsd::valid(decimal, "1e2").

	test(decimal_7_09, false) :-
		xsd::valid(decimal, ".").

	test(decimal_7_10, false) :-
		xsd::valid(decimal, "").

	test(decimal_7_11, false) :-
		xsd::valid(decimal, "1.2.3").

	test(decimal_7_12, false) :-
		xsd::valid(decimal, "1,5").

	test(decimal_7_13, false) :-
		xsd::valid(decimal, "NaN").

	test(decimal_7_14, deterministic(Canonical == "1.5")) :-
		xsd::canonical(decimal, "1.50", Canonical).

	test(decimal_7_15, deterministic(Canonical == "0.0")) :-
		xsd::canonical(decimal, "-0.0", Canonical).

	test(decimal_7_16, deterministic(Canonical == "0.5")) :-
		xsd::canonical(decimal, ".5", Canonical).

	test(decimal_7_17, deterministic(Canonical == "100.0")) :-
		xsd::canonical(decimal, "100", Canonical).

	test(decimal_7_18, deterministic(Canonical == "-12.345")) :-
		xsd::canonical(decimal, "-012.345000", Canonical).

	test(decimal_7_19, deterministic(Canonical == "0.001")) :-
		xsd::canonical(decimal, "+0.001", Canonical).

	test(decimal_7_20, deterministic(Lexical == "-0.05")) :-
		xsd::lexical(decimal, decimal(-5, 2), Lexical).

	test(decimal_7_21, false) :-
		xsd::lexical(decimal, decimal(10, 1), _).

	test(decimal_7_22, false) :-
		xsd::lexical(decimal, 1.5, _).

	test(decimal_7_23, deterministic(Value == decimal(1, 0))) :-
		xsd::value(decimal, "1", Value).

	% floating-point numbers

	test(double_8_01, deterministic(Value =~= 1.5)) :-
		xsd::value(double, "1.5", Value).

	test(double_8_02, deterministic(Value =~= 1000.0)) :-
		xsd::value(double, "1e3", Value).

	test(double_8_03, deterministic(Value =~= -2.5)) :-
		xsd::value(double, "-2.5E0", Value).

	test(double_8_04, deterministic(Value =~= 0.5)) :-
		xsd::value(double, ".5", Value).

	test(double_8_05, deterministic(Value =~= 5.0)) :-
		xsd::value(double, "5.", Value).

	test(double_8_06, deterministic(Value =~= 120.0)) :-
		xsd::value(double, "1.2e+2", Value).

	test(double_8_07, deterministic(Value =~= 0.0)) :-
		xsd::value(double, "0", Value).

	test(double_8_08, deterministic(Value == negative_zero)) :-
		xsd::value(double, "-0", Value).

	test(double_8_08b, deterministic(Lexical == "-0.0E0")) :-
		xsd::value(double, "-0", Value),
		xsd::lexical(double, Value, Lexical).

	test(double_8_08c, deterministic(Value == negative_zero)) :-
		xsd::value(double, "-0.000e5", Value).

	test(double_8_09, deterministic(Value == positive_infinity)) :-
		xsd::value(double, "INF", Value).

	test(double_8_10, deterministic(Value == positive_infinity)) :-
		xsd::value(double, "+INF", Value).

	test(double_8_11, deterministic(Value == negative_infinity)) :-
		xsd::value(double, "-INF", Value).

	test(double_8_12, deterministic(Value == nan)) :-
		xsd::value(double, "NaN", Value).

	test(double_8_13, deterministic(Value == positive_infinity)) :-
		xsd::value(double, "1e999", Value).

	test(double_8_14, deterministic(Value == negative_infinity)) :-
		xsd::value(double, "-1e999", Value).

	test(double_8_15, deterministic(Value =~= 0.0)) :-
		xsd::value(double, "1e-999", Value).

	test(double_8_15b, deterministic(Lexical == "-0.0E0")) :-
		xsd::value(double, "-1e-999", Value),
		xsd::lexical(double, Value, Lexical).

	test(double_8_16, false) :-
		xsd::valid(double, "inf").

	test(double_8_17, false) :-
		xsd::valid(double, "nan").

	test(double_8_18, false) :-
		xsd::valid(double, "+NaN").

	test(double_8_19, false) :-
		xsd::valid(double, "1e").

	test(double_8_20, false) :-
		xsd::valid(double, "e5").

	test(double_8_21, false) :-
		xsd::valid(double, "1.5f").

	test(double_8_22, false) :-
		xsd::valid(double, ".").

	test(double_8_23, false) :-
		xsd::valid(double, "").

	test(double_8_24, false) :-
		xsd::valid(double, "1 e5").

	test(double_8_25, deterministic(Canonical == "1.5E0")) :-
		xsd::canonical(double, "1.5", Canonical).

	test(double_8_26, deterministic(Canonical == "1.0E3")) :-
		xsd::canonical(double, "1000", Canonical).

	test(double_8_27, deterministic(Canonical == "-2.5E-1")) :-
		xsd::canonical(double, "-0.25", Canonical).

	test(double_8_28, deterministic(Canonical == "0.0E0")) :-
		xsd::canonical(double, "0", Canonical).

	test(double_8_29, deterministic(Canonical == "-0.0E0")) :-
		xsd::canonical(double, "-0.0", Canonical).

	test(double_8_30, deterministic(Canonical == "INF")) :-
		xsd::canonical(double, "+INF", Canonical).

	test(double_8_31, deterministic(Canonical == "-INF")) :-
		xsd::canonical(double, "-INF", Canonical).

	test(double_8_32, deterministic(Canonical == "NaN")) :-
		xsd::canonical(double, "NaN", Canonical).

	test(double_8_33, deterministic(Canonical == "1.0E22")) :-
		xsd::canonical(double, "10000000000000000000000", Canonical).

	test(double_8_34, deterministic(Canonical == "1.2345E-7")) :-
		xsd::canonical(double, "0.00000012345", Canonical).

	test(double_8_35, deterministic(Canonical == "1.2E2")) :-
		xsd::canonical(double, "120", Canonical).

	test(double_8_35b, deterministic(Canonical == "3.0000000000000004E-1")) :-
		xsd::canonical(double, "0.30000000000000004", Canonical).

	test(double_8_35c, deterministic(Canonical == "9.999999999999999E-1")) :-
		xsd::canonical(double, "0.9999999999999999", Canonical).

	test(double_8_35d, deterministic(Canonical == "1.0E23")) :-
		xsd::canonical(double, "1e23", Canonical).

	test(double_8_36, deterministic(Lexical == "2.5E0")) :-
		xsd::lexical(double, 2.5, Lexical).

	test(double_8_37, deterministic(Lexical == "INF")) :-
		xsd::lexical(double, positive_infinity, Lexical).

	test(double_8_38, false) :-
		xsd::lexical(double, 1, _).

	test(double_8_39, false) :-
		xsd::lexical(double, foo, _).

	test(float_8_40, deterministic(Value =~= 1.5)) :-
		xsd::value(float, "1.5", Value).

	test(float_8_41, deterministic(Value == positive_infinity)) :-
		xsd::value(float, "3.5e38", Value).

	test(float_8_42, deterministic(Value == negative_infinity)) :-
		xsd::value(float, "-3.5e38", Value).

	test(float_8_43, deterministic) :-
		xsd::valid(float, "3.4e38"),
		xsd::value(float, "3.4e38", Value),
		Value \== positive_infinity.

	test(float_8_44, deterministic(Value =~= 0.0)) :-
		xsd::value(float, "1e-46", Value).

	test(float_8_45, deterministic(Canonical == "1.0E-1")) :-
		xsd::canonical(float, "0.1", Canonical).

	test(float_8_46, deterministic(Value == nan)) :-
		xsd::value(float, "NaN", Value).

	test(float_8_47, deterministic(Value =~= 1.0e40)) :-
		xsd::value(double, "1e40", Value).

	test(float_8_48, deterministic(Lexical == "-0.0E0")) :-
		xsd::value(float, "-1e-46", Value),
		xsd::lexical(float, Value, Lexical).

	% durations

	test(duration_9_01, deterministic(Value == duration(14, decimal(2970235, 1)))) :-
		xsd::value(duration, "P1Y2M3DT10H30M23.5S", Value).

	test(duration_9_02, deterministic(Value == duration(0, -86400))) :-
		xsd::value(duration, "-P1D", Value).

	test(duration_9_03, deterministic(Value == duration(0, 0))) :-
		xsd::value(duration, "PT0S", Value).

	test(duration_9_04, deterministic(Value == duration(1, 0))) :-
		xsd::value(duration, "P1M", Value).

	test(duration_9_05, deterministic(Value == duration(0, 60))) :-
		xsd::value(duration, "PT1M", Value).

	test(duration_9_06, deterministic(Value == duration(0, decimal(15, 1)))) :-
		xsd::value(duration, "PT1.5S", Value).

	test(duration_9_07, deterministic(Value == duration(-24, 0))) :-
		xsd::value(duration, "-P2Y", Value).

	test(duration_9_08, deterministic(Value == duration(0, 90061))) :-
		xsd::value(duration, "P1DT1H1M1S", Value).

	test(duration_9_09, deterministic(Value == duration(0, decimal(5, 1)))) :-
		xsd::value(duration, "PT.5S", Value).

	test(duration_9_10, deterministic(Value == duration(0, 5))) :-
		xsd::value(duration, "PT5.S", Value).

	test(duration_9_11, deterministic(Value == duration(0, 0))) :-
		xsd::value(duration, "-P0D", Value).

	test(duration_9_12, false) :-
		xsd::valid(duration, "P").

	test(duration_9_13, false) :-
		xsd::valid(duration, "PT").

	test(duration_9_14, false) :-
		xsd::valid(duration, "P1Y2M3DT").

	test(duration_9_15, false) :-
		xsd::valid(duration, "1Y").

	test(duration_9_16, false) :-
		xsd::valid(duration, "P1D2M").

	test(duration_9_17, false) :-
		xsd::valid(duration, "P-1D").

	test(duration_9_18, false) :-
		xsd::valid(duration, "PT1H1D").

	test(duration_9_19, false) :-
		xsd::valid(duration, "P1.5D").

	test(duration_9_20, false) :-
		xsd::valid(duration, "P1S").

	test(duration_9_21, false) :-
		xsd::valid(duration, "+P1D").

	test(duration_9_22, deterministic(Canonical == "P1Y2M3DT10H30M23.5S")) :-
		xsd::canonical(duration, "P14M3DT37823.5S", Canonical).

	test(duration_9_23, deterministic(Canonical == "P1DT1H1M1S")) :-
		xsd::canonical(duration, "PT25H61S", Canonical).

	test(duration_9_24, deterministic(Canonical == "PT0S")) :-
		xsd::canonical(duration, "P0Y0M0DT0H0M0S", Canonical).

	test(duration_9_25, deterministic(Canonical == "-P1Y")) :-
		xsd::canonical(duration, "-P12M", Canonical).

	test(duration_9_26, deterministic(Canonical == "P1Y")) :-
		xsd::canonical(duration, "P12M", Canonical).

	test(duration_9_27, deterministic(Canonical == "PT0.5S")) :-
		xsd::canonical(duration, "PT.50S", Canonical).

	test(duration_9_28, deterministic(Canonical == "PT0.05S")) :-
		xsd::canonical(duration, "PT0.05S", Canonical).

	test(duration_9_29, deterministic(Canonical == "PT1M")) :-
		xsd::canonical(duration, "PT60S", Canonical).

	test(duration_9_30, deterministic(Lexical == "P1Y")) :-
		xsd::lexical(duration, duration(12, 0), Lexical).

	test(duration_9_31, false) :-
		xsd::lexical(duration, duration(1, -1), _).

	test(duration_9_32, false) :-
		xsd::lexical(duration, duration(0, decimal(10, 1)), _).

	test(duration_9_33, false) :-
		xsd::lexical(duration, 1, _).

	test(year_month_duration_9_34, deterministic(Value == duration(14, 0))) :-
		xsd::value(yearMonthDuration, "P14M", Value).

	test(year_month_duration_9_35, deterministic(Canonical == "P1Y2M")) :-
		xsd::canonical(yearMonthDuration, "P14M", Canonical).

	test(year_month_duration_9_36, deterministic(Canonical == "P0M")) :-
		xsd::canonical(yearMonthDuration, "P0Y", Canonical).

	test(year_month_duration_9_37, deterministic(Canonical == "-P1M")) :-
		xsd::canonical(yearMonthDuration, "-P1M", Canonical).

	test(year_month_duration_9_38, false) :-
		xsd::valid(yearMonthDuration, "P1D").

	test(year_month_duration_9_39, false) :-
		xsd::valid(yearMonthDuration, "P1YT1H").

	test(year_month_duration_9_40, false) :-
		xsd::valid(yearMonthDuration, "PT1H").

	test(year_month_duration_9_41, false) :-
		xsd::lexical(yearMonthDuration, duration(1, 1), _).

	test(day_time_duration_9_42, deterministic(Value == duration(0, 216000))) :-
		xsd::value(dayTimeDuration, "P1DT36H", Value).

	test(day_time_duration_9_43, deterministic(Canonical == "P2DT12H")) :-
		xsd::canonical(dayTimeDuration, "P1DT36H", Canonical).

	test(day_time_duration_9_44, deterministic(Canonical == "PT0S")) :-
		xsd::canonical(dayTimeDuration, "PT0S", Canonical).

	test(day_time_duration_9_45, deterministic(Value == duration(0, decimal(15, 1)))) :-
		xsd::value(dayTimeDuration, "PT1.5S", Value).

	test(day_time_duration_9_46, false) :-
		xsd::valid(dayTimeDuration, "P1Y").

	test(day_time_duration_9_47, false) :-
		xsd::valid(dayTimeDuration, "P1M").

	test(day_time_duration_9_48, false) :-
		xsd::valid(dayTimeDuration, "P0Y").

	test(day_time_duration_9_49, false) :-
		xsd::lexical(dayTimeDuration, duration(1, 0), _).

	test(day_time_duration_9_50, deterministic(Value == duration(0, 1800))) :-
		xsd::value(dayTimeDuration, "PT30M", Value).

	% date and time

	test(date_time_10_01, deterministic(Value == dateTime(2020, 1, 1, 10, 20, decimal(305, 1), 330))) :-
		xsd::value(dateTime, "2020-01-01T10:20:30.500+05:30", Value).

	test(date_time_10_02, deterministic(Value == dateTime(2020, 3, 1, 0, 0, 0, none))) :-
		xsd::value(dateTime, "2020-02-29T24:00:00", Value).

	test(date_time_10_03, deterministic(Value == dateTime(2021, 1, 1, 0, 0, 0, 0))) :-
		xsd::value(dateTime, "2020-12-31T24:00:00Z", Value).

	test(date_time_10_04, deterministic(Value == dateTime(-1, 1, 1, 0, 0, 0, none))) :-
		xsd::value(dateTime, "-0001-01-01T00:00:00", Value).

	test(date_time_10_05, deterministic(Value == dateTime(0, 12, 31, 23, 59, 59, -840))) :-
		xsd::value(dateTime, "0000-12-31T23:59:59-14:00", Value).

	test(date_time_10_06, deterministic(Value == dateTime(12345, 6, 7, 8, 9, 10, none))) :-
		xsd::value(dateTime, "12345-06-07T08:09:10", Value).

	test(date_time_10_07, deterministic(Value == dateTime(2020, 1, 1, 0, 0, 0, 0))) :-
		xsd::value(dateTime, "2020-01-01T00:00:00-00:00", Value).

	test(date_time_10_08, deterministic(Value == dateTime(2020, 1, 2, 0, 0, 0, 0))) :-
		xsd::value(dateTime, "2020-01-01T24:00:00.000Z", Value).

	test(date_time_10_09, deterministic(Value == dateTime(2000, 2, 29, 12, 0, 0, none))) :-
		xsd::value(dateTime, "2000-02-29T12:00:00", Value).

	test(date_time_10_10, false) :-
		xsd::valid(dateTime, "1900-02-29T12:00:00").

	test(date_time_10_11, false) :-
		xsd::valid(dateTime, "2021-02-29T00:00:00").

	test(date_time_10_12, false) :-
		xsd::valid(dateTime, "2020-04-31T00:00:00").

	test(date_time_10_13, false) :-
		xsd::valid(dateTime, "2020-13-01T00:00:00").

	test(date_time_10_14, false) :-
		xsd::valid(dateTime, "2020-00-01T00:00:00").

	test(date_time_10_15, false) :-
		xsd::valid(dateTime, "2020-01-00T00:00:00").

	test(date_time_10_16, false) :-
		xsd::valid(dateTime, "2020-01-01T25:00:00").

	test(date_time_10_17, false) :-
		xsd::valid(dateTime, "2020-01-01T24:00:01").

	test(date_time_10_18, false) :-
		xsd::valid(dateTime, "2020-01-01T24:01:00").

	test(date_time_10_19, false) :-
		xsd::valid(dateTime, "2020-01-01T00:60:00").

	test(date_time_10_20, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:60").

	test(date_time_10_21, false) :-
		xsd::valid(dateTime, "2020-01-01").

	test(date_time_10_22, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00").

	test(date_time_10_23, false) :-
		xsd::valid(dateTime, "2020-01-01T0:00:00").

	test(date_time_10_24, false) :-
		xsd::valid(dateTime, "2020-01-01 00:00:00").

	test(date_time_10_25, false) :-
		xsd::valid(dateTime, "20-01-01T00:00:00").

	test(date_time_10_26, false) :-
		xsd::valid(dateTime, "02020-01-01T00:00:00").

	test(date_time_10_27, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00.").

	test(date_time_10_28, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+14:01").

	test(date_time_10_29, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+15:00").

	test(date_time_10_30, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+0100").

	test(date_time_10_31, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+01:60").

	test(date_time_10_32, false) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00z").

	test(date_time_10_33, false) :-
		xsd::valid(dateTime, " 2020-01-01T00:00:00").

	test(date_time_10_34, deterministic) :-
		xsd::valid(dateTime, "2020-01-01T00:00:00+14:00").

	test(date_time_10_35, deterministic(Canonical == "2020-03-01T00:00:00")) :-
		xsd::canonical(dateTime, "2020-02-29T24:00:00", Canonical).

	test(date_time_10_36, deterministic(Canonical == "2020-01-01T10:20:30.5+05:30")) :-
		xsd::canonical(dateTime, "2020-01-01T10:20:30.500+05:30", Canonical).

	test(date_time_10_37, deterministic(Canonical == "2020-01-01T00:00:00Z")) :-
		xsd::canonical(dateTime, "2020-01-01T00:00:00+00:00", Canonical).

	test(date_time_10_38, deterministic(Canonical == "0001-01-01T00:00:00.001")) :-
		xsd::canonical(dateTime, "0001-01-01T00:00:00.0010", Canonical).

	test(date_time_10_39, deterministic(Canonical == "-0001-01-01T00:00:00")) :-
		xsd::canonical(dateTime, "-0001-01-01T00:00:00", Canonical).

	test(date_time_10_40, deterministic(Canonical == "2020-01-01T00:00:00-05:00")) :-
		xsd::canonical(dateTime, "2020-01-01T00:00:00-05:00", Canonical).

	test(date_time_10_41, deterministic(Lexical == "2020-01-01T00:00:00Z")) :-
		xsd::lexical(dateTime, dateTime(2020, 1, 1, 0, 0, 0, 0), Lexical).

	test(date_time_10_42, false) :-
		xsd::lexical(dateTime, dateTime(2020, 13, 1, 0, 0, 0, none), _).

	test(date_time_10_43, false) :-
		xsd::lexical(dateTime, dateTime(2020, 1, 1, 24, 0, 0, none), _).

	test(date_time_10_44, false) :-
		xsd::lexical(dateTime, dateTime(2020, 1, 1, 0, 0, 0, 900), _).

	test(date_time_stamp_10_45, deterministic(Value == dateTime(2020, 1, 1, 0, 0, 0, 0))) :-
		xsd::value(dateTimeStamp, "2020-01-01T00:00:00Z", Value).

	test(date_time_stamp_10_46, deterministic) :-
		xsd::valid(dateTimeStamp, "2020-01-01T00:00:00+01:00").

	test(date_time_stamp_10_47, false) :-
		xsd::valid(dateTimeStamp, "2020-01-01T00:00:00").

	test(date_time_stamp_10_48, false) :-
		xsd::lexical(dateTimeStamp, dateTime(2020, 1, 1, 0, 0, 0, none), _).

	test(time_10_49, deterministic(Value == time(13, 20, 0, -300))) :-
		xsd::value(time, "13:20:00-05:00", Value).

	test(time_10_50, deterministic(Value == time(0, 0, 0, none))) :-
		xsd::value(time, "24:00:00", Value).

	test(time_10_51, deterministic(Value == time(1, 2, decimal(33, 1), 0))) :-
		xsd::value(time, "01:02:03.30Z", Value).

	test(time_10_52, false) :-
		xsd::valid(time, "24:00:01").

	test(time_10_53, false) :-
		xsd::valid(time, "13:20").

	test(time_10_54, false) :-
		xsd::valid(time, "1:20:00").

	test(time_10_55, false) :-
		xsd::valid(time, "13:20:00.").

	test(time_10_56, deterministic(Canonical == "00:00:00")) :-
		xsd::canonical(time, "24:00:00.000", Canonical).

	test(time_10_57, deterministic(Canonical == "01:02:03.3Z")) :-
		xsd::canonical(time, "01:02:03.30Z", Canonical).

	test(time_10_58, deterministic(Lexical == "10:00:00+01:00")) :-
		xsd::lexical(time, time(10, 0, 0, 60), Lexical).

	test(date_10_59, deterministic(Value == date(2000, 2, 29, 0))) :-
		xsd::value(date, "2000-02-29Z", Value).

	test(date_10_60, deterministic(Value == date(12, 1, 1, none))) :-
		xsd::value(date, "0012-01-01", Value).

	test(date_10_61, deterministic(Value == date(12345, 1, 1, none))) :-
		xsd::value(date, "12345-01-01", Value).

	test(date_10_62, deterministic(Value == date(-10, 5, 6, 840))) :-
		xsd::value(date, "-0010-05-06+14:00", Value).

	test(date_10_63, false) :-
		xsd::valid(date, "2020-02-30").

	test(date_10_64, false) :-
		xsd::valid(date, "1900-02-29").

	test(date_10_65, false) :-
		xsd::valid(date, "2020-1-01").

	test(date_10_66, false) :-
		xsd::valid(date, "2020-01-01T00:00:00").

	test(date_10_67, false) :-
		xsd::valid(date, "12-01-01").

	test(date_10_68, deterministic(Canonical == "2020-01-01")) :-
		xsd::canonical(date, "2020-01-01", Canonical).

	test(date_10_69, deterministic(Canonical == "2000-02-29Z")) :-
		xsd::canonical(date, "2000-02-29+00:00", Canonical).

	test(date_10_70, false) :-
		xsd::lexical(date, date(2021, 2, 29, none), _).

	test(g_year_10_71, deterministic(Value == g_year(2020, none))) :-
		xsd::value(gYear, "2020", Value).

	test(g_year_10_72, deterministic(Value == g_year(-44, 60))) :-
		xsd::value(gYear, "-0044+01:00", Value).

	test(g_year_10_73, deterministic(Value == g_year(10000, 0))) :-
		xsd::value(gYear, "10000Z", Value).

	test(g_year_10_74, false) :-
		xsd::valid(gYear, "20").

	test(g_year_10_75, false) :-
		xsd::valid(gYear, "020000").

	test(g_year_10_76, deterministic(Canonical == "2020-05:00")) :-
		xsd::canonical(gYear, "2020-05:00", Canonical).

	test(g_year_month_10_77, deterministic(Value == g_year_month(2020, 5, 840))) :-
		xsd::value(gYearMonth, "2020-05+14:00", Value).

	test(g_year_month_10_78, deterministic(Value == g_year_month(2020, 5, none))) :-
		xsd::value(gYearMonth, "2020-05", Value).

	test(g_year_month_10_79, false) :-
		xsd::valid(gYearMonth, "2020-13").

	test(g_year_month_10_80, false) :-
		xsd::valid(gYearMonth, "2020-05+14:01").

	test(g_year_month_10_81, false) :-
		xsd::valid(gYearMonth, "2020-5").

	test(g_year_month_10_82, deterministic(Canonical == "2020-05Z")) :-
		xsd::canonical(gYearMonth, "2020-05+00:00", Canonical).

	test(g_month_10_83, deterministic(Value == g_month(5, none))) :-
		xsd::value(gMonth, "--05", Value).

	test(g_month_10_84, deterministic(Value == g_month(12, -300))) :-
		xsd::value(gMonth, "--12-05:00", Value).

	test(g_month_10_85, false) :-
		xsd::valid(gMonth, "--13").

	test(g_month_10_86, false) :-
		xsd::valid(gMonth, "--00").

	test(g_month_10_87, false) :-
		xsd::valid(gMonth, "-05").

	test(g_month_10_88, false) :-
		xsd::valid(gMonth, "--5").

	test(g_month_day_10_89, deterministic(Value == g_month_day(2, 29, none))) :-
		xsd::value(gMonthDay, "--02-29", Value).

	test(g_month_day_10_90, deterministic(Value == g_month_day(12, 31, 0))) :-
		xsd::value(gMonthDay, "--12-31Z", Value).

	test(g_month_day_10_91, false) :-
		xsd::valid(gMonthDay, "--02-30").

	test(g_month_day_10_92, false) :-
		xsd::valid(gMonthDay, "--04-31").

	test(g_month_day_10_93, false) :-
		xsd::valid(gMonthDay, "--13-01").

	test(g_month_day_10_94, false) :-
		xsd::valid(gMonthDay, "--01-00").

	test(g_month_day_10_95, false) :-
		xsd::valid(gMonthDay, "01-01").

	test(g_day_10_96, deterministic(Value == g_day(31, none))) :-
		xsd::value(gDay, "---31", Value).

	test(g_day_10_97, deterministic(Value == g_day(1, 330))) :-
		xsd::value(gDay, "---01+05:30", Value).

	test(g_day_10_98, false) :-
		xsd::valid(gDay, "---32").

	test(g_day_10_99, false) :-
		xsd::valid(gDay, "---00").

	test(g_day_10_100, false) :-
		xsd::valid(gDay, "--31").

	test(g_day_10_101, false) :-
		xsd::valid(gDay, "---1").

	test(g_day_10_102, deterministic(Lexical == "---15Z")) :-
		xsd::lexical(gDay, g_day(15, 0), Lexical).

	test(g_month_10_103, deterministic(Lexical == "--02")) :-
		xsd::lexical(gMonth, g_month(2, none), Lexical).

	test(g_month_day_10_104, deterministic(Lexical == "--02-29")) :-
		xsd::lexical(gMonthDay, g_month_day(2, 29, none), Lexical).

	test(g_year_month_10_105, deterministic(Lexical == "0099-01")) :-
		xsd::lexical(gYearMonth, g_year_month(99, 1, none), Lexical).

	test(g_year_10_106, deterministic(Lexical == "-0001")) :-
		xsd::lexical(gYear, g_year(-1, none), Lexical).

	% binary data

	test(hex_binary_11_01, deterministic(Value == [15, 184])) :-
		xsd::value(hexBinary, "0fB8", Value).

	test(hex_binary_11_02, deterministic(Value == [])) :-
		xsd::value(hexBinary, "", Value).

	test(hex_binary_11_03, deterministic(Value == [0, 255])) :-
		xsd::value(hexBinary, "00ff", Value).

	test(hex_binary_11_04, false) :-
		xsd::valid(hexBinary, "0fB").

	test(hex_binary_11_05, false) :-
		xsd::valid(hexBinary, "0g").

	test(hex_binary_11_06, false) :-
		xsd::valid(hexBinary, "0f B8").

	test(hex_binary_11_07, false) :-
		xsd::valid(hexBinary, "0x0f").

	test(hex_binary_11_08, deterministic(Canonical == "0FB8")) :-
		xsd::canonical(hexBinary, "0fb8", Canonical).

	test(hex_binary_11_09, deterministic(Lexical == "00FF")) :-
		xsd::lexical(hexBinary, [0, 255], Lexical).

	test(hex_binary_11_10, false) :-
		xsd::lexical(hexBinary, [256], _).

	test(hex_binary_11_11, false) :-
		xsd::lexical(hexBinary, [-1], _).

	test(hex_binary_11_12, false) :-
		xsd::lexical(hexBinary, [a], _).

	test(base64_binary_11_13, deterministic(Value == [77, 97, 110])) :-
		xsd::value(base64Binary, "TWFu", Value).

	test(base64_binary_11_14, deterministic(Value == [77, 97])) :-
		xsd::value(base64Binary, "TWE=", Value).

	test(base64_binary_11_15, deterministic(Value == [77])) :-
		xsd::value(base64Binary, "TQ==", Value).

	test(base64_binary_11_16, deterministic(Value == [])) :-
		xsd::value(base64Binary, "", Value).

	test(base64_binary_11_17, deterministic(Value == [251, 255, 190])) :-
		xsd::value(base64Binary, "+/++", Value).

	test(base64_binary_11_18, deterministic(Value == [77, 97, 110, 77])) :-
		xsd::value(base64Binary, "TWFuTQ==", Value).

	test(base64_binary_11_19, false) :-
		xsd::valid(base64Binary, "TQ=").

	test(base64_binary_11_20, false) :-
		xsd::valid(base64Binary, "TQ").

	test(base64_binary_11_21, false) :-
		xsd::valid(base64Binary, "TR==").

	test(base64_binary_11_22, false) :-
		xsd::valid(base64Binary, "TWF=").

	test(base64_binary_11_23, false) :-
		xsd::valid(base64Binary, "TW=u").

	test(base64_binary_11_24, false) :-
		xsd::valid(base64Binary, "=TWF").

	test(base64_binary_11_25, false) :-
		xsd::valid(base64Binary, "TWFu=").

	test(base64_binary_11_26, false) :-
		xsd::valid(base64Binary, "TQ==TQ==").

	test(base64_binary_11_27, false) :-
		xsd::valid(base64Binary, "TW-u").

	test(base64_binary_11_28, deterministic(Lexical == "TWFu")) :-
		xsd::lexical(base64Binary, [77, 97, 110], Lexical).

	test(base64_binary_11_29, deterministic(Lexical == "TWE=")) :-
		xsd::lexical(base64Binary, [77, 97], Lexical).

	test(base64_binary_11_30, deterministic(Lexical == "TQ==")) :-
		xsd::lexical(base64Binary, [77], Lexical).

	test(base64_binary_11_31, false) :-
		xsd::lexical(base64Binary, [300], _).

	test(base64_binary_11_32, deterministic(Canonical == "TWFu")) :-
		xsd::canonical(base64Binary, "TWFu", Canonical).

	% round trips

	test(round_trip_12_01, deterministic) :-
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

	test(round_trip_12_02, deterministic) :-
		forall(
			member(Lexical, ["1", "-1", "1.5", "0.001", "123456789.123456789", "-0.5"]),
			(	xsd::value(decimal, Lexical, Value),
				xsd::lexical(decimal, Value, Canonical),
				xsd::value(decimal, Canonical, Value)
			)
		).

	test(round_trip_12_03, deterministic) :-
		forall(
			member(Lexical, ["1.5", "0.1", "1e10", "123456.789", "-3.0e-5", "1e300", "2.2250738585072014e-308"]),
			(	xsd::value(double, Lexical, Value),
				xsd::lexical(double, Value, Canonical),
				xsd::value(double, Canonical, Value)
			)
		).
