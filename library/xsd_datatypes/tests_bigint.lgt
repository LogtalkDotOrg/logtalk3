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


	% tests requiring unbounded integers

	test(xsd_datatypes_bigint_integer_01, deterministic(Value == -123456789012345678901234567890)) :-
		xsd::value(integer, "-123456789012345678901234567890", Value).

	test(xsd_datatypes_bigint_integer_02, deterministic) :-
		xsd::valid(long, "9223372036854775807").

	test(xsd_datatypes_bigint_integer_03, deterministic) :-
		xsd::valid(long, "-9223372036854775808").

	test(xsd_datatypes_bigint_integer_04, false) :-
		xsd::valid(long, "9223372036854775808").

	test(xsd_datatypes_bigint_integer_05, false) :-
		xsd::valid(long, "-9223372036854775809").

	test(xsd_datatypes_bigint_integer_06, deterministic) :-
		xsd::valid(unsignedLong, "18446744073709551615").

	test(xsd_datatypes_bigint_integer_07, false) :-
		xsd::valid(unsignedLong, "18446744073709551616").

	test(xsd_datatypes_bigint_decimal_08, deterministic(Value == decimal(1234567890123456789012345678905, 1))) :-
		xsd::value(decimal, "123456789012345678901234567890.5", Value).

	test(xsd_datatypes_bigint_decimal_09, deterministic(Canonical == "123456789012345678901234567890.5")) :-
		xsd::canonical(decimal, "0123456789012345678901234567890.50", Canonical).

	test(xsd_datatypes_bigint_integer_10, deterministic(Canonical == "-9223372036854775808")) :-
		xsd::canonical(long, "-9223372036854775808", Canonical).

	test(xsd_datatypes_bigint_integer_11, deterministic(Canonical == "18446744073709551615")) :-
		xsd::canonical(unsignedLong, "+18446744073709551615", Canonical).
