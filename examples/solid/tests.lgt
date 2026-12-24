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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Unit tests for the "solid" example.'
	]).

	cover(time_card(_)).
	cover(hourly(_, _)).
	cover(double_time(_, _)).
	cover(fixed_fee(_)).
	cover(payroll).
	cover(time_clock(_)).

	test(solid_time_card, true(Hours == 42)) :-
		time_card([8, 8, 8, 8, 10])::hours(Hours).

	test(solid_straight_pay, true(Pay == 840)) :-
		hourly(20, time_card([8, 8, 8, 8, 10]))::gross_pay(Pay).

	test(solid_double_time, true(Pay == 880)) :-
		double_time(20, time_card([8, 8, 8, 8, 10]))::gross_pay(Pay).

	test(solid_actual_hours, true(Hours == 42)) :-
		double_time(20, time_card([8, 8, 8, 8, 10]))::hours(Hours).

	test(solid_no_shifts, true(Amounts == [0])) :-
		findall(Amount, double_time(20, time_card([]))::gross_pay(Amount), Amounts).

	test(solid_below_threshold, true(Pay == 180)) :-
		double_time(15, time_card([6, 6]))::gross_pay(Pay).

	test(solid_at_threshold, true(Regular-Overtime == 800-800)) :-
		Card = time_card([8, 8, 8, 8, 8]),
		payroll::total([hourly(20, Card)], Regular),
		payroll::total([double_time(20, Card)], Overtime).

	test(solid_first_extra_hour, true(Pay == 630)) :-
		double_time(15, time_card([8, 8, 8, 8, 9]))::gross_pay(Pay).

	test(solid_fixed_fee_requires_no_hours, false) :-
		fixed_fee(300)::current_predicate(hours/1).

	test(solid_opening_week, true(Total == 1180)) :-
		Crew = double_time(20, time_card([8, 8, 8, 8, 10])),
		payroll::total([Crew, fixed_fee(300)], Total).

	test(solid_empty_payroll, true(Total == 0)) :-
		payroll::total([], Total).

	test(solid_time_clock, true(Hours == 42)) :-
		time_clock([shift(9, 17), shift(9, 17), shift(9, 17), shift(9, 17), shift(12, 22)])::hours(Hours).

	test(solid_switch_time_source, true(Manual-Automatic == 880-880)) :-
		Card = time_card([8, 8, 8, 8, 10]),
		Clock = time_clock([shift(9, 17), shift(9, 17), shift(9, 17), shift(9, 17), shift(12, 22)]),
		double_time(20, Card)::gross_pay(Manual),
		double_time(20, Clock)::gross_pay(Automatic).

:- end_object.
