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
		date is 2026-12-16,
		comment is 'Unit tests for the "multioptions" library.'
	]).

	cover(multioptions).

	test(multioptions_default_option_01, true(Options == [limit(10),bounds(0,100),path(input)])) :-
		findall(Option, multioptions_test_object::default_option(foo, Option), Options).

	test(multioptions_default_options_01, deterministic(Options == [limit(10),bounds(0,100),path(input)])) :-
		multioptions_test_object::default_options(foo, Options).

	test(multioptions_default_options_02, deterministic(Options == [limit(unlimited),path(output)])) :-
		multioptions_test_object::default_options(bar, Options).

	test(multioptions_default_options_03, deterministic(Options == [])) :-
		multioptions_test_object::default_options(other, Options).

	test(multioptions_default_options_04, deterministic(Options == [])) :-
		multioptions_no_defaults::default_options(foo, Options).

	test(multioptions_default_options_05, false) :-
		multioptions_test_object::default_options(_, _).

	test(multioptions_option_3_01, deterministic(Limit == unlimited)) :-
		multioptions_test_object::default_options(bar, Options),
		multioptions_test_object::option(bar, limit(Limit), Options).

	test(multioptions_option_3_02, false) :-
		multioptions_test_object::option(bar, bounds(_, _), [limit(unlimited)]).

	test(multioptions_option_3_03, false) :-
		multioptions_test_object::option(foo, limit(20), [limit(10),limit(20)]).

	test(multioptions_option_3_04, deterministic(Limit == 10)) :-
		multioptions_test_object::first_limit(Limit).

	test(multioptions_option_3_05, deterministic(Limit == 7)) :-
		multioptions_test_object::option(foo, limit(Limit), [limit(1,9),limit(7)]).

	test(multioptions_option_3_06, false) :-
		multioptions_test_object::option(42, limit(_), [limit(10)]).

	test(multioptions_option_4_01, deterministic(Limit == 10)) :-
		multioptions_test_object::option(foo, limit(Limit), [limit(10),limit(20)], limit(30)).

	test(multioptions_option_4_02, deterministic(Limit == 30)) :-
		multioptions_test_object::option(foo, limit(Limit), [limit(1,9)], limit(30)).

	test(multioptions_option_4_03, false) :-
		multioptions_test_object::option(foo, limit(20), [limit(10),limit(20)], limit(20)).

	test(multioptions_option_4_04, false) :-
		multioptions_test_object::option(_, limit(_), [], limit(10)).

	test(multioptions_valid_option_01, true) :-
		multioptions_test_object::valid_option(foo, limit(42)).

	test(multioptions_valid_option_02, false) :-
		multioptions_test_object::valid_option(bar, limit(42)).

	test(multioptions_valid_options_01, true) :-
		multioptions_test_object::valid_options(bar, [limit(unlimited),path(file)]).

	test(multioptions_valid_options_02, false) :-
		multioptions_test_object::valid_options(foo, [limit(unlimited),path(file)]).

	test(multioptions_valid_options_03, true) :-
		multioptions_test_object::valid_options(foo, []).

	test(multioptions_valid_options_04, false) :-
		multioptions_test_object::valid_options(_, []).

	test(multioptions_valid_options_05, false) :-
		multioptions_test_object::valid_options(foo, _).

	test(multioptions_valid_options_06, false) :-
		multioptions_test_object::valid_options(foo, [limit(10),_]).

	test(multioptions_valid_options_07, false) :-
		multioptions_test_object::valid_options(foo, [limit(10)|_]).

	test(multioptions_valid_options_08, false) :-
		multioptions_test_object::valid_options(foo, [limit(10)|invalid]).

	test(multioptions_check_option_01, error(instantiation_error)) :-
		multioptions_test_object::check_option(_, limit(10)).

	test(multioptions_check_option_02, error(type_error(atom,set(foo)))) :-
		multioptions_test_object::check_option(set(foo), limit(10)).

	test(multioptions_check_option_03, error(instantiation_error)) :-
		multioptions_test_object::check_option(foo, _).

	test(multioptions_check_option_04, error(type_error(compound,1))) :-
		multioptions_test_object::check_option(foo, 1).

	test(multioptions_check_option_05, error(domain_error(option,limit(10)))) :-
		multioptions_test_object::check_option(bar, limit(10)).

	test(multioptions_check_option_06, true) :-
		multioptions_test_object::check_option(bar, limit(unlimited)).

	test(multioptions_check_options_01, error(instantiation_error)) :-
		multioptions_test_object::check_options(_, []).

	test(multioptions_check_options_02, error(type_error(atom,1))) :-
		multioptions_test_object::check_options(1, []).

	test(multioptions_check_options_03, error(instantiation_error)) :-
		multioptions_test_object::check_options(foo, _).

	test(multioptions_check_options_04, error(type_error(list,1))) :-
		multioptions_test_object::check_options(foo, 1).

	test(multioptions_check_options_05, error(instantiation_error)) :-
		multioptions_test_object::check_options(foo, [_]).

	test(multioptions_check_options_06, error(type_error(compound,1))) :-
		multioptions_test_object::check_options(foo, [1]).

	test(multioptions_check_options_07, error(domain_error(option,bounds(0,100)))) :-
		multioptions_test_object::check_options(bar, [limit(unlimited),bounds(0,100)]).

	test(multioptions_check_options_08, error(instantiation_error)) :-
		multioptions_test_object::check_options(foo, [limit(10)|_]).

	test(multioptions_check_options_09, error(type_error(list,[limit(10)|invalid]))) :-
		multioptions_test_object::check_options(foo, [limit(10)|invalid]).

	test(multioptions_check_options_10, true) :-
		multioptions_test_object::check_options(foo, [limit(10),bounds(0,100)]).

	test(multioptions_check_options_11, true) :-
		multioptions_test_object::check_options(other, []).

	test(multioptions_merge_options_01, deterministic(Options == [limit(20),limit(30),bounds(0,100),path(source,input)])) :-
		multioptions_test_object::merge(foo, [limit(20),limit(30)], Options).

	test(multioptions_merge_options_02, deterministic(Options == [path(destination,file),limit(unlimited)])) :-
		multioptions_test_object::merge(bar, [path(file)], Options).

	test(multioptions_merge_options_03, deterministic(Options == [bounds(10),limit(10),bounds(0,100),path(source,input)])) :-
		multioptions_test_object::merge(foo, [bounds(10)], Options).

	test(multioptions_merge_options_04, deterministic(Options == [limit(42)])) :-
		multioptions_no_defaults::check_options(foo, [limit(42)]),
		multioptions_no_defaults::merge(foo, [limit(42)], Options).

	test(multioptions_fix_options_01, deterministic(Fixed == [path(source,file),limit(10)])) :-
		multioptions_test_object::fix(foo, [path(file),limit(10)], Fixed).

	test(multioptions_fix_options_02, deterministic(Fixed == [path(destination,file),limit(unlimited)])) :-
		multioptions_test_object::fix(bar, [path(file),limit(unlimited)], Fixed).

:- end_object.
