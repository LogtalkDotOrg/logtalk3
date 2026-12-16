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


:- object(multioptions_test_object,
	imports(multioptions)).

	:- public(merge/3).
	merge(Set, UserOptions, Options) :-
		^^merge_options(Set, UserOptions, Options).

	:- public(fix/3).
	fix(Set, Options, FixedOptions) :-
		^^fix_options(Set, Options, FixedOptions).

	:- public(first_limit/1).
	first_limit(Limit) :-
		^^option(foo, limit(Limit), [limit(10),limit(20)]).

	default_option(foo, limit(10)).
	default_option(foo, bounds(0, 100)).
	default_option(foo, path(input)).
	default_option(bar, limit(unlimited)).
	default_option(bar, path(output)).

	valid_option(foo, Option) :-
		valid_foo_option(Option).
	valid_option(bar, Option) :-
		valid_bar_option(Option).

	valid_foo_option(limit(Limit)) :-
		integer(Limit),
		Limit > 0.
	valid_foo_option(bounds(Lower, Upper)) :-
		integer(Lower),
		integer(Upper),
		Lower =< Upper.
	valid_foo_option(path(Path)) :-
		atom(Path).

	valid_bar_option(limit(Limit)) :-
		Limit == unlimited.
	valid_bar_option(path(Path)) :-
		atom(Path).

	fix_option(foo, path(Path), path(source, Path)).
	fix_option(bar, path(Path), path(destination, Path)).

:- end_object.


:- object(multioptions_no_defaults,
	imports(multioptions)).

	:- public(merge/3).
	merge(Set, UserOptions, Options) :-
		^^merge_options(Set, UserOptions, Options).

	valid_option(foo, limit(Limit)) :-
		integer(Limit),
		Limit > 0.

:- end_object.


:- object(multioptions_linter_warnings,
	imports(multioptions)).

	foo(Option) :-
		^^option(bar, a(1), Option, a(2,3)).

:- end_object.
