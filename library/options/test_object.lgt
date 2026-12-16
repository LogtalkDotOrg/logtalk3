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


:- object(options_test_object,
	imports(options)).

	:- public(merge/2).
	merge(UserOptions, Options) :-
		^^merge_options(UserOptions, Options).

	default_option(a(1)).
	default_option(b(2.4)).
	default_option(c(foo)).

	valid_option(a(N)) :-
		integer(N).
	valid_option(b(X)) :-
		float(X).
	valid_option(c(A)) :-
		atom(A).

:- end_object.


:- object(options_linter_warnings,
	imports(options)).

	foo(Option) :-
		^^option(a(1), Option, a(2,3)).

:- end_object.
