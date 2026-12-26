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


:- object(duplicated_clauses).

	a(1).
	a(2).
	a(3).
	a(1).
	a(4).

	b(X, Y) :- a(X), a(Y).
	b(a, _).
	b(X, Y) :- a(X), a(Y).

	c --> [1], d.
	c --> [2], e.
	c --> [1], d.

	d --> [b].
	e --> [c].

	f(z, X, X).
	f(a, X, X).
	f(z, _, _).
	f(z, Y, Y).
	f(a, Y, Y).
	f(z, Z, Z).

	g('$VAR'(0), _).
	g(_, '$VAR'(0)).

	pair.
	pair.

	nil.
	{(:- initialization(true))}.
	nil.

	{duplicated_clauses_bypassed(X)} :- a(X).
	{duplicated_clauses_bypassed(Y)} :- a(Y).

:- end_object.


:- object(duplicated_clauses_contributor).

	:- multifile(duplicated_clauses_primary(_)::p/1).
	duplicated_clauses_primary(X)::p(X).
	duplicated_clauses_primary(_)::p(_).
	duplicated_clauses_primary(Y)::p(Y).

	:- multifile(duplicated_clauses_primary(_)::token//1).
	duplicated_clauses_primary(_)::token(X) --> [X].
	duplicated_clauses_primary(_)::token(Y) --> [Y].

:- end_object.


:- category(duplicated_clauses_modules).

	:- multifile(':'(duplicated_clauses_m, p/1)).
	':'(duplicated_clauses_m, p(a)).
	':'(duplicated_clauses_m, p(a)).
	':'(duplicated_clauses_m, p(b)).

	:- multifile(':'(duplicated_clauses_n, p/1)).
	':'(duplicated_clauses_n, p(b)).

	:- multifile(':'(duplicated_clauses_m, q/1)).
	':'(duplicated_clauses_m, q(X)) :- atom(X).
	':'(duplicated_clauses_m, q(Y)) :- atom(Y).

	:- multifile(':'(duplicated_clauses_m, token//1)).
	':'(duplicated_clauses_m, token(X)) --> [X].
	':'(duplicated_clauses_m, token(Y)) --> [Y].

:- end_category.
