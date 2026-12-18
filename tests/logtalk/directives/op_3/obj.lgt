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


:- object(obj).

	:- op(700, xfx, <=>).

	:- public(wt/1).
	wt(X) :-
    	write_term(X, []).

	:- public(wt/2).
	wt(X, Options) :-
		write_term(X, Options).

	:- public(wt_options/3).
	wt_options(Stream, X, [First, Second, Third]) :-
		write_term(Stream, X, [First, Second, Third]).

	:- public(wt_tail/3).
	wt_tail(Stream, X, Tail) :-
		write_term(Stream, X, [quoted(false)| Tail]).

	:- public(wq/1).
	wq(X) :-
    	writeq(X).

	:- public(w/1).
	w(X) :-
    	write(X).

	:- public(rt/1).
	rt(X) :-
    	read_term(X, []).

	:- public(r/1).
	r(X) :-
    	read(X).

:- end_object.


:- object(op_3_io).

	:- op(700, xfx, [op_3_shadowed, op_3_local]).

	:- public(read_input/1).
	read_input(Term) :-
		read(Term).

	:- public(write_output/2).
	write_output(Stream, Term) :-
		write_term(Stream, Term, []).

:- end_object.
