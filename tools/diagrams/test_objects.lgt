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


:- object(xref_test_target).

	:- public([start/0, token//1]).

	start.

	token(Token) --> [Token].

:- end_object.


:- object(xref_test_source).

	:- initialization(xref_test_target::start).

	:- public([parse//1, join/1]).

	parse(Token) --> xref_test_target::token(Token).

	join(Atom) :-
		user::atomic_list_concat([a, b], Atom).

:- end_object.


:- object(caller_test_tree).

	:- public(walk/1).

	walk(Tree) :-
		visit(Tree).

	visit(leaf).
	visit(branch(Children)) :-
		visit_all(Children).

	visit_all([]).
	visit_all([Tree| Trees]) :-
		walk(Tree),
		visit_all(Trees).

:- end_object.


:- object(caller_test_paths).

	:- public([left/1, right/1]).

	left(pair(Left, _)) :-
		caller_test_tree::walk(Left).

	right(pair(_, Right)) :-
		caller_test_tree::walk(Right).

:- end_object.


:- object(caller_test_pair).

	:- public(both/1).

	both(Pair) :-
		caller_test_paths::left(Pair),
		caller_test_paths::right(Pair).

:- end_object.


:- object(caller_test_client).

	:- public(walk_pairs/1).

	walk_pairs([]).
	walk_pairs([Pair| Pairs]) :-
		caller_test_pair::both(Pair),
		walk_pairs(Pairs).

:- end_object.


:- category(caller_test_grammar).

	:- public(read_pair//2).

	read_pair(First, Second) -->
		xref_test_source::parse(First),
		xref_test_source::parse(Second).

:- end_category.
