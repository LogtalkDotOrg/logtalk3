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


:- object(discrete_pair_target,
	implements((target_protocol, conditional_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Discrete bivariate target over the integer pairs ``[X, Y]`` with ``X`` and ``Y`` in ``{0, 1, 2}`` and unnormalized probabilities ``[[4,2,1],[2,4,2],[1,2,4]]`` (rows by ``X``, columns by ``Y``; total weight 22). The marginal probabilities of each coordinate are ``[7/22, 8/22, 7/22]`` (mean 1.0). Exact conditionals are drawn using the ``categorical/2`` random predicate.'
	]).

	:- uses(list, [
		nth0/3
	]).

	log_density([X, Y], LogDensity) :-
		weight(X, Y, Weight),
		LogDensity is log(Weight).

	sample_conditional([1], [_, Y], Random, [X]) :-
		integer(Y),
		findall(Weight, (member_index(X0), weight(X0, Y, Weight)), Weights),
		Random::categorical(Weights, Index),
		X is Index - 1.
	sample_conditional([2], [X, _], Random, [Y]) :-
		integer(X),
		findall(Weight, (member_index(Y0), weight(X, Y0, Weight)), Weights),
		Random::categorical(Weights, Index),
		Y is Index - 1.
	sample_conditional([1, 2], _, Random, [X, Y]) :-
		findall(Weight, (member_index(X0), member_index(Y0), weight(X0, Y0, Weight)), Weights),
		Random::categorical(Weights, Index),
		X is (Index - 1) // 3,
		Y is (Index - 1) mod 3.

	member_index(0).
	member_index(1).
	member_index(2).

	weight(X, Y, Weight) :-
		integer(X),
		integer(Y),
		nth0(X, [[4,2,1],[2,4,2],[1,2,4]], Row),
		nth0(Y, Row, Weight).

:- end_object.


:- object(integer_walk_proposal,
	implements(proposal_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Symmetric proposal that moves each coordinate of a state by -1, 0, or +1 with equal probability. Intended for integer-valued targets such as the ``discrete_pair_target``.'
	]).

	propose([], _, []).
	propose([Value| Values], Random, [Proposed| Proposals]) :-
		Random::between(-1, 1, Step),
		Proposed is Value + Step,
		propose(Values, Random, Proposals).

	log_proposal_ratio(_, _, _) :-
		fail.

:- end_object.
