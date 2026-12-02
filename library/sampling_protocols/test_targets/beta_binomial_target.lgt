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


:- object(beta_binomial_target,
	implements(conditional_target_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Conjugate beta-binomial model with a Beta(2, 3) prior for the success probability ``p`` (first coordinate) and the number of successes ``k`` in 10 trials (second coordinate). Only exact conditionals are available. The marginal mean of ``p`` is 0.4 and the marginal mean of ``k`` is 4.0.'
	]).

	blocks([[1], [2]]).

	sample_conditional([1], [_, K], Random, [P]) :-
		A is 2.0 + K,
		B is 13.0 - K,
		Random::beta(A, B, P).
	sample_conditional([2], [P, _], Random, [K]) :-
		Random::binomial(10, P, K).

:- end_object.
