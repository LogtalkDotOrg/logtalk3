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


% unnormalized exponential distribution with unit rate on the positive reals (mean 1.0)

:- object(exponential_target,
	implements(target_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Univariate exponential target with unit rate (mean 1.0 and variance 1.0).'
	]).

	log_density([X], LogDensity) :-
		X > 0.0,
		LogDensity is -X.

:- end_object.


% asymmetric multiplicative (log-normal) random walk: q(y | x) is a
% log-normal density with location log(x) and scale 0.5, so that
% q(x | y) / q(y | x) = y / x

:- object(log_walk_proposal,
	implements(proposal_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Asymmetric multiplicative random walk proposal for positive targets.'
	]).

	propose([X], Random, [Proposed]) :-
		Random::standard_normal(Noise),
		Proposed is X * exp(0.5 * Noise).

	log_proposal_ratio([X], [Proposed], LogRatio) :-
		LogRatio is log(Proposed) - log(X).

:- end_object.
