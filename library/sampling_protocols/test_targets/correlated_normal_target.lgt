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


:- object(correlated_normal_target,
	implements((target_protocol, differentiable_target_protocol, conditional_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Bivariate normal target with zero means, unit variances, and correlation 0.9, with analytic gradient and exact conditionals for the blocks ``[1]``, ``[2]``, and ``[1,2]``. The coordinate means are 0.0, the variances are 1.0, and the covariance is 0.9.'
	]).

	% rho = 0.9 and 1 - rho^2 = 0.19
	log_density([X, Y], LogDensity) :-
		LogDensity is -(X*X - 1.8*X*Y + Y*Y) / 0.38.

	log_density_gradient([X, Y], [GradientX, GradientY]) :-
		GradientX is -(X - 0.9*Y) / 0.19,
		GradientY is -(Y - 0.9*X) / 0.19.

	sample_conditional([1], [_, Y], Random, [X]) :-
		Random::standard_normal(Noise),
		X is 0.9 * Y + sqrt(0.19) * Noise.
	sample_conditional([2], [X, _], Random, [Y]) :-
		Random::standard_normal(Noise),
		Y is 0.9 * X + sqrt(0.19) * Noise.
	sample_conditional([1, 2], _, Random, [X, Y]) :-
		Random::standard_normal(Noise1),
		Random::standard_normal(Noise2),
		X is Noise1,
		Y is 0.9 * X + sqrt(0.19) * Noise2.

:- end_object.
