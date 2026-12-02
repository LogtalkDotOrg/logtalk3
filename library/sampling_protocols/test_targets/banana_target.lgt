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


:- object(banana_target,
	implements((target_protocol, differentiable_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Bivariate banana-shaped target. The first coordinate is normally distributed with mean 0.0 and variance 4.0 and, given it, the second coordinate is normally distributed with unit variance and mean ``0.2*(x^2 - 4)``. The marginal means are both 0.0 and the second coordinate variance is 2.28. Includes the analytic gradient.'
	]).

	log_density([X, Y], LogDensity) :-
		Residual is Y - 0.2 * (X*X - 4.0),
		LogDensity is -X*X / 8.0 - 0.5 * Residual * Residual.

	log_density_gradient([X, Y], [GradientX, GradientY]) :-
		Residual is Y - 0.2 * (X*X - 4.0),
		GradientX is -X / 4.0 + 0.4 * X * Residual,
		GradientY is -Residual.

:- end_object.
