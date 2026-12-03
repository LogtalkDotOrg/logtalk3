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


:- object(scaled_normal_target,
	implements((target_protocol, differentiable_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Trivariate target with independent normal coordinates with zero means and widely different standard deviations (0.1, 1.0, and 10.0, i.e. variances 0.01, 1.0, and 100.0) with analytic gradient. Useful to test the adaptation of step sizes and of diagonal mass matrices.'
	]).

	:- public(standard_deviations/1).
	:- mode(standard_deviations(-list(positive_number)), one).
	:- info(standard_deviations/1, [
		comment is 'Standard deviations of the target coordinates.',
		argnames is ['StandardDeviations']
	]).

	standard_deviations([0.1, 1.0, 10.0]).

	log_density([X, Y, Z], LogDensity) :-
		LogDensity is -0.5 * ((X / 0.1) ** 2 + Y ** 2 + (Z / 10.0) ** 2).

	log_density_gradient([X, Y, Z], [GradientX, GradientY, GradientZ]) :-
		GradientX is -X / 0.01,
		GradientY is -Y,
		GradientZ is -Z / 100.0.

:- end_object.
