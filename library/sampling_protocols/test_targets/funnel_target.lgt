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


:- object(funnel_target,
	implements((target_protocol, differentiable_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Neal\'s funnel target: the first coordinate ``v`` is normally distributed with mean 0.0 and variance 9.0 and, given it, the second coordinate is normally distributed with mean 0.0 and variance ``exp(v)``. A hard target due to the strongly varying scale. Includes the analytic gradient.'
	]).

	log_density([V, X], LogDensity) :-
		LogDensity is -V*V / 18.0 - 0.5 * V - X*X / (2.0 * exp(V)).

	log_density_gradient([V, X], [GradientV, GradientX]) :-
		GradientV is -V / 9.0 - 0.5 + X*X / (2.0 * exp(V)),
		GradientX is -X / exp(V).

:- end_object.
