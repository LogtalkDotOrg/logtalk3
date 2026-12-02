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


:- object(truncated_exponential_target,
	implements((target_protocol, differentiable_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Univariate exponential target truncated to the interval [0, 3] (mean approximately 0.8428). Exercises the support handling of samplers: the log-density fails for negative values and returns the atom ``negative_infinity`` for values above the upper bound.'
	]).

	log_density([X], LogDensity) :-
		X >= 0.0,
		(	X > 3.0 ->
			LogDensity = negative_infinity
		;	LogDensity is -X
		).

	log_density_gradient([X], [-1.0]) :-
		X >= 0.0,
		X =< 3.0.

:- end_object.
