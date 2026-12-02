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


:- object(gaussian_mixture_target,
	implements(target_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Univariate bimodal target: an equal-weight mixture of two unit-variance normal distributions with means -3 and 3 (overall mean 0.0 and variance 10.0). The component log-densities are computed using the ``univariate_distributions`` library and combined using the ``numberlist`` object.'
	]).

	log_density([X], LogDensity) :-
		univariate_distributions(fast_random(xoshiro128pp))::normal_log_density(X, -3.0, 1.0, LogDensity1),
		univariate_distributions(fast_random(xoshiro128pp))::normal_log_density(X, 3.0, 1.0, LogDensity2),
		numberlist::log_add_exp(LogDensity1, LogDensity2, LogDensity).

:- end_object.
