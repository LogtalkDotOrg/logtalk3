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


:- object(standard_normal_target,
	implements((target_protocol, differentiable_target_protocol, conditional_target_protocol))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Standard normal target of any dimension (zero mean, identity covariance) with analytic gradient and exact conditionals. Useful as a smoke test target: all coordinate means are 0.0 and all variances are 1.0.'
	]).

	:- uses(list, [
		length/2
	]).

	:- uses(numberlist, [
		scalar_product/3
	]).

	log_density(State, LogDensity) :-
		scalar_product(State, State, SumOfSquares),
		LogDensity is -0.5 * SumOfSquares.

	log_density_gradient(State, Gradient) :-
		linear_algebra::scale_vector(State, -1.0, Gradient).

	sample_conditional(Block, _State, Random, Values) :-
		length(Block, Count),
		univariate_distributions(Random)::standard_normal_samples(Count, Values).

:- end_object.
