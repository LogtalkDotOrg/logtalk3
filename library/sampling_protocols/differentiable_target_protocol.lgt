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


:- protocol(differentiable_target_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Protocol for target distributions of Markov chain Monte Carlo samplers that provide the gradient of the log-density. Required by gradient-based kernels such as the Metropolis-adjusted Langevin algorithm and Hamiltonian Monte Carlo.',
		see_also is [target_protocol]
	]).

	:- public(log_density_gradient/2).
	:- mode(log_density_gradient(+list(number), -list(number)), zero_or_one).
	:- info(log_density_gradient/2, [
		comment is 'Computes the gradient of the log-density at a state as a list with the same length as the state. Fails for states outside the support of the target.',
		argnames is ['State', 'Gradient']
	]).

:- end_protocol.
