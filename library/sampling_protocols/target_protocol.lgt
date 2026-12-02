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


:- protocol(target_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Protocol for target distributions of Markov chain Monte Carlo samplers. A state is a non-empty list of numbers.',
		see_also is [differentiable_target_protocol, conditional_target_protocol, proposal_protocol, sampler_protocol]
	]).

	:- public(log_density/2).
	:- mode(log_density(+list(number), -number), zero_or_one).
	:- mode(log_density(+list(number), -atom), zero_or_one).
	:- info(log_density/2, [
		comment is 'Computes the logarithm of the (possibly unnormalized) target density at a state. Fails or returns the atom ``negative_infinity`` for states outside the support of the target; samplers reject proposals in both cases.',
		argnames is ['State', 'LogDensity']
	]).

:- end_protocol.
