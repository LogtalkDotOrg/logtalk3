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


:- protocol(proposal_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Protocol for custom proposal distributions of Metropolis-Hastings samplers.',
		see_also is [target_protocol, sampler_protocol]
	]).

	:- public(propose/3).
	:- mode(propose(+list(number), +object_identifier, -list(number)), one).
	:- info(propose/3, [
		comment is 'Draws a proposed state given the current state. The random number generator object (which implements the ``sampling_protocol`` protocol) must be used for all random draws.',
		argnames is ['State', 'Random', 'Proposed']
	]).

	:- public(log_proposal_ratio/3).
	:- mode(log_proposal_ratio(+list(number), +list(number), -number), zero_or_one).
	:- info(log_proposal_ratio/3, [
		comment is 'Computes the logarithm of the proposal ratio ``q(State | Proposed) / q(Proposed | State)`` used in the Metropolis-Hastings acceptance probability. Fails for symmetric proposals, which are then assumed to have a ratio of one.',
		argnames is ['State', 'Proposed', 'LogRatio']
	]).

:- end_protocol.
