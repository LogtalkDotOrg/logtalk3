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


:- protocol(conditional_target_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Protocol for target distributions of Gibbs samplers providing blocks of state coordinates and exact sampling from the full conditional distribution of a block given the remaining coordinates. Targets that also implement the ``target_protocol`` protocol can additionally be used with Metropolis-within-Gibbs updates.',
		see_also is [target_protocol, sampler_protocol]
	]).

	:- public(blocks/1).
	:- mode(blocks(-list(list(positive_integer))), zero_or_one).
	:- info(blocks/1, [
		comment is 'Returns the default blocks of state coordinates (as lists of 1-based indexes) to be updated together. Fails when the target doesn\'t define blocks, in which case samplers update each coordinate individually.',
		argnames is ['Blocks']
	]).

	:- public(sample_conditional/4).
	:- mode(sample_conditional(+list(positive_integer), +list(number), +object_identifier, -list(number)), zero_or_one).
	:- info(sample_conditional/4, [
		comment is 'Draws new values for the coordinates in a block from their full conditional distribution given the remaining coordinates of the current state. The random number generator object (which implements the ``sampling_protocol`` protocol) must be used for all random draws. The new values are returned in the same order as the block indexes. Fails when the target cannot sample exactly from the conditional distribution of the block.',
		argnames is ['Block', 'State', 'Random', 'Values']
	]).

:- end_protocol.
