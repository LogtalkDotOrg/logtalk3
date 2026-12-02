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


:- protocol(chain_diagnostics_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-02,
		comment is 'Protocol for Markov chain Monte Carlo convergence and efficiency diagnostics. A series is a list of numbers (the draws of a single coordinate); samples are lists of states (lists of numbers) in chronological order.',
		see_also is [sampler_protocol]
	]).

	:- public(dimension_values/3).
	:- mode(dimension_values(+list(list(number)), +positive_integer, -list(number)), zero_or_one).
	:- info(dimension_values/3, [
		comment is 'Extracts the series of values of a state coordinate (1-based index) from a list of samples. Fails if the index is out of range.',
		argnames is ['Samples', 'Index', 'Series']
	]).

	:- public(effective_sample_size/2).
	:- mode(effective_sample_size(+list(number), -float), one).
	:- info(effective_sample_size/2, [
		comment is 'Estimates the effective sample size of a series using Geyer\'s initial positive sequence estimator of the integrated autocorrelation time. Series with negligible variance (e.g. chains that never move) have an effective sample size of ``1.0``. The estimate is capped at ``N*log10(N)`` where ``N`` is the series length.',
		argnames is ['Series', 'ESS']
	]).

	:- public(mcse/2).
	:- mode(mcse(+list(number), -float), zero_or_one).
	:- info(mcse/2, [
		comment is 'Estimates the Monte Carlo standard error of the mean of a series (the series standard deviation divided by the square root of its effective sample size). Fails if the series has fewer than two values.',
		argnames is ['Series', 'MCSE']
	]).

	:- public(split_r_hat/2).
	:- mode(split_r_hat(+list(list(number)), -number), zero_or_one).
	:- info(split_r_hat/2, [
		comment is 'Computes the split potential scale reduction factor (R-hat) for the series of a single coordinate from one or more chains (all truncated to the length of the shortest one). Each chain is split in two halves, which are treated as separate chains. Values close to ``1.0`` indicate convergence. Returns the atom ``positive_infinity`` when the within-chain variance is zero but the chain means differ. Fails if the shortest series has fewer than four values.',
		argnames is ['Series', 'RHat']
	]).

	:- public(split_r_hats/2).
	:- mode(split_r_hats(+list(list(list(number))), -list(number)), zero_or_one).
	:- info(split_r_hats/2, [
		comment is 'Computes the split R-hat of every state coordinate from the samples of one or more chains. Fails if the shortest chain has fewer than four samples.',
		argnames is ['ChainsSamples', 'RHats']
	]).

	:- public(summary/2).
	:- mode(summary(+list(list(number)), -list(compound)), one).
	:- info(summary/2, [
		comment is 'Computes per-coordinate summaries of a list of samples as a list of ``summary(Index, Mean, StandardDeviation, ESS, MCSE)`` terms. Series with fewer than four values have an effective sample size equal to their length; series with a single value have zero standard deviation and MCSE.',
		argnames is ['Samples', 'Summary']
	]).

:- end_protocol.
