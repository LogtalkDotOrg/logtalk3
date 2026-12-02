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


:- initialization((
	set_logtalk_flag(report, warnings),
	logtalk_load(types(loader)),
	logtalk_load(format(loader)),
	logtalk_load(options(loader)),
	logtalk_load(statistics(loader)),
	logtalk_load(linear_algebra(loader)),
	logtalk_load(random(loader)),
	logtalk_load(univariate_distributions(loader)),
	logtalk_load([
		target_protocol,
		differentiable_target_protocol,
		conditional_target_protocol,
		proposal_protocol,
		sampler_protocol,
		chain_diagnostics_protocol,
		chain_diagnostics,
		sampler_common,
		metropolis_hastings_common
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load([
		'test_targets/standard_normal_target',
		'test_targets/scaled_normal_target',
		'test_targets/correlated_normal_target',
		'test_targets/gaussian_mixture_target',
		'test_targets/banana_target',
		'test_targets/funnel_target',
		'test_targets/truncated_exponential_target',
		'test_targets/discrete_pair_target',
		'test_targets/beta_binomial_target',
		test_objects
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load(lgtunit(loader)),
	logtalk_load(tests, [hook(lgtunit)]),
	tests::run
)).
