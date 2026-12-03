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
		sampling_protocols(target_protocol),
		sampling_protocols(differentiable_target_protocol),
		sampling_protocols(conditional_target_protocol),
		sampling_protocols(proposal_protocol),
		sampling_protocols(sampler_protocol),
		sampling_protocols(chain_diagnostics_protocol),
		sampling_protocols(chain_diagnostics),
		sampling_protocols(sampler_common),
		sampling_protocols(metropolis_hastings_common)
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load([
		sampling_protocols('test_targets/standard_normal_target'),
		sampling_protocols('test_targets/scaled_normal_target'),
		sampling_protocols('test_targets/correlated_normal_target'),
		sampling_protocols('test_targets/banana_target'),
		sampling_protocols('test_targets/funnel_target'),
		sampling_protocols('test_targets/truncated_exponential_target')
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load([
		hamiltonian_monte_carlo_common,
		hamiltonian_monte_carlo_sampler
	], [
		source_data(on),
		debug(on)
	]),
	% the Metropolis-Hastings sampler is only used for comparison tests
	logtalk_load(metropolis_hastings_sampler(metropolis_hastings_sampler), [
		optimize(on)
	]),
	logtalk_load([
		test_objects
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load(lgtunit(loader)),
	logtalk_load(tests, [hook(lgtunit)]),
	tests::run
)).
