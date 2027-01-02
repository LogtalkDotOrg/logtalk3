%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2027 Paulo Moura <pmoura@logtalk.org>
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


:- object(coverage_report_test_hook,
	implements(expanding)).

	% omit the message hooks when loading the exporters only for testing
	term_expansion((logtalk::message_hook(_, _, lgtunit, _) :- _), []).

:- end_object.


:- initialization((
	set_logtalk_flag(report, warnings),
	set_logtalk_flag(optimize, on),
	logtalk_load(loader),
	logtalk_load([
		assignvars(assignvarsp),
		assignvars(assignvars)
	], [
		source_data(on)
	]),
	logtalk_load([
		coverage_report,
		cobertura_report,
		lcov_report
	], [
		hook(coverage_report_test_hook)
	]),
	logtalk_load('test_files/tests_coverage', [hook(lgtunit)]),
	tests_coverage::run
)).
