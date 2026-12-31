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
	% load the local tutor_explanations category for both lgtunit and tutor
	logtalk_load(arbitrary(loader)),
	logtalk_load(options(loader)),
	logtalk_load(os(loader)),
	logtalk_load(random(loader)),
	logtalk_load(term_io(loader)),
	logtalk_load(tool_diagnostics(loader)),
	logtalk_load(tutor_explanations, [debug(on), source_data(on)]),
	create_logtalk_flag(suppress_path_prefix, '', [type(atom), keep(true)]),
	logtalk_load([lgtunit(lgtunit_messages), lgtunit(lgtunit)], [optimize(on)]),
	logtalk_load(tutor, [debug(on), source_data(on)]),
	logtalk_load(tests, [hook(lgtunit)]),
	tests::run
)).
