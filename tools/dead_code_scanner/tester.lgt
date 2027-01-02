%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2016-2027 Paulo Moura <pmoura@logtalk.org>
%  SPDX-FileCopyrightText: 2016 Barry Evans <barryevans@kyndi.com>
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
	logtalk_load(basic_types(loader)),
	logtalk_load(options(loader)),
	logtalk_load(os(loader)),
	logtalk_load(term_io(loader)),
	logtalk_load(tool_diagnostics(loader)),
	logtalk_load([dead_code_scanner, dead_code_scanner_messages], [source_data(on), debug(on)]),
	logtalk_load(test_entities, [source_data(on), unknown_entities(silent)]),
	logtalk_load('test_files/dcs_test_module.pl', [source_data(on), optimize(on)]),
	logtalk_load(lgtunit(loader), [source_data(on), optimize(on)]),
	logtalk_load(tests, [hook(lgtunit), optimize(on)]),
	tests::run
)).
