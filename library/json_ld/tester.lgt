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
	logtalk_load(basic_types(loader)),
	logtalk_load(options(loader)),
	logtalk_load(json(loader)),
	logtalk_load(iri(loader)),
	logtalk_load(dictionaries(loader)),
	logtalk_load(os(loader)),
	logtalk_load(reader(loader)),
	logtalk_load(character_sets(loader)),
	logtalk_load([
		json_ld_protocol,
		json_ld_utils,
		json_ld_contexts,
		json_ld_expansion,
		json_ld_node_maps,
		json_ld_compaction,
		json_ld_framing,
		json_ld_terms,
		json_ld_http_headers,
		json_ld_loader,
		json_ld,
		test_objects
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load(lgtunit(loader)),
	logtalk_load(tests, [hook(lgtunit)]),
	(	current_logtalk_flag(unicode, full) ->
		logtalk_load(tests_unicode, [hook(lgtunit)]),
		TestSets = [tests, tests_unicode]
	;	TestSets = [tests]
	),
	lgtunit::run_test_sets(TestSets)
)).
