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
	logtalk_load(dictionaries(loader)),
	logtalk_load(graphs(loader)),
	logtalk_load(sets(loader)),
	logtalk_load(rdf(loader)),
	logtalk_load(rdf_protocols(loader)),
	logtalk_load(lgtunit(loader)),
	logtalk_load(rdf_graph(loader)),
	logtalk_load(rdf_isomorphism(loader)),
	logtalk_load(rdf_dataset(loader)),
	logtalk_load(n_triples(loader)),
	logtalk_load(n_quads(loader)),
	logtalk_load(turtle(loader)),
	logtalk_load(trig(loader)),
	logtalk_load([
		rdf_store_common,
		rdf_store_dynamic,
		test_objects
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load(tests_storages, [hook(lgtunit)]),
	lgtunit::run_test_sets([
		tests_dynamic,
		tests_naive
	])
)).
