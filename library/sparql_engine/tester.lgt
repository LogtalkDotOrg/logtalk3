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
	logtalk_load(rdf_store(loader)),
	logtalk_load(rdf_syntax(loader)),
	logtalk_load(xpath(loader)),
	logtalk_load(json(loader)),
	logtalk_load(hashes(loader)),
	logtalk_load(text_normalization(loader)),
	logtalk_load(os(loader)),
	logtalk_load(uuid(loader)),
	logtalk_load(character_sets(loader)),
	logtalk_load(turtle(loader)),
	logtalk_load(n_triples(loader)),
	logtalk_load(n_quads(loader)),
	logtalk_load(trig(loader)),
	logtalk_load(rdf_xml(loader)),
	logtalk_load(reader(loader)),
	logtalk_load(rdf_tests(loader)),
	logtalk_load(xml_parser(loader)),
	(	current_logtalk_flag(sockets, supported) ->
		logtalk_load(http_client(loader))
	;	logtalk_load(http_core(loader))
	),
	logtalk_load(lgtunit(loader)),
	logtalk_load([
		sparql_expressions,
		sparql_algebra,
		sparql_parser,
		sparql_results,
		sparql_template_common,
		sparql_dataset,
		sparql_update,
		sparql,
		sparql_conformance,
		test_objects
	], [
		debug(on),
		source_data(on)
	]),
	(	current_object(http_client) ->
		logtalk_load(sparql_update_http, [debug(on), source_data(on)])
	;	% the HTTP update tests override the unavailable transport requests
		logtalk_load(sparql_update_http, [debug(on), source_data(on), unknown_entities(silent)])
	),
	logtalk_load([sparql_query_http, http_update_test_objects], [debug(on), source_data(on)]),
	logtalk_load([
		tests,
		tests_specification,
		http_update_tests,
		tests_conformance
	], [
		hook(lgtunit)
	]),
	lgtunit::run_test_sets([
		tests,
		tests_specification,
		http_update_tests,
		tests_conformance(atom),
		tests_conformance(codes),
		tests_conformance(chars)
	])
)).
