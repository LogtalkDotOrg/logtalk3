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
	logtalk_load(reader(loader)),
	logtalk_load(character_sets(loader)),
	logtalk_load(rdf(loader)),
	logtalk_load(rdf_isomorphism(loader)),
	logtalk_load(lgtunit(loader)),
	logtalk_load([
		rdf_syntax(rdf_options),
		rdf_syntax(rdf_files),
		rdf_syntax(rdf_lexical),
		rdf_syntax(rdf_parser_common),
		rdf_syntax(rdf_serializer_common)
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load([
		n_triples(n_statements_grammar),
		n_triples(n_triples)
	]),
	logtalk_load([
		n_quads,
		test_objects
	], [
		source_data(on),
		debug(on)
	]),
	logtalk_load(tests, [hook(lgtunit)]),
	tests::run
)).
