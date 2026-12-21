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
	logtalk_load([
		sparql_expressions,
		sparql_algebra,
		sparql_parser,
		sparql_results,
		sparql_template_common,
		sparql_dataset,
		sparql_update,
		sparql
	], [
		optimize(on)
	])
)).
