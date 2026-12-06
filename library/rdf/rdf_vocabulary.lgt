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


:- object(rdf_vocabulary,
	imports(rdf_vocabulary_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'RDF vocabulary (``rdf:`` namespace) including the RDF 1.2 terms. The container membership properties (``rdf:_1``, ``rdf:_2``, ...) are not listed.'
	]).

	prefix(rdf).

	namespace('http://www.w3.org/1999/02/22-rdf-syntax-ns#').

	local_name('Alt').
	local_name('Bag').
	local_name('HTML').
	local_name('JSON').
	local_name('List').
	local_name('Property').
	local_name('Seq').
	local_name('Statement').
	local_name('XMLLiteral').
	local_name(dirLangString).
	local_name(first).
	local_name(langString).
	local_name(nil).
	local_name(object).
	local_name(predicate).
	local_name(reifies).
	local_name(rest).
	local_name(subject).
	local_name(type).
	local_name(value).

:- end_object.
