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


:- object(rdfs_vocabulary,
	imports(rdf_vocabulary_common)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'RDF Schema vocabulary (``rdfs:`` namespace).'
	]).

	prefix(rdfs).

	namespace('http://www.w3.org/2000/01/rdf-schema#').

	local_name('Class').
	local_name('Container').
	local_name('ContainerMembershipProperty').
	local_name('Datatype').
	local_name('Literal').
	local_name('Resource').
	local_name(comment).
	local_name(domain).
	local_name(isDefinedBy).
	local_name(label).
	local_name(member).
	local_name(range).
	local_name(seeAlso).
	local_name(subClassOf).
	local_name(subPropertyOf).

:- end_object.
