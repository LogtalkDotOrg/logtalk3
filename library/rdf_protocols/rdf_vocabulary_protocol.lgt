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


:- protocol(rdf_vocabulary_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'RDF vocabulary protocol. A vocabulary is a set of terms sharing a namespace IRI. Terms are identified by their local names, i.e. the part of the IRI following the namespace.',
		see_also is [rdf_term_protocol]
	]).

	:- public(prefix/1).
	:- mode(prefix(?atom), zero_or_one).
	:- info(prefix/1, [
		comment is 'Conventional namespace prefix of the vocabulary (e.g. ``rdf`` or ``xsd``), without the colon.',
		argnames is ['Prefix']
	]).

	:- public(namespace/1).
	:- mode(namespace(?atom), zero_or_one).
	:- info(namespace/1, [
		comment is 'Namespace IRI of the vocabulary.',
		argnames is ['Namespace']
	]).

	:- public(iri/2).
	:- mode(iri(?atom, ?atom), zero_or_more).
	:- info(iri/2, [
		comment is 'Relates the local name of a term of the vocabulary with its IRI. Enumerates, by backtracking, all the terms of the vocabulary when called with unbound arguments. Fails if the local name or the IRI is not a term of the vocabulary.',
		argnames is ['LocalName', 'IRI']
	]).

	:- public(term/2).
	:- mode(term(?atom, ?compound), zero_or_more).
	:- info(term/2, [
		comment is 'Relates the local name of a term of the vocabulary with its IRI term (``iri(IRI)``). Enumerates, by backtracking, all the terms of the vocabulary when called with unbound arguments. Fails if the local name or the IRI term is not a term of the vocabulary.',
		argnames is ['LocalName', 'Term']
	]).

:- end_protocol.
