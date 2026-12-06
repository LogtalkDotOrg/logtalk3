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


:- category(rdf_vocabulary_common,
	implements(rdf_vocabulary_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Common predicates for the RDF vocabulary objects. Vocabulary objects importing this category must define the ``prefix/1`` and ``namespace/1`` predicates and the ``local_name/1`` table with the local names of the terms of the vocabulary.'
	]).

	:- protected(local_name/1).
	:- mode(local_name(?atom), zero_or_more).
	:- info(local_name/1, [
		comment is 'Table of the local names of the terms of the vocabulary.',
		argnames is ['LocalName']
	]).

	iri(LocalName, IRI) :-
		::namespace(Namespace),
		(	nonvar(LocalName) ->
			::local_name(LocalName),
			atom_concat(Namespace, LocalName, IRI)
		;	atom(IRI) ->
			atom_concat(Namespace, LocalName0, IRI),
			::local_name(LocalName0),
			LocalName = LocalName0
		;	::local_name(LocalName),
			atom_concat(Namespace, LocalName, IRI)
		).

	term(LocalName, iri(IRI)) :-
		::iri(LocalName, IRI).

:- end_category.
