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
		comment is 'RDF vocabulary (``rdf:`` namespace) including the RDF 1.2 terms. The container membership properties (``rdf:_1``, ``rdf:_2``, ...) are not listed by the ``iri/2`` and ``term/2`` predicates; use the ``container_membership_property/2`` predicate.'
	]).

	:- public(container_membership_property/2).
	:- mode(container_membership_property(?positive_integer, ?atom), zero_or_one).
	:- info(container_membership_property/2, [
		comment is 'Container membership property (``rdf:_1``, ``rdf:_2``, ...) with the given index. At least one of the arguments must be bound. When the second argument is bound, it must be the IRI of a container membership property: indexes are positive integers without leading zeros.',
		argnames is ['Index', 'IRI'],
		exceptions is [
			'``Index`` and ``IRI`` are both variables' - instantiation_error,
			'``Index`` is neither a variable nor an integer' - type_error(integer, 'Index'),
			'``Index`` is an integer but not a positive integer' - domain_error(positive_integer, 'Index'),
			'``IRI`` is neither a variable nor an atom' - type_error(atom, 'IRI')
		]
	]).

	:- uses(type, [
		check/3
	]).

	prefix(rdf).

	:- uses(user, [
		atomic_concat/3
	]).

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

	container_membership_property(Index, IRI) :-
		context(Context),
		(	var(Index),
			var(IRI) ->
			instantiation_error
		;	true
		),
		(	nonvar(Index) ->
			check(positive_integer, Index, Context)
		;	true
		),
		(	nonvar(IRI) ->
			check(atom, IRI, Context)
		;	true
		),
		namespace(Namespace),
		(	integer(Index) ->
			atomic_concat('_', Index, LocalName),
			atom_concat(Namespace, LocalName, IRI)
		;	atom_length(Namespace, Length),
			sub_atom(IRI, 0, Length, After, Namespace),
			sub_atom(IRI, Length, After, 0, LocalName),
			sub_atom(LocalName, 0, 1, _, '_'),
			sub_atom(LocalName, 1, _, 0, Digits),
			atom_codes(Digits, Codes),
			Codes = [First| _],
			First >= 0'1,
			First =< 0'9,
			all_digits(Codes),
			number_codes(Index, Codes)
		).

	all_digits([]).
	all_digits([Code| Codes]) :-
		Code >= 0'0,
		Code =< 0'9,
		all_digits(Codes).

:- end_object.
