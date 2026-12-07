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


:- protocol(rdf_serializer_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'RDF syntax serializer protocol. Serializers write lists of statements to a sink (``file(Path)``, ``stream(Stream)``, ``codes(List)``, ``chars(List)``, or ``atom(Atom)``, as in the ``json`` library). Statements are triples ``t(Subject, Predicate, Object)`` for syntaxes without named graphs and quads ``q(Subject, Predicate, Object, Graph)`` for syntaxes with named graphs (see the ``rdf_term_protocol`` protocol). Serializers that do not support named graphs throw a domain error for quads with a graph other than ``default``.',
		remarks is [
			'Option order(Order)' - 'Valid values are ``insertion`` (default), which writes the statements in the given order, and ``sorted``, which writes them sorted in a deterministic way independent of the input order.',
			'Option version(Version)' - 'Valid values are ``auto`` (default; uses ``''1.1''`` unless a statement requires ``''1.2''``), ``''1.1''``, and ``''1.2''``. It is an error to select ``''1.1''`` for statements that require ``''1.2''``. The version is announced in the document (using the syntax version directive) only when ``''1.2''`` is selected.',
			'Option base(IRI)' - 'For syntaxes that support base IRIs, relativize IRIs against the base IRI and write a base declaration.',
			'Option prefixes(Pairs)' - 'For syntaxes that support prefixes, a list of ``Prefix-Namespace`` pairs used to abbreviate IRIs. By default IRIs are written in full.',
			'Option pretty(Boolean)' - 'For syntaxes that support abbreviations, write grouped and abbreviated statements. The default is ``false``.',
			'Option directive_style(Style)' - 'For syntaxes that support both the Turtle-style and the SPARQL-style prefix and base declarations, select the style: ``turtle`` (default; ``@prefix`` and ``@base`` declarations ending with a full stop), ``sparql`` (``PREFIX`` and ``BASE`` declarations), or ``none`` (no declarations are written but the prefixes and base IRI are still used to abbreviate IRIs, which is useful when embedding the output in a document that declares them).'
		],
		see_also is [rdf_parser_protocol, rdf_term_protocol]
	]).

	:- public(syntax/1).
	:- mode(syntax(-atom), one).
	:- info(syntax/1, [
		comment is 'Name of the syntax supported by the serializer (e.g. ``n_triples``, ``n_quads``, or ``turtle``).',
		argnames is ['Syntax']
	]).

	:- public(serialize/2).
	:- mode(serialize(++compound, +list(compound)), one_or_error).
	:- info(serialize/2, [
		comment is 'Serializes a list of statements to a sink using the default options.',
		argnames is ['Sink', 'Statements'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Statements`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'``Sink`` is a compound term but not a valid RDF sink term' - domain_error(rdf_sink, 'Sink'),
			'An element ``Statement`` of the ``Statements`` list is a ground term but not a statement supported by the syntax' - domain_error(rdf_statement, 'Statement')
		]
	]).

	:- public(serialize/3).
	:- mode(serialize(++compound, +list(compound), ++list(compound)), one_or_error).
	:- info(serialize/3, [
		comment is 'Serializes a list of statements to a sink using the given options.',
		argnames is ['Sink', 'Statements', 'Options'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Statements`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Sink`` is a compound term but not a valid RDF sink term' - domain_error(rdf_sink, 'Sink'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'An element ``Statement`` of the ``Statements`` list is a ground term but not a statement supported by the syntax or by the selected RDF version' - domain_error(rdf_statement, 'Statement')
		]
	]).

:- end_protocol.
