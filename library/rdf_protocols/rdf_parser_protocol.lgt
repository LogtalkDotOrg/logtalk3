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


:- protocol(rdf_parser_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-08,
		comment is 'RDF syntax parser protocol. Parsers read RDF documents from a source (``file(Path)``, ``stream(Stream)``, ``codes(List)``, ``chars(List)``, or ``atom(Atom)``, as in the ``json`` library) and either collect the statements in a list (``parse/2-3``) or send them to a handler object as they are found (``parse_to/3``), which allows processing large documents without building them in memory. Statements are triples ``t(Subject, Predicate, Object)`` for syntaxes without named graphs and quads ``q(Subject, Predicate, Object, Graph)`` for syntaxes with named graphs (see the ``rdf_term_protocol`` protocol). Use the ``rdf_graph_protocol`` and ``rdf_dataset_protocol`` implementations to build graphs and datasets from the lists of statements.',
		remarks is [
			'Code points' - 'Documents are processed as sequences of Unicode code points.',
			'Blank nodes' - 'Blank node labels in documents are scoped to the document. By default, parsers rename the labeled blank nodes and generate fresh labels for anonymous blank nodes using the prefix given by the ``bnode_prefix/1`` option so that the statements of different documents can be merged without clashes.',
			'Option version(Version)' - 'Valid values are ``auto`` (default), ``''1.1''``, ``''1.2-basic''`` (RDF 1.2 without triple terms, reifiers, and annotations), and ``''1.2''``. With ``auto``, the version is the one declared by the document, if any, and otherwise the parser accepts all supported constructs. With any other value, the version declared by the document is ignored and constructs that are not supported by the selected version are syntax errors.',
			'Option base(IRI)' - 'Initial base IRI for resolving relative IRIs. By default there is no base IRI and relative IRIs are syntax errors.',
			'Option bnode_prefix(Prefix)' - 'Prefix for generated and renamed blank node labels. The default is ``b``.',
			'Option bnode_labels(Mode)' - 'Valid values are ``rename`` (default) and ``keep``, which uses the labels found in the document.',
			'Option validate_iris(Boolean)' - 'When ``true`` (default), IRIs must be valid as per RFC 3987.',
			'Option validate_datatypes(Boolean)' - 'When ``true`` (default is ``false``), literals with datatypes supported by the ``xsd_datatypes`` library must be well-typed.'
		],
		see_also is [rdf_handler_protocol, rdf_serializer_protocol, rdf_term_protocol]
	]).

	:- public(syntax/1).
	:- mode(syntax(-atom), one).
	:- info(syntax/1, [
		comment is 'Name of the syntax supported by the parser (e.g. ``n_triples``, ``n_quads``, ``turtle``, or ``rdf_xml``).',
		argnames is ['Syntax']
	]).

	:- public(parse/2).
	:- mode(parse(++compound, --list(compound)), one_or_error).
	:- info(parse/2, [
		comment is 'Parses a document from a source into a list of statements in document order using the default options.',
		argnames is ['Source', 'Statements'],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Source`` is a compound term but not a valid RDF source term' - domain_error(rdf_source, 'Source'),
			'The ``Source`` contents contain a syntax error' - syntax_error(rdf('Line', 'Column', 'Message'))
		]
	]).

	:- public(parse/3).
	:- mode(parse(++compound, --list(compound), ++list(compound)), one_or_error).
	:- info(parse/3, [
		comment is 'Parses a document from a source into a list of statements in document order using the given options.',
		argnames is ['Source', 'Statements', 'Options'],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Source`` is a compound term but not a valid RDF source term' - domain_error(rdf_source, 'Source'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``Source`` contents contain a syntax error' - syntax_error(rdf('Line', 'Column', 'Message'))
		]
	]).

	:- public(parse_to/3).
	:- mode(parse_to(++compound, +object_identifier, ++list(compound)), one_or_error).
	:- info(parse_to/3, [
		comment is 'Parses a document from a source sending the events to a handler object implementing the ``rdf_handler_protocol`` protocol using the given options.',
		argnames is ['Source', 'Handler', 'Options'],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Handler`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Handler`` is neither a variable nor an object identifier' - type_error(object_identifier, 'Handler'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Source`` is a compound term but not a valid RDF source term' - domain_error(rdf_source, 'Source'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The object ``Handler`` does not exist' - existence_error(object, 'Handler'),
			'The ``Source`` contents contain a syntax error' - syntax_error(rdf('Line', 'Column', 'Message'))
		]
	]).

:- end_protocol.
