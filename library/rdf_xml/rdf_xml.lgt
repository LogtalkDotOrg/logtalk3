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


:- object(rdf_xml,
	imports((rdf_parser_common, rdf_xml_grammar))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'RDF/XML parser supporting RDF 1.1 XML Syntax and RDF 1.2 XML Syntax (triple terms, annotations, directional language-tagged strings, and version announcements). Statements are triples ``t(Subject, Predicate, Object)``.',
		remarks is [
			'Protocols' - 'Implements the ``rdf_parser_protocol`` protocol. There is no serializer.',
			'Parser' - 'The document is read as a whole into a tree by the ``rdf_xml_reader`` object, which supports the subset of XML required by RDF/XML (UTF-8 documents, namespaces, character and internal general entity references, CDATA sections, comments, and processing instructions), and the tree is translated into triples. The ``parse_to/3`` predicate sends the statements to the handler after the whole document is read. Relative IRIs are resolved using ``xml:base`` attributes and the ``base(IRI)`` option. The ``version(Version)`` option selects the RDF version: with ``auto`` (default), the version is announced by the ``rdf:version`` attribute, with RDF 1.1 as the default; the ``''1.1''`` version rejects annotations and triple terms.',
			'Limitations' - 'External entities and parameter entities are not supported, and the attribute defaults declared in a DOCTYPE declaration are not applied. Entity declarations in the internal subset are expanded using a limit of 10000 expansions. The lexical form of XML literals is computed using exclusive XML canonicalization without comments.'
		],
		see_also is [turtle, n_triples, rdf_parser_protocol, rdf_handler_protocol]
	]).

	syntax(rdf_xml).

	parse_document(Codes, Config, Out0, Out) :-
		^^parse_rdf_xml(Codes, Config, Out0, Out).

:- end_object.
