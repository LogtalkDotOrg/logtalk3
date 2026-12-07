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


:- protocol(rdf_facts_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'RDF statements to and from plain Prolog facts conversion protocol. The conversion makes RDF data available to code that expects facts (e.g., Datalog, Souffle, or ASP programs, tabled predicates, or user predicates) and imports the facts computed by that code. The conversion works on lists of statements (triples ``t(Subject, Predicate, Object)`` and quads ``q(Subject, Predicate, Object, Graph)``) and lists of facts and is independent of the graph, dataset, and store representations, which use it to define their ``as_facts`` and ``from_facts`` predicates. The facts are never asserted by these predicates.',
		remarks is [
			'Fact shapes' - 'The ``shape(Shape)`` option selects triple facts ``triple(Subject, Predicate, Object)`` (``triple``, the default) or quad facts ``quad(Subject, Predicate, Object, Graph)`` (``quad``) where the graph is ``default`` for the default graph. The ``functor(Name)`` option changes the name of these facts (``default`` by default, which means ``triple`` or ``quad`` depending on the shape). The name ``triple_term`` is reserved. When exporting triple facts, only the statements in the graph selected by the ``graph(Graph)`` option (``default`` by default) are converted: a triple ``t(Subject, Predicate, Object)`` is a statement in the default graph. When importing triple facts, the statements are in the selected graph (triples ``t/3`` for the default graph and quads ``q/4`` otherwise). The ``graph/1`` option is ignored for quad facts.',
			'Term encoding' - 'The ``terms(Encoding)`` option selects how terms are written in facts: ``structured`` (the default) keeps the terms as they are (``iri(IRI)``, ``bnode(Label)``, ``literal(Lexical, Datatype)``, etc.) while ``flat`` represents every term by an atom using the N-Triples syntax for terms, for engines where constants are atoms or symbols: ``''<IRI>''``, ``''_:Label''``, ``''"Lexical"''`` (literals with the ``xsd:string`` datatype), ``''"Lexical"^^<Datatype>''``, ``''"Lexical"@tag''``, ``''"Lexical"@tag--dir''``, and ``''<<( Subject Predicate Object )>>''``. Lexical forms are written using the canonical N-Triples escape sequences and IRIs using ``\\uXXXX`` escape sequences for the characters that are not allowed in IRI references (and accepting ``\\uXXXX`` and ``\\UXXXXXXXX`` escape sequences when importing). The default graph is represented by the atom ``default`` in both encodings. Numeric and boolean literals are not mapped to Prolog numbers.',
			'Triple terms' - 'The ``triple_terms(Mode)`` option selects how RDF 1.2 triple terms (only allowed in object positions) are represented. In the ``nested`` mode (the default) they are kept inline (``triple_term(Subject, Predicate, Object)`` in the structured encoding and a single atom in the flat encoding). In the ``reified`` mode, each triple term is replaced by an identifier atom and its components are written once in a ``triple_term(Id, Subject, Predicate, Object)`` fact (the components follow the selected term encoding), which allows engines that cannot represent nested terms to join on triple terms. The identifier is derived from the content: it is the atom representing the triple term in the flat encoding, which means that equal triple terms have the same identifier in different conversions. When importing facts, any atom can be used as an identifier provided that there is a ``triple_term/4`` fact for it.',
			'Named graphs' - 'The ``graph_facts(Boolean)`` option (``false`` by default) adds ``graph(Name)`` facts for the named graphs when using quad facts, including the empty named graphs. The names of the empty named graphs are given as ``graph(Name)`` elements of the list of statements, which are otherwise ignored. When importing, ``graph(Name)`` facts are returned as ``graph(Name)`` elements of the list of statements.',
			'Other facts' - 'When importing, the ``other_facts(Mode)`` option (``error`` by default) selects what to do with facts that are not of the expected shape: ``error`` throws an error while ``ignore`` ignores them, which allows importing a list of facts that includes facts of other predicates (e.g., the result of a program).',
			'Options' - 'The ``Options`` arguments are checked and merged with the default options using the ``options`` library: the first occurrence of an option is used.',
			'Order' - 'The facts are returned sorted, without duplicates, using the standard order of terms. The statements are returned sorted without duplicates, with the ``graph(Name)`` elements first.'
		],
		see_also is [rdf_term_protocol, rdf_graph_protocol, rdf_dataset_protocol, rdf_store_protocol]
	]).

	:- public(statements_to_facts/3).
	:- mode(statements_to_facts(+list(compound), -list(compound), ++list(compound)), one_or_error).
	:- info(statements_to_facts/3, [
		comment is 'Converts a list of statements (triples and quads, and optionally ``graph(Name)`` elements for empty named graphs) to a sorted list of facts using the given options.',
		argnames is ['Statements', 'Facts', 'Options'],
		exceptions is [
			'``Statements`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Statements`` is neither a partial list nor a list' - type_error(list, 'Statements'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'An element ``Statement`` of the ``Statements`` list is a ground ``t/3`` term but not a well-formed triple' - domain_error(rdf_triple, 'Statement'),
			'An element ``Statement`` of the ``Statements`` list is a ground ``q/4`` term but not a well-formed quad' - domain_error(rdf_quad, 'Statement'),
			'An element ``Statement`` of the ``Statements`` list is a ground term but not a triple, a quad, or a ``graph(Name)`` term where ``Name`` is an IRI or blank node' - domain_error(rdf_statement, 'Statement'),
			'The ``terms(flat)`` option is used (or the ``triple_terms(reified)`` option, which uses flat identifiers) and a term cannot be read back from its flat representation: a blank node with an empty label or a label containing a space, or a language tag that is not a sequence of letters, digits, and hyphens starting with a letter or that ends with a base direction' - domain_error(rdf_flat_term, 'Term')
		]
	]).

	:- public(facts_to_statements/3).
	:- mode(facts_to_statements(+list(compound), -list(compound), ++list(compound)), one_or_error).
	:- info(facts_to_statements/3, [
		comment is 'Converts a list of facts to a sorted list of statements (and ``graph(Name)`` elements when the ``graph_facts(true)`` option is used) using the given options. The facts are checked after being decoded: the resulting statements must be well-formed.',
		argnames is ['Facts', 'Statements', 'Options'],
		exceptions is [
			'``Facts`` is a partial list or a list with an element which is not ground' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Facts`` is neither a partial list nor a list' - type_error(list, 'Facts'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'An element ``Fact`` of the ``Facts`` list is not of the expected shape (and the ``other_facts(error)`` option is used) or does not result in a well-formed statement' - domain_error(rdf_fact, 'Fact'),
			'An atom ``Atom`` representing a term in a fact is not a valid term in the flat encoding' - domain_error(rdf_flat_term, 'Atom'),
			'The identifier ``Id`` of a triple term in a fact has no ``triple_term/4`` fact (reified triple terms)' - existence_error(rdf_triple_term, 'Id')
		]
	]).

:- end_protocol.
