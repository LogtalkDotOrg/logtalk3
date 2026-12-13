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


:- protocol(rdf_term_protocol).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF 1.1 and RDF 1.2 terms, triples, and quads protocol. Terms are ground compound terms, with IRIs, blank node labels, datatype IRIs, and language tags represented by atoms. Lexical forms use the representation selected by the implementation (atoms, lists of characters, or lists of Unicode scalar values): ``iri(IRI)``, ``bnode(Label)``, ``literal(Lexical, Datatype)`` (for all literals with a datatype other than ``rdf:langString`` and ``rdf:dirLangString``, including plain ``xsd:string`` literals), ``lang_literal(Lexical, Tag)`` (with the language tag in lowercase), ``dir_lang_literal(Lexical, Tag, Direction)`` (with direction ``ltr`` or ``rtl``; RDF 1.2), and ``triple_term(Subject, Predicate, Object)`` (RDF 1.2; only allowed in the object position). Statements are triples ``t(Subject, Predicate, Object)`` and quads ``q(Subject, Predicate, Object, Graph)`` where the graph is ``default`` for the default graph or the IRI or blank node naming a graph.',
		see_also is [rdf_graph_protocol, rdf_dataset_protocol]
	]).

	:- public(new_iri/2).
	:- mode(new_iri(+atom, -compound), one_or_error).
	:- info(new_iri/2, [
		comment is 'Constructs an IRI term from an atom. The atom must be a valid IRI.',
		argnames is ['IRI', 'Term'],
		exceptions is [
			'``IRI`` is a variable' - instantiation_error,
			'``IRI`` is neither a variable nor an atom' - type_error(atom, 'IRI'),
			'``IRI`` is an atom but not a valid IRI' - domain_error(iri, 'IRI')
		]
	]).

	:- public(new_bnode/2).
	:- mode(new_bnode(+atom, -compound), one_or_error).
	:- info(new_bnode/2, [
		comment is 'Constructs a blank node term from a label. The label must be valid in both the N-Triples and Turtle syntaxes.',
		argnames is ['Label', 'Term'],
		exceptions is [
			'``Label`` is a variable' - instantiation_error,
			'``Label`` is neither a variable nor an atom' - type_error(atom, 'Label'),
			'``Label`` is an atom but not a valid blank node label' - domain_error(bnode_label, 'Label')
		]
	]).

	:- public(new_literal/2).
	:- mode(new_literal(+nonvar, -compound), one_or_error).
	:- info(new_literal/2, [
		comment is 'Constructs a simple literal term, i.e. a literal with the ``xsd:string`` datatype, from a lexical form.',
		argnames is ['Lexical', 'Term'],
		exceptions is [
			'``Lexical`` is a variable' - instantiation_error,
			'``Lexical`` is not valid in the selected representation' - type_error('Representation', 'Lexical')
		]
	]).

	:- public(new_literal/3).
	:- mode(new_literal(+nonvar, +atom, -compound), one_or_error).
	:- info(new_literal/3, [
		comment is 'Constructs a typed literal term from a lexical form and a datatype IRI. The datatype cannot be ``rdf:langString`` or ``rdf:dirLangString``. Lexical forms are not checked against the datatype lexical space. Use the ``well_typed_literal/1`` predicate to check literals.',
		argnames is ['Lexical', 'Datatype', 'Term'],
		exceptions is [
			'``Lexical`` is a variable' - instantiation_error,
			'``Datatype`` is a variable' - instantiation_error,
			'``Lexical`` is not valid in the selected representation' - type_error('Representation', 'Lexical'),
			'``Datatype`` is neither a variable nor an atom' - type_error(atom, 'Datatype'),
			'``Datatype`` is an atom but not a valid IRI' - domain_error(iri, 'Datatype'),
			'``Datatype`` is an atom but not a valid literal datatype' - domain_error(literal_datatype, 'Datatype')
		]
	]).

	:- public(new_lang_literal/3).
	:- mode(new_lang_literal(+nonvar, +atom, -compound), one_or_error).
	:- info(new_lang_literal/3, [
		comment is 'Constructs a language-tagged string literal term from a lexical form and a language tag. The language tag must be syntactically well-formed and is converted to lowercase.',
		argnames is ['Lexical', 'Tag', 'Term'],
		exceptions is [
			'``Lexical`` is a variable' - instantiation_error,
			'``Tag`` is a variable' - instantiation_error,
			'``Lexical`` is not valid in the selected representation' - type_error('Representation', 'Lexical'),
			'``Tag`` is neither a variable nor an atom' - type_error(atom, 'Tag'),
			'``Tag`` is an atom but not a well-formed language tag' - domain_error(language_tag, 'Tag')
		]
	]).

	:- public(new_dir_lang_literal/4).
	:- mode(new_dir_lang_literal(+nonvar, +atom, +atom, -compound), one_or_error).
	:- info(new_dir_lang_literal/4, [
		comment is 'Constructs a directional language-tagged string literal term (RDF 1.2) from a lexical form, a language tag, and a base direction (``ltr`` or ``rtl``). The language tag must be syntactically well-formed and is converted to lowercase.',
		argnames is ['Lexical', 'Tag', 'Direction', 'Term'],
		exceptions is [
			'``Lexical`` is a variable' - instantiation_error,
			'``Tag`` is a variable' - instantiation_error,
			'``Direction`` is a variable' - instantiation_error,
			'``Lexical`` is not valid in the selected representation' - type_error('Representation', 'Lexical'),
			'``Tag`` is neither a variable nor an atom' - type_error(atom, 'Tag'),
			'``Direction`` is neither a variable nor an atom' - type_error(atom, 'Direction'),
			'``Tag`` is an atom but not a well-formed language tag' - domain_error(language_tag, 'Tag'),
			'``Direction`` is an atom but not a valid base direction' - domain_error(base_direction, 'Direction')
		]
	]).

	:- public(new_triple_term/4).
	:- mode(new_triple_term(+compound, +compound, +compound, -compound), one_or_error).
	:- info(new_triple_term/4, [
		comment is 'Constructs a triple term (RDF 1.2) from a subject, a predicate, and an object. The arguments must form a well-formed triple.',
		argnames is ['Subject', 'Predicate', 'Object', 'Term'],
		exceptions is [
			'``Subject`` is not a ground term' - instantiation_error,
			'``Predicate`` is not a ground term' - instantiation_error,
			'``Object`` is not a ground term' - instantiation_error,
			'``Subject``, ``Predicate``, and ``Object`` are ground terms but do not form a well-formed triple' - domain_error(rdf_triple, t('Subject', 'Predicate', 'Object'))
		]
	]).

	:- public(is_term/1).
	:- mode(is_term(@term), zero_or_one).
	:- info(is_term/1, [
		comment is 'True iff the argument is a well-formed RDF term (a nested triple term must be a well-formed triple). Only the term structure is checked; the lexical validity of IRIs, blank node labels, and language tags is checked by the constructors.',
		argnames is ['Term']
	]).

	:- public(is_iri/1).
	:- mode(is_iri(@term), zero_or_one).
	:- info(is_iri/1, [
		comment is 'True iff the argument is a well-formed IRI term, i.e. ``iri(IRI)`` where ``IRI`` is an atom. The atom is not checked for lexical validity.',
		argnames is ['Term']
	]).

	:- public(is_bnode/1).
	:- mode(is_bnode(@term), zero_or_one).
	:- info(is_bnode/1, [
		comment is 'True iff the argument is a well-formed blank node term, i.e. ``bnode(Label)`` where ``Label`` is an atom. The atom is not checked for lexical validity.',
		argnames is ['Term']
	]).

	:- public(is_literal/1).
	:- mode(is_literal(@term), zero_or_one).
	:- info(is_literal/1, [
		comment is 'True iff the argument is a well-formed literal term (of any kind). A ``literal/2`` term cannot have ``rdf:langString`` or ``rdf:dirLangString`` as its datatype.',
		argnames is ['Term']
	]).

	:- public(is_triple_term/1).
	:- mode(is_triple_term(@term), zero_or_one).
	:- info(is_triple_term/1, [
		comment is 'True iff the argument is a well-formed triple term (RDF 1.2).',
		argnames is ['Term']
	]).

	:- public(well_typed_literal/1).
	:- mode(well_typed_literal(@term), zero_or_one).
	:- info(well_typed_literal/1, [
		comment is 'True iff the argument is a literal term that is not ill-typed. Language-tagged strings and literals with datatypes not recognized by the implementation are well-typed. Literals with recognized datatypes are well-typed iff their lexical form is in the lexical space of the datatype.',
		argnames is ['Literal']
	]).

	:- public(same_value/2).
	:- mode(same_value(+compound, +compound), zero_or_one).
	:- info(same_value/2, [
		comment is 'True iff the two literal terms denote the same value. Typed literals with datatypes recognized by the implementation and well-typed denote the same value iff their values are equal in the value space of their datatypes (e.g. ``"1"^^xsd:integer`` and ``"01"^^xsd:decimal``, which are equal when compared using the numeric promotion rules). All other literal terms (literals with unrecognized datatypes, ill-typed literals, language-tagged strings, and directional language-tagged strings) denote the same value iff they are the same term. Fails if any of the arguments is not a literal term.',
		argnames is ['Literal1', 'Literal2']
	]).

	:- public(canonical_literal/2).
	:- mode(canonical_literal(+compound, -compound), zero_or_one).
	:- info(canonical_literal/2, [
		comment is 'Maps a typed literal term with a recognized datatype to the equivalent literal term with the canonical lexical form of the corresponding value (e.g. ``"01"^^xsd:integer`` to ``"1"^^xsd:integer``). Fails if the argument is not a typed literal term, if the datatype is not recognized by the implementation, or if the literal is ill-typed.',
		argnames is ['Literal', 'Canonical']
	]).

	:- public(well_formed_triple/1).
	:- mode(well_formed_triple(@term), zero_or_one).
	:- info(well_formed_triple/1, [
		comment is 'True iff the argument is a well-formed triple ``t(Subject, Predicate, Object)``: the subject is an IRI or a blank node, the predicate is an IRI, and the object is an IRI, a blank node, a literal, or a triple term.',
		argnames is ['Triple']
	]).

	:- public(well_formed_quad/1).
	:- mode(well_formed_quad(@term), zero_or_one).
	:- info(well_formed_quad/1, [
		comment is 'True iff the argument is a well-formed quad ``q(Subject, Predicate, Object, Graph)``: the subject, predicate, and object form a well-formed triple and the graph is ``default``, an IRI, or a blank node.',
		argnames is ['Quad']
	]).

	:- public(valid_term/1).
	:- mode(valid_term(@term), zero_or_one).
	:- info(valid_term/1, [
		comment is 'True iff the argument is a well-formed term whose components are also lexically valid: IRIs are valid as per RFC 3987, blank node labels are valid, language tags are well-formed and in lowercase, typed literals are well-typed (see the ``well_typed_literal/1`` predicate) and have valid datatype IRIs, and triple terms are valid triples. Fails instead of throwing exceptions.',
		argnames is ['Term']
	]).

	:- public(valid_triple/1).
	:- mode(valid_triple(@term), zero_or_one).
	:- info(valid_triple/1, [
		comment is 'True iff the argument is a well-formed triple whose terms are all valid (see the ``valid_term/1`` predicate).',
		argnames is ['Triple']
	]).

	:- public(valid_quad/1).
	:- mode(valid_quad(@term), zero_or_one).
	:- info(valid_quad/1, [
		comment is 'True iff the argument is a well-formed quad whose terms and graph name are all valid (see the ``valid_term/1`` predicate).',
		argnames is ['Quad']
	]).

	:- public(term_type/2).
	:- mode(term_type(+compound, -atom), zero_or_one).
	:- info(term_type/2, [
		comment is 'Classifies a well-formed term as one of ``iri``, ``bnode``, ``literal``, or ``triple_term``.',
		argnames is ['Term', 'Type']
	]).

	:- public(lexical_form/2).
	:- mode(lexical_form(+compound, -nonvar), zero_or_one).
	:- info(lexical_form/2, [
		comment is 'Returns the lexical form of a literal term. Fails if the term is not a literal.',
		argnames is ['Literal', 'Lexical']
	]).

	:- public(datatype/2).
	:- mode(datatype(+compound, -atom), zero_or_one).
	:- info(datatype/2, [
		comment is 'Returns the datatype IRI of a literal term. The datatype of a language-tagged string is ``rdf:langString`` and the datatype of a directional language-tagged string is ``rdf:dirLangString``. Fails if the term is not a literal.',
		argnames is ['Literal', 'Datatype']
	]).

	:- public(language_tag/2).
	:- mode(language_tag(+compound, -atom), zero_or_one).
	:- info(language_tag/2, [
		comment is 'Returns the (lowercase) language tag of a language-tagged string literal. Fails if the term is not a language-tagged string.',
		argnames is ['Literal', 'Tag']
	]).

	:- public(base_direction/2).
	:- mode(base_direction(+compound, -atom), zero_or_one).
	:- info(base_direction/2, [
		comment is 'Returns the base direction (``ltr`` or ``rtl``) of a directional language-tagged string literal. Fails if the term is not a directional language-tagged string.',
		argnames is ['Literal', 'Direction']
	]).

	:- public(compare_terms/3).
	:- mode(compare_terms(?atom, +compound, +compound), zero_or_one).
	:- info(compare_terms/3, [
		comment is 'Compares two well-formed terms using a total order that is independent of the term representation: blank nodes, then IRIs, then literals, then triple terms; blank nodes and IRIs are ordered by their atoms, literals by their lexical form, datatype or language tag, and direction, and triple terms by their subjects, predicates, and objects. The order is ``<``, ``=``, or ``>``.',
		argnames is ['Order', 'Term1', 'Term2']
	]).

	:- public(rdf_version/2).
	:- mode(rdf_version(+compound, -atom), one).
	:- info(rdf_version/2, [
		comment is 'Returns the minimum RDF version (``''1.1''`` or ``''1.2''``) required by a term, triple, or quad. The result is ``''1.2''`` iff it contains a triple term or a directional language-tagged string.',
		argnames is ['Statement', 'Version']
	]).

:- end_protocol.
