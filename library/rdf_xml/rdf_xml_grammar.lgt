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


:- category(rdf_xml_grammar).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Grammar of the RDF/XML parser (RDF 1.1 and RDF 1.2). The importing object must also import the ``rdf_parser_common`` category. The XML document is read into a tree by the ``rdf_xml_reader`` object and the tree is translated into triples following the productions of the RDF/XML grammar.',
		remarks is [
			'Parser state' - 'The state ``st(BNodes, Out, Ids)`` is threaded through the grammar rules, where ``BNodes`` is the blank node scope state, ``Out`` is the output state, and ``Ids`` is the set of the ``rdf:ID`` identifiers (as IRIs) used by the document. The context ``ctx(Base, Language, Direction, Version, Fixed)`` is computed for each element where ``Version`` is ``none`` when the version is not announced by the document, ``Fixed`` is true when the version is selected by the ``version/1`` option, and ``Language`` and ``Direction`` are ``none`` when not in scope.',
			'Version announcements' - 'RDF 1.2 features are enabled by the ``rdf:version`` attribute. Annotations are accepted unless the version is ``''1.1''`` or ``''1.2-basic''``. Triple terms (``rdf:parseType="Triple"``) require RDF 1.2: when the version is not announced, the property element is ignored. The ``its:dir`` attribute is only recognized when the version is ``''1.2-basic''`` or ``''1.2''``.'
		]
	]).

	:- protected(parse_rdf_xml/4).
	:- mode(parse_rdf_xml(+list(integer), +compound, +compound, -compound), one).
	:- info(parse_rdf_xml/4, [
		comment is 'Parses an RDF/XML document using the given parser configuration and output state.',
		argnames is ['Codes', 'Config', 'Out0', 'Out']
	]).

	:- uses(rdf_xml_reader, [
		read/3 as read_xml/3
	]).

	:- uses(rdf_xml_c14n, [
		canonical/2
	]).

	:- uses(rdf_lexical, [
		pn_chars/1, pn_chars_u/1
	]).

	:- uses(avltree, [
		insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3, new/1 as dictionary_new/1
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2
	]).

	parse_rdf_xml(Codes, Config, Out0, Out) :-
		Config = config(Version, Base, _, _, _, _),
		read_xml(Codes, 10000, document(Root)),
		::new_bnode_state(BN),
		dictionary_new(Ids),
		(	Version == auto ->
			Ctx = ctx(Base, none, none, none, false),
			Out1 = Out0
		;	Ctx = ctx(Base, none, none, Version, true),
			::emit_version(Version, Out0, Out1)
		),
		document(Root, Config, Ctx, st(BN, Out1, Ids), st(_, Out, _)).

	% document: either an rdf:RDF element or a single node element

	document(Root, Config, Ctx0, St0, St) :-
		Root = e(_, Local, Namespace, _, _, Children0, Rest),
		(	rdf_name(Namespace, Local, 'RDF') ->
			element_context(Root, Config, Ctx0, Ctx, St0, St1),
			normalize_children(Children0, Children),
			node_elements(Children, Elements, Rest),
			node_element_list(Elements, Config, Ctx, St1, St)
		;	node_element(Root, Config, Ctx0, St0, St, _)
		).

	node_element_list([], _, _, St, St).
	node_element_list([Element| Elements], Config, Ctx, St0, St) :-
		node_element(Element, Config, Ctx, St0, St1, _),
		node_element_list(Elements, Config, Ctx, St1, St).

	% the elements of a list of children; the other children must be white space
	node_elements([], [], _).
	node_elements([Child| Children], Elements, Rest) :-
		(	Child = text(Codes) ->
			(	whitespace(Codes) ->
				Elements = Elements1
			;	throw(rdf_syntax_error('unexpected character data in element content', Rest))
			)
		;	Elements = [Child| Elements1]
		),
		node_elements(Children, Elements1, Rest).

	% node elements

	node_element(Element, Config, Ctx0, St0, St, Subject) :-
		Element = e(_, Local, Namespace, Attributes, _, Children0, Rest),
		element_context(Element, Config, Ctx0, Ctx, St0, St1),
		(	rdf_name(Namespace, Local, Name),
			forbidden_node_name(Name) ->
			throw(rdf_syntax_error('invalid RDF/XML node element name', Rest))
		;	true
		),
		classify_attributes(Attributes, Ctx, Items, Rest),
		allowed(Items, [id, node_id, about, prop], Rest),
		node_subject(Items, Config, Ctx, Rest, Subject, St1, St2),
		(	rdf_name(Namespace, Local, 'Description') ->
			St3 = St2
		;	atom_concat(Namespace, Local, TypeIRI),
			::make_iri(TypeIRI, Config, Type, Rest, _),
			emit(t(Subject, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), Type), St2, St3)
		),
		property_attributes(Items, Subject, Config, Ctx, Rest, St3, St4),
		normalize_children(Children0, Children),
		property_elt_list(Children, Subject, Rest, Config, Ctx, 1, _, St4, St).

	node_subject(Items, Config, Ctx, Rest, Subject, St0, St) :-
		subject_items(Items, SubjectItems),
		(	SubjectItems == [] ->
			fresh(Config, St0, St, Subject)
		;	SubjectItems = [Item] ->
			subject_term(Item, Config, Ctx, Rest, St0, St, Subject)
		;	throw(rdf_syntax_error('rdf:ID, rdf:nodeID, and rdf:about are mutually exclusive', Rest))
		).

	subject_items([], []).
	subject_items([Item| Items], SubjectItems) :-
		functor(Item, Kind, _),
		(	subject_kind(Kind) ->
			SubjectItems = [Item| SubjectItems1]
		;	SubjectItems = SubjectItems1
		),
		subject_items(Items, SubjectItems1).

	subject_kind(id).
	subject_kind(node_id).
	subject_kind(about).

	subject_term(id(ID), Config, Ctx, Rest, St0, St, Term) :-
		id_iri(ID, Config, Ctx, Rest, St0, St, Term).
	subject_term(node_id(Label), Config, _, Rest, St0, St, Term) :-
		node_id_term(Label, Config, Rest, St0, St, Term).
	subject_term(about(Reference), Config, Ctx, Rest, St, St, Term) :-
		resolve(Reference, Config, Ctx, Rest, Term).

	% property elements

	property_elt_list([], _, _, _, _, Li, Li, St, St).
	property_elt_list([Child| Children], Subject, ParentRest, Config, Ctx, Li0, Li, St0, St) :-
		(	Child = text(Codes) ->
			(	whitespace(Codes) ->
				Li1 = Li0,
				St1 = St0
			;	throw(rdf_syntax_error('unexpected character data in element content', ParentRest))
			)
		;	property_elt(Child, Subject, Config, Ctx, Li0, Li1, St0, St1)
		),
		property_elt_list(Children, Subject, ParentRest, Config, Ctx, Li1, Li, St1, St).

	property_elt(Element, Subject, Config, Ctx0, Li0, Li, St0, St) :-
		Element = e(_, Local, Namespace, Attributes, _, Children0, Rest),
		element_context(Element, Config, Ctx0, Ctx, St0, St1),
		property_iri(Namespace, Local, Li0, Li, Rest, IRI),
		::make_iri(IRI, Config, Predicate, Rest, _),
		classify_attributes(Attributes, Ctx, Items, Rest),
		check_annotations(Items, Ctx, Rest),
		normalize_children(Children0, Children),
		(	member(parse_type(ParseType), Items) ->
			parse_type_property_elt(ParseType, Subject, Predicate, Items, Element, Children, Config, Ctx, St1, St)
		;	Children == [] ->
			empty_property_elt(Subject, Predicate, Items, Rest, Config, Ctx, St1, St)
		;	has_element(Children) ->
			resource_property_elt(Subject, Predicate, Items, Children, Rest, Config, Ctx, St1, St)
		;	literal_property_elt(Subject, Predicate, Items, Children, Rest, Config, Ctx, St1, St)
		).

	property_iri(Namespace, Local, Li0, Li, Rest, IRI) :-
		(	Namespace == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#' ->
			(	Local == li ->
				number_codes(Li0, Codes),
				atom_codes(Number, Codes),
				atom_concat('http://www.w3.org/1999/02/22-rdf-syntax-ns#_', Number, IRI),
				Li is Li0 + 1
			;	forbidden_property_name(Local) ->
				throw(rdf_syntax_error('invalid RDF/XML property element name', Rest))
			;	atom_concat(Namespace, Local, IRI),
				Li = Li0
			)
		;	atom_concat(Namespace, Local, IRI),
			Li = Li0
		).

	% annotations are not allowed when the version is known to be 1.1 or 1.2 basic
	check_annotations(Items, Ctx, Rest) :-
		(	annotation_item(Items),
			Ctx = ctx(_, _, _, Version, _),
			\+ annotation_version(Version) ->
			throw(rdf_syntax_error('annotations require RDF 1.2', Rest))
		;	memberchk(annotation(_), Items),
			memberchk(annotation_node_id(_), Items) ->
			throw(rdf_syntax_error('rdf:annotation and rdf:annotationNodeID are mutually exclusive', Rest))
		;	true
		).

	annotation_item(Items) :-
		member(annotation(_), Items),
		!.
	annotation_item(Items) :-
		memberchk(annotation_node_id(_), Items).

	annotation_version(none).
	annotation_version('1.2').

	has_element([e(_, _, _, _, _, _, _)| _]) :-
		!.
	has_element([_| Children]) :-
		has_element(Children).

	% resourcePropertyElt: a single node element
	resource_property_elt(Subject, Predicate, Items, Children, Rest, Config, Ctx, St0, St) :-
		allowed(Items, [id, annotation, annotation_node_id], Rest),
		node_elements(Children, Elements, Rest),
		(	Elements = [Child] ->
			true
		;	throw(rdf_syntax_error('a property element must contain exactly one node element', Rest))
		),
		node_element(Child, Config, Ctx, St0, St1, Object),
		emit_property(Subject, Predicate, Object, Items, Config, Ctx, Rest, St1, St).

	% literalPropertyElt: character data
	literal_property_elt(Subject, Predicate, Items, [text(Codes)], Rest, Config, Ctx, St0, St) :-
		allowed(Items, [id, annotation, annotation_node_id, datatype], Rest),
		Lexical = parsed_unicode(Codes),
		(	member(datatype(Reference), Items) ->
			resolve(Reference, Config, Ctx, Rest, iri(Datatype)),
			::make_literal(Lexical, Datatype, Config, Object, Rest, _)
		;	literal_term(Lexical, Config, Ctx, Rest, Object)
		),
		emit_property(Subject, Predicate, Object, Items, Config, Ctx, Rest, St0, St).

	% emptyPropertyElt
	empty_property_elt(Subject, Predicate, Items, Rest, Config, Ctx, St0, St) :-
		allowed(Items, [id, annotation, annotation_node_id, resource, node_id, datatype, prop], Rest),
		object_items(Items, ObjectItems),
		(	ObjectItems == [] ->
			literal_term('', Config, Ctx, Rest, Object),
			St1 = St0
		;	ObjectItems = [datatype(Reference)] ->
			resolve(Reference, Config, Ctx, Rest, iri(Datatype)),
			::make_literal('', Datatype, Config, Object, Rest, _),
			St1 = St0
		;	member(datatype(_), ObjectItems) ->
			throw(rdf_syntax_error('rdf:datatype cannot be combined with other attributes in an empty property element', Rest))
		;	member(resource(Reference), ObjectItems) ->
			(	member(node_id(_), ObjectItems) ->
				throw(rdf_syntax_error('rdf:resource and rdf:nodeID are mutually exclusive', Rest))
			;	resolve(Reference, Config, Ctx, Rest, Object),
				property_attributes(ObjectItems, Object, Config, Ctx, Rest, St0, St1)
			)
		;	member(node_id(Label), ObjectItems) ->
			node_id_term(Label, Config, Rest, St0, St2, Object),
			property_attributes(ObjectItems, Object, Config, Ctx, Rest, St2, St1)
		;	fresh(Config, St0, St2, Object),
			property_attributes(ObjectItems, Object, Config, Ctx, Rest, St2, St1)
		),
		emit_property(Subject, Predicate, Object, Items, Config, Ctx, Rest, St1, St).

	% the attributes that are not related to reification
	object_items([], []).
	object_items([Item| Items], ObjectItems) :-
		functor(Item, Kind, _),
		(	reification_kind(Kind) ->
			ObjectItems = ObjectItems1
		;	ObjectItems = [Item| ObjectItems1]
		),
		object_items(Items, ObjectItems1).

	reification_kind(id).
	reification_kind(annotation).
	reification_kind(annotation_node_id).

	% rdf:parseType property elements

	parse_type_property_elt('Resource', Subject, Predicate, Items, Element, Children, Config, Ctx, St0, St) :-
		!,
		Element = e(_, _, _, _, _, _, Rest),
		resource_parse_type(Subject, Predicate, Items, Children, Rest, Config, Ctx, St0, St).
	parse_type_property_elt('Collection', Subject, Predicate, Items, Element, Children, Config, Ctx, St0, St) :-
		!,
		Element = e(_, _, _, _, _, _, Rest),
		collection_parse_type(Subject, Predicate, Items, Children, Rest, Config, Ctx, St0, St).
	parse_type_property_elt('Triple', Subject, Predicate, Items, Element, Children, Config, Ctx, St0, St) :-
		!,
		Element = e(_, _, _, _, _, _, Rest),
		triple_parse_type(Subject, Predicate, Items, Children, Rest, Config, Ctx, St0, St).
	parse_type_property_elt(_, Subject, Predicate, Items, Element, _, Config, Ctx, St0, St) :-
		literal_parse_type(Subject, Predicate, Items, Element, Config, Ctx, St0, St).

	% the content is a list of property elements with a new blank node as the subject
	resource_parse_type(Subject, Predicate, Items, Children, Rest, Config, Ctx, St0, St) :-
		allowed(Items, [id, annotation, annotation_node_id, parse_type], Rest),
		fresh(Config, St0, St1, Object),
		emit_property(Subject, Predicate, Object, Items, Config, Ctx, Rest, St1, St2),
		property_elt_list(Children, Object, Rest, Config, Ctx, 1, _, St2, St).

	% rdf:parseType="Collection": the content is a list of node elements
	collection_parse_type(Subject, Predicate, Items, Children, Rest, Config, Ctx, St0, St) :-
		allowed(Items, [id, annotation, annotation_node_id, parse_type], Rest),
		node_elements(Children, Elements, Rest),
		item_subjects(Elements, Config, Ctx, St0, St1, Subjects),
		(	Subjects == [] ->
			emit_property(Subject, Predicate, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'), Items, Config, Ctx, Rest, St1, St)
		;	list_nodes(Subjects, Config, St1, St2, Nodes),
			Nodes = [First| _],
			emit_property(Subject, Predicate, First, Items, Config, Ctx, Rest, St2, St3),
			list_statements(Nodes, Subjects, St3, St)
		).

	item_subjects([], _, _, St, St, []).
	item_subjects([Element| Elements], Config, Ctx, St0, St, [Subject| Subjects]) :-
		node_element(Element, Config, Ctx, St0, St1, Subject),
		item_subjects(Elements, Config, Ctx, St1, St, Subjects).

	list_nodes([], _, St, St, []).
	list_nodes([_| Subjects], Config, St0, St, [Node| Nodes]) :-
		fresh(Config, St0, St1, Node),
		list_nodes(Subjects, Config, St1, St, Nodes).

	list_statements([Node], [Item], St0, St) :-
		!,
		emit(t(Node, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), Item), St0, St1),
		emit(t(Node, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')), St1, St).
	list_statements([Node, Next| Nodes], [Item| Items], St0, St) :-
		emit(t(Node, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), Item), St0, St1),
		emit(t(Node, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), Next), St1, St2),
		list_statements([Next| Nodes], Items, St2, St).

	% rdf:parseType="Triple" (RDF 1.2): the content is a node element describing a single triple, which is not asserted
	triple_parse_type(Subject, Predicate, Items, Children, Rest, Config, Ctx, St0, St) :-
		Ctx = ctx(_, _, _, Version, _),
		(	Version == none ->
			St = St0
		;	Version == '1.2' ->
			allowed(Items, [parse_type], Rest),
			node_elements(Children, Elements, Rest),
			(	Elements = [Child] ->
				true
			;	throw(rdf_syntax_error('a triple term must contain exactly one node element', Rest))
			),
			St0 = st(BN0, Out0, Ids0),
			node_element(Child, Config, Ctx, st(BN0, out(none, []), Ids0), st(BN1, out(none, Captured), Ids1), _),
			(	Captured = [t(S, P, O)] ->
				::make_triple_term(S, P, O, TripleTerm, Rest, _)
			;	throw(rdf_syntax_error('a triple term must contain exactly one triple', Rest))
			),
			emit(t(Subject, Predicate, TripleTerm), st(BN1, Out0, Ids1), St)
		;	throw(rdf_syntax_error('triple terms require RDF 1.2', Rest))
		).

	% rdf:parseType="Literal" and any other value: the content is an XML literal
	literal_parse_type(Subject, Predicate, Items, Element, Config, Ctx, St0, St) :-
		Element = e(_, _, _, _, _, Children, Rest),
		allowed(Items, [id, annotation, annotation_node_id, parse_type], Rest),
		canonical(Children, Codes),
		Lexical = parsed_unicode(Codes),
		::make_literal(Lexical, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#XMLLiteral', Config, Object, Rest, _),
		emit_property(Subject, Predicate, Object, Items, Config, Ctx, Rest, St0, St).

	% statements

	% the triple of a property element plus the reification and annotation statements
	emit_property(Subject, Predicate, Object, Items, Config, Ctx, Rest, St0, St) :-
		emit(t(Subject, Predicate, Object), St0, St1),
		(	member(id(ID), Items) ->
			id_iri(ID, Config, Ctx, Rest, St1, St2, Reifier),
			emit(t(Reifier, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#Statement')), St2, St3),
			emit(t(Reifier, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#subject'), Subject), St3, St4),
			emit(t(Reifier, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate'), Predicate), St4, St5),
			emit(t(Reifier, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#object'), Object), St5, St6)
		;	St6 = St1
		),
		(	member(annotation(Reference), Items) ->
			resolve(Reference, Config, Ctx, Rest, Annotation),
			annotate(Annotation, Subject, Predicate, Object, Rest, St6, St)
		;	member(annotation_node_id(Label), Items) ->
			node_id_term(Label, Config, Rest, St6, St7, Annotation),
			annotate(Annotation, Subject, Predicate, Object, Rest, St7, St)
		;	St = St6
		).

	annotate(Reifier, Subject, Predicate, Object, Rest, St0, St) :-
		::make_triple_term(Subject, Predicate, Object, TripleTerm, Rest, _),
		emit(t(Reifier, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), TripleTerm), St0, St).

	% property attributes
	property_attributes([], _, _, _, _, St, St).
	property_attributes([Item| Items], Subject, Config, Ctx, Rest, St0, St) :-
		(	Item = prop(IRI, Value) ->
			(	IRI == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#type' ->
				resolve(Value, Config, Ctx, Rest, Object)
			;	literal_term(Value, Config, Ctx, Rest, Object)
			),
			::make_iri(IRI, Config, Predicate, Rest, _),
			emit(t(Subject, Predicate, Object), St0, St1)
		;	St1 = St0
		),
		property_attributes(Items, Subject, Config, Ctx, Rest, St1, St).

	% a literal using the language and direction in scope
	literal_term(Lexical, Config, Ctx, Rest, Literal) :-
		Ctx = ctx(_, Language, Direction, _, _),
		(	Language == none ->
			::make_literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string', Config, Literal, Rest, _)
		;	Direction == none ->
			::make_lang_literal(Lexical, Language, Config, Literal, Rest, _)
		;	::make_dir_lang_literal(Lexical, Language, Direction, Config, Literal, Rest, _)
		).

	emit(Statement, st(BN, Out0, Ids), st(BN, Out, Ids)) :-
		::emit_statement(Statement, Out0, Out).

	fresh(Config, st(BN0, Out, Ids), st(BN, Out, Ids), Term) :-
		::fresh_bnode(Config, BN0, BN, Term).

	node_id_term(Label, Config, Rest, st(BN0, Out, Ids), st(BN, Out, Ids), Term) :-
		(	ncname(Label) ->
			::labeled_bnode(Label, Config, BN0, BN, Term)
		;	throw(rdf_syntax_error('invalid blank node identifier', Rest))
		).

	% IRI of an rdf:ID attribute, which must be unique for the document
	id_iri(ID, Config, Ctx, Rest, st(BN, Out, Ids0), st(BN, Out, Ids), Term) :-
		(	ncname(ID) ->
			true
		;	throw(rdf_syntax_error('invalid rdf:ID value', Rest))
		),
		atom_concat('#', ID, Reference),
		resolve(Reference, Config, Ctx, Rest, Term),
		Term = iri(IRI),
		(	dictionary_lookup(IRI, _, Ids0) ->
			throw(rdf_syntax_error('duplicate rdf:ID value', Rest))
		;	dictionary_insert(Ids0, IRI, true, Ids)
		).

	resolve(Reference, Config, ctx(Base, _, _, _, _), Rest, Term) :-
		resolve_iri(Reference, Config, Base, Rest, Term).

	resolve_iri(Reference, config(_, _, _, _, ValidateIRIs, _), Base, Rest, Term) :-
		(	ValidateIRIs == false ->
			(	Base \== none,
				catch(::native_iri_resolve(Base, Reference, Resolved), _, fail) ->
				Term = iri(Resolved)
			;	Term = iri(Reference)
			)
		;	::native_iri_valid(Reference) ->
			Term = iri(Reference)
		;	Base \== none,
			catch(::native_iri_resolve(Base, Reference, Resolved), _, fail) ->
			Term = iri(Resolved)
		;	throw(rdf_syntax_error('invalid IRI', Rest))
		).

	% element context: base IRI, language, direction, and version

	element_context(e(_, _, _, Attributes, _, _, Rest), Config, Ctx0, Ctx, St0, St) :-
		Ctx0 = ctx(Base0, Language0, Direction0, Version0, Fixed),
		(	find_attribute(Attributes, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#', version, VersionValue) ->
			(	known_version(VersionValue) ->
				true
			;	throw(rdf_syntax_error('unsupported RDF version', Rest))
			),
			St0 = st(BN, Out0, Ids),
			::emit_version(VersionValue, Out0, Out),
			St = st(BN, Out, Ids),
			(	Fixed == true ->
				Version = Version0
			;	Version = VersionValue
			)
		;	St = St0,
			Version = Version0
		),
		(	find_attribute(Attributes, 'http://www.w3.org/XML/1998/namespace', base, BaseValue) ->
			(	BaseValue == '' ->
				Base = Base0
			;	resolve_iri(BaseValue, Config, Base0, Rest, iri(Base))
			)
		;	Base = Base0
		),
		(	find_attribute(Attributes, 'http://www.w3.org/XML/1998/namespace', lang, LanguageValue) ->
			(	LanguageValue == '' ->
				Language = none
			;	Language = LanguageValue
			)
		;	Language = Language0
		),
		(	direction_version(Version),
			find_attribute(Attributes, 'http://www.w3.org/2005/11/its', dir, DirectionValue) ->
			(	DirectionValue == '' ->
				Direction = none
			;	direction_value(DirectionValue) ->
				Direction = DirectionValue
			;	throw(rdf_syntax_error('invalid initial text direction', Rest))
			)
		;	Direction = Direction0
		),
		Ctx = ctx(Base, Language, Direction, Version, Fixed).

	known_version('1.1').
	known_version('1.2').
	known_version('1.2-basic').

	direction_version('1.2').
	direction_version('1.2-basic').

	direction_value(ltr).
	direction_value(rtl).

	find_attribute(Attributes, Namespace, Local, Value) :-
		memberchk(a(_, Local, Namespace, Value), Attributes).

	% attributes

	classify_attributes([], _, [], _).
	classify_attributes([a(Prefix, Local, Namespace, Value)| Attributes], Ctx, Items, Rest) :-
		(	reserved_attribute(Prefix, Local, Namespace, Ctx) ->
			Items = Items1
		;	Namespace == '' ->
			throw(rdf_syntax_error('unqualified attributes are not allowed', Rest))
		;	Namespace == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#' ->
			(	forbidden_attribute_name(Local) ->
				throw(rdf_syntax_error('invalid RDF/XML attribute name', Rest))
			;	rdf_item(Local, Value, Item) ->
				Items = [Item| Items1]
			;	atom_concat(Namespace, Local, IRI),
				Items = [prop(IRI, Value)| Items1]
			)
		;	atom_concat(Namespace, Local, IRI),
			Items = [prop(IRI, Value)| Items1]
		),
		classify_attributes(Attributes, Ctx, Items1, Rest).

	% attributes removed from the property attributes
	reserved_attribute(Prefix, Local, _, _) :-
		reserved_name(Prefix, Local),
		!.
	reserved_attribute(_, version, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#', _) :-
		!.
	reserved_attribute(_, Local, 'http://www.w3.org/2005/11/its', ctx(_, _, _, Version, _)) :-
		direction_version(Version),
		its_name(Local).

	its_name(dir).
	its_name(version).

	% names beginning with "xml" (in any case) are reserved
	reserved_name(Prefix, Local) :-
		(	Prefix == '' ->
			xml_name(Local)
		;	xml_name(Prefix)
		).

	xml_name(Atom) :-
		atom_codes(Atom, [C1, C2, C3| _]),
		xml_letter(C1, 0'x),
		xml_letter(C2, 0'm),
		xml_letter(C3, 0'l).

	xml_letter(Code, Lowercase) :-
		Code =:= Lowercase,
		!.
	xml_letter(Code, Lowercase) :-
		Code =:= Lowercase - 32.

	rdf_item('ID', Value, id(Value)).
	rdf_item(nodeID, Value, node_id(Value)).
	rdf_item(about, Value, about(Value)).
	rdf_item(resource, Value, resource(Value)).
	rdf_item(datatype, Value, datatype(Value)).
	rdf_item(parseType, Value, parse_type(Value)).
	rdf_item(annotation, Value, annotation(Value)).
	rdf_item(annotationNodeID, Value, annotation_node_id(Value)).

	% names from the RDF vocabulary that are not allowed as property attributes
	forbidden_attribute_name('RDF').
	forbidden_attribute_name('Description').
	forbidden_attribute_name(li).
	forbidden_attribute_name(aboutEach).
	forbidden_attribute_name(aboutEachPrefix).
	forbidden_attribute_name(bagID).

	forbidden_node_name('RDF').
	forbidden_node_name('ID').
	forbidden_node_name(about).
	forbidden_node_name(parseType).
	forbidden_node_name(resource).
	forbidden_node_name(nodeID).
	forbidden_node_name(datatype).
	forbidden_node_name(version).
	forbidden_node_name(annotation).
	forbidden_node_name(annotationNodeID).
	forbidden_node_name(li).
	forbidden_node_name(aboutEach).
	forbidden_node_name(aboutEachPrefix).
	forbidden_node_name(bagID).

	forbidden_property_name('RDF').
	forbidden_property_name('ID').
	forbidden_property_name(about).
	forbidden_property_name(parseType).
	forbidden_property_name(resource).
	forbidden_property_name(nodeID).
	forbidden_property_name(datatype).
	forbidden_property_name(version).
	forbidden_property_name(annotation).
	forbidden_property_name(annotationNodeID).
	forbidden_property_name('Description').
	forbidden_property_name(aboutEach).
	forbidden_property_name(aboutEachPrefix).
	forbidden_property_name(bagID).

	allowed([], _, _).
	allowed([Item| Items], Kinds, Rest) :-
		functor(Item, Kind, _),
		(	member(Kind, Kinds) ->
			true
		;	throw(rdf_syntax_error('invalid attribute', Rest))
		),
		allowed(Items, Kinds, Rest).

	rdf_name(Namespace, Local, Local) :-
		Namespace == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#'.

	% content

	% comments and processing instructions are removed and adjacent text is merged
	normalize_children(Children0, Children) :-
		drop_markup(Children0, Children1),
		merge_text(Children1, Children).

	drop_markup([], []).
	drop_markup([Child| Children0], Children) :-
		(	markup(Child) ->
			Children = Children1
		;	Children = [Child| Children1]
		),
		drop_markup(Children0, Children1).

	markup(comment(_)).
	markup(pi(_, _)).

	merge_text([], []).
	merge_text([Child| Children0], Children) :-
		(	Child = text(Codes0),
			Children0 = [text(Codes1)| Children1] ->
			append(Codes0, Codes1, Codes),
			merge_text([text(Codes)| Children1], Children)
		;	Children = [Child| Children2],
			merge_text(Children0, Children2)
		).

	whitespace([]).
	whitespace([Code| Codes]) :-
		xml_space(Code),
		whitespace(Codes).

	xml_space(32).
	xml_space(9).
	xml_space(10).
	xml_space(13).

	% NCName
	ncname(Atom) :-
		atom_codes(Atom, [Code| Codes]),
		pn_chars_u(Code),
		ncname_rest(Codes).

	ncname_rest([]).
	ncname_rest([Code| Codes]) :-
		ncname_char(Code),
		ncname_rest(Codes).

	ncname_char(0'.) :-
		!.
	ncname_char(Code) :-
		pn_chars(Code).

:- end_category.
