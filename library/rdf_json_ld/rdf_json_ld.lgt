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


:- object(rdf_json_ld(_Representation_),
	imports((rdf_parser_common(_Representation_), rdf_serializer_common(_Representation_)))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'JSON-LD 1.1 to RDF parser and RDF to JSON-LD serializer implementing the "Deserialize JSON-LD to RDF" (toRDF) and "Serialize RDF as JSON-LD" (fromRDF) algorithms of the JSON-LD 1.1 API specification on top of the ``json_ld`` library. Statements are quads ``q(Subject, Predicate, Object, Graph)`` where the graph is ``default`` for the default graph.',
		remarks is [
			'Protocols' - 'Implements the ``rdf_parser_protocol`` and ``rdf_serializer_protocol`` protocols.',
			'Parser' - 'The JSON-LD document is parsed using the ``json_ld::parse/2`` predicate and expanded and flattened using the ``json_ld::flatten/4`` predicate. The statements are generated from the node objects of the flattened document. The ``base/1``, ``processing_mode/1``, ``document_loader/1``, and ``expand_context/1`` options are passed to the ``json_ld`` library, which resolves relative IRIs and remote contexts. Statements with IRIs that are still relative are dropped. Named graphs are reported to handlers using the ``graph/1`` event.',
			'Serializer' - 'The statements are converted into an expanded JSON-LD document that is written using the ``json_ld`` library. Triple terms cannot be represented in JSON-LD and are rejected. Lists are detected as in the specification: well-formed ``rdf:first`` and ``rdf:rest`` chains of blank nodes referenced once and ending in ``rdf:nil``. All the ``rdf:nil`` objects are converted to empty lists or to the list they terminate. The ``base/1`` serializer option is passed to ``json_ld::compact/4`` (used only when the ``context/1`` option is given) and the ``prefixes/1``, ``pretty/1``, and ``directive_style/1`` options are ignored.',
			'Option rdf_direction(Direction)' - 'Parsing and serializing of the base direction of strings. Valid values are ``none`` (default; as specified by the JSON-LD 1.1 API, the direction of a value object is ignored when parsing; when serializing, ``dir_lang_literal/3`` terms are converted to value objects with ``@language`` and ``@direction``), ``rdf_1_2`` (when parsing, a value object with both ``@language`` and ``@direction`` is converted to a ``dir_lang_literal/3`` term; the direction of a value object with no language is ignored as there is no RDF 1.2 representation for it), ``i18n_datatype`` (typed literals with a datatype IRI ``https://www.w3.org/ns/i18n#Language_Direction``), and ``compound_literal`` (blank nodes with ``rdf:value``, ``rdf:language``, and ``rdf:direction`` properties).',
			'Option processing_mode(Mode)' - 'Parsing and serializing option. Valid values are ``''1.1''`` (default) and ``''1.0''``. Passed to the ``json_ld`` library.',
			'Option document_loader(Loader)' - 'Parsing and serializing option. Used by the ``json_ld`` library to load remote contexts: ``default`` (default) or an object implementing a ``load(URL, Document)`` or ``load(URL, Document, Metadata)`` predicate. Passed to the ``json_ld`` library.',
			'Option expand_context(Context)' - 'Parsing option. Context applied before the context of the document being parsed. Passed to the ``json_ld`` library.',
			'Option produce_generalized_rdf(Boolean)' - 'Parsing option. When ``false`` (default), statements with blank node predicates are dropped. When ``true``, they are returned as they are, although not well-formed RDF.',
			'Option use_native_types(Boolean)' - 'Serializing option. When ``true``, ``xsd:boolean``, ``xsd:integer``, and ``xsd:double`` literals with a valid lexical form are converted into JSON native values. The default is ``false``.',
			'Option use_rdf_type(Boolean)' - 'Serializing option. When ``true``, ``rdf:type`` triples are converted into ordinary properties instead of ``@type`` entries. The default is ``false``.',
			'Option context(Context)' - 'Serializing option. The JSON-LD context (a term as returned by ``json_ld::parse/2``, with or without the ``@context`` key) used to compact the generated expanded document with the ``json_ld::compact/4`` predicate (which adds the ``@context`` entry and handles ``@graph``); the context can also be a remote context IRI. By default, the expanded document is written.',
			'Option ordered(Boolean)' - 'Serializing option. When ``true`` (default), the node objects, the properties, and the types are sorted by IRI or blank node label. Otherwise, they are in order of first occurrence in the statements.',
			'Numbers' - 'Prolog integers are converted to ``xsd:integer`` literals and Prolog floats to ``xsd:double`` literals in canonical form (e.g. ``1.0E0``). Integers with an absolute value greater than or equal to 10^21 are also converted to ``xsd:double`` literals. This differs from JavaScript-based processors, where ``1.0`` and ``1`` are the same number.',
			'JSON literals' - 'The lexical form of ``@json`` values is generated using the ``json::generate_canonical/2`` predicate, which implements the JSON Canonicalization Scheme (RFC 8785).',
			'JSON-LD terms' - 'JSON-LD terms use curly objects and ``Key-Value`` pairs. Data strings use the selected representation.'
		],
		see_also is [json_ld, json, rdf_canonicalization, n_quads, trig, rdf_parser_protocol, rdf_serializer_protocol]
	]).

	:- uses(avltree, [
		insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3, new/1 as dictionary_new/1
	]).

	:- uses(iri(atom), [
		valid/1 as iri_valid/1
	]).

	:- uses(json, [
		generate_canonical/2 as json_generate_canonical/2
	]).

	:- uses(json_ld(_Representation_), [
		compact/4 as json_ld_compact/4, flatten/4 as json_ld_flatten/4, generate/2 as json_ld_generate/2,
		parse/2 as json_ld_parse/2
	]).

	:- uses(list, [
		append/3, member/2, reverse/2
	]).

	:- uses(xsd_datatypes(_Representation_), [
		lexical/3 as xsd_lexical/3, value/3 as xsd_value/3
	]).

	syntax(json_ld).

	% options

	default_option(rdf_direction(none)).
	default_option(produce_generalized_rdf(false)).
	default_option(use_native_types(false)).
	default_option(use_rdf_type(false)).
	default_option(ordered(true)).
	default_option(processing_mode('1.1')).
	default_option(document_loader(default)).
	default_option(Option) :-
		^^default_option(Option).

	valid_option(rdf_direction(Direction)) :-
		once((Direction == none; Direction == rdf_1_2; Direction == i18n_datatype; Direction == compound_literal)).
	valid_option(produce_generalized_rdf(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(use_native_types(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(use_rdf_type(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(ordered(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(processing_mode(Mode)) :-
		once((Mode == '1.0'; Mode == '1.1')).
	valid_option(document_loader(Loader)) :-
		callable(Loader).
	valid_option(expand_context(Context)) :-
		nonvar(Context),
		ground(Context).
	valid_option(context(Context)) :-
		nonvar(Context),
		ground(Context).
	valid_option(Option) :-
		^^valid_option(Option).

	% vocabulary

	rdf_iri(type, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#type').
	rdf_iri(first, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#first').
	rdf_iri(rest, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#rest').
	rdf_iri(nil, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#nil').
	rdf_iri(list, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#List').
	rdf_iri(json, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON').
	rdf_iri(value, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#value').
	rdf_iri(language, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#language').
	rdf_iri(direction, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#direction').
	rdf_iri(string, 'http://www.w3.org/2001/XMLSchema#string').
	rdf_iri(boolean, 'http://www.w3.org/2001/XMLSchema#boolean').
	rdf_iri(integer, 'http://www.w3.org/2001/XMLSchema#integer').
	rdf_iri(double, 'http://www.w3.org/2001/XMLSchema#double').

	rdf_term(Name, iri(IRI)) :-
		rdf_iri(Name, IRI).

	i18n_namespace('https://www.w3.org/ns/i18n#').

	% JSON-LD terms (objects are curly terms with Key-Value pairs)

	object_pairs({}, []).
	object_pairs({Pairs}, List) :-
		conjunction_list(Pairs, List).

	conjunction_list((Pair, Pairs), [Pair| List]) :-
		!,
		conjunction_list(Pairs, List).
	conjunction_list(Pair, [Pair]).

	pairs_object([], {}) :-
		!.
	pairs_object(Pairs, {Conjunction}) :-
		list_conjunction(Pairs, Conjunction).

	list_conjunction([Pair], Pair) :-
		!.
	list_conjunction([Pair| Pairs], (Pair, Conjunction)) :-
		list_conjunction(Pairs, Conjunction).

	value_list(Value, List) :-
		(	(	Value == []
			;	Value = [_| _]
			) ->
			List = Value
		;	List = [Value]
		).

	% parsing: the toRDF algorithm applied to the flattened document

	parse_document(Codes, Config, Options, Out0, Out) :-
		^^option(rdf_direction(Direction), Options),
		^^option(produce_generalized_rdf(Generalized), Options),
		Config = config(_, Base, _, _, ValidateIRIs, _),
		processor_options(Base, Options, ProcessorOptions),
		document_term(Codes, ProcessorOptions, Document),
		^^new_bnode_state(BN0),
		reserve_labels(Document, Config, BN0, BN),
		value_list(Document, Nodes),
		Env = env(Config, ValidateIRIs, Generalized, Direction),
		graph_nodes(Nodes, default, Env, st(BN, []), st(_, Reversed)),
		reverse(Reversed, Items),
		emit_items(Items, Out0, Out).

	% options of the json_ld library predicates
	processor_options(Base, Options, [processing_mode(Mode), document_loader(Loader)| Rest]) :-
		^^option(processing_mode(Mode), Options),
		^^option(document_loader(Loader), Options),
		(	Base == none ->
			Rest = Rest1
		;	Rest = [base(Base)| Rest1]
		),
		(	^^option(expand_context(Context), Options, expand_context(none)),
			Context \== none ->
			Rest1 = [expand_context(Context)]
		;	Rest1 = []
		).

	document_term(Codes, ProcessorOptions, Flattened) :-
		(	_Representation_ \== atom,
			current_logtalk_flag(unicode, unsupported) ->
			(	utf_8_character_set::bytes_to_codes(Codes, JSONCodes) ->
				true
			;	throw(rdf_syntax_error('invalid UTF-8', Codes))
			)
		;	JSONCodes = Codes
		),
		catch(
			json_ld_parse(codes(JSONCodes), Document),
			error(domain_error(json, _), _),
			throw(rdf_syntax_error('invalid JSON', Codes))
		),
		(	catch(
				flattened_document(Document, ProcessorOptions, Flattened),
				error(Error, _),
				document_error(Error, Codes)
			) ->
			true
		;	document_error(none, Codes)
		).

	flattened_document(Document, ProcessorOptions, Flattened) :-
		json_ld_flatten(Document, @null, Flattened, ProcessorOptions).

	document_error(Error, Codes) :-
		(	(	Error = resource_error(_)
			;	Error = system_error(_)
			) ->
			throw(error(Error, _))
		;	throw(rdf_syntax_error('invalid JSON-LD document', Codes))
		).

	% the blank node labels of the document are mapped first, which means that
	% generated labels never clash with the labels of the document
	reserve_labels(Term, Config, BN0, BN) :-
		(	atom(Term) ->
			(	sub_atom(Term, 0, 2, _, '_:') ->
				sub_atom(Term, 2, _, 0, Label),
				^^labeled_bnode(Label, Config, BN0, BN, _)
			;	BN = BN0
			)
		;	compound(Term) ->
			Term =.. [_| Arguments],
			reserve_labels_list(Arguments, Config, BN0, BN)
		;	BN = BN0
		).

	reserve_labels_list([], _, BN, BN).
	reserve_labels_list([Term| Terms], Config, BN0, BN) :-
		reserve_labels(Term, Config, BN0, BN1),
		reserve_labels_list(Terms, Config, BN1, BN).

	emit_items([], Out, Out).
	emit_items([Item| Items], Out0, Out) :-
		(	Item = graph(Name) ->
			emit_graph(Name, Out0, Out1)
		;	^^emit_statement(Item, Out0, Out1)
		),
		emit_items(Items, Out1, Out).

	emit_graph(Name, Out, Out) :-
		Out = out(Handler, _),
		(	Handler == none ->
			true
		;	catch(Handler::graph(Name), error(existence_error(_, _), _), true) ->
			true
		;	true
		).

	% the state is st(BlankNodeState, ReversedItems) where the items are quads and graph(Name) markers

	push(Item, st(BN, Items), st(BN, [Item| Items])).

	new_bnode(env(Config, _, _, _), st(BN0, Items), st(BN, Items), Term) :-
		^^fresh_bnode(Config, BN0, BN, Term).

	label_term(Label, env(Config, _, _, _), st(BN0, Items), st(BN, Items), Term) :-
		Config = config(_, _, _, Labels, _, _),
		(	Labels == keep ->
			catch(rdf::new_bnode(Label, _), _, fail)
		;	true
		),
		^^labeled_bnode(Label, Config, BN0, BN, Term).

	graph_nodes([], _, _, St, St).
	graph_nodes([Node| Nodes], Graph, Env, St0, St) :-
		(	node_quads(Node, Graph, Env, St0, St1, _) ->
			true
		;	St1 = St0
		),
		graph_nodes(Nodes, Graph, Env, St1, St).

	% fails without changing the state when the subject is not well-formed
	node_quads(Node, Graph, Env, St0, St, Subject) :-
		object_pairs(Node, Pairs),
		(	member('@id'-Id, Pairs) ->
			id_term(Id, Env, St0, St1, Subject)
		;	new_bnode(Env, St0, St1, Subject)
		),
		pairs_quads(Pairs, Subject, Graph, Env, St1, St).

	pairs_quads([], _, _, _, St, St).
	pairs_quads([Key-Value| Pairs], Subject, Graph, Env, St0, St) :-
		pair_quads(Key, Value, Subject, Graph, Env, St0, St1),
		pairs_quads(Pairs, Subject, Graph, Env, St1, St).

	pair_quads('@id', _, _, _, _, St, St) :-
		!.
	pair_quads('@type', Types, Subject, Graph, Env, St0, St) :-
		!,
		value_list(Types, List),
		rdf_term(type, Type),
		types_quads(List, Subject, Type, Graph, Env, St0, St).
	pair_quads('@graph', Nodes, Subject, _, Env, St0, St) :-
		!,
		push(graph(Subject), St0, St1),
		value_list(Nodes, List),
		graph_nodes(List, Subject, Env, St1, St).
	pair_quads(Key, Values, Subject, Graph, Env, St0, St) :-
		(	sub_atom(Key, 0, 1, _, '@') ->
			St = St0
		;	property_term(Key, Env, St0, St1, Predicate) ->
			value_list(Values, List),
			items_quads(List, Subject, Predicate, Graph, Env, St1, St)
		;	St = St0
		).

	types_quads([], _, _, _, _, St, St).
	types_quads([Type| Types], Subject, Predicate, Graph, Env, St0, St) :-
		(	id_term(Type, Env, St0, St1, Object) ->
			push(q(Subject, Predicate, Object, Graph), St1, St2)
		;	St2 = St0
		),
		types_quads(Types, Subject, Predicate, Graph, Env, St2, St).

	property_term(Key, Env, St0, St, Predicate) :-
		(	sub_atom(Key, 0, 2, _, '_:') ->
			Env = env(_, _, true, _),
			sub_atom(Key, 2, _, 0, Label),
			label_term(Label, Env, St0, St, Predicate)
		;	absolute_iri(Key, Env, IRI),
			Predicate = iri(IRI),
			St = St0
		).

	items_quads([], _, _, _, _, St, St).
	items_quads([Item| Items], Subject, Predicate, Graph, Env, St0, St) :-
		St0 = st(BN, Quads),
		(	item_object(Item, Graph, Env, st(BN, [q(Subject, Predicate, Object, Graph)| Quads]), St1, Object) ->
			true
		;	St1 = St0
		),
		items_quads(Items, Subject, Predicate, Graph, Env, St1, St).

	% the term of the object of a statement; the statements for the lists and the compound literals
	% are added to the state; fails for objects that must be ignored
	item_object(Item, Graph, Env, St0, St, Term) :-
		object_pairs(Item, Pairs),
		(	member('@list'-List, Pairs) ->
			list_term(List, Graph, Env, St0, St, Term)
		;	member('@value'-Value, Pairs) ->
			value_term(Value, Pairs, Graph, Env, St0, St, Term)
		;	Pairs = ['@id'-Id],
			id_term(Id, Env, St0, St, Term)
		).

	list_term(Value, Graph, Env, St0, St, Term) :-
		value_list(Value, Items),
		(	Items == [] ->
			rdf_term(nil, Term),
			St = St0
		;	new_bnode(Env, St0, St1, Term),
			list_cells(Items, Term, Graph, Env, St1, St)
		).

	list_cells([Item| Items], Cell, Graph, Env, St0, St) :-
		rdf_term(first, First),
		rdf_term(rest, Rest),
		St0 = st(BN, Quads),
		(	item_object(Item, Graph, Env, st(BN, [q(Cell, First, Object, Graph)| Quads]), St1, Object) ->
			true
		;	St1 = St0
		),
		(	Items == [] ->
			rdf_term(nil, Next),
			St2 = St1
		;	new_bnode(Env, St1, St2, Next)
		),
		push(q(Cell, Rest, Next, Graph), St2, St3),
		(	Items == [] ->
			St = St3
		;	list_cells(Items, Next, Graph, Env, St3, St)
		).

	id_term(Id, Env, St0, St, Term) :-
		atom(Id),
		(	sub_atom(Id, 0, 2, _, '_:') ->
			sub_atom(Id, 2, _, 0, Label),
			label_term(Label, Env, St0, St, Term)
		;	absolute_iri(Id, Env, IRI),
			Term = iri(IRI),
			St = St0
		).

	absolute_iri(IRI, env(_, ValidateIRIs, _, _), IRI) :-
		atom(IRI),
		(	ValidateIRIs == true ->
			iri_valid(IRI)
		;	once((sub_atom(IRI, Before, _, _, ':'), Before > 0))
		).

	value_term(Value, Pairs, Graph, Env, St0, St, Term) :-
		(	member('@type'-Type0, Pairs) ->
			single_type(Type0, Type)
		;	Type = none
		),
		(	member('@language'-Language, Pairs) ->
			true
		;	Language = none
		),
		(	member('@direction'-Direction, Pairs) ->
			true
		;	Direction = none
		),
		value_term(Type, Value, Language, Direction, Graph, Env, St0, St, Term).

	single_type([Type], Type) :-
		!.
	single_type(Type, Type) :-
		atom(Type).

	value_term('@json', Value, _, _, _, _, St, St, literal(Lexical, JSON)) :-
		!,
		json_lexical(Value, JSONLexical),
		represent_lexical(JSONLexical, Lexical),
		rdf_iri(json, JSON).
	value_term(Type, Value, Language, Direction, Graph, Env, St0, St, Term) :-
		(	Type == none ->
			Datatype = none
		;	absolute_iri(Type, Env, Datatype)
		),
		literal_parts(Value, Datatype, Language, Lexical, Resolved),
		string_value(Value, Language),
		Env = env(_, _, _, RdfDirection),
		(	Direction == none ->
			plain_term(Lexical, Resolved, Language, St0, St, Term)
		;	direction_term(RdfDirection, Lexical, Resolved, Language, Direction, Graph, Env, St0, St, Term)
		).

	% a language tag is only valid for strings
	string_value(Value, Language) :-
		(	Language == none ->
			true
		;	json_string(Value)
		).

	json_string(Value) :-
		atom(Value).
	json_string(codes(_)).
	json_string(chars(_)).

	plain_term(Lexical, Datatype, Language, St, St, Term) :-
		represent_lexical(Lexical, Text),
		(	Language == none ->
			catch(rdf(_Representation_)::new_literal(Text, Datatype, Term), error(_, _), fail)
		;	catch(rdf(_Representation_)::new_lang_literal(Text, Language, Term), error(_, _), fail)
		).

	direction_term(none, Lexical, Datatype, Language, _, _, _, St, St, Term) :-
		plain_term(Lexical, Datatype, Language, St, St, Term).
	direction_term(rdf_1_2, Lexical, Datatype, Language, Direction, _, _, St, St, Term) :-
		represent_lexical(Lexical, Text),
		(	Language == none ->
			catch(rdf(_Representation_)::new_literal(Text, Datatype, Term), error(_, _), fail)
		;	catch(rdf(_Representation_)::new_dir_lang_literal(Text, Language, Direction, Term), error(_, _), fail)
		).
	direction_term(i18n_datatype, Lexical, _, Language, Direction, _, _, St, St, Term) :-
		(	Language == none ->
			LowerLanguage = ''
		;	lowercase_atom(Language, LowerLanguage)
		),
		i18n_namespace(Namespace),
		atom_concat(Namespace, LowerLanguage, Prefix),
		atom_concat(Prefix, '_', Prefix1),
		atom_concat(Prefix1, Direction, Datatype),
		represent_lexical(Lexical, Text),
		catch(rdf(_Representation_)::new_literal(Text, Datatype, Term), error(_, _), fail).
	direction_term(compound_literal, Lexical, Datatype, Language, Direction, Graph, Env, St0, St, Term) :-
		new_bnode(Env, St0, St1, Term),
		rdf_term(string, String),
		String = iri(StringIRI),
		rdf_term(value, Value),
		rdf_term(direction, DirectionProperty),
		(	Datatype == none ->
			ValueDatatype = StringIRI
		;	ValueDatatype = Datatype
		),
		represent_lexical(Lexical, Text),
		represent_lexical(Direction, DirectionText),
		catch(rdf(_Representation_)::new_literal(Text, ValueDatatype, ValueLiteral), error(_, _), fail),
		catch(rdf(_Representation_)::new_literal(DirectionText, StringIRI, DirectionLiteral), error(_, _), fail),
		push(q(Term, Value, ValueLiteral, Graph), St1, St2),
		(	Language == none ->
			St3 = St2
		;	rdf_term(language, LanguageProperty),
			lowercase_atom(Language, LowerLanguage),
			represent_lexical(LowerLanguage, LanguageText),
			catch(rdf(_Representation_)::new_literal(LanguageText, StringIRI, LanguageLiteral), error(_, _), fail),
			push(q(Term, LanguageProperty, LanguageLiteral, Graph), St2, St3)
		),
		push(q(Term, DirectionProperty, DirectionLiteral, Graph), St3, St).

	lowercase_atom(Atom, Lowercase) :-
		atom_codes(Atom, Codes),
		lowercase_codes(Codes, LowercaseCodes),
		atom_codes(Lowercase, LowercaseCodes).

	lowercase_codes([], []).
	lowercase_codes([Code| Codes], [Lowercase| Lowercases]) :-
		(	0'A =< Code, Code =< 0'Z ->
			Lowercase is Code + 32
		;	Lowercase = Code
		),
		lowercase_codes(Codes, Lowercases).

	% lexical form and datatype of a scalar value
	literal_parts(Value, Datatype, Language, Lexical, Resolved) :-
		(	Value == @(true) ->
			Lexical = true,
			default_datatype(Datatype, boolean, Resolved)
		;	Value == @(false) ->
			Lexical = false,
			default_datatype(Datatype, boolean, Resolved)
		;	number(Value) ->
			rdf_iri(double, Double),
			Float is float(Value),
			(	(	Datatype == Double
				;	abs(Float) >= 1.0e21
				;	float(Value),
					\+ integral_float(Float)
				) ->
				double_lexical(Float, Lexical),
				default_datatype(Datatype, double, Resolved)
			;	(	integer(Value) ->
					Integer = Value
				;	Integer is truncate(Float)
				),
				number_codes(Integer, Codes),
				atom_codes(Lexical, Codes),
				default_datatype(Datatype, integer, Resolved)
			)
		;	json_string(Value),
			Lexical = Value,
			(	Language \== none ->
				Resolved = none
			;	default_datatype(Datatype, string, Resolved)
			)
		).

	represent_lexical(codes(Codes), Text) :-
		!,
		rdf_text(_Representation_)::from_codes(Codes, Text).
	represent_lexical(chars(Chars), Text) :-
		!,
		rdf_text(chars)::to_codes(Chars, Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).
	represent_lexical(Text, Text) :-
		rdf_text(_Representation_)::valid(Text),
		!.
	represent_lexical(Atom, Text) :-
		atom(Atom),
		atom_codes(Atom, Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).

	integral_float(Float) :-
		Integer is truncate(Float),
		Integer =:= Float.

	default_datatype(Datatype, Default, Resolved) :-
		(	Datatype == none ->
			rdf_iri(Default, Resolved)
		;	Resolved = Datatype
		).

	double_lexical(Float, Lexical) :-
		(	Float =:= 0,
			number_codes(Float, [0'-| _]) ->
			Value = negative_zero
		;	Value = Float
		),
		xsd_lexical(double, Value, Lexical).

	% JSON literals: lexical form given by the JSON Canonicalization Scheme (RFC 8785)
	json_lexical(Value, Lexical) :-
		(	_Representation_ == atom ->
			json_generate_canonical(atom(Lexical), Value)
		;	json_generate_canonical(codes(Codes), Value),
			rdf_text(_Representation_)::from_codes(Codes, Lexical)
		).

	% serializing: the fromRDF algorithm followed by the optional compaction

	normalize_statement(Statement, Statement) :-
		Statement = json_ld_options(_, _, _, _, _, _),
		!.
	normalize_statement(Statement, Quad) :-
		(	Statement = t(Subject, Predicate, Object) ->
			Quad = q(Subject, Predicate, Object, default)
		;	Quad = Statement
		),
		Quad = q(_, _, Object, _),
		functor(Object, Functor, _),
		Functor \== triple_term,
		rdf(_Representation_)::well_formed_quad(Quad).

	serialize(Sink, Statements) :-
		serialize(Sink, Statements, []).

	serialize(Sink, Statements, Options) :-
		context(Context),
		type::check(list, Statements, Context),
		^^check_options(Options),
		^^merge_options(Options, Merged),
		^^option(use_native_types(Native), Merged),
		^^option(use_rdf_type(RdfType), Merged),
		^^option(ordered(Ordered), Merged),
		^^option(rdf_direction(Direction), Merged),
		^^option(context(JSONLDContext), Merged, context(none)),
		^^option(base(Base), Merged, base(none)),
		processor_options(Base, Merged, ProcessorOptions),
		^^serialize(Sink, [json_ld_options(Native, RdfType, Ordered, Direction, JSONLDContext, ProcessorOptions)| Statements], Options).

	document_codes(Statements, _, Codes) :-
		split_options(Statements, Options, Quads),
		from_rdf(Quads, Options, Expanded),
		output_term(Expanded, Options, Term),
		json_ld_generate(codes(JSONCodes), Term),
		(	_Representation_ \== atom,
			current_logtalk_flag(unicode, unsupported) ->
			utf_8_character_set::codes_to_bytes(JSONCodes, Codes)
		;	Codes = JSONCodes
		).

	split_options([], json_ld_options(false, false, true, none, none, []), []).
	split_options([Statement| Statements], Options, Quads) :-
		(	Statement = json_ld_options(_, _, _, _, _, _) ->
			Options = Statement,
			Quads = Quads1,
			split_options(Statements, _, Quads1)
		;	Quads = [Statement| Quads1],
			split_options(Statements, Options, Quads1)
		).

	output_term(Expanded, json_ld_options(_, _, _, _, Context, ProcessorOptions), Term) :-
		(	Context == none ->
			Term = Expanded
		;	json_ld_compact(Expanded, Context, Term, ProcessorOptions)
		).

	% the fromRDF algorithm; nodes are node(Types, Properties) terms and the graphs are graph(Name, Nodes, NodesDictionary, NilUsages) terms

	from_rdf(Quads, json_ld_options(Native, RdfType, Ordered, Direction, _, _), Expanded) :-
		dictionary_new(Seen),
		unique_quads(Quads, Seen, Unique),
		quad_graphs(Unique, Groups),
		reference_table(Unique, RdfType, References),
		graph_infos(Groups, RdfType, Infos),
		dictionary_new(Heads0),
		dictionary_new(Removed0),
		collect_heads(Infos, References, Direction, Heads0, Heads, Removed0, Removed),
		Env = fenv(Native, Direction, Heads),
		graph_entries(Infos, Removed, Env, Ordered, Entries),
		default_entries(Entries, Ordered, Expanded).

	unique_quads([], _, []).
	unique_quads([Quad| Quads], Seen0, Unique) :-
		(	dictionary_lookup(Quad, _, Seen0) ->
			Seen = Seen0,
			Unique = Unique1
		;	dictionary_insert(Seen0, Quad, true, Seen),
			Unique = [Quad| Unique1]
		),
		unique_quads(Quads, Seen, Unique1).

	% groups pairs by key keeping the order of first occurrence of the keys and of the values
	group_pairs(Pairs, Groups) :-
		dictionary_new(Dictionary0),
		group_pairs(Pairs, Dictionary0, [], Dictionary, Keys0),
		reverse(Keys0, Keys),
		group_values(Keys, Dictionary, Groups).

	group_pairs([], Dictionary, Keys, Dictionary, Keys).
	group_pairs([Key-Value| Pairs], Dictionary0, Keys0, Dictionary, Keys) :-
		(	dictionary_lookup(Key, Values, Dictionary0) ->
			dictionary_insert(Dictionary0, Key, [Value| Values], Dictionary1),
			Keys1 = Keys0
		;	dictionary_insert(Dictionary0, Key, [Value], Dictionary1),
			Keys1 = [Key| Keys0]
		),
		group_pairs(Pairs, Dictionary1, Keys1, Dictionary, Keys).

	group_values([], _, []).
	group_values([Key| Keys], Dictionary, [Key-Values| Groups]) :-
		dictionary_lookup(Key, Reversed, Dictionary),
		reverse(Reversed, Values),
		group_values(Keys, Dictionary, Groups).

	quad_graphs(Quads, Groups) :-
		quad_pairs(Quads, Pairs),
		group_pairs(Pairs, Groups).

	quad_pairs([], []).
	quad_pairs([q(Subject, Predicate, Object, Graph)| Quads], [Graph-t(Subject, Predicate, Object)| Pairs]) :-
		quad_pairs(Quads, Pairs).

	% rdf:type triples with an IRI or blank node object are converted to @type entries
	type_triple(Predicate, Object, RdfType) :-
		RdfType == false,
		rdf_term(type, Predicate),
		(	Object = iri(_)
		;	Object = bnode(_)
		),
		!.

	% blank nodes referenced exactly once (in a given graph, subject, and property) can be list nodes
	reference_table(Quads, RdfType, References) :-
		dictionary_new(References0),
		reference_table(Quads, RdfType, References0, References).

	reference_table([], _, References, References).
	reference_table([q(Subject, Predicate, Object, Graph)| Quads], RdfType, References0, References) :-
		(	Object = bnode(_),
			\+ type_triple(Predicate, Object, RdfType) ->
			(	dictionary_lookup(Object, _, References0) ->
				dictionary_insert(References0, Object, many, References1)
			;	dictionary_insert(References0, Object, once(Graph, Subject, Predicate), References1)
			)
		;	References1 = References0
		),
		reference_table(Quads, RdfType, References1, References).

	graph_infos([], _, []).
	graph_infos([Graph-Triples| Groups], RdfType, [graph(Graph, Nodes, Dictionary, NilUsages)| Infos]) :-
		triple_pairs(Triples, Pairs),
		group_pairs(Pairs, SubjectGroups),
		subject_nodes(SubjectGroups, RdfType, Nodes),
		dictionary_new(Dictionary0),
		nodes_dictionary(Nodes, Dictionary0, Dictionary),
		nil_usages(Triples, RdfType, NilUsages),
		graph_infos(Groups, RdfType, Infos).

	triple_pairs([], []).
	triple_pairs([t(Subject, Predicate, Object)| Triples], [Subject-t(Predicate, Object)| Pairs]) :-
		triple_pairs(Triples, Pairs).

	subject_nodes([], _, []).
	subject_nodes([Subject-Triples| Groups], RdfType, [Subject-node(Types, Properties)| Nodes]) :-
		split_types(Triples, RdfType, Types, Others),
		group_pairs(Others, Properties),
		subject_nodes(Groups, RdfType, Nodes).

	split_types([], _, [], []).
	split_types([t(Predicate, Object)| Triples], RdfType, Types, Others) :-
		(	type_triple(Predicate, Object, RdfType) ->
			Types = [Object| Types1],
			Others = Others1
		;	Types = Types1,
			Others = [Predicate-Object| Others1]
		),
		split_types(Triples, RdfType, Types1, Others1).

	nodes_dictionary([], Dictionary, Dictionary).
	nodes_dictionary([Subject-Node| Nodes], Dictionary0, Dictionary) :-
		dictionary_insert(Dictionary0, Subject, Node, Dictionary1),
		nodes_dictionary(Nodes, Dictionary1, Dictionary).

	nil_usages([], _, []).
	nil_usages([t(Subject, Predicate, Object)| Triples], RdfType, Usages) :-
		(	rdf_term(nil, Object),
			\+ type_triple(Predicate, Object, RdfType) ->
			Usages = [Subject-Predicate| Usages1]
		;	Usages = Usages1
		),
		nil_usages(Triples, RdfType, Usages1).

	% list heads and nodes that are removed: dictionaries from h(Graph, Subject, Predicate, Object) terms to
	% list(Items) and value(ValueObject) terms and from r(Graph, Subject) terms to true
	collect_heads([], _, _, Heads, Heads, Removed, Removed).
	collect_heads([graph(Graph, Nodes, Dictionary, NilUsages)| Infos], References, Direction, Heads0, Heads, Removed0, Removed) :-
		rdf_term(nil, Nil),
		list_heads(NilUsages, Nil, Graph, Dictionary, References, Heads0, Heads1, Removed0, Removed1),
		(	Direction == compound_literal ->
			compound_heads(Nodes, Graph, Dictionary, References, Heads1, Heads2, Removed1, Removed2)
		;	Heads2 = Heads1,
			Removed2 = Removed1
		),
		collect_heads(Infos, References, Direction, Heads2, Heads, Removed2, Removed).

	list_heads([], _, _, _, _, Heads, Heads, Removed, Removed).
	list_heads([Subject-Predicate| Usages], Nil, Graph, Dictionary, References, Heads0, Heads, Removed0, Removed) :-
		walk_list(Subject, Predicate, Nil, Graph, Dictionary, References, [], [], HeadSubject, HeadPredicate, HeadObject, Items, ListNodes),
		dictionary_insert(Heads0, h(Graph, HeadSubject, HeadPredicate, HeadObject), list(Items), Heads1),
		removed_nodes(ListNodes, Graph, Removed0, Removed1),
		list_heads(Usages, Nil, Graph, Dictionary, References, Heads1, Heads, Removed1, Removed).

	% traverses a list backwards from its last cell towards its head
	walk_list(Subject, Predicate, Object, Graph, Dictionary, References, Items0, Nodes0, HeadSubject, HeadPredicate, HeadObject, Items, Nodes) :-
		(	rdf_term(rest, Predicate),
			list_node(Subject, Graph, Dictionary, References, First, UsageSubject, UsagePredicate) ->
			walk_list(UsageSubject, UsagePredicate, Subject, Graph, Dictionary, References, [item(Subject, First)| Items0], [Subject| Nodes0], HeadSubject, HeadPredicate, HeadObject, Items, Nodes)
		;	HeadSubject = Subject,
			HeadPredicate = Predicate,
			HeadObject = Object,
			Items = Items0,
			Nodes = Nodes0
		).

	list_node(Node, Graph, Dictionary, References, First, UsageSubject, UsagePredicate) :-
		Node = bnode(_),
		dictionary_lookup(Node, once(Graph, UsageSubject, UsagePredicate), References),
		dictionary_lookup(Node, node(Types, Properties), Dictionary),
		rdf_term(list, List),
		(	Types == []
		;	Types == [List]
		),
		rdf_term(first, FirstProperty),
		rdf_term(rest, RestProperty),
		(	Properties = [FirstProperty-[First], RestProperty-[_]]
		;	Properties = [RestProperty-[_], FirstProperty-[First]]
		),
		!.

	removed_nodes([], _, Removed, Removed).
	removed_nodes([Node| Nodes], Graph, Removed0, Removed) :-
		dictionary_insert(Removed0, r(Graph, Node), true, Removed1),
		removed_nodes(Nodes, Graph, Removed1, Removed).

	% blank nodes representing strings with a base direction
	compound_heads([], _, _, _, Heads, Heads, Removed, Removed).
	compound_heads([Node-_| Nodes], Graph, Dictionary, References, Heads0, Heads, Removed0, Removed) :-
		(	compound_node(Node, Graph, Dictionary, References, UsageSubject, UsagePredicate, ValueObject) ->
			dictionary_insert(Heads0, h(Graph, UsageSubject, UsagePredicate, Node), value(ValueObject), Heads1),
			dictionary_insert(Removed0, r(Graph, Node), true, Removed1)
		;	Heads1 = Heads0,
			Removed1 = Removed0
		),
		compound_heads(Nodes, Graph, Dictionary, References, Heads1, Heads, Removed1, Removed).

	compound_node(Node, Graph, Dictionary, References, UsageSubject, UsagePredicate, ValueObject) :-
		Node = bnode(_),
		dictionary_lookup(Node, once(Graph, UsageSubject, UsagePredicate), References),
		dictionary_lookup(Node, node([], Properties), Dictionary),
		rdf_term(value, ValueProperty),
		rdf_term(language, LanguageProperty),
		rdf_term(direction, DirectionProperty),
		compound_properties(Properties, ValueProperty, LanguageProperty, DirectionProperty, none, none, none, Value, Language, Direction),
		Value \== none,
		(	Direction == ltr
		;	Direction == rtl
		),
		(	Language == none ->
			Pairs = ['@value'-Value, '@direction'-Direction]
		;	Pairs = ['@value'-Value, '@language'-Language, '@direction'-Direction]
		),
		pairs_object(Pairs, ValueObject).

	compound_properties([], _, _, _, Value, Language, Direction, Value, Language, Direction).
	compound_properties([Property-[Object]| Properties], ValueProperty, LanguageProperty, DirectionProperty, Value0, Language0, Direction0, Value, Language, Direction) :-
		literal_lexical(Object, Lexical),
		(	Property == ValueProperty ->
			json_lexical_value(Lexical, JSONText),
			compound_properties(Properties, ValueProperty, LanguageProperty, DirectionProperty, JSONText, Language0, Direction0, Value, Language, Direction)
		;	Property == LanguageProperty ->
			rdf_text(_Representation_)::to_codes(Lexical, LanguageCodes),
			atom_codes(LanguageText, LanguageCodes),
			compound_properties(Properties, ValueProperty, LanguageProperty, DirectionProperty, Value0, LanguageText, Direction0, Value, Language, Direction)
		;	Property == DirectionProperty,
			rdf_text(_Representation_)::to_codes(Lexical, DirectionCodes),
			atom_codes(DirectionText, DirectionCodes),
			compound_properties(Properties, ValueProperty, LanguageProperty, DirectionProperty, Value0, Language0, DirectionText, Value, Language, Direction)
		).

	literal_lexical(literal(Lexical, _), Lexical).
	literal_lexical(lang_literal(Lexical, _), Lexical).

	% node objects of the graphs: entries are entry(Subject, Id, Pairs) terms
	graph_entries([], _, _, _, []).
	graph_entries([graph(Graph, Nodes, _, _)| Infos], Removed, Env, Ordered, [Graph-Entries| GraphEntries]) :-
		node_entries(Nodes, Graph, Removed, Env, Ordered, Entries),
		graph_entries(Infos, Removed, Env, Ordered, GraphEntries).

	node_entries([], _, _, _, _, []).
	node_entries([Subject-node(Types, Properties)| Nodes], Graph, Removed, Env, Ordered, Entries) :-
		(	dictionary_lookup(r(Graph, Subject), _, Removed) ->
			Entries = Entries1
		;	node_pairs(Subject, Types, Properties, Graph, Env, Ordered, Id, Pairs),
			Entries = [entry(Subject, Id, Pairs)| Entries1]
		),
		node_entries(Nodes, Graph, Removed, Env, Ordered, Entries1).

	node_pairs(Subject, Types, Properties, Graph, Env, Ordered, Id, ['@id'-Id| Pairs]) :-
		term_id(Subject, Id),
		(	Types == [] ->
			TypePairs = []
		;	term_ids(Types, TypeIds0),
			(	Ordered == true ->
				sort(TypeIds0, TypeIds)
			;	TypeIds = TypeIds0
			),
			TypePairs = ['@type'-TypeIds]
		),
		property_pairs(Properties, Subject, Graph, Env, PropertyPairs0),
		(	Ordered == true ->
			keysort(PropertyPairs0, PropertyPairs)
		;	PropertyPairs = PropertyPairs0
		),
		append(TypePairs, PropertyPairs, Pairs).

	property_pairs([], _, _, _, []).
	property_pairs([Property-Objects| Properties], Subject, Graph, Env, [Key-Values| Pairs]) :-
		Property = iri(Key),
		object_values(Objects, Subject, Property, Graph, Env, [], Values),
		property_pairs(Properties, Subject, Graph, Env, Pairs).

	% values equivalent before the conversion of lists are only included once
	object_values([], _, _, _, _, _, []).
	object_values([Object| Objects], Subject, Property, Graph, Env, Seen, Values) :-
		raw_value(Object, Env, Raw),
		(	member(Raw, Seen) ->
			Values = Values1
		;	final_value(Object, Raw, Subject, Property, Graph, Env, Value),
			Values = [Value| Values1]
		),
		object_values(Objects, Subject, Property, Graph, Env, [Raw| Seen], Values1).

	raw_value(Object, Env, Value) :-
		(	term_id(Object, Id) ->
			pairs_object(['@id'-Id], Value)
		;	literal_value(Object, Env, Value)
		).

	final_value(Object, Raw, Subject, Property, Graph, fenv(Native, Direction, Heads), Value) :-
		(	term_id(Object, _),
			dictionary_lookup(h(Graph, Subject, Property, Object), Head, Heads) ->
			head_value(Head, Graph, fenv(Native, Direction, Heads), Value)
		;	Value = Raw
		).

	head_value(list(Items), Graph, Env, Value) :-
		list_values(Items, Graph, Env, Values),
		pairs_object(['@list'-Values], Value).
	head_value(value(Object), _, _, Object).

	list_values([], _, _, []).
	list_values([item(Node, First)| Items], Graph, Env, [Value| Values]) :-
		raw_value(First, Env, Raw),
		rdf_term(first, Property),
		final_value(First, Raw, Node, Property, Graph, Env, Value),
		list_values(Items, Graph, Env, Values).

	term_id(iri(IRI), IRI).
	term_id(bnode(Label), Id) :-
		atom_concat('_:', Label, Id).

	term_ids([], []).
	term_ids([Term| Terms], [Id| Ids]) :-
		term_id(Term, Id),
		term_ids(Terms, Ids).

	% RDF to Object Conversion algorithm for literals
	literal_value(Literal, fenv(Native, Direction, _), Value) :-
		(	Literal = lang_literal(Lexical, Language) ->
			json_lexical_value(Lexical, JSONText),
			pairs_object(['@value'-JSONText, '@language'-Language], Value)
		;	Literal = dir_lang_literal(Lexical, Language, Base) ->
			json_lexical_value(Lexical, JSONText),
			pairs_object(['@value'-JSONText, '@language'-Language, '@direction'-Base], Value)
		;	Literal = literal(Lexical, Datatype),
			typed_value(Lexical, Datatype, Native, Direction, Value)
		).

	typed_value(Lexical, Datatype, Native, Direction, Value) :-
		rdf_iri(json, JSON),
		rdf_iri(string, String),
		json_lexical_value(Lexical, JSONText),
		(	Datatype == JSON ->
			rdf_text(_Representation_)::to_codes(Lexical, JSONCodes),
			json_ld_parse(codes(JSONCodes), JSONValue),
			pairs_object(['@value'-JSONValue, '@type'-'@json'], Value)
		;	Native == true,
			native_value(Datatype, Lexical, Native1) ->
			(	Native1 = typed(Type) ->
				pairs_object(['@value'-JSONText, '@type'-Type], Value)
			;	pairs_object(['@value'-Native1], Value)
			)
		;	Direction == i18n_datatype,
			i18n_datatype(Datatype, Language, Base) ->
			(	Language == '' ->
				pairs_object(['@value'-JSONText, '@direction'-Base], Value)
			;	pairs_object(['@value'-JSONText, '@language'-Language, '@direction'-Base], Value)
			)
		;	Datatype == String ->
			pairs_object(['@value'-JSONText], Value)
		;	pairs_object(['@value'-JSONText, '@type'-Datatype], Value)
		).

	json_lexical_value(Text, Value) :-
		(	_Representation_ == atom ->
			Value = Text
		;	_Representation_ == chars ->
			Value = chars(Text)
		;	Value = codes(Text)
		).

	i18n_datatype(Datatype, Language, Base) :-
		i18n_namespace(Namespace),
		atom_concat(Namespace, Fragment, Datatype),
		sub_atom(Fragment, Before, 1, After, '_'),
		sub_atom(Fragment, 0, Before, _, Language),
		sub_atom(Fragment, _, After, 0, Base),
		once((Base == ltr; Base == rtl)),
		!.

	boolean_lexical(true, @(true)).
	boolean_lexical('1', @(true)).
	boolean_lexical(false, @(false)).
	boolean_lexical('0', @(false)).

	% native JSON values for the use_native_types(true) option
	native_value(Datatype, Lexical, Value) :-
		rdf_iri(string, String),
		rdf_iri(boolean, Boolean),
		rdf_iri(integer, Integer),
		rdf_iri(double, Double),
		(	Datatype == String ->
			json_lexical_value(Lexical, Value)
		;	Datatype == Boolean ->
			(	rdf_text(_Representation_)::to_codes(Lexical, BooleanCodes),
				atom_codes(BooleanText, BooleanCodes),
				boolean_lexical(BooleanText, Value) ->
				true
			;	Value = typed(Datatype)
			)
		;	Datatype == Integer,
			xsd_value(integer, Lexical, Value),
			integer(Value)
		;	Datatype == Double,
			xsd_value(double, Lexical, Value),
			float(Value)
		).

	% the default graph node objects with the named graphs, if any, as the value of the @graph entry
	default_entries(GraphEntries, Ordered, Expanded) :-
		(	member(default-DefaultEntries, GraphEntries) ->
			true
		;	DefaultEntries = []
		),
		named_graph_objects(GraphEntries, Ordered, Named),
		dictionary_new(Subjects0),
		default_subjects(DefaultEntries, Subjects0, Subjects),
		default_nodes(DefaultEntries, Named, Nodes0),
		extra_graph_nodes(Named, Subjects, Nodes1),
		append(Nodes0, Nodes1, Nodes2),
		(	Ordered == true ->
			keysort(Nodes2, Nodes3)
		;	Nodes3 = Nodes2
		),
		node_objects(Nodes3, Expanded).

	named_graph_objects([], _, []).
	named_graph_objects([Graph-Entries| GraphEntries], Ordered, Named) :-
		(	Graph == default ->
			Named = Named1
		;	entry_nodes(Entries, Nodes0),
			(	Ordered == true ->
				keysort(Nodes0, Nodes1)
			;	Nodes1 = Nodes0
			),
			node_objects(Nodes1, Objects),
			term_id(Graph, Id),
			Named = [named(Graph, Id, Objects)| Named1]
		),
		named_graph_objects(GraphEntries, Ordered, Named1).

	entry_nodes([], []).
	entry_nodes([entry(_, Id, Pairs)| Entries], [Id-Pairs| Nodes]) :-
		entry_nodes(Entries, Nodes).

	node_objects([], []).
	node_objects([_-Pairs| Nodes], [Object| Objects]) :-
		pairs_object(Pairs, Object),
		node_objects(Nodes, Objects).

	default_subjects([], Subjects, Subjects).
	default_subjects([entry(Subject, _, _)| Entries], Subjects0, Subjects) :-
		dictionary_insert(Subjects0, Subject, true, Subjects1),
		default_subjects(Entries, Subjects1, Subjects).

	default_nodes([], _, []).
	default_nodes([entry(Subject, Id, Pairs0)| Entries], Named, [Id-Pairs| Nodes]) :-
		(	member(named(Subject, _, Objects), Named) ->
			append(Pairs0, ['@graph'-Objects], Pairs)
		;	Pairs = Pairs0
		),
		default_nodes(Entries, Named, Nodes).

	extra_graph_nodes([], _, []).
	extra_graph_nodes([named(Graph, Id, Objects)| Named], Subjects, Nodes) :-
		(	dictionary_lookup(Graph, _, Subjects) ->
			Nodes = Nodes1
		;	Nodes = [Id-['@id'-Id, '@graph'-Objects]| Nodes1]
		),
		extra_graph_nodes(Named, Subjects, Nodes1).

:- end_object.


:- object(rdf_json_ld,
	extends(rdf_json_ld(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'JSON-LD RDF syntax using atom lexical forms.'
	]).

:- end_object.
