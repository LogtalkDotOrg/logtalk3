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


:- object(trig(_Representation_),
	imports((rdf_parser_common(_Representation_), rdf_serializer_common(_Representation_), trig_grammar))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'TriG parser and serializer supporting RDF 1.1 and RDF 1.2 (version directives, triple terms, reifying triples, annotations, and directional language-tagged strings). Statements are quads ``q(Subject, Predicate, Object, Graph)`` where the graph is ``default`` for statements in the default graph.',
		remarks is [
			'Protocols' - 'Implements the ``rdf_parser_protocol`` and ``rdf_serializer_protocol`` protocols.',
			'Parser' - 'Supports the Turtle syntax (see the ``turtle`` library) plus the graph blocks ``{ ... }``, ``Name { ... }``, and ``GRAPH Name { ... }``. Named graph blocks with no triples are not represented in the list of quads returned by the ``parse/2-3`` predicates; use the ``parse_to/3`` predicate with a handler object that implements the ``graph/1`` event to find them.',
			'Serializer' - 'Statements are grouped by graph in the standard order of the graph names (the default graph first), keeping the order of the statements of each graph: the triples of the default graph are written first as in Turtle and the other graphs are written as ``Name { ... }`` blocks, using the plain or pretty Turtle serializer for the triples of each graph. The graph names are written using full IRIs. Triples are serialized as quads in the default graph. The pretty serializer is only used when no blank node occurs in more than one graph, otherwise the plain serializer is used for all the graphs. The ``empty_graphs(Names)`` option adds named graphs with no triples to the document.'
		],
		see_also is [turtle, n_quads, rdf_parser_protocol, rdf_serializer_protocol, rdf_handler_protocol]
	]).

	:- uses(avltree, [
		insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3, new/1 as dictionary_new/1
	]).

	:- uses(list, [
		append/3
	]).

	:- uses(pairs, [
		group_sorted_by_key/2
	]).

	syntax(trig).

	parse_document(Codes, Config, Out0, Out) :-
		::parse_trig(Codes, Config, Out0, Out).

	% the output state of the TriG grammar includes the current graph
	emit_statement(t(Subject, Predicate, Object), out(Handler, Statements0, Graph), out(Handler, Statements, Graph)) :-
		^^emit_statement(q(Subject, Predicate, Object, Graph), out(Handler, Statements0), out(Handler, Statements)).

	emit_version(Version, Out, Out) :-
		Out = out(Handler, _, _),
		(	Handler == none ->
			true
		;	Handler::version(Version)
		).

	emit_base(IRI, Out, Out) :-
		Out = out(Handler, _, _),
		(	Handler == none ->
			true
		;	Handler::base(IRI)
		).

	emit_prefix(Prefix, Namespace, Out, Out) :-
		Out = out(Handler, _, _),
		(	Handler == none ->
			true
		;	Handler::prefix(Prefix, Namespace)
		).

	emit_graph(Name, Out, Out) :-
		Out = out(Handler, _, _),
		(	Handler == none ->
			true
		;	(	catch(Handler::graph(Name), error(existence_error(_, _), _), true) ->
				true
			;	true
			)
		).

	% serializer

	serialize(Sink, Statements) :-
		serialize(Sink, Statements, []).

	serialize(Sink, Statements, Options) :-
		^^check_options(Options),
		^^merge_options(Options, Merged),
		^^option(empty_graphs(Names), Merged),
		context(Context),
		type::check(list, Statements, Context),
		empty_graph_statements(Names, Pseudo),
		append(Statements, Pseudo, All),
		^^serialize(Sink, All, Options).

	% the empty_graphs(Names) option adds named graphs with no triples to the document
	default_option(empty_graphs([])).
	default_option(Option) :-
		^^default_option(Option).

	valid_option(empty_graphs(Names)) :-
		graph_names(Names).
	valid_option(Option) :-
		^^valid_option(Option).

	graph_names(Names) :-
		nonvar(Names),
		graph_names_(Names).

	graph_names_([]).
	graph_names_([Name| Names]) :-
		nonvar(Name),
		(	rdf::is_iri(Name) ->
			true
		;	rdf::is_bnode(Name)
		),
		graph_names_(Names).

	empty_graph_statements([], []).
	empty_graph_statements([Name| Names], [empty_graph(Name)| Statements]) :-
		empty_graph_statements(Names, Statements).

	normalize_statement(Statement, Quad) :-
		(	Statement = t(Subject, Predicate, Object) ->
			Quad = q(Subject, Predicate, Object, default)
		;	Quad = Statement
		),
		(	Quad = empty_graph(Name) ->
			(	rdf::is_iri(Name) ->
				true
			;	rdf::is_bnode(Name)
			)
		;	rdf(_Representation_)::well_formed_quad(Quad)
		).

	document_codes(Statements, config(_, _, Announce, Base, Prefixes, Pretty, Style), Codes) :-
		graph_groups(Statements, Groups),
		(	Pretty == true,
			shared_blank_nodes(Groups) ->
			BodyPretty = false
		;	BodyPretty = Pretty
		),
		header_codes(Announce, Base, Prefixes, Style, HeaderCodes),
		body_options(Base, Prefixes, BodyPretty, Options),
		groups_codes(Groups, BodyCodes, Options),
		append(HeaderCodes, BodyCodes, Codes).

	header_codes(Announce, Base, Prefixes, Style, Codes) :-
		(	Announce == true ->
			atom_codes('VERSION "1.2"\n', VersionCodes)
		;	VersionCodes = []
		),
		base_option(Base, BaseOptions),
		turtle(_Representation_)::serialize(codes(DeclarationCodes), [], [prefixes(Prefixes), directive_style(Style)| BaseOptions]),
		append(VersionCodes, DeclarationCodes, Codes).

	body_options(Base, Prefixes, Pretty, [prefixes(Prefixes), directive_style(none), pretty(Pretty)| BaseOptions]) :-
		base_option(Base, BaseOptions).

	base_option(Base, Options) :-
		(	Base == none ->
			Options = []
		;	Options = [base(Base)]
		).

	groups_codes([], [], _).
	groups_codes([Graph-Triples| Groups], Codes, Options) :-
		graph_codes(Graph, Triples, GraphCodes, Options),
		append(GraphCodes, GroupsCodes, Codes),
		groups_codes(Groups, GroupsCodes, Options).

	graph_codes(default, Triples, Codes, Options) :-
		!,
		(	Triples == [] ->
			Codes = []
		;	turtle(_Representation_)::serialize(codes(Codes), Triples, Options)
		).
	graph_codes(Name, Triples, Codes, Options) :-
		phrase(graph_name_codes(Name), NameCodes),
		turtle(_Representation_)::serialize(codes(BodyCodes), Triples, Options),
		append(NameCodes, [32, 0'{, 0'\n| BodyCodes], Codes0),
		append(Codes0, [0'}, 0'\n], Codes).

	graph_name_codes(Name) -->
		::nt_term(Name).

	% the statements grouped by graph in the standard order of the graph names (the default graph is the first one);
	% the order of the statements of a graph is kept
	graph_groups(Statements, Groups) :-
		graph_pairs(Statements, Pairs),
		group_sorted_by_key(Pairs, Groups0),
		triples_groups(Groups0, Groups).

	% graphs with no triples are represented using the none marker
	graph_pairs([], []).
	graph_pairs([Statement| Statements], [Pair| Pairs]) :-
		(	Statement = q(Subject, Predicate, Object, Graph) ->
			Pair = Graph-t(Subject, Predicate, Object)
		;	Statement = empty_graph(Graph),
			Pair = Graph-none
		),
		graph_pairs(Statements, Pairs).

	triples_groups([], []).
	triples_groups([Graph-Values| Groups0], [Graph-Triples| Groups]) :-
		triples_only(Values, Triples),
		triples_groups(Groups0, Groups).

	triples_only([], []).
	triples_only([Value| Values], Triples) :-
		(	Value == none ->
			Triples = Triples1
		;	Triples = [Value| Triples1]
		),
		triples_only(Values, Triples1).

	% blank nodes that occur in more than one graph (including as graph names)
	shared_blank_nodes(Groups) :-
		dictionary_new(Seen0),
		shared_blank_nodes(Groups, Seen0).

	shared_blank_nodes([Graph-Triples| Groups], Seen0) :-
		group_blank_nodes(Graph, Triples, Labels),
		(	member_seen(Labels, Seen0) ->
			true
		;	mark_seen(Labels, Seen0, Seen),
			shared_blank_nodes(Groups, Seen)
		).

	member_seen([Label| Labels], Seen) :-
		(	dictionary_lookup(Label, _, Seen) ->
			true
		;	member_seen(Labels, Seen)
		).

	mark_seen([], Seen, Seen).
	mark_seen([Label| Labels], Seen0, Seen) :-
		(	dictionary_lookup(Label, _, Seen0) ->
			Seen1 = Seen0
		;	dictionary_insert(Seen0, Label, true, Seen1)
		),
		mark_seen(Labels, Seen1, Seen).

	% the blank node labels of a graph (without duplicates)
	group_blank_nodes(Graph, Triples, Labels) :-
		term_bnodes(Graph, [], Labels0),
		triples_bnodes(Triples, Labels0, Labels1),
		sort(Labels1, Labels).

	triples_bnodes([], Labels, Labels).
	triples_bnodes([t(Subject, Predicate, Object)| Triples], Labels0, Labels) :-
		term_bnodes(Subject, Labels0, Labels1),
		term_bnodes(Predicate, Labels1, Labels2),
		term_bnodes(Object, Labels2, Labels3),
		triples_bnodes(Triples, Labels3, Labels).

	term_bnodes(Term, Labels0, Labels) :-
		(	Term = bnode(Label) ->
			Labels = [Label| Labels0]
		;	Term = triple_term(Subject, Predicate, Object) ->
			term_bnodes(Subject, Labels0, Labels1),
			term_bnodes(Predicate, Labels1, Labels2),
			term_bnodes(Object, Labels2, Labels)
		;	Labels = Labels0
		).

:- end_object.


:- object(trig,
	extends(trig(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF syntax using atom lexical forms.'
	]).

:- end_object.
