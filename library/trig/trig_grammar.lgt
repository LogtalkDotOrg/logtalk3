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


:- category(trig_grammar,
	extends(turtle_grammar)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-08,
		comment is 'Document grammar of the TriG parser (RDF 1.1 and RDF 1.2). The grammar extends the Turtle grammar with graph blocks. The importing object must also import the ``rdf_parser_common`` category and redefine the ``emit_statement/3``, ``emit_version/3``, ``emit_base/3``, and ``emit_prefix/4`` predicates for the output state used by this grammar and define the ``emit_graph/3`` predicate.',
		remarks is [
			'Output state' - 'The output state is ``out(Handler, Statements, Graph)`` where ``Graph`` is the name of the graph of the current block (``default`` outside graph blocks).',
			'Graph blocks' - 'The graph blocks are ``{ ... }`` (the default graph), ``Name { ... }``, and ``GRAPH Name { ... }`` where the name is an IRI, a prefixed name, a blank node label, or ``[]`` (a fresh blank node). Triples outside graph blocks are in the default graph. Blank node labels have the scope of the whole document.'
		]
	]).

	:- protected(parse_trig/4).
	:- mode(parse_trig(+list(integer), +compound, +compound, -compound), one).
	:- info(parse_trig/4, [
		comment is 'Parses a TriG document using the given parser configuration and output state (``out(Handler, Statements)``).',
		argnames is ['Codes', 'Config', 'Out0', 'Out']
	]).

	:- protected(emit_graph/3).
	:- mode(emit_graph(+compound, +compound, -compound), one).
	:- info(emit_graph/3, [
		comment is 'Sends a named graph event to the handler object, if any.',
		argnames is ['Name', 'Out0', 'Out']
	]).

	:- uses(rdf_lexical, [
		bad//1
	]).

	:- uses(avltree, [
		new/1 as dictionary_new/1
	]).

	parse_trig(Codes, Config, out(Handler, Statements0), out(Handler, Statements)) :-
		Config = config(Version, Base, _, _, _, _),
		::new_bnode_state(BN),
		dictionary_new(Prefixes),
		Out0 = out(Handler, Statements0, default),
		(	Version == auto ->
			Out1 = Out0
		;	::emit_version(Version, Out0, Out1)
		),
		(	phrase(trig_document(Config, s(Version, Base, Prefixes, BN, Out1), s(_, _, _, _, out(_, Statements, _))), Codes) ->
			true
		;	throw(rdf_syntax_error('syntax error', Codes))
		).

	trig_document(Config, State0, State) -->
		^^ws,
		(	eos ->
			{State = State0}
		;	block(Config, State0, State1),
			trig_document(Config, State1, State)
		).

	block(Config, State0, State) -->
		(	^^directive(Config, State0, State1) ->
			{State = State1}
		;	^^peek(Code),
			block(Code, Config, State0, State)
		).

	% the default graph
	block(0'{, Config, State0, State) -->
		!,
		wrapped_graph(Config, default, State0, State).
	% a graph block with an anonymous blank node graph name or a blank node property list
	block(0'[, Config, State0, State) -->
		!,
		(	call(anonymous_graph_ahead) ->
			[0'[],
			^^ws,
			[0']],
			^^ws,
			{::fresh_bnode(Config, State0, State1, Name)},
			wrapped_graph(Config, Name, State1, State)
		;	triples_statement(Config, State0, State)
		).
	block(0'(, Config, State0, State) -->
		!,
		triples_statement(Config, State0, State).
	block(_, Config, State0, State) -->
		(	call(reifying_triple_ahead) ->
			triples_statement(Config, State0, State)
		;	^^keyword([0'G, 0'R, 0'A, 0'P, 0'H]) ->
			^^ws,
			graph_name(Config, State0, State1, Name),
			^^ws,
			(	call(wrapped_graph_ahead) ->
				wrapped_graph(Config, Name, State1, State)
			;	bad('expected a left curly bracket')
			)
		;	label_or_subject(Config, State0, State1, Subject),
			^^ws,
			subject_or_graph(Config, Subject, State1, State)
		).

	% a graph block with the subject as the graph name or a predicate-object list of the subject
	subject_or_graph(Config, Subject, State0, State) -->
		(	call(wrapped_graph_ahead) ->
			wrapped_graph(Config, Subject, State0, State)
		;	^^predicate_object_list(Config, Subject, State0, State1),
			^^ws,
			full_stop(State1, State)
		).

	triples_statement(Config, State0, State) -->
		^^triples(Config, State0, State1),
		^^ws,
		full_stop(State1, State).

	full_stop(State, State) -->
		(	[0'.] ->
			[]
		;	bad('expected a full stop')
		).

	label_or_subject(Config, State0, State, Subject) -->
		^^peek(Code),
		(	{Code == 0'_} ->
			::token(::bnode_node(Config, State0, State, Subject))
		;	{State = State0},
			^^iri_term(Config, State0, Subject)
		).

	graph_name(Config, State0, State, Name) -->
		^^peek(Code),
		(	{Code == 0'[} ->
			[0'[],
			^^ws,
			(	[0']] ->
				{::fresh_bnode(Config, State0, State, Name)}
			;	bad('expected a graph name')
			)
		;	label_or_subject(Config, State0, State, Name)
		).

	% the triples of a graph block
	wrapped_graph(Config, Name, State0, State) -->
		[0'{],
		{	set_graph(Name, State0, State1),
			(	Name == default ->
				State2 = State1
			;	announce_graph(Name, State1, State2)
			)
		},
		^^ws,
		graph_triples(Config, State2, State3),
		{set_graph(default, State3, State)}.

	graph_triples(Config, State0, State) -->
		(	[0'}] ->
			{State = State0}
		;	^^triples(Config, State0, State1),
			^^ws,
			(	[0'.] ->
				^^ws,
				graph_triples(Config, State1, State)
			;	[0'}] ->
				{State = State1}
			;	bad('expected a full stop or a right curly bracket')
			)
		).

	set_graph(Graph, s(Version, Base, Prefixes, BN, out(Handler, Statements, _)), s(Version, Base, Prefixes, BN, out(Handler, Statements, Graph))).

	announce_graph(Name, s(Version, Base, Prefixes, BN, Out0), s(Version, Base, Prefixes, BN, Out)) :-
		::emit_graph(Name, Out0, Out).

	% lookahead tests that do not consume any code points
	anonymous_graph_ahead(Codes, Codes) :-
		phrase(anonymous_graph_prefix, Codes, _).

	anonymous_graph_prefix -->
		[0'[],
		^^ws,
		[0']],
		^^ws,
		[0'{].

	wrapped_graph_ahead([0'{| Codes], [0'{| Codes]).

	reifying_triple_ahead([0'<, 0'<| Codes], [0'<, 0'<| Codes]).

:- end_category.
