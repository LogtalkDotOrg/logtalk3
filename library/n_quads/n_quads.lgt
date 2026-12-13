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


:- object(n_quads(_Representation_),
	imports((rdf_parser_common(_Representation_), rdf_serializer_common(_Representation_), n_statements_grammar))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'N-Quads parser and serializer supporting RDF 1.1 and RDF 1.2 (version directive, triple terms, and directional language-tagged strings). Statements are quads ``q(Subject, Predicate, Object, Graph)`` where the graph is ``default`` for statements without a graph label.',
		remarks is [
			'Protocols' - 'Implements the ``rdf_parser_protocol`` and ``rdf_serializer_protocol`` protocols.',
			'Serializer statements' - 'Quads are serialized in the given order (or sorted using the ``order(sorted)`` option) one per line, with the graph label omitted for the default graph. Triples are serialized as quads in the default graph.',
			'Blank node scope' - 'Blank node labels are scoped to the whole document, i.e. the same label in different graphs denotes the same blank node.'
		],
		see_also is [n_triples, turtle, rdf_parser_protocol, rdf_serializer_protocol]
	]).

	syntax(n_quads).

	quads.

	parse_document(Codes, Config, Out0, Out) :-
		^^parse_statements(Codes, Config, Out0, Out).

	line_oriented.

	lines_start(Config, Out0, State) :-
		^^statements_start(Config, Out0, State).

	lines_chunk(Codes, Config, State0, State) :-
		^^statements_line(Codes, Config, State0, State).

	lines_end(State, Out) :-
		^^statements_end(State, Out).

	normalize_statement(Statement, Quad) :-
		(	Statement = t(Subject, Predicate, Object) ->
			Quad = q(Subject, Predicate, Object, default)
		;	Quad = Statement
		),
		rdf(_Representation_)::well_formed_quad(Quad).

	document_codes(Quads, config(_, _, Announce, _, _, _, _), Codes) :-
		phrase(document(Announce, Quads), Codes).

	incremental(_).

	chunk_codes(first, Quads, config(_, _, Announce, _, _, _, _), Codes) :-
		phrase(document(Announce, Quads), Codes).
	chunk_codes(rest, Quads, _, Codes) :-
		phrase(quads(Quads), Codes).

	document(true, Quads) -->
		!,
		[0'V, 0'E, 0'R, 0'S, 0'I, 0'O, 0'N, 32, 0'", 0'1, 0'., 0'2, 0'", 0'\n],
		quads(Quads).
	document(_, Quads) -->
		quads(Quads).

	quads([]) -->
		[].
	quads([q(Subject, Predicate, Object, Graph)| Quads]) -->
		^^nt_term(Subject),
		[32],
		^^nt_term(Predicate),
		[32],
		^^nt_term(Object),
		graph_label(Graph),
		[32, 0'., 0'\n],
		quads(Quads).

	graph_label(default) -->
		!,
		[].
	graph_label(Graph) -->
		[32],
		^^nt_term(Graph).

:- end_object.


:- object(n_quads,
	extends(n_quads(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF syntax using atom lexical forms.'
	]).

:- end_object.
