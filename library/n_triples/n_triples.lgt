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


:- object(n_triples(_Representation_),
	imports((rdf_parser_common(_Representation_), rdf_serializer_common(_Representation_), n_statements_grammar))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		parameters is ['Representation' - 'Literal lexical form representation.'],
		comment is 'N-Triples parser and serializer supporting RDF 1.1 and RDF 1.2 (version directive, triple terms, and directional language-tagged strings). Statements are triples ``t(Subject, Predicate, Object)``.',
		remarks is [
			'Protocols' - 'Implements the ``rdf_parser_protocol`` and ``rdf_serializer_protocol`` protocols.',
			'Serializer statements' - 'Triples are serialized in the given order (or sorted using the ``order(sorted)`` option) one per line. Quads in the default graph are serialized as triples. Quads in named graphs are not supported (use the ``n_quads`` library).'
		],
		see_also is [n_quads, turtle, rdf_parser_protocol, rdf_serializer_protocol]
	]).

	syntax(n_triples).

	parse_document(Codes, Config, Out0, Out) :-
		^^parse_statements(Codes, Config, Out0, Out).

	line_oriented.

	lines_start(Config, Out0, State) :-
		^^statements_start(Config, Out0, State).

	lines_chunk(Codes, Config, State0, State) :-
		^^statements_line(Codes, Config, State0, State).

	lines_end(State, Out) :-
		^^statements_end(State, Out).

	quads :-
		fail.

	normalize_statement(Statement, Triple) :-
		(	Statement = q(Subject, Predicate, Object, default) ->
			Triple = t(Subject, Predicate, Object)
		;	Triple = Statement
		),
		rdf(_Representation_)::well_formed_triple(Triple).

	document_codes(Triples, config(_, _, Announce, _, _, _, _), Codes) :-
		phrase(document(Announce, Triples), Codes).

	incremental(_).

	chunk_codes(first, Triples, config(_, _, Announce, _, _, _, _), Codes) :-
		phrase(document(Announce, Triples), Codes).
	chunk_codes(rest, Triples, _, Codes) :-
		phrase(triples(Triples), Codes).

	document(true, Triples) -->
		!,
		[0'V, 0'E, 0'R, 0'S, 0'I, 0'O, 0'N, 32, 0'", 0'1, 0'., 0'2, 0'", 0'\n],
		triples(Triples).
	document(_, Triples) -->
		triples(Triples).

	triples([]) -->
		[].
	triples([t(Subject, Predicate, Object)| Triples]) -->
		^^nt_term(Subject),
		[32],
		^^nt_term(Predicate),
		[32],
		^^nt_term(Object),
		[32, 0'., 0'\n],
		triples(Triples).

:- end_object.


:- object(n_triples,
	extends(n_triples(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'RDF syntax using atom lexical forms.'
	]).

:- end_object.
