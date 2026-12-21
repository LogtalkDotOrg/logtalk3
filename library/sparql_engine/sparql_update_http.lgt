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


:- object(sparql_update_http(_Representation_),
	extends(sparql_update(_Representation_))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL update operations with HTTP RDF graph sources for LOAD.',
		parameters is [
			'Representation' - 'Representation of update text and RDF literal lexical forms.'
		]
	]).

	:- protected(request/2).
	:- mode(request(+atom, -compound), one_or_error).
	:- info(request/2, [
		comment is 'Requests an RDF graph over HTTP.',
		argnames is ['Source', 'Response']
	]).

	:- protected(retrieve_graphs/2).
	:- mode(retrieve_graphs(+list(compound), -list(compound)), one_or_error).
	:- info(retrieve_graphs/2, [
		comment is 'Retrieves graph documents for a dataset.',
		argnames is ['Graphs', 'Documents']
	]).

	:- protected(request_dataset/2).
	:- mode(request_dataset(+atom, -compound), one_or_error).
	:- info(request_dataset/2, [
		comment is 'Requests an RDF dataset or graph over HTTP.',
		argnames is ['Source', 'Response']
	]).

	:- uses(list, [
		append/3
	]).

	update_dataset(Store, Defaults, Named, View) :-
		append(Defaults, Named, Graphs),
		sort(Graphs, DistinctGraphs),
		::retrieve_graphs(DistinctGraphs, Documents),
		Store::bnodes(Reserved),
		sparql_datasets::document_view(Documents, Defaults, Named, Reserved, View).

	retrieve_graphs([], []).
	retrieve_graphs([iri(Source)| Graphs], [iri(Source)-Triples| Documents]) :-
		::load_source(Source, Triples),
		retrieve_graphs(Graphs, Documents).

	load_source(Source, Triples) :-
		::request(Source, Response),
		(	http_core::status(Response, status(Code, _)),
			Code >= 200,
			Code < 300,
			rdf_response_codes(Response, MediaType, Codes) ->
			parse_rdf_response(MediaType, Codes, Source, Triples)
		;	domain_error(sparql_load_response, Response)
		).

	load_dataset_source(Source, Statements, Graphs) :-
		::request_dataset(Source, Response),
		(	http_core::status(Response, status(Code, _)),
			Code >= 200,
			Code < 300,
			dataset_response_codes(Response, MediaType, Codes) ->
			parse_dataset_response(MediaType, Codes, Source, Statements, Graphs)
		;	domain_error(sparql_load_response, Response)
		).

	request(Source, Response) :-
		http_client::get(Source, Response, [headers([
			accept-'text/turtle, application/n-triples, application/rdf+xml',
			user_agent-'Logtalk SPARQL client (https://logtalk.org/)'
		])]).

	request_dataset(Source, Response) :-
		http_client::get(Source, Response, [headers([
			accept-'application/trig, application/n-quads, text/turtle, application/n-triples, application/rdf+xml',
			user_agent-'Logtalk SPARQL client (https://logtalk.org/)'
		])]).

	dataset_response_codes(Response, MediaType, Codes) :-
		http_core::body(Response, content(MediaType, text(Text))),
		dataset_media_type(MediaType),
		!,
		response_codes(Response, Text, Codes).
	dataset_response_codes(Response, MediaType, []) :-
		http_core::body(Response, empty),
		http_core::header(Response, content_type, media_type(MediaType, _)),
		dataset_media_type(MediaType).

	dataset_media_type('application/trig').
	dataset_media_type('application/n-quads').
	dataset_media_type(MediaType) :-
		rdf_media_type(MediaType).

	parse_dataset_response('application/trig', Codes, Source, Statements, Graphs) :-
		!,
		parse_dataset(trig(_Representation_), Codes, Source, Statements, Graphs).
	parse_dataset_response('application/n-quads', Codes, Source, Statements, Graphs) :-
		!,
		parse_dataset(n_quads(_Representation_), Codes, Source, Statements, Graphs).
	parse_dataset_response(MediaType, Codes, Source, Statements, []) :-
		parse_rdf_response(MediaType, Codes, Source, Statements).

	parse_dataset(Parser, Codes, Source, Statements, Graphs) :-
		uuid::uuid_v4(Token),
		Handler = sparql_http_dataset_collector(Token),
		(	catch(
				(Parser::parse_to(codes(Codes), Handler, [base(Source)]), Handler::results(Statements, Graphs)),
				Error,
				(Handler::clear, throw(Error))
			) ->
			Handler::clear
		;	Handler::clear,
			fail
		).

	rdf_response_codes(Response, MediaType, Codes) :-
		http_core::body(Response, content(MediaType, text(Text))),
		rdf_media_type(MediaType),
		!,
		response_codes(Response, Text, Codes).
	rdf_response_codes(Response, MediaType, []) :-
		http_core::body(Response, empty),
		http_core::header(Response, content_type, media_type(MediaType, _)),
		rdf_media_type(MediaType).

	rdf_media_type('text/turtle').
	rdf_media_type('application/n-triples').
	rdf_media_type('application/rdf+xml').

	parse_rdf_response('text/turtle', Codes, Source, Triples) :-
		turtle(_Representation_)::parse(codes(Codes), Triples, [base(Source)]).
	parse_rdf_response('application/n-triples', Codes, _, Triples) :-
		n_triples(_Representation_)::parse(codes(Codes), Triples, []).
	parse_rdf_response('application/rdf+xml', Codes, Source, Triples) :-
		rdf_xml(_Representation_)::parse(codes(Codes), Triples, [base(Source)]).

	response_codes(Response, Text, Codes) :-
		(	http_core::property(Response, entity_body_bytes(Bytes)) ->
			(	current_logtalk_flag(unicode, unsupported) ->
				Codes = Bytes
			;	utf_8_character_set::bytes_to_codes(Bytes, Codes)
			)
		;	atom_codes(Text, Codes)
		).

:- end_object.


:- object(sparql_http_dataset_collector(_Token_),
	implements(rdf_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'Collects statements and named graph events for an HTTP dataset load.',
		parameters is [
			'Token' - 'Unique identifier for the parse.'
		]
	]).

	:- public(results/2).
	:- mode(results(-list(compound), -list(compound)), one).
	:- info(results/2, [
		comment is 'Returns collected statements and graph names.',
		argnames is ['Statements', 'Graphs']
	]).

	:- public(clear/0).
	:- mode(clear, one).
	:- info(clear/0, [
		comment is 'Discards the collected events.'
	]).

	:- private(event_/2).
	:- dynamic(event_/2).
	:- mode(event_(?atom, ?compound), zero_or_more).
	:- info(event_/2, [
		comment is 'Stores a statement or named graph event for a parse token.',
		argnames is ['Token', 'Event']
	]).

	begin :-
		clear.

	statement(Statement) :-
		assertz(event_(_Token_, statement(Statement))).

	graph(Graph) :-
		assertz(event_(_Token_, graph(Graph))).

	version(_).

	base(_).

	prefix(_, _).

	end.

	results(Statements, Graphs) :-
		findall(Statement, event_(_Token_, statement(Statement)), Statements),
		findall(Graph, event_(_Token_, graph(Graph)), Graphs).

	clear :-
		retractall(event_(_Token_, _)).

:- end_object.


:- object(sparql_update_http,
	extends(sparql_update_http(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-14,
		comment is 'HTTP-backed SPARQL updates using atoms.'
	]).

:- end_object.
