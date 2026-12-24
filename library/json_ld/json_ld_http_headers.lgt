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


:- object(json_ld_http_headers).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internal parsing of HTTP response headers and selection of the JSON-LD document to use for a remote document response. Not part of the public API of the ``json_ld`` library.'
	]).

	:- uses(json_ld_utils, [
		resolve_iri/3, throw_json_ld_error/2
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2, reverse/2
	]).

	:- public(parse_response_headers/3).
	:- mode(parse_response_headers(+list(integer), -atom, -list(compound)), one).
	:- info(parse_response_headers/3, [
		comment is 'Parses the headers of the last response in a header dump (a redirect sequence has one response per block), given as a list of codes. Returns the media type of the ``Content-Type`` header (lowercase, without parameters, or ``none`` when there is no such header) and the list of the links in all the ``Link`` headers as ``link(URL, Parameters)`` terms where ``Parameters`` is a list of ``Name-Value`` pairs with lowercase atom names.',
		argnames is ['Codes', 'ContentType', 'Links']
	]).

	:- public(select_document/4).
	:- mode(select_document(+atom, +list(compound), +atom, -compound), zero_or_one_or_error).
	:- info(select_document/4, [
		comment is 'Selects how to use a remote document response given its media type, its links, and the URL of the response. The action is ``use_document(ContextURL)`` for responses with a JSON media type (the context URL is ``none`` unless the response is not an ``application/ld+json`` response and has a link with the ``http://www.w3.org/ns/json-ld#context`` relation) or ``fetch(URL)`` for responses with other media types that have an alternate ``application/ld+json`` link. Fails if the response cannot be used.',
		argnames is ['ContentType', 'Links', 'DocumentURL', 'Action'],
		exceptions is [
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL')
		]
	]).

	select_document(ContentType, Links, DocumentURL, Action) :-
		(	ContentType == 'application/ld+json' ->
			Action = use_document(none)
		;	json_media_type(ContentType) ->
			context_links(Links, ContextLinks),
			(	ContextLinks == [] ->
				Action = use_document(none)
			;	ContextLinks = [link(URL, _)] ->
				resolve_iri(DocumentURL, URL, ContextURL),
				Action = use_document(ContextURL)
			;	throw_json_ld_error(multiple_context_link_headers, DocumentURL)
			)
		;	alternate_link(Links, URL) ->
			resolve_iri(DocumentURL, URL, AlternateURL),
			Action = fetch(AlternateURL)
		;	fail
		).

	alternate_link(Links, URL) :-
		member(link(URL, Parameters), Links),
		has_relation(Parameters, alternate),
		member(type-'application/ld+json', Parameters),
		!.

	json_media_type('application/json').
	json_media_type(ContentType) :-
		atom(ContentType),
		sub_atom(ContentType, _, 5, 0, '+json').

	context_links([], []).
	context_links([link(URL, Parameters)| Links], ContextLinks) :-
		(	has_relation(Parameters, 'http://www.w3.org/ns/json-ld#context') ->
			ContextLinks = [link(URL, Parameters)| ContextLinks1]
		;	ContextLinks = ContextLinks1
		),
		context_links(Links, ContextLinks1).

	has_relation(Parameters, Relation) :-
		memberchk(rel-Value, Parameters),
		atom_codes(Value, Codes),
		split_words(Codes, Words),
		member(Word, Words),
		atom_codes(Relation0, Word),
		lowercase_atom(Relation0, Relation1),
		lowercase_atom(Relation, Relation1),
		!.

	lowercase_atom(Atom, Lowercase) :-
		atom_codes(Atom, Codes),
		lowercase_codes(Codes, LowercaseCodes),
		atom_codes(Lowercase, LowercaseCodes).

	lowercase_codes([], []).
	lowercase_codes([Code0| Codes0], [Code| Codes]) :-
		(	Code0 >= 65,
			Code0 =< 90 ->
			Code is Code0 + 32
		;	Code = Code0
		),
		lowercase_codes(Codes0, Codes).

	split_words(Codes, Words) :-
		skip_spaces(Codes, Codes1),
		(	Codes1 == [] ->
			Words = []
		;	word(Codes1, Word, Rest),
			Words = [Word| Words1],
			split_words(Rest, Words1)
		).

	word([], [], []).
	word([Code| Codes], Word, Rest) :-
		(	Code == 32 ->
			Word = [],
			Rest = Codes
		;	Word = [Code| Word1],
			word(Codes, Word1, Rest)
		).

	skip_spaces([], []).
	skip_spaces([Code| Codes], Rest) :-
		(	Code == 32 ->
			skip_spaces(Codes, Rest)
		;	Rest = [Code| Codes]
		).

	parse_response_headers(Codes, ContentType, Links) :-
		lines(Codes, Lines),
		last_response_headers(Lines, [], Headers0),
		reverse(Headers0, Headers),
		content_type(Headers, ContentType),
		header_links(Headers, Links).

	lines([], []).
	lines([Code| Codes], [Line| Lines]) :-
		line([Code| Codes], Line0, Rest),
		strip_carriage_return(Line0, Line),
		lines(Rest, Lines).

	line([], [], []).
	line([Code| Codes], Line, Rest) :-
		(	Code == 10 ->
			Line = [],
			Rest = Codes
		;	Line = [Code| Line1],
			line(Codes, Line1, Rest)
		).

	strip_carriage_return(Line0, Line) :-
		(	append(Line, [13], Line0) ->
			true
		;	Line = Line0
		).

	last_response_headers([], Headers, Headers).
	last_response_headers([Line| Lines], Headers0, Headers) :-
		(	status_line(Line) ->
			last_response_headers(Lines, [], Headers)
		;	header_line(Line, Name, Value) ->
			last_response_headers(Lines, [Name-Value| Headers0], Headers)
		;	last_response_headers(Lines, Headers0, Headers)
		).

	status_line([0'H, 0'T, 0'T, 0'P, 0'/| _]).

	header_line(Line, Name, Value) :-
		append(NameCodes, [0':| ValueCodes0], Line),
		NameCodes \== [],
		!,
		lowercase_codes(NameCodes, LowercaseCodes),
		atom_codes(Name, LowercaseCodes),
		trim(ValueCodes0, Value).

	trim(Codes0, Codes) :-
		skip_whitespace(Codes0, Codes1),
		reverse(Codes1, Reversed1),
		skip_whitespace(Reversed1, Reversed),
		reverse(Reversed, Codes).

	skip_whitespace([], []).
	skip_whitespace([Code| Codes], Rest) :-
		(	( Code == 32; Code == 9 ) ->
			skip_whitespace(Codes, Rest)
		;	Rest = [Code| Codes]
		).

	content_type(Headers, ContentType) :-
		(	member('content-type'-Value, Headers) ->
			(	append(MediaCodes0, [0';| _], Value) ->
				true
			;	MediaCodes0 = Value
			),
			trim(MediaCodes0, MediaCodes),
			lowercase_codes(MediaCodes, LowercaseCodes),
			atom_codes(ContentType, LowercaseCodes)
		;	ContentType = none
		).

	header_links([], []).
	header_links([Name-Value| Headers], Links) :-
		(	Name == link,
			phrase(link_values(Links0), Value) ->
			append(Links0, Links1, Links)
		;	Links = Links1
		),
		header_links(Headers, Links1).

	link_values(Links) -->
		spaces,
		(	[0'<] ->
			uri_reference(Codes),
			{atom_codes(URL, Codes)},
			parameters(Parameters),
			{Links = [link(URL, Parameters)| Links1]},
			spaces,
			(	[0',] ->
				link_values(Links1)
			;	{Links1 = []}
			)
		;	{Links = []}
		).

	uri_reference(Codes) -->
		[Code],
		(	{Code == 0'>} ->
			{Codes = []}
		;	{Codes = [Code| Codes1]},
			uri_reference(Codes1)
		).

	parameters(Parameters) -->
		spaces,
		(	[0';] ->
			spaces,
			token(NameCodes),
			{NameCodes \== []},
			spaces,
			(	[0'=] ->
				spaces,
				parameter_value(ValueCodes)
			;	{ValueCodes = []}
			),
			{lowercase_codes(NameCodes, LowercaseCodes), atom_codes(Name, LowercaseCodes), atom_codes(Value, ValueCodes)},
			{Parameters = [Name-Value| Parameters1]},
			parameters(Parameters1)
		;	{Parameters = []}
		).

	parameter_value(Codes) -->
		(	[0'"] ->
			quoted_string(Codes)
		;	token(Codes)
		).

	quoted_string(Codes) -->
		[Code],
		(	{Code == 0'"} ->
			{Codes = []}
		;	{Code == 0'\\} ->
			[Escaped],
			{Codes = [Escaped| Codes1]},
			quoted_string(Codes1)
		;	{Codes = [Code| Codes1]},
			quoted_string(Codes1)
		).

	token(Codes) -->
		(	[Code],
			{token_code(Code)} ->
			{Codes = [Code| Codes1]},
			token(Codes1)
		;	{Codes = []}
		).

	token_code(Code) :-
		Code > 32,
		Code \== 0';,
		Code \== 0',,
		Code \== 0'=,
		Code \== 0'",
		Code \== 0'<,
		Code \== 0'>.

	spaces -->
		(	[Code],
			{Code == 32; Code == 9} ->
			spaces
		;	[]
		).

:- end_object.
