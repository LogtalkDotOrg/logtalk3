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


:- object(json_ld_loader(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_)).

	:- info([
		version is 2:0:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internal remote document loader. Documents are read from local files (``file:`` URLs and paths) or, for ``http:`` and ``https:`` URLs, fetched using the ``curl`` command-line tool. Applications can override the loader using an object implementing a ``load/3`` predicate (or a ``load/2`` predicate when no metadata needs to be returned). Not part of the public API of the ``json_ld`` library.',
		parameters is [
			'ObjectRepresentation' - 'Object representation. Possible values are ``curly`` and ``list``.',
			'PairRepresentation' - 'Pair representation. Possible values are ``dash``, ``equal``, and ``colon``.',
			'StringRepresentation' - 'Text representation. Possible values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- uses(json(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_), [
		parse/2 as json_parse/2
	]).

	:- uses(json_ld_terms(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_), [
		to_canonical_form/2
	]).

	:- uses(json_ld_http_headers, [
		parse_response_headers/3, select_document/4
	]).

	:- uses(json_ld_utils, [
		throw_json_ld_error/2
	]).

	:- uses(os, [
		delete_file/1, file_exists/1, path_concat/3, pid/1, shell/2, temporary_directory/1, wall_time/1
	]).

	:- uses(reader, [
		file_to_codes/2, file_to_bytes/2
	]).

	:- uses(list, [
		member/2
	]).

	:- public(load_document/4).
	:- mode(load_document(+term, +atom, -term, -list(compound)), one_or_error).
	:- info(load_document/4, [
		comment is 'Loads a remote document given a loader (``default`` or an object implementing a ``load/3`` or a ``load/2`` predicate that takes a URL and returns a parsed document in the representation of the ``json_ld`` object plus, in the case of ``load/3``, a list of metadata terms) and its URL. Returns the document in the canonical representation and the metadata: ``document_url(URL)`` (the final URL after redirects), ``content_type(MediaType)``, and ``context_url(URL)`` (a context linked using an HTTP ``Link`` header). Exceptions from custom loaders and from ``to_canonical_form/2`` in ``json_ld_terms`` are propagated.',
		argnames is ['Loader', 'URL', 'Document', 'Metadata'],
		exceptions is [
			'The document returned by ``Loader`` is not a ground term' - instantiation_error,
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'The local document source ``Source`` does not contain parsable JSON' - domain_error(json, 'Source'),
			'A term or subterm ``Term`` returned by ``Loader`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The file ``Path`` cannot be opened for reading' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'The document loader object ``Loader`` does not exist' - existence_error(object, 'Loader'),
			'The document loader ``Loader`` declares neither ``load/3`` nor ``load/2``' - existence_error(predicate_declaration, load/2)
		]
	]).

	:- public(load/4).
	:- mode(load(+term, +atom, -term, -atom), one_or_error).
	:- info(load/4, [
		comment is 'Loads a document given a loader and its URL. Returns the document in the canonical representation and its final URL. Exceptions from custom loaders and from ``to_canonical_form/2`` in ``json_ld_terms`` are propagated.',
		argnames is ['Loader', 'URL', 'Document', 'DocumentURL'],
		exceptions is [
			'The document returned by ``Loader`` is not a ground term' - instantiation_error,
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'The local document source ``Source`` does not contain parsable JSON' - domain_error(json, 'Source'),
			'A term or subterm ``Term`` returned by ``Loader`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The file ``Path`` cannot be opened for reading' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'The document loader object ``Loader`` does not exist' - existence_error(object, 'Loader'),
			'The document loader ``Loader`` declares neither ``load/3`` nor ``load/2``' - existence_error(predicate_declaration, load/2)
		]
	]).

	load(Loader, URL, Document, DocumentURL) :-
		load_document(Loader, URL, Document, Metadata),
		(	member(document_url(DocumentURL0), Metadata) ->
			DocumentURL = DocumentURL0
		;	DocumentURL = URL
		).

	load_document(default, URL, Document, Metadata) :-
		!,
		load_default(URL, Term, Metadata),
		to_canonical_form(Term, Document).
	load_document(Loader, URL, Document, Metadata) :-
		(	Loader::current_predicate(load/3) ->
			(	Loader::load(URL, Term, Metadata0) ->
				true
			;	throw_json_ld_error(loading_document_failed, URL)
			)
		;	(	Loader::load(URL, Term) ->
				true
			;	throw_json_ld_error(loading_document_failed, URL)
			),
			Metadata0 = []
		),
		to_canonical_form(Term, Document),
		(	member(document_url(_), Metadata0) ->
			Metadata = Metadata0
		;	Metadata = [document_url(URL)| Metadata0]
		).

	load_default(URL, Term, Metadata) :-
		(	http_url(URL) ->
			load_http(URL, true, Term, Metadata)
		;	file_path(URL, Path),
			(	read_json_document(Path, Term) ->
				true
			;	throw_json_ld_error(loading_document_failed, URL)
			),
			Metadata = [document_url(URL)]
		).

	read_json_document(Path, Term) :-
		(	_StringRepresentation_ \== atom,
			current_logtalk_flag(unicode, unsupported) ->
			file_to_bytes(Path, Bytes),
			utf_8_character_set::bytes_to_codes(Bytes, Codes),
			json_parse(codes(Codes), Term)
		;	json_parse(file(Path), Term)
		).

	http_url(URL) :-
		(	sub_atom(URL, 0, _, _, 'http://')
		;	sub_atom(URL, 0, _, _, 'https://')
		),
		!.

	file_path(URL, Path) :-
		(	sub_atom(URL, 0, _, _, 'file:///') ->
			sub_atom(URL, 7, _, 0, Path)
		;	sub_atom(URL, 0, _, _, 'file://localhost/') ->
			sub_atom(URL, 16, _, 0, Path)
		;	sub_atom(URL, 0, _, _, 'file:') ->
			sub_atom(URL, 5, _, 0, Path)
		;	Path = URL
		).

	% FollowAlternate is true when a link to an alternate JSON-LD representation can still be followed
	load_http(URL, FollowAlternate, Term, Metadata) :-
		(	safe_url(URL) ->
			true
		;	domain_error(json_ld_url, URL)
		),
		temporary_directory(Directory),
		pid(PID),
		wall_time(Time),
		TimeInteger is truncate(Time * 1000),
		number_codes(PID, PIDCodes),
		atom_codes(PIDAtom, PIDCodes),
		number_codes(TimeInteger, TimeCodes),
		atom_codes(TimeAtom, TimeCodes),
		concatenate_atoms(['json_ld_', PIDAtom, '_', TimeAtom], '', Prefix),
		concatenate_atoms([Prefix, '.json'], '', BodyName),
		concatenate_atoms([Prefix, '.headers'], '', HeadersName),
		concatenate_atoms([Prefix, '.url'], '', URLName),
		path_concat(Directory, BodyName, BodyFile),
		path_concat(Directory, HeadersName, HeadersFile),
		path_concat(Directory, URLName, URLFile),
		concatenate_atoms(
			[
				'curl --silent --show-error --fail --location --max-redirs 10 --max-time 60',
				' --header ''Accept: application/ld+json, application/json;q=0.9''',
				' --dump-header ''', HeadersFile, '''',
				' --output ''', BodyFile, '''',
				' --write-out ''%{url_effective}''',
				' ''', URL, ''' > ''', URLFile, ''''
			],
			'', Command
		),
		Files = [BodyFile, HeadersFile, URLFile],
		catch(
			fetch(Command, URL, FollowAlternate, BodyFile, HeadersFile, URLFile, Term, Metadata),
			Error,
			(cleanup(Files), throw(Error))
		),
		cleanup(Files).

	fetch(Command, URL, FollowAlternate, BodyFile, HeadersFile, URLFile, Term, Metadata) :-
		shell(Command, Status),
		(	Status == 0,
			file_exists(HeadersFile) ->
			true
		;	throw_json_ld_error(loading_document_failed, URL)
		),
		(	file_exists(URLFile),
			file_to_codes(URLFile, URLCodes),
			URLCodes \== [] ->
			atom_codes(DocumentURL, URLCodes)
		;	DocumentURL = URL
		),
		file_to_codes(HeadersFile, HeaderCodes),
		parse_response_headers(HeaderCodes, ContentType, Links),
		(	select_document(ContentType, Links, DocumentURL, Action) ->
			true
		;	throw_json_ld_error(loading_document_failed, URL)
		),
		(	Action = fetch(AlternateURL) ->
			(	FollowAlternate == true ->
				load_http(AlternateURL, false, Term, Metadata)
			;	throw_json_ld_error(loading_document_failed, URL)
			)
		;	Action = use_document(ContextURL),
			(	catch(read_json_document(BodyFile, Term), _, fail) ->
				true
			;	throw_json_ld_error(loading_document_failed, URL)
			),
			Metadata0 = [document_url(DocumentURL), content_type(ContentType)],
			(	ContextURL == none ->
				Metadata = Metadata0
			;	Metadata = [context_url(ContextURL)| Metadata0]
			)
		).

	cleanup([]).
	cleanup([File| Files]) :-
		(	file_exists(File) ->
			delete_file(File)
		;	true
		),
		cleanup(Files).

	safe_url(URL) :-
		atom_codes(URL, Codes),
		safe_codes(Codes).

	safe_codes([]).
	safe_codes([Code| Codes]) :-
		Code > 32,
		Code \== 39,
		Code \== 34,
		Code \== 96,
		Code \== 92,
		Code \== 127,
		safe_codes(Codes).

	concatenate_atoms([], Atom, Atom).
	concatenate_atoms([Head| Tail], Atom0, Atom) :-
		atom_concat(Atom0, Head, Atom1),
		concatenate_atoms(Tail, Atom1, Atom).

:- end_object.
