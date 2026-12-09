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


:- protocol(json_ld_protocol).

	:- info([
		version is 2:1:0,
		author is 'Paulo Moura',
		date is 2026-12-09,
		comment is 'JSON-LD 1.1 parser, generator, and processor protocol.',
		remarks is [
			'Documents' - 'Documents, contexts, and frames are terms as returned by the ``parse/2`` predicate (in the representation selected by the parameters of the ``json_ld`` object). The documents processed by the ``expand/2-3``, ``compact/3-4``, ``flatten/2-4``, and ``frame/3-4`` predicates must be JSON-LD documents (e.g. not the expanded form of a document with a keyword-like IRI mapped to a ``null`` ``@id``, as that is not valid JSON-LD). A document, context, or frame can also be given as ``url(URL)``, in which case it is loaded using the document loader. When a document is loaded this way, its (final) URL is used as the base IRI unless the ``base/1`` option is given, and a context linked using an HTTP ``Link`` header with the ``http://www.w3.org/ns/json-ld#context`` relation is applied.'
		]
	]).

	:- public(parse/2).
	:- mode(parse(++compound, --term), one_or_error).
	:- info(parse/2, [
		comment is 'Parses a JSON-LD document from the given source (``file(Path)``, ``stream(Stream)``, ``codes(List)``, ``chars(List)``, or ``atom(Atom)``) into a term.',
		argnames is ['Source', 'Term'],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a valid source' - domain_error(json_ld_source, 'Source')
		]
	]).

	:- public(generate/2).
	:- mode(generate(+compound, ++term), one_or_error).
	:- info(generate/2, [
		comment is 'Generates the content using the representation specified in the first argument (``file(Path)``, ``stream(Stream)``, ``codes(List)``, ``chars(List)``, or ``atom(Atom)``) for the term in the second argument.',
		argnames is ['Sink', 'Term'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` cannot be generated' - domain_error(json_ld_sink, 'Sink')
		]
	]).

	:- public(expand/2).
	:- mode(expand(+term, --list), one_or_error).
	:- info(expand/2, [
		comment is 'Expands a parsed JSON-LD document using default options. Expansion removes the context and represents all properties and types as full IRIs. The result is a list of node objects in expanded document form.',
		argnames is ['Document', 'Expanded'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error
		]
	]).

	:- public(expand/3).
	:- mode(expand(+term, --list, +list(compound)), one_or_error).
	:- info(expand/3, [
		comment is 'Expands a parsed JSON-LD document using the given options.',
		argnames is ['Document', 'Expanded', 'Options'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element of ``Options`` is a variable' - instantiation_error,
			'An element of ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		],
		remarks is [
			'Option base(IRI)' - 'Base IRI used to resolve relative IRIs. The default is no base IRI (or the URL of the document when it is given as ``url(URL)``).',
			'Option processing_mode(Mode)' - 'Processing mode. Valid values are ``\'1.1\'`` (default) and ``\'1.0\'``.',
			'Option expand_context(Context)' - 'Context applied before the context found in the document.',
			'Option document_loader(Loader)' - 'Used to load remote contexts and the documents, contexts, and frames given as ``url(URL)``. The default is ``default``: ``file:`` URLs and plain paths are read from the file system and ``http:`` and ``https:`` URLs are fetched using the ``curl`` command-line tool (which must be in the path). Responses with the ``application/json`` media type (or any media type with the ``+json`` suffix) can link a context using a ``Link`` header; responses with other media types can link an alternate ``application/ld+json`` document using a ``Link`` header with the ``alternate`` relation. Applications can also pass an object implementing a ``load/3`` predicate (``load(URL, Document, Metadata)``) that takes a URL and returns the parsed document and a list of metadata terms (``document_url(URL)`` for the final URL after redirects, ``content_type(MediaType)``, and ``context_url(URL)`` for a context linked by the document), or a ``load/2`` predicate (``load(URL, Document)``) when no metadata is needed.',
			'Option ordered(Boolean)' - 'If true, orders the keys of the objects lexicographically. The default is ``false``.'
		]
	]).

	:- public(compact/3).
	:- mode(compact(+term, +term, --term), one_or_error).
	:- info(compact/3, [
		comment is 'Compacts a JSON-LD document using the given context and default options. The document is expanded first. Compaction applies the context to shorten IRIs to terms or compact IRIs.',
		argnames is ['Document', 'Context', 'Compacted'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Context`` is a variable' - instantiation_error
		]
	]).

	:- public(compact/4).
	:- mode(compact(+term, +term, --term, +list(compound)), one_or_error).
	:- info(compact/4, [
		comment is 'Compacts a JSON-LD document using the given context and options. The document is expanded first. The context can be a context or an object with a ``@context`` entry. The result includes the context unless it is empty.',
		argnames is ['Document', 'Context', 'Compacted', 'Options'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Context`` is a variable' - instantiation_error,
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element of ``Options`` is a variable' - instantiation_error,
			'An element of ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		],
		remarks is [
			'Option base(IRI)' - 'Base IRI used to resolve relative IRIs. The default is no base IRI (or the URL of the document when it is given as ``url(URL)``).',
			'Option processing_mode(Mode)' - 'Processing mode. Valid values are ``\'1.1\'`` (default) and ``\'1.0\'``.',
			'Option expand_context(Context)' - 'Context applied before the context found in the document.',
			'Option document_loader(Loader)' - 'Used to load remote contexts and the documents, contexts, and frames given as ``url(URL)``. The default is ``default``. See the ``expand/3`` predicate for details.',
			'Option ordered(Boolean)' - 'If true, orders the keys of the objects lexicographically. The default is ``false``.',
			'Option compact_arrays(Boolean)' - 'If true (default), single-element arrays are compacted to their element.',
			'Option compact_to_relative(Boolean)' - 'If true (default), compacts IRIs to relative IRIs against the base IRI.'
		]
	]).

	:- public(flatten/2).
	:- mode(flatten(+term, --term), one_or_error).
	:- info(flatten/2, [
		comment is 'Flattens a JSON-LD document using default options. Flattening collects all node objects into a flat array (named graphs are node objects with a ``@graph`` entry), with nested nodes replaced by references. Blank node identifiers are generated for nodes without ``@id`` and the existing ones are relabeled.',
		argnames is ['Document', 'Flattened'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error
		]
	]).

	:- public(flatten/3).
	:- mode(flatten(+term, +term, --term), one_or_error).
	:- info(flatten/3, [
		comment is 'Flattens a JSON-LD document and compacts the result using the given context (``@null`` for no context, which is the same as ``flatten/2``) and default options. The compacted result is an object with a ``@graph`` entry.',
		argnames is ['Document', 'Context', 'Flattened'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Context`` is a variable' - instantiation_error
		]
	]).

	:- public(flatten/4).
	:- mode(flatten(+term, +term, --term, +list(compound)), one_or_error).
	:- info(flatten/4, [
		comment is 'Flattens a JSON-LD document using the given options and compacts the result using the given context (``@null`` for no context).',
		argnames is ['Document', 'Context', 'Flattened', 'Options'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Context`` is a variable' - instantiation_error,
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element of ``Options`` is a variable' - instantiation_error,
			'An element of ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		],
		remarks is [
			'Option base(IRI)' - 'Base IRI used to resolve relative IRIs. The default is no base IRI (or the URL of the document when it is given as ``url(URL)``).',
			'Option processing_mode(Mode)' - 'Processing mode. Valid values are ``\'1.1\'`` (default) and ``\'1.0\'``.',
			'Option expand_context(Context)' - 'Context applied before the context found in the document.',
			'Option document_loader(Loader)' - 'Used to load remote contexts and the documents, contexts, and frames given as ``url(URL)``. The default is ``default``. See the ``expand/3`` predicate for details.',
			'Option ordered(Boolean)' - 'If true, orders the keys of the objects lexicographically. The default is ``false``.',
			'Option compact_arrays(Boolean)' - 'If true (default), single-element arrays are compacted to their element.',
			'Option compact_to_relative(Boolean)' - 'If true (default), compacts IRIs to relative IRIs against the base IRI.'
		]
	]).

	:- public(frame/3).
	:- mode(frame(+term, +term, --term), one_or_error).
	:- info(frame/3, [
		comment is 'Frames a JSON-LD document using the given frame and default options. The result is compacted using the context of the frame, if any, and, by default, contained in a ``@graph`` entry.',
		argnames is ['Document', 'Frame', 'Framed'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Frame`` is a variable' - instantiation_error
		]
	]).

	:- public(frame/4).
	:- mode(frame(+term, +term, --term, +list(compound)), one_or_error).
	:- info(frame/4, [
		comment is 'Frames a JSON-LD document using the given frame and options.',
		argnames is ['Document', 'Frame', 'Framed', 'Options'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Frame`` is a variable' - instantiation_error,
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element of ``Options`` is a variable' - instantiation_error,
			'An element of ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		],
		remarks is [
			'Option base(IRI)' - 'Base IRI used to resolve relative IRIs. The default is no base IRI (or the URL of the document when it is given as ``url(URL)``).',
			'Option processing_mode(Mode)' - 'Processing mode. Valid values are ``\'1.1\'`` (default) and ``\'1.0\'``.',
			'Option expand_context(Context)' - 'Context applied before the context found in the document.',
			'Option document_loader(Loader)' - 'Used to load remote contexts and the documents, contexts, and frames given as ``url(URL)``. The default is ``default``. See the ``expand/3`` predicate for details.',
			'Option ordered(Boolean)' - 'If true, orders the keys of the objects lexicographically. The default is ``false``.',
			'Option compact_arrays(Boolean)' - 'If true (default), single-element arrays are compacted to their element.',
			'Option compact_to_relative(Boolean)' - 'If true (default), compacts IRIs to relative IRIs against the base IRI.',
			'Option embed(Embed)' - 'Default embed mode of the frame. Valid values are ``true``, ``false``, ``\'@always\'``, ``\'@once\'`` (default), ``\'@never\'``, and ``\'@last\'`` (the same as ``\'@once\'``). Overridden by the ``@embed`` frame keyword.',
			'Option explicit(Boolean)' - 'Default explicit inclusion flag. If true, only the properties in the frame are included in the output. The default is ``false``. Overridden by the ``@explicit`` frame keyword.',
			'Option require_all(Boolean)' - 'Default require all flag. If true, all properties in the frame must match for a node to be selected. The default is ``false``. Overridden by the ``@requireAll`` frame keyword.',
			'Option omit_default(Boolean)' - 'Default omit default flag. If true, properties with default values that are not in the matched node are omitted from the output. The default is ``false``. Overridden by the ``@omitDefault`` frame keyword.',
			'Option omit_graph(Boolean)' - 'If true (default), the ``@graph`` entry is omitted from the output when there is a single matching node.',
			'Option prune_blank_node_identifiers(Boolean)' - 'If true (default), blank node identifiers that are referenced only once are removed from the output.'
		]
	]).

:- end_protocol.
