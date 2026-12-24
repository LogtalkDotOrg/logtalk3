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
		version is 2:1:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'JSON-LD 1.1 parser, generator, and processor protocol.',
		remarks is [
			'Input and output errors' - 'File and stream operations propagate backend I/O errors. The processing predicates also propagate the conversion errors documented for ``to_canonical_form/2`` and ``from_canonical_form/2`` in ``json_ld_terms``. For ``url(URL)`` inputs, exceptions from ``load_document/4`` in ``json_ld_loader``, including exceptions from a custom loader, are propagated. When loading a remote context, the processor instead wraps a loader exception in ``domain_error(json_ld_loading_remote_context_failed, error(URL, Error))``.',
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
			'The file name ``Path``, stream ``Stream`` or input text in ``Source`` is a variable' - instantiation_error,
			'An element ``Char`` of the list ``Chars`` in ``chars(Chars)`` is a variable' - instantiation_error,
			'An element ``Char`` of the list ``Chars`` in ``chars(Chars)`` is neither a variable nor a character' - type_error(character, 'Char'),
			'``Source`` is neither a variable nor a valid source' - domain_error(json_ld_source, 'Source'),
			'``Source`` is a valid source term but does not contain parsable JSON' - domain_error(json, 'Source'),
			'The file ``Path`` cannot be opened for reading' - permission_error(open, source_sink, 'Path'),
			'The stream ``Stream`` cannot be read' - permission_error(input, stream, 'Stream'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'The stream ``Stream`` does not exist' - existence_error(stream, 'Stream'),
			'A character code cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(generate/2).
	:- mode(generate(+compound, ++term), one_or_error).
	:- info(generate/2, [
		comment is 'Generates the content using the representation specified in the first argument (``file(Path)``, ``stream(Stream)``, ``codes(List)``, ``chars(List)``, or ``atom(Atom)``) for the term in the second argument.',
		argnames is ['Sink', 'Term'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Term`` is not a ground term' - instantiation_error,
			'The file name ``Path`` or stream ``Stream`` in ``Sink`` is a variable' - instantiation_error,
			'An element ``Char`` of the list ``Chars`` in ``chars(Chars)`` is neither a variable nor a character' - type_error(character, 'Char'),
			'``Sink`` is neither a variable nor a valid sink' - domain_error(json_ld_sink, 'Sink'),
			'A JSON version of ``Term`` cannot be generated' - domain_error(json_term, 'Term'),
			'The file ``Path`` cannot be opened for writing' - permission_error(open, source_sink, 'Path'),
			'The stream ``Stream`` cannot be written to' - permission_error(output, stream, 'Stream'),
			'The parent directory of the file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'The stream ``Stream`` does not exist' - existence_error(stream, 'Stream'),
			'A character code cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(expand/2).
	:- mode(expand(+term, --list), one_or_error).
	:- info(expand/2, [
		comment is 'Expands a parsed JSON-LD document using default options. Expansion removes the context and represents all properties and types as full IRIs. The result is a list of node objects in expanded document form. The context processing and expansion errors documented for ``expand/3`` also apply with the default options.',
		argnames is ['Document', 'Expanded'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'A character code cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(expand/3).
	:- mode(expand(+term, --list, +list(compound)), one_or_error).
	:- info(expand/3, [
		comment is 'Expands a parsed JSON-LD document using the given options.',
		argnames is ['Document', 'Expanded', 'Options'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'A local context item ``Context`` is neither null, a string, nor an object' - domain_error(json_ld_invalid_local_context, 'Context'),
			'A null context would remove protected terms' - domain_error(json_ld_invalid_context_nullification, json_literal(null)),
			'Loading the remote context at ``URL`` would exceed the context limit' - domain_error(json_ld_context_overflow, 'URL'),
			'No loader is configured or the loader fails to load the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, 'URL'),
			'The loader throws ``Error`` while loading the remote context at ``URL``' - domain_error(json_ld_loading_remote_context_failed, error('URL', 'Error')),
			'The remote document at ``URL`` has no ``@context`` entry' - domain_error(json_ld_invalid_remote_context, 'URL'),
			'The context imported from ``ImportURL`` is not an object' - domain_error(json_ld_invalid_remote_context, 'ImportURL'),
			'The ``@import`` value is not a string' - domain_error(json_ld_invalid_import_value, 'Import'),
			'The context imported from ``ImportURL`` contains another ``@import``' - domain_error(json_ld_invalid_context_entry, 'ImportURL'),
			'A context entry with value ``EntryValue`` requires JSON-LD 1.1 processing' - domain_error(json_ld_invalid_context_entry, 'EntryValue'),
			'The ``@version`` value is not the number 1.1' - domain_error(json_ld_context_version, 'Version'),
			'The context specifies version 1.1 in JSON-LD 1.0 processing mode' - domain_error(json_ld_processing_mode_conflict, 'Version'),
			'The ``@propagate`` value is not a boolean or propagation is unsupported in the processing mode' - domain_error(json_ld_context_propagate, 'PropagateValue'),
			'The default ``@protected`` value is not a boolean' - domain_error(json_ld_context_protected, 'ProtectedValue'),
			'The ``@base`` value is invalid or cannot be resolved' - domain_error(json_ld_context_base, 'BaseValue'),
			'The ``@vocab`` value is invalid for the processing mode' - domain_error(json_ld_context_vocab, 'VocabValue'),
			'The default language is neither a string nor null' - domain_error(json_ld_context_language, 'LanguageValue'),
			'The default direction is neither ``ltr``, ``rtl``, nor null' - domain_error(json_ld_context_direction, 'DirectionValue'),
			'The IRI mapping for a term depends on itself' - domain_error(json_ld_cyclic_iri_mapping, 'Term'),
			'A term definition attempts to redefine a keyword' - domain_error(json_ld_keyword_redefinition, 'Term'),
			'A term definition changes a protected term' - domain_error(json_ld_protected_term_redefinition, 'Term'),
			'The term is empty or its definition has an invalid form' - domain_error(json_ld_invalid_term_definition, 'Definition'),
			'``Key`` is an atom but not a valid key in a term definition' - domain_error(json_ld_invalid_term_definition, 'Key'),
			'A term definition entry with value ``EntryValue`` requires JSON-LD 1.1 processing' - domain_error(json_ld_invalid_term_definition, 'EntryValue'),
			'An ``@index`` entry has no matching ``@index`` container' - domain_error(json_ld_invalid_term_definition, '@index'),
			'The index mapping ``IndexValue`` is not a string or does not expand to an absolute IRI' - domain_error(json_ld_invalid_term_definition, 'IndexValue'),
			'The term cannot be used with the specified ``@prefix`` flag' - domain_error(json_ld_invalid_term_definition, 'Term'),
			'The ``@protected`` value in a term definition is not a boolean' - domain_error(json_ld_invalid_protected_value, 'ProtectedValue'),
			'The ``@type`` mapping is invalid' - domain_error(json_ld_invalid_type_mapping, 'TypeValue'),
			'The type mapping is incompatible with an ``@type`` container' - domain_error(json_ld_invalid_type_mapping, 'Type'),
			'A reverse property definition also specifies ``@id`` or ``@nest``' - domain_error(json_ld_invalid_reverse_property, 'Term'),
			'The container mapping is invalid for a reverse property' - domain_error(json_ld_invalid_reverse_property, 'ContainerValue'),
			'The ``@reverse`` value is not a valid IRI mapping' - domain_error(json_ld_invalid_iri_mapping, 'ReverseValue'),
			'The ``@id`` value is not a valid IRI mapping' - domain_error(json_ld_invalid_iri_mapping, 'IdValue'),
			'A term has no valid IRI mapping or expands inconsistently' - domain_error(json_ld_invalid_iri_mapping, 'Term'),
			'A term aliases ``@context``' - domain_error(json_ld_invalid_keyword_alias, 'Term'),
			'The ``@container`` mapping is invalid for the processing mode' - domain_error(json_ld_invalid_container_mapping, 'ContainerValue'),
			'Processing a scoped context throws ``Error``' - domain_error(json_ld_invalid_scoped_context, 'Error'),
			'A language mapping is neither a string nor null' - domain_error(json_ld_invalid_language_mapping, 'LanguageValue'),
			'A direction mapping is neither ``ltr``, ``rtl``, nor null' - domain_error(json_ld_invalid_base_direction, 'DirectionValue'),
			'The ``@nest`` mapping is not a string or names a keyword other than ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestValue'),
			'The ``@prefix`` value is not a boolean' - domain_error(json_ld_invalid_prefix_value, 'PrefixValue'),
			'A property in a reverse property map expands to the keyword ``ExpandedProperty``' - domain_error(json_ld_invalid_reverse_property_map, 'ExpandedProperty'),
			'Two keys expand to the same keyword ``ExpandedProperty`` where only one occurrence is allowed' - domain_error(json_ld_colliding_keywords, 'ExpandedProperty'),
			'The ``@id`` value is not a string or an allowed frame identifier' - domain_error(json_ld_invalid_id_value, 'IdValue'),
			'The ``@type`` value is not a string, an array of strings, or an allowed frame type' - domain_error(json_ld_invalid_type_value, 'TypeValue'),
			'The expansion of the ``@included`` value ``IncludedValue`` contains an item that is not a node object' - domain_error(json_ld_invalid_included_value, 'IncludedValue'),
			'The ``@value`` entry is not a scalar or an allowed JSON or frame value' - domain_error(json_ld_invalid_value_object_value, 'Value'),
			'The ``@language`` value is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_string, 'Language'),
			'The ``@direction`` value is not ``ltr``, ``rtl``, or an allowed frame value' - domain_error(json_ld_invalid_base_direction, 'Direction'),
			'The ``@index`` value is not a string' - domain_error(json_ld_invalid_index_value, 'Index'),
			'The ``@reverse`` value is not an object' - domain_error(json_ld_invalid_reverse_value, 'ReverseValue'),
			'An item ``Item`` of a reverse property is a value object or a list object' - domain_error(json_ld_invalid_reverse_property_value, 'Item'),
			'An item ``Item`` of a language map is neither a string nor null' - domain_error(json_ld_invalid_language_map_value, 'Item'),
			'An ``@nest`` item ``Nested`` is not an object or contains a key that expands to ``@value``' - domain_error(json_ld_nest_value, 'Nested'),
			'A value object contains disallowed or incompatible entries' - domain_error(json_ld_invalid_value_object, 'ValueObject'),
			'The expanded types of a value object do not specify a single valid datatype' - domain_error(json_ld_invalid_typed_value, 'Types'),
			'A value with a language or direction is not a string or an allowed frame value' - domain_error(json_ld_invalid_language_tagged_value, 'Value'),
			'A set or list object contains an unexpected property' - domain_error(json_ld_invalid_set_or_list_object, 'SetOrListObject'),
			'The document loader object ``Loader`` does not exist' - existence_error(object, 'Loader'),
			'The document loader ``Loader`` declares neither ``load/3`` nor ``load/2``' - existence_error(predicate_declaration, load/2),
			'A character code cannot be represented by the backend' - representation_error(character_code)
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
		comment is 'Compacts a JSON-LD document using the given context and default options. The document is expanded first. Compaction applies the context to shorten IRIs to terms or compact IRIs. The context processing and expansion errors documented for ``expand/3`` also apply with the default options.',
		argnames is ['Document', 'Context', 'Compacted'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Context`` is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty'),
			'A character code cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(compact/4).
	:- mode(compact(+term, +term, --term, +list(compound)), one_or_error).
	:- info(compact/4, [
		comment is 'Compacts a JSON-LD document using the given context and options. The document is expanded first. The context can be a context or an object with a ``@context`` entry. The result includes the context unless it is empty. The context processing and expansion errors documented for ``expand/3`` also apply.',
		argnames is ['Document', 'Context', 'Compacted', 'Options'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Context`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty'),
			'The document loader object ``Loader`` does not exist' - existence_error(object, 'Loader'),
			'The document loader ``Loader`` declares neither ``load/3`` nor ``load/2``' - existence_error(predicate_declaration, load/2),
			'A character code cannot be represented by the backend' - representation_error(character_code)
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
		comment is 'Flattens a JSON-LD document using default options. Flattening collects all node objects into a flat array (named graphs are node objects with a ``@graph`` entry), with nested nodes replaced by references. Blank node identifiers are generated for nodes without ``@id`` and the existing ones are relabeled. The context processing and expansion errors documented for ``expand/3`` also apply with the default options.',
		argnames is ['Document', 'Flattened'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'Two node objects with the same identifier ``Id`` have different ``@index`` values' - domain_error(json_ld_conflicting_indexes, 'Id'),
			'A character code cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(flatten/3).
	:- mode(flatten(+term, +term, --term), one_or_error).
	:- info(flatten/3, [
		comment is 'Flattens a JSON-LD document and compacts the result using the given context (``@null`` for no context, which is the same as ``flatten/2``) and default options. The compacted result is an object with a ``@graph`` entry. The context processing and expansion errors documented for ``expand/3`` also apply with the default options.',
		argnames is ['Document', 'Context', 'Flattened'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Context`` is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty'),
			'Two node objects with the same identifier ``Id`` have different ``@index`` values' - domain_error(json_ld_conflicting_indexes, 'Id'),
			'A character code cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(flatten/4).
	:- mode(flatten(+term, +term, --term, +list(compound)), one_or_error).
	:- info(flatten/4, [
		comment is 'Flattens a JSON-LD document using the given options and compacts the result using the given context (``@null`` for no context). The context processing and expansion errors documented for ``expand/3`` also apply.',
		argnames is ['Document', 'Context', 'Flattened', 'Options'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Context`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty'),
			'Two node objects with the same identifier ``Id`` have different ``@index`` values' - domain_error(json_ld_conflicting_indexes, 'Id'),
			'The document loader object ``Loader`` does not exist' - existence_error(object, 'Loader'),
			'The document loader ``Loader`` declares neither ``load/3`` nor ``load/2``' - existence_error(predicate_declaration, load/2),
			'A character code cannot be represented by the backend' - representation_error(character_code)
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
		comment is 'Frames a JSON-LD document using the given frame and default options. The result is compacted using the context of the frame, if any, and, by default, contained in a ``@graph`` entry. The context processing and expansion errors documented for ``expand/3`` also apply with the default options.',
		argnames is ['Document', 'Frame', 'Framed'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Frame`` is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty'),
			'``Frame`` is neither an object nor an array, or its expansion contains more than one item or a non-object' - domain_error(json_ld_invalid_frame, 'Frame'),
			'An ``@id`` or ``@type`` value ``IdOrTypeValue`` in ``Frame`` contains a blank node identifier' - domain_error(json_ld_invalid_frame, 'IdOrTypeValue'),
			'``EmbedValue`` is not a valid value for the ``@embed`` flag' - domain_error(json_ld_invalid_embed_value, 'EmbedValue'),
			'The value ``FlagValue`` of the ``@explicit``, ``@requireAll`` or ``@omitDefault`` flag is not a boolean' - domain_error(json_ld_framing_boolean, 'FlagValue'),
			'Two node objects with the same identifier ``Id`` have different ``@index`` values' - domain_error(json_ld_conflicting_indexes, 'Id'),
			'A character code cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(frame/4).
	:- mode(frame(+term, +term, --term, +list(compound)), one_or_error).
	:- info(frame/4, [
		comment is 'Frames a JSON-LD document using the given frame and options. The context processing and expansion errors documented for ``expand/3`` also apply.',
		argnames is ['Document', 'Frame', 'Framed', 'Options'],
		exceptions is [
			'``Document`` is a variable' - instantiation_error,
			'``Frame`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'A JSON value in the input is a variable' - instantiation_error,
			'``URL`` in ``url(URL)`` is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``URL`` in ``url(URL)`` is neither a variable nor an atom' - type_error(atom, 'URL'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'An input term or subterm ``Term`` is not a valid JSON term in the selected representation' - domain_error(json_term, 'Term'),
			'The HTTP or HTTPS URL ``URL`` contains a character rejected by the default loader' - domain_error(json_ld_url, 'URL'),
			'The document at ``URL`` cannot be loaded or is not usable' - domain_error(json_ld_loading_document_failed, 'URL'),
			'The response for ``DocumentURL`` has more than one context link' - domain_error(json_ld_multiple_context_link_headers, 'DocumentURL'),
			'``IRI`` can be mistaken for a compact IRI using a prefix from the active context' - domain_error(json_ld_iri_confused_with_prefix, 'IRI'),
			'``NestTerm`` is neither ``@nest`` nor an alias for ``@nest``' - domain_error(json_ld_invalid_nest_value, 'NestTerm'),
			'Compaction would add a second list to the property ``ItemActiveProperty`` with an ``@list`` container' - domain_error(json_ld_compaction_to_list_of_lists, 'ItemActiveProperty'),
			'``Frame`` is neither an object nor an array, or its expansion contains more than one item or a non-object' - domain_error(json_ld_invalid_frame, 'Frame'),
			'An ``@id`` or ``@type`` value ``IdOrTypeValue`` in ``Frame`` contains a blank node identifier' - domain_error(json_ld_invalid_frame, 'IdOrTypeValue'),
			'``EmbedValue`` is not a valid value for the ``@embed`` flag' - domain_error(json_ld_invalid_embed_value, 'EmbedValue'),
			'The value ``FlagValue`` of the ``@explicit``, ``@requireAll`` or ``@omitDefault`` flag is not a boolean' - domain_error(json_ld_framing_boolean, 'FlagValue'),
			'Two node objects with the same identifier ``Id`` have different ``@index`` values' - domain_error(json_ld_conflicting_indexes, 'Id'),
			'The document loader object ``Loader`` does not exist' - existence_error(object, 'Loader'),
			'The document loader ``Loader`` declares neither ``load/3`` nor ``load/2``' - existence_error(predicate_declaration, load/2),
			'A character code cannot be represented by the backend' - representation_error(character_code)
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
