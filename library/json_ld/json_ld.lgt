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


:- object(json_ld(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_),
	implements(json_ld_protocol),
	imports(options)).

	:- info([
		version is 2:1:1,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'JSON-LD 1.1 parser, generator, and processor. Builds on top of the ``json`` library for JSON parsing and generation.',
		parameters is [
			'ObjectRepresentation' - 'Object representation to be used when decoding JSON objects. Possible values are ``curly`` (default) and ``list``.',
			'PairRepresentation' - 'Pair representation to be used when decoding JSON objects. Possible values are ``dash`` (default), ``equal``, and ``colon``.',
			'StringRepresentation' - 'Text representation to be used when decoding JSON strings. Possible values are ``atom`` (default), ``chars``, and ``codes``.'
		]
	]).

	:- uses(json(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_), [
		parse/2 as json_parse/2,
		generate/2 as json_generate/2
	]).

	:- uses(json_ld_terms(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_), [
		to_canonical_form/2, from_canonical_form/2
	]).

	:- uses(json_ld_utils, [
		is_object/1, lookup_object_value/3, lookup_pair_value/3, set_pair_value/4, delete_pair/3
	]).

	:- uses(list, [
		member/2, valid/1 as is_list/1
	]).

	% parse/2

	parse(Source, _) :-
		var(Source),
		instantiation_error.
	parse(file(File), Term) :-
		(	utf8_octet_io ->
			reader::file_to_bytes(File, Bytes),
			parse_utf8(Bytes, file(File), Term)
		;	json_parse(file(File), Term)
		),
		!.
	parse(stream(Stream), Term) :-
		(	utf8_octet_io ->
			read_octets(Stream, Bytes),
			parse_utf8(Bytes, stream(Stream), Term)
		;	json_parse(stream(Stream), Term)
		),
		!.
	parse(codes(Codes), Term) :-
		json_parse(codes(Codes), Term),
		!.
	parse(chars(Chars), Term) :-
		json_parse(chars(Chars), Term),
		!.
	parse(atom(Atom), Term) :-
		json_parse(atom(Atom), Term),
		!.
	parse(Source, _) :-
		domain_error(json_ld_source, Source).

	parse_utf8(Bytes, Source, Term) :-
		(	utf_8_character_set::bytes_to_codes(Bytes, Codes) ->
			catch(json_parse(codes(Codes), Term), error(domain_error(json, _), _), domain_error(json, Source))
		;	domain_error(json, Source)
		).

	read_octets(Stream, Bytes) :-
		(	stream_property(Stream, type(binary)) ->
			reader::stream_to_bytes(Stream, Bytes)
		;	reader::stream_to_codes(Stream, Bytes)
		).

	utf8_octet_io :-
		_StringRepresentation_ \== atom,
		current_logtalk_flag(unicode, unsupported).

	% generate/2

	generate(Sink, _) :-
		var(Sink),
		instantiation_error.
	generate(file(File), Term) :-
		(	utf8_octet_io ->
			json_generate(codes(Codes), Term),
			utf_8_character_set::codes_to_bytes(Codes, Bytes),
			open(File, write, Stream, [type(binary)]),
			catch(
				write_octets(Stream, Bytes),
				Error,
				(	catch(close(Stream), _, true),
					throw(Error)
				)
			),
			close(Stream)
		;	json_generate(file(File), Term)
		),
		!.
	generate(stream(Stream), Term) :-
		(	utf8_octet_io ->
			json_generate(codes(Codes), Term),
			utf_8_character_set::codes_to_bytes(Codes, Bytes),
			write_octets(Stream, Bytes)
		;	json_generate(stream(Stream), Term)
		),
		!.
	generate(codes(Codes), Term) :-
		json_generate(codes(Codes), Term),
		!.
	generate(chars(Chars), Term) :-
		json_generate(chars(Chars), Term),
		!.
	generate(atom(Atom), Term) :-
		json_generate(atom(Atom), Term),
		!.
	generate(Sink, _) :-
		domain_error(json_ld_sink, Sink).

	write_octets(Stream, Bytes) :-
		(	stream_property(Stream, type(binary)) ->
			write_bytes(Bytes, Stream)
		;	write_codes(Bytes, Stream)
		).

	write_bytes([], _).
	write_bytes([Byte| Bytes], Stream) :-
		put_byte(Stream, Byte),
		write_bytes(Bytes, Stream).

	write_codes([], _).
	write_codes([Code| Codes], Stream) :-
		put_code(Stream, Code),
		write_codes(Codes, Stream).

	% expand/2-3

	expand(Document, Expanded) :-
		expand(Document, Expanded, []).

	expand(Document, Expanded, Options) :-
		check_arguments([Document], Options),
		prepare_document(Document, Input, ProcessingOptions, Base, Options),
		json_ld_expansion::expand_document(Input, Base, Result, ProcessingOptions),
		from_canonical_form(Result, Expanded).

	% compact/3-4

	compact(Document, Context, Compacted) :-
		compact(Document, Context, Compacted, []).

	compact(Document, Context, Compacted, Options) :-
		check_arguments([Document, Context], Options),
		prepare_document(Document, Input, ProcessingOptions, Base, Options),
		prepare_context(Context, Base, ContextInput, ContextBase, ProcessingOptions),
		json_ld_expansion::expand_document(Input, Base, Expanded, ProcessingOptions),
		compact_expanded(Expanded, ContextInput, ContextBase, Base, Result, ProcessingOptions),
		from_canonical_form(Result, Compacted).

	compact_expanded(Expanded, ContextInput, ContextBase, Base, Result, Options) :-
		context_value(ContextInput, ContextValue),
		json_ld_contexts::initial_context(Base, Initial),
		json_ld_contexts::process_context(Initial, ContextValue, ContextBase, [], false, true, false, Active, Options),
		(	empty_context(ContextValue) ->
			ContextOutput = none
		;	ContextOutput = ContextValue
		),
		json_ld_compaction::compact_document(Expanded, Active, ContextOutput, Result, Options).

	context_value(Context, Value) :-
		(	is_object(Context),
			lookup_object_value('@context', Context, Value0) ->
			Value = Value0
		;	Value = Context
		).

	empty_context(json_literal(null)).
	empty_context([]).
	empty_context(json_object([])).

	% flatten/2-4

	flatten(Document, Flattened) :-
		flatten(Document, @null, Flattened, []).

	flatten(Document, Context, Flattened) :-
		flatten(Document, Context, Flattened, []).

	flatten(Document, Context, Flattened, Options) :-
		check_arguments([Document, Context], Options),
		prepare_document(Document, Input, ProcessingOptions, Base, Options),
		json_ld_expansion::expand_document(Input, Base, Expanded, ProcessingOptions),
		json_ld_node_maps::flatten_expanded(Expanded, Nodes),
		(	Context == @null ->
			from_canonical_form(Nodes, Flattened)
		;	prepare_context(Context, Base, ContextInput, ContextBase, ProcessingOptions),
			compact_expanded(Nodes, ContextInput, ContextBase, Base, Result0, ProcessingOptions),
			ensure_graph(Result0, ContextInput, ContextBase, Base, Result, ProcessingOptions),
			from_canonical_form(Result, Flattened)
		).

	% flattened output is always an object with a graph entry

	ensure_graph(Result0, ContextInput, ContextBase, Base, Result, Options) :-
		context_value(ContextInput, ContextValue),
		json_ld_contexts::initial_context(Base, Initial),
		json_ld_contexts::process_context(Initial, ContextValue, ContextBase, [], false, true, false, Active, Options),
		json_ld_compaction::make_compaction_context(Active, CompactionContext),
		json_ld_compaction::compact_iri(CompactionContext, '@graph', none, true, false, Alias, Options),
		(	is_object(Result0),
			Result0 = json_object(Pairs),
			lookup_pair_value(Alias, Pairs, Graph) ->
			(	is_list(Graph) ->
				Result = Result0
			;	set_pair_value(Alias, [Graph], Pairs, Pairs1),
				Result = json_object(Pairs1)
			)
		;	Result0 = json_object(Pairs0),
			lookup_pair_value('@context', Pairs0, ContextEntry) ->
			delete_pair('@context', Pairs0, Pairs1),
			Result = json_object(['@context'-ContextEntry, Alias-[json_object(Pairs1)]])
		;	Result = json_object([Alias-[Result0]])
		).

	% frame/3-4

	frame(Document, Frame, Framed) :-
		frame(Document, Frame, Framed, []).

	frame(Document, Frame, Framed, Options) :-
		check_arguments([Document, Frame], Options),
		prepare_document(Document, Input, ProcessingOptions0, Base, Options),
		prepare_frame(Frame, Base, FrameInput, ProcessingOptions, ProcessingOptions0),
		json_ld_framing::frame_document(Input, FrameInput, Base, Result, ProcessingOptions),
		from_canonical_form(Result, Framed).

	% auxiliary predicates

	% inputs can be parsed documents or remote documents given as url(URL); the base IRI of a remote document
	% is its URL (after redirects) unless given using the base/1 option and a context linked from the
	% document using an HTTP Link header is applied before the document context
	prepare_document(Document, Input, ProcessingOptions, Base, Options) :-
		processing_options(Base0, ProcessingOptions0, Options),
		(	Document = url(URL) ->
			load_remote_document(URL, Input, Metadata, ProcessingOptions0),
			(	Base0 == none ->
				remote_document_url(Metadata, URL, Base)
			;	Base = Base0
			),
			(	member(context_url(ContextURL), Metadata) ->
				ProcessingOptions = [context_url(ContextURL)| ProcessingOptions0]
			;	ProcessingOptions = ProcessingOptions0
			)
		;	to_canonical_form(Document, Input),
			ProcessingOptions = ProcessingOptions0,
			Base = Base0
		).

	% contexts can be given as url(URL); returns the context and the base IRI used for resolving
	% the relative IRI references in it
	prepare_context(Context, Base, ContextInput, ContextBase, Options) :-
		(	Context = url(URL) ->
			load_remote_document(URL, ContextInput, Metadata, Options),
			remote_document_url(Metadata, URL, ContextBase)
		;	to_canonical_form(Context, ContextInput),
			ContextBase = Base
		).

	prepare_frame(Frame, Base, FrameInput, ProcessingOptions, Options) :-
		(	Frame = url(URL) ->
			load_remote_document(URL, FrameInput, Metadata, Options),
			remote_document_url(Metadata, URL, FrameBase),
			(	member(context_url(ContextURL), Metadata) ->
				ProcessingOptions = [frame_base(FrameBase), frame_context_url(ContextURL)| Options]
			;	ProcessingOptions = [frame_base(FrameBase)| Options]
			)
		;	to_canonical_form(Frame, FrameInput),
			ProcessingOptions = [frame_base(Base)| Options]
		).

	load_remote_document(URL, Document, Metadata, Options) :-
		(	var(URL) ->
			instantiation_error
		;	atom(URL) ->
			true
		;	type_error(atom, URL)
		),
		^^option(loader(_::load(DocumentLoader)), Options),
		json_ld_loader(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_)::load_document(DocumentLoader, URL, Document, Metadata).

	remote_document_url(Metadata, URL, DocumentURL) :-
		(	member(document_url(DocumentURL0), Metadata) ->
			DocumentURL = DocumentURL0
		;	DocumentURL = URL
		).

	check_arguments(Terms, Options) :-
		check_terms(Terms),
		^^check_options(Options).

	check_terms([]).
	check_terms([Term| Terms]) :-
		(	var(Term) ->
			instantiation_error
		;	check_terms(Terms)
		).

	% merges the default values of the public options and converts the user options into
	% the options of the internal objects that implement the algorithms
	processing_options(Base, [loader(Loader), processing_mode(Mode), ordered(Ordered), compact_arrays(CompactArrays), compact_to_relative(CompactToRelative), embed(Embed), explicit(Explicit), require_all(RequireAll), omit_default(OmitDefault), omit_graph(OmitGraph), prune_blank_node_identifiers(Prune)| ExpandContextOption], Options) :-
		^^merge_options(Options, Merged),
		^^option(base(Base0), Merged, base(none)),
		to_canonical_form(Base0, Base),
		^^option(document_loader(DocumentLoader), Merged),
		Loader = json_ld_loader(_ObjectRepresentation_, _PairRepresentation_, _StringRepresentation_)::load(DocumentLoader),
		^^option(processing_mode(Mode), Merged),
		^^option(ordered(Ordered), Merged),
		^^option(compact_arrays(CompactArrays), Merged),
		^^option(compact_to_relative(CompactToRelative), Merged),
		^^option(embed(Embed), Merged),
		^^option(explicit(Explicit), Merged),
		^^option(require_all(RequireAll), Merged),
		^^option(omit_default(OmitDefault), Merged),
		^^option(omit_graph(OmitGraph), Merged),
		^^option(prune_blank_node_identifiers(Prune), Merged),
		(	^^option(expand_context(ExpandContext0), Merged) ->
			to_canonical_form(ExpandContext0, ExpandContext),
			ExpandContextOption = [expand_context(ExpandContext)]
		;	ExpandContextOption = []
		).

	% default and valid options

	default_option(processing_mode('1.1')).
	default_option(document_loader(default)).
	default_option(ordered(false)).
	default_option(compact_arrays(true)).
	default_option(compact_to_relative(true)).
	default_option(embed('@once')).
	default_option(explicit(false)).
	default_option(require_all(false)).
	default_option(omit_default(false)).
	default_option(omit_graph(true)).
	default_option(prune_blank_node_identifiers(true)).

	valid_option(base(Base)) :-
		nonvar(Base).
	valid_option(expand_context(Context)) :-
		nonvar(Context).
	valid_option(processing_mode(Mode)) :-
		once((Mode == '1.0'; Mode == '1.1')).
	valid_option(document_loader(Loader)) :-
		callable(Loader).
	valid_option(ordered(Boolean)) :-
		valid_boolean(Boolean).
	valid_option(compact_arrays(Boolean)) :-
		valid_boolean(Boolean).
	valid_option(compact_to_relative(Boolean)) :-
		valid_boolean(Boolean).
	valid_option(embed(Embed)) :-
		once((Embed == true; Embed == false; Embed == '@always'; Embed == '@once'; Embed == '@never'; Embed == '@last')).
	valid_option(explicit(Boolean)) :-
		valid_boolean(Boolean).
	valid_option(require_all(Boolean)) :-
		valid_boolean(Boolean).
	valid_option(omit_default(Boolean)) :-
		valid_boolean(Boolean).
	valid_option(omit_graph(Boolean)) :-
		valid_boolean(Boolean).
	valid_option(prune_blank_node_identifiers(Boolean)) :-
		valid_boolean(Boolean).

	valid_boolean(Boolean) :-
		once((Boolean == true; Boolean == false)).

:- end_object.


:- object(json_ld(StringRepresentation),
	extends(json_ld(curly, dash, StringRepresentation))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-02-05,
		comment is 'JSON-LD 1.1 parser, generator, and processor. Uses curly terms for parsed JSON objects and dashes for parsed JSON pairs.',
		parameters is [
			'StringRepresentation' - 'Text representation to be used when decoding JSON strings. Possible values are ``atom`` (default), ``chars``, and ``codes``.'
		]
	]).

:- end_object.


:- object(json_ld,
	extends(json_ld(curly, dash, atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-02-05,
		comment is 'JSON-LD 1.1 parser, generator, and processor. Uses curly terms for parsed JSON objects, dashes for parsed JSON pairs, and atoms for parsed JSON strings.'
	]).

:- end_object.
