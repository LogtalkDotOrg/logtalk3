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


:- object(json_ld_w3c).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-17,
		comment is 'Runner for the bundled W3C JSON-LD manifests for expansion, compaction, flattening, and framing. Provides hooks for running conversion suites with the same manifests and fixture loader.'
	]).

	:- public(run/2).
	:- mode(run(+atom, -list(pair)), one).
	:- info(run/2, [
		comment is 'Runs the manifest for a selected operation. Returns manifest identifiers paired with pass, fail(Reason), or skip(Reason) outcomes.',
		argnames is ['Suite', 'Results']
	]).

	:- public(load/3).
	:- mode(load(+atom, -term, -list(compound)), zero_or_one).
	:- info(load/3, [
		comment is 'Document loader for the bundled fixtures. Keeps the public fixture IRI as the document URL.',
		argnames is ['IRI', 'Document', 'Metadata']
	]).

	:- protected([
		manifest/3, fixture_codes/2, test_option/4, process/6,
		expected_error/5, check_output/7, same_json/4
	]).

	:- uses(json_ld(list, dash, atom), [
		parse/2, expand/3, compact/4, flatten/4, frame/4
	]).

	:- uses(json_ld_utils, [
		lookup_pair_value/3, is_blank_node_identifier/1, lowercase_ascii/2
	]).

	:- uses(iri(atom), [
		resolve/3
	]).

	:- uses(list, [
		valid/1 as is_list/1, member/2, msort/2, select/3
	]).

	:- uses(os, [
		file_exists/1, path_concat/3
	]).

	run(Suite, Results) :-
		::manifest(Suite, Repository, Name),
		fixture_path(Repository, Name, Path),
		file_codes(Path, Codes),
		parse(codes(Codes), json(Pairs)),
		lookup_pair_value(baseIri, Pairs, Base),
		lookup_pair_value(sequence, Pairs, Cases),
		run_cases(Cases, Suite, Base, Results).

	manifest(expand, api, 'expand-manifest.jsonld').
	manifest(compact, api, 'compact-manifest.jsonld').
	manifest(flatten, api, 'flatten-manifest.jsonld').
	manifest(frame, framing, 'frame-manifest.jsonld').

	repository(api, 'https://w3c.github.io/json-ld-api/tests/').
	repository(framing, 'https://w3c.github.io/json-ld-framing/tests/').

	load(IRI, Document, [document_url(IRI)]) :-
		fixture_codes(IRI, Codes),
		parse(codes(Codes), Document).

	fixture_codes(IRI, Codes) :-
		repository(Repository, Base),
		atom_concat(Base, _, IRI),
		!,
		resolve(Base, IRI, Normalized),
		atom_concat(Base, Relative, Normalized),
		fixture_path(Repository, Relative, Path),
		file_exists(Path),
		file_codes(Path, Codes).

	fixture_path(Repository, Relative, Path) :-
		object_property(json_ld_w3c, file(_, Directory)),
		path_concat(Directory, 'test_files/w3c', Root),
		path_concat(Root, Repository, TestDirectory),
		path_concat(TestDirectory, Relative, Path).

	file_codes(Path, Codes) :-
		reader::file_to_bytes(Path, Bytes),
		utf_8_character_set::bytes_to_codes(Bytes, Codes).

	run_cases([], _, _, []).
	run_cases([json(Entry)| Entries], Suite, Base, [Id-Outcome| Results]) :-
		lookup_pair_value('@id', Entry, Id),
		(	catch(run_case(Suite, Base, Entry, Outcome0), Error, Outcome0 = fail(Error)) ->
			Outcome = Outcome0
		;	Outcome = fail(invalid_test_entry)
		),
		run_cases(Entries, Suite, Base, Results).

	run_case(Suite, Base, Entry, Outcome) :-
		(	lookup_pair_value(option, Entry, json(ManifestOptions0)) ->
			ManifestOptions = ManifestOptions0
		;	ManifestOptions = []
		),
		(	lookup_pair_value(processingMode, ManifestOptions, Mode) ->
			true
		;	lookup_pair_value(specVersion, ManifestOptions, Mode) ->
			true
		;	Mode = 'json-ld-1.1'
		),
		(	Mode == 'json-ld-1.0' ->
			Outcome = skip(processing_mode('1.0'))
		;	Mode == 'json-ld-1.1' ->
			entry_iri(input, Entry, Base, Input),
			test_options(ManifestOptions, Base, Options0),
			self(Loader),
			Options = [processing_mode('1.1'), document_loader(Loader)| Options0],
			evaluate(Suite, Base, Entry, Input, Options, Result),
			check_result(Result, Suite, Base, Entry, Input, Options, Outcome)
		;	Outcome = fail(processing_mode(Mode))
		).

	entry_iri(Key, Entry, Base, IRI) :-
		lookup_pair_value(Key, Entry, Reference),
		resolve(Base, Reference, IRI).

	test_options([], _, []).
	test_options([Key-Value| Pairs], Base, Options) :-
		::test_option(Key, Value, Base, Option),
		(	Option == none ->
			Options = Rest
		;	Options = [Option| Rest]
		),
		test_options(Pairs, Base, Rest).

	test_option(expandContext, Value, Base, expand_context(Context)) :-
		!,
		resolve(Base, Value, URL),
		read_fixture(URL, Context).
	test_option(specVersion, _, _, none) :-
		!.
	test_option(processingMode, _, _, none) :-
		!.
	test_option(normative, _, _, none) :-
		!.
	test_option(Key, Value, _, Option) :-
		option_name(Key, Name),
		(	Value == @true -> Argument = true
		;	Value == @false -> Argument = false
		;	Argument = Value
		),
		Option =.. [Name, Argument].

	option_name(base, base).
	option_name(compactArrays, compact_arrays).
	option_name(compactToRelative, compact_to_relative).
	option_name(omitGraph, omit_graph).
	option_name(ordered, ordered).

	read_fixture(IRI, Document) :-
		(	::load(IRI, Document, _) ->
			true
		;	throw(error(existence_error(w3c_fixture, IRI), json_ld_w3c))
		).

	evaluate(Suite, Base, Entry, Input, Options, Result) :-
		(	catch(::process(Suite, Base, Entry, url(Input), Options, Output), Error, true) ->
			(	var(Error) ->
				Result = output(Output)
			;	Result = exception(Error)
			)
		;	Result = failed
		).

	process(expand, _, _, Input, Options, Output) :-
		expand(Input, Output, Options).
	process(compact, Base, Entry, Input, Options, Output) :-
		entry_iri(context, Entry, Base, URL),
		read_fixture(URL, Context),
		compact(Input, Context, Output, Options).
	process(flatten, Base, Entry, Input, Options, Output) :-
		(	entry_iri(context, Entry, Base, URL) ->
			read_fixture(URL, Context)
		;	Context = @null
		),
		flatten(Input, Context, Output, Options).
	process(frame, Base, Entry, Input, Options, Output) :-
		entry_iri(frame, Entry, Base, URL),
		read_fixture(URL, Frame),
		frame(Input, Frame, Output, Options).

	check_result(Result, Suite, Base, Entry, Input, Options, Outcome) :-
		(	lookup_pair_value(expectErrorCode, Entry, ExpectedCode) ->
			(	Result = exception(Error),
				::expected_error(Suite, Input, Options, Error, ExpectedCode) ->
				Outcome = pass
			;	Outcome = fail(expected_error(ExpectedCode, Result))
			)
		;	Result = output(Actual) ->
			(	entry_iri(expect, Entry, Base, URL) ->
				::check_output(Suite, Entry, Input, Options, Actual, URL, Outcome)
			;	lookup_pair_value('@type', Entry, Types),
				member('jld:PositiveSyntaxTest', Types) ->
				Outcome = pass
			;	Outcome = fail(missing_expected_result)
			)
		;	Outcome = fail(Result)
		).

	check_output(Suite, Entry, Input, Options, Actual, URL, Outcome) :-
		read_fixture(URL, Expected),
		(	member(ordered(true), Options) ->
			Ordered = true
		;	Ordered = false
		),
		(	(Suite == flatten; Suite == frame) ->
			Rename = true
		;	Rename = false
		),
		(	same_json(Actual, Expected, Ordered, Rename) ->
			check_reexpansion(Suite, Entry, Input, Options, Ordered, Rename, Actual, Expected, Outcome)
		;	Outcome = fail(output_mismatch(Expected, Actual))
		).

	expected_error(_, _, _, error(domain_error(Domain, _), _), Expected) :-
		atom_concat(json_ld_, Code, Domain),
		(	error_alias(Code, Alias) -> Actual = Alias; Actual = Code ),
		error_words(Actual, Words),
		error_words(Expected, Words).

	error_alias(context_base, 'invalid base IRI').
	error_alias(context_direction, 'invalid base direction').
	error_alias(context_language, 'invalid default language').
	error_alias(context_propagate, 'invalid @propagate value').
	error_alias(context_version, 'invalid @version value').
	error_alias(context_vocab, 'invalid vocab mapping').
	error_alias(nest_value, 'invalid @nest value').

	error_words(Atom, Words) :-
		lowercase_ascii(Atom, Lower),
		atom_codes(Lower, Codes),
		error_word_codes(Codes, Words).

	error_word_codes([], []).
	error_word_codes([Code| Codes], Words) :-
		(	Code == 0'@ ->
			Words = Rest
		;	( Code == 0'_; Code == 0'- ) ->
			Words = [0' | Rest]
		;	Words = [Code| Rest]
		),
		error_word_codes(Codes, Rest).

	check_reexpansion(Suite, Entry, Input, Options, Ordered, Rename, Actual, Expected, Outcome) :-
		(	Ordered == false,
			(	Suite == compact
			;	Suite == frame
			;	Suite == flatten,
				lookup_pair_value(context, Entry, _)
			) ->
			(	member(base(Base), Options) ->
				true
			;	Base = Input
			),
			ExpansionOptions = [base(Base), document_loader(json_ld_w3c)],
			(	expand(Expected, ExpandedExpected, ExpansionOptions),
				expand(Actual, ExpandedActual, ExpansionOptions),
				same_json(ExpandedActual, ExpandedExpected, false, Rename) ->
				Outcome = pass
			;	Outcome = fail(reexpansion_mismatch)
			)
		;	Outcome = pass
		).

	% Sort object entries and unordered arrays, keeping list and literal payload order.
	% If blank node labels differ, compare using a bijection shared by the whole document.

	same_json(Actual, Expected, Ordered, Rename) :-
		canonical_json(Actual, Ordered, Rename, none, Left),
		canonical_json(Expected, Ordered, Rename, none, Right),
		(	Left == Right ->
			true
		;	Rename == true,
			shape(Left, Shape),
			shape(Right, Shape),
			once(match_json(Left, Right, [], _))
		).

	canonical_json(json(Pairs), Ordered, Rename, Key, unordered(object, Sorted)) :-
		!,
		(	Key == opaque(true) ->
			Mode = opaque(true)
		;	lookup_pair_value('@type', Pairs, '@json') ->
			Mode = json_literal
		;	Mode = ordinary
		),
		canonical_pairs(Pairs, Ordered, Rename, Mode, Entries),
		msort(Entries, Sorted).
	canonical_json(Items, Ordered, Rename, Key, Canonical) :-
		is_list(Items),
		!,
		canonical_items(Items, Ordered, Rename, Key, Values),
		(	(	Ordered == true
			;	Key == '@list'
			;	Key == opaque(true)
			) ->
			Canonical = ordered(array, Values)
		;	msort(Values, Sorted),
			Canonical = unordered(array, Sorted)
		).
	canonical_json(Value, _, Rename, Key, Canonical) :-
		(	Key == '@language',
			atom(Value) ->
			lowercase_ascii(Value, Lower),
			Canonical = scalar(Lower)
		;	Rename == true,
			Key \== '@value',
			Key \== opaque(true),
			is_blank_node_identifier(Value) ->
			Canonical = blank(Value)
		;	float(Value),
			Integer is truncate(Value),
			Value =:= Integer ->
			Canonical = scalar(Integer)
		;	Canonical = scalar(Value)
		).

	canonical_items([], _, _, _, []).
	canonical_items([Item| Items], Ordered, Rename, Key, [Value| Values]) :-
		canonical_json(Item, Ordered, Rename, Key, Value),
		canonical_items(Items, Ordered, Rename, Key, Values).

	canonical_pairs([], _, _, _, []).
	canonical_pairs([Key-Value| Pairs], Ordered, Rename, Mode, [ordered(pair, [Name, Item])| Entries]) :-
		canonical_json(Key, true, Rename, Mode, Name),
		(	( Mode == opaque(true); Key == '@context'; Mode == json_literal, Key == '@value' ) ->
			Kind = opaque(true)
		;	Kind = Key
		),
		canonical_json(Value, Ordered, Rename, Kind, Item),
		canonical_pairs(Pairs, Ordered, Rename, Mode, Entries).

	shape(blank(_), blank) :-
		!.
	shape(unordered(Kind, Items), unordered(Kind, Sorted)) :-
		!,
		shapes(Items, Shapes),
		msort(Shapes, Sorted).
	shape(ordered(Kind, Items), ordered(Kind, Shapes)) :-
		!,
		shapes(Items, Shapes).
	shape(scalar(Value), scalar(Value)).

	shapes([], []).
	shapes([Item| Items], [Shape| Shapes]) :-
		shape(Item, Shape),
		shapes(Items, Shapes).

	match_json(scalar(Value), scalar(Value), Map, Map).
	match_json(blank(Left), blank(Right), Map0, Map) :-
		(	lookup_pair_value(Left, Map0, Previous) ->
			Previous == Right,
			Map = Map0
		;	\+ member(_-Right, Map0),
			Map = [Left-Right| Map0]
		).
	match_json(ordered(Kind, Left), ordered(Kind, Right), Map0, Map) :-
		match_ordered(Left, Right, Map0, Map).
	match_json(unordered(Kind, Left), unordered(Kind, Right), Map0, Map) :-
		match_unordered(Left, Right, Map0, Map).

	match_ordered([], [], Map, Map).
	match_ordered([Left| Lefts], [Right| Rights], Map0, Map) :-
		match_json(Left, Right, Map0, Map1),
		match_ordered(Lefts, Rights, Map1, Map).

	match_unordered([], [], Map, Map).
	match_unordered([Left| Lefts], Rights0, Map0, Map) :-
		shape(Left, Shape),
		select(Right, Rights0, Rights),
		shape(Right, Shape),
		match_json(Left, Right, Map0, Map1),
		match_unordered(Lefts, Rights, Map1, Map).

:- end_object.
