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


:- object(rdf_json_ld_w3c,
	extends(json_ld_w3c)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-17,
		comment is 'Runner for the bundled W3C JSON-LD 1.1 toRdf and fromRdf test suites.'
	]).

	:- uses(json_ld(list, dash, atom), [
		parse/2 as parse_json/2
	]).

	:- uses(rdf_json_ld, [
		parse/3 as to_rdf/3, serialize/3 as from_rdf/3
	]).

	:- uses(n_quads, [
		parse/2 as parse_quads/2
	]).

	:- uses(list, [
		member/2
	]).

	manifest(toRdf, api, 'toRdf-manifest.jsonld').
	manifest(fromRdf, api, 'fromRdf-manifest.jsonld').

	% The RDF parser uses curly JSON terms for linked and expansion contexts.
	load(IRI, Document, [document_url(IRI)]) :-
		^^fixture_codes(IRI, Codes),
		json_ld::parse(codes(Codes), Document).

	% The RDF parser always uses JCS for JSON literal lexical forms.
	test_option(useJCS, _, _, none) :-
		!.
	test_option(rdfDirection, Value, _, rdf_direction(Direction)) :-
		!,
		rdf_direction(Value, Direction).
	test_option(Key, Value, Base, Option) :-
		(	rdf_boolean_option(Key, Name) ->
			( Value == @true -> Flag = true; Value == @false, Flag = false ),
			Option =.. [Name, Flag]
		;	^^test_option(Key, Value, Base, Option)
		).

	rdf_direction(@null, none).
	rdf_direction('i18n-datatype', i18n_datatype).
	rdf_direction('compound-literal', compound_literal).

	rdf_boolean_option(produceGeneralizedRdf, produce_generalized_rdf).
	rdf_boolean_option(useNativeTypes, use_native_types).
	rdf_boolean_option(useRdfType, use_rdf_type).

	process(toRdf, _, _, url(IRI), Options, Quads) :-
		^^fixture_codes(IRI, Codes),
		(	member(base(_), Options) ->
			ParseOptions = Options
		;	ParseOptions = [base(IRI)| Options]
		),
		to_rdf(codes(Codes), Quads, ParseOptions).
	process(fromRdf, _, _, url(IRI), Options, Document) :-
		^^fixture_codes(IRI, Codes),
		parse_quads(codes(Codes), Quads),
		from_rdf(codes(JSON), Quads, Options),
		parse_json(codes(JSON), Document).

	check_output(toRdf, _, _, _, Actual, IRI, Outcome) :-
		^^fixture_codes(IRI, Codes),
		parse_quads(codes(Codes), Expected),
		(	rdf_isomorphism::isomorphic(Actual, Expected) ->
			Outcome = pass
		;	Outcome = fail(dataset_mismatch(Expected, Actual))
		).
	check_output(fromRdf, _, _, Options, Actual, IRI, Outcome) :-
		^^fixture_codes(IRI, Codes),
		parse_json(codes(Codes), Expected),
		(	member(ordered(true), Options) ->
			Ordered = true
		;	Ordered = false
		),
		(	^^same_json(Actual, Expected, Ordered, true) ->
			Outcome = pass
		;	Outcome = fail(output_mismatch(Expected, Actual))
		).

	% The RDF parser reports expansion and flattening errors as syntax errors.
	% Replay its JSON-LD processing to check the particular manifest error code.
	expected_error(toRdf, Input, Options, error(syntax_error(rdf(_, _, 'invalid JSON-LD document')), _), Code) :-
		processor_options(Options, ProcessorOptions),
		catch(json_ld::flatten(url(Input), @null, _, ProcessorOptions), Error, true),
		nonvar(Error),
		^^expected_error(toRdf, Input, Options, Error, Code).
	expected_error(fromRdf, _, _, error(domain_error(json, _), _), 'invalid JSON literal').

	processor_options([], []).
	processor_options([Option| Options], Filtered) :-
		functor(Option, Name, 1),
		(	member(Name, [base, processing_mode, document_loader, expand_context]) ->
			Filtered = [Option| Rest]
		;	Filtered = Rest
		),
		processor_options(Options, Rest).

:- end_object.
