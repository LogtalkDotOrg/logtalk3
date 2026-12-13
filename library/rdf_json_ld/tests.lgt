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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-08,
		comment is 'Unit tests for the "rdf_json_ld" library.'
	]).

	cover(rdf_json_ld(_)).


	:- uses(rdf_json_ld, [
		parse/2, parse/3, parse_to/3, serialize/2, serialize/3
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2
	]).

	:- uses(list, [
		length/2
	]).

	cleanup :-
		^^clean_file('test_files/output.jsonld').

	test(codes_null_unicode_literal_round_trip, true(Statements == Parsed)) :-
		Document = '{"@id":"http://e/s","http://e/p":{"@value":"\\u0000\\u00E9\\uD83D\\uDE00","@language":"en"}}',
		rdf_json_ld(codes)::parse(atom(Document), Statements),
		Statements = [q(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9, 0x1F600], en), default)],
		rdf_json_ld(codes)::serialize(codes(Serialized), Statements),
		rdf_json_ld(codes)::parse(codes(Serialized), Parsed).

	test(codes_literal_raw_unicode, true(Lexical == [0xE9, 0x1F600])) :-
		atom_codes('{"@id":"http://e/s","http://e/p":{"@value":"', Prefix),
		atom_codes('"}}', Suffix),
		(	current_logtalk_flag(unicode, unsupported) ->
			Text = [0xC3, 0xA9, 0xF0, 0x9F, 0x98, 0x80]
		;	Text = [0xE9, 0x1F600]
		),
		list::append(Prefix, Text, First),
		list::append(First, Suffix, Document),
		rdf_json_ld(codes)::parse(codes(Document), [q(_, _, literal(Lexical, _), default)]).

	test(codes_literal_utf8_file, true(Lexical == [0xE9, 0x1F600, 0])) :-
		^^file_path('../json_ld/test_files/unicode_null.jsonld', Path),
		rdf_json_ld(codes)::parse(file(Path), [q(_, _, lang_literal(Lexical, en), default)]).

	test(codes_invalid_utf8, error(syntax_error(rdf(_, _, _))), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		rdf_json_ld(codes)::parse(codes([0xFF]), _).

	test(codes_literal_handler_events, true(Events == [begin, statement(q(iri('http://e/s'), iri('http://e/p'), lang_literal([0], en), default)), end])) :-
		Document = '{"@id":"http://e/s","http://e/p":{"@value":"\\u0000","@language":"en"}}',
		rdf_json_ld(codes)::parse_to(atom(Document), jlr_test_handler, []),
		jlr_test_handler::events(Events).

	test(codes_typed_numeric_round_trip, true(Statements == Parsed)) :-
		Statements = [q(iri('http://e/s'), iri('http://e/p'), literal([0'1, 0'2], 'http://www.w3.org/2001/XMLSchema#integer'), default)],
		rdf_json_ld(codes)::serialize(codes(Serialized), Statements),
		rdf_json_ld(codes)::parse(codes(Serialized), Parsed).

	test(codes_native_boolean_round_trip, true(Statements == Parsed)) :-
		Statements = [q(iri('http://e/s'), iri('http://e/p'), literal([0't, 0'r, 0'u, 0'e], 'http://www.w3.org/2001/XMLSchema#boolean'), default)],
		rdf_json_ld(codes)::serialize(codes(Serialized), Statements, [use_native_types(true)]),
		rdf_json_ld(codes)::parse(codes(Serialized), Parsed).

	test(codes_directional_literal_round_trip, true(Statements == Parsed)) :-
		Statements = [q(iri('http://e/s'), iri('http://e/p'), dir_lang_literal([0, 0x1F600], en, ltr), default)],
		rdf_json_ld(codes)::serialize(codes(Serialized), Statements, [rdf_direction(rdf_1_2)]),
		rdf_json_ld(codes)::parse(codes(Serialized), Parsed, [rdf_direction(rdf_1_2)]).

	test(chars_literal_round_trip, true(Statements == Parsed)) :-
		Statements = [q(iri('http://e/s'), iri('http://e/p'), lang_literal([a, b], en), default)],
		rdf_json_ld(chars)::serialize(codes(Serialized), Statements),
		rdf_json_ld(chars)::parse(codes(Serialized), Parsed).

	test(codes_compacted_literal_round_trip, true(Statements == Parsed)) :-
		Statements = [q(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0x1F600], en), default)],
		rdf_json_ld(codes)::serialize(codes(Serialized), Statements, [context({name-'http://e/p'})]),
		rdf_json_ld(codes)::parse(codes(Serialized), Parsed).

	test(codes_json_literal_round_trip, true(Statements == Parsed)) :-
		Document = '{"@id":"http://e/s","http://e/p":{"@value":{"@id":"\\u0000\\uD83D\\uDE00"},"@type":"@json"}}',
		rdf_json_ld(codes)::parse(atom(Document), Statements),
		Statements = [q(iri('http://e/s'), iri('http://e/p'), literal(_, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON'), default)],
		rdf_json_ld(codes)::serialize(codes(Serialized), Statements),
		rdf_json_ld(codes)::parse(codes(Serialized), Parsed).

	test(codes_directional_compound_round_trip, true) :-
		Document = '{"@id":"http://e/s","http://e/p":{"@value":"\\u0000\\uD83D\\uDE00","@language":"en","@direction":"ltr"}}',
		rdf_json_ld(codes)::parse(atom(Document), Statements, [rdf_direction(compound_literal)]),
		rdf_json_ld(codes)::serialize(codes(Serialized), Statements, [rdf_direction(compound_literal)]),
		rdf_json_ld(codes)::parse(codes(Serialized), Parsed, [rdf_direction(compound_literal)]),
		rdf_isomorphism(codes)::isomorphic(Statements, Parsed).


	test(rdf_json_ld_syntax_1_01, deterministic(Syntax == json_ld)) :-
		rdf_json_ld::syntax(Syntax).

	% toRDF: parse/2-3 tests

	test(rdf_json_ld_parse_2_01, deterministic(Quads == [])) :-
		parse(atom('[]'), Quads).

	test(rdf_json_ld_parse_2_02, deterministic(Quads == [])) :-
		parse(atom('{}'), Quads).

	test(rdf_json_ld_parse_2_03, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","p":"v"}'), Quads).

	test(rdf_json_ld_parse_2_04, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@id":"http://e/o"}}'), Quads).

	test(rdf_json_ld_parse_2_05, deterministic(Quads == [q(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/T'), default)])) :-
		parse(atom('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","@type":"T"}'), Quads).

	test(rdf_json_ld_parse_2_06, deterministic(Quads == [q(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/T1'), default), q(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/T2'), default)])) :-
		parse(atom('{"@id":"http://e/s","@type":["http://e/T1","http://e/T2"]}'), Quads).

	test(rdf_json_ld_parse_2_07, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), lang_literal(v, en), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"v","@language":"EN"}}'), Quads).

	test(rdf_json_ld_parse_2_08, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://e/dt'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"1","@type":"http://e/dt"}}'), Quads).

	test(rdf_json_ld_parse_2_09, deterministic(Objects == [literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), literal('-5', 'http://www.w3.org/2001/XMLSchema#integer'), literal('2.5E0', 'http://www.w3.org/2001/XMLSchema#double'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), literal(true, 'http://www.w3.org/2001/XMLSchema#boolean'), literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":[1,-5,2.5,1.0,true,false]}'), Quads),
		objects(Quads, Objects).

	% integers outside the bounded integers range of some backends
	test(rdf_json_ld_parse_2_10, deterministic(Objects == [literal('1.0E21', 'http://www.w3.org/2001/XMLSchema#double')]), [condition(\+ current_prolog_flag(bounded, true))]) :-
		parse(atom('{"@id":"http://e/s","http://e/p":1000000000000000000000}'), Quads),
		objects(Quads, Objects).

	test(rdf_json_ld_parse_2_11, deterministic(Objects == [literal('1.0E21', 'http://www.w3.org/2001/XMLSchema#double')])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":1.0e21}'), Quads),
		objects(Quads, Objects).

	test(rdf_json_ld_parse_2_12, deterministic(Objects == [literal('5.0E0', 'http://www.w3.org/2001/XMLSchema#double')])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":5,"@type":"http://www.w3.org/2001/XMLSchema#double"}}'), Quads),
		objects(Quads, Objects).

	% numbers without a fractional part are integers (unless the datatype is xsd:double)
	test(rdf_json_ld_parse_2_13, deterministic(Objects == [literal('10', 'http://www.w3.org/2001/XMLSchema#integer'), literal('0', 'http://www.w3.org/2001/XMLSchema#integer'), literal('1.0E0', 'http://www.w3.org/2001/XMLSchema#double')])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":[10.0,-0.0,{"@value":1,"@type":"http://www.w3.org/2001/XMLSchema#double"}]}'), Quads),
		objects(Quads, Objects).

	% relative datatype IRIs are invalid typed values
	test(rdf_json_ld_parse_2_14, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"x","@type":"dt"}}'), _).

	% JSON literals (in expanded form) use sorted keys and integers for integral values
	test(rdf_json_ld_parse_2_15, deterministic(Objects == [literal('{"a":[2,{"c":true,"d":null}],"b":1}', 'http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON')])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":{"b":1.0,"a":[2,{"d":null,"c":true}]},"@type":"@json"}}'), Quads),
		objects(Quads, Objects).

	test(rdf_json_ld_parse_2_15_numbers, deterministic(Objects == [literal('[1e+30,4.5,0.002,1e-7]', 'http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON')])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":[1.0e30,4.50,2.0e-3,1.0e-7],"@type":"@json"}}'), Quads),
		objects(Quads, Objects).

	% free-floating values are dropped
	test(rdf_json_ld_parse_2_16, deterministic(Quads == [])) :-
		parse(atom('{"@graph":[{"@value":"x"},"str",1,true,null]}'), Quads).

	% lists
	test(rdf_json_ld_parse_2_17, true) :-
		expect('{"@id":"http://e/s","http://e/p":{"@list":[1,"a"]}}', '<http://e/s> <http://e/p> (1 "a") .').

	test(rdf_json_ld_parse_2_18, true) :-
		expect('{"@id":"http://e/s","http://e/p":{"@list":[]}}', '<http://e/s> <http://e/p> () .').

	test(rdf_json_ld_parse_2_19, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@list":[]}}'), Quads).

	test(rdf_json_ld_parse_2_20, true) :-
		expect('{"@id":"http://e/s","http://e/p":{"@list":[{"@list":[1,2]},{"@list":[]},{"@id":"http://e/o"}]}}', '<http://e/s> <http://e/p> ((1 2) () <http://e/o>) .').

	test(rdf_json_ld_parse_2_21, true) :-
		expect('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","p":{"@list":[{"@id":"_:x","q":"v"}]}}', '<http://e/s> <http://e/p> ([ <http://e/q> "v" ]) .').

	% named graphs
	test(rdf_json_ld_parse_2_22, deterministic(Quads == [q(iri('http://e/a'), iri('http://e/p'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/g'))])) :-
		parse(atom('{"@id":"http://e/g","@graph":[{"@id":"http://e/a","http://e/p":"x"}]}'), Quads).

	test(rdf_json_ld_parse_2_23, true) :-
		expect('{"@context":{"@vocab":"http://e/"},"@graph":[{"@id":"http://e/d","p":"default"},{"@id":"http://e/g","@graph":[{"@id":"http://e/a","p":"x"}]},{"@id":"_:g2","@graph":[{"@id":"http://e/b","p":{"@id":"_:n"}}]}]}', '<http://e/d> <http://e/p> "default" . <http://e/g> { <http://e/a> <http://e/p> "x" } _:g2 { <http://e/b> <http://e/p> _:n }').

	test(rdf_json_ld_parse_2_24, deterministic(Quads == [q(iri('http://e/g'), iri('http://e/p'), iri('http://e/o'), default), q(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))])) :-
		parse(atom('{"@id":"http://e/g","http://e/p":{"@id":"http://e/o"},"@graph":[{"@id":"http://e/a","http://e/p":{"@id":"http://e/o"}}]}'), Quads).

	% blank nodes
	test(rdf_json_ld_parse_2_25, true) :-
		expect('{"@context":{"@vocab":"http://e/"},"@graph":[{"@id":"_:a","p":{"@id":"_:b"}},{"@id":"_:b","p":{"@id":"_:a"}},{"q":"anonymous"}]}', '_:a <http://e/p> _:b . _:b <http://e/p> _:a . [] <http://e/q> "anonymous" .').

	test(rdf_json_ld_parse_2_26, true) :-
		expect('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","p":{"q":{"r":"deep"}}}', '<http://e/s> <http://e/p> [ <http://e/q> [ <http://e/r> "deep" ] ] .').

	test(rdf_json_ld_parse_2_27, deterministic(Quads == [q(bnode(b1), iri('http://e/p'), bnode(b2), default), q(iri('http://e/s'), iri('http://e/p'), bnode(b1), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@id":"_:x","http://e/p":{"@id":"_:y"}}}'), Quads).

	% the labels of the document are replaced by the ones generated when flattening it
	test(rdf_json_ld_parse_2_28, deterministic(Quads == [q(bnode(b0), iri('http://e/q'), bnode(b1), default), q(iri('http://e/s'), iri('http://e/p'), bnode(b0), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@id":"_:x","http://e/q":{"@id":"_:y"}}}'), Quads, [bnode_labels(keep)]).

	test(rdf_json_ld_parse_2_29, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), bnode(n1), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@id":"_:x"}}'), Quads, [bnode_prefix(n)]).

	% reverse properties and included blocks
	test(rdf_json_ld_parse_2_30, deterministic(Quads == [q(iri('http://e/o'), iri('http://e/p'), iri('http://e/s'), default)])) :-
		parse(atom('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","@reverse":{"p":{"@id":"http://e/o"}}}'), Quads).

	test(rdf_json_ld_parse_2_31, true) :-
		expect('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","p":"a","@included":{"@id":"http://e/i","p":"b"}}', '<http://e/s> <http://e/p> "a" . <http://e/i> <http://e/p> "b" .').

	% relative IRIs
	test(rdf_json_ld_parse_2_32, deterministic(Quads == [])) :-
		parse(atom('{"@id":"s","http://e/p":"v"}'), Quads).

	test(rdf_json_ld_parse_2_33, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/q'), literal(w, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@id":"o"},"http://e/q":"w"}'), Quads).

	test(rdf_json_ld_parse_2_34, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/q'), literal(w, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","p":"v","http://e/q":"w"}'), Quads).

	test(rdf_json_ld_parse_2_35, deterministic(Quads == [q(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/T'), default)])) :-
		parse(atom('{"@id":"http://e/s","@type":["T","http://e/T"]}'), Quads).

	test(rdf_json_ld_parse_2_36, deterministic(Quads == [q(iri('http://b/s'), iri('http://e/p'), iri('http://b/o'), default)])) :-
		parse(atom('{"@id":"s","http://e/p":{"@id":"o"}}'), Quads, [base('http://b/')]).

	test(rdf_json_ld_parse_2_37, deterministic(Quads == [q(iri('http://b/dir/s'), iri('http://e/p'), iri('http://b/o'), default)])) :-
		parse(atom('{"@context":{"@base":"http://b/dir/"},"@id":"s","http://e/p":{"@id":"../o"}}'), Quads).

	% blank node predicates
	test(rdf_json_ld_parse_2_38, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/q'), literal(w, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","_:p":"v","http://e/q":"w"}'), Quads).

	test(rdf_json_ld_parse_2_39, deterministic(length(Quads, 1))) :-
		parse(atom('{"@id":"http://e/s","http://e/q":"w"}'), Quads, [produce_generalized_rdf(true)]).

	% base directions
	test(rdf_json_ld_parse_2_40, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(a, en, rtl), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"a","@language":"EN","@direction":"rtl"}}'), Quads, [rdf_direction(rdf_1_2)]).

	test(rdf_json_ld_parse_2_40_default, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), lang_literal(a, en), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"a","@language":"EN","@direction":"rtl"}}'), Quads).

	test(rdf_json_ld_parse_2_41, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal(a, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"a","@direction":"rtl"}}'), Quads).

	test(rdf_json_ld_parse_2_42, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal(a, 'https://www.w3.org/ns/i18n#en_rtl'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"a","@language":"EN","@direction":"rtl"}}'), Quads, [rdf_direction(i18n_datatype)]).

	test(rdf_json_ld_parse_2_43, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal(a, 'https://www.w3.org/ns/i18n#_ltr'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"a","@direction":"ltr"}}'), Quads, [rdf_direction(i18n_datatype)]).

	test(rdf_json_ld_parse_2_44, true) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"a","@language":"en","@direction":"rtl"}}'), Quads, [rdf_direction(compound_literal)]),
		trig_quads('<http://e/s> <http://e/p> [ <http://www.w3.org/1999/02/22-rdf-syntax-ns#value> "a"; <http://www.w3.org/1999/02/22-rdf-syntax-ns#language> "en"; <http://www.w3.org/1999/02/22-rdf-syntax-ns#direction> "rtl" ] .', Expected),
		isomorphic(Quads, Expected).

	% well-formedness of language tags
	test(rdf_json_ld_parse_2_45, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/q'), literal(w, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":{"@value":"v","@language":"not a tag"},"http://e/q":"w"}'), Quads).

	% sources
	test(rdf_json_ld_parse_2_46, deterministic(length(Quads, 6))) :-
		^^file_path('test_files/sample.jsonld', Path),
		parse(file(Path), Quads).

	test(rdf_json_ld_parse_2_47, deterministic(length(Quads, 1))) :-
		atom_codes('{"@id":"http://e/s","http://e/p":"v"}', Codes),
		parse(codes(Codes), Quads).

	test(rdf_json_ld_parse_2_48, deterministic(length(Quads, 1))) :-
		atom_chars('{"@id":"http://e/s","http://e/p":"v"}', Chars),
		parse(chars(Chars), Quads).

	test(rdf_json_ld_parse_2_49, deterministic(length(Quads, 6))) :-
		^^file_path('test_files/sample.jsonld', Path),
		open(Path, read, Stream),
		parse(stream(Stream), Quads),
		close(Stream).

	% parsing options passed to the json_ld library
	test(rdf_json_ld_parse_2_50, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/knows'), iri('http://e/o'), default), q(iri('http://e/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@context":"http://e/ctx","@id":"http://e/s","knows":"http://e/o","p":"v"}'), Quads, [document_loader(jlr_test_loader)]).

	test(rdf_json_ld_parse_2_51, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"s","p":"v"}'), Quads, [expand_context({'@base'-'http://e/', '@vocab'-'http://e/'})]).

	test(rdf_json_ld_parse_2_52, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@context":{"@version":1.1},"@id":"http://e/s","http://e/p":"v"}'), Quads, [processing_mode('1.1')]).

	test(rdf_json_ld_parse_2_53, error(syntax_error(rdf(1, 1, _)))) :-
		parse(atom('{"@context":{"@version":1.1},"@id":"http://e/s","http://e/p":"v"}'), _, [processing_mode('1.0')]).

	test(rdf_json_ld_parse_2_54, error(syntax_error(rdf(1, 1, _)))) :-
		parse(atom('{"@context":"http://unknown/ctx","@id":"http://e/s","http://e/p":"v"}'), _, [document_loader(jlr_test_loader)]).

	% blank node properties are only kept when producing generalized RDF
	test(rdf_json_ld_parse_2_55, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/q'), literal(w, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","_:p":"v","http://e/q":"w"}'), Quads).

	test(rdf_json_ld_parse_2_56, deterministic(Quads == [q(iri('http://e/s'), bnode(b1), literal(v, 'http://www.w3.org/2001/XMLSchema#string'), default), q(iri('http://e/s'), iri('http://e/q'), literal(w, 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","_:p":"v","http://e/q":"w"}'), Quads, [produce_generalized_rdf(true)]).

	% errors
	test(rdf_json_ld_parse_2_57, error(instantiation_error)) :-
		parse(_, _).

	test(rdf_json_ld_parse_2_58, error(type_error(compound, foo))) :-
		parse(foo, _).

	test(rdf_json_ld_parse_2_59, error(domain_error(rdf_source, foo(bar)))) :-
		parse(foo(bar), _).

	test(rdf_json_ld_parse_2_60, error(syntax_error(rdf(1, 1, _)))) :-
		parse(atom('{"@id":'), _).

	test(rdf_json_ld_parse_2_61, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom(''), _).

	test(rdf_json_ld_parse_3_01, error(domain_error(option, foo(bar)))) :-
		parse(atom('[]'), _, [foo(bar)]).

	test(rdf_json_ld_parse_3_02, error(domain_error(option, rdf_direction(foo)))) :-
		parse(atom('[]'), _, [rdf_direction(foo)]).

	test(rdf_json_ld_parse_3_03, error(domain_error(option, produce_generalized_rdf(maybe)))) :-
		parse(atom('[]'), _, [produce_generalized_rdf(maybe)]).

	test(rdf_json_ld_parse_3_04, error(domain_error(option, base(relative)))) :-
		parse(atom('[]'), _, [base(relative)]).

	test(rdf_json_ld_parse_3_06, error(domain_error(option, processing_mode('2.0')))) :-
		parse(atom('[]'), _, [processing_mode('2.0')]).

	test(rdf_json_ld_parse_3_07, error(domain_error(option, document_loader(1)))) :-
		parse(atom('[]'), _, [document_loader(1)]).

	test(rdf_json_ld_parse_3_05, error(instantiation_error)) :-
		parse(atom('[]'), _, _).

	% parse_to/3 tests

	test(rdf_json_ld_parse_to_3_01, deterministic(Events == [begin, statement(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)), end])) :-
		parse_to(atom('{"@id":"http://e/s","http://e/p":{"@id":"http://e/o"}}'), jlr_test_handler, []),
		jlr_test_handler::events(Events).

	test(rdf_json_ld_parse_to_3_02, deterministic(Events == [begin, graph(iri('http://e/g')), statement(q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))), end])) :-
		parse_to(atom('{"@id":"http://e/g","@graph":[{"@id":"http://e/s","http://e/p":{"@id":"http://e/o"}}]}'), jlr_test_handler, []),
		jlr_test_handler::events(Events).

	test(rdf_json_ld_parse_to_3_04, error(instantiation_error)) :-
		parse_to(atom('[]'), _, []).

	test(rdf_json_ld_parse_to_3_05, error(existence_error(object, nonexistent_handler))) :-
		parse_to(atom('[]'), nonexistent_handler, []).

	% fromRDF: serialize/2-3 tests

	test(rdf_json_ld_serialize_2_01, deterministic(Atom == '[]')) :-
		serialize(atom(Atom), []).

	test(rdf_json_ld_serialize_2_02, deterministic(Atom == '[{"@id":"http://e/s","http://e/p":[{"@value":"v"}]}]')) :-
		serialize(atom(Atom), [q(iri('http://e/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'), default)]).

	% triples are serialized as quads in the default graph
	test(rdf_json_ld_serialize_2_03, deterministic(Atom == '[{"@id":"http://e/s","http://e/p":[{"@id":"http://e/o"}]}]')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))]).

	test(rdf_json_ld_serialize_2_04, deterministic(Term == [{'@id'-'http://e/s', '@type'-['http://e/T1', 'http://e/T2']}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/T2')), t(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/T1'))], [], Term).

	test(rdf_json_ld_serialize_2_05, deterministic(Term == [{'@id'-'http://e/s', 'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'-[{'@id'-'http://e/T'}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/T'))], [use_rdf_type(true)], Term).

	% rdf:type objects that are not IRIs or blank nodes are ordinary properties
	test(rdf_json_ld_serialize_2_06, deterministic(Term == [{'@id'-'http://e/s', 'http://www.w3.org/1999/02/22-rdf-syntax-ns#type'-[{'@value'-x}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'))], [], Term).

	test(rdf_json_ld_serialize_2_07, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-v, '@language'-en}, {'@value'-'1', '@type'-'http://e/dt'}, {'@value'-'1', '@type'-'http://www.w3.org/2001/XMLSchema#integer'}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), lang_literal(v, en)), t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://e/dt')), t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], [], Term).

	test(rdf_json_ld_serialize_2_08, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-v, '@language'-en, '@direction'-rtl}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(v, en, rtl))], [], Term).

	test(rdf_json_ld_serialize_2_09, deterministic(Term == [{'@id'-'_:b1', 'http://e/p'-[{'@id'-'_:b2'}]}])) :-
		serialize_term([t(bnode(b1), iri('http://e/p'), bnode(b2))], [], Term).

	% native types
	test(rdf_json_ld_serialize_2_10, deterministic(Values == [1, -5, 2.5, 1.0, @(true), @(false), x])) :-
		Quads = [
			t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')),
			t(iri('http://e/s'), iri('http://e/p'), literal('-5', 'http://www.w3.org/2001/XMLSchema#integer')),
			t(iri('http://e/s'), iri('http://e/p'), literal('2.5E0', 'http://www.w3.org/2001/XMLSchema#double')),
			t(iri('http://e/s'), iri('http://e/p'), literal('1.0E0', 'http://www.w3.org/2001/XMLSchema#double')),
			t(iri('http://e/s'), iri('http://e/p'), literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')),
			t(iri('http://e/s'), iri('http://e/p'), literal(false, 'http://www.w3.org/2001/XMLSchema#boolean')),
			t(iri('http://e/s'), iri('http://e/p'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'))
		],
		serialize_term(Quads, [use_native_types(true), ordered(false)], [{'@id'-_, 'http://e/p'-Objects}]),
		native_values(Objects, Values).

	test(rdf_json_ld_serialize_2_11, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-abc, '@type'-'http://www.w3.org/2001/XMLSchema#integer'}, {'@value'-yes, '@type'-'http://www.w3.org/2001/XMLSchema#boolean'}, {'@value'-'INF', '@type'-'http://www.w3.org/2001/XMLSchema#double'}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal(abc, 'http://www.w3.org/2001/XMLSchema#integer')), t(iri('http://e/s'), iri('http://e/p'), literal(yes, 'http://www.w3.org/2001/XMLSchema#boolean')), t(iri('http://e/s'), iri('http://e/p'), literal('INF', 'http://www.w3.org/2001/XMLSchema#double'))], [use_native_types(true), ordered(false)], Term).

	test(rdf_json_ld_serialize_2_12, deterministic(Values == [@(true), @(false)])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#boolean')), t(iri('http://e/s'), iri('http://e/p'), literal('0', 'http://www.w3.org/2001/XMLSchema#boolean'))], [use_native_types(true), ordered(false)], [{'@id'-_, 'http://e/p'-Objects}]),
		native_values(Objects, Values).

	test(rdf_json_ld_serialize_2_13, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-'1', '@type'-'http://www.w3.org/2001/XMLSchema#integer'}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], [use_native_types(false)], Term).

	% lists
	test(rdf_json_ld_serialize_2_14, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@list'-[{'@value'-1}, {'@value'-2}]}]}])) :-
		trig_quads('<http://e/s> <http://e/p> (1 2) .', Quads),
		serialize_term(Quads, [use_native_types(true)], Term).

	test(rdf_json_ld_serialize_2_15, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@list'-[]}]}])) :-
		trig_quads('<http://e/s> <http://e/p> () .', Quads),
		serialize_term(Quads, [], Term).

	test(rdf_json_ld_serialize_2_16, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@list'-[{'@list'-[{'@value'-1}]}, {'@list'-[]}, {'@id'-'http://e/o'}]}]}])) :-
		trig_quads('<http://e/s> <http://e/p> ((1) () <http://e/o>) .', Quads),
		serialize_term(Quads, [use_native_types(true)], Term).

	% list nodes that are not well-formed are not converted
	test(rdf_json_ld_serialize_2_17, deterministic(Term == [{'@id'-'_:l', 'http://e/q'-[{'@value'-extra}], 'http://www.w3.org/1999/02/22-rdf-syntax-ns#first'-[{'@value'-a}], 'http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'-[{'@list'-[]}]}, {'@id'-'http://e/s', 'http://e/p'-[{'@id'-'_:l'}]}])) :-
		trig::parse(atom('<http://e/s> <http://e/p> _:l . _:l <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> "a"; <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> <http://www.w3.org/1999/02/22-rdf-syntax-ns#nil>; <http://e/q> "extra" .'), Quads, [bnode_labels(keep)]),
		serialize_term(Quads, [], Term).

	% list nodes referenced twice are not converted
	test(rdf_json_ld_serialize_2_18, deterministic(Term == [{'@id'-'_:l', 'http://www.w3.org/1999/02/22-rdf-syntax-ns#first'-[{'@value'-a}], 'http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'-[{'@list'-[]}]}, {'@id'-'http://e/s', 'http://e/p'-[{'@id'-'_:l'}], 'http://e/q'-[{'@id'-'_:l'}]}])) :-
		trig::parse(atom('<http://e/s> <http://e/p> _:l ; <http://e/q> _:l . _:l <http://www.w3.org/1999/02/22-rdf-syntax-ns#first> "a"; <http://www.w3.org/1999/02/22-rdf-syntax-ns#rest> <http://www.w3.org/1999/02/22-rdf-syntax-ns#nil> .'), Quads, [bnode_labels(keep)]),
		serialize_term(Quads, [], Term).

	% rdf:nil as an object outside a list is an empty list
	test(rdf_json_ld_serialize_2_19, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@list'-[]}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'))], [], Term).

	test(rdf_json_ld_serialize_2_20, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@list'-[]}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')), t(iri('http://e/s'), iri('http://e/p'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'))], [], Term).

	% named graphs
	test(rdf_json_ld_serialize_2_21, deterministic(Term == [{'@id'-'http://e/g', '@graph'-[{'@id'-'http://e/a', 'http://e/p'-[{'@value'-x}]}]}])) :-
		serialize_term([q(iri('http://e/a'), iri('http://e/p'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/g'))], [], Term).

	test(rdf_json_ld_serialize_2_22, deterministic(Term == [{'@id'-'_:g', '@graph'-[{'@id'-'http://e/a', 'http://e/p'-[{'@value'-x}]}]}, {'@id'-'http://e/d', 'http://e/p'-[{'@value'-y}]}])) :-
		serialize_term([q(iri('http://e/a'), iri('http://e/p'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'), bnode(g)), q(iri('http://e/d'), iri('http://e/p'), literal(y, 'http://www.w3.org/2001/XMLSchema#string'), default)], [], Term).

	% a node that is both in the default graph and a graph name
	test(rdf_json_ld_serialize_2_23, deterministic(Term == [{'@id'-'http://e/g', 'http://e/p'-[{'@value'-y}], '@graph'-[{'@id'-'http://e/a', 'http://e/p'-[{'@value'-x}]}]}])) :-
		serialize_term([q(iri('http://e/a'), iri('http://e/p'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/g')), q(iri('http://e/g'), iri('http://e/p'), literal(y, 'http://www.w3.org/2001/XMLSchema#string'), default)], [], Term).

	test(rdf_json_ld_serialize_2_24, deterministic(Term == [{'@id'-'http://e/g', '@graph'-[{'@id'-'http://e/a', 'http://e/p'-[{'@list'-[{'@value'-1}]}]}]}])) :-
		trig_quads('<http://e/g> { <http://e/a> <http://e/p> (1) }', Quads),
		serialize_term(Quads, [use_native_types(true)], Term).

	% ordering
	test(rdf_json_ld_serialize_2_25, deterministic(Ids == ['http://e/a', 'http://e/b'])) :-
		serialize_term([t(iri('http://e/b'), iri('http://e/p'), iri('http://e/o')), t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))], [], Term),
		ids(Term, Ids).

	test(rdf_json_ld_serialize_2_26, deterministic(Ids == ['http://e/b', 'http://e/a'])) :-
		serialize_term([t(iri('http://e/b'), iri('http://e/p'), iri('http://e/o')), t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))], [ordered(false)], Term),
		ids(Term, Ids).

	test(rdf_json_ld_serialize_2_27, deterministic(Keys == ['@id', 'http://e/a', 'http://e/b'])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/b'), iri('http://e/o')), t(iri('http://e/s'), iri('http://e/a'), iri('http://e/o'))], [], [{Pairs}]),
		pair_keys(Pairs, Keys).

	test(rdf_json_ld_serialize_2_28, deterministic(Keys == ['@id', 'http://e/b', 'http://e/a'])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/b'), iri('http://e/o')), t(iri('http://e/s'), iri('http://e/a'), iri('http://e/o'))], [ordered(false)], [{Pairs}]),
		pair_keys(Pairs, Keys).

	% duplicated statements and values
	test(rdf_json_ld_serialize_2_29, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@id'-'http://e/o'}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')), t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], [], Term).

	test(rdf_json_ld_serialize_2_30, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-1}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')), t(iri('http://e/s'), iri('http://e/p'), literal('01', 'http://www.w3.org/2001/XMLSchema#integer'))], [use_native_types(true)], Term).

	% JSON literals
	test(rdf_json_ld_serialize_2_31, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-{a-[1, 2]}, '@type'-'@json'}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal('{"a":[1,2]}', 'http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON'))], [], Term).

	% base directions
	test(rdf_json_ld_serialize_2_32, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-a, '@language'-en, '@direction'-rtl}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal(a, 'https://www.w3.org/ns/i18n#en_rtl'))], [rdf_direction(i18n_datatype)], Term).

	test(rdf_json_ld_serialize_2_33, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-a, '@direction'-ltr}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal(a, 'https://www.w3.org/ns/i18n#_ltr'))], [rdf_direction(i18n_datatype)], Term).

	test(rdf_json_ld_serialize_2_34, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-a, '@type'-'https://www.w3.org/ns/i18n#en_rtl'}]}])) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal(a, 'https://www.w3.org/ns/i18n#en_rtl'))], [], Term).

	test(rdf_json_ld_serialize_2_35, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-a, '@language'-en, '@direction'-rtl}]}])) :-
		trig_quads('<http://e/s> <http://e/p> [ <http://www.w3.org/1999/02/22-rdf-syntax-ns#value> "a"; <http://www.w3.org/1999/02/22-rdf-syntax-ns#language> "en"; <http://www.w3.org/1999/02/22-rdf-syntax-ns#direction> "rtl" ] .', Quads),
		serialize_term(Quads, [rdf_direction(compound_literal)], Term).

	% compaction
	test(rdf_json_ld_serialize_2_36, deterministic(Term == {'@context'-Context, '@id'-'http://e/s', p-v})) :-
		Context = {'@vocab'-'http://e/'},
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'))], [context(Context)], Term).

	test(rdf_json_ld_serialize_2_37, deterministic(Term == {'@context'-Context, '@id'-'http://e/s', p-v})) :-
		Context = {'@vocab'-'http://e/'},
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'))], [context({'@context'-Context})], Term).

	test(rdf_json_ld_serialize_2_38, deterministic(Term == {'@context'-Context})) :-
		Context = {'@vocab'-'http://e/'},
		serialize_term([], [context(Context)], Term).

	test(rdf_json_ld_serialize_2_39, deterministic(Graph == 2)) :-
		Context = {'@vocab'-'http://e/'},
		serialize_term([t(iri('http://e/s1'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string')), t(iri('http://e/s2'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'))], [context(Context)], {'@context'-Context, '@graph'-Nodes}),
		length(Nodes, Graph).

	% compaction options passed to the json_ld library
	test(rdf_json_ld_serialize_2_40, deterministic(Term == {'@context'-'http://e/ctx', '@id'-'http://e/s', knows-'http://e/o'})) :-
		serialize_term([t(iri('http://e/s'), iri('http://e/knows'), iri('http://e/o'))], [context('http://e/ctx'), document_loader(jlr_test_loader)], Term).

	test(rdf_json_ld_serialize_2_41, deterministic(Term == {'@context'-Context, '@id'-s, p-{'@id'-o}})) :-
		Context = {'@vocab'-'http://e/'},
		serialize_term([t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], [context(Context), base('http://e/')], Term).

	% sinks
	test(rdf_json_ld_serialize_2_42, deterministic(Codes == [0'[, 0']])) :-
		serialize(codes(Codes), []).

	test(rdf_json_ld_serialize_2_43, deterministic(Chars == ['[', ']'])) :-
		serialize(chars(Chars), []).

	test(rdf_json_ld_serialize_2_44, deterministic) :-
		^^file_path('test_files/output.jsonld', Path),
		Statements = [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))],
		serialize(file(Path), Statements),
		parse(file(Path), Statements1),
		Statements1 == Statements.

	test(rdf_json_ld_serialize_2_45, deterministic) :-
		^^file_path('test_files/output.jsonld', Path),
		Statements = [q(iri('http://e/s'), iri('http://e/p'), lang_literal(v, en), default)],
		open(Path, write, Stream),
		serialize(stream(Stream), Statements),
		close(Stream),
		parse(file(Path), Statements1),
		Statements1 == Statements.

	% order(sorted) sorts the statements
	test(rdf_json_ld_serialize_2_46, deterministic(Ids == ['http://e/a', 'http://e/b'])) :-
		serialize_term([t(iri('http://e/b'), iri('http://e/p'), iri('http://e/o')), t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))], [order(sorted), ordered(false)], Term),
		ids(Term, Ids).

	% errors
	test(rdf_json_ld_serialize_2_47, error(instantiation_error)) :-
		serialize(_, []).

	test(rdf_json_ld_serialize_2_48, error(instantiation_error)) :-
		serialize(atom(_), _).

	test(rdf_json_ld_serialize_2_49, error(type_error(list, foo))) :-
		serialize(atom(_), foo).

	test(rdf_json_ld_serialize_2_50, error(domain_error(rdf_sink, foo(bar)))) :-
		serialize(foo(bar), []).

	test(rdf_json_ld_serialize_2_51, error(instantiation_error)) :-
		serialize(atom(_), [t(iri('http://e/s'), iri('http://e/p'), _)]).

	test(rdf_json_ld_serialize_2_52, error(domain_error(rdf_statement, t(iri(s), iri(p), triple_term(iri(a), iri(b), iri(c)))))) :-
		serialize(atom(_), [t(iri(s), iri(p), triple_term(iri(a), iri(b), iri(c)))]).

	test(rdf_json_ld_serialize_2_53, error(domain_error(rdf_statement, t(literal(a, b), iri(p), iri(o))))) :-
		serialize(atom(_), [t(literal(a, b), iri(p), iri(o))]).

	test(rdf_json_ld_serialize_3_01, error(domain_error(option, foo(bar)))) :-
		serialize(atom(_), [], [foo(bar)]).

	test(rdf_json_ld_serialize_3_02, error(domain_error(option, use_native_types(maybe)))) :-
		serialize(atom(_), [], [use_native_types(maybe)]).

	test(rdf_json_ld_serialize_3_03, error(domain_error(option, ordered(1)))) :-
		serialize(atom(_), [], [ordered(1)]).

	test(rdf_json_ld_serialize_3_04, error(domain_error(option, rdf_direction(bar)))) :-
		serialize(atom(_), [], [rdf_direction(bar)]).

	test(rdf_json_ld_serialize_3_05, error(domain_error(rdf_statement, _))) :-
		serialize(atom(_), [t(iri(s), iri(p), dir_lang_literal(a, en, ltr))], [version('1.1')]).

	% round trip tests

	test(rdf_json_ld_round_trip_1_01, true) :-
		round_trip('@prefix : <http://e/> . :s :p :o, "x", "y"@en, 42, 1.5E0, true ; :q [ :r :s ] .', []).

	test(rdf_json_ld_round_trip_1_02, true) :-
		round_trip('@prefix : <http://e/> . :s :p :o, "x", "y"@en, 42, 1.5E0, true ; :q [ :r :s ] .', [use_native_types(true)]).

	test(rdf_json_ld_round_trip_1_03, true) :-
		round_trip('@prefix : <http://e/> . :s :p (1 2 3), () ; :q ((:a) :b) .', []).

	test(rdf_json_ld_round_trip_1_04, true) :-
		round_trip('@prefix : <http://e/> . :s :p (1 2 3), () ; :q ((:a) :b) .', [use_native_types(true), ordered(false)]).

	test(rdf_json_ld_round_trip_1_05, true) :-
		round_trip('@prefix : <http://e/> . :s :p :o . :g1 { :a :p "x" . :b :p _:n . _:n :q (1 2) } _:g2 { :c :p :d } :g1 :p :g2 .', []).

	test(rdf_json_ld_round_trip_1_06, true) :-
		round_trip('@prefix : <http://e/> . :s a :T1, :T2 ; :p :o .', [use_rdf_type(true)]).

	test(rdf_json_ld_round_trip_1_07, true) :-
		round_trip('@prefix : <http://e/> . :s a :T1, :T2 ; :p :o . :g { :a a :T3 }', []).

	test(rdf_json_ld_round_trip_1_08, true) :-
		round_trip('@prefix : <http://e/> . :s :p :o, "x" . :g { :a :b _:n . _:n :c (1 2) }', [context({'@vocab'-'http://e/'})]).

	test(rdf_json_ld_round_trip_1_09, true) :-
		round_trip('@prefix : <http://e/> . :s :p "text"@en--ltr, "texto"@es--rtl .', [rdf_direction(rdf_1_2)]).

	test(rdf_json_ld_round_trip_1_10, true) :-
		round_trip('@prefix : <http://e/> . :s :p "text"^^<https://www.w3.org/ns/i18n#en_ltr>, "texto"^^<https://www.w3.org/ns/i18n#_rtl> .', [rdf_direction(i18n_datatype)]).

	test(rdf_json_ld_round_trip_1_11, true) :-
		round_trip('@prefix : <http://e/> . @prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> . :s :p [ rdf:value "text"; rdf:language "en"; rdf:direction "ltr" ], [ rdf:value "texto"; rdf:direction "rtl" ] .', [rdf_direction(compound_literal)]).

	test(rdf_json_ld_round_trip_1_12, true) :-
		round_trip('@prefix : <http://e/> . :s :p "{\\"a\\":[1,2]}"^^<http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON> .', []).

	test(rdf_json_ld_round_trip_1_13, true) :-
		round_trip('@prefix : <http://e/> . :s :p "a\\nb\\t\\"c\\"\\\\" , "" , "1"^^:dt .', []).

	test(rdf_json_ld_round_trip_1_14, true) :-
		^^file_path('test_files/sample.jsonld', Path),
		parse(file(Path), Quads0),
		serialize(atom(Atom), Quads0),
		parse(atom(Atom), Quads),
		isomorphic(Quads0, Quads).

	% the output of the other RDF syntax libraries
	test(rdf_json_ld_round_trip_1_15, true) :-
		turtle::parse(atom('@prefix : <http://e/> . :s :p [ :q :o ] , ( 1 2 ) .'), Triples),
		serialize(atom(Atom), Triples),
		parse(atom(Atom), Quads),
		trig::serialize(atom(TriG), Quads),
		trig::parse(atom(TriG), Quads1),
		turtle::serialize(atom(Turtle), Triples),
		trig::parse(atom(Turtle), Quads2),
		isomorphic(Quads2, Quads),
		isomorphic(Quads, Quads1).

	% datasets
	test(rdf_json_ld_round_trip_1_16, true) :-
		trig_quads('@prefix : <http://e/> . :s :p :o . :g { :a :p :b }', Quads),
		rdf_dataset::new(Quads, Dataset),
		rdf_dataset::quads(Dataset, Quads1),
		serialize(atom(Atom), Quads1),
		parse(atom(Atom), Quads2),
		isomorphic(Quads, Quads2).

	% auxiliary predicates

	expect(JSON, TriG) :-
		parse(atom(JSON), Quads),
		trig_quads(TriG, Expected),
		isomorphic(Quads, Expected).

	trig_quads(TriG, Quads) :-
		trig::parse(atom(TriG), Quads).

	round_trip(TriG, Options) :-
		trig_quads(TriG, Quads),
		serialize(atom(Atom), Quads, Options),
		parse(atom(Atom), Quads1, Options),
		isomorphic(Quads, Quads1).

	serialize_term(Statements, Options, Term) :-
		serialize(atom(Atom), Statements, Options),
		json_ld::parse(atom(Atom), Term).

	objects(Quads, Objects) :-
		objects_(Quads, Objects).

	objects_([], []).
	objects_([q(_, _, Object, _)| Quads], [Object| Objects]) :-
		objects_(Quads, Objects).

	native_values([], []).
	native_values([{'@value'-Value}| Objects], [Value| Values]) :-
		native_values(Objects, Values).

	ids([], []).
	ids([{Pairs}| Nodes], [Id| Ids]) :-
		(	Pairs = ('@id'-Id, _) ->
			true
		;	Pairs = ('@id'-Id)
		),
		ids(Nodes, Ids).

	pair_keys((Key-_, Pairs), [Key| Keys]) :-
		!,
		pair_keys(Pairs, Keys).
	pair_keys(Key-_, [Key]).

:- end_object.
