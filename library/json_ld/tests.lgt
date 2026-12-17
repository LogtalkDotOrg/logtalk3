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
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-17,
		comment is 'Tests for the "json_ld" library.'
	]).

	:- uses(json_ld, [
		parse/2, generate/2, expand/2, expand/3, compact/3, compact/4, flatten/2, flatten/3, flatten/4, frame/3, frame/4
	]).

	:- uses(list, [
		valid/1 as is_list/1
	]).

	:- uses(lgtunit, [
		assertion/1, assertion/2
	]).

	cover(json_ld).
	cover(json_ld(_)).
	cover(json_ld(_, _, _)).

	cleanup :-
		^^clean_file('test_files/output.jsonld'),
		^^clean_file('test_files/output2.jsonld').

	% =============== Error Handling Tests ===============

	test(json_ld_parse_error_var_source, error(instantiation_error)) :-
		parse(_, _).

	test(json_ld_parse_error_invalid_source, error(domain_error(json_ld_source, _))) :-
		parse(invalid(foo), _).

	test(json_ld_generate_error_var_sink, error(instantiation_error)) :-
		generate(_, {}).

	test(json_ld_generate_error_invalid_sink, error(domain_error(json_ld_sink, _))) :-
		generate(invalid(foo), {}).

	test(json_ld_expand_error_var_document, error(instantiation_error)) :-
		expand(_, _).

	test(json_ld_compact_error_var_document, error(instantiation_error)) :-
		compact(_, {}, _).

	test(json_ld_compact_error_var_context, error(instantiation_error)) :-
		compact({}, _, _).

	test(json_ld_frame_error_var_document, error(instantiation_error)) :-
		frame(_, {}, _).

	test(json_ld_frame_error_var_frame, error(instantiation_error)) :-
		frame({}, _, _).

	test(json_ld_expand_error_var_options, error(instantiation_error)) :-
		expand({}, _, _).

	test(json_ld_expand_error_options_not_list, error(type_error(list, foo))) :-
		expand({}, _, foo).

	test(json_ld_expand_error_unknown_option, error(domain_error(option, foo(bar)))) :-
		expand({}, _, [foo(bar)]).

	test(json_ld_expand_error_invalid_option_value, error(domain_error(option, processing_mode('2.0')))) :-
		expand({}, _, [processing_mode('2.0')]).

	test(json_ld_frame_error_invalid_option_value, error(domain_error(option, embed(sometimes)))) :-
		frame({}, {}, _, [embed(sometimes)]).

	% =============== Parsing Tests ===============

	test(json_ld_parse_from_file, deterministic) :-
		^^file_path('test_files/simple_person.jsonld', Path),
		parse(file(Path), Term),
		assertion(ground(Term)).

	test(json_ld_parse_from_atom, deterministic(Term == {'@id'-'http://example.org/1'})) :-
		parse(atom('{"@id":"http://example.org/1"}'), Term).

	test(json_ld_parse_from_codes, deterministic) :-
		atom_codes('{"@type":"Person"}', Codes),
		parse(codes(Codes), Term),
		assertion(Term == {'@type'-'Person'}).

	test(json_ld_parse_from_chars, deterministic) :-
		atom_chars('{"name":"test"}', Chars),
		parse(chars(Chars), Term),
		assertion(Term == {name-test}).

	test(json_ld_parse_simple_person, deterministic) :-
		^^file_path('test_files/simple_person.jsonld', Path),
		parse(file(Path), Term),
		assertion(Term = {'@context'-_, name-'Manu Sporny', homepage-'http://manu.sporny.org/', image-'http://manu.sporny.org/images/manu.png'}).

	test(json_ld_parse_graph, deterministic) :-
		^^file_path('test_files/graph.jsonld', Path),
		parse(file(Path), Term),
		assertion(Term = {'@context'-_, '@graph'-_}).

	test(json_ld_parse_expanded, deterministic) :-
		^^file_path('test_files/expanded.jsonld', Path),
		parse(file(Path), Term),
		assertion(is_list(Term)).

	test(json_ld_parse_empty_context, deterministic) :-
		^^file_path('test_files/empty_context.jsonld', Path),
		parse(file(Path), _Term).

	% =============== Generation Tests ===============

	test(json_ld_generate_to_atom, deterministic) :-
		generate(atom(Atom), {'@id'-'http://example.org/1'}),
		assertion(atom(Atom)).

	test(json_ld_generate_to_codes, deterministic) :-
		generate(codes(Codes), {'@id'-'http://example.org/1'}),
		assertion(is_list(Codes)).

	test(json_ld_generate_to_chars, deterministic) :-
		generate(chars(Chars), {'@id'-'http://example.org/1'}),
		assertion(is_list(Chars)).

	test(json_ld_roundtrip_atom, deterministic(Term == {'@id'-'http://example.org/1', name-test})) :-
		generate(atom(Atom), {'@id'-'http://example.org/1', name-test}),
		parse(atom(Atom), Term).

	% =============== Expansion Tests: Core Features ===============

	test(json_ld_codes_expand_unicode_null, true(Expanded == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-codes([0, 0xE9, 0x1F600]), '@language'-en}]}])) :-
		Document = {'@id'-'http://e/s', 'http://e/p'-{'@value'-codes([0, 0xE9, 0x1F600]), '@language'-en}},
		json_ld(codes)::expand(Document, Expanded).

	test(json_ld_codes_flatten_unicode_null, true) :-
		Document = {'@id'-'http://e/s', 'http://e/p'-{'@value'-codes([0, 0xE9, 0x1F600]), '@language'-en}},
		json_ld(codes)::flatten(Document, @null, Flattened),
		Flattened = [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-codes([0, 0xE9, 0x1F600]), '@language'-en}]}].

	test(json_ld_codes_compact_unicode_null, true(Expanded == RoundTrip)) :-
		Document = {'@id'-'http://e/s', 'http://e/p'-{'@value'-codes([0, 0xE9, 0x1F600]), '@language'-en}},
		json_ld(codes)::expand(Document, Expanded),
		json_ld(codes)::compact(Expanded, {'@context'-{name-'http://e/p'}}, Compacted),
		json_ld(codes)::expand(Compacted, RoundTrip).

	test(json_ld_codes_load_invalid_utf8, error(domain_error(json_ld_loading_document_failed, _)), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		^^file_path('test_files/invalid-utf8.jsonld', Path),
		atom_concat('file://', Path, URL),
		json_ld(codes)::expand(url(URL), _).

	test(json_ld_codes_parse_invalid_utf8_file, error(domain_error(json, file(_))), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		^^file_path('test_files/invalid-utf8.jsonld', Path),
		json_ld(codes)::parse(file(Path), _).

	test(json_ld_codes_utf8_file_round_trip_fallback, true(Document == Parsed), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		^^file_path('test_files/unicode_null.jsonld', Input),
		^^file_path('test_files/output2.jsonld', Output),
		json_ld(codes)::parse(file(Input), Document),
		json_ld(codes)::generate(file(Output), Document),
		json_ld(codes)::parse(file(Output), Parsed),
		json_ld(codes)::expand(Parsed, Expanded),
		assertion(Expanded == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-codes([0xE9, 0x1F600, 0]), '@language'-en}]}]).

	test(json_ld_codes_utf8_binary_stream_round_trip, true(Document == Parsed), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		^^file_path('test_files/unicode_null.jsonld', Input),
		^^file_path('test_files/output2.jsonld', Output),
		open(Input, read, InputStream, [type(binary)]),
		json_ld(codes)::parse(stream(InputStream), Document),
		close(InputStream),
		open(Output, write, OutputStream, [type(binary)]),
		json_ld(codes)::generate(stream(OutputStream), Document),
		close(OutputStream),
		json_ld(codes)::parse(file(Output), Parsed).

	test(json_ld_codes_utf8_text_stream_round_trip, true(Document == Parsed), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		^^file_path('test_files/unicode_null.jsonld', Input),
		^^file_path('test_files/output2.jsonld', Output),
		open(Input, read, InputStream),
		json_ld(codes)::parse(stream(InputStream), Document),
		close(InputStream),
		open(Output, write, OutputStream),
		json_ld(codes)::generate(stream(OutputStream), Document),
		close(OutputStream),
		json_ld(codes)::parse(file(Output), Parsed).

	test(json_ld_codes_reject_invalid_scalar, error(domain_error(json_term, codes([0, 0xD800])))) :-
		json_ld(codes)::expand({'http://e/p'-codes([0, 0xD800])}, _).

	test(json_ld_expand_simple_context, deterministic) :-
		parse(atom('{"@context":{"name":"http://schema.org/name"},"name":"Manu"}'), Doc),
		expand(Doc, Expanded),
		assertion(Expanded == [{'http://schema.org/name'-[{'@value'-'Manu'}]}]).

	test(json_ld_expand_id, deterministic) :-
		parse(atom('{"@context":{"name":"http://schema.org/name"},"@id":"http://example.org/1","name":"Test"}'), Doc),
		expand(Doc, [Node]),
		assertion(Node == {'@id'-'http://example.org/1', 'http://schema.org/name'-[{'@value'-'Test'}]}).

	test(json_ld_expand_type_single, deterministic) :-
		parse(atom('{"@context":{"@vocab":"http://schema.org/"},"@type":"Person"}'), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@type'-['http://schema.org/Person']}).

	test(json_ld_expand_type_multiple, deterministic) :-
		^^file_path('test_files/multiple_types.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@id'-'http://example.org/people/1', '@type'-['http://schema.org/Person', 'http://schema.org/Author'], _}).

	test(json_ld_expand_vocab, deterministic) :-
		^^file_path('test_files/context_vocab.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@type'-['http://schema.org/Person'], 'http://schema.org/name'-_, 'http://schema.org/jobTitle'-_}).

	test(json_ld_expand_base, deterministic) :-
		^^file_path('test_files/context_base.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@id'-'http://example.org/person/1', 'http://schema.org/name'-_}).

	test(json_ld_expand_base_parent_path, deterministic(Expanded == [{'@id'-'http://example.org/a/d', '@type'-['http://example.org/T']}])) :-
		expand({'@context'-{'@base'-'http://example.org/a/b/c'}, '@id'-'../d', '@type'-'http://example.org/T'}, Expanded).

	test(json_ld_expand_base_query_reference, deterministic(Expanded == [{'@id'-'http://example.org/a/b?q=1', '@type'-['http://example.org/T']}])) :-
		expand({'@context'-{'@base'-'http://example.org/a/b?old#frag'}, '@id'-'?q=1', '@type'-'http://example.org/T'}, Expanded).

	test(json_ld_expand_base_fragment_reference, deterministic(Expanded == [{'@id'-'http://example.org/a/b?old#new', '@type'-['http://example.org/T']}])) :-
		expand({'@context'-{'@base'-'http://example.org/a/b?old#frag'}, '@id'-'#new', '@type'-'http://example.org/T'}, Expanded).

	test(json_ld_expand_compact_iri, deterministic) :-
		^^file_path('test_files/compact_iri.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@id'-'http://example.org/people/1', 'http://xmlns.com/foaf/0.1/name'-_, 'http://purl.org/dc/terms/title'-_}).

	% =============== Expansion Tests: Value Objects ===============

	test(json_ld_expand_typed_value, deterministic) :-
		^^file_path('test_files/typed_value.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://purl.org/dc/terms/modified'-_}).

	test(json_ld_expand_language_tagged, deterministic) :-
		^^file_path('test_files/language_tagged.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://schema.org/name'-_, 'http://schema.org/description'-_}).

	test(json_ld_expand_default_language, deterministic) :-
		^^file_path('test_files/default_language.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@type'-_, 'http://schema.org/name'-_, 'http://schema.org/author'-_}).

	% =============== Expansion Tests: Graph and Structure ===============

	test(json_ld_expand_graph, deterministic) :-
		^^file_path('test_files/graph.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, Nodes),
		assertion(Nodes = [{'@id'-'http://example.org/people/1', '@type'-['http://schema.org/Person'], 'http://schema.org/name'-_}, {'@id'-'http://example.org/people/2', '@type'-['http://schema.org/Person'], 'http://schema.org/name'-_}]).

	test(json_ld_expand_reverse, deterministic) :-
		^^file_path('test_files/reverse_property.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@id'-'http://example.org/people/1', 'http://schema.org/name'-_, '@reverse'-_}).

	test(json_ld_expand_list, deterministic) :-
		^^file_path('test_files/list.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, Expanded),
		assertion(Expanded == [{'@id'-'http://example.org/people/1', 'http://xmlns.com/foaf/0.1/nick'-[{'@list'-[{'@value'-'joe'}, {'@value'-'bob'}, {'@value'-'jaybee'}]}]}]).

	test(json_ld_expand_list_null, deterministic(Expanded == [{'http://example.org/items'-[{'@list'-[]}]}])) :-
		expand({'@context'-{'@vocab'-'http://example.org/'}, items-{'@list'- @null}}, Expanded).

	% lists of lists are allowed in JSON-LD 1.1
	% lists of lists are allowed in JSON-LD 1.1
	test(json_ld_expand_list_of_lists, deterministic(Expanded == [{'http://example.org/items'-[{'@list'-[{'@list'-[{'@value'-a}]}]}]}])) :-
		expand({'@context'-{items-{'@id'-'http://example.org/items', '@container'-'@list'}}, items-[[a]]}, Expanded).

	test(json_ld_expand_set, deterministic) :-
		^^file_path('test_files/set.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, Expanded),
		assertion(Expanded == [{'@id'-'http://example.org/people/1', 'http://xmlns.com/foaf/0.1/nick'-[{'@value'-'joe'}, {'@value'-'bob'}]}]).

	test(json_ld_expand_included, deterministic) :-
		^^file_path('test_files/included.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@id'-'http://example.org/collection', '@type'-_, '@included'-_}).

	test(json_ld_expand_index, deterministic) :-
		^^file_path('test_files/index.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@id'-'http://example.org/people/1', '@type'-_, 'http://schema.org/name'-_, '@index'-'person-index'}).

	test(json_ld_expand_blank_node, deterministic) :-
		^^file_path('test_files/blank_node.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@id'-'_:b0', 'http://schema.org/name'-_, 'http://schema.org/knows'-_}).

	% =============== Expansion Tests: Multiple Contexts ===============

	test(json_ld_expand_multiple_contexts, deterministic) :-
		^^file_path('test_files/multiple_contexts.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://schema.org/name'-_, 'http://schema.org/url'-_}).

	% =============== Expansion Tests: Nested Objects ===============

	test(json_ld_expand_nested_objects, deterministic) :-
		^^file_path('test_files/nested_objects.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@type'-_, 'http://schema.org/name'-_, 'http://schema.org/knows'-_}).

	test(json_ld_expand_schema_org_event, deterministic) :-
		^^file_path('test_files/schema_org_event.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@type'-_, 'http://schema.org/name'-_, 'http://schema.org/startDate'-_, 'http://schema.org/endDate'-_, 'http://schema.org/location'-_, 'http://schema.org/organizer'-_}).

	% =============== Expansion Tests: Type Coercion ===============

	test(json_ld_expand_type_coercion_id, deterministic) :-
		^^file_path('test_files/type_coercion.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://schema.org/name'-_, 'http://schema.org/url'-_}).

	test(json_ld_expand_expanded_term_def, deterministic) :-
		^^file_path('test_files/expanded_term_definition.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'@id'-'http://example.org/people/1', 'http://schema.org/name'-_, 'http://schema.org/age'-_, 'http://schema.org/url'-_}).

	% =============== Expansion Tests: Scalars and Special Values ===============

	test(json_ld_expand_boolean_true, deterministic) :-
		parse(atom('{"@context":{"@vocab":"http://example.org/"},"active":true}'), Doc),
		expand(Doc, Expanded),
		assertion(Expanded == [{'http://example.org/active'-[{'@value'- @true}]}]).

	test(json_ld_expand_boolean_false, deterministic) :-
		parse(atom('{"@context":{"@vocab":"http://example.org/"},"active":false}'), Doc),
		expand(Doc, Expanded),
		assertion(Expanded == [{'http://example.org/active'-[{'@value'- @false}]}]).

	test(json_ld_expand_null_value, deterministic(Expanded == [])) :-
		parse(atom('{"@context":{"@vocab":"http://example.org/"},"prop":null}'), Doc),
		expand(Doc, Expanded).

	test(json_ld_expand_number_integer, deterministic) :-
		parse(atom('{"@context":{"@vocab":"http://example.org/"},"count":42}'), Doc),
		expand(Doc, Expanded),
		assertion(Expanded == [{'http://example.org/count'-[{'@value'-42}]}]).

	test(json_ld_expand_number_float, deterministic) :-
		parse(atom('{"@context":{"@vocab":"http://example.org/"},"value":3.14}'), Doc),
		expand(Doc, Expanded),
		assertion(Expanded == [{'http://example.org/value'-[{'@value'-3.14}]}]).

	test(json_ld_expand_array_values, deterministic) :-
		parse(atom('{"@context":{"@vocab":"http://example.org/"},"tags":["a","b","c"]}'), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://example.org/tags'-_}).

	% =============== Expansion Tests: Already-Expanded Form ===============

	test(json_ld_expand_already_expanded_array, deterministic) :-
		^^file_path('test_files/expanded.jsonld', Path),
		parse(file(Path), Doc),
		expand(Doc, Expanded),
		assertion(is_list(Expanded)).

	% =============== Expansion Tests: Inline Atom Sources ===============

	test(json_ld_expand_empty_object, deterministic(Expanded == [])) :-
		expand({}, Expanded).

	test(json_ld_expand_no_context, deterministic) :-
		expand({'http://schema.org/name'-'Test'}, Expanded),
		assertion(Expanded == [{'http://schema.org/name'-[{'@value'-'Test'}]}]).

	% =============== Compaction Tests ===============

	test(json_ld_compact_simple, deterministic) :-
		Context = {'@context'-{name-'http://schema.org/name'}},
		expand({'@context'-{name-'http://schema.org/name'}, name-'Manu'}, Expanded),
		compact(Expanded, Context, Compacted),
		assertion(ground(Compacted)).

	test(json_ld_compact_with_vocab, deterministic) :-
		Context = {'@context'-{'@vocab'-'http://schema.org/'}},
		expand({'@context'-{'@vocab'-'http://schema.org/'}, '@type'-'Person', name-'Jane'}, Expanded),
		compact(Expanded, Context, Compacted),
		assertion(ground(Compacted)).

	test(json_ld_compact_empty_list, deterministic(Compacted == {})) :-
		compact([], {'@context'-{}}, Compacted).

	% =============== Parametric Object Tests ===============

	test(json_ld_parse_curly_dash_atom, deterministic) :-
		json_ld(curly, dash, atom)::parse(atom('{"@id":"http://example.org/1"}'), Term),
		assertion(Term == {'@id'-'http://example.org/1'}).

	test(json_ld_parse_list_dash_atom, deterministic) :-
		json_ld(list, dash, atom)::parse(atom('{"@id":"http://example.org/1"}'), Term),
		assertion(Term == json(['@id'-'http://example.org/1'])).

	test(json_ld_parse_list_equal_atom, deterministic) :-
		json_ld(list, equal, atom)::parse(atom('{"@id":"http://example.org/1"}'), Term),
		assertion(Term == json(['@id'='http://example.org/1'])).

	test(json_ld_parse_list_colon_atom, deterministic) :-
		json_ld(list, colon, atom)::parse(atom('{"@id":"http://example.org/1"}'), Term),
		assertion(Term == json([':'('@id','http://example.org/1')])).

	test(json_ld_parse_curly_dash_chars, deterministic) :-
		json_ld(curly, dash, chars)::parse(atom('{"@id":"http://example.org/1"}'), Term),
		assertion(Term == {chars(['@',i,d])-chars([h,t,t,p,:,/,/,e,x,a,m,p,l,e,'.',o,r,g,/,'1'])}).

	test(json_ld_shorthand_object_1, deterministic) :-
		json_ld(atom)::parse(atom('{"name":"test"}'), Term),
		assertion(Term == {name-test}).

	test(json_ld_shorthand_object_0, deterministic) :-
		json_ld::parse(atom('{"name":"test"}'), Term),
		assertion(Term == {name-test}).

	% =============== Expansion with List Representation ===============

	test(json_ld_expand_list_representation, deterministic) :-
		json_ld(list, dash, atom)::parse(atom('{"@context":{"name":"http://schema.org/name"},"name":"Test"}'), Doc),
		json_ld(list, dash, atom)::expand(Doc, Expanded),
		assertion(Expanded == [json(['http://schema.org/name'-[json(['@value'-'Test'])]])]).

	% =============== Roundtrip Tests ===============

	test(json_ld_roundtrip_file, deterministic) :-
		^^file_path('test_files/simple_person.jsonld', Path),
		parse(file(Path), Term),
		generate(atom(Atom), Term),
		assertion(atom(Atom)),
		parse(atom(Atom), Term2),
		assertion(ground(Term2)).

	test(json_ld_roundtrip_expand_compact, deterministic) :-
		Doc = {'@context'-{name-'http://schema.org/name'}, name-'Manu'},
		Context = {'@context'-{name-'http://schema.org/name'}},
		expand(Doc, Expanded),
		compact(Expanded, Context, _Compacted).

	% =============== Additional Coverage Tests ===============

	% expand_document/3 clause 1: empty list
	test(json_ld_expand_empty_list, deterministic(Expanded == [])) :-
		expand([], Expanded).

	% expand_document/3 clause 4: scalar value
	% free-floating values are dropped
	test(json_ld_expand_scalar_value, deterministic(Expanded == [])) :-
		expand(42, Expanded).

	% expand_document/3 clause 4: string value
	test(json_ld_expand_string_value, deterministic(Expanded == [])) :-
		expand(hello, Expanded).

	% compact_document/3 clause 4: scalar value
	test(json_ld_compact_scalar_value, deterministic(Compacted == {})) :-
		compact(42, {'@context'-{}}, Compacted).

	% compact_value_array/3 clause 1: empty array
	test(json_ld_compact_value_empty_array, deterministic) :-
		expand({'@context'-{'@vocab'-'http://example.org/'}, items-[]}, Expanded),
		compact(Expanded, {'@context'-{'@vocab'-'http://example.org/'}}, Compacted),
		assertion(ground(Compacted)).

	% compact_value_array/3 clause 3: multi-element array
	test(json_ld_compact_value_multi_array, deterministic) :-
		expand({'@context'-{'@vocab'-'http://example.org/'}, items-[1, 2, 3]}, Expanded),
		compact(Expanded, {'@context'-{'@vocab'-'http://example.org/'}}, Compacted),
		assertion(ground(Compacted)).

	% process_context_entry/4: @direction handling
	test(json_ld_context_direction, deterministic) :-
		parse(atom('{"@context":{"@direction":"rtl","name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, [Node]),
		assertion(ground(Node)).

	test(json_ld_context_invalid_base, error(domain_error(json_ld_context_base, _))) :-
		parse(atom('{"@context":{"@base":true,"name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, _).

	test(json_ld_context_invalid_vocab, error(domain_error(json_ld_context_vocab, _))) :-
		parse(atom('{"@context":{"@vocab":true,"name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, _).

	test(json_ld_context_invalid_language, error(domain_error(json_ld_context_language, _))) :-
		parse(atom('{"@context":{"@language":true,"name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, _).

	test(json_ld_context_invalid_direction, error(domain_error(json_ld_context_direction, _))) :-
		parse(atom('{"@context":{"@direction":"sideways","name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, _).

	% process_context_entry/4: @version handling (ignored)
	test(json_ld_context_version, deterministic) :-
		parse(atom('{"@context":{"@version":1.1,"name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, [Node]),
		assertion(ground(Node)).

	test(json_ld_context_invalid_version, error(domain_error(json_ld_context_version, _))) :-
		parse(atom('{"@context":{"@version":1.0,"name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, _).

	% process_context_entry/4: @propagate handling
	test(json_ld_context_propagate, deterministic) :-
		parse(atom('{"@context":{"@propagate":true,"name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, [Node]),
		assertion(ground(Node)).

	test(json_ld_context_invalid_propagate, error(domain_error(json_ld_context_propagate, _))) :-
		parse(atom('{"@context":{"@propagate":"yes","name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, _).

	test(json_ld_context_invalid_propagate_prolog_true, error(domain_error(json_ld_context_propagate, _))) :-
		expand({'@context'-{'@propagate'-true, name-'http://schema.org/name'}, name-'test'}, _).

	% process_context_entry/4: @protected handling
	test(json_ld_context_protected, deterministic) :-
		parse(atom('{"@context":{"@protected":true,"name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, [Node]),
		assertion(ground(Node)).

	test(json_ld_context_invalid_protected, error(domain_error(json_ld_context_protected, _))) :-
		parse(atom('{"@context":{"@protected":"yes","name":"http://schema.org/name"},"name":"test"}'), Doc),
		expand(Doc, _).

	test(json_ld_context_invalid_protected_prolog_false, error(domain_error(json_ld_context_protected, _))) :-
		expand({'@context'-{'@protected'-false, name-'http://schema.org/name'}, name-'test'}, _).

	% process_context_entry/4: @import requires an external document loader
	% @import loads a context from a document and merges it with the local context
	test(json_ld_context_import, deterministic(Expanded == [{'http://example.org/alias'-[{'@value'-test}], 'http://schema.org/age'-[{'@value'-30}]}])) :-
		^^file_path('test_files/remote_context.jsonld', Path),
		expand({'@context'-{'@import'-Path, name-'http://example.org/alias'}, name-test, age-30}, Expanded).

	test(json_ld_context_import_invalid_value, error(domain_error(json_ld_invalid_import_value, _))) :-
		expand({'@context'-{'@import'-42}, name-test}, _).

	% remote contexts are loaded from file paths and file URLs
	test(json_ld_remote_context_path, deterministic(Expanded == [{'http://schema.org/name'-[{'@value'-test}], 'http://schema.org/age'-[{'@value'-30}]}])) :-
		^^file_path('test_files/remote_context.jsonld', Path),
		expand({'@context'-Path, name-test, age-30}, Expanded).

	test(json_ld_remote_context_file_url, deterministic(Expanded == [{'http://schema.org/name'-[{'@value'-test}]}])) :-
		^^file_path('test_files/remote_context.jsonld', Path),
		atom_concat('file://', Path, URL),
		expand({'@context'-URL, name-test}, Expanded).

	test(json_ld_remote_context_array, deterministic(Expanded == [{'http://schema.org/name'-[{'@value'-bob}], 'http://example.org/nick'-[{'@value'-test}]}])) :-
		^^file_path('test_files/remote_context.jsonld', Path),
		expand({'@context'-[Path, {nick-'http://example.org/nick'}], name-bob, nick-test}, Expanded).

	test(json_ld_remote_context_custom_loader, deterministic(Expanded == [{'http://example.org/name'-[{'@value'-test}]}])) :-
		expand({'@context'-'http://example.org/context', name-test}, Expanded, [document_loader(json_ld_test_loader)]).

	test(json_ld_remote_context_loader_failure, error(domain_error(json_ld_loading_remote_context_failed, _))) :-
		expand({'@context'-'http://example.org/missing', name-test}, _, [document_loader(json_ld_test_loader)]).

	test(json_ld_remote_context_invalid_document, error(domain_error(json_ld_invalid_remote_context, _))) :-
		expand({'@context'-'http://example.org/invalid', name-test}, _, [document_loader(json_ld_test_loader)]).

	test(json_ld_remote_context_cycle, deterministic(Expanded == [{'http://example.org/name'-[{'@value'-test}]}])) :-
		expand({'@context'-'http://example.org/cycle', name-test}, Expanded, [document_loader(json_ld_test_loader)]).

	% process_context_entry/4: term definition to null
	test(json_ld_context_term_null, deterministic) :-
		parse(atom('{"@context":{"name":null,"title":"http://schema.org/title"},"title":"test"}'), Doc),
		expand(Doc, [Node]),
		assertion(ground(Node)).

	% remove_context_value/3: @vocab to null (tests context array processing)
	test(json_ld_context_vocab_null, deterministic) :-
		parse(atom('{"@context":[{"@vocab":"http://schema.org/"},{"@vocab":null}],"http://schema.org/name":"test"}'), Doc),
		expand(Doc, Expanded),
		% The full IRI property should still expand normally
		assertion(is_list(Expanded)).

	% remove_context_value/3: @base to null
	test(json_ld_context_base_null, deterministic(Expanded == [{'@id'-foo, '@type'-['http://example.org/T']}])) :-
		parse(atom('{"@context":[{"@base":"http://example.org/"},{"@base":null}],"@id":"foo","@type":"http://example.org/T"}'), Doc),
		expand(Doc, Expanded).

	% remove_context_value/3: @language to null
	test(json_ld_context_language_null, deterministic) :-
		parse(atom('{"@context":[{"@language":"en"},{"@language":null}],"http://schema.org/name":"test"}'), Doc),
		expand(Doc, [Node]),
		assertion(ground(Node)).

	% make_value_object_id/2: @type: @id coercion
	test(json_ld_type_coercion_id, deterministic) :-
		parse(atom('{"@context":{"homepage":{"@id":"http://schema.org/url","@type":"@id"}},"homepage":"http://example.org/"}'), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://schema.org/url'-[{'@id'-'http://example.org/'}]}).

	% make_value_object_id/2: @type: @vocab coercion
	test(json_ld_type_coercion_vocab, deterministic) :-
		parse(atom('{"@context":{"@vocab":"http://schema.org/","status":{"@type":"@vocab"}},"status":"Active"}'), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://schema.org/status'-[{'@id'-'http://schema.org/Active'}]}).

	% make_typed_value_object/3: typed literal coercion
	test(json_ld_type_coercion_typed_literal, deterministic) :-
		parse(atom('{"@context":{"age":{"@id":"http://schema.org/age","@type":"http://www.w3.org/2001/XMLSchema#integer"}},"age":"30"}'), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://schema.org/age'-[{'@value'-'30', '@type'-'http://www.w3.org/2001/XMLSchema#integer'}]}).

	% find_prefix_for_iri/4: prefix:suffix compaction
	test(json_ld_compact_prefix_iri, deterministic) :-
		Expanded = [{'http://xmlns.com/foaf/0.1/name'-[{'@value'-'Alice'}]}],
		Context = {'@context'-{foaf-'http://xmlns.com/foaf/0.1/'}},
		compact(Expanded, Context, Compacted),
		assertion(ground(Compacted)).

	% pairs_to_object/2 clause 1: empty pairs
	test(json_ld_expand_object_no_properties, deterministic) :-
		expand({'@context'-{'@vocab'-'http://example.org/'}}, Expanded),
		assertion(Expanded == []).

	% parse/2 clause 3: stream parsing
	test(json_ld_parse_from_stream, deterministic) :-
		^^file_path('test_files/simple_person.jsonld', Path),
		open(Path, read, Stream),
		parse(stream(Stream), Term),
		close(Stream),
		assertion(ground(Term)).

	% generate/2 clause 2: file generation
	test(json_ld_generate_to_file, deterministic) :-
		^^file_path('test_files/output.jsonld', Path),
		generate(file(Path), {'@id'-'http://example.org/1'}),
		parse(file(Path), Term),
		assertion(Term == {'@id'-'http://example.org/1'}).

	% generate/2 clause 3: stream generation
	test(json_ld_generate_to_stream, deterministic) :-
		^^file_path('test_files/output2.jsonld', Path),
		open(Path, write, Stream),
		generate(stream(Stream), {'@id'-'http://example.org/1'}),
		close(Stream),
		parse(file(Path), Term),
		assertion(Term == {'@id'-'http://example.org/1'}).

	% pair_key_value/3 with equal representation
	test(json_ld_expand_equal_representation, deterministic(Expanded == [json(['http://example.org/name'=[json(['@value'='Test'])]])])) :-
		json_ld(list, equal, atom)::expand(json(['@context'=json(['@vocab'='http://example.org/']), name='Test']), Expanded).

	% pair_key_value/3 with colon representation
	test(json_ld_expand_colon_representation, deterministic(Expanded == [json([':'('http://example.org/name', [json([':'('@value', 'Test')])])])])) :-
		json_ld(list, colon, atom)::expand(json([':'('@context', json([':'('@vocab','http://example.org/')])), ':'(name,'Test')]), Expanded).

	% expand_pair/4 clause 13: @nest (ignored)
	test(json_ld_expand_nest, deterministic) :-
		parse(atom('{"@context":{"@vocab":"http://schema.org/"},"@nest":{"name":"Test"}}'), Doc),
		expand(Doc, Expanded),
		assertion(Expanded == [{'http://schema.org/name'-[{'@value'-'Test'}]}]).

	test(json_ld_expand_nest_array, deterministic(Expanded == [{'http://schema.org/name'-[{'@value'-'Test'}], 'http://schema.org/url'-[{'@id'-'http://example.org/'}]}])) :-
		parse(atom('{"@context":{"@vocab":"http://schema.org/","url":{"@type":"@id"}},"@nest":[{"name":"Test"},{"url":"http://example.org/"}]}'), Doc),
		expand(Doc, Expanded).

	test(json_ld_expand_nest_invalid_value, error(domain_error(json_ld_nest_value, _))) :-
		parse(atom('{"@context":{"@vocab":"http://schema.org/"},"@nest":"bad"}'), Doc),
		expand(Doc, _).

	% String representations are normalized for algorithm keys/IRIs but preserved as values
	test(json_ld_expand_chars_value, deterministic) :-
		json_ld(curly, dash, chars)::parse(atom('{"@context":{"@vocab":"http://example.org/"},"name":"test"}'), Doc),
		json_ld(curly, dash, chars)::expand(Doc, Expanded),
		assertion(Expanded == [{'http://example.org/name'-[{'@value'-chars([t,e,s,t])}]}]).

	test(json_ld_expand_codes_value, deterministic) :-
		json_ld(curly, dash, codes)::parse(atom('{"@context":{"@vocab":"http://example.org/"},"name":"test"}'), Doc),
		json_ld(curly, dash, codes)::expand(Doc, Expanded),
		assertion(Expanded == [{'http://example.org/name'-[{'@value'-codes([116,101,115,116])}]}]).

	% expand_iri/4 clause 9: fallback for unresolvable IRI
	test(json_ld_expand_unresolvable_iri, deterministic) :-
		parse(atom('{"@context":{},"unknownProp":"value"}'), Doc),
		expand(Doc, Expanded),
		% unknownProp should remain unexpanded and get filtered out
		assertion(is_list(Expanded)).

	% Keyword expansion coverage - ensure @json is tested
	test(json_ld_keyword_json, deterministic) :-
		parse(atom('{"@context":{"data":{"@id":"http://example.org/data","@type":"@json"}},"data":{"key":"value"}}'), Doc),
		expand(Doc, Expanded),
		assertion(is_list(Expanded)).

	% Type coercion with list values - expand_list_elements/4 with type coercion
	test(json_ld_type_coercion_id_list, deterministic) :-
		parse(atom('{"@context":{"links":{"@id":"http://schema.org/links","@type":"@id"}},"links":["http://example.org/a","http://example.org/b"]}'), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://schema.org/links'-[{'@id'-'http://example.org/a'}, {'@id'-'http://example.org/b'}]}).

	% find_prefix_for_iri/4 with multiple prefixes - tests clause 3 (recursive)
	test(json_ld_compact_multiple_prefixes, deterministic) :-
		Expanded = [{'http://purl.org/dc/terms/title'-[{'@value'-'Title'}], 'http://xmlns.com/foaf/0.1/name'-[{'@value'-'Name'}]}],
		Context = {'@context'-{dc-'http://purl.org/dc/terms/', foaf-'http://xmlns.com/foaf/0.1/'}},
		compact(Expanded, Context, Compacted),
		assertion(ground(Compacted)).

	% Compact with term definition in context - term def entries have compound keys that
	% are filtered by atom(Key) check, not separate is_term_def_key predicate
	test(json_ld_compact_with_term_def, deterministic) :-
		Expanded = [{'http://schema.org/name'-[{'@value'-'Alice'}]}],
		Context = {'@context'-{name-{'@id'-'http://schema.org/name'}}},
		compact(Expanded, Context, Compacted),
		assertion(ground(Compacted)).

	% Compact IRI not matching term, uses prefix search
	test(json_ld_compact_skip_term_def_key, deterministic) :-
		Expanded = [{'http://xmlns.com/foaf/0.1/homepage'-[{'@id'-'http://example.org/'}]}],
		% Context has both term def and prefix
		Context = {'@context'-{foaf-'http://xmlns.com/foaf/0.1/', knows-{'@id'-'http://xmlns.com/foaf/0.1/knows'}}},
		compact(Expanded, Context, Compacted),
		% Should compact to foaf:homepage using prefix (not matching knows term)
		assertion(ground(Compacted)).

	% Type coercion with @vocab in nested context
	test(json_ld_type_coercion_vocab_nested, deterministic) :-
		parse(atom('{"@context":[{"@vocab":"http://schema.org/"},{"status":{"@type":"@vocab"}}],"status":"Active"}'), Doc),
		expand(Doc, [Node]),
		assertion(Node = {'http://schema.org/status'-[{'@id'-'http://schema.org/Active'}]}).

	% =============== Flatten Tests ===============

	% Error handling test for flatten
	test(json_ld_flatten_error_var_document, error(instantiation_error)) :-
		flatten(_, _).

	% Flatten a simple expanded node
	test(json_ld_flatten_simple_node, deterministic(Flattened == [{'@id'-'http://example.org/john', 'http://schema.org/name'-[{'@value'-'John'}]}])) :-
		Expanded = [{'@id'-'http://example.org/john', 'http://schema.org/name'-[{'@value'-'John'}]}],
		flatten(Expanded, Flattened).

	% Flatten nested nodes - nested node should be extracted
	test(json_ld_flatten_nested_nodes, deterministic(Flattened == [
			{'@id'-'http://example.org/jane', 'http://schema.org/name'-[{'@value'-'Jane'}]},
			{'@id'-'http://example.org/john', 'http://schema.org/knows'-[{'@id'-'http://example.org/jane'}]}
		])) :-
		Expanded = [{'@id'-'http://example.org/john',
			'http://schema.org/knows'-[{'@id'-'http://example.org/jane', 'http://schema.org/name'-[{'@value'-'Jane'}]}]}],
		flatten(Expanded, Flattened).

	% Flatten generates blank node IDs for nodes without @id
	test(json_ld_flatten_blank_node_generation, deterministic(Flattened == [{'@id'-'_:b0', 'http://schema.org/name'-[{'@value'-'Anonymous'}]}])) :-
		Expanded = [{'http://schema.org/name'-[{'@value'-'Anonymous'}]}],
		flatten(Expanded, Flattened).

	% Flatten an empty expanded document
	test(json_ld_flatten_empty, deterministic(Flattened == [])) :-
		flatten([], Flattened),
		true.

	% Flatten multiple top-level nodes
	% nodes are sorted by identifier and nodes with no properties are dropped
	test(json_ld_flatten_multiple_nodes, deterministic(Flattened == [{'@id'-'http://example.org/a', '@type'-['http://example.org/T']}, {'@id'-'http://example.org/b', '@type'-['http://example.org/T']}])) :-
		Expanded = [{'@id'-'http://example.org/b', '@type'-['http://example.org/T']}, {'@id'-'http://example.org/a', '@type'-['http://example.org/T']}, {'@id'-'http://example.org/c'}],
		flatten(Expanded, Flattened).

	% Flatten merges nodes with same @id
	test(json_ld_flatten_merge_same_id, deterministic(Flattened == [{'@id'-'http://example.org/a', 'http://schema.org/name'-[{'@value'-'Name'}], 'http://schema.org/age'-[{'@value'-30}]}])) :-
		% Two nodes with same @id but different properties
		Expanded = [{'@id'-'http://example.org/a', 'http://schema.org/name'-[{'@value'-'Name'}]},
			{'@id'-'http://example.org/a', 'http://schema.org/age'-[{'@value'-30}]}],
		flatten(Expanded, Flattened).

	% Flatten preserves @type
	test(json_ld_flatten_preserves_type, deterministic(Flattened == [{'@id'-'http://example.org/john', '@type'-['http://schema.org/Person']}])) :-
		Expanded = [{'@id'-'http://example.org/john', '@type'-['http://schema.org/Person']}],
		flatten(Expanded, Flattened).

	% Test flattening through parse and expand workflow
	test(json_ld_flatten_workflow, deterministic(Flattened == [{'@id'-'http://example.org/test', 'http://schema.org/name'-[{'@value'-'Test'}]}])) :-
		parse(atom('{"@context":{"name":"http://schema.org/name"},"@id":"http://example.org/test","name":"Test"}'), Doc),
		expand(Doc, Expanded),
		flatten(Expanded, Flattened),
		true.

	% Flatten named graphs into graph nodes
	test(json_ld_flatten_named_graph, deterministic(Flattened == [{'@id'-'http://example.org/graph', '@graph'-[{'@id'-'http://example.org/a', 'http://schema.org/name'-[{'@value'-'A'}]}]}])) :-
		Expanded = [{'@id'-'http://example.org/graph', '@graph'-[{'@id'-'http://example.org/a', 'http://schema.org/name'-[{'@value'-'A'}]}]}],
		flatten(Expanded, Flattened).

	test(json_ld_flatten_named_graph_order_and_membership, deterministic(Flattened == [
			{'@id'-'http://ex/a', 'http://ex/p'-[{'@value'-outside}]},
			{'@id'-'http://ex/b', '@graph'-[]},
			{'@id'-'http://ex/z', 'http://ex/label'-[{'@value'-name}], '@graph'-[
				{'@id'-'http://ex/a', 'http://ex/p'-[{'@value'-inside}]},
				{'@id'-'http://ex/y', 'http://ex/p'-[{'@value'-other}]}
			]}
		])) :-
		Document = [
			{'@id'-'http://ex/z', '@graph'-[
				{'@id'-'http://ex/y', 'http://ex/p'-other},
				{'@id'-'http://ex/a', 'http://ex/p'-inside},
				{'@id'-'http://ex/inside-reference'}
			]},
			{'@id'-'http://ex/z', 'http://ex/label'-name},
			{'@id'-'http://ex/b', '@graph'-[]},
			{'@id'-'http://ex/a', 'http://ex/p'-outside},
			{'@id'-'http://ex/default-reference'}
		],
		flatten(Document, Flattened).

	% Flatten preserves lists while extracting node objects inside them
	test(json_ld_flatten_list, deterministic(Flattened == [
			{'@id'-'http://example.org/collection', 'http://schema.org/items'-[{'@list'-[{'@id'-'http://example.org/item'}, {'@value'-1}]}]},
			{'@id'-'http://example.org/item', 'http://schema.org/name'-[{'@value'-'Item'}]}
		])) :-
		Expanded = [{'@id'-'http://example.org/collection', 'http://schema.org/items'-[{'@list'-[{'@id'-'http://example.org/item', 'http://schema.org/name'-[{'@value'-'Item'}]}, {'@value'-1}]}]}],
		flatten(Expanded, Flattened).

	% Flatten reverse properties onto the referenced nodes
	test(json_ld_flatten_reverse_properties, deterministic(Flattened == [
			{'@id'-'http://example.org/bob', 'http://schema.org/name'-[{'@value'-'Bob'}], 'http://schema.org/knows'-[{'@id'-'http://example.org/alice'}]}
		])) :-
		Expanded = [{'@id'-'http://example.org/alice', '@reverse'-{'http://schema.org/knows'-[{'@id'-'http://example.org/bob', 'http://schema.org/name'-[{'@value'-'Bob'}]}]}}],
		flatten(Expanded, Flattened).

	% Flatten included blocks into the active graph
	test(json_ld_flatten_included, deterministic(Flattened == [
			{'@id'-'http://example.org/item', 'http://schema.org/name'-[{'@value'-'Item'}]}
		])) :-
		Expanded = [{'@id'-'http://example.org/collection', '@included'-[{'@id'-'http://example.org/item', 'http://schema.org/name'-[{'@value'-'Item'}]}]}],
		flatten(Expanded, Flattened).

	% Flatten suppresses duplicate values
	test(json_ld_flatten_duplicate_suppression, deterministic(Flattened == [
			{'@id'-'http://example.org/a', 'http://schema.org/knows'-[{'@id'-'http://example.org/b'}]}
		])) :-
		Expanded = [{'@id'-'http://example.org/a', 'http://schema.org/knows'-[{'@id'-'http://example.org/b'}, {'@id'-'http://example.org/b'}]}],
		flatten(Expanded, Flattened).

	test(json_ld_flatten_values_preserve_order_and_list_duplicates, deterministic(Flattened == [
			{'@id'-'http://ex/a', 'http://ex/p'-[JSON, List, {'@value'-2}, List, {'@value'-1}, {'@value'-1.0}]}
		])) :-
		JSON = {'@value'-{a-1, b-2}, '@type'-'@json'},
		Equivalent = {'@value'-{b-2, a-1}, '@type'-'@json'},
		List = {'@list'-[{'@value'-3}, {'@value'-3}]},
		flatten([
			{'@id'-'http://ex/a', 'http://ex/p'-[JSON, List, 2]},
			{'@id'-'http://ex/a', 'http://ex/p'-[Equivalent, 2, List, 1, 1.0, 1]}
		], Flattened).

	% Flatten merges type arrays while preserving first-seen order
	test(json_ld_flatten_type_merging, deterministic(Flattened == [{'@id'-'http://example.org/a', '@type'-['http://schema.org/A', 'http://schema.org/B']}])) :-
		Expanded = [{'@id'-'http://example.org/a', '@type'-['http://schema.org/A']}, {'@id'-'http://example.org/a', '@type'-['http://schema.org/B', 'http://schema.org/A']}],
		flatten(Expanded, Flattened).

	% Flatten consistently relabels referenced blank node identifiers
	test(json_ld_flatten_blank_node_relabeling, deterministic(Flattened == [
			{'@id'-'_:b0', 'http://schema.org/name'-[{'@value'-'Blank'}]},
			{'@id'-'http://example.org/a', 'http://schema.org/knows'-[{'@id'-'_:b0'}]}
		])) :-
		Expanded = [{'@id'-'http://example.org/a', 'http://schema.org/knows'-[{'@id'-'_:x'}, {'@id'-'_:x'}]}, {'@id'-'_:x', 'http://schema.org/name'-[{'@value'-'Blank'}]}],
		flatten(Expanded, Flattened).

	% Flatten rejects conflicting @index values for the same node
	test(json_ld_flatten_conflicting_indexes, error(domain_error(json_ld_conflicting_indexes, _))) :-
		Expanded = [{'@id'-'http://example.org/a', '@index'-'one'}, {'@id'-'http://example.org/a', '@index'-'two'}],
		flatten(Expanded, _).

	% =============== Framing Tests ===============

	% Frame nodes by @type
	test(json_ld_frame_type, deterministic(Framed == {'@id'-'http://example.org/alice', '@type'-'http://schema.org/Person', 'http://schema.org/name'-'Alice'})) :-
		Document = [{'@id'-'http://example.org/alice', '@type'-['http://schema.org/Person'], 'http://schema.org/name'-[{'@value'-'Alice'}]}, {'@id'-'http://example.org/acme', '@type'-['http://schema.org/Organization']}],
		Frame = {'@type'-'http://schema.org/Person'},
		frame(Document, Frame, Framed).

	% Frame nodes by @id
	test(json_ld_frame_id, deterministic(Framed == {'@id'-'http://example.org/alice', 'http://schema.org/name'-'Alice'})) :-
		Document = [{'@id'-'http://example.org/alice', 'http://schema.org/name'-[{'@value'-'Alice'}]}, {'@id'-'http://example.org/bob', 'http://schema.org/name'-[{'@value'-'Bob'}]}],
		Frame = {'@id'-'http://example.org/alice'},
		frame(Document, Frame, Framed).

	% Frame and compact when the frame carries a context
	test(json_ld_frame_compacted_context, deterministic(Framed == {'@context'-{name-'http://schema.org/name'}, '@id'-'http://example.org/alice', name-'Alice'})) :-
		Document = [{'@id'-'http://example.org/alice', 'http://schema.org/name'-[{'@value'-'Alice'}]}],
		Frame = {'@context'-{name-'http://schema.org/name'}, '@id'-'http://example.org/alice'},
		frame(Document, Frame, Framed).

	% Nested frames embed referenced nodes by default
	test(json_ld_frame_nested_embed, deterministic(Framed == {'@id'-'http://example.org/alice', 'http://schema.org/knows'-{'@id'-'http://example.org/bob', 'http://schema.org/name'-'Bob'}})) :-
		Document = [{'@id'-'http://example.org/alice', 'http://schema.org/knows'-[{'@id'-'http://example.org/bob'}]}, {'@id'-'http://example.org/bob', 'http://schema.org/name'-[{'@value'-'Bob'}]}],
		Frame = {'@id'-'http://example.org/alice', 'http://schema.org/knows'-[{}]},
		frame(Document, Frame, Framed).

	% @embed false keeps references instead of embedding node objects
	test(json_ld_frame_embed_false, deterministic(Framed == {'@id'-'http://example.org/alice', 'http://schema.org/knows'-{'@id'-'http://example.org/bob'}})) :-
		Document = [{'@id'-'http://example.org/alice', 'http://schema.org/knows'-[{'@id'-'http://example.org/bob'}]}, {'@id'-'http://example.org/bob', 'http://schema.org/name'-[{'@value'-'Bob'}]}],
		Frame = {'@id'-'http://example.org/alice', 'http://schema.org/knows'-[{'@embed'- @false}]},
		frame(Document, Frame, Framed).

	test(json_ld_frame_invalid_embed_value, error(domain_error(json_ld_invalid_embed_value, _))) :-
		Document = [{'@id'-'http://example.org/alice', '@type'-['http://example.org/T']}],
		Frame = {'@id'-'http://example.org/alice', '@embed'-maybe},
		frame(Document, Frame, _).

	% @explicit true only includes properties present in the frame
	test(json_ld_frame_explicit, deterministic(Framed == {'@id'-'http://example.org/alice', 'http://schema.org/name'-'Alice'})) :-
		Document = [{'@id'-'http://example.org/alice', 'http://schema.org/name'-[{'@value'-'Alice'}], 'http://schema.org/age'-[{'@value'-30}]}],
		Frame = {'@id'-'http://example.org/alice', '@explicit'- @true, 'http://schema.org/name'-[{}]},
		frame(Document, Frame, Framed).

	test(json_ld_frame_invalid_explicit_value, error(domain_error(json_ld_framing_boolean, _))) :-
		Document = [{'@id'-'http://example.org/alice', '@type'-['http://example.org/T']}],
		Frame = {'@id'-'http://example.org/alice', '@explicit'-maybe},
		frame(Document, Frame, _).

	% @requireAll true requires all framed properties to be present
	test(json_ld_frame_require_all, deterministic(Framed == {'@id'-'http://example.org/alice', 'http://schema.org/age'-30, 'http://schema.org/name'-'Alice'})) :-
		Document = [{'@id'-'http://example.org/alice', 'http://schema.org/name'-[{'@value'-'Alice'}], 'http://schema.org/age'-[{'@value'-30}]}, {'@id'-'http://example.org/bob', 'http://schema.org/name'-[{'@value'-'Bob'}]}],
		Frame = {'@requireAll'- @true, 'http://schema.org/name'-[{}], 'http://schema.org/age'-[{}]},
		frame(Document, Frame, Framed).

	% @default supplies missing framed properties unless omitted
	test(json_ld_frame_default, deterministic(Framed == {'@id'-'http://example.org/alice', 'http://schema.org/nick'-unknown})) :-
		Document = [{'@id'-'http://example.org/alice', 'http://schema.org/name'-[{'@value'-'Alice'}]}],
		Frame = {'@id'-'http://example.org/alice', '@explicit'- @true, 'http://schema.org/nick'-[{'@default'-'unknown'}]},
		frame(Document, Frame, Framed).

	% @omitDefault true suppresses missing default values
	test(json_ld_frame_omit_default, deterministic(Framed == {'@id'-'http://example.org/alice'})) :-
		Document = [{'@id'-'http://example.org/alice', 'http://schema.org/name'-[{'@value'-'Alice'}]}],
		Frame = {'@id'-'http://example.org/alice', '@explicit'- @true, '@omitDefault'- @true, 'http://schema.org/nick'-[{'@default'-'unknown'}]},
		frame(Document, Frame, Framed).

	% @reverse frames nodes that reference the matched node
	test(json_ld_frame_reverse, deterministic(Framed == {'@id'-'http://example.org/alice', '@reverse'-{'http://schema.org/knows'-{'@id'-'http://example.org/bob', 'http://schema.org/knows'-{'@id'-'http://example.org/alice'}}}})) :-
		Document = [{'@id'-'http://example.org/alice'}, {'@id'-'http://example.org/bob', 'http://schema.org/knows'-[{'@id'-'http://example.org/alice'}]}],
		Frame = {'@id'-'http://example.org/alice', '@reverse'-{'http://schema.org/knows'-[{}]}},
		frame(Document, Frame, Framed).

	% @list frames node references inside list objects
	test(json_ld_frame_list, deterministic(Framed == {'@id'-'http://example.org/list', 'http://schema.org/items'-{'@list'-[{'@id'-'http://example.org/item', 'http://schema.org/name'-'Item'}]}})) :-
		Document = [{'@id'-'http://example.org/list', 'http://schema.org/items'-[{'@list'-[{'@id'-'http://example.org/item'}]}]}, {'@id'-'http://example.org/item', 'http://schema.org/name'-[{'@value'-'Item'}]}],
		Frame = {'@id'-'http://example.org/list', 'http://schema.org/items'-[{'@list'-[{}]}]},
		frame(Document, Frame, Framed).

	% Recursive embedding stops at cycles and keeps the repeated node as a reference
	test(json_ld_frame_cycle_prevention, deterministic(Framed == {'@id'-'http://example.org/a', 'http://schema.org/knows'-{'@id'-'http://example.org/b', 'http://schema.org/knows'-{'@id'-'http://example.org/a'}}})) :-
		Document = [{'@id'-'http://example.org/a', 'http://schema.org/knows'-[{'@id'-'http://example.org/b'}]}, {'@id'-'http://example.org/b', 'http://schema.org/knows'-[{'@id'-'http://example.org/a'}]}],
		Frame = {'@id'-'http://example.org/a', 'http://schema.org/knows'-[{'http://schema.org/knows'-[{}]}]},
		frame(Document, Frame, Framed).

	% =============== Context Processing and Expansion Tests (JSON-LD 1.1) ===============

	test(json_ld_expand_language_map, deterministic(Expanded == [{'http://ex/label'-[{'@value'-'Hello', '@language'-en}, {'@value'-a, '@language'-de}, {'@value'-b, '@language'-de}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', label-{'@container'-'@language'}}, label-{en-'Hello', de-[a, b]}}, Expanded).

	test(json_ld_expand_index_map, deterministic(Expanded == [{'http://ex/author'-[{'@index'-x, 'http://ex/name'-[{'@value'-'A'}]}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', author-{'@container'-'@index'}}, author-{x-{name-'A'}}}, Expanded).

	test(json_ld_expand_id_map, deterministic(Expanded == [{'http://ex/author'-[{'@id'-'http://ex/a', 'http://ex/name'-[{'@value'-'A'}]}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', author-{'@container'-'@id'}}, author-{'http://ex/a'-{name-'A'}}}, Expanded).

	test(json_ld_expand_type_map, deterministic(Expanded == [{'http://ex/typed'-[{'http://ex/name'-[{'@value'-'A'}], '@type'-['http://ex/T']}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', typed-{'@container'-'@type'}}, typed-{'T'-{name-'A'}}}, Expanded).

	test(json_ld_expand_graph_container, deterministic(Expanded == [{'http://ex/g'-[{'@graph'-[{'http://ex/name'-[{'@value'-'A'}]}]}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', g-{'@container'-'@graph'}}, g-{name-'A'}}, Expanded).

	test(json_ld_expand_list_container, deterministic(Expanded == [{'http://ex/l'-[{'@list'-[{'@value'-1}, {'@value'-2}]}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', l-{'@container'-'@list'}}, l-[1, 2]}, Expanded).

	test(json_ld_expand_reverse_term, deterministic(Expanded == [{'@id'-'http://ex/a', '@reverse'-{'http://ex/knows'-[{'@id'-'http://ex/b'}]}}])) :-
		expand({'@context'-{knows-{'@reverse'-'http://ex/knows'}}, '@id'-'http://ex/a', knows-{'@id'-'http://ex/b'}}, Expanded).

	test(json_ld_expand_prefix_flag, deterministic(Expanded == [{'http://ex/p'-[{'@value'-v}]}])) :-
		expand({'@context'-{ex-{'@id'-'http://ex/', '@prefix'- @true}}, 'ex:p'-v}, Expanded).

	test(json_ld_expand_compact_iri_vocab, deterministic(Expanded == [{'http://ex/ns/p'-[{'@value'-v}]}])) :-
		expand({'@context'-[{ex-'http://ex/'}, {'@vocab'-'ex:ns/'}], p-v}, Expanded).

	test(json_ld_expand_property_scoped_context, deterministic(Expanded == [{'http://ex/a'-[{'http://other/b'-[{'@value'-1}]}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', a-{'@context'-{'@vocab'-'http://other/'}}}, a-{b-1}}, Expanded).

	test(json_ld_expand_type_scoped_context, deterministic(Expanded == [{'@type'-['http://ex/T'], 'http://other/name'-[{'@value'-n}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', 'T'-{'@context'-{name-'http://other/name'}}}, '@type'-'T', name-n}, Expanded).

	test(json_ld_expand_protected_term_redefinition, error(domain_error(json_ld_protected_term_redefinition, name))) :-
		expand({'@context'-[{'@protected'- @true, name-'http://a/name'}, {name-'http://b/name'}], name-n}, _).

	test(json_ld_expand_json_literal, deterministic(Expanded == [{'http://ex/data'-[{'@value'-{a-[1, 2]}, '@type'-'@json'}]}])) :-
		expand({'@context'-{data-{'@id'-'http://ex/data', '@type'-'@json'}}, data-{a-[1, 2]}}, Expanded).

	test(json_ld_expand_type_none, deterministic(Expanded == [{'http://ex/v'-[{'@value'-text, '@language'-en}]}])) :-
		expand({'@context'-{'@language'-en, v-{'@id'-'http://ex/v', '@type'-'@none'}}, v-text}, Expanded).

	test(json_ld_expand_default_direction, deterministic(Expanded == [{'http://ex/v'-[{'@value'-text, '@language'-ar, '@direction'-rtl}]}])) :-
		expand({'@context'-{'@vocab'-'http://ex/', '@direction'-rtl, '@language'-ar}, v-text}, Expanded).

	test(json_ld_expand_cyclic_iri_mapping, error(domain_error(json_ld_cyclic_iri_mapping, a))) :-
		expand({'@context'-{a-'b:x', b-'a:y'}, a-1}, _).

	test(json_ld_expand_keyword_redefinition, error(domain_error(json_ld_keyword_redefinition, '@id'))) :-
		expand({'@context'-{'@id'-'http://ex/x'}, a-1}, _).

	test(json_ld_expand_processing_mode_1_0, error(domain_error(json_ld_processing_mode_conflict, _))) :-
		expand({'@context'-{'@version'-1.1}, '@id'-'http://x', a-1}, _, [processing_mode('1.0')]).

	test(json_ld_expand_invalid_container, error(domain_error(json_ld_invalid_container_mapping, _))) :-
		expand({'@context'-{a-{'@id'-'http://ex/a', '@container'-'@foo'}}, a-1}, _).

	test(json_ld_expand_option_expand_context, deterministic(Expanded == [{'http://ex/name'-[{'@value'-n}]}])) :-
		expand({name-n}, Expanded, [expand_context({'@vocab'-'http://ex/'})]).

	test(json_ld_expand_option_ordered, deterministic(Expanded == [{'http://ex/a'-[{'@value'-2}], 'http://ex/b'-[{'@value'-1}]}])) :-
		expand({b-1, a-2}, Expanded, [expand_context({'@vocab'-'http://ex/'}), ordered(true)]).

	test(json_ld_expand_option_base, deterministic(Expanded == [{'@id'-'http://ex/d/x', '@type'-['http://ex/T']}])) :-
		expand({'@id'-x, '@type'-'http://ex/T'}, Expanded, [base('http://ex/d/')]).

	% =============== Compaction Tests (JSON-LD 1.1) ===============

	test(json_ld_compact_language_map, deterministic(Compacted == {'@context'-{label-{'@id'-'http://ex/label', '@container'-'@language'}}, '@id'-'http://ex/a', label-{en-'Hello', de-'Hallo'}})) :-
		compact({'@id'-'http://ex/a', 'http://ex/label'-[{'@value'-'Hello', '@language'-en}, {'@value'-'Hallo', '@language'-de}]}, {'@context'-{label-{'@id'-'http://ex/label', '@container'-'@language'}}}, Compacted).

	test(json_ld_compact_empty_json_array, deterministic(Compacted == {'@context'-Context, data-[]})) :-
		Context = {data-{'@id'-'http://ex/data', '@type'-'@json'}},
		compact({'@context'-Context, data-[]}, Context, Compacted).

	test(json_ld_compact_json_array_in_set_container, deterministic(Compacted == {'@context'-Context, e-[{foo-bar}]})) :-
		% W3C compaction test tjs07
		Context = {'@version'-1.1, e-{'@id'-'http://example.org/vocab#array', '@type'-'@json', '@container'-'@set'}},
		Expanded = [{'http://example.org/vocab#array'-[{'@value'-[{foo-bar}], '@type'-'@json'}]}],
		compact(Expanded, Context, Compacted),
		expand(Compacted, RoundTripped),
		assertion(RoundTripped == Expanded).

	test(json_ld_compact_empty_json_array_in_set_container, deterministic(Compacted == {'@context'-Context, data-[]})) :-
		Context = {data-{'@id'-'http://ex/data', '@type'-'@json', '@container'-'@set'}},
		compact({'@context'-Context, data-[]}, Context, Compacted).

	test(json_ld_compact_json_array_in_index_map, deterministic(Compacted == {'@context'-Context, data-{k-[]}})) :-
		Context = {data-{'@id'-'http://ex/data', '@type'-'@json', '@container'-'@index'}},
		compact({'http://ex/data'-{'@value'-[], '@type'-'@json', '@index'-k}}, Context, Compacted).

	test(json_ld_compact_json_array_kept_as_one_value, deterministic(Compacted == {
			'@context'-Context, '@graph'-[{data-[[1, 2]]}]
		})) :-
		Context = {data-{'@id'-'http://ex/data', '@type'-'@json'}},
		compact({'@context'-Context, data-[1, 2]}, Context, Compacted, [compact_arrays(false)]).

	test(json_ld_compact_values_preserve_order_in_nest_and_map, deterministic(Compacted == {
			'@context'-Context, '@nest'-{label-{en-[a,c,a], de-[b,d]}}
		})) :-
		Context = {label-{'@id'-'http://ex/label', '@container'-'@language', '@nest'-'@nest'}},
		compact({'http://ex/label'-[
			{'@value'-a, '@language'-en}, {'@value'-b, '@language'-de},
			{'@value'-c, '@language'-en}, {'@value'-d, '@language'-de}, {'@value'-a, '@language'-en}
		]}, Context, Compacted).

	test(json_ld_compact_typed_term, deterministic(Compacted == {'@context'-{d-{'@id'-'http://ex/d', '@type'-'http://ex/date'}, d2-'http://ex/d'}, '@id'-'http://ex/a', d-'2020'})) :-
		compact({'@id'-'http://ex/a', 'http://ex/d'-[{'@value'-'2020', '@type'-'http://ex/date'}]}, {'@context'-{d-{'@id'-'http://ex/d', '@type'-'http://ex/date'}, d2-'http://ex/d'}}, Compacted).

	test(json_ld_compact_set_container, deterministic(Compacted == {'@context'-{s-{'@id'-'http://ex/s', '@container'-'@set'}}, '@id'-'http://ex/a', s-[1]})) :-
		compact({'@id'-'http://ex/a', 'http://ex/s'-[{'@value'-1}]}, {'@context'-{s-{'@id'-'http://ex/s', '@container'-'@set'}}}, Compacted).

	test(json_ld_compact_list_container, deterministic(Compacted == {'@context'-{l-{'@id'-'http://ex/l', '@container'-'@list'}}, '@id'-'http://ex/a', l-[1, 2]})) :-
		compact({'@id'-'http://ex/a', 'http://ex/l'-[{'@list'-[{'@value'-1}, {'@value'-2}]}]}, {'@context'-{l-{'@id'-'http://ex/l', '@container'-'@list'}}}, Compacted).

	test(json_ld_compact_index_map, deterministic(Compacted == {'@context'-{i-{'@id'-'http://ex/i', '@container'-'@index'}}, '@id'-'http://ex/a', i-{k-{'@id'-'http://ex/b'}}})) :-
		compact({'@id'-'http://ex/a', 'http://ex/i'-[{'@id'-'http://ex/b', '@index'-k}]}, {'@context'-{i-{'@id'-'http://ex/i', '@container'-'@index'}}}, Compacted).

	test(json_ld_compact_property_valued_index_map, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/', i-{'@container'-'@index', '@index'-k}}, '@id'-'http://ex/a', i-{kk-{'@id'-'http://ex/b'}}})) :-
		compact([{'@id'-'http://ex/a', 'http://ex/i'-[{'@id'-'http://ex/b', 'http://ex/k'-[{'@value'-kk}]}]}], {'@context'-{'@vocab'-'http://ex/', i-{'@container'-'@index', '@index'-k}}}, Compacted).

	test(json_ld_compact_id_map, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/', m-{'@container'-'@id'}}, '@id'-'http://ex/a', m-{'http://ex/b'-{n-1}}})) :-
		compact({'@id'-'http://ex/a', 'http://ex/m'-[{'@id'-'http://ex/b', 'http://ex/n'-[{'@value'-1}]}]}, {'@context'-{'@vocab'-'http://ex/', m-{'@container'-'@id'}}}, Compacted).

	test(json_ld_compact_type_map, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/', m-{'@container'-'@type'}}, '@id'-'http://ex/a', m-{'T'-{n-1}}})) :-
		compact({'@id'-'http://ex/a', 'http://ex/m'-[{'@type'-['http://ex/T'], 'http://ex/n'-[{'@value'-1}]}]}, {'@context'-{'@vocab'-'http://ex/', m-{'@container'-'@type'}}}, Compacted).

	test(json_ld_compact_vocab_and_prefix, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/', o-'http://other/'}, '@id'-'http://ex/a', '@type'-'T', 'o:p'-1})) :-
		compact({'@id'-'http://ex/a', '@type'-['http://ex/T'], 'http://other/p'-[{'@value'-1}]}, {'@context'-{'@vocab'-'http://ex/', o-'http://other/'}}, Compacted).

	test(json_ld_compact_prefix_shortest_then_lexicographic, deterministic(Compacted == {'@context'-Context, 'deep:t'-1})) :-
		Context = {last-'http://ex/section/', a-'http://ex/', deep-'http://ex/section/'},
		compact({'http://ex/section/t'-1}, Context, Compacted).

	test(json_ld_compact_prefix_requires_flag_and_suffix, deterministic(Compacted == {
			'@context'-Context, '@id'-'http://ex/z/', 'http://ex/p'-1
		})) :-
		Context = {a-{'@id'-'http://ex/', '@prefix'- @false}, z-'http://ex/z/'},
		compact({'@id'-'http://ex/z/', 'http://ex/p'-1}, Context, Compacted).

	test(json_ld_compact_prefix_collision_null_mapping, deterministic(Compacted == {'@context'-Context, 'long:x'-1})) :-
		Context = {a-'http://ex/', long-'http://ex/', 'a:x'- @null},
		compact({'http://ex/x'-1}, Context, Compacted).

	test(json_ld_compact_prefix_collision_changed_mapping, deterministic(Compacted == {'@context'-Context, 'long:x'-1})) :-
		Context = [{a-'http://old/', 'a:x'-'http://old/x'}, {a-'http://ex/', long-'http://ex/'}],
		compact({'http://ex/x'-1}, Context, Compacted).

	test(json_ld_compact_prefix_collision_same_mapping_without_value, deterministic(Compacted == {
			'@context'-Context, '@id'-'a:x', 'long:x'-literal
		})) :-
		Context = {a-'http://ex/', long-'http://ex/', 'a:x'-{'@id'-'http://ex/x', '@type'-'@id'}},
		compact({'@id'-'http://ex/x', 'http://ex/x'-literal}, Context, Compacted).

	test(json_ld_compact_prefix_property_scoped_context, deterministic(Compacted == {
			'@context'-Context, 'a:p'-1, child-{'@id'-'b:x', 'b:p'-2, 'http://ex/root/inside'-3}
		})) :-
		Context = {a-'http://ex/root/', child-{'@id'-'http://ex/child', '@context'-{b-'http://ex/nested/', a- @null}}},
		compact({
			'http://ex/root/p'-1,
			'http://ex/child'-{'@id'-'http://ex/nested/x', 'http://ex/nested/p'-2, 'http://ex/root/inside'-3}
		}, Context, Compacted).

	test(json_ld_compact_named_graph, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/'}, '@id'-'http://ex/g', '@graph'-[{'@id'-'http://ex/a', p-1}]})) :-
		compact({'@id'-'http://ex/g', '@graph'-[{'@id'-'http://ex/a', 'http://ex/p'-[{'@value'-1}]}]}, {'@context'-{'@vocab'-'http://ex/'}}, Compacted).

	test(json_ld_compact_multiple_nodes, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/'}, '@graph'-[{'@id'-'http://ex/a', p-1}, {'@id'-'http://ex/b', p-2}]})) :-
		compact([{'@id'-'http://ex/a', 'http://ex/p'-[{'@value'-1}]}, {'@id'-'http://ex/b', 'http://ex/p'-[{'@value'-2}]}], {'@context'-{'@vocab'-'http://ex/'}}, Compacted).

	test(json_ld_compact_option_compact_arrays_false, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/'}, '@graph'-[{'@id'-'http://ex/a', p-[1]}]})) :-
		compact({'@id'-'http://ex/a', 'http://ex/p'-[{'@value'-1}]}, {'@context'-{'@vocab'-'http://ex/'}}, Compacted, [compact_arrays(false)]).

	test(json_ld_compact_nest, deterministic(Compacted == {'@context'-{p-{'@id'-'http://ex/p', '@nest'-'@nest'}}, '@id'-'http://ex/a', '@nest'-{p-1}})) :-
		compact({'@id'-'http://ex/a', 'http://ex/p'-[{'@value'-1}]}, {'@context'-{p-{'@id'-'http://ex/p', '@nest'-'@nest'}}}, Compacted).

	test(json_ld_compact_reverse_term, deterministic(Compacted == {'@context'-{knows-{'@reverse'-'http://ex/knows'}}, '@id'-'http://ex/a', knows-{'@id'-'http://ex/b'}})) :-
		compact({'@id'-'http://ex/a', '@reverse'-{'http://ex/knows'-[{'@id'-'http://ex/b'}]}}, {'@context'-{knows-{'@reverse'-'http://ex/knows'}}}, Compacted).

	test(json_ld_compact_keyword_aliases, deterministic(Compacted == {'@context'-{id-'@id', type-'@type'}, id-'http://ex/a', type-'http://ex/T'})) :-
		compact({'@id'-'http://ex/a', '@type'-['http://ex/T']}, {'@context'-{id-'@id', type-'@type'}}, Compacted).

	test(json_ld_compact_relative_iris, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/'}, '@id'-b, p-{'@id'-c}})) :-
		compact({'@id'-'http://ex/a/b', 'http://ex/p'-[{'@id'-'http://ex/a/c'}]}, {'@context'-{'@vocab'-'http://ex/'}}, Compacted, [base('http://ex/a/x')]).

	test(json_ld_compact_type_scoped_context, deterministic(Compacted == {'@context'-{'@vocab'-'http://ex/', 'T'-{'@context'-{nn-'http://ex/n'}}}, '@type'-'T', nn-1})) :-
		compact({'@type'-['http://ex/T'], 'http://ex/n'-[{'@value'-1}]}, {'@context'-{'@vocab'-'http://ex/', 'T'-{'@context'-{nn-'http://ex/n'}}}}, Compacted).

	test(json_ld_compact_direction, deterministic(Compacted == {'@context'-{p-{'@id'-'http://ex/p', '@language'-ar, '@direction'-rtl}}, p-t})) :-
		compact({'http://ex/p'-[{'@value'-t, '@language'-ar, '@direction'-rtl}]}, {'@context'-{p-{'@id'-'http://ex/p', '@language'-ar, '@direction'-rtl}}}, Compacted).

	test(json_ld_compact_without_context_entry, deterministic(Compacted == {'@id'-'http://ex/a', 'http://ex/p'-1})) :-
		compact({'@id'-'http://ex/a', 'http://ex/p'-[{'@value'-1}]}, {}, Compacted).

	test(json_ld_compact_iri_confused_with_prefix, error(domain_error(json_ld_iri_confused_with_prefix, _))) :-
		compact({'@id'-'http://ex/a', 'ex:p'-[{'@value'-1}]}, {'@context'-{ex-'http://ex/'}}, _).

	% =============== Flattening and Framing Tests (JSON-LD 1.1) ===============

	test(json_ld_flatten_compacted, deterministic(Flattened == {'@context'-{p-'http://ex/p'}, '@graph'-[{'@id'-'http://ex/a', p-{'@id'-'http://ex/b'}}, {'@id'-'http://ex/b', p-1}]})) :-
		flatten({'@context'-{p-'http://ex/p'}, '@id'-'http://ex/a', p-{'@id'-'http://ex/b', p-1}}, {'@context'-{p-'http://ex/p'}}, Flattened).

	test(json_ld_flatten_empty_compacted, deterministic(Flattened == {'@context'-{g-'@graph'}, g-[]})) :-
		flatten([], {g-'@graph'}, Flattened).

	test(json_ld_flatten_empty_compacted_without_context_entry, deterministic(Flattened == {'@graph'-[]})) :-
		flatten([], {}, Flattened).

	test(json_ld_flatten_blank_node_labels, deterministic(Flattened == [{'@id'-'_:b0', 'http://ex/p'-[{'@id'-'_:b1'}]}, {'@id'-'_:b1', 'http://ex/q'-[{'@value'-1}]}])) :-
		flatten({'http://ex/p'-{'http://ex/q'-1}}, Flattened).

	test(json_ld_frame_embed_never_option, deterministic(Framed == {'@id'-'http://ex/a', 'http://ex/k'-{'@id'-'http://ex/b'}})) :-
		Document = [{'@id'-'http://ex/a', 'http://ex/k'-[{'@id'-'http://ex/b'}]}, {'@id'-'http://ex/b', 'http://ex/n'-[{'@value'-'B'}]}],
		frame(Document, {'@id'-'http://ex/a', 'http://ex/k'-[{}]}, Framed, [embed('@never')]).

	test(json_ld_frame_omit_graph_false, deterministic(Framed == {'@graph'-[{'@id'-'http://ex/a', 'http://ex/n'-'A'}]})) :-
		frame([{'@id'-'http://ex/a', 'http://ex/n'-[{'@value'-'A'}]}], {'@id'-'http://ex/a'}, Framed, [omit_graph(false)]).

	test(json_ld_frame_multiple_matches, deterministic(Framed == {'@context'-{'@vocab'-'http://ex/'}, '@graph'-[{'@id'-'http://ex/a', k-{'@id'-'http://ex/b', n-'B'}}, {'@id'-'http://ex/b', n-'B'}]})) :-
		Document = [{'@id'-'http://ex/a', 'http://ex/k'-[{'@id'-'http://ex/b'}]}, {'@id'-'http://ex/b', 'http://ex/n'-[{'@value'-'B'}]}],
		frame(Document, {'@context'-{'@vocab'-'http://ex/'}, '@id'-['http://ex/a', 'http://ex/b']}, Framed).

	test(json_ld_frame_type_wildcard, deterministic(Framed == {'@id'-'http://ex/a', '@type'-'http://ex/T'})) :-
		Document = [{'@id'-'http://ex/a', '@type'-['http://ex/T']}, {'@id'-'http://ex/b', 'http://ex/n'-[{'@value'-1}]}],
		frame(Document, {'@type'-{}}, Framed).

	test(json_ld_frame_value_pattern, deterministic(Framed == {'@id'-'http://ex/a', 'http://ex/n'-{'@value'-x, '@language'-en}})) :-
		Document = [{'@id'-'http://ex/a', 'http://ex/n'-[{'@value'-x, '@language'-en}, {'@value'-y}]}],
		frame(Document, {'@id'-'http://ex/a', 'http://ex/n'-{'@value'-{}, '@language'-'EN'}}, Framed).

	test(json_ld_frame_invalid_blank_node_id, error(domain_error(json_ld_invalid_frame, _))) :-
		frame([{'@id'-'http://ex/a', '@type'-['http://ex/T']}], {'@id'-'_:b'}, _).

	test(json_ld_frame_list_items, deterministic(Framed == {'@id'-'http://ex/a', 'http://ex/l'-{'@list'-[{'@id'-'http://ex/x', 'http://ex/n'-1}, v]}})) :-
		Document = [{'@id'-'http://ex/a', 'http://ex/l'-[{'@list'-[{'@id'-'http://ex/x'}, {'@id'-'http://ex/y'}, {'@value'-v}]}]}, {'@id'-'http://ex/x', 'http://ex/n'-[{'@value'-1}]}, {'@id'-'http://ex/y', 'http://ex/n'-[{'@value'-2}]}],
		frame(Document, {'@id'-'http://ex/a', 'http://ex/l'-{'@list'-[{'@id'-'http://ex/x'}]}}, Framed).

	test(json_ld_frame_included, deterministic(Framed == {'@context'-{'@vocab'-'http://ex/'}, foo-bar, p-value, '@included'-{foo-bar, p-value2}})) :-
		Document = [{'http://ex/p'-[{'@value'-value}], 'http://ex/foo'-[{'@value'-bar}]}, {'http://ex/p'-[{'@value'-value2}], 'http://ex/foo'-[{'@value'-bar}]}],
		Frame = {'@context'-{'@vocab'-'http://ex/'}, '@requireAll'- @true, p-value, foo-bar, '@included'-[{'@requireAll'- @true, p-value2, foo-bar}]},
		frame(Document, Frame, Framed).

	% a top-level @graph in the frame selects the default graph
	test(json_ld_frame_default_graph, deterministic(Framed == {'@context'-{'@vocab'-'http://ex/'}, '@id'-'http://ex/c', proof-{'@graph'-{'@type'-'Proof', signer-{'@id'-'http://ex/s', n-signer}}}})) :-
		frame_graph_document(Document),
		frame(Document, {'@context'-{'@vocab'-'http://ex/'}, '@graph'-{proof-{}}}, Framed).

	% otherwise the graphs are merged
	test(json_ld_frame_merged_graph, deterministic(Framed == {'@context'-{'@vocab'-'http://ex/'}, '@id'-'http://ex/s', n-[subject, signer]})) :-
		frame_graph_document(Document),
		frame(Document, {'@context'-{'@vocab'-'http://ex/'}, '@id'-'http://ex/s'}, Framed).

	test(json_ld_frame_default_only_sorted_subjects, deterministic(Framed == {'@graph'-[
			{'@id'-'http://ex/a', 'http://ex/p'-1},
			{'@id'-'http://ex/z', 'http://ex/p'-2}
		]})) :-
		Document = [{'@id'-'http://ex/z', 'http://ex/p'-2}, {'@id'-'http://ex/a', 'http://ex/p'-1}],
		frame(Document, {}, Framed).

	test(json_ld_frame_named_graph_merge_order, deterministic(Framed == {
			'@id'-'http://ex/a', '@index'-late, '@type'-['http://ex/Early', 'http://ex/Middle', 'http://ex/Late'],
			'http://ex/p'-[early, common, middle, late]
		})) :-
		Document = [
			{'@id'-'http://ex/z', '@graph'-[
				{'@id'-'http://ex/a', '@type'-['http://ex/Late', 'http://ex/Early'], '@index'-late, 'http://ex/p'-[late, common]}
			]},
			{'@id'-'http://ex/a', '@type'-'http://ex/Middle', '@index'-middle, 'http://ex/p'-[middle, common]},
			{'@id'-'0', '@graph'-[
				{'@id'-'http://ex/a', '@type'-'http://ex/Early', '@index'-early, 'http://ex/p'-[early, common]}
			]}
		],
		frame(Document, {'@id'-'http://ex/a'}, Framed).

	test(json_ld_frame_nested_named_graph_preserves_membership, deterministic(Framed == {
			'@id'-'http://ex/root', 'http://ex/p'-{
				'@graph'-{'@id'-'http://ex/a', 'http://ex/n'-inside}, '@id'-'http://ex/g'
			}
		})) :-
		Document = [
			{'@id'-'http://ex/root', 'http://ex/p'-{'@id'-'http://ex/g'}},
			{'@id'-'http://ex/g', '@graph'-[{'@id'-'http://ex/a', 'http://ex/n'-inside}]},
			{'@id'-'http://ex/a', 'http://ex/n'-outside}
		],
		frame(Document, {'@id'-'http://ex/root', 'http://ex/p'-{'@graph'-{'@id'-'http://ex/a'}}}, Framed).

	test(json_ld_frame_merge_graph_indexes, deterministic(Framed == {
			'@id'-'http://ex/a', '@index'-second, 'http://ex/p'-1, 'http://ex/q'-2
		})) :-
		Document = [
			{'@id'-'http://ex/a', '@index'-first, 'http://ex/p'-1},
			{'@id'-'http://ex/g', '@graph'-[{'@id'-'http://ex/a', '@index'-second, 'http://ex/q'-2}]},
			{'@id'-'http://ex/h', '@graph'-[{'@id'-'http://ex/a', '@index'-second}]}
		],
		frame(Document, {'@id'-'http://ex/a'}, Framed).

	test(json_ld_frame_preserves_coerced_json_data, deterministic(Framed == {
			'@context'-Context, '@id'-'http://ex/a', data-Payload
		})) :-
		Context = {data-{'@id'-'http://ex/data', '@type'-'@json'}},
		Payload = {'@id'-'_:inside', nulls-[@null], object-{'@preserve'-text}},
		frame({'@context'-Context, '@id'-'http://ex/a', data-Payload}, {'@context'-Context}, Framed).

	test(json_ld_frame_preserves_explicit_json_data, deterministic(Framed == {
			'@id'-'http://ex/a', 'http://ex/data'-{'@value'-Payload, '@type'-'@json'}
		})) :-
		Payload = {'@id'-'_:inside', nulls-[@null], object-{'@preserve'-text}},
		frame({'@id'-'http://ex/a', 'http://ex/data'-{'@value'-Payload, '@type'-'@json'}}, {}, Framed).

	test(json_ld_frame_preserves_json_array_in_set_container, deterministic(Framed == {
			'@context'-Context, '@id'-'http://ex/a', data-Payload
		})) :-
		Context = {data-{'@id'-'http://ex/data', '@type'-'@json', '@container'-'@set'}},
		Payload = [{'@preserve'-text}, [@null]],
		frame({'@context'-Context, '@id'-'http://ex/a', data-Payload}, {'@context'-Context}, Framed).

	test(json_ld_frame_preserves_json_null_in_array, deterministic(Framed == {
			'@context'-Context, '@graph'-[{'@id'-'http://ex/a', data-[@null]}]
		})) :-
		Context = {data-{'@id'-'http://ex/data', '@type'-'@json'}},
		frame({'@context'-Context, '@id'-'http://ex/a', data- @null}, {'@context'-Context}, Framed, [compact_arrays(false)]).

	test(json_ld_frame_prune_blank_nodes_in_types, deterministic(Framed == {'@context'-{'@vocab'-'http://ex/'}, '@graph'-[{'@type'-'_:b1', p-1}, {'@id'-'_:b1', n-t}]})) :-
		Document = [{'@id'-'_:a', '@type'-['_:t'], 'http://ex/p'-[{'@value'-1}]}, {'@id'-'_:t', 'http://ex/n'-[{'@value'-t}]}],
		frame(Document, {'@context'-{'@vocab'-'http://ex/'}}, Framed).

	% =============== Remote Documents ===============

	test(json_ld_expand_remote_document_file_url, deterministic) :-
		^^file_path('test_files/remote_document.jsonld', Path),
		atom_concat('file://', Path, URL),
		expand(url(URL), [{'@id'-Id, 'http://schema.org/name'-[{'@value'-'Alice'}]}]),
		assertion(sub_atom(Id, _, _, 0, '/test_files/alice')).

	test(json_ld_expand_remote_document_loader, deterministic(Expanded == [{'@id'-'http://example.org/docs/alice', 'http://schema.org/name'-[{'@value'-'Alice'}]}])) :-
		expand(url('http://example.org/docs/doc.json'), Expanded, [document_loader(json_ld_test_remote_loader)]).

	test(json_ld_expand_remote_document_redirect_base, deterministic(Expanded == [{'@id'-'http://example.org/final/x', 'http://schema.org/name'-[{'@value'-'R'}]}])) :-
		expand(url('http://example.org/redirect'), Expanded, [document_loader(json_ld_test_remote_loader)]).

	test(json_ld_expand_remote_document_base_option, deterministic(Expanded == [{'@id'-'http://other.org/x', 'http://schema.org/name'-[{'@value'-'R'}]}])) :-
		expand(url('http://example.org/redirect'), Expanded, [document_loader(json_ld_test_remote_loader), base('http://other.org/')]).

	test(json_ld_expand_remote_document_linked_context, deterministic(Expanded == [{'http://schema.org/name'-[{'@value'-'Bob'}]}])) :-
		expand(url('http://example.org/docs/linked.json'), Expanded, [document_loader(json_ld_test_remote_loader)]).

	test(json_ld_expand_remote_document_missing, error(domain_error(json_ld_loading_document_failed, _))) :-
		expand(url('http://example.org/missing'), _, [document_loader(json_ld_test_remote_loader)]).

	test(json_ld_expand_remote_document_var_url, error(instantiation_error)) :-
		expand(url(_), _).

	test(json_ld_expand_remote_document_invalid_url, error(type_error(atom, 42))) :-
		expand(url(42), _).

	test(json_ld_compact_remote_context, deterministic(Compacted == {'@context'-{name-'http://schema.org/name'}, name-'Bob'})) :-
		compact({'http://schema.org/name'-'Bob'}, url('http://example.org/docs/ctx.json'), Compacted, [document_loader(json_ld_test_remote_loader)]).

	test(json_ld_compact_remote_document, deterministic(Compacted == {'@context'-{name-'http://schema.org/name'}, '@id'-alice, name-'Alice'})) :-
		compact(url('http://example.org/docs/doc.json'), {'@context'-{name-'http://schema.org/name'}}, Compacted, [document_loader(json_ld_test_remote_loader), base('http://example.org/docs/')]).

	test(json_ld_flatten_remote_document, deterministic(Flattened == [{'@id'-'http://example.org/docs/alice', 'http://schema.org/name'-[{'@value'-'Alice'}]}])) :-
		flatten(url('http://example.org/docs/doc.json'), @null, Flattened, [document_loader(json_ld_test_remote_loader)]).

	test(json_ld_frame_remote_document_and_frame, deterministic(Framed == {'@context'-{name-'http://schema.org/name'}, '@id'-alice, name-'Alice'})) :-
		frame(url('http://example.org/docs/doc.json'), url('http://example.org/docs/frame.json'), Framed, [document_loader(json_ld_test_remote_loader)]).

	test(json_ld_flatten_reuses_remote_context_within_each_call, deterministic) :-
		URL = 'http://example.org/frames/context.jsonld',
		Document = {'@id'-'http://example.org/alice', 'http://schema.org/name'-'Alice'},
		Options = [document_loader(json_ld_test_context_loader)],
		Expected = {'@context'-URL, g-[{'@id'-'http://example.org/alice', name-'Alice'}]},
		json_ld_test_context_loader::reset,
		flatten(Document, URL, First, Options),
		json_ld_test_context_loader::calls(FirstCalls),
		assertion(First == Expected),
		assertion(FirstCalls == [URL]),
		flatten(Document, URL, Second, Options),
		json_ld_test_context_loader::calls(SecondCalls),
		assertion(Second == Expected),
		assertion(SecondCalls == [URL, URL]).

	test(json_ld_frame_reuses_remote_context_for_graph_selection_and_wrapping, deterministic) :-
		URL = 'http://example.org/frames/context.jsonld',
		Subject = 'http://example.org/alice',
		Document = [
			{'@id'-Subject, 'http://schema.org/name'-'Alice'},
			{'@id'-'http://example.org/g', '@graph'-[{'@id'-Subject, 'http://schema.org/name'-'Other'}]}
		],
		json_ld_test_context_loader::reset,
		frame(Document, {'@context'-URL, g-{'@id'-Subject}}, Framed, [
			document_loader(json_ld_test_context_loader), omit_graph(false)
		]),
		json_ld_test_context_loader::calls(Calls),
		assertion(Framed == {'@context'-URL, g-[{'@id'-Subject, name-'Alice'}]}),
		assertion(Calls == [URL]).

	test(json_ld_frame_remote_context_keeps_distinct_bases, deterministic) :-
		FrameURL = 'http://example.org/frame-redirect',
		ContextURL = 'http://example.org/frames/context.jsonld',
		Document = {'@id'-'http://example.org/data/alice', 'http://schema.org/name'-'Alice'},
		json_ld_test_context_loader::reset,
		frame(Document, url(FrameURL), Framed, [
			document_loader(json_ld_test_context_loader), base('http://example.org/data/doc.jsonld')
		]),
		json_ld_test_context_loader::calls(Calls),
		assertion(Framed == {'@context'-'context.jsonld', '@id'-alice, name-'Alice'}),
		assertion(Calls == [FrameURL, ContextURL, ContextURL]).

	test(json_ld_frame_remote_context_reuses_matching_base, deterministic) :-
		FrameURL = 'http://example.org/frame-redirect',
		ContextURL = 'http://example.org/frames/context.jsonld',
		Subject = 'http://example.org/data/alice',
		Document = {'@id'-Subject, 'http://schema.org/name'-'Alice'},
		json_ld_test_context_loader::reset,
		frame(Document, url(FrameURL), Framed, [
			document_loader(json_ld_test_context_loader), base('http://example.org/frames/frame.jsonld'), compact_to_relative(false)
		]),
		json_ld_test_context_loader::calls(Calls),
		assertion(Framed == {'@context'-'context.jsonld', '@id'-Subject, name-'Alice'}),
		assertion(Calls == [FrameURL, ContextURL]).

	test(json_ld_frame_remote_context_excludes_expand_context_from_compaction, deterministic) :-
		URL = 'http://example.org/frames/context.jsonld',
		Subject = 'http://example.org/alice',
		Document = {'@id'-Subject, 'http://schema.org/name'-'Alice'},
		json_ld_test_context_loader::reset,
		frame(Document, {'@context'-URL, '@id'-Subject}, Framed, [
			document_loader(json_ld_test_context_loader), expand_context({n-'http://schema.org/name'})
		]),
		json_ld_test_context_loader::calls(Calls),
		assertion(Framed == {'@context'-URL, '@id'-Subject, name-'Alice'}),
		assertion(Calls == [URL, URL]).

	test(json_ld_http_headers_content_type_and_links, deterministic) :-
		atom_codes('HTTP/1.1 200 OK\r\nContent-Type: Application/JSON; charset=utf-8\r\nLink: <ctx.jsonld>; rel="http://www.w3.org/ns/json-ld#context"; type="application/ld+json"\r\nLink: <http://a/b>; rel="alternate foo", <http://c/d>;rel=next\r\n\r\n', Codes),
		json_ld_http_headers::parse_response_headers(Codes, ContentType, Links),
		assertion(ContentType == 'application/json'),
		assertion(Links == [link('ctx.jsonld', [rel-'http://www.w3.org/ns/json-ld#context', type-'application/ld+json']), link('http://a/b', [rel-'alternate foo']), link('http://c/d', [rel-next])]).

	test(json_ld_http_headers_last_response, deterministic) :-
		atom_codes('HTTP/1.1 301 Moved\r\nContent-Type: text/html\r\nLink: <http://a/old>; rel=alternate\r\n\r\nHTTP/1.1 200 OK\r\nContent-Type: application/ld+json\r\n\r\n', Codes),
		json_ld_http_headers::parse_response_headers(Codes, ContentType, Links),
		assertion(ContentType == 'application/ld+json'),
		assertion(Links == []).

	test(json_ld_http_headers_no_content_type, deterministic(ContentType == none)) :-
		atom_codes('HTTP/1.1 200 OK\r\nServer: test\r\n\r\n', Codes),
		json_ld_http_headers::parse_response_headers(Codes, ContentType, _).

	test(json_ld_http_headers_select_json_ld, deterministic(Action == use_document(none))) :-
		json_ld_http_headers::select_document('application/ld+json', [link(ctx, [rel-'http://www.w3.org/ns/json-ld#context'])], 'http://ex.org/d', Action).

	test(json_ld_http_headers_select_json_with_context_link, deterministic(Action == use_document('http://ex.org/docs/ctx.jsonld'))) :-
		json_ld_http_headers::select_document('application/json', [link('ctx.jsonld', [rel-'http://www.w3.org/ns/json-ld#context'])], 'http://ex.org/docs/d.json', Action).

	test(json_ld_http_headers_select_plus_json_suffix, deterministic(Action == use_document(none))) :-
		json_ld_http_headers::select_document('application/vnd.api+json', [], 'http://ex.org/d', Action).

	test(json_ld_http_headers_select_multiple_context_links, error(domain_error(json_ld_multiple_context_link_headers, _))) :-
		json_ld_http_headers::select_document('application/json', [link(a, [rel-'http://www.w3.org/ns/json-ld#context']), link(b, [rel-'http://www.w3.org/ns/json-ld#context'])], 'http://ex.org/d', _).

	test(json_ld_http_headers_select_alternate, deterministic(Action == fetch('http://ex.org/docs/alt.jsonld'))) :-
		json_ld_http_headers::select_document('text/html', [link('alt.jsonld', [rel-alternate, type-'application/ld+json'])], 'http://ex.org/docs/page.html', Action).

	test(json_ld_http_headers_select_unusable, fail) :-
		json_ld_http_headers::select_document('text/html', [link(x, [rel-next])], 'http://ex.org/d', _).

	% auxiliary predicates

	frame_graph_document([
		{'@id'-'http://ex/c', 'http://ex/proof'-[{'@id'-'_:g'}]},
		{'@id'-'_:g', '@graph'-[{'@id'-'_:p', '@type'-['http://ex/Proof'], 'http://ex/signer'-[{'@id'-'http://ex/s'}]}, {'@id'-'http://ex/s', 'http://ex/n'-[{'@value'-signer}]}]},
		{'@id'-'http://ex/s', 'http://ex/n'-[{'@value'-subject}]}
	]).

:- end_object.
