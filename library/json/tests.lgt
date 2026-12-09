%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org> and
%  Jacinto Dávila <jdavila@optimusprime.ai>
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
		author is 'Paulo Moura and Jacinto Dávila',
		date is 2026-12-09,
		comment is 'Tests for different collections of JSON files and other media in JSON format.'
	]).

	:- uses(json, [
		parse/2, generate/2, generate_canonical/2
	]).

	:- uses(os, [
		directory_files/3, path_concat/3, shell/2
	]).

	:- uses(lgtunit, [
		assertion/1, assertion/2
	]).

	:- uses(logtalk, [
		print_message(debug, json, Message) as dbg(Message)
	]).

	:- uses(list, [
		member/2
	]).

	cover(json(_)).

	setup :-
		^^clean_file('test_files/simple/output01.json').

	cleanup :-
		setup,
		^^clean_text_input.

	collection('test_files/json_org').
	collection('test_files/simple').

	test(parse_codes, true) :-
		parse(codes([0'[, 0'1, 0']]), _Term).

	test(parse_skip_ws, true) :-
		atom_codes('\r\t\n {"a":"b"}', Codes),
		json::parse(codes(Codes), _Obj).

	test(parse_simple_glossary_json, true) :-
		^^file_path('test_files/json_org/simple_glossary.json', Path),
		parse(file(Path), _Term).

	test(parse_menu_lists_json, true) :-
		^^file_path('test_files/json_org/menu_lists.json', Path),
		parse(file(Path), _Term).

	test(parse_menu_items_lists_json, true) :-
		^^file_path('test_files/json_org/menu_items_lists.json', Path),
		parse(file(Path), _Term).

	test(parse_widget_conf_json, true) :-
		^^file_path('test_files/json_org/widget_conf.json', Path),
		parse(file(Path), _Term).

	test(parse_web_app_lists_json, true) :-
		^^file_path('test_files/json_org/web_app_lists.json', Path),
		parse(file(Path), _Term).

	test(parse_stream, true) :-
		^^file_path('test_files/json_org/web_app_lists.json', Path),
		open(Path, read, Stream),
		parse(stream(Stream), _Term),
		close(Stream).

	test(parse_line, true(Term1-Term2 == {a-0}-{b-[1,2,3]})) :-
		^^set_text_input(in, '{"a":0}\n{"b":[1,2,3]}\n'),
		parse(line(in), Term1),
		parse(line(in), Term2),
		close(in).

	test(parse_chars, true(Term == {a-b})) :-
		atom_chars('{"a":"b"}', Chars),
		parse(chars(Chars), Term).

	test(parse_object_curly, true(Term == {a-1,b-2,c-3})) :-
		json(curly,dash,atom)::parse(atom('{"a":1, "b":2, "c":3}'), Term).

	test(parse_object_list, true(Term == json([a-1,b-2,c-3]))) :-
		json(list,dash,atom)::parse(atom('{"a":1, "b":2, "c":3}'), Term).

	test(parse_pair_equal, true(Term == json([a=1,b=2,c=3]))) :-
		json(list,equal,atom)::parse(atom('{"a":1, "b":2, "c":3}'), Term).

	test(parse_pair_colon, true(Term == json([':'(a,1),':'(b,2),':'(c,3)]))) :-
		json(list,colon,atom)::parse(atom('{"a":1, "b":2, "c":3}'), Term).

	test(generate_chars, true(Term == {a-b})) :-
		generate(chars(Chars), {a-b}),
		atom_chars(Atom, Chars),
		parse(atom(Atom), Term).

	test(parse_generate_atom, true(Atom == '[1,2,{"a":"b"}]')) :-
		parse(atom('[1,2,{"a":"b"}]'), Prolog),
		generate(atom(Atom), Prolog).

	test(parse_simple_valid_files, true) :-
		^^file_path('test_files/simple', Directory),
		directory_files(Directory, Files, [type(regular), paths(absolute), extensions(['.json'])]),
		forall(regular_member(File, Files), assertion(File, json::parse(file(File), _))).

	test(parse_simple_invalid_files, true) :-
		^^file_path('test_files/simple', Directory),
		directory_files(Directory, Files, [type(regular), paths(absolute), extensions(['.json'])]),
		forall(fail_named(File, Files), assertion(File, (catch(json::parse(file(File), _), Error, true), nonvar(Error)))).

	test(parse_json_org_valid_files, true) :-
		^^file_path('test_files/json_org', Directory),
		directory_files(Directory, Files, [type(regular), paths(absolute), extensions(['.json'])]),
		forall(regular_member(File, Files), assertion(File, json::parse(file(File), _))).

	test(roundtrip_hexadecimals, true(roundtrip(File))) :-
		^^suppress_text_output,
		^^file_path('test_files/simple/hexadecimals.json', File).

	test(encode_pair_string_number, true(A == '{"a":1}')) :-
		generate(atom(A), {a-1}).

	test(encode_pair_dash_string_object, true(A == '{"a":{"b":"c"}}')) :-
		generate(atom(A), {a-{b-c}}).

	test(encode_pair_equal_string_object, true(A == '{"a":{"b":"c"}}')) :-
		generate(atom(A), {a={b=c}}).

	test(encode_pair_colon_string_object, true(A == '{"a":{"b":"c"}}')) :-
		generate(atom(A), {':'(a,{':'(b,c)})}).

	test(roundtrip_object_representation, true(JSON-Chars == json([])-['{','}'])) :-
		json(list,dash,atom)::(parse(chars(['{','}']), JSON), generate(chars(Chars), JSON)).

	test(roundtrip_string_representation, true(JSON-Chars == {}-['"','{','}','"'])) :-
		json(list,dash,atom)::(parse(chars(['"','{','}','"']), JSON), generate(chars(Chars), JSON)).

	test(roundtrip_simple_files, true) :-
		^^file_path('test_files/simple', Directory),
		directory_files(Directory, Files, [type(regular), paths(absolute), extensions(['.json'])]),
		forall(roundtrip_named(File, Files), assertion(roundtrip(File))).

	test(term_rountrip_compound_object, true(Term=={ vars-['SubClass', 'Comment'], unifications-[ {'SubClass'-'NodeSignal', 'Comment'-'A node signal'}, {'SubClass'-'InvariantSignal', 'Comment'-'A graph invariant signal'} ] }), [note(term(Term))]) :-
		generate(codes(Codes), { vars - ['SubClass', 'Comment'], unifications - [ {'SubClass' - 'NodeSignal', 'Comment' - 'A node signal'}, {'SubClass'- 'InvariantSignal', 'Comment'- 'A graph invariant signal'} ] }),
		parse(codes(Codes), Term).

	test(valid_escape, true) :-
		parse(atom('"\\t  \\r  \\n \\f \\b \\/ \\\\ \\"  "'), _Term).

	test(parse_error_unescaped_newline, error(domain_error(json, codes([34, 108, 105, 110, 101, 10, 98, 114, 101, 97, 107, 34])))) :-
		parse(codes([34, 108, 105, 110, 101, 10, 98, 114, 101, 97, 107, 34]), _Term).

	test(parse_error_unescaped_control_code, error(domain_error(json, codes([34, 1, 34])))) :-
		parse(codes([34, 1, 34]), _Term).

	test(parse_error_negative_leading_zero, error(domain_error(json, codes([45, 48, 49])))) :-
		parse(codes([45, 48, 49]), _Term).

	test(parse_error_negative_missing_integer_digit, error(domain_error(json, codes([45, 46, 49])))) :-
		parse(codes([45, 46, 49]), _Term).

	test(parse_error_missing_fraction_digit, error(domain_error(json, codes([49, 46])))) :-
		parse(codes([49, 46]), _Term).

	test(parse_error_missing_exponent_digit, error(domain_error(json, codes([49, 101])))) :-
		parse(codes([49, 101]), _Term).

	test(parse_error_minus_only, error(domain_error(json, codes([45])))) :-
		parse(codes([45]), _Term).

	test(parse_unicode_surrogate_pair, true(Term == codes([119070]))) :-
		json(codes)::parse(codes([34, 92, 117, 68, 56, 51, 52, 92, 117, 68, 68, 49, 69, 34]), Term).

	test(parse_error_unicode_isolated_high_surrogate, error(domain_error(json, codes([34, 92, 117, 68, 56, 51, 52, 34])))) :-
		json(codes)::parse(codes([34, 92, 117, 68, 56, 51, 52, 34]), _Term).

	test(parse_error_unicode_isolated_low_surrogate, error(domain_error(json, codes([34, 92, 117, 68, 68, 49, 69, 34])))) :-
		json(codes)::parse(codes([34, 92, 117, 68, 68, 49, 69, 34]), _Term).

	test(parse_error_unicode_raw_high_surrogate, error(domain_error(json, codes([34, 55296, 34])))) :-
		json(codes)::parse(codes([34, 55296, 34]), _Term).

	test(parse_error_unicode_raw_low_surrogate, error(domain_error(json, codes([34, 57343, 34])))) :-
		json(codes)::parse(codes([34, 57343, 34]), _Term).

	test(new_line_escape, true(Term == {a-'\n'})) :-
		^^file_path('test_files/escape_sequences/new_line.json', Path),
		parse(file(Path), Term).

	test(tab_escape, true(Term == {a-'\t'})) :-
		^^file_path('test_files/escape_sequences/tab.json', Path),
		parse(file(Path), Term).

	test(unicode_escape, true(Term == {codes([97])-codes([945])})) :-
		^^file_path('test_files/escape_sequences/unicode.json', Path),
		json(codes)::parse(file(Path), Term).

	test(json_escape_char, true) :-
		generate(codes(_Codes), '"\t  \r  \n \f \b \" \\ \\/ "').

	test(json_atom_parse_codes, true(Term == hello)) :-
		json(atom)::parse(codes([34,104,101,108,108,111,34]), Term).

	test(json_chars_parse_codes, true(Term == chars([h,e,l,l,o]))) :-
		json(chars)::parse(codes([34,104,101,108,108,111,34]), Term).

	test(json_codes_parse_codes, true(Term == codes([104,101,108,108,111]))) :-
		json(codes)::parse(codes([34,104,101,108,108,111,34]), Term).

	test(json_generate_codes_from_codes, true(Codes == [34, 104, 101, 108, 108, 111, 34])) :-
		json(codes)::generate(codes(Codes), codes([104, 101, 108, 108, 111])).

	test(json_generate_chars_from_chars, true(Chars == ['"', h, e, l, l, o, '"'])) :-
		json(_)::generate(chars(Chars),  chars([h, e, l, l, o])).

	test(json_double_quote_escape_parse, true(Term == {foo-'bar "1" baz'})) :-
		^^file_path('test_files/simple/double_quote_escape.json', Path),
		json(atom)::parse(file(Path), Term).

	test(json_double_quote_escape_generate, true(Atom == '{"foo":"bar \\"1\\" baz"}')) :-
		json(atom)::generate(atom(Atom), {foo-'bar "1" baz'}).

	test(json_generate_literal_backslash_unicode_escape, true(Term == codes([92, 117, 48, 48, 52, 49]))) :-
		json(codes)::generate(codes(Codes), codes([92, 117, 48, 48, 52, 49])),
		json(codes)::parse(codes(Codes), Term).

	test(json_generate_control_code_escape, true(Codes == [34, 92, 117, 48, 48, 48, 49, 34])) :-
		json(codes)::generate(codes(Codes), codes([1])).

	test(json_generate_error_high_surrogate, error(domain_error(json_term, codes([55296])))) :-
		json(codes)::generate(codes(_), codes([55296])).

	test(json_generate_error_low_surrogate, error(domain_error(json_term, codes([57343])))) :-
		json(codes)::generate(codes(_), codes([57343])).

	test(json_generate_error_number_key, error(domain_error(json_term, {1-a}))) :-
		generate(chars(_), {1-a}).

	test(json_generate_error_literal_key, error(domain_error(json_term, {@true-a}))) :-
		generate(chars(_), {@true-a}).

	test(json_generate_error_invalid_sink, error(domain_error(json_sink, foo))) :-
		generate(foo, a).

	test(json_generate_error_object_list_representation, error(domain_error(json_term, {a-b}))) :-
		json(list,dash,atom)::generate(chars(_), {a-b}).

	test(json_generate_error_object_curly_representation, error(domain_error(json_term, json([a-b])))) :-
		json(curly,dash,atom)::generate(chars(_), json([a-b])).

	% generate_canonical/2 tests (RFC 8785)

	test(canonical_integers, deterministic(Atom == '[0,-1,123,576460752303423487,-576460752303423487]')) :-
		generate_canonical(atom(Atom), [0,-1,123,576460752303423487,-576460752303423487]).

	test(canonical_integral_floats, deterministic(Atom == '[1,0,0,100,-2]')) :-
		generate_canonical(atom(Atom), [1.0,0.0,-0.0,100.0,-2.0]).

	test(canonical_fractional_floats, deterministic(Atom == '[0.1,4.5,-1.25,0.30000000000000004,0.002,123.456]')) :-
		generate_canonical(atom(Atom), [0.1,4.50,-1.25,0.30000000000000004,2.0e-3,123.456]).

	test(canonical_exponent_floats, deterministic(Atom == '[1e+30,1.5e-7,1e+21,1e-7,-1.25e-10,1.7976931348623157e+308,5e-324]')) :-
		generate_canonical(atom(Atom), [1.0e30,1.5e-7,1.0e21,1.0e-7,-1.25e-10,1.7976931348623157e308,5.0e-324]).

	test(canonical_decimal_floats, deterministic(Atom == '[0.000001,100000000000000000000,12345678.9,0.000012]')) :-
		generate_canonical(atom(Atom), [0.000001,1.0e20,12345678.9,1.2e-5]).

	test(canonical_rfc8785_number_samples, true) :-
		forall(
			canonical_number_sample(Float, Expected),
			assertion(Float, (generate_canonical(atom(Atom), Float), Atom == Expected))
		).

	test(canonical_literals, deterministic(Atom == '[true,false,null]')) :-
		generate_canonical(atom(Atom), [@true,@false,@null]).

	test(canonical_no_insignificant_whitespace, deterministic(Atom == '{"a":[1,2,{"b":null}],"c":"d e"}')) :-
		generate_canonical(atom(Atom), {a-[1,2,{b-(@null)}], c-'d e'}).

	test(canonical_empty_values, deterministic(Atom == '[{},[],{},[]]')) :-
		generate_canonical(atom(Atom), [{},[],{},[]]).

	test(canonical_empty_object_list_representation, deterministic(Atom == '{}')) :-
		json(list,dash,atom)::generate_canonical(atom(Atom), json([])).

	test(canonical_string_short_escapes, deterministic(Atom == '"\\b\\t\\n\\f\\r\\"\\\\"')) :-
		generate_canonical(atom(Atom), '\b\t\n\f\r"\\').

	test(canonical_string_control_codes, deterministic(Codes == [34, 92, 117, 48, 48, 48, 48, 92, 117, 48, 48, 48, 98, 92, 117, 48, 48, 49, 102, 34])) :-
		generate_canonical(codes(Codes), codes([0, 11, 31])).

	test(canonical_string_lowercase_hexadecimal, deterministic(Atom == '"\\u000e\\u001a"')) :-
		generate_canonical(atom(Atom), codes([14, 26])).

	test(canonical_string_no_slash_escape, deterministic(Atom == '"a/b"')) :-
		generate_canonical(atom(Atom), 'a/b').

	test(canonical_string_delete_character, deterministic(Codes == [34, 97, 127, 98, 34])) :-
		generate_canonical(codes(Codes), codes([97, 127, 98])).

	test(canonical_string_representations, deterministic(Atom == '["a\\"b","a\\"b","a\\"b"]')) :-
		generate_canonical(atom(Atom), ['a"b', chars([a,'"',b]), codes([97,34,98])]).

	test(canonical_key_sorting, deterministic(Atom == '{"":5,"B":3,"a":2,"aa":4,"b":1}')) :-
		generate_canonical(atom(Atom), {b-1, a-2, 'B'-3, aa-4, ''-5}).

	test(canonical_key_sorting_prefix, deterministic(Atom == '{"ab":3,"abc":1,"abd":2}')) :-
		generate_canonical(atom(Atom), {abd-2, abc-1, ab-3}).

	test(canonical_key_sorting_escaped_key, deterministic(Atom == '{"\\n":1,"\\"":2,"a":3}')) :-
		generate_canonical(atom(Atom), {a-3, '"'-2, '\n'-1}).

	test(canonical_key_sorting_nested, deterministic(Atom == '{"a":{"x":1,"y":2},"b":[{"c":1,"d":2},{"a":1,"b":2}]}')) :-
		generate_canonical(atom(Atom), {b-[{d-2, c-1},{b-2, a-1}], a-{y-2, x-1}}).

	test(canonical_key_sorting_key_representations, deterministic(Atom == '{"a":1,"b":2,"c":3}')) :-
		generate_canonical(atom(Atom), {codes([99])-3, chars([a])-1, b-2}).

	test(canonical_array_order_preserved, deterministic(Atom == '[3,1,2,"b","a"]')) :-
		generate_canonical(atom(Atom), [3,1,2,b,a]).

	test(canonical_object_representation_curly_dash, deterministic(Atom == '{"a":1,"b":{"c":2,"d":3}}')) :-
		json(curly,dash,atom)::generate_canonical(atom(Atom), {b-{d-3, c-2}, a-1}).

	test(canonical_object_representation_curly_equal, deterministic(Atom == '{"a":1,"b":{"c":2,"d":3}}')) :-
		json(curly,equal,atom)::generate_canonical(atom(Atom), {b={d=3, c=2}, a=1}).

	test(canonical_object_representation_curly_colon, deterministic(Atom == '{"a":1,"b":{"c":2,"d":3}}')) :-
		json(curly,colon,atom)::generate_canonical(atom(Atom), {':'(b,{':'(d,3), ':'(c,2)}), ':'(a,1)}).

	test(canonical_object_representation_list_dash, deterministic(Atom == '{"a":1,"b":{"c":2,"d":3}}')) :-
		json(list,dash,atom)::generate_canonical(atom(Atom), json([b-json([d-3, c-2]), a-1])).

	test(canonical_object_representation_list_equal, deterministic(Atom == '{"a":1,"b":{"c":2,"d":3}}')) :-
		json(list,equal,atom)::generate_canonical(atom(Atom), json([b=json([d=3, c=2]), a=1])).

	test(canonical_object_representation_list_colon, deterministic(Atom == '{"a":1,"b":{"c":2,"d":3}}')) :-
		json(list,colon,atom)::generate_canonical(atom(Atom), json([':'(b,json([':'(d,3), ':'(c,2)])), ':'(a,1)])).

	test(canonical_string_representation_atom, deterministic(Atom == '{"k":"v"}')) :-
		json(curly,dash,atom)::generate_canonical(atom(Atom), {k-v}).

	test(canonical_string_representation_chars, deterministic(Atom == '{"a":"x","b":"y"}')) :-
		json(curly,dash,chars)::generate_canonical(atom(Atom), {chars([b])-chars([y]), chars([a])-chars([x])}).

	test(canonical_string_representation_codes, deterministic(Atom == '{"a":"x","b":"y"}')) :-
		json(curly,dash,codes)::generate_canonical(atom(Atom), {codes([98])-codes([121]), codes([97])-codes([120])}).

	test(canonical_parse_generate, deterministic(Atom == '{"a":"x","b":[1,200,0.5,true],"c":{}}')) :-
		parse(atom('{ "c" : { } , "b" : [ 1.0 , 2e2 , 0.5 , true ] , "a" : "x" }'), Term),
		generate_canonical(atom(Atom), Term).

	test(canonical_idempotent, true(Atom1 == Atom2)) :-
		parse(atom('{"z":[1.5e300,-0.0,1e-9],"a":{"y":"\\u0001\\/","x":null}}'), Term),
		generate_canonical(atom(Atom1), Term),
		parse(atom(Atom1), Reparsed),
		generate_canonical(atom(Atom2), Reparsed).

	test(canonical_sink_codes, deterministic(Codes == [123, 34, 97, 34, 58, 49, 125])) :-
		generate_canonical(codes(Codes), {a-1}).

	test(canonical_sink_chars, deterministic(Chars == ['{', '"', a, '"', ':', '1', '}'])) :-
		generate_canonical(chars(Chars), {a-1}).

	test(canonical_sink_atom, deterministic(Atom == '{"a":1}')) :-
		generate_canonical(atom(Atom), {a-1}).

	test(canonical_sink_stream, true(Assertion)) :-
		^^set_text_output(out, ''),
		generate_canonical(stream(out), {b-2.0, a-[1]}),
		^^text_output_assertion(out, '{"a":[1],"b":2}', Assertion).

	test(canonical_sink_file, true(Term == {a-[1], b-2}), [cleanup(^^clean_file('test_files/simple/output01.json'))]) :-
		^^file_path('test_files/simple/output01.json', Path),
		generate_canonical(file(Path), {b-2.0, a-[1]}),
		parse(file(Path), Term).

	test(canonical_error_variable_sink, error(instantiation_error)) :-
		generate_canonical(_, a).

	test(canonical_error_invalid_sink, error(domain_error(json_sink, foo))) :-
		generate_canonical(foo, a).

	test(canonical_error_variable_term, error(instantiation_error)) :-
		generate_canonical(atom(_), _).

	test(canonical_error_variable_nested_term, error(instantiation_error)) :-
		generate_canonical(atom(_), [1, _]).

	test(canonical_error_invalid_term, error(domain_error(json_term, foo(bar)))) :-
		generate_canonical(atom(_), foo(bar)).

	test(canonical_error_invalid_literal, error(domain_error(json_term, [@maybe]))) :-
		generate_canonical(atom(_), [@maybe]).

	test(canonical_error_number_key, error(domain_error(json_term, {1-a}))) :-
		generate_canonical(chars(_), {1-a}).

	test(canonical_error_high_surrogate, error(domain_error(json_term, codes([55296])))) :-
		generate_canonical(codes(_), codes([55296])).

	test(canonical_error_object_list_representation, error(domain_error(json_term, {a-b}))) :-
		json(list,dash,atom)::generate_canonical(chars(_), {a-b}).

	test(canonical_error_object_curly_representation, error(domain_error(json_term, json([a-b])))) :-
		json(curly,dash,atom)::generate_canonical(chars(_), json([a-b])).

	% auxiliary predicates

	canonical_number_sample(0.0, '0').
	canonical_number_sample(-0.0, '0').
	canonical_number_sample(5.0e-324, '5e-324').
	canonical_number_sample(-5.0e-324, '-5e-324').
	canonical_number_sample(1.7976931348623157e308, '1.7976931348623157e+308').
	canonical_number_sample(-1.7976931348623157e308, '-1.7976931348623157e+308').
	canonical_number_sample(9007199254740992.0, '9007199254740992').
	canonical_number_sample(-9007199254740992.0, '-9007199254740992').
	canonical_number_sample(2.9514790517935283e20, '295147905179352830000').
	canonical_number_sample(9.999999999999997e22, '9.999999999999997e+22').
	canonical_number_sample(1.0e23, '1e+23').
	canonical_number_sample(1.0000000000000001e23, '1.0000000000000001e+23').
	canonical_number_sample(9.999999999999997e20, '999999999999999700000').
	canonical_number_sample(9.999999999999999e20, '999999999999999900000').
	canonical_number_sample(1.0e21, '1e+21').
	canonical_number_sample(9.999999999999997e-7, '9.999999999999997e-7').
	canonical_number_sample(1.0e-6, '0.000001').
	canonical_number_sample(333333333.3333332, '333333333.3333332').
	canonical_number_sample(333333333.33333325, '333333333.33333325').
	canonical_number_sample(333333333.3333333, '333333333.3333333').
	canonical_number_sample(333333333.3333334, '333333333.3333334').
	canonical_number_sample(333333333.33333343, '333333333.33333343').
	canonical_number_sample(-3.3333333333333333e-6, '-0.0000033333333333333333').
	canonical_number_sample(1424953923781206.2, '1424953923781206.2').

	regular_member(File, Files) :-
		member(File, Files),
		\+ sub_atom(File, _, _, _, to_fail_),
		\+ sub_atom(File, _, _, _, roundtrip_).

	fail_named(File, Files) :-
		member(File, Files),
		\+ \+ sub_atom(File, _, _, _, to_fail_).

	roundtrip_named(File, Files) :-
		member(File, Files),
		\+ \+ sub_atom(File, _, _, _, roundtrip_).

	roundtrip(File) :-
		parse(file(File), Prolog), generate(codes(Codes), Prolog),
		dbg('Prolog term read from file and generated as a list of codes'-[Prolog, Codes]).

:- end_object.
