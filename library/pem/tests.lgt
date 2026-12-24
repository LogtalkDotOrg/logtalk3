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
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Unit tests for the "pem" library.'
	]).

	cover(pem).

	cleanup :-
		^^clean_file('test_output.pem').

	% RFC 8410 section 10.1, Ed25519 SubjectPublicKeyInfo
	test(pem_public_key, deterministic) :-
		Bytes = [48,42,48,5,6,3,43,101,112,3,33,0,25,191,68,9,105,132,205,254,133,65,186,193,
			103,220,59,150,200,80,134,170,48,182,182,203,12,92,56,173,112,49,102,225],
		vector('PUBLIC KEY', Bytes, '-----BEGIN PUBLIC KEY-----\nMCowBQYDK2VwAyEAGb9ECWmEzf6FQbrBZ9w7lshQhqowtrbLDFw4rXAxZuE=\n-----END PUBLIC KEY-----\n').

	test(pem_bytes, deterministic) :-
		vector('TEST', [0], '-----BEGIN TEST-----\nAA==\n-----END TEST-----\n'),
		vector('X-509', [251,255], '-----BEGIN X-509-----\n+/8=\n-----END X-509-----\n'),
		vector('TEST 1', [1,2,3], '-----BEGIN TEST 1-----\nAQID\n-----END TEST 1-----\n').

	test(pem_sink_validation, deterministic) :-
		once(type::type(pem_sink)),
		type::valid(pem_sink, atom(Text)),
		var(Text),
		type::valid(pem_sink, chars([a])),
		type::valid(pem_sink, codes([65])),
		type::valid(pem_sink, file('test_output.pem')),
		current_output(Output),
		type::valid(pem_sink, stream(Output)),
		\+ type::valid(pem_sink, file(42)),
		\+ type::valid(pem_sink, unsupported(_)).

	test(pem_bound_atom, deterministic) :-
		pem::generate(atom('-----BEGIN DATA-----\nAQ==\n-----END DATA-----\n'), 'DATA', [1]),
		\+ pem::generate(atom(wrong), 'DATA', [1]).

	test(pem_bound_chars, fail) :-
		pem::generate(chars([a]), 'DATA', [1]).

	test(pem_bound_bundle, fail) :-
		pem::generate_all(codes([65]), [pem('DATA',[1])]).

	test(pem_codes, deterministic) :-
		atom_codes('-----BEGIN DATA-----\nZg==\n-----END DATA-----\n', Expected),
		pem::generate(codes(Codes), 'DATA', [102]),
		^^assertion(Codes == Expected),
		pem::parse(codes(Codes), Label, Bytes),
		^^assertion(Label == 'DATA'),
		^^assertion(Bytes  == [102]).

	test(pem_chars, deterministic) :-
		atom_chars('-----BEGIN DATA-----\nZm8=\n-----END DATA-----\n', Expected),
		pem::generate(chars(Chars), 'DATA', [102,111]),
		^^assertion(Chars == Expected),
		pem::parse(chars(Chars), Label, Bytes),
		^^assertion(Label == 'DATA'),
		^^assertion(Bytes == [102,111]).

	test(pem_crlf, deterministic) :-
		pem::parse(atom('-----BEGIN TEST-----\r\nAQID\r\n-----END TEST-----\r\n'), 'TEST', [1,2,3]).

	test(pem_cr_no_final_newline, deterministic) :-
		pem::parse(atom('-----BEGIN TEST-----\rAQID\r-----END TEST-----'), 'TEST', [1,2,3]).

	test(pem_whitespace, deterministic) :-
		pem::parse(atom(' \n-----BEGIN TEST----- \t\n\n Z\tg= \n=\n-----END TEST-----\t \r\n'), 'TEST', [102]).

	test(pem_wrap_exactly_64, deterministic) :-
		integer::sequence(0, 47, Bytes),
		vector('DATA', Bytes, '-----BEGIN DATA-----\nAAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8gISIjJCUmJygpKissLS4v\n-----END DATA-----\n').

	test(pem_wrap_two_lines_and_tail, deterministic) :-
		integer::sequence(0, 96, Bytes),
		vector('DATA', Bytes, '-----BEGIN DATA-----\nAAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8gISIjJCUmJygpKissLS4v\nMDEyMzQ1Njc4OTo7PD0+P0BBQkNERUZHSElKS0xNTk9QUVJTVFVWV1hZWltcXV5f\nYA==\n-----END DATA-----\n').

	test(pem_unwrapped, deterministic(Bytes == Expected)) :-
		integer::sequence(0, 48, Expected),
		pem::parse(atom('-----BEGIN DATA-----\nAAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8gISIjJCUmJygpKissLS4vMA==\n-----END DATA-----'), 'DATA', Bytes).

	test(pem_large_payload, deterministic(Decoded == Bytes)) :-
		integer::sequence(0, 255, Chunk),
		list::append([Chunk,Chunk,Chunk,Chunk], Unit),
		list::append([Unit,Unit,Unit,Unit,Unit,Unit,Unit,Unit], Bytes),
		pem::generate(codes(Codes), 'DATA', Bytes),
		pem::parse(codes(Codes), 'DATA', Decoded).

	test(pem_bundle, deterministic) :-
		bundle(Blocks, Text),
		pem::generate_all(atom(PEM), Blocks),
		^^assertion(PEM == Text),
		pem::parse_all(atom(Text), Parsed),
		^^assertion(Parsed == Blocks).

	test(pem_duplicate_blocks, deterministic(Blocks == [pem('A',[0]), pem('A',[0])])) :-
		pem::parse_all(atom('-----BEGIN A-----\nAA==\n-----END A-----\n \n-----BEGIN A-----\nAA==\n-----END A-----\n'), Blocks).

	test(pem_file, deterministic(Parsed == Blocks)) :-
		^^file_path('test_output.pem', Path),
		bundle(Blocks, _),
		pem::generate_all(file(Path), Blocks),
		pem::parse_all(file(Path), Parsed).

	test(pem_stream, deterministic(Parsed == [pem('A',[1]), pem('B',[2])])) :-
		^^file_path('test_output.pem', Path),
		open(Path, write, Output),
		pem::generate(stream(Output), 'A', [1]),
		pem::generate(stream(Output), 'B', [2]),
		close(Output),
		open(Path, read, Input),
		pem::parse_all(stream(Input), Parsed),
		close(Input).

	test(pem_stream_alias, deterministic(Label-Bytes == 'A'-[1])) :-
		^^file_path('test_output.pem', Path),
		open(Path, write, Output, [alias(pem_output)]),
		pem::generate(stream(pem_output), 'A', [1]),
		close(Output),
		open(Path, read, Input, [alias(pem_input)]),
		pem::parse(stream(pem_input), Label, Bytes),
		close(Input).

	test(pem_output_as_source, error(type_error(stream_or_alias(input), Output))) :-
		current_output(Output),
		pem::parse(stream(Output), _, _).

	test(pem_input_as_sink, error(type_error(stream_or_alias(output), Input))) :-
		current_input(Input),
		pem::generate(stream(Input), 'A', [1]).

	test(pem_binary_stream, true(Caught == true)) :-
		^^file_path('test_output.pem', Path),
		open(Path, write, Output, [type(binary)]),
		catch(pem::generate(stream(Output), 'A', [1]), error(type_error(stream_or_alias(type(text)), Output), _), Caught = true),
		close(Output).

	test(pem_validate_before_open, deterministic) :-
		^^file_path('test_output.pem', Path),
		pem::generate(file(Path), 'OLD', [1]),
		catch(pem::generate_all(file(Path), [pem('A',[2]),pem('BAD-',[3])]), error(domain_error(pem_label, 'BAD-'), _), Caught = true),
		Caught == true,
		pem::parse(file(Path), 'OLD', [1]).

	test(pem_single_rejects_bundle, error(representation_error(pem))) :-
		bundle(_, Text),
		pem::parse(atom(Text), _, _).

	test(pem_incomplete_bundle, error(representation_error(pem))) :-
		pem::parse_all(atom('-----BEGIN A-----\nAA==\n-----END A-----\n-----BEGIN B-----\n'), _).

	test(pem_empty, error(representation_error(pem))) :-
		pem::parse(atom(''), _, _).

	test(pem_blank, error(representation_error(pem))) :-
		pem::parse(atom('  \n\t'), _, _).

	test(pem_missing_header, error(representation_error(pem))) :-
		pem::parse(atom('QQ==\n-----END A-----'), _, _).

	test(pem_missing_footer, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A-----\nQQ==\n'), _, _).

	test(pem_missing_newline, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A-----QQ==\n-----END A-----'), _, _).

	test(pem_joined_footer, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A-----\nQQ==-----END A-----'), _, _).

	test(pem_short_header, error(representation_error(pem))) :-
		pem::parse(atom('----BEGIN A-----\nQQ==\n-----END A-----'), _, _).

	test(pem_double_space, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN  A-----\nQQ==\n-----END  A-----'), _, _).

	test(pem_too_many_dashes, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A------\nQQ==\n-----END A------'), _, _).

	test(pem_wrong_label, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A-----\nQQ==\n-----END B-----'), _, _).

	test(pem_bad_case, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN test-----\nQQ==\n-----END test-----'), _, _).

	test(pem_no_payload, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A-----\n\n-----END A-----'), _, _).

	test(pem_nested, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A-----\n-----BEGIN B-----\nQQ==\n-----END B-----\n-----END A-----'), _, _).

	test(pem_trailing, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A-----\nQQ==\n-----END A-----\nextra'), _, _).

	test(pem_suffix, error(representation_error(pem))) :-
		pem::parse(atom('-----BEGIN A-----\nQQ==\n-----END A-----x'), _, _).

	test(pem_invalid_character, error(representation_error(base64))) :-
		pem::parse(atom('-----BEGIN A-----\nA*==\n-----END A-----'), _, _).

	test(pem_bad_length, error(representation_error(base64))) :-
		pem::parse(atom('-----BEGIN A-----\nAAA\n-----END A-----'), _, _).

	test(pem_missing_padding, error(representation_error(base64))) :-
		pem::parse(atom('-----BEGIN A-----\nZg\n-----END A-----'), _, _).

	test(pem_extra_padding, error(representation_error(base64))) :-
		pem::parse(atom('-----BEGIN A-----\nZg===\n-----END A-----'), _, _).

	test(pem_interior_padding, error(representation_error(base64))) :-
		pem::parse(atom('-----BEGIN A-----\nZg==Zg==\n-----END A-----'), _, _).

	test(pem_pad_bits_one, error(representation_error(base64))) :-
		pem::parse(atom('-----BEGIN A-----\nZm9=\n-----END A-----'), _, _).

	test(pem_pad_bits_two, error(representation_error(base64))) :-
		pem::parse(atom('-----BEGIN A-----\nZh==\n-----END A-----'), _, _).

	test(pem_legacy_headers, error(representation_error(base64))) :-
		pem::parse(atom('-----BEGIN A-----\nProc-Type: 4,ENCRYPTED\nZg==\n-----END A-----'), _, _).

	test(pem_empty_label, error(domain_error(pem_label, _))) :-
		pem::generate(atom(_), '', [1]).

	test(pem_non_atom_label, error(type_error(atom, 123))) :-
		pem::generate(atom(_), 123, [1]).

	test(pem_lowercase, error(domain_error(pem_label, _))) :-
		pem::generate(atom(_), 'Hello', [1]).

	test(pem_leading_hyphen, error(domain_error(pem_label, _))) :-
		pem::generate(atom(_), '-A', [1]).

	test(pem_trailing_space, error(domain_error(pem_label, _))) :-
		pem::generate(atom(_), 'A ', [1]).

	test(pem_double_hyphen, error(domain_error(pem_label, _))) :-
		pem::generate(atom(_), 'A--B', [1]).

	test(pem_mixed_separator, error(domain_error(pem_label, _))) :-
		pem::generate(atom(_), 'A- B', [1]).

	test(pem_line_break, error(domain_error(pem_label, _))) :-
		pem::generate(atom(_), 'A\nB', [1]).

	test(pem_source, error(instantiation_error)) :-
		pem::parse(_, _, _).

	test(pem_partial, error(instantiation_error)) :-
		pem::parse(codes([45| _]), _, _).

	test(pem_source_type, error(type_error(compound, a))) :-
		pem::parse(a, _, _).

	test(pem_source_domain, error(domain_error(pem_source, text(a)))) :-
		pem::parse(text(a), _, _).

	test(pem_atom_type, error(type_error(atom, 42))) :-
		pem::parse_all(atom(42), _).

	test(pem_chars_type, error(type_error(chars, a))) :-
		pem::parse(chars(a), _, _).

	test(pem_character_type, error(type_error(atom, 1))) :-
		pem::parse(chars([1]), _, _).

	test(pem_character_domain, error(domain_error(character, ab))) :-
		pem::parse(chars([ab]), _, _).

	test(pem_codes_type, error(type_error(codes, a))) :-
		pem::parse_all(codes(a), _).

	test(pem_code_type, error(type_error(integer, a))) :-
		pem::parse(codes([a]), _, _).

	test(pem_code_domain, error(domain_error(character_code, -1))) :-
		pem::parse_all(codes([-1]), _).

	test(pem_source_path_type, error(type_error(atom, 42))) :-
		pem::parse(file(42), _, _).

	test(pem_source_stream_var, error(instantiation_error)) :-
		pem::parse(stream(_), _, _).

	test(pem_sink, error(instantiation_error)) :-
		pem::generate(_, 'A', [1]).

	test(pem_sink_type, error(type_error(compound, a))) :-
		pem::generate(a, 'A', [1]).

	test(pem_sink_domain, error(domain_error(pem_sink, text(_)))) :-
		pem::generate(text(_), 'A', [1]).

	test(pem_sink_atom_type, error(type_error(atom, 42))) :-
		pem::generate(atom(42), 'A', [1]).

	test(pem_sink_chars_type, error(type_error(chars, a))) :-
		pem::generate(chars(a), 'A', [1]).

	test(pem_sink_codes_type, error(type_error(codes, a))) :-
		pem::generate_all(codes(a), [pem('A',[1])]).

	test(pem_sink_path_type, error(type_error(atom, 42))) :-
		pem::generate(file(42), 'A', [1]).

	test(pem_path, error(instantiation_error)) :-
		pem::generate(file(_), 'A', [1]).

	test(pem_stream_var, error(instantiation_error)) :-
		pem::generate(stream(_), 'A', [1]).

	test(pem_label, error(instantiation_error)) :-
		pem::generate(codes(_), _, [1]).

	test(pem_partial_bytes, error(instantiation_error)) :-
		pem::generate(codes(_), 'A', [1,_]).

	test(pem_empty_bytes, error(domain_error(pem_payload, []))) :-
		pem::generate(atom(_), 'A', []).

	test(pem_nonlist, error(type_error(list(byte), x))) :-
		pem::generate(atom(_), 'A', x).

	test(pem_bad_integer, error(type_error(integer, x))) :-
		pem::generate(atom(_), 'A', [x]).

	test(pem_bad_byte, error(domain_error(byte, 256))) :-
		pem::generate(atom(_), 'A', [256]).

	test(pem_empty_bundle, error(domain_error(pem_blocks, []))) :-
		pem::generate_all(atom(_), []).

	test(pem_blocks_type, error(type_error(list(compound), x))) :-
		pem::generate_all(atom(_), x).

	test(pem_block_type, error(type_error(compound, x))) :-
		pem::generate_all(codes(_), [x]).

	test(pem_bad_block, error(domain_error(pem_blocks, [bad(a)]))) :-
		pem::generate_all(codes(_), [bad(a)]).

	test(pem_partial_bundle, error(instantiation_error)) :-
		pem::generate_all(atom(_), [pem('A',[1])| _]).

	test(pem_partial_blocks, error(instantiation_error)) :-
		pem::generate_all(atom(_), [_]).

	test(pem_bundle_label_type, error(type_error(atom, 42))) :-
		pem::generate_all(atom(_), [pem('A',[1]),pem(42,[2])]).

	test(pem_parse_context, true(Caught == true)) :-
		catch(pem::parse(codes([a]), _, _), error(type_error(integer, a), logtalk(parse(codes([a]), _, _), _)), Caught = true).

	test(pem_parse_all_context, true(Caught == true)) :-
		catch(pem::parse_all(chars([ab]), _), error(domain_error(character, ab), logtalk(parse_all(chars([ab]), _), _)), Caught = true).

	test(pem_generate_context, true(Caught == true)) :-
		catch(pem::generate(atom(_), 'A', [256]), error(domain_error(byte, 256), logtalk(generate(atom(_), 'A', [256]), _)), Caught = true).

	test(pem_generate_all_context, true(Caught == true)) :-
		^^file_path('test_output.pem', Path),
		pem::generate(file(Path), 'OLD', [1]),
		catch(pem::generate_all(file(Path), [pem('A',[1]),pem('B',[x])]), error(type_error(integer, x), logtalk(generate_all(file(Path), _), _)), Caught = true),
		pem::parse(file(Path), 'OLD', [1]).

	% auxiliary predicates

	vector(Label, Bytes, Expected) :-
		pem::generate(atom(PEM), Label, Bytes),
		^^assertion(PEM == Expected),
		pem::parse(atom(Expected), ActualLabel, Decoded),
		^^assertion(ActualLabel == Label),
		^^assertion(Decoded == Bytes).

	bundle([pem('A',[0]), pem('B',[255])], '-----BEGIN A-----\nAA==\n-----END A-----\n-----BEGIN B-----\n/w==\n-----END B-----\n').

:- end_object.
