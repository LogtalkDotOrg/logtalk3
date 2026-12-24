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
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Unit tests for the "der" library: canonical ASN.1 DER encodings, key structures, and invalid inputs.'
	]).

	cover(der).

	:- uses(list, [
		append/3, length/2
	]).

	% known encodings exercise both directions independently

	test(der_null, deterministic) :-
		vector(null, [5,0]).

	test(der_false, deterministic) :-
		vector(boolean(false), [1,1,0]).

	test(der_true, deterministic) :-
		vector(boolean(true), [1,1,255]).

	test(der_zero, deterministic) :-
		vector(integer(0), [2,1,0]).

	test(der_positive, deterministic) :-
		vector(integer(127), [2,1,127]).

	test(der_sign_pad, deterministic) :-
		vector(integer(128), [2,2,0,128]).

	test(der_positive_256, deterministic) :-
		vector(integer(256), [2,2,1,0]).

	test(der_negative, deterministic) :-
		vector(integer(-1), [2,1,255]).

	test(der_negative_128, deterministic) :-
		vector(integer(-128), [2,1,128]).

	test(der_negative_129, deterministic) :-
		vector(integer(-129), [2,2,255,127]).

	test(der_negative_256, deterministic) :-
		vector(integer(-256), [2,2,255,0]).

	test(der_enum, deterministic) :-
		vector(enumerated(255), [10,2,0,255]).

	test(der_bits, deterministic) :-
		vector(bit_string(3, [0xA8]), [3,2,3,0xA8]).

	test(der_empty_bits, deterministic) :-
		vector(bit_string(0, []), [3,1,0]).

	test(der_empty_octets, deterministic) :-
		vector(octet_string([]), [4,0]).

	test(der_octets, deterministic) :-
		vector(octet_string([0,255]), [4,2,0,255]).

	test(der_oid_zero, deterministic) :-
		vector(oid([0,0]), [6,1,0]).

	test(der_oid_one, deterministic) :-
		vector(oid([1,39,0,127,128]), [6,5,79,0,127,129,0]).

	test(der_oid_two, deterministic) :-
		vector(oid([2,0]), [6,1,80]).

	test(der_oid_large_second, deterministic) :-
		vector(oid([2,999,3]), [6,3,136,55,3]).

	test(der_oid_rsa, deterministic) :-
		vector(oid([1,2,840,113549,1,1,1]), [6,9,42,134,72,134,247,13,1,1,1]).

	test(der_relative, deterministic) :-
		vector(relative_oid([0,128,16384]), [13,6,0,129,0,129,128,0]).

	test(der_utf8, deterministic) :-
		vector(utf8_string([65,0xA2,0x20AC,0x10348]), [12,10,65,194,162,226,130,172,240,144,141,136]).

	test(der_text_atoms, deterministic) :-
		text_vector(utf8_string, 'Example', 12),
		text_vector(numeric_string, '1 2', 18),
		text_vector(printable_string, 'Az0+', 19),
		text_vector(ia5_string, 'example.org', 22),
		text_vector(visible_string, ' ~', 26),
		text_vector(visible_string, '', 26).

	test(der_utf8_atom, deterministic) :-
		atom_codes(Atom, [65,0xA2]),
		der::generate(utf8_string(Atom), [12,3,65,194,162]).

	test(der_invalid_text_atom, error(domain_error(der_term,numeric_string('1a')))) :-
		der::generate(numeric_string('1a'), _).

	test(der_invalid_time_atom, error(domain_error(der_term,utc_time('260229000000Z')))) :-
		der::generate(utc_time('260229000000Z'), _).

	test(der_binary_atom, error(domain_error(der_term,octet_string(abc)))) :-
		der::generate(octet_string(abc), _).

	test(der_numeric, deterministic) :-
		vector(numeric_string([49,32,50]), [18,3,49,32,50]).

	test(der_printable, deterministic) :-
		vector(printable_string([65,122,48,43]), [19,4,65,122,48,43]).

	test(der_ia5, deterministic) :-
		vector(ia5_string([0,127]), [22,2,0,127]).

	test(der_visible, deterministic) :-
		vector(visible_string([32,126]), [26,2,32,126]).

	test(der_empty_sequence, deterministic) :-
		vector(sequence([]), [48,0]).

	test(der_empty_set, deterministic) :-
		vector(set_of([]), [49,0]).

	test(der_sequence, deterministic) :-
		vector(sequence([integer(1),null,sequence([])]), [48,7,2,1,1,5,0,48,0]).

	test(der_implicit, deterministic) :-
		vector(tagged(context, 0, primitive([1,2])), [128,2,1,2]).

	test(der_explicit, deterministic) :-
		vector(tagged(context, 0, constructed([integer(2)])), [160,3,2,1,2]).

	test(der_tag30, deterministic) :-
		vector(tagged(application, 30, primitive([])), [94,0]).

	test(der_tag31, deterministic) :-
		vector(tagged(application, 31, constructed([])), [127,31,0]).

	test(der_high_tag, deterministic) :-
		vector(tagged(private, 16384, primitive([42])), [223,129,128,0,1,42]).

	test(der_unsigned_magnitude, deterministic(Bytes == [2,3,0,128,1])) :-
		der::generate(unsigned_integer([0,0,128,1]), Bytes).

	test(der_unsigned_zero, deterministic(Bytes == [2,1,0])) :-
		der::generate(unsigned_integer([0,0,0]), Bytes).

	test(der_signed_bytes, deterministic(Bytes == [2,2,255,127])) :-
		der::generate(integer_bytes([255,127]), Bytes).

	test(der_large_integer, deterministic(Again == Encoded)) :-
		repeat_byte(256, 255, Magnitude),
		der::generate(unsigned_integer(Magnitude), Encoded),
		Encoded == [2,130,1,1,0| Magnitude],
		der::parse(Encoded, Value),
		(	current_prolog_flag(bounded, true) ->
			Value == integer_bytes([0| Magnitude])
		;	N is (1 << 2048) - 1,
			Value == integer(N)
		),
		der::generate(Value, Again).

	test(der_negative_large_integer, deterministic(Again == Encoded)) :-
		repeat_byte(64, 0, Zeros),
		Encoded = [2,65,255| Zeros],
		der::parse(Encoded, Value),
		der::generate(Value, Again).

	test(der_set_order_duplicates, deterministic(Term == set_of([integer(0),integer(1),integer(1),integer(-1)]))) :-
		der::generate(set_of([integer(-1),integer(1),integer(0),integer(1)]), Bytes),
		Bytes == [49,12,2,1,0,2,1,1,2,1,1,2,1,255],
		der::parse(Bytes, Term).

	test(der_stream, deterministic(Second-End == integer(7)-[])) :-
		der::parse([5,0,2,1,7], First, Tail),
		First == null, Tail == [2,1,7],
		der::parse(Tail, Second, End).

	test(der_lengths, deterministic) :-
		length_vector(127, [127]),
		length_vector(128, [129,128]),
		length_vector(255, [129,255]),
		length_vector(256, [130,1,0]),
		length_vector(3373, [130,13,45]).

	test(der_time, deterministic) :-
		text_vector(utc_time, '500101000000Z', 23),
		text_vector(utc_time, '000229235959Z', 23),
		text_vector(generalized_time, '20260430010203Z', 24),
		text_vector(generalized_time, '20241231124559.001Z', 24).

	% RFC 8410 section 10.1, Ed25519 SubjectPublicKeyInfo
	test(der_ed25519_spki, deterministic) :-
		Key = [0x19,0xbf,0x44,0x09,0x69,0x84,0xcd,0xfe,0x85,0x41,0xba,0xc1,0x67,0xdc,0x3b,0x96,
			0xc8,0x50,0x86,0xaa,0x30,0xb6,0xb6,0xcb,0x0c,0x5c,0x38,0xad,0x70,0x31,0x66,0xe1],
		vector(sequence([sequence([oid([1,3,101,112])]), bit_string(0, Key)]), [48,42,48,5,6,3,43,101,112,3,33,0| Key]).

	% the privateKey OCTET STRING contains another DER value
	test(der_nested_private_key, deterministic) :-
		repeat_byte(32, 42, Seed),
		der::generate(octet_string(Seed), Inner),
		Term = sequence([integer(0),sequence([oid([1,3,101,112])]),octet_string(Inner)]),
		vector(Term, [48,46,2,1,0,48,5,6,3,43,101,112,4,34,4,32| Seed]).

	test(der_composite_spki, deterministic) :-
		repeat_byte(1984, 17, Key),
		Term = sequence([sequence([oid([1,3,6,1,5,5,7,6,48])]),bit_string(0, Key)]),
		vector(Term, [48,130,7,209,48,10,6,8,43,6,1,5,5,7,6,48,3,130,7,193,0| Key]).

	test(der_ecdsa_signature, deterministic(Bytes == Expected)) :-
		repeat_byte(31, 0, Tail),
		der::generate(sequence([unsigned_integer([128| Tail]),unsigned_integer([0,42])]), Bytes),
		append([48,38,2,33,0,128| Tail], [2,1,42], Expected).

	% invalid inputs to parse/2

	test(der_parse_empty, error(domain_error(der_byte_sequence, []))) :-
		der::parse([], _).

	test(der_parse_non_list, error(type_error(list(byte), foo))) :-
		der::parse(foo, _).

	test(der_parse_byte, error(domain_error(byte, 256))) :-
		der::parse([4,1,256], _).

	test(der_parse_improper, error(type_error(list(byte), [5,0|x]))) :-
		der::parse([5,0|x], _).

	test(der_parse_trailing, error(domain_error(der_byte_sequence, _))) :-
		der::parse([5,0,0], _).

	test(der_parse_truncated_tag, error(domain_error(der_byte_sequence, _))) :-
		der::parse([159], _).

	test(der_parse_small_high_tag, error(domain_error(der_byte_sequence, _))) :-
		der::parse([159,30,0], _).

	test(der_parse_padded_tag, error(domain_error(der_byte_sequence, _))) :-
		der::parse([159,128,31,0], _).

	test(der_parse_missing_length, error(domain_error(der_byte_sequence, _))) :-
		der::parse([5], _).

	test(der_parse_indefinite, error(domain_error(der_byte_sequence, _))) :-
		der::parse([48,128,0,0], _).

	test(der_parse_reserved_length, error(domain_error(der_byte_sequence, _))) :-
		der::parse([4,255], _).

	test(der_parse_incomplete_length, error(domain_error(der_byte_sequence, _))) :-
		der::parse([4,130,1], _).

	test(der_parse_long_short_length, error(domain_error(der_byte_sequence, _))) :-
		der::parse([4,129,1,0], _).

	test(der_parse_zero_length_prefix, error(domain_error(der_byte_sequence, _))) :-
		der::parse([4,130,0,128], _).

	test(der_parse_excessive_length, error(domain_error(der_byte_sequence, _))) :-
		der::parse([4,136,255,255,255,255,255,255,255,255], _).

	test(der_parse_truncated, error(domain_error(der_byte_sequence, _))) :-
		der::parse([4,2,1], _).

	test(der_parse_nested_overrun, error(domain_error(der_byte_sequence, _))) :-
		der::parse([48,2,2,1,0], _).

	test(der_parse_nested_missing_length, error(domain_error(der_byte_sequence, _))) :-
		der::parse([48,1,5,0], _).

	test(der_parse_nested_incomplete_tag, error(domain_error(der_byte_sequence, _))) :-
		der::parse([48,3,159,129,128,31,0], _, _).

	test(der_parse_nested_overrun_prefix, error(domain_error(der_byte_sequence, _))) :-
		der::parse([48,2,4,1,0], _, _).

	test(der_parse_truncated_long_value, error(domain_error(der_byte_sequence, _))) :-
		repeat_byte(127, 0, Data),
		der::parse([4,129,128| Data], _).

	test(der_parse_primitive_sequence, error(domain_error(der_byte_sequence, _))) :-
		der::parse([16,0], _).

	test(der_parse_constructed_octets, error(domain_error(der_byte_sequence, _))) :-
		der::parse([36,2,4,0], _).

	test(der_parse_end_of_contents, error(domain_error(der_byte_sequence, _))) :-
		der::parse([0,0], _).

	test(der_parse_unsupported, error(domain_error(der_byte_sequence, _))) :-
		der::parse([9,0], _).

	test(der_parse_boolean, error(domain_error(der_byte_sequence, _))) :-
		der::parse([1,1,1], _).

	test(der_parse_empty_integer, error(domain_error(der_byte_sequence, _))) :-
		der::parse([2,0], _).

	test(der_parse_positive_padding, error(domain_error(der_byte_sequence, _))) :-
		der::parse([2,2,0,127], _).

	test(der_parse_negative_padding, error(domain_error(der_byte_sequence, _))) :-
		der::parse([2,2,255,128], _).

	test(der_parse_negative_enum, error(domain_error(der_byte_sequence, _))) :-
		der::parse([10,1,255], _).

	test(der_parse_missing_unused, error(domain_error(der_byte_sequence, _))) :-
		der::parse([3,0], _).

	test(der_parse_empty_padding, error(domain_error(der_byte_sequence, _))) :-
		der::parse([3,1,1], _).

	test(der_parse_padding, error(domain_error(der_byte_sequence, _))) :-
		der::parse([3,2,4,1], _).

	test(der_parse_unused, error(domain_error(der_byte_sequence, _))) :-
		der::parse([3,2,8,0], _).

	test(der_parse_null, error(domain_error(der_byte_sequence, _))) :-
		der::parse([5,1,0], _).

	test(der_parse_empty_oid, error(domain_error(der_byte_sequence, _))) :-
		der::parse([6,0], _).

	test(der_parse_padded_oid, error(domain_error(der_byte_sequence, _))) :-
		der::parse([6,2,128,0], _).

	test(der_parse_truncated_arc, error(domain_error(der_byte_sequence, _))) :-
		der::parse([6,2,42,129], _).

	test(der_parse_empty_relative_oid, error(domain_error(der_byte_sequence, _))) :-
		der::parse([13,0], _).

	test(der_parse_unordered_set, error(domain_error(der_byte_sequence, _))) :-
		der::parse([49,6,2,1,1,2,1,0], _).

	test(der_parse_utf8, error(domain_error(der_byte_sequence, _))) :-
		der::parse([12,2,192,128], _).

	test(der_parse_printable, error(domain_error(der_byte_sequence, _))) :-
		der::parse([19,1,64], _).

	test(der_parse_ia5, error(domain_error(der_byte_sequence, _))) :-
		der::parse([22,1,128], _).

	test(der_parse_visible, error(domain_error(der_byte_sequence, _))) :-
		der::parse([26,1,31], _).

	test(der_parse_numeric, error(domain_error(der_byte_sequence, _))) :-
		der::parse([18,1,45], _).

	% invalid inputs to generate/2

	test(der_generate_unknown, error(domain_error(der_term, _))) :-
		der::generate(unsupported, _).

	test(der_generate_boolean, error(domain_error(der_term, _))) :-
		der::generate(boolean(1), _).

	test(der_generate_integer, error(domain_error(der_term, _))) :-
		der::generate(integer(1.5), _).

	test(der_generate_empty_integer, error(domain_error(der_term, _))) :-
		der::generate(integer_bytes([]), _).

	test(der_generate_signed_padding, error(domain_error(der_term, _))) :-
		der::generate(integer_bytes([0,1]), _).

	test(der_generate_empty_magnitude, error(domain_error(der_term, _))) :-
		der::generate(unsigned_integer([]), _).

	test(der_generate_enum, error(domain_error(der_term, _))) :-
		der::generate(enumerated(-1), _).

	test(der_generate_bits, error(domain_error(der_term, _))) :-
		der::generate(bit_string(1, [1]), _).

	test(der_generate_octet, error(domain_error(der_term, _))) :-
		der::generate(octet_string([-1]), _).

	test(der_generate_short_oid, error(domain_error(der_term, _))) :-
		der::generate(oid([1]), _).

	test(der_generate_first_arc, error(domain_error(der_term, _))) :-
		der::generate(oid([3,0]), _).

	test(der_generate_second_arc, error(domain_error(der_term, _))) :-
		der::generate(oid([1,40]), _).

	test(der_generate_negative_arc, error(domain_error(der_term, _))) :-
		der::generate(oid([2,1,-1]), _).

	test(der_generate_relative_oid, error(domain_error(der_term, _))) :-
		der::generate(relative_oid([]), _).

	test(der_generate_surrogate, error(domain_error(der_term, _))) :-
		der::generate(utf8_string([0xD800]), _).

	test(der_generate_sequence, error(domain_error(der_term, _))) :-
		der::generate(sequence([null|x]), _).

	test(der_generate_set, error(domain_error(der_term, _))) :-
		der::generate(set_of([unknown]), _).

	test(der_generate_tag_class, error(domain_error(der_term, _))) :-
		der::generate(tagged(universal, 2, primitive([0])), _).

	test(der_generate_tag_number, error(domain_error(der_term, _))) :-
		der::generate(tagged(context, -1, constructed([])), _).

	test(der_generate_tag_contents, error(domain_error(der_term, _))) :-
		der::generate(tagged(context, 1, primitive([256])), _).

	test(der_parse_variable, error(instantiation_error)) :-
		der::parse([5,_], _).

	test(der_parse_context, true(Caught == true)) :-
		catch(der::parse([48,3,2], _), error(domain_error(der_byte_sequence, [48,3,2]), logtalk(parse([48,3,2], _), _)), Caught = true).

	test(der_parse_prefix_context, true(Caught == true)) :-
		catch(der::parse([48,3,2], _, _), error(domain_error(der_byte_sequence, [48,3,2]), logtalk(parse([48,3,2], _, _), _)), Caught = true).

	test(der_parse_invalid_tail, error(domain_error(byte, 256))) :-
		der::parse([5,0,256], _, _).

	test(der_generate_variable, error(instantiation_error)) :-
		der::generate(sequence([integer(_)]), _).

	test(der_invalid_date, error(domain_error(der_term, _))) :-
		atom_codes('230229000000Z', Codes),
		der::generate(utc_time(Codes), _).

	test(der_missing_seconds, error(domain_error(der_term, _))) :-
		atom_codes('2312312359Z', Codes),
		der::generate(utc_time(Codes), _).

	test(der_time_offset, error(domain_error(der_term, _))) :-
		atom_codes('20231231235959+0000', Codes),
		der::generate(generalized_time(Codes), _).

	test(der_trailing_fraction_zero, error(domain_error(der_term, _))) :-
		atom_codes('20231231235959.10Z', Codes),
		der::generate(generalized_time(Codes), _).

	% auxiliary predicates

	vector(Term, Expected) :-
		der::generate(Term, Bytes),
		Bytes == Expected,
		der::parse(Expected, Decoded),
		Decoded == Term.

	length_vector(Size, Prefix) :-
		repeat_byte(Size, 42, Data),
		append([4| Prefix], Data, Expected),
		vector(octet_string(Data), Expected).

	text_vector(Type, Atom, Tag) :-
		atom_codes(Atom, Codes),
		Term =.. [Type,Codes],
		AtomTerm =.. [Type,Atom],
		length(Codes, Size),
		der::generate(AtomTerm, [Tag,Size| Codes]),
		vector(Term, [Tag,Size| Codes]).

	repeat_byte(0, _, []) :-
		!.
	repeat_byte(N, Byte, [Byte| Bytes]) :-
		M is N - 1,
		repeat_byte(M, Byte, Bytes).

:- end_object.
