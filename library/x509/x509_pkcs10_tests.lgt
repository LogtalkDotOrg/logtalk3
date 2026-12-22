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


:- object(x509_pkcs10_tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-22,
		comment is 'PKCS #10 request encoding, attributes, and input validation tests.'
	]).

	cover(x509_pkcs10).

	cleanup :-
		^^clean_file('test_request.pem').

	% OpenSSL 4.1.1 requests with and without attributes;
	% check the signed octets independently of the request encoder
	test(pkcs10_ed25519, deterministic) :-
		fixture('test_files/ed25519.csr', Bytes, Request),
		x509::generate_request(Request, Encoded),
		^^assertion(Encoded == Bytes),
		list::drop(4, Bytes, Rest),
		list::take(184, Rest, Expected),
		x509::request_info(Request, Signed),
		^^assertion(Signed == Expected),
		Request = request(Info, _, _),
		x509::generate_request_info(Info, Rebuilt),
		^^assertion(Rebuilt == Expected),
		x509::request_signature(Request, Algorithm, Signature),
		^^assertion(Algorithm == sequence([oid([1,3,101,112])])),
		list::drop(198, Bytes, Raw),
		^^assertion(Signature == bit_string(0,Raw)).

	test(pkcs10_subject, deterministic) :-
		fixture('test_files/ed25519.csr', Bytes, Request),
		x509::request_subject(Request, Name),
		atom_codes('example.org', Codes),
		^^assertion(Name == sequence([set_of([sequence([oid([2,5,4,3]),utf8_string(Codes)])])])),
		list::drop(34, Bytes, Rest),
		list::take(44, Rest, Expected),
		x509::request_subject_public_key_info(Request, SPKI),
		^^assertion(SPKI == Expected).

	test(pkcs10_attributes, deterministic) :-
		fixture('test_files/ed25519.csr', _, Request),
		x509::request_attributes(Request, Attributes),
		x509::request_extensions(Request, Extensions),
		atom_codes('Example', Codes),
		^^assertion(Attributes == [attribute([1,2,840,113549,1,9,2],[utf8_string(Codes)]),extension_request(Extensions)]),
		Extensions = [SAN,Usage,Purpose],
		atom_codes('example.org', DNS),
		x509::decode_extension(SAN, subject_alternative_names([dns_name(DNS),ip_address([192,0,2,1])])),
		x509::decode_extension(Usage, key_usage([digital_signature])),
		x509::decode_extension(Purpose, extended_key_usage([server_auth])).

	test(pkcs10_mldsa65, deterministic) :-
		fixture('test_files/mldsa65.csr', Bytes, Request),
		x509::request_attributes(Request, []),
		x509::request_extensions(Request, []),
		list::drop(4, Bytes, Rest),
		list::take(2015, Rest, Expected),
		x509::request_info(Request, Signed),
		^^assertion(Signed == Expected),
		x509::generate_request(Request, Encoded),
		^^assertion(Encoded == Bytes).

	test(pkcs10_order, deterministic) :-
		fixture('test_files/ed25519.csr', Bytes, request(request_info(Name,Key,[A,B]),Alg,Sig)),
		x509::generate_request(request(request_info(Name,Key,[B,A]),Alg,Sig), Encoded),
		^^assertion(Encoded == Bytes).

	test(pkcs10_unknown_multivalued, deterministic) :-
		fixture('test_files/ed25519.csr', _, request(request_info(Name,Key,_),Alg,Sig)),
		Attribute = attribute([1,2,3],[integer(2),integer(1)]),
		x509::generate_request(request(request_info(Name,Key,[Attribute]),Alg,Sig), Bytes),
		x509::parse_request(Bytes, request(request_info(_,_,[Parsed]),_,_)),
		^^assertion(Parsed == attribute([1,2,3],[integer(1),integer(2)])).

	test(pkcs10_legacy_label, deterministic) :-
		fixture('test_files/ed25519.csr', Bytes, Request),
		pem::generate(atom(Text), 'NEW CERTIFICATE REQUEST', Bytes),
		x509::read_request(atom(Text), Parsed),
		^^assertion(Parsed == Request),
		^^file_path('test_request.pem', Path),
		x509::write_request(file(Path), Parsed),
		pem::parse(file(Path), 'CERTIFICATE REQUEST', Encoded),
		^^assertion(Encoded == Bytes).

	test(pkcs10_bad_label, error(domain_error(pkcs10_pem_label, 'CERTIFICATE'))) :-
		pem::generate(atom(Text), 'CERTIFICATE', [1]),
		x509::read_request(atom(Text), _).

	test(pkcs10_multiple_blocks, error(representation_error(pem))) :-
		fixture('test_files/ed25519.csr', _, Request),
		x509::write_request(atom(Block), Request),
		atom_concat(Block, Block, Text),
		x509::read_request(atom(Text), _).

	test(pkcs10_trailing, error(domain_error(pkcs10_byte_sequence, _))) :-
		fixture('test_files/ed25519.csr', Bytes, _),
		list::append(Bytes, [0], Bad),
		x509::parse_request(Bad, _).

	test(pkcs10_version, error(domain_error(pkcs10_byte_sequence, _))) :-
		fields([_| Rest], Alg, Sig),
		parse_fields([integer(1)| Rest], Alg, Sig).

	test(pkcs10_missing_attributes, error(domain_error(pkcs10_byte_sequence, _))) :-
		fields([V,N,K,_], Alg, Sig),
		parse_fields([V,N,K], Alg, Sig).

	test(pkcs10_explicit_attributes, error(domain_error(pkcs10_byte_sequence, _))) :-
		parse_attributes([set_of([])]).

	test(pkcs10_unsorted, error(domain_error(pkcs10_byte_sequence, _))) :-
		fields([_,_,_,tagged(context,0,constructed([A,B]))], _, _),
		parse_attributes([B,A]).

	test(pkcs10_duplicate, error(domain_error(pkcs10_byte_sequence, _))) :-
		A = sequence([oid([1,2,3]),set_of([integer(1)])]),
		parse_attributes([A,A]).

	test(pkcs10_empty_values, error(domain_error(pkcs10_byte_sequence, _))) :-
		parse_attributes([sequence([oid([1,2,3]),set_of([])])]).

	test(pkcs10_empty_extensions, error(domain_error(pkcs10_byte_sequence, _))) :-
		parse_attributes([sequence([oid([1,2,840,113549,1,9,14]),set_of([sequence([])])])]).

	test(pkcs10_two_extension_values, error(domain_error(pkcs10_byte_sequence, _))) :-
		E = sequence([sequence([oid([1,2,3]),octet_string([1])])]),
		parse_attributes([sequence([oid([1,2,840,113549,1,9,14]),set_of([E,E])])]).

	test(pkcs10_bad_key, error(domain_error(pkcs10_byte_sequence, _))) :-
		fields([V,N,_,A], Alg, Sig),
		parse_fields([V,N,sequence([]),A], Alg, Sig).

	test(pkcs10_empty_signature, error(domain_error(pkcs10_byte_sequence, _))) :-
		fields(Fields, Alg, _),
		parse_fields(Fields, Alg, bit_string(0,[])).

	test(pkcs10_duplicate_extension, error(domain_error(pkcs10_request_info, _))) :-
		fixture('test_files/ed25519.csr', _, request(request_info(N,K,_),_,_)),
		E = extension([1,2,3],false,[1]),
		x509::generate_request_info(request_info(N,K,[extension_request([E,E])]), _).

	test(pkcs10_reserved_oid, error(domain_error(pkcs10_request, _))) :-
		fixture('test_files/ed25519.csr', _, request(request_info(N,K,_),Alg,Sig)),
		A = attribute([1,2,840,113549,1,9,14],[integer(1)]),
		x509::generate_request(request(request_info(N,K,[A]),Alg,Sig), _).

	test(pkcs10_partial_bytes, error(instantiation_error)) :-
		x509::parse_request([48| _], _).

	test(pkcs10_invalid_byte, error(domain_error(byte, 256))) :-
		x509::parse_request([256], _).

	test(pkcs10_partial_request, error(instantiation_error)) :-
		x509::request_info(request(_,_,_), _).

	test(pkcs10_info_type, error(type_error(compound, bad))) :-
		x509::generate_request_info(bad, _).

	test(pkcs10_source_type, error(type_error(compound, bad))) :-
		x509::read_request(bad, _).

	test(pkcs10_sink_type, error(type_error(atom, 42))) :-
		fixture('test_files/ed25519.csr', _, Request),
		x509::write_request(file(42), Request).

	% auxiliary predicates

	fixture(File, Bytes, Request) :-
		^^file_path(File, Path),
		pem::parse(file(Path), 'CERTIFICATE REQUEST', Bytes),
		x509::read_request(file(Path), Request).

	fields(Fields, Algorithm, Signature) :-
		fixture('test_files/ed25519.csr', Bytes, _),
		der::parse(Bytes, sequence([sequence(Fields),Algorithm,Signature])).

	parse_attributes(Attributes) :-
		fields([V,N,K,_], Alg, Sig),
		parse_fields([V,N,K,tagged(context,0,constructed(Attributes))], Alg, Sig).

	parse_fields(Fields, Algorithm, Signature) :-
		der::generate(sequence([sequence(Fields),Algorithm,Signature]), Bytes),
		x509::parse_request(Bytes, _).

:- end_object.
