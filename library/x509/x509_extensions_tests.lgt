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


:- object(x509_extensions_tests,
	extends(lgtunit)).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Tests for typed X.509 certificate extensions.'
	]).

	cover(x509_extensions).

	% OpenSSL 4.1.1 Ed25519 certificate with all six extensions
	test(x509_extensions_openssl, deterministic) :-
		fixture(Certificate),
		x509::basic_constraints(Certificate, CA, Length),
		^^assertion(CA-Length == true-2),
		x509::key_usage(Certificate, Usages),
		^^assertion(Usages == [digital_signature,key_cert_sign,crl_sign]),
		x509::extended_key_usage(Certificate, Purposes),
		^^assertion(Purposes == [server_auth,client_auth,oid([1,2,3,4])]),
		x509::subject_alternative_names(Certificate, Names),
		atom_codes('example.org', DNS),
		atom_codes('ca@example.org', Email),
		atom_codes('https://example.org/', URI),
		^^assertion(Names == [
			dns_name(DNS), rfc822_name(Email), uri(URI), ip_address([192,0,2,1]),
			ip_address([32,1,13,184,0,0,0,0,0,0,0,0,0,0,0,1]), registered_id([1,2,3,4])
		]),
		x509::subject_key_identifier(Certificate, Key),
		^^assertion(Key == [253,129,166,219,100,214,250,247,247,2,192,121,113,168,44,37,193,220,60,144]),
		x509::authority_key_identifier(Certificate, Authority),
		x509::issuer(Certificate, Issuer),
		x509::serial_number(Certificate, Serial),
		^^assertion(Authority == authority_key_identifier(Key,[directory_name(Issuer)],Serial)).

	test(x509_extensions_reencode, deterministic) :-
		fixture(Certificate),
		findall(extension(OID,Critical,Bytes), x509::extension(Certificate, OID, extension(Critical,Bytes)), Extensions),
		list::length(Extensions, 6),
		reencode(Extensions, Rebuilt),
		^^assertion(Rebuilt == Extensions),
		with_extensions(Rebuilt, Copy),
		x509::generate(Copy, DER),
		x509::parse(DER, Parsed),
		^^assertion(Parsed == Certificate).

	test(x509_extensions_absent, deterministic) :-
		with_extensions([extension([1,2,3],true,[255])], Certificate),
		\+ x509::basic_constraints(Certificate, _, _),
		\+ x509::key_usage(Certificate, _),
		\+ x509::extended_key_usage(Certificate, _),
		\+ x509::subject_alternative_names(Certificate, _),
		\+ x509::subject_key_identifier(Certificate, _),
		\+ x509::authority_key_identifier(Certificate, _),
		once(x509::extension(Certificate, [1,2,3], extension(true,[255]))).

	test(x509_extensions_selective, deterministic) :-
		with_extensions([extension([2,5,29,15],true,[255]),extension([2,5,29,19],true,[48,0])], Certificate),
		x509::basic_constraints(Certificate, false, none).

	test(x509_extensions_malformed_present, error(domain_error(x509_extension, extension([2,5,29,15],true,[255])))) :-
		with_extensions([extension([2,5,29,15],true,[255])], Certificate),
		x509::key_usage(Certificate, _).

	test(x509_extensions_basic_constraints, deterministic) :-
		encoding(basic_constraints(false,none), 19, [48,0]),
		encoding(basic_constraints(true,none), 19, [48,3,1,1,255]),
		encoding(basic_constraints(true,0), 19, [48,6,1,1,255,2,1,0]).

	test(x509_extensions_usage_bits, deterministic) :-
		encoding(key_usage([digital_signature]), 15, [3,2,7,128]),
		encoding(key_usage([key_agreement,decipher_only]), 15, [3,3,7,8,128]),
		encoding(key_usage([digital_signature,non_repudiation,key_encipherment,data_encipherment,
			key_agreement,key_cert_sign,crl_sign,encipher_only,decipher_only]), 15, [3,3,7,255,128]).

	test(x509_extensions_usage_order, deterministic) :-
		x509::encode_extension(key_usage([crl_sign,key_cert_sign]), true, Extension),
		x509::decode_extension(Extension, Value),
		^^assertion(Value == key_usage([key_cert_sign,crl_sign])).

	test(x509_extensions_purposes, deterministic) :-
		round_trip(extended_key_usage([any_extended_key_usage,server_auth,client_auth,code_signing,
			email_protection,time_stamping,ocsp_signing,oid([1,2,3,4])])).

	test(x509_extension_text_atoms, deterministic) :-
		Names = [dns_name('example.org'),rfc822_name('ca@example.org'),uri('https://example.org/'),
			edi_party_name(utf8_string('B'),printable_string('A'))],
		x509::encode_extension(subject_alternative_names(Names), false, SAN),
		atom_codes('example.org', DNS),
		atom_codes('ca@example.org', Email),
		atom_codes('https://example.org/', URI),
		Expected = subject_alternative_names([dns_name(DNS),rfc822_name(Email),uri(URI),
			edi_party_name(utf8_string([66]),printable_string([65]))]),
		x509::decode_extension(SAN, Decoded),
		Decoded == Expected,
		x509::encode_extension(Expected, false, SAN).

	test(x509_extension_time_atom, deterministic) :-
		x509::encode_extension(invalidity_date(generalized_time('20270101000000Z')), false, Extension),
		atom_codes('20270101000000Z', Codes),
		x509::decode_extension(Extension, invalidity_date(generalized_time(Codes))).

	test(x509_extension_invalid_atom, error(domain_error(x509_extension_value,_))) :-
		x509::encode_extension(subject_alternative_names([dns_name('bad name')]), false, _).

	test(x509_extension_ip_atoms, deterministic) :-
		Names = [ip_address('192.0.2.1'),ip_address('2001:DB8::1'),ip_address('::ffff:192.0.2.1')],
		x509::encode_extension(subject_alternative_names(Names), false, SAN),
		Expected = subject_alternative_names([
			ip_address([192,0,2,1]),
			ip_address([32,1,13,184,0,0,0,0,0,0,0,0,0,0,0,1]),
			ip_address([0,0,0,0,0,0,0,0,0,0,255,255,192,0,2,1])
		]),
		x509::decode_extension(SAN, Decoded),
		Decoded == Expected,
		x509::encode_extension(Expected, false, SAN).

	test(x509_extension_ip_authority, deterministic) :-
		Authority = authority_key_identifier(none,[ip_address('::1')],integer(1)),
		x509::encode_extension(Authority, false, Extension),
		x509::decode_extension(Extension, authority_key_identifier(none,[ip_address(Bytes)],integer(1))),
		Bytes == [0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1].

	test(x509_extension_invalid_ipv4, error(domain_error(x509_extension_value,_))) :-
		x509::encode_extension(subject_alternative_names([ip_address('192.0.2.256')]), false, _).

	test(x509_extension_invalid_ipv6, error(domain_error(x509_extension_value,_))) :-
		x509::encode_extension(subject_alternative_names([ip_address('2001::db8::1')]), false, _).

	test(x509_extensions_general_names, deterministic) :-
		round_trip(subject_alternative_names([
			other_name([1,2,3],utf8_string([65])), x400_address([sequence([])]),
			x400_address([sequence([]),sequence([sequence([])])]),
			x400_address([sequence([]),set_of([sequence([])])]),
			x400_address([sequence([]),sequence([sequence([])]),set_of([sequence([])])]),
			edi_party_name(none,utf8_string([65])),
			edi_party_name(utf8_string([66]),printable_string([65]))
		])).

	test(x509_extensions_long_oid, deterministic) :-
		integer::sequence(1, 150, Arcs),
		round_trip(subject_alternative_names([registered_id([2,5| Arcs])])).

	test(x509_extensions_key_ids, deterministic) :-
		encoding(subject_key_identifier([0,255]), 14, [4,2,0,255]),
		encoding(authority_key_identifier([1,2],none,none), 35, [48,4,128,2,1,2]),
		encoding(authority_key_identifier(none,[dns_name([97])],integer(128)), 35, [48,9,161,3,130,1,97,130,2,0,128]).

	test(x509_extensions_default_ca, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,19],false,[48,3,1,1,0]), _).

	test(x509_extensions_length_without_ca, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,19],false,[48,3,2,1,0]), _).

	test(x509_extensions_negative_length, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,19],false,[48,6,1,1,255,2,1,255]), _).

	test(x509_extensions_trailing_data, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,19],false,[48,0,5,0]), _).

	test(x509_extensions_unused_usage, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,15],false,[3,1,0]), _).

	test(x509_extensions_usage_padding, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,15],false,[3,2,0,128]), _).

	test(x509_extensions_unknown_bit, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,15],false,[3,3,6,8,64]), _).

	test(x509_extensions_decipher_without_agreement, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,15],false,[3,3,7,0,128]), _).

	test(x509_extensions_empty_purposes, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,37],false,[48,0]), _).

	test(x509_extensions_non_oid_purpose, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,37],false,[48,2,5,0]), _).

	test(x509_extensions_empty_names, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,17],false,[48,0]), _).

	test(x509_extensions_empty_dns, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,17],false,[48,2,130,0]), _).

	test(x509_extensions_non_ascii, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,17],false,[48,3,130,1,255]), _).

	test(x509_extensions_bad_ip, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,17],false,[48,5,135,3,1,2,3]), _).

	test(x509_extensions_bad_registered_id, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,17],false,[48,3,136,1,128]), _).

	test(x509_extensions_bad_tag, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,17],false,[48,3,137,1,1]), _).

	test(x509_extensions_empty_subject_identifier, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,14],false,[4,0]), _).

	test(x509_extensions_empty_authority, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,35],false,[48,0]), _).

	test(x509_extensions_unpaired_serial, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,35],false,[48,3,130,1,1]), _).

	test(x509_extensions_unpaired_issuer, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,35],false,[48,5,161,3,130,1,97]), _).

	test(x509_extensions_invalid_serial, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,35],false,[48,8,161,3,130,1,97,130,1,0]), _).

	test(x509_extensions_repeated_key, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,35],false,[48,6,128,1,1,128,1,2]), _).

	test(x509_extensions_unsupported, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(unknown(1), true, _).

	test(x509_extensions_false_ca, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(basic_constraints(false,1), true, _).

	test(x509_extensions_repeated_usage, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(key_usage([crl_sign,crl_sign]), true, _).

	test(x509_extensions_unknown_usage, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(key_usage([unrecognized]), true, _).

	test(x509_extensions_encipher_without_agreement, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(key_usage([encipher_only]), true, _).

	test(x509_extensions_bad_purpose, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(extended_key_usage([oid([3,5])]), true, _).

	test(x509_extensions_bad_name, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(subject_alternative_names([directory_name(sequence([]))]), true, _).

	test(x509_extensions_invalid_key_id, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(subject_key_identifier([256]), true, _).

	test(x509_extensions_missing_serial, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(authority_key_identifier([1],[dns_name([97])],none), true, _).

	test(x509_extensions_unknown_oid, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([1,2,3],false,[5,0]), _).

	test(x509_extensions_invalid_flag, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,19],yes,[48,0]), _).

	test(x509_extensions_invalid_byte, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,19],false,[256]), _).

	test(x509_extensions_variable_value, error(instantiation_error)) :-
		x509::encode_extension(key_usage([_]), true, _).

	test(x509_extensions_value_type, error(type_error(compound, bad))) :-
		x509::encode_extension(bad, true, _).

	test(x509_extensions_variable_flag, error(instantiation_error)) :-
		x509::encode_extension(basic_constraints(true,none), _, _).

	test(x509_extensions_flag_type, error(type_error(atom, 1))) :-
		x509::encode_extension(basic_constraints(true,none), 1, _).

	test(x509_extensions_flag_domain, error(domain_error(boolean, yes))) :-
		x509::encode_extension(basic_constraints(true,none), yes, _).

	test(x509_extensions_variable_extension, error(instantiation_error)) :-
		x509::decode_extension(extension([2,5,29,19],true,[48|_]), _).

	test(x509_extensions_extension_type, error(type_error(compound, bad))) :-
		x509::decode_extension(bad, _).

	test(x509_extensions_variable_certificate, error(instantiation_error)) :-
		x509::key_usage(certificate(_, _), _).

	test(x509_extensions_certificate_type, error(type_error(compound, bad))) :-
		x509::basic_constraints(bad, _, _).

	test(x509_extensions_certificate_context, true(Caught == true)) :-
		catch(x509::authority_key_identifier(bad(1), _),
			error(domain_error(x509_certificate,bad(1)),logtalk(authority_key_identifier(bad(1),_),_)), Caught = true).

	% auxiliary predicates

	fixture(Certificate) :-
		^^file_path('test_files/extensions.pem', Path),
		x509::read_certificate(file(Path), Certificate).

	with_extensions(Extensions, certificate(tbs(V,N,A,I,T,S,K,X,Y,Extensions),Signature)) :-
		fixture(certificate(tbs(V,N,A,I,T,S,K,X,Y,_),Signature)).

	reencode([], []).
	reencode([Extension| Extensions], [Encoded| Encodings]) :-
		Extension = extension(_, Critical, _),
		x509::decode_extension(Extension, Value),
		x509::encode_extension(Value, Critical, Encoded),
		reencode(Extensions, Encodings).

	encoding(Value, Number, Bytes) :-
		x509::encode_extension(Value, false, Extension),
		^^assertion(Extension == extension([2,5,29,Number],false,Bytes)),
		x509::decode_extension(Extension, Decoded),
		^^assertion(Decoded == Value).

	round_trip(Value) :-
		x509::encode_extension(Value, false, Extension),
		x509::decode_extension(Extension, Decoded),
		^^assertion(Decoded == Value).

:- end_object.
