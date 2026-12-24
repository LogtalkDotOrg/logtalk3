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
		version is 1:4:0,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Unit tests for X.509 certificate encodings and field access.'
	]).

	cover(x509).

	cleanup :-
		^^clean_file('test_output.pem').

	% independent Ed25519 certificate generated with OpenSSL 4.1.1

	test(x509_der_round_trip, deterministic(Encoded == Bytes)) :-
		fixture(Bytes),
		x509::parse(Bytes, Certificate),
		x509::generate(Certificate, Encoded).

	test(x509_pem_round_trip, deterministic(Text == Expected)) :-
		ed25519(Expected),
		x509::read_certificate(atom(Expected), Certificate),
		x509::write_certificate(atom(Text), Certificate).

	test(x509_names, deterministic) :-
		certificate(Certificate),
		x509::subject(Certificate, Subject),
		x509::issuer(Certificate, Issuer),
		atom_codes('Example', Codes),
		^^assertion(Subject == sequence([set_of([sequence([oid([2,5,4,3]),utf8_string(Codes)])])])),
		^^assertion(Issuer == Subject).

	test(x509_version_serial, deterministic) :-
		certificate(Certificate),
		x509::version(Certificate, Version),
		^^assertion(Version == v3),
		x509::serial_number(Certificate, Serial),
		der::generate(Serial, Data),
		^^assertion(Data == [2,12,17,34,51,68,85,102,119,136,153,170,187,204]).

	test(x509_validity, deterministic) :-
		certificate(Certificate),
		x509::validity(Certificate, Start, End),
		atom_codes('260101000000Z', First),
		atom_codes('20510101000000Z', Last),
		^^assertion(Start == utc_time(First)),
		^^assertion(End == generalized_time(Last)).

	test(x509_serial_type, deterministic) :-
		type::valid(x509_serial, integer(1)),
		type::valid(x509_serial, unsigned_integer([0,128])),
		\+ type::valid(x509_serial, integer(0)),
		\+ type::valid(x509_serial, integer_bytes([255])).

	test(x509_name_type, deterministic) :-
		type::valid(x509_name, sequence([])),
		type::valid(x509_name, sequence([set_of([sequence([oid([2,5,4,3]),utf8_string('Example')])])])),
		\+ type::valid(x509_name, sequence([integer(1)])),
		\+ type::valid(x509_name, sequence([set_of([sequence([oid([9,0]),null])])])).

	test(x509_extensions_type, deterministic) :-
		Extension = extension([1,2,3],false,[5,0]),
		type::valid(x509_extensions, []),
		type::valid(x509_extensions, [Extension]),
		\+ type::valid(x509_extensions, [Extension,Extension]),
		\+ type::valid(x509_extensions, [extension([1,2,3],false,[256])]).

	test(x509_check_time, deterministic) :-
		x509::check_time(utc_time('260101000000Z')),
		atom_codes('20500228000000Z', Codes),
		x509::check_time(generalized_time(Codes)).

	test(x509_check_time_partial, error(instantiation_error)) :-
		x509::check_time(utc_time(_)).

	test(x509_check_time_type, error(type_error(compound, bad))) :-
		x509::check_time(bad).

	test(x509_check_time_invalid_date, error(domain_error(x509_time, utc_time('260229000000Z')))) :-
		x509::check_time(utc_time('260229000000Z')).

	test(x509_check_time_fraction, error(domain_error(x509_time, generalized_time('20270101000000.1Z')))) :-
		x509::check_time(generalized_time('20270101000000.1Z')).

	test(x509_bound_certificate_sink, fail) :-
		certificate(Certificate),
		x509::write_certificate(atom(wrong), Certificate).

	test(x509_valid_at_endpoints, deterministic) :-
		certificate(Certificate),
		x509::validity(Certificate, First, Last),
		x509::valid_at(Certificate, First),
		x509::valid_at(Certificate, Last),
		atom_codes('20260101000000Z', Codes),
		x509::valid_at(Certificate, generalized_time(Codes)).

	test(x509_time_and_name_atoms, deterministic) :-
		fixture(Bytes),
		x509::parse(Bytes, certificate(tbs(V,N,A,_,_,_,K,X,Y,E), Signature)),
		Name = sequence([set_of([sequence([oid([2,5,4,3]),utf8_string('Example')])])]),
		Validity = validity(utc_time('260101000000Z'),generalized_time('20510101000000Z')),
		Certificate = certificate(tbs(V,N,A,Name,Validity,Name,K,X,Y,E), Signature),
		x509::generate(Certificate, Bytes),
		x509::valid_at(Certificate, utc_time('260101000000Z')),
		x509::valid_at(Certificate, generalized_time('20510101000000Z')),
		\+ x509::valid_at(Certificate, utc_time('500101000000Z')).

	test(x509_bad_atom_time, error(domain_error(x509_time,generalized_time('20260229000000Z')))) :-
		certificate(Certificate),
		x509::valid_at(Certificate, generalized_time('20260229000000Z')).

	test(x509_valid_at_century, deterministic) :-
		sample(v1, none, none, [], Certificate),
		atom_codes('500101000000Z', First),
		atom_codes('491231235959Z', Last),
		x509::valid_at(Certificate, utc_time(First)),
		x509::valid_at(Certificate, utc_time(Last)),
		atom_codes('20500101000000Z', Next),
		\+ x509::valid_at(Certificate, generalized_time(Next)).

	test(x509_valid_at_before, fail) :-
		certificate(Certificate),
		atom_codes('251231235959Z', Codes),
		x509::valid_at(Certificate, utc_time(Codes)).

	test(x509_valid_at_bad_time, error(domain_error(x509_time, _))) :-
		certificate(Certificate),
		atom_codes('20260229000000Z', Codes),
		x509::valid_at(Certificate, generalized_time(Codes)).

	test(x509_valid_at_partial_time, error(instantiation_error)) :-
		x509::valid_at(bad(1), utc_time(_)).

	test(x509_valid_at_time_type, error(type_error(compound, bad))) :-
		x509::valid_at(bad(1), bad).

	test(x509_spki, deterministic(Bytes == Expected)) :-
		certificate(Certificate),
		x509::subject_public_key_info(Certificate, Bytes),
		base64::parse(atom('MCowBQYDK2VwAyEAA6EHv/POEL4dcN0Y50vAmWfk1jCbpQ1fHdyGZBJVMbg='), Expected).

	test(x509_signature, deterministic) :-
		certificate(Certificate),
		x509::signature(Certificate, Algorithm, Signature),
		^^assertion(Algorithm == sequence([oid([1,3,101,112])])),
		fixture(Bytes),
		list::drop(203, Bytes, Expected),
		^^assertion(Signature == bit_string(0,Expected)).

	test(x509_signed_bytes, deterministic(Signed == Expected)) :-
		fixture(Bytes),
		x509::parse(Bytes, Certificate),
		x509::tbs_certificate(Certificate, Signed),
		% OpenSSL asn1parse gives offset 4, header length 3, content length 186.
		list::drop(4, Bytes, Rest),
		list::take(189, Rest, Expected).

	test(x509_generate_tbs, deterministic(Bytes == Signed)) :-
		certificate(Certificate),
		Certificate = certificate(TBS, _),
		x509::generate_tbs(TBS, Bytes),
		x509::tbs_certificate(Certificate, Signed).

	test(x509_generate_tbs_variable, error(instantiation_error)) :-
		x509::generate_tbs(tbs(_), _).

	test(x509_generate_tbs_type, error(type_error(compound, bad))) :-
		x509::generate_tbs(bad, _).

	test(x509_generate_tbs_invalid, error(domain_error(x509_tbs_certificate, _))) :-
		sample(v1, none, none, [extension([1,2,3],true,[5,0])], certificate(TBS,_)),
		x509::generate_tbs(TBS, _).

	test(x509_extensions, deterministic) :-
		certificate(Certificate),
		findall(OID-Critical, x509::extension(Certificate, OID, extension(Critical,_)), Pairs),
		^^assertion(Pairs == [[2,5,29,19]-true,[2,5,29,17]-false]),
		findall(Extension, x509::extension(Certificate, [2,5,29,19], Extension), Values),
		^^assertion(Values == [extension(true,[48,0])]).

	test(x509_no_extension, fail) :-
		certificate(Certificate),
		x509::extension(Certificate, [1,2,3], _).

	test(x509_extension_terms, deterministic) :-
		certificate(Certificate),
		findall(Extension, x509::extension(Certificate, Extension), Extensions),
		Extensions = [Basic,extension([2,5,29,17],false,_)],
		Basic = extension([2,5,29,19],true,[48,0]),
		x509::decode_extension(Basic, basic_constraints(false,none)).

	test(x509_extension_absent, fail) :-
		certificate(Certificate),
		x509::extension(Certificate, extension([1,2,3],_,_)).

	test(x509_extension_invalid_certificate, error(domain_error(x509_certificate,bad(1)))) :-
		x509::extension(bad(1), _).

	% ML-DSA-65 certificate generated with OpenSSL 4.1.1; the offsets and
	% lengths below include the DER headers reported by openssl asn1parse

	test(x509_mldsa65, deterministic) :-
		^^file_path('test_files/mldsa65.pem', Path),
		pem::parse(file(Path), 'CERTIFICATE', Bytes),
		x509::read_certificate(file(Path), Certificate),
		x509::generate(Certificate, Encoding),
		^^assertion(Encoding == Bytes),
		x509::signature(Certificate, Algorithm, bit_string(0,Signature)),
		^^assertion(Algorithm == sequence([oid([2,16,840,1,101,3,4,3,18])])),
		list::drop(2113, Bytes, ExpectedSignature),
		^^assertion(Signature == ExpectedSignature),
		x509::subject_public_key_info(Certificate, SPKI),
		list::drop(103, Bytes, FromKey),
		list::take(1974, FromKey, ExpectedKey),
		^^assertion(SPKI == ExpectedKey),
		x509::tbs_certificate(Certificate, Signed),
		list::drop(4, Bytes, FromTBS),
		list::take(2091, FromTBS, ExpectedSigned),
		^^assertion(Signed == ExpectedSigned).

	% synthetic structures exercise the schema independently of signatures

	test(x509_v1, deterministic) :-
		sample(v1, none, none, [], Certificate),
		round_trip(Certificate),
		x509::generate(Certificate, Bytes),
		der::parse(Bytes, sequence([sequence([First| _]), _, _])),
		^^assertion(First == integer(42)).

	test(x509_v2_unique_ids, deterministic) :-
		sample(v2, bit_string(3,[248]), bit_string(0,[0,1]), [], Certificate),
		round_trip(Certificate).

	test(x509_v3_subject_id, deterministic) :-
		sample(v3, none, bit_string(4,[16]), [extension([1,2,3], true, [5,0])], Certificate),
		round_trip(Certificate).

	test(x509_empty_subject_san, deterministic) :-
		sample(v3, none, none, [extension([2,5,29,17], true, [48,3,130,1,97])], Sample),
		Sample = certificate(tbs(V,N,A,I,T,_,K,X,Y,E),S),
		round_trip(certificate(tbs(V,N,A,I,T,sequence([]),K,X,Y,E),S)).

	test(x509_pem_bundle, deterministic(Parsed == Certificates)) :-
		certificate(First),
		sample(v1, none, none, [], Second),
		Certificates = [First,Second,First],
		x509::write_certificates(codes(Codes), Certificates),
		x509::read_certificates(codes(Codes), Parsed).

	test(x509_file, deterministic(Parsed == Certificate)) :-
		^^file_path('test_output.pem', Path),
		certificate(Certificate),
		x509::write_certificate(file(Path), Certificate),
		x509::read_certificate(file(Path), Parsed).

	test(x509_stream, deterministic(Parsed == [Certificate])) :-
		^^file_path('test_output.pem', Path),
		certificate(Certificate),
		open(Path, write, Output),
		x509::write_certificates(stream(Output), [Certificate]),
		close(Output),
		open(Path, read, Input),
		x509::read_certificates(stream(Input), Parsed),
		close(Input).

	test(x509_validate_before_open, deterministic) :-
		^^file_path('test_output.pem', Path),
		certificate(Certificate),
		x509::write_certificate(file(Path), Certificate),
		catch(x509::write_certificates(file(Path), [Certificate,bad(1)]), error(domain_error(x509_certificate,bad(1)),_), Caught = true),
		^^assertion(Caught == true),
		x509::read_certificate(file(Path), Parsed),
		^^assertion(Parsed == Certificate).

	test(x509_trailing_bytes, error(domain_error(x509_byte_sequence, _))) :-
		fixture(Bytes),
		list::append(Bytes, [0], Trailing),
		x509::parse(Trailing, _).

	test(x509_truncated, error(domain_error(x509_byte_sequence, _))) :-
		x509::parse([48,3,2,1], _).

	test(x509_empty_sequence, error(domain_error(x509_byte_sequence, _))) :-
		x509::parse([48,0], _).

	test(x509_signature_mismatch, error(domain_error(x509_byte_sequence, _))) :-
		parts(Fields, _, Signature),
		invalid(Fields, sequence([oid([1,3,101,112]),null]), Signature).

	test(x509_explicit_v1, error(domain_error(x509_byte_sequence, _))) :-
		parts([_| Fields], Algorithm, Signature),
		invalid([tagged(context,0,constructed([integer(0)]))| Fields], Algorithm, Signature).

	test(x509_unknown_version, error(domain_error(x509_byte_sequence, _))) :-
		parts([_| Fields], Algorithm, Signature),
		invalid([tagged(context,0,constructed([integer(3)]))| Fields], Algorithm, Signature).

	test(x509_v1_extensions, error(domain_error(x509_byte_sequence, _))) :-
		parts([_| Fields], Algorithm, Signature),
		invalid(Fields, Algorithm, Signature).

	test(x509_v2_extensions, error(domain_error(x509_byte_sequence, _))) :-
		parts([_| Fields], Algorithm, Signature),
		invalid([tagged(context,0,constructed([integer(1)]))| Fields], Algorithm, Signature).

	test(x509_zero_serial, error(domain_error(x509_byte_sequence, _))) :-
		bad_serial(integer(0)).

	test(x509_negative_serial, error(domain_error(x509_byte_sequence, _))) :-
		bad_serial(integer(-1)).

	test(x509_long_serial, error(domain_error(x509_byte_sequence, _))) :-
		integer::sequence(1, 21, Bytes),
		bad_serial(unsigned_integer(Bytes)).

	test(x509_empty_issuer, error(domain_error(x509_byte_sequence, _))) :-
		parts([V,N,A,_| Rest], Algorithm, Signature),
		invalid([V,N,A,sequence([])| Rest], Algorithm, Signature).

	test(x509_empty_rdn, error(domain_error(x509_byte_sequence, _))) :-
		parts([V,N,A,_| Rest], Algorithm, Signature),
		invalid([V,N,A,sequence([set_of([])])| Rest], Algorithm, Signature).

	test(x509_empty_subject_noncritical_san, error(domain_error(x509_byte_sequence, _))) :-
		parts([V,N,A,I,T,_| Rest], Algorithm, Signature),
		invalid([V,N,A,I,T,sequence([])| Rest], Algorithm, Signature).

	test(x509_reversed_dates, error(domain_error(x509_byte_sequence, _))) :-
		parts([V,N,A,I,sequence([Start,End])| Rest], Algorithm, Signature),
		invalid([V,N,A,I,sequence([End,Start])| Rest], Algorithm, Signature).

	test(x509_fractional_seconds, error(domain_error(x509_byte_sequence, _))) :-
		parts([V,N,A,I,sequence([Start,_])| Rest], Algorithm, Signature),
		atom_codes('20510101000000.1Z', Codes),
		invalid([V,N,A,I,sequence([Start,generalized_time(Codes)])| Rest], Algorithm, Signature).

	test(x509_invalid_spki, error(domain_error(x509_byte_sequence, _))) :-
		parts([V,N,A,I,T,S,_| Rest], Algorithm, Signature),
		invalid([V,N,A,I,T,S,sequence([A,octet_string([1])])| Rest], Algorithm, Signature).

	test(x509_empty_extensions, error(domain_error(x509_byte_sequence, _))) :-
		bad_extensions([]).

	test(x509_duplicate_extensions, error(domain_error(x509_byte_sequence, _))) :-
		OID = oid([1,2,3]),
		bad_extensions([sequence([OID,octet_string([5,0])]),sequence([OID,boolean(true),octet_string([5,0])])]).

	test(x509_explicit_false, error(domain_error(x509_byte_sequence, _))) :-
		bad_extensions([sequence([oid([1,2,3]),boolean(false),octet_string([5,0])])]).

	test(x509_bad_implicit_bits, error(domain_error(x509_byte_sequence, _))) :-
		parts([V,N,A,I,T,S,K,_], Algorithm, Signature),
		invalid([V,N,A,I,T,S,K,tagged(context,1,primitive([3,1]))], Algorithm, Signature).

	test(x509_wrong_label, error(domain_error(x509_pem_label, 'PUBLIC KEY'))) :-
		fixture(Bytes),
		pem::generate(atom(Text), 'PUBLIC KEY', Bytes),
		x509::read_certificate(atom(Text), _).

	test(x509_mixed_bundle, error(domain_error(x509_pem_label, 'PRIVATE KEY'))) :-
		ed25519(Text),
		atom_concat(Text, '-----BEGIN PRIVATE KEY-----\nAQ==\n-----END PRIVATE KEY-----\n', Mixed),
		x509::read_certificates(atom(Mixed), _).

	test(x509_single_rejects_bundle, error(representation_error(pem))) :-
		ed25519(Text),
		atom_concat(Text, Text, Bundle),
		x509::read_certificate(atom(Bundle), _).

	test(x509_pem_payload, error(domain_error(x509_byte_sequence, [48,0]))) :-
		x509::read_certificate(atom('-----BEGIN CERTIFICATE-----\nMAA=\n-----END CERTIFICATE-----\n'), _).

	test(x509_invalid_base64, error(representation_error(base64))) :-
		x509::read_certificate(atom('-----BEGIN CERTIFICATE-----\n!!!!\n-----END CERTIFICATE-----\n'), _).

	test(x509_partial_bytes, error(instantiation_error)) :-
		x509::parse([48| _], _).

	test(x509_variable_byte, error(instantiation_error)) :-
		x509::parse([48,_], _).

	test(x509_bytes_type, error(type_error(list(byte), bad))) :-
		x509::parse(bad, _).

	test(x509_byte_type, error(type_error(integer, bad))) :-
		x509::parse([bad], _).

	test(x509_byte_range, error(domain_error(byte, 256))) :-
		x509::parse([256], _).

	test(x509_nonground, error(instantiation_error)) :-
		x509::generate(certificate(_, _), _).

	test(x509_certificate_type, error(type_error(compound, bad))) :-
		x509::subject(bad, _).

	test(x509_malformed_certificate, error(domain_error(x509_certificate, bad(1)))) :-
		x509::issuer(bad(1), _).

	test(x509_invalid_version, error(domain_error(x509_certificate, _))) :-
		sample(v1, bit_string(0,[1]), none, [], Certificate),
		x509::generate(Certificate, _).

	test(x509_invalid_generated_bits, error(domain_error(x509_certificate, _))) :-
		sample(v3, none, none, [], certificate(TBS,_)),
		x509::generate(certificate(TBS,bit_string(1,[1])), _).

	test(x509_invalid_signature_bits, error(domain_error(x509_certificate, _))) :-
		sample(v3, none, none, [], certificate(TBS,_)),
		x509::tbs_certificate(certificate(TBS,bit_string(1,[1])), _).

	test(x509_invalid_nested_oid, error(domain_error(x509_certificate, _))) :-
		sample(v3, none, none, [extension([5,1],false,[5,0])], Certificate),
		x509::subject(Certificate, _).

	test(x509_empty_bundle, error(domain_error(x509_certificates, []))) :-
		x509::write_certificates(atom(_), []).

	test(x509_partial_bundle, error(instantiation_error)) :-
		x509::write_certificates(atom(_), [bad(_)]).

	test(x509_bundle_type, error(type_error(compound, bad))) :-
		x509::write_certificates(atom(_), [bad]).

	test(x509_source_context, true(Caught == true)) :-
		catch(x509::read_certificate(file(_), _), error(instantiation_error, logtalk(read_certificate(file(_), _), _)), Caught = true).

	test(x509_sink_context, true(Caught == true)) :-
		certificate(Certificate),
		catch(x509::write_certificates(file(_), [Certificate]), error(instantiation_error, logtalk(write_certificates(file(_), _), _)), Caught = true).

	% auxiliary predicates

	ed25519('-----BEGIN CERTIFICATE-----\nMIIBBzCBuqADAgECAgwRIjNEVWZ3iJmqu8wwBQYDK2VwMBIxEDAOBgNVBAMMB0V4\nYW1wbGUwIBcNMjYwMTAxMDAwMDAwWhgPMjA1MTAxMDEwMDAwMDBaMBIxEDAOBgNV\nBAMMB0V4YW1wbGUwKjAFBgMrZXADIQADoQe/884Qvh1w3RjnS8CZZ+TWMJulDV8d\n3IZkElUxuKMoMCYwDAYDVR0TAQH/BAIwADAWBgNVHREEDzANggtleGFtcGxlLm9y\nZzAFBgMrZXADQQACAYIaKyOD5ocYtkskssCGryHh0pFzrF+dYvKngJELZSxmrgR1\ngaVwCanPGqsXTOmkC3ztMz5tavbPs4WisTkF\n-----END CERTIFICATE-----\n').

	fixture(Bytes) :-
		ed25519(Text),
		pem::parse(atom(Text), 'CERTIFICATE', Bytes).

	certificate(Certificate) :-
		ed25519(Text),
		x509::read_certificate(atom(Text), Certificate).

	parts(Fields, Algorithm, Signature) :-
		fixture(Bytes),
		der::parse(Bytes, sequence([sequence(Fields),Algorithm,Signature])).

	invalid(Fields, Algorithm, Signature) :-
		der::generate(sequence([sequence(Fields),Algorithm,Signature]), Bytes),
		x509::parse(Bytes, _).

	bad_serial(Serial) :-
		parts([Version,_| Rest], Algorithm, Signature),
		invalid([Version,Serial| Rest], Algorithm, Signature).

	bad_extensions(Extensions) :-
		parts([V,N,A,I,T,S,K,_], Algorithm, Signature),
		invalid([V,N,A,I,T,S,K,tagged(context,3,constructed([sequence(Extensions)]))], Algorithm, Signature).

	sample(Version, IssuerID, SubjectID, Extensions, certificate(TBS, bit_string(0,[42]))) :-
		Algorithm = sequence([oid([1,2,3]),null]),
		Name = sequence([set_of([sequence([oid([2,5,4,3]),utf8_string([65])])])]),
		atom_codes('500101000000Z', First),
		atom_codes('491231235959Z', Last),
		SPKI = sequence([Algorithm,bit_string(0,[1,2])]),
		TBS = tbs(Version,integer(42),Algorithm,Name,validity(utc_time(First),utc_time(Last)),Name,SPKI,IssuerID,SubjectID,Extensions).

	round_trip(Certificate) :-
		x509::generate(Certificate, Bytes),
		x509::parse(Bytes, Parsed),
		^^assertion(Parsed == Certificate).

:- end_object.
