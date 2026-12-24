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


:- object(x509_crl_tests,
	extends(lgtunit)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'X.509 certificate revocation list syntax and lookup tests.'
	]).

	cover(x509_crl).

	cleanup :-
		^^clean_file('test_crl.pem').

	% OpenSSL 4.1.1 fixture; the TBSCertList starts at offset 3
	test(crl_openssl, deterministic) :-
		fixture(CRL),
		bytes(Bytes),
		x509::generate_crl(CRL, Output),
		^^assertion(Output == Bytes),
		list::drop(3, Bytes, Rest),
		list::take(148, Rest, Expected),
		x509::tbs_crl(CRL, Signed),
		^^assertion(Signed == Expected),
		CRL = crl(TBS,_),
		x509::generate_tbs_crl(TBS, Rebuilt),
		^^assertion(Rebuilt == Expected),
		x509::crl_signature(CRL, Algorithm, Signature),
		^^assertion(Algorithm == sequence([oid([1,3,101,112])])),
		list::drop(161, Bytes, Raw),
		^^assertion(Signature == bit_string(0,Raw)).

	test(crl_pem, deterministic) :-
		bytes(Bytes),
		x509::parse_crl(Bytes, CRL),
		^^file_path('test_crl.pem', File),
		x509::write_crl(file(File), CRL),
		x509::read_crl(file(File), Parsed),
		^^assertion(Parsed == CRL).

	test(crl_fields, deterministic) :-
		fixture(CRL),
		x509::crl_version(CRL, v2),
		x509::crl_issuer(CRL, Name),
		atom_codes('Test CA', CN),
		^^assertion(Name == sequence([set_of([sequence([oid([2,5,4,3]),utf8_string(CN)])])])),
		once(x509::crl_extension(CRL, [2,5,29,20], extension(false,Number))),
		x509::decode_extension(extension([2,5,29,20],false,Number), crl_number(integer(7))),
		x509::crl_entries(CRL, [revoked(integer(2),Date,[Reason])]),
		x509::crl_entry(CRL, integer_bytes([2]), Date, [Reason]),
		x509::decode_extension(Reason, crl_reason(key_compromise)),
		\+ x509::crl_entry(CRL, integer(3), _, _).

	test(crl_extension_terms, deterministic) :-
		fixture(CRL),
		CRL = crl(tbs_crl(_,_,_,_,_,_,Expected),_),
		findall(Extension, x509::crl_extension(CRL, Extension), Extensions),
		^^assertion(Extensions == Expected),
		Number = extension([2,5,29,20],false,_),
		once(x509::crl_extension(CRL, Number)),
		x509::decode_extension(Number, crl_number(integer(7))).

	test(crl_extension_absent, fail) :-
		fixture(CRL),
		x509::crl_extension(CRL, extension([1,2,3],_,_)).

	test(crl_extension_invalid_crl, error(domain_error(x509_crl,bad(1)))) :-
		x509::crl_extension(bad(1), _).

	test(crl_interval, deterministic) :-
		fixture(CRL),
		x509::crl_updates(CRL, First, Last),
		x509::crl_valid_at(CRL, First),
		atom_codes('20270131235959Z', Before),
		x509::crl_valid_at(CRL, generalized_time(Before)),
		\+ x509::crl_valid_at(CRL, Last),
		atom_codes('261221235959Z', Early),
		\+ x509::crl_valid_at(CRL, utc_time(Early)).

	test(crl_v1_empty, deterministic) :-
		fixture(crl(tbs_crl(_,A,I,T,_,_,_),Sig)),
		CRL = crl(tbs_crl(v1,A,I,T,none,[],[]),Sig),
		x509::generate_crl(CRL, Bytes),
		der::parse(Bytes, sequence([sequence([A,I,T]),A,Sig])),
		x509::parse_crl(Bytes, Parsed),
		^^assertion(Parsed == CRL),
		\+ x509::crl_valid_at(CRL, T).

	test(crl_multiple_entries, deterministic) :-
		fixture(crl(tbs_crl(_,A,I,T,N,[Entry],E),Sig)),
		atom_codes('20260101000000Z', Codes),
		x509::encode_extension(invalidity_date(generalized_time(Codes)), false, Invalid),
		Serial = integer_bytes([1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20]),
		Entries = [revoked(Serial,T,[Invalid]),Entry,revoked(integer(1),T,[])],
		x509::generate_crl(crl(tbs_crl(v2,A,I,T,N,Entries,E),Sig), Bytes),
		x509::parse_crl(Bytes, Parsed),
		x509::crl_entry(Parsed, Serial, T, [Invalid]),
		x509::decode_extension(Invalid, invalidity_date(generalized_time(Codes))),
		x509::crl_entry(Parsed, integer(1), T, []).

	test(crl_reasons, deterministic) :-
		reasons([unspecified,key_compromise,ca_compromise,affiliation_changed,superseded,
			cessation_of_operation,certificate_hold,remove_from_crl,privilege_withdrawn,aa_compromise]).

	test(crl_number_zero, deterministic) :-
		x509::encode_extension(crl_number(integer(0)), false, E),
		x509::encode_extension(crl_number(integer_bytes([0])), false, E),
		x509::encode_extension(crl_number(unsigned_integer([0])), false, E),
		x509::encode_extension(crl_number(unsigned_integer([0,0])), false, E),
		x509::decode_extension(E, crl_number(integer(0))).

	test(crl_number_nonminimal_signed, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(crl_number(integer_bytes([0,0])), false, _).

	test(crl_number_overlong, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(crl_number(unsigned_integer([128,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0])), false, _).

	test(crl_invalid_reason, error(domain_error(x509_extension, _))) :-
		x509::decode_extension(extension([2,5,29,21],false,[10,1,7]), _).

	test(crl_number_negative, error(domain_error(x509_extension_value, _))) :-
		x509::encode_extension(crl_number(integer(-1)), false, _).

	test(crl_trailing, error(domain_error(x509_crl_byte_sequence, _))) :-
		bytes(Bytes),
		list::append(Bytes, [0], Bad),
		x509::parse_crl(Bad, _).

	test(crl_mismatched_algorithms, error(domain_error(x509_crl_byte_sequence, _))) :-
		bytes(Bytes),
		der::parse(Bytes, sequence([TBS,_,Sig])),
		parse_fields(TBS, sequence([oid([1,2,3])]), Sig).

	test(crl_explicit_v1, error(domain_error(x509_crl_byte_sequence, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,_,_),Sig)),
		parse_fields(sequence([integer(0),A,I,T,N]), A, Sig).

	test(crl_present_empty_entries, error(domain_error(x509_crl_byte_sequence, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,_,_),Sig)),
		parse_fields(sequence([integer(1),A,I,T,N,sequence([])]), A, Sig).

	test(crl_v1_extensions, error(domain_error(x509_crl, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,_,E),Sig)),
		x509::generate_crl(crl(tbs_crl(v1,A,I,T,N,[],E),Sig), _).

	test(crl_v1_entry_extensions, error(domain_error(x509_tbs_crl, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,R,_),_)),
		x509::generate_tbs_crl(tbs_crl(v1,A,I,T,N,R,[]), _).

	test(crl_duplicate_serial, error(domain_error(x509_tbs_crl, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,[Entry],E),_)),
		x509::generate_tbs_crl(tbs_crl(v2,A,I,T,N,[Entry,revoked(integer_bytes([2]),T,[])],E), _).

	test(crl_bad_serial, error(domain_error(x509_tbs_crl, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,_,E),_)),
		x509::generate_tbs_crl(tbs_crl(v2,A,I,T,N,[revoked(integer(0),T,[])],E), _).

	test(crl_future_entry, error(domain_error(x509_tbs_crl, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,_,E),_)),
		x509::generate_tbs_crl(tbs_crl(v2,A,I,T,N,[revoked(integer(2),N,[])],E), _).

	test(crl_reversed_dates, error(domain_error(x509_tbs_crl, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,_,E),_)),
		x509::generate_tbs_crl(tbs_crl(v2,A,I,N,T,[],E), _).

	test(crl_duplicate_extension, error(domain_error(x509_tbs_crl, _))) :-
		fixture(crl(tbs_crl(_,A,I,T,N,_,[E|_]),_)),
		x509::generate_tbs_crl(tbs_crl(v2,A,I,T,N,[],[E,E]), _).

	test(crl_wrong_label, error(domain_error(x509_pem_label, 'CERTIFICATE'))) :-
		pem::generate(atom(Text), 'CERTIFICATE', [1]),
		x509::read_crl(atom(Text), _).

	test(crl_bad_source, error(type_error(atom, 42))) :-
		x509::read_crl(file(42), _).

	test(crl_bad_sink, error(type_error(atom, 42))) :-
		fixture(CRL),
		x509::write_crl(file(42), CRL).

	test(crl_bad_time, error(domain_error(x509_time, _))) :-
		fixture(CRL),
		x509::crl_valid_at(CRL, utc_time([])).

	test(crl_partial_bytes, error(instantiation_error)) :-
		x509::parse_crl([48|_], _).

	test(crl_bad_byte, error(domain_error(byte, 256))) :-
		x509::parse_crl([256], _).

	test(crl_partial_term, error(instantiation_error)) :-
		x509::tbs_crl(crl(_, _), _).

	test(crl_lookup_serial, error(domain_error(x509_serial, _))) :-
		fixture(CRL),
		x509::crl_entry(CRL, integer(0), _, _).

	% auxiliary predicates

	fixture(CRL) :-
		^^file_path('test_files/ed25519.crl', File),
		x509::read_crl(file(File), CRL).

	bytes(Bytes) :-
		^^file_path('test_files/ed25519.crl', File),
		pem::parse(file(File), 'X509 CRL', Bytes).

	parse_fields(TBS, Algorithm, Signature) :-
		der::generate(sequence([TBS,Algorithm,Signature]), Bytes),
		x509::parse_crl(Bytes, _).

	reasons([]).
	reasons([Reason| Rest]) :-
		x509::encode_extension(crl_reason(Reason), false, Extension),
		x509::decode_extension(Extension, crl_reason(Decoded)),
		^^assertion(Decoded == Reason),
		reasons(Rest).

:- end_object.
