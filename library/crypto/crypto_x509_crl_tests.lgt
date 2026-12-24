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


:- object(crypto_x509_crl_tests,
	extends(lgtunit)).

	:- info([
		version is 1:2:4,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'CRL issuance, signature verification, and certificate path revocation tests.'
	]).

	cover(crypto_x509_crl).

	:- uses(crypto, [
		x509_crl_issue/7, x509_crl_sign/4, x509_crl_verify/3,
		x509_crl_verify_signature/2, x509_crl_verify_signature/3, x509_validate_path/4, x509_build_path/6
	]).

	% OpenSSL 4.1.1 fixture. The CA seed is the sequence 1 through 32.
	test(crl_openssl_signature, deterministic) :-
		fixture(CRL, CA, Seed, Start, End),
		x509_crl_verify_signature(CRL, CA),
		ed25519::public_key(Seed, Key),
		x509_crl_verify_signature(CRL, ed25519, Key),
		x509_crl_verify(CRL, CA, Start),
		x509::crl_entries(CRL, Entries),
		x509_crl_issue(CA, Seed, integer(7), Start, End, Entries, Rebuilt),
		^^assertion(Rebuilt == CRL).

	test(crl_time_atoms, deterministic) :-
		fixture(CRL, CA, Seed, _, _),
		x509_crl_verify(CRL, CA, generalized_time('20270101000000Z')),
		x509::crl_entries(CRL, Entries),
		x509_crl_issue(CA, Seed, integer(7), utc_time('261222000000Z'), utc_time('270201000000Z'), Entries, Rebuilt),
		x509::generate_crl(CRL, Bytes),
		x509::generate_crl(Rebuilt, Bytes),
		x509_crl_verify(Rebuilt, CA, utc_time('270101000000Z')).

	test(crl_empty, deterministic) :-
		fixture(_, CA, Seed, Start, End),
		x509_crl_issue(CA, Seed, integer(0), Start, End, [], CRL),
		x509::generate_crl(CRL, DER),
		x509::parse_crl(DER, Parsed),
		x509_crl_verify(Parsed, CA, Start).

	test(crl_zero_unsigned_number, deterministic) :-
		fixture(_, CA, Seed, Start, End),
		x509_crl_issue(CA, Seed, unsigned_integer([0,0]), Start, End, [], CRL),
		Extension = extension([2,5,29,20],false,_),
		once(x509::crl_extension(CRL, Extension)),
		x509::decode_extension(Extension, crl_number(integer(0))),
		x509_crl_verify(CRL, CA, Start).

	test(crl_sign_no_random, true(Caught == true), [condition(\+ secure_random::available)]) :-
		fixture(crl(tbs_crl(V,_,Issuer,T,N,Entries,Extensions),_), _, Seed, _, _),
		Algorithm = sequence([oid([2,16,840,1,101,3,4,3,18])]),
		TBS = tbs_crl(V,Algorithm,Issuer,T,N,Entries,Extensions),
		catch(x509_crl_sign(TBS, mldsa65, Seed, _),
			error(resource_error(secure_random), logtalk(x509_crl_sign(_, _, _, _), _)), Caught = true).

	test(crl_issue_no_random, true(Caught == true), [condition(\+ secure_random::available)]) :-
		fixture(_, Root, Signer, T, N),
		^^file_path('../x509/test_files/mldsa65.csr', Path),
		x509::read_request(file(Path), Request),
		x509::request_subject(Request, Name),
		x509::encode_extension(basic_constraints(true,0), true, BC),
		x509::encode_extension(key_usage([key_cert_sign,crl_sign]), true, KU),
		crypto::x509_issue(Request, Root, Signer, integer(2), validity(T,N), Name, [BC,KU], CA),
		integer::sequence(0, 31, Seed),
		catch(x509_crl_issue(CA, Seed, integer(1), T, N, [], _),
			error(resource_error(secure_random), logtalk(x509_crl_issue(_, _, _, _, _, _, _), _)), Caught = true).

	test(crl_mldsa65, deterministic, [condition(secure_random::available)]) :-
		integer::sequence(0, 31, Seed),
		post_quantum(mldsa65, Seed).

	test(crl_composite, deterministic, [condition(secure_random::available)]) :-
		integer::sequence(0, 63, Seed),
		post_quantum(mldsa65_ed25519, Seed).

	test(crl_expiry, fail) :-
		fixture(CRL, CA, _, _, End),
		x509_crl_verify(CRL, CA, End).

	test(crl_wrong_key, fail) :-
		fixture(_, CA, _, Start, End),
		integer::sequence(0, 31, Seed),
		x509_crl_issue(CA, Seed, integer(1), Start, End, [], _).

	test(crl_mismatched_algorithm, fail) :-
		fixture(crl(TBS,_), _, Seed, _, _),
		x509_crl_sign(TBS, mldsa65, Seed, _).

	test(crl_malformed_signature, fail) :-
		fixture(crl(TBS,_), CA, _, _, _),
		x509_crl_verify_signature(crl(TBS,bit_string(0,[1])), CA).

	test(crl_wrong_issuer, fail) :-
		fixture(crl(tbs_crl(V,A,_,T,N,R,E),_), CA, Seed, T, N),
		name('Different CA', Issuer),
		x509_crl_sign(tbs_crl(V,A,Issuer,T,N,R,E), ed25519, Seed, CRL),
		x509_crl_verify_signature(CRL, CA),
		x509_crl_verify(CRL, CA, T).

	test(crl_wrong_authority, fail) :-
		x509::encode_extension(authority_key_identifier([0],none,none), false, AKI),
		x509::encode_extension(crl_number(integer(1)), false, Number),
		with_extensions([AKI,Number], []).

	test(crl_no_authority, fail) :-
		x509::encode_extension(crl_number(integer(1)), false, Number),
		with_extensions([Number], []).

	test(crl_no_number, fail) :-
		extensions([AKI,_]),
		with_extensions([AKI], []).

	test(crl_malformed_number, fail) :-
		extensions([AKI,_]),
		with_extensions([AKI,extension([2,5,29,20],false,[2,1,255])], []).

	test(crl_unknown_critical, fail) :-
		extensions(E),
		with_extensions([extension([1,2,3],true,[5,0])|E], []).

	test(crl_delta, fail) :-
		extensions(E),
		with_extensions([extension([2,5,29,27],false,[2,1,1])|E], []).

	test(crl_distribution_point, fail) :-
		extensions(E),
		with_extensions([extension([2,5,29,28],false,[48,0])|E], []).

	test(crl_indirect, fail) :-
		with_entry(extension([2,5,29,29],false,[48,0])).

	test(crl_critical_entry, fail) :-
		with_entry(extension([1,2,3],true,[5,0])).

	test(crl_remove, fail) :-
		x509::encode_extension(crl_reason(remove_from_crl), false, Reason),
		with_entry(Reason).

	test(crl_malformed_reason, fail) :-
		with_entry(extension([2,5,29,21],false,[10,1,7])).

	test(crl_invalidity_date, deterministic) :-
		atom_codes('20261101000000Z', Codes),
		x509::encode_extension(invalidity_date(generalized_time(Codes)), false, Date),
		with_entry(Date).

	test(crl_issue_bad_number, error(domain_error(x509_extension_value, crl_number(integer(-1))))) :-
		fixture(_, CA, Seed, T, N),
		x509_crl_issue(CA, Seed, integer(-1), T, N, [], _).

	test(crl_sign_bad_term, true(Caught == true)) :-
		integer::sequence(1, 32, Seed),
		catch(x509_crl_sign(bad(1), ed25519, Seed, _),
			error(domain_error(x509_tbs_crl,bad(1)), logtalk(x509_crl_sign(_,_,_,_), _)), Caught = true).

	test(crl_sign_bad_fields, error(domain_error(x509_tbs_crl, _))) :-
		fixture(crl(tbs_crl(V,A,I,T,N,_,E),_), _, Seed, _, _),
		x509_crl_sign(tbs_crl(V,A,I,T,N,[bad(1)],E), ed25519, Seed, _).

	test(crl_issue_entry_shape, true(Caught == true)) :-
		fixture(_, CA, Seed, T, N),
		catch(x509_crl_issue(CA, Seed, integer(1), T, N, [bogus(1)], _),
			error(domain_error(x509_crl_entry,bogus(1)), logtalk(x509_crl_issue(_,_,_,_,_,_,_), _)), Caught = true).

	test(crl_issue_entry_serial, error(domain_error(x509_serial, integer(0)))) :-
		fixture(_, CA, Seed, T, N),
		x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(0),T,[])], _).

	test(crl_issue_entry_extensions, error(type_error(list(compound), bad(1)))) :-
		fixture(_, CA, Seed, T, N),
		x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(1),T,bad(1))], _).

	test(crl_issue_entry_reason, error(domain_error(x509_extension, _))) :-
		fixture(_, CA, Seed, T, N),
		Bad = extension([2,5,29,21],false,[10,1,7]),
		x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(1),T,[Bad])], _).

	test(crl_issue_malformed_before_unsupported, error(domain_error(x509_extension, extension([2,5,29,21],false,[10,1,7])))) :-
		fixture(_, CA, Seed, T, N),
		x509::encode_extension(crl_reason(remove_from_crl), false, Remove),
		Bad = extension([2,5,29,21],false,[10,1,7]),
		Entries = [revoked(integer(1),T,[Bad]),revoked(integer(2),T,[Remove])],
		x509_crl_issue(CA, Seed, integer(1), T, N, Entries, _).

	test(crl_issue_malformed_after_unsupported, true(Caught == true)) :-
		fixture(_, CA, Seed, T, N),
		x509::encode_extension(crl_reason(remove_from_crl), false, Remove),
		Bad = extension([2,5,29,21],false,[10,1,7]),
		Entries = [revoked(integer(1),T,[Remove]),revoked(integer(2),T,[Bad])],
		catch(x509_crl_issue(CA, Seed, integer(1), T, N, Entries, _),
			error(domain_error(x509_extension,Bad), logtalk(x509_crl_issue(_,_,_,_,_,_,_), _)), Caught = true).

	test(crl_issue_malformed_critical_reason, error(domain_error(x509_extension, extension([2,5,29,21],true,[10,1,7])))) :-
		fixture(_, CA, Seed, T, N),
		Bad = extension([2,5,29,21],true,[10,1,7]),
		x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(1),T,[Bad])], _).

	test(crl_issue_malformed_date_after_reason, error(domain_error(x509_extension, extension([2,5,29,24],false,[5,0])))) :-
		fixture(_, CA, Seed, T, N),
		x509::encode_extension(crl_reason(remove_from_crl), false, Remove),
		Bad = extension([2,5,29,24],false,[5,0]),
		x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(1),T,[Remove,Bad])], _).

	test(crl_issue_unsupported_reason, fail) :-
		fixture(_, CA, Seed, T, N),
		x509::encode_extension(crl_reason(remove_from_crl), false, Remove),
		x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(1),T,[Remove])], _).

	test(crl_issue_critical_reason, fail) :-
		fixture(_, CA, Seed, T, N),
		x509::encode_extension(crl_reason(key_compromise), true, Reason),
		x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(1),T,[Reason])], _).

	test(crl_issue_preserves_entry_extensions, deterministic) :-
		fixture(_, CA, Seed, T, N),
		x509::encode_extension(crl_reason(key_compromise), false, Reason),
		x509::encode_extension(invalidity_date(generalized_time('20261101000000Z')), false, Date),
		Entries = [revoked(integer(1),T,[Reason,Date]),revoked(integer(2),T,[]),revoked(integer(3),T,[extension([1,2,3],false,[5,0])])],
		x509_crl_issue(CA, Seed, integer(1), T, N, Entries, CRL),
		x509::crl_entries(CRL, Restored),
		^^assertion(Restored == Entries),
		x509_crl_verify(CRL, CA, T).

	test(crl_issue_reversed_interval, fail) :-
		fixture(_, CA, Seed, T, N),
		x509_crl_issue(CA, Seed, integer(1), N, T, [], _).

	test(crl_issue_bad_time, error(domain_error(x509_time, utc_time([])))) :-
		fixture(_, CA, Seed, _, N),
		x509_crl_issue(CA, Seed, integer(1), utc_time([]), N, [], _).

	test(crl_issue_outside_ca_validity, fail) :-
		fixture(_, CA, Seed, T, _),
		x509_crl_issue(CA, Seed, integer(1), T, generalized_time('20990101000000Z'), [], _).

	test(crl_issue_bad_next_update, error(domain_error(x509_time, utc_time([])))) :-
		fixture(_, CA, Seed, T, _),
		x509_crl_issue(CA, Seed, integer(1), T, utc_time([]), [], _).

	test(crl_issue_bad_revocation_date, true(Caught == true)) :-
		fixture(_, CA, Seed, T, N),
		catch(x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(1),utc_time([]),[])], _),
			error(domain_error(x509_time,utc_time([])), logtalk(x509_crl_issue(_,_,_,_,_,_,_), _)), Caught = true).

	test(crl_issue_short_key, error(type_error(list(byte,32), [1]))) :-
		fixture(_, CA, _, T, N),
		x509_crl_issue(CA, [1], integer(1), T, N, [], _).

	test(crl_sign_short_key, error(type_error(list(byte,32), [1]))) :-
		fixture(crl(TBS,_), _, _, _, _),
		x509_crl_sign(TBS, ed25519, [1], _).

	test(crl_verify_short_key, error(type_error(list(byte,32), [1]))) :-
		fixture(CRL, _, _, _, _),
		x509_crl_verify_signature(CRL, ed25519, [1]).

	test(crl_sign_algorithm, error(domain_error(signature_algorithm, xwing))) :-
		x509_crl_sign(bad(1), xwing, [], _).

	test(crl_verify_unsupported_algorithm, error(domain_error(signature_algorithm, xwing))) :-
		x509_crl_verify_signature(bad(1), xwing, []).

	test(crl_issue_duplicate_serial, fail) :-
		fixture(_, CA, Seed, T, N),
		R = revoked(integer(1),T,[]),
		x509_crl_issue(CA, Seed, integer(1), T, N, [R,R], _).

	test(crl_issue_unauthorized, fail) :-
		fixture(_, Root, Signer, T, N),
		integer::sequence(2, 33, Seed),
		intermediate(Root, Signer, ed25519, Seed, [key_cert_sign], CA),
		x509_crl_issue(CA, Seed, integer(1), T, N, [], _).

	test(crl_verify_unauthorized, fail) :-
		fixture(crl(tbs_crl(V,A,_,T,N,R,_),_), Root, Signer, T, N),
		integer::sequence(2, 33, Seed),
		intermediate(Root, Signer, ed25519, Seed, [key_cert_sign], CA),
		x509::subject(CA, Name),
		x509::subject_key_identifier(CA, Key),
		x509::encode_extension(authority_key_identifier(Key,none,none), false, AKI),
		x509::encode_extension(crl_number(integer(9)), false, Number),
		x509_crl_sign(tbs_crl(V,A,Name,T,N,R,[AKI,Number]), ed25519, Seed, CRL),
		x509_crl_verify_signature(CRL, CA),
		x509_crl_verify(CRL, CA, T).

	test(crl_path_revoked, deterministic) :-
		fixture(CRL, CA, Seed, T, N),
		leaf(CA, Seed, integer_bytes([2]), Leaf),
		crypto::x509_validate_path([Leaf], [CA], T),
		\+ x509_validate_path([Leaf], [CA], T, [crls([CRL])]),
		\+ x509_validate_path([Leaf], [CA], T, [crls([])]),
		leaf(CA, Seed, integer(3), Other),
		x509_validate_path([Other], [CA], T, [crls([CRL]),key_usage(digital_signature)]),
		\+ x509_validate_path([Other], [CA], N, [crls([CRL])]).

	test(crl_path_tampered, fail) :-
		fixture(crl(tbs_crl(V,A,I,T,N,_,E),Sig), CA, Seed, T, N),
		leaf(CA, Seed, integer(2), Leaf),
		Tampered = crl(tbs_crl(V,A,I,T,N,[],E),Sig),
		x509_validate_path([Leaf], [CA], T, [crls([Tampered])]).

	test(crl_path_overlap, deterministic) :-
		fixture(Revoked, CA, Seed, T, N),
		leaf(CA, Seed, integer(2), Leaf),
		x509_crl_issue(CA, Seed, integer(6), T, N, [], Older),
		x509_crl_issue(CA, Seed, integer(7), T, N, [], Conflict),
		\+ x509_validate_path([Leaf], [CA], T, [crls([Older,Revoked])]),
		\+ x509_validate_path([Leaf], [CA], T, [crls([Revoked,Older])]),
		\+ x509_validate_path([Leaf], [CA], T, [crls([Revoked,Conflict])]),
		x509_crl_issue(CA, Seed, integer(8), T, N, [], Newer),
		x509_validate_path([Leaf], [CA], T, [crls([Revoked,Newer])]).

	test(crl_path_intermediate, deterministic) :-
		fixture(Revoked, Root, Signer, T, N),
		integer::sequence(2, 33, Seed),
		intermediate(Root, Signer, ed25519, Seed, [key_cert_sign,crl_sign], CA),
		leaf(CA, Seed, integer(3), Leaf),
		x509_crl_issue(CA, Seed, integer(1), T, N, [], Direct),
		x509_crl_issue(Root, Signer, integer(6), T, N, [], Top),
		x509_validate_path([Leaf,CA], [Root], T, [crls([Top,Direct])]),
		\+ x509_validate_path([Leaf,CA], [Root], T, [crls([Direct])]),
		\+ x509_validate_path([Leaf,CA], [Root], T, [crls([Top])]),
		\+ x509_validate_path([Leaf,CA], [Root], T, [crls([Direct,Revoked])]).

	test(crl_build_alternative_path, deterministic) :-
		fixture(Revoked, Root, Signer, T, N),
		integer::sequence(2, 33, Seed),
		intermediate(Root, Signer, ed25519, Seed, [key_cert_sign,crl_sign], CA),
		% The same CA key and subject are certified under a new serial number.
		CA = certificate(tbs(V,_,A,I,Validity,S,K,X,Y,E),_),
		crypto::x509_sign(tbs(V,integer(4),A,I,Validity,S,K,X,Y,E), ed25519, Signer, Replacement),
		leaf(CA, Seed, integer(3), Leaf),
		x509_crl_issue(CA, Seed, integer(1), T, N, [], Direct),
		Options = [crls([Direct,Revoked]),key_usage(digital_signature)],
		\+ x509_build_path(Leaf, [CA], [Root], T, _, Options),
		\+ x509_build_path(Leaf, [Replacement], [Root], T, _, [crls([Direct])]),
		x509_build_path(Leaf, [CA,Replacement], [Root], T, Path, Options),
		Path == [Leaf,Replacement],
		x509_validate_path(Path, [Root], T, Options).

	test(crl_option_type, error(domain_error(x509_validation_options, _))) :-
		x509_validate_path([], [], bad(1), [crls([bad])]).

	test(crl_option_duplicate, error(domain_error(x509_validation_options, _))) :-
		x509_validate_path([], [], bad(1), [crls([]),crls([])]).

	test(crl_verify_variable, error(instantiation_error)) :-
		x509_crl_verify(crl(_, _), bad(1), bad(2)).

	test(crl_verify_time, error(domain_error(x509_time, _))) :-
		fixture(CRL, CA, _, _, _),
		x509_crl_verify(CRL, CA, utc_time([])).

	test(crl_verify_algorithm, error(type_error(atom, 3))) :-
		x509_crl_verify_signature(bad(1), 3, []).

	test(crl_sign_partial_key, error(instantiation_error)) :-
		x509_crl_sign(bad(1), ed25519, [1|_], _).

	test(crl_issue_byte, error(domain_error(byte, 256))) :-
		x509_crl_issue(bad(1), [256], integer(1), bad(2), bad(3), [], _).

	test(crl_issue_partial_entry, error(instantiation_error)) :-
		x509_crl_issue(bad(1), [], integer(1), bad(2), bad(3), [revoked(_,_,_)], _).

	test(crl_issue_entry_type, error(type_error(compound, bad))) :-
		x509_crl_issue(bad(1), [], integer(1), bad(2), bad(3), [bad], _).

	% auxiliary predicates

	fixture(CRL, CA, Seed, Start, End) :-
		^^file_path('../x509/test_files/ed25519.crl', File),
		x509::read_crl(file(File), CRL),
		^^file_path('test_files/crl_ca.pem', CAFile),
		x509::read_certificate(file(CAFile), CA),
		integer::sequence(1, 32, Seed),
		x509::crl_updates(CRL, Start, End).

	extensions(Extensions) :-
		fixture(crl(tbs_crl(_,_,_,_,_,_,Extensions),_), _, _, _, _).

	with_entry(Extension) :-
		extensions(Extensions),
		fixture(_, _, _, Start, _),
		with_extensions(Extensions, [revoked(integer(2),Start,[Extension])]).

	with_extensions(Extensions, Entries) :-
		fixture(crl(tbs_crl(V,A,I,T,N,_,_),_), CA, Seed, T, N),
		x509_crl_sign(tbs_crl(V,A,I,T,N,Entries,Extensions), ed25519, Seed, CRL),
		x509_crl_verify_signature(CRL, CA),
		x509_crl_verify(CRL, CA, T).

	post_quantum(Algorithm, Seed) :-
		fixture(_, Root, Signer, T, N),
		intermediate(Root, Signer, Algorithm, Seed, [key_cert_sign,crl_sign], CA),
		x509_crl_issue(CA, Seed, integer(1), T, N, [revoked(integer(3),T,[])], CRL),
		x509::write_crl(atom(PEM), CRL),
		x509::read_crl(atom(PEM), Parsed),
		x509_crl_verify(Parsed, CA, T).

	intermediate(Root, Signer, Algorithm, Seed, Usages, CA) :-
		name('Intermediate', Name),
		crypto::pkcs10_create(Algorithm, Seed, Name, [], Request),
		x509::encode_extension(basic_constraints(true,0), true, BC),
		x509::encode_extension(key_usage(Usages), true, KU),
		x509::validity(Root, Start, End),
		crypto::x509_issue(Request, Root, Signer, integer(2), validity(Start,End), Name, [BC,KU], CA).

	leaf(CA, Seed, Serial, Leaf) :-
		^^file_path('../x509/test_files/ed25519.csr', File),
		x509::read_request(file(File), Request),
		name('example.org', Name),
		x509::encode_extension(key_usage([digital_signature]), true, KU),
		x509::validity(CA, Start, End),
		crypto::x509_issue(Request, CA, Seed, Serial, validity(Start,End), Name, [KU], Leaf).

	name(Atom, sequence([set_of([sequence([oid([2,5,4,3]),utf8_string(Codes)])])])) :-
		atom_codes(Atom, Codes).

:- end_object.
