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


:- object(crypto_x509_issuance_tests,
	extends(lgtunit)).

	:- info([
		version is 1:1:3,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Tests for X.509 certificate issuance from PKCS #10 requests.'
	]).

	cover(crypto_x509_issuance).

	:- uses(crypto, [
		x509_issue/8, x509_validate_path/4
	]).

	% The OpenSSL request also contains unstructuredName. Only the
	% extensions approved here and the two key identifiers are issued.
	test(x509_issue_ed25519, deterministic) :-
		fixture(Request, CA, Seed, Validity, Subject),
		server_extensions(Approved),
		x509_issue(Request, CA, Seed, integer(2), Validity, Subject, Approved, Certificate),
		x509::write_certificate(atom(PEM), Certificate),
		x509::read_certificate(atom(PEM), Leaf),
		^^assertion(Leaf == Certificate),
		x509::subject(CA, Issuer),
		Leaf = certificate(tbs(v3,integer(2),_,Issuer,Validity,Subject,_,none,none,[_,_| Approved]),_),
		x509::request_subject_public_key_info(Request, Expected),
		x509::subject_public_key_info(Leaf, Actual),
		^^assertion(Actual == Expected),
		% First 20 bytes of the SHA-256 digest of the Ed25519 public key.
		x509::subject_key_identifier(Leaf, ID),
		^^assertion(ID == [86,71,90,167,84,99,71,76,2,133,223,93,191,43,202,183,61,166,81,53]),
		x509::authority_key_identifier(Leaf, authority_key_identifier([1,2,3],none,none)),
		Validity = validity(Start,End),
		Options = [key_usage(digital_signature),extended_key_usage(server_auth)],
		x509_validate_path([Leaf], [CA], Start, Options),
		x509_validate_path([Leaf], [CA], End, Options).

	test(x509_issue_atom_inputs, deterministic) :-
		fixture(Request, CA, Seed, Validity, Subject),
		server_extensions(Approved),
		x509_issue(Request, CA, Seed, integer(2), Validity, Subject, Approved, Expected),
		Name = sequence([set_of([sequence([oid([2,5,4,3]),utf8_string('example.org')])])]),
		Interval = validity(utc_time('260101000000Z'),utc_time('300101000000Z')),
		x509_issue(Request, CA, Seed, integer(2), Interval, Name, Approved, Certificate),
		x509::generate(Certificate, Bytes),
		x509::parse(Bytes, Decoded),
		Decoded == Expected,
		x509_validate_path([Decoded], [CA], generalized_time('20270101000000Z'), [identity(dns_name('example.org'))]).

	test(x509_issue_no_implicit_extensions, deterministic) :-
		fixture(Request, CA, Seed, V, Name),
		x509_issue(Request, CA, Seed, integer(2), V, Name, [], Leaf),
		\+ x509::subject_alternative_names(Leaf, _),
		\+ x509::key_usage(Leaf, _),
		\+ x509::extended_key_usage(Leaf, _),
		crypto::x509_verify_signature(Leaf, CA).

	test(x509_issue_requested_ca, deterministic) :-
		fixture(_, CA, Seed, V, Name),
		ca_extensions(0, Privileges),
		integer::sequence(0, 31, Applicant),
		crypto::pkcs10_create(ed25519, Applicant, Name, [extension_request(Privileges)], Request),
		x509::encode_extension(key_usage([digital_signature]), true, Usage),
		x509_issue(Request, CA, Seed, integer(2), V, Name, [Usage], Leaf),
		\+ x509::basic_constraints(Leaf, _, _),
		x509::key_usage(Leaf, [digital_signature]).

	test(x509_issue_derived_authority_id, deterministic) :-
		request(Request, Name),
		ca_extensions(0, Extensions),
		root(Extensions, CA, Seed, V),
		x509_issue(Request, CA, Seed, integer(2), V, Name, [], Leaf),
		x509::authority_key_identifier(Leaf, authority_key_identifier(ID,none,none)),
		^^assertion(ID == [101,182,6,115,214,237,136,75,240,28,44,34,45,130,173,160,116,15,41,172]).

	test(x509_issue_empty_subject, deterministic) :-
		fixture(_, CA, Seed, V, _),
		integer::sequence(0, 31, Applicant),
		crypto::pkcs10_create(ed25519, Applicant, sequence([]), [], Request),
		\+ x509_issue(Request, CA, Seed, integer(2), V, sequence([]), [], _),
		x509::encode_extension(subject_alternative_names([dns_name([97])]), true, SAN),
		x509_issue(Request, CA, Seed, integer(2), V, sequence([]), [SAN], Leaf),
		x509::subject(Leaf, sequence([])).

	% Issue intermediate and leaf certificates with different signature
	% algorithms. The CA's own signature algorithm is Ed25519 in both cases.
	test(x509_issue_mldsa65, deterministic, [condition(secure_random::available)]) :-
		^^file_path('../x509/test_files/mldsa65.csr', Path),
		x509::read_request(file(Path), Request),
		integer::sequence(0, 31, Seed),
		mixed_chain(Request, mldsa65, Seed).

	test(x509_issue_no_random, true(Caught == true), [condition(\+ secure_random::available)]) :-
		^^file_path('../x509/test_files/mldsa65.csr', Path),
		x509::read_request(file(Path), Request),
		integer::sequence(0, 31, Seed),
		catch(mixed_chain(Request, mldsa65, Seed),
			error(resource_error(secure_random), logtalk(x509_issue(_, _, Seed, integer(3), _, _, _, _), _)), Caught = true).

	test(x509_issue_composite, deterministic, [condition(secure_random::available)]) :-
		integer::sequence(0, 63, Seed),
		name('Composite CA', Name),
		crypto::pkcs10_create(mldsa65_ed25519, Seed, Name, [], Request),
		mixed_chain(Request, mldsa65_ed25519, Seed).

	test(x509_issue_tampered, fail) :-
		fixture(request(Info,Alg,bit_string(0,[B|Bytes])), CA, Seed, V, Name),
		Other is (B+1) mod 256,
		x509_issue(request(Info,Alg,bit_string(0,[Other|Bytes])), CA, Seed, integer(2), V, Name, [], _).

	test(x509_issue_wrong_name, fail) :-
		fixture(Request, CA, Seed, V, _),
		name('unapproved.org', Name),
		x509_issue(Request, CA, Seed, integer(2), V, Name, [], _).

	test(x509_issue_wrong_key, fail) :-
		fixture(Request, CA, _, V, Name),
		integer::sequence(0, 31, Other),
		x509_issue(Request, CA, Other, integer(2), V, Name, [], _).

	test(x509_issue_short_key, error(type_error(list(byte,32), [1]))) :-
		fixture(Request, CA, _, V, Name),
		x509_issue(Request, CA, [1], integer(2), V, Name, [], _).

	test(x509_issue_key_before_request_verification, true(Caught == true)) :-
		fixture(_, CA, _, V, Name),
		catch(x509_issue(bad(1), CA, [1], integer(2), V, Name, [], _),
			error(type_error(list(byte,32),[1]), logtalk(x509_issue(_,_,_,_,_,_,_,_), _)), Caught = true).

	test(x509_issue_not_ca, fail) :-
		with_issuer([], []).

	test(x509_issue_noncritical_ca, fail) :-
		x509::encode_extension(basic_constraints(true,none), false, BC),
		with_issuer([BC], []).

	test(x509_issue_ca_usage, fail) :-
		x509::encode_extension(basic_constraints(true,none), true, BC),
		x509::encode_extension(key_usage([digital_signature]), true, KU),
		with_issuer([BC,KU], []).

	test(x509_issue_issuer_unknown_critical, fail) :-
		ca_extensions(1, Extensions),
		with_issuer([extension([1,2,3],true,[5,0])| Extensions], []).

	test(x509_issue_ca_limit, fail) :-
		ca_extensions(0, Extensions),
		with_issuer(Extensions, Extensions).

	test(x509_issue_ca_without_usage, fail) :-
		x509::encode_extension(basic_constraints(true,none), true, BC),
		issue([BC]).

	test(x509_issue_non_ca_signing, fail) :-
		x509::encode_extension(key_usage([key_cert_sign]), true, KU),
		issue([KU]).

	test(x509_issue_wrong_usage, fail) :-
		x509::encode_extension(key_usage([key_encipherment]), true, KU),
		issue([KU]).

	test(x509_issue_incompatible_purpose, fail) :-
		x509::encode_extension(key_usage([non_repudiation]), true, KU),
		x509::encode_extension(extended_key_usage([server_auth]), false, EKU),
		issue([KU,EKU]).

	test(x509_issue_issuer_purposes, deterministic) :-
		ca_extensions(0, Base),
		x509::encode_extension(extended_key_usage([client_auth]), true, Allowed),
		x509::encode_extension(extended_key_usage([server_auth]), false, Other),
		with_issuer([Allowed| Base], [Allowed]),
		\+ with_issuer([Allowed| Base], [Other]),
		\+ with_issuer([Allowed| Base], []).

	test(x509_issue_invalid_name, error(domain_error(x509_name, bogus(1)))) :-
		fixture(Request, CA, Seed, V, _),
		x509_issue(Request, CA, Seed, integer(2), V, bogus(1), [], _).

	test(x509_issue_extension_shape, error(domain_error(x509_extensions, [bogus(1)]))) :-
		issue([bogus(1)]).

	test(x509_issue_negative_serial, true(Caught == true)) :-
		fixture(Request, CA, Seed, V, Name),
		catch(x509_issue(Request, CA, Seed, integer(-1), V, Name, [], _),
			error(domain_error(x509_serial,integer(-1)), logtalk(x509_issue(_,_,_,_,_,_,_,_), _)), Caught = true).

	test(x509_issue_bad_extension, error(domain_error(x509_extension, extension([2,5,29,15],false,[255])))) :-
		issue([extension([2,5,29,15],false,[255])]).

	test(x509_issue_malformed_before_unsupported, error(domain_error(x509_extension, extension([2,5,29,15],false,[255])))) :-
		issue([extension([2,5,29,15],false,[255]),extension([1,2,3],true,[5,0])]).

	test(x509_issue_malformed_after_unsupported, true(Caught == true)) :-
		Bad = extension([2,5,29,15],false,[255]),
		catch(issue([extension([1,2,3],true,[5,0]),Bad]),
			error(domain_error(x509_extension,Bad), logtalk(x509_issue(_,_,_,_,_,_,_,_), _)), Caught = true).

	test(x509_issue_malformed_after_disallowed_criticality, error(domain_error(x509_extension, extension([2,5,29,15],false,[255])))) :-
		x509::encode_extension(subject_key_identifier([1]), true, Critical),
		issue([Critical,extension([2,5,29,15],false,[255])]).

	test(x509_issue_critical_unknown, fail) :-
		issue([extension([1,2,3],true,[5,0])]).

	test(x509_issue_preserves_noncritical_unknown, deterministic) :-
		fixture(Request, CA, Seed, V, Name),
		x509::encode_extension(key_usage([digital_signature]), true, Usage),
		Unknown = extension([1,2,3],false,[5,0]),
		x509_issue(Request, CA, Seed, integer(2), V, Name, [Unknown,Usage], Certificate),
		Certificate = certificate(tbs(_,_,_,_,_,_,_,_,_,[_,_,Unknown,Usage]),_),
		crypto::x509_verify_signature(Certificate, CA).

	test(x509_issue_duplicate_extension, error(domain_error(x509_extensions, [_,_]))) :-
		x509::encode_extension(key_usage([digital_signature]), true, KU),
		issue([KU,KU]).

	test(x509_issue_override_aki, fail) :-
		x509::encode_extension(authority_key_identifier([9],none,none), false, AKI),
		issue([AKI]).

	test(x509_issue_override_ski, fail) :-
		x509::encode_extension(subject_key_identifier([9]), false, SKI),
		issue([SKI]).

	test(x509_issue_serial_zero, error(domain_error(x509_serial, integer(0)))) :-
		fixture(Request, CA, Seed, V, Name),
		x509_issue(Request, CA, Seed, integer(0), V, Name, [], _).

	test(x509_issue_serial_collision, fail) :-
		fixture(Request, CA, Seed, V, Name),
		x509_issue(Request, CA, Seed, integer_bytes([1]), V, Name, [], _).

	test(x509_issue_validity, deterministic) :-
		fixture(Request, CA, Seed, validity(Start,End), Name),
		atom_codes('251231235959Z', Before),
		atom_codes('300101000001Z', After),
		\+ x509_issue(Request, CA, Seed, integer(2), validity(utc_time(Before),End), Name, [], _),
		\+ x509_issue(Request, CA, Seed, integer(2), validity(Start,utc_time(After)), Name, [], _),
		\+ x509_issue(Request, CA, Seed, integer(2), validity(End,Start), Name, [], _).

	test(x509_issue_invalid_start, error(domain_error(x509_time, utc_time([])))) :-
		fixture(Request, CA, Seed, validity(_,End), Name),
		x509_issue(Request, CA, Seed, integer(2), validity(utc_time([]),End), Name, [], _).

	test(x509_issue_invalid_end, true(Caught == true)) :-
		fixture(Request, CA, Seed, validity(Start,_), Name),
		catch(x509_issue(Request, CA, Seed, integer(2), validity(Start,utc_time([])), Name, [], _),
			error(domain_error(x509_time,utc_time([])), logtalk(x509_issue(_,_,_,_,_,_,_,_), _)), Caught = true).

	test(x509_issue_time_type, error(type_error(compound, bad))) :-
		x509_issue(bad(1), bad(2), [], integer(2), validity(bad,bad), sequence([]), [], _).

	test(x509_issue_validity_term, error(domain_error(x509_validity, bad(3)))) :-
		x509_issue(bad(1), bad(2), [], integer(2), bad(3), sequence([]), [], _).

	test(x509_issue_nonground_request, error(instantiation_error)) :-
		x509_issue(request(_,_,_), _, _, _, _, _, _, _).

	test(x509_issue_issuer_type, error(type_error(compound, bad))) :-
		x509_issue(bad(1), bad, [], _, _, _, _, _).

	test(x509_issue_partial_key, error(instantiation_error)) :-
		x509_issue(bad(1), bad(2), [1|_], _, _, _, _, _).

	test(x509_issue_key_byte, error(domain_error(byte, 256))) :-
		x509_issue(bad(1), bad(2), [256], _, _, _, _, _).

	test(x509_issue_serial_type, error(type_error(compound, 2))) :-
		x509_issue(bad(1), bad(2), [], 2, _, _, _, _).

	test(x509_issue_nonground_validity, error(instantiation_error)) :-
		x509_issue(bad(1), bad(2), [], integer(2), validity(_,end), sequence([]), [], _).

	test(x509_issue_nonground_subject, error(instantiation_error)) :-
		x509_issue(bad(1), bad(2), [], integer(2), bad(3), sequence([_]), [], _).

	test(x509_issue_extension_type, error(type_error(compound, bad))) :-
		x509_issue(bad(1), bad(2), [], integer(2), bad(3), sequence([]), [bad], _).

	test(x509_issue_partial_extensions, error(instantiation_error)) :-
		x509_issue(bad(1), bad(2), [], integer(2), bad(3), sequence([]), [extension(_,true,[])], _).

	% Auxiliary predicates

	mixed_chain(Request, Algorithm, Seed) :-
		fixture(LeafRequest, Root, RootKey, V, LeafName),
		x509::request_subject(Request, Name),
		ca_extensions(0, Extensions),
		x509_issue(Request, Root, RootKey, integer(2), V, Name, Extensions, CA),
		crypto::x509_public_key(CA, Algorithm, _),
		server_extensions(Approved),
		x509_issue(LeafRequest, CA, Seed, integer(3), V, LeafName, Approved, Leaf),
		x509::subject_key_identifier(CA, ID),
		x509::authority_key_identifier(Leaf, authority_key_identifier(ID,none,none)),
		V = validity(Start,_),
		x509_validate_path([Leaf,CA], [Root], Start, [key_usage(digital_signature),extended_key_usage(server_auth)]).

	issue(Extensions) :-
		fixture(Request, CA, Seed, V, Name),
		x509_issue(Request, CA, Seed, integer(2), V, Name, Extensions, _).

	with_issuer(Parent, Approved) :-
		request(Request, Name),
		root(Parent, CA, Seed, V),
		x509_issue(Request, CA, Seed, integer(2), V, Name, Approved, _).

	fixture(Request, CA, Seed, V, Name) :-
		request(Request, Name),
		ca_extensions(1, Extensions),
		x509::encode_extension(subject_key_identifier([1,2,3]), false, SKI),
		root([SKI| Extensions], CA, Seed, V).

	request(Request, Name) :-
		^^file_path('../x509/test_files/ed25519.csr', Path),
		x509::read_request(file(Path), Request),
		name('example.org', Name).

	name(Atom, sequence([set_of([sequence([oid([2,5,4,3]),utf8_string(Codes)])])])) :-
		atom_codes(Atom, Codes).

	server_extensions([SAN,KU,EKU]) :-
		atom_codes('example.org', DNS),
		x509::encode_extension(subject_alternative_names([dns_name(DNS)]), false, SAN),
		x509::encode_extension(key_usage([digital_signature]), true, KU),
		x509::encode_extension(extended_key_usage([server_auth]), false, EKU).

	ca_extensions(Limit, [BC,KU]) :-
		x509::encode_extension(basic_constraints(true,Limit), true, BC),
		x509::encode_extension(key_usage([key_cert_sign]), true, KU).

	root(Extensions, CA, Seed, V) :-
		integer::sequence(1, 32, Seed),
		ed25519::public_key(Seed, Key),
		crypto::public_key_der(ed25519, Key, DER),
		der::parse(DER, SPKI),
		SPKI = sequence([Algorithm,_]),
		name('Test CA', Name),
		atom_codes('260101000000Z', First),
		atom_codes('300101000000Z', Last),
		V = validity(utc_time(First),utc_time(Last)),
		TBS = tbs(v3,integer(1),Algorithm,Name,V,Name,SPKI,none,none,Extensions),
		crypto::x509_sign(TBS, ed25519, Seed, CA).

:- end_object.
