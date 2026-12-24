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


:- object(crypto_x509_validation_tests,
	extends(lgtunit)).

	:- info([
		version is 1:4:2,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Tests for X.509 peer identities and certification paths with explicit CA trust anchors.'
	]).

	cover(crypto_x509_validation).

	:- uses(crypto, [
		x509_verify_identity/2, x509_validate_path/3, x509_validate_path/4,
		x509_build_path/5, x509_build_path/6
	]).

	% The OpenSSL fixture has DNS, IPv4, IPv6, email, URI, and registered ID entries.
	test(x509_identity_openssl, deterministic) :-
		^^file_path('../x509/test_files/extensions.pem', File),
		x509::read_certificate(file(File), Certificate),
		x509_verify_identity(Certificate, dns_name('ExAmPlE.ORG')),
		\+ x509_verify_identity(Certificate, ip_address('192.0.2.2')),
		x509_verify_identity(Certificate, ip_address('192.0.2.1')),
		x509_verify_identity(Certificate, ip_address('2001:db8::1')),
		x509_verify_identity(Certificate, ip_address('2001:0DB8:0000:0000:0000:0000:0000:0001')),
		\+ x509_verify_identity(Certificate, ip_address('2001:db8::2')),
		\+ x509_verify_identity(Certificate, ip_address('::ffff:192.0.2.1')).

	test(x509_identity_invalid_ip_atom, error(domain_error(x509_identity,ip_address('fe80::1%1')))) :-
		x509_verify_identity(bad(1), ip_address('fe80::1%1')).

	test(x509_identity_ip_atom_requires_ip_entry, fail) :-
		leaf([subject_alternative_names([dns_name('192.0.2.1')])], Leaf),
		x509_verify_identity(Leaf, ip_address('192.0.2.1')).

	test(x509_identity_and_time_atoms, deterministic) :-
		fixture([Leaf,CA], Root),
		x509_verify_identity(Leaf, dns_name('ExAmPle.ORG')),
		Options = [identity(dns_name('example.org')),extended_key_usage(server_auth)],
		x509_build_path(Leaf, [CA], [Root], generalized_time('20270101000000Z'), Path, Options),
		Path == [Leaf,CA],
		x509_validate_path(Path, [Root], utc_time('270101000000Z'), Options),
		\+ x509_verify_identity(Leaf, dns_name('other.org')),
		\+ x509_validate_path(Path, [Root], utc_time('270101000000Z'), [identity(dns_name('other.org'))]).

	test(x509_identity_atom_error, error(domain_error(x509_identity,dns_name('*.example.org')))) :-
		x509_verify_identity(bad(1), dns_name('*.example.org')).

	test(x509_identity_atom_ip_literal, error(domain_error(x509_identity,dns_name('192.0.2.1')))) :-
		x509_verify_identity(bad(1), dns_name('192.0.2.1')).

	test(x509_path_bad_time_atom, error(domain_error(x509_time,generalized_time('20270101000000.1Z')))) :-
		fixture(Path, Root),
		x509_validate_path(Path, [Root], generalized_time('20270101000000.1Z')).

	test(x509_identity_multiple_names, deterministic) :-
		leaf([subject_alternative_names([dns_name(a),dns_name('API-1.Example'),dns_name('api-1.example')])], Leaf),
		x509_verify_identity(Leaf, dns_name('api-1.example')).

	test(x509_identity_no_common_name, fail) :-
		leaf([], Leaf),
		x509_verify_identity(Leaf, dns_name('C')).

	test(x509_identity_no_wildcard, fail) :-
		leaf([subject_alternative_names([dns_name('*.example.org')])], Leaf),
		x509_verify_identity(Leaf, dns_name('api.example.org')).

	test(x509_identity_malformed_certificate, fail) :-
		x509_verify_identity(bad(1), dns_name(a)).

	test(x509_identity_malformed_extension, fail) :-
		leaf([extension([2,5,29,17],false,[5,0])], Leaf),
		x509_verify_identity(Leaf, dns_name(a)).

	test(x509_identity_partial_certificate, error(instantiation_error)) :-
		x509_verify_identity(certificate(_, _), dns_name(a)).

	test(x509_identity_partial_name, error(instantiation_error)) :-
		x509_verify_identity(bad(1), dns_name(_)).

	test(x509_identity_certificate_type, error(type_error(compound,bad))) :-
		x509_verify_identity(bad, dns_name(a)).

	test(x509_identity_name_type, error(type_error(compound,bad))) :-
		x509_verify_identity(bad(1), bad).

	test(x509_identity_unsupported, error(domain_error(x509_identity,uri([97])))) :-
		x509_verify_identity(bad(1), uri([97])).

	test(x509_identity_dns_codes, error(domain_error(x509_identity,dns_name([97])))) :-
		x509_verify_identity(bad(1), dns_name([97])).

	test(x509_identity_ip_bytes, error(domain_error(x509_identity,ip_address([192,0,2,1])))) :-
		x509_verify_identity(bad(1), ip_address([192,0,2,1])).

	test(x509_identity_dns_invalid, deterministic) :-
		forall(
			list::member(Atom, ['','-a','a-','a..b','a.','.a','a_b','*.example','192.0.2.1']),
			(	catch(x509_verify_identity(bad(1), dns_name(Atom)), error(domain_error(x509_identity,dns_name(Atom)),_), Caught = true),
				Caught == true
			)
		).

	test(x509_identity_dns_label_too_long, error(domain_error(x509_identity,dns_name(Name)))) :-
		Name = 'abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijkl',
		x509_verify_identity(bad(1), dns_name(Name)).

	test(x509_identity_dns_name_too_long, error(domain_error(x509_identity,dns_name(Name)))) :-
		atom_codes('abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijk', Label),
		list::append([Label,[46],Label,[46],Label,[46],Label], Codes),
		atom_codes(Name, Codes),
		x509_verify_identity(bad(1), dns_name(Name)).

	% OpenSSL 4.1.1 -x509_strict -purpose sslserver. An Ed25519 root
	% signs the ML-DSA-65 intermediate which signs the Ed25519 leaf.
	test(x509_path_openssl, deterministic) :-
		fixture(Path, Root),
		instant(Time),
		x509_validate_path(Path, [Root], Time, [extended_key_usage(server_auth),identity(dns_name('EXAMPLE.org')),key_usage(digital_signature)]).

	test(x509_path_wrong_identity, fail) :-
		fixture(Path, Root),
		instant(Time),
		x509_validate_path(Path, [Root], Time, [identity(dns_name('www.example.org'))]).

	test(x509_path_ip_identity, deterministic) :-
		IP = ip_address('192.0.2.1'),
		with_options([critical(subject_alternative_names([IP]))], [identity(IP)]).

	test(x509_path_ip_atom, deterministic) :-
		root(none, Root),
		leaf([subject_alternative_names([ip_address('2001:db8::1')])], Leaf),
		instant(Time),
		Options = [identity(ip_address('2001:DB8:0:0:0:0:0:1'))],
		x509_build_path(Leaf, [], [Root], Time, Path, Options),
		x509_validate_path(Path, [Root], Time, [identity(ip_address('2001:db8::1'))]),
		\+ x509_validate_path(Path, [Root], Time, [identity(ip_address('2001:db8::2'))]).

	test(x509_path_bad_ip_atom, error(domain_error(x509_validation_options,_))) :-
		x509_validate_path([], [], bad(1), [identity(ip_address('192.0.02.1'))]).

	test(x509_path_identity_leaf_only, fail) :-
		IP = ip_address('192.0.2.1'),
		issue(1, 65, 65, 0, 0, [critical(basic_constraints(true,none)),subject_alternative_names([IP])], Root),
		leaf([], Leaf),
		instant(Time),
		x509_validate_path([Leaf], [Root], Time, [identity(IP)]).

	test(x509_path_identity_requires_trust, fail) :-
		IP = ip_address('192.0.2.1'),
		leaf([subject_alternative_names([IP])], Leaf),
		x509_verify_identity(Leaf, IP),
		instant(Time),
		x509_validate_path([Leaf], [], Time, [identity(IP)]).

	test(x509_path_dns_codes, error(domain_error(x509_validation_options,[identity(dns_name([97]))]))) :-
		x509_validate_path([], [], bad(1), [identity(dns_name([97]))]).

	test(x509_build_ip_bytes, error(domain_error(x509_validation_options,[identity(ip_address([192,0,2,1]))]))) :-
		x509_build_path(bad(1), [], [], bad(1), _, [identity(ip_address([192,0,2,1]))]).

	test(x509_path_duplicate_identity, error(domain_error(x509_validation_options,_))) :-
		x509_validate_path([], [], bad(1), [identity(dns_name(a)),identity(ip_address('192.0.2.1'))]).

	test(x509_path_openssl_wrong_purpose, fail) :-
		fixture(Path, Root),
		instant(Time),
		x509_validate_path(Path, [Root], Time, [extended_key_usage(client_auth)]).

	test(x509_path_order, fail) :-
		fixture([Leaf,CA], Root),
		validate([CA,Leaf], [Root]).

	test(x509_path_missing_issuer, fail) :-
		fixture([Leaf,_], Root),
		validate([Leaf], [Root]).

	test(x509_path_untrusted_root_in_bundle, fail) :-
		fixture([Leaf,CA], Root),
		root(none, Other),
		validate([Leaf,CA,Root], [Other]).

	test(x509_path_empty, fail) :-
		root(none, Root),
		validate([], [Root]).

	test(x509_path_no_anchor, fail) :-
		leaf([], Leaf),
		validate([Leaf], []).

	test(x509_path_no_implicit_trust, fail) :-
		leaf([], Leaf),
		validate([Leaf], [Leaf]).

	test(x509_path_alternative_anchors, deterministic) :-
		leaf([], Leaf),
		root(none, Root),
		issue(4, 65, 65, 1, 1, [critical(basic_constraints(true,none))], Other),
		validate([Leaf], [bad(1),Other,Root,Root]).

	test(x509_path_wrong_issuer_name, fail) :-
		root(none, Root),
		issue(3, 66, 67, 2, 0, [], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_wrong_signing_key, fail) :-
		root(none, Root),
		issue(3, 65, 67, 2, 1, [], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_modified_intermediate, fail) :-
		root(none, Root),
		issue(2, 65, 66, 1, 0, [critical(basic_constraints(true,0))], certificate(TBS,bit_string(0,[B|Bs]))),
		Bad is (B+1) mod 256,
		issue(3, 66, 67, 2, 1, [], Leaf),
		validate([Leaf,certificate(TBS,bit_string(0,[Bad|Bs]))], [Root]).

	test(x509_path_repeat, fail) :-
		root(none, Root),
		issue(2, 65, 65, 0, 0, [critical(basic_constraints(true,none))], CA),
		leaf([], Leaf),
		validate([Leaf,CA,CA], [Root]).

	test(x509_path_anchor_repeated, fail) :-
		root(none, Root),
		leaf([], Leaf),
		validate([Leaf,Root], [Root]).

	test(x509_path_leaf_ca, fail) :-
		root(none, Root),
		leaf([critical(basic_constraints(true,none))], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_leaf_key_cert_sign, fail) :-
		root(none, Root),
		leaf([critical(key_usage([key_cert_sign]))], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_intermediate_required_ca, fail) :-
		via_intermediate(none, []).

	test(x509_path_intermediate_ca_false, fail) :-
		via_intermediate(none, [critical(basic_constraints(false,none))]).

	test(x509_path_noncritical_ca, fail) :-
		via_intermediate(none, [basic_constraints(true,none)]).

	test(x509_path_intermediate_usage, fail) :-
		via_intermediate(none, [critical(basic_constraints(true,none)),key_usage([digital_signature])]).

	test(x509_path_inconsistent_issuer_usage, fail) :-
		via_intermediate(none, [critical(basic_constraints(true,none)),key_usage([key_cert_sign,key_agreement])]).

	test(x509_path_anchor_not_ca, fail) :-
		issue(1, 65, 65, 0, 0, [], Root),
		leaf([], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_length_at_limit, deterministic) :-
		via_intermediate(1, [critical(basic_constraints(true,0))]).

	test(x509_path_length_over_limit, fail) :-
		via_intermediate(0, [critical(basic_constraints(true,none))]).

	test(x509_path_nested_length, fail) :-
		root(none, Root),
		issue(2, 65, 66, 1, 0, [critical(basic_constraints(true,0))], First),
		issue(3, 66, 67, 2, 1, [critical(basic_constraints(true,0))], Second),
		issue(4, 67, 68, 3, 2, [], Leaf),
		validate([Leaf,Second,First], [Root]).

	test(x509_path_self_issued_rollover, deterministic) :-
		root(0, Root),
		issue(2, 65, 65, 1, 0, [critical(basic_constraints(true,0))], Rollover),
		issue(3, 65, 67, 2, 1, [], Leaf),
		validate([Leaf,Rollover], [Root]).

	test(x509_path_validity_boundaries, deterministic) :-
		root(0, Root),
		leaf([], Leaf),
		x509::validity(Leaf, First, Last),
		x509_validate_path([Leaf], [Root], First),
		x509_validate_path([Leaf], [Root], Last).

	test(x509_path_not_yet_valid, fail) :-
		fixture(Path, Root),
		atom_codes('260228235959Z', Codes),
		x509_validate_path(Path, [Root], utc_time(Codes)).

	test(x509_path_expired, fail) :-
		fixture(Path, Root),
		atom_codes('20500101000001Z', Codes),
		x509_validate_path(Path, [Root], generalized_time(Codes)).

	test(x509_path_expired_anchor, fail) :-
		root(none, Root0),
		expire(Root0, Root),
		leaf([], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_expired_intermediate, fail) :-
		root(none, Root),
		issue(2, 65, 66, 1, 0, [critical(basic_constraints(true,0))], CA0),
		expire(CA0, CA),
		issue(3, 66, 67, 2, 1, [], Leaf),
		validate([Leaf,CA], [Root]).

	test(x509_path_unknown_noncritical, deterministic) :-
		root(0, Root),
		leaf([extension([1,2,3],false,[5,0])], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_unknown_critical, fail) :-
		root(0, Root),
		leaf([extension([1,2,3],true,[5,0])], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_intermediate_critical, fail) :-
		via_intermediate(none, [critical(basic_constraints(true,none)),extension([1,2,3],true,[5,0])]).

	test(x509_path_unsupported_constraints, fail) :-
		via_intermediate(none, [critical(basic_constraints(true,none)),extension([2,5,29,30],false,[48,0])]).

	test(x509_path_malformed_noncritical, fail) :-
		root(0, Root),
		leaf([extension([2,5,29,15],false,[255])], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_supported_critical_names, deterministic) :-
		root(0, Root),
		leaf([critical(subject_alternative_names([dns_name([97])]))], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_unhandled_critical_name, fail) :-
		root(0, Root),
		leaf([critical(subject_alternative_names([other_name([1,2,3],null)]))], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_authority_key_mismatch, fail) :-
		issue(1, 65, 65, 0, 0, [critical(basic_constraints(true,none)),subject_key_identifier([1])], Root),
		leaf([authority_key_identifier([2],none,none)], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_authority_serial_mismatch, fail) :-
		root(none, Root),
		name(65, Name),
		leaf([authority_key_identifier(none,[directory_name(Name)],integer(99))], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_authority_name_mismatch, fail) :-
		root(none, Root),
		name(66, Name),
		leaf([authority_key_identifier(none,[directory_name(Name)],integer(1))], Leaf),
		validate([Leaf], [Root]).

	test(x509_path_usage_required, fail) :-
		with_options([], [key_usage(digital_signature)]).

	test(x509_path_usage_mismatch, fail) :-
		with_options([key_usage([non_repudiation])], [key_usage(digital_signature)]).

	test(x509_path_eku_required, fail) :-
		with_options([], [extended_key_usage(client_auth)]).

	test(x509_path_eku_any, deterministic) :-
		with_options([extended_key_usage([any_extended_key_usage])], [extended_key_usage(code_signing)]).

	test(x509_path_signature_purposes, deterministic) :-
		root(0, Root),
		leaf([key_usage([non_repudiation]),critical(extended_key_usage([email_protection,time_stamping,ocsp_signing]))], Leaf),
		instant(Time),
		x509_validate_path([Leaf], [Root], Time, [extended_key_usage(email_protection)]),
		x509_validate_path([Leaf], [Root], Time, [extended_key_usage(time_stamping)]),
		x509_validate_path([Leaf], [Root], Time, [extended_key_usage(ocsp_signing)]).

	test(x509_path_wrong_algorithm_usage, fail) :-
		with_options([key_usage([key_encipherment])], []).

	test(x509_path_critical_eku_no_purpose, fail) :-
		with_options([critical(extended_key_usage([client_auth]))], []).

	test(x509_path_inconsistent_usage, fail) :-
		with_options([key_usage([non_repudiation,digital_signature]),extended_key_usage([server_auth])],
			[key_usage(non_repudiation),extended_key_usage(server_auth)]).

	test(x509_path_issuer_eku, fail) :-
		issue(1, 65, 65, 0, 0, [critical(basic_constraints(true,none)),extended_key_usage([client_auth])], Root),
		leaf([extended_key_usage([server_auth])], Leaf),
		instant(Time),
		x509_validate_path([Leaf], [Root], Time, [extended_key_usage(server_auth)]).

	test(x509_path_key_algorithms, deterministic) :-
		root(none, Root),
		check_subject(Root, mlkem768, 63, key_encipherment),
		check_subject(Root, xwing, 31, key_encipherment),
		check_subject(Root, x25519, 31, key_agreement),
		check_subject(Root, mldsa65, 31, digital_signature),
		check_subject(Root, mldsa65_ed25519, 63, digital_signature).

	% Exercise a composite issuer without requiring a random source.
	test(x509_path_composite_issuer, deterministic) :-
		integer::sequence(0, 63, Seed),
		mldsa65_ed25519::public_key(Seed, Key),
		spki(mldsa65_ed25519, Key, SPKI),
		issue(1, 65, 66, 1, 0, [critical(basic_constraints(true,0))], Template),
		replace_key(Template, SPKI, AnchorTBS),
		seed(0, EdSeed),
		crypto::x509_sign(AnchorTBS, ed25519, EdSeed, Anchor),
		issue(2, 66, 67, 2, 1, [], certificate(tbs(V,N,_,I,T,S,K,X,Y,E),_)),
		TBS = tbs(V,N,sequence([oid([1,3,6,1,5,5,7,6,48])]),I,T,S,K,X,Y,E),
		x509::generate_tbs(TBS, Bytes),
		mldsa65_ed25519::sign(Seed, Bytes, Signature, [deterministic(true)]),
		validate([certificate(TBS,bit_string(0,Signature))], [Anchor]).

	test(x509_path_partial_list, error(instantiation_error)) :-
		x509_validate_path([bad(1)|_], [], bad(1)).

	test(x509_path_nonground_anchor, error(instantiation_error)) :-
		x509_validate_path([], [bad(_)], bad(1)).

	test(x509_path_bad_list, error(type_error(list(compound), bad))) :-
		x509_validate_path(bad, [], bad(1)).

	test(x509_path_bad_element, error(type_error(compound, bad))) :-
		x509_validate_path([], [bad], bad(1)).

	test(x509_path_bad_time_type, error(type_error(compound, bad))) :-
		x509_validate_path([], [], bad).

	test(x509_path_empty_bad_time, true(Caught == true)) :-
		catch(x509_validate_path([], [], utc_time([])),
			error(domain_error(x509_time,utc_time([])),logtalk(x509_validate_path(_,_,_),_)), Caught = true).

	test(x509_path_bad_time_context, true(Caught == true)) :-
		catch(x509_validate_path([bad(1)], [], utc_time([])),
			error(domain_error(x509_time,utc_time([])),logtalk(x509_validate_path(_,_,_),_)), Caught = true).

	test(x509_path_partial_options, error(instantiation_error)) :-
		x509_validate_path([], [], bad(1), [key_usage(_)]).

	test(x509_path_invalid_option, error(domain_error(x509_validation_options, _))) :-
		x509_validate_path([], [], bad(1), [trust_all(true)]).

	test(x509_path_invalid_purpose, error(domain_error(x509_validation_options, _))) :-
		x509_validate_path([], [], bad(1), [extended_key_usage(any_extended_key_usage)]).

	test(x509_path_duplicate_usage, error(domain_error(x509_validation_options, _))) :-
		x509_validate_path([], [], bad(1), [key_usage(digital_signature),key_usage(digital_signature)]).

	test(x509_path_duplicate_purpose, error(domain_error(x509_validation_options, _))) :-
		x509_validate_path([], [], bad(1), [extended_key_usage(client_auth),extended_key_usage(server_auth)]).

	% Path building

	test(x509_build_openssl, deterministic) :-
		fixture([Leaf,CA], Root),
		instant(Time),
		Options = [identity(dns_name('example.org')),key_usage(digital_signature),extended_key_usage(server_auth)],
		x509_build_path(Leaf, [Root,Leaf,CA,CA], [Root], Time, Path, Options),
		Path == [Leaf,CA],
		x509_validate_path(Path, [Root], Time, Options).

	test(x509_build_direct, deterministic(Path == [Leaf])) :-
		leaf([], Leaf),
		root(0, Root),
		instant(Time),
		x509_build_path(Leaf, [], [Root], Time, Path).

	test(x509_build_prefer_anchor, deterministic(Path == [Leaf])) :-
		fixture([Leaf,CA], Root),
		instant(Time),
		x509_build_path(Leaf, [CA], [Root,CA], Time, Path).

	test(x509_build_unordered, deterministic) :-
		root(2, Root),
		issue(2, 65, 66, 1, 0, [critical(basic_constraints(true,1))], Upper),
		issue(3, 66, 67, 2, 1, [critical(basic_constraints(true,0))], Lower),
		issue(4, 67, 68, 3, 2, [], Leaf),
		instant(Time),
		x509_build_path(Leaf, [Upper,bad(1),Leaf,Lower,Upper], [bad(2),Root], Time, Path),
		Path == [Leaf,Lower,Upper],
		x509_validate_path(Path, [Root], Time),
		\+ x509_validate_path([Leaf,Upper,Lower], [Root], Time).

	test(x509_build_alternative_issuers, deterministic) :-
		root(1, Root),
		CA = [critical(basic_constraints(true,0))],
		issue(2, 65, 66, 3, 0, CA, WrongKey),
		issue(3, 68, 66, 1, 3, CA, DeadEnd),
		issue(4, 65, 66, 1, 0, CA, First),
		issue(5, 65, 66, 1, 0, CA, Second),
		issue(6, 66, 67, 2, 1, [], Leaf),
		instant(Time),
		x509_build_path(Leaf, [WrongKey,DeadEnd,First,Second], [Root], Time, Path),
		Path == [Leaf,First],
		x509_build_path(Leaf, [Second,First], [Root], Time, Other),
		Other == [Leaf,Second].

	test(x509_build_cycle, deterministic) :-
		root(none, Root),
		CA = [critical(basic_constraints(true,none))],
		issue(2, 67, 66, 1, 2, CA, B),
		issue(3, 66, 67, 2, 1, CA, C),
		issue(4, 65, 67, 2, 0, CA, TrustedC),
		issue(5, 66, 68, 3, 1, [], Leaf),
		instant(Time),
		\+ x509_build_path(Leaf, [B,C,B], [Root], Time, _),
		x509_build_path(Leaf, [B,C,TrustedC], [Root], Time, Path),
		Path == [Leaf,B,TrustedC].

	test(x509_build_untrusted_bundle, fail) :-
		fixture([Leaf,CA], Root),
		root(none, Other),
		instant(Time),
		x509_build_path(Leaf, [CA,Root], [Other], Time, _).

	test(x509_build_missing_intermediate, fail) :-
		fixture([Leaf,_], Root),
		instant(Time),
		x509_build_path(Leaf, [], [Root], Time, _).

	test(x509_build_empty_anchors, fail) :-
		leaf([], Leaf),
		root(none, Root),
		instant(Time),
		x509_build_path(Leaf, [Root], [], Time, _).

	test(x509_build_leaf_ca, fail) :-
		fixture([_,CA], Root),
		instant(Time),
		x509_build_path(CA, [], [Root], Time, _).

	test(x509_build_path_length, fail) :-
		root(0, Root),
		issue(2, 65, 66, 1, 0, [critical(basic_constraints(true,0))], CA),
		issue(3, 66, 67, 2, 1, [], Leaf),
		instant(Time),
		x509_build_path(Leaf, [CA], [Root], Time, _).

	test(x509_build_expired_intermediate, fail) :-
		root(1, Root),
		issue(2, 65, 66, 1, 0, [critical(basic_constraints(true,0))], CA),
		expire(CA, Expired),
		issue(3, 66, 67, 2, 1, [], Leaf),
		instant(Time),
		x509_build_path(Leaf, [Expired], [Root], Time, _).

	test(x509_build_wrong_identity, fail) :-
		fixture([Leaf,CA], Root),
		instant(Time),
		x509_build_path(Leaf, [CA], [Root], Time, _, [identity(dns_name('other.example'))]).

	test(x509_build_wrong_purpose, fail) :-
		fixture([Leaf,CA], Root),
		instant(Time),
		x509_build_path(Leaf, [CA], [Root], Time, _, [extended_key_usage(client_auth)]).

	test(x509_build_partial_leaf, error(instantiation_error)) :-
		x509_build_path(bad(_), [], [], bad(1), _).

	test(x509_build_partial_candidates, error(instantiation_error)) :-
		x509_build_path(bad(1), [bad(2)|_], [], bad(1), _).

	test(x509_build_partial_anchors, error(instantiation_error)) :-
		x509_build_path(bad(1), [], [bad(_)], bad(1), _).

	test(x509_build_partial_time, error(instantiation_error)) :-
		x509_build_path(bad(1), [], [], utc_time(_), _).

	test(x509_build_partial_options, error(instantiation_error)) :-
		x509_build_path(bad(1), [], [], bad(1), _, [identity(_)]).

	test(x509_build_leaf_type, error(type_error(compound,bad))) :-
		x509_build_path(bad, [], [], bad(1), _).

	test(x509_build_candidates_type, error(type_error(list(compound),bad))) :-
		x509_build_path(bad(1), bad, [], bad(1), _).

	test(x509_build_candidate_type, error(type_error(compound,bad))) :-
		x509_build_path(bad(1), [bad], [], bad(1), _).

	test(x509_build_anchor_type, error(type_error(compound,bad))) :-
		x509_build_path(bad(1), [], [bad], bad(1), _, []).

	test(x509_build_time_type, error(type_error(compound,bad))) :-
		x509_build_path(bad(1), [], [], bad, _).

	test(x509_build_time_context, true(Caught == true)) :-
		catch(x509_build_path(bad(1), [], [], utc_time([]), _),
			error(domain_error(x509_time,utc_time([])),logtalk(x509_build_path(_,_,_,_,_),_)), Caught = true).

	test(x509_build_bad_options, error(domain_error(x509_validation_options,[trust_all(true)]))) :-
		x509_build_path(bad(1), [], [], bad(1), _, [trust_all(true)]).

	test(x509_build_duplicate_options, error(domain_error(x509_validation_options,_))) :-
		x509_build_path(bad(1), [], [], bad(1), _, [crls([]),crls([])]).

	% Auxiliary predicates

	fixture(Path, Root) :-
		^^file_path('test_files/path.pem', PathFile),
		^^file_path('test_files/root.pem', RootFile),
		x509::read_certificates(file(PathFile), Path),
		x509::read_certificate(file(RootFile), Root).

	instant(generalized_time(Codes)) :-
		atom_codes('20270101000000Z', Codes).

	validate(Path, Anchors) :-
		instant(Time),
		x509_validate_path(Path, Anchors, Time).

	with_options(Extensions, Options) :-
		root(none, Root),
		leaf(Extensions, Leaf),
		instant(Time),
		x509_validate_path([Leaf], [Root], Time, Options).

	via_intermediate(Limit, Extensions) :-
		root(Limit, Root),
		issue(2, 65, 66, 1, 0, Extensions, CA),
		issue(3, 66, 67, 2, 1, [], Leaf),
		validate([Leaf,CA], [Root]).

	root(Limit, Root) :-
		issue(1, 65, 65, 0, 0, [critical(basic_constraints(true,Limit)),critical(key_usage([key_cert_sign]))], Root).

	leaf(Extensions, Leaf) :-
		issue(3, 65, 67, 2, 0, Extensions, Leaf).

	seed(Index, Seed) :-
		Last is Index + 31,
		integer::sequence(Index, Last, Seed).

	name(Code, sequence([set_of([sequence([oid([2,5,4,3]),utf8_string([Code])])])])).

	issue(Number, IssuerCode, SubjectCode, KeyIndex, SignerIndex, Values, Certificate) :-
		seed(KeyIndex, Seed),
		ed25519::public_key(Seed, Key),
		spki(ed25519, Key, SPKI),
		name(IssuerCode, Issuer),
		name(SubjectCode, Subject),
		atom_codes('260101000000Z', First),
		atom_codes('350101000000Z', Last),
		Validity = validity(utc_time(First),utc_time(Last)),
		extensions(Values, Extensions),
		TBS = tbs(v3,integer(Number),sequence([oid([1,3,101,112])]),Issuer,Validity,Subject,SPKI,none,none,Extensions),
		seed(SignerIndex, Signer),
		crypto::x509_sign(TBS, ed25519, Signer, Certificate).

	extensions([], []).
	extensions([Value| Values], [Extension| Extensions]) :-
		(	Value = critical(Term) ->
			x509::encode_extension(Term, true, Extension)
		;	Value = extension(_,_,_) ->
			Extension = Value
		;	x509::encode_extension(Value, false, Extension)
		),
		extensions(Values, Extensions).

	expire(certificate(tbs(V,N,A,I,validity(Start,_),S,K,X,Y,E),_), Certificate) :-
		atom_codes('260201000000Z', End),
		seed(0, Seed),
		crypto::x509_sign(tbs(V,N,A,I,validity(Start,utc_time(End)),S,K,X,Y,E), ed25519, Seed, Certificate).

	spki(Algorithm, Key, SPKI) :-
		crypto::public_key_der(Algorithm, Key, DER),
		der::parse(DER, SPKI).

	replace_key(certificate(tbs(V,N,A,I,T,S,_,X,Y,E),_), K, tbs(V,N,A,I,T,S,K,X,Y,E)).

	check_subject(Root, Algorithm, Last, Usage) :-
		integer::sequence(0, Last, Seed),
		(	Algorithm == x25519 ->
			crypto::x25519_public_key(Seed, Key)
		;	Algorithm::public_key(Seed, Key)
		),
		spki(Algorithm, Key, SPKI),
		leaf([key_usage([Usage])], Template),
		replace_key(Template, SPKI, TBS),
		seed(0, Signer),
		crypto::x509_sign(TBS, ed25519, Signer, Certificate),
		instant(Time),
		x509_validate_path([Certificate], [Root], Time, [key_usage(Usage)]).

:- end_object.
