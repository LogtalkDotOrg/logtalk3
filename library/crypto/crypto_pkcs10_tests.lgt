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


:- object(crypto_pkcs10_tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:2,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'PKCS #10 creation and proof-of-possession verification tests.'
	]).

	cover(crypto_pkcs10).

	:- uses(crypto, [
		pkcs10_create/5, pkcs10_verify/1, pkcs10_verify/3
	]).

	% OpenSSL 4.1.1 fixtures use ascending private seeds starting at zero.
	test(crypto_pkcs10_ed25519, deterministic) :-
		ed_request(Request),
		pkcs10_verify(Request, Algorithm, Key),
		^^assertion(Algorithm == ed25519),
		integer::sequence(0, 31, Seed),
		ed25519::public_key(Seed, Expected),
		^^assertion(Key == Expected),
		x509::request_subject(Request, Name),
		x509::request_attributes(Request, Attributes),
		pkcs10_create(ed25519, Seed, Name, Attributes, Signed),
		^^assertion(Signed == Request).

	test(crypto_pkcs10_mldsa65, deterministic) :-
		^^file_path('../x509/test_files/mldsa65.csr', Path),
		x509::read_request(file(Path), Request),
		pkcs10_verify(Request, mldsa65, Key),
		integer::sequence(0, 31, Seed),
		mldsa65::public_key(Seed, Expected),
		^^assertion(Key == Expected).

	test(crypto_pkcs10_no_random, true(Caught == true), [condition(\+ secure_random::available)]) :-
		integer::sequence(0, 31, Seed),
		ed_request(Request),
		x509::request_subject(Request, Name),
		catch(pkcs10_create(mldsa65, Seed, Name, [], _),
			error(resource_error(secure_random), logtalk(pkcs10_create(_, _, _, _, _), _)), Caught = true).

	test(crypto_pkcs10_create_mldsa65, deterministic, [condition(secure_random::available)]) :-
		integer::sequence(0, 31, Seed),
		ed_request(Request),
		x509::request_subject(Request, Name),
		pkcs10_create(mldsa65, Seed, Name, [], Signed),
		x509::generate_request(Signed, Bytes),
		x509::parse_request(Bytes, Parsed),
		pkcs10_verify(Parsed).

	test(crypto_pkcs10_composite, deterministic, [condition(secure_random::available)]) :-
		integer::sequence(0, 63, Seed),
		ed_request(Request),
		x509::request_subject(Request, Name),
		x509::request_extensions(Request, Extensions),
		pkcs10_create(mldsa65_ed25519, Seed, Name, [extension_request(Extensions)], Signed),
		x509::write_request(atom(PEM), Signed),
		x509::read_request(atom(PEM), Parsed),
		pkcs10_verify(Parsed, Algorithm, Key),
		^^assertion(Algorithm == mldsa65_ed25519),
		mldsa65_ed25519::public_key(Seed, Expected),
		^^assertion(Key == Expected),
		Parsed = request(Info, Identifier, bit_string(0,Signature)),
		mldsa65::signature_size(Size),
		list::take(Size, Signature, ML, Ed),
		flip(ML, BadML),
		flip(Ed, BadEd),
		list::append(BadML, Ed, First),
		list::append(ML, BadEd, Second),
		\+ pkcs10_verify(request(Info, Identifier, bit_string(0,First))),
		\+ pkcs10_verify(request(Info, Identifier, bit_string(0,Second))).

	test(crypto_pkcs10_wrong_algorithm, fail) :-
		ed_request(Request),
		pkcs10_verify(Request, mldsa65, _).

	test(crypto_pkcs10_changed_subject, fail) :-
		ed_request(request(request_info(_,Key,Attributes),Alg,Sig)),
		pkcs10_verify(request(request_info(sequence([]),Key,Attributes),Alg,Sig)).

	test(crypto_pkcs10_removed_extensions, fail) :-
		ed_request(request(request_info(Name,Key,[A,_]),Alg,Sig)),
		pkcs10_verify(request(request_info(Name,Key,[A]),Alg,Sig)).

	test(crypto_pkcs10_wrong_key, fail) :-
		ed_request(request(request_info(Name,_,Attrs),Alg,Sig)),
		integer::sequence(1, 32, Seed),
		ed25519::public_key(Seed, Other),
		SPKI = sequence([Alg,bit_string(0,Other)]),
		pkcs10_verify(request(request_info(Name,SPKI,Attrs),Alg,Sig)).

	test(crypto_pkcs10_key_parameters, fail) :-
		ed_request(request(request_info(Name,sequence([sequence([OID]),Key]),Attrs),Alg,Sig)),
		SPKI = sequence([sequence([OID,null]),Key]),
		pkcs10_verify(request(request_info(Name,SPKI,Attrs),Alg,Sig)).

	test(crypto_pkcs10_signature_parameters, fail) :-
		ed_request(request(Info,sequence([OID]),Sig)),
		pkcs10_verify(request(Info,sequence([OID,null]),Sig)).

	test(crypto_pkcs10_mismatched_identifiers, fail) :-
		ed_request(request(Info,_,Sig)),
		pkcs10_verify(request(Info,sequence([oid([2,16,840,1,101,3,4,3,18])]),Sig)).

	test(crypto_pkcs10_unknown_oid, fail) :-
		ed_request(request(Info,_,Sig)),
		pkcs10_verify(request(Info,sequence([oid([1,2,3])]),Sig)).

	test(crypto_pkcs10_short_signature, fail) :-
		ed_request(request(Info,Alg,bit_string(0,[_| Bytes]))),
		pkcs10_verify(request(Info,Alg,bit_string(0,Bytes))).

	test(crypto_pkcs10_unused_bits, fail) :-
		ed_request(request(Info,Alg,bit_string(0,Bytes))),
		pkcs10_verify(request(Info,Alg,bit_string(1,Bytes))).

	test(crypto_pkcs10_bad_attributes, fail) :-
		ed_request(request(request_info(Name,Key,_),Alg,Sig)),
		pkcs10_verify(request(request_info(Name,Key,[extension_request([])]),Alg,Sig)).

	test(crypto_pkcs10_kem, error(domain_error(signature_algorithm, xwing))) :-
		integer::sequence(0, 31, Seed),
		pkcs10_create(xwing, Seed, sequence([]), [], _).

	test(crypto_pkcs10_unknown_filter, error(domain_error(signature_algorithm, unknown))) :-
		pkcs10_verify(bad(1), unknown, _).

	test(crypto_pkcs10_short_key, error(type_error(list(byte,32), [0]))) :-
		pkcs10_create(ed25519, [0], sequence([]), [], _).

	test(crypto_pkcs10_invalid_name, error(domain_error(pkcs10_request_info, request_info(sequence([integer(1)]),_,[])))) :-
		integer::sequence(0, 31, Seed),
		pkcs10_create(ed25519, Seed, sequence([integer(1)]), [], _).

	test(crypto_pkcs10_invalid_attribute, true(Caught == true)) :-
		integer::sequence(0, 31, Seed),
		Attributes = [attribute([1,2,3],[])],
		catch(pkcs10_create(ed25519, Seed, sequence([]), Attributes, _),
			error(domain_error(pkcs10_request_info,request_info(_,_,Attributes)), logtalk(pkcs10_create(_,_,_,_,_), _)), Caught = true).

	test(crypto_pkcs10_variable_algorithm, error(instantiation_error)) :-
		pkcs10_create(_, [], sequence([]), [], _).

	test(crypto_pkcs10_partial_seed, error(instantiation_error)) :-
		pkcs10_create(ed25519, [1| _], sequence([]), [], _).

	test(crypto_pkcs10_byte, error(domain_error(byte, 256))) :-
		integer::sequence(1, 31, Tail),
		pkcs10_create(ed25519, [256| Tail], sequence([]), [], _).

	test(crypto_pkcs10_nonground_name, error(instantiation_error)) :-
		pkcs10_create(ed25519, [], sequence([_]), [], _).

	test(crypto_pkcs10_nonground_attributes, error(instantiation_error)) :-
		pkcs10_create(ed25519, [], sequence([]), [extension_request(_)], _).

	test(crypto_pkcs10_attributes_type, error(type_error(list(compound), bad))) :-
		pkcs10_create(ed25519, [], sequence([]), bad, _).

	test(crypto_pkcs10_attribute_type, error(type_error(compound, bad))) :-
		pkcs10_create(ed25519, [], sequence([]), [bad], _).

	test(crypto_pkcs10_nonground_request, error(instantiation_error)) :-
		pkcs10_verify(request(_,_,_)).

	test(crypto_pkcs10_request_type, error(type_error(compound, bad))) :-
		pkcs10_verify(bad, _, _).

	test(crypto_pkcs10_algorithm_type, error(type_error(atom, 42))) :-
		pkcs10_verify(bad(1), 42, _).

	ed_request(Request) :-
		^^file_path('../x509/test_files/ed25519.csr', Path),
		x509::read_request(file(Path), Request).

	flip([Byte| Bytes], [Other| Bytes]) :-
		Other is (Byte + 1) mod 256.

:- end_object.
