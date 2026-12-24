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


:- object(crypto_x509_tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:3,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'X.509 public key extraction, certificate signing, and signature verification tests.'
	]).

	cover(crypto_x509).

	:- uses(crypto, [
		x509_public_key/3, x509_verify_signature/2, x509_verify_signature/3, x509_sign/4
	]).

	% OpenSSL 4.1.1. The subject key is ML-KEM-768 and the issuer key
	% is Ed25519. Both private seeds use ascending bytes starting at zero.
	test(crypto_x509_mlkem768, deterministic) :-
		kem_certificate(Certificate),
		x509_public_key(Certificate, Algorithm, Key),
		^^assertion(Algorithm == mlkem768),
		integer::sequence(0, 63, Seed),
		mlkem768::public_key(Seed, Expected),
		^^assertion(Key == Expected),
		ed_key(_, IssuerKey),
		x509_verify_signature(Certificate, ed25519, IssuerKey).

	test(crypto_x509_sign_ed25519, deterministic(Signed == Certificate)) :-
		kem_certificate(Certificate),
		Certificate = certificate(TBS, _),
		integer::sequence(0, 31, Seed),
		x509_sign(TBS, ed25519, Seed, Signed).

	test(crypto_x509_mldsa65, deterministic) :-
		ml_certificate(Certificate),
		x509_public_key(Certificate, mldsa65, Key),
		x509_verify_signature(Certificate, mldsa65, Key).

	% The self-signed id-MLDSA65-Ed25519-SHA512 certificate from
	% RFC 10073 Appendix E.
	test(crypto_x509_composite, deterministic) :-
		composite_certificate(Certificate),
		x509_public_key(Certificate, Algorithm, Key),
		^^assertion(Algorithm == mldsa65_ed25519),
		crypto::public_key_der(Algorithm, Key, DER),
		sha3_256::hash(DER, Digest),
		^^assertion(Digest == '3e7099184eb8df8137f65e14be2e4c33ee46683514b53542d4a0e07bd54b0d13'),
		x509_verify_signature(Certificate, Certificate).

	test(crypto_x509_composite_mutations, deterministic) :-
		composite_certificate(Certificate),
		Certificate = certificate(TBS, bit_string(0, Signature)),
		x509_public_key(Certificate, mldsa65_ed25519, Key),
		mldsa65::signature_size(Size),
		list::take(Size, Signature, ML, Ed),
		flip(ML, BadML),
		flip(Ed, BadEd),
		list::append(BadML, Ed, First),
		list::append(ML, BadEd, Second),
		\+ x509_verify_signature(certificate(TBS,bit_string(0,First)), mldsa65_ed25519, Key),
		\+ x509_verify_signature(certificate(TBS,bit_string(0,Second)), mldsa65_ed25519, Key).

	test(crypto_x509_sign_no_random, true(Caught == true), [condition(\+ secure_random::available)]) :-
		ml_certificate(certificate(TBS, _)),
		integer::sequence(0, 31, Seed),
		catch(x509_sign(TBS, mldsa65, Seed, _),
			error(resource_error(secure_random), logtalk(x509_sign(_, _, _, _), _)), Caught = true).

	test(crypto_x509_sign_mldsa65, deterministic, [condition(secure_random::available)]) :-
		ml_certificate(Issuer),
		integer::sequence(0, 31, Seed),
		xwing::public_key(Seed, Key),
		signed_leaf(Issuer, mldsa65, Seed, xwing, Key).

	test(crypto_x509_sign_composite, deterministic, [condition(secure_random::available)]) :-
		composite_certificate(Issuer),
		base64::parse(atom('I6V4IFKJVV5l3fVnYBy0cV+1k6d5ao9x1mjDvKh22Tdg6XQfX7imizxJC5Pkqg5dgiBu87jiJC4bz0cp8uFGqg=='), Seed),
		integer::sequence(0, 31, Key),
		signed_leaf(Issuer, mldsa65_ed25519, Seed, x25519, Key).

	test(crypto_x509_ed25519_subject_key, deterministic(Key == Expected)) :-
		ed_key(_, Expected),
		crypto::public_key_der(ed25519, Expected, DER),
		der::parse(DER, SPKI),
		with_key(SPKI, Certificate),
		x509_public_key(Certificate, ed25519, Key).

	test(crypto_x509_wrong_issuer, fail) :-
		kem_certificate(Certificate),
		ml_certificate(Issuer),
		x509_verify_signature(Certificate, Issuer).

	test(crypto_x509_wrong_key, fail) :-
		kem_certificate(Certificate),
		integer::sequence(1, 32, Seed),
		ed25519::public_key(Seed, Other),
		x509_verify_signature(Certificate, ed25519, Other).

	test(crypto_x509_modified_serial, fail) :-
		kem_certificate(certificate(tbs(V,_,A,I,T,S,K,X,Y,E),Signature)),
		ed_key(_, Key),
		Modified = certificate(tbs(V,integer(1),A,I,T,S,K,X,Y,E),Signature),
		x509_verify_signature(Modified, ed25519, Key).

	test(crypto_x509_mismatched_expectations, deterministic) :-
		kem_certificate(Certificate),
		ed_key(Seed, _),
		mldsa65::public_key(Seed, Key),
		Certificate = certificate(TBS, _),
		\+ x509_public_key(Certificate, ed25519, _),
		\+ x509_verify_signature(Certificate, mldsa65, Key),
		\+ x509_sign(TBS, mldsa65, Seed, _).

	test(crypto_x509_signature_parameters, deterministic) :-
		kem_certificate(certificate(tbs(V,N,sequence([OID]),I,T,S,K,X,Y,E),Signature)),
		TBS = tbs(V,N,sequence([OID,null]),I,T,S,K,X,Y,E),
		ed_key(Seed, Key),
		\+ x509_sign(TBS, ed25519, Seed, _),
		\+ x509_verify_signature(certificate(TBS,Signature), ed25519, Key).

	test(crypto_x509_sign_algorithm, error(domain_error(signature_algorithm, x25519))) :-
		kem_certificate(certificate(TBS,_)),
		ed_key(Seed, _),
		x509_sign(TBS, x25519, Seed, _).

	test(crypto_x509_verify_algorithm, error(domain_error(signature_algorithm, x25519))) :-
		kem_certificate(Certificate),
		ed_key(_, Key),
		x509_verify_signature(Certificate, x25519, Key).

	test(crypto_x509_oversized_embedded_key, fail) :-
		integer::sequence(0, 255, Part),
		list::append([Part,Part,Part,Part,Part,Part,Part,Part], Bytes),
		with_key(sequence([sequence([oid([1,3,101,112])]),bit_string(0,Bytes)]), Certificate),
		x509_public_key(Certificate, _, _).

	test(crypto_x509_bad_key_encodings, deterministic) :-
		ed_key(_, Key),
		with_key(sequence([sequence([oid([1,3,101,112]),null]),bit_string(0,Key)]), Parameters),
		with_key(sequence([sequence([oid([1,3,101,112])]),bit_string(0,[1])]), Short),
		with_key(sequence([sequence([oid([1,2,3])]),bit_string(0,Key)]), Unknown),
		\+ x509_public_key(Parameters, _, _),
		\+ x509_public_key(Short, _, _),
		\+ x509_public_key(Unknown, _, _).

	test(crypto_x509_sign_short_key, error(type_error(list(byte,32), [1]))) :-
		kem_certificate(certificate(TBS,_)),
		x509_sign(TBS, ed25519, [1], _).

	test(crypto_x509_verify_short_key, error(type_error(list(byte,32), [1]))) :-
		kem_certificate(Certificate),
		x509_verify_signature(Certificate, ed25519, [1]).

	test(crypto_x509_bad_lengths, deterministic) :-
		kem_certificate(Certificate),
		Certificate = certificate(TBS,_),
		ed_key(_, Key),
		\+ x509_verify_signature(certificate(TBS,bit_string(0,[1])), ed25519, Key),
		\+ x509_verify_signature(certificate(TBS,bit_string(1,[2])), ed25519, Key).

	test(crypto_x509_bad_terms, deterministic) :-
		kem_certificate(certificate(tbs(V,_,A,I,T,S,K,X,Y,E),Signature)),
		TBS = tbs(V,integer(0),A,I,T,S,K,X,Y,E),
		Bad = certificate(TBS,Signature),
		ed_key(_, Key),
		\+ x509_public_key(Bad, _, _),
		\+ x509_verify_signature(Bad, ed25519, Key).

	test(crypto_x509_sign_bad_serial, true(Caught == true)) :-
		kem_certificate(certificate(tbs(V,_,A,I,T,S,K,X,Y,E),_)),
		TBS = tbs(V,integer(0),A,I,T,S,K,X,Y,E),
		ed_key(Seed, _),
		catch(x509_sign(TBS, ed25519, Seed, _),
			error(domain_error(x509_tbs_certificate,TBS), logtalk(x509_sign(_,_,_,_), _)), Caught = true).

	test(crypto_x509_sign_bad_term, error(domain_error(x509_tbs_certificate, bad(1)))) :-
		ed_key(Seed, _),
		x509_sign(bad(1), ed25519, Seed, _).

	test(crypto_x509_nonground_certificate, error(instantiation_error)) :-
		x509_public_key(certificate(_,_), _, _).

	test(crypto_x509_certificate_type, error(type_error(compound, bad))) :-
		x509_public_key(bad, _, _).

	test(crypto_x509_key_algorithm_type, error(type_error(atom, 42))) :-
		x509_public_key(bad(1), 42, _).

	test(crypto_x509_unsupported_key_filter, error(domain_error(key_algorithm, unknown))) :-
		x509_public_key(bad(1), unknown, _).

	test(crypto_x509_nonground_issuer, error(instantiation_error)) :-
		x509_verify_signature(bad(1), _).

	test(crypto_x509_issuer_type, error(type_error(compound, bad))) :-
		x509_verify_signature(bad(1), bad).

	test(crypto_x509_variable_algorithm, error(instantiation_error)) :-
		x509_verify_signature(bad(1), _, []).

	test(crypto_x509_partial_key, error(instantiation_error)) :-
		x509_verify_signature(bad(1), ed25519, [0|_]).

	test(crypto_x509_bad_byte, error(domain_error(byte, 256))) :-
		integer::sequence(1, 31, Tail),
		x509_verify_signature(bad(1), ed25519, [256| Tail]).

	test(crypto_x509_nonground_tbs, error(instantiation_error)) :-
		x509_sign(tbs(_), ed25519, [], _).

	test(crypto_x509_private_key_type, error(type_error(list(byte,32), bad))) :-
		x509_sign(bad(1), ed25519, bad, _).

	test(crypto_x509_private_key_byte, error(type_error(integer, bad))) :-
		integer::sequence(1, 31, Tail),
		x509_sign(bad(1), ed25519, [bad| Tail], _).

	test(crypto_x509_private_key_variable, error(instantiation_error)) :-
		integer::sequence(1, 31, Tail),
		x509_sign(bad(1), ed25519, [_| Tail], _).

	% Auxiliary predicates

	kem_certificate(Certificate) :-
		^^file_path('test_files/mlkem768.pem', Path),
		x509::read_certificate(file(Path), Certificate).

	ml_certificate(Certificate) :-
		^^file_path('../x509/test_files/mldsa65.pem', Path),
		x509::read_certificate(file(Path), Certificate).

	composite_certificate(Certificate) :-
		^^file_path('test_files/rfc10073.pem', Path),
		x509::read_certificate(file(Path), Certificate).

	ed_key(Seed, Key) :-
		integer::sequence(0, 31, Seed),
		ed25519::public_key(Seed, Key).

	flip([Byte| Bytes], [Other| Bytes]) :-
		Other is (Byte + 1) mod 256.

	with_key(SPKI, certificate(tbs(V,N,A,I,T,S,SPKI,X,Y,E),Signature)) :-
		kem_certificate(certificate(tbs(V,N,A,I,T,S,_,X,Y,E),Signature)).

	signed_leaf(Issuer, Scheme, Seed, Algorithm, Key) :-
		x509::signature(Issuer, Identifier, _),
		x509::subject(Issuer, Name),
		crypto::public_key_der(Algorithm, Key, DER),
		der::parse(DER, SPKI),
		kem_certificate(certificate(tbs(V,N,_,_,T,S,_,X,Y,E),_)),
		TBS = tbs(V,N,Identifier,Name,T,S,SPKI,X,Y,E),
		x509_sign(TBS, Scheme, Seed, Certificate),
		x509::generate(Certificate, Encoded),
		x509::parse(Encoded, Parsed),
		x509_public_key(Parsed, Algorithm, SubjectKey),
		^^assertion(Key == SubjectKey),
		x509_verify_signature(Parsed, Issuer).

:- end_object.
