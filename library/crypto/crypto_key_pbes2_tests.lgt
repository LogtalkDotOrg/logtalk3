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


:- object(crypto_key_pbes2_tests,
	extends(lgtunit)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Encrypted PKCS #8 private key tests for the crypto library.'
	]).

	cover(crypto_key_pbes2).

	:- uses(crypto, [
		encrypted_private_key_der/4, encrypted_private_key_der/5,
		read_encrypted_private_key_pem/4, read_encrypted_private_key_pem/5,
		write_encrypted_private_key_pem/4, write_encrypted_private_key_pem/5
	]).

	cleanup :-
		^^clean_file('test_output_encrypted_key.pem').

	% OpenSSL 4.1.1 pkcs8 -topk8 -v2 aes-256-cbc -v2prf hmacWithSHA256
	% with password "test" and ascending seeds. Small test counts only.
	ed25519_pem('-----BEGIN ENCRYPTED PRIVATE KEY-----\nMIGaMFYGCSqGSIb3DQEFDTBJMCgGCSqGSIb3DQEFDDAbBAgLGH5WqSGSyAIBAzAM\nBggqhkiG9w0CCQUAMB0GCWCGSAFlAwQBKgQQmTeVaVYPQdpiDSMV33dK6QRAj9RQ\n8JZN7BiCw6o7HJrgg+kV/0Eu6EitVRvikbnRfqje42zHSiStGwn6uvq0OtfGU2fS\n0Z8iHot5KXkgRO3P6g==\n-----END ENCRYPTED PRIVATE KEY-----\n').

	mlkem768_pem('-----BEGIN ENCRYPTED PRIVATE KEY-----\nMIHCMF4GCSqGSIb3DQEFDTBRMDAGCSqGSIb3DQEFDDAjBBDSs1TQvJ05wg+znE+k\nxA3rAgECMAwGCCqGSIb3DQIJBQAwHQYJYIZIAWUDBAEqBBD5S57wDBOj8GY6V+9B\nAj9ABGB1yL4WT5TTT1FiGFMxFXoFbvR8HaJvMTyQDvVscAiKqCH/AQVTyxRWgHDc\ni+bsixx9fYmI4HkVictXKjN5MtEqBvH4VOchHP5TjfFvtpvCqNoD7XyN+A9IFKm6\nWYO6KJE=\n-----END ENCRYPTED PRIVATE KEY-----\n').

	test(pbes2_openssl_ed25519, deterministic) :-
		ed25519_pem(Text),
		atom_codes(test, Password),
		integer::sequence(0, 31, Expected),
		read_encrypted_private_key_pem(atom(Text), Algorithm, Seed, Password),
		Algorithm == ed25519,
		Seed == Expected.

	test(pbes2_openssl_mlkem768, deterministic) :-
		mlkem768_pem(Text),
		atom_codes(test, Password),
		integer::sequence(0, 63, Expected),
		read_encrypted_private_key_pem(atom(Text), mlkem768, Seed, Password, [max_iterations(2)]),
		Seed == Expected.

	test(pbes2_openssl_der, deterministic) :-
		fixture(DER, Password),
		integer::sequence(0, 31, Expected),
		encrypted_private_key_der(Algorithm, Seed, Password, DER),
		Algorithm == ed25519,
		Seed == Expected.

	test(pbes2_wrong_password, deterministic) :-
		fixture(DER, _),
		\+ encrypted_private_key_der(_, _, [0,1], DER),
		ed25519_pem(Text),
		\+ read_encrypted_private_key_pem(atom(Text), _, _, [0,1]).

	test(pbes2_mismatch, deterministic) :-
		fixture(DER, Password),
		\+ encrypted_private_key_der(x25519, _, Password, DER).

	test(pbes2_iteration_limit, deterministic) :-
		fixture(DER, Password),
		\+ encrypted_private_key_der(_, _, Password, DER, [max_iterations(2)]),
		encrypted_private_key_der(ed25519, _, Password, DER, [max_iterations(3)]).

	test(pbes2_trailing_der, error(representation_error(der))) :-
		fixture(DER, Password),
		list::append(DER, [5,0], Trailing),
		encrypted_private_key_der(_, _, Password, Trailing).

	test(pbes2_invalid_der, error(representation_error(der))) :-
		encrypted_private_key_der(_, _, [], [48,128,0,0]).

	test(pbes2_unsupported_der, fail) :-
		encrypted_private_key_der(_, _, [], [48,0]).

	test(pbes2_der_at_limit, fail) :-
		% A well-formed 256-byte OCTET STRING is not an encrypted key.
		integer::sequence(1, 253, Bytes),
		encrypted_private_key_der(_, _, [], [4,129,253| Bytes]).

	test(pbes2_oversized_der, error(domain_error(maximum_der_key_length(256),257))) :-
		integer::sequence(0, 255, Bytes),
		encrypted_private_key_der(_, _, [], [0| Bytes]).

	test(pbes2_oversized_pem, error(domain_error(maximum_der_key_length(256),257))) :-
		integer::sequence(0, 255, Bytes),
		pem::generate(atom(Text), 'ENCRYPTED PRIVATE KEY', [0| Bytes]),
		read_encrypted_private_key_pem(atom(Text), _, _, []).

	test(pbes2_compare, fail, [condition(secure_random::available)]) :-
		integer::sequence(0, 31, Seed),
		write_encrypted_private_key_pem(atom(''), ed25519, Seed, [], [iterations(1)]).

	test(pbes2_plain_key_rejected, deterministic) :-
		integer::sequence(0, 31, Seed),
		crypto::private_key_der(ed25519, Seed, Plain),
		\+ encrypted_private_key_der(_, _, [0], Plain),
		pem::generate(atom(Text), 'PRIVATE KEY', Plain),
		\+ read_encrypted_private_key_pem(atom(Text), _, _, [0]),
		ed25519_pem(Encrypted),
		\+ crypto::read_private_key_pem(atom(Encrypted), _, _).

	test(pbes2_wrong_label, deterministic) :-
		fixture(DER, Password),
		pem::generate(atom(Text), 'PRIVATE KEY', DER),
		\+ read_encrypted_private_key_pem(atom(Text), _, _, Password).

	test(pbes2_bundle, error(representation_error(pem))) :-
		ed25519_pem(Text),
		atom_concat(Text, Text, Bundle),
		atom_codes(test, Password),
		read_encrypted_private_key_pem(atom(Bundle), _, _, Password).

	test(pbes2_invalid_pem, error(representation_error(base64))) :-
		atom_codes(test, Password),
		read_encrypted_private_key_pem(atom('-----BEGIN ENCRYPTED PRIVATE KEY-----\n!!!!\n-----END ENCRYPTED PRIVATE KEY-----\n'), _, _, Password).

	test(pbes2_optional_key_length, deterministic) :-
		parameters(Salt, Iterations, [PRF], IV, Ciphertext, Password),
		encode(Salt, Iterations, [integer(32), PRF], IV, Ciphertext, DER),
		encrypted_private_key_der(ed25519, _, Password, DER),
		reject(Salt, Iterations, [integer(16), PRF], IV, Ciphertext, Password).

	test(pbes2_prf, deterministic) :-
		parameters(Salt, Count, [sequence([OID, null])], IV, Ciphertext, Password),
		encode(Salt, Count, [sequence([OID])], IV, Ciphertext, DER),
		encrypted_private_key_der(ed25519, _, Password, DER),
		reject(Salt, Count, [], IV, Ciphertext, Password),
		reject(Salt, Count, [sequence([oid([1,2,840,113549,2,7]), null])], IV, Ciphertext, Password),
		reject(Salt, Count, [sequence([OID, integer(0)])], IV, Ciphertext, Password).

	test(pbes2_invalid_iterations, deterministic) :-
		parameters(Salt, _, PRF, IV, Ciphertext, Password),
		reject(Salt, 0, PRF, IV, Ciphertext, Password),
		reject(Salt, -1, PRF, IV, Ciphertext, Password),
		reject(Salt, 600001, PRF, IV, Ciphertext, Password).

	test(pbes2_invalid_lengths, deterministic) :-
		parameters(Salt, Count, PRF, IV, Ciphertext, Password),
		integer::sequence(0, 64, Long),
		reject([1], Count, PRF, IV, Ciphertext, Password),
		reject(Long, Count, PRF, IV, Ciphertext, Password),
		reject(Salt, Count, PRF, [0], Ciphertext, Password),
		reject(Salt, Count, PRF, IV, [], Password),
		reject(Salt, Count, PRF, IV, [0| Ciphertext], Password).

	test(pbes2_unsupported_identifiers, deterministic) :-
		fixture(DER, Password),
		der::parse(DER, sequence([sequence([Scheme, sequence([KDF, Cipher])]), Data])),
		Unknown = oid([1,2,3]),
		invalid_envelope(Unknown, KDF, Cipher, Data, Password),
		invalid_envelope(Scheme, sequence([Unknown, null]), Cipher, Data, Password),
		invalid_envelope(Scheme, KDF, sequence([Unknown, null]), Data, Password).

	test(pbes2_invalid_inner_key, deterministic) :-
		parameters(Salt, Count, PRF, IV, _, Password),
		crypto::pbkdf2(sha256, Password, Salt, Count, 32, Key),
		integer::sequence(0, 47, Invalid),
		cbc::encrypt_padded(aes256, Key, IV, Invalid, Ciphertext),
		reject(Salt, Count, PRF, IV, Ciphertext, Password).

	test(pbes2_invalid_padding, deterministic) :-
		parameters(Salt, Count, PRF, IV, _, Password),
		crypto::pbkdf2(sha256, Password, Salt, Count, 32, Key),
		integer::sequence(0, 63, Invalid),
		cbc::encrypt(aes256, Key, IV, Invalid, Ciphertext),
		reject(Salt, Count, PRF, IV, Ciphertext, Password).

	test(pbes2_no_secure_random, true(Caught == true), [condition(\+ secure_random::available)]) :-
		integer::sequence(0, 31, Seed),
		catch(write_encrypted_private_key_pem(atom(_), ed25519, Seed, [], [iterations(1)]),
			error(resource_error(secure_random), logtalk(write_encrypted_private_key_pem(_, _, _, _, _), _)), Caught = true).

	test(pbes2_ed25519, deterministic, [condition(secure_random::available)]) :-
		round_trip(ed25519, 32).

	test(pbes2_x25519, deterministic, [condition(secure_random::available)]) :-
		round_trip(x25519, 32).

	test(pbes2_mlkem768, deterministic, [condition(secure_random::available)]) :-
		round_trip(mlkem768, 64).

	test(pbes2_mldsa65, deterministic, [condition(secure_random::available)]) :-
		round_trip(mldsa65, 32).

	test(pbes2_mldsa65_ed25519, deterministic, [condition(secure_random::available)]) :-
		round_trip(mldsa65_ed25519, 64).

	test(pbes2_xwing, deterministic, [condition(secure_random::available)]) :-
		round_trip(xwing, 32).

	test(pbes2_fresh_salt_and_iv, deterministic, [condition(secure_random::available)]) :-
		integer::sequence(0, 31, Seed),
		export_parameters(Seed, Salt1, IV1),
		export_parameters(Seed, Salt2, IV2),
		Salt1 \== Salt2,
		IV1 \== IV2.

	test(pbes2_file, deterministic, [condition(secure_random::available)]) :-
		^^file_path('test_output_encrypted_key.pem', Path),
		integer::sequence(0, 63, Seed),
		write_encrypted_private_key_pem(file(Path), mldsa65_ed25519, Seed, [255,0], [iterations(2)]),
		catch(write_encrypted_private_key_pem(file(Path), xwing, Seed, [255,0]),
			error(type_error(list(byte,32),Seed), logtalk(write_encrypted_private_key_pem(_,_,_,_), _)), Caught = true),
		Caught == true,
		read_encrypted_private_key_pem(file(Path), mldsa65_ed25519, Restored, [255,0]),
		Restored == Seed.

	test(pbes2_unknown_algorithm, error(domain_error(key_algorithm, unknown))) :-
		encrypted_private_key_der(unknown, [], [], _).

	test(pbes2_unknown_filter, error(domain_error(key_algorithm, unknown))) :-
		read_encrypted_private_key_pem(atom(''), unknown, _, []).

	test(pbes2_invalid_export, error(type_error(list(byte,32),[1]))) :-
		write_encrypted_private_key_pem(atom(_), ed25519, [1], []).

	test(pbes2_missing_algorithm, error(instantiation_error)) :-
		encrypted_private_key_der(_, [1], [1], _).

	test(pbes2_algorithm_type, error(type_error(atom, 42))) :-
		read_encrypted_private_key_pem(atom(''), 42, _, []).

	test(pbes2_partial_key, error(instantiation_error)) :-
		write_encrypted_private_key_pem(atom(_), ed25519, [0| _], [1]).

	test(pbes2_invalid_key_byte, error(domain_error(byte, 256))) :-
		integer::sequence(1, 31, Tail),
		encrypted_private_key_der(ed25519, [256| Tail], [1], _).

	test(pbes2_partial_password, error(instantiation_error)) :-
		encrypted_private_key_der(_, _, [1,_], [48,0]).

	test(pbes2_password_type, error(type_error(list(byte), test))) :-
		read_encrypted_private_key_pem(atom(''), _, _, test).

	test(pbes2_password_byte_type, error(type_error(integer, a))) :-
		write_encrypted_private_key_pem(atom(_), xwing, [], [a]).

	test(pbes2_password_byte_domain, error(domain_error(byte, -1))) :-
		encrypted_private_key_der(_, _, [-1], [48,0]).

	test(pbes2_partial_der, error(instantiation_error)) :-
		encrypted_private_key_der(_, _, [0], [48| _]).

	test(pbes2_der_type, error(type_error(list(byte), bad))) :-
		encrypted_private_key_der(_, _, [], bad).

	test(pbes2_options_variable, error(instantiation_error)) :-
		encrypted_private_key_der(xwing, [], [], _, [iterations(_)]).

	test(pbes2_option_type, error(type_error(compound, bad))) :-
		read_encrypted_private_key_pem(atom(''), _, _, [], [bad]).

	test(pbes2_bad_count, error(domain_error(positive_integer, 0))) :-
		encrypted_private_key_der(ed25519, [], [], _, [iterations(0)]).

	test(pbes2_limit_type, error(type_error(integer, a))) :-
		read_encrypted_private_key_pem(atom(''), _, _, [], [max_iterations(a)]).

	test(pbes2_repeated_option, error(domain_error(pbes2_options, [iterations(1), iterations(2)]))) :-
		write_encrypted_private_key_pem(atom(_), xwing, [], [], [iterations(1), iterations(2)]).

	test(pbes2_import_option, error(domain_error(pbes2_options, [iterations(1)]))) :-
		encrypted_private_key_der(_, _, [], [48,0], [iterations(1)]).

	test(pbes2_export_option, error(domain_error(pbes2_options, [max_iterations(1)]))) :-
		encrypted_private_key_der(xwing, [], [], _, [max_iterations(1)]).

	test(pbes2_source_context, true(Caught == true)) :-
		catch(read_encrypted_private_key_pem(file(_), _, _, []), error(instantiation_error, logtalk(read_encrypted_private_key_pem(file(_), _, _, []), _)), Caught = true).

	test(pbes2_sink_type, error(type_error(compound, bad))) :-
		write_encrypted_private_key_pem(bad, xwing, [], []).

	test(pbes2_sink_before_key, true(Caught == true)) :-
		catch(write_encrypted_private_key_pem(file(42), xwing, [], []),
			error(type_error(atom, 42), logtalk(write_encrypted_private_key_pem(file(42), _, _, _), _)), Caught = true).

	test(pbes2_sink_before_options, true(Caught == true)) :-
		catch(write_encrypted_private_key_pem(bad(_), xwing, [], [], [iterations(0)]),
			error(domain_error(pem_sink, bad(_)), logtalk(write_encrypted_private_key_pem(bad(_), _, _, _, _), _)), Caught = true).

	round_trip(Algorithm, Length) :-
		Last is Length - 1,
		integer::sequence(0, Last, Seed),
		Password = [0,255,1,128],
		encrypted_private_key_der(Algorithm, Seed, Password, DER, [iterations(2)]),
		encrypted_private_key_der(Detected, Restored, Password, DER),
		Detected == Algorithm, Restored == Seed,
		write_encrypted_private_key_pem(codes(Codes), Algorithm, Seed, Password, [iterations(2)]),
		read_encrypted_private_key_pem(codes(Codes), Other, Decoded, Password, [max_iterations(2)]),
		Other == Algorithm, Decoded == Seed.

	export_parameters(Seed, Salt, IV) :-
		encrypted_private_key_der(xwing, Seed, [], DER, [iterations(1)]),
		der::parse(DER, Term),
		envelope(Salt, 1, [sequence([oid([1,2,840,113549,2,9]), null])], IV, _, Term),
		list::length(Salt, 16),
		list::length(IV, 16).

	fixture(DER, Password) :-
		ed25519_pem(Text),
		pem::parse(atom(Text), 'ENCRYPTED PRIVATE KEY', DER),
		atom_codes(test, Password).

	parameters(Salt, Count, PRF, IV, Ciphertext, Password) :-
		fixture(DER, Password),
		der::parse(DER, Term),
		envelope(Salt, Count, PRF, IV, Ciphertext, Term).

	envelope(Salt, Count, PRF, IV, Ciphertext, sequence([
		sequence([oid([1,2,840,113549,1,5,13]), sequence([
			sequence([oid([1,2,840,113549,1,5,12]), sequence([octet_string(Salt), integer(Count)| PRF])]),
			sequence([oid([2,16,840,1,101,3,4,1,42]), octet_string(IV)])
		])]),
		octet_string(Ciphertext)
	])).

	encode(Salt, Count, PRF, IV, Ciphertext, DER) :-
		envelope(Salt, Count, PRF, IV, Ciphertext, Term),
		der::generate(Term, DER).

	reject(Salt, Count, PRF, IV, Ciphertext, Password) :-
		encode(Salt, Count, PRF, IV, Ciphertext, DER),
		\+ encrypted_private_key_der(_, _, Password, DER).

	invalid_envelope(Scheme, KDF, Cipher, Data, Password) :-
		der::generate(sequence([sequence([Scheme, sequence([KDF, Cipher])]), Data]), DER),
		\+ encrypted_private_key_der(_, _, Password, DER).

:- end_object.
