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


:- object(crypto_key_pem_tests,
	extends(lgtunit)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'PEM key import and export tests for the crypto library.'
	]).

	cover(crypto_key_pem).

	:- uses(crypto, [
		read_public_key_pem/3, write_public_key_pem/3,
		read_private_key_pem/3, write_private_key_pem/3
	]).

	cleanup :-
		^^clean_file('test_output_key.pem').

	% SHA3-256 of the entire public key PEM text from OpenSSL 4.1.1
	% using ascending seed bytes, starting at zero.
	test(crypto_key_pem_ed25519, deterministic) :-
		check_key(ed25519, 32, 'fff19c03eae091e120152151920eebb87ff516ad26f79809a99fcf8b9088c2c4').

	test(crypto_key_pem_x25519, deterministic) :-
		check_key(x25519, 32, '8e440a7498c9b0aaa07cf991b10e932d57a84dbd67bc8c26fc3a2883afa2ec45').

	test(crypto_key_pem_mlkem768, deterministic) :-
		check_key(mlkem768, 64, '5b59343f8f5e4b2c11787d8d71aad67d3368a6eb8833c01e568cc2353e4f4434').

	test(crypto_key_pem_mldsa65, deterministic) :-
		check_key(mldsa65, 32, 'a740b8f037e7beac738e3cd5e683ef46a08c4e21821692d68a6128971b161ced').

	test(crypto_key_pem_xwing, deterministic) :-
		check_key(xwing, 32, _).

	test(crypto_key_pem_composite, deterministic) :-
		check_key(mldsa65_ed25519, 64, _).

	% RFC 8410 section 10.1.
	test(crypto_key_pem_rfc8410, deterministic) :-
		Text = '-----BEGIN PUBLIC KEY-----\nMCowBQYDK2VwAyEAGb9ECWmEzf6FQbrBZ9w7lshQhqowtrbLDFw4rXAxZuE=\n-----END PUBLIC KEY-----\n',
		read_public_key_pem(atom(Text), ed25519, Key),
		Key == [25,191,68,9,105,132,205,254,133,65,186,193,103,220,59,150,200,80,134,170,48,182,182,203,12,92,56,173,112,49,102,225],
		write_public_key_pem(atom(Encoded), ed25519, Key),
		Encoded == Text.

	% RFC 10073 Appendix E.
	test(crypto_key_pem_rfc10073, deterministic) :-
		base64::parse(atom('I6V4IFKJVV5l3fVnYBy0cV+1k6d5ao9x1mjDvKh22Tdg6XQfX7imizxJC5Pkqg5dgiBu87jiJC4bz0cp8uFGqg=='), Key),
		check_private(mldsa65_ed25519, Key, '-----BEGIN PRIVATE KEY-----\nMFECAQAwCgYIKwYBBQUHBjAEQCOleCBSiVVeZd31Z2ActHFftZOneWqPcdZow7yo\ndtk3YOl0H1+4pos8SQuT5KoOXYIgbvO44iQuG89HKfLhRqo=\n-----END PRIVATE KEY-----\n').

	% OpenSSL 4.1.1 with the seed-only output format.
	test(crypto_key_pem_mlkem768_seed, deterministic) :-
		integer::sequence(0, 63, Seed),
		check_private(mlkem768, Seed, '-----BEGIN PRIVATE KEY-----\nMFQCAQAwCwYJYIZIAWUDBAQCBEKAQAABAgMEBQYHCAkKCwwNDg8QERITFBUWFxgZ\nGhscHR4fICEiIyQlJicoKSorLC0uLzAxMjM0NTY3ODk6Ozw9Pj8=\n-----END PRIVATE KEY-----\n').

	test(crypto_key_pem_mldsa65_seed, deterministic) :-
		integer::sequence(0, 31, Seed),
		check_private(mldsa65, Seed, '-----BEGIN PRIVATE KEY-----\nMDQCAQAwCwYJYIZIAWUDBAMSBCKAIAABAgMEBQYHCAkKCwwNDg8QERITFBUWFxgZ\nGhscHR4f\n-----END PRIVATE KEY-----\n').

	test(crypto_key_pem_file, deterministic) :-
		^^file_path('test_output_key.pem', Path),
		integer::sequence(0, 31, Key),
		write_public_key_pem(file(Path), x25519, Key),
		read_public_key_pem(file(Path), x25519, Restored),
		Restored == Key.

	test(crypto_key_pem_stream, deterministic) :-
		^^file_path('test_output_key.pem', Path),
		integer::sequence(0, 31, Seed),
		open(Path, write, Output),
		write_private_key_pem(stream(Output), xwing, Seed),
		close(Output),
		open(Path, read, Input),
		read_private_key_pem(stream(Input), xwing, Restored),
		close(Input),
		Restored == Seed.

	test(crypto_key_pem_validate_before_open, deterministic) :-
		^^file_path('test_output_key.pem', Path),
		integer::sequence(0, 31, Seed),
		write_private_key_pem(file(Path), mldsa65, Seed),
		catch(write_public_key_pem(file(Path), mlkem768, Seed),
			error(type_error(list(byte,1184),Seed), logtalk(write_public_key_pem(_,_,_), _)), PublicError = true),
		PublicError == true,
		catch(write_private_key_pem(file(Path), mlkem768, Seed),
			error(type_error(list(byte,64),Seed), logtalk(write_private_key_pem(_,_,_), _)), PrivateError = true),
		PrivateError == true,
		read_private_key_pem(file(Path), mldsa65, Seed).

	test(crypto_key_pem_algorithm_mismatch, deterministic) :-
		integer::sequence(0, 31, Seed),
		write_private_key_pem(atom(Private), ed25519, Seed),
		write_public_key_pem(atom(Public), x25519, Seed),
		\+ read_private_key_pem(atom(Private), x25519, _),
		\+ read_public_key_pem(atom(Public), ed25519, _).

	test(crypto_key_pem_unknown_private_algorithm, error(domain_error(key_algorithm, unknown))) :-
		write_private_key_pem(atom(_), unknown, []).

	test(crypto_key_pem_unknown_public_algorithm, error(domain_error(key_algorithm, unknown))) :-
		write_public_key_pem(atom(_), unknown, []).

	test(crypto_key_pem_unknown_filter, error(domain_error(key_algorithm, unknown))) :-
		read_private_key_pem(atom(''), unknown, _).

	test(crypto_key_pem_oversized_private, true(Caught == true)) :-
		integer::sequence(0, 86, Bytes),
		pem::generate(atom(Text), 'PRIVATE KEY', Bytes),
		catch(read_private_key_pem(atom(Text), _, _),
			error(domain_error(maximum_der_key_length(86),87), logtalk(read_private_key_pem(_,_,_), _)), Caught = true).

	test(crypto_key_pem_compare, fail) :-
		integer::sequence(0, 31, Seed),
		write_private_key_pem(atom(''), ed25519, Seed).

	test(crypto_key_pem_key_length, error(type_error(list(byte,64),[1]))) :-
		write_private_key_pem(atom(_), mlkem768, [1]).

	test(crypto_key_pem_invalid_der_context, true(Caught == true)) :-
		pem::generate(atom(Text), 'PRIVATE KEY', [48]),
		catch(read_private_key_pem(atom(Text), _, _), error(representation_error(der), logtalk(read_private_key_pem(atom(Text), _, _), _)), Caught = true).

	test(crypto_key_pem_labels, deterministic) :-
		integer::sequence(0, 31, Seed),
		crypto::public_key_der(x25519, Seed, Public),
		crypto::private_key_der(ed25519, Seed, Private),
		pem::generate(atom(Certificate), 'CERTIFICATE', Public),
		pem::generate(atom(Encrypted), 'ENCRYPTED PRIVATE KEY', Private),
		\+ read_public_key_pem(atom(Certificate), _, _),
		\+ read_private_key_pem(atom(Encrypted), _, _).

	test(crypto_key_pem_wrong_payload, deterministic) :-
		integer::sequence(0, 31, Seed),
		crypto::public_key_der(x25519, Seed, Public),
		crypto::private_key_der(ed25519, Seed, Private),
		pem::generate(atom(WrongPublic), 'PUBLIC KEY', Private),
		pem::generate(atom(WrongPrivate), 'PRIVATE KEY', Public),
		\+ read_public_key_pem(atom(WrongPublic), _, _),
		\+ read_private_key_pem(atom(WrongPrivate), _, _).

	test(crypto_key_pem_bundle, error(representation_error(pem))) :-
		integer::sequence(0, 31, Seed),
		write_private_key_pem(atom(Private), ed25519, Seed),
		write_public_key_pem(atom(Public), x25519, Seed),
		atom_concat(Public, Private, Bundle),
		read_public_key_pem(atom(Bundle), _, _).

	test(crypto_key_pem_private_bundle, error(representation_error(pem))) :-
		integer::sequence(0, 31, Seed),
		write_private_key_pem(atom(Private), ed25519, Seed),
		atom_concat(Private, Private, Bundle),
		read_private_key_pem(atom(Bundle), _, _).

	test(crypto_key_pem_invalid_der, fail) :-
		read_public_key_pem(atom('-----BEGIN PUBLIC KEY-----\nMAA=\n-----END PUBLIC KEY-----\n'), _, _).

	test(crypto_key_pem_invalid_base64, error(representation_error(base64))) :-
		read_private_key_pem(atom('-----BEGIN PRIVATE KEY-----\n!!!!\n-----END PRIVATE KEY-----\n'), _, _).

	test(crypto_key_pem_bad_boundary, error(representation_error(pem))) :-
		read_public_key_pem(atom('-----BEGIN PUBLIC KEY-----\nAA==\n-----END PRIVATE KEY-----\n'), _, _).

	test(crypto_key_pem_empty, error(representation_error(pem))) :-
		read_private_key_pem(codes([]), _, _).

	test(crypto_key_pem_source_variable, error(instantiation_error)) :-
		read_public_key_pem(_, _, _).

	test(crypto_key_pem_source_type, error(type_error(compound, text))) :-
		read_private_key_pem(text, _, _).

	test(crypto_key_pem_source_domain, error(domain_error(pem_source, text(a)))) :-
		read_public_key_pem(text(a), _, _).

	test(crypto_key_pem_read_algorithm_type, error(type_error(atom, 42))) :-
		read_private_key_pem(atom(''), 42, _).

	test(crypto_key_pem_write_algorithm_variable, error(instantiation_error)) :-
		write_private_key_pem(atom(_), _, [1]).

	test(crypto_key_pem_write_algorithm_type, error(type_error(atom, 42))) :-
		write_public_key_pem(atom(_), 42, [1]).

	test(crypto_key_pem_sink_variable, error(instantiation_error)) :-
		write_public_key_pem(_, x25519, [1]).

	test(crypto_key_pem_key_variable, error(instantiation_error)) :-
		write_private_key_pem(atom(_), xwing, _).

	test(crypto_key_pem_key_partial, error(instantiation_error)) :-
		write_public_key_pem(atom(_), mlkem768, [0| _]).

	test(crypto_key_pem_byte_variable, error(instantiation_error)) :-
		integer::sequence(1, 31, Tail),
		write_private_key_pem(atom(_), mldsa65, [_| Tail]).

	test(crypto_key_pem_key_type, error(type_error(list(byte,32), bad))) :-
		write_public_key_pem(atom(_), x25519, bad).

	test(crypto_key_pem_byte_type, error(type_error(integer, bad))) :-
		integer::sequence(1, 63, Tail),
		write_private_key_pem(atom(_), mlkem768, [bad| Tail]).

	test(crypto_key_pem_byte_domain, error(domain_error(byte, 256))) :-
		integer::sequence(1, 31, Tail),
		write_public_key_pem(atom(_), ed25519, [256| Tail]).

	test(crypto_key_pem_read_context, true(Caught == true)) :-
		catch(read_public_key_pem(codes([a]), _, _), error(type_error(integer, a), logtalk(read_public_key_pem(codes([a]), _, _), _)), Caught = true).

	test(crypto_key_pem_write_context, true(Caught == true)) :-
		integer::sequence(0, 31, Seed),
		catch(write_private_key_pem(file(_), xwing, Seed), error(instantiation_error, logtalk(write_private_key_pem(file(_), xwing, Seed), _)), Caught = true).

	check_key(Algorithm, Size, Digest) :-
		Last is Size - 1,
		integer::sequence(0, Last, Seed),
		write_private_key_pem(chars(Chars), Algorithm, Seed),
		read_private_key_pem(chars(Chars), PrivateAlgorithm, Decoded),
		PrivateAlgorithm == Algorithm, Decoded == Seed,
		(	Algorithm == x25519 ->
			crypto::x25519_public_key(Seed, Key)
		;	Algorithm::public_key(Seed, Key)
		),
		write_public_key_pem(codes(Codes), Algorithm, Key),
		(	nonvar(Digest) ->
			sha3_256::hash(Codes, Hash),
			Hash == Digest
		;	true
		),
		read_public_key_pem(codes(Codes), PublicAlgorithm, Restored),
		PublicAlgorithm == Algorithm, Restored == Key.

	check_private(Algorithm, Key, Text) :-
		read_private_key_pem(atom(Text), Algorithm, Decoded),
		Decoded == Key,
		write_private_key_pem(atom(Encoded), Algorithm, Key),
		Encoded == Text.

:- end_object.
