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


:- category(crypto_mlkem768,
	complements(crypto)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'ML-KEM-768 key encapsulation (FIPS 203) with 64-byte private seeds. Requires unbounded integers. This portable implementation is not constant-time.'
	]).

	:- public(mlkem768_keypair/2).
	:- mode(mlkem768_keypair(-list(byte), -list(byte)), one_or_error).
	:- info(mlkem768_keypair/2, [
		comment is 'Generates a fresh 64-byte private seed and the corresponding 1184-byte public encapsulation key.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'Secure random bytes are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(mlkem768_public_key/2).
	:- mode(mlkem768_public_key(+list(byte), -list(byte)), one_or_error).
	:- info(mlkem768_public_key/2, [
		comment is 'Derives the 1184-byte ML-KEM-768 public key from the 64-byte private seed (d followed by z).',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 64 with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'PrivateKey'),
			'An element ``Byte`` of the ``PrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(mlkem768_encapsulate/3).
	:- mode(mlkem768_encapsulate(+list(byte), -list(byte), -list(byte)), one_or_error).
	:- info(mlkem768_encapsulate/3, [
		comment is 'Checks the 1184-byte public key and encapsulates a fresh 32-byte shared secret, producing a 1088-byte ciphertext.',
		argnames is ['PublicKey', 'Ciphertext', 'SharedSecret'],
		exceptions is [
			'``PublicKey`` is a partial list or a list of length 1184 with an element ``Byte`` which is a variable' - instantiation_error,
			'``PublicKey`` is neither a partial list nor a list of length 1184' - type_error(list(byte, 1184), 'PublicKey'),
			'An element ``Byte`` of the ``PublicKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PublicKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``PublicKey`` contains a non-canonical coefficient' - domain_error(mlkem768_public_key, 'PublicKey'),
			'Secure random bytes are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(mlkem768_decapsulate/3).
	:- mode(mlkem768_decapsulate(+list(byte), +list(byte), -list(byte)), one_or_error).
	:- info(mlkem768_decapsulate/3, [
		comment is 'Decapsulates a 1088-byte ciphertext using the 64-byte private seed. Implicit rejection returns a replacement secret if the ciphertext fails the internal consistency check.',
		argnames is ['PrivateKey', 'Ciphertext', 'SharedSecret'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 64 with an element ``Byte`` which is a variable' - instantiation_error,
			'``Ciphertext`` is a partial list or a list of length 1088 with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 64' - type_error(list(byte, 64), 'PrivateKey'),
			'``Ciphertext`` is neither a partial list nor a list of length 1088' - type_error(list(byte, 1088), 'Ciphertext'),
			'An element ``Byte`` of ``PrivateKey`` or ``Ciphertext`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of ``PrivateKey`` or ``Ciphertext`` is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- private(mlkem768_expand_key/3).
	:- mode(mlkem768_expand_key(+list(byte), -compound, -list(byte)), one).
	:- info(mlkem768_expand_key/3, [
		comment is 'Expands a 64-byte seed into an opaque decapsulation key and the 1184-byte encoded public key.',
		argnames is ['Seed', 'ExpandedKey', 'PublicKey']
	]).

	:- private(mlkem768_decode_key/2).
	:- mode(mlkem768_decode_key(+list(byte), -compound), zero_or_one).
	:- info(mlkem768_decode_key/2, [
		comment is 'Decodes a 1184-byte public key into an opaque encapsulation key. Fails if a coefficient is non-canonical.',
		argnames is ['PublicKey', 'DecodedKey']
	]).

	:- private(mlkem768_encapsulate_derand/4).
	:- mode(mlkem768_encapsulate_derand(+compound, +list(byte), -list(byte), -list(byte)), one).
	:- info(mlkem768_encapsulate_derand/4, [
		comment is 'Encapsulates using a decoded public key and 32 bytes of caller-supplied randomness.',
		argnames is ['DecodedKey', 'Message', 'Ciphertext', 'SharedSecret']
	]).

	:- private(mlkem768_decapsulate_expanded/3).
	:- mode(mlkem768_decapsulate_expanded(+compound, +list(byte), -list(byte)), one).
	:- info(mlkem768_decapsulate_expanded/3, [
		comment is 'Decapsulates a 1088-byte ciphertext using the expanded private key with implicit rejection.',
		argnames is ['ExpandedKey', 'Ciphertext', 'SharedSecret']
	]).

	:- uses(list, [
		append/2, append/3, drop/3, reverse/2, take/4
	]).

	:- uses(type, [
		check/3
	]).

	mlkem768_keypair(PrivateKey, PublicKey) :-
		catch(secure_random::bytes(64, Seed), error(resource_error(secure_random), _), resource_error(secure_random)),
		PrivateKey = Seed,
		mlkem768_expand_key(Seed, _, PublicKey).

	mlkem768_public_key(PrivateKey, PublicKey) :-
		context(Context),
		check(list(byte, 64), PrivateKey, Context),
		mlkem768_expand_key(PrivateKey, _, PublicKey).

	mlkem768_encapsulate(PublicKey, Ciphertext, SharedSecret) :-
		context(Context),
		check(list(byte, 1184), PublicKey, Context),
		(	mlkem768_decode_key(PublicKey, DecodedKey) ->
			catch(secure_random::bytes(32, Message), error(resource_error(secure_random), _), resource_error(secure_random)),
			mlkem768_encapsulate_derand(DecodedKey, Message, Ciphertext, SharedSecret)
		;	domain_error(mlkem768_public_key, PublicKey)
		).

	mlkem768_decapsulate(PrivateKey, Ciphertext, SharedSecret) :-
		context(Context),
		check(list(byte, 64), PrivateKey, Context),
		check(list(byte, 1088), Ciphertext, Context),
		mlkem768_expand_key(PrivateKey, ExpandedKey, _),
		mlkem768_decapsulate_expanded(ExpandedKey, Ciphertext, SharedSecret).

	% ML-KEM-768 parameters (FIPS 203, k = 3,
	% eta1 = eta2 = 2, du = 10, dv = 4). A polynomial is a list of
	% 256 coefficients, a vector a list of three polynomials.

	% Algorithms 13 and 16. Keep the NTT vectors and the public matrix
	% for re-encryption during decapsulation. Only the seed is exported.
	mlkem768_expand_key(Seed, key(S, T, Matrix, Z, PublicKey), PublicKey) :-
		take(32, Seed, D, Z),
		append(D, [3], Input),
		sha3_512::digest(Input, Seeds),
		take(32, Seeds, Rho, Sigma),
		mlkem_matrix(Rho, Matrix),
		noise_vector(Sigma, 0, Secret),
		noise_vector(Sigma, 3, Error),
		ntt_vector(Secret, S),
		ntt_vector(Error, E),
		matrix_product(Matrix, S, Product),
		add_vectors(Product, E, T),
		encode_vector(12, T, Encoded),
		append(Encoded, Rho, PublicKey).

	% The 12-bit decoder enforces the encapsulation key modulus check
	% (section 7.2) before the public key is used.
	mlkem768_decode_key(PublicKey, public_key(PublicKey, T, Rho)) :-
		take(1152, PublicKey, Encoded, Rho),
		decode_vector(12, Encoded, T).

	% Algorithm 17
	mlkem768_encapsulate_derand(public_key(PublicKey, T, Rho), Message, Ciphertext, Secret) :-
		mlkem_matrix(Rho, Matrix),
		mlkem_encapsulate(PublicKey, T, Matrix, Message, Ciphertext, Secret).

	mlkem_encapsulate(PublicKey, T, Matrix, Message, Ciphertext, Secret) :-
		sha3_256::digest(PublicKey, Hash),
		append(Message, Hash, Input),
		sha3_512::digest(Input, Expanded),
		take(32, Expanded, Secret, Coins),
		encrypt(T, Matrix, Message, Coins, Ciphertext).

	% Algorithm 18. Always compute both secrets and compare the entire
	% ciphertext. The accumulated OR of byte differences is in 0..255.
	mlkem768_decapsulate_expanded(key(S, T, Matrix, Z, PublicKey), Ciphertext, Secret) :-
		decrypt(S, Ciphertext, Message),
		mlkem_encapsulate(PublicKey, T, Matrix, Message, Reencrypted, Candidate),
		append(Z, Ciphertext, Input),
		shake256(32)::digest(Input, Rejected),
		::constant_time_difference(Ciphertext, Reencrypted, 0, Difference),
		Mask is (Difference - 1) >> 8,
		select_secret(Candidate, Rejected, Mask, Secret).

	select_secret([], [], _, []).
	select_secret([A| As], [B| Bs], Mask, [Byte| Bytes]) :-
		Byte is xor(B, Mask /\ xor(A, B)),
		select_secret(As, Bs, Mask, Bytes).

	% Algorithm 14
	encrypt(T, Matrix, Message, Coins, Ciphertext) :-
		noise_vector(Coins, 0, Random),
		noise_vector(Coins, 3, Error1),
		noise(Coins, 6, Error2),
		ntt_vector(Random, Y),
		transpose(Matrix, Transpose),
		matrix_product(Transpose, Y, Product),
		inverse_vector(Product, Coefficients),
		add_vectors(Coefficients, Error1, U),
		dot_product(T, Y, Dot),
		inverse_ntt(Dot, Plain),
		decode(1, Message, Mu),
		add_polynomials(Plain, Error2, Noisy),
		add_polynomials(Noisy, Mu, V),
		encode_vector(10, U, C1),
		encode(4, V, C2),
		append(C1, C2, Ciphertext).

	% Algorithm 15
	decrypt(S, Ciphertext, Message) :-
		take(960, Ciphertext, C1, C2),
		decode_vector(10, C1, U),
		decode(4, C2, V),
		ntt_vector(U, UHat),
		dot_product(S, UHat, Dot),
		inverse_ntt(Dot, Product),
		subtract_polynomials(V, Product, Mu),
		encode(1, Mu, Message).

	% Algorithm 7. Each 168-byte SHAKE128 block contains exactly 56
	% pairs of 12-bit candidates. Continue squeezing until 256 are kept.
	mlkem_matrix(Rho, [A, B, C]) :-
		matrix_row(Rho, 0, A),
		matrix_row(Rho, 1, B),
		matrix_row(Rho, 2, C).

	matrix_row(Rho, I, [A, B, C]) :-
		sample_ntt(Rho, I, 0, A),
		sample_ntt(Rho, I, 1, B),
		sample_ntt(Rho, I, 2, C).

	sample_ntt(Rho, I, J, Polynomial) :-
		shake128(0)::new_hash_state(State0),
		shake128(0)::update_hash_state(State0, Rho, State1),
		shake128(0)::update_hash_state(State1, [J,I], State),
		shake128(0)::final_xof_state(State, Output),
		sample_coefficients(256, [], Output, Polynomial).

	sample_coefficients(0, _, _, []) :-
		!.
	sample_coefficients(Count, [], Output0, Coefficients) :-
		!,
		shake128(0)::squeeze(Output0, 168, Bytes, Output),
		sample_coefficients(Count, Bytes, Output, Coefficients).
	sample_coefficients(Count, [A,B,C| Bytes], Output, Coefficients) :-
		X is A + ((B /\ 15) << 8),
		Y is (B >> 4) + (C << 4),
		accept_coefficient(X, Count, Count1, Coefficients, Tail),
		accept_coefficient(Y, Count1, Count2, Tail, Rest),
		sample_coefficients(Count2, Bytes, Output, Rest).

	accept_coefficient(X, Count, Remaining, [X| Tail], Tail) :-
		Count > 0, X < 3329,
		!,
		Remaining is Count - 1.
	accept_coefficient(_, Count, Count, Tail, Tail).

	% Algorithm 8. Each nibble supplies two pairs of bits for CBD(2).
	noise_vector(Seed, Counter, [A, B, C]) :-
		Next is Counter + 1,
		Last is Counter + 2,
		noise(Seed, Counter, A),
		noise(Seed, Next, B),
		noise(Seed, Last, C).

	noise(Seed, Counter, Polynomial) :-
		append(Seed, [Counter], Input),
		shake256(128)::digest(Input, Bytes),
		sample_noise(Bytes, Polynomial).

	sample_noise([], []).
	sample_noise([Byte| Bytes], [X,Y| Rest]) :-
		Pairs is (Byte /\ 0x55) + ((Byte >> 1) /\ 0x55),
		X is (Pairs /\ 3) - ((Pairs >> 2) /\ 3),
		Y is ((Pairs >> 4) /\ 3) - (Pairs >> 6),
		sample_noise(Bytes, Rest).

	% Algorithms 5 and 6. Pack coefficients least significant bit first.
	% The 12-bit public key encoding omits compression. For d < 12,
	% compression and decompression use integer rounding (section 4.2.1).
	encode_vector(Width, Vector, Bytes) :-
		append(Vector, Coefficients),
		encode(Width, Coefficients, Bytes).

	decode_vector(Width, Bytes, [A, B, C]) :-
		decode(Width, Bytes, Coefficients),
		take(256, Coefficients, A, Rest),
		take(256, Rest, B, C).

	encode(Width, Coefficients, Bytes) :-
		pack(Coefficients, Width, 0, 0, Bytes).

	pack(Coefficients, Width, Bits, Count, [Byte| Bytes]) :-
		Count >= 8,
		!,
		Byte is Bits /\ 255,
		Next is Bits >> 8,
		Left is Count - 8,
		pack(Coefficients, Width, Next, Left, Bytes).
	pack([], _, _, 0, []).
	pack([X| Xs], Width, Bits, Count, Bytes) :-
		(	Width =:= 12 ->
			Value = X
		;	Value is (((X << Width) + 1664) // 3329) /\ ((1 << Width) - 1)
		),
		Next is Bits \/ (Value << Count),
		Size is Count + Width,
		pack(Xs, Width, Next, Size, Bytes).

	decode(Width, Bytes, Coefficients) :-
		unpack(Bytes, Width, 0, 0, Coefficients).

	unpack(Bytes, Width, Bits, Count, [X| Xs]) :-
		Count >= Width,
		!,
		Value is Bits /\ ((1 << Width) - 1),
		(	Width =:= 12 ->
			Value < 3329,
			X = Value
		;	X is (3329 * Value + (1 << (Width - 1))) >> Width
		),
		Next is Bits >> Width,
		Left is Count - Width,
		unpack(Bytes, Width, Next, Left, Xs).
	unpack([], _, _, 0, []).
	unpack([Byte| Bytes], Width, Bits, Count, Xs) :-
		Next is Bits \/ (Byte << Count),
		Size is Count + 8,
		unpack(Bytes, Width, Next, Size, Xs).

	% Algorithms 9 and 10. Process complete layers in order, consuming
	% one root per butterfly group. Inverse layers use the reversed roots.
	ntt_vector([], []).
	ntt_vector([P| Ps], [Q| Qs]) :-
		ntt(P, Q),
		ntt_vector(Ps, Qs).

	inverse_vector([], []).
	inverse_vector([P| Ps], [Q| Qs]) :-
		inverse_ntt(P, Q),
		inverse_vector(Ps, Qs).

	ntt(P, Q) :-
		roots(Roots),
		transform(forward, 128, Roots, P, Q).

	inverse_ntt(P, Q) :-
		roots(Roots),
		reverse(Roots, Reversed),
		transform(inverse, 2, Reversed, P, Scaled),
		normalize(Scaled, Q).

	transform(_, _, [], P, P) :-
		!.
	transform(Direction, Half, Roots, Input, Output) :-
		layer(Input, Half, Direction, Roots, Rest, Next),
		(	Direction == forward ->
			Size is Half // 2
		;	Size is Half * 2
		),
		transform(Direction, Size, Rest, Next, Output).

	layer([], _, _, Roots, Roots, []).
	layer([X| Xs], Half, Direction, [Root| Roots], Remaining, Output) :-
		take(Half, [X| Xs], Left, Right),
		butterflies(Left, Right, Tail, Direction, Root, Output, Middle, Middle, End),
		layer(Tail, Half, Direction, Roots, Remaining, End).

	butterflies([], Tail, Tail, _, _, End1, End1, End2, End2).
	butterflies([A| As], [B| Bs], Tail, Direction, Root, [X| Xs], End1, [Y| Ys], End2) :-
		(	Direction == forward ->
			T is Root * B,
			X is (A + T) mod 3329,
			Y is (A - T) mod 3329
		;	X is (A + B) mod 3329,
			Y is (Root * (B - A)) mod 3329
		),
		butterflies(As, Bs, Tail, Direction, Root, Xs, End1, Ys, End2).

	normalize([], []).
	normalize([X| Xs], [Y| Ys]) :-
		Y is (X * 3303) mod 3329,
		normalize(Xs, Ys).

	% Appendix A, zeta^BitRev7(i) mod 3329 for i = 1..127, zeta = 17.
	roots([
		1729, 2580, 3289, 2642, 630, 1897, 848, 1062,
		1919, 193, 797, 2786, 3260, 569, 1746, 296,
		2447, 1339, 1476, 3046, 56, 2240, 1333, 1426,
		2094, 535, 2882, 2393, 2879, 1974, 821, 289,
		331, 3253, 1756, 1197, 2304, 2277, 2055, 650,
		1977, 2513, 632, 2865, 33, 1320, 1915, 2319,
		1435, 807, 452, 1438, 2868, 1534, 2402, 2647,
		2617, 1481, 648, 2474, 3110, 1227, 910, 17,
		2761, 583, 2649, 1637, 723, 2288, 1100, 1409,
		2662, 3281, 233, 756, 2156, 3015, 3050, 1703,
		1651, 2789, 1789, 1847, 952, 1461, 2687, 939,
		2308, 2437, 2388, 733, 2337, 268, 641, 1584,
		2298, 2037, 3220, 375, 2549, 2090, 1645, 1063,
		319, 2773, 757, 2099, 561, 2466, 2594, 2804,
		1092, 403, 1026, 1143, 2150, 2775, 886, 1722,
		1212, 1874, 1029, 2110, 2935, 885, 2154
	]).

	transpose([[A,B,C],[D,E,F],[G,H,I]], [[A,D,G],[B,E,H],[C,F,I]]).

	matrix_product([], _, []).
	matrix_product([Row| Rows], Vector, [P| Ps]) :-
		dot_product(Row, Vector, P),
		matrix_product(Rows, Vector, Ps).

	dot_product([A,B,C], [X,Y,Z], Product) :-
		roots(Roots),
		drop(63, Roots, Factors),
		multiply(A, X, Factors, AX),
		multiply(B, Y, Factors, BY),
		multiply(C, Z, Factors, CZ),
		add_polynomials(AX, BY, Sum),
		add_polynomials(Sum, CZ, Product).

	% Algorithms 11 and 12. Successive quadratic factors use opposite
	% signs of the same root from the last layer of the transform.
	multiply([], [], [], []).
	multiply([A,B,C,D| As], [E,F,G,H| Bs], [Root| Roots], [W,X,Y,Z| Cs]) :-
		W is (A * E + Root * B * F) mod 3329,
		X is (A * F + B * E) mod 3329,
		Y is (C * G - Root * D * H) mod 3329,
		Z is (C * H + D * G) mod 3329,
		multiply(As, Bs, Roots, Cs).

	add_vectors([], [], []).
	add_vectors([A| As], [B| Bs], [C| Cs]) :-
		add_polynomials(A, B, C),
		add_vectors(As, Bs, Cs).

	add_polynomials([], [], []).
	add_polynomials([A| As], [B| Bs], [C| Cs]) :-
		C is (A + B) mod 3329,
		add_polynomials(As, Bs, Cs).

	subtract_polynomials([], [], []).
	subtract_polynomials([A| As], [B| Bs], [C| Cs]) :-
		C is (A - B) mod 3329,
		subtract_polynomials(As, Bs, Cs).

:- end_category.
