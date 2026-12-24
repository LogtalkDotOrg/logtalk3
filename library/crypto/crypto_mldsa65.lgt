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


:- category(crypto_mldsa65,
	complements(crypto)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'ML-DSA-65 signatures (FIPS 204) with private seeds. Requires unbounded integers. This portable implementation is not constant-time.'
	]).

	:- public(mldsa65_keypair/2).
	:- mode(mldsa65_keypair(-list(byte), -list(byte)), one_or_error).
	:- info(mldsa65_keypair/2, [
		comment is 'Generates a fresh 32-byte private seed and the corresponding 1952-byte public verification key.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'Required secure random bytes are unavailable' - resource_error(secure_random)
		]
	]).

	:- public(mldsa65_public_key/2).
	:- mode(mldsa65_public_key(+list(byte), -list(byte)), one_or_error).
	:- info(mldsa65_public_key/2, [
		comment is 'Derives the 1952-byte public key from a 32-byte private seed.',
		argnames is ['PrivateKey', 'PublicKey'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 32 with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'PrivateKey'),
			'An element ``Byte`` of the ``PrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``PrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(mldsa65_sign/3).
	:- mode(mldsa65_sign(+list(byte), +list(byte), -list(byte)), one_or_error).
	:- info(mldsa65_sign/3, [
		comment is 'Produces a detached 3309-byte ML-DSA-65 signature with an empty context and 32 fresh random bytes.',
		argnames is ['PrivateKey', 'Message', 'Signature'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 32 with an element ``Byte`` which is a variable' - instantiation_error,
			'``Message`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'PrivateKey'),
			'``Message`` is neither a partial list nor a list' - type_error(list(byte), 'Message'),
			'An element ``Byte`` of ``PrivateKey`` or ``Message`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of ``PrivateKey`` or ``Message`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(mldsa65_verify/3).
	:- mode(mldsa65_verify(+list(byte), +list(byte), +list(byte)), zero_or_one).
	:- info(mldsa65_verify/3, [
		comment is 'Verifies a detached ML-DSA-65 signature with an empty context. Fails for invalid signatures or malformed inputs.',
		argnames is ['PublicKey', 'Message', 'Signature']
	]).

	:- public(mldsa65_sign/4).
	:- mode(mldsa65_sign(+list(byte), +list(byte), -list(byte), +list(compound)), one_or_error).
	:- info(mldsa65_sign/4, [
		comment is 'Signs with optional context(Bytes) and deterministic(Boolean). Defaults to an empty context and hedged signing using 32 fresh random bytes.',
		argnames is ['PrivateKey', 'Message', 'Signature', 'Options'],
		exceptions is [
			'``PrivateKey`` is a partial list or a list of length 32 with an element ``Byte`` which is a variable' - instantiation_error,
			'``Message`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Options`` is not ground' - instantiation_error,
			'``PrivateKey`` is neither a partial list nor a list of length 32' - type_error(list(byte, 32), 'PrivateKey'),
			'``Message`` is neither a partial list nor a list' - type_error(list(byte), 'Message'),
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is not a list' - type_error(list(byte), 'Bytes'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'An element ``Byte`` of ``PrivateKey``, ``Message``, or ``Bytes`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Options`` is a list of compound terms but contains an unsupported or repeated option' - domain_error(mldsa65_options, 'Options'),
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is a list of more than 255 bytes' - domain_error(mldsa65_context, 'Bytes'),
			'An element ``Byte`` of ``PrivateKey``, ``Message``, or ``Bytes`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(mldsa65_verify/4).
	:- mode(mldsa65_verify(+list(byte), +list(byte), +list(byte), +list(compound)), zero_or_one_or_error).
	:- info(mldsa65_verify/4, [
		comment is 'Verifies a signature with optional context(Bytes). Invalid signatures and malformed byte inputs fail. Invalid options raise an error.',
		argnames is ['PublicKey', 'Message', 'Signature', 'Options'],
		exceptions is [
			'``Options`` is not ground' - instantiation_error,
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is not a list' - type_error(list(byte), 'Bytes'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'An element ``Byte`` of the ``Bytes`` list is not an integer' - type_error(integer, 'Byte'),
			'``Options`` is a list of compound terms but contains an unsupported or repeated option' - domain_error(mldsa65_options, 'Options'),
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is a list of more than 255 bytes' - domain_error(mldsa65_context, 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- private(mldsa65_options/5).
	:- mode(mldsa65_options(+list(compound), +atom, -list(byte), -boolean, +compound), one_or_error).
	:- info(mldsa65_options/5, [
		comment is 'Validates options shared by pure and composite ML-DSA-65 and prefixes the application context with its one-byte length.',
		argnames is ['Options', 'Operation', 'EncodedContext', 'Deterministic', 'Context'],
		exceptions is [
			'``Options`` is not ground' - instantiation_error,
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is not a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is not an integer' - type_error(integer, 'Byte'),
			'``Options`` contains a repeated option or an option unsupported for ``Operation``' - domain_error(mldsa65_options, 'Options'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Bytes`` in a ``context(Bytes)`` option of ``Options`` is a list of more than 255 bytes' - domain_error(mldsa65_context, 'Bytes')
		]
	]).

	:- uses(list, [
		append/2, append/3, length/2, reverse/2, take/4
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	mldsa65_keypair(PrivateKey, PublicKey) :-
		catch(secure_random::bytes(32, Seed), error(resource_error(secure_random), _), resource_error(secure_random)),
		PrivateKey = Seed,
		expand_key(Seed, _, PublicKey).

	mldsa65_public_key(PrivateKey, PublicKey) :-
		context(Context),
		check(list(byte, 32), PrivateKey, Context),
		expand_key(PrivateKey, _, PublicKey).

	mldsa65_sign(PrivateKey, Message, Signature) :-
		context(Context),
		sign(PrivateKey, Message, Signature, [], Context).

	mldsa65_sign(PrivateKey, Message, Signature, Options) :-
		context(Context),
		sign(PrivateKey, Message, Signature, Options, Context).

	sign(PrivateKey, Message, Signature, Options, Context) :-
		check(list(byte, 32), PrivateKey, Context),
		check(list(byte), Message, Context),
		mldsa65_options(Options, sign, EncodedContext, Deterministic, Context),
		(	Deterministic == true ->
			zeros(32, Random)
		;	catch(secure_random::bytes(32, Random), error(Error, logtalk(_, _)), throw(error(Error, Context)))
		),
		expand_key(PrivateKey, key(K, Matrix, S1, S2, T0), PublicKey),
		message_digest(PublicKey, [0| EncodedContext], Message, Mu),
		append([K, Random, Mu], Input),
		shake256(64)::digest(Input, MaskSeed),
		ntt_vector(S2, S2Hat),
		ntt_vector(T0, T0Hat),
		sign_loop(0, MaskSeed, Mu, key(Matrix, S1, S2Hat, T0Hat), Signature, Context).

	mldsa65_verify(PublicKey, Message, Signature) :-
		mldsa65_verify(PublicKey, Message, Signature, []).

	mldsa65_verify(PublicKey, Message, Signature, Options) :-
		context(Context),
		mldsa65_options(Options, verify, EncodedContext, _, Context),
		valid(list(byte, 1952), PublicKey),
		valid(list(byte, 3309), Signature),
		valid(list(byte), Message),
		verify_signature(PublicKey, [0| EncodedContext], Message, Signature).

	mldsa65_options(Options, Operation, [Size| Bytes], Deterministic, Context) :-
		check(ground(list(compound)), Options, Context),
		(	options(Options, Operation, Bytes, Deterministic) ->
			(	var(Bytes) -> Bytes = [] ; true ),
			(	var(Deterministic) -> Deterministic = false ; true )
		;	throw(error(domain_error(mldsa65_options, Options), Context))
		),
		check(list(byte), Bytes, Context),
		length(Bytes, Size),
		(	Size =< 255 ->
			true
		;	throw(error(domain_error(mldsa65_context, Bytes), Context))
		).

	options([], _, _, _).
	options([context(Value)| Options], Operation, Bytes, Deterministic) :-
		var(Bytes),
		Bytes = Value,
		options(Options, Operation, Bytes, Deterministic).
	options([deterministic(Value)| Options], sign, Bytes, Deterministic) :-
		var(Deterministic),
		(	Value == true -> true ; Value == false ),
		Deterministic = Value,
		options(Options, sign, Bytes, Deterministic).

	message_digest(PublicKey, Prefix, Message, Mu) :-
		shake256(64)::digest(PublicKey, Tr),
		append([Tr, Prefix, Message], Input),
		shake256(64)::digest(Input, Mu).

	% Algorithm 6. Vectors contain lists of 256 coefficients. A and
	% s1 are kept in the NTT domain for all signing attempts.
	expand_key(Seed, key(K, Matrix, S1Hat, S2, T0), PublicKey) :-
		append(Seed, [6,5], Input),
		shake256(128)::digest(Input, Expanded),
		take(32, Expanded, Rho, Rest),
		take(64, Rest, Sigma, K),
		expand_matrix(Rho, Matrix),
		sample_vector(5, 0, Sigma, secret, S1),
		sample_vector(6, 5, Sigma, secret, S2),
		ntt_vector(S1, S1Hat),
		matrix_product(Matrix, S1Hat, Product),
		round_vector(Product, S2, T1, T0),
		append(T1, High),
		pack(High, 10, 0, 0, Encoded),
		append(Rho, Encoded, PublicKey).

	% Power2Round with d = 13, low part in (-4096,4096].
	round_vector([], [], [], []).
	round_vector([P| Ps], [S| Ss], [H| Hs], [L| Ls]) :-
		round_poly(P, S, H, L),
		round_vector(Ps, Ss, Hs, Ls).

	round_poly([], [], [], []).
	round_poly([A| As], [B| Bs], [H| Hs], [L| Ls]) :-
		X is (A + B) mod 8380417,
		H is (X + 4095) >> 13,
		L is X - (H << 13),
		round_poly(As, Bs, Hs, Ls).

	% Algorithm 7. A failed bound check discards the entire attempt.
	% The next five mask nonces must all fit in two bytes.
	sign_loop(Counter, MaskSeed, Mu, Key, Signature, Context) :-
		(	Counter > 65531 ->
			throw(error(resource_error(mldsa65_signing_attempts), Context))
		;	sign_attempt(Counter, MaskSeed, Mu, Key, Candidate) ->
			Signature = Candidate
		;	Next is Counter + 5,
			sign_loop(Next, MaskSeed, Mu, Key, Signature, Context)
		).

	sign_attempt(Counter, MaskSeed, Mu, key(Matrix, S1, S2, T0), Signature) :-
		sample_vector(5, Counter, MaskSeed, mask, Y),
		ntt_vector(Y, YHat),
		matrix_product(Matrix, YHat, W),
		high_vector(W, W1),
		commitment(Mu, W1, Hash),
		challenge(Hash, C),
		response_vector(Y, S1, C, Z),
		residual_vector(W, S2, C, R),
		make_hints(R, T0, C, 0, Count, Indices, [], Ends),
		Padding is 55 - Count,
		zeros(Padding, Zeros),
		append(Z, Coefficients),
		pack(Coefficients, 20, 0, 0, Encoded),
		append([Hash, Encoded, Indices, Zeros, Ends], Signature).

	commitment(Mu, W1, Hash) :-
		append(W1, High),
		pack(High, 4, 0, 0, Encoded),
		append(Mu, Encoded, Input),
		shake256(48)::digest(Input, Hash).

	% Decompose with gamma2 = (q-1)/32. The last interval wraps to
	% high bits zero, with q-1 represented by (0,-1).
	decompose(X, High, Low) :-
		R is X mod 8380417,
		H is (R + 261887) // 523776,
		(	H =:= 16 ->
			High = 0,
			Low is R - 8380417
		;	High = H,
			Low is R - H * 523776
		).

	high_vector([], []).
	high_vector([P| Ps], [H| Hs]) :-
		high_bits(P, H),
		high_vector(Ps, Hs).

	high_bits([], []).
	high_bits([X| Xs], [H| Hs]) :-
		decompose(X, H, _),
		high_bits(Xs, Hs).

	% z = y + c*s1. Reject at gamma1 - beta, beta = 49*4.
	response_vector([], [], _, []).
	response_vector([Y| Ys], [S| Ss], C, [Z| Zs]) :-
		challenge_product(C, S, Product),
		response_poly(Y, Product, Z),
		response_vector(Ys, Ss, C, Zs).

	response_poly([], [], []).
	response_poly([Y| Ys], [P| Ps], [Z| Zs]) :-
		Z is (Y + P + 4190208) mod 8380417 - 4190208,
		abs(Z) < 524092,
		response_poly(Ys, Ps, Zs).

	% r = w - c*s2. Reject low bits at gamma2 - beta.
	residual_vector([], [], _, []).
	residual_vector([W| Ws], [S| Ss], C, [R| Rs]) :-
		challenge_product(C, S, Product),
		residual_poly(W, Product, R),
		residual_vector(Ws, Ss, C, Rs).

	residual_poly([], [], []).
	residual_poly([W| Ws], [P| Ps], [R| Rs]) :-
		R is W - P,
		decompose(R, _, Low),
		abs(Low) < 261692,
		residual_poly(Ws, Ps, Rs).

	% MakeHint(-c*t0, r+c*t0) and HintBitPack. The six cumulative
	% counts follow the 55 index bytes (including zero padding).
	make_hints([], [], _, N, N, Tail, Tail, []).
	make_hints([R| Rs], [T| Ts], C, N0, N, Indices, Tail, [End| Ends]) :-
		challenge_product(C, T, Product),
		hint_indices(R, Product, 0, N0, End, Indices, Rest),
		make_hints(Rs, Ts, C, End, N, Rest, Tail, Ends).

	hint_indices([], [], _, N, N, Tail, Tail).
	hint_indices([R| Rs], [P| Ps], I, N0, N, Indices, Tail) :-
		Centered is (P + 4190208) mod 8380417 - 4190208,
		abs(Centered) < 261888,
		decompose(R, H, _),
		Adjusted is R + Centered,
		decompose(Adjusted, H1, _),
		(	H =:= H1 ->
			Next = N0,
			Indices = Rest
		;	N0 < 55,
			Next is N0 + 1,
			Indices = [I| Rest]
		),
		J is I + 1,
		hint_indices(Rs, Ps, J, Next, N, Rest, Tail).

	% Algorithm 8. Decode and check all signature bounds before
	% expanding the public matrix.
	verify_signature(PublicKey, Prefix, Message, Signature) :-
		take(48, Signature, Hash, Rest),
		take(3200, Rest, EncodedZ, HintBytes),
		take(55, HintBytes, Indices, Ends),
		decode_hints(Ends, 0, Indices, Hints),
		unpack(EncodedZ, 20, 0, 0, Coefficients),
		bounded_response(Coefficients),
		polynomials(Coefficients, Z),
		take(32, PublicKey, Rho, EncodedT),
		unpack(EncodedT, 10, 0, 0, High),
		scale_public(High, Scaled),
		polynomials(Scaled, T),
		message_digest(PublicKey, Prefix, Message, Mu),
		challenge(Hash, C),
		expand_matrix(Rho, Matrix),
		ntt_vector(Z, ZHat),
		reconstruct(Matrix, ZHat, C, T, Hints, W1),
		commitment(Mu, W1, Expected),
		::constant_time_equal(Expected, Hash).

	decode_hints([], Offset, Padding, []) :-
		Remaining is 55 - Offset,
		zeros(Remaining, Padding).
	decode_hints([End| Ends], Offset, Indices, [Row| Rows]) :-
		End >= Offset, End =< 55,
		N is End - Offset,
		take(N, Indices, Row, Tail),
		increasing(Row, -1),
		decode_hints(Ends, End, Tail, Rows).

	increasing([], _).
	increasing([X| Xs], Previous) :-
		X > Previous,
		increasing(Xs, X).

	bounded_response([]).
	bounded_response([Z| Zs]) :-
		abs(Z) < 524092,
		bounded_response(Zs).

	scale_public([], []).
	scale_public([H| Hs], [X| Xs]) :-
		X is H << 13,
		scale_public(Hs, Xs).

	% Recover HighBits(A*z - c*t1*2^d) with the signer's hints.
	reconstruct([], _, _, [], [], []).
	reconstruct([Row| Rows], Z, C, [T| Ts], [Hint| Hints], [W| Ws]) :-
		dot_product(Row, Z, AZ),
		ntt(T, THat),
		subtract_product(AZ, C, THat, Difference),
		inverse_ntt(Difference, R),
		use_hints(R, 0, Hint, W),
		reconstruct(Rows, Z, C, Ts, Hints, Ws).

	subtract_product([], [], [], []).
	subtract_product([A| As], [B| Bs], [C| Cs], [X| Xs]) :-
		X is (A - B * C) mod 8380417,
		subtract_product(As, Bs, Cs, Xs).

	use_hints([], _, [], []).
	use_hints([R| Rs], I, Indices, [W| Ws]) :-
		decompose(R, H, Low),
		(	Indices = [I| Rest] ->
			(	Low > 0 ->
				W is (H + 1) mod 16
			;	W is (H + 15) mod 16
			)
		;	W = H,
			Rest = Indices
		),
		J is I + 1,
		use_hints(Rs, J, Rest, Ws).

	% ExpandA and RejNTTPoly. Each SHAKE128 block has 56 candidates.
	expand_matrix(Rho, Matrix) :-
		matrix_rows(0, Rho, Matrix).

	matrix_rows(6, _, []) :-
		!.
	matrix_rows(I, Rho, [Row| Rows]) :-
		matrix_columns(0, I, Rho, Row),
		Next is I + 1,
		matrix_rows(Next, Rho, Rows).

	matrix_columns(5, _, _, []) :-
		!.
	matrix_columns(J, I, Rho, [P| Ps]) :-
		append(Rho, [J,I], Input),
		xof(shake128(0), Input, State),
		uniform_poly(256, [], State, P),
		Next is J + 1,
		matrix_columns(Next, I, Rho, Ps).

	xof(Hash, Input, State) :-
		Hash::new_hash_state(Initial),
		Hash::update_hash_state(Initial, Input, Absorbed),
		Hash::final_xof_state(Absorbed, State).

	uniform_poly(0, _, _, []) :-
		!.
	uniform_poly(N, [], State, P) :-
		!,
		shake128(0)::squeeze(State, 168, Bytes, Next),
		uniform_poly(N, Bytes, Next, P).
	uniform_poly(N, [A,B,C| Bytes], State, P) :-
		X is A + (B << 8) + ((C /\ 127) << 16),
		(	X < 8380417 ->
			P = [X| Tail],
			Left is N - 1
		;	P = Tail,
			Left = N
		),
		uniform_poly(Left, Bytes, State, Tail).

	% ExpandS and ExpandMask use a two-byte little-endian nonce.
	sample_vector(0, _, _, _, []) :-
		!.
	sample_vector(N, Nonce, Seed, Kind, [P| Ps]) :-
		Lo is Nonce /\ 255,
		Hi is Nonce >> 8,
		append(Seed, [Lo,Hi], Input),
		(	Kind == secret ->
			xof(shake256(0), Input, State),
			bounded_poly(256, [], State, P)
		;	shake256(640)::digest(Input, Bytes),
			unpack(Bytes, 20, 0, 0, P)
		),
		Next is Nonce + 1,
		Left is N - 1,
		sample_vector(Left, Next, Seed, Kind, Ps).

	% RejBoundedPoly with eta = 4.
	bounded_poly(0, _, _, []) :-
		!.
	bounded_poly(N, [], State, P) :-
		!,
		shake256(0)::squeeze(State, 136, Bytes, Next),
		bounded_poly(N, Bytes, Next, P).
	bounded_poly(N, [B| Bytes], State, P) :-
		Lo is B /\ 15,
		Hi is B >> 4,
		nibble(Lo, N, N1, P, Tail),
		nibble(Hi, N1, Left, Tail, Rest),
		bounded_poly(Left, Bytes, State, Rest).

	nibble(X, N, Left, [Y| Ys], Ys) :-
		N > 0, X < 9,
		!,
		Y is 4 - X,
		Left is N - 1.
	nibble(_, N, N, Ys, Ys).

	% SampleInBall. At step I the list contains coefficients 0..I-1.
	% The selected coefficient moves to I and is replaced by a sign.
	challenge(Hash, CHat) :-
		xof(shake256(0), Hash, State),
		shake256(0)::squeeze(State, 136, Block, Next),
		take(8, Block, SignBytes, Random),
		sign_bits(SignBytes, Signs),
		zeros(207, Init),
		shuffle(207, Signs, Random, Next, Init, C),
		ntt(C, CHat).

	sign_bits([], 0).
	sign_bits([Byte| Bytes], Signs) :-
		sign_bits(Bytes, More),
		Signs is (More << 8) + Byte.

	shuffle(256, _, _, _, C, C) :-
		!.
	shuffle(I, Signs, [], State, P, C) :-
		!,
		shake256(0)::squeeze(State, 136, Bytes, Next),
		shuffle(I, Signs, Bytes, Next, P, C).
	shuffle(I, Signs, [J| Bytes], State, P, C) :-
		(	J =< I ->
			Sign is 1 - 2 * (Signs /\ 1),
			insert_sign(J, P, Sign, Q),
			Tail is Signs >> 1,
			Next is I + 1,
			shuffle(Next, Tail, Bytes, State, Q, C)
		;	shuffle(I, Signs, Bytes, State, P, C)
		).

	insert_sign(0, [], Sign, [Sign]) :-
		!.
	insert_sign(0, [X| Xs], Sign, [Sign| Ys]) :-
		!,
		append(Xs, [X], Ys).
	insert_sign(J, [X| Xs], Sign, [X| Ys]) :-
		Next is J - 1,
		insert_sign(Next, Xs, Sign, Ys).

	zeros(0, []) :-
		!.
	zeros(N, [0| Zs]) :-
		Next is N - 1,
		zeros(Next, Zs).

	% Little-endian bit packing. Only z (20 bits) uses a signed
	% representation. Its encoding is gamma1 minus the coefficient.
	pack(Xs, Width, Bits, Count, [Byte| Bytes]) :-
		Count >= 8,
		!,
		Byte is Bits /\ 255,
		Next is Bits >> 8,
		Left is Count - 8,
		pack(Xs, Width, Next, Left, Bytes).
	pack([], _, _, 0, []).
	pack([X| Xs], Width, Bits, Count, Bytes) :-
		(	Width =:= 20 -> Value is 524288 - X ; Value = X ),
		Next is Bits \/ (Value << Count),
		Size is Count + Width,
		pack(Xs, Width, Next, Size, Bytes).

	unpack(Bytes, Width, Bits, Count, [X| Xs]) :-
		Count >= Width,
		!,
		Value is Bits /\ ((1 << Width) - 1),
		(	Width =:= 20 -> X is 524288 - Value ; X = Value ),
		Next is Bits >> Width,
		Left is Count - Width,
		unpack(Bytes, Width, Next, Left, Xs).
	unpack([], _, _, 0, []).
	unpack([Byte| Bytes], Width, Bits, Count, Xs) :-
		Next is Bits \/ (Byte << Count),
		Size is Count + 8,
		unpack(Bytes, Width, Next, Size, Xs).

	polynomials([], []).
	polynomials([X| Xs], [P| Ps]) :-
		take(256, [X| Xs], P, Tail),
		polynomials(Tail, Ps).

	% NTT and inverse NTT (Algorithms 41 and 42). Each group uses
	% one root. The inverse traverses the roots in reverse order.
	ntt_vector([], []).
	ntt_vector([P| Ps], [Q| Qs]) :-
		ntt(P, Q),
		ntt_vector(Ps, Qs).

	ntt(P, Q) :-
		roots(Roots),
		transform(forward, 128, Roots, P, Q).

	inverse_ntt(P, Q) :-
		roots(Roots),
		reverse(Roots, Reversed),
		transform(inverse, 1, Reversed, P, Scaled),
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
			X is (A + T) mod 8380417,
			Y is (A - T) mod 8380417
		;	X is (A + B) mod 8380417,
			Y is (Root * (B - A)) mod 8380417
		),
		butterflies(As, Bs, Tail, Direction, Root, Xs, End1, Ys, End2).

	normalize([], []).
	normalize([X| Xs], [Y| Ys]) :-
		Y is (X * 8347681) mod 8380417,
		normalize(Xs, Ys).

	% Appendix B. 1753^BitRev8(i) mod 8380417, i = 1..255.
	roots([
		4808194, 3765607, 3761513, 5178923, 5496691, 5234739, 5178987, 7778734,
		3542485, 2682288, 2129892, 3764867, 7375178, 557458, 7159240, 5010068,
		4317364, 2663378, 6705802, 4855975, 7946292, 676590, 7044481, 5152541,
		1714295, 2453983, 1460718, 7737789, 4795319, 2815639, 2283733, 3602218,
		3182878, 2740543, 4793971, 5269599, 2101410, 3704823, 1159875, 394148,
		928749, 1095468, 4874037, 2071829, 4361428, 3241972, 2156050, 3415069,
		1759347, 7562881, 4805951, 3756790, 6444618, 6663429, 4430364, 5483103,
		3192354, 556856, 3870317, 2917338, 1853806, 3345963, 1858416, 3073009,
		1277625, 5744944, 3852015, 4183372, 5157610, 5258977, 8106357, 2508980,
		2028118, 1937570, 4564692, 2811291, 5396636, 7270901, 4158088, 1528066,
		482649, 1148858, 5418153, 7814814, 169688, 2462444, 5046034, 4213992,
		4892034, 1987814, 5183169, 1736313, 235407, 5130263, 3258457, 5801164,
		1787943, 5989328, 6125690, 3482206, 4197502, 7080401, 6018354, 7062739,
		2461387, 3035980, 621164, 3901472, 7153756, 2925816, 3374250, 1356448,
		5604662, 2683270, 5601629, 4912752, 2312838, 7727142, 7921254, 348812,
		8052569, 1011223, 6026202, 4561790, 6458164, 6143691, 1744507, 1753,
		6444997, 5720892, 6924527, 2660408, 6600190, 8321269, 2772600, 1182243,
		87208, 636927, 4415111, 4423672, 6084020, 5095502, 4663471, 8352605,
		822541, 1009365, 5926272, 6400920, 1596822, 4423473, 4620952, 6695264,
		4969849, 2678278, 4611469, 4829411, 635956, 8129971, 5925040, 4234153,
		6607829, 2192938, 6653329, 2387513, 4768667, 8111961, 5199961, 3747250,
		2296099, 1239911, 4541938, 3195676, 2642980, 1254190, 8368000, 2998219,
		141835, 8291116, 2513018, 7025525, 613238, 7070156, 6161950, 7921677,
		6458423, 4040196, 4908348, 2039144, 6500539, 7561656, 6201452, 6757063,
		2105286, 6006015, 6346610, 586241, 7200804, 527981, 5637006, 6903432,
		1994046, 2491325, 6987258, 507927, 7192532, 7655613, 6545891, 5346675,
		8041997, 2647994, 3009748, 5767564, 4148469, 749577, 4357667, 3980599,
		2569011, 6764887, 1723229, 1665318, 2028038, 1163598, 5011144, 3994671,
		8368538, 7009900, 3020393, 3363542, 214880, 545376, 7609976, 3105558,
		7277073, 508145, 7826699, 860144, 3430436, 140244, 6866265, 6195333,
		3123762, 2358373, 6187330, 5365997, 6663603, 2926054, 7987710, 8077412,
		3531229, 4405932, 4606686, 1900052, 7598542, 1054478, 7648983
	]).

	% Dimension 6 by 5. Fuse the five pointwise products in each row.
	matrix_product([], _, []).
	matrix_product([Row| Rows], Vector, [P| Ps]) :-
		dot_product(Row, Vector, Product),
		inverse_ntt(Product, P),
		matrix_product(Rows, Vector, Ps).

	dot_product([A,B,C,D,E], [V,W,X,Y,Z], Product) :-
		dot_product(A, B, C, D, E, V, W, X, Y, Z, Product).

	dot_product([], [], [], [], [], [], [], [], [], [], []).
	dot_product([A| As], [B| Bs], [C| Cs], [D| Ds], [E| Es], [V| Vs], [W| Ws], [X| Xs], [Y| Ys], [Z| Zs], [H| T]) :-
		H is (A*V + B*W + C*X + D*Y + E*Z) mod 8380417,
		dot_product(As, Bs, Cs, Ds, Es, Vs, Ws, Xs, Ys, Zs, T).

	challenge_product(C, P, Product) :-
		pointwise(C, P, Hat),
		inverse_ntt(Hat, Product).

	pointwise([], [], []).
	pointwise([X| Xs], [Y| Ys], [Z| Zs]) :-
		Z is (X * Y) mod 8380417,
		pointwise(Xs, Ys, Zs).

:- end_category.
