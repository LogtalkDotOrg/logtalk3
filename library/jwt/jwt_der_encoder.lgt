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


:- category(jwt_der_encoder).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Shared DER encoding of JWK public key material and raw JOSE signatures.'
	]).

	:- protected(rsa_public_key_pem/3).
	:- mode(rsa_public_key_pem(+list(byte), +list(byte), -atom), one).
	:- info(rsa_public_key_pem/3, [
		comment is 'Encodes the RSA modulus and exponent as a PEM SubjectPublicKeyInfo.',
		argnames is ['Modulus', 'Exponent', 'PEM']
	]).

	:- protected(p256_public_key_pem/3).
	:- mode(p256_public_key_pem(+list(byte), +list(byte), -atom), one).
	:- info(p256_public_key_pem/3, [
		comment is 'Encodes uncompressed P-256 point coordinates as a PEM SubjectPublicKeyInfo.',
		argnames is ['X', 'Y', 'PEM']
	]).

	:- protected(encode_es256_signature/3).
	:- mode(encode_es256_signature(+list(byte), +atom, -list(byte)), one_or_error).
	:- info(encode_es256_signature/3, [
		comment is 'Encodes the two unsigned components of a raw ES256 signature using the specified error domain.',
		argnames is ['Signature', 'Domain', 'DER'],
		exceptions is [
			'``Domain`` is ``jwt_es256_signature`` and ``Signature`` is not a list of exactly 64 bytes' - domain_error(jwt_es256_signature, 'Signature'),
			'``Domain`` is ``open_id_es256_signature`` and ``Signature`` is not a list of exactly 64 bytes' - domain_error(open_id_es256_signature, 'Signature')
		]
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	rsa_public_key_pem(Modulus, Exponent, PEM) :-
		der::generate(sequence([unsigned_integer(Modulus), unsigned_integer(Exponent)]), Key),
		public_key_info([oid([1,2,840,113549,1,1,1]), null], Key, PEM).

	p256_public_key_pem(X, Y, PEM) :-
		list::append([0x04| X], Y, Point),
		public_key_info([oid([1,2,840,10045,2,1]), oid([1,2,840,10045,3,1,7])], Point, PEM).

	public_key_info(Algorithm, Key, PEM) :-
		der::generate(sequence([sequence(Algorithm), bit_string(0, Key)]), DER),
		base64::generate(atom(Base64), DER),
		atomic_list_concat(['-----BEGIN PUBLIC KEY-----\n', Base64, '\n-----END PUBLIC KEY-----\n'], PEM).

	encode_es256_signature(Signature, Domain, DER) :-
		(	type::valid(list(byte, 64), Signature) ->
			list::take(32, Signature, R, S),
			der::generate(sequence([unsigned_integer(R), unsigned_integer(S)]), DER)
		;	domain_error(Domain, Signature)
		).

:- end_category.
