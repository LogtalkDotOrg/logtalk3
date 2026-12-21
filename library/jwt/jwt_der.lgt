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


:- object(jwt_der(_Representation_),
	imports(jwt_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'DER and PEM helpers for JWK public keys and JOSE signatures.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(valid_public_key/2).
	:- mode(valid_public_key(+term, +atom), zero_or_one).
	:- info(valid_public_key/2, [
		comment is 'Checks the public key material for the given signature algorithm without encoding a PEM file.',
		argnames is ['Key', 'Algorithm']
	]).

	:- public(public_key_pem/2).
	:- mode(public_key_pem(+term, -atom), one_or_error).
	:- info(public_key_pem/2, [
		comment is 'Converts a supported JWK public key into PEM SubjectPublicKeyInfo text.',
		argnames is ['Key', 'PEM'],
		exceptions is [
			'``Key`` is not a supported RSA or P-256 EC public JWK' - domain_error(jwt_jwk_public_key, 'Key'),
			'``Key`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(es256_signature_der/2).
	:- mode(es256_signature_der(+list(byte), -list(byte)), one_or_error).
	:- info(es256_signature_der/2, [
		comment is 'Converts a raw JOSE ES256 signature into DER-encoded ASN.1 form.',
		argnames is ['Signature', 'DER'],
		exceptions is [
			'``Signature`` is not a 64-byte raw ES256 signature' - domain_error(jwt_es256_signature, 'Signature')
		]
	]).

	:- uses(list, [
		append/2, append/3, length/2, take/4
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	valid_public_key(Key, 'RS256') :-
		^^json_atom_member(kty, Key, 'RSA'),
		catch(rsa_public_key_bytes(Key, _, _), error(representation_error(base64), _), fail).
	valid_public_key(Key, 'ES256') :-
		^^json_atom_member(kty, Key, 'EC'),
		^^json_atom_member(crv, Key, 'P-256'),
		catch(ec_public_key_bytes(Key, _, _), error(representation_error(base64), _), fail).

	public_key_pem(Key, PEM) :-
		^^json_atom_member(kty, Key, 'RSA'),
		!,
		( 	rsa_public_key_bytes(Key, NBytes, EBytes) ->
			true
		; 	domain_error(jwt_jwk_public_key, Key)
		),
		asn1_integer(NBytes, NInteger),
		asn1_integer(EBytes, EInteger),
		asn1_sequence([NInteger, EInteger], RSAPublicKey),
		asn1_oid([42,134,72,134,247,13,1,1,1], RSAEncryptionOID),
		asn1_null(ASN1Null),
		asn1_sequence([RSAEncryptionOID, ASN1Null], Algorithm),
		asn1_bit_string(RSAPublicKey, BitString),
		asn1_sequence([Algorithm, BitString], SPKI),
		pem('PUBLIC KEY', SPKI, PEM).
	public_key_pem(Key, PEM) :-
		^^json_atom_member(kty, Key, 'EC'),
		^^json_atom_member(crv, Key, 'P-256'),
		!,
		( 	ec_public_key_bytes(Key, XBytes, YBytes) ->
			true
		; 	domain_error(jwt_jwk_public_key, Key)
		),
		append([0x04| XBytes], YBytes, Point),
		asn1_oid([42,134,72,206,61,2,1], ECPublicKeyOID),
		asn1_oid([42,134,72,206,61,3,1,7], Prime256v1OID),
		asn1_sequence([ECPublicKeyOID, Prime256v1OID], Algorithm),
		asn1_bit_string(Point, BitString),
		asn1_sequence([Algorithm, BitString], SPKI),
		pem('PUBLIC KEY', SPKI, PEM).
	public_key_pem(Key, _) :-
		domain_error(jwt_jwk_public_key, Key).

	es256_signature_der(Signature, DER) :-
		length(Signature, 64),
		!,
		take(32, Signature, RBytes, SBytes),
		asn1_integer(RBytes, RInteger),
		asn1_integer(SBytes, SInteger),
		asn1_sequence([RInteger, SInteger], DER).
	es256_signature_der(Signature, _) :-
		domain_error(jwt_es256_signature, Signature).

	rsa_public_key_bytes(Key, NBytes, EBytes) :-
		^^json_atom_member(n, Key, NAtom),
		^^json_atom_member(e, Key, EAtom),
		^^base64url_atom_bytes(NAtom, NBytes),
		^^base64url_atom_bytes(EAtom, EBytes),
		base64url_uint(NBytes, N),
		base64url_uint(EBytes, E),
		valid_rsa_public_key(NBytes, N, EBytes, E).

	ec_public_key_bytes(Key, XBytes, YBytes) :-
		^^json_atom_member(x, Key, XAtom),
		^^json_atom_member(y, Key, YAtom),
		^^base64url_atom_bytes(XAtom, XBytes),
		^^base64url_atom_bytes(YAtom, YBytes),
		length(XBytes, 32),
		length(YBytes, 32),
		valid_p256_point(XBytes, YBytes).

	base64url_uint(Bytes, Integer) :-
		minimal_unsigned_bytes(Bytes),
		unsigned_bytes_integer(Bytes, Integer),
		Integer > 0.

	minimal_unsigned_bytes([0| [_| _]]) :-
		!,
		fail.
	minimal_unsigned_bytes([_| _]).

	unsigned_bytes_integer(Bytes, Integer) :-
		unsigned_bytes_integer(Bytes, 0, Integer).

	unsigned_bytes_integer([], Integer, Integer).
	unsigned_bytes_integer([Byte| Bytes], Acc, Integer) :-
		Next is Acc * 256 + Byte,
		unsigned_bytes_integer(Bytes, Next, Integer).

	valid_rsa_public_key(NBytes, N, EBytes, E) :-
		valid_rsa_modulus_size(NBytes),
		last_byte_odd(NBytes),
		last_byte_odd(EBytes),
		E > 1,
		E < N.

	valid_rsa_modulus_size(NBytes) :-
		length(NBytes, Length),
		( 	Length > 256 ->
			true
		; 	Length == 256,
			NBytes = [First| _],
			First >= 128
		).

	last_byte_odd([Byte]) :-
		!,
		1 =:= Byte mod 2.
	last_byte_odd([_| Bytes]) :-
		last_byte_odd(Bytes).

	valid_p256_point(XBytes, YBytes) :-
		unsigned_bytes_integer(XBytes, X),
		unsigned_bytes_integer(YBytes, Y),
		p256_prime(P),
		p256_b(B),
		0 =< X,
		X < P,
		0 =< Y,
		Y < P,
		Left is (Y * Y) mod P,
		X2 is (X * X) mod P,
		X3 is (X2 * X) mod P,
		Right is (X3 - 3 * X + B) mod P,
		Left =:= Right.

	p256_prime(115792089210356248762697446949407573530086143415290314195533631308867097853951).

	p256_b(41058363725152142129326129780047268409114441015993725554835256314039467401291).

	asn1_sequence(Elements, [0x30| DER]) :-
		append(Elements, Content),
		asn1_length(Content, Length),
		append(Length, Content, DER).

	asn1_integer(Bytes0, [0x02| DER]) :-
		strip_leading_zeroes(Bytes0, Bytes1),
		positive_integer_bytes(Bytes1, Bytes),
		asn1_length(Bytes, Length),
		append(Length, Bytes, DER).

	asn1_null([0x05, 0x00]).

	asn1_oid(Identifier, [0x06| DER]) :-
		asn1_length(Identifier, Length),
		append(Length, Identifier, DER).

	asn1_bit_string(Bytes, [0x03| DER]) :-
		asn1_length([0| Bytes], Length),
		append(Length, [0| Bytes], DER).

	asn1_length(Content, [Length]) :-
		length(Content, Length),
		Length < 128,
		!.
	asn1_length(Content, [Prefix| LengthBytes]) :-
		length(Content, Length),
		integer_bytes(Length, LengthBytes),
		length(LengthBytes, LengthLength),
		Prefix is 0x80 + LengthLength.

	integer_bytes(Integer, Bytes) :-
		integer_bytes(Integer, [], Bytes).

	integer_bytes(0, [], [0]) :-
		!.
	integer_bytes(0, Bytes, Bytes) :-
		!.
	integer_bytes(Integer, Acc, Bytes) :-
		Byte is Integer /\ 0xff,
		Next is Integer >> 8,
		integer_bytes(Next, [Byte| Acc], Bytes).

	strip_leading_zeroes([0, Byte| Bytes], Stripped) :-
		Byte < 128,
		!,
		strip_leading_zeroes([Byte| Bytes], Stripped).
	strip_leading_zeroes(Bytes, Bytes).

	positive_integer_bytes([], [0]) :-
		!.
	positive_integer_bytes([Byte| Bytes], [0, Byte| Bytes]) :-
		Byte >= 128,
		!.
	positive_integer_bytes(Bytes, Bytes).

	pem(Label, DER, PEM) :-
		base64::generate(atom(Base64), DER),
		atomic_list_concat(['-----BEGIN ', Label, '-----\n', Base64, '\n-----END ', Label, '-----\n'], PEM).

:- end_object.


:- object(jwt_der,
	extends(jwt_der(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt_der object using atoms for JSON text.'
	]).

:- end_object.
