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


:- object(open_id_der(_Representation_),
	imports((open_id_helpers(_Representation_), jwt_der_encoder))).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'DER and PEM helpers for OpenID Connect JWT signature verification.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(public_key_pem/2).
	:- mode(public_key_pem(+term, -atom), one_or_error).
	:- info(public_key_pem/2, [
		comment is 'Converts a supported JWK public key into PEM SubjectPublicKeyInfo text.',
		argnames is ['Key', 'PEM'],
		exceptions is [
			'``Key`` is not a supported RSA or P-256 EC public JWK' - domain_error(open_id_jwk_public_key, 'Key'),
			'``Key`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(es256_signature_der/2).
	:- mode(es256_signature_der(+list(byte), -list(byte)), one_or_error).
	:- info(es256_signature_der/2, [
		comment is 'Converts a raw ES256 signature into DER-encoded ASN.1 form.',
		argnames is ['Signature', 'DER'],
		exceptions is [
			'``Signature`` is not a 64-byte raw ES256 signature' - domain_error(open_id_es256_signature, 'Signature')
		]
	]).

	public_key_pem(Key, PEM) :-
		^^json_atom_member(kty, Key, 'RSA'),
		!,
		^^json_atom_member(n, Key, NAtom),
		^^json_atom_member(e, Key, EAtom),
		rsa_component(NAtom, NBytes),
		rsa_component(EAtom, EBytes),
		^^rsa_public_key_pem(NBytes, EBytes, PEM).
	public_key_pem(Key, PEM) :-
		^^json_atom_member(kty, Key, 'EC'),
		^^json_atom_member(crv, Key, 'P-256'),
		!,
		^^json_atom_member(x, Key, XAtom),
		^^json_atom_member(y, Key, YAtom),
		^^base64url_atom_bytes(XAtom, XBytes),
		^^base64url_atom_bytes(YAtom, YBytes),
		^^p256_public_key_pem(XBytes, YBytes, PEM).
	public_key_pem(Key, _) :-
		domain_error(open_id_jwk_public_key, Key).

	es256_signature_der(Signature, DER) :-
		^^encode_es256_signature(Signature, open_id_es256_signature, DER).

	% Preserve the OpenID helper's conversion of an empty magnitude to zero.
	rsa_component(Atom, Bytes) :-
		^^base64url_atom_bytes(Atom, Magnitude),
		(	Magnitude == [] -> Bytes = [0] ; Bytes = Magnitude ).

:- end_object.


:- object(open_id_der,
	extends(open_id_der(atom))).

	:- info([
		version is 1:2:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default open_id_der object using atoms for JSON text.'
	]).

:- end_object.
