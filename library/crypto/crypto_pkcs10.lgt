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


:- category(crypto_pkcs10,
	complements(crypto)).

	:- info([
		version is 1:0:2,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Creation and proof-of-possession verification of PKCS #10 certification requests. Requires unbounded integers.',
		see_also is [x509_pkcs10, crypto_x509, crypto_key_der]
	]).

	:- public(pkcs10_create/5).
	:- mode(pkcs10_create(@atom, @list(byte), @compound, @list(compound), -compound), one_or_error).
	:- info(pkcs10_create/5, [
		comment is 'Derives the subject public key and signs a PKCS #10 request using ed25519, mldsa65, or mldsa65_ed25519. Supply a DER distinguished name and a list of request attributes.',
		argnames is ['Algorithm', 'PrivateKey', 'Subject', 'Attributes', 'Request'],
		see_also is [pkcs10_verify/1, pkcs10_verify/3],
		exceptions is [
			'``Algorithm`` is a variable' - instantiation_error,
			'``PrivateKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``Subject`` is not ground' - instantiation_error,
			'``Attributes`` is not ground' - instantiation_error,
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported signature algorithm' - domain_error(signature_algorithm, 'Algorithm'),
			'``PrivateKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'PrivateKey'),
			'An element ``Byte`` of the ``PrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Subject`` is ground but not a compound term' - type_error(compound, 'Subject'),
			'``Attributes`` is ground but not a list' - type_error(list(compound), 'Attributes'),
			'An element ``Attribute`` of the ``Attributes`` list is not a compound term' - type_error(compound, 'Attribute'),
			'An element ``Byte`` of the ``PrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Subject`` and ``Attributes`` do not form a supported ``request_info/3`` term ``Info`` with the derived public key' - domain_error(pkcs10_request_info, 'Info'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The ML-DSA mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(pkcs10_verify/1).
	:- mode(pkcs10_verify(@compound), zero_or_one_or_error).
	:- info(pkcs10_verify/1, [
		comment is 'Verifies the request signature with the embedded public key. Fails for malformed requests, unsupported or mismatched embedded algorithms, and invalid signatures. Does not authorize the subject name or requested extensions.',
		argnames is ['Request'],
		see_also is [pkcs10_verify/3, pkcs10_create/5],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request')
		]
	]).

	:- public(pkcs10_verify/3).
	:- mode(pkcs10_verify(@compound, ?atom, -list(byte)), zero_or_one_or_error).
	:- info(pkcs10_verify/3, [
		comment is 'Verifies proof of possession and returns the raw subject public key. Supply the expected algorithm or leave it unbound to discover it. Fails for malformed requests, unsupported or mismatched embedded algorithms, and invalid signatures.',
		argnames is ['Request', 'Algorithm', 'PublicKey'],
		see_also is [pkcs10_verify/1, pkcs10_create/5],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported signature algorithm' - domain_error(signature_algorithm, 'Algorithm')
		]
	]).

	:- uses(type, [
		check/3
	]).

	pkcs10_create(Algorithm, PrivateKey, Subject, Attributes, Request) :-
		context(Context),
		::check_signature_algorithm(Algorithm, OID, Context),
		check(ground(compound), Subject, Context),
		check(ground(list(compound)), Attributes, Context),
		Algorithm::private_key_size(Size),
		check(list(byte, Size), PrivateKey, Context),
		Algorithm::public_key(PrivateKey, PublicKey),
		::public_key_der(Algorithm, PublicKey, DER),
		der::parse(DER, SPKI),
		Info = request_info(Subject, SPKI, Attributes),
		catch(
			(	x509::generate_request_info(Info, Bytes),
				Algorithm::sign(PrivateKey, Bytes, Signature)
			),
			error(Error, logtalk(_, _)),
			throw(error(Error, Context))
		),
		Request = request(Info, sequence([oid(OID)]), bit_string(0, Signature)).

	pkcs10_verify(Request) :-
		context(Context),
		check(ground(compound), Request, Context),
		verify_request(Request, _, _).

	pkcs10_verify(Request, Algorithm, PublicKey) :-
		context(Context),
		check(ground(compound), Request, Context),
		(	var(Algorithm) -> true ; ::check_signature_algorithm(Algorithm, _, Context) ),
		verify_request(Request, Algorithm, PublicKey).

	% Only dispatch to a supported signature scheme. For these three
	% schemes both identifiers must match and have absent parameters.
	verify_request(Request, Algorithm, PublicKey) :-
		Request = request(request_info(_, SPKI, _), sequence([oid(OID)]), bit_string(0, Signature)),
		once(::signature_oid(Algorithm, OID)),
		catch(x509::request_info(Request, Bytes), error(domain_error(pkcs10_request, _), _), fail),
		::decode_key(public_key, Algorithm, Key, SPKI),
		Algorithm::verify(Key, Bytes, Signature),
		PublicKey = Key.

:- end_category.
