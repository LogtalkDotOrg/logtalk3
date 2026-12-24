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


:- category(crypto_x509,
	complements(crypto)).

	:- info([
		version is 1:0:3,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'X.509 subject public key extraction, certificate signing, and signature verification. Requires unbounded integers. Does not validate certification paths.',
		see_also is [x509, crypto_key_der, signature_protocol]
	]).

	:- public(x509_public_key/3).
	:- mode(x509_public_key(@compound, ?atom, -list(byte)), zero_or_one_or_error).
	:- info(x509_public_key/3, [
		comment is 'Extracts the raw subject public key from the certificate subjectPublicKeyInfo field. Supply the expected algorithm or leave it unbound to discover it. Fails for a malformed certificate, an unsupported or mismatched encoded algorithm, or an invalid key. Does not authenticate the key.',
		argnames is ['Certificate', 'Algorithm', 'PublicKey'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm')
		]
	]).

	:- public(x509_verify_signature/2).
	:- mode(x509_verify_signature(@compound, @compound), zero_or_one_or_error).
	:- info(x509_verify_signature/2, [
		comment is 'Verifies the certificate signature using the subject public key of IssuerCertificate. Fails for malformed certificates, unsupported or mismatched embedded algorithms, invalid issuer keys, or invalid signatures. Checks only the signature. Does not check names, dates, extensions, or trust.',
		argnames is ['Certificate', 'IssuerCertificate'],
		see_also is [x509_verify_signature/3],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``IssuerCertificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``IssuerCertificate`` is ground but not a compound term' - type_error(compound, 'IssuerCertificate')
		]
	]).

	:- public(x509_verify_signature/3).
	:- mode(x509_verify_signature(@compound, @atom, @list(byte)), zero_or_one_or_error).
	:- info(x509_verify_signature/3, [
		comment is 'Verifies the signature over the DER TBSCertificate using the expected issuer algorithm and raw public key. Fails for a malformed certificate, an unsupported or mismatched embedded algorithm, an invalid key, or an invalid signature. Does not establish trust in the issuer.',
		argnames is ['Certificate', 'Algorithm', 'IssuerPublicKey'],
		see_also is [x509_verify_signature/2, x509_sign/4],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Algorithm`` is a variable' - instantiation_error,
			'``IssuerPublicKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported signature algorithm' - domain_error(signature_algorithm, 'Algorithm'),
			'``IssuerPublicKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'IssuerPublicKey'),
			'An element ``Byte`` of the ``IssuerPublicKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``IssuerPublicKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(x509_sign/4).
	:- mode(x509_sign(@compound, @atom, @list(byte), -compound), zero_or_one_or_error).
	:- info(x509_sign/4, [
		comment is 'Signs the DER encoding of a complete ``tbs/10`` term using the raw issuer private key and returns a certificate. Fails if the signature identifier differs from the selected algorithm. The caller is responsible for certificate issuance policy.',
		argnames is ['TBS', 'Algorithm', 'IssuerPrivateKey', 'Certificate'],
		see_also is [x509_verify_signature/3],
		exceptions is [
			'``TBS`` is not ground' - instantiation_error,
			'``Algorithm`` is a variable' - instantiation_error,
			'``IssuerPrivateKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``TBS`` is ground but not a compound term' - type_error(compound, 'TBS'),
			'``TBS`` is a ground compound term but not a supported TBSCertificate' - domain_error(x509_tbs_certificate, 'TBS'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported signature algorithm' - domain_error(signature_algorithm, 'Algorithm'),
			'``IssuerPrivateKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'IssuerPrivateKey'),
			'An element ``Byte`` of the ``IssuerPrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``IssuerPrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The ML-DSA mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- private(check_signature_algorithm/3).
	:- mode(check_signature_algorithm(@atom, -list(non_negative_integer), @compound), one_or_error).
	:- info(check_signature_algorithm/3, [
		comment is 'Checks a caller-supplied signature algorithm and returns its object identifier.',
		argnames is ['Algorithm', 'OID', 'Context'],
		exceptions is [
			'``Algorithm`` is a variable' - instantiation_error,
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported signature algorithm' - domain_error(signature_algorithm, 'Algorithm')
		]
	]).

	:- private(check_x509_time/2).
	:- mode(check_x509_time(@compound, @compound), one_or_error).
	:- info(check_x509_time/2, [
		comment is 'Checks an X.509 instant in the caller context.',
		argnames is ['Time', 'Context'],
		exceptions is [
			'``Time`` is not ground' - instantiation_error,
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- private(signature_oid/2).
	:- mode(signature_oid(@atom, -list(non_negative_integer)), zero_or_one).
	:- mode(signature_oid(-atom, @list(non_negative_integer)), zero_or_one).
	:- info(signature_oid/2, [
		comment is 'Relates a supported X.509 or PKCS #10 signature scheme to its object identifier.',
		argnames is ['Algorithm', 'OID']
	]).

	:- uses(type, [
		check/3
	]).

	x509_public_key(Certificate, Algorithm, PublicKey) :-
		context(Context),
		check(ground(compound), Certificate, Context),
		::check_key_filter(Algorithm, Context),
		subject_key(Certificate, Algorithm, PublicKey).

	subject_key(Certificate, Algorithm, PublicKey) :-
		% Validate the certificate, then match the embedded key as a DER term.
		catch(x509::generate(Certificate, _), error(domain_error(x509_certificate, _), _), fail),
		Certificate = certificate(tbs(_,_,_,_,_,_,SPKI,_,_,_), _),
		::decode_key(public_key, Algorithm, PublicKey, SPKI).

	x509_verify_signature(Certificate, IssuerCertificate) :-
		context(Context),
		check(ground(compound), Certificate, Context),
		check(ground(compound), IssuerCertificate, Context),
		subject_key(IssuerCertificate, Algorithm, PublicKey),
		verify_certificate(Certificate, Algorithm, PublicKey).

	x509_verify_signature(Certificate, Algorithm, PublicKey) :-
		context(Context),
		check(ground(compound), Certificate, Context),
		check_signature_algorithm(Algorithm, _, Context),
		Algorithm::public_key_size(Size),
		check(list(byte, Size), PublicKey, Context),
		verify_certificate(Certificate, Algorithm, PublicKey).

	verify_certificate(Certificate, Algorithm, PublicKey) :-
		Certificate = certificate(TBS, bit_string(0, Signature)),
		TBS = tbs(_, _, sequence([oid(OID)]), _, _, _, _, _, _, _),
		signature_oid(Algorithm, OID),
		catch(x509::tbs_certificate(Certificate, Bytes), error(domain_error(x509_certificate, _), _), fail),
		Algorithm::verify(PublicKey, Bytes, Signature).

	x509_sign(TBS, Algorithm, PrivateKey, Certificate) :-
		context(Context),
		check(ground(compound), TBS, Context),
		check_signature_algorithm(Algorithm, OID, Context),
		Algorithm::private_key_size(Size),
		check(list(byte, Size), PrivateKey, Context),
		catch(
			(	x509::generate_tbs(TBS, Bytes),
				TBS = tbs(_, _, sequence([oid(OID)]), _, _, _, _, _, _, _),
				Algorithm::sign(PrivateKey, Bytes, Signature)
			),
			error(Error, logtalk(_, _)),
			throw(error(Error, Context))
		),
		Certificate = certificate(TBS, bit_string(0, Signature)).

	check_x509_time(Time, Context) :-
		catch(x509::check_time(Time), error(Error, logtalk(_, _)), throw(error(Error, Context))).

	% Unsupported identifiers in received data fail the match. An unsupported
	% algorithm specified by the caller is an argument error.
	check_signature_algorithm(Algorithm, OID, Context) :-
		check(atom, Algorithm, Context),
		(	signature_oid(Algorithm, OID) -> true
		;	throw(error(domain_error(signature_algorithm, Algorithm), Context))
		).

	signature_oid(ed25519, [1,3,101,112]).
	signature_oid(mldsa65, [2,16,840,1,101,3,4,3,18]).
	signature_oid(mldsa65_ed25519, [1,3,6,1,5,5,7,6,48]).

:- end_category.
