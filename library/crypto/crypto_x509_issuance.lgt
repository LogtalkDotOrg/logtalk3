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


:- category(crypto_x509_issuance,
	complements(crypto)).

	:- info([
		version is 1:0:3,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'X.509 version 3 certificate issuance from PKCS #10 requests. Requires unbounded integers.',
		see_also is [crypto_pkcs10, crypto_x509, crypto_x509_validation, x509_extensions]
	]).

	:- public(x509_issue/8).
	:- mode(x509_issue(@compound, @compound, @list(byte), @x509_serial, @compound, @x509_name, @x509_extensions, -compound), zero_or_one_or_error).
	:- info(x509_issue/8, [
		comment is 'Verifies a PKCS #10 request and signs a version 3 certificate for its public key. Fails for an invalid request, a different subject, an unsuitable CA or mismatched issuer key, or a conflict between otherwise valid fields or issuance requirements.',
		argnames is ['Request', 'IssuerCertificate', 'IssuerPrivateKey', 'Serial', 'Validity', 'Subject', 'Extensions', 'Certificate'],
		remarks is [
			'Issuer' - 'Supply a trusted CA certificate and its private seed. The caller must validate the issuer path and authorize the applicant.',
			'Serial and validity' - 'Assign a unique positive DER integer and a ``validity(NotBefore, NotAfter)`` interval within the issuer validity period. Time terms accept atoms or character code lists.',
			'Subject' - 'Supply the authorized DER distinguished name. Character strings accept atoms or code lists. The encoding must match the signed request.',
			'Extensions' - 'Supply only issuer-approved ``extension/3`` terms. The predicate decodes all recognized extension values before applying issuance policy. No attributes are copied. The issuer and subject key identifiers are computed automatically.'
		],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``IssuerCertificate`` is not ground' - instantiation_error,
			'``IssuerPrivateKey`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Serial`` is not ground' - instantiation_error,
			'``Validity`` is not ground' - instantiation_error,
			'``Subject`` is not ground' - instantiation_error,
			'``Extensions`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``IssuerCertificate`` is ground but not a compound term' - type_error(compound, 'IssuerCertificate'),
			'``IssuerPrivateKey`` is neither a partial list nor a list' - type_error(list(byte), 'IssuerPrivateKey'),
			'``IssuerPrivateKey`` is a byte list whose length differs from the size ``Size`` required by the issuer algorithm' - type_error(list(byte, 'Size'), 'IssuerPrivateKey'),
			'An element ``Byte`` of the ``IssuerPrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Serial`` is ground but not a compound term' - type_error(compound, 'Serial'),
			'``Validity`` is ground but not a compound term' - type_error(compound, 'Validity'),
			'``Validity`` is a ground compound term other than ``validity(NotBefore, NotAfter)``' - domain_error(x509_validity, 'Validity'),
			'An endpoint ``Time`` of ``Validity`` is ground but not a compound term' - type_error(compound, 'Time'),
			'An endpoint ``Time`` of ``Validity`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time'),
			'``Subject`` is ground but not a compound term' - type_error(compound, 'Subject'),
			'``Extensions`` is ground but not a list' - type_error(list(compound), 'Extensions'),
			'An element ``Extension`` of the ``Extensions`` list is not a compound term' - type_error(compound, 'Extension'),
			'``Serial`` is a ground compound term but not a positive DER integer with at most 20 content octets' - domain_error(x509_serial, 'Serial'),
			'``Subject`` is a ground compound term but not a DER distinguished name' - domain_error(x509_name, 'Subject'),
			'``Extensions`` is a ground list of compound terms with a malformed extension structure or duplicate identifier' - domain_error(x509_extensions, 'Extensions'),
			'A recognized certificate extension ``Extension`` in ``Extensions`` has a malformed value' - domain_error(x509_extension, 'Extension'),
			'An element ``Byte`` of the ``IssuerPrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The ML-DSA mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- private(x509_authority_id/3).
	:- mode(x509_authority_id(@list(compound), @list(byte), -list(byte)), one).
	:- info(x509_authority_id/3, [
		comment is 'Returns the CA subject key identifier or derives it from the issuer public key.',
		argnames is ['Values', 'IssuerKey', 'Authority']
	]).

	:- uses(list, [
		memberchk/2, take/3
	]).

	:- uses(type, [
		check/3
	]).

	x509_issue(Request, IssuerCertificate, PrivateKey, Serial, Validity, Subject, Extensions, Certificate) :-
		context(Context),
		check(ground(compound), Request, Context),
		check(ground(compound), IssuerCertificate, Context),
		check(list(byte), PrivateKey, Context),
		check(x509_serial, Serial, Context),
		check(ground(compound), Validity, Context),
		check(x509_name, Subject, Context),
		check(x509_extensions, Extensions, Context),
		(	Validity = validity(Start, End) ->
			::check_x509_time(Start, Context),
			::check_x509_time(End, Context)
		;	throw(error(domain_error(x509_validity, Validity), Context))
		),
		catch(::x509_decode_extensions(certificate, Extensions, Decoded, []), error(Error, logtalk(_, _)), throw(error(Error, Context))),
		::x509_public_key(IssuerCertificate, Algorithm, IssuerKey),
		::signature_oid(Algorithm, OID),
		Algorithm::private_key_size(Size),
		check(list(byte, Size), PrivateKey, Context),
		::x509_approved_extensions(Decoded, Approved),
		::pkcs10_verify(Request, SubjectAlgorithm, SubjectKey),
		Request = request(request_info(Requested, SPKI, _), _, _),
		der::generate(Requested, SubjectDER),
		der::generate(Subject, SubjectDER),
		IssuerCertificate = certificate(tbs(_,ParentSerial,_,ParentName,_,Issuer,_,_,_,Raw), _),
		der::generate(Issuer, IssuerDER),
		distinct_serial(ParentName, ParentSerial, IssuerDER, Serial),
		x509::valid_at(IssuerCertificate, Start),
		x509::valid_at(IssuerCertificate, End),
		::x509_extensions(Raw, Parent),
		issuance_constraints(Parent, Approved, SubjectAlgorithm, IssuerDER, Subject),
		Algorithm::public_key(PrivateKey, Derived),
		Derived == IssuerKey,
		key_identifiers(Parent, IssuerKey, SubjectKey, SKI, AKI),
		TBS = tbs(v3,Serial,sequence([oid(OID)]),Issuer,Validity,Subject,SPKI,none,none,[SKI,AKI| Extensions]),
		% The individual fields are valid. Their combination can still conflict
		% (e.g. reversed dates or a supplied identifier that we also generate).
		catch(
			::x509_sign(TBS, Algorithm, PrivateKey, Certificate),
			error(SignError, logtalk(_, _)),
			(	SignError = domain_error(x509_tbs_certificate, _) -> fail
			;	throw(error(SignError, Context))
			)
		).

	% Only a self-issued CA shares its own issuer's serial namespace.
	distinct_serial(ParentName, ParentSerial, IssuerDER, Serial) :-
		(	der::generate(ParentName, IssuerDER) ->
			der::generate(ParentSerial, ParentDER),
			der::generate(Serial, DER),
			DER \== ParentDER
		;	true
		).

	issuance_constraints(Parent, Approved, Algorithm, IssuerDER, Subject) :-
		(	memberchk(_-basic_constraints(true,_), Approved) ->
			Subject \== sequence([]),
			memberchk(_-key_usage(_), Approved),
			::x509_ca_constraints(Approved, 0),
			(	der::generate(Subject, IssuerDER) -> Below = 0 ; Below = 1 )
		;	Below = 0,
			::x509_target_constraints(Algorithm, Approved, none, none),
			(	memberchk(_-extended_key_usage(Uses), Approved) ->
				compatible_purposes(Uses, Algorithm, Approved)
			;	true
			)
		),
		::x509_ca_constraints(Parent, Below),
		(	memberchk(_-extended_key_usage(Allowed), Parent),
			\+ memberchk(any_extended_key_usage, Allowed) ->
			memberchk(_-extended_key_usage(Purposes), Approved),
			allowed_purposes(Purposes, Allowed)
		;	true
		).

	allowed_purposes([], _).
	allowed_purposes([Purpose| Purposes], Allowed) :-
		memberchk(Purpose, Allowed),
		allowed_purposes(Purposes, Allowed).

	compatible_purposes([], _, _).
	compatible_purposes([Purpose| Purposes], Algorithm, Approved) :-
		(	Purpose == any_extended_key_usage -> true
		;	atom(Purpose),
			::x509_target_constraints(Algorithm, Approved, none, Purpose)
		),
		compatible_purposes(Purposes, Algorithm, Approved).

	% RFC 5280 section 4.2.1.1. Preserve an existing CA identifier.
	% The TBS encoder rejects duplicate identifiers in the approved list.
	key_identifiers(Parent, IssuerKey, SubjectKey, SKI, AKI) :-
		x509_authority_id(Parent, IssuerKey, Authority),
		key_identifier(SubjectKey, Identifier),
		x509::encode_extension(subject_key_identifier(Identifier), false, SKI),
		x509::encode_extension(authority_key_identifier(Authority,none,none), false, AKI).

	x509_authority_id(Parent, IssuerKey, Authority) :-
		(	memberchk(false-subject_key_identifier(Authority), Parent) ->
			true
		;	key_identifier(IssuerKey, Authority)
		).

	% RFC 7093 method 1 uses the subjectPublicKey BIT STRING contents.
	key_identifier(Key, Identifier) :-
		sha256::digest(Key, Digest),
		take(20, Digest, Identifier).

:- end_category.
