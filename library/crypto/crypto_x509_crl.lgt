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


:- category(crypto_x509_crl,
	complements(crypto)).

	:- info([
		version is 1:0:4,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'X.509 CRL signing, verification, and direct issuer revocation checks. Requires unbounded integers.',
		see_also is [x509_crl, crypto_x509, crypto_x509_validation]
	]).

	:- public(x509_crl_verify_signature/2).
	:- mode(x509_crl_verify_signature(@compound, @compound), zero_or_one_or_error).
	:- info(x509_crl_verify_signature/2, [
		comment is 'Verifies the CRL signature using the subject public key of IssuerCertificate. Fails for malformed CRLs, unsupported or mismatched embedded algorithms, invalid issuer keys, or invalid signatures. Checks only the signature. Does not check names, dates, extensions, or trust.',
		argnames is ['CRL', 'IssuerCertificate'],
		see_also is [x509_crl_verify_signature/3],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``IssuerCertificate`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``IssuerCertificate`` is ground but not a compound term' - type_error(compound, 'IssuerCertificate')
		]
	]).

	:- public(x509_crl_verify_signature/3).
	:- mode(x509_crl_verify_signature(@compound, @atom, @list(byte)), zero_or_one_or_error).
	:- info(x509_crl_verify_signature/3, [
		comment is 'Verifies the signature over the DER TBSCertList using the expected issuer algorithm and raw public key. Fails for a malformed CRL, an unsupported or mismatched embedded algorithm, an invalid key, or an invalid signature. Does not establish trust in the issuer.',
		argnames is ['CRL', 'Algorithm', 'IssuerPublicKey'],
		see_also is [x509_crl_verify_signature/2, x509_crl_sign/4],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``Algorithm`` is a variable' - instantiation_error,
			'``IssuerPublicKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported signature algorithm' - domain_error(signature_algorithm, 'Algorithm'),
			'``IssuerPublicKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'IssuerPublicKey'),
			'An element ``Byte`` of the ``IssuerPublicKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``IssuerPublicKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte')
		]
	]).

	:- public(x509_crl_sign/4).
	:- mode(x509_crl_sign(@compound, @atom, @list(byte), -compound), zero_or_one_or_error).
	:- info(x509_crl_sign/4, [
		comment is 'Signs the DER encoding of a complete ``tbs_crl/7`` term using the raw issuer private key and returns a CRL. Fails if the signature identifier differs from the selected algorithm. The caller is responsible for CRL issuance policy.',
		argnames is ['TBS', 'Algorithm', 'IssuerPrivateKey', 'CRL'],
		see_also is [x509_crl_verify_signature/3],
		exceptions is [
			'``TBS`` is not ground' - instantiation_error,
			'``Algorithm`` is a variable' - instantiation_error,
			'``IssuerPrivateKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``TBS`` is ground but not a compound term' - type_error(compound, 'TBS'),
			'``TBS`` is a ground compound term but not a supported TBSCertList' - domain_error(x509_tbs_crl, 'TBS'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported signature algorithm' - domain_error(signature_algorithm, 'Algorithm'),
			'``IssuerPrivateKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'IssuerPrivateKey'),
			'An element ``Byte`` of the ``IssuerPrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``IssuerPrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The ML-DSA mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(x509_crl_issue/7).
	:- mode(x509_crl_issue(@compound, @list(byte), @compound, @compound, @compound, @list(compound), -compound), zero_or_one_or_error).
	:- info(x509_crl_issue/7, [
		comment is 'Issues a complete direct version 2 CRL with an authority key identifier and CRL number. Fails for an unsuitable CA, a mismatched seed, unsupported entries, or an update interval that is reversed or exceeds the issuer validity period.',
		argnames is ['IssuerCertificate', 'IssuerPrivateKey', 'Number', 'ThisUpdate', 'NextUpdate', 'Entries', 'CRL'],
		see_also is [x509_crl_verify/3, x509_crl_sign/4],
		remarks is [
			'Number' - 'Supply a non-negative DER integer of at most 20 content octets. The caller must allocate increasing numbers for each issuer.',
			'Times' - 'Update and revocation times accept ``utc_time(Text)`` or ``generalized_time(Text)`` with whole seconds, using atoms or character code lists.',
			'Entries' - 'Supply a list of ``revoked(Serial, Date, Extensions)`` terms. The predicate decodes recognized extension values across all entries before applying CRL policy. The caller must maintain the complete set of revoked serial numbers.'
		],
		exceptions is [
			'``IssuerCertificate`` is not ground' - instantiation_error,
			'``IssuerPrivateKey`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Number`` is not ground' - instantiation_error,
			'``ThisUpdate`` is not ground' - instantiation_error,
			'``NextUpdate`` is not ground' - instantiation_error,
			'``Entries`` is not ground' - instantiation_error,
			'``IssuerCertificate`` is ground but not a compound term' - type_error(compound, 'IssuerCertificate'),
			'``IssuerPrivateKey`` is neither a partial list nor a list' - type_error(list(byte), 'IssuerPrivateKey'),
			'``IssuerPrivateKey`` is a byte list whose length differs from the size ``Size`` required by the issuer algorithm' - type_error(list(byte, 'Size'), 'IssuerPrivateKey'),
			'An element ``Byte`` of the ``IssuerPrivateKey`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Number`` is ground but not a compound term' - type_error(compound, 'Number'),
			'``ThisUpdate`` is ground but not a compound term' - type_error(compound, 'ThisUpdate'),
			'``NextUpdate`` is ground but not a compound term' - type_error(compound, 'NextUpdate'),
			'``Entries`` is ground but not a list' - type_error(list(compound), 'Entries'),
			'An element ``Entry`` of ``Entries`` is not a compound term' - type_error(compound, 'Entry'),
			'A revoked certificate serial number ``Serial`` is ground but not a compound term' - type_error(compound, 'Serial'),
			'The ``Extensions`` argument of a revocation entry is ground but not a list' - type_error(list(compound), 'Extensions'),
			'An element ``Extension`` of a revocation entry extension list is not a compound term' - type_error(compound, 'Extension'),
			'A revocation date ``Time`` in ``Entries`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Number`` is a ground compound term but not a non-negative DER integer with at most 20 content octets' - domain_error(x509_extension_value, crl_number('Number')),
			'A ground compound term ``Entry`` in ``Entries`` does not have the form ``revoked(Serial, Date, Extensions)``' - domain_error(x509_crl_entry, 'Entry'),
			'A revoked certificate serial number ``Serial`` is a ground compound term but not a positive DER integer with at most 20 content octets' - domain_error(x509_serial, 'Serial'),
			'A revocation entry extension list ``Extensions`` has a malformed extension structure or duplicate identifier' - domain_error(x509_extensions, 'Extensions'),
			'A CRL reason or invalidity date extension ``Extension`` has a malformed value' - domain_error(x509_extension, 'Extension'),
			'An update or revocation time ``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time'),
			'An element ``Byte`` of the ``IssuerPrivateKey`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Required secure random bytes are unavailable' - resource_error(secure_random),
			'The ML-DSA mask counter is exhausted' - resource_error(mldsa65_signing_attempts)
		]
	]).

	:- public(x509_crl_verify/3).
	:- mode(x509_crl_verify(@compound, @compound, @compound), zero_or_one_or_error).
	:- info(x509_crl_verify/3, [
		comment is 'Verifies a current, complete, direct version 2 CRL against the supplied CA certificate at an explicit UTC instant. Time terms accept atoms or character code lists. Fails for invalid, expired or unsupported lists and unauthorized issuers. The caller establishes trust in the CA.',
		argnames is ['CRL', 'IssuerCertificate', 'Time'],
		see_also is [x509_crl_verify_signature/2],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``IssuerCertificate`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``IssuerCertificate`` is ground but not a compound term' - type_error(compound, 'IssuerCertificate'),
			'``Time`` is not ground' - instantiation_error,
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- private(x509_crl_check/4).
	:- mode(x509_crl_check(@list(compound), @compound, @compound, @compound), zero_or_one).
	:- info(x509_crl_check/4, [
		comment is 'Requires current direct CRL coverage and checks the serial against the highest authenticated CRL number.',
		argnames is ['CRLs', 'IssuerCertificate', 'Time', 'Serial']
	]).

	:- uses(list, [
		member/2, memberchk/2, last/2
	]).

	:- uses(type, [
		check/3
	]).

	x509_crl_verify_signature(CRL, IssuerCertificate) :-
		context(Context),
		check(ground(compound), CRL, Context),
		check(ground(compound), IssuerCertificate, Context),
		::x509_public_key(IssuerCertificate, Algorithm, PublicKey),
		verify_signature(CRL, Algorithm, PublicKey).

	x509_crl_verify_signature(CRL, Algorithm, PublicKey) :-
		context(Context),
		check(ground(compound), CRL, Context),
		::check_signature_algorithm(Algorithm, _, Context),
		Algorithm::public_key_size(Size),
		check(list(byte, Size), PublicKey, Context),
		verify_signature(CRL, Algorithm, PublicKey).

	verify_signature(CRL, Algorithm, Key) :-
		CRL = crl(tbs_crl(_,sequence([oid(OID)]),_,_,_,_,_),bit_string(0,Signature)),
		::signature_oid(Algorithm, OID),
		catch(x509::tbs_crl(CRL, Bytes), error(domain_error(x509_crl, _), _), fail),
		Algorithm::verify(Key, Bytes, Signature).

	x509_crl_sign(TBS, Algorithm, PrivateKey, CRL) :-
		context(Context),
		check(ground(compound), TBS, Context),
		::check_signature_algorithm(Algorithm, OID, Context),
		Algorithm::private_key_size(Size),
		check(list(byte, Size), PrivateKey, Context),
		catch(
			(	x509::generate_tbs_crl(TBS, Bytes),
				TBS = tbs_crl(_,sequence([oid(OID)]),_,_,_,_,_),
				Algorithm::sign(PrivateKey, Bytes, Signature)
			),
			error(Error, logtalk(_, _)),
			throw(error(Error, Context))
		),
		CRL = crl(TBS, bit_string(0,Signature)).

	x509_crl_issue(IssuerCertificate, PrivateKey, Number, ThisUpdate, NextUpdate, Entries, CRL) :-
		context(Context),
		check(ground(compound), IssuerCertificate, Context),
		check(list(byte), PrivateKey, Context),
		check(ground(compound), Number, Context),
		check(ground(list(compound)), Entries, Context),
		::check_x509_time(ThisUpdate, Context),
		::check_x509_time(NextUpdate, Context),
		catch(x509::encode_extension(crl_number(Number), false, Counter), error(Error, logtalk(_, _)), throw(error(Error, Context))),
		check_entries(Entries, Context),
		catch(decode_entry_extensions(Entries, Decoded), error(EntryError, logtalk(_, _)), throw(error(EntryError, Context))),
		::x509_public_key(IssuerCertificate, Algorithm, Key),
		::signature_oid(Algorithm, OID),
		Algorithm::private_key_size(Size),
		check(list(byte, Size), PrivateKey, Context),
		direct_entry_extensions(Decoded),
		crl_authority(IssuerCertificate, Key, Authority, _),
		IssuerCertificate = certificate(tbs(_,_,_,_,_,Name,_,_,_,_),_),
		x509::valid_at(IssuerCertificate, ThisUpdate),
		x509::valid_at(IssuerCertificate, NextUpdate),
		x509::encode_extension(authority_key_identifier(Authority,none,none), false, AKI),
		Algorithm::public_key(PrivateKey, Derived),
		Derived == Key,
		TBS = tbs_crl(v2,sequence([oid(OID)]),Name,ThisUpdate,NextUpdate,Entries,[AKI,Counter]),
		% Valid entries can still conflict with each other or the update time.
		catch(
			x509_crl_sign(TBS, Algorithm, PrivateKey, CRL),
			error(SignError, logtalk(_, _)),
			(	SignError = domain_error(x509_tbs_crl, _) ->
				fail
			;	throw(error(SignError, Context))
			)
		).

	check_entries([], _).
	check_entries([Entry| Entries], Context) :-
		(	Entry = revoked(Serial, Time, Extensions) ->
			check(x509_serial, Serial, Context),
			::check_x509_time(Time, Context),
			check(x509_extensions, Extensions, Context)
		;	throw(error(domain_error(x509_crl_entry, Entry), Context))
		),
		check_entries(Entries, Context).

	x509_crl_verify(CRL, IssuerCertificate, Time) :-
		context(Context),
		check(ground(compound), CRL, Context),
		check(ground(compound), IssuerCertificate, Context),
		::check_x509_time(Time, Context),
		verified_crl(CRL, IssuerCertificate, Time, _).

	% only direct, complete CRLs signed by the issuing CA are accepted
	crl_authority(Certificate, Key, Authority, Values) :-
		Certificate = certificate(tbs(_,_,_,_,_,_,_,_,_,Raw),_),
		::x509_extensions(Raw, Values),
		::x509_ca_constraints(Values, 0),
		(	member(_-key_usage(Usages), Values) ->
			memberchk(crl_sign, Usages)
		;	true
		),
		::x509_authority_id(Values, Key, Authority).

	verified_crl(CRL, Certificate, Time, Number) :-
		catch(x509::crl_valid_at(CRL, Time), error(domain_error(x509_crl, _), _), fail),
		CRL = crl(tbs_crl(v2,_,Issuer,Start,_,Entries,Extensions),_),
		::x509_public_key(Certificate, Algorithm, Key),
		crl_authority(Certificate, Key, Authority, Values),
		x509::valid_at(Certificate, Time),
		x509::valid_at(Certificate, Start),
		Certificate = certificate(tbs(_,Serial,_,Parent,_,Name,_,_,_,_),_),
		der::generate(Name, NameDER),
		der::generate(Issuer, NameDER),
		der::generate(Parent, ParentDER),
		der::generate(Serial, SerialDER),
		list_extensions(Extensions, AKI, Number),
		AKI = authority_key_identifier(Authority,_,_),
		::authority_matches([false-AKI], ParentDER-SerialDER, Values),
		catch(decode_entry_extensions(Entries, Decoded), error(domain_error(x509_extension, _), _), fail),
		direct_entry_extensions(Decoded),
		verify_signature(CRL, Algorithm, Key).

	% RFC 5280 sections 5.2 and 5.3. Reject scope changes even if
	% noncritical to avoid interpreting a partial list as complete
	list_extensions([], AKI, Number) :-
		nonvar(AKI),
		nonvar(Number).
	list_extensions([Extension| Rest], AKI, Number) :-
		Extension = extension(OID,false,_),
		(	OID == [2,5,29,35] ->
			decode_extension(Extension, AKI)
		;	OID == [2,5,29,20] ->
			decode_extension(Extension, crl_number(integer(Number)))
		;	\+ member(OID, [[2,5,29,27],[2,5,29,28],[2,5,29,29],[2,5,29,46]])
		),
		list_extensions(Rest, AKI, Number).

	% Only the per-extension rules below need the decoded values. Leave
	% the original entries intact for signing, verification and lookup.
	decode_entry_extensions([], []).
	decode_entry_extensions([revoked(_,_,Extensions)| Entries], Values) :-
		::x509_decode_extensions(Extensions, crl_entry, Values, Tail),
		decode_entry_extensions(Entries, Tail).

	direct_entry_extensions([]).
	direct_entry_extensions([false-Value| Values]) :-
		Value \== crl_reason(remove_from_crl),
		Value \== unknown([2,5,29,29]),
		direct_entry_extensions(Values).

	decode_extension(Extension, Value) :-
		catch(x509::decode_extension(Extension, Value), error(domain_error(x509_extension, _), _), fail).

	% the supplied collection may span multiple issuers and overlap
	% during refresh. Never fall back to a lower number after revocation
	x509_crl_check(CRLs, Certificate, Time, Serial) :-
		findall(
			Number-Status,
			(	member(CRL, CRLs),
				verified_crl(CRL, Certificate, Time, Number),
				(	x509::crl_entry(CRL, Serial, _, _) ->
					Status = revoked
				;	Status = clear
				)
			),
			Results
		),
		keysort(Results, Sorted),
		last(Sorted, Highest-_),
		\+ member(Highest-revoked, Sorted).

:- end_category.
