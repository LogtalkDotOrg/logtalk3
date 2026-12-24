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


:- category(crypto_x509_validation,
	complements(crypto)).

	:- info([
		version is 1:4:5,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Peer identity verification and offline building and validation of X.509 certificate paths for end entities using explicit CA trust anchors. Implements a restricted profile of RFC 5280 section 6.',
		see_also is [crypto_x509, x509, x509_extensions]
	]).

	:- public(x509_verify_identity/2).
	:- mode(x509_verify_identity(@compound, @compound), zero_or_one_or_error).
	:- info(x509_verify_identity/2, [
		comment is 'Matches a reference identity against the certificate Subject Alternative Name extension. Fails for a malformed certificate or extension, an absent extension, or no match. Does not verify signatures, dates, usage, revocation, or trust.',
		argnames is ['Certificate', 'Identity'],
		see_also is [x509_validate_path/4],
		remarks is [
			'DNS names' - 'Use ``dns_name(Name)`` with an atom. Use ASCII letters, digits, hyphens, and dots separating nonempty labels. Labels must start and end with a letter or digit and contain at most 63 characters. The full name must contain a letter and at most 253 characters. Matching ignores ASCII case. Wildcards and subject common names are never used.',
			'IP addresses' - 'Use ``ip_address(Address)`` with an IPv4 or IPv6 atom. Matching compares the address bytes, including for compressed IPv6 input.'
		],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Identity`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Identity`` is ground but not a compound term' - type_error(compound, 'Identity'),
			'``Identity`` is a ground compound term but not a supported DNS name or IP address' - domain_error(x509_identity, 'Identity')
		]
	]).

	:- public(x509_validate_path/3).
	:- mode(x509_validate_path(@list(compound), @list(compound), @compound), zero_or_one_or_error).
	:- info(x509_validate_path/3, [
		comment is 'Validates an ordered end-entity path at an explicit UTC instant against separately trusted CA certificates. Equivalent to x509_validate_path/4 with an empty options list. Fails for an empty path, no matching anchor, or an invalid or unsupported path. Does not check revocation, match peer identities, or process certificate policies.',
		argnames is ['Path', 'TrustAnchors', 'Time'],
		see_also is [x509_validate_path/4, x509_build_path/5],
		remarks is [
			'Path order' - 'Supply the leaf first, followed by its intermediates. Omit the trust anchor. The selected CA anchor must also be in date and satisfy CA constraints.',
			'Validation time' - 'Supply ``utc_time(Text)`` or ``generalized_time(Text)`` with whole seconds, using an atom or a character code list.'
		],
		exceptions is [
			'``Path`` is not ground' - instantiation_error,
			'``TrustAnchors`` is not ground' - instantiation_error,
			'``Time`` is not ground' - instantiation_error,
			'``Path`` is ground but not a list' - type_error(list(compound), 'Path'),
			'``TrustAnchors`` is ground but not a list' - type_error(list(compound), 'TrustAnchors'),
			'An element ``Certificate`` of ``Path`` or ``TrustAnchors`` is not a compound term' - type_error(compound, 'Certificate'),
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- public(x509_validate_path/4).
	:- mode(x509_validate_path(@list(compound), @list(compound), @compound, @list(compound)), zero_or_one_or_error).
	:- info(x509_validate_path/4, [
		comment is 'Validates an ordered end-entity path at an explicit UTC instant against separately trusted CA certificates. Enforces the requested leaf identity, key usage, and purpose. Fails for an empty path, no matching anchor, or an invalid or unsupported path. The optional crls/1 list enables revocation checking for each non-anchor certificate. Does not process certificate policies.',
		argnames is ['Path', 'TrustAnchors', 'Time', 'Options'],
		see_also is [x509_validate_path/3, x509_build_path/6, x509_verify_identity/2],
		remarks is [
			'Path order' - 'Supply the leaf first, followed by its intermediates. Omit the trust anchor. The selected CA anchor must also be in date and satisfy CA constraints.',
			'Validation time' - 'Supply ``utc_time(Text)`` or ``generalized_time(Text)`` with whole seconds, using an atom or a character code list.',
			'Option ``identity(Identity)``' - 'Use ``dns_name(Name)`` or ``ip_address(Address)`` with an atom. The leaf must match the identity using the rules of ``x509_verify_identity/2``.',
			'Option ``key_usage(Usage)``' - 'Requires the leaf Key Usage extension to assert the specified flag.',
			'Option ``extended_key_usage(Purpose)``' - 'Requires a specific purpose permitted by the leaf Extended Key Usage extension and any issuer purpose restrictions.',
			'Option ``crls(CRLs)``' - 'Requires a current, verified, complete direct CRL for each issuer. The highest CRL number takes precedence.'
		],
		exceptions is [
			'``Path`` is not ground' - instantiation_error,
			'``TrustAnchors`` is not ground' - instantiation_error,
			'``Time`` is not ground' - instantiation_error,
			'``Options`` is not ground' - instantiation_error,
			'``Path`` is ground but not a list' - type_error(list(compound), 'Path'),
			'``TrustAnchors`` is ground but not a list' - type_error(list(compound), 'TrustAnchors'),
			'An element ``Certificate`` of ``Path`` or ``TrustAnchors`` is not a compound term' - type_error(compound, 'Certificate'),
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of ``Options`` is not a compound term' - type_error(compound, 'Option'),
			'``Options`` is a list of compound terms but contains an unsupported, invalid, or repeated option' - domain_error(x509_validation_options, 'Options'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- public(x509_build_path/5).
	:- mode(x509_build_path(@compound, @list(compound), @list(compound), @compound, -list(compound)), zero_or_one_or_error).
	:- info(x509_build_path/5, [
		comment is 'Builds one valid path from Leaf through zero or more unordered candidate CA certificates to a separately trusted CA at Time. Returns the leaf first and omits the trust anchor. Equivalent to calling ``x509_build_path/6`` with an empty options list. Fails if no path validates.',
		argnames is ['Leaf', 'Candidates', 'TrustAnchors', 'Time', 'Path'],
		see_also is [x509_build_path/6, x509_validate_path/3],
		exceptions is [
			'``Leaf`` is not ground' - instantiation_error,
			'``Candidates`` is not ground' - instantiation_error,
			'``TrustAnchors`` is not ground' - instantiation_error,
			'``Time`` is not ground' - instantiation_error,
			'``Leaf`` is ground but not a compound term' - type_error(compound, 'Leaf'),
			'``Candidates`` is ground but not a list' - type_error(list(compound), 'Candidates'),
			'``TrustAnchors`` is ground but not a list' - type_error(list(compound), 'TrustAnchors'),
			'An element ``Certificate`` of ``Candidates`` or ``TrustAnchors`` is not a compound term' - type_error(compound, 'Certificate'),
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- public(x509_build_path/6).
	:- mode(x509_build_path(@compound, @list(compound), @list(compound), @compound, -list(compound), @list(compound)), zero_or_one_or_error).
	:- info(x509_build_path/6, [
		comment is 'Builds the first path from Leaf to a separately trusted CA that satisfies the checks and options of ``x509_validate_path/4``. Returns the leaf followed by its intermediates in issuer order, omitting the trust anchor. Fails if no path validates.',
		argnames is ['Leaf', 'Candidates', 'TrustAnchors', 'Time', 'Path', 'Options'],
		see_also is [x509_build_path/5, x509_validate_path/4],
		remarks is [
			'Search order' - 'At each step, tries the trust anchors first, then explores candidate issuers depth first in input order. Skips unusable certificates and repeated issuer and serial number pairs on the current path.',
			'Validation time' - 'Supply ``utc_time(Text)`` or ``generalized_time(Text)`` with whole seconds, using an atom or a character code list.',
			'Options' - 'Use ``identity/1``, ``key_usage/1``, ``extended_key_usage/1``, and ``crls/1`` as for ``x509_validate_path/4``.'
		],
		exceptions is [
			'``Leaf`` is not ground' - instantiation_error,
			'``Candidates`` is not ground' - instantiation_error,
			'``TrustAnchors`` is not ground' - instantiation_error,
			'``Time`` is not ground' - instantiation_error,
			'``Options`` is not ground' - instantiation_error,
			'``Leaf`` is ground but not a compound term' - type_error(compound, 'Leaf'),
			'``Candidates`` is ground but not a list' - type_error(list(compound), 'Candidates'),
			'``TrustAnchors`` is ground but not a list' - type_error(list(compound), 'TrustAnchors'),
			'An element ``Certificate`` of ``Candidates`` or ``TrustAnchors`` is not a compound term' - type_error(compound, 'Certificate'),
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of ``Options`` is not a compound term' - type_error(compound, 'Option'),
			'``Options`` is a list of compound terms but contains an unsupported, invalid, or repeated option' - domain_error(x509_validation_options, 'Options'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- private(x509_reference_name/2).
	:- mode(x509_reference_name(@compound, -compound), zero_or_one).
	:- info(x509_reference_name/2, [
		comment is 'Validates a DNS name or IP address and folds ASCII uppercase letters in DNS names to lowercase.',
		argnames is ['Identity', 'Normalized']
	]).

	:- private(x509_check_path/5).
	:- mode(x509_check_path(?list, @nonvar, @list(compound), @compound, @compound), zero_or_one).
	:- info(x509_check_path/5, [
		comment is 'Checks a path using a validated instant, validated requirements and a normalized reference identity. In building mode only the leaf is supplied.',
		argnames is ['Path', 'Mode', 'TrustAnchors', 'Time', 'Requirements']
	]).

	:- private(authority_matches/3).
	:- mode(authority_matches(@list(compound), @compound, @list(compound)), zero_or_one).
	:- info(authority_matches/3, [
		comment is 'Checks the authority key identifier and optional issuer name and serial against the signing certificate.',
		argnames is ['Values', 'IssuerAndSerial', 'ParentValues']
	]).

	:- private(x509_extensions/2).
	:- mode(x509_extensions(@list(compound), -list(compound)), zero_or_one).
	:- info(x509_extensions/2, [
		comment is 'Decodes supported extensions and checks criticality. The caller checks the permitted purposes.',
		argnames is ['Extensions', 'Values']
	]).

	:- private(x509_decode_extensions/4).
	:- mode(x509_decode_extensions(@list(compound), @atom, -list(compound), ?list(compound)), one_or_error).
	:- info(x509_decode_extensions/4, [
		comment is 'Decodes recognized certificate or CRL entry extensions into a difference list of criticality and value pairs. Retains unknown identifiers for policy checks.',
		argnames is ['Extensions', 'Kind', 'Values', 'Tail'],
		exceptions is [
			'A recognized extension ``Extension`` has a malformed value' - domain_error(x509_extension, 'Extension')
		]
	]).

	:- private(x509_approved_extensions/2).
	:- mode(x509_approved_extensions(@list(compound), -list(compound)), zero_or_one).
	:- info(x509_approved_extensions/2, [
		comment is 'Checks certificate extension policy and returns the recognized values.',
		argnames is ['Decoded', 'Approved']
	]).

	:- private(x509_ca_constraints/2).
	:- mode(x509_ca_constraints(@list(compound), @non_negative_integer), zero_or_one).
	:- info(x509_ca_constraints/2, [
		comment is 'Checks the CA flag, path length limit, and certificate signing usage.',
		argnames is ['Values', 'NonSelfIssuedCAsBelow']
	]).

	:- private(x509_target_constraints/4).
	:- mode(x509_target_constraints(@atom, @list(compound), @atom, @atom), zero_or_one).
	:- info(x509_target_constraints/4, [
		comment is 'Checks end-entity constraints and compatibility between the key, usage, and purpose.',
		argnames is ['Algorithm', 'Values', 'Usage', 'Purpose']
	]).

	:- uses(list, [
		member/2, memberchk/2, remove_duplicates/2
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	x509_verify_identity(Certificate, Identity) :-
		context(Context),
		check(ground(compound), Certificate, Context),
		check(ground(compound), Identity, Context),
		(	x509_reference_name(Identity, Name) ->
			true
		;	throw(error(domain_error(x509_identity, Identity), Context))
		),
		catch(
			x509::subject_alternative_names(Certificate, Names),
			error(domain_error(Domain, Value), _),
			(	Domain == x509_certificate -> fail
			;	Domain == x509_extension -> fail
			;	throw(error(domain_error(Domain, Value), Context))
			)
		),
		matches_identity(Names, Name).

	% Decoded subject alternative names contain address bytes or DNS codes.
	matches_identity(Names, ip_address(Bytes)) :-
		memberchk(ip_address(Bytes), Names),
		!.
	matches_identity(Names, dns_name(Folded)) :-
		once((member(dns_name(Codes), Names), dns_codes(Codes, 0, 0, Folded))).

	x509_reference_name(ip_address(Address), ip_address(Bytes)) :-
		atom(Address),
		atom_codes(Address, Codes),
		phrase(ip_grammars(codes)::ip_address(Bytes), Codes).
	x509_reference_name(dns_name(Name), dns_name(Folded)) :-
		atom(Name),
		atom_length(Name, Size), Size =< 253,
		atom_codes(Name, Codes),
		dns_codes(Codes, 0, 0, Folded),
		% IP literals must be matched against an iPAddress SAN.
		once((member(Letter, Folded), Letter >= 97, Letter =< 122)).

	dns_codes([], Count, Previous, []) :-
		Count > 0, Previous =\= 45.
	dns_codes([Code| Codes], Count, Previous, [Lower| Rest]) :-
		(	Code =:= 46 ->
			Count > 0, Previous =\= 45,
			Lower = Code, Next = 0
		;	Count < 63,
			(	Code >= 65, Code =< 90 -> Lower is Code + 32
			;	Code >= 97, Code =< 122 -> Lower = Code
			;	Code >= 48, Code =< 57 -> Lower = Code
			;	Code =:= 45, Count > 0, Lower = Code
			),
			Next is Count + 1
		),
		dns_codes(Codes, Next, Code, Rest).

	x509_validate_path(Path, TrustAnchors, Time) :-
		context(Context),
		check(ground(list(compound)), Path, Context),
		validate_path(Path, ordered, TrustAnchors, Time, [], Context).

	x509_validate_path(Path, TrustAnchors, Time, Options) :-
		context(Context),
		check(ground(list(compound)), Path, Context),
		validate_path(Path, ordered, TrustAnchors, Time, Options, Context).

	x509_build_path(Leaf, Candidates, TrustAnchors, Time, Path) :-
		context(Context),
		build_path(Leaf, Candidates, TrustAnchors, Time, Path, [], Context).

	x509_build_path(Leaf, Candidates, TrustAnchors, Time, Path, Options) :-
		context(Context),
		build_path(Leaf, Candidates, TrustAnchors, Time, Path, Options, Context).

	build_path(Leaf, Candidates, TrustAnchors, Time, Path, Options, Context) :-
		check(ground(compound), Leaf, Context),
		check(ground(list(compound)), Candidates, Context),
		validate_path([Leaf| Intermediates], candidates(Candidates), TrustAnchors, Time, Options, Context),
		Path = [Leaf| Intermediates].

	validate_path(Path, Mode, TrustAnchors, Time, Options, Context) :-
		check(ground(list(compound)), TrustAnchors, Context),
		check(ground(list(compound)), Options, Context),
		(	requirements(Options, Usage, Purpose, CRLs, Name) ->
			::check_x509_time(Time, Context),
			x509_check_path(Path, Mode, TrustAnchors, Time, requirements(Usage, Purpose, CRLs, Name))
		;	throw(error(domain_error(x509_validation_options, Options), Context))
		).

	x509_check_path([Leaf| Intermediates], Mode, TrustAnchors, Time, requirements(Usage, Purpose, CRLs, Name)) :-
		once((
			certificate_info(Leaf, Time, Purpose, Target),
			Target = cert(_, IssuerSerial, _, Algorithm, _, Extensions),
			(	Name == none ->
				true
			;	memberchk(_-subject_alternative_names(Names), Extensions),
				matches_identity(Names, Name)
			),
			x509_target_constraints(Algorithm, Extensions, Usage, Purpose),
			issuer_source(Mode, TrustAnchors, Time, Purpose, Source),
			validate_issuers(Intermediates, Source, Target, Time, CRLs, 0, [IssuerSerial])
		)).

	requirements([], Usage, Purpose, CRLs, Name) :-
		(	var(Name) -> Name = none ; true ),
		(	var(Usage) -> Usage = none ; true ),
		(	var(Purpose) -> Purpose = none ; true ),
		(	var(CRLs) -> CRLs = none ; true ).
	requirements([identity(Reference)| Options], Usage, Purpose, CRLs, Name) :-
		!,
		var(Name),
		x509_reference_name(Reference, Name),
		requirements(Options, Usage, Purpose, CRLs, Name).
	requirements([crls(List)| Options], Usage, Purpose, CRLs, Name) :-
		!,
		var(CRLs),
		valid(list(compound), List),
		CRLs = List,
		requirements(Options, Usage, Purpose, CRLs, Name).
	requirements([key_usage(Value)| Options], Usage, Purpose, CRLs, Name) :-
		!,
		var(Usage),
		memberchk(Value, [digital_signature,non_repudiation,key_encipherment,key_agreement,crl_sign,encipher_only,decipher_only]),
		Usage = Value,
		requirements(Options, Usage, Purpose, CRLs, Name).
	requirements([extended_key_usage(Value)| Options], Usage, Purpose, CRLs, Name) :-
		var(Purpose),
		purpose_usages(Value, _),
		Purpose = Value,
		requirements(Options, Usage, Purpose, CRLs, Name).

	% An ordered path must be consumed exactly as supplied. For building,
	% decode each candidate once and keep trusted issuers separate.
	issuer_source(ordered, Anchors, Time, Purpose, ordered(Anchors,Time,Purpose)).
	issuer_source(candidates(Certificates), Anchors, Time, Purpose, pool(Trusted,Candidates)) :-
		issuer_pool(Anchors, Time, Purpose, Trusted),
		Trusted = [_| _],
		issuer_pool(Certificates, Time, Purpose, Candidates).

	issuer_pool(Certificates, Time, Purpose, Pool) :-
		remove_duplicates(Certificates, Unique),
		findall(Info, (
			member(Certificate, Unique),
			certificate_info(Certificate, Time, Purpose, Info),
			Info = cert(_, _, _, _, _, Extensions),
			x509_ca_constraints(Extensions, 0)
		), Pool).

	anchor(ordered(Anchors,Time,Purpose), Parent) :-
		member(Anchor, Anchors),
		certificate_info(Anchor, Time, Purpose, Parent).
	anchor(pool(Anchors,_), Parent) :-
		member(Parent, Anchors).

	intermediate(ordered(_,Time,Purpose), Certificate, Parent) :-
		certificate_info(Certificate, Time, Purpose, Parent).
	intermediate(pool(_,Candidates), Certificate, Parent) :-
		member(Parent, Candidates),
		Parent = cert(Certificate, _, _, _, _, _).

	% When building, try a direct trust anchor before extending the path.
	% The seen issuer/serial pairs are local to the current branch.
	validate_issuers([], Source, Child, Time, CRLs, Below, Seen) :-
		anchor(Source, Parent),
		issuer(Parent, Child, Time, CRLs, Below, Seen).
	validate_issuers([Certificate| Rest], Source, Child, Time, CRLs, Below, Seen) :-
		intermediate(Source, Certificate, Parent),
		issuer(Parent, Child, Time, CRLs, Below, Seen),
		Parent = cert(_, Issuer-Serial, Subject, _, _, _),
		% A self-issued intermediate still requires a valid signature.
		(	Issuer == Subject ->
			Next = Below
		;	Next is Below + 1
		),
		validate_issuers(Rest, Source, Parent, Time, CRLs, Next, [Issuer-Serial| Seen]).

	issuer(Parent, Child, Time, CRLs, Below, Seen) :-
		Child = cert(Signed, Name-_, _, _, _, ChildExtensions),
		Parent = cert(Certificate, Identity, Name, Algorithm, PublicKey, Extensions),
		\+ member(Identity, Seen),
		x509_ca_constraints(Extensions, Below),
		authority_matches(ChildExtensions, Identity, Extensions),
		::signature_oid(Algorithm, _),
		::x509_verify_signature(Signed, Algorithm, PublicKey),
		(	CRLs == none ->
			true
		;	Signed = certificate(tbs(_,Serial,_,_,_,_,_,_,_,_),_),
			::x509_crl_check(CRLs, Certificate, Time, Serial)
		).

	x509_ca_constraints(Extensions, Below) :-
		memberchk(true-basic_constraints(true, Limit), Extensions),
		(	Limit == none ->
			true
		;	Below =< Limit
		),
		(	member(_-key_usage(Usages), Extensions) ->
			memberchk(key_cert_sign, Usages),
			allowed_flags(Usages, [digital_signature,non_repudiation,key_cert_sign,crl_sign])
		;	true
		).

	% Compare the complete DER names, including the order of the RDNs.
	% The encoded serial handles equivalent integer representations.
	certificate_info(Certificate, Time, Purpose, Info) :-
		catch(x509::valid_at(Certificate, Time), error(domain_error(x509_certificate, _), _), fail),
		Certificate = certificate(tbs(_,Serial,_,Issuer,_,Subject,_,_,_,Raw), _),
		der::generate(Issuer, IssuerDER),
		der::generate(Subject, SubjectDER),
		der::generate(Serial, SerialDER),
		::x509_public_key(Certificate, Algorithm, PublicKey),
		x509_extensions(Raw, Values),
		(	member(Critical-extended_key_usage(Purposes), Values) ->
			(	member(any_extended_key_usage, Purposes) ->
				true
			;	Purpose == none ->
				Critical == false
			;	memberchk(Purpose, Purposes)
			)
		;	true
		),
		Info = cert(Certificate, IssuerDER-SerialDER, SubjectDER, Algorithm, PublicKey, Values).

	% Received certificates with malformed extensions fail validation.
	% Issuance reports the same decoding errors in the caller context.
	x509_extensions(Extensions, Values) :-
		catch(x509_decode_extensions(Extensions, certificate, Decoded, []), error(domain_error(x509_extension, _), _), fail),
		x509_approved_extensions(Decoded, Values).

	% Decode the complete input before applying any criticality or usage rules.
	x509_decode_extensions([], _, Tail, Tail).
	x509_decode_extensions([Extension| Rest], Kind, [Critical-Value| Values], Tail) :-
		Extension = extension(OID, Critical, _),
		(	OID = [2,5,29,Number],
			recognized_extension(Kind, Number) ->
			x509::decode_extension(Extension, Value)
		;	Value = unknown(OID)
		),
		x509_decode_extensions(Rest, Kind, Values, Tail).

	recognized_extension(certificate, Number) :-
		memberchk(Number, [14,15,17,19,35,37]).
	recognized_extension(crl_entry, Number) :-
		memberchk(Number, [21,24]).

	x509_approved_extensions([], []).
	x509_approved_extensions([Critical-Value| Rest], Values) :-
		(	Value = unknown(OID) ->
			% Reject unsupported critical extensions and unimplemented constraints.
			Critical == false,
			\+ (OID = [2,5,29,N], memberchk(N, [30,33,36,54])),
			Values = Tail
		;	extension_allowed(Value, Critical),
			Values = [Critical-Value| Tail]
		),
		x509_approved_extensions(Rest, Tail).

	extension_allowed(basic_constraints(_, _), _).
	extension_allowed(key_usage(_), _).
	extension_allowed(extended_key_usage(_), _).
	extension_allowed(subject_key_identifier(_), false).
	extension_allowed(authority_key_identifier(_, _, _), false).
	extension_allowed(subject_alternative_names(Names), Critical) :-
		(	Critical == true -> supported_names(Names) ; true ).

	supported_names([]).
	supported_names([Name| Names]) :-
		functor(Name, Functor, 1),
		memberchk(Functor, [dns_name,rfc822_name,uri,ip_address,directory_name,registered_id]),
		supported_names(Names).

	% The AKI authorityCertIssuer names the issuer of the parent
	% certificate, not the parent subject. The serial is paired with it.
	authority_matches(Child, Issuer-Serial, Parent) :-
		(	member(_-authority_key_identifier(Key, Names, Number), Child) ->
			(	Key \== none,
				member(_-subject_key_identifier(ID), Parent) ->
				ID == Key
			;	true
			),
			(	Names == none ->
				true
			;	der::generate(Number, Serial),
				once((member(directory_name(Name), Names), der::generate(Name, Issuer)))
			)
		;	true
		).

	x509_target_constraints(Algorithm, Extensions, Usage, Purpose) :-
		\+ member(_-basic_constraints(true, _), Extensions),
		target_usages(Algorithm, Allowed),
		(	member(_-key_usage(Flags), Extensions) ->
			allowed_flags(Flags, Allowed),
			(	Usage == none ->
				Effective = Flags
			;	memberchk(Usage, Flags),
				Effective = [Usage]
			)
		;	Usage == none, Effective = Allowed
		),
		(	Purpose == none ->
			true
		;	memberchk(_-extended_key_usage(_), Extensions),
			purpose_usages(Purpose, Compatible),
			once((member(Flag, Effective), memberchk(Flag, Compatible)))
		).

	allowed_flags([], _).
	allowed_flags([Flag| Flags], Allowed) :-
		memberchk(Flag, Allowed),
		allowed_flags(Flags, Allowed).

	target_usages(ed25519, [digital_signature,non_repudiation,crl_sign]).
	target_usages(mldsa65, [digital_signature,non_repudiation,crl_sign]).
	target_usages(mldsa65_ed25519, [digital_signature,non_repudiation,crl_sign]).
	target_usages(x25519, [key_agreement,encipher_only,decipher_only]).
	target_usages(mlkem768, [key_encipherment]).
	target_usages(xwing, [key_encipherment]).

	% RFC 5280 section 4.2.1.12. A requested usage and purpose must
	% authorize the same operation on the target key.
	purpose_usages(server_auth, [digital_signature,key_encipherment,key_agreement]).
	purpose_usages(client_auth, [digital_signature,key_agreement]).
	purpose_usages(code_signing, [digital_signature]).
	purpose_usages(email_protection, [digital_signature,non_repudiation,key_encipherment,key_agreement]).
	purpose_usages(time_stamping, [digital_signature,non_repudiation]).
	purpose_usages(ocsp_signing, [digital_signature,non_repudiation]).

:- end_category.
