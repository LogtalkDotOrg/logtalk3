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


:- category(x509_extensions).

	:- info([
		version is 1:2:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Typed X.509 certificate, CRL, and CRL entry extensions (RFC 5280, sections 4.2, 5.2, and 5.3).',
		see_also is [x509, x509_crl, der]
	]).

	:- public(basic_constraints/3).
	:- mode(basic_constraints(@compound, -boolean, -nonvar), zero_or_one_or_error).
	:- info(basic_constraints/3, [
		comment is 'Returns the CA flag and the non-negative path length constraint, or ``none`` for an absent constraint. Fails if the extension is absent.',
		argnames is ['Certificate', 'CA', 'PathLength'],
		see_also is [encode_extension/3, decode_extension/2],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'The requested ``Extension`` in ``Certificate`` has a malformed or unsupported value' - domain_error(x509_extension, 'Extension')
		]
	]).

	:- public(key_usage/2).
	:- mode(key_usage(@compound, -list(atom)), zero_or_one_or_error).
	:- info(key_usage/2, [
		comment is 'Returns the asserted key usage flags in bit order. Fails if the extension is absent.',
		argnames is ['Certificate', 'Usages'],
		see_also is [encode_extension/3, decode_extension/2],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'The requested ``Extension`` in ``Certificate`` has a malformed or unsupported value' - domain_error(x509_extension, 'Extension')
		]
	]).

	:- public(extended_key_usage/2).
	:- mode(extended_key_usage(@compound, -list), zero_or_one_or_error).
	:- info(extended_key_usage/2, [
		comment is 'Returns the key purposes in order as atoms for standard purposes and ``oid(Arcs)`` terms for other purposes. Fails if the extension is absent.',
		argnames is ['Certificate', 'Purposes'],
		see_also is [encode_extension/3, decode_extension/2],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'The requested ``Extension`` in ``Certificate`` has a malformed or unsupported value' - domain_error(x509_extension, 'Extension')
		]
	]).

	:- public(subject_alternative_names/2).
	:- mode(subject_alternative_names(@compound, -list(compound)), zero_or_one_or_error).
	:- info(subject_alternative_names/2, [
		comment is 'Returns the subject GeneralName terms in order. Text values use lists of character codes. Fails if the extension is absent.',
		argnames is ['Certificate', 'Names'],
		see_also is [encode_extension/3, decode_extension/2],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'The requested ``Extension`` in ``Certificate`` has a malformed or unsupported value' - domain_error(x509_extension, 'Extension')
		]
	]).

	:- public(subject_key_identifier/2).
	:- mode(subject_key_identifier(@compound, -list(byte)), zero_or_one_or_error).
	:- info(subject_key_identifier/2, [
		comment is 'Returns the subject key identifier bytes. Fails if the extension is absent.',
		argnames is ['Certificate', 'Identifier'],
		see_also is [encode_extension/3, decode_extension/2],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'The requested ``Extension`` in ``Certificate`` has a malformed or unsupported value' - domain_error(x509_extension, 'Extension')
		]
	]).

	:- public(authority_key_identifier/2).
	:- mode(authority_key_identifier(@compound, -compound), zero_or_one_or_error).
	:- info(authority_key_identifier/2, [
		comment is 'Returns ``authority_key_identifier(KeyID, IssuerNames, Serial)``. Each absent field is represented by ``none``. Fails if the extension is absent.',
		argnames is ['Certificate', 'Identifier'],
		see_also is [encode_extension/3, decode_extension/2],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'The requested ``Extension`` in ``Certificate`` has a malformed or unsupported value' - domain_error(x509_extension, 'Extension')
		]
	]).

	:- public(encode_extension/3).
	:- mode(encode_extension(@compound, @boolean, -compound), one_or_error).
	:- info(encode_extension/3, [
		comment is 'Encodes a typed value as an ``extension(Arcs, Critical, Bytes)`` term for a certificate, CRL, or CRL entry. Textual names and times accept atoms or character code lists. IP addresses accept IPv4 or IPv6 atoms or network-order byte lists. The caller selects the critical flag.',
		argnames is ['Value', 'Critical', 'Extension'],
		see_also is [decode_extension/2],
		exceptions is [
			'``Value`` is not ground' - instantiation_error,
			'``Critical`` is a variable' - instantiation_error,
			'``Value`` is ground but not a compound term' - type_error(compound, 'Value'),
			'``Critical`` is neither a variable nor an atom' - type_error(atom, 'Critical'),
			'``Value`` is a ground compound term but not a supported extension value' - domain_error(x509_extension_value, 'Value'),
			'``Critical`` is an atom other than ``true`` or ``false``' - domain_error(boolean, 'Critical')
		]
	]).

	:- public(decode_extension/2).
	:- mode(decode_extension(@compound, -compound), one_or_error).
	:- info(decode_extension/2, [
		comment is 'Decodes an ``extension(Arcs, Critical, Bytes)`` term into a typed extension value. Textual names and times are returned as character code lists and IP addresses as network-order byte lists. The critical flag is independent of the value.',
		argnames is ['Extension', 'Value'],
		see_also is [encode_extension/3],
		exceptions is [
			'``Extension`` is not ground' - instantiation_error,
			'``Extension`` is ground but not a compound term' - type_error(compound, 'Extension'),
			'``Extension`` is a ground compound term but not a supported X.509 extension' - domain_error(x509_extension, 'Extension')
		]
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	basic_constraints(Certificate, CA, PathLength) :-
		context(Context),
		read_extension(Certificate, basic_constraints(CA, PathLength), Context).

	key_usage(Certificate, Usages) :-
		context(Context),
		read_extension(Certificate, key_usage(Usages), Context).

	extended_key_usage(Certificate, Purposes) :-
		context(Context),
		read_extension(Certificate, extended_key_usage(Purposes), Context).

	subject_alternative_names(Certificate, Names) :-
		context(Context),
		read_extension(Certificate, subject_alternative_names(Names), Context).

	subject_key_identifier(Certificate, Identifier) :-
		context(Context),
		read_extension(Certificate, subject_key_identifier(Identifier), Context).

	authority_key_identifier(Certificate, Identifier) :-
		context(Context),
		read_extension(Certificate, authority_key_identifier(Key, Issuer, Serial), Context),
		Identifier = authority_key_identifier(Key, Issuer, Serial).

	% look up just the requested OID; an absent extension fails, whereas
	% a present but undecodable value must never look absent
	read_extension(Certificate, Value, Context) :-
		extension_oid(Value, OID),
		Extension = extension(OID, _, _),
		catch(
			once(::extension(Certificate, Extension)),
			error(Error, logtalk(_, _)),
			throw(error(Error, Context))
		),
		decode(Extension, Value, Context).

	encode_extension(Value, Critical, Extension) :-
		context(Context),
		check(ground(compound), Value, Context),
		check(boolean, Critical, Context),
		(	extension_oid(Value, OID),
			extension_term(Value, Term),
			encode_der(Term, Bytes) ->
			Extension = extension(OID, Critical, Bytes)
		;	domain_error(x509_extension_value, Value)
		).

	decode_extension(Extension, Value) :-
		context(Context),
		check(ground(compound), Extension, Context),
		decode(Extension, Value, Context).

	decode(Extension, Value, Context) :-
		(	Extension = extension(OID, Critical, Bytes),
			extension_oid(Decoded, OID),
			valid(boolean, Critical),
			valid(list(byte), Bytes),
			decode_der(Bytes, Term),
			extension_term(Decoded, Term) ->
			Value = Decoded
		;	throw(error(domain_error(x509_extension, Extension), Context))
		).

	encode_der(Term, Bytes) :-
		catch(der::generate(Term, Bytes), error(domain_error(der_term, _), _), fail).

	decode_der(Bytes, Term) :-
		catch(der::parse(Bytes, Term), error(domain_error(der_byte_sequence, _), _), fail).

	extension_oid(basic_constraints(_, _), [2,5,29,19]).
	extension_oid(key_usage(_), [2,5,29,15]).
	extension_oid(extended_key_usage(_), [2,5,29,37]).
	extension_oid(subject_alternative_names(_), [2,5,29,17]).
	extension_oid(subject_key_identifier(_), [2,5,29,14]).
	extension_oid(authority_key_identifier(_, _, _), [2,5,29,35]).
	extension_oid(crl_number(_), [2,5,29,20]).
	extension_oid(crl_reason(_), [2,5,29,21]).
	extension_oid(invalidity_date(_), [2,5,29,24]).

	% cA defaults to false. DER omits a default value
	extension_term(basic_constraints(false, none), sequence([])).
	extension_term(basic_constraints(true, none), sequence([boolean(true)])).
	extension_term(basic_constraints(true, Length), sequence([boolean(true), integer(Length)])) :-
		integer(Length),
		Length >= 0.
	extension_term(key_usage(Usages), bit_string(Unused, Bytes)) :-
		key_usage_bits(Usages, Unused, Bytes).
	extension_term(extended_key_usage(Purposes), sequence(Identifiers)) :-
		purposes(Purposes, Identifiers),
		Purposes = [_| _].
	extension_term(subject_alternative_names(Names), sequence(Values)) :-
		general_names(Names, Values).
	extension_term(subject_key_identifier([Byte| Bytes]), octet_string([Byte| Bytes])).
	extension_term(authority_key_identifier(Key, Issuer, Serial), sequence(Fields)) :-
		authority_key(Key, Fields, Rest),
		authority_issuer(Issuer, Serial, Rest),
		Fields = [_| _].
	extension_term(crl_number(Number), Number) :-
		::non_negative_number(Number, _).
	extension_term(crl_reason(Reason), enumerated(Code)) :-
		reason(Reason, Code).
	extension_term(invalidity_date(generalized_time(Text)), generalized_time(Text)) :-
		::time_key(generalized_time(Text), _).

	reason(unspecified, 0).
	reason(key_compromise, 1).
	reason(ca_compromise, 2).
	reason(affiliation_changed, 3).
	reason(superseded, 4).
	reason(cessation_of_operation, 5).
	reason(certificate_hold, 6).
	reason(remove_from_crl, 8).
	reason(privilege_withdrawn, 9).
	reason(aa_compromise, 10).

	% named bits start at the most significant bit; store the nine
	% defined flags in a mask with decipherOnly in the low bit
	usage(digital_signature, 256).
	usage(non_repudiation, 128).
	usage(key_encipherment, 64).
	usage(data_encipherment, 32).
	usage(key_agreement, 16).
	usage(key_cert_sign, 8).
	usage(crl_sign, 4).
	usage(encipher_only, 2).
	usage(decipher_only, 1).

	key_usage_bits(Usages, Unused, Bytes) :-
		(	var(Usages) ->
			(	Bytes = [First] ->
				Mask is First << 1
			;	Bytes = [First, 128],
				Mask is (First << 1) + 1
			),
			findall(Usage, (usage(Usage, Bit), Mask /\ Bit =\= 0), Usages)
		;	usage_mask(Usages, 0, Mask)
		),
		Mask > 0,
		(	Mask /\ 3 =:= 0 ->
			true
		;	Mask /\ 16 =\= 0
		),
		First is Mask >> 1,
		% DER omits all trailing zero bits in a named bit list
		(	Mask /\ 1 =:= 1 ->
			Bytes = [First, 128], Unused = 7
		;	Bytes = [First], trailing_zeros(First, 0, Unused)
		).

	usage_mask([], Mask, Mask).
	usage_mask([Usage| Usages], Acc, Mask) :-
		usage(Usage, Bit),
		Acc /\ Bit =:= 0,
		Next is Acc + Bit,
		usage_mask(Usages, Next, Mask).

	trailing_zeros(Byte, Count, Unused) :-
		(	Byte /\ 1 =:= 1 ->
			Unused = Count
		;	Rest is Byte >> 1,
			Next is Count + 1,
			trailing_zeros(Rest, Next, Unused)
		).

	purposes([], []).
	purposes([Purpose| Purposes], [oid(OID)| Identifiers]) :-
		(	purpose(Purpose, OID) ->
			true
		;	Purpose = oid(OID),
			\+ purpose(_, OID)
		),
		purposes(Purposes, Identifiers).

	purpose(any_extended_key_usage, [2,5,29,37,0]).
	purpose(server_auth, [1,3,6,1,5,5,7,3,1]).
	purpose(client_auth, [1,3,6,1,5,5,7,3,2]).
	purpose(code_signing, [1,3,6,1,5,5,7,3,3]).
	purpose(email_protection, [1,3,6,1,5,5,7,3,4]).
	purpose(time_stamping, [1,3,6,1,5,5,7,3,8]).
	purpose(ocsp_signing, [1,3,6,1,5,5,7,3,9]).

	% GeneralNames are shared by subjectAltName and authorityCertIssuer
	general_names(Names, Values) :-
		name_list(Names, Values),
		Names = [_| _].

	name_list([], []).
	name_list([Name| Names], [Value| Values]) :-
		general_name(Name, Value),
		name_list(Names, Values).

	general_name(other_name(OID, Value), tagged(context, 0, constructed([oid(OID), tagged(context, 0, constructed([Value]))]))).
	general_name(rfc822_name(Text), tagged(context, 1, primitive(Codes))) :-
		::text_codes(Text, Codes),
		ia5_text(Codes).
	general_name(dns_name(Text), tagged(context, 2, primitive(Codes))) :-
		::text_codes(Text, Codes),
		ia5_text(Codes).
	general_name(x400_address(Fields), tagged(context, 3, constructed(Fields))) :-
		Fields = [sequence(_)| Optional],
		address_optional(Optional).
	general_name(directory_name(Name), tagged(context, 4, constructed([Name]))) :-
		Name = sequence([_| _]),
		::name(Name).
	general_name(edi_party_name(Assigner, Party), tagged(context, 5, constructed(Fields))) :-
		edi_fields(Assigner, Party, Fields),
		directory_string(Party).
	general_name(uri(Text), tagged(context, 6, primitive(Codes))) :-
		::text_codes(Text, Codes),
		ia5_text(Codes).
	general_name(ip_address(Address), tagged(context, 7, primitive(Bytes))) :-
		(	atom(Address) ->
			atom_codes(Address, Codes),
			phrase(ip_grammars(codes)::ip_address(Bytes), Codes)
		;	Address = Bytes,
			(	valid(list(byte, 4), Bytes) ->
				true
			;	valid(list(byte, 16), Bytes)
			)
		).
	general_name(registered_id(Arcs), tagged(context, 8, primitive(Bytes))) :-
		implicit_primitive(6, oid(Arcs), Bytes).

	% retain X.400 address components as DER terms
	address_optional([]).
	address_optional([sequence([_| _])]).
	address_optional([set_of([_| _])]).
	address_optional([sequence([_| _]), set_of([_| _])]).

	edi_fields(none, Party, [tagged(context, 1, constructed([Party]))]).
	edi_fields(Assigner, Party, [tagged(context, 0, constructed([Assigner])), tagged(context, 1, constructed([Party]))]) :-
		directory_string(Assigner).

	directory_string(utf8_string(Text)) :-
		::text_codes(Text, Codes),
		Codes = [_| _].
	directory_string(printable_string(Text)) :-
		::text_codes(Text, Codes),
		Codes = [_| _].

	% these IA5 names use visible ASCII. Preserve the supplied text
	% without interning input strings as atoms or matching identities
	ia5_text([Code| Codes]) :-
		integer(Code),
		32 < Code, Code < 127,
		(	Codes == [] ->
			true
		;	ia5_text(Codes)
		).

	authority_key([Byte| Bytes], [tagged(context, 0, primitive([Byte| Bytes]))| Fields], Fields) :-
		!.
	authority_key(none, Fields, Fields).

	authority_issuer(none, none, []).
	authority_issuer(Names, Serial, [tagged(context, 1, constructed(Values)), tagged(context, 2, primitive(Bytes))]) :-
		general_names(Names, Values),
		implicit_primitive(2, Serial, Bytes),
		::serial(Serial, _).

	% reuse the DER codec for implicitly tagged INTEGERs and OIDs,
	% including long-form lengths and serials outside the integer range;
	% the OCTET STRING tag gives access to the contents without the header
	implicit_primitive(Tag, Term, Bytes) :-
		(	var(Bytes) ->
			encode_der(Term, [Tag| Tail]),
			decode_der([4| Tail], octet_string(Bytes))
		;	encode_der(octet_string(Bytes), [4| Tail]),
			decode_der([Tag| Tail], Term)
		).

:- end_category.
