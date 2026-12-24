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


:- category(x509_crl).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'X.509 certificate revocation lists (RFC 5280 section 5). Decoding and serial number lookup do not authenticate a CRL.',
		see_also is [x509, x509_extensions, der, pem]
	]).

	:- public(parse_crl/2).
	:- mode(parse_crl(@list(byte), -compound), one_or_error).
	:- info(parse_crl/2, [
		comment is 'Decodes exactly one DER CRL. Rejects trailing bytes.',
		argnames is ['Bytes', 'CRL'],
		exceptions is [
			'``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Bytes`` is a byte list but not a single supported DER CRL' - domain_error(x509_crl_byte_sequence, 'Bytes')
		]
	]).

	:- public(generate_crl/2).
	:- mode(generate_crl(@compound, -list(byte)), one_or_error).
	:- info(generate_crl/2, [
		comment is 'Encodes a CRL as DER using the supplied signature.',
		argnames is ['CRL', 'Bytes'],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(generate_tbs_crl/2).
	:- mode(generate_tbs_crl(@compound, -list(byte)), one_or_error).
	:- info(generate_tbs_crl/2, [
		comment is 'Encodes a ground ``tbs_crl/7`` term as a DER TBSCertList for signing.',
		argnames is ['TBS', 'Bytes'],
		see_also is [tbs_crl/2],
		exceptions is [
			'``TBS`` is not ground' - instantiation_error,
			'``TBS`` is ground but not a compound term' - type_error(compound, 'TBS'),
			'``TBS`` is a ground compound term but not a supported TBSCertList' - domain_error(x509_tbs_crl, 'TBS')
		]
	]).

	:- public(read_crl/2).
	:- mode(read_crl(@compound, -compound), one_or_error).
	:- info(read_crl/2, [
		comment is 'Reads exactly one ``X509 CRL`` block from a PEM text source.',
		argnames is ['Source', 'CRL'],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Source`` is ``atom(Atom)`` and ``Atom`` is a variable' - instantiation_error,
			'``Source`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Source`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Source`` is ``chars(Chars)`` and ``Chars`` is a partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Source`` is ``codes(Codes)`` and ``Codes`` is a partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Source`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Source`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support input' - type_error(stream_or_alias(input), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Source`` is a compound term with an unsupported functor or arity' - domain_error(pem_source, 'Source'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'A PEM block has a ``Label`` other than ``X509 CRL``' - domain_error(x509_pem_label, 'Label'),
			'The payload ``Bytes`` of a PEM block is not a single supported DER CRL' - domain_error(x509_crl_byte_sequence, 'Bytes'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'The text does not contain exactly one well-formed PEM block' - representation_error(pem),
			'The payload is not canonical Base64 after whitespace removal' - representation_error(base64)
		]
	]).

	:- public(write_crl/2).
	:- mode(write_crl(+compound, @compound), zero_or_one_or_error).
	:- info(write_crl/2, [
		comment is 'Writes one ``X509 CRL`` block to a PEM text sink. Fails if the generated PEM differs from the text supplied in the sink.',
		argnames is ['Sink', 'CRL'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Sink`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Sink`` is ``chars(Chars)`` and ``Chars`` is a non-variable partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Sink`` is ``codes(Codes)`` and ``Codes`` is a non-variable partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``CRL`` is not ground' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Sink`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Sink`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support output' - type_error(stream_or_alias(output), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``Sink`` is a compound term with an unsupported functor or arity' - domain_error(pem_sink, 'Sink'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'A directory in ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream')
		]
	]).

	:- public(crl_version/2).
	:- mode(crl_version(@compound, -atom), one_or_error).
	:- info(crl_version/2, [
		comment is 'Returns the CRL version, either v1 or v2.',
		argnames is ['CRL', 'Version'],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(crl_issuer/2).
	:- mode(crl_issuer(@compound, -compound), one_or_error).
	:- info(crl_issuer/2, [
		comment is 'Returns the CRL issuer distinguished name.',
		argnames is ['CRL', 'Issuer'],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(crl_updates/3).
	:- mode(crl_updates(@compound, -compound, -nonvar), one_or_error).
	:- info(crl_updates/3, [
		comment is 'Returns ``ThisUpdate`` and ``NextUpdate`` as DER times. An absent ``NextUpdate`` is represented by none.',
		argnames is ['CRL', 'ThisUpdate', 'NextUpdate'],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(crl_valid_at/2).
	:- mode(crl_valid_at(@compound, @compound), zero_or_one_or_error).
	:- info(crl_valid_at/2, [
		comment is 'Checks only the update interval. Supply ``utc_time(Text)`` or ``generalized_time(Text)`` with whole seconds, using an atom or a character code list. Succeeds at or after ``ThisUpdate`` and strictly before ``NextUpdate``. Fails when ``NextUpdate`` is absent.',
		argnames is ['CRL', 'Time'],
		see_also is [crl_updates/3],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``Time`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- public(crl_extension/2).
	:- mode(crl_extension(@compound, ?compound), zero_or_more_or_error).
	:- info(crl_extension/2, [
		comment is 'Enumerates complete ``extension(OID, Critical, Bytes)`` terms in CRL order. Each term can be passed directly to ``decode_extension/2``.',
		argnames is ['CRL', 'Extension'],
		see_also is [crl_extension/3],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(crl_extension/3).
	:- mode(crl_extension(@compound, ?list(non_negative_integer), ?compound), zero_or_more_or_error).
	:- info(crl_extension/3, [
		comment is 'Enumerates, in CRL order, extension OID arc lists and ``extension(Critical, Bytes)`` terms. The bytes are the contents of the extnValue OCTET STRING.',
		argnames is ['CRL', 'OID', 'Extension'],
		see_also is [crl_extension/2],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(crl_signature/3).
	:- mode(crl_signature(@compound, -compound, -compound), one_or_error).
	:- info(crl_signature/3, [
		comment is 'Returns the signature AlgorithmIdentifier and signature BIT STRING as DER terms.',
		argnames is ['CRL', 'Algorithm', 'Signature'],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(tbs_crl/2).
	:- mode(tbs_crl(@compound, -list(byte)), one_or_error).
	:- info(tbs_crl/2, [
		comment is 'Returns the DER encoding of the TBSCertList covered by the signature.',
		argnames is ['CRL', 'Bytes'],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(crl_entries/2).
	:- mode(crl_entries(@compound, -list(compound)), one_or_error).
	:- info(crl_entries/2, [
		comment is 'Returns the list of ``revoked(Serial, Date, Extensions)`` terms in CRL order.',
		argnames is ['CRL', 'Entries'],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- public(crl_entry/4).
	:- mode(crl_entry(@compound, @compound, -compound, -list(compound)), zero_or_one_or_error).
	:- info(crl_entry/4, [
		comment is 'Looks up a positive DER certificate serial by its encoding. Returns the revocation date and entry extensions. Fails if the serial is absent.',
		argnames is ['CRL', 'Serial', 'Date', 'Extensions'],
		exceptions is [
			'``CRL`` is not ground' - instantiation_error,
			'``Serial`` is not ground' - instantiation_error,
			'``Serial`` is ground but not a compound term' - type_error(compound, 'Serial'),
			'``Serial`` is a ground compound term but not a positive DER serial number of at most 20 content octets' - domain_error(x509_serial, 'Serial'),
			'``CRL`` is ground but not a compound term' - type_error(compound, 'CRL'),
			'``CRL`` is a ground compound term but not a supported X.509 CRL' - domain_error(x509_crl, 'CRL')
		]
	]).

	:- uses(list, [
		member/2, same_length/2
	]).

	:- uses(type, [
		check/3
	]).

	parse_crl(Bytes, CRL) :-
		context(Context),
		check(list(byte), Bytes, Context),
		decode_crl(Bytes, CRL, Context).

	generate_crl(CRL, Bytes) :-
		context(Context),
		encode_crl(CRL, Bytes, Context).

	generate_tbs_crl(TBS, Bytes) :-
		context(Context),
		check(ground(compound), TBS, Context),
		(	list_term(TBS, Term, _),
			::encode_term(Term, Encoding) ->
			Bytes = Encoding
		;	domain_error(x509_tbs_crl, TBS)
		).

	read_crl(Source, CRL) :-
		context(Context),
		check(compound, Source, Context),
		catch(pem::parse(Source, Label, Bytes), error(Error, logtalk(_, _)), throw(error(Error, Context))),
		(	Label == 'X509 CRL' ->
			decode_crl(Bytes, CRL, Context)
		;	domain_error(x509_pem_label, Label)
		).

	write_crl(Sink, CRL) :-
		context(Context),
		check(pem_sink, Sink, Context),
		encode_crl(CRL, Bytes, Context),
		catch(pem::generate(Sink, 'X509 CRL', Bytes), error(Error, logtalk(_, _)), throw(error(Error, Context))).

	crl_version(CRL, Version) :-
		context(Context),
		fields(CRL, tbs_crl(Version,_,_,_,_,_,_), Context).

	crl_issuer(CRL, Issuer) :-
		context(Context),
		fields(CRL, tbs_crl(_,_,Issuer,_,_,_,_), Context).

	crl_updates(CRL, ThisUpdate, NextUpdate) :-
		context(Context),
		fields(CRL, tbs_crl(_,_,_,ThisUpdate,NextUpdate,_,_), Context).

	crl_valid_at(CRL, Time) :-
		context(Context),
		::check_time(Time, Instant, Context),
		fields(CRL, tbs_crl(_,_,_,Start,End,_,_), Context),
		End \== none,
		::time_key(Start, First),
		::time_key(End, Last),
		First @=< Instant, Instant @< Last.

	crl_extension(CRL, Extension) :-
		context(Context),
		crl_extension_term(CRL, Extension, Context).

	crl_extension(CRL, OID, extension(Critical, Bytes)) :-
		context(Context),
		crl_extension_term(CRL, extension(OID, Critical, Bytes), Context).

	crl_extension_term(CRL, Extension, Context) :-
		fields(CRL, tbs_crl(_,_,_,_,_,_,Extensions), Context),
		member(Extension, Extensions).

	crl_signature(CRL, Algorithm, Signature) :-
		context(Context),
		fields(CRL, tbs_crl(_,Algorithm,_,_,_,_,_), Context),
		CRL = crl(_, Signature).

	tbs_crl(CRL, Bytes) :-
		context(Context),
		check(ground(compound), CRL, Context),
		(	crl_term(CRL, sequence([TBS,_,Signature])),
			::encode_term(Signature, _),
			::encode_term(TBS, Encoding) ->
			Bytes = Encoding
		;	domain_error(x509_crl, CRL)
		).

	crl_entries(CRL, Entries) :-
		context(Context),
		fields(CRL, tbs_crl(_,_,_,_,_,Entries,_), Context).

	crl_entry(CRL, Serial, Date, Extensions) :-
		context(Context),
		fields(CRL, tbs_crl(_,_,_,_,_,Entries,_), Context),
		check(ground(compound), Serial, Context),
		(	::serial(Serial, DER) ->
			true
		;	domain_error(x509_serial, Serial)
		),
		once((member(revoked(Number, Date, Extensions), Entries), der::generate(Number, DER))).

	fields(CRL, TBS, Context) :-
		encode_crl(CRL, _, Context),
		CRL = crl(TBS, _).

	decode_crl(Bytes, CRL, Context) :-
		(	catch(der::parse(Bytes, Term), error(domain_error(der_byte_sequence, _), _), fail),
			crl_term(Parsed, Term) ->
			CRL = Parsed
		;	throw(error(domain_error(x509_crl_byte_sequence, Bytes), Context))
		).

	encode_crl(CRL, Bytes, Context) :-
		check(ground(compound), CRL, Context),
		(	crl_term(CRL, Term), ::encode_term(Term, Encoding) ->
			Bytes = Encoding
		;	throw(error(domain_error(x509_crl, CRL), Context))
		).

	% RFC 5280 section 5.1 requires matching inner and outer identifiers
	crl_term(crl(TBS, Signature), sequence([Term,Algorithm,Signature])) :-
		Signature = bit_string(_, [_| _]),
		list_term(TBS, Term, Algorithm).

	list_term(tbs_crl(Version,Algorithm,Issuer,Start,End,Entries,Extensions), sequence(Fields), Algorithm) :-
		version_field(Version, Fields, [Algorithm,Issuer,Start| Optional]),
		::algorithm(Algorithm),
		Issuer = sequence([_| _]),
		::name(Issuer),
		::time_key(Start, First),
		next_update(End, First, Optional, Rest),
		revoked_entries(Entries, Version, First, Rest, Final),
		crl_extensions(Extensions, Version, Final).

	version_field(v2, [integer(1)| Fields], Fields).
	version_field(v1, Fields, Fields).

	next_update(none, _, Fields, Fields).
	next_update(End, First, [End| Fields], Fields) :-
		::time_key(End, Last),
		First @< Last.

	revoked_entries([], _, _, Fields, Fields).
	revoked_entries([Entry| Entries], Version, First, [sequence(Terms)| Fields], Fields) :-
		entries([Entry| Entries], Version, First, Terms, Serials),
		% compare canonical encodings, including on bounded backends
		sort(Serials, Unique),
		same_length(Serials, Unique).

	entries([], _, _, [], []).
	entries([revoked(Serial,Date,Extensions)| Entries], Version, First, [sequence([Serial,Date| Rest])| Terms], [DER| Serials]) :-
		::serial(Serial, DER),
		::time_key(Date, Instant),
		Instant @=< First,
		entry_extensions(Extensions, Version, Rest),
		entries(Entries, Version, First, Terms, Serials).

	entry_extensions([], _, []).
	entry_extensions([Extension| Extensions], v2, [sequence(Values)]) :-
		::extensions([Extension| Extensions], Values, []).

	crl_extensions([], _, []).
	crl_extensions([Extension| Extensions], v2, [tagged(context,0,constructed([sequence(Values)]))]) :-
		::extensions([Extension| Extensions], Values, []).

:- end_category.
