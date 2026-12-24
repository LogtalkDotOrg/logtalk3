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


:- object(x509,
	imports((x509_extensions, x509_crl, x509_pkcs10))).

	:- info([
		version is 1:4:0,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'X.509 certificate syntax and field access (RFC 5280). Does not verify signatures or validate certification paths.',
		remarks is [
			'Provided types' - 'The ``x509_serial``, ``x509_name`` and ``x509_extensions`` types check a certificate serial number, distinguished name and list of extension structures, respectively.'
		],
		see_also is [der, pem, x509_extensions, x509_crl, x509_pkcs10, type]
	]).

	:- public(parse/2).
	:- mode(parse(@list(byte), -compound), one_or_error).
	:- info(parse/2, [
		comment is 'Decodes exactly one DER certificate. Rejects trailing bytes.',
		argnames is ['Bytes', 'Certificate'],
		exceptions is [
			'``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Bytes`` is a byte list but not a single supported DER certificate' - domain_error(x509_byte_sequence, 'Bytes')
		]
	]).

	:- public(generate/2).
	:- mode(generate(@compound, -list(byte)), one_or_error).
	:- info(generate/2, [
		comment is 'Encodes a certificate as DER using the supplied signature.',
		argnames is ['Certificate', 'Bytes'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(generate_tbs/2).
	:- mode(generate_tbs(@compound, -list(byte)), one_or_error).
	:- info(generate_tbs/2, [
		comment is 'Encodes a ground ``tbs/10`` term as a DER TBSCertificate for signing.',
		argnames is ['TBS', 'Bytes'],
		see_also is [tbs_certificate/2],
		exceptions is [
			'``TBS`` is not ground' - instantiation_error,
			'``TBS`` is ground but not a compound term' - type_error(compound, 'TBS'),
			'``TBS`` is a ground compound term but not a supported TBSCertificate' - domain_error(x509_tbs_certificate, 'TBS')
		]
	]).

	:- public(read_certificate/2).
	:- mode(read_certificate(@compound, -compound), one_or_error).
	:- info(read_certificate/2, [
		comment is 'Reads exactly one ``CERTIFICATE`` block from a PEM text source.',
		argnames is ['Source', 'Certificate'],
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
			'A PEM block has a ``Label`` other than ``CERTIFICATE``' - domain_error(x509_pem_label, 'Label'),
			'The payload ``Bytes`` of a PEM block is not a single supported DER certificate' - domain_error(x509_byte_sequence, 'Bytes'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'The text does not contain exactly one well-formed PEM block' - representation_error(pem),
			'The payload is not canonical Base64 after whitespace removal' - representation_error(base64)
		]
	]).

	:- public(read_certificates/2).
	:- mode(read_certificates(@compound, -list(compound)), one_or_error).
	:- info(read_certificates/2, [
		comment is 'Reads one or more ``CERTIFICATE`` blocks from a PEM text source in order, preserving duplicates.',
		argnames is ['Source', 'Certificates'],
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
			'A PEM block has a ``Label`` other than ``CERTIFICATE``' - domain_error(x509_pem_label, 'Label'),
			'The payload ``Bytes`` of a PEM block is not a single supported DER certificate' - domain_error(x509_byte_sequence, 'Bytes'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'The text is empty or contains malformed PEM blocks' - representation_error(pem),
			'A payload is not canonical Base64 after whitespace removal' - representation_error(base64)
		]
	]).

	:- public(write_certificate/2).
	:- mode(write_certificate(+compound, @compound), zero_or_one_or_error).
	:- info(write_certificate/2, [
		comment is 'Writes one ``CERTIFICATE`` block to a PEM text sink. Fails if the generated PEM differs from the text supplied in the sink.',
		argnames is ['Sink', 'Certificate'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Sink`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Sink`` is ``chars(Chars)`` and ``Chars`` is a non-variable partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Sink`` is ``codes(Codes)`` and ``Codes`` is a non-variable partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Certificate`` is not ground' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Sink`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Sink`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support output' - type_error(stream_or_alias(output), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Sink`` is a compound term with an unsupported functor or arity' - domain_error(pem_sink, 'Sink'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'A directory in ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream')
		]
	]).

	:- public(write_certificates/2).
	:- mode(write_certificates(+compound, @list(compound)), zero_or_one_or_error).
	:- info(write_certificates/2, [
		comment is 'Writes a non-empty list of certificates to a PEM text sink in order. Checks all certificates before writing. Fails if the generated PEM differs from the text supplied in the sink.',
		argnames is ['Sink', 'Certificates'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Sink`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Sink`` is ``chars(Chars)`` and ``Chars`` is a non-variable partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Sink`` is ``codes(Codes)`` and ``Codes`` is a non-variable partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Certificates`` is not ground' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Sink`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Sink`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support output' - type_error(stream_or_alias(output), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Certificates`` is ground but not a list' - type_error(list(compound), 'Certificates'),
			'An element ``Certificate`` of the ``Certificates`` list is not a compound term' - type_error(compound, 'Certificate'),
			'``Sink`` is a compound term with an unsupported functor or arity' - domain_error(pem_sink, 'Sink'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'``Certificates`` is an empty list' - domain_error(x509_certificates, []),
			'An element ``Certificate`` of the ``Certificates`` list is a compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'A directory in ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream')
		]
	]).

	:- public(version/2).
	:- mode(version(@compound, -atom), one_or_error).
	:- info(version/2, [
		comment is 'Returns the certificate version as ``v1``, ``v2`` or ``v3``.',
		argnames is ['Certificate', 'Version'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(serial_number/2).
	:- mode(serial_number(@compound, -compound), one_or_error).
	:- info(serial_number/2, [
		comment is 'Returns the DER integer term representing the certificate serial number.',
		argnames is ['Certificate', 'Serial'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(issuer/2).
	:- mode(issuer(@compound, -compound), one_or_error).
	:- info(issuer/2, [
		comment is 'Returns the issuer distinguished name as a DER sequence of relative distinguished names.',
		argnames is ['Certificate', 'Issuer'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(subject/2).
	:- mode(subject(@compound, -compound), one_or_error).
	:- info(subject/2, [
		comment is 'Returns the subject distinguished name as a DER sequence of relative distinguished names.',
		argnames is ['Certificate', 'Subject'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(validity/3).
	:- mode(validity(@compound, -compound, -compound), one_or_error).
	:- info(validity/3, [
		comment is 'Returns the inclusive validity interval as two DER time terms.',
		argnames is ['Certificate', 'NotBefore', 'NotAfter'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(check_time/1).
	:- mode(check_time(@compound), one_or_error).
	:- info(check_time/1, [
		comment is 'Checks an X.509 UTC instant independently of a certificate or CRL. Supply ``utc_time(Text)`` or ``generalized_time(Text)`` with whole seconds, using an atom or a character code list.',
		argnames is ['Time'],
		see_also is [valid_at/2],
		exceptions is [
			'``Time`` is not ground' - instantiation_error,
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- public(valid_at/2).
	:- mode(valid_at(@compound, @compound), zero_or_one_or_error).
	:- info(valid_at/2, [
		comment is 'Succeeds when the supplied UTC instant falls within the inclusive validity interval. Only checks the dates. Supply ``utc_time(Text)`` or ``generalized_time(Text)`` with whole seconds, using an atom or a character code list.',
		argnames is ['Certificate', 'Time'],
		see_also is [validity/3, check_time/1],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Time`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- public(subject_public_key_info/2).
	:- mode(subject_public_key_info(@compound, -list(byte)), one_or_error).
	:- info(subject_public_key_info/2, [
		comment is 'Returns the complete DER encoding of the SubjectPublicKeyInfo, including the algorithm identifier.',
		argnames is ['Certificate', 'Bytes'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(extension/2).
	:- mode(extension(@compound, ?compound), zero_or_more_or_error).
	:- info(extension/2, [
		comment is 'Enumerates complete ``extension(OID, Critical, Bytes)`` terms in certificate order. Each term can be passed directly to ``decode_extension/2``.',
		argnames is ['Certificate', 'Extension'],
		see_also is [extension/3],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(extension/3).
	:- mode(extension(@compound, ?list(non_negative_integer), ?compound), zero_or_more_or_error).
	:- info(extension/3, [
		comment is 'Enumerates, in certificate order, extension OID arc lists and ``extension(Critical, Bytes)`` terms. The bytes are the contents of the extnValue OCTET STRING.',
		argnames is ['Certificate', 'OID', 'Extension'],
		see_also is [extension/2],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(signature/3).
	:- mode(signature(@compound, -compound, -compound), one_or_error).
	:- info(signature/3, [
		comment is 'Returns the signature AlgorithmIdentifier and signature BIT STRING as DER terms.',
		argnames is ['Certificate', 'Algorithm', 'Signature'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- public(tbs_certificate/2).
	:- mode(tbs_certificate(@compound, -list(byte)), one_or_error).
	:- info(tbs_certificate/2, [
		comment is 'Returns the DER encoding of the TBSCertificate covered by the signature.',
		argnames is ['Certificate', 'Bytes'],
		exceptions is [
			'``Certificate`` is not ground' - instantiation_error,
			'``Certificate`` is ground but not a compound term' - type_error(compound, 'Certificate'),
			'``Certificate`` is a ground compound term but not a supported X.509 certificate' - domain_error(x509_certificate, 'Certificate')
		]
	]).

	:- private(algorithm/1).
	:- mode(algorithm(@compound), zero_or_one).
	:- info(algorithm/1, [
		comment is 'Checks the structure of an AlgorithmIdentifier.',
		argnames is ['Algorithm']
	]).

	:- private(extensions/3).
	:- mode(extensions(@list(compound), -list(compound), @list), zero_or_one).
	:- mode(extensions(-list(compound), @list(compound), @list), zero_or_one).
	:- info(extensions/3, [
		comment is 'Relates extension terms to their ASN.1 sequences, rejecting duplicate identifiers.',
		argnames is ['Extensions', 'Sequences', 'Seen']
	]).

	:- private(encode_term/2).
	:- mode(encode_term(@ground, -list(byte)), zero_or_one).
	:- info(encode_term/2, [
		comment is 'Encodes a DER term, failing for unsupported representations.',
		argnames is ['Term', 'Bytes']
	]).

	:- private(text_codes/2).
	:- mode(text_codes(?term, ?list(integer)), zero_or_one).
	:- info(text_codes/2, [
		comment is 'Accepts atoms or code lists on input and preserves code lists when decoding.',
		argnames is ['Text', 'Codes']
	]).

	:- private(check_time/3).
	:- mode(check_time(@compound, -list(integer), @compound), one_or_error).
	:- info(check_time/3, [
		comment is 'Checks an X.509 UTC instant and returns its comparison key in the caller context.',
		argnames is ['Time', 'Instant', 'Context'],
		exceptions is [
			'``Time`` is not ground' - instantiation_error,
			'``Time`` is ground but not a compound term' - type_error(compound, 'Time'),
			'``Time`` is a ground compound term but not a supported X.509 time' - domain_error(x509_time, 'Time')
		]
	]).

	:- private(time_key/2).
	:- mode(time_key(@compound, -list(integer)), zero_or_one).
	:- info(time_key/2, [
		comment is 'Expands a DER UTC time to a comparable four-digit year and whole seconds.',
		argnames is ['Time', 'Key']
	]).

	:- private(serial/2).
	:- mode(serial(@compound, -list(byte)), zero_or_one).
	:- info(serial/2, [
		comment is 'Checks a positive certificate serial number and returns its DER encoding.',
		argnames is ['Serial', 'Bytes']
	]).

	:- private(non_negative_number/2).
	:- mode(non_negative_number(@compound, -list(byte)), zero_or_one).
	:- info(non_negative_number/2, [
		comment is 'Encodes a non-negative DER integer with at most 20 content octets for a certificate serial or CRL number.',
		argnames is ['Number', 'Bytes']
	]).

	:- private(name/1).
	:- mode(name(@compound), zero_or_one).
	:- info(name/1, [
		comment is 'Checks the structure of a distinguished name.',
		argnames is ['Name']
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	:- uses(type, [
		check/3
	]).

	% Standalone field checks use the same syntax and DER rules as the codecs.
	:- multifile(type::type/1).
	type::type(x509_serial).
	type::type(x509_name).
	type::type(x509_extensions).

	:- multifile(type::check/2).
	type::check(x509_serial, Serial) :-
		type::check(ground(compound), Serial),
		(	serial(Serial, _) -> true
		;	throw(domain_error(x509_serial, Serial))
		).
	type::check(x509_name, Name) :-
		type::check(ground(compound), Name),
		(	name(Name), encode_term(Name, _) -> true
		;	throw(domain_error(x509_name, Name))
		).
	type::check(x509_extensions, Extensions) :-
		type::check(ground(list(compound)), Extensions),
		(	extensions(Extensions, Values, []), encode_term(sequence(Values), _) -> true
		;	throw(domain_error(x509_extensions, Extensions))
		).

	parse(Bytes, Certificate) :-
		context(Context),
		check(list(byte), Bytes, Context),
		decode(Bytes, Certificate, Context).

	generate(Certificate, Bytes) :-
		context(Context),
		check(ground(compound), Certificate, Context),
		encode(Certificate, Bytes, Context).

	generate_tbs(TBS, Bytes) :-
		context(Context),
		check(ground(compound), TBS, Context),
		(	tbs_term(TBS, Term, _), encode_term(Term, Encoding) ->
			Bytes = Encoding
		;	domain_error(x509_tbs_certificate, TBS)
		).

	read_certificate(Source, Certificate) :-
		context(Context),
		check(compound, Source, Context),
		catch(pem::parse(Source, Label, Bytes), error(Error, logtalk(_, _)), throw(error(Error, Context))),
		decode_block(pem(Label, Bytes), Certificate, Context).

	read_certificates(Source, Certificates) :-
		context(Context),
		check(compound, Source, Context),
		catch(pem::parse_all(Source, Blocks), error(Error, logtalk(_, _)), throw(error(Error, Context))),
		decode_blocks(Blocks, Certificates, Context).

	write_certificate(Sink, Certificate) :-
		context(Context),
		check(pem_sink, Sink, Context),
		check(ground(compound), Certificate, Context),
		encode(Certificate, Bytes, Context),
		catch(pem::generate(Sink, 'CERTIFICATE', Bytes), error(Error, logtalk(_, _)), throw(error(Error, Context))).

	write_certificates(Sink, Certificates) :-
		context(Context),
		check(pem_sink, Sink, Context),
		check(ground(list(compound)), Certificates, Context),
		(	Certificates == [] ->
			domain_error(x509_certificates, [])
		;	encode_blocks(Certificates, Blocks, Context),
			catch(pem::generate_all(Sink, Blocks), error(Error, logtalk(_, _)), throw(error(Error, Context)))
		).

	decode_block(pem(Label, Bytes), Certificate, Context) :-
		(	Label == 'CERTIFICATE' ->
			decode(Bytes, Certificate, Context)
		;	throw(error(domain_error(x509_pem_label, Label), Context))
		).

	decode_blocks([], [], _).
	decode_blocks([Block| Blocks], [Certificate| Certificates], Context) :-
		decode_block(Block, Certificate, Context),
		decode_blocks(Blocks, Certificates, Context).

	encode_blocks([], [], _).
	encode_blocks([Certificate| Certificates], [pem('CERTIFICATE', Bytes)| Blocks], Context) :-
		encode(Certificate, Bytes, Context),
		encode_blocks(Certificates, Blocks, Context).

	decode(Bytes, Certificate, Context) :-
		(	catch(der::parse(Bytes, Term), error(domain_error(der_byte_sequence, _), _), fail),
			certificate_term(Parsed, Term) ->
			Certificate = Parsed
		;	throw(error(domain_error(x509_byte_sequence, Bytes), Context))
		).

	encode(Certificate, Bytes, Context) :-
		(	certificate_term(Certificate, Term), encode_term(Term, Encoding) ->
			Bytes = Encoding
		;	throw(error(domain_error(x509_certificate, Certificate), Context))
		).

	encode_term(Term, Bytes) :-
		catch(der::generate(Term, Bytes), error(domain_error(der_term, _), _), fail).

	% RFC 5280 section 4.1: the inner and outer signature identifiers
	% share the same term, including any algorithm parameters
	certificate_term(certificate(TBS, Signature), sequence([Term, Algorithm, Signature])) :-
		Signature = bit_string(_, [_| _]),
		tbs_term(TBS, Term, Algorithm).

	tbs_term(TBS, sequence(Fields), Algorithm) :-
		TBS = tbs(Version, Serial, Algorithm, Issuer, validity(Start, End), Subject, SPKI, IssuerID, SubjectID, Extensions),
		version_field(Version, Fields, Required),
		Required = [Serial, Algorithm, Issuer, sequence([Start, End]), Subject, SPKI| Optional],
		serial(Serial, _),
		algorithm(Algorithm),
		Issuer = sequence([_| _]),
		name(Issuer),
		name(Subject),
		time_key(Start, First),
		time_key(End, Last),
		First @=< Last,
		SPKI = sequence([KeyAlgorithm, bit_string(_, [_| _])]),
		algorithm(KeyAlgorithm),
		unique_id(IssuerID, 1, Optional, Rest),
		unique_id(SubjectID, 2, Rest, Final),
		extension_field(Extensions, Final),
		version_fields(Version, IssuerID, SubjectID, Extensions),
		(	Subject == sequence([]) ->
			memberchk(extension([2,5,29,17], true, _), Extensions)
		;	true
		).

	% the default version (v1) must be omitted in DER
	version_field(v2, [tagged(context, 0, constructed([integer(1)]))| Fields], Fields) :-
		!.
	version_field(v3, [tagged(context, 0, constructed([integer(2)]))| Fields], Fields) :-
		!.
	version_field(v1, Fields, Fields).

	version_fields(v1, none, none, []).
	version_fields(v2, _, _, []).
	version_fields(v3, _, _, _).

	% check the signed DER contents, including any leading sign octet;
	% the serial number may exceed the backend integer range
	serial(Serial, Bytes) :-
		non_negative_number(Serial, Bytes),
		Bytes \== [2,1,0].

	non_negative_number(Number, Bytes) :-
		encode_term(Number, Bytes),
		Bytes = [2,Length,First| _],
		Length =< 20, First < 128.

	algorithm(sequence([oid(_)])).
	algorithm(sequence([oid(_), _])).

	name(sequence(RDNs)) :-
		rdns(RDNs).

	rdns([]).
	rdns([set_of([Attribute| Attributes])| RDNs]) :-
		attributes([Attribute| Attributes]),
		rdns(RDNs).

	attributes([]).
	attributes([sequence([oid(_), _])| Attributes]) :-
		attributes(Attributes).

	text_codes(Text, Codes) :-
		(	Text \== [], atom(Text) ->
			atom_codes(Text, Codes)
		;	Codes = Text
		).

	% DER checks calendar dates and the Z suffix; compare complete
	% timestamps after expanding the two-digit UTCTime year
	time_key(utc_time(Text), [C,D,A,B| Rest]) :-
		text_codes(Text, Codes),
		Codes = [A,B| Rest],
		integer(A),
		(	A < 0'5 ->
			C = 0'2, D = 0'0
		;	C = 0'1, D = 0'9
		).
	time_key(generalized_time(Text), Codes) :-
		text_codes(Text, Codes),
		Codes = [_,_,_,_,_,_,_,_,_,_,_,_,_,_,90].

	% unique identifiers are implicitly tagged BIT STRINGs
	unique_id(bit_string(Unused, Bytes), Tag, [tagged(context, Tag, primitive([Unused| Bytes]))| Rest], Rest) :-
		encode_term(bit_string(Unused, Bytes), _).
	unique_id(none, _, Fields, Fields).

	extension_field([], []).
	extension_field([Extension| Extensions], [tagged(context, 3, constructed([sequence(Values)]))]) :-
		extensions([Extension| Extensions], Values, []).

	extensions([], [], _).
	extensions([extension(OID, Critical, Bytes)| Extensions], [sequence([oid(OID)| Fields])| Values], Seen) :-
		\+ member(OID, Seen),
		extension_value(Critical, Bytes, Fields),
		Bytes = [_| _],
		extensions(Extensions, Values, [OID| Seen]).

	% the default critical flag (false) must be omitted in DER
	extension_value(false, Bytes, [octet_string(Bytes)]).
	extension_value(true,  Bytes, [boolean(true), octet_string(Bytes)]).

	version(Certificate, Version) :-
		context(Context),
		fields(Certificate, tbs(Version, _, _, _, _, _, _, _, _, _), Context).

	serial_number(Certificate, Serial) :-
		context(Context),
		fields(Certificate, tbs(_, Serial, _, _, _, _, _, _, _, _), Context).

	issuer(Certificate, Issuer) :-
		context(Context),
		fields(Certificate, tbs(_, _, _, Issuer, _, _, _, _, _, _), Context).

	subject(Certificate, Subject) :-
		context(Context),
		fields(Certificate, tbs(_, _, _, _, _, Subject, _, _, _, _), Context).

	validity(Certificate, Start, End) :-
		context(Context),
		fields(Certificate, tbs(_, _, _, _, validity(Start, End), _, _, _, _, _), Context).

	check_time(Time) :-
		context(Context),
		check_time(Time, _, Context).

	check_time(Time, Instant, Context) :-
		check(ground(compound), Time, Context),
		(	time_key(Time, Instant), encode_term(Time, _) ->
			true
		;	throw(error(domain_error(x509_time, Time), Context))
		).

	valid_at(Certificate, Time) :-
		context(Context),
		check_time(Time, Instant, Context),
		fields(Certificate, tbs(_, _, _, _, validity(Start, End), _, _, _, _, _), Context),
		time_key(Start, First),
		time_key(End, Last),
		First @=< Instant, Instant @=< Last.

	subject_public_key_info(Certificate, Bytes) :-
		context(Context),
		fields(Certificate, tbs(_, _, _, _, _, _, SPKI, _, _, _), Context),
		der::generate(SPKI, Bytes).

	extension(Certificate, Extension) :-
		context(Context),
		extension_term(Certificate, Extension, Context).

	extension(Certificate, OID, extension(Critical, Bytes)) :-
		context(Context),
		extension_term(Certificate, extension(OID, Critical, Bytes), Context).

	extension_term(Certificate, Extension, Context) :-
		fields(Certificate, tbs(_, _, _, _, _, _, _, _, _, Extensions), Context),
		member(Extension, Extensions).

	signature(Certificate, Algorithm, Signature) :-
		context(Context),
		fields(Certificate, tbs(_, _, Algorithm, _, _, _, _, _, _, _), Context),
		Certificate = certificate(_, Signature).

	tbs_certificate(Certificate, Bytes) :-
		context(Context),
		check(ground(compound), Certificate, Context),
		(	certificate_term(Certificate, sequence([TBS, _, Signature])),
			encode_term(Signature, _),
			encode_term(TBS, Encoding) ->
			Bytes = Encoding
		;	domain_error(x509_certificate, Certificate)
		).

	fields(Certificate, Fields, Context) :-
		check(ground(compound), Certificate, Context),
		% a caller can supply a term directly. Check its nested DER values too
		encode(Certificate, _, Context),
		Certificate = certificate(Fields, _).

:- end_object.
