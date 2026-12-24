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


:- category(x509_pkcs10).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'PKCS #10 certification request syntax, attributes, and requested X.509 extensions (RFC 2986). Parsing does not verify the signature.',
		see_also is [x509, x509_extensions, der, pem]
	]).

	:- public(parse_request/2).
	:- mode(parse_request(@list(byte), -compound), one_or_error).
	:- info(parse_request/2, [
		comment is 'Decodes exactly one DER request. Rejects trailing bytes.',
		argnames is ['Bytes', 'Request'],
		exceptions is [
			'``Bytes`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Bytes`` is neither a partial list nor a list' - type_error(list(byte), 'Bytes'),
			'An element ``Byte`` of the ``Bytes`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the ``Bytes`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Bytes`` is a byte list but not a single supported DER request' - domain_error(pkcs10_byte_sequence, 'Bytes')
		]
	]).

	:- public(generate_request/2).
	:- mode(generate_request(@compound, -list(byte)), one_or_error).
	:- info(generate_request/2, [
		comment is 'Encodes a request as DER using the supplied signature.',
		argnames is ['Request', 'Bytes'],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Request`` is a ground compound term but not a supported PKCS #10 request' - domain_error(pkcs10_request, 'Request')
		]
	]).

	:- public(read_request/2).
	:- mode(read_request(@compound, -compound), one_or_error).
	:- info(read_request/2, [
		comment is 'Reads one PEM request labeled ``CERTIFICATE REQUEST`` or ``NEW CERTIFICATE REQUEST``.',
		argnames is ['Source', 'Request'],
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
			'A PEM block has a ``Label`` other than ``CERTIFICATE REQUEST`` or ``NEW CERTIFICATE REQUEST``' - domain_error(pkcs10_pem_label, 'Label'),
			'The payload ``Bytes`` of a PEM block is not a single supported DER request' - domain_error(pkcs10_byte_sequence, 'Bytes'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'The text does not contain exactly one well-formed PEM block' - representation_error(pem),
			'The payload is not canonical Base64 after whitespace removal' - representation_error(base64)
		]
	]).

	:- public(write_request/2).
	:- mode(write_request(+compound, @compound), zero_or_one_or_error).
	:- info(write_request/2, [
		comment is 'Writes one ``CERTIFICATE REQUEST`` block to a PEM text sink. Fails if the generated PEM differs from the text supplied in the sink.',
		argnames is ['Sink', 'Request'],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Sink`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Sink`` is ``chars(Chars)`` and ``Chars`` is a non-variable partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Sink`` is ``codes(Codes)`` and ``Codes`` is a non-variable partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Request`` is not ground' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Sink`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Sink`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support output' - type_error(stream_or_alias(output), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Sink`` is a compound term with an unsupported functor or arity' - domain_error(pem_sink, 'Sink'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'``Request`` is a ground compound term but not a supported PKCS #10 request' - domain_error(pkcs10_request, 'Request'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'A directory in ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream')
		]
	]).

	:- public(generate_request_info/2).
	:- mode(generate_request_info(@compound, -list(byte)), one_or_error).
	:- info(generate_request_info/2, [
		comment is 'Encodes a ground ``request_info/3`` term as a DER CertificationRequestInfo for signing.',
		argnames is ['Info', 'Bytes'],
		see_also is [request_info/2],
		exceptions is [
			'``Info`` is not ground' - instantiation_error,
			'``Info`` is ground but not a compound term' - type_error(compound, 'Info'),
			'``Info`` is a ground compound term but not a supported CertificationRequestInfo' - domain_error(pkcs10_request_info, 'Info')
		]
	]).

	:- public(request_subject/2).
	:- mode(request_subject(@compound, -compound), one_or_error).
	:- info(request_subject/2, [
		comment is 'Returns the requested subject distinguished name as a DER sequence.',
		argnames is ['Request', 'Subject'],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Request`` is a ground compound term but not a supported PKCS #10 request' - domain_error(pkcs10_request, 'Request')
		]
	]).

	:- public(request_subject_public_key_info/2).
	:- mode(request_subject_public_key_info(@compound, -list(byte)), one_or_error).
	:- info(request_subject_public_key_info/2, [
		comment is 'Returns the complete DER encoding of the requested SubjectPublicKeyInfo.',
		argnames is ['Request', 'Bytes'],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Request`` is a ground compound term but not a supported PKCS #10 request' - domain_error(pkcs10_request, 'Request')
		]
	]).

	:- public(request_attributes/2).
	:- mode(request_attributes(@compound, -list(compound)), one_or_error).
	:- info(request_attributes/2, [
		comment is 'Returns the request attributes, including any ``extension_request(Extensions)`` attribute.',
		argnames is ['Request', 'Attributes'],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Request`` is a ground compound term but not a supported PKCS #10 request' - domain_error(pkcs10_request, 'Request')
		]
	]).

	:- public(request_extensions/2).
	:- mode(request_extensions(@compound, -list(compound)), one_or_error).
	:- info(request_extensions/2, [
		comment is 'Returns the requested X.509 extensions or an empty list if no extensions were requested. The caller must authorize each extension separately.',
		argnames is ['Request', 'Extensions'],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Request`` is a ground compound term but not a supported PKCS #10 request' - domain_error(pkcs10_request, 'Request')
		]
	]).

	:- public(request_signature/3).
	:- mode(request_signature(@compound, -compound, -compound), one_or_error).
	:- info(request_signature/3, [
		comment is 'Returns the signature AlgorithmIdentifier and signature BIT STRING as DER terms.',
		argnames is ['Request', 'Algorithm', 'Signature'],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Request`` is a ground compound term but not a supported PKCS #10 request' - domain_error(pkcs10_request, 'Request')
		]
	]).

	:- public(request_info/2).
	:- mode(request_info(@compound, -list(byte)), one_or_error).
	:- info(request_info/2, [
		comment is 'Returns the DER CertificationRequestInfo covered by the signature.',
		argnames is ['Request', 'Bytes'],
		exceptions is [
			'``Request`` is not ground' - instantiation_error,
			'``Request`` is ground but not a compound term' - type_error(compound, 'Request'),
			'``Request`` is a ground compound term but not a supported PKCS #10 request' - domain_error(pkcs10_request, 'Request')
		]
	]).

	:- uses(list, [
		member/2
	]).

	:- uses(type, [
		check/3
	]).

	parse_request(Bytes, Request) :-
		context(Context),
		check(list(byte), Bytes, Context),
		decode_request(Bytes, Request, Context).

	generate_request(Request, Bytes) :-
		context(Context),
		encode_request(Request, Bytes, Context).

	read_request(Source, Request) :-
		context(Context),
		check(compound, Source, Context),
		catch(pem::parse(Source, Label, Bytes), error(Error, logtalk(_, _)), throw(error(Error, Context))),
		(	member(Label, ['CERTIFICATE REQUEST','NEW CERTIFICATE REQUEST']) ->
			decode_request(Bytes, Request, Context)
		;	domain_error(pkcs10_pem_label, Label)
		).

	write_request(Sink, Request) :-
		context(Context),
		check(pem_sink, Sink, Context),
		encode_request(Request, Bytes, Context),
		catch(pem::generate(Sink, 'CERTIFICATE REQUEST', Bytes), error(Error, logtalk(_, _)), throw(error(Error, Context))).

	generate_request_info(Info, Bytes) :-
		context(Context),
		check(ground(compound), Info, Context),
		(	info_term(Info, Term),
			::encode_term(Term, Encoding) ->
			Bytes = Encoding
		;	domain_error(pkcs10_request_info, Info)
		).

	request_subject(Request, Subject) :-
		context(Context),
		encode_request(Request, _, Context),
		Request = request(request_info(Subject, _, _), _, _).

	request_subject_public_key_info(Request, Bytes) :-
		context(Context),
		encode_request(Request, _, Context),
		Request = request(request_info(_, SPKI, _), _, _),
		der::generate(SPKI, Bytes).

	request_attributes(Request, Attributes) :-
		context(Context),
		encode_request(Request, _, Context),
		Request = request(request_info(_, _, Attributes), _, _).

	request_extensions(Request, Extensions) :-
		context(Context),
		encode_request(Request, _, Context),
		Request = request(request_info(_, _, Attributes), _, _),
		(	member(extension_request(Values), Attributes) ->
			Extensions = Values
		;	Extensions = []
		).

	request_signature(Request, Algorithm, Signature) :-
		context(Context),
		encode_request(Request, _, Context),
		Request = request(_, Algorithm, Signature).

	request_info(Request, Bytes) :-
		context(Context),
		check(ground(compound), Request, Context),
		(	request_term(Request, sequence([Info, Algorithm, Signature])),
			::encode_term(Algorithm, _),
			::encode_term(Signature, _),
			::encode_term(Info, Encoding) ->
			Bytes = Encoding
		;	domain_error(pkcs10_request, Request)
		).

	decode_request(Bytes, Request, Context) :-
		(	decode_der(Bytes, Term),
			request_term(Parsed, Term) ->
			Request = Parsed
		;	throw(error(domain_error(pkcs10_byte_sequence, Bytes), Context))
		).

	encode_request(Request, Bytes, Context) :-
		check(ground(compound), Request, Context),
		(	request_term(Request, Term),
			::encode_term(Term, Encoding) ->
			Bytes = Encoding
		;	throw(error(domain_error(pkcs10_request, Request), Context))
		).

	decode_der(Bytes, Term) :-
		catch(der::parse(Bytes, Term), error(domain_error(der_byte_sequence, _), _), fail).

	request_term(request(Info, Algorithm, Signature), sequence([Term, Algorithm, Signature])) :-
		::algorithm(Algorithm),
		Signature = bit_string(_, [_| _]),
		info_term(Info, Term).

	% RFC 2986 section 4.1: the implicit attributes field is required,
	% including when the SET OF attributes is empty
	info_term(request_info(Subject, SPKI, Attributes), sequence([integer(0), Subject, SPKI, Tagged])) :-
		::name(Subject),
		SPKI = sequence([Algorithm, bit_string(_, [_| _])]),
		::algorithm(Algorithm),
		(	var(Tagged) ->
			attributes(Attributes, Terms, []),
			::encode_term(set_of(Terms), [49| Tail]),
			decode_der([160| Tail], Tagged)
		;	Tagged = tagged(context, 0, constructed(Terms)),
			% restore the universal tag so DER checks the original ordering
			::encode_term(Tagged, [160| Tail]),
			decode_der([49| Tail], set_of(Terms)),
			attributes(Attributes, Terms, [])
		).

	attributes([], [], _).
	attributes([Attribute| Attributes], [sequence([oid(OID), set_of(Values)])| Terms], Seen) :-
		attribute(Attribute, OID, Values),
		\+ member(OID, Seen),
		attributes(Attributes, Terms, [OID| Seen]).

	% the single-valued PKCS #9 extensionRequest attribute uses the
	% same non-empty Extensions sequence as a version 3 certificate
	attribute(extension_request([First| Rest]), [1,2,840,113549,1,9,14], [sequence(Values)]) :-
		::extensions([First| Rest], Values, []).
	attribute(attribute(OID, [First| Rest]), OID, [First| Rest]) :-
		OID \== [1,2,840,113549,1,9,14].

:- end_category.
