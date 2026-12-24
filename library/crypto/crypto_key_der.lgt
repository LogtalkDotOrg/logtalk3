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


:- category(crypto_key_der,
	complements(crypto)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'DER SubjectPublicKeyInfo and unencrypted PKCS #8 conversion for the fixed-size key representations used by the crypto library.'
	]).

	:- public(public_key_der/3).
	:- mode(public_key_der(@atom, @list(byte), -list(byte)), one_or_error).
	:- mode(public_key_der(?atom, -list(byte), @list(byte)), zero_or_one_or_error).
	:- info(public_key_der/3, [
		comment is 'Relates a raw public key to a DER SubjectPublicKeyInfo. When decoding, supply the expected algorithm or leave it unbound to read the identifier. Fails if the encoded value does not match a supported public key.',
		argnames is ['Algorithm', 'PublicKey', 'DER'],
		see_also is [private_key_der/3],
		exceptions is [
			'``DER`` and ``Algorithm`` are variables' - instantiation_error,
			'``DER`` is a variable and ``PublicKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``DER`` is a non-variable partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``DER`` is a variable and ``PublicKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'PublicKey'),
			'``DER`` is neither a partial list nor a list' - type_error(list(byte), 'DER'),
			'An element ``Byte`` of the input ``PublicKey`` or ``DER`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the input ``PublicKey`` or ``DER`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm'),
			'``DER`` is a variable and ``PublicKey`` has the required size but an invalid encoding for ``Algorithm``' - domain_error(public_key('Algorithm'), 'PublicKey'),
			'The length ``Length`` of the input ``DER`` byte list exceeds 2005 bytes' - domain_error(maximum_der_key_length(2005), 'Length'),
			'The input ``DER`` byte list within the size limit is malformed or contains trailing data' - representation_error(der)
		]
	]).

	:- public(private_key_der/3).
	:- mode(private_key_der(@atom, @list(byte), -list(byte)), one_or_error).
	:- mode(private_key_der(?atom, -list(byte), @list(byte)), zero_or_one_or_error).
	:- info(private_key_der/3, [
		comment is 'Relates a raw private key to an unencrypted DER PKCS #8 PrivateKeyInfo without attributes. Uses the seed form for ML-KEM and ML-DSA. Fails if the encoded value does not match a supported private key. Keep both representations secret.',
		argnames is ['Algorithm', 'PrivateKey', 'DER'],
		see_also is [public_key_der/3],
		exceptions is [
			'``DER`` and ``Algorithm`` are variables' - instantiation_error,
			'``DER`` is a variable and ``PrivateKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``DER`` is a non-variable partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``DER`` is a variable and ``PrivateKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'PrivateKey'),
			'``DER`` is neither a partial list nor a list' - type_error(list(byte), 'DER'),
			'An element ``Byte`` of the input ``PrivateKey`` or ``DER`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of the input ``PrivateKey`` or ``DER`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm'),
			'The length ``Length`` of the input ``DER`` byte list exceeds 86 bytes' - domain_error(maximum_der_key_length(86), 'Length'),
			'The input ``DER`` byte list within the size limit is malformed or contains trailing data' - representation_error(der)
		]
	]).

	:- private(check_key_filter/2).
	:- mode(check_key_filter(?atom, @compound), one_or_error).
	:- info(check_key_filter/2, [
		comment is 'Checks the optional algorithm supplied by the caller before reading a key.',
		argnames is ['Algorithm', 'Context'],
		exceptions is [
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm')
		]
	]).

	:- private(encode_key/5).
	:- mode(encode_key(@atom, @atom, @list(byte), -list(byte), @compound), one_or_error).
	:- info(encode_key/5, [
		comment is 'Checks and encodes a raw public or private key in the caller context.',
		argnames is ['Kind', 'Algorithm', 'Key', 'DER', 'Context'],
		exceptions is [
			'``Algorithm`` is a variable' - instantiation_error,
			'``Key`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Key`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'Key'),
			'An element ``Byte`` of ``Key`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of ``Key`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm'),
			'``Key`` has the required size but an invalid public key encoding for ``Algorithm``' - domain_error(public_key('Algorithm'), 'Key')
		]
	]).

	:- private(parse_key/4).
	:- mode(parse_key(@list(byte), @atom, -ground, @compound), one_or_error).
	:- info(parse_key/4, [
		comment is 'Parses a key container within the size limit for the supported formats.',
		argnames is ['DER', 'Kind', 'Term', 'Context'],
		exceptions is [
			'The length ``Length`` of the input ``DER`` byte list exceeds ``Limit`` bytes' - domain_error(maximum_der_key_length('Limit'), 'Length'),
			'The input ``DER`` byte list within the size limit is malformed or contains trailing data' - representation_error(der)
		]
	]).

	:- private(decode_key/4).
	:- mode(decode_key(@atom, ?atom, -list(byte), @ground), zero_or_one).
	:- info(decode_key/4, [
		comment is 'Matches a decoded DER term against the supported public or private key formats.',
		argnames is ['Kind', 'Algorithm', 'Key', 'Term']
	]).

	:- uses(type, [
		check/3
	]).

	public_key_der(Algorithm, PublicKey, DER) :-
		context(Context),
		(	var(DER) ->
			encode_key(public_key, Algorithm, PublicKey, DER, Context)
		;	check_key_filter(Algorithm, Context),
			check(list(byte), DER, Context),
			parse_key(DER, public_key, Term, Context),
			decode_key(public_key, Algorithm, PublicKey, Term)
		).

	private_key_der(Algorithm, PrivateKey, DER) :-
		context(Context),
		(	var(DER) ->
			encode_key(private_key, Algorithm, PrivateKey, DER, Context)
		;	check_key_filter(Algorithm, Context),
			check(list(byte), DER, Context),
			parse_key(DER, private_key, Term, Context),
			decode_key(private_key, Algorithm, PrivateKey, Term)
		).

	check_key_filter(Algorithm, Context) :-
		check(var_or(atom), Algorithm, Context),
		(	var(Algorithm) -> true
		;	key_algorithm(Algorithm, _, _) -> true
		;	throw(error(domain_error(key_algorithm, Algorithm), Context))
		).

	encode_key(Kind, Algorithm, Key, DER, Context) :-
		check(atom, Algorithm, Context),
		(	key_algorithm(Algorithm, OID, Format) -> true
		;	throw(error(domain_error(key_algorithm, Algorithm), Context))
		),
		key_size(Kind, Algorithm, Size),
		check(list(byte, Size), Key, Context),
		(	Kind == public_key ->
			(	check_public_encoding(Algorithm, Key) -> true
			;	throw(error(domain_error(public_key(Algorithm), Key), Context))
			),
			der::generate(sequence([sequence([oid(OID)]), bit_string(0, Key)]), DER)
		;	encode_private(Format, Key, Contents),
			der::generate(sequence([integer(0), sequence([oid(OID)]), octet_string(Contents)]), DER)
		).

	% Bound the parser before decoding. Keep private bytes out of syntax errors.
	parse_key(DER, Kind, Term, Context) :-
		key_limit(Kind, Limit),
		list::length(DER, Length),
		(	Length =< Limit -> true
		;	throw(error(domain_error(maximum_der_key_length(Limit), Length), Context))
		),
		catch(der::parse(DER, Term), error(domain_error(der_byte_sequence, _), _), throw(error(representation_error(der), Context))).

	key_limit(public_key, 2005).
	key_limit(private_key, 86).
	key_limit(encrypted_private_key, 256).

	decode_key(public_key, Algorithm, Key, sequence([sequence([oid(OID)]), bit_string(0, Bytes)])) :-
		key_algorithm(Algorithm, OID, _),
		key_size(public_key, Algorithm, Size),
		list::length(Bytes, Size),
		check_public_encoding(Algorithm, Bytes),
		Key = Bytes,
		!.
	decode_key(private_key, Algorithm, Key, sequence([integer(0), sequence([oid(OID)]), octet_string(Contents)])) :-
		key_algorithm(Algorithm, OID, Format),
		key_size(private_key, Algorithm, Size),
		decode_private(Format, Contents, Bytes),
		list::length(Bytes, Size),
		Key = Bytes,
		!.

	% Only these algorithms can be selected by an input identifier.
	% All six require absent AlgorithmIdentifier parameters.
	key_algorithm(ed25519, [1,3,101,112], curve).
	key_algorithm(x25519, [1,3,101,110], curve).
	key_algorithm(mlkem768, [2,16,840,1,101,3,4,4,2], seed).
	key_algorithm(mldsa65, [2,16,840,1,101,3,4,3,18], seed).
	key_algorithm(mldsa65_ed25519, [1,3,6,1,5,5,7,6,48], raw).
	key_algorithm(xwing, [1,3,6,1,4,1,62253,25722], raw).

	% X25519 is a key agreement operation. The other objects implement
	% kem_protocol or signature_protocol and supply their own key sizes.
	key_size(_, x25519, 32) :-
		!.
	key_size(public_key, Algorithm, Size) :-
		Algorithm::public_key_size(Size).
	key_size(private_key, Algorithm, Size) :-
		Algorithm::private_key_size(Size).

	check_public_encoding(x25519, _).
	check_public_encoding(mlkem768, Key) :-
		::mlkem768_decode_key(Key, _).
	check_public_encoding(xwing, Key) :-
		mlkem768::public_key_size(Size),
		list::take(Size, Key, EncapsulationKey, _),
		::mlkem768_decode_key(EncapsulationKey, _).
	check_public_encoding(mldsa65, _).
	check_public_encoding(ed25519, Key) :-
		::ed25519_decode_point(Key, _).
	check_public_encoding(mldsa65_ed25519, Key) :-
		mldsa65::public_key_size(Size),
		list::drop(Size, Key, EdKey),
		::ed25519_decode_point(EdKey, _).

	% RFC 8410 wraps CurvePrivateKey. RFCs 9881 and 9935 use the
	% implicitly tagged seed choice. RFC 10073 and X-Wing draft 11
	% place the raw private key directly in the outer OCTET STRING.
	encode_private(curve, Key, Contents) :-
		der::generate(octet_string(Key), Contents).
	encode_private(seed, Key, Contents) :-
		der::generate(tagged(context, 0, primitive(Key)), Contents).
	encode_private(raw, Key, Key).

	decode_private(curve, Contents, Key) :-
		catch(der::parse(Contents, octet_string(Key)), error(domain_error(der_byte_sequence, _), _), fail).
	decode_private(seed, Contents, Key) :-
		catch(der::parse(Contents, tagged(context, 0, primitive(Key))), error(domain_error(der_byte_sequence, _), _), fail).
	decode_private(raw, Key, Key).

:- end_category.
