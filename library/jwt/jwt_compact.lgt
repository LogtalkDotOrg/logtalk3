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


:- object(jwt_compact(_Representation_),
	imports(jwt_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JWT compact serialization parsing and generation helpers.',
		parameters is [
			'Representation' - 'JSON text representation (``atom``, ``chars``, or ``codes``).'
		]
	]).

	:- public(decode/3).
	:- mode(decode(+atom, -term, -term), one_or_error).
	:- info(decode/3, [
		comment is 'Decodes a compact JWT into header and claims JSON terms without verifying the signature.',
		argnames is ['Token', 'Header', 'Claims'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(decode/5).
	:- mode(decode(+atom, -term, -term, -list(byte), -atom), one_or_error).
	:- info(decode/5, [
		comment is 'Decodes a compact JWT into header, claims, signature bytes, and signing input.',
		argnames is ['Token', 'Header', 'Claims', 'Signature', 'SigningInput'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(header/2).
	:- mode(header(+atom, -term), one_or_error).
	:- info(header/2, [
		comment is 'Decodes only the JWT header JSON term.',
		argnames is ['Token', 'Header'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(claims/2).
	:- mode(claims(+atom, -term), one_or_error).
	:- info(claims/2, [
		comment is 'Decodes only the JWT claims JSON term.',
		argnames is ['Token', 'Claims'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- public(segments/5).
	:- mode(segments(+atom, -atom, -atom, -atom, -atom), one_or_error).
	:- info(segments/5, [
		comment is 'Splits a compact JWT into Base64URL segments and signing input.',
		argnames is ['Token', 'HeaderSegment', 'PayloadSegment', 'SignatureSegment', 'SigningInput'],
		exceptions is [
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token')
		]
	]).

	:- public(signing_input/4).
	:- mode(signing_input(+term, +term, -atom, -atom), one_or_error).
	:- info(signing_input/4, [
		comment is 'Encodes header and payload JSON terms and returns the compact signing input.',
		argnames is ['Header', 'Payload', 'HeaderSegment', 'SigningInput'],
		exceptions is [
			'``Header`` is not an object or has duplicate or incorrectly represented member names' - domain_error(jwt_json_object, 'Header'),
			'``Header`` or ``Payload`` cannot be encoded as JSON' - domain_error(json_sink, 'HeaderOrPayload'),
			'``Header`` or ``Payload`` cannot be encoded as Base64URL bytes' - domain_error(base64url_sink, codes('Codes'))
		]
	]).

	:- public(compact/4).
	:- mode(compact(+atom, +atom, +list(byte), -atom), one_or_error).
	:- info(compact/4, [
		comment is 'Builds a compact JWT from a signing input and signature bytes.',
		argnames is ['HeaderSegment', 'SigningInput', 'Signature', 'Token'],
		exceptions is [
			'``Signature`` cannot be encoded as Base64URL bytes' - domain_error(base64url_sink, codes('Codes'))
		]
	]).

	:- uses(user, [
		atomic_list_concat/3
	]).

	decode(Token, Header, Claims) :-
		decode_token(Token, Header, Claims, _Signature, _SigningLength).

	decode(Token, Header, Claims, Signature, SigningInput) :-
		decode_token(Token, Header, Claims, Signature, SigningLength),
		sub_atom(Token, 0, SigningLength, _, SigningInput).

	decode_token(Token, Header, Claims, Signature, SigningLength) :-
		segment_atoms(Token, HeaderSegment, PayloadSegment, SignatureSegment, SigningLength),
		object_segment(Token, HeaderSegment, Header),
		object_segment(Token, PayloadSegment, Claims),
		^^base64url_atom_bytes(SignatureSegment, Signature).

	header(Token, Header) :-
		segment_bounds(Token, HeaderLength, _, _, _),
		sub_atom(Token, 0, HeaderLength, _, HeaderSegment),
		object_segment(Token, HeaderSegment, Header).

	claims(Token, Claims) :-
		segment_bounds(Token, _, PayloadStart, PayloadLength, _),
		sub_atom(Token, PayloadStart, PayloadLength, _, PayloadSegment),
		object_segment(Token, PayloadSegment, Claims).

	segments(Token, HeaderSegment, PayloadSegment, SignatureSegment, SigningInput) :-
		segment_atoms(Token, HeaderSegment, PayloadSegment, SignatureSegment, SigningLength),
		sub_atom(Token, 0, SigningLength, _, SigningInput).

	segment_atoms(Token, HeaderSegment, PayloadSegment, SignatureSegment, SigningLength) :-
		segment_bounds(Token, HeaderLength, PayloadStart, PayloadLength, SigningLength),
		sub_atom(Token, 0, HeaderLength, _, HeaderSegment),
		sub_atom(Token, PayloadStart, PayloadLength, _, PayloadSegment),
		SignatureStart is SigningLength + 1,
		sub_atom(Token, SignatureStart, _, 0, SignatureSegment).

	segment_bounds(Token, HeaderLength, PayloadStart, PayloadLength, SigningLength) :-
		^^check_representation,
		(	var(Token) ->
			instantiation_error
		;	atom(Token) ->
			true
		;	type_error(atom, Token)
		),
		% Commit to the first two separators and reject a third before slicing the token.
		(	once(sub_atom(Token, HeaderLength, 1, _, '.')),
			once((sub_atom(Token, SigningLength, 1, SignatureLength, '.'), SigningLength > HeaderLength)),
			\+ (sub_atom(Token, Extra, 1, _, '.'), Extra > SigningLength),
			PayloadStart is HeaderLength + 1,
			PayloadLength is SigningLength - PayloadStart,
			valid_segment_length(HeaderLength),
			valid_segment_length(PayloadLength),
			valid_segment_length(SignatureLength) ->
			true
		;	domain_error(jwt_compact_serialization, Token)
		).

	% Unpadded Base64URL cannot end with a group of just one character.
	valid_segment_length(Length) :-
		Length mod 4 =\= 1.

	signing_input(Header, Payload, HeaderSegment, SigningInput) :-
		^^check_representation,
		^^signing_object([kid], Header, SigningHeader),
		json_segment(HeaderSegment, SigningHeader),
		json_segment(PayloadSegment, Payload),
		atomic_list_concat([HeaderSegment, PayloadSegment], '.', SigningInput).

	compact(_HeaderSegment, SigningInput, Signature, Token) :-
		^^base64url_atom_bytes(SignatureSegment, Signature),
		atomic_list_concat([SigningInput, SignatureSegment], '.', Token).

	object_segment(Token, Segment, JSON) :-
		^^base64url_atom_bytes(Segment, Bytes),
		(	utf_8::bytes_to_codes(Bytes, Codes) ->
			true
		;	domain_error(jwt_compact_serialization, Token)
		),
		% Check the object type before an atom can obscure a top-level string.
		(	_Representation_ == atom ->
			json(codes)::parse(codes(Codes), Parsed),
			^^convert_json(codes, atom, Parsed, Object)
		;	json(_Representation_)::parse(codes(Codes), Parsed),
			Object = Parsed
		),
		(	^^valid_json_object(Parsed) ->
			JSON = Object
		;	domain_error(jwt_json_object, Object)
		).

	json_segment(Segment, JSON) :-
		(	nonvar(JSON),
			JSON = json(_) ->
			json(list, dash, _Representation_)::generate(codes(Codes), JSON)
		;	json(_Representation_)::generate(codes(Codes), JSON)
		),
		utf_8::codes_to_bytes(Codes, Bytes),
		^^base64url_atom_bytes(Segment, Bytes).

:- end_object.


:- object(jwt_compact,
	extends(jwt_compact(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt_compact object using atoms for JSON text.'
	]).

:- end_object.
