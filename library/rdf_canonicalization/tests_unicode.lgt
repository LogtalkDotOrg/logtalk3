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


:- object(tests_unicode,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Unit tests for the "rdf_canonicalization" library requiring full Unicode support.'
	]).

	:- uses(rdf_canonicalization, [
		canonical_form/2, issued_identifiers/2
	]).

	cover(rdf_canonicalization).

	% W3C RDF Dataset Canonicalization test suite: N-Quads escaping
	test(rdf_canonicalization_unicode_w3c_060, deterministic(Text == Expected)) :-
		^^file_path('test_files/test060-in.nq', InputPath),
		n_quads::parse(file(InputPath), Statements),
		canonical_form(Statements, Text),
		^^file_path('test_files/test060-rdfc10.nq', OutputPath),
		rdf_files::file_to_codes(OutputPath, Codes),
		atom_codes(Expected, Codes).

	test(rdf_canonicalization_unicode_w3c_map_060, deterministic(Pairs == [])) :-
		^^file_path('test_files/test060-in.nq', InputPath),
		n_quads::parse(file(InputPath), Statements),
		issued_identifiers(Statements, Pairs).

	% the first degree hashes are computed from the UTF-8 encoding of the canonical N-Quads
	% (the order of the labels was independently checked using SHA-256 digests computed
	% from the UTF-8 encoded lines of the literals with 1, 2, 3, and 4 bytes code points)
	test(rdf_canonicalization_unicode_utf8_hash_01, deterministic(Pairs == [b3-c14n0, b2-c14n1, b1-c14n2, b0-c14n3])) :-
		atom_codes(Infinity, [0x221E]),
		atom_codes(Acute, [0xE9]),
		atom_codes(Night, [0x1F303]),
		String = 'http://www.w3.org/2001/XMLSchema#string',
		issued_identifiers([
			t(bnode(b0), iri('urn:ex:p'), literal(Infinity, String)),
			t(bnode(b1), iri('urn:ex:p'), literal(Acute, String)),
			t(bnode(b2), iri('urn:ex:p'), literal(a, String)),
			t(bnode(b3), iri('urn:ex:p'), literal(Night, String))
		], Pairs).

	% non-ASCII characters in literals and IRIs are written as they are
	test(rdf_canonicalization_unicode_serialization_01, deterministic(Text == Expected)) :-
		atom_codes(Literal, [0x80, 0x9F, 0x221E, 0x1F303]),
		atom_codes(IRI, [0x221E]),
		Codes = [0'<, 0x221E, 0'>, 32, 0'<, 0'p, 0'>, 32, 0'", 0x80, 0x9F, 0x221E, 0x1F303, 0'", 32, 0'., 0'\n],
		atom_codes(Expected, Codes),
		canonical_form([t(iri(IRI), iri(p), literal(Literal, 'http://www.w3.org/2001/XMLSchema#string'))], Text).

	% characters that are not XML 1.1 characters are written using numeric escapes
	test(rdf_canonicalization_unicode_serialization_02, deterministic(Text == '<s> <p> "\\uFFFE\\uFFFF" .\n')) :-
		atom_codes(Literal, [0xFFFE, 0xFFFF]),
		canonical_form([t(iri(s), iri(p), literal(Literal, 'http://www.w3.org/2001/XMLSchema#string'))], Text).

:- end_object.
