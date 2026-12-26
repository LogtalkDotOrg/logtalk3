:- encoding('UTF-8').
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
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-26,
		comment is 'Unit tests for the "rdf_json_ld" library requiring full Unicode support (including the normalization tests, which depend on the ``rdf_canonicalization`` library). Printable non-ASCII characters are written as characters and the other ones using their code points.'
	]).

	cover(rdf_json_ld).

	:- uses(rdf_json_ld, [
		parse/2, serialize/2
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2
	]).

	:- uses(list, [
		length/2
	]).

	test(rdf_json_ld_unicode_01, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal('café', 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":"café"}'), Quads).

	test(rdf_json_ld_unicode_02, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal('你好', 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":"\\u4F60\\u597D"}'), Quads).

	test(rdf_json_ld_unicode_03, deterministic(Quads == [q(iri('http://e/sé'), iri('http://e/p'), lang_literal('你好', zh), default)])) :-
		parse(atom('{"@id":"http://e/sé","http://e/p":{"@value":"你好","@language":"zh"}}'), Quads).

	test(rdf_json_ld_unicode_04, deterministic(Quads == [q(iri('http://e/s'), iri('http://e/p'), literal('a😀z', 'http://www.w3.org/2001/XMLSchema#string'), default)])) :-
		parse(atom('{"@id":"http://e/s","http://e/p":"a\\uD83D\\uDE00z"}'), Quads).

	test(rdf_json_ld_unicode_05, deterministic) :-
		Quads = [q(iri('http://e/sé'), iri('http://e/p'), literal('a😀é你z', 'http://www.w3.org/2001/XMLSchema#string'), default), q(iri('http://e/s'), iri('http://e/q'), lang_literal('你好', zh), iri('http://e/g你'))],
		serialize(atom(Atom), Quads),
		parse(atom(Atom), Quads1),
		isomorphic(Quads, Quads1).

	% a leading byte order mark (not printable) is ignored
	test(rdf_json_ld_unicode_07, deterministic(length(Quads, 1))) :-
		atom_codes('{"@id":"http://e/s","http://e/p":"v"}', Codes),
		parse(codes([0xFEFF| Codes]), Quads).

	test(rdf_json_ld_unicode_06, deterministic(Term == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-'café'}]}])) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), literal('café', 'http://www.w3.org/2001/XMLSchema#string'))]),
		json_ld::parse(atom(Atom), Term).

	% normalization (RDFC-1.0) of JSON-LD documents
	test(rdf_json_ld_normalization_1_01, deterministic(Text == '<http://e/s> <http://e/q> _:c14n0 .\n_:c14n0 <http://e/p> "v" .\n')) :-
		parse(atom('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","q":{"@id":"_:x","p":"v"}}'), Quads),
		rdf_canonicalization::canonical_form(Quads, Text).

	test(rdf_json_ld_normalization_1_02, deterministic(Text1 == Text2)) :-
		parse(atom('{"@context":{"@vocab":"http://e/"},"@id":"http://e/s","q":{"@id":"_:x","p":"v"}}'), Quads1),
		parse(atom('[{"@id":"http://e/s","http://e/q":[{"@id":"_:other"}]},{"@id":"_:other","http://e/p":[{"@value":"v"}]}]'), Quads2),
		rdf_canonicalization::canonical_form(Quads1, Text1),
		rdf_canonicalization::canonical_form(Quads2, Text2).

:- end_object.
