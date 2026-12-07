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
		comment is 'Unit tests for the "rdf" library requiring full Unicode support. Characters that are hard to read or edit are written using the ISO Prolog \\xHHHH\\ escape sequence.'
	]).

	cover(rdf_facts).

	:- uses(rdf_facts, [
		facts_to_statements/3, statements_to_facts/3
	]).

	% non-ASCII characters are written as is in the flat encoding

	test(rdf_facts_unicode_01, deterministic(Facts == [triple('<http://e/s>', '<http://e/p>', '"caf\xE9\"')])) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), literal('caf\xE9\', 'http://www.w3.org/2001/XMLSchema#string'))], Facts, [terms(flat)]).

	test(rdf_facts_unicode_02, deterministic(Facts == [triple('<http://e/s\xE9\>', '<http://e/p>', '<http://e/\x4F60\\x597D\>')])) :-
		statements_to_facts([t(iri('http://e/s\xE9\'), iri('http://e/p'), iri('http://e/\x4F60\\x597D\'))], Facts, [terms(flat)]).

	test(rdf_facts_unicode_03, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), literal('caf\xE9\', 'http://www.w3.org/2001/XMLSchema#string'))])) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"caf\xE9\"')], Statements, [terms(flat)]).

	test(rdf_facts_unicode_04, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), literal('caf\xE9\', 'http://www.w3.org/2001/XMLSchema#string'))])) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"caf\\u00E9"')], Statements, [terms(flat)]).

	test(rdf_facts_unicode_05, deterministic(Lexical == Expected)) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"\\U0001F600"')], [t(_, _, literal(Lexical, _))], [terms(flat)]),
		atom_codes(Expected, [0x1F600]).

	test(rdf_facts_unicode_06, deterministic(IRI == Expected)) :-
		facts_to_statements([triple('<http://e/\\U00010400>', '<http://e/p>', '<http://e/o>')], [t(iri(IRI), _, _)], [terms(flat)]),
		atom_codes(Expected, [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0x10400]).

	% round trips

	test(rdf_facts_unicode_07, deterministic) :-
		atom_codes(Lexical, [0'a, 0x1F600, 0xE9, 0x4F60, 0x10400, 0'z]),
		round_trip(literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')).

	test(rdf_facts_unicode_08, deterministic) :-
		atom_codes(IRI, [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0xE9, 0x10400, 0xE000]),
		round_trip(iri(IRI)).

	test(rdf_facts_unicode_09, deterministic) :-
		atom_codes(Lexical, [0xFFFE, 0xFFFF, 0xE9]),
		round_trip(literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')).

	test(rdf_facts_unicode_10, deterministic) :-
		round_trip(lang_literal('\x4F60\\x597D\', zh)).

	test(rdf_facts_unicode_11, deterministic) :-
		round_trip(triple_term(iri('http://e/\xE9\'), iri('http://e/p'), literal('\x1F600\', 'http://www.w3.org/2001/XMLSchema#string'))).

	test(rdf_facts_unicode_12, deterministic) :-
		atom_codes(Lexical, [0x10400]),
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))], Facts, [terms(flat), triple_terms(reified), shape(quad)]),
		facts_to_statements(Facts, Statements, [terms(flat), triple_terms(reified), shape(quad)]),
		Statements == [q(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'), default)].

	round_trip(Object) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), Object)], Facts, [terms(flat)]),
		facts_to_statements(Facts, [t(iri('http://e/s'), iri('http://e/p'), Object)], [terms(flat)]).

:- end_object.
