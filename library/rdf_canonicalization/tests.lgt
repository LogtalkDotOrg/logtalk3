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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-07,
		comment is 'Unit tests for the "rdf_canonicalization" library.'
	]).

	:- uses(rdf_canonicalization, [
		canonicalize/2, canonicalize/3, canonical_form/2, canonical_form/3,
		issued_identifiers/2, issued_identifiers/3
	]).

	:- uses(list, [
		length/2, msort/2, reverse/2
	]).

	cover(rdf_canonicalization(_)).

	% examples from the RDFC-1.0 specification

	test(codes_literal_canonicalization, true(Canonical == [q(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0x1F600], en), default)])) :-
		rdf_canonicalization(codes)::canonicalize(
			[t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0x1F600], en))],
			Canonical
		).

	test(codes_literal_canonical_form_round_trip, true) :-
		Statements = [q(bnode(original), iri('http://e/p'), lang_literal([0, 0x1F600], en), default)],
		rdf_canonicalization(codes)::canonical_form(Statements, Text),
		n_quads(codes)::parse(atom(Text), Parsed),
		rdf_isomorphism(codes)::isomorphic(Statements, Parsed).

	% Example 2 (unique hashes) and Example 8 (its canonical N-Quads representation)
	test(rdf_canonicalization_spec_unique_hashes_01, deterministic(Text == Expected)) :-
		unique_hashes_dataset(Statements),
		canonical_form(Statements, Text),
		Expected = '<http://example.com/#p> <http://example.com/#q> _:c14n0 .\n<http://example.com/#p> <http://example.com/#r> _:c14n1 .\n_:c14n0 <http://example.com/#s> <http://example.com/#u> .\n_:c14n1 <http://example.com/#t> <http://example.com/#u> .\n'.

	test(rdf_canonicalization_spec_unique_hashes_02, deterministic(Pairs == [e0-c14n0, e1-c14n1])) :-
		unique_hashes_dataset(Statements),
		issued_identifiers(Statements, Pairs).

	% Example 3 (shared hashes)
	test(rdf_canonicalization_spec_shared_hashes_01, deterministic(Pairs == [e2-c14n0, e3-c14n1, e1-c14n2, e0-c14n3])) :-
		iri_quad(p, q, bnode(e0), Q1),
		iri_quad(p, q, bnode(e1), Q2),
		bnode_quad(e0, p, bnode(e2), Q3),
		bnode_quad(e1, p, bnode(e3), Q4),
		bnode_quad(e2, r, bnode(e3), Q5),
		issued_identifiers([Q1, Q2, Q3, Q4, Q5], Pairs).

	% Example 9 (duplicate paths)
	test(rdf_canonicalization_spec_duplicate_paths_01, deterministic(Pairs == [e0-c14n0, e1-c14n1, e2-c14n2, e3-c14n3])) :-
		bnode_quad(e0, p1, bnode(e1), Q1),
		bnode_quad(e1, p2, literal('Foo', 'http://www.w3.org/2001/XMLSchema#string'), Q2),
		bnode_quad(e2, p1, bnode(e3), Q3),
		bnode_quad(e3, p2, literal('Foo', 'http://www.w3.org/2001/XMLSchema#string'), Q4),
		issued_identifiers([Q1, Q2, Q3, Q4], Pairs).

	% Example 10 (dataset with a blank node as graph name)
	test(rdf_canonicalization_spec_blank_node_graph_01, deterministic(Pairs == [e0-c14n0, e1-c14n1, g0-c14n2])) :-
		Foo = literal('Foo', 'http://www.w3.org/2001/XMLSchema#string'),
		Bar = literal('Bar', 'http://www.w3.org/2001/XMLSchema#string'),
		bnode_quad(e0, p1, bnode(e1), Q1),
		bnode_quad(e1, p2, Foo, Q2),
		bnode_quad(e1, p3, bnode(g0), Q3),
		Q4 = q(bnode(e0), iri('http://example.com/#p1'), bnode(e1), bnode(g0)),
		Q5 = q(bnode(e1), iri('http://example.com/#p2'), Bar, bnode(g0)),
		issued_identifiers([Q1, Q2, Q3, Q4, Q5], Pairs).

	% W3C RDF Dataset Canonicalization test suite (RDFC-1.0 evaluation tests)

	test(rdf_canonicalization_w3c_001, deterministic(Text == Expected)) :-
		w3c_eval(test001, [], Text, Expected).

	test(rdf_canonicalization_w3c_002, deterministic(Text == Expected)) :-
		w3c_eval(test002, [], Text, Expected).

	test(rdf_canonicalization_w3c_003, deterministic(Text == Expected)) :-
		w3c_eval(test003, [], Text, Expected).

	test(rdf_canonicalization_w3c_004, deterministic(Text == Expected)) :-
		w3c_eval(test004, [], Text, Expected).

	test(rdf_canonicalization_w3c_005, deterministic(Text == Expected)) :-
		w3c_eval(test005, [], Text, Expected).

	test(rdf_canonicalization_w3c_006, deterministic(Text == Expected)) :-
		w3c_eval(test006, [], Text, Expected).

	test(rdf_canonicalization_w3c_008, deterministic(Text == Expected)) :-
		w3c_eval(test008, [], Text, Expected).

	test(rdf_canonicalization_w3c_009, deterministic(Text == Expected)) :-
		w3c_eval(test009, [], Text, Expected).

	test(rdf_canonicalization_w3c_010, deterministic(Text == Expected)) :-
		w3c_eval(test010, [], Text, Expected).

	test(rdf_canonicalization_w3c_011, deterministic(Text == Expected)) :-
		w3c_eval(test011, [], Text, Expected).

	test(rdf_canonicalization_w3c_013, deterministic(Text == Expected)) :-
		w3c_eval(test013, [], Text, Expected).

	test(rdf_canonicalization_w3c_014, deterministic(Text == Expected)) :-
		w3c_eval(test014, [], Text, Expected).

	test(rdf_canonicalization_w3c_016, deterministic(Text == Expected)) :-
		w3c_eval(test016, [], Text, Expected).

	test(rdf_canonicalization_w3c_017, deterministic(Text == Expected)) :-
		w3c_eval(test017, [], Text, Expected).

	test(rdf_canonicalization_w3c_018, deterministic(Text == Expected)) :-
		w3c_eval(test018, [], Text, Expected).

	test(rdf_canonicalization_w3c_019, deterministic(Text == Expected)) :-
		w3c_eval(test019, [], Text, Expected).

	test(rdf_canonicalization_w3c_020, deterministic(Text == Expected)) :-
		w3c_eval(test020, [], Text, Expected).

	test(rdf_canonicalization_w3c_021, deterministic(Text == Expected)) :-
		w3c_eval(test021, [], Text, Expected).

	test(rdf_canonicalization_w3c_022, deterministic(Text == Expected)) :-
		w3c_eval(test022, [], Text, Expected).

	test(rdf_canonicalization_w3c_023, deterministic(Text == Expected)) :-
		w3c_eval(test023, [], Text, Expected).

	test(rdf_canonicalization_w3c_024, deterministic(Text == Expected)) :-
		w3c_eval(test024, [], Text, Expected).

	test(rdf_canonicalization_w3c_025, deterministic(Text == Expected)) :-
		w3c_eval(test025, [], Text, Expected).

	test(rdf_canonicalization_w3c_029, deterministic(Text == Expected)) :-
		w3c_eval(test029, [], Text, Expected).

	test(rdf_canonicalization_w3c_030, deterministic(Text == Expected)) :-
		w3c_eval(test030, [], Text, Expected).

	test(rdf_canonicalization_w3c_033, deterministic(Text == Expected)) :-
		w3c_eval(test033, [], Text, Expected).

	test(rdf_canonicalization_w3c_034, deterministic(Text == Expected)) :-
		w3c_eval(test034, [], Text, Expected).

	test(rdf_canonicalization_w3c_035, deterministic(Text == Expected)) :-
		w3c_eval(test035, [], Text, Expected).

	test(rdf_canonicalization_w3c_036, deterministic(Text == Expected)) :-
		w3c_eval(test036, [], Text, Expected).

	test(rdf_canonicalization_w3c_038, deterministic(Text == Expected)) :-
		w3c_eval(test038, [], Text, Expected).

	test(rdf_canonicalization_w3c_039, deterministic(Text == Expected)) :-
		w3c_eval(test039, [], Text, Expected).

	test(rdf_canonicalization_w3c_040, deterministic(Text == Expected)) :-
		w3c_eval(test040, [], Text, Expected).

	test(rdf_canonicalization_w3c_043, deterministic(Text == Expected)) :-
		w3c_eval(test043, [], Text, Expected).

	% poison test that is expected to be canonicalized within the call limit
	test(rdf_canonicalization_w3c_044, deterministic(Text == Expected)) :-
		w3c_eval(test044, [], Text, Expected).

	test(rdf_canonicalization_w3c_047, deterministic(Text == Expected)) :-
		w3c_eval(test047, [], Text, Expected).

	test(rdf_canonicalization_w3c_048, deterministic(Text == Expected)) :-
		w3c_eval(test048, [], Text, Expected).

	test(rdf_canonicalization_w3c_053, deterministic(Text == Expected)) :-
		w3c_eval(test053, [], Text, Expected).

	test(rdf_canonicalization_w3c_054, deterministic(Text == Expected)) :-
		w3c_eval(test054, [], Text, Expected).

	test(rdf_canonicalization_w3c_055, deterministic(Text == Expected)) :-
		w3c_eval(test055, [], Text, Expected).

	test(rdf_canonicalization_w3c_056, deterministic(Text == Expected)) :-
		w3c_eval(test056, [], Text, Expected).

	test(rdf_canonicalization_w3c_057, deterministic(Text == Expected)) :-
		w3c_eval(test057, [], Text, Expected).

	test(rdf_canonicalization_w3c_058, deterministic(Text == Expected)) :-
		w3c_eval(test058, [], Text, Expected).

	test(rdf_canonicalization_w3c_059, deterministic(Text == Expected)) :-
		w3c_eval(test059, [], Text, Expected).

	test(rdf_canonicalization_w3c_061, deterministic(Text == Expected)) :-
		w3c_eval(test061, [], Text, Expected).

	test(rdf_canonicalization_w3c_062, deterministic(Text == Expected)) :-
		w3c_eval(test062, [], Text, Expected).

	test(rdf_canonicalization_w3c_063, deterministic(Text == Expected)) :-
		w3c_eval(test063, [], Text, Expected).

	test(rdf_canonicalization_w3c_064, deterministic(Text == Expected)) :-
		w3c_eval(test064, [], Text, Expected).

	test(rdf_canonicalization_w3c_069, deterministic(Text == Expected)) :-
		w3c_eval(test069, [], Text, Expected).

	test(rdf_canonicalization_w3c_070, deterministic(Text == Expected)) :-
		w3c_eval(test070, [], Text, Expected).

	test(rdf_canonicalization_w3c_071, deterministic(Text == Expected)) :-
		w3c_eval(test071, [], Text, Expected).

	test(rdf_canonicalization_w3c_072, deterministic(Text == Expected)) :-
		w3c_eval(test072, [], Text, Expected).

	test(rdf_canonicalization_w3c_073, deterministic(Text == Expected)) :-
		w3c_eval(test073, [], Text, Expected).

	% uses SHA-384
	test(rdf_canonicalization_w3c_075, deterministic(Text == Expected)) :-
		w3c_eval(test075, [hash(sha384)], Text, Expected).

	test(rdf_canonicalization_w3c_076, deterministic(Text == Expected)) :-
		w3c_eval(test076, [], Text, Expected).

	test(rdf_canonicalization_w3c_077, deterministic(Text == Expected)) :-
		w3c_eval(test077, [], Text, Expected).

	% W3C RDF Dataset Canonicalization test suite (RDFC-1.0 issued identifiers map tests)

	test(rdf_canonicalization_w3c_map_003, deterministic(Pairs == Expected)) :-
		w3c_map(test003, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_004, deterministic(Pairs == Expected)) :-
		w3c_map(test004, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_005, deterministic(Pairs == Expected)) :-
		w3c_map(test005, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_016, deterministic(Pairs == Expected)) :-
		w3c_map(test016, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_017, deterministic(Pairs == Expected)) :-
		w3c_map(test017, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_018, deterministic(Pairs == Expected)) :-
		w3c_map(test018, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_020, deterministic(Pairs == Expected)) :-
		w3c_map(test020, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_030, deterministic(Pairs == Expected)) :-
		w3c_map(test030, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_047, deterministic(Pairs == Expected)) :-
		w3c_map(test047, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_048, deterministic(Pairs == Expected)) :-
		w3c_map(test048, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_053, deterministic(Pairs == Expected)) :-
		w3c_map(test053, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_055, deterministic(Pairs == Expected)) :-
		w3c_map(test055, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_056, deterministic(Pairs == Expected)) :-
		w3c_map(test056, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_057, deterministic(Pairs == Expected)) :-
		w3c_map(test057, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_063, deterministic(Pairs == Expected)) :-
		w3c_map(test063, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_070, deterministic(Pairs == Expected)) :-
		w3c_map(test070, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_071, deterministic(Pairs == Expected)) :-
		w3c_map(test071, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_072, deterministic(Pairs == Expected)) :-
		w3c_map(test072, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_073, deterministic(Pairs == Expected)) :-
		w3c_map(test073, [], Pairs, Expected).

	test(rdf_canonicalization_w3c_map_075, deterministic(Pairs == Expected)) :-
		w3c_map(test075, [hash(sha384)], Pairs, Expected).

	% poison tests: a clique of 10 blank nodes (negative test)

	test(rdf_canonicalization_poison_limit_01, error(resource_error(poison_limit))) :-
		parse_input(test074, Statements),
		canonical_form(Statements, _, [poison_limit(20)]).

	test(rdf_canonicalization_poison_limit_02, error(resource_error(poison_limit))) :-
		parse_input(test074, Statements),
		canonicalize(Statements, _, [poison_limit(20)]).

	test(rdf_canonicalization_poison_limit_03, error(resource_error(poison_limit))) :-
		parse_input(test074, Statements),
		issued_identifiers(Statements, _, [poison_limit(20)]).

	test(rdf_canonicalization_poison_limit_04, error(resource_error(poison_limit))) :-
		parse_input(test022, Statements),
		canonical_form(Statements, _, [poison_limit(1)]).

	% blank nodes with unique first degree hashes do not require calls
	test(rdf_canonicalization_poison_limit_05, deterministic(Pairs == [e0-c14n0, e1-c14n1])) :-
		unique_hashes_dataset(Statements),
		issued_identifiers(Statements, Pairs, [poison_limit(1)]).

	% the first occurrence of an option is used
	test(rdf_canonicalization_poison_limit_06, deterministic) :-
		parse_input(test022, Statements),
		canonical_form(Statements, _, [poison_limit(100), poison_limit(1)]).

	% canonicalize/2,3

	test(rdf_canonicalization_canonicalize_2_01, deterministic(Canonical == [])) :-
		canonicalize([], Canonical).

	test(rdf_canonicalization_canonicalize_2_02, deterministic(Canonical == [q(iri(s), iri(p), iri(o), default)])) :-
		canonicalize([t(iri(s), iri(p), iri(o))], Canonical).

	test(rdf_canonicalization_canonicalize_2_03, deterministic(Canonical == [q(iri(s), iri(p), iri(o), default)])) :-
		canonicalize([q(iri(s), iri(p), iri(o), default)], Canonical).

	% duplicated statements are removed
	test(rdf_canonicalization_canonicalize_2_04, deterministic(Canonical == [q(iri(s), iri(p), iri(o), default)])) :-
		canonicalize([t(iri(s), iri(p), iri(o)), q(iri(s), iri(p), iri(o), default), t(iri(s), iri(p), iri(o))], Canonical).

	% ground statements are sorted by their N-Quads lines
	test(rdf_canonicalization_canonicalize_2_05, deterministic(Canonical == [q(iri(a), iri(p), iri(o), default), q(iri(a), iri(p), iri(o), iri(g)), q(iri(b), iri(p), iri(o), default)])) :-
		canonicalize([q(iri(a), iri(p), iri(o), iri(g)), t(iri(b), iri(p), iri(o)), t(iri(a), iri(p), iri(o))], Canonical).

	test(rdf_canonicalization_canonicalize_2_06, deterministic(Canonical == [q(iri(s), iri(p), bnode(c14n0), default), q(bnode(c14n0), iri(q), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), iri(g))])) :-
		canonicalize([q(bnode(x), iri(q), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), iri(g)), t(iri(s), iri(p), bnode(x))], Canonical).

	test(rdf_canonicalization_canonicalize_3_01, deterministic(Canonical1 == Canonical2)) :-
		canonicalize([t(bnode(a), iri(p), iri(o))], Canonical1, []),
		canonicalize([t(bnode(a), iri(p), iri(o))], Canonical2).

	test(rdf_canonicalization_canonicalize_3_02, deterministic(Canonical1 == Canonical2)) :-
		parse_input(test020, Statements),
		canonicalize(Statements, Canonical1, [hash(sha256)]),
		canonicalize(Statements, Canonical2, []).

	% the SHA-384 hash algorithm gives a different (but stable) labeling for the same dataset
	test(rdf_canonicalization_canonicalize_3_03, deterministic(Canonical1 \== Canonical2)) :-
		parse_input(test020, Statements),
		canonicalize(Statements, Canonical1, [hash(sha256)]),
		canonicalize(Statements, Canonical2, [hash(sha384)]).

	test(rdf_canonicalization_canonicalize_3_04, deterministic(Canonical1 == Canonical2)) :-
		parse_input(test020, Statements),
		canonicalize(Statements, Canonical1, [hash(sha384)]),
		canonicalize(Statements, Canonical2, [hash(sha384)]).

	% the result of canonicalizing is an isomorphic dataset
	test(rdf_canonicalization_canonicalize_3_05, deterministic) :-
		parse_input(test054, Statements),
		canonicalize(Statements, Canonical),
		rdf_isomorphism::isomorphic(Statements, Canonical).

	test(rdf_canonicalization_canonicalize_3_06, deterministic) :-
		parse_input(test072, Statements),
		canonicalize(Statements, Canonical),
		rdf_isomorphism::isomorphic(Statements, Canonical).

	test(rdf_canonicalization_canonicalize_3_07, deterministic) :-
		parse_input(test059, Statements),
		canonicalize(Statements, Canonical),
		rdf_isomorphism::isomorphic(Statements, Canonical).

	% canonical forms and quads are consistent
	test(rdf_canonicalization_canonicalize_3_08, deterministic(Text1 == Text2)) :-
		parse_input(test054, Statements),
		canonicalize(Statements, Canonical),
		canonical_form(Statements, Text1),
		canonical_form(Canonical, Text2).

	% canonical_form/2,3

	test(rdf_canonicalization_canonical_form_2_01, deterministic(Text == '')) :-
		canonical_form([], Text).

	test(rdf_canonicalization_canonical_form_2_02, deterministic(Text == '<s> <p> <o> .\n')) :-
		canonical_form([t(iri(s), iri(p), iri(o))], Text).

	test(rdf_canonicalization_canonical_form_2_03, deterministic(Text == '<s> <p> <o> <g> .\n')) :-
		canonical_form([q(iri(s), iri(p), iri(o), iri(g))], Text).

	test(rdf_canonicalization_canonical_form_2_04, deterministic(Text == '<s> <p> "a" .\n<s> <p> "b"@en .\n<s> <p> "c"@en-us--ltr .\n<s> <p> "d"^^<http://example.org/dt> .\n')) :-
		canonical_form([
			t(iri(s), iri(p), literal(d, 'http://example.org/dt')),
			t(iri(s), iri(p), dir_lang_literal(c, 'en-us', ltr)),
			t(iri(s), iri(p), lang_literal(b, en)),
			t(iri(s), iri(p), literal(a, 'http://www.w3.org/2001/XMLSchema#string'))
		], Text).

	% canonical N-Quads literal escapes
	test(rdf_canonicalization_canonical_form_2_05, deterministic(Text == Expected)) :-
		atom_codes(Lexical, [8, 9, 10, 12, 13, 34, 92, 1, 11, 14, 31, 127, 0'a, 32, 39, 0'<]),
		canonical_form([t(iri(s), iri(p), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))], Text),
		Expected = '<s> <p> "\\b\\t\\n\\f\\r\\"\\\\\\u0001\\u000B\\u000E\\u001F\\u007Fa \'<" .\n'.

	% IRIs are written as they are
	test(rdf_canonicalization_canonical_form_2_06, deterministic(Text == '<urn:ex:\\u0041 "{}> <p> <o> .\n')) :-
		canonical_form([t(iri('urn:ex:\\u0041 "{}'), iri(p), iri(o))], Text).

	% lines are sorted in code point order
	test(rdf_canonicalization_canonical_form_2_07, deterministic(Text == '<a> <p> "x" .\n<a> <p> <o> .\n<b> <p> _:c14n0 .\n_:c14n0 <p> <a> .\n')) :-
		canonical_form([t(bnode(z), iri(p), iri(a)), t(iri(b), iri(p), bnode(z)), t(iri(a), iri(p), iri(o)), t(iri(a), iri(p), literal(x, 'http://www.w3.org/2001/XMLSchema#string'))], Text).

	% RDF 1.2 triple terms
	test(rdf_canonicalization_canonical_form_2_08, deterministic(Text == '<s> <p> <<( _:c14n0 <q> "1"^^<http://www.w3.org/2001/XMLSchema#integer> )>> .\n_:c14n0 <r> <o> .\n')) :-
		canonical_form([
			t(iri(s), iri(p), triple_term(bnode(x), iri(q), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))),
			t(bnode(x), iri(r), iri(o))
		], Text).

	test(rdf_canonicalization_canonical_form_2_09, deterministic(Text1 == Text2)) :-
		canonical_form([
			t(iri(s), iri(p), triple_term(bnode(x), iri(q), bnode(y))),
			t(iri(s), iri(p), triple_term(bnode(y), iri(q), bnode(x)))
		], Text1),
		canonical_form([
			t(iri(s), iri(p), triple_term(bnode(b), iri(q), bnode(a))),
			t(iri(s), iri(p), triple_term(bnode(a), iri(q), bnode(b)))
		], Text2).

	test(rdf_canonicalization_canonical_form_3_01, deterministic(Text1 == Text2)) :-
		parse_input(test022, Statements),
		canonical_form(Statements, Text1, [hash(sha256), poison_limit(1000)]),
		canonical_form(Statements, Text2).

	test(rdf_canonicalization_canonical_form_3_02, deterministic(Text1 \== Text2)) :-
		parse_input(test020, Statements),
		canonical_form(Statements, Text1, [hash(sha256)]),
		canonical_form(Statements, Text2, [hash(sha384)]).

	% issued_identifiers/2,3

	test(rdf_canonicalization_issued_identifiers_2_01, deterministic(Pairs == [])) :-
		issued_identifiers([], Pairs).

	test(rdf_canonicalization_issued_identifiers_2_02, deterministic(Pairs == [])) :-
		issued_identifiers([t(iri(s), iri(p), iri(o))], Pairs).

	test(rdf_canonicalization_issued_identifiers_2_03, deterministic(Pairs == [x-c14n0])) :-
		issued_identifiers([t(iri(s), iri(p), bnode(x)), t(iri(s), iri(p), bnode(x))], Pairs).

	% blank nodes that only occur in a triple term, the graph name, or the subject
	test(rdf_canonicalization_issued_identifiers_2_04, deterministic(Count == 3)) :-
		issued_identifiers([
			q(iri(s), iri(p), triple_term(bnode(x), iri(q), iri(o)), default),
			q(iri(s), iri(p), iri(o), bnode(y)),
			q(bnode(z), iri(p), iri(o), default)
		], Pairs),
		length(Pairs, Count).

	% the issued identifiers are sorted by the issued identifier
	test(rdf_canonicalization_issued_identifiers_2_05, deterministic(Identifiers == [c14n0, c14n1, c14n2])) :-
		parse_input(test020, Statements),
		issued_identifiers(Statements, Pairs),
		pair_values(Pairs, Identifiers).

	test(rdf_canonicalization_issued_identifiers_3_01, deterministic(Pairs == [e0-c14n0, e2-c14n1, e1-c14n2])) :-
		parse_input(test020, Statements),
		issued_identifiers(Statements, Pairs, [hash(sha384)]).

	% properties: isomorphic datasets have the same canonical form

	test(rdf_canonicalization_property_isomorphic_01, deterministic(Text1 == Text2)) :-
		property_dataset(test022, Text1, Text2).

	test(rdf_canonicalization_property_isomorphic_02, deterministic(Text1 == Text2)) :-
		property_dataset(test024, Text1, Text2).

	test(rdf_canonicalization_property_isomorphic_03, deterministic(Text1 == Text2)) :-
		property_dataset(test033, Text1, Text2).

	test(rdf_canonicalization_property_isomorphic_04, deterministic(Text1 == Text2)) :-
		property_dataset(test040, Text1, Text2).

	test(rdf_canonicalization_property_isomorphic_05, deterministic(Text1 == Text2)) :-
		property_dataset(test059, Text1, Text2).

	test(rdf_canonicalization_property_isomorphic_06, deterministic(Text1 == Text2)) :-
		property_dataset(test054, Text1, Text2).

	test(rdf_canonicalization_property_isomorphic_07, deterministic(Text1 == Text2)) :-
		property_dataset(test058, Text1, Text2).

	test(rdf_canonicalization_property_isomorphic_08, deterministic(Text1 == Text2)) :-
		property_dataset(test073, Text1, Text2).

	% properties: canonical forms are idempotent

	test(rdf_canonicalization_property_idempotent_01, deterministic(Text1 == Text2)) :-
		idempotent_dataset(test022, Text1, Text2).

	test(rdf_canonicalization_property_idempotent_02, deterministic(Text1 == Text2)) :-
		idempotent_dataset(test054, Text1, Text2).

	test(rdf_canonicalization_property_idempotent_03, deterministic(Text1 == Text2)) :-
		idempotent_dataset(test072, Text1, Text2).

	test(rdf_canonicalization_property_idempotent_04, deterministic(Pairs == [c14n0-c14n0, c14n1-c14n1, c14n2-c14n2])) :-
		parse_input(test020, Statements),
		canonicalize(Statements, Canonical),
		issued_identifiers(Canonical, Pairs).

	% non-isomorphic datasets have different canonical forms

	test(rdf_canonicalization_property_non_isomorphic_01, deterministic(Text1 \== Text2)) :-
		parse_input(test021, Statements1),
		parse_input(test023, Statements2),
		canonical_form(Statements1, Text1),
		canonical_form(Statements2, Text2).

	test(rdf_canonicalization_property_non_isomorphic_02, deterministic(Text1 \== Text2)) :-
		canonical_form([t(bnode(a), iri(p), bnode(a))], Text1),
		canonical_form([t(bnode(a), iri(p), bnode(b))], Text2).

	% errors

	test(rdf_canonicalization_errors_01, error(instantiation_error)) :-
		canonicalize(_, _).

	test(rdf_canonicalization_errors_02, error(instantiation_error)) :-
		canonicalize([t(iri(s), iri(p), iri(o))| _], _).

	test(rdf_canonicalization_errors_03, error(type_error(list, foo))) :-
		canonicalize(foo, _).

	test(rdf_canonicalization_errors_04, error(instantiation_error)) :-
		canonicalize([_], _).

	test(rdf_canonicalization_errors_05, error(instantiation_error)) :-
		canonicalize([t(iri(s), iri(p), _)], _).

	test(rdf_canonicalization_errors_06, error(domain_error(rdf_statement, foo))) :-
		canonicalize([foo], _).

	test(rdf_canonicalization_errors_07, error(domain_error(rdf_statement, t(literal(a, b), iri(p), iri(o))))) :-
		canonical_form([t(literal(a, b), iri(p), iri(o))], _).

	test(rdf_canonicalization_errors_08, error(domain_error(rdf_statement, q(iri(s), iri(p), iri(o), literal(a, b))))) :-
		issued_identifiers([q(iri(s), iri(p), iri(o), literal(a, b))], _).

	test(rdf_canonicalization_errors_09, error(instantiation_error)) :-
		canonicalize([], _, _).

	test(rdf_canonicalization_errors_10, error(instantiation_error)) :-
		canonicalize([], _, [hash(sha256)| _]).

	test(rdf_canonicalization_errors_11, error(type_error(list, foo))) :-
		canonicalize([], _, foo).

	test(rdf_canonicalization_errors_12, error(instantiation_error)) :-
		canonical_form([], _, [_]).

	test(rdf_canonicalization_errors_13, error(domain_error(option, hash(md5)))) :-
		canonical_form([], _, [hash(md5)]).

	test(rdf_canonicalization_errors_14, error(domain_error(option, poison_limit(0)))) :-
		canonicalize([], _, [poison_limit(0)]).

	test(rdf_canonicalization_errors_15, error(domain_error(option, poison_limit(a)))) :-
		issued_identifiers([], _, [poison_limit(a)]).

	test(rdf_canonicalization_errors_16, error(type_error(compound, foo))) :-
		canonicalize([], _, [foo]).

	test(rdf_canonicalization_errors_17, error(domain_error(option, hash(_)))) :-
		canonicalize([], _, [hash(_)]).

	test(rdf_canonicalization_errors_18, error(type_error(list, foo))) :-
		issued_identifiers(foo, _, []).

	test(rdf_canonicalization_errors_19, error(type_error(list, foo))) :-
		canonical_form(foo, _).

	test(rdf_canonicalization_errors_20, error(type_error(list, foo))) :-
		issued_identifiers(foo, _).

	% auxiliary predicates

	unique_hashes_dataset([Q1, Q2, Q3, Q4]) :-
		iri_quad(p, q, bnode(e0), Q1),
		iri_quad(p, r, bnode(e1), Q2),
		bnode_quad(e0, s, iri('http://example.com/#u'), Q3),
		bnode_quad(e1, t, iri('http://example.com/#u'), Q4).

	% quad with a subject IRI in the default graph
	iri_quad(Subject, Predicate, Object, q(iri(SubjectIRI), iri(PredicateIRI), Object, default)) :-
		atom_concat('http://example.com/#', Subject, SubjectIRI),
		atom_concat('http://example.com/#', Predicate, PredicateIRI).

	% quad with a subject blank node in the default graph
	bnode_quad(Label, Predicate, Object, q(bnode(Label), iri(PredicateIRI), Object, default)) :-
		atom_concat('http://example.com/#', Predicate, PredicateIRI).

	pair_values([], []).
	pair_values([_-Value| Pairs], [Value| Values]) :-
		pair_values(Pairs, Values).

	input_path(Name, Suffix, Path) :-
		atom_concat('test_files/', Name, Path0),
		atom_concat(Path0, Suffix, Relative),
		^^file_path(Relative, Path).

	parse_input(Name, Statements) :-
		input_path(Name, '-in.nq', Path),
		n_quads::parse(file(Path), Statements, [bnode_labels(keep)]).

	file_text(Path, Text) :-
		rdf_files::file_to_codes(Path, Codes),
		atom_codes(Text, Codes).

	w3c_eval(Name, Options, Text, Expected) :-
		parse_input(Name, Statements),
		canonical_form(Statements, Text, Options),
		input_path(Name, '-rdfc10.nq', Path),
		file_text(Path, Expected).

	% the expected issued identifiers map is a JSON object; as the order of its
	% keys is not significant, the maps are compared after sorting their pairs
	w3c_map(Name, Options, Pairs, Expected) :-
		parse_input(Name, Statements),
		issued_identifiers(Statements, Pairs0, Options),
		msort(Pairs0, Pairs),
		input_path(Name, '-rdfc10map.json', Path),
		file_text(Path, Text),
		atom_codes(Text, Codes),
		json_strings(Codes, Strings),
		strings_pairs(Strings, Expected0),
		msort(Expected0, Expected).

	json_strings([], []).
	json_strings([Code| Codes], Strings) :-
		(	Code == 0'" ->
			quoted_codes(Codes, Quoted, Rest),
			atom_codes(String, Quoted),
			Strings = [String| Strings1],
			json_strings(Rest, Strings1)
		;	json_strings(Codes, Strings)
		).

	quoted_codes([Code| Codes], Quoted, Rest) :-
		(	Code == 0'" ->
			Quoted = [],
			Rest = Codes
		;	Quoted = [Code| Quoted1],
			quoted_codes(Codes, Quoted1, Rest)
		).

	strings_pairs([], []).
	strings_pairs([Key, Value| Strings], [Key-Value| Pairs]) :-
		strings_pairs(Strings, Pairs).

	% canonical forms of a dataset and of an isomorphic dataset (with the blank
	% nodes renamed and the statements in reverse order)
	property_dataset(Name, Text1, Text2) :-
		parse_input(Name, Statements1),
		rename_statements(Statements1, Statements2),
		reverse(Statements2, Statements3),
		rdf_isomorphism::isomorphic(Statements1, Statements3),
		canonical_form(Statements1, Text1),
		canonical_form(Statements3, Text2).

	idempotent_dataset(Name, Text1, Text2) :-
		parse_input(Name, Statements),
		canonicalize(Statements, Canonical),
		canonical_form(Statements, Text1),
		canonical_form(Canonical, Text2).

	rename_statements([], []).
	rename_statements([Statement0| Statements0], [Statement| Statements]) :-
		Statement0 =.. [Functor| Terms0],
		rename_terms(Terms0, Terms),
		Statement =.. [Functor| Terms],
		rename_statements(Statements0, Statements).

	rename_terms([], []).
	rename_terms([Term0| Terms0], [Term| Terms]) :-
		rename_term(Term0, Term),
		rename_terms(Terms0, Terms).

	rename_term(bnode(Label0), bnode(Label)) :-
		!,
		atom_concat(renamed_, Label0, Label).
	rename_term(triple_term(Subject0, Predicate, Object0), triple_term(Subject, Predicate, Object)) :-
		!,
		rename_term(Subject0, Subject),
		rename_term(Object0, Object).
	rename_term(Term, Term).

:- end_object.
