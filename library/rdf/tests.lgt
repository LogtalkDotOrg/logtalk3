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
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-13,
		comment is 'Unit tests for the "rdf" library.'
	]).

	cover(rdf).
	cover(rdf_vocabulary).
	cover(rdfs_vocabulary).
	cover(xsd_vocabulary).
	cover(owl_vocabulary).
	cover(rdf_types).
	cover(rdf_facts).

	:- uses(integer, [
		between/3
	]).

	:- uses(list, [
		append/3, length/2, member/2
	]).

	:- uses(rdf_facts, [
		facts_to_statements/3, statements_to_facts/3
	]).

	:- uses(type, [
		arbitrary/1, arbitrary/2, check/2, type/1, valid/2
	]).

	% new_iri/2 tests

	test(rdf_literal_text_null_roundtrip, true(Codes == [0, 0xE9])) :-
		rdf(codes)::new_lang_literal([0, 0xE9], en, Literal),
		rdf(codes)::is_term(Literal),
		rdf(codes)::lexical_form(Literal, Codes).

	test(rdf_literal_text_codes_normalized, true(Codes == [0])) :-
		rdf(codes)::new_dir_lang_literal([0], en, ltr, Literal),
		rdf(codes)::is_term(Literal),
		rdf(codes)::lexical_form(Literal, Codes).

	test(rdf_literal_text_codes_typed_value, true(Canonical == [0'1])) :-
		rdf(codes)::new_literal([0'0, 0'1], 'http://www.w3.org/2001/XMLSchema#integer', Literal),
		rdf(codes)::well_typed_literal(Literal),
		rdf(codes)::canonical_literal(Literal, literal(Canonical, _)).

	test(rdf_literal_text_chars, true(Lexical == [a, b])) :-
		rdf(chars)::new_literal([a, b], Literal),
		rdf(chars)::lexical_form(Literal, Lexical).

	test(rdf_literal_text_representation_rejected, fail) :-
		rdf(codes)::is_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#string')).

	test(rdf_literal_text_codes_invalid_scalar, error(type_error(codes, [0xD800]))) :-
		rdf(codes)::new_literal([0xD800], _).

	test(rdf_literal_text_invalid_representation, error(domain_error(text_representation, invalid))) :-
		rdf(invalid)::new_literal(abc, _).

	test(rdf_literal_text_unbound_representation, error(instantiation_error)) :-
		rdf(_)::new_literal(abc, _).

	test(rdf_literal_text_codes_order, true(Order == (<))) :-
		rdf(codes)::compare_terms(Order, lang_literal([0, 0xE9], en), lang_literal([0xE9], en)).

	test(rdf_literal_text_codes_nested_triple, true) :-
		rdf(codes)::new_triple_term(iri('http://e/s'), iri('http://e/p'), lang_literal([0], en), Triple),
		rdf(codes)::is_triple_term(Triple),
		\+ rdf::is_triple_term(Triple).

	test(rdf_literal_text_chars_canonical, true(Canonical == ['1'])) :-
		rdf(chars)::new_literal(['0', '1'], 'http://www.w3.org/2001/XMLSchema#integer', Literal),
		rdf(chars)::canonical_literal(Literal, literal(Canonical, _)).

	test(rdf_literal_text_codes_type, true) :-
		type::valid(rdf_term(codes), lang_literal([0, 0xE9], en)).

	test(rdf_literal_text_codes_type_rejects_atom, fail) :-
		type::valid(rdf_literal(codes), lang_literal(abc, en)).

	test(rdf_literal_text_codes_arbitrary, true) :-
		type::arbitrary(rdf_literal(codes), Literal),
		rdf(codes)::is_literal(Literal).

	test(rdf_term_codes_arbitrary, true) :-
		type::arbitrary(rdf_dir_lang_literal(codes), Directional),
		type::valid(rdf_dir_lang_literal(codes), Directional),
		type::arbitrary(rdf_triple_term(codes), TripleTerm),
		type::valid(rdf_triple_term(codes), TripleTerm),
		type::arbitrary(rdf_term(codes), Term),
		type::valid(rdf_term(codes), Term),
		type::arbitrary(rdf_triple(codes), Triple),
		type::valid(rdf_triple(codes), Triple),
		type::arbitrary(rdf_quad(codes), Quad),
		type::valid(rdf_quad(codes), Quad).

	test(rdf_literal_text_rejects_non_scalar, fail) :-
		rdf_text(codes)::from_codes([0xD800], _).

	test(rdf_text_chars_from_empty_codes, deterministic(Chars == [])) :-
		rdf_text(chars)::from_codes([], Chars).

	test(rdf_text_chars_from_codes, deterministic(Chars == [a, b])) :-
		rdf_text(chars)::from_codes([0'a, 0'b], Chars).

	test(rdf_new_iri_2_01, deterministic(Term == iri('http://example.org/a'))) :-
		rdf::new_iri('http://example.org/a', Term).

	test(rdf_new_iri_2_02, deterministic(Term == iri('urn:isbn:0451450523'))) :-
		rdf::new_iri('urn:isbn:0451450523', Term).

	test(rdf_unicode_iri_and_datatype, deterministic) :-
		Codes = [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0x1F47E],
		rdf_text(codes)::to_native_codes(Codes, NativeCodes),
		atom_codes(IRI, NativeCodes),
		rdf::new_iri(IRI, Term),
		rdf::valid_term(Term),
		rdf::new_literal(value, IRI, Literal),
		rdf::valid_term(Literal).

	test(rdf_unicode_blank_node_label, deterministic) :-
		rdf_text(codes)::to_native_codes([0x72D0], NativeCodes),
		atom_codes(Label, NativeCodes),
		rdf::new_bnode(Label, Term),
		rdf::valid_term(Term).

	test(rdf_new_iri_2_03, error(instantiation_error)) :-
		rdf::new_iri(_, _).

	test(rdf_new_iri_2_04, error(type_error(atom, 1))) :-
		rdf::new_iri(1, _).

	test(rdf_new_iri_2_05, error(type_error(atom, f(a)))) :-
		rdf::new_iri(f(a), _).

	test(rdf_new_iri_2_06, error(domain_error(iri, 'not an iri'))) :-
		rdf::new_iri('not an iri', _).

	test(rdf_new_iri_2_07, error(domain_error(iri, 'a/b'))) :-
		rdf::new_iri('a/b', _).

	test(rdf_new_iri_2_08, error(domain_error(iri, ''))) :-
		rdf::new_iri('', _).

	% new_bnode/2 tests

	test(rdf_new_bnode_2_01, deterministic(Term == bnode(b1))) :-
		rdf::new_bnode(b1, Term).

	test(rdf_new_bnode_2_02, deterministic(Term == bnode('1a'))) :-
		rdf::new_bnode('1a', Term).

	test(rdf_new_bnode_2_03, deterministic(Term == bnode('a.b-c_d'))) :-
		rdf::new_bnode('a.b-c_d', Term).

	test(rdf_new_bnode_2_04, deterministic(Term == bnode('_x'))) :-
		rdf::new_bnode('_x', Term).

	test(rdf_new_bnode_2_06, error(instantiation_error)) :-
		rdf::new_bnode(_, _).

	test(rdf_new_bnode_2_07, error(type_error(atom, 1))) :-
		rdf::new_bnode(1, _).

	test(rdf_new_bnode_2_08, error(domain_error(bnode_label, ''))) :-
		rdf::new_bnode('', _).

	test(rdf_new_bnode_2_09, error(domain_error(bnode_label, 'a.'))) :-
		rdf::new_bnode('a.', _).

	test(rdf_new_bnode_2_10, error(domain_error(bnode_label, '.a'))) :-
		rdf::new_bnode('.a', _).

	test(rdf_new_bnode_2_11, error(domain_error(bnode_label, '-a'))) :-
		rdf::new_bnode('-a', _).

	test(rdf_new_bnode_2_12, error(domain_error(bnode_label, 'a b'))) :-
		rdf::new_bnode('a b', _).

	test(rdf_new_bnode_2_13, error(domain_error(bnode_label, 'a:b'))) :-
		rdf::new_bnode('a:b', _).

	% new_literal/2-3 tests

	test(rdf_new_literal_2_01, deterministic(Term == literal(abc, 'http://www.w3.org/2001/XMLSchema#string'))) :-
		rdf::new_literal(abc, Term).

	test(rdf_new_literal_2_02, deterministic(Term == literal('', 'http://www.w3.org/2001/XMLSchema#string'))) :-
		rdf::new_literal('', Term).

	test(rdf_new_literal_2_03, error(instantiation_error)) :-
		rdf::new_literal(_, _).

	test(rdf_new_literal_2_04, error(type_error(atom, 1))) :-
		rdf::new_literal(1, _).

	test(rdf_new_literal_3_01, deterministic(Term == literal('12', 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		rdf::new_literal('12', 'http://www.w3.org/2001/XMLSchema#integer', Term).

	test(rdf_new_literal_3_02, deterministic(Term == literal(abc, 'http://example.org/datatype'))) :-
		rdf::new_literal(abc, 'http://example.org/datatype', Term).

	test(rdf_new_literal_3_03, deterministic(Term == literal(abc, 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		rdf::new_literal(abc, 'http://www.w3.org/2001/XMLSchema#integer', Term).

	test(rdf_new_literal_3_04, error(instantiation_error)) :-
		rdf::new_literal(_, 'http://example.org/datatype', _).

	test(rdf_new_literal_3_05, error(instantiation_error)) :-
		rdf::new_literal(abc, _, _).

	test(rdf_new_literal_3_06, error(type_error(atom, 1))) :-
		rdf::new_literal(1, _, _).

	test(rdf_new_literal_3_07, error(type_error(atom, 1))) :-
		rdf::new_literal(1, 'http://example.org/datatype', _).

	test(rdf_new_literal_3_08, error(type_error(atom, 1))) :-
		rdf::new_literal(abc, 1, _).

	test(rdf_new_literal_3_09, error(domain_error(iri, datatype))) :-
		rdf::new_literal(abc, datatype, _).

	test(rdf_new_literal_3_10, error(domain_error(literal_datatype, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString'))) :-
		rdf::new_literal(abc, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString', _).

	test(rdf_new_literal_3_11, error(domain_error(literal_datatype, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString'))) :-
		rdf::new_literal(abc, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString', _).

	% new_lang_literal/3 tests

	test(rdf_new_lang_literal_3_01, deterministic(Term == lang_literal(chat, 'fr-ca'))) :-
		rdf::new_lang_literal(chat, 'FR-ca', Term).

	test(rdf_new_lang_literal_3_02, deterministic(Term == lang_literal(hello, en))) :-
		rdf::new_lang_literal(hello, en, Term).

	test(rdf_new_lang_literal_3_03, deterministic(Term == lang_literal('', 'zh-hant-tw'))) :-
		rdf::new_lang_literal('', 'zh-Hant-TW', Term).

	test(rdf_new_lang_literal_3_04, deterministic(Term == lang_literal(x, 'en-1'))) :-
		rdf::new_lang_literal(x, 'en-1', Term).

	test(rdf_new_lang_literal_3_05, error(instantiation_error)) :-
		rdf::new_lang_literal(_, en, _).

	test(rdf_new_lang_literal_3_06, error(instantiation_error)) :-
		rdf::new_lang_literal(abc, _, _).

	test(rdf_new_lang_literal_3_07, error(type_error(atom, 1))) :-
		rdf::new_lang_literal(1, en, _).

	test(rdf_new_lang_literal_3_08, error(type_error(atom, 1))) :-
		rdf::new_lang_literal(abc, 1, _).

	test(rdf_new_lang_literal_3_09, error(domain_error(language_tag, ''))) :-
		rdf::new_lang_literal(abc, '', _).

	test(rdf_new_lang_literal_3_10, error(domain_error(language_tag, 'en_US'))) :-
		rdf::new_lang_literal(abc, 'en_US', _).

	test(rdf_new_lang_literal_3_11, error(domain_error(language_tag, '1'))) :-
		rdf::new_lang_literal(abc, '1', _).

	test(rdf_new_lang_literal_3_12, error(domain_error(language_tag, 'en-'))) :-
		rdf::new_lang_literal(abc, 'en-', _).

	test(rdf_new_lang_literal_3_13, error(domain_error(language_tag, '-en'))) :-
		rdf::new_lang_literal(abc, '-en', _).

	test(rdf_new_lang_literal_3_14, error(domain_error(language_tag, 'en--us'))) :-
		rdf::new_lang_literal(abc, 'en--us', _).

	test(rdf_new_lang_literal_3_15, error(domain_error(language_tag, 'e1'))) :-
		rdf::new_lang_literal(abc, 'e1', _).

	test(rdf_new_lang_literal_3_16, error(domain_error(language_tag, cantbethislong))) :-
		rdf::new_lang_literal(abc, cantbethislong, _).

	test(rdf_new_lang_literal_3_17, error(domain_error(language_tag, 'en-abcdefghi'))) :-
		rdf::new_lang_literal(abc, 'en-abcdefghi', _).

	test(rdf_new_lang_literal_3_18, error(domain_error(language_tag, a))) :-
		rdf::new_lang_literal(abc, a, _).

	test(rdf_new_lang_literal_3_19, deterministic(Literal == lang_literal(abc, 'abcdefgh-a1b2c3d4'))) :-
		rdf::new_lang_literal(abc, 'ABCDEFGH-a1B2c3D4', Literal).

	test(rdf_new_lang_literal_3_20, deterministic(Literal == lang_literal(abc, 'x-private'))) :-
		rdf::new_lang_literal(abc, 'x-Private', Literal).

	% new_dir_lang_literal/4 tests

	test(rdf_new_dir_lang_literal_4_01, deterministic(Term == dir_lang_literal(salam, ar, rtl))) :-
		rdf::new_dir_lang_literal(salam, 'AR', rtl, Term).

	test(rdf_new_dir_lang_literal_4_02, deterministic(Term == dir_lang_literal(hello, 'en-us', ltr))) :-
		rdf::new_dir_lang_literal(hello, 'en-US', ltr, Term).

	test(rdf_new_dir_lang_literal_4_03, error(instantiation_error)) :-
		rdf::new_dir_lang_literal(hello, en, _, _).

	test(rdf_new_dir_lang_literal_4_04, error(type_error(atom, 1))) :-
		rdf::new_dir_lang_literal(1, _, ltr, _).

	test(rdf_new_dir_lang_literal_4_05, error(type_error(atom, 1))) :-
		rdf::new_dir_lang_literal(hello, en, 1, _).

	test(rdf_new_dir_lang_literal_4_06, error(domain_error(base_direction, up))) :-
		rdf::new_dir_lang_literal(hello, en, up, _).

	test(rdf_new_dir_lang_literal_4_07, error(domain_error(language_tag, 'en_US'))) :-
		rdf::new_dir_lang_literal(hello, 'en_US', ltr, _).

	% new_triple_term/4 tests

	test(rdf_new_triple_term_4_01, deterministic(Term == triple_term(iri('http://example.org/s'), iri('http://example.org/p'), literal(a, 'http://www.w3.org/2001/XMLSchema#string')))) :-
		rdf::new_triple_term(iri('http://example.org/s'), iri('http://example.org/p'), literal(a, 'http://www.w3.org/2001/XMLSchema#string'), Term).

	test(rdf_new_triple_term_4_02, deterministic) :-
		rdf::new_triple_term(bnode(b), iri('http://example.org/p'), triple_term(bnode(c), iri('http://example.org/p'), iri('http://example.org/o')), _).

	test(rdf_new_triple_term_4_03, error(instantiation_error)) :-
		rdf::new_triple_term(iri('http://example.org/s'), iri('http://example.org/p'), _, _).

	test(rdf_new_triple_term_4_04, error(domain_error(rdf_triple, t(lang_literal(a, en), iri('http://example.org/p'), iri('http://example.org/o'))))) :-
		rdf::new_triple_term(lang_literal(a, en), iri('http://example.org/p'), iri('http://example.org/o'), _).

	test(rdf_new_triple_term_4_05, error(domain_error(rdf_triple, t(iri('http://example.org/s'), bnode(p), iri('http://example.org/o'))))) :-
		rdf::new_triple_term(iri('http://example.org/s'), bnode(p), iri('http://example.org/o'), _).

	% type-checking predicates tests

	test(rdf_is_iri_1_01, deterministic) :-
		rdf::is_iri(iri('http://example.org/a')).

	test(rdf_is_iri_1_02, false) :-
		rdf::is_iri(iri(1)).

	test(rdf_is_iri_1_03, false) :-
		rdf::is_iri(_).

	test(rdf_is_iri_1_04, false) :-
		rdf::is_iri(iri(_)).

	test(rdf_is_iri_1_05, false) :-
		rdf::is_iri(bnode(a)).

	test(rdf_is_bnode_1_01, deterministic) :-
		rdf::is_bnode(bnode(a)).

	test(rdf_is_bnode_1_02, false) :-
		rdf::is_bnode(bnode(_)).

	test(rdf_is_bnode_1_03, false) :-
		rdf::is_bnode(iri(a)).

	test(rdf_is_literal_1_01, deterministic) :-
		rdf::is_literal(literal(a, 'http://www.w3.org/2001/XMLSchema#string')).

	test(rdf_is_literal_1_02, deterministic) :-
		rdf::is_literal(lang_literal(a, en)).

	test(rdf_is_literal_1_03, deterministic) :-
		rdf::is_literal(dir_lang_literal(a, en, ltr)).

	test(rdf_is_literal_1_04, false) :-
		rdf::is_literal(dir_lang_literal(a, en, up)).

	test(rdf_is_literal_1_05, false) :-
		rdf::is_literal(literal(a, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString')).

	test(rdf_is_literal_1_06, false) :-
		rdf::is_literal(literal(a, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString')).

	test(rdf_is_literal_1_07, false) :-
		rdf::is_literal(literal(1, 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_is_literal_1_08, false) :-
		rdf::is_literal(literal(_, _)).

	test(rdf_is_literal_1_09, false) :-
		rdf::is_literal(iri(a)).

	test(rdf_is_literal_1_10, false) :-
		rdf::is_literal(_).

	test(rdf_is_triple_term_1_01, deterministic) :-
		rdf::is_triple_term(triple_term(iri(s), iri(p), iri(o))).

	test(rdf_is_triple_term_1_02, false) :-
		rdf::is_triple_term(triple_term(lang_literal(a, en), iri(p), iri(o))).

	test(rdf_is_triple_term_1_03, false) :-
		rdf::is_triple_term(t(iri(s), iri(p), iri(o))).

	test(rdf_is_term_1_01, all(rdf::is_term(Term))) :-
		member(Term, [iri(a), bnode(b), literal(c, d), lang_literal(c, en), dir_lang_literal(c, en, rtl), triple_term(iri(s), iri(p), iri(o))]).

	test(rdf_is_term_1_02, false) :-
		rdf::is_term(foo).

	test(rdf_is_term_1_03, false) :-
		rdf::is_term(t(iri(s), iri(p), iri(o))).

	test(rdf_is_term_1_04, false) :-
		rdf::is_term(_).

	test(rdf_is_term_1_05, false) :-
		rdf::is_term(triple_term(iri(s), iri(p), _)).

	test(rdf_is_term_1_06, false) :-
		rdf::is_term(triple_term(literal(a, b), iri(p), iri(o))).

	test(rdf_well_typed_literal_1_01, deterministic) :-
		rdf::well_typed_literal(literal('12', 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_well_typed_literal_1_02, false) :-
		rdf::well_typed_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_well_typed_literal_1_03, deterministic) :-
		rdf::well_typed_literal(literal('1.5', 'http://www.w3.org/2001/XMLSchema#decimal')).

	test(rdf_well_typed_literal_1_04, false) :-
		rdf::well_typed_literal(literal('2021-02-29', 'http://www.w3.org/2001/XMLSchema#date')).

	test(rdf_well_typed_literal_1_05, deterministic) :-
		rdf::well_typed_literal(literal(abc, 'http://example.org/datatype')).

	test(rdf_well_typed_literal_1_06, deterministic) :-
		rdf::well_typed_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#NCName')).

	test(rdf_well_typed_literal_1_07, deterministic) :-
		rdf::well_typed_literal(lang_literal(abc, en)).

	test(rdf_well_typed_literal_1_08, deterministic) :-
		rdf::well_typed_literal(dir_lang_literal(abc, en, ltr)).

	test(rdf_well_typed_literal_1_09, deterministic) :-
		rdf::well_typed_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#string')).

	test(rdf_well_typed_literal_1_10, false) :-
		rdf::well_typed_literal(iri(a)).

	% triple and quad well-formedness tests

	test(rdf_well_formed_triple_1_01, deterministic) :-
		rdf::well_formed_triple(t(iri(s), iri(p), iri(o))).

	test(rdf_well_formed_triple_1_02, deterministic) :-
		rdf::well_formed_triple(t(bnode(s), iri(p), literal(o, d))).

	test(rdf_well_formed_triple_1_03, deterministic) :-
		rdf::well_formed_triple(t(iri(s), iri(p), triple_term(bnode(a), iri(p), lang_literal(o, en)))).

	test(rdf_well_formed_triple_1_04, false) :-
		rdf::well_formed_triple(t(literal(s, d), iri(p), iri(o))).

	test(rdf_well_formed_triple_1_05, false) :-
		rdf::well_formed_triple(t(lang_literal(s, en), iri(p), iri(o))).

	test(rdf_well_formed_triple_1_06, false) :-
		rdf::well_formed_triple(t(triple_term(iri(a), iri(p), iri(o)), iri(p), iri(o))).

	test(rdf_well_formed_triple_1_07, false) :-
		rdf::well_formed_triple(t(iri(s), literal(p, d), iri(o))).

	test(rdf_well_formed_triple_1_08, false) :-
		rdf::well_formed_triple(t(iri(s), bnode(p), iri(o))).

	test(rdf_well_formed_triple_1_09, false) :-
		rdf::well_formed_triple(t(iri(s), iri(p), foo)).

	test(rdf_well_formed_triple_1_10, false) :-
		rdf::well_formed_triple(t(iri(s), iri(p), triple_term(literal(a, d), iri(p), iri(o)))).

	test(rdf_well_formed_triple_1_11, false) :-
		rdf::well_formed_triple(t(iri(s), iri(p), _)).

	test(rdf_well_formed_triple_1_12, false) :-
		rdf::well_formed_triple(_).

	test(rdf_well_formed_triple_1_13, false) :-
		rdf::well_formed_triple(q(iri(s), iri(p), iri(o), default)).

	test(rdf_well_formed_quad_1_01, deterministic) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), default)).

	test(rdf_well_formed_quad_1_02, deterministic) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), iri(g))).

	test(rdf_well_formed_quad_1_03, deterministic) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), bnode(g))).

	test(rdf_well_formed_quad_1_04, false) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), literal(g, d))).

	test(rdf_well_formed_quad_1_05, false) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), other)).

	test(rdf_well_formed_quad_1_06, false) :-
		rdf::well_formed_quad(q(literal(s, d), iri(p), iri(o), default)).

	test(rdf_well_formed_quad_1_07, false) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), _)).

	test(rdf_well_formed_quad_1_08, false) :-
		rdf::well_formed_quad(t(iri(s), iri(p), iri(o))).

	% valid_term/1, valid_triple/1, and valid_quad/1 tests

	test(rdf_valid_term_1_01, deterministic) :-
		rdf::valid_term(iri('http://example.org/a')).

	test(rdf_valid_term_1_02, false) :-
		rdf::valid_term(iri('http://example.org/a b')).

	test(rdf_valid_term_1_03, false) :-
		rdf::valid_term(iri(relative)).

	test(rdf_valid_term_1_04, deterministic) :-
		rdf::valid_term(bnode(b1)).

	test(rdf_valid_term_1_05, false) :-
		rdf::valid_term(bnode('b 1')).

	test(rdf_valid_term_1_06, false) :-
		rdf::valid_term(bnode('1.')).

	test(rdf_valid_term_1_07, deterministic) :-
		rdf::valid_term(literal('1', 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_valid_term_1_08, false) :-
		rdf::valid_term(literal(a, 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_valid_term_1_09, deterministic) :-
		rdf::valid_term(literal(a, 'http://example.org/datatype')).

	test(rdf_valid_term_1_10, false) :-
		rdf::valid_term(literal(a, 'not an iri')).

	test(rdf_valid_term_1_11, false) :-
		rdf::valid_term(literal(a, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString')).

	test(rdf_valid_term_1_12, deterministic) :-
		rdf::valid_term(lang_literal(hello, 'en-us')).

	test(rdf_valid_term_1_13, false) :-
		rdf::valid_term(lang_literal(hello, 'en-US')).

	test(rdf_valid_term_1_14, false) :-
		rdf::valid_term(lang_literal(hello, 'e n')).

	test(rdf_valid_term_1_15, deterministic) :-
		rdf::valid_term(dir_lang_literal(hello, ar, rtl)).

	test(rdf_valid_term_1_16, false) :-
		rdf::valid_term(dir_lang_literal(hello, ar, up)).

	test(rdf_valid_term_1_17, deterministic) :-
		rdf::valid_term(triple_term(iri('http://example.org/s'), iri('http://example.org/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))).

	test(rdf_valid_term_1_18, false) :-
		rdf::valid_term(triple_term(iri('http://example.org/s'), iri('http://example.org/p'), iri(relative))).

	test(rdf_valid_term_1_19, false) :-
		rdf::valid_term(_).

	test(rdf_valid_term_1_20, false) :-
		rdf::valid_term(foo).

	test(rdf_valid_term_1_21, false) :-
		rdf::valid_term(iri(_)).

	test(rdf_valid_triple_1_01, deterministic) :-
		rdf::valid_triple(t(iri('http://example.org/s'), iri('http://example.org/p'), lang_literal(a, en))).

	test(rdf_valid_triple_1_02, false) :-
		rdf::valid_triple(t(iri('http://example.org/s'), iri('http://example.org/p p'), lang_literal(a, en))).

	test(rdf_valid_triple_1_03, false) :-
		rdf::valid_triple(t(literal(a, 'http://example.org/d'), iri('http://example.org/p'), lang_literal(a, en))).

	test(rdf_valid_triple_1_04, false) :-
		rdf::valid_triple(t(bnode('b 1'), iri('http://example.org/p'), lang_literal(a, en))).

	test(rdf_valid_triple_1_05, false) :-
		rdf::valid_triple(t(iri('http://example.org/s'), iri('http://example.org/p'), literal(a, 'http://www.w3.org/2001/XMLSchema#date'))).

	test(rdf_valid_quad_1_01, deterministic) :-
		rdf::valid_quad(q(iri('http://example.org/s'), iri('http://example.org/p'), bnode(b), default)).

	test(rdf_valid_quad_1_02, deterministic) :-
		rdf::valid_quad(q(iri('http://example.org/s'), iri('http://example.org/p'), bnode(b), iri('http://example.org/g'))).

	test(rdf_valid_quad_1_03, deterministic) :-
		rdf::valid_quad(q(iri('http://example.org/s'), iri('http://example.org/p'), bnode(b), bnode(g))).

	test(rdf_valid_quad_1_04, false) :-
		rdf::valid_quad(q(iri('http://example.org/s'), iri('http://example.org/p'), bnode(b), iri('g g'))).

	test(rdf_valid_quad_1_05, false) :-
		rdf::valid_quad(q(iri('http://example.org/s'), iri('http://example.org/p'), bnode('b b'), default)).

	% accessor tests

	test(rdf_term_type_2_01, deterministic) :-
		forall(
			member(Term-Type, [iri(a)-iri, bnode(b)-bnode, literal(c, d)-literal, lang_literal(c, en)-literal, dir_lang_literal(c, en, ltr)-literal, triple_term(iri(s), iri(p), iri(o))-triple_term]),
			(rdf::term_type(Term, Type0), Type0 == Type)
		).

	test(rdf_term_type_2_02, false) :-
		rdf::term_type(foo, _).

	test(rdf_term_type_2_03, false) :-
		rdf::term_type(_, _).

	test(rdf_lexical_form_2_01, deterministic(Lexical == abc)) :-
		rdf::lexical_form(literal(abc, 'http://www.w3.org/2001/XMLSchema#string'), Lexical).

	test(rdf_lexical_form_2_02, deterministic(Lexical == abc)) :-
		rdf::lexical_form(lang_literal(abc, en), Lexical).

	test(rdf_lexical_form_2_03, deterministic(Lexical == abc)) :-
		rdf::lexical_form(dir_lang_literal(abc, en, ltr), Lexical).

	test(rdf_lexical_form_2_04, false) :-
		rdf::lexical_form(iri(abc), _).

	test(rdf_lexical_form_2_05, false) :-
		rdf::lexical_form(_, _).

	test(rdf_datatype_2_01, deterministic(Datatype == 'http://www.w3.org/2001/XMLSchema#integer')) :-
		rdf::datatype(literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), Datatype).

	test(rdf_datatype_2_02, deterministic(Datatype == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString')) :-
		rdf::datatype(lang_literal(abc, en), Datatype).

	test(rdf_datatype_2_03, deterministic(Datatype == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString')) :-
		rdf::datatype(dir_lang_literal(abc, en, ltr), Datatype).

	test(rdf_datatype_2_04, false) :-
		rdf::datatype(iri(a), _).

	test(rdf_language_tag_2_01, deterministic(Tag == en)) :-
		rdf::language_tag(lang_literal(abc, en), Tag).

	test(rdf_language_tag_2_02, deterministic(Tag == 'pt-br')) :-
		rdf::language_tag(dir_lang_literal(abc, 'pt-br', rtl), Tag).

	test(rdf_language_tag_2_03, false) :-
		rdf::language_tag(literal(abc, d), _).

	test(rdf_base_direction_2_01, deterministic(Direction == rtl)) :-
		rdf::base_direction(dir_lang_literal(abc, ar, rtl), Direction).

	test(rdf_base_direction_2_02, false) :-
		rdf::base_direction(lang_literal(abc, en), _).

	% compare_terms/3 tests

	test(rdf_compare_terms_3_01, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, bnode(z), iri(a)).

	test(rdf_compare_terms_3_02, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, iri(z), literal(a, b)).

	test(rdf_compare_terms_3_03, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, literal(z, b), triple_term(iri(s), iri(p), iri(o))).

	test(rdf_compare_terms_3_04, deterministic(Order == (>))) :-
		rdf::compare_terms(Order, triple_term(iri(s), iri(p), iri(o)), bnode(a)).

	test(rdf_compare_terms_3_05, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, iri(a), iri(b)).

	test(rdf_compare_terms_3_06, deterministic(Order == (=))) :-
		rdf::compare_terms(Order, iri(a), iri(a)).

	test(rdf_compare_terms_3_07, deterministic(Order == (>))) :-
		rdf::compare_terms(Order, bnode(b), bnode(a)).

	test(rdf_compare_terms_3_08, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, literal(a, z), literal(b, a)).

	test(rdf_compare_terms_3_09, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, literal(a, a), literal(a, b)).

	test(rdf_compare_terms_3_10, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, literal(a, z), lang_literal(a, en)).

	test(rdf_compare_terms_3_11, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, lang_literal(a, en), dir_lang_literal(a, en, ltr)).

	test(rdf_compare_terms_3_12, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, dir_lang_literal(a, en, ltr), dir_lang_literal(a, en, rtl)).

	test(rdf_compare_terms_3_13, deterministic(Order == (=))) :-
		rdf::compare_terms(Order, lang_literal(a, en), lang_literal(a, en)).

	test(rdf_compare_terms_3_14, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, triple_term(iri(a), iri(p), iri(o)), triple_term(iri(b), iri(a), iri(a))).

	test(rdf_compare_terms_3_15, deterministic(Order == (>))) :-
		rdf::compare_terms(Order, triple_term(iri(a), iri(q), iri(o)), triple_term(iri(a), iri(p), iri(z))).

	test(rdf_compare_terms_3_16, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, triple_term(iri(a), iri(p), iri(o)), triple_term(iri(a), iri(p), literal(o, d))).

	test(rdf_compare_terms_3_17, deterministic(Order == (=))) :-
		rdf::compare_terms(Order, triple_term(iri(a), iri(p), iri(o)), triple_term(iri(a), iri(p), iri(o))).

	test(rdf_compare_terms_3_18, false) :-
		rdf::compare_terms(_, foo, iri(a)).

	test(rdf_compare_terms_3_19, false) :-
		rdf::compare_terms(_, iri(a), _).

	test(rdf_compare_terms_3_20, false) :-
		rdf::compare_terms((>), iri(a), iri(b)).

	test(rdf_compare_terms_3_21, deterministic) :-
		rdf::compare_terms((<), iri(a), iri(b)).

	test(rdf_compare_terms_3_22, deterministic) :-
		Terms = [literal(b, d), iri(b), triple_term(iri(s), iri(p), iri(o)), bnode(b), lang_literal(a, en), iri(a), bnode(a)],
		findall(
			Term,
			(	member(Term, Terms),
				\+ (member(Other, Terms), rdf::compare_terms((<), Other, Term))
			),
			[First]
		),
		First == bnode(a).

	% rdf_version/2 tests

	test(rdf_version_2_01, deterministic(Version == '1.1')) :-
		rdf::rdf_version(t(iri(s), iri(p), lang_literal(o, en)), Version).

	test(rdf_version_2_02, deterministic(Version == '1.2')) :-
		rdf::rdf_version(t(iri(s), iri(p), triple_term(iri(a), iri(p), iri(o))), Version).

	test(rdf_version_2_03, deterministic(Version == '1.2')) :-
		rdf::rdf_version(t(iri(s), iri(p), dir_lang_literal(o, en, ltr)), Version).

	test(rdf_version_2_04, deterministic(Version == '1.2')) :-
		rdf::rdf_version(q(iri(s), iri(p), triple_term(iri(a), iri(p), triple_term(iri(a), iri(p), iri(o))), iri(g)), Version).

	test(rdf_version_2_05, deterministic(Version == '1.1')) :-
		rdf::rdf_version(iri(a), Version).

	test(rdf_version_2_06, deterministic(Version == '1.2')) :-
		rdf::rdf_version(dir_lang_literal(o, en, rtl), Version).

	% vocabulary tests

	test(rdf_vocabulary_1_01, deterministic(Namespace == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#')) :-
		rdf_vocabulary::namespace(Namespace).

	test(rdf_vocabulary_1_02, deterministic(Prefix == rdf)) :-
		rdf_vocabulary::prefix(Prefix).

	test(rdf_vocabulary_1_03, deterministic(IRI == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#type')) :-
		rdf_vocabulary::iri(type, IRI).

	test(rdf_vocabulary_1_04, deterministic(LocalName == nil)) :-
		rdf_vocabulary::iri(LocalName, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#nil').

	test(rdf_vocabulary_container_membership_property_2_01, deterministic(IRI == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#_1')) :-
		rdf_vocabulary::container_membership_property(1, IRI).

	test(rdf_vocabulary_container_membership_property_2_02, deterministic(Index == 12)) :-
		rdf_vocabulary::container_membership_property(Index, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#_12').

	test(rdf_vocabulary_container_membership_property_2_03, false) :-
		rdf_vocabulary::container_membership_property(_, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#_01').

	test(rdf_vocabulary_container_membership_property_2_04, false) :-
		rdf_vocabulary::container_membership_property(_, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#_0').

	test(rdf_vocabulary_container_membership_property_2_05, false) :-
		rdf_vocabulary::container_membership_property(_, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#_1a').

	test(rdf_vocabulary_container_membership_property_2_06, error(domain_error(positive_integer, 0))) :-
		rdf_vocabulary::container_membership_property(0, _).

	test(rdf_vocabulary_container_membership_property_2_08, error(type_error(integer, f(x)))) :-
		rdf_vocabulary::container_membership_property(f(x), _).

	test(rdf_vocabulary_container_membership_property_2_09, error(type_error(integer, a))) :-
		rdf_vocabulary::container_membership_property(a, _).

	test(rdf_vocabulary_container_membership_property_2_10, error(type_error(atom, 1))) :-
		rdf_vocabulary::container_membership_property(_, 1).

	test(rdf_vocabulary_container_membership_property_2_11, error(type_error(atom, f(x)))) :-
		rdf_vocabulary::container_membership_property(1, f(x)).

	test(rdf_vocabulary_container_membership_property_2_07, error(instantiation_error)) :-
		rdf_vocabulary::container_membership_property(_, _).

	test(rdf_canonical_literal_2_01, deterministic(Canonical == literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		rdf::canonical_literal(literal('01', 'http://www.w3.org/2001/XMLSchema#integer'), Canonical).

	test(rdf_canonical_literal_2_02, deterministic(Canonical == literal('true', 'http://www.w3.org/2001/XMLSchema#boolean'))) :-
		rdf::canonical_literal(literal('1', 'http://www.w3.org/2001/XMLSchema#boolean'), Canonical).

	test(rdf_canonical_literal_2_03, false) :-
		rdf::canonical_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#integer'), _).

	test(rdf_canonical_literal_2_04, false) :-
		rdf::canonical_literal(literal(abc, 'http://example.org/datatype'), _).

	test(rdf_canonical_literal_2_05, false) :-
		rdf::canonical_literal(lang_literal(abc, en), _).

	test(rdf_canonical_literal_2_06, false) :-
		rdf::canonical_literal(iri('http://example.org/'), _).

	% same_value/2 tests

	test(rdf_same_value_2_01, deterministic) :-
		rdf::same_value(literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), literal('01', 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_same_value_2_02, deterministic) :-
		rdf::same_value(literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), literal('1.0', 'http://www.w3.org/2001/XMLSchema#decimal')).

	test(rdf_same_value_2_03, deterministic) :-
		rdf::same_value(literal('true', 'http://www.w3.org/2001/XMLSchema#boolean'), literal('1', 'http://www.w3.org/2001/XMLSchema#boolean')).

	test(rdf_same_value_2_04, deterministic) :-
		rdf::same_value(literal('2020-01-01T00:00:00Z', 'http://www.w3.org/2001/XMLSchema#dateTime'), literal('2019-12-31T19:00:00-05:00', 'http://www.w3.org/2001/XMLSchema#dateTime')).

	test(rdf_same_value_2_05, false) :-
		rdf::same_value(literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), literal('2', 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_same_value_2_06, false) :-
		rdf::same_value(literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), literal('1', 'http://www.w3.org/2001/XMLSchema#string')).

	% ill-typed literals and literals with other datatypes are only the same value when they are the same term
	test(rdf_same_value_2_07, deterministic) :-
		rdf::same_value(literal(a, 'http://www.w3.org/2001/XMLSchema#integer'), literal(a, 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_same_value_2_08, false) :-
		rdf::same_value(literal(a, 'http://www.w3.org/2001/XMLSchema#integer'), literal(b, 'http://www.w3.org/2001/XMLSchema#integer')).

	test(rdf_same_value_2_09, false) :-
		rdf::same_value(literal(a, 'http://example.org/dt'), literal(b, 'http://example.org/dt')).

	test(rdf_same_value_2_10, deterministic) :-
		rdf::same_value(lang_literal(a, en), lang_literal(a, en)).

	test(rdf_same_value_2_11, false) :-
		rdf::same_value(lang_literal(a, en), lang_literal(a, pt)).

	test(rdf_same_value_2_12, false) :-
		rdf::same_value(lang_literal(a, en), literal(a, 'http://www.w3.org/2001/XMLSchema#string')).

	test(rdf_same_value_2_13, false) :-
		rdf::same_value(iri('http://example.org/'), iri('http://example.org/')).

	test(rdf_same_value_2_14, deterministic) :-
		rdf::same_value(dir_lang_literal(a, ar, rtl), dir_lang_literal(a, ar, rtl)).

	test(rdf_vocabulary_1_05, deterministic(Term == iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'))) :-
		rdf_vocabulary::term(reifies, Term).

	test(rdf_vocabulary_1_06, deterministic(LocalName == first)) :-
		rdf_vocabulary::term(LocalName, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first')).

	test(rdf_vocabulary_1_07, false) :-
		rdf_vocabulary::iri(foo, _).

	test(rdf_vocabulary_1_08, false) :-
		rdf_vocabulary::iri(_, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#foo').

	test(rdf_vocabulary_1_09, false) :-
		rdf_vocabulary::iri(_, 'http://example.org/type').

	test(rdf_vocabulary_1_10, true(LocalNames == ['Alt', 'Bag', 'HTML', 'JSON', 'List', 'Property', 'Seq', 'Statement', 'XMLLiteral', dirLangString, first, langString, nil, object, predicate, reifies, rest, subject, type, value])) :-
		findall(LocalName, rdf_vocabulary::iri(LocalName, _), LocalNames).

	test(rdf_vocabulary_1_11, deterministic) :-
		forall(
			rdf_vocabulary::iri(LocalName, IRI),
			(	rdf_vocabulary::namespace(Namespace),
				atom_concat(Namespace, LocalName, IRI)
			)
		).

	test(rdf_vocabulary_1_12, deterministic) :-
		forall(
			rdf_vocabulary::iri(_, IRI),
			rdf::new_iri(IRI, _)
		).

	test(rdf_rdfs_vocabulary_1_01, deterministic(IRI == 'http://www.w3.org/2000/01/rdf-schema#subClassOf')) :-
		rdfs_vocabulary::iri(subClassOf, IRI).

	test(rdf_rdfs_vocabulary_1_02, deterministic(Prefix == rdfs)) :-
		rdfs_vocabulary::prefix(Prefix).

	test(rdf_rdfs_vocabulary_1_03, true(Count == 15)) :-
		findall(LocalName, rdfs_vocabulary::iri(LocalName, _), LocalNames),
		length(LocalNames, Count).

	test(rdf_rdfs_vocabulary_1_04, false) :-
		rdfs_vocabulary::iri(type, _).

	test(rdf_xsd_vocabulary_1_01, deterministic(IRI == 'http://www.w3.org/2001/XMLSchema#integer')) :-
		xsd_vocabulary::iri(integer, IRI).

	test(rdf_xsd_vocabulary_1_02, deterministic(Term == iri('http://www.w3.org/2001/XMLSchema#string'))) :-
		xsd_vocabulary::term(string, Term).

	test(rdf_xsd_vocabulary_1_03, deterministic(Prefix == xsd)) :-
		xsd_vocabulary::prefix(Prefix).

	test(rdf_xsd_vocabulary_1_04, deterministic) :-
		forall(
			xsd_datatypes(atom)::datatype_iri(Name, IRI),
			(	xsd_vocabulary::iri(Name, IRI0),
				IRI0 == IRI
			)
		).

	test(rdf_xsd_vocabulary_1_05, deterministic) :-
		forall(
			xsd_vocabulary::iri(_, IRI),
			rdf::new_iri(IRI, _)
		).

	test(rdf_owl_vocabulary_1_01, deterministic(IRI == 'http://www.w3.org/2002/07/owl#sameAs')) :-
		owl_vocabulary::iri(sameAs, IRI).

	test(rdf_owl_vocabulary_1_02, deterministic(Prefix == owl)) :-
		owl_vocabulary::prefix(Prefix).

	test(rdf_owl_vocabulary_1_03, deterministic(Term == iri('http://www.w3.org/2002/07/owl#Thing'))) :-
		owl_vocabulary::term('Thing', Term).

	test(rdf_owl_vocabulary_1_04, deterministic) :-
		forall(
			owl_vocabulary::iri(_, IRI),
			rdf::new_iri(IRI, _)
		).

	test(rdf_vocabularies_1_01, deterministic) :-
		forall(
			member(Vocabulary, [rdf_vocabulary, rdfs_vocabulary, xsd_vocabulary, owl_vocabulary]),
			(	findall(LocalName, Vocabulary::iri(LocalName, _), LocalNames),
				sort(LocalNames, SortedLocalNames),
				length(LocalNames, Length),
				length(SortedLocalNames, Length)
			)
		).

	% rdf_types tests

	test(rdf_types_1_01, deterministic) :-
		check(rdf_iri, iri('http://example.org/a')).

	test(rdf_types_1_01b, deterministic) :-
		forall(
			member(Type, [rdf_iri, rdf_bnode, rdf_literal, rdf_dir_lang_literal, rdf_triple_term, rdf_term, rdf_triple, rdf_quad]),
			(	type(Type),
				arbitrary(Type)
			)
		).

	test(rdf_types_1_02, ball(type_error(rdf_iri, foo))) :-
		check(rdf_iri, foo).

	test(rdf_types_1_03, ball(instantiation_error)) :-
		check(rdf_term, _).

	test(rdf_types_1_04, deterministic) :-
		forall(
			member(Type-Term, [
				rdf_iri-iri(a), rdf_bnode-bnode(b), rdf_literal-lang_literal(a, en), rdf_dir_lang_literal-dir_lang_literal(a, en, ltr),
				rdf_triple_term-triple_term(iri(s), iri(p), iri(o)), rdf_term-literal(a, b), rdf_triple-t(iri(s), iri(p), iri(o)),
				rdf_quad-q(iri(s), iri(p), iri(o), default)
			]),
			check(Type, Term)
		).

	test(rdf_types_1_05, ball(type_error(rdf_dir_lang_literal, lang_literal(a, en)))) :-
		check(rdf_dir_lang_literal, lang_literal(a, en)).

	test(rdf_types_1_06, ball(type_error(rdf_triple, t(literal(a, b), iri(p), iri(o))))) :-
		check(rdf_triple, t(literal(a, b), iri(p), iri(o))).

	test(rdf_types_1_07, deterministic) :-
		valid(rdf_quad, q(iri(s), iri(p), iri(o), bnode(g))).

	test(rdf_types_1_08, false) :-
		valid(rdf_quad, q(iri(s), iri(p), iri(o), foo)).

	test(rdf_types_1_09, deterministic) :-
		forall(
			member(Type, [rdf_iri, rdf_bnode, rdf_literal, rdf_dir_lang_literal, rdf_triple_term, rdf_term, rdf_triple, rdf_quad]),
			forall(
				between(1, 50, N),
				arbitrary_valid(N, Type)
			)
		).

	test(rdf_types_1_10, deterministic) :-
		forall(
			between(1, 50, N),
			(	arbitrary_version(N, rdf_triple, '1.1'),
				arbitrary_version(N, rdf_quad, '1.1')
			)
		).

	test(rdf_types_1_11, deterministic) :-
		forall(
			between(1, 50, N),
			(	arbitrary_version(N, rdf_triple_term, '1.2'),
				arbitrary_version(N, rdf_dir_lang_literal, '1.2')
			)
		).

	test(rdf_types_1_12, deterministic) :-
		forall(
			between(1, 50, N),
			arbitrary_well_typed(N)
		).

	% statements_to_facts/3 tests

	test(rdf_facts_statements_to_facts_3_01, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2'), default),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o3'), iri('http://e/g'))
		], Facts, []),
		Expected = [
			triple(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			triple(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2'))
		].

	test(rdf_facts_statements_to_facts_3_02, deterministic(Facts == [])) :-
		statements_to_facts([], Facts, []).

	test(rdf_facts_statements_to_facts_3_03, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o3'), iri('http://e/g'))
		], Facts, [shape(quad)]),
		Expected = [
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default),
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o3'), iri('http://e/g'))
		].

	test(rdf_facts_statements_to_facts_3_04, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o3'), iri('http://e/g')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o4'), bnode(g2))
		], Facts, [shape(triple), graph(iri('http://e/g'))]),
		Expected = [triple(iri('http://e/s'), iri('http://e/p'), iri('http://e/o3'))].

	test(rdf_facts_statements_to_facts_3_05, deterministic(Facts == Expected)) :-
		statements_to_facts([q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o4'), bnode(g2))], Facts, [graph(bnode(g2))]),
		Expected = [triple(iri('http://e/s'), iri('http://e/p'), iri('http://e/o4'))].

	test(rdf_facts_statements_to_facts_3_06, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], Facts, [functor(fact)]),
		Expected = [fact(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))].

	test(rdf_facts_statements_to_facts_3_07, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], Facts, [shape(quad), functor(fact)]),
		Expected = [fact(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)].

	test(rdf_facts_statements_to_facts_3_08, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s2'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/s1'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/s2'), iri('http://e/p'), iri('http://e/o')),
			q(iri('http://e/s1'), iri('http://e/p'), iri('http://e/o'), default)
		], Facts, []),
		Expected = [
			triple(iri('http://e/s1'), iri('http://e/p'), iri('http://e/o')),
			triple(iri('http://e/s2'), iri('http://e/p'), iri('http://e/o'))
		].

	% flat encoding

	test(rdf_facts_statements_to_facts_3_09, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], Facts, [terms(flat)]),
		Expected = [triple('<http://e/s>', '<http://e/p>', '<http://e/o>')].

	test(rdf_facts_statements_to_facts_3_10, deterministic(Facts == Expected)) :-
		statements_to_facts([t(bnode(b1), iri('http://e/p'), bnode(b2))], Facts, [terms(flat)]),
		Expected = [triple('_:b1', '<http://e/p>', '_:b2')].

	test(rdf_facts_statements_to_facts_3_11, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), literal(abc, 'http://www.w3.org/2001/XMLSchema#string'))], Facts, [terms(flat)]),
		Expected = [triple('<http://e/s>', '<http://e/p>', '"abc"')].

	test(rdf_facts_statements_to_facts_3_12, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))], Facts, [terms(flat)]),
		Expected = [triple('<http://e/s>', '<http://e/p>', '"1"^^<http://www.w3.org/2001/XMLSchema#integer>')].

	test(rdf_facts_statements_to_facts_3_13, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), lang_literal(hello, 'en-gb'))], Facts, [terms(flat)]),
		Expected = [triple('<http://e/s>', '<http://e/p>', '"hello"@en-gb')].

	test(rdf_facts_statements_to_facts_3_14, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(hello, ar, rtl))], Facts, [terms(flat)]),
		Expected = [triple('<http://e/s>', '<http://e/p>', '"hello"@ar--rtl')].

	test(rdf_facts_statements_to_facts_3_15, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), triple_term(bnode(x), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')))], Facts, [terms(flat)]),
		Expected = [triple('<http://e/s>', '<http://e/p>', '<<( _:x <http://e/p> "1"^^<http://www.w3.org/2001/XMLSchema#integer> )>>')].

	test(rdf_facts_statements_to_facts_3_16, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode(g2))
		], Facts, [shape(quad), terms(flat)]),
		Expected = [
			quad('<http://e/s>', '<http://e/p>', '<http://e/o>', '<http://e/g>'),
			quad('<http://e/s>', '<http://e/p>', '<http://e/o>', '_:g2'),
			quad('<http://e/s>', '<http://e/p>', '<http://e/o>', default)
		].

	% escape sequences in the flat encoding

	test(rdf_facts_statements_to_facts_3_17, deterministic(Codes == [0'", 0'a, 0'\\, 0'", 0'b, 0'"])) :-
		flat_object_codes(literal('a"b', 'http://www.w3.org/2001/XMLSchema#string'), Codes).

	test(rdf_facts_statements_to_facts_3_18, deterministic(Codes == [0'", 0'a, 0'\\, 0'\\, 0'b, 0'"])) :-
		flat_object_codes(literal('a\\b', 'http://www.w3.org/2001/XMLSchema#string'), Codes).

	test(rdf_facts_statements_to_facts_3_19, deterministic(Codes == [0'", 0'\\, 0'n, 0'\\, 0't, 0'\\, 0'r, 0'\\, 0'b, 0'\\, 0'f, 0'"])) :-
		atom_codes(Lexical, [0'\n, 0'\t, 0'\r, 0'\b, 0'\f]),
		flat_object_codes(literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'), Codes).

	test(rdf_facts_statements_to_facts_3_20, deterministic(Codes == [0'", 0'\\, 0'u, 0'0, 0'0, 0'0, 0'1, 0'\\, 0'u, 0'0, 0'0, 0'7, 0'F, 0'"])) :-
		atom_codes(Lexical, [1, 0x7F]),
		flat_object_codes(literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'), Codes).

	test(rdf_facts_statements_to_facts_3_21, deterministic(Codes == [0'<, 0'h, 0'\\, 0'u, 0'0, 0'0, 0'2, 0'0, 0'i, 0'>])) :-
		flat_object_codes(iri('h i'), Codes).

	test(rdf_facts_statements_to_facts_3_22, deterministic(Codes == [0'<, 0'\\, 0'u, 0'0, 0'0, 0'3, 0'C, 0'\\, 0'u, 0'0, 0'0, 0'5, 0'C, 0'>])) :-
		flat_object_codes(iri('<\\'), Codes).

	% reified triple terms

	test(rdf_facts_statements_to_facts_3_23, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))
		], Facts, [triple_terms(reified)]),
		Expected = [
			triple(iri('http://e/s'), iri('http://e/p'), '<<( <http://e/a> <http://e/b> <http://e/c> )>>'),
			triple_term('<<( <http://e/a> <http://e/b> <http://e/c> )>>', iri('http://e/a'), iri('http://e/b'), iri('http://e/c'))
		].

	test(rdf_facts_statements_to_facts_3_24, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), triple_term(bnode(x), iri('http://e/b'), iri('http://e/c'))))
		], Facts, [triple_terms(reified), terms(flat)]),
		Expected = [
			triple('<http://e/s>', '<http://e/p>', '<<( <http://e/a> <http://e/b> <<( _:x <http://e/b> <http://e/c> )>> )>>'),
			triple_term('<<( <http://e/a> <http://e/b> <<( _:x <http://e/b> <http://e/c> )>> )>>', '<http://e/a>', '<http://e/b>', '<<( _:x <http://e/b> <http://e/c> )>>'),
			triple_term('<<( _:x <http://e/b> <http://e/c> )>>', '_:x', '<http://e/b>', '<http://e/c>')
		].

	% equal triple terms share the identifier and the triple_term/4 fact
	test(rdf_facts_statements_to_facts_3_25, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s1'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c'))),
			t(iri('http://e/s2'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))
		], Facts, [triple_terms(reified)]),
		Expected = [
			triple(iri('http://e/s1'), iri('http://e/p'), '<<( <http://e/a> <http://e/b> <http://e/c> )>>'),
			triple(iri('http://e/s2'), iri('http://e/p'), '<<( <http://e/a> <http://e/b> <http://e/c> )>>'),
			triple_term('<<( <http://e/a> <http://e/b> <http://e/c> )>>', iri('http://e/a'), iri('http://e/b'), iri('http://e/c'))
		].

	test(rdf_facts_statements_to_facts_3_26, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))
		], Facts, [triple_terms(nested)]),
		Expected = [triple(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))].

	% graph facts

	test(rdf_facts_statements_to_facts_3_27, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2'), iri('http://e/g')),
			graph(bnode(empty)),
			graph(iri('http://e/g'))
		], Facts, [shape(quad), graph_facts(true)]),
		Expected = [
			graph(bnode(empty)),
			graph(iri('http://e/g')),
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default),
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g')),
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2'), iri('http://e/g'))
		].

	test(rdf_facts_statements_to_facts_3_28, deterministic(Facts == Expected)) :-
		statements_to_facts([
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g')),
			graph(bnode(empty))
		], Facts, [shape(quad), graph_facts(true), terms(flat)]),
		Expected = [
			graph('<http://e/g>'),
			graph('_:empty'),
			quad('<http://e/s>', '<http://e/p>', '<http://e/o>', '<http://e/g>')
		].

	% graph markers are ignored unless graph facts are requested and triple facts have no graph facts
	test(rdf_facts_statements_to_facts_3_29, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			graph(bnode(empty))
		], Facts, [shape(quad)]),
		Expected = [quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)].

	test(rdf_facts_statements_to_facts_3_30, deterministic(Facts == Expected)) :-
		statements_to_facts([
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			graph(bnode(empty))
		], Facts, [shape(triple), graph_facts(true)]),
		Expected = [triple(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))].

	% options

	test(rdf_facts_statements_to_facts_3_31, deterministic(Facts == Expected)) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], Facts, [shape(quad), shape(triple)]),
		Expected = [quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)].

	test(rdf_facts_statements_to_facts_3_32, error(domain_error(option, shape(foo)))) :-
		statements_to_facts([], _, [shape(foo)]).

	test(rdf_facts_statements_to_facts_3_33, error(domain_error(option, functor(triple_term)))) :-
		statements_to_facts([], _, [functor(triple_term)]).

	test(rdf_facts_statements_to_facts_3_34, error(domain_error(option, functor(1)))) :-
		statements_to_facts([], _, [functor(1)]).

	test(rdf_facts_statements_to_facts_3_35, error(domain_error(option, terms(foo)))) :-
		statements_to_facts([], _, [terms(foo)]).

	test(rdf_facts_statements_to_facts_3_36, error(domain_error(option, triple_terms(foo)))) :-
		statements_to_facts([], _, [triple_terms(foo)]).

	test(rdf_facts_statements_to_facts_3_37, error(domain_error(option, graph(foo)))) :-
		statements_to_facts([], _, [graph(foo)]).

	test(rdf_facts_statements_to_facts_3_38, error(domain_error(option, graph_facts(foo)))) :-
		statements_to_facts([], _, [graph_facts(foo)]).

	test(rdf_facts_statements_to_facts_3_39, error(domain_error(option, other_facts(foo)))) :-
		statements_to_facts([], _, [other_facts(foo)]).

	test(rdf_facts_statements_to_facts_3_40, error(domain_error(option, unknown(foo)))) :-
		statements_to_facts([], _, [unknown(foo)]).

	test(rdf_facts_statements_to_facts_3_41, error(instantiation_error)) :-
		statements_to_facts([], _, _).

	test(rdf_facts_statements_to_facts_3_42, error(instantiation_error)) :-
		statements_to_facts([], _, [_]).

	test(rdf_facts_statements_to_facts_3_43, error(type_error(list, foo))) :-
		statements_to_facts([], _, foo).

	test(rdf_facts_statements_to_facts_3_44, error(type_error(compound, foo))) :-
		statements_to_facts([], _, [foo]).

	% statements

	test(rdf_facts_statements_to_facts_3_45, error(instantiation_error)) :-
		statements_to_facts(_, _, []).

	test(rdf_facts_statements_to_facts_3_46, error(instantiation_error)) :-
		statements_to_facts([_], _, []).

	test(rdf_facts_statements_to_facts_3_47, error(instantiation_error)) :-
		statements_to_facts([t(iri('http://e/s'), _, iri('http://e/o'))], _, []).

	test(rdf_facts_statements_to_facts_3_48, error(type_error(list, foo))) :-
		statements_to_facts(foo, _, []).

	test(rdf_facts_statements_to_facts_3_49, error(domain_error(rdf_triple, t(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/p'), iri('http://e/o'))))) :-
		statements_to_facts([t(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/p'), iri('http://e/o'))], _, []).

	test(rdf_facts_statements_to_facts_3_50, error(domain_error(rdf_quad, q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), literal(a, 'http://www.w3.org/2001/XMLSchema#string'))))) :-
		statements_to_facts([q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), literal(a, 'http://www.w3.org/2001/XMLSchema#string'))], _, []).

	test(rdf_facts_statements_to_facts_3_51, error(domain_error(rdf_statement, foo))) :-
		statements_to_facts([foo], _, []).

	test(rdf_facts_statements_to_facts_3_52, error(domain_error(rdf_statement, graph(foo)))) :-
		statements_to_facts([graph(foo)], _, []).

	% terms that cannot be represented in the flat encoding

	test(rdf_facts_statements_to_facts_3_53, error(domain_error(rdf_flat_term, bnode('a b')))) :-
		statements_to_facts([t(bnode('a b'), iri('http://e/p'), iri('http://e/o'))], _, [terms(flat)]).

	test(rdf_facts_statements_to_facts_3_54, error(domain_error(rdf_flat_term, bnode(' ')))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), bnode(' '))], _, [terms(flat)]).

	test(rdf_facts_statements_to_facts_3_55, error(domain_error(rdf_flat_term, bnode('')))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), bnode(''))], _, [terms(flat)]).

	test(rdf_facts_statements_to_facts_3_56, error(domain_error(rdf_flat_term, bnode('x y')))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), triple_term(bnode('x y'), iri('http://e/p'), iri('http://e/o')))], _, [terms(flat)]).

	test(rdf_facts_statements_to_facts_3_57, error(domain_error(rdf_flat_term, bnode('g 1')))) :-
		statements_to_facts([q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode('g 1'))], _, [shape(quad), terms(flat)]).

	test(rdf_facts_statements_to_facts_3_58, error(domain_error(rdf_flat_term, bnode('g 1')))) :-
		statements_to_facts([graph(bnode('g 1'))], _, [shape(quad), terms(flat), graph_facts(true)]).

	test(rdf_facts_statements_to_facts_3_59, error(domain_error(rdf_flat_term, lang_literal(hello, 'en gb')))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), lang_literal(hello, 'en gb'))], _, [terms(flat)]).

	% the tag would be decoded as a tag with a base direction
	test(rdf_facts_statements_to_facts_3_60, error(domain_error(rdf_flat_term, lang_literal(hello, 'ar--ltr')))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), lang_literal(hello, 'ar--ltr'))], _, [terms(flat)]).

	test(rdf_facts_statements_to_facts_3_61, error(domain_error(rdf_flat_term, lang_literal(hello, en_gb)))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), lang_literal(hello, en_gb))], _, [terms(flat)]).

	test(rdf_facts_statements_to_facts_3_62, error(domain_error(rdf_flat_term, lang_literal(hello, '1a')))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), lang_literal(hello, '1a'))], _, [terms(flat)]).

	test(rdf_facts_statements_to_facts_3_63, error(domain_error(rdf_flat_term, lang_literal(hello, '')))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), lang_literal(hello, ''))], _, [terms(flat)]).

	test(rdf_facts_statements_to_facts_3_64, error(domain_error(rdf_flat_term, dir_lang_literal(hello, 'a b', rtl)))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(hello, 'a b', rtl))], _, [terms(flat)]).

	% the identifiers of the reified triple terms are flat atoms
	test(rdf_facts_statements_to_facts_3_65, error(domain_error(rdf_flat_term, bnode('x y')))) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), triple_term(bnode('x y'), iri('http://e/p'), iri('http://e/o')))], _, [triple_terms(reified)]).

	% the structured encoding has no such restrictions
	test(rdf_facts_statements_to_facts_3_66, deterministic(Facts == Expected)) :-
		statements_to_facts([t(bnode('a b'), iri('http://e/p'), lang_literal(hello, 'en gb'))], Facts, []),
		Expected = [triple(bnode('a b'), iri('http://e/p'), lang_literal(hello, 'en gb'))].

	% facts_to_statements/3 tests

	test(rdf_facts_facts_to_statements_3_01, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple(iri('http://e/s2'), iri('http://e/p'), iri('http://e/o')),
			triple(iri('http://e/s1'), iri('http://e/p'), iri('http://e/o')),
			triple(iri('http://e/s2'), iri('http://e/p'), iri('http://e/o'))
		], Statements, []),
		Expected = [
			t(iri('http://e/s1'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/s2'), iri('http://e/p'), iri('http://e/o'))
		].

	test(rdf_facts_facts_to_statements_3_02, deterministic(Statements == [])) :-
		facts_to_statements([], Statements, []).

	test(rdf_facts_facts_to_statements_3_03, deterministic(Statements == Expected)) :-
		facts_to_statements([
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default),
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))
		], Statements, [shape(quad)]),
		Expected = [
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))
		].

	test(rdf_facts_facts_to_statements_3_04, deterministic(Statements == Expected)) :-
		facts_to_statements([triple(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], Statements, [graph(iri('http://e/g'))]),
		Expected = [q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), iri('http://e/g'))].

	test(rdf_facts_facts_to_statements_3_05, deterministic(Statements == Expected)) :-
		facts_to_statements([fact(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], Statements, [functor(fact)]),
		Expected = [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))].

	% flat encoding

	test(rdf_facts_facts_to_statements_3_06, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple('<http://e/s>', '<http://e/p>', '"abc"'),
			triple('_:b1', '<http://e/p>', '"abc"^^<http://www.w3.org/2001/XMLSchema#string>'),
			triple('_:b1', '<http://e/p>', '"1"^^<http://www.w3.org/2001/XMLSchema#integer>')
		], Statements, [terms(flat)]),
		Expected = [
			t(bnode(b1), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')),
			t(bnode(b1), iri('http://e/p'), literal(abc, 'http://www.w3.org/2001/XMLSchema#string')),
			t(iri('http://e/s'), iri('http://e/p'), literal(abc, 'http://www.w3.org/2001/XMLSchema#string'))
		].

	test(rdf_facts_facts_to_statements_3_07, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple('<http://e/s>', '<http://e/p>', '"hello"@AR--LTR')
		], Statements, [terms(flat)]),
		Expected = [t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(hello, ar, ltr))].

	test(rdf_facts_facts_to_statements_3_08, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple('<http://e/s>', '<http://e/p>', '"hello"@EN-gb'),
			triple('<http://e/s>', '<http://e/p>', '"hello"@ar--rtl')
		], Statements, [terms(flat)]),
		Expected = [
			t(iri('http://e/s'), iri('http://e/p'), lang_literal(hello, 'en-gb')),
			t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(hello, ar, rtl))
		].

	test(rdf_facts_facts_to_statements_3_09, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple('<http://e/s>', '<http://e/p>', '<<( _:x <http://e/p> <<( <http://e/a> <http://e/p> "1"@en )>> )>>')
		], Statements, [terms(flat)]),
		Expected = [t(iri('http://e/s'), iri('http://e/p'), triple_term(bnode(x), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/p'), lang_literal('1', en))))].

	test(rdf_facts_facts_to_statements_3_10, deterministic(Statements == Expected)) :-
		facts_to_statements([
			quad('<http://e/s>', '<http://e/p>', '<http://e/o>', default),
			quad('<http://e/s>', '<http://e/p>', '<http://e/o>', '_:g2')
		], Statements, [shape(quad), terms(flat)]),
		Expected = [
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode(g2))
		].

	% escape sequences in the flat encoding

	test(rdf_facts_facts_to_statements_3_11, deterministic(Lexical == Expected)) :-
		atom_codes(Atom, [0'", 0'\\, 0't, 0'\\, 0'b, 0'\\, 0'n, 0'\\, 0'r, 0'\\, 0'f, 0'\\, 0'", 0'\\, 0'\', 0'\\, 0'\\, 0'"]),
		flat_literal(Atom, literal(Lexical, _)),
		atom_codes(Expected, [0'\t, 0'\b, 0'\n, 0'\r, 0'\f, 0'", 0'\', 0'\\]).

	test(rdf_facts_facts_to_statements_3_12, deterministic(Lexical == 'AB')) :-
		atom_codes(Atom, [0'", 0'\\, 0'u, 0'0, 0'0, 0'4, 0'1, 0'\\, 0'U, 0'0, 0'0, 0'0, 0'0, 0'0, 0'0, 0'4, 0'2, 0'"]),
		flat_literal(Atom, literal(Lexical, _)).

	test(rdf_facts_facts_to_statements_3_13, deterministic(Lexical == 'a b')) :-
		atom_codes(Atom, [0'", 0'a, 0'\\, 0'u, 0'0, 0'0, 0'2, 0'0, 0'b, 0'"]),
		flat_literal(Atom, literal(Lexical, _)).

	test(rdf_facts_facts_to_statements_3_14, deterministic(IRI == 'h i<')) :-
		atom_codes(Atom, [0'<, 0'h, 0'\\, 0'u, 0'0, 0'0, 0'2, 0'0, 0'i, 0'\\, 0'u, 0'0, 0'0, 0'3, 0'c, 0'>]),
		facts_to_statements([triple(Atom, '<http://e/p>', '<http://e/o>')], [t(iri(IRI), _, _)], [terms(flat)]).

	% other facts

	test(rdf_facts_facts_to_statements_3_15, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			other(a, b),
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default),
			foo,
			triple_term(a, iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			graph(iri('http://e/g'))
		], Statements, [other_facts(ignore)]),
		Expected = [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))].

	test(rdf_facts_facts_to_statements_3_16, error(domain_error(rdf_fact, other(a, b)))) :-
		facts_to_statements([other(a, b)], _, []).

	test(rdf_facts_facts_to_statements_3_17, error(domain_error(rdf_fact, quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)))) :-
		facts_to_statements([quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)], _, []).

	test(rdf_facts_facts_to_statements_3_18, error(domain_error(rdf_fact, foo))) :-
		facts_to_statements([foo], _, []).

	test(rdf_facts_facts_to_statements_3_19, error(domain_error(rdf_fact, graph(iri('http://e/g'))))) :-
		facts_to_statements([graph(iri('http://e/g'))], _, [shape(quad)]).

	test(rdf_facts_facts_to_statements_3_20, error(domain_error(rdf_fact, triple_term(a, iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))))) :-
		facts_to_statements([triple_term(a, iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], _, []).

	% graph facts

	test(rdf_facts_facts_to_statements_3_21, deterministic(Statements == Expected)) :-
		facts_to_statements([
			quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default),
			graph(bnode(empty)),
			graph(iri('http://e/g'))
		], Statements, [shape(quad), graph_facts(true)]),
		Expected = [
			graph(bnode(empty)),
			graph(iri('http://e/g')),
			q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), default)
		].

	test(rdf_facts_facts_to_statements_3_22, deterministic(Statements == Expected)) :-
		facts_to_statements([graph('_:empty'), graph('<http://e/g>')], Statements, [shape(quad), graph_facts(true), terms(flat)]),
		Expected = [graph(bnode(empty)), graph(iri('http://e/g'))].

	test(rdf_facts_facts_to_statements_3_23, error(domain_error(rdf_fact, graph(literal(a, 'http://www.w3.org/2001/XMLSchema#string'))))) :-
		facts_to_statements([graph(literal(a, 'http://www.w3.org/2001/XMLSchema#string'))], _, [shape(quad), graph_facts(true)]).

	% reified triple terms

	test(rdf_facts_facts_to_statements_3_24, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple(iri('http://e/s'), iri('http://e/p'), t1),
			triple_term(t1, iri('http://e/a'), iri('http://e/b'), iri('http://e/c')),
			triple_term(unused, iri('http://e/a'), iri('http://e/b'), iri('http://e/d'))
		], Statements, [triple_terms(reified)]),
		Expected = [t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))].

	test(rdf_facts_facts_to_statements_3_25, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple('<http://e/s>', '<http://e/p>', t1),
			triple_term(t1, '<http://e/a>', '<http://e/b>', t2),
			triple_term(t2, '_:x', '<http://e/b>', '<http://e/c>')
		], Statements, [triple_terms(reified), terms(flat)]),
		Expected = [t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), triple_term(bnode(x), iri('http://e/b'), iri('http://e/c'))))].

	test(rdf_facts_facts_to_statements_3_26, error(existence_error(rdf_triple_term, t9))) :-
		facts_to_statements([triple(iri('http://e/s'), iri('http://e/p'), t9)], _, [triple_terms(reified)]).

	test(rdf_facts_facts_to_statements_3_27, error(existence_error(rdf_triple_term, foo))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', foo)], _, [triple_terms(reified), terms(flat)]).

	test(rdf_facts_facts_to_statements_3_28, error(existence_error(rdf_triple_term, t2))) :-
		facts_to_statements([
			triple(iri('http://e/s'), iri('http://e/p'), t1),
			triple_term(t1, iri('http://e/a'), iri('http://e/b'), t2)
		], _, [triple_terms(reified)]).

	test(rdf_facts_facts_to_statements_3_29, error(domain_error(rdf_fact, _))) :-
		facts_to_statements([
			triple(iri('http://e/s'), iri('http://e/p'), t1),
			triple_term(t1, iri('http://e/a'), iri('http://e/b'), t1)
		], _, [triple_terms(reified)]).

	test(rdf_facts_facts_to_statements_3_30, error(domain_error(rdf_fact, _))) :-
		facts_to_statements([
			triple(iri('http://e/s'), iri('http://e/p'), t1),
			triple_term(t1, iri('http://e/a'), iri('http://e/b'), t2),
			triple_term(t2, iri('http://e/a'), iri('http://e/b'), t1)
		], _, [triple_terms(reified)]).

	test(rdf_facts_facts_to_statements_3_31, error(domain_error(rdf_fact, triple_term(t1, iri('http://e/a'), iri('http://e/b'), iri('http://e/d'))))) :-
		facts_to_statements([
			triple(iri('http://e/s'), iri('http://e/p'), t1),
			triple_term(t1, iri('http://e/a'), iri('http://e/b'), iri('http://e/c')),
			triple_term(t1, iri('http://e/a'), iri('http://e/b'), iri('http://e/d'))
		], _, [triple_terms(reified)]).

	test(rdf_facts_facts_to_statements_3_32, deterministic(Statements == Expected)) :-
		facts_to_statements([
			triple(iri('http://e/s'), iri('http://e/p'), t1),
			triple_term(t1, iri('http://e/a'), iri('http://e/b'), iri('http://e/c')),
			triple_term(t1, iri('http://e/a'), iri('http://e/b'), iri('http://e/c'))
		], Statements, [triple_terms(reified)]),
		Expected = [t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))].

	test(rdf_facts_facts_to_statements_3_33, error(domain_error(rdf_fact, triple_term(1, iri('http://e/a'), iri('http://e/b'), iri('http://e/c'))))) :-
		facts_to_statements([triple_term(1, iri('http://e/a'), iri('http://e/b'), iri('http://e/c'))], _, [triple_terms(reified)]).

	test(rdf_facts_facts_to_statements_3_34, error(domain_error(rdf_fact, triple_term(t1, literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/b'), iri('http://e/c'))))) :-
		facts_to_statements([
			triple(iri('http://e/s'), iri('http://e/p'), t1),
			triple_term(t1, literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/b'), iri('http://e/c'))
		], _, [triple_terms(reified)]).

	% invalid flat terms

	test(rdf_facts_facts_to_statements_3_35, error(domain_error(rdf_flat_term, foo))) :-
		facts_to_statements([triple(foo, '<http://e/p>', '<http://e/o>')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_36, error(domain_error(rdf_flat_term, iri('http://e/s')))) :-
		facts_to_statements([triple(iri('http://e/s'), '<http://e/p>', '<http://e/o>')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_37, error(domain_error(rdf_flat_term, '<http://e/s> x'))) :-
		facts_to_statements([triple('<http://e/s> x', '<http://e/p>', '<http://e/o>')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_38, error(domain_error(rdf_flat_term, '<http://e/s'))) :-
		facts_to_statements([triple('<http://e/s', '<http://e/p>', '<http://e/o>')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_39, error(domain_error(rdf_flat_term, '<http://e/a b>'))) :-
		facts_to_statements([triple('<http://e/a b>', '<http://e/p>', '<http://e/o>')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_40, error(domain_error(rdf_flat_term, '_:'))) :-
		facts_to_statements([triple('_:', '<http://e/p>', '<http://e/o>')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_41, error(domain_error(rdf_flat_term, '"abc'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"abc')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_42, error(domain_error(rdf_flat_term, '"abc"@'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"abc"@')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_43, error(domain_error(rdf_flat_term, '"abc"@1a'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"abc"@1a')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_44, error(domain_error(rdf_flat_term, '"abc"^^<http://e/d'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"abc"^^<http://e/d')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_45, error(domain_error(rdf_flat_term, '"\\q"'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"\\q"')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_46, error(domain_error(rdf_flat_term, '"\\u00"'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"\\u00"')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_47, error(domain_error(rdf_flat_term, '"\\uD800"'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"\\uD800"')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_48, error(domain_error(rdf_flat_term, '"\\U00110000"'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"\\U00110000"')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_49, error(domain_error(rdf_flat_term, '<<( <http://e/s> <http://e/p> )>>'))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '<<( <http://e/s> <http://e/p> )>>')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_50, error(domain_error(rdf_flat_term, '"x" '))) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', '"x" ')], _, [terms(flat)]).

	% well-formedness of the statements

	test(rdf_facts_facts_to_statements_3_51, error(domain_error(rdf_fact, triple(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/p'), iri('http://e/o'))))) :-
		facts_to_statements([triple(literal(a, 'http://www.w3.org/2001/XMLSchema#string'), iri('http://e/p'), iri('http://e/o'))], _, []).

	test(rdf_facts_facts_to_statements_3_52, error(domain_error(rdf_fact, triple('"a"', '<http://e/p>', '<http://e/o>')))) :-
		facts_to_statements([triple('"a"', '<http://e/p>', '<http://e/o>')], _, [terms(flat)]).

	test(rdf_facts_facts_to_statements_3_53, error(domain_error(rdf_fact, triple(iri('http://e/s'), bnode(p), iri('http://e/o'))))) :-
		facts_to_statements([triple(iri('http://e/s'), bnode(p), iri('http://e/o'))], _, []).

	test(rdf_facts_facts_to_statements_3_54, error(domain_error(rdf_fact, triple(iri('http://e/s'), iri('http://e/p'), foo)))) :-
		facts_to_statements([triple(iri('http://e/s'), iri('http://e/p'), foo)], _, []).

	test(rdf_facts_facts_to_statements_3_55, error(domain_error(rdf_fact, quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), foo)))) :-
		facts_to_statements([quad(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), foo)], _, [shape(quad)]).

	test(rdf_facts_facts_to_statements_3_56, error(domain_error(rdf_fact, quad('<http://e/s>', '<http://e/p>', '<http://e/o>', '"g"')))) :-
		facts_to_statements([quad('<http://e/s>', '<http://e/p>', '<http://e/o>', '"g"')], _, [shape(quad), terms(flat)]).

	% arguments

	test(rdf_facts_facts_to_statements_3_57, error(instantiation_error)) :-
		facts_to_statements(_, _, []).

	test(rdf_facts_facts_to_statements_3_58, error(instantiation_error)) :-
		facts_to_statements([triple(iri('http://e/s'), _, iri('http://e/o'))], _, []).

	test(rdf_facts_facts_to_statements_3_59, error(instantiation_error)) :-
		facts_to_statements([_], _, []).

	test(rdf_facts_facts_to_statements_3_60, error(type_error(list, foo))) :-
		facts_to_statements(foo, _, []).

	test(rdf_facts_facts_to_statements_3_61, error(domain_error(option, shape(foo)))) :-
		facts_to_statements([], _, [shape(foo)]).

	test(rdf_facts_facts_to_statements_3_62, error(instantiation_error)) :-
		facts_to_statements([], _, _).

	test(rdf_facts_facts_to_statements_3_63, error(type_error(list, foo))) :-
		facts_to_statements([], _, foo).

	% round trips

	test(rdf_facts_round_trip_01, deterministic) :-
		facts_fixture(Fixture),
		forall(
			facts_options(_, _, Options),
			(	statements_to_facts(Fixture, Facts, [shape(quad), graph_facts(true)| Options]),
				facts_to_statements(Facts, Statements, [shape(quad), graph_facts(true)| Options]),
				fixture_quads(Fixture, Quads),
				fixture_graphs(Fixture, Graphs),
				append(Graphs, Quads, Expected0),
				sort(Expected0, Expected),
				Statements == Expected
			)
		).

	test(rdf_facts_round_trip_02, deterministic) :-
		facts_fixture(Fixture),
		forall(
			facts_options(_, _, Options),
			(	statements_to_facts(Fixture, Facts, Options),
				facts_to_statements(Facts, Statements, Options),
				findall(Triple, (member(Triple, Fixture), Triple = t(_, _, _)), Triples0),
				sort(Triples0, Expected),
				Statements == Expected
			)
		).

	test(rdf_facts_round_trip_03, deterministic) :-
		facts_fixture(Fixture),
		forall(
			(	facts_options(_, _, Options),
				member(Graph, [iri('http://e/g'), bnode(g2)])
			),
			(	statements_to_facts(Fixture, Facts, [graph(Graph)| Options]),
				facts_to_statements(Facts, Statements, [graph(Graph)| Options]),
				findall(q(Subject, Predicate, Object, Graph), member(q(Subject, Predicate, Object, Graph), Fixture), Quads0),
				sort(Quads0, Expected),
				Statements == Expected
			)
		).

	test(rdf_facts_round_trip_04, deterministic) :-
		facts_fixture(Fixture),
		forall(
			facts_options(_, _, Options),
			(	statements_to_facts(Fixture, Facts, [functor(f), shape(quad)| Options]),
				facts_to_statements(Facts, Statements, [functor(f), shape(quad)| Options]),
				fixture_quads(Fixture, Expected),
				Statements == Expected
			)
		).

	% the facts are ground, sorted, and without duplicates
	test(rdf_facts_round_trip_05, deterministic) :-
		facts_fixture(Fixture),
		forall(
			facts_options(_, _, Options),
			(	statements_to_facts(Fixture, Facts, [shape(quad), graph_facts(true)| Options]),
				ground(Facts),
				sort(Facts, Facts)
			)
		).

	% the flat atoms are the N-Triples syntax of the terms: the terms of the fixture are recovered from their atoms
	test(rdf_facts_round_trip_06, deterministic) :-
		forall(
			member(Term, [
				iri('http://e/a'), bnode(b1), literal(abc, 'http://www.w3.org/2001/XMLSchema#string'),
				literal('', 'http://www.w3.org/2001/XMLSchema#string'),
				literal('a b', 'http://e/datatype'), lang_literal(hello, en), dir_lang_literal(hello, ar, rtl),
				literal('\n\t\r\b\f"\\\'', 'http://www.w3.org/2001/XMLSchema#string'),
				literal('(<>)', 'http://www.w3.org/2001/XMLSchema#string'),
				literal('<<( a )>>', 'http://www.w3.org/2001/XMLSchema#string'),
				triple_term(bnode(b), iri('http://e/p'), literal('x y', 'http://www.w3.org/2001/XMLSchema#string'))
			]),
			flat_round_trip(Term)
		).

	test(rdf_facts_round_trip_07, deterministic) :-
		atom_codes(IRI, [0'h, 0'\', 0'<, 0'>, 0'", 0'{, 0'}, 0'|, 0'^, 0'`, 0'\\, 32, 1, 0x7F, 0'x]),
		flat_round_trip(iri(IRI)).

	test(rdf_facts_round_trip_08, deterministic) :-
		atom_codes(Lexical, [0'a, 1, 2, 0x1F, 0x7F, 0'\\, 0'", 0'\n, 0'x]),
		flat_round_trip(literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')).

	test(rdf_facts_null_literal_round_trip, deterministic) :-
		Statement = t(iri('http://e/s'), iri('http://e/p'), lang_literal([0, 0xE9], en)),
		rdf_facts(codes)::statements_to_facts([Statement], Facts, [terms(flat)]),
		rdf_facts(codes)::facts_to_statements(Facts, [Statement], [terms(flat)]).

	test(rdf_facts_codes_unicode_escape, true(Lexical == [0, 0xE9, 0x1F600])) :-
		rdf_facts(codes)::facts_to_statements(
			[triple('<http://e/s>', '<http://e/p>', '"\\u0000\\u00E9\\U0001F600"@en')],
			[t(_, _, lang_literal(Lexical, en))],
			[terms(flat)]
		).

	% blank node labels with other white space characters and language tags with digits and hyphens can be read back
	test(rdf_facts_round_trip_09, deterministic) :-
		atom_codes(Label, [0'a, 0'\t, 0'b, 0'\n, 0'c]),
		flat_round_trip(bnode(Label)),
		flat_round_trip(lang_literal(hello, 'sl-rozaj-1994')),
		flat_round_trip(dir_lang_literal(hello, 'x-a1', ltr)).

	% auxiliary predicates

	arbitrary_valid(_, Type) :-
		arbitrary(Type, Term),
		check(Type, Term).

	arbitrary_version(_, Type, Version) :-
		arbitrary(Type, Term),
		rdf::rdf_version(Term, Version).

	arbitrary_well_typed(_) :-
		arbitrary(rdf_literal, Literal),
		rdf::well_typed_literal(Literal).

	facts_options(Terms, TripleTerms, [terms(Terms), triple_terms(TripleTerms)]) :-
		member(Terms, [structured, flat]),
		member(TripleTerms, [nested, reified]).

	facts_fixture([
		t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
		t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')),
		t(bnode(b1), iri('http://e/p'), lang_literal(hello, en)),
		t(bnode(b1), iri('http://e/p'), dir_lang_literal(hello, ar, rtl)),
		t(iri('http://e/s'), iri('http://e/p'), literal('a "b"\n\\ c', 'http://www.w3.org/2001/XMLSchema#string')),
		t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), triple_term(bnode(x), iri('http://e/p'), iri('http://e/o')))),
		t(iri('http://e/s2'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), triple_term(bnode(x), iri('http://e/p'), iri('http://e/o')))),
		t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
		q(bnode(b1), iri('http://e/p'), iri('http://e/o'), iri('http://e/g')),
		q(iri('http://e/s'), iri('http://e/p'), triple_term(bnode(x), iri('http://e/p'), iri('http://e/o')), iri('http://e/g')),
		q(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'), bnode(g2)),
		graph(iri('http://e/empty'))
	]).

	% the fixture statements as quads
	fixture_quads(Fixture, Quads) :-
		findall(Quad, (member(Statement, Fixture), fixture_quad(Statement, Quad)), Quads0),
		sort(Quads0, Quads).

	fixture_quad(t(Subject, Predicate, Object), q(Subject, Predicate, Object, default)).
	fixture_quad(q(Subject, Predicate, Object, Graph), q(Subject, Predicate, Object, Graph)).

	% the named graphs of the fixture as graph/1 terms
	fixture_graphs(Fixture, Graphs) :-
		findall(graph(Name), (member(graph(Name), Fixture); member(q(_, _, _, Name), Fixture), Name \== default), Graphs0),
		sort(Graphs0, Graphs).

	% the atom representing the object of a triple in the flat encoding as a list of codes
	flat_object_codes(Object, Codes) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), Object)], [triple(_, _, Atom)], [terms(flat)]),
		atom_codes(Atom, Codes).

	flat_literal(Atom, Literal) :-
		facts_to_statements([triple('<http://e/s>', '<http://e/p>', Atom)], [t(_, _, Literal)], [terms(flat)]).

	flat_round_trip(Object) :-
		statements_to_facts([t(iri('http://e/s'), iri('http://e/p'), Object)], Facts, [terms(flat)]),
		facts_to_statements(Facts, [t(iri('http://e/s'), iri('http://e/p'), Object)], [terms(flat)]).

:- end_object.
