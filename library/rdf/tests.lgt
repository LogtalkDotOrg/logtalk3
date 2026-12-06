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
		date is 2026-12-06,
		comment is 'Unit tests for the "rdf" library.'
	]).

	cover(rdf).
	cover(rdf_vocabulary).
	cover(rdfs_vocabulary).
	cover(xsd_vocabulary).
	cover(owl_vocabulary).
	cover(rdf_types).

	:- uses(list, [
		length/2, member/2
	]).

	:- uses(integer, [
		between/3
	]).

	% new_iri/2 tests

	test(new_iri_2_01, deterministic(Term == iri('http://example.org/a'))) :-
		rdf::new_iri('http://example.org/a', Term).

	test(new_iri_2_02, deterministic(Term == iri('urn:isbn:0451450523'))) :-
		rdf::new_iri('urn:isbn:0451450523', Term).

	test(new_iri_2_03, error(instantiation_error)) :-
		rdf::new_iri(_, _).

	test(new_iri_2_04, error(type_error(atom, 1))) :-
		rdf::new_iri(1, _).

	test(new_iri_2_05, error(type_error(atom, f(a)))) :-
		rdf::new_iri(f(a), _).

	test(new_iri_2_06, error(domain_error(iri, 'not an iri'))) :-
		rdf::new_iri('not an iri', _).

	test(new_iri_2_07, error(domain_error(iri, 'a/b'))) :-
		rdf::new_iri('a/b', _).

	test(new_iri_2_08, error(domain_error(iri, ''))) :-
		rdf::new_iri('', _).

	% new_bnode/2 tests

	test(new_bnode_2_01, deterministic(Term == bnode(b1))) :-
		rdf::new_bnode(b1, Term).

	test(new_bnode_2_02, deterministic(Term == bnode('1a'))) :-
		rdf::new_bnode('1a', Term).

	test(new_bnode_2_03, deterministic(Term == bnode('a.b-c_d'))) :-
		rdf::new_bnode('a.b-c_d', Term).

	test(new_bnode_2_04, deterministic(Term == bnode('_x'))) :-
		rdf::new_bnode('_x', Term).

	test(new_bnode_2_06, error(instantiation_error)) :-
		rdf::new_bnode(_, _).

	test(new_bnode_2_07, error(type_error(atom, 1))) :-
		rdf::new_bnode(1, _).

	test(new_bnode_2_08, error(domain_error(bnode_label, ''))) :-
		rdf::new_bnode('', _).

	test(new_bnode_2_09, error(domain_error(bnode_label, 'a.'))) :-
		rdf::new_bnode('a.', _).

	test(new_bnode_2_10, error(domain_error(bnode_label, '.a'))) :-
		rdf::new_bnode('.a', _).

	test(new_bnode_2_11, error(domain_error(bnode_label, '-a'))) :-
		rdf::new_bnode('-a', _).

	test(new_bnode_2_12, error(domain_error(bnode_label, 'a b'))) :-
		rdf::new_bnode('a b', _).

	test(new_bnode_2_13, error(domain_error(bnode_label, 'a:b'))) :-
		rdf::new_bnode('a:b', _).

	% new_literal/2-3 tests

	test(new_literal_2_01, deterministic(Term == literal(abc, 'http://www.w3.org/2001/XMLSchema#string'))) :-
		rdf::new_literal(abc, Term).

	test(new_literal_2_02, deterministic(Term == literal('', 'http://www.w3.org/2001/XMLSchema#string'))) :-
		rdf::new_literal('', Term).

	test(new_literal_2_03, error(instantiation_error)) :-
		rdf::new_literal(_, _).

	test(new_literal_2_04, error(type_error(atom, 1))) :-
		rdf::new_literal(1, _).

	test(new_literal_3_01, deterministic(Term == literal('12', 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		rdf::new_literal('12', 'http://www.w3.org/2001/XMLSchema#integer', Term).

	test(new_literal_3_02, deterministic(Term == literal(abc, 'http://example.org/datatype'))) :-
		rdf::new_literal(abc, 'http://example.org/datatype', Term).

	test(new_literal_3_03, deterministic(Term == literal(abc, 'http://www.w3.org/2001/XMLSchema#integer'))) :-
		rdf::new_literal(abc, 'http://www.w3.org/2001/XMLSchema#integer', Term).

	test(new_literal_3_04, error(instantiation_error)) :-
		rdf::new_literal(_, 'http://example.org/datatype', _).

	test(new_literal_3_05, error(instantiation_error)) :-
		rdf::new_literal(abc, _, _).

	test(new_literal_3_06, error(type_error(atom, 1))) :-
		rdf::new_literal(1, _, _).

	test(new_literal_3_07, error(type_error(atom, 1))) :-
		rdf::new_literal(1, 'http://example.org/datatype', _).

	test(new_literal_3_08, error(type_error(atom, 1))) :-
		rdf::new_literal(abc, 1, _).

	test(new_literal_3_09, error(domain_error(iri, datatype))) :-
		rdf::new_literal(abc, datatype, _).

	test(new_literal_3_10, error(domain_error(literal_datatype, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString'))) :-
		rdf::new_literal(abc, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString', _).

	test(new_literal_3_11, error(domain_error(literal_datatype, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString'))) :-
		rdf::new_literal(abc, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString', _).

	% new_lang_literal/3 tests

	test(new_lang_literal_3_01, deterministic(Term == lang_literal(chat, 'fr-ca'))) :-
		rdf::new_lang_literal(chat, 'FR-ca', Term).

	test(new_lang_literal_3_02, deterministic(Term == lang_literal(hello, en))) :-
		rdf::new_lang_literal(hello, en, Term).

	test(new_lang_literal_3_03, deterministic(Term == lang_literal('', 'zh-hant-tw'))) :-
		rdf::new_lang_literal('', 'zh-Hant-TW', Term).

	test(new_lang_literal_3_04, deterministic(Term == lang_literal(x, 'a-1'))) :-
		rdf::new_lang_literal(x, 'a-1', Term).

	test(new_lang_literal_3_05, error(instantiation_error)) :-
		rdf::new_lang_literal(_, en, _).

	test(new_lang_literal_3_06, error(instantiation_error)) :-
		rdf::new_lang_literal(abc, _, _).

	test(new_lang_literal_3_07, error(type_error(atom, 1))) :-
		rdf::new_lang_literal(1, en, _).

	test(new_lang_literal_3_08, error(type_error(atom, 1))) :-
		rdf::new_lang_literal(abc, 1, _).

	test(new_lang_literal_3_09, error(domain_error(language_tag, ''))) :-
		rdf::new_lang_literal(abc, '', _).

	test(new_lang_literal_3_10, error(domain_error(language_tag, 'en_US'))) :-
		rdf::new_lang_literal(abc, 'en_US', _).

	test(new_lang_literal_3_11, error(domain_error(language_tag, '1'))) :-
		rdf::new_lang_literal(abc, '1', _).

	test(new_lang_literal_3_12, error(domain_error(language_tag, 'en-'))) :-
		rdf::new_lang_literal(abc, 'en-', _).

	test(new_lang_literal_3_13, error(domain_error(language_tag, '-en'))) :-
		rdf::new_lang_literal(abc, '-en', _).

	test(new_lang_literal_3_14, error(domain_error(language_tag, 'en--us'))) :-
		rdf::new_lang_literal(abc, 'en--us', _).

	test(new_lang_literal_3_15, error(domain_error(language_tag, 'e1'))) :-
		rdf::new_lang_literal(abc, 'e1', _).

	% new_dir_lang_literal/4 tests

	test(new_dir_lang_literal_4_01, deterministic(Term == dir_lang_literal(salam, ar, rtl))) :-
		rdf::new_dir_lang_literal(salam, 'AR', rtl, Term).

	test(new_dir_lang_literal_4_02, deterministic(Term == dir_lang_literal(hello, 'en-us', ltr))) :-
		rdf::new_dir_lang_literal(hello, 'en-US', ltr, Term).

	test(new_dir_lang_literal_4_03, error(instantiation_error)) :-
		rdf::new_dir_lang_literal(hello, en, _, _).

	test(new_dir_lang_literal_4_04, error(type_error(atom, 1))) :-
		rdf::new_dir_lang_literal(1, _, ltr, _).

	test(new_dir_lang_literal_4_05, error(type_error(atom, 1))) :-
		rdf::new_dir_lang_literal(hello, en, 1, _).

	test(new_dir_lang_literal_4_06, error(domain_error(base_direction, up))) :-
		rdf::new_dir_lang_literal(hello, en, up, _).

	test(new_dir_lang_literal_4_07, error(domain_error(language_tag, 'en_US'))) :-
		rdf::new_dir_lang_literal(hello, 'en_US', ltr, _).

	% new_triple_term/4 tests

	test(new_triple_term_4_01, deterministic(Term == triple_term(iri('http://example.org/s'), iri('http://example.org/p'), literal(a, 'http://www.w3.org/2001/XMLSchema#string')))) :-
		rdf::new_triple_term(iri('http://example.org/s'), iri('http://example.org/p'), literal(a, 'http://www.w3.org/2001/XMLSchema#string'), Term).

	test(new_triple_term_4_02, deterministic) :-
		rdf::new_triple_term(bnode(b), iri('http://example.org/p'), triple_term(bnode(c), iri('http://example.org/p'), iri('http://example.org/o')), _).

	test(new_triple_term_4_03, error(instantiation_error)) :-
		rdf::new_triple_term(iri('http://example.org/s'), iri('http://example.org/p'), _, _).

	test(new_triple_term_4_04, error(domain_error(rdf_triple, t(lang_literal(a, en), iri('http://example.org/p'), iri('http://example.org/o'))))) :-
		rdf::new_triple_term(lang_literal(a, en), iri('http://example.org/p'), iri('http://example.org/o'), _).

	test(new_triple_term_4_05, error(domain_error(rdf_triple, t(iri('http://example.org/s'), bnode(p), iri('http://example.org/o'))))) :-
		rdf::new_triple_term(iri('http://example.org/s'), bnode(p), iri('http://example.org/o'), _).

	% type-checking predicates tests

	test(is_iri_1_01, deterministic) :-
		rdf::is_iri(iri('http://example.org/a')).

	test(is_iri_1_02, false) :-
		rdf::is_iri(iri(1)).

	test(is_iri_1_03, false) :-
		rdf::is_iri(_).

	test(is_iri_1_04, false) :-
		rdf::is_iri(iri(_)).

	test(is_iri_1_05, false) :-
		rdf::is_iri(bnode(a)).

	test(is_bnode_1_01, deterministic) :-
		rdf::is_bnode(bnode(a)).

	test(is_bnode_1_02, false) :-
		rdf::is_bnode(bnode(_)).

	test(is_bnode_1_03, false) :-
		rdf::is_bnode(iri(a)).

	test(is_literal_1_01, deterministic) :-
		rdf::is_literal(literal(a, 'http://www.w3.org/2001/XMLSchema#string')).

	test(is_literal_1_02, deterministic) :-
		rdf::is_literal(lang_literal(a, en)).

	test(is_literal_1_03, deterministic) :-
		rdf::is_literal(dir_lang_literal(a, en, ltr)).

	test(is_literal_1_04, false) :-
		rdf::is_literal(dir_lang_literal(a, en, up)).

	test(is_literal_1_05, false) :-
		rdf::is_literal(literal(a, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString')).

	test(is_literal_1_06, false) :-
		rdf::is_literal(literal(a, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString')).

	test(is_literal_1_07, false) :-
		rdf::is_literal(literal(1, 'http://www.w3.org/2001/XMLSchema#integer')).

	test(is_literal_1_08, false) :-
		rdf::is_literal(literal(_, _)).

	test(is_literal_1_09, false) :-
		rdf::is_literal(iri(a)).

	test(is_literal_1_10, false) :-
		rdf::is_literal(_).

	test(is_triple_term_1_01, deterministic) :-
		rdf::is_triple_term(triple_term(iri(s), iri(p), iri(o))).

	test(is_triple_term_1_02, false) :-
		rdf::is_triple_term(triple_term(lang_literal(a, en), iri(p), iri(o))).

	test(is_triple_term_1_03, false) :-
		rdf::is_triple_term(t(iri(s), iri(p), iri(o))).

	test(is_term_1_01, deterministic) :-
		forall(
			member(Term, [iri(a), bnode(b), literal(c, d), lang_literal(c, en), dir_lang_literal(c, en, rtl), triple_term(iri(s), iri(p), iri(o))]),
			rdf::is_term(Term)
		).

	test(is_term_1_02, false) :-
		rdf::is_term(foo).

	test(is_term_1_03, false) :-
		rdf::is_term(t(iri(s), iri(p), iri(o))).

	test(is_term_1_04, false) :-
		rdf::is_term(_).

	test(is_term_1_05, false) :-
		rdf::is_term(triple_term(iri(s), iri(p), _)).

	test(is_term_1_06, false) :-
		rdf::is_term(triple_term(literal(a, b), iri(p), iri(o))).

	test(well_typed_literal_1_01, deterministic) :-
		rdf::well_typed_literal(literal('12', 'http://www.w3.org/2001/XMLSchema#integer')).

	test(well_typed_literal_1_02, false) :-
		rdf::well_typed_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#integer')).

	test(well_typed_literal_1_03, deterministic) :-
		rdf::well_typed_literal(literal('1.5', 'http://www.w3.org/2001/XMLSchema#decimal')).

	test(well_typed_literal_1_04, false) :-
		rdf::well_typed_literal(literal('2021-02-29', 'http://www.w3.org/2001/XMLSchema#date')).

	test(well_typed_literal_1_05, deterministic) :-
		rdf::well_typed_literal(literal(abc, 'http://example.org/datatype')).

	test(well_typed_literal_1_06, deterministic) :-
		rdf::well_typed_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#NCName')).

	test(well_typed_literal_1_07, deterministic) :-
		rdf::well_typed_literal(lang_literal(abc, en)).

	test(well_typed_literal_1_08, deterministic) :-
		rdf::well_typed_literal(dir_lang_literal(abc, en, ltr)).

	test(well_typed_literal_1_09, deterministic) :-
		rdf::well_typed_literal(literal(abc, 'http://www.w3.org/2001/XMLSchema#string')).

	test(well_typed_literal_1_10, false) :-
		rdf::well_typed_literal(iri(a)).

	% triple and quad well-formedness tests

	test(well_formed_triple_1_01, deterministic) :-
		rdf::well_formed_triple(t(iri(s), iri(p), iri(o))).

	test(well_formed_triple_1_02, deterministic) :-
		rdf::well_formed_triple(t(bnode(s), iri(p), literal(o, d))).

	test(well_formed_triple_1_03, deterministic) :-
		rdf::well_formed_triple(t(iri(s), iri(p), triple_term(bnode(a), iri(p), lang_literal(o, en)))).

	test(well_formed_triple_1_04, false) :-
		rdf::well_formed_triple(t(literal(s, d), iri(p), iri(o))).

	test(well_formed_triple_1_05, false) :-
		rdf::well_formed_triple(t(lang_literal(s, en), iri(p), iri(o))).

	test(well_formed_triple_1_06, false) :-
		rdf::well_formed_triple(t(triple_term(iri(a), iri(p), iri(o)), iri(p), iri(o))).

	test(well_formed_triple_1_07, false) :-
		rdf::well_formed_triple(t(iri(s), literal(p, d), iri(o))).

	test(well_formed_triple_1_08, false) :-
		rdf::well_formed_triple(t(iri(s), bnode(p), iri(o))).

	test(well_formed_triple_1_09, false) :-
		rdf::well_formed_triple(t(iri(s), iri(p), foo)).

	test(well_formed_triple_1_10, false) :-
		rdf::well_formed_triple(t(iri(s), iri(p), triple_term(literal(a, d), iri(p), iri(o)))).

	test(well_formed_triple_1_11, false) :-
		rdf::well_formed_triple(t(iri(s), iri(p), _)).

	test(well_formed_triple_1_12, false) :-
		rdf::well_formed_triple(_).

	test(well_formed_triple_1_13, false) :-
		rdf::well_formed_triple(q(iri(s), iri(p), iri(o), default)).

	test(well_formed_quad_1_01, deterministic) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), default)).

	test(well_formed_quad_1_02, deterministic) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), iri(g))).

	test(well_formed_quad_1_03, deterministic) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), bnode(g))).

	test(well_formed_quad_1_04, false) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), literal(g, d))).

	test(well_formed_quad_1_05, false) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), other)).

	test(well_formed_quad_1_06, false) :-
		rdf::well_formed_quad(q(literal(s, d), iri(p), iri(o), default)).

	test(well_formed_quad_1_07, false) :-
		rdf::well_formed_quad(q(iri(s), iri(p), iri(o), _)).

	test(well_formed_quad_1_08, false) :-
		rdf::well_formed_quad(t(iri(s), iri(p), iri(o))).

	% accessor tests

	test(term_type_2_01, deterministic) :-
		forall(
			member(Term-Type, [iri(a)-iri, bnode(b)-bnode, literal(c, d)-literal, lang_literal(c, en)-literal, dir_lang_literal(c, en, ltr)-literal, triple_term(iri(s), iri(p), iri(o))-triple_term]),
			(rdf::term_type(Term, Type0), Type0 == Type)
		).

	test(term_type_2_02, false) :-
		rdf::term_type(foo, _).

	test(term_type_2_03, false) :-
		rdf::term_type(_, _).

	test(lexical_form_2_01, deterministic(Lexical == abc)) :-
		rdf::lexical_form(literal(abc, 'http://www.w3.org/2001/XMLSchema#string'), Lexical).

	test(lexical_form_2_02, deterministic(Lexical == abc)) :-
		rdf::lexical_form(lang_literal(abc, en), Lexical).

	test(lexical_form_2_03, deterministic(Lexical == abc)) :-
		rdf::lexical_form(dir_lang_literal(abc, en, ltr), Lexical).

	test(lexical_form_2_04, false) :-
		rdf::lexical_form(iri(abc), _).

	test(lexical_form_2_05, false) :-
		rdf::lexical_form(_, _).

	test(datatype_2_01, deterministic(Datatype == 'http://www.w3.org/2001/XMLSchema#integer')) :-
		rdf::datatype(literal('1', 'http://www.w3.org/2001/XMLSchema#integer'), Datatype).

	test(datatype_2_02, deterministic(Datatype == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#langString')) :-
		rdf::datatype(lang_literal(abc, en), Datatype).

	test(datatype_2_03, deterministic(Datatype == 'http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString')) :-
		rdf::datatype(dir_lang_literal(abc, en, ltr), Datatype).

	test(datatype_2_04, false) :-
		rdf::datatype(iri(a), _).

	test(language_tag_2_01, deterministic(Tag == en)) :-
		rdf::language_tag(lang_literal(abc, en), Tag).

	test(language_tag_2_02, deterministic(Tag == 'pt-br')) :-
		rdf::language_tag(dir_lang_literal(abc, 'pt-br', rtl), Tag).

	test(language_tag_2_03, false) :-
		rdf::language_tag(literal(abc, d), _).

	test(base_direction_2_01, deterministic(Direction == rtl)) :-
		rdf::base_direction(dir_lang_literal(abc, ar, rtl), Direction).

	test(base_direction_2_02, false) :-
		rdf::base_direction(lang_literal(abc, en), _).

	% compare_terms/3 tests

	test(compare_terms_3_01, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, bnode(z), iri(a)).

	test(compare_terms_3_02, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, iri(z), literal(a, b)).

	test(compare_terms_3_03, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, literal(z, b), triple_term(iri(s), iri(p), iri(o))).

	test(compare_terms_3_04, deterministic(Order == (>))) :-
		rdf::compare_terms(Order, triple_term(iri(s), iri(p), iri(o)), bnode(a)).

	test(compare_terms_3_05, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, iri(a), iri(b)).

	test(compare_terms_3_06, deterministic(Order == (=))) :-
		rdf::compare_terms(Order, iri(a), iri(a)).

	test(compare_terms_3_07, deterministic(Order == (>))) :-
		rdf::compare_terms(Order, bnode(b), bnode(a)).

	test(compare_terms_3_08, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, literal(a, z), literal(b, a)).

	test(compare_terms_3_09, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, literal(a, a), literal(a, b)).

	test(compare_terms_3_10, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, literal(a, z), lang_literal(a, en)).

	test(compare_terms_3_11, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, lang_literal(a, en), dir_lang_literal(a, en, ltr)).

	test(compare_terms_3_12, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, dir_lang_literal(a, en, ltr), dir_lang_literal(a, en, rtl)).

	test(compare_terms_3_13, deterministic(Order == (=))) :-
		rdf::compare_terms(Order, lang_literal(a, en), lang_literal(a, en)).

	test(compare_terms_3_14, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, triple_term(iri(a), iri(p), iri(o)), triple_term(iri(b), iri(a), iri(a))).

	test(compare_terms_3_15, deterministic(Order == (>))) :-
		rdf::compare_terms(Order, triple_term(iri(a), iri(q), iri(o)), triple_term(iri(a), iri(p), iri(z))).

	test(compare_terms_3_16, deterministic(Order == (<))) :-
		rdf::compare_terms(Order, triple_term(iri(a), iri(p), iri(o)), triple_term(iri(a), iri(p), literal(o, d))).

	test(compare_terms_3_17, deterministic(Order == (=))) :-
		rdf::compare_terms(Order, triple_term(iri(a), iri(p), iri(o)), triple_term(iri(a), iri(p), iri(o))).

	test(compare_terms_3_18, false) :-
		rdf::compare_terms(_, foo, iri(a)).

	test(compare_terms_3_19, false) :-
		rdf::compare_terms(_, iri(a), _).

	test(compare_terms_3_20, false) :-
		rdf::compare_terms((>), iri(a), iri(b)).

	test(compare_terms_3_21, deterministic) :-
		rdf::compare_terms((<), iri(a), iri(b)).

	test(compare_terms_3_22, deterministic) :-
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

	test(rdfs_vocabulary_1_01, deterministic(IRI == 'http://www.w3.org/2000/01/rdf-schema#subClassOf')) :-
		rdfs_vocabulary::iri(subClassOf, IRI).

	test(rdfs_vocabulary_1_02, deterministic(Prefix == rdfs)) :-
		rdfs_vocabulary::prefix(Prefix).

	test(rdfs_vocabulary_1_03, true(Count == 15)) :-
		findall(LocalName, rdfs_vocabulary::iri(LocalName, _), LocalNames),
		length(LocalNames, Count).

	test(rdfs_vocabulary_1_04, false) :-
		rdfs_vocabulary::iri(type, _).

	test(xsd_vocabulary_1_01, deterministic(IRI == 'http://www.w3.org/2001/XMLSchema#integer')) :-
		xsd_vocabulary::iri(integer, IRI).

	test(xsd_vocabulary_1_02, deterministic(Term == iri('http://www.w3.org/2001/XMLSchema#string'))) :-
		xsd_vocabulary::term(string, Term).

	test(xsd_vocabulary_1_03, deterministic(Prefix == xsd)) :-
		xsd_vocabulary::prefix(Prefix).

	test(xsd_vocabulary_1_04, deterministic) :-
		forall(
			xsd_datatypes(atom)::datatype_iri(Name, IRI),
			(	xsd_vocabulary::iri(Name, IRI0),
				IRI0 == IRI
			)
		).

	test(xsd_vocabulary_1_05, deterministic) :-
		forall(
			xsd_vocabulary::iri(_, IRI),
			rdf::new_iri(IRI, _)
		).

	test(owl_vocabulary_1_01, deterministic(IRI == 'http://www.w3.org/2002/07/owl#sameAs')) :-
		owl_vocabulary::iri(sameAs, IRI).

	test(owl_vocabulary_1_02, deterministic(Prefix == owl)) :-
		owl_vocabulary::prefix(Prefix).

	test(owl_vocabulary_1_03, deterministic(Term == iri('http://www.w3.org/2002/07/owl#Thing'))) :-
		owl_vocabulary::term('Thing', Term).

	test(owl_vocabulary_1_04, deterministic) :-
		forall(
			owl_vocabulary::iri(_, IRI),
			rdf::new_iri(IRI, _)
		).

	test(vocabularies_1_01, deterministic) :-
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
		type::check(rdf_iri, iri('http://example.org/a')).

	test(rdf_types_1_01b, deterministic) :-
		forall(
			member(Type, [rdf_iri, rdf_bnode, rdf_literal, rdf_dir_lang_literal, rdf_triple_term, rdf_term, rdf_triple, rdf_quad]),
			(	type::type(Type),
				type::arbitrary(Type)
			)
		).

	test(rdf_types_1_02, ball(type_error(rdf_iri, foo))) :-
		type::check(rdf_iri, foo).

	test(rdf_types_1_03, ball(instantiation_error)) :-
		type::check(rdf_term, _).

	test(rdf_types_1_04, deterministic) :-
		forall(
			member(Type-Term, [
				rdf_iri-iri(a), rdf_bnode-bnode(b), rdf_literal-lang_literal(a, en), rdf_dir_lang_literal-dir_lang_literal(a, en, ltr),
				rdf_triple_term-triple_term(iri(s), iri(p), iri(o)), rdf_term-literal(a, b), rdf_triple-t(iri(s), iri(p), iri(o)),
				rdf_quad-q(iri(s), iri(p), iri(o), default)
			]),
			type::check(Type, Term)
		).

	test(rdf_types_1_05, ball(type_error(rdf_dir_lang_literal, lang_literal(a, en)))) :-
		type::check(rdf_dir_lang_literal, lang_literal(a, en)).

	test(rdf_types_1_06, ball(type_error(rdf_triple, t(literal(a, b), iri(p), iri(o))))) :-
		type::check(rdf_triple, t(literal(a, b), iri(p), iri(o))).

	test(rdf_types_1_07, deterministic) :-
		type::valid(rdf_quad, q(iri(s), iri(p), iri(o), bnode(g))).

	test(rdf_types_1_08, false) :-
		type::valid(rdf_quad, q(iri(s), iri(p), iri(o), foo)).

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

	% auxiliary predicates

	arbitrary_valid(_, Type) :-
		type::arbitrary(Type, Term),
		type::check(Type, Term).

	arbitrary_version(_, Type, Version) :-
		type::arbitrary(Type, Term),
		rdf::rdf_version(Term, Version).

	arbitrary_well_typed(_) :-
		type::arbitrary(rdf_literal, Literal),
		rdf::well_typed_literal(Literal).

:- end_object.
