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
		date is 2026-12-14,
		comment is 'Unit tests for the "rdf_xml" library.'
	]).

	cover(rdf_xml(_)).

	cover(rdf_xml_grammar).
	cover(rdf_xml_reader).
	cover(rdf_xml_c14n).
	cover(rdf_parser_common(_)).

	:- uses(rdf_xml, [
		parse/2, parse/3, parse_to/3, syntax/1
	]).

	:- uses(rdf_xml_reader, [
		read/3
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2
	]).

	:- uses(list, [
		append/3, length/2, memberchk/2
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	test(rdf_xml_invalid_utf8, error(syntax_error(rdf(_, _, _))), [condition(current_logtalk_flag(unicode, unsupported))]) :-
		rdf_xml(codes)::parse(codes([0xFF]), _).

	test(unicode_iri_character_reference, true(Codes == [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0x1F47E])) :-
		rdf_xml(codes)::parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:e="http://e/"><rdf:Description rdf:about="http://e/&#x1F47E;"><e:p>value</e:p></rdf:Description></rdf:RDF>'),
			[t(iri(IRI), _, _)]),
		atom_codes(IRI, NativeCodes),
		rdf_text(codes)::from_native_codes(NativeCodes, Codes).

	test(codes_literal_character_reference, true(Lexical == [0xE9])) :-
		rdf_xml(codes)::parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:e="http://e/"><rdf:Description rdf:about="http://e/s"><e:p>&#xE9;</e:p></rdf:Description></rdf:RDF>'),
			[t(_, _, literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))]).

	test(codes_literal_supplementary_character_reference, true(Lexical == [0x1F600])) :-
		rdf_xml(codes)::parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:e="http://e/"><rdf:Description rdf:about="http://e/s"><e:p>&#x1F600;</e:p></rdf:Description></rdf:RDF>'),
			[t(_, _, literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))]).

	test(codes_property_attribute_character_reference, true(Lexical == [0x1F600])) :-
		rdf_xml(codes)::parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:e="http://e/"><rdf:Description rdf:about="http://e/s" e:p="&#x1F600;"/></rdf:RDF>'),
			[t(_, _, literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))]).

	test(atom_literal_character_reference, true(Codes == Expected)) :-
		rdf_xml::parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:e="http://e/"><rdf:Description rdf:about="http://e/s"><e:p>&#xE9;</e:p></rdf:Description></rdf:RDF>'),
			[t(_, _, literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))]),
		atom_codes(Lexical, Codes),
		(	current_logtalk_flag(unicode, unsupported) ->
			Expected = [0xC3, 0xA9]
		;	Expected = [0xE9]
		).

	test(rdf_xml_syntax_1_01, deterministic(Syntax == rdf_xml)) :-
		syntax(Syntax).

	% node elements and property elements

	test(rdf_xml_parse_2_01, deterministic(Statements == [])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"/>'), Statements).

	test(rdf_xml_parse_2_02, deterministic(Statements == [])) :-
		parse(atom('<?xml version="1.0"?>\n<!-- c -->\n<?pi data?>\n<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">\n  <!-- c -->\n</rdf:RDF>\n<!-- c -->\n'), Statements).

	test(rdf_xml_parse_2_03, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p>v</ex:p></rdf:Description>', [t(b(s), e(p), l(v))]).

	test(rdf_xml_parse_2_04, deterministic) :-
		parses_to('<rdf:Description rdf:about="http://x/s"><ex:p>v</ex:p></rdf:Description>', [t(iri('http://x/s'), e(p), l(v))]).

	test(rdf_xml_parse_2_05, deterministic) :-
		parses_to('<ex:C rdf:about="s"/>', [t(b(s), r(type), e('C'))]).

	test(rdf_xml_parse_2_06, deterministic) :-
		parses_to('<rdf:Description rdf:ID="n"><ex:p>v</ex:p></rdf:Description>', [t(iri('http://e/base/#n'), e(p), l(v))]).

	test(rdf_xml_parse_2_07, deterministic) :-
		parses_to('<rdf:Description rdf:nodeID="x"><ex:p>v</ex:p></rdf:Description>', [t(bnode(x), e(p), l(v))]).

	test(rdf_xml_parse_2_08, deterministic) :-
		isomorphic_to('<rdf:Description><ex:p>v</ex:p></rdf:Description>', [t(bnode(a), e(p), l(v))]).

	test(rdf_xml_parse_2_09, deterministic) :-
		parses_to('<rdf:Description rdf:about="s" rdf:type="http://e/T"/>', [t(b(s), r(type), e('T'))]).

	test(rdf_xml_parse_2_10, deterministic) :-
		parses_to('<rdf:Description rdf:about="s" rdf:type="T"/>', [t(b(s), r(type), b('T'))]).

	test(rdf_xml_parse_2_11, deterministic) :-
		parses_to('<rdf:Description rdf:about="s" ex:a="1" ex:b="2"/>', [t(b(s), e(a), l('1')), t(b(s), e(b), l('2'))]).

	test(rdf_xml_parse_2_12, deterministic) :-
		parses_to('<rdf:Description rdf:about="s" xml:lang="FR" ex:a="x"/>', [t(b(s), e(a), ll(x, fr))]).

	test(rdf_xml_parse_2_13, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:resource="o"/></rdf:Description>', [t(b(s), e(p), b(o))]).

	test(rdf_xml_parse_2_14, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p><rdf:Description rdf:about="o"/></ex:p></rdf:Description>', [t(b(s), e(p), b(o))]).

	test(rdf_xml_parse_2_15, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p> <ex:T rdf:about="o"/> </ex:p></rdf:Description>', [t(b(s), e(p), b(o)), t(b(o), r(type), e('T'))]).

	test(rdf_xml_parse_2_16, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p/></rdf:Description>', [t(b(s), e(p), l(''))]).

	test(rdf_xml_parse_2_17, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:nodeID="n"/></rdf:Description>', [t(b(s), e(p), bnode(n))]).

	test(rdf_xml_parse_2_18, deterministic) :-
		isomorphic_to('<rdf:Description rdf:about="s"><ex:p ex:q="v" rdf:type="http://e/T"/></rdf:Description>', [t(b(s), e(p), bnode(a)), t(bnode(a), e(q), l(v)), t(bnode(a), r(type), e('T'))]).

	test(rdf_xml_parse_2_19, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:datatype="http://www.w3.org/2001/XMLSchema#integer">7</ex:p></rdf:Description>', [t(b(s), e(p), x('7', integer))]).

	test(rdf_xml_parse_2_20, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:datatype="http://www.w3.org/2001/XMLSchema#string"/></rdf:Description>', [t(b(s), e(p), x('', string))]).

	test(rdf_xml_parse_2_21, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:datatype="d">v</ex:p></rdf:Description>', [t(b(s), e(p), literal(v, 'http://e/base/d'))]).

	% literals

	test(rdf_xml_parse_2_22, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p> a  b </ex:p></rdf:Description>', [t(b(s), e(p), l(' a  b '))]).

	test(rdf_xml_parse_2_23, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p> </ex:p></rdf:Description>', [t(b(s), e(p), l(' '))]).

	test(rdf_xml_parse_2_24, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p>a<!-- c -->b<?pi x?>c</ex:p></rdf:Description>', [t(b(s), e(p), l(abc))]).

	test(rdf_xml_parse_2_25, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p><![CDATA[a<b&c]]>d</ex:p></rdf:Description>', [t(b(s), e(p), l('a<b&cd'))]).

	test(rdf_xml_parse_2_26, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p>&lt;&gt;&amp;&quot;&apos;&#65;&#x42;</ex:p></rdf:Description>', [t(b(s), e(p), l('<>&"\'AB'))]).

	test(rdf_xml_parse_2_27, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p>a\r\nb\rc</ex:p></rdf:Description>', [t(b(s), e(p), l('a\nb\nc'))]).

	test(rdf_xml_parse_2_28, deterministic) :-
		parses_to('<rdf:Description rdf:about="s" ex:a="x\ty&#9;\nz"/>', [t(b(s), e(a), l('x y\t z'))]).

	test(rdf_xml_parse_2_29, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p xml:lang="en-US">v</ex:p></rdf:Description>', [t(b(s), e(p), ll(v, 'en-us'))]).

	test(rdf_xml_parse_2_30, deterministic) :-
		parses_to('<rdf:Description rdf:about="s" xml:lang="en"><ex:p xml:lang="">v</ex:p><ex:q>w</ex:q></rdf:Description>', [t(b(s), e(p), l(v)), t(b(s), e(q), ll(w, en))]).

	test(rdf_xml_parse_2_31, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), lang_literal(v, de))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xml:lang="de"><rdf:Description rdf:about="http://e/s"><ex:p>v</ex:p></rdf:Description></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_32, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:datatype="http://www.w3.org/2001/XMLSchema#integer" xml:lang="en">7</ex:p></rdf:Description>', [t(b(s), e(p), x('7', integer))]).

	% rdf:parseType

	test(rdf_xml_parse_2_33, deterministic) :-
		isomorphic_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Resource"><ex:q>v</ex:q></ex:p></rdf:Description>', [t(b(s), e(p), bnode(a)), t(bnode(a), e(q), l(v))]).

	test(rdf_xml_parse_2_34, deterministic) :-
		isomorphic_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Resource"/></rdf:Description>', [t(b(s), e(p), bnode(a))]).

	test(rdf_xml_parse_2_35, deterministic) :-
		isomorphic_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Collection"><rdf:Description rdf:about="a"/><rdf:Description rdf:about="b"/></ex:p></rdf:Description>', [t(b(s), e(p), bnode(l1)), t(bnode(l1), r(first), b(a)), t(bnode(l1), r(rest), bnode(l2)), t(bnode(l2), r(first), b(b)), t(bnode(l2), r(rest), r(nil))]).

	test(rdf_xml_parse_2_36, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Collection"/></rdf:Description>', [t(b(s), e(p), r(nil))]).

	test(rdf_xml_parse_2_37, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Literal"><b>x</b> y</ex:p></rdf:Description>', [t(b(s), e(p), xml('<b>x</b> y'))]).

	test(rdf_xml_parse_2_38, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Other"><b>x</b></ex:p></rdf:Description>', [t(b(s), e(p), xml('<b>x</b>'))]).

	test(rdf_xml_parse_2_39, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Literal"/></rdf:Description>', [t(b(s), e(p), xml(''))]).

	% rdf:li

	test(rdf_xml_parse_2_40, deterministic) :-
		parses_to('<rdf:Seq rdf:about="s"><rdf:li>a</rdf:li><rdf:li rdf:resource="o"/><ex:p>x</ex:p><rdf:li>c</rdf:li></rdf:Seq>', [t(b(s), r(type), r('Seq')), t(b(s), r('_1'), l(a)), t(b(s), r('_2'), b(o)), t(b(s), e(p), l(x)), t(b(s), r('_3'), l(c))]).

	test(rdf_xml_parse_2_41, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Resource"><rdf:li>a</rdf:li></ex:p><rdf:li>b</rdf:li></rdf:Description>', [t(b(s), e(p), bnode(b1)), t(bnode(b1), r('_1'), l(a)), t(b(s), r('_1'), l(b))]).

	% reification

	test(rdf_xml_parse_2_42, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:ID="r">v</ex:p></rdf:Description>', [t(b(s), e(p), l(v)), t(iri('http://e/base/#r'), r(type), r('Statement')), t(iri('http://e/base/#r'), r(subject), b(s)), t(iri('http://e/base/#r'), r(predicate), e(p)), t(iri('http://e/base/#r'), r(object), l(v))]).

	test(rdf_xml_parse_2_43, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:ID="r" rdf:resource="o"/></rdf:Description>', [t(b(s), e(p), b(o)), t(iri('http://e/base/#r'), r(type), r('Statement')), t(iri('http://e/base/#r'), r(subject), b(s)), t(iri('http://e/base/#r'), r(predicate), e(p)), t(iri('http://e/base/#r'), r(object), b(o))]).

	test(rdf_xml_parse_2_44, deterministic(length(Statements, 5))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:ID="r" rdf:parseType="Literal">x</ex:p></rdf:Description>', Document),
		parse(atom(Document), Statements),
		ground(Statements).

	test(rdf_xml_parse_2_45, deterministic(length(Statements, 6))) :-
		doc('<rdf:Description rdf:ID="a"><ex:p rdf:ID="b"/><ex:q rdf:parseType="Collection"/></rdf:Description>', Document),
		parse(atom(Document), Statements),
		ground(Statements).

	test(rdf_xml_parse_2_46, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:ID="a"/><rdf:Description rdf:ID="a"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_47, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:ID="a">v</ex:p><ex:q rdf:ID="a">w</ex:q></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_48, deterministic) :-
		parses_to('<rdf:Description rdf:ID="a"/><rdf:Description xml:base="http://e/other/" rdf:ID="a"/>', []).

	% base IRIs

	test(rdf_xml_parse_2_49, deterministic) :-
		parses_to('<rdf:Description xml:base="http://x/y/" rdf:about="s" ex:a="v"/>', [t(iri('http://x/y/s'), e(a), l(v))]).

	test(rdf_xml_parse_2_50, deterministic) :-
		parses_to('<rdf:Description xml:base="sub/" rdf:about="s" ex:a="v"/>', [t(iri('http://e/base/sub/s'), e(a), l(v))]).

	test(rdf_xml_parse_2_51, deterministic) :-
		parses_to('<rdf:Description xml:base="" rdf:about="s" ex:a="v"/>', [t(b(s), e(a), l(v))]).

	test(rdf_xml_parse_2_52, deterministic) :-
		parses_to('<rdf:Description xml:base="http://x/y/z#f" rdf:about="" ex:a="v"/>', [t(iri('http://x/y/z'), e(a), l(v))]).

	test(rdf_xml_parse_2_53, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p xml:base="http://x/" rdf:resource="o"/><ex:q rdf:resource="o"/></rdf:Description>', [t(b(s), e(p), iri('http://x/o')), t(b(s), e(q), b(o))]).

	test(rdf_xml_parse_2_54, deterministic(Statements == [t(iri('http://z/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="s"><ex:p>v</ex:p></rdf:Description></rdf:RDF>'), Statements, [base('http://z/')]).

	test(rdf_xml_parse_2_55, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="s"><ex:p>v</ex:p></rdf:Description></rdf:RDF>'), _).

	test(rdf_xml_parse_2_56, deterministic(Statements == [t(iri(s), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="s"><ex:p>v</ex:p></rdf:Description></rdf:RDF>'), Statements, [validate_iris(false)]).

	test(rdf_xml_parse_2_57, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:resource="../o"/></rdf:Description>', [t(b(s), e(p), iri('http://e/o'))]).

	% entities

	test(rdf_xml_parse_2_58, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), literal('v', 'http://www.w3.org/2001/XMLSchema#string'))])) :-
		parse(atom('<!DOCTYPE rdf:RDF [<!ENTITY e "http://e/">]><rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="&e;"><rdf:Description rdf:about="&e;s"><ex:p>v</ex:p></rdf:Description></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_59, deterministic(Statements == [t(iri('http://e/s'), iri('http://e/p'), literal('a<i>b</i>c', 'http://www.w3.org/1999/02/22-rdf-syntax-ns#XMLLiteral'))])) :-
		parse(atom('<!DOCTYPE rdf:RDF [<!ENTITY i "<i>b</i>">]><rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="http://e/s"><ex:p rdf:parseType="Literal">a&i;c</ex:p></rdf:Description></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_60, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<!DOCTYPE a [<!ENTITY e "&e;">]><a>&e;</a>'), _).

	test(rdf_xml_parse_2_61, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<!DOCTYPE a [<!ENTITY e SYSTEM "file.xml">]><a>&e;</a>'), _).

	test(rdf_xml_parse_2_62, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">&undefined;</rdf:RDF>'), _).

	% RDF 1.2: versions, triple terms, annotations, and directional language-tagged strings

	test(rdf_xml_parse_2_63, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Triple"><rdf:Description rdf:about="a"><ex:q rdf:resource="b"/></rdf:Description></ex:p></rdf:Description>', []).

	test(rdf_xml_parse_2_64, deterministic) :-
		parses_to_1_2('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Triple"><rdf:Description rdf:about="a"><ex:q rdf:resource="b"/></rdf:Description></ex:p></rdf:Description>', [t(b(s), e(p), triple_term(b(a), e(q), b(b)))]).

	test(rdf_xml_parse_2_65, deterministic) :-
		parses_to_1_2('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Triple"><rdf:Description rdf:about="a" ex:q="v"/></ex:p></rdf:Description>', [t(b(s), e(p), triple_term(b(a), e(q), l(v)))]).

	test(rdf_xml_parse_2_66, deterministic) :-
		parses_to_1_2('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Triple"><ex:T rdf:about="a"/></ex:p></rdf:Description>', [t(b(s), e(p), triple_term(b(a), r(type), e('T')))]).

	test(rdf_xml_parse_2_67, deterministic) :-
		parses_to_1_2('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Triple"><rdf:Description rdf:about="a"><ex:q rdf:parseType="Triple"><rdf:Description rdf:about="b"><ex:r>v</ex:r></rdf:Description></ex:q></rdf:Description></ex:p></rdf:Description>', [t(b(s), e(p), triple_term(b(a), e(q), triple_term(b(b), e(r), l(v))))]).

	test(rdf_xml_parse_2_68, error(syntax_error(rdf(_, _, _)))) :-
		doc_1_2('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Triple"><rdf:Description rdf:about="a"/></ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_69, error(syntax_error(rdf(_, _, _)))) :-
		doc_1_2('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Triple"><rdf:Description rdf:about="a"><ex:q>1</ex:q><ex:q>2</ex:q></rdf:Description></ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_70, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="http://e/s"><ex:p rdf:parseType="Triple"><rdf:Description rdf:about="http://e/a"><ex:q>1</ex:q></rdf:Description></ex:p></rdf:Description></rdf:RDF>'), _, [version('1.1')]).

	test(rdf_xml_parse_2_71, deterministic(length(Statements, 2))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="http://e/s"><ex:p rdf:parseType="Triple"><rdf:Description rdf:about="http://e/a"><ex:q>1</ex:q></rdf:Description></ex:p><ex:r>v</ex:r></rdf:Description></rdf:RDF>'), Statements, [version('1.2')]),
		ground(Statements).

	test(rdf_xml_parse_2_72, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:annotation="http://e/r">v</ex:p></rdf:Description>', [t(b(s), e(p), l(v)), t(e(r), r(reifies), triple_term(b(s), e(p), l(v)))]).

	test(rdf_xml_parse_2_73, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:annotationNodeID="r">v</ex:p></rdf:Description>', [t(b(s), e(p), l(v)), t(bnode(r), r(reifies), triple_term(b(s), e(p), l(v)))]).

	test(rdf_xml_parse_2_74, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:annotation="r" rdf:resource="o"/></rdf:Description>', [t(b(s), e(p), b(o)), t(b(r), r(reifies), triple_term(b(s), e(p), b(o)))]).

	test(rdf_xml_parse_2_75, deterministic) :-
		isomorphic_to('<rdf:Description rdf:about="s"><ex:p rdf:annotation="r" rdf:parseType="Resource"/></rdf:Description>', [t(b(s), e(p), bnode(a)), t(b(r), r(reifies), triple_term(b(s), e(p), bnode(a)))]).

	test(rdf_xml_parse_2_76, deterministic) :-
		parses_to('<rdf:Description rdf:about="s"><ex:p rdf:annotation="r" rdf:parseType="Literal"><b/></ex:p></rdf:Description>', [t(b(s), e(p), xml('<b></b>')), t(b(r), r(reifies), triple_term(b(s), e(p), xml('<b></b>')))]).

	test(rdf_xml_parse_2_77, deterministic(length(Statements, 6))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:ID="i" rdf:annotation="r">v</ex:p></rdf:Description>', Document),
		parse(atom(Document), Statements),
		ground(Statements).

	test(rdf_xml_parse_2_78, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:annotation="r" rdf:annotationNodeID="n">v</ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_79, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:annotation="r">v</ex:p></rdf:Description>', Document),
		parse(atom(Document), _, [version('1.1')]).

	test(rdf_xml_parse_2_80, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:annotation="r">v</ex:p></rdf:Description>', Document),
		parse(atom(Document), _, [version('1.2-basic')]).

	test(rdf_xml_parse_2_81, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" rdf:version="1.1"><rdf:Description rdf:about="http://e/s"><ex:p rdf:annotation="http://e/r">v</ex:p></rdf:Description></rdf:RDF>'), _).

	test(rdf_xml_parse_2_82, deterministic(Statements == [t(iri('http://e/j'), iri('http://e/n'), dir_lang_literal(v, en, ltr))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xmlns:its="http://www.w3.org/2005/11/its" rdf:version="1.2" its:version="2.0" its:dir="ltr" xml:lang="en"><rdf:Description rdf:about="http://e/j" ex:n="v"/></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_83, deterministic(Statements == [t(iri('http://e/j'), iri('http://e/n'), lang_literal(v, en))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xmlns:its="http://www.w3.org/2005/11/its" its:version="2.0" its:dir="ltr" xml:lang="en"><rdf:Description rdf:about="http://e/j" ex:n="v"/></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_84, deterministic(Statements == [t(iri('http://e/j'), iri('http://e/n'), dir_lang_literal(v, en, rtl))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xmlns:its="http://www.w3.org/2005/11/its" xml:lang="en"><rdf:Description rdf:about="http://e/j"><ex:n its:dir="rtl">v</ex:n></rdf:Description></rdf:RDF>'), Statements, [version('1.2')]).

	test(rdf_xml_parse_2_85, deterministic(Statements == [t(iri('http://e/j'), iri('http://e/n'), lang_literal(v, en))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xmlns:its="http://www.w3.org/2005/11/its" rdf:version="1.2" xml:lang="en" its:dir="ltr"><rdf:Description rdf:about="http://e/j"><ex:n its:dir="">v</ex:n></rdf:Description></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_86, deterministic(Statements == [t(iri('http://e/j'), iri('http://e/n'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xmlns:its="http://www.w3.org/2005/11/its" rdf:version="1.2" its:dir="rtl"><rdf:Description rdf:about="http://e/j" ex:n="v"/></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_87, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xmlns:its="http://www.w3.org/2005/11/its" rdf:version="1.2" xml:lang="en" its:dir="up"><rdf:Description rdf:about="http://e/j" ex:n="v"/></rdf:RDF>'), _).

	test(rdf_xml_parse_2_88, deterministic(Statements == [t(iri('http://e/j'), iri('http://e/n'), dir_lang_literal(v, en, ltr))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xmlns:its="http://www.w3.org/2005/11/its" rdf:version="1.2-basic" xml:lang="en" its:dir="ltr"><rdf:Description rdf:about="http://e/j" ex:n="v"/></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_89, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" rdf:version="2.0"/>'), _).

	% syntax errors

	test(rdf_xml_parse_2_90, error(syntax_error(rdf(2, 1, _)))) :-
		parse(atom('<a>\n</b>'), _).

	test(rdf_xml_parse_2_91, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom(''), _).

	test(rdf_xml_parse_2_92, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"/><rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"/>'), _).

	test(rdf_xml_parse_2_93, error(syntax_error(rdf(_, _, _)))) :-
		doc('<ex:C rdf:about="a"><rdf:li>x</rdf:li><rdf:li/><rdf:Description/></ex:C>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_94, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:li rdf:about="s"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_95, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s" rdf:ID="a"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_96, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s" rdf:nodeID="a"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_97, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description about="s"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_98, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:aboutEach="s"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_99, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:bagID="b">v</ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_100, error(syntax_error(rdf(_, _, _)))) :-
		doc('text', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_101, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s">text</rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_102, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p><rdf:Description/><rdf:Description/></ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_103, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:resource="o"><rdf:Description/></ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_104, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:resource="o"> x </ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_105, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:ID="1a"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_106, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:nodeID="a b"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_107, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="a b"/>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_108, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:resource="o" rdf:nodeID="n"/></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_109, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><rdf:Description>x</rdf:Description></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_110, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Resource" rdf:datatype="http://e/d"/></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_111, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:datatype="http://e/d" ex:q="v"/></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_112, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:parseType="Collection">x</ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_113, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p xml:lang="1">v</ex:p></rdf:Description>', Document),
		parse(atom(Document), _).

	test(rdf_xml_parse_2_114, error(syntax_error(rdf(_, _, _)))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:datatype="http://www.w3.org/2001/XMLSchema#integer">a</ex:p></rdf:Description>', Document),
		parse(atom(Document), _, [validate_datatypes(true)]).

	test(rdf_xml_parse_2_115, deterministic(length(Statements, 1))) :-
		doc('<rdf:Description rdf:about="s"><ex:p rdf:datatype="http://www.w3.org/2001/XMLSchema#integer">a</ex:p></rdf:Description>', Document),
		parse(atom(Document), Statements),
		ground(Statements).

	% unknown attributes in the XML namespace and names beginning with "xml" are ignored

	test(rdf_xml_parse_2_116, deterministic) :-
		parses_to('<rdf:Description rdf:about="s" xml:space="preserve" xmlfoo:x="y" xmlns:xmlfoo="http://e/foo/" ex:a="v"/>', [t(b(s), e(a), l(v))]).

	% blank nodes

	test(rdf_xml_parse_2_117, deterministic(Statements == [t(bnode(b1), iri('http://e/p'), bnode(b1)), t(bnode(b1), iri('http://e/q'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:nodeID="x"><ex:p rdf:nodeID="x"/><ex:q>v</ex:q></rdf:Description></rdf:RDF>'), Statements).

	test(rdf_xml_parse_2_118, deterministic(Statements == [t(bnode(n1), iri('http://e/p'), bnode(n1))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:nodeID="x"><ex:p rdf:nodeID="x"/></rdf:Description></rdf:RDF>'), Statements, [bnode_prefix(n)]).

	test(rdf_xml_parse_2_119, deterministic(Statements == [t(bnode(x), iri('http://e/p'), bnode(x))])) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:nodeID="x"><ex:p rdf:nodeID="x"/></rdf:Description></rdf:RDF>'), Statements, [bnode_labels(keep)]).

	test(rdf_xml_parse_2_120, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description><ex:p rdf:parseType="Resource"/></rdf:Description><rdf:Description rdf:nodeID="b1"/></rdf:RDF>'), _, [bnode_labels(keep)]).

	% sources and options

	test(rdf_xml_parse_2_121, deterministic(length(Statements, 10))) :-
		^^file_path('test_files/sample.rdf', Path),
		parse(file(Path), Statements),
		ground(Statements).

	test(rdf_xml_parse_2_122, deterministic) :-
		^^file_path('test_files/sample.rdf', Path),
		parse(file(Path), Statements0),
		open(Path, read, Stream),
		parse(stream(Stream), Statements),
		close(Stream),
		isomorphic(Statements0, Statements).

	test(rdf_xml_parse_2_123, deterministic) :-
		^^file_path('test_files/sample.rdf', Path),
		parse(file(Path), Statements),
		ground(Statements),
		memberchk(t(iri('http://example.org/alice'), iri('http://example.org/height'), literal('1.70', 'http://www.w3.org/2001/XMLSchema#decimal')), Statements),
		memberchk(t(iri('http://example.org/alice'), iri('http://example.org/name'), lang_literal('Alice', en)), Statements),
		memberchk(t(iri('http://example.org/alice'), iri('http://example.org/age'), literal('42', 'http://www.w3.org/2001/XMLSchema#string')), Statements),
		memberchk(t(iri('http://example.org/doc/#bob'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://example.org/Person')), Statements).

	test(rdf_xml_parse_2_124, deterministic(length(Statements, 1))) :-
		atom_codes('<a:RDF xmlns:a="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><a:Description a:about="http://e/s"><ex:p>v</ex:p></a:Description></a:RDF>', Codes),
		parse(codes(Codes), Statements, [validate_iris(false)]),
		ground(Statements).

	test(rdf_xml_parse_2_125, deterministic(length(Statements, 1))) :-
		atom_chars('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="http://e/s"><ex:p>v</ex:p></rdf:Description></rdf:RDF>', Chars),
		parse(chars(Chars), Statements),
		ground(Statements).

	test(rdf_xml_parse_2_126, error(instantiation_error)) :-
		parse(_, _).

	test(rdf_xml_parse_2_127, error(domain_error(rdf_source, foo(bar)))) :-
		parse(foo(bar), _).

	test(rdf_xml_parse_2_128, error(type_error(compound, foo))) :-
		parse(foo, _).

	test(rdf_xml_parse_2_129, error(domain_error(option, foo(bar)))) :-
		parse(atom(''), _, [foo(bar)]).

	test(rdf_xml_parse_2_130, error(domain_error(option, version(foo)))) :-
		parse(atom(''), _, [version(foo)]).

	test(rdf_xml_parse_2_131, error(instantiation_error)) :-
		parse(atom(''), _, _).

	test(rdf_xml_parse_2_132, error(existence_error(source_sink, _))) :-
		^^file_path('test_files/non_existing.rdf', Path),
		parse(file(Path), _).

	% parse_to/3 tests

	test(rdf_xml_parse_to_3_01, deterministic(Events == [begin, statement(t(iri('http://e/s'), iri('http://e/p'), literal(v, 'http://www.w3.org/2001/XMLSchema#string'))), end])) :-
		parse_to(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="http://e/s"><ex:p>v</ex:p></rdf:Description></rdf:RDF>'), rdf_xml_test_handler, []),
		rdf_xml_test_handler::events(Events).

	test(rdf_xml_parse_to_3_02, deterministic(Events == [begin, version('1.2'), end])) :-
		parse_to(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" rdf:version="1.2"/>'), rdf_xml_test_handler, []),
		rdf_xml_test_handler::events(Events).

	test(rdf_xml_parse_to_3_03, deterministic(Events == [begin, version('1.2'), end])) :-
		parse_to(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"/>'), rdf_xml_test_handler, [version('1.2')]),
		rdf_xml_test_handler::events(Events).

	test(rdf_xml_parse_to_3_04, error(existence_error(object, non_existing_handler))) :-
		parse_to(atom('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"/>'), non_existing_handler, []).

	% XML reader tests

	test(rdf_xml_reader_3_01, deterministic(Result == ['', a, '', [], [], []])) :-
		read_xml('<a/>', document(e(Prefix, Local, Namespace, Attributes, InScope, Children, _))),
		Result = [Prefix, Local, Namespace, Attributes, InScope, Children].

	test(rdf_xml_reader_3_02, deterministic(Result == [p, a, 'http://e/', k, v, '', k, 'http://e/', w, x, [p-'http://e/']])) :-
		read_xml('<p:a xmlns:p="http://e/" k="v" p:k="w">x</p:a>', document(e(P, L, N, [a(P1, K1, N1, V1), a(P2, K2, N2, V2)], InScope, [text(Codes)], _))),
		atom_codes(Text, Codes),
		Result = [P, L, N, K1, V1, P1, K2, N2, V2, Text, InScope],
		P2 = p, K2 = k, N1 = '', N2 = 'http://e/'.

	test(rdf_xml_reader_3_03, deterministic(Namespaces == ['http://d/', '', 'http://d/'])) :-
		read_xml('<a xmlns="http://d/"><b xmlns=""><c xmlns="http://d/"/></b></a>', document(e(_, _, N1, _, _, [e(_, _, N2, _, _, [e(_, _, N3, _, _, _, _)], _)], _))),
		Namespaces = [N1, N2, N3].

	test(rdf_xml_reader_3_04, deterministic(Result == [a, ' c ', target, data, b])) :-
		read_xml('<a>a<!-- c --><?target data?>b</a>', document(e(_, _, _, _, _, [text(C1), comment(C2), pi(Target, C3), text(C4)], _))),
		atom_codes(A1, C1),
		atom_codes(A2, C2),
		atom_codes(A3, C3),
		atom_codes(A4, C4),
		A1 == a,
		Result = [A1, A2, Target, A3, A4].

	test(rdf_xml_reader_3_05, deterministic(Codes == [0'<, 0'&, 0'>, 0'", 39, 0'A, 0'B])) :-
		read_xml('<a>&lt;&amp;&gt;&quot;&apos;&#65;&#x42;</a>', document(e(_, _, _, _, _, [text(Codes)], _))).

	test(rdf_xml_reader_3_06, deterministic(Text == 'a<b>]]')) :-
		read_xml('<a><![CDATA[a<b>]]]]></a>', document(e(_, _, _, _, _, [text(Codes)], _))),
		atom_codes(Text, Codes).

	test(rdf_xml_reader_3_07, deterministic(Text == 'a\nb\nc\n')) :-
		read_xml('<a>a\r\nb\rc\n</a>', document(e(_, _, _, _, _, [text(Codes)], _))),
		atom_codes(Text, Codes).

	test(rdf_xml_reader_3_08, deterministic(Value == ' a b c d ')) :-
		read_xml('<a k="\ta\nb\r\nc\rd "/>', document(e(_, _, _, [a('', k, '', Value)], _, _, _))).

	test(rdf_xml_reader_3_09, deterministic(Text == vv)) :-
		read_xml('<!DOCTYPE a [<!ENTITY v "v"><!ENTITY b "<b>&v;&v;</b>">]><a>&b;</a>', document(e(_, _, _, _, _, [e('', b, '', [], [], [text(Codes)], _)], _))),
		atom_codes(Text, Codes).

	test(rdf_xml_reader_3_10, deterministic(Text == x)) :-
		read_xml('<!DOCTYPE a [<!ENTITY e "&#38;#120;">]><a>&e;</a>', document(e(_, _, _, _, _, [text(Codes)], _))),
		atom_codes(Text, Codes).

	test(rdf_xml_reader_3_11, deterministic(Value == '1 2')) :-
		read_xml('<!DOCTYPE a [<!ENTITY e "1\t2">]><a k="&e;"/>', document(e(_, _, _, [a('', k, '', Value)], _, _, _))).

	test(rdf_xml_reader_3_12, deterministic(Text == v)) :-
		read_xml('<!DOCTYPE a SYSTEM "a.dtd" [<!ELEMENT a ANY> <!ATTLIST a k CDATA "v"> <!NOTATION n SYSTEM "n"> <!-- c --> <?pi x?> <!ENTITY % pe "x"> %pe; <!ENTITY e "v">]><a>&e;</a>', document(e(_, _, _, _, _, [text(Codes)], _))),
		atom_codes(Text, Codes).

	test(rdf_xml_reader_3_13, deterministic) :-
		read_xml('<?xml version="1.1" encoding="UTF-8" standalone="yes"?><a/>', document(_)).

	test(rdf_xml_reader_3_14, deterministic) :-
		read_xml('<?xml version="1.0" encoding="us-ascii"?><a/>', document(_)).

	test(rdf_xml_reader_3_15, error(syntax_error(rdf(1, 1, 'unsupported XML encoding')))) :-
		rdf_xml_reader_error('<?xml version="1.0" encoding="UTF-16"?><a/>').

	test(rdf_xml_reader_3_16, error(syntax_error(rdf(1, 1, 'unsupported XML version')))) :-
		rdf_xml_reader_error('<?xml version="2.0"?><a/>').

	test(rdf_xml_reader_3_17, error(syntax_error(rdf(1, 4, 'mismatched end tag')))) :-
		rdf_xml_reader_error('<a></b>').

	test(rdf_xml_reader_3_18, error(syntax_error(rdf(1, 1, 'missing end tag')))) :-
		rdf_xml_reader_error('<a><b/>').

	test(rdf_xml_reader_3_19, error(syntax_error(rdf(1, 4, 'undeclared namespace prefix')))) :-
		rdf_xml_reader_error('<a><p:b/></a>').

	test(rdf_xml_reader_3_20, error(syntax_error(rdf(_, _, 'duplicate attribute')))) :-
		rdf_xml_reader_error('<a k="1" k="2"/>').

	test(rdf_xml_reader_3_21, error(syntax_error(rdf(_, _, 'duplicate attribute')))) :-
		rdf_xml_reader_error('<a xmlns:p="http://e/" xmlns:q="http://e/" p:k="1" q:k="2"/>').

	test(rdf_xml_reader_3_22, error(syntax_error(rdf(_, _, 'duplicate attribute')))) :-
		rdf_xml_reader_error('<a xmlns:p="http://e/" xmlns:p="http://f/"/>').

	test(rdf_xml_reader_3_23, error(syntax_error(rdf(_, _, '"<" not allowed in attribute values')))) :-
		rdf_xml_reader_error('<a k="<"/>').

	test(rdf_xml_reader_3_24, error(syntax_error(rdf(_, _, 'unterminated attribute value')))) :-
		rdf_xml_reader_error('<a k="x').

	test(rdf_xml_reader_3_25, error(syntax_error(rdf(_, _, 'white space required before attribute')))) :-
		rdf_xml_reader_error('<a k="1"j="2"/>').

	test(rdf_xml_reader_3_26, error(syntax_error(rdf(_, _, 'invalid character reference')))) :-
		rdf_xml_reader_error('<a>&#0;</a>').

	test(rdf_xml_reader_3_27, error(syntax_error(rdf(_, _, 'invalid character reference')))) :-
		rdf_xml_reader_error('<a>&#xD800;</a>').

	test(rdf_xml_reader_3_28, error(syntax_error(rdf(_, _, 'invalid reference')))) :-
		rdf_xml_reader_error('<a>& </a>').

	test(rdf_xml_reader_3_29, error(syntax_error(rdf(_, _, 'undefined entity')))) :-
		rdf_xml_reader_error('<a>&e;</a>').

	test(rdf_xml_reader_3_30, error(syntax_error(rdf(_, _, '"--" not allowed in comments')))) :-
		rdf_xml_reader_error('<a><!-- a -- b --></a>').

	test(rdf_xml_reader_3_31, error(syntax_error(rdf(_, _, 'unterminated comment')))) :-
		rdf_xml_reader_error('<a><!-- a </a>').

	test(rdf_xml_reader_3_32, error(syntax_error(rdf(_, _, '"]]>" not allowed in character data')))) :-
		rdf_xml_reader_error('<a>]]></a>').

	test(rdf_xml_reader_3_33, error(syntax_error(rdf(_, _, 'unterminated CDATA section')))) :-
		rdf_xml_reader_error('<a><![CDATA[x</a>').

	test(rdf_xml_reader_3_34, error(syntax_error(rdf(_, _, 'invalid processing instruction target')))) :-
		rdf_xml_reader_error('<a><?xml x?></a>').

	test(rdf_xml_reader_3_35, error(syntax_error(rdf(_, _, 'unexpected content after the root element')))) :-
		rdf_xml_reader_error('<a/>x').

	test(rdf_xml_reader_3_36, error(syntax_error(rdf(_, _, 'missing root element')))) :-
		rdf_xml_reader_error('x<a/>').

	test(rdf_xml_reader_3_37, error(syntax_error(rdf(_, _, 'invalid qualified name')))) :-
		rdf_xml_reader_error('<a:b:c/>').

	test(rdf_xml_reader_3_38, error(syntax_error(rdf(_, _, 'invalid qualified name')))) :-
		rdf_xml_reader_error('<:a/>').

	test(rdf_xml_reader_3_39, error(syntax_error(rdf(_, _, 'the "xmlns" prefix cannot be declared')))) :-
		rdf_xml_reader_error('<a xmlns:xmlns="http://e/"/>').

	test(rdf_xml_reader_3_40, error(syntax_error(rdf(_, _, 'the "xml" prefix is bound to a reserved namespace')))) :-
		rdf_xml_reader_error('<a xmlns:xml="http://e/"/>').

	test(rdf_xml_reader_3_41, error(syntax_error(rdf(_, _, 'namespace prefix declarations cannot be empty')))) :-
		rdf_xml_reader_error('<a xmlns:p=""/>').

	test(rdf_xml_reader_3_42, ball(rdf_syntax_error('invalid XML character', _))) :-
		atom_codes('<a>x', Codes0),
		append(Codes0, [1, 0'<, 0'/, 0'a, 0'>], Codes),
		read(Codes, 100, _).

	test(rdf_xml_reader_3_43, ball(rdf_syntax_error('entity expansion limit exceeded', _))) :-
		atom_codes('<!DOCTYPE a [<!ENTITY e "x"><!ENTITY f "&e;&e;&e;">]><a>&f;&f;</a>', Codes),
		read(Codes, 5, _).

	test(rdf_xml_reader_3_44, deterministic(Text == xxxxxx)) :-
		atom_codes('<!DOCTYPE a [<!ENTITY e "x"><!ENTITY f "&e;&e;&e;">]><a>&f;&f;</a>', Codes),
		read(Codes, 8, document(e(_, _, _, _, _, [text(TextCodes)], _))),
		atom_codes(Text, TextCodes).

	test(rdf_xml_reader_3_45, error(syntax_error(rdf(_, _, 'external entities are not supported')))) :-
		rdf_xml_reader_error('<!DOCTYPE a [<!ENTITY e SYSTEM "e.xml">]><a>&e;</a>').

	test(rdf_xml_reader_3_46, error(syntax_error(rdf(_, _, 'parameter entity references are not supported')))) :-
		rdf_xml_reader_error('<!DOCTYPE a [<!ENTITY e "%p;">]><a/>').

	test(rdf_xml_reader_3_47, error(syntax_error(rdf(_, _, 'invalid DOCTYPE internal subset')))) :-
		rdf_xml_reader_error('<!DOCTYPE a [x]><a/>').

	test(rdf_xml_reader_3_48, error(syntax_error(rdf(_, _, 'unterminated declaration')))) :-
		rdf_xml_reader_error('<!DOCTYPE a [<!ELEMENT a ANY').

	% canonical form of XML literals

	test(rdf_xml_c14n_3_01, deterministic(Lexical == '<a b="2" c="1">t</a>')) :-
		xml_literal('<a c="1" b="2">t</a>', Lexical).

	test(rdf_xml_c14n_3_02, deterministic(Lexical == '<a></a>')) :-
		xml_literal('<a/>', Lexical).

	test(rdf_xml_c14n_3_03, deterministic(Lexical == '&lt;&amp;&gt;"\'&#xD;')) :-
		xml_literal('&lt;&amp;&gt;&quot;&apos;&#13;', Lexical).

	test(rdf_xml_c14n_3_04, deterministic(Lexical == '<a k="&lt;&amp;&quot;&#x9;&#xA;&#xD;>"></a>')) :-
		xml_literal('<a k="&lt;&amp;&quot;&#9;&#10;&#13;>"/>', Lexical).

	test(rdf_xml_c14n_3_05, deterministic(Lexical == 'ab')) :-
		xml_literal('a<!-- c -->b', Lexical).

	test(rdf_xml_c14n_3_06, deterministic(Lexical == '<?pi data?><?empty?>')) :-
		xml_literal('<?pi data?><?empty?>', Lexical).

	test(rdf_xml_c14n_3_07, deterministic(Lexical == '<a>x&lt;y&amp;z</a>')) :-
		xml_literal('<a><![CDATA[x<y&z]]></a>', Lexical).

	test(rdf_xml_c14n_3_08, deterministic(Lexical == '<x:a xmlns:x="http://x/"><x:b></x:b></x:a>')) :-
		xml_literal('<x:a xmlns:x="http://x/"><x:b/></x:a>', Lexical).

	test(rdf_xml_c14n_3_09, deterministic(Lexical == '<a xmlns="http://d/"><b></b></a>')) :-
		xml_literal('<a xmlns="http://d/"><b/></a>', Lexical).

	test(rdf_xml_c14n_3_10, deterministic(Lexical == '<a xmlns="http://d/"><b xmlns=""><c></c></b></a>')) :-
		xml_literal('<a xmlns="http://d/"><b xmlns=""><c/></b></a>', Lexical).

	% unused namespace declarations are removed and used ones are moved to the element that uses them
	test(rdf_xml_c14n_3_11, deterministic(Lexical == '<a><x:b xmlns:x="http://x/"></x:b></a>')) :-
		xml_literal('<a xmlns:x="http://x/" xmlns:y="http://y/"><x:b/></a>', Lexical).

	% namespaces declared by ancestors of the literal
	test(rdf_xml_c14n_3_12, deterministic(Lexical == '<x:a xmlns:x="http://x/"></x:a>')) :-
		xml_literal_ns('<x:a/>', 'xmlns:x="http://x/"', Lexical).

	test(rdf_xml_c14n_3_13, deterministic(Lexical == '<a xmlns="http://d/"></a>')) :-
		xml_literal_ns('<a/>', 'xmlns="http://d/"', Lexical).

	test(rdf_xml_c14n_3_14, deterministic(Lexical == '<a xmlns:x="http://x/" xmlns:y="http://y/" x:k="v" y:k="w"></a>')) :-
		xml_literal('<a y:k="w" x:k="v" xmlns:y="http://y/" xmlns:x="http://x/"/>', Lexical).

	test(rdf_xml_c14n_3_15, deterministic(Lexical == '<a xml:lang="en"></a>')) :-
		xml_literal('<a xml:lang="en"/>', Lexical).

	test(rdf_xml_c14n_3_16, deterministic(Lexical == '<a xmlns:x="http://x/" k="1" l="2" x:k="3"></a>')) :-
		xml_literal('<a x:k="3" l="2" k="1" xmlns:x="http://x/"/>', Lexical).

	% Unicode support

	test(rdf_xml_unicode_4_01, deterministic(Codes == [0'c, 0'a, 0'f, 0xE9, 32, 0x20AC, 0x1F600]), [condition(current_logtalk_flag(unicode, full))]) :-
		^^file_path('test_files/unicode.rdf', Path),
		parse(file(Path), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes).

	test(rdf_xml_unicode_4_02, deterministic(Codes == [0xE9, 0x1F600, 0x10FFFF]), [condition(current_logtalk_flag(unicode, full))]) :-
		document_codes(['<rdf:Description rdf:about="http://e/s"><ex:p>&#xE9;&#x1F600;&#x10FFFF;</ex:p></rdf:Description>'], Codes0),
		parse(codes(Codes0), [t(_, _, literal(Lexical, _))], [validate_iris(false)]),
		atom_codes(Lexical, Codes).

	test(rdf_xml_unicode_4_03, deterministic(Codes == [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0xE9, 0x1F600]), [condition(current_logtalk_flag(unicode, full))]) :-
		document_codes(['<rdf:Description rdf:about="http://e/', 0xE9, 0x1F600, '"><ex:p>v</ex:p></rdf:Description>'], Codes0),
		parse(codes(Codes0), [t(iri(IRI), _, _)]),
		atom_codes(IRI, Codes).

	test(rdf_xml_unicode_4_04, deterministic(Codes == [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0xE9, 0'x]), [condition(current_logtalk_flag(unicode, full))]) :-
		document_codes(['<rdf:Description rdf:about="http://e/s"><ex:', 0xE9, 'x>v</ex:', 0xE9, 'x></rdf:Description>'], Codes0),
		parse(codes(Codes0), [t(_, iri(IRI), _)]),
		atom_codes(IRI, Codes).

	test(rdf_xml_unicode_4_05, deterministic(Codes == [0x20AC, 0x1F600]), [condition(current_logtalk_flag(unicode, full))]) :-
		document_codes(['<rdf:Description rdf:about="http://e/s" ex:a="', 0x20AC, 0x1F600, '"/>'], Codes0),
		parse(codes(Codes0), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes).

	test(rdf_xml_unicode_4_06, deterministic(Codes == [0xE9]), [condition(current_logtalk_flag(unicode, full))]) :-
		document_codes(['<rdf:Description rdf:about="http://e/s"><ex:p rdf:parseType="Literal">', 0xE9, '</ex:p></rdf:Description>'], Codes0),
		parse(codes(Codes0), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes).

	test(rdf_xml_unicode_4_07, deterministic(length(Statements, 1)), [condition(current_logtalk_flag(unicode, full))]) :-
		atom_codes('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/"><rdf:Description rdf:about="http://e/s"><ex:p>v</ex:p></rdf:Description></rdf:RDF>', Codes0),
		parse(codes([0xFEFF| Codes0]), Statements).

	test(rdf_xml_unicode_4_08, error(syntax_error(rdf(_, _, 'invalid XML character'))), [condition(current_logtalk_flag(unicode, full))]) :-
		document_codes(['<rdf:Description rdf:about="http://e/s"><ex:p>', 0xFFFE, '</ex:p></rdf:Description>'], Codes0),
		parse(codes(Codes0), _).

	% auxiliary predicates

	% a document using the usual namespaces given as a list of atoms and code points
	document_codes(Parts, Codes) :-
		parts_codes(Parts, Codes1),
		atom_codes('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/">', Prefix),
		atom_codes('</rdf:RDF>', Suffix),
		append(Prefix, Codes1, Codes2),
		append(Codes2, Suffix, Codes).

	parts_codes([], []).
	parts_codes([Part| Parts], Codes) :-
		(	integer(Part) ->
			Codes = [Part| Codes1]
		;	atom_codes(Part, PartCodes),
			append(PartCodes, Codes1, Codes)
		),
		parts_codes(Parts, Codes1).

	doc(Body, Document) :-
		atom_concat('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xml:base="http://e/base/">', Body, Document0),
		atom_concat(Document0, '</rdf:RDF>', Document).

	doc_1_2(Body, Document) :-
		atom_concat('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" xml:base="http://e/base/" rdf:version="1.2">', Body, Document0),
		atom_concat(Document0, '</rdf:RDF>', Document).

	parses_to(Body, Expected) :-
		doc(Body, Document),
		parse(atom(Document), Statements0, [bnode_labels(keep)]),
		expand_all(Expected, Expected1),
		sort(Statements0, Statements),
		sort(Expected1, Sorted),
		Statements == Sorted.

	parses_to_1_2(Body, Expected) :-
		doc_1_2(Body, Document),
		parse(atom(Document), Statements0, [bnode_labels(keep)]),
		expand_all(Expected, Expected1),
		sort(Statements0, Statements),
		sort(Expected1, Sorted),
		Statements == Sorted.

	isomorphic_to(Body, Expected) :-
		doc(Body, Document),
		parse(atom(Document), Statements),
		expand_all(Expected, Expected1),
		isomorphic(Statements, Expected1).

	expand_all([], []).
	expand_all([Term| Terms], [Expanded| Expandeds]) :-
		expand(Term, Expanded),
		expand_all(Terms, Expandeds).

	% abbreviations for the terms in the test expectations
	expand(b(Local), iri(IRI)) :-
		!,
		atom_concat('http://e/base/', Local, IRI).
	expand(e(Local), iri(IRI)) :-
		!,
		atom_concat('http://e/', Local, IRI).
	expand(r(Local), iri(IRI)) :-
		!,
		atom_concat('http://www.w3.org/1999/02/22-rdf-syntax-ns#', Local, IRI).
	expand(l(Lexical), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')) :-
		!.
	expand(ll(Lexical, Tag), lang_literal(Lexical, Tag)) :-
		!.
	expand(x(Lexical, Local), literal(Lexical, Datatype)) :-
		!,
		atom_concat('http://www.w3.org/2001/XMLSchema#', Local, Datatype).
	expand(xml(Lexical), literal(Lexical, 'http://www.w3.org/1999/02/22-rdf-syntax-ns#XMLLiteral')) :-
		!.
	expand(Term, Expanded) :-
		compound(Term),
		!,
		Term =.. [Functor| Arguments],
		expand_all(Arguments, Expandeds),
		Expanded =.. [Functor| Expandeds].
	expand(Term, Term).

	read_xml(Atom, Document) :-
		atom_codes(Atom, Codes),
		read(Codes, 100, Document).

	rdf_xml_reader_error(Atom) :-
		parse(atom(Atom), _).

	% the lexical form of the XML literal that results from a document fragment
	xml_literal(Fragment, Lexical) :-
		xml_literal_ns(Fragment, '', Lexical).

	xml_literal_ns(Fragment, Namespaces, Lexical) :-
		atomic_list_concat(['<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:ex="http://e/" ', Namespaces, '><rdf:Description rdf:about="http://e/s"><ex:p rdf:parseType="Literal">', Fragment, '</ex:p></rdf:Description></rdf:RDF>'], Document),
		parse(atom(Document), [t(_, _, literal(Lexical, _))], [validate_iris(false)]).

:- end_object.
