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
		comment is 'Unit tests for the "turtle" library.'
	]).

	cover(turtle(_)).
	cover(turtle_grammar).
	cover(rdf_parser_common(_)).
	cover(rdf_serializer_common(_)).
	cover(rdf_lexical).
	cover(rdf_files).
	cover(rdf_options).

	:- uses(turtle, [
		parse/2, parse/3, parse_to/3, serialize/2, serialize/3
	]).

	:- uses(rdf_isomorphism, [
		isomorphic/2
	]).

	:- uses(list, [
		append/3, length/2, member/2
	]).

	:- uses(integer, [
		between/3
	]).

	cleanup :-
		^^clean_file('test_files/output.ttl').

	test(turtle_syntax_1_01, deterministic(Syntax == turtle)) :-
		turtle::syntax(Syntax).

	% parse/2-3 tests: directives and IRIs

	test(turtle_parse_2_01, deterministic(Statements == [])) :-
		parse(atom(''), Statements).

	test(turtle_parse_2_02, deterministic(Statements == [])) :-
		parse(atom('# comment\n\n  \t\r\n# another'), Statements).

	test(turtle_parse_2_03, deterministic) :-
		parses_to('<http://e/s> <http://e/p> <http://e/o> .', [t(e(s), e(p), e(o))]).

	test(turtle_parse_2_04, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o .', [t(e(s), e(p), e(o))]).

	test(turtle_parse_unicode_prefixed_names_and_blank_node, deterministic) :-
		^^file_path('test_files/unicode-names.ttl', Path),
		turtle(codes)::parse(file(Path), [t(iri(Subject), iri(Predicate), bnode(Label))], [bnode_labels(keep)]),
		atom_codes(Subject, NativeSubjectCodes),
		atom_codes(Predicate, NativePredicateCodes),
		atom_codes(Label, NativeLabelCodes),
		rdf_text(codes)::from_native_codes(NativeSubjectCodes, SubjectCodes),
		rdf_text(codes)::from_native_codes(NativePredicateCodes, PredicateCodes),
		rdf_text(codes)::from_native_codes(NativeLabelCodes, LabelCodes),
		SubjectCodes == [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0xE9],
		PredicateCodes == [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0x732B],
		LabelCodes == [0x72D0].

	test(turtle_parse_relative_iri_with_unicode_base, deterministic) :-
		BaseCodes = [0'h, 0't, 0't, 0'p, 0':, 0'/, 0'/, 0'e, 0'/, 0x732B, 0'/],
		rdf_text(codes)::to_native_codes(BaseCodes, NativeBaseCodes),
		atom_codes(Base, NativeBaseCodes),
		atom_codes('<s> <p> <o> .', Document),
		turtle(codes)::parse(codes(Document), [t(iri(Subject), _, _)], [base(Base)]),
		atom_codes(Subject, NativeSubjectCodes),
		rdf_text(codes)::from_native_codes(NativeSubjectCodes, SubjectCodes),
		append(BaseCodes, [0's], SubjectCodes).

	test(turtle_unicode_error_column, true(UnicodeColumn == AsciiColumn)) :-
		atom_codes('<http://e/s> <http://e/p> "', Prefix),
		atom_codes('" ? .', Suffix),
		append(Prefix, [0xE9| Suffix], UnicodeDocument),
		append(Prefix, [0'x| Suffix], AsciiDocument),
		rdf_text(codes)::to_native_codes(UnicodeDocument, NativeUnicodeDocument),
		rdf_text(codes)::to_native_codes(AsciiDocument, NativeAsciiDocument),
		catch(turtle(codes)::parse(codes(NativeUnicodeDocument), _), error(syntax_error(rdf(_, UnicodeColumn, _)), _), true),
		catch(turtle(codes)::parse(codes(NativeAsciiDocument), _), error(syntax_error(rdf(_, AsciiColumn, _)), _), true),
		integer(UnicodeColumn),
		integer(AsciiColumn).

	test(turtle_parse_2_05, deterministic) :-
		parses_to('PREFIX : <http://e/>\n:s :p :o .', [t(e(s), e(p), e(o))]).

	test(turtle_parse_2_06, deterministic) :-
		parses_to('prefix : <http://e/>\n:s :p :o .', [t(e(s), e(p), e(o))]).

	test(turtle_parse_2_07, deterministic) :-
		parses_to('@prefix ex: <http://e/> .\nex:s ex:p ex:o .', [t(e(s), e(p), e(o))]).

	% a prefix name can be the same as a keyword
	test(turtle_parse_2_08, deterministic) :-
		parses_to('@prefix prefix: <http://e/> .\nprefix:s prefix:p prefix:o .', [t(e(s), e(p), e(o))]).

	test(turtle_parse_2_09, deterministic) :-
		parses_to('@prefix : <http://e/> .\n@prefix : <http://e/other/> .\n:s :p :o .', [t(iri('http://e/other/s'), iri('http://e/other/p'), iri('http://e/other/o'))]).

	test(turtle_parse_2_10, deterministic) :-
		parses_to('@base <http://e/a/> .\n<s> <p> <../o> .', [t(iri('http://e/a/s'), iri('http://e/a/p'), iri('http://e/o'))]).

	test(turtle_parse_2_11, deterministic) :-
		parses_to('BASE <http://e/a/>\n<s> <p> <../o> .', [t(iri('http://e/a/s'), iri('http://e/a/p'), iri('http://e/o'))]).

	test(turtle_parse_2_12, deterministic) :-
		parses_to('@base <http://e/a/> .\n@base <b/> .\n<s> <p> <o> .', [t(iri('http://e/a/b/s'), iri('http://e/a/b/p'), iri('http://e/a/b/o'))]).

	test(turtle_parse_2_13, deterministic) :-
		parses_to('@prefix : <http://e/> .\n@base <http://e/a/> .\n@prefix r: <rel/> .\nr:s r:p r:o .', [t(iri('http://e/a/rel/s'), iri('http://e/a/rel/p'), iri('http://e/a/rel/o'))]).

	test(turtle_parse_2_14, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s a :C .', [t(e(s), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), e('C'))]).

	test(turtle_parse_2_15, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p <#frag> .', [t(e(s), e(p), iri('http://e/#frag'))]).

	% prefixed names: local names

	test(turtle_parse_2_16, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :a.b-c_d:e .', [t(e(s), e(p), e('a.b-c_d:e'))]).

	test(turtle_parse_2_17, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :1a .', [t(e(s), e(p), e('1a'))]).

	test(turtle_parse_2_18, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :a%20b .', [t(e(s), e(p), e('a%20b'))]).

	test(turtle_parse_2_19, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :a\\~b\\.c\\/d .', [t(e(s), e(p), e('a~b.c/d'))]).

	test(turtle_parse_2_20, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p : .', [t(e(s), e(p), iri('http://e/'))]).

	% a trailing full stop is not part of the local name
	test(turtle_parse_2_21, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o.', [t(e(s), e(p), e(o))]).

	test(turtle_parse_2_22, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o\\. .', [t(e(s), e(p), e('o.'))]).

	test(turtle_parse_2_23, deterministic) :-
		parses_to('@prefix a.b: <http://e/> .\na.b:s a.b:p a.b:o .', [t(e(s), e(p), e(o))]).

	% predicate lists, object lists, and blank nodes

	test(turtle_parse_2_24, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o1, :o2 ; :q :o3 ; .', [t(e(s), e(p), e(o1)), t(e(s), e(p), e(o2)), t(e(s), e(q), e(o3))]).

	test(turtle_parse_2_25, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o ;; :q :o3 .', [t(e(s), e(p), e(o)), t(e(s), e(q), e(o3))]).

	test(turtle_parse_2_26, deterministic) :-
		parses_to('@prefix : <http://e/> .\n_:a :p _:b .\n_:b :p _:a .', [t(bnode(a), e(p), bnode(b)), t(bnode(b), e(p), bnode(a))]).

	test(turtle_parse_2_27, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p [] .', [t(e(s), e(p), bnode(a))]).

	test(turtle_parse_2_28, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p [ :q :r ; :t :u ] .', [t(e(s), e(p), bnode(a)), t(bnode(a), e(q), e(r)), t(bnode(a), e(t), e(u))]).

	test(turtle_parse_2_29, deterministic) :-
		parses_to('@prefix : <http://e/> .\n[ :p :o ] :q :r .', [t(bnode(a), e(p), e(o)), t(bnode(a), e(q), e(r))]).

	test(turtle_parse_2_30, deterministic) :-
		parses_to('@prefix : <http://e/> .\n[ :p :o ] .', [t(bnode(a), e(p), e(o))]).

	test(turtle_parse_2_31, deterministic) :-
		parses_to('@prefix : <http://e/> .\n[] :q :r .', [t(bnode(a), e(q), e(r))]).

	test(turtle_parse_2_32, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p [ :q [ :r :o ] ] .', [t(e(s), e(p), bnode(a)), t(bnode(a), e(q), bnode(b)), t(bnode(b), e(r), e(o))]).

	% collections

	test(turtle_parse_2_33, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p () .', [t(e(s), e(p), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'))]).

	test(turtle_parse_2_34, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p ( :a :b ) .', [
			t(e(s), e(p), bnode(l1)),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), e(a)),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), bnode(l2)),
			t(bnode(l2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), e(b)),
			t(bnode(l2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'))
		]).

	test(turtle_parse_2_35, deterministic) :-
		parses_to('@prefix : <http://e/> .\n( :a ) :p :o .', [
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), e(a)),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')),
			t(bnode(l1), e(p), e(o))
		]).

	test(turtle_parse_2_36, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p ( ( :a ) [ :q :r ] ) .', [
			t(e(s), e(p), bnode(l1)),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), bnode(l3)),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), bnode(l2)),
			t(bnode(l3), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), e(a)),
			t(bnode(l3), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')),
			t(bnode(l2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), bnode(b)),
			t(bnode(l2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')),
			t(bnode(b), e(q), e(r))
		]).

	% literals

	test(turtle_parse_2_37, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p "x", \'y\', """z""", \'\'\'w\'\'\' .', [t(e(s), e(p), str(x)), t(e(s), e(p), str(y)), t(e(s), e(p), str(z)), t(e(s), e(p), str(w))]).

	test(turtle_parse_2_38, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p """a\nb""", """a""b""", """a"b""" .', [t(e(s), e(p), str('a\nb')), t(e(s), e(p), str('a""b')), t(e(s), e(p), str('a"b'))]).

	test(turtle_parse_2_39, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p "x"@en-US, "y"^^:dt, "z"^^<http://e/dt2> .', [t(e(s), e(p), lang_literal(x, 'en-us')), t(e(s), e(p), literal(y, 'http://e/dt')), t(e(s), e(p), literal(z, 'http://e/dt2'))]).

	test(turtle_parse_2_40, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p 1, -2, +3, 1.5, -.5, 1e3, 1.5E-3, .5e+1, 1.e2 .', [
			t(e(s), e(p), int('1')), t(e(s), e(p), int('-2')), t(e(s), e(p), int('+3')),
			t(e(s), e(p), literal('1.5', 'http://www.w3.org/2001/XMLSchema#decimal')),
			t(e(s), e(p), literal('-.5', 'http://www.w3.org/2001/XMLSchema#decimal')),
			t(e(s), e(p), literal('1e3', 'http://www.w3.org/2001/XMLSchema#double')),
			t(e(s), e(p), literal('1.5E-3', 'http://www.w3.org/2001/XMLSchema#double')),
			t(e(s), e(p), literal('.5e+1', 'http://www.w3.org/2001/XMLSchema#double')),
			t(e(s), e(p), literal('1.e2', 'http://www.w3.org/2001/XMLSchema#double'))
		]).

	% the full stop that ends a statement is not part of a number
	test(turtle_parse_2_41, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p 1.', [t(e(s), e(p), int('1'))]).

	test(turtle_parse_2_42, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p true, false .', [t(e(s), e(p), literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')), t(e(s), e(p), literal(false, 'http://www.w3.org/2001/XMLSchema#boolean'))]).

	test(turtle_parse_2_43, deterministic) :-
		parses_to('@prefix : <http://e/> .\n@prefix true: <http://e/t/> .\n:s :p true:x, :true, true .', [t(e(s), e(p), iri('http://e/t/x')), t(e(s), e(p), e(true)), t(e(s), e(p), literal(true, 'http://www.w3.org/2001/XMLSchema#boolean'))]).

	test(turtle_parse_2_44, deterministic(Codes == [9, 8, 10, 13, 12, 34, 39, 92, 65])) :-
		parse(atom('@prefix : <http://e/> .\n:s :p "\\t\\b\\n\\r\\f\\"\\\'\\\\\\u0041" .'), [t(_, _, literal(Lexical, _))]),
		atom_codes(Lexical, Codes).

	% comments and white space

	test(turtle_parse_2_45, deterministic) :-
		parses_to('@prefix : <http://e/> . # comment\n:s # comment\n :p # comment\n :o # comment\n . # comment', [t(e(s), e(p), e(o))]).

	test(turtle_parse_2_46, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p "x" @en , "1" ^^ :dt .', [t(e(s), e(p), lang_literal(x, en)), t(e(s), e(p), literal('1', 'http://e/dt'))]).

	% blank node labels

	test(turtle_parse_3_01, deterministic(Statements == [t(bnode(x1), iri('http://e/p'), bnode(x2))])) :-
		parse(atom('_:a <http://e/p> [] .'), Statements0, [bnode_prefix(x)]),
		Statements0 = [t(S, P, _)],
		Statements = [t(S, P, bnode(x2))].

	test(turtle_parse_3_02, deterministic(Statements == [t(bnode(a), iri('http://e/p'), bnode(b))])) :-
		parse(atom('_:a <http://e/p> _:b .'), Statements, [bnode_labels(keep)]).

	test(turtle_parse_3_03, deterministic) :-
		parse(atom('<http://e/s> <http://e/p> [] .'), [t(_, _, bnode(Label))], [bnode_prefix(x)]),
		Label == x1.

	% parse/2-3 tests: RDF 1.2

	test(turtle_parse_2_47, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p <<( :a :b :c )>> .', [t(e(s), e(p), triple_term(e(a), e(b), e(c)))]).

	test(turtle_parse_2_48, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p <<( _:x :b <<( :a :b "1"^^<http://www.w3.org/2001/XMLSchema#integer> )>> )>> .', [t(e(s), e(p), triple_term(bnode(x), e(b), triple_term(e(a), e(b), int('1'))))]).

	test(turtle_parse_2_49, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p "x"@ar--rtl .', [t(e(s), e(p), dir_lang_literal(x, ar, rtl))]).

	test(turtle_parse_2_50, deterministic) :-
		parses_to('@prefix : <http://e/> .\n<< :a :b :c >> :q :z .', [
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(a), e(b), e(c))),
			t(bnode(r), e(q), e(z))
		]).

	test(turtle_parse_2_51, deterministic) :-
		parses_to('@prefix : <http://e/> .\n<< :a :b :c ~ :r >> :q :z .', [
			t(e(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(a), e(b), e(c))),
			t(e(r), e(q), e(z))
		]).

	test(turtle_parse_2_52, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p << :a :b :c >> .', [
			t(e(s), e(p), bnode(r)),
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(a), e(b), e(c)))
		]).

	test(turtle_parse_2_53, deterministic) :-
		parses_to('@prefix : <http://e/> .\n<< << :a :b :c >> :b2 :c2 >> :q :z .', [
			t(bnode(r1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(a), e(b), e(c))),
			t(bnode(r2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(bnode(r1), e(b2), e(c2))),
			t(bnode(r2), e(q), e(z))
		]).

	test(turtle_parse_2_54, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o ~ :r .', [
			t(e(s), e(p), e(o)),
			t(e(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o)))
		]).

	test(turtle_parse_2_55, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o ~ .', [
			t(e(s), e(p), e(o)),
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o)))
		]).

	test(turtle_parse_2_56, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o {| :q :v |} .', [
			t(e(s), e(p), e(o)),
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o))),
			t(bnode(r), e(q), e(v))
		]).

	test(turtle_parse_2_57, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o ~ :r {| :q :v ; :q2 :v2 |} .', [
			t(e(s), e(p), e(o)),
			t(e(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o))),
			t(e(r), e(q), e(v)),
			t(e(r), e(q2), e(v2))
		]).

	test(turtle_parse_2_58, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o1 ~ :r1, :o2 {| :q :v |} .', [
			t(e(s), e(p), e(o1)),
			t(e(r1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o1))),
			t(e(s), e(p), e(o2)),
			t(bnode(r2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o2))),
			t(bnode(r2), e(q), e(v))
		]).

	test(turtle_parse_2_59, deterministic) :-
		parses_to('@prefix : <http://e/> .\n:s :p :o ~ :r1 ~ :r2 .', [
			t(e(s), e(p), e(o)),
			t(e(r1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o))),
			t(e(r2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(e(s), e(p), e(o)))
		]).

	test(turtle_parse_2_60, deterministic) :-
		parses_to('@prefix : <http://e/> .\n<< [] :b _:x >> :q :z .', [
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(bnode(a), e(b), bnode(x))),
			t(bnode(r), e(q), e(z))
		]).

	% version directives

	test(turtle_parse_2_61, deterministic) :-
		parses_to('VERSION "1.2"\n@prefix : <http://e/> .\n:s :p :o .', [t(e(s), e(p), e(o))]).

	test(turtle_parse_2_62, deterministic) :-
		parses_to('@version "1.2" .\n@prefix : <http://e/> .\n:s :p :o .', [t(e(s), e(p), e(o))]).

	test(turtle_parse_2_63, deterministic) :-
		parses_to('@version \'1.2-basic\' .\nVERSION "1.2"\n@prefix : <http://e/> .\n:s :p :o .\nversion "1.2"\n:s :p :o2 .', [t(e(s), e(p), e(o)), t(e(s), e(p), e(o2))]).

	test(turtle_parse_2_64, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('VERSION "3.0"\n'), _).

	test(turtle_parse_2_65, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('VERSION 1.2\n'), _).

	test(turtle_parse_2_66, error(syntax_error(rdf(_, _, _)))) :-
		parse(atom('@version "1.2"\n'), _).

	test(turtle_parse_2_67, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.1"\n<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .\n'), _).

	test(turtle_parse_2_68, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.1"\n<< <http://e/a> <http://e/b> <http://e/c> >> <http://e/p> <http://e/o> .\n'), _).

	test(turtle_parse_2_69, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.1"\n<http://e/s> <http://e/p> <http://e/o> {| <http://e/q> <http://e/v> |} .\n'), _).

	test(turtle_parse_2_70, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.1"\n<http://e/s> <http://e/p> "x"@en--ltr .\n'), _).

	test(turtle_parse_2_71, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('VERSION "1.2-basic"\n<http://e/s> <http://e/p> <http://e/o> ~ <http://e/r> .\n'), _).

	test(turtle_parse_2_72, deterministic(length(Statements, 1))) :-
		parse(atom('VERSION "1.2-basic"\n<http://e/s> <http://e/p> "x"@en--ltr .\n'), Statements).

	test(turtle_parse_3_04, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), _, [version('1.1')]).

	test(turtle_parse_3_05, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> ~ <http://e/r> .'), _, [version('1.1')]).

	test(turtle_parse_3_06, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), _, [version('1.2-basic')]).

	test(turtle_parse_3_07, deterministic(length(Statements, 1))) :-
		parse(atom('VERSION "1.1"\n<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .'), Statements, [version('1.2')]).

	% parse/2-3 tests: options

	test(turtle_parse_3_08, deterministic(Statements == [t(iri('http://e/a/s'), iri('http://e/a/p'), iri('http://e/a/o'))])) :-
		parse(atom('<s> <p> <o> .'), Statements, [base('http://e/a/')]).

	test(turtle_parse_3_09, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<s> <p> <o> .'), _).

	test(turtle_parse_3_10, deterministic(Statements == [t(iri(s), iri(p), iri(o))])) :-
		parse(atom('<s> <p> <o> .'), Statements, [validate_iris(false)]).

	test(turtle_parse_3_11, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "abc"^^<http://www.w3.org/2001/XMLSchema#integer> .'), _, [validate_datatypes(true)]).

	test(turtle_parse_3_12, deterministic(length(Statements, 1))) :-
		parse(atom('<http://e/s> <http://e/p> "abc"^^<http://www.w3.org/2001/XMLSchema#integer> .'), Statements).

	test(turtle_parse_3_13, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> abc .'), _, [validate_datatypes(true)]).

	test(turtle_parse_3_14, error(domain_error(option, foo(bar)))) :-
		parse(atom(''), _, [foo(bar)]).

	test(turtle_parse_3_15, error(instantiation_error)) :-
		parse(atom(''), _, _).

	test(turtle_parse_3_16, error(domain_error(option, base('a b')))) :-
		parse(atom(''), _, [base('a b')]).

	% sources

	test(turtle_parse_2_73, deterministic(length(Statements, 13))) :-
		^^file_path('test_files/sample.ttl', Path),
		parse(file(Path), Statements).

	test(turtle_parse_2_74, deterministic) :-
		^^file_path('test_files/sample.ttl', Path),
		parse(file(Path), Statements0),
		open(Path, read, Stream),
		parse(stream(Stream), Statements),
		close(Stream),
		isomorphic(Statements0, Statements).

	test(turtle_parse_2_75, deterministic(length(Statements, 1))) :-
		atom_codes('<http://e/s> <http://e/p> <http://e/o> .', Codes),
		parse(codes(Codes), Statements).

	test(turtle_parse_2_76, deterministic(length(Statements, 1))) :-
		atom_chars('<http://e/s> <http://e/p> <http://e/o> .', Chars),
		parse(chars(Chars), Statements).

	test(turtle_parse_2_77, error(instantiation_error)) :-
		parse(_, _).

	test(turtle_parse_2_78, error(domain_error(rdf_source, foo(bar)))) :-
		parse(foo(bar), _).

	% syntax errors

	test(turtle_parse_2_79, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o>'), _).

	test(turtle_parse_2_80, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> .\n<http://e/s> <http://e/p> .\n'), _).

	test(turtle_parse_2_81, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom(':s :p :o .'), _).

	test(turtle_parse_2_82, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('@prefix : <http://e/> .\n:s :p ex:o .'), _).

	test(turtle_parse_2_83, error(syntax_error(rdf(3, _, _)))) :-
		parse(atom('@prefix : <http://e/> .\n\n:s :p ex:o .'), _).

	test(turtle_parse_2_84, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('"s" <http://e/p> <http://e/o> .'), _).

	test(turtle_parse_2_85, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> "p" <http://e/o> .'), _).

	test(turtle_parse_2_86, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> ( <http://e/o> .'), _).

	test(turtle_parse_2_87, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> [ <http://e/q> <http://e/o> .'), _).

	test(turtle_parse_2_88, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "unterminated .'), _).

	test(turtle_parse_2_89, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> """unterminated .'), _).

	test(turtle_parse_2_90, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> 1e .'), _).

	test(turtle_parse_2_91, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> + .'), _).

	test(turtle_parse_2_92, error(syntax_error(rdf(2, _, _)))) :-
		parse(atom('@prefix : <http://e/> .\n:s :p :a%zz .'), _).

	test(turtle_parse_2_93, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> ) .'), _).

	test(turtle_parse_2_94, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<< <http://e/a> <http://e/b> <http://e/c> .'), _).

	test(turtle_parse_2_95, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> {| <http://e/q> <http://e/v> .'), _).

	test(turtle_parse_2_96, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/o> { .'), _).

	test(turtle_parse_2_97, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<<( <http://e/a> <http://e/b> <http://e/c> )>> <http://e/p> <http://e/o> .'), _).

	test(turtle_parse_2_98, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('@foo <http://e/> .'), _).

	test(turtle_parse_2_99, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('@prefix : <http://e/>'), _).

	test(turtle_parse_2_100, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('@prefix a <http://e/> .'), _).

	% syntax errors are reported at the start of the offending token

	test(turtle_parse_2_101, error(syntax_error(rdf(2, 7, _)))) :-
		parse(atom('@prefix : <http://e/> .\n:s :p "a"@1 .'), _).

	test(turtle_parse_2_102, error(syntax_error(rdf(1, 1, _)))) :-
		parse(atom('x:s <http://e/p> <http://e/o> .'), _).

	test(turtle_parse_2_103, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "x"^^<http://www.w3.org/2001/XMLSchema#integer> .'), _, [validate_datatypes(true)]).

	test(turtle_parse_2_104, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> _: .'), _).

	test(turtle_parse_2_105, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> "abc'), _).

	test(turtle_parse_2_106, error(syntax_error(rdf(1, 27, _)))) :-
		parse(atom('<http://e/s> <http://e/p> <http://e/a b> .'), _).

	% generated blank node labels do not clash with kept labels

	test(turtle_parse_2_107, deterministic(Statements == Expected)) :-
		parse(atom('_:b1 <http://e/p> [ <http://e/q> <http://e/o> ] .'), Statements0, [bnode_labels(keep)]),
		sort(Statements0, Statements),
		sort([t(bnode(b1), iri('http://e/p'), bnode(b2)), t(bnode(b2), iri('http://e/q'), iri('http://e/o'))], Expected).

	test(turtle_parse_2_108, error(syntax_error(rdf(1, _, _)))) :-
		parse(atom('<http://e/s> <http://e/p> [ <http://e/q> <http://e/o> ], _:b1 .'), _, [bnode_labels(keep)]).

	test(turtle_parse_2_109, deterministic(Statements == Expected)) :-
		parse(atom('_:b1 <http://e/p> _:b1, [ <http://e/q> <http://e/o> ] .'), Statements0, [bnode_labels(keep), bnode_prefix(b)]),
		sort(Statements0, Statements),
		sort([t(bnode(b1), iri('http://e/p'), bnode(b1)), t(bnode(b1), iri('http://e/p'), bnode(b2)), t(bnode(b2), iri('http://e/q'), iri('http://e/o'))], Expected).

	% parse_to/3 tests

	test(turtle_parse_to_3_01, deterministic(Events == [begin, prefix('', 'http://e/'), base('http://e/a/'), statement(t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))), end])) :-
		parse_to(atom('@prefix : <http://e/> .\n@base <http://e/a/> .\n:s :p :o .'), ttl_test_handler, []),
		ttl_test_handler::events(Events).

	test(turtle_parse_to_3_02, deterministic(Events == [begin, version('1.2'), end])) :-
		parse_to(atom('VERSION "1.2"\n'), ttl_test_handler, []),
		ttl_test_handler::events(Events).

	test(turtle_parse_to_3_03, deterministic(Events == [begin, version('1.1'), prefix(ex, 'http://e/'), end])) :-
		parse_to(atom('PREFIX ex: <http://e/>\n'), ttl_test_handler, [version('1.1')]),
		ttl_test_handler::events(Events).

	test(turtle_parse_to_3_04, deterministic(Events == [begin])) :-
		catch(parse_to(atom('<http://e/s> <http://e/p> .'), ttl_test_handler, []), error(syntax_error(_), _), true),
		ttl_test_handler::events(Events).

	test(turtle_parse_to_3_05, error(existence_error(object, non_existing_handler))) :-
		parse_to(atom(''), non_existing_handler, []).

	% serialize/2-3 tests: plain

	test(turtle_serialize_2_01, deterministic(Atom == '')) :-
		serialize(atom(Atom), []).

	test(turtle_serialize_2_02, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))]).

	test(turtle_serialize_2_03, deterministic(Atom == '<http://e/s> a <http://e/C> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/C'))]).

	test(turtle_serialize_2_04, deterministic(Atom == '@prefix e: <http://e/> .\n@prefix x: <http://e/x/> .\n\ne:s e:p x:o .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/x/o'))], [prefixes([e-'http://e/', x-'http://e/x/'])]).

	% prefixed names use percent-encoded sequences and the escapes of the PN_LOCAL production
	test(turtle_serialize_2_05, deterministic(Atom == '@prefix e: <http://e/> .\n\ne:s e:p e:a%20b .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a%20b'))], [prefixes([e-'http://e/'])]).

	test(turtle_serialize_2_06, deterministic(Atom == '@base <http://e/a/> .\n\n<s> <p> <../o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/a/s'), iri('http://e/a/p'), iri('http://e/o'))], [base('http://e/a/')]).

	test(turtle_serialize_2_07, deterministic(Atom == '_:b1 <http://e/p> "x"@en .\n')) :-
		serialize(atom(Atom), [t(bnode(b1), iri('http://e/p'), lang_literal(x, en))]).

	test(turtle_serialize_2_08, deterministic(Atom == '<http://e/s> <http://e/p> 1, 1.5, 1.5E3, true, "1"^^<http://e/dt>, "a b" .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')),
			t(iri('http://e/s'), iri('http://e/p'), literal('1.5', 'http://www.w3.org/2001/XMLSchema#decimal')),
			t(iri('http://e/s'), iri('http://e/p'), literal('1.5E3', 'http://www.w3.org/2001/XMLSchema#double')),
			t(iri('http://e/s'), iri('http://e/p'), literal(true, 'http://www.w3.org/2001/XMLSchema#boolean')),
			t(iri('http://e/s'), iri('http://e/p'), literal('1', 'http://e/dt')),
			t(iri('http://e/s'), iri('http://e/p'), literal('a b', 'http://www.w3.org/2001/XMLSchema#string'))
		], [pretty(true)]).

	test(turtle_serialize_2_09, error(domain_error(rdf_statement, q(iri(s), iri(p), iri(o), iri(g))))) :-
		serialize(atom(_), [q(iri(s), iri(p), iri(o), iri(g))]).

	test(turtle_serialize_2_10, deterministic(Atom == 'VERSION "1.2"\n<http://e/s> <http://e/p> <<( <http://e/a> <http://e/b> <http://e/c> )>> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))], [version('1.2')]).

	test(turtle_serialize_2_11, deterministic(Atom == '<http://e/a> <http://e/p> <http://e/o> .\n<http://e/b> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/b'), iri('http://e/p'), iri('http://e/o')), t(iri('http://e/a'), iri('http://e/p'), iri('http://e/o'))], [order(sorted)]).

	% serialize/2-3 tests: pretty

	test(turtle_serialize_2_12, deterministic(Atom == '<http://e/s> a <http://e/C>, <http://e/D> ;\n    <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/C')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), iri('http://e/D'))
		], [pretty(true)]).

	test(turtle_serialize_2_13, deterministic(Atom == '<http://e/s1> <http://e/p> <http://e/o> .\n\n<http://e/s2> <http://e/p> <http://e/o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s1'), iri('http://e/p'), iri('http://e/o')), t(iri('http://e/s2'), iri('http://e/p'), iri('http://e/o'))], [pretty(true)]).

	% blank nodes that occur once as objects are written as property lists
	test(turtle_serialize_2_14, deterministic(Atom == '<http://e/s> <http://e/p> [ <http://e/q> <http://e/o> ; <http://e/r> [ <http://e/t> 1 ] ] .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://e/p'), bnode(a)),
			t(bnode(a), iri('http://e/q'), iri('http://e/o')),
			t(bnode(a), iri('http://e/r'), bnode(b)),
			t(bnode(b), iri('http://e/t'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer'))
		], [pretty(true)]).

	% blank nodes that occur more than once are not abbreviated
	test(turtle_serialize_2_16, deterministic) :-
		Triples = [
			t(iri('http://e/s'), iri('http://e/p'), bnode(a)),
			t(iri('http://e/s'), iri('http://e/q'), bnode(a)),
			t(bnode(a), iri('http://e/q'), iri('http://e/o'))
		],
		serialize(atom(Atom), Triples, [pretty(true)]),
		\+ \+ sub_atom(Atom, _, _, _, '_:a'),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	% blank nodes in cycles are not abbreviated
	test(turtle_serialize_2_17, deterministic) :-
		Triples = [
			t(bnode(a), iri('http://e/p'), bnode(b)),
			t(bnode(b), iri('http://e/p'), bnode(a))
		],
		serialize(atom(Atom), Triples, [pretty(true)]),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	test(turtle_serialize_2_18, deterministic) :-
		Triples = [t(bnode(a), iri('http://e/p'), bnode(a))],
		serialize(atom(Atom), Triples, [pretty(true)]),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	% blank nodes with no statements as subject
	test(turtle_serialize_2_19, deterministic(Atom == '<http://e/s> <http://e/p> [] .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), bnode(a))], [pretty(true)]).

	% blank nodes inside triple terms are not abbreviated
	test(turtle_serialize_2_20, deterministic) :-
		Triples = [
			t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), bnode(x))),
			t(iri('http://e/s'), iri('http://e/q'), bnode(x))
		],
		serialize(atom(Atom), Triples, [pretty(true)]),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	% collections
	test(turtle_serialize_2_21, deterministic(Atom == '<http://e/s> <http://e/p> ( 1 <http://e/a> "x" ) .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://e/p'), bnode(l1)),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), literal('1', 'http://www.w3.org/2001/XMLSchema#integer')),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), bnode(l2)),
			t(bnode(l2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), iri('http://e/a')),
			t(bnode(l2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), bnode(l3)),
			t(bnode(l3), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), literal(x, 'http://www.w3.org/2001/XMLSchema#string')),
			t(bnode(l3), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'))
		], [pretty(true)]).

	test(turtle_serialize_2_22, deterministic(Atom == '<http://e/s> <http://e/p> () .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'))], [pretty(true)]).

	% an incomplete collection is written as a property list
	test(turtle_serialize_2_23, deterministic) :-
		Triples = [
			t(iri('http://e/s'), iri('http://e/p'), bnode(l1)),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), iri('http://e/a')),
			t(bnode(l1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://e/b'))
		],
		serialize(atom(Atom), Triples, [pretty(true)]),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	test(turtle_serialize_2_24, deterministic(Atom == '@prefix e: <http://e/> .\n\ne:s e:p e:o, e:o2 ;\n    e:q [ e:r e:o3 ] .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/s'), iri('http://e/q'), bnode(a)),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2')),
			t(bnode(a), iri('http://e/r'), iri('http://e/o3'))
		], [pretty(true), prefixes([e-'http://e/'])]).

	test(turtle_serialize_2_25, deterministic) :-
		Triples = [t(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(x, ar, rtl)), t(iri('http://e/s'), iri('http://e/p'), triple_term(iri('http://e/a'), iri('http://e/b'), iri('http://e/c')))],
		serialize(atom(Atom), Triples, [pretty(true), version('1.2')]),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	test(turtle_serialize_2_26, error(domain_error(rdf_statement, t(iri(s), iri(p), triple_term(iri(a), iri(b), iri(c)))))) :-
		serialize(atom(_), [t(iri(s), iri(p), triple_term(iri(a), iri(b), iri(c)))], [version('1.1')]).

	test(turtle_serialize_2_28, deterministic) :-
		^^file_path('test_files/output.ttl', Path),
		^^file_path('test_files/sample.ttl', Sample),
		parse(file(Sample), Triples),
		serialize(file(Path), Triples, [pretty(true), prefixes([ex-'http://example.org/ex/'])]),
		parse(file(Path), Triples1),
		isomorphic(Triples, Triples1).

	% local names are written using escapes

	test(turtle_serialize_2_29, deterministic(Atom == '@prefix e: <http://e/> .\n\ne:s e:p e:a.b, e:a\\., e:\\-x, e:a\\/b, e:a\\#b, e:1, e: .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a.b')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a.')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/-x')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a/b')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a#b')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/1')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/'))
		], [prefixes([e-'http://e/']), pretty(true)]).

	test(turtle_serialize_2_30, deterministic) :-
		Triples = [
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a.b')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a.')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/-x')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a/b?c=d&e=f#g')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/a(b)*+,;=!$~_@')),
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/'))
		],
		serialize(atom(Atom), Triples, [prefixes([e-'http://e/'])]),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	% SPARQL-style directives

	test(turtle_serialize_2_31, deterministic(Atom == 'PREFIX e: <http://e/>\n\ne:s e:p e:o .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], [prefixes([e-'http://e/']), directive_style(sparql)]).

	test(turtle_serialize_2_32, deterministic(Atom == 'BASE <http://e/>\n\n<s> <p> <o> .\n')) :-
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))], [base('http://e/'), directive_style(sparql)]).

	test(turtle_serialize_2_33, deterministic) :-
		Triples = [t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))],
		serialize(atom(Atom), Triples, [prefixes([e-'http://e/']), base('http://e/'), directive_style(sparql)]),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	test(turtle_serialize_2_34, error(domain_error(option, directive_style(foo)))) :-
		serialize(atom(_), [], [directive_style(foo)]).

	% long strings in pretty mode

	test(turtle_null_literal_round_trip, true(Codes == [0, 10, 0xE9])) :-
		Lexical = [0, 10, 0xE9],
		Triples = [t(iri('http://e/s'), iri('http://e/p'), lang_literal(Lexical, en))],
		turtle(codes)::serialize(codes(Serialized), Triples, [pretty(true)]),
		turtle(codes)::parse(codes(Serialized), [t(_, _, lang_literal(Parsed, en))]),
		Codes = Parsed.

	test(turtle_parse_file_null_literal, true(Codes == [0, 0xE9])) :-
		^^file_path('test_files/null-literal.txt', Path),
		turtle(codes)::parse(file(Path), [t(_, _, lang_literal(Lexical, en))]),
		Codes = Lexical.

	test(turtle_parse_file_bom_null_literal, true(Codes == [0, 0xE9])) :-
		^^file_path('test_files/null-literal-bom.txt', Path),
		turtle(codes)::parse(file(Path), [t(_, _, lang_literal(Lexical, en))]),
		Codes = Lexical.

	test(turtle_parse_binary_stream_null_literal, true(Codes == [0, 0xE9]), [condition(current_logtalk_flag(prolog_dialect, gnu))]) :-
		^^file_path('test_files/null-literal.txt', Path),
		open(Path, read, Stream, [type(binary)]),
		turtle(codes)::parse(stream(Stream), [t(_, _, lang_literal(Lexical, en))]),
		close(Stream),
		Codes = Lexical.

	test(turtle_serialize_2_35, deterministic(Atom == '<http://e/s> <http://e/p> """say \\"hi\\"\nand\\\\more""" .\n')) :-
		atom_codes(Lexical, [0's, 0'a, 0'y, 32, 0'", 0'h, 0'i, 0'", 10, 0'a, 0'n, 0'd, 0'\\, 0'm, 0'o, 0'r, 0'e]),
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))], [pretty(true)]).

	test(turtle_serialize_2_36, deterministic(Atom == '<http://e/s> <http://e/p> "a\\nb" .\n')) :-
		atom_codes(Lexical, [0'a, 10, 0'b]),
		serialize(atom(Atom), [t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string'))]).

	test(turtle_serialize_2_37, deterministic) :-
		atom_codes(Lexical, [0'a, 10, 13, 9, 0'", 0'", 0'", 10]),
		Triples = [
			t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')),
			t(iri('http://e/s'), iri('http://e/p'), lang_literal(Lexical, en)),
			t(iri('http://e/s'), iri('http://e/p'), literal(Lexical, 'http://e/dt'))
		],
		serialize(atom(Atom), Triples, [pretty(true)]),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	% reifiers and annotations in pretty mode

	test(turtle_serialize_2_38, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> {| <http://e/q> <http://e/v> |} .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
			t(bnode(r), iri('http://e/q'), iri('http://e/v'))
		], [pretty(true)]).

	test(turtle_serialize_2_39, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> ~ <http://e/r> .\n\n<http://e/r> <http://e/q> <http://e/v> .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			t(iri('http://e/r'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
			t(iri('http://e/r'), iri('http://e/q'), iri('http://e/v'))
		], [pretty(true)]).

	test(turtle_serialize_2_40, deterministic(Atom == '<http://e/s> <http://e/p> <http://e/o> ~ .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')))
		], [pretty(true)]).

	test(turtle_serialize_2_41, deterministic(Atom == '<http://e/r> <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( <http://e/s> <http://e/p> <http://e/o> )>> .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/r'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')))
		], [pretty(true)]).

	test(turtle_serialize_2_42, deterministic) :-
		forall(
			member(Triples, [
				[
					t(iri('http://e/s'), iri('http://e/p'), iri('http://e/o')),
					t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
					t(bnode(r), iri('http://e/q'), bnode(x)),
					t(bnode(x), iri('http://e/q'), iri('http://e/v'))
				],
				[
					t(bnode(a), iri('http://e/p'), iri('http://e/o')),
					t(bnode(r1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(bnode(a), iri('http://e/p'), iri('http://e/o'))),
					t(bnode(r2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(bnode(a), iri('http://e/p'), iri('http://e/o'))),
					t(bnode(r1), iri('http://e/q'), iri('http://e/v')),
					t(iri('http://e/z'), iri('http://e/links'), bnode(r2))
				],
				[
					t(iri('http://e/s'), iri('http://e/p'), bnode(o)),
					t(bnode(o), iri('http://e/q'), iri('http://e/v')),
					t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), bnode(o))),
					t(bnode(r), iri('http://e/confidence'), literal('0.9', 'http://www.w3.org/2001/XMLSchema#decimal')),
					t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/u'), iri('http://e/p'), iri('http://e/o')))
				],
				[
					t(bnode(c1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), iri('http://e/a')),
					t(bnode(c1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil')),
					t(iri('http://e/s'), iri('http://e/p'), bnode(c1)),
					t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(bnode(c1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), iri('http://e/a')))
				]
			]),
			(	serialize(atom(Atom), Triples, [pretty(true)]),
				parse(atom(Atom), Triples1),
				isomorphic(Triples, Triples1)
			)
		).

	% reifying triples as subjects in pretty mode

	test(turtle_serialize_2_43, deterministic(Atom == '<< <http://e/s> <http://e/p> <http://e/o> >> <http://e/q> <http://e/v> .\n')) :-
		serialize(atom(Atom), [
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
			t(bnode(r), iri('http://e/q'), iri('http://e/v'))
		], [pretty(true)]).

	test(turtle_serialize_2_44, deterministic(Atom == '<< <http://e/s> <http://e/p> <http://e/o> ~ <http://e/r> >> <http://e/q> <http://e/v> ;\n    <http://e/q2> "x" .\n')) :-
		serialize(atom(Atom), [
			t(iri('http://e/r'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
			t(iri('http://e/r'), iri('http://e/q'), iri('http://e/v')),
			t(iri('http://e/r'), iri('http://e/q2'), literal(x, 'http://www.w3.org/2001/XMLSchema#string'))
		], [pretty(true)]).

	% a blank node reifier that is used elsewhere must keep its label
	test(turtle_serialize_2_45, deterministic) :-
		Triples = [
			t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
			t(bnode(r), iri('http://e/q'), iri('http://e/v')),
			t(iri('http://e/z1'), iri('http://e/links'), bnode(r)),
			t(iri('http://e/z2'), iri('http://e/links'), bnode(r))
		],
		serialize(atom(Atom), Triples, [pretty(true)]),
		once(sub_atom(Atom, _, _, _, '<< <http://e/s> <http://e/p> <http://e/o> ~ _:r >> <http://e/q> <http://e/v> .')),
		parse(atom(Atom), Triples1),
		isomorphic(Triples, Triples1).

	test(turtle_serialize_2_46, deterministic) :-
		forall(
			member(Triples, [
				[
					t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'), lang_literal(hello, en))),
					t(bnode(r), iri('http://e/q'), iri('http://e/v'))
				],
				[
					t(bnode(r), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(bnode(a), iri('http://e/p'), triple_term(iri('http://e/s'), iri('http://e/p'), dir_lang_literal(hello, ar, rtl)))),
					t(bnode(r), iri('http://e/q'), bnode(a))
				],
				[
					t(iri('http://e/r'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o1'))),
					t(iri('http://e/r'), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o2'))),
					t(iri('http://e/r'), iri('http://e/q'), iri('http://e/v'))
				],
				[
					t(bnode(r2), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(bnode(r1), iri('http://e/p'), iri('http://e/o'))),
					t(bnode(r1), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(iri('http://e/s'), iri('http://e/p'), iri('http://e/o'))),
					t(bnode(r1), iri('http://e/q'), iri('http://e/v')),
					t(bnode(r2), iri('http://e/q'), iri('http://e/v'))
				]
			]),
			(	serialize(atom(Atom), Triples, [pretty(true)]),
				sub_atom(Atom, 0, _, _, '<<'),
				parse(atom(Atom), Triples1),
				isomorphic(Triples, Triples1)
			)
		).

	% round trip tests

	test(turtle_round_trip_1_01, deterministic) :-
		^^file_path('test_files/sample.ttl', Path),
		parse(file(Path), Triples0),
		serialize(atom(Atom), Triples0),
		parse(atom(Atom), Triples),
		isomorphic(Triples0, Triples).

	test(turtle_round_trip_1_02, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_triples(N, Triples),
				serialize(atom(Atom), Triples),
				parse(atom(Atom), Triples1),
				isomorphic(Triples, Triples1)
			)
		).

	test(turtle_round_trip_1_03, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_triples(N, Triples),
				serialize(atom(Atom), Triples, [pretty(true), prefixes([ex-'http://example.org/'])]),
				parse(atom(Atom), Triples1),
				isomorphic(Triples, Triples1)
			)
		).

	test(turtle_round_trip_1_04, deterministic) :-
		forall(
			between(1, 30, N),
			(	arbitrary_triples(N, Triples),
				serialize(atom(Atom), Triples, [pretty(true), order(sorted), base('http://example.org/')]),
				parse(atom(Atom), Triples1),
				isomorphic(Triples, Triples1)
			)
		).

	% auxiliary predicates

	arbitrary_triples(_, Triples) :-
		type::arbitrary(list(rdf_triple), Triples).

	parses_to(Text, Expected) :-
		parses_to(Text, Expected, []).

	% documents without a prefix declaration are parsed with the empty prefix declared for http://e/
	parses_to(Text, Expected0, Options) :-
		parse(atom(Text), Triples, [base('http://e/')| Options]),
		expand_triples(Expected0, Expected),
		isomorphic(Triples, Expected).

	expand_triples([], []).
	expand_triples([Triple0| Triples0], [Triple| Triples]) :-
		expand(Triple0, Triple),
		expand_triples(Triples0, Triples).

	expand(Term0, Term) :-
		(	var(Term0) ->
			Term = Term0
		;	Term0 = e(Name) ->
			atom_concat('http://e/', Name, IRI),
			Term = iri(IRI)
		;	Term0 = str(Lexical) ->
			Term = literal(Lexical, 'http://www.w3.org/2001/XMLSchema#string')
		;	Term0 = int(Lexical) ->
			Term = literal(Lexical, 'http://www.w3.org/2001/XMLSchema#integer')
		;	compound(Term0) ->
			Term0 =.. [Functor| Arguments0],
			expand_arguments(Arguments0, Arguments),
			Term =.. [Functor| Arguments]
		;	Term = Term0
		).

	expand_arguments([], []).
	expand_arguments([Argument0| Arguments0], [Argument| Arguments]) :-
		expand(Argument0, Argument),
		expand_arguments(Arguments0, Arguments).

:- end_object.
