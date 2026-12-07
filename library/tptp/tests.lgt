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
		comment is 'Unit tests for the "tptp" library.'
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	:- uses(os, [
		directory_files/2, resolve_command_path/2, operating_system_type/1,
		temporary_directory/1, delete_file/1
	]).

	:- uses(list, [
		append/3, last/2, length/2, member/2, memberchk/2, nth1/3
	]).

	:- uses(integer, [
		between/3
	]).

	cover(tptp).
	cover(tptp_lexer).
	cover(tptp_parser).
	cover(tptp_writer).
	cover(tptp_output).
	cover(tptp_process).
	cover(tptp_expansion).
	cover(tptp_vampire).
	cover(tptp_eprover).

	% lexer tests

	test(tptp_lexer_words_and_variables, deterministic(Summary == [word-p, variable-'X', word-'hello world', word-'it\'s', word-'a\\b', end-none])) :-
		tokens('p X \'hello world\' \'it\\\'s\' \'a\\\\b\'', Summary).

	test(tptp_lexer_quoted_lower_word_is_a_word, deterministic(Summary == [word-abc, end-none])) :-
		tokens('\'abc\'', Summary).

	test(tptp_lexer_distinct_object, deterministic(Summary == [distinct-'a "b" c', end-none])) :-
		tokens('"a \\"b\\" c"', Summary).

	test(tptp_lexer_dollar_words, deterministic(Summary == [dollar-'$true', dollar-'$$sys', dollar-'$tType', end-none])) :-
		tokens('$true $$sys $tType', Summary).

	test(tptp_lexer_numbers, deterministic(Summary == [integer-12, integer-(-3), integer-4, rational-(1/2), rational-(-1/3), real-'1.5', real-'-2.5e-3', real-'1e5', real-'1e+5', end-none])) :-
		tokens('12 -3 +4 1/2 -1/3 1.5 -2.5e-3 1e5 1E+5', Summary).

	test(tptp_lexer_integer_followed_by_period, deterministic(Summary == [integer-1, punctuation-'.', end-none])) :-
		tokens('1.', Summary).

	test(tptp_lexer_punctuation, deterministic(Atom == '<~> <=> <= => ~| ~& != !> = ! ? ~ & | ( ) [ ] , : > *')) :-
		% punctuation atoms are not written as arguments (some of them are operators)
		atom_codes('<~> <=> <= => ~| ~& != !> = ! ? ~ & | ( ) [ ] , : > *', Codes),
		tptp_lexer::tokens(Codes, Tokens),
		punctuation_text(Tokens, Atom).

	test(tptp_lexer_extended_punctuation, deterministic(Atom == '--> @+ @- ?* << == := !! ?? @@+ @@- @=')) :-
		atom_codes('--> @+ @- ?* << == := !! ?? @@+ @@- @=', Codes),
		tptp_lexer::tokens(Codes, Tokens),
		punctuation_text(Tokens, Atom).

	test(tptp_lexer_comments, deterministic(Summary == [comment-(line-' a line'), word-a, comment-((block)-' a\nblock '), word-b, end-none])) :-
		tokens('% a line\na /* a\nblock */ b', Summary).

	test(tptp_lexer_positions, deterministic) :-
		atom_codes('fof( \n  a\n/*x\n*/b', Codes),
		tptp_lexer::tokens(Codes, Tokens),
		Tokens = [token(word, fof, L1, C1), token(punctuation, '(', L2, C2), token(word, a, L3, C3), token(comment, _, L4, C4), token(word, b, L5, C5), token(end, _, _, _)],
		assertion(L1-C1 == 1-1),
		assertion(L2-C2 == 1-4),
		assertion(L3-C3 == 2-3),
		assertion(L4-C4 == 3-1),
		% the block comment spans two lines
		assertion(L5-C5 == 4-3).

	test(tptp_lexer_unterminated_quoted, error(syntax_error(tptp(1, 1, unterminated_quoted_text)))) :-
		tokens('\'abc', _).

	test(tptp_lexer_unterminated_block_comment, error(syntax_error(tptp(1, 3, unterminated_block_comment)))) :-
		tokens('a /* abc', _).

	test(tptp_lexer_unexpected_character, error(syntax_error(tptp(1, 3, unexpected_character('#'))))) :-
		tokens('a #', _).

	test(tptp_lexer_invalid_dollar_word, error(syntax_error(tptp(1, 1, invalid_dollar_word)))) :-
		tokens('$ x', _).

	test(tptp_lexer_not_codes, error(type_error(codes, foo))) :-
		tptp_lexer::tokens(foo, _).

	% parser tests: annotated formulae

	test(tptp_parser_atoms_and_terms, deterministic(Item == annotated(fof, a, axiom, atom(p, [var('X'), fun(f, [fun(c, []), integer(1), rational(1, 2), real('1.5'), distinct_object(obj)]), fun('$sum', [integer(1), integer(2)])]), none))) :-
		parse_item('fof(a, axiom, p(X, f(c, 1, 1/2, 1.5, "obj"), $sum(1, 2))).', Item).

	test(tptp_parser_constants_and_defined_atoms, deterministic(Item == annotated(fof, a, axiom, and([atom(p, []), atom('$true', []), atom('$less', [integer(1), integer(2)])]), none))) :-
		parse_item('fof(a, axiom, (p & $true & $less(1, 2))).', Item).

	test(tptp_parser_equality, deterministic(Item == annotated(fof, a, axiom, and([equal(fun(f, [var('X')]), fun(a, [])), not_equal(var('X'), var('Y')), not(equal(fun(a, []), fun(b, [])))]), none))) :-
		parse_item('fof(a, axiom, (f(X) = a & X != Y & ~ a = b)).', Item).

	test(tptp_parser_all_connectives, deterministic) :-
		parse_formula(fof, 'p => q', implies(atom(p, []), atom(q, []))),
		parse_formula(fof, 'p <= q', implied_by(atom(p, []), atom(q, []))),
		parse_formula(fof, 'p <=> q', equiv(atom(p, []), atom(q, []))),
		parse_formula(fof, 'p <~> q', xor(atom(p, []), atom(q, []))),
		parse_formula(fof, 'p ~| q', nor(atom(p, []), atom(q, []))),
		parse_formula(fof, 'p ~& q', nand(atom(p, []), atom(q, []))).

	test(tptp_parser_associative_chains_are_flat, deterministic) :-
		parse_formula(fof, 'p & q & r', and([atom(p, []), atom(q, []), atom(r, [])])),
		parse_formula(fof, 'p | q | r | s', or([atom(p, []), atom(q, []), atom(r, []), atom(s, [])])).

	test(tptp_parser_parentheses_are_kept_as_nesting, deterministic) :-
		parse_formula(fof, '(p & q) & r', and([and([atom(p, []), atom(q, [])]), atom(r, [])])),
		parse_formula(fof, 'p & (q & r)', and([atom(p, []), and([atom(q, []), atom(r, [])])])),
		parse_formula(fof, '((p))', atom(p, [])).

	test(tptp_parser_negation, deterministic) :-
		parse_formula(fof, '~ ~ p', not(not(atom(p, [])))),
		parse_formula(fof, '~ (p | q)', not(or([atom(p, []), atom(q, [])]))).

	test(tptp_parser_quantifiers, deterministic) :-
		parse_formula(fof, '! [X, Y] : ? [Z] : p(X, Y, Z)', forall([var('X'), var('Y')], exists([var('Z')], atom(p, [var('X'), var('Y'), var('Z')])))),
		% the body of a quantifier is a unitary formula
		parse_formula(fof, '! [X] : p(X) & q', and([forall([var('X')], atom(p, [var('X')])), atom(q, [])])),
		parse_formula(fof, '! [X] : (p(X) & q)', forall([var('X')], and([atom(p, [var('X')]), atom(q, [])]))).

	test(tptp_parser_negated_quantifier, deterministic) :-
		parse_formula(fof, '~ ! [X] : (p(X) | q)', not(forall([var('X')], or([atom(p, [var('X')]), atom(q, [])])))).

	test(tptp_parser_roles_and_names, deterministic) :-
		parse_item('fof(\'Hello World\', hypothesis, p).', annotated(fof, 'Hello World', hypothesis, atom(p, []), none)),
		parse_item('fof(42, negated_conjecture, p).', annotated(fof, 42, negated_conjecture, atom(p, []), none)),
		parse_item('fof(\'abc\', plain, p).', annotated(fof, abc, plain, atom(p, []), none)).

	test(tptp_parser_cnf_clauses, deterministic) :-
		parse_item('cnf(c1, axiom, (p(X) | ~ q(X, f(Y)))).', annotated(cnf, c1, axiom, or([atom(p, [var('X')]), not(atom(q, [var('X'), fun(f, [var('Y')])]))]), none)),
		parse_item('cnf(c2, axiom, ~ p).', annotated(cnf, c2, axiom, not(atom(p, [])), none)),
		parse_item('cnf(c3, axiom, a != b | X = Y).', annotated(cnf, c3, axiom, or([not_equal(fun(a, []), fun(b, [])), equal(var('X'), var('Y'))]), none)).

	test(tptp_parser_tff_types, deterministic) :-
		parse_item('tff(t1, type, list: $tType).', annotated(tff, t1, type, type(list, fun('$tType', [])), none)),
		parse_item('tff(t2, type, nil: list).', annotated(tff, t2, type, type(nil, fun(list, [])), none)),
		parse_item('tff(t3, type, len: list > $int).', annotated(tff, t3, type, type(len, mapping([fun(list, [])], fun('$int', []))), none)),
		parse_item('tff(t4, type, f: ($int * $i) > $o).', annotated(tff, t4, type, type(f, mapping([fun('$int', []), fun('$i', [])], fun('$o', []))), none)),
		parse_item('tff(t5, type, (p: $o)).', annotated(tff, t5, type, type(p, fun('$o', [])), none)),
		parse_item('tff(t6, type, g: (($int * $int)) > $int).', annotated(tff, t6, type, type(g, mapping([fun('$int', []), fun('$int', [])], fun('$int', []))), none)).

	test(tptp_parser_tff_typed_quantifiers, deterministic) :-
		parse_formula(tff, '! [X: $int, Y] : $less(X, Y)', forall([var('X', fun('$int', [])), var('Y')], atom('$less', [var('X'), var('Y')]))).

	test(tptp_parser_tff_formula, deterministic) :-
		parse_item('tff(a, axiom, ![L: list]: ($greater(len(L), -1))).', annotated(tff, a, axiom, forall([var('L', fun(list, []))], atom('$greater', [fun(len, [var('L')]), integer(-1)])), none)).

	test(tptp_parser_tff1_polymorphic_type, deterministic(Item == annotated(tff, poly, type, type(identity, forall_type([var('A', fun('$tType', []))], mapping([var('A')], var('A')))), none))) :-
		parse_item('tff(poly,type,identity: !>[A: $tType]: (A > A)).', Item).

	test(tptp_parser_tff_tuples_conditionals_and_lets, deterministic) :-
		parse_formula(tff, '[a,b] = [c,d]', equal(tuple([fun(a, []), fun(b, [])]), tuple([fun(c, []), fun(d, [])]))),
		parse_formula(tff, '$ite(p(X), a, b)', conditional(atom(p, [var('X')]), fun(a, []), fun(b, []))),
		parse_formula(tff, '$let([a: $int], [a := 1], p(a))', let([typing(a, fun('$int', []))], [assignment(fun(a, []), integer(1))], fun(p, [fun(a, [])]))).

	test(tptp_parser_thf_application_lambda_and_types, deterministic) :-
		parse_formula(thf, 'p @ a @ (q @ b)', apply(apply(fun(p, []), fun(a, [])), apply(fun(q, []), fun(b, [])))),
		parse_formula(thf, '^ [X: $i]: (p @ X)', lambda([var('X', fun('$i', []))], apply(fun(p, []), var('X')))),
		parse_item('thf(t,type,id: !>[A: $tType]: A > A).', annotated(thf, t, type, type(id, forall_type([var('A', fun('$tType', []))], mapping([var('A')], var('A')))), none)).

	test(tptp_parser_tcf_and_tpi, deterministic) :-
		parse_item('tcf(c,plain,![X: $int]: (p(X) | ~q(X))).', annotated(tcf, c, plain, forall([var('X', fun('$int', []))], or([atom(p, [var('X')]), not(atom(q, [var('X')]))])), none)),
		parse_item('tcf(t,type,(a: $int)).', annotated(tcf, t, type, typing(a, fun('$int', [])), none)),
		parse_item('tpi(1,execute,\'STATUS\' = \'/bin/prover\').', annotated(tpi, 1, execute, equal(fun('STATUS', []), fun('/bin/prover', [])), none)).

	% annotations

	test(tptp_parser_source_only, deterministic(Item == annotated(fof, a, axiom, atom(p, []), source(fun(file, [fun('Axioms/SET001-0.ax', []), fun(a, [])]))))) :-
		parse_item('fof(a, axiom, p, file(\'Axioms/SET001-0.ax\', a)).', Item).

	test(tptp_parser_source_and_useful_info, deterministic(Item == annotated(fof, a, plain, atom(p, []), source(fun(inference, [fun(resolution, []), [fun(status, [fun(thm, [])])], [fun(b, []), integer(3)]]), [fun(iquote, [fun(text, [])])])))) :-
		parse_item('fof(a, plain, p, inference(resolution, [status(thm)], [b, 3]), [iquote(text)]).', Item).

	test(tptp_parser_general_terms, deterministic) :-
		parse_item('fof(a, plain, p, introduced(definition, [new_symbols(definition, [X0, \'c\']), 1.5, a:b, "o"])).', annotated(fof, a, plain, atom(p, []), source(fun(introduced, [fun(definition, []), [fun(new_symbols, [fun(definition, []), [var('X0'), fun(c, [])]]), real('1.5'), colon(fun(a, []), fun(b, [])), distinct_object(o)]])))).

	test(tptp_parser_formula_data, deterministic) :-
		parse_item('fof(a, plain, p, introduced(definition, [$fof(p | q), $cnf(~ r), $fot(f(a))])).', annotated(fof, a, plain, atom(p, []), source(fun(introduced, [fun(definition, []), [formula_data(fof, or([atom(p, []), atom(q, [])])), formula_data(cnf, not(atom(r, []))), formula_data(fot, fun(f, [fun(a, [])]))]])))).

	test(tptp_parser_thf_formula_data, deterministic(Item == annotated(fof, a, plain, atom(p, []), source(formula_data(thf, apply(fun(f, []), fun(a, []))))))) :-
		parse_item('fof(a,plain,p,$thf(f @ a)).', Item).

	test(tptp_parser_empty_list, deterministic(Item == annotated(fof, a, plain, atom(p, []), source(fun(inference, [fun(rule, []), [], []]))))) :-
		parse_item('fof(a, plain, p, inference(rule, [], [])).', Item).

	% include directives, comments, and multiple items

	test(tptp_parser_include, deterministic(Items == [include('Axioms/SET001-0.ax', all), include('f.ax', [a, 2, 'B c'])])) :-
		tptp::parse(atom('include(\'Axioms/SET001-0.ax\').\ninclude(\'f.ax\', [a, 2, \'B c\']).'), Items).

	test(tptp_parser_comments_are_discarded, deterministic(Items == [annotated(fof, a, axiom, atom(p, []), none)])) :-
		tptp::parse(atom('% comment\nfof(a, axiom, /* inside */ p). % trailing\n/* block */'), Items).

	test(tptp_parser_comments_option, deterministic(Items == [comment(line, ' comment'), annotated(fof, a, axiom, atom(p, []), none), comment(line, ' trailing'), comment(block, ' block ')])) :-
		tptp::parse(atom('% comment\nfof(a, axiom, /* inside */ p). % trailing\n/* block */'), Items, [comments(true)]).

	test(tptp_parser_empty_input, deterministic(Items == [])) :-
		tptp::parse(atom(''), Items).

	test(tptp_parser_only_comments, deterministic(Items == [])) :-
		tptp::parse(atom('% only a comment\n'), Items).

	% parser errors

	test(tptp_parser_error_mixed_connectives_in_parentheses, error(syntax_error(tptp(1, 22, expected(')'))))) :-
		tptp::parse(atom('fof(a, axiom, (p & q | r)).'), _).

	test(tptp_parser_error_unparenthesized_mix, error(syntax_error(tptp(_, _, _)))) :-
		tptp::parse(atom('fof(a, axiom, p & q | r).'), _).

	test(tptp_parser_error_missing_period, error(syntax_error(tptp(_, _, unexpected_end_of_input)))) :-
		tptp::parse(atom('fof(a, axiom, p)'), _).

	test(tptp_parser_error_unsupported_language, error(syntax_error(tptp(1, 1, unsupported_statement(fpi))))) :-
		tptp::parse(atom('fpi(a, axiom, p).'), _).

	test(tptp_parser_error_variable_as_atom, error(syntax_error(tptp(1, 15, expected(atomic_formula))))) :-
		tptp::parse(atom('fof(a, axiom, X).'), _).

	test(tptp_parser_error_number_as_atom, error(syntax_error(tptp(_, _, expected(atomic_formula))))) :-
		tptp::parse(atom('fof(a, axiom, 1).'), _).

	test(tptp_parser_error_invalid_clause, error(syntax_error(tptp(1, 15, invalid_clause)))) :-
		tptp::parse(atom('cnf(a, axiom, ! [X] : p(X)).'), _).

	test(tptp_parser_error_cnf_connective, error(syntax_error(tptp(_, _, invalid_clause)))) :-
		tptp::parse(atom('cnf(a, axiom, (p => q)).'), _).

	test(tptp_parser_error_missing_comma, error(syntax_error(tptp(_, _, expected(',')))))	:-
		tptp::parse(atom('fof(a axiom, p).'), _).

	test(tptp_parser_error_unexpected_token_after_period, error(syntax_error(tptp(_, _, _)))) :-
		tptp::parse(atom('fof(a, axiom, p) q.'), _).

	test(tptp_parser_error_empty_quantifier_variables, error(syntax_error(tptp(_, _, expected(variable))))) :-
		tptp::parse(atom('fof(a, axiom, ! [] : p).'), _).

	test(tptp_parser_error_untyped_fof_colon, error(syntax_error(tptp(_, _, _)))) :-
		tptp::parse(atom('fof(a, axiom, ! [X: $int] : p(X)).'), _).

	test(tptp_parser_error_position, error(syntax_error(tptp(2, 7, expected(')'))))) :-
		tptp::parse(atom('fof(a, axiom,\n  p(a b)).'), _).

	test(tptp_parser_error_invalid_formula_language, error(domain_error(tptp_language, fpi))) :-
		tptp::parse_formula(fpi, atom('p'), _).

	test(tptp_parser_error_trailing_formula_tokens, error(syntax_error(tptp(_, _, unexpected_token)))) :-
		tptp::parse_formula(fof, atom('p q'), _).

	test(tptp_parser_error_cnf_formula_data, error(syntax_error(tptp(_, _, invalid_clause)))) :-
		tptp::parse(atom('fof(a, plain, p, $cnf(p & q)).'), _).

	% writer tests

	test(tptp_writer_formulas, deterministic) :-
		generate_formula(forall([var('X')], implies(atom(man, [var('X')]), atom(mortal, [var('X')]))), '! [X] : (man(X) => mortal(X))'),
		generate_formula(and([atom(p, []), atom(q, []), or([atom(r, []), not(atom(s, []))])]), 'p & q & (r | ~ s)'),
		generate_formula(equal(fun(f, [var('X')]), fun(a, [])), 'f(X) = a'),
		generate_formula(not_equal(var('X'), var('Y')), 'X != Y'),
		generate_formula(not(equal(var('X'), var('Y'))), '~ X = Y').

	test(tptp_writer_parenthesization, deterministic) :-
		generate_formula(not(and([atom(p, []), atom(q, [])])), '~ (p & q)'),
		generate_formula(forall([var('X')], and([atom(p, [var('X')]), atom(q, [])])), '! [X] : (p(X) & q)'),
		generate_formula(and([forall([var('X')], atom(p, [var('X')])), atom(q, [])]), '! [X] : p(X) & q'),
		generate_formula(implies(implies(atom(p, []), atom(q, [])), atom(r, [])), '(p => q) => r'),
		generate_formula(and([and([atom(p, []), atom(q, [])]), atom(r, [])]), '(p & q) & r').

	test(tptp_writer_all_connectives, deterministic) :-
		generate_formula(implied_by(atom(p, []), atom(q, [])), 'p <= q'),
		generate_formula(equiv(atom(p, []), atom(q, [])), 'p <=> q'),
		generate_formula(xor(atom(p, []), atom(q, [])), 'p <~> q'),
		generate_formula(nor(atom(p, []), atom(q, [])), 'p ~| q'),
		generate_formula(nand(atom(p, []), atom(q, [])), 'p ~& q').

	test(tptp_writer_terms, deterministic) :-
		generate_formula(atom(p, [integer(-1), rational(-1, 2), real('1.5e-3'), distinct_object('a "b" \\ c'), fun('$sum', [integer(1), integer(2)])]), 'p(-1,-1/2,1.5e-3,"a \\"b\\" \\\\ c",$sum(1,2))').

	test(tptp_writer_quoted_atoms, deterministic) :-
		generate_formula(atom('Hello World', [fun('it\'s', []), fun('a\\b', []), fun('Upper', []), fun('1abc', []), fun(a_B1, [])]), '\'Hello World\'(\'it\\\'s\',\'a\\\\b\',\'Upper\',\'1abc\',a_B1)').

	test(tptp_writer_typed_variables, deterministic) :-
		generate_formula(forall([var('X', fun('$int', [])), var('Y', fun(list, []))], atom(p, [var('X'), var('Y')])), '! [X: $int, Y: list] : p(X,Y)').

	test(tptp_writer_standalone_terms_and_types, deterministic) :-
		generate_formula(fun(f, [fun(a, []), var('X')]), 'f(a,X)'),
		generate_formula(real('1E+5'), '1e+5'),
		generate_formula(tuple([fun(a, []), integer(1)]), '[a,1]'),
		generate_formula(mapping([fun('$int', []), fun('$i', [])], fun('$o', [])), '($int * $i) > $o'),
		generate_formula(forall_type([var('A', fun('$tType', []))], mapping([var('A')], var('A'))), '!> [A: $tType] : (A > A)'),
		generate_formula(lambda([var('X', fun('$i', []))], apply(fun(p, []), var('X'))), '^ [X: $i] : (p @ X)').

	test(tptp_writer_mapping_types, deterministic) :-
		tptp_writer::generate([annotated(tff, f, type, type(f, mapping([fun('$int', []), fun('$i', [])], fun('$o', []))), none), annotated(tff, g, type, type(g, mapping([fun(list, [])], fun('$int', []))), none)], Codes),
		atom_codes(Atom, Codes),
		assertion(Atom == 'tff(f,type,f: ($int * $i) > $o).\ntff(g,type,g: list > $int).\n').

	test(tptp_writer_annotated_formulas, deterministic) :-
		tptp_writer::generate([annotated(fof, a, axiom, atom(p, []), none), annotated(cnf, 'B c', plain, or([atom(p, []), not(atom(q, []))]), source(fun(file, [fun('f.p', []), fun(a, [])]))), annotated(fof, 3, plain, atom(p, []), source(fun(inference, [fun(rule, []), [fun(status, [fun(thm, [])])], [fun(a, []), fun(b, [])]]), [fun(x, [])]))], Codes),
		atom_codes(Atom, Codes),
		assertion(Atom == 'fof(a,axiom,(p)).\ncnf(\'B c\',plain,(p | ~ q),file(\'f.p\',a)).\nfof(3,plain,(p),inference(rule,[status(thm)],[a,b]),[x]).\n').

	test(tptp_writer_extended_languages_round_trip, deterministic) :-
		Items = [
			annotated(tff, tuple, axiom, equal(tuple([fun(a, []), fun(b, [])]), tuple([fun(c, []), fun(d, [])])), none),
			annotated(thf, application, axiom, apply(apply(fun(p, []), fun(a, [])), fun(b, [])), none),
			annotated(tcf, clause, plain, forall([var('X', fun('$int', []))], or([atom(p, [var('X')]), not(atom(q, [var('X')]))])), none),
			annotated(tpi, command, command, atom(execute, [fun(self, [])]), none)
		],
		tptp::generate(atom(Source), Items),
		tptp::parse(atom(Source), Items).

	test(tptp_lexer_error_empty_quoted_atom, error(syntax_error(tptp(1, 15, empty_quoted_atom)))) :-
		tptp::parse(atom('fof(a,axiom,p(\'\')).'), _).

	test(tptp_lexer_error_empty_distinct_object, error(syntax_error(tptp(1, 15, empty_distinct_object)))) :-
		tptp::parse(atom('fof(a,axiom,p("")).'), _).

	test(tptp_writer_error_empty_distinct_object, error(domain_error(tptp_term, distinct_object('')))) :-
		tptp::generate(atom(_), [annotated(fof, a, axiom, atom(p, [distinct_object('')]), none)]).

	test(tptp_lexer_error_integer_leading_zeros, error(syntax_error(tptp(1, 15, leading_zeros)))) :-
		tptp::parse(atom('fof(a,axiom,p(007)).'), _).

	test(tptp_lexer_error_negative_integer_leading_zeros, error(syntax_error(tptp(1, 15, leading_zeros)))) :-
		tptp::parse(atom('fof(a,axiom,p(-01)).'), _).

	test(tptp_lexer_error_rational_leading_zeros, error(syntax_error(tptp(1, 15, leading_zeros)))) :-
		tptp::parse(atom('fof(a,axiom,p(1/02)).'), _).

	test(tptp_lexer_error_decimal_fraction_leading_zeros, error(syntax_error(tptp(1, 15, leading_zeros)))) :-
		tptp::parse(atom('fof(a,axiom,p(01.5)).'), _).

	test(tptp_lexer_error_name_leading_zeros, error(syntax_error(tptp(1, 5, leading_zeros)))) :-
		tptp::parse(atom('fof(01,axiom,p).'), _).

	test(tptp_lexer_zero_and_fraction_digits_with_zeros, deterministic(Items == [annotated(fof, a, axiom, atom(p, [integer(0), integer(0), rational(0, 5), real('0.007'), real('007e5'), real('1.5e007')]), none)])) :-
		tptp::parse(atom('fof(a,axiom,p(0,-0,0/5,0.007,007e5,1.5e007)).'), Items).

	test(tptp_lexer_error_zero_denominator, error(syntax_error(tptp(1, 15, invalid_rational_denominator)))) :-
		tptp::parse(atom('fof(a,axiom,p(1/0)).'), _).

	test(tptp_parser_tff_parenthesized_formula_equality, deterministic(Items == [
		annotated(tff, a, axiom, equal(and([atom(p, []), atom(q, [])]), fun(c, [])), none),
		annotated(tff, b, axiom, not_equal(not(atom(p, [])), fun(c, [])), none),
		annotated(tff, c, axiom, equal(atom(a, []), fun(c, [])), none)
	])) :-
		tptp::parse(atom('tff(a,axiom,(p&q)=c). tff(b,axiom,(~p)!=c). tff(c,axiom,(a)=c).'), Items).

	test(tptp_parser_thf_quantifier_body_excludes_application, deterministic(Items == [
		annotated(thf, a, axiom, apply(forall([var('X', fun('$i', []))], fun(p, [])), var('X')), none),
		annotated(thf, b, axiom, apply(lambda([var('X', fun('$i', []))], fun(f, [])), fun(a, [])), none),
		annotated(thf, c, axiom, forall([var('X', fun('$i', []))], equal(var('X'), fun(a, []))), none),
		annotated(thf, d, axiom, forall([var('X', fun('$i', []))], apply(fun(p, []), var('X'))), none)
	])) :-
		tptp::parse(atom('thf(a,axiom,![X:$i]:p@X). thf(b,axiom,^[X:$i]:f@a). thf(c,axiom,![X:$i]:X=a). thf(d,axiom,![X:$i]:(p@X)).'), Items).

	test(tptp_parser_tff_subtype, deterministic(Items == [
		annotated(tff, s1, axiom, subtype(fun(a, []), fun(b, [])), none),
		annotated(tff, s2, type, subtype(fun(list, [var('A')]), fun('$i', [])), none),
		annotated(tff, f, axiom, atom(p, [fun(a, [])]), none)
	])) :-
		tptp::parse(atom('tff(s1,axiom,a<<b). tff(s2,type,list(A)<<$i). tff(f,axiom,p(a)).'), Items).

	test(tptp_parser_tff_subtype_missing_right_type, error(syntax_error(tptp(1, _, expected(type))))) :-
		tptp::parse(atom('tff(s,axiom,a<<).'), _).

	test(tptp_writer_tff_subtype_round_trip, deterministic(Source == 'tff(s,axiom,a << list(b)).\n')) :-
		Items = [annotated(tff, s, axiom, subtype(fun(a, []), fun(list, [fun(b, [])])), none)],
		tptp::generate(atom(Source), Items),
		tptp::parse(atom(Source), Items).

	test(tptp_writer_error_tff_subtype_of_mapping, error(domain_error(tptp_type, mapping(_, _)))) :-
		tptp::generate(atom(_), [annotated(tff, s, axiom, subtype(mapping([fun(a, [])], fun(b, [])), fun(c, [])), none)]).

	test(tptp_parser_thf_parenthesized_defined_terms, deterministic(Item == annotated(thf, a, axiom, apply(fun('!!', []), fun(p, [])), none))) :-
		tptp::parse(atom('thf(a,axiom,(!!)@p).'), [Item]).

	test(tptp_parser_thf_parenthesized_connective, deterministic(Item == annotated(thf, a, axiom, apply(connective('~'), fun(p, [])), none))) :-
		tptp::parse(atom('thf(a,axiom,(~)@p).'), [Item]).

	test(tptp_parser_thf_parenthesized_non_formula, error(syntax_error(tptp(1, _, expected(thf_formula))))) :-
		tptp::parse(atom('thf(a,axiom,(:)).'), _).

	test(tptp_writer_tff_formula_equality_round_trip, deterministic) :-
		Items = [
			annotated(tff, a, axiom, equal(and([atom(p, []), atom(q, [])]), fun(c, [])), none),
			annotated(tff, b, axiom, not_equal(forall([var('X', fun('$i', []))], atom(p, [var('X')])), fun(c, [])), none),
			annotated(tff, c, axiom, equal(fun(c, []), or([atom(p, []), atom(q, [])])), none)
		],
		tptp::generate(atom(Source), Items),
		tptp::parse(atom(Source), Items).

	test(tptp_writer_thf_type_parentheses, deterministic) :-
		forall(
			member(Type, [
				mapping([mapping([fun(a, [])], fun(b, []))], fun(c, [])),
				mapping([fun(a, [])], mapping([fun(b, [])], fun(c, []))),
				mapping([fun(a, []), fun(b, [])], mapping([fun(c, [])], fun(d, []))),
				mapping([fun(a, [])], product([fun(b, []), fun(c, [])])),
				product([mapping([fun(a, [])], fun(b, [])), fun(c, [])]),
				union(mapping([fun(a, [])], fun(b, [])), fun(c, [])),
				apply(fun(list, []), mapping([fun(a, [])], fun(b, []))),
				mapping([apply(fun(list, []), var('A'))], fun('$o', [])),
				tuple_type([mapping([fun(a, [])], fun(b, [])), fun(c, [])]),
				mapping([forall_type([var('A', fun('$tType', []))], mapping([var('A')], var('A')))], fun(c, [])),
				mapping([fun(a, [])], exists_type([var('A', fun('$tType', []))], var('A')))
			]),
			assertion(type_round_trips(Type))
		).

	test(tptp_writer_thf_nested_mapping_text, deterministic(Text == 'thf(t,type,f: (a > b) > c).\n')) :-
		tptp::generate(atom(Text), [annotated(thf, t, type, type(f, mapping([mapping([fun(a, [])], fun(b, []))], fun(c, []))), none)]).

	test(tptp_writer_thf_product_of_mapping_text, deterministic(Text == 'thf(t,type,f: (a > b) * c).\n')) :-
		tptp::generate(atom(Text), [annotated(thf, t, type, type(f, product([mapping([fun(a, [])], fun(b, [])), fun(c, [])])), none)]).

	test(tptp_writer_thf_type_quantifier_formula_round_trip, deterministic) :-
		Items = [
			annotated(thf, a, axiom, forall_type([var('A', fun('$tType', []))], equal(apply(fun(c, []), var('A')), apply(fun(c, []), var('A')))), none),
			annotated(thf, b, axiom, exists_type([var('A', fun('$tType', []))], apply(fun(p, []), var('A'))), none)
		],
		tptp::generate(atom(Source), Items),
		tptp::parse(atom(Source), Items).

	test(tptp_writer_thf_type_quantifier_standalone, deterministic) :-
		tptp::generate_formula(atom(Type), forall_type([var('A', fun('$tType', []))], mapping([var('A')], var('A')))),
		assertion(Type == '!> [A: $tType] : (A > A)'),
		tptp::generate_formula(atom(Formula), forall_type([var('A', fun('$tType', []))], equal(fun(a, []), fun(a, [])))),
		assertion(Formula == '!> [A: $tType] : (a = a)').

	test(tptp_writer_tcf_nested_quantifiers_round_trip, deterministic(Source == 'tcf(a,axiom,! [X: $i] : ! [Y: $i] : (p(X) | q(Y))).\n')) :-
		Items = [annotated(tcf, a, axiom, forall([var('X', fun('$i', []))], forall([var('Y', fun('$i', []))], or([atom(p, [var('X')]), atom(q, [var('Y')])]))), none)],
		tptp::generate(atom(Source), Items),
		tptp::parse(atom(Source), Items).

	test(tptp_writer_dollar_words_in_names_roles_and_type_symbols, deterministic) :-
		Items = [
			annotated(fof, '$name', '$role', atom(p, []), none),
			annotated(tff, t, type, type('$symbol', fun('$i', [])), none),
			annotated(tff, a, axiom, atom('$less', [integer(1), integer(2)]), none)
		],
		tptp::generate(atom(Source), Items),
		assertion(Source == 'fof(\'$name\',\'$role\',(p)).\ntff(t,type,\'$symbol\': $i).\ntff(a,axiom,($less(1,2))).\n'),
		tptp::parse(atom(Source), Items).

	test(tptp_writer_error_tff_tuple_in_fof, error(domain_error(tptp_term, tuple([fun(a, [])])))) :-
		tptp::generate(atom(_), [annotated(fof, a, axiom, atom(p, [tuple([fun(a, [])])]), none)]).

	test(tptp_writer_general_terms, deterministic) :-
		tptp_writer::generate([annotated(fof, a, plain, atom(p, []), source(fun(introduced, [fun(definition, []), [colon(fun(a, []), fun(b, [])), formula_data(fof, or([atom(p, []), atom(q, [])])), formula_data(fot, fun(f, [fun(a, [])])), var('X'), integer(1), real('2.5'), distinct_object(o)]])))], Codes),
		atom_codes(Atom, Codes),
		assertion(Atom == 'fof(a,plain,(p),introduced(definition,[a:b,$fof(p | q),$fot(f(a)),X,1,2.5,"o"])).\n').

	test(tptp_writer_includes_and_comments, deterministic) :-
		tptp_writer::generate([include('Axioms/SET001-0.ax', all), include('f.ax', [a, 2, 'B c']), comment(line, 'one\ntwo'), comment(block, ' block ')], Codes),
		atom_codes(Atom, Codes),
		assertion(Atom == 'include(\'Axioms/SET001-0.ax\').\ninclude(\'f.ax\',[a,2,\'B c\']).\n%one\n%two\n/* block */\n').

	test(tptp_writer_empty, deterministic(Atom == '')) :-
		tptp::generate(atom(Atom), []).

	test(tptp_writer_error_invalid_item, error(domain_error(tptp_item, foo))) :-
		tptp::generate(atom(_), [foo]).

	test(tptp_writer_error_invalid_include_names, error(domain_error(tptp_name_list, foo))) :-
		tptp::generate(atom(_), [include('f.p', foo)]).

	test(tptp_writer_error_invalid_language, error(domain_error(tptp_language, fpi))) :-
		tptp::generate(atom(_), [annotated(fpi, a, axiom, atom(p, []), none)]).

	test(tptp_writer_error_invalid_variable_name, error(domain_error(tptp_variable_name, x))) :-
		tptp::generate_formula(atom(_), forall([var(x)], atom(p, []))).

	test(tptp_writer_error_invalid_formula, error(domain_error(tptp_formula, foo(a)))) :-
		tptp::generate_formula(atom(_), foo(a)).

	test(tptp_writer_error_binary_with_one_operand, error(domain_error(tptp_formula, '&'-[_]))) :-
		tptp::generate_formula(atom(_), and([atom(p, [])])).

	test(tptp_writer_error_invalid_clause, error(domain_error(tptp_clause, forall([var('X')], atom(p, []))))) :-
		tptp::generate(atom(_), [annotated(cnf, a, axiom, forall([var('X')], atom(p, [])), none)]).

	test(tptp_writer_error_cnf_formula_data, error(domain_error(tptp_clause, and([atom(p, []), atom(q, [])])))) :-
		tptp::generate(atom(_), [annotated(fof, a, plain, atom(p, []), source(formula_data(cnf, and([atom(p, []), atom(q, [])]))))]).

	test(tptp_writer_error_typed_fof_variable, error(domain_error(tptp_variable, var('X', fun('$int', []))))) :-
		tptp::generate(atom(_), [annotated(fof, a, axiom, forall([var('X', fun('$int', []))], atom(p, [var('X')])), none)]).

	test(tptp_writer_error_nested_mapping, error(domain_error(tptp_type, mapping([mapping([fun(a, [])], fun(b, []))], fun(c, []))))) :-
		tptp::generate(atom(_), [annotated(tff, a, type, type(f, mapping([mapping([fun(a, [])], fun(b, []))], fun(c, []))), none)]).

	test(tptp_writer_error_empty_atom, error(domain_error(tptp_atomic_word, ''))) :-
		tptp::generate_formula(atom(_), atom('', [])).

	test(tptp_writer_error_invalid_annotations, error(domain_error(tptp_annotations, foo))) :-
		tptp::generate(atom(_), [annotated(fof, a, axiom, atom(p, []), foo)]).

	test(tptp_writer_error_invalid_real, error(domain_error(tptp_term, real(foo)))) :-
		tptp::generate_formula(atom(_), real(foo)).

	test(tptp_writer_error_real_with_trailing_space, error(domain_error(tptp_term, real('1.5 ')))) :-
		tptp::generate_formula(atom(_), real('1.5 ')).

	test(tptp_writer_error_invalid_rational, error(domain_error(tptp_term, rational(1, 0)))) :-
		tptp::generate_formula(atom(_), rational(1, 0)).

	test(tptp_writer_error_invalid_general_rational, error(domain_error(tptp_general_term, rational(1, 0)))) :-
		tptp::generate(atom(_), [annotated(fof, a, plain, atom(p, []), source(rational(1, 0)))]).

	test(tptp_writer_error_empty_quantifier, error(domain_error(tptp_variables, []))) :-
		tptp::generate_formula(atom(_), forall([], atom(p, []))).

	test(tptp_writer_error_invalid_arguments, error(domain_error(tptp_arguments, foo))) :-
		tptp::generate_formula(atom(_), fun(p, foo)).

	test(tptp_writer_error_improper_operands, error(domain_error(tptp_formula, '&'-[atom(p, []), atom(q, [])| foo]))) :-
		tptp::generate_formula(atom(_), and([atom(p, []), atom(q, [])| foo])).

	test(tptp_writer_error_not_ground, error(instantiation_error)) :-
		tptp::generate(atom(_), [annotated(fof, a, axiom, atom(p, [_]), none)]).

	test(tptp_writer_error_not_a_list, error(type_error(list, foo))) :-
		tptp::generate(atom(_), foo).

	% sources and sinks

	test(tptp_sources_and_sinks, deterministic) :-
		Item = annotated(fof, a, axiom, atom(p, [var('X')]), none),
		tptp::generate(codes(Codes), [Item]),
		tptp::generate(chars(Chars), [Item]),
		tptp::generate(atom(Atom), [Item]),
		assertion(atom_codes(Atom, Codes)),
		assertion(atom_chars(Atom, Chars)),
		tptp::parse(codes(Codes), Items1),
		tptp::parse(chars(Chars), Items2),
		tptp::parse(atom(Atom), Items3),
		assertion(Items1 == [Item]),
		assertion(Items2 == [Item]),
		assertion(Items3 == [Item]).

	test(tptp_sources_and_sinks_files, deterministic) :-
		temporary_directory(Directory),
		atom_concat(Directory, '/logtalk_tptp_test.p', Path),
		Items = [annotated(fof, a, axiom, forall([var('X')], atom(p, [var('X')])), none), include('x.ax', all)],
		tptp::generate(file(Path), Items),
		tptp::parse(file(Path), Parsed),
		delete_file(Path),
		assertion(Parsed == Items).

	test(tptp_sources_and_sinks_streams, deterministic) :-
		temporary_directory(Directory),
		atom_concat(Directory, '/logtalk_tptp_test_stream.p', Path),
		Items = [annotated(fof, a, axiom, atom(p, []), none)],
		open(Path, write, Output),
		tptp::generate(stream(Output), Items),
		close(Output),
		open(Path, read, Input),
		tptp::parse(stream(Input), Parsed),
		close(Input),
		delete_file(Path),
		assertion(Parsed == Items).

	test(tptp_source_invalid, error(domain_error(tptp_source, foo(bar)))) :-
		tptp::parse(foo(bar), _).

	test(tptp_source_not_ground, error(instantiation_error)) :-
		tptp::parse(atom(_), _).

	test(tptp_sink_invalid, error(domain_error(tptp_sink, foo(bar)))) :-
		tptp::generate(foo(bar), []).

	test(tptp_sink_unbound, error(instantiation_error)) :-
		tptp::generate(_, []).

	test(tptp_option_invalid, error(domain_error(option, comments(maybe)))) :-
		tptp::parse(atom(''), _, [comments(maybe)]).

	test(tptp_vampire_arguments, deterministic(Arguments == [
		'--input_syntax', tptp, '--output_mode', szs,
		'--proof', off, '--time_limit', '5', '--memory_limit', '128',
		'--mode', vampire
	])) :-
		tptp_vampire::arguments([
			prover(vampire), time_limit(5), memory_limit(128), proof(false),
			arguments(['--mode', vampire])
		], Arguments).

	test(tptp_vampire_default_executable, deterministic(Executable == vampire)) :-
		tptp_vampire::default_executable(Executable).

	test(tptp_vampire_unlimited_time_argument, deterministic(Arguments == [
		'--input_syntax', tptp, '--output_mode', szs,
		'--proof', tptp, '--time_limit', '0'
	])) :-
		tptp_vampire::arguments([
			prover(vampire), time_limit(0), memory_limit(0), proof(true), arguments([])
		], Arguments).

	test(tptp_eprover_arguments, deterministic(Arguments == [
		'--tstp-format', '--auto-schedule', '--silent',
		'--proof-object=0', '--cpu-limit=5', '--memory-limit=128',
		'--auto'
	])) :-
		tptp_eprover::arguments([
			prover(eprover), time_limit(5), memory_limit(128), proof(false),
			arguments(['--auto'])
		], Arguments).

	test(tptp_eprover_default_executable, deterministic(Executable == eprover)) :-
		tptp_eprover::default_executable(Executable).

	test(tptp_tptp_output_with_proof, deterministic) :-
		atom_codes('% SZS status Theorem for sample\n% proof\nfof(f1,plain,p).', Codes),
		tptp_output::decode(
			tptp_vampire, Codes, exit(0), exit(0), [], [line(1, 1, unknown)], true,
			Result
		),
		Result = tptp_result('Theorem', sample, Proof, Properties),
		assertion(Proof == [annotated(fof, f1, plain, atom(p, []), none)]),
		assertion(memberchk(prover(vampire), Properties)),
		assertion(memberchk(szs_class(success), Properties)),
		assertion(memberchk(termination(completed), Properties)).

	test(tptp_tptp_output_without_proof, deterministic(Proof == none)) :-
		atom_codes('% SZS status Timeout for sample\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(0), exit(0), [], [], false, tptp_result(_, _, Proof, Properties)),
		assertion(memberchk(termination(resource_limit), Properties)).

	test(tptp_eprover_output_with_proof, deterministic) :-
		atom_codes('% SZS status Unsatisfiable\ncnf(f1,plain,$false).', Codes),
		tptp_output::decode(
			tptp_eprover, Codes, exit(0), exit(0), [], [], true,
			tptp_result('Unsatisfiable', none, [Item], Properties)
		),
		assertion(Item == annotated(cnf, f1, plain, atom('$false', []), none)),
		assertion(memberchk(prover(eprover), Properties)).

	test(tptp_eprover_output_resource_exit, deterministic(Termination == resource_limit)) :-
		atom_codes('% SZS status GaveUp\n', Codes),
		tptp_output::decode(
			tptp_eprover, Codes, exit(9), exit(9), [], [], false,
			tptp_result('GaveUp', none, none, Properties)
		),
		memberchk(termination(Termination), Properties).

	test(tptp_vampire_output_time_limit_without_status, deterministic) :-
		atom_codes('% Time limit reached! \n% ------------------------------\n% Termination reason: Time limit\n% Termination phase: Saturation\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(1), exit(1), [], [], true, Result),
		Result = tptp_result('Timeout', none, none, Properties),
		assertion(memberchk(szs_class(no_success), Properties)),
		assertion(memberchk(termination(resource_limit), Properties)).

	test(tptp_vampire_output_memory_limit_without_status, deterministic(Status == 'MemoryOut')) :-
		atom_codes('% Termination reason: Memory limit\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(1), exit(1), [], [], false, tptp_result(Status, _, _, _)).

	test(tptp_vampire_output_unknown_exit_status, deterministic) :-
		atom_codes('% Termination reason: Time limit\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, 1, unknown(1), [], [], false, tptp_result('Timeout', none, none, Properties)),
		assertion(memberchk(termination(resource_limit), Properties)).

	test(tptp_eprover_output_unknown_exit_status, deterministic) :-
		atom_codes('% SZS status CounterSatisfiable\n', Codes),
		tptp_output::decode(tptp_eprover, Codes, 1, unknown(1), [], [], false, tptp_result('CounterSatisfiable', none, none, Properties)),
		assertion(memberchk(termination(completed), Properties)),
		atom_codes('% SZS status Theorem\n', Codes2),
		tptp_output::decode(tptp_eprover, Codes2, 1, unknown(1), [], [], false, tptp_result('Theorem', none, none, Properties2)),
		assertion(memberchk(termination(interrupted), Properties2)).

	test(tptp_vampire_output_exit_one_without_reason, error(domain_error(tptp_output, status-missing))) :-
		atom_codes('% Termination reason: Refutation not found\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(1), exit(1), [], [], false, _).

	test(tptp_vampire_output_user_error_exit, error(domain_error(tptp_output, status-missing))) :-
		atom_codes('parse error in "syn.p", line 1: formula or term expected (text: |)\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(4), exit(4), [], [], true, _).

	test(tptp_vampire_output_saturation_is_not_a_proof, deterministic) :-
		atom_codes('% SZS status CounterSatisfiable for sat\n% SZS output start Saturation.\ncnf(u15,axiom,\n    (p(a))).\n\n% SZS output end Saturation.\n% SZS output start Definitions and Model Updates.\nfor all inputs,\n    define p(X0) := $true\n% SZS output end Definitions and Model Updates.\n% ------------------------------\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(0), exit(0), [], [], true, Result),
		Result = tptp_result('CounterSatisfiable', sat, Proof, Properties),
		assertion(Proof == none),
		assertion(memberchk(szs_class(success), Properties)),
		assertion(memberchk(termination(completed), Properties)).

	test(tptp_vampire_output_proof_block_only, deterministic(Proof == [annotated(cnf, f1, plain, atom(p, []), none)])) :-
		atom_codes('% SZS status Unsatisfiable for sample\ncnf(noise,axiom,q).\n% SZS output start Proof for sample\r\ncnf(f1,plain,p).\r\n% SZS output end Proof for sample\n% SZS output start Saturation.\nnot tptp at all\n% SZS output end Saturation.\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(0), exit(0), [], [], true, tptp_result(_, _, Proof, _)).

	test(tptp_eprover_output_satisfiable_exit, deterministic) :-
		atom_codes('% SZS status CounterSatisfiable\n% SZS output start Saturation\ncnf(c_0_1,plain,(p),inference(r,[status(thm)],[a]),[\'final\']).\n% SZS output end Saturation\n', Codes),
		tptp_output::decode(tptp_eprover, Codes, exit(1), exit(1), [], [], true, Result),
		Result = tptp_result('CounterSatisfiable', none, Proof, Properties),
		assertion(Proof == none),
		assertion(memberchk(termination(completed), Properties)).

	test(tptp_eprover_output_resource_out_exit, deterministic(Termination == resource_limit)) :-
		atom_codes('% SZS status ResourceOut\n', Codes),
		tptp_output::decode(tptp_eprover, Codes, exit(8), exit(8), [], [], false, tptp_result(_, _, _, Properties)),
		memberchk(termination(Termination), Properties).

	test(tptp_eprover_output_unexpected_exit_one, error(domain_error(tptp_process_status, exit(1)))) :-
		atom_codes('% SZS status Theorem\n', Codes),
		tptp_output::decode(tptp_eprover, Codes, exit(1), exit(1), [], [], false, _).

	test(tptp_tptp_output_missing_status, error(domain_error(tptp_output, status-missing))) :-
		atom_codes('% no status\nfof(f1,plain,p).', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(0), exit(0), [], [], true, _).

	test(tptp_tptp_output_nonzero_exit, error(domain_error(tptp_process_status, exit(2)))) :-
		atom_codes('% SZS status Theorem for sample\n', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(2), exit(2), [], [], false, _).

	test(tptp_tptp_output_malformed_proof, error(syntax_error(tptp(_, _, _)))) :-
		atom_codes('% SZS status Theorem for sample\nfof(a,plain,p', Codes),
		tptp_output::decode(tptp_vampire, Codes, exit(0), exit(0), [], [], true, _).

	test(tptp_tptp_result_accessors, deterministic) :-
		Item1 = annotated(fof, f1, plain, atom(p, []), none),
		Item2 = annotated(fof, f2, plain, atom(q, []), none),
		Result = tptp_result('Theorem', sample, [Item1, Item2], [prover(vampire)]),
		findall(Item, tptp::proof(Result, Item), [Item1, Item2]),
		once(tptp::result_property(Result, status('Theorem'))),
		once(tptp::result_property(Result, prover(vampire))).

	test(tptp_solve_missing_executable_path, error(existence_error(command, '/nonexistent/directory/prover'))) :-
		tptp::solve(items([]), _, [executable('/nonexistent/directory/prover')]).

	test(tptp_inference_with_non_name_parents, deterministic(Parents == [f1, 3, f2, fun(theory, [fun(equality, [])]), fun(inference, [fun(r, []), [], [fun(f3, [])]])])) :-
		tptp::parse(atom('fof(a,plain,p,inference(rule,[],[f1,3,f2:x,theory(equality),inference(r,[],[f3])])).'), [annotated(_, _, _, _, source(Source))]),
		tptp::inference(Source, rule, [], Parents).

	test(tptp_solve_invalid_prover, error(domain_error(option, prover(invalid)))) :-
		tptp::solve(items([]), _, [prover(invalid)]).

	test(tptp_solve_invalid_time_limit, error(domain_error(option, time_limit(-1)))) :-
		tptp::solve(items([]), _, [time_limit(-1)]).

	test(tptp_solve_missing_executable, error(existence_error(command, logtalk_tptp_missing_executable))) :-
		tptp::solve(items([]), _, [executable(logtalk_tptp_missing_executable)]).

	test(tptp_tptp_transport_large_captures, deterministic) :-
		workspace_names(Before),
		transport_fixture(capture, Executable, Arguments, Path),
		tptp_process::run(Executable, Arguments, file(Path), Output, Diagnostics, _, Status),
		length(Output, OutputLength),
		length(Diagnostics, ErrorLength),
		assertion(OutputLength == 131072),
		assertion(ErrorLength == 131072),
		assertion(Status == exit(0)),
		workspace_names(After),
		assertion(Before == After).

	test(tptp_tptp_transport_failed_child_cleanup, deterministic) :-
		workspace_names(Before),
		transport_fixture(failure, Executable, Arguments, Path),
		tptp_process::run(Executable, Arguments, file(Path), _, Diagnostics, _, Status),
		assertion(Status \== exit(0)),
		assertion(Diagnostics \== []),
		workspace_names(After),
		assertion(Before == After).

	% sample problems and prover output (Vampire proofs in the TSTP format)

	test(tptp_sample_problems_round_trip, deterministic) :-
		forall(
			member(File, ['socrates.p', 'tff1.p', 'group.p', 'cnf1.p', 'tff2.p', 'setpr.p', 'tff_extended.p', 'thf_features.p', 'tcf_tpi.p']),
			assertion(round_trip_file(File))
		).

	test(tptp_sample_proofs_round_trip, deterministic) :-
		forall(
			member(File, ['socrates.output', 'group.output', 'cnf1.output', 'tff2.output', 'setpr.output']),
			assertion(round_trip_file(File))
		).

	test(tptp_sample_group_proof_structure, deterministic) :-
		test_file('group.output', Path),
		tptp::parse(file(Path), Items),
		last(Items, annotated(fof, _, plain, Formula, source(Source))),
		assertion(Formula == atom('$false', [])),
		assertion(tptp::inference(Source, _, _, [_| _])),
		% Skolemization steps have general terms with variables in their useful information
		assertion(( member(annotated(_, _, _, _, source(S)), Items), tptp::inference(S, skolemize, Info, _), memberchk(fun(new_symbols, [fun(skolem, []), [fun(sK0, [])]]), Info) )).

	test(tptp_sample_proof_inference_records, deterministic) :-
		test_file('socrates.output', Path),
		tptp::parse(file(Path), Items),
		once(member(annotated(fof, f10, plain, atom(mortal, [fun(socrates, [])]), source(Source)), Items)),
		tptp::inference(Source, Rule, Info, Parents),
		assertion(Rule == resolution),
		assertion(Info == []),
		assertion(Parents == [f7, f8]),
		once(member(annotated(fof, f4, negated_conjecture, not(atom(mortal, [fun(socrates, [])])), source(Source4)), Items)),
		assertion(tptp::inference(Source4, conjecture_negation, [fun(status, [fun(cth, [])])], [f3])).

	test(tptp_sample_tff_proof_types, deterministic) :-
		test_file('tff2.output', Path),
		tptp::parse(file(Path), Items),
		assertion(member(annotated(tff, _, type, type(p, mapping([fun('$int', [])], fun('$o', []))), _), Items)),
		assertion(member(annotated(tff, _, type, type(f, mapping([fun('$int', []), fun('$int', [])], fun('$int', []))), _), Items)).

	test(tptp_sample_cnf_input, deterministic) :-
		test_file('cnf1.p', Path),
		tptp::parse(file(Path), Items),
		assertion(Items == [annotated(cnf, a1, axiom, or([atom(p, [var('X')]), not(atom(q, [var('X'), fun(f, [var('Y')])]))]), none), annotated(cnf, a2, axiom, atom(q, [fun(a, []), fun(f, [fun(b, [])])]), none), annotated(cnf, a3, axiom, not(atom(p, [fun(a, [])])), none)]).

	% SZS ontology

	test(tptp_szs_status_with_problem, deterministic) :-
		test_file('group.output', Path),
		tptp::szs_status(file(Path), Status, Problem),
		assertion(Status == 'Theorem'),
		assertion(Problem == group).

	test(tptp_szs_status_unsatisfiable, deterministic) :-
		test_file('cnf1.output', Path),
		tptp::szs_status(file(Path), Status, Problem),
		assertion(Status == 'Unsatisfiable'),
		assertion(Problem == cnf1).

	test(tptp_szs_status_without_problem, deterministic) :-
		tptp::szs_status(atom('some output\n% SZS status GaveUp\nmore'), Status, Problem),
		assertion(Status == 'GaveUp'),
		assertion(Problem == none).

	test(tptp_szs_status_first_one_wins, deterministic) :-
		tptp::szs_status(atom('% SZS status Timeout for a\n% SZS status Theorem for b'), Status, Problem),
		assertion(Status == 'Timeout'),
		assertion(Problem == a).

	test(tptp_szs_status_missing, fail) :-
		tptp::szs_status(atom('no status here\n'), _, _).

	test(tptp_szs_status_crlf, deterministic) :-
		tptp::szs_status(atom('% SZS status Theorem for p\r\n'), Status, Problem),
		assertion(Status == 'Theorem'),
		assertion(Problem == p).

	test(tptp_szs_class_success, deterministic) :-
		forall(member(Status, ['Theorem', 'Unsatisfiable', 'Satisfiable', 'CounterSatisfiable', 'ContradictoryAxioms']), assertion(tptp::szs_class(Status, success))).

	test(tptp_szs_class_no_success, deterministic) :-
		forall(member(Status, ['GaveUp', 'Timeout', 'Unknown', 'Error', 'ResourceOut']), assertion(tptp::szs_class(Status, no_success))).

	test(tptp_szs_class_unknown_status, fail) :-
		tptp::szs_class('NotAStatus', _).

	test(tptp_inference_not_an_inference, fail) :-
		tptp::inference(fun(file, [fun('f.p', []), fun(a, [])]), _, _, _).

	test(tptp_inference_parents_with_integers, deterministic(Parents == [1, 2, a])) :-
		tptp::inference(fun(inference, [fun(rule, []), [], [integer(1), integer(2), colon(fun(a, []), fun(x, []))]]), rule, [], Parents).

	% random formulas: generate, parse, and compare

	% every truncation, character deletion, and character substitution of valid
	% statements must either be parsed or be reported as a syntax error
	test(tptp_parser_mutations_never_fail_silently, deterministic) :-
		mutation_corpus(Corpus),
		forall(
			(	member(Source, Corpus),
				mutation(Source, Mutation)
			),
			assertion(parses_or_syntax_error(Mutation))
		).

	test(tptp_random_formulas_round_trip, deterministic) :-
		random_round_trips(200, 20241128).

	test(tptp_random_clauses_round_trip, deterministic) :-
		random_clause_round_trips(100, 4242).

	% generated problems proved by Vampire (conditional on the prover being available)

	test(tptp_prover_socrates, deterministic, [condition(os::resolve_command_path(vampire, _))]) :-
		Items = [
			annotated(fof, all_men_mortal, axiom, forall([var('X')], implies(atom(man, [var('X')]), atom(mortal, [var('X')]))), none),
			annotated(fof, socrates_man, axiom, atom(man, [fun(socrates, [])]), none),
			annotated(fof, goal, conjecture, atom(mortal, [fun(socrates, [])]), none)
		],
		tptp::solve(items(Items), tptp_result(Status, _, Proof, Properties), [time_limit(2)]),
		assertion(Status == 'Theorem'),
		last(Proof, annotated(_, _, _, Last, _)),
		assertion(Last == atom('$false', [])),
		assertion(memberchk(prover(vampire), Properties)).

	test(tptp_prover_equality_and_quoted_names, deterministic, [condition(os::resolve_command_path(vampire, _))]) :-
		Items = [
			annotated(fof, 'left identity', axiom, forall([var('X')], equal(fun(mult, [fun(e, []), var('X')]), var('X'))), none),
			annotated(fof, 'left inverse', axiom, forall([var('X')], equal(fun(mult, [fun(inv, [var('X')]), var('X')]), fun(e, []))), none),
			annotated(fof, associativity, axiom, forall([var('X'), var('Y'), var('Z')], equal(fun(mult, [fun(mult, [var('X'), var('Y')]), var('Z')]), fun(mult, [var('X'), fun(mult, [var('Y'), var('Z')])]))), none),
			annotated(fof, goal, conjecture, forall([var('X')], equal(fun(mult, [var('X'), fun(e, [])]), var('X'))), none)
		],
		tptp::solve(items(Items), tptp_result(Status, _, Proof, _), [time_limit(2)]),
		assertion(Status == 'Theorem'),
		assertion(member(annotated(_, _, _, _, source(fun(file, [_, fun('left inverse', [])]))), Proof)).

	test(tptp_prover_typed_arithmetic, deterministic, [condition(os::resolve_command_path(vampire, _))]) :-
		Items = [
			annotated(tff, p_type, type, type(p, mapping([fun('$int', [])], fun('$o', []))), none),
			annotated(tff, a1, axiom, forall([var('X', fun('$int', []))], equiv(atom(p, [var('X')]), atom('$less', [var('X'), integer(10)]))), none),
			annotated(tff, c1, conjecture, exists([var('Z', fun('$int', []))], atom(p, [var('Z')])), none)
		],
		tptp::solve(items(Items), tptp_result(Status, _, Proof, _), [time_limit(2)]),
		assertion(Status == 'Theorem'),
		assertion(member(annotated(tff, _, type, type(p, _), _), Proof)).

	test(tptp_prover_cnf_and_clause_syntax, deterministic, [condition(os::resolve_command_path(vampire, _))]) :-
		Items = [
			annotated(cnf, a1, axiom, or([atom(p, [var('X')]), not(atom(q, [var('X'), fun(f, [var('Y')])]))]), none),
			annotated(cnf, a2, axiom, atom(q, [fun(a, []), fun(f, [fun(b, [])])]), none),
			annotated(cnf, a3, negated_conjecture, not(atom(p, [fun(a, [])])), none)
		],
		tptp::solve(items(Items), tptp_result(Status, _, _, _), [time_limit(2), proof(false)]),
		assertion(Status == 'Unsatisfiable').

	test(tptp_prover_rejects_invalid_syntax, deterministic, [condition(os::resolve_command_path(vampire, _))]) :-
		% a mixed connective without parentheses is invalid TPTP (checks that the prover is strict)
		tptp::solve(atom('fof(a, axiom, p & q | r).\n'), tptp_result(Status, _, none, _), [time_limit(2), proof(false)]),
		assertion(Status \== 'Theorem').

	test(tptp_prover_object_source, deterministic(Status == 'Theorem'), [condition(os::resolve_command_path(vampire, _))]) :-
		tptp::solve(object(tptp_socrates_problem), tptp_result(Status, _, _, Properties), [time_limit(2)]),
		assertion(memberchk(source_map([line(1, 1, object(tptp_socrates_problem)), line(2, 2, object(tptp_socrates_problem)), line(3, 3, object(tptp_socrates_problem))]), Properties)).

	test(tptp_prover_file_source_without_proof, deterministic(Proof == none), [condition(os::resolve_command_path(vampire, _))]) :-
		test_file('socrates.p', Path),
		tptp::solve(file(Path), tptp_result('Theorem', socrates, Proof, _), [time_limit(2), proof(false)]).

	test(tptp_prover_satisfiable_without_proof, deterministic, [condition(os::resolve_command_path(vampire, _))]) :-
		test_file('satisfiable.p', Path),
		tptp::solve(file(Path), tptp_result(Status, satisfiable, Proof, Properties), [time_limit(2)]),
		assertion(Status == 'CounterSatisfiable'),
		assertion(Proof == none),
		assertion(memberchk(termination(completed), Properties)).

	test(tptp_prover_time_limit, deterministic, [condition(os::resolve_command_path(vampire, _))]) :-
		test_file('infinite_model.p', Path),
		tptp::solve(file(Path), tptp_result(Status, _, Proof, Properties), [time_limit(1)]),
		assertion(Status == 'Timeout'),
		assertion(Proof == none),
		assertion(memberchk(termination(resource_limit), Properties)).

	test(tptp_prover_text_sources, deterministic, [condition(os::resolve_command_path(vampire, _))]) :-
		test_file('socrates.p', Path),
		reader::file_to_codes(Path, Codes),
		atom_codes(Atom, Codes),
		atom_chars(Atom, Chars),
		forall(
			member(Source, [atom(Atom), codes(Codes), chars(Chars)]),
			assertion(tptp::solve(Source, tptp_result('Theorem', _, none, _), [time_limit(2), proof(false)]))
		),
		open(Path, read, Stream),
		tptp::solve(stream(Stream), tptp_result('Theorem', _, none, _), [time_limit(2), proof(false)]),
		close(Stream).

	test(tptp_eprover_socrates, deterministic, [condition(os::resolve_command_path(eprover, _))]) :-
		test_file('socrates.p', Path),
		tptp::solve(
			file(Path),
			tptp_result('Theorem', _, Proof, Properties),
			[prover(eprover), time_limit(2)]
		),
		assertion(Proof = [_| _]),
		assertion(member(annotated(_, _, _, atom('$false', []), _), Proof)),
		assertion(memberchk(prover(eprover), Properties)).

	test(tptp_eprover_cnf_without_proof, deterministic(Proof == none), [condition(os::resolve_command_path(eprover, _))]) :-
		test_file('cnf1.p', Path),
		tptp::solve(
			file(Path),
			tptp_result('Unsatisfiable', none, Proof, _),
			[prover(eprover), time_limit(2), proof(false)]
		).

	test(tptp_eprover_object_source, deterministic(Status == 'Theorem'), [condition(os::resolve_command_path(eprover, _))]) :-
		tptp::solve(
			object(tptp_socrates_problem),
			tptp_result(Status, _, _, Properties),
			[prover(eprover), time_limit(2), proof(false)]
		),
		assertion(memberchk(prover(eprover), Properties)).

	test(tptp_eprover_satisfiable_without_proof, deterministic, [condition(os::resolve_command_path(eprover, _))]) :-
		test_file('satisfiable.p', Path),
		tptp::solve(file(Path), tptp_result(Status, _, Proof, Properties), [prover(eprover), time_limit(2)]),
		assertion(Status == 'CounterSatisfiable'),
		assertion(Proof == none),
		assertion(memberchk(termination(completed), Properties)).

	test(tptp_eprover_resource_limit, deterministic(Status == 'GaveUp'), [condition(os::resolve_command_path(eprover, _))]) :-
		test_file('group.p', Path),
		tptp::solve(
			file(Path),
			tptp_result(Status, _, none, Properties),
			[
				prover(eprover), time_limit(2), proof(false),
				arguments(['--processed-clauses-limit=1'])
			]
		),
		assertion(memberchk(termination(resource_limit), Properties)).

	% auxiliary predicates

	tokens(Atom, Summary) :-
		atom_codes(Atom, Codes),
		tptp_lexer::tokens(Codes, Tokens),
		token_summary(Tokens, Summary).

	punctuation_text([token(end, _, _, _)], '') :-
		!.
	punctuation_text([token(punctuation, Value, _, _)| Tokens], Atom) :-
		punctuation_text(Tokens, Rest),
		(	Rest == '' ->
			Atom = Value
		;	atom_concat(Value, ' ', Value1),
			atom_concat(Value1, Rest, Atom)
		).

	token_summary([], []).
	token_summary([token(Type, Value, _, _)| Tokens], [Type-Value| Summary]) :-
		token_summary(Tokens, Summary).

	parse_item(Atom, Item) :-
		tptp::parse(atom(Atom), [Item]).

	parse_formula(Language, Atom, Formula) :-
		tptp::parse_formula(Language, atom(Atom), Formula).

	generate_formula(Formula, Expected) :-
		tptp::generate_formula(atom(Atom), Formula),
		Atom == Expected.

	test_file(Name, Path) :-
		object_property(tests, file(_, Directory)),
		atom_concat(Directory, 'test_files/', Prefix),
		atom_concat(Prefix, Name, Path).

	% parse the file, generate source, parse it again, and compare the two results
	round_trip_file(Name) :-
		test_file(Name, Path),
		tptp::parse(file(Path), Items),
		Items \== [],
		tptp::generate(atom(Source), Items),
		tptp::parse(atom(Source), Items).

	type_round_trips(Type) :-
		Item = annotated(thf, t, type, type(f, Type), none),
		tptp::generate(atom(Source), [Item]),
		tptp::parse(atom(Source), [Parsed]),
		% the parser normalizes a mapping from a single product to a mapping from several types
		tptp::generate(atom(Source), [Parsed]).

	parses_or_syntax_error(Source) :-
		catch(
			tptp::parse(atom(Source), _),
			Error,
			Error = error(syntax_error(tptp(_, _, _)), _)
		),
		!.

	mutation_corpus([
		'fof(a,axiom,![X,Y]:(p(X,Y)=>?[Z]:(p(Y,Z)&~q(Z))),file(\'a.p\',a1),[x:y]).',
		'cnf(c,plain,(p(X)|~q(f(X))|X=a),inference(r,[status(thm)],[a,b])).',
		'tff(t,type,f:!>[A:$tType]:(A>$o)).',
		'tff(t,type,g:($i*$i)>$o).',
		'tff(a,axiom,![X:$int]:($less(X,10)=>$ite(p,X,2)=1.5e3)).',
		'tff(a,axiom,$let(f:$i>$i,f(X):=g(X),f(a)=b)).',
		'tff(a,axiom,(a&b)=[c,d]).',
		'tcf(a,axiom,![X:$i]:(p(X)|q(X))).',
		'tcf(a,type,p:$i>$o).',
		'tpi(a,axiom,![X]:p(X)).',
		'thf(a,axiom,![X:$i]:(p@X=q)).',
		'thf(a,axiom,(^[X:$i]:(f@X))@a).',
		'thf(a,axiom,(!!)@(^[X:$i]:p)).',
		'thf(a,axiom,!>[A:$tType]:(c@A=c@A)).',
		'thf(a,axiom,$let(f:$i>$i,f:=^[X:$i]:X,f@a)).',
		'thf(a,axiom,[a,b]-->[c]).',
		'thf(t,type,f:(a>b)*c>d).',
		'thf(t,type,f:!>[A:$tType]:(list@A>$o)).',
		'thf(a,axiom,(=)@a@b).',
		'include(\'a.ax\',[x,1]).',
		'fof(a,axiom,p("d",1/2,-3,1.5E+2,\'q r\')).\n% c\n/* b */ fof(b,axiom,q).'
	]).

	mutation(Source, Mutation) :-
		atom_codes(Source, Codes),
		length(Codes, Length),
		(	between(0, Length, Size),
			length(Prefix, Size),
			append(Prefix, _, Codes),
			atom_codes(Mutation, Prefix)
		;	between(1, Length, Position),
			deletion(Position, Codes, Mutated),
			atom_codes(Mutation, Mutated)
		;	atom_codes('()[],:@=', Substitutes),
			member(Substitute, Substitutes),
			between(1, Length, Position),
			substitution(Position, Substitute, Codes, Mutated),
			atom_codes(Mutation, Mutated)
		).

	deletion(Position, Codes, Mutated) :-
		Before is Position - 1,
		length(Prefix, Before),
		append(Prefix, [_| Suffix], Codes),
		append(Prefix, Suffix, Mutated).

	substitution(Position, Code, Codes, Mutated) :-
		Before is Position - 1,
		length(Prefix, Before),
		append(Prefix, [_| Suffix], Codes),
		append(Prefix, [Code| Suffix], Mutated).

	% deterministic pseudo-random problems (linear congruential generator)

	next_seed(Seed0, Seed) :-
		% Split the seed into 16-bit parts to avoid overflow before reduction modulo 2^31.
		Low is Seed0 mod 65536,
		High is ((Seed0 // 65536) * 1103515245) mod 32768,
		Seed is (Low * 1103515245 + High * 65536 + 12345) mod 2147483648.

	random_int(Low, High, Seed0, Seed, Value) :-
		next_seed(Seed0, Seed),
		Value is Low + (Seed // 65536) mod (High - Low + 1).

	choose(List, Seed0, Seed, Element) :-
		length(List, Length),
		random_int(1, Length, Seed0, Seed, Index),
		nth1(Index, List, Element).

	random_round_trips(0, _) :-
		!.
	random_round_trips(Count, Seed0) :-
		random_formula(3, Seed0, Seed1, Formula),
		tptp::generate_formula(atom(Atom), Formula),
		tptp::parse_formula(fof, atom(Atom), Parsed),
		assertion(Parsed == Formula),
		random_int(0, 9, Seed1, Seed, Number),
		% also as annotated formulas with random annotations
		random_source(Number, Annotations),
		Item = annotated(fof, Number, axiom, Formula, Annotations),
		tptp::generate(atom(Source), [Item]),
		tptp::parse(atom(Source), ParsedItems),
		assertion(ParsedItems == [Item]),
		Count1 is Count - 1,
		random_round_trips(Count1, Seed).

	random_source(0, none) :-
		!.
	random_source(1, source(fun(file, [fun('Some File.p', []), fun(name, [])]))) :-
		!.
	random_source(2, source(fun(inference, [fun(rule, []), [fun(status, [fun(thm, [])])], [fun(a, []), integer(2)]]), [real('1.5'), colon(var('X'), fun(b, [])), distinct_object('q "x"')])) :-
		!.
	random_source(_, source(fun(introduced, [fun(definition, []), []]))).

	random_formula(Depth, Seed0, Seed, Formula) :-
		(	Depth =:= 0 ->
			random_atomic(Seed0, Seed, Formula)
		;	random_int(0, 13, Seed0, Seed1, Kind),
			D1 is Depth - 1,
			random_formula(Kind, D1, Seed1, Seed, Formula)
		).

	random_formula(0, _, Seed0, Seed, Formula) :-
		random_atomic(Seed0, Seed, Formula).
	random_formula(1, _, Seed0, Seed, Formula) :-
		random_atomic(Seed0, Seed, Formula).
	random_formula(2, D, Seed0, Seed, not(Formula)) :-
		random_formula(D, Seed0, Seed, Formula).
	random_formula(3, D, Seed0, Seed, and(Formulas)) :-
		random_int(2, 3, Seed0, Seed1, Count),
		random_formulas(Count, D, Seed1, Seed, Formulas).
	random_formula(4, D, Seed0, Seed, or(Formulas)) :-
		random_int(2, 4, Seed0, Seed1, Count),
		random_formulas(Count, D, Seed1, Seed, Formulas).
	random_formula(5, D, Seed0, Seed, implies(Left, Right)) :-
		random_formula(D, Seed0, Seed1, Left),
		random_formula(D, Seed1, Seed, Right).
	random_formula(6, D, Seed0, Seed, implied_by(Left, Right)) :-
		random_formula(D, Seed0, Seed1, Left),
		random_formula(D, Seed1, Seed, Right).
	random_formula(7, D, Seed0, Seed, equiv(Left, Right)) :-
		random_formula(D, Seed0, Seed1, Left),
		random_formula(D, Seed1, Seed, Right).
	random_formula(8, D, Seed0, Seed, xor(Left, Right)) :-
		random_formula(D, Seed0, Seed1, Left),
		random_formula(D, Seed1, Seed, Right).
	random_formula(9, D, Seed0, Seed, nor(Left, Right)) :-
		random_formula(D, Seed0, Seed1, Left),
		random_formula(D, Seed1, Seed, Right).
	random_formula(10, D, Seed0, Seed, nand(Left, Right)) :-
		random_formula(D, Seed0, Seed1, Left),
		random_formula(D, Seed1, Seed, Right).
	random_formula(11, D, Seed0, Seed, forall(Variables, Formula)) :-
		random_variables(Seed0, Seed1, Variables),
		random_formula(D, Seed1, Seed, Formula).
	random_formula(12, D, Seed0, Seed, exists(Variables, Formula)) :-
		random_variables(Seed0, Seed1, Variables),
		random_formula(D, Seed1, Seed, Formula).
	random_formula(13, _, Seed0, Seed, Formula) :-
		random_atomic(Seed0, Seed, Formula).

	random_formulas(0, _, Seed, Seed, []) :-
		!.
	random_formulas(Count, D, Seed0, Seed, [Formula| Formulas]) :-
		random_formula(D, Seed0, Seed1, Formula),
		Count1 is Count - 1,
		random_formulas(Count1, D, Seed1, Seed, Formulas).

	random_variables(Seed0, Seed, Variables) :-
		random_int(1, 3, Seed0, Seed1, Count),
		random_variable_list(Count, Seed1, Seed, Variables).

	random_variable_list(0, Seed, Seed, []) :-
		!.
	random_variable_list(Count, Seed0, Seed, [var(Name)| Variables]) :-
		choose(['X', 'Y', 'Z1', 'Foo_bar'], Seed0, Seed1, Name),
		Count1 is Count - 1,
		random_variable_list(Count1, Seed1, Seed, Variables).

	random_atomic(Seed0, Seed, Formula) :-
		random_int(0, 3, Seed0, Seed1, Kind),
		(	Kind =:= 0 ->
			random_term(1, Seed1, Seed2, Left),
			random_term(1, Seed2, Seed, Right),
			Formula = equal(Left, Right)
		;	Kind =:= 1 ->
			random_term(1, Seed1, Seed2, Left),
			random_term(1, Seed2, Seed, Right),
			Formula = not_equal(Left, Right)
		;	random_predicate(Seed1, Seed2, Predicate),
			random_int(0, 3, Seed2, Seed3, Arity),
			random_terms(Arity, 2, Seed3, Seed, Arguments),
			Formula = atom(Predicate, Arguments)
		).

	random_predicate(Seed0, Seed, Predicate) :-
		choose([p, q, r_1, 'Hello World', 'Upper', '$less', '$true', 'it\'s', 'a\\b', 'x-y', e], Seed0, Seed, Predicate).

	random_terms(0, _, Seed, Seed, []) :-
		!.
	random_terms(Count, Depth, Seed0, Seed, [Term| Terms]) :-
		random_term(Depth, Seed0, Seed1, Term),
		Count1 is Count - 1,
		random_terms(Count1, Depth, Seed1, Seed, Terms).

	random_term(Depth, Seed0, Seed, Term) :-
		random_int(0, 9, Seed0, Seed1, Kind),
		random_term(Kind, Depth, Seed1, Seed, Term).

	random_term(0, _, Seed0, Seed, var(Name)) :-
		!,
		choose(['X', 'Y', 'Z1', 'Foo_bar'], Seed0, Seed, Name).
	random_term(1, _, Seed0, Seed, var(Name)) :-
		!,
		choose(['X', 'Y', 'Z1', 'Foo_bar'], Seed0, Seed, Name).
	random_term(2, _, Seed0, Seed, fun(Name, [])) :-
		!,
		choose([a, b, c1, 'A b', 'Cap', '$i', 'q\'q'], Seed0, Seed, Name).
	random_term(3, _, Seed0, Seed, integer(Value)) :-
		!,
		random_int(-20, 20, Seed0, Seed, Value).
	random_term(4, _, Seed0, Seed, rational(Numerator, Denominator)) :-
		!,
		random_int(-9, 9, Seed0, Seed1, Numerator),
		random_int(1, 9, Seed1, Seed, Denominator).
	random_term(5, _, Seed0, Seed, real(Text)) :-
		!,
		choose(['1.5', '-0.25', '2.5e-3', '1e5', '10.0e+3'], Seed0, Seed, Text).
	random_term(6, _, Seed0, Seed, distinct_object(Text)) :-
		!,
		choose([obj, 'a "b"', 'back\\slash', 'with space'], Seed0, Seed, Text).
	random_term(7, Depth, Seed0, Seed, fun(Name, Arguments)) :-
		Depth > 0,
		!,
		choose([f, g, '$sum', 'Weird Name'], Seed0, Seed1, Name),
		random_int(1, 3, Seed1, Seed2, Arity),
		Depth1 is Depth - 1,
		random_terms(Arity, Depth1, Seed2, Seed, Arguments).
	random_term(_, _, Seed0, Seed, fun(Name, [])) :-
		choose([a, b, c1], Seed0, Seed, Name).

	random_clause_round_trips(0, _) :-
		!.
	random_clause_round_trips(Count, Seed0) :-
		random_int(1, 4, Seed0, Seed1, Length),
		random_literals(Length, Seed1, Seed, Literals),
		(	Literals = [Literal] ->
			Clause = Literal
		;	Clause = or(Literals)
		),
		tptp::generate(atom(Source), [annotated(cnf, c, plain, Clause, none)]),
		tptp::parse(atom(Source), Items),
		assertion(Items == [annotated(cnf, c, plain, Clause, none)]),
		Count1 is Count - 1,
		random_clause_round_trips(Count1, Seed).

	random_literals(0, Seed, Seed, []) :-
		!.
	random_literals(Count, Seed0, Seed, [Literal| Literals]) :-
		random_atomic(Seed0, Seed1, Atomic),
		random_int(0, 1, Seed1, Seed2, Negate),
		(	Negate =:= 0 ->
			Literal = Atomic
		;	Literal = not(Atomic)
		),
		Count1 is Count - 1,
		random_literals(Count1, Seed2, Seed, Literals).

	workspace_names(Names) :-
		temporary_directory(Temporary),
		directory_files(Temporary, Files),
		findall(
			Name,
			(	member(Name, Files),
				sub_atom(Name, 0, _, _, 'logtalk-tptp')
			),
			Unsorted
		),
		sort(Unsorted, Names).

	transport_fixture(Name, Executable, Arguments, Path) :-
		atom_concat('test_files/', Name, Prefix),
		(	operating_system_type(windows) ->
			resolve_command_path(pwsh, Executable),
			Arguments = [
				'-NoProfile', '-NonInteractive',
				'-ExecutionPolicy', 'Bypass', '-File'
			],
			atom_concat(Prefix, '.ps1', Relative)
		;	Executable = '/bin/sh',
			Arguments = [],
			atom_concat(Prefix, '.sh', Relative)
		),
		^^file_path(Relative, Path).

:- end_object.
