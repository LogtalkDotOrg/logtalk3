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


:- object(tptp_writer).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Writer for the TPTP language: generates TPTP source codes from items and formulas using the abstract syntax produced by the ``tptp_parser`` object.'
	]).

	:- public(generate/2).
	:- mode(generate(+list(compound), -list(code)), one_or_error).
	:- info(generate/2, [
		comment is 'Generates the TPTP source codes for a list of items (``annotated/5``, ``include/2``, and ``comment/2`` terms). Every item is terminated by a newline.',
		argnames is ['Items', 'Codes'],
		exceptions is [
			'``Items`` is a partial list or contains a variable' - instantiation_error,
			'``Items`` is not a list' - type_error(list, 'Items'),
			'An item or one of its components is not valid' - domain_error('Kind', 'Term')
		]
	]).

	:- public(generate_formula/2).
	:- mode(generate_formula(+compound, -list(code)), one_or_error).
	:- info(generate_formula/2, [
		comment is 'Generates the TPTP source codes for a formula, clause, term, or type (without any annotated formula wrapper).',
		argnames is ['Formula', 'Codes'],
		exceptions is [
			'``Formula`` is not ground' - instantiation_error,
			'The formula, clause, term, or type is invalid' - domain_error('Kind', 'Term')
		]
	]).

	:- uses(list, [
		valid/1 as is_list/1
	]).

	:- uses(type, [
		check/3
	]).

	generate(Items, Codes) :-
		context(Context),
		check(ground, Items, Context),
		check(list, Items, Context),
		phrase(items(Items), Codes).

	generate_formula(Formula, Codes) :-
		context(Context),
		check(ground, Formula, Context),
		phrase(standalone_text(Formula), Codes).

	items([]) -->
		!,
		[].
	items([Item| Items]) -->
		!,
		item(Item),
		items(Items).

	item(annotated(Language, Name, Role, Formula, Annotations)) -->
		!,
		{ check_language(Language) },
		text(Language), text('('), name(Name), text(','), role(Role), text(','),
		annotated_formula(Language, Role, Formula),
		annotations(Annotations),
		text(').'), [10].
	item(include(File, Names)) -->
		!,
		text('include('), quoted_atom(File),
		(	{ Names == all } ->
			[]
		;	text(',['), name_list(Names), text(']')
		),
		text(').'), [10].
	item(comment(Kind, Text)) -->
		!,
		comment(Kind, Text).
	item(Item) -->
		{ domain_error(tptp_item, Item) }.

	check_language(Language) :-
		(	( Language == fof ; Language == cnf ; Language == tff ;
				Language == thf ; Language == tcf ; Language == tpi ) ->
			true
		;	domain_error(tptp_language, Language)
		).

	name(Name) -->
		{ integer(Name), Name >= 0 },
		!,
		number_text(Name).
	name(Name) -->
		{ atom(Name) },
		!,
		plain_atomic_word(Name).
	name(Name) -->
		{ domain_error(tptp_name, Name) }.

	role(Role) -->
		{ atom(Role) },
		!,
		plain_atomic_word(Role).
	role(Role) -->
		{ domain_error(tptp_role, Role) }.

	name_list([]) -->
		[].
	name_list([Name]) -->
		!,
		name(Name).
	name_list([Name| Names]) -->
		!,
		name(Name), text(','), name_list(Names).
	name_list(Names) -->
		{ domain_error(tptp_name_list, Names) }.

	% comments: a line comment per line of text, or a block comment

	comment(line, Text) -->
		{ atom(Text), atom_codes(Text, Codes) },
		!,
		line_comments(Codes).
	comment(block, Text) -->
		{ atom(Text), atom_codes(Text, Codes), \+ closing_comment(Codes) },
		!,
		text('/*'), codes(Codes), text('*/'), [10].
	comment(Kind, Text) -->
		{ domain_error(tptp_comment, comment(Kind, Text)) }.

	closing_comment(Codes) :-
		list::append(_, [42, 47| _], Codes).

	line_comments(Codes) -->
		{ split_line(Codes, Line, Rest) },
		[37], codes(Line), [10],
		(	{ Rest == none } ->
			[]
		;	line_comments(Rest)
		).

	split_line([], [], none).
	split_line([10| Rest], [], Rest) :-
		!.
	split_line([Code| Codes], [Code| Line], Rest) :-
		split_line(Codes, Line, Rest).

	% the formula of an annotated formula is enclosed in parentheses

	annotated_formula(tff, type, type(Symbol, Type)) -->
		!,
		{ atom(Symbol), ensure_tff_type(Type) },
		plain_atomic_word(Symbol), text(': '), type_text(Type).
	annotated_formula(thf, type, type(Symbol, Type)) -->
		!,
		{ atom(Symbol) },
		plain_atomic_word(Symbol), text(': '), type_text(Type).
	annotated_formula(tff, _, subtype(Left, Right)) -->
		!,
		{ ensure_atomic_type(Left), ensure_atomic_type(Right) },
		type_text(Left), text(' << '), type_text(Right).
	annotated_formula(Language, _, Formula) -->
		{ Language == cnf },
		!,
		{ check_formula_language(Language, Formula) },
		text('('), clause_text(Formula), text(')').
	annotated_formula(thf, _, Formula) -->
		!,
		text('('), thf_formula_text(Formula), text(')').
	annotated_formula(tcf, _, Formula) -->
		{ Formula = typing(_, _) },
		!,
		tcf_formula_text(Formula).
	annotated_formula(tcf, _, Formula) -->
		!,
		{ check_formula_language(tcf, Formula) },
		tcf_formula_text(Formula).
	annotated_formula(tpi, _, Formula) -->
		!,
		{ check_formula_language(fof, Formula) },
		text('('), formula_text(Formula), text(')').
	annotated_formula(Language, _, Formula) -->
		{ check_formula_language(Language, Formula) },
		text('('), formula_text(Formula), text(')').

	clause_text(Formula) -->
		{ clause(Formula) },
		!,
		formula_text(Formula).
	clause_text(Formula) -->
		{ domain_error(tptp_clause, Formula) }.

	clause(or(Literals)) :-
		!,
		literals(Literals).
	clause(Literal) :-
		literal(Literal).

	literals([]).
	literals([Literal| Literals]) :-
		literal(Literal),
		literals(Literals).

	literal(not(Atom)) :-
		!,
		atomic_formula(Atom).
	literal(Atom) :-
		atomic_formula(Atom).

	atomic_formula(atom(_, _)).
	atomic_formula(equal(_, _)).
	atomic_formula(not_equal(_, _)).

	% annotations: the source and the useful information are general terms

	annotations(none) -->
		!,
		[].
	annotations(source(Source)) -->
		!,
		text(','), general_term(Source).
	annotations(source(Source, UsefulInfo)) -->
		!,
		text(','), general_term(Source), text(','), general_term(UsefulInfo).
	annotations(Annotations) -->
		{ domain_error(tptp_annotations, Annotations) }.

	% formulas: binary formulas, quantified formulas, and negations as operands are parenthesized

	thf_formula_text(and(Operands)) -->
		{ is_list(Operands), Operands = [_, _| _] },
		!,
		thf_connective_text(Operands, ' & ').
	thf_formula_text(or(Operands)) -->
		{ is_list(Operands), Operands = [_, _| _] },
		!,
		thf_connective_text(Operands, ' | ').
	thf_formula_text(implies(Left, Right)) -->
		!,
		thf_binary_text(Left, ' => ', Right).
	thf_formula_text(implied_by(Left, Right)) -->
		!,
		thf_binary_text(Left, ' <= ', Right).
	thf_formula_text(equiv(Left, Right)) -->
		!,
		thf_binary_text(Left, ' <=> ', Right).
	thf_formula_text(xor(Left, Right)) -->
		!,
		thf_binary_text(Left, ' <~> ', Right).
	thf_formula_text(nor(Left, Right)) -->
		!,
		thf_binary_text(Left, ' ~| ', Right).
	thf_formula_text(nand(Left, Right)) -->
		!,
		thf_binary_text(Left, ' ~& ', Right).
	thf_formula_text(not(Formula)) -->
		!,
		text('~ '), thf_parenthesized_text(Formula).
	thf_formula_text(forall(Variables, Body)) -->
		!,
		thf_quantified_text('! ', Variables, Body).
	thf_formula_text(exists(Variables, Body)) -->
		!,
		thf_quantified_text('? ', Variables, Body).
	thf_formula_text(lambda(Variables, Body)) -->
		!,
		thf_quantified_text('^ ', Variables, Body).
	thf_formula_text(choice(Variables, Body)) -->
		!,
		thf_quantified_text('@+ ', Variables, Body).
	thf_formula_text(description(Variables, Body)) -->
		!,
		thf_quantified_text('@- ', Variables, Body).
	thf_formula_text(forall_type(Variables, Body)) -->
		!,
		thf_quantified_text('!> ', Variables, Body).
	thf_formula_text(exists_type(Variables, Body)) -->
		!,
		thf_quantified_text('?* ', Variables, Body).
	thf_formula_text(apply(Function, Argument)) -->
		!,
		thf_apply_left_text(Function), text(' @ '),
		thf_apply_right_text(Argument).
	thf_formula_text(equal(Left, Right)) -->
		!,
		thf_infix_text(Left, ' = ', Right).
	thf_formula_text(not_equal(Left, Right)) -->
		!,
		thf_infix_text(Left, ' != ', Right).
	thf_formula_text(definition(Left, Right)) -->
		!,
		thf_infix_text(Left, ' == ', Right).
	thf_formula_text(subtype(Left, Right)) -->
		!,
		thf_infix_text(Left, ' << ', Right).
	thf_formula_text(typing(Atom, Type)) -->
		!,
		thf_formula_text(Atom), text(': '), type_text(Type).
	thf_formula_text(sequent(Left, Right)) -->
		!,
		thf_formula_text(Left), text(' --> '), thf_formula_text(Right).
	thf_formula_text(tuple(Items)) -->
		{ is_list(Items) },
		!,
		text('['), thf_formula_list_text(Items), text(']').
	thf_formula_text(conditional(Condition, Then, Else)) -->
		!,
		text('$ite('), thf_formula_text(Condition), text(','),
		thf_formula_text(Then), text(','), thf_formula_text(Else), text(')').
	thf_formula_text(let(Declarations, Definitions, Body)) -->
		!,
		{ is_list(Declarations), Declarations \== [], is_list(Definitions), Definitions \== [] },
		text('$let('), thf_let_declarations_text(Declarations), text(','),
		thf_let_definitions_text(Definitions), text(','),
		thf_formula_text(Body), text(')').
	thf_formula_text(connective(Symbol)) -->
		!,
		text('('), text(Symbol), text(')').
	thf_formula_text(fun(Name, [])) -->
		{ thf_defined_term(Name) },
		!,
		text(Name).
	thf_formula_text(fun(Name, Arguments)) -->
		!,
		{ atom(Name) },
		atomic_word(Name), thf_arguments_text(Arguments).
	thf_formula_text(var(Name)) -->
		!,
		variable_name(Name).
	thf_formula_text(integer(Value)) -->
		{ integer(Value) },
		!,
		number_text(Value).
	thf_formula_text(rational(Numerator, Denominator)) -->
		{ integer(Numerator), integer(Denominator), Denominator > 0 },
		!,
		number_text(Numerator), text('/'), number_text(Denominator).
	thf_formula_text(real(Text)) -->
		{ real_value(Text, Value) },
		!,
		text(Value).
	thf_formula_text(distinct_object(Text)) -->
		{ atom(Text), Text \== '' },
		!,
		quoted_text(Text, 34).
	thf_formula_text(Formula) -->
		{ domain_error(tptp_thf_formula, Formula) }.

	thf_binary_text(Left, Connective, Right) -->
		thf_parenthesized_text(Left), text(Connective),
		thf_parenthesized_text(Right).

	thf_connective_text([Formula], _) -->
		!,
		thf_parenthesized_text(Formula).
	thf_connective_text([Formula| Formulas], Connective) -->
		thf_parenthesized_text(Formula), text(Connective),
		thf_connective_text(Formulas, Connective).

	thf_infix_text(Left, Operator, Right) -->
		thf_parenthesized_text(Left), text(Operator),
		thf_parenthesized_text(Right).

	thf_apply_left_text(apply(Function, Argument)) -->
		!,
		thf_formula_text(apply(Function, Argument)).
	thf_apply_left_text(Formula) -->
		thf_atomic_or_parenthesized_text(Formula).

	thf_apply_right_text(apply(Function, Argument)) -->
		!,
		text('('), thf_formula_text(apply(Function, Argument)), text(')').
	thf_apply_right_text(Formula) -->
		thf_atomic_or_parenthesized_text(Formula).

	thf_atomic_or_parenthesized_text(Formula) -->
		{ thf_atomic_formula(Formula) },
		!,
		thf_formula_text(Formula).
	thf_atomic_or_parenthesized_text(Formula) -->
		thf_parenthesized_text(Formula).

	thf_atomic_formula(fun(_, _)).
	thf_atomic_formula(var(_)).
	thf_atomic_formula(integer(_)).
	thf_atomic_formula(rational(_, _)).
	thf_atomic_formula(real(_)).
	thf_atomic_formula(distinct_object(_)).
	thf_atomic_formula(tuple(_)).
	thf_atomic_formula(connective(_)).

	thf_defined_term('!!').
	thf_defined_term('??').
	thf_defined_term('@@+').
	thf_defined_term('@@-').
	thf_defined_term('@=').

	thf_parenthesized_text(Formula) -->
		{ thf_atomic_formula(Formula) },
		!,
		thf_formula_text(Formula).
	thf_parenthesized_text(Formula) -->
		text('('), thf_formula_text(Formula), text(')').

	thf_quantified_text(Quantifier, Variables, Body) -->
		{ is_list(Variables), Variables = [_| _] },
		!,
		text(Quantifier), text('['), thf_variables_text(Variables),
		text('] : '), thf_parenthesized_text(Body).
	thf_quantified_text(_, Variables, _) -->
		{ domain_error(tptp_variables, Variables) }.

	thf_variables_text([Variable]) -->
		!,
		thf_variable_text(Variable).
	thf_variables_text([Variable| Variables]) -->
		thf_variable_text(Variable), text(', '), thf_variables_text(Variables).

	thf_variable_text(var(Name, Type)) -->
		!,
		variable_name(Name), text(': '), type_text(Type).
	thf_variable_text(Variable) -->
		{ domain_error(tptp_variable, Variable) }.

	thf_arguments_text([]) -->
		!,
		[].
	thf_arguments_text(Arguments) -->
		{ is_list(Arguments), Arguments = [_| _] },
		!,
		text('('), thf_formula_list_text(Arguments), text(')').
	thf_arguments_text(Arguments) -->
		{ domain_error(tptp_arguments, Arguments) }.

	thf_formula_list_text([Formula]) -->
		!,
		thf_formula_text(Formula).
	thf_formula_list_text([Formula| Formulas]) -->
		thf_formula_text(Formula), text(','),
		thf_formula_list_text(Formulas).

	thf_let_declarations_text([Declaration]) -->
		!,
		type_declaration_text(Declaration).
	thf_let_declarations_text(Declarations) -->
		text('['), type_declarations_text(Declarations), text(']').

	thf_let_definitions_text([Definition]) -->
		!,
		thf_assignment_text(Definition).
	thf_let_definitions_text(Definitions) -->
		text('['), thf_assignments_text(Definitions), text(']').

	thf_assignments_text([Definition]) -->
		!,
		thf_assignment_text(Definition).
	thf_assignments_text([Definition| Definitions]) -->
		thf_assignment_text(Definition), text(','),
		thf_assignments_text(Definitions).

	thf_assignment_text(assignment(Left, Right)) -->
		!,
		thf_formula_text(Left), text(' := '), thf_formula_text(Right).
	thf_assignment_text(Definition) -->
		{ domain_error(tptp_definition, Definition) }.

	tcf_formula_text(forall(Variables, Body)) -->
		!,
		{ is_list(Variables), Variables = [_| _] },
		text('! ['), variables_text(Variables), text('] : '),
		tcf_quantified_body_text(Body).
	tcf_formula_text(typing(Symbol, Type)) -->
		!,
		{ atom(Symbol) },
		plain_atomic_word(Symbol), text(': '), type_text(Type).
	tcf_formula_text(Formula) -->
		{ clause(Formula) },
		!,
		formula_text(Formula).
	tcf_formula_text(Formula) -->
		{ domain_error(tptp_clause, Formula) }.

	% a nested quantifier cannot be parenthesized but a clause can
	tcf_quantified_body_text(forall(Variables, Body)) -->
		!,
		tcf_formula_text(forall(Variables, Body)).
	tcf_quantified_body_text(Body) -->
		text('('), tcf_formula_text(Body), text(')').

	standalone_text(Formula) -->
		{ atomic_type(Formula) },
		!,
		type_text(Formula).
	standalone_text(mapping(ArgumentTypes, Result)) -->
		!,
		type_text(mapping(ArgumentTypes, Result)).
	standalone_text(product(Types)) -->
		!,
		type_text(product(Types)).
	standalone_text(union(Left, Right)) -->
		!,
		type_text(union(Left, Right)).
	standalone_text(apply(Function, Argument)) -->
		!,
		type_text(apply(Function, Argument)).
	standalone_text(forall_type(Variables, Body)) -->
		!,
		type_quantifier_text(forall_type(Variables, Body)).
	standalone_text(exists_type(Variables, Body)) -->
		!,
		type_quantifier_text(exists_type(Variables, Body)).
	standalone_text(lambda(Variables, Body)) -->
		!,
		thf_formula_text(lambda(Variables, Body)).
	standalone_text(choice(Variables, Body)) -->
		!,
		thf_formula_text(choice(Variables, Body)).
	standalone_text(description(Variables, Body)) -->
		!,
		thf_formula_text(description(Variables, Body)).
	standalone_text(definition(Left, Right)) -->
		!,
		thf_formula_text(definition(Left, Right)).
	standalone_text(subtype(Left, Right)) -->
		!,
		thf_formula_text(subtype(Left, Right)).
	standalone_text(typing(Atom, Type)) -->
		!,
		thf_formula_text(typing(Atom, Type)).
	standalone_text(sequent(Left, Right)) -->
		!,
		thf_formula_text(sequent(Left, Right)).
	standalone_text(connective(Symbol)) -->
		!,
		thf_formula_text(connective(Symbol)).
	standalone_text(Term) -->
		{ term(Term) },
		!,
		term_text(Term).
	standalone_text(Formula) -->
		!,
		formula_text(Formula).

	% without a context, a type quantifier with a body that is a valid type is
	% a type; otherwise, it is a formula (e.g., the body of a THF formula)
	type_quantifier_text(Type) -->
		{ check_tff_type(Type) },
		!,
		type_text(Type).
	type_quantifier_text(forall_type(Variables, Body)) -->
		!,
		thf_formula_text(forall_type(Variables, Body)).
	type_quantifier_text(exists_type(Variables, Body)) -->
		thf_formula_text(exists_type(Variables, Body)).

	term(var(Name)) :-
		atom(Name),
		!.
	term(fun(Name, _Arguments)) :-
		atom(Name),
		!.
	term(integer(Value)) :-
		integer(Value),
		!.
	term(rational(_, _)) :-
		!.
	term(real(Text)) :-
		atom(Text),
		!.
	term(distinct_object(Text)) :-
		atom(Text),
		!.
	term(tuple(Items)) :-
		is_list(Items),
		!.
	term(conditional(_, _, _)) :- !.
	term(let(_, _, _)) :- !.

	formula_text(Formula) -->
		{ binary_formula(Formula, Connective, Operands) },
		!,
		binary_text(Connective, Operands).
	formula_text(Formula) -->
		unitary_text(Formula).

	unitary_text(Formula) -->
		{ binary_formula(Formula, _, _) },
		!,
		text('('), formula_text(Formula), text(')').
	unitary_text(atom(Predicate, Arguments)) -->
		!,
		{ atom(Predicate) },
		atomic_word(Predicate), arguments_text(Arguments).
	unitary_text(equal(Left, Right)) -->
		!,
		equality_operand_text(Left), text(' = '), equality_operand_text(Right).
	unitary_text(not_equal(Left, Right)) -->
		!,
		equality_operand_text(Left), text(' != '), equality_operand_text(Right).
	unitary_text(not(Formula)) -->
		!,
		text('~ '), unitary_text(Formula).
	unitary_text(forall(Variables, Body)) -->
		!,
		quantified_text('! ', Variables, Body).
	unitary_text(exists(Variables, Body)) -->
		!,
		quantified_text('? ', Variables, Body).
	unitary_text(conditional(Condition, Then, Else)) -->
		!,
		term_text(conditional(Condition, Then, Else)).
	unitary_text(let(Declarations, Definitions, Body)) -->
		!,
		term_text(let(Declarations, Definitions, Body)).
	unitary_text(var(Name)) -->
		!,
		variable_name(Name).
	unitary_text(Formula) -->
		{ domain_error(tptp_formula, Formula) }.

	quantified_text(Quantifier, Variables, Body) -->
		{ is_list(Variables), Variables = [_| _] },
		!,
		text(Quantifier), text('['), variables_text(Variables), text('] : '), unitary_text(Body).
	quantified_text(_, Variables, _) -->
		{ domain_error(tptp_variables, Variables) }.

	variables_text([Variable]) -->
		!,
		variable_text(Variable).
	variables_text([Variable| Variables]) -->
		variable_text(Variable), text(', '), variables_text(Variables).

	variable_text(var(Name)) -->
		!,
		variable_name(Name).
	variable_text(var(Name, Type)) -->
		!,
		variable_name(Name), text(': '), type_text(Type).
	variable_text(Variable) -->
		{ domain_error(tptp_variable, Variable) }.

	binary_formula(and(Operands), '&', Operands).
	binary_formula(or(Operands), '|', Operands).
	binary_formula(implies(Left, Right), '=>', [Left, Right]).
	binary_formula(implied_by(Left, Right), '<=', [Left, Right]).
	binary_formula(equiv(Left, Right), '<=>', [Left, Right]).
	binary_formula(xor(Left, Right), '<~>', [Left, Right]).
	binary_formula(nor(Left, Right), '~|', [Left, Right]).
	binary_formula(nand(Left, Right), '~&', [Left, Right]).

	check_formula_language(Language, forall(Variables, Body)) :-
		!,
		check_variables_language(Language, Variables),
		check_formula_language(Language, Body).
	check_formula_language(Language, exists(Variables, Body)) :-
		!,
		check_variables_language(Language, Variables),
		check_formula_language(Language, Body).
	check_formula_language(Language, not(Formula)) :-
		!,
		check_formula_language(Language, Formula).
	check_formula_language(Language, and(Formulas)) :-
		!,
		check_formulas_language(Language, Formulas).
	check_formula_language(Language, or(Formulas)) :-
		!,
		check_formulas_language(Language, Formulas).
	check_formula_language(Language, atom(_, Arguments)) :-
		!,
		check_terms_language(Language, Arguments).
	check_formula_language(Language, equal(Left, Right)) :-
		!,
		check_term_language(Language, Left),
		check_term_language(Language, Right).
	check_formula_language(Language, not_equal(Left, Right)) :-
		!,
		check_term_language(Language, Left),
		check_term_language(Language, Right).
	check_formula_language(tcf, typing(_, Type)) :-
		!,
		ensure_tff_type(Type).
	check_formula_language(tff, conditional(Condition, Then, Else)) :-
		!,
		check_tff_term(conditional(Condition, Then, Else)).
	check_formula_language(tff, let(Declarations, Definitions, Body)) :-
		!,
		check_tff_term(let(Declarations, Definitions, Body)).
	check_formula_language(tff, var(_)) :-
		!.
	check_formula_language(_, Formula) :-
		Formula = var(_),
		domain_error(tptp_formula, Formula).
	check_formula_language(Language, Formula) :-
		(	Formula = conditional(_, _, _) ; Formula = let(_, _, _) ),
		domain_error(tptp_formula, Formula-Language).
	check_formula_language(Language, Formula) :-
		binary_formula(Formula, _, [Left, Right]),
		!,
		check_formula_language(Language, Left),
		check_formula_language(Language, Right).
	check_formula_language(_, _) :-
		!.

	check_variables_language(_, Variables) :-
		\+ is_list(Variables),
		!.
	check_variables_language(_, []) :-
		!.
	check_variables_language(Language, [Variable| Variables]) :-
		check_variable_language(Language, Variable),
		check_variables_language(Language, Variables).

	check_variable_language(Language, Variable) :-
		Variable = var(_, _),
		Language \== tff,
		Language \== tcf,
		domain_error(tptp_variable, Variable).
	check_variable_language(Language, var(_, Type)) :-
		( Language == tff ; Language == tcf ),
		!,
		ensure_tff_type(Type).
	check_variable_language(_, _) :-
		!.

	check_formulas_language(_, Formulas) :-
		\+ is_list(Formulas),
		!.
	check_formulas_language(_, []) :-
		!.
	check_formulas_language(Language, [Formula| Formulas]) :-
		check_formula_language(Language, Formula),
		check_formulas_language(Language, Formulas).

	check_terms_language(_, Terms) :-
		\+ is_list(Terms),
		!.
	check_terms_language(_, []) :-
		!.
	check_terms_language(Language, [Term| Terms]) :-
		check_term_language(Language, Term),
		check_terms_language(Language, Terms).

	check_term_language(tff, Term) :-
		!,
		check_tff_term(Term).
	check_term_language(_, Term) :-
		(	Term = tuple(_) ->
			domain_error(tptp_term, Term)
		;	Term = conditional(_, _, _) ->
			domain_error(tptp_term, Term)
		;	Term = let(_, _, _) ->
			domain_error(tptp_term, Term)
		;	Term = atom(_, _) ->
			domain_error(tptp_term, Term)
		;	Term = not(_) ->
			domain_error(tptp_term, Term)
		;	binary_formula(Term, _, _) ->
			domain_error(tptp_term, Term)
		;	Term = forall(_, _) ->
			domain_error(tptp_term, Term)
		;	Term = exists(_, _) ->
			domain_error(tptp_term, Term)
		;	Term = fun(_, Arguments) ->
			(	is_list(Arguments) ->
				check_terms_language(fof, Arguments)
			;	domain_error(tptp_arguments, Arguments)
			)
		;	true
		).

	check_tff_term(conditional(Condition, Then, Else)) :-
		!,
		check_formula_language(tff, Condition),
		check_tff_term(Then),
		check_tff_term(Else).
	check_tff_term(let(Declarations, Definitions, Body)) :-
		!,
		is_list(Declarations),
		is_list(Definitions),
		check_tff_term(Body).
	check_tff_term(tuple(Items)) :-
		!,
		check_tff_terms(Items).
	check_tff_term(fun(_, Arguments)) :-
		!,
		(	is_list(Arguments) ->
			check_tff_terms(Arguments)
		;	domain_error(tptp_arguments, Arguments)
		).
	check_tff_term(Formula) :-
		(	Formula = atom(_, _) ;
			Formula = not_equal(_, _) ;
			Formula = equal(_, _) ;
			Formula = not(_) ;
			Formula = forall(_, _) ;
			Formula = exists(_, _) ;
			binary_formula(Formula, _, _)
		),
		!,
		check_formula_language(tff, Formula).
	check_tff_term(_).

	check_tff_terms(Items) :-
		(	is_list(Items) ->
			check_tff_terms_list(Items)
		;	domain_error(tptp_term, Items)
		).

	check_tff_terms_list([]) :-
		!.
	check_tff_terms_list([Term| Terms]) :-
		check_tff_term(Term),
		check_tff_terms_list(Terms).

	binary_text(Connective, [First, Second| Rest]) -->
		{ is_list(Rest) },
		!,
		unitary_text(First), operands_text([Second| Rest], Connective).
	binary_text(Connective, Operands) -->
		{ domain_error(tptp_formula, Connective-Operands) }.

	operands_text([], _) -->
		[].
	operands_text([Operand| Operands], Connective) -->
		text(' '), text(Connective), text(' '), unitary_text(Operand),
		operands_text(Operands, Connective).

	% terms

	arguments_text([]) -->
		!,
		[].
	arguments_text(Arguments) -->
		{ is_list(Arguments), Arguments = [_| _] },
		!,
		text('('), terms_text(Arguments), text(')').
	arguments_text(Arguments) -->
		{ domain_error(tptp_arguments, Arguments) }.

	terms_text([Term]) -->
		!,
		term_text(Term).
	terms_text([Term| Terms]) -->
		term_text(Term), text(','), terms_text(Terms).

	term_text(var(Name)) -->
		!,
		variable_name(Name).
	term_text(fun(Name, Arguments)) -->
		!,
		{ atom(Name) },
		atomic_word(Name), arguments_text(Arguments).
	term_text(tuple(Items)) -->
		{ is_list(Items) },
		!,
		text('['), tff_terms_text(Items), text(']').
	term_text(conditional(Condition, Then, Else)) -->
		!,
		text('$ite('), formula_text(Condition), text(','),
		term_text(Then), text(','), term_text(Else), text(')').
	term_text(let(Declarations, Definitions, Body)) -->
		!,
		{ is_list(Declarations), Declarations \== [], is_list(Definitions), Definitions \== [] },
		text('$let('), let_declarations_text(Declarations), text(','),
		let_definitions_text(Definitions), text(','), term_text(Body), text(')').
	term_text(integer(Value)) -->
		{ integer(Value) },
		!,
		number_text(Value).
	term_text(rational(Numerator, Denominator)) -->
		{ integer(Numerator), integer(Denominator), Denominator > 0 },
		!,
		number_text(Numerator), text('/'), number_text(Denominator).
	term_text(real(Text)) -->
		{ real_value(Text, Value) },
		!,
		text(Value).
	term_text(distinct_object(Text)) -->
		{ atom(Text), Text \== '' },
		!,
		quoted_text(Text, 34).
	term_text(atom(Predicate, Arguments)) -->
		!,
		text('('), formula_text(atom(Predicate, Arguments)), text(')').
	term_text(Formula) -->
		{ tff_formula_term(Formula) },
		!,
		formula_text(Formula).
	term_text(Term) -->
		{ domain_error(tptp_term, Term) }.

	equality_operand_text(Formula) -->
		{ tff_formula_term(Formula) },
		!,
		text('('), formula_text(Formula), text(')').
	equality_operand_text(Term) -->
		term_text(Term).

	tff_formula_term(atom(_, _)).
	tff_formula_term(equal(_, _)).
	tff_formula_term(not_equal(_, _)).
	tff_formula_term(not(_)).
	tff_formula_term(and(_)).
	tff_formula_term(or(_)).
	tff_formula_term(implies(_, _)).
	tff_formula_term(implied_by(_, _)).
	tff_formula_term(equiv(_, _)).
	tff_formula_term(xor(_, _)).
	tff_formula_term(nor(_, _)).
	tff_formula_term(nand(_, _)).
	tff_formula_term(forall(_, _)).
	tff_formula_term(exists(_, _)).

	tff_terms_text([]) -->
		[].
	tff_terms_text([Term]) -->
		!,
		term_text(Term).
	tff_terms_text([Term| Terms]) -->
		term_text(Term), text(','), tff_terms_text(Terms).

	let_declarations_text([Declaration]) -->
		!,
		type_declaration_text(Declaration).
	let_declarations_text(Declarations) -->
		text('['), type_declarations_text(Declarations), text(']').

	type_declarations_text([Declaration]) -->
		!,
		type_declaration_text(Declaration).
	type_declarations_text([Declaration| Declarations]) -->
		type_declaration_text(Declaration), text(','),
		type_declarations_text(Declarations).

	type_declaration_text(type(Symbol, Type)) -->
		{ atom(Symbol) },
		!,
		plain_atomic_word(Symbol), text(': '), type_text(Type).
	type_declaration_text(typing(Symbol, Type)) -->
		{ atom(Symbol) },
		!,
		plain_atomic_word(Symbol), text(': '), type_text(Type).
	type_declaration_text(typing(Atom, Type)) -->
		{ ground(Atom) },
		!,
		thf_formula_text(Atom), text(': '), type_text(Type).
	type_declaration_text(Declaration) -->
		{ domain_error(tptp_type_declaration, Declaration) }.

	let_definitions_text([Definition]) -->
		!,
		assignment_text(Definition).
	let_definitions_text(Definitions) -->
		text('['), assignments_text(Definitions), text(']').

	assignments_text([Definition]) -->
		!,
		assignment_text(Definition).
	assignments_text([Definition| Definitions]) -->
		assignment_text(Definition), text(','),
		assignments_text(Definitions).

	assignment_text(assignment(Left, Right)) -->
		!,
		term_text(Left), text(' := '), term_text(Right).
	assignment_text(Definition) -->
		{ domain_error(tptp_definition, Definition) }.

	% types (TFF)

	atomic_type(fun(Name, Arguments)) :-
		atom(Name),
		is_list(Arguments),
		atomic_types(Arguments),
		!.
	atomic_type(var(Name)) :-
		atom(Name),
		!.
	atomic_type(tuple_type(Types)) :-
		is_list(Types),
		types(Types),
		!.

	atomic_types([]) :-
		!.
	atomic_types([Type| Types]) :-
		atomic_type(Type),
		atomic_types(Types).

	check_tff_type(mapping(ArgumentTypes, Result)) :-
		!,
		is_list(ArgumentTypes),
		ArgumentTypes = [_| _],
		atomic_types(ArgumentTypes),
		atomic_type(Result).
	check_tff_type(forall_type(Variables, Type)) :-
		!,
		check_tff_type_variables(Variables),
		check_tff_monotype(Type).
	check_tff_type(exists_type(Variables, Type)) :-
		!,
		check_tff_type_variables(Variables),
		check_tff_monotype(Type).
	check_tff_type(tuple_type(Types)) :-
		!,
		is_list(Types),
		check_tff_top_types(Types).
	check_tff_type(Type) :-
		atomic_type(Type).

	ensure_atomic_type(Type) :-
		(	atomic_type(Type) ->
			true
		;	domain_error(tptp_type, Type)
		).

	ensure_tff_type(Type) :-
		(	check_tff_type(Type) ->
			true
		;	domain_error(tptp_type, Type)
		).

	check_tff_monotype(Type) :-
		(	Type = mapping(_, _) ->
			check_tff_type(Type)
		;	Type = forall_type(_, _) ->
			check_tff_type(Type)
		;	Type = exists_type(_, _) ->
			check_tff_type(Type)
		;	atomic_type(Type)
		).

	check_tff_type_variables([]) :-
		!.
	check_tff_type_variables([var(_)| Variables]) :-
		check_tff_type_variables(Variables).
	check_tff_type_variables([var(_, Type)| Variables]) :-
		ensure_tff_type(Type),
		check_tff_type_variables(Variables).

	check_tff_top_types([]) :-
		!.
	check_tff_top_types([Type| Types]) :-
		ensure_tff_type(Type),
		check_tff_top_types(Types).

	types([]) :-
		!.
	types([Type| Types]) :-
		(	atomic_type(Type) ;
			Type = mapping(_, _) ;
			Type = forall_type(_, _) ;
			Type = exists_type(_, _)
		),
		types(Types).

	type_text(fun(Name, Arguments)) -->
		!,
		{ atom(Name) },
		atomic_word(Name), type_arguments_text(Arguments).
	type_text(var(Name)) -->
		!,
		variable_name(Name).
	type_text(tuple_type(Types)) -->
		{ is_list(Types) },
		!,
		text('['), tuple_types_text(Types), text(']').
	type_text(forall_type(Variables, Type)) -->
		!,
		quantified_type_text('!> ', Variables, Type).
	type_text(exists_type(Variables, Type)) -->
		!,
		quantified_type_text('?* ', Variables, Type).
	type_text(product(Types)) -->
		{ is_list(Types), Types = [_, _| _] },
		!,
		product_type_text(Types).
	type_text(union(Left, Right)) -->
		!,
		text('('), union_operand_text(Left), text(' + '), union_operand_text(Right), text(')').
	type_text(apply(Type, Argument)) -->
		!,
		text('('), grouped_type_text(Type), text(' @ '), grouped_type_text(Argument), text(')').
	type_text(mapping(ArgumentTypes, Result)) -->
		{ is_list(ArgumentTypes), ArgumentTypes = [_| _] },
		!,
		mapping_arguments_text(ArgumentTypes), text(' > '), mapping_result_text(Result).
	type_text(Type) -->
		{ domain_error(tptp_type, Type) }.

	tuple_types_text([]) -->
		[].
	tuple_types_text([Type]) -->
		!,
		type_text(Type).
	tuple_types_text([Type| Types]) -->
		type_text(Type), text(','), tuple_types_text(Types).

	quantified_type_text(Quantifier, Variables, Type) -->
		{ is_list(Variables), Variables = [_| _] },
		text(Quantifier), text('['), variables_text(Variables), text('] : '),
		monotype_text(Type).

	product_type_text([Type]) -->
		!,
		grouped_type_text(Type).
	product_type_text([Type| Types]) -->
		grouped_type_text(Type), text(' * '), product_type_text(Types).

	monotype_text(mapping(ArgumentTypes, Result)) -->
		!,
		text('('), type_text(mapping(ArgumentTypes, Result)), text(')').
	monotype_text(Type) -->
		type_text(Type).

	type_arguments_text([]) -->
		!,
		[].
	type_arguments_text(Types) -->
		{ is_list(Types), Types = [_| _] },
		!,
		text('('), types_text(Types), text(')').
	type_arguments_text(Types) -->
		{ domain_error(tptp_type_arguments, Types) }.

	types_text([Type]) -->
		!,
		grouped_type_text(Type).
	types_text([Type| Types]) -->
		grouped_type_text(Type), text(','), types_text(Types).

	mapping_arguments_text([Type]) -->
		!,
		grouped_type_text(Type).
	mapping_arguments_text(Types) -->
		{ is_list(Types), Types = [_, _| _] },
		!,
		text('('), product_type_text(Types), text(')').
	mapping_arguments_text(Types) -->
		{ domain_error(tptp_type_arguments, Types) }.

	% mappings are right associative
	mapping_result_text(mapping(ArgumentTypes, Result)) -->
		!,
		type_text(mapping(ArgumentTypes, Result)).
	mapping_result_text(Type) -->
		grouped_type_text(Type).

	% products bind tighter than unions
	union_operand_text(product(Types)) -->
		!,
		type_text(product(Types)).
	union_operand_text(Type) -->
		grouped_type_text(Type).

	% types that must be parenthesized when they are an operand of another type
	grouped_type_text(Type) -->
		{ nested_type(Type) },
		!,
		text('('), type_text(Type), text(')').
	grouped_type_text(Type) -->
		type_text(Type).

	nested_type(mapping(_, _)).
	nested_type(product(_)).
	nested_type(forall_type(_, _)).
	nested_type(exists_type(_, _)).

	% general terms (sources and useful information)

	general_term(List) -->
		{ is_list(List) },
		!,
		text('['), general_terms(List), text(']').
	general_term(colon(Left, Right)) -->
		!,
		general_term(Left), text(':'), general_term(Right).
	general_term(formula_data(Language, Formula)) -->
		!,
		formula_data(Language, Formula).
	general_term(var(Name)) -->
		!,
		variable_name(Name).
	general_term(fun(Name, Arguments)) -->
		{ atom(Name), is_list(Arguments) },
		!,
		atomic_word(Name),
		(	{ Arguments == [] } ->
			[]
		;	text('('), general_terms(Arguments), text(')')
		).
	general_term(integer(Value)) -->
		{ integer(Value) },
		!,
		number_text(Value).
	general_term(rational(Numerator, Denominator)) -->
		{ integer(Numerator), integer(Denominator), Denominator > 0 },
		!,
		number_text(Numerator), text('/'), number_text(Denominator).
	general_term(real(Text)) -->
		{ real_value(Text, Value) },
		!,
		text(Value).
	general_term(distinct_object(Text)) -->
		{ atom(Text), Text \== '' },
		!,
		quoted_text(Text, 34).
	general_term(Term) -->
		{ domain_error(tptp_general_term, Term) }.

	general_terms([]) -->
		!,
		[].
	general_terms([Term]) -->
		!,
		general_term(Term).
	general_terms([Term| Terms]) -->
		general_term(Term), text(','), general_terms(Terms).

	formula_data(fot, Term) -->
		!,
		text('$fot('), term_text(Term), text(')').
	formula_data(cnf, Formula) -->
		{ clause(Formula) },
		!,
		text('$cnf('), formula_text(Formula), text(')').
	formula_data(thf, Formula) -->
		!,
		text('$thf('), thf_formula_text(Formula), text(')').
	formula_data(Language, Formula) -->
		{ ( Language == fof ; Language == tff ), check_formula_language(Language, Formula) },
		!,
		text('$'), text(Language), text('('), formula_text(Formula), text(')').
	formula_data(cnf, Formula) -->
		{ domain_error(tptp_clause, Formula) }.
	formula_data(Language, _) -->
		{ domain_error(tptp_language, Language) }.

	% lexical elements

	variable_name(Name) -->
		{ atom(Name), atom_codes(Name, [First| Rest]), upper(First), word_chars_only(Rest) },
		!,
		text(Name).
	variable_name(Name) -->
		{ domain_error(tptp_variable_name, Name) }.

	% atomic words are written plain when they are lower words or defined/system words
	atomic_word(Atom) -->
		{ atom_codes(Atom, Codes), Codes \== [] },
		!,
		(	{ plain_word(Codes) } ->
			codes(Codes)
		;	quoted_codes(Codes, 39)
		).
	atomic_word(Atom) -->
		{ domain_error(tptp_atomic_word, Atom) }.

	% names, roles, and type symbols cannot be defined or system words
	plain_atomic_word(Atom) -->
		{ atom_codes(Atom, Codes), Codes \== [] },
		!,
		(	{ Codes = [First| Rest], lower(First), word_chars_only(Rest) } ->
			codes(Codes)
		;	quoted_codes(Codes, 39)
		).
	plain_atomic_word(Atom) -->
		{ domain_error(tptp_atomic_word, Atom) }.

	plain_word([36, 36, First| Rest]) :-
		!,
		lower(First),
		word_chars_only(Rest).
	plain_word([36, First| Rest]) :-
		!,
		lower(First),
		word_chars_only(Rest).
	plain_word([First| Rest]) :-
		lower(First),
		word_chars_only(Rest).

	word_chars_only([]).
	word_chars_only([Code| Codes]) :-
		(	lower(Code) -> true
		;	upper(Code) -> true
		;	Code >= 48, Code =< 57 -> true
		;	Code =:= 95
		),
		word_chars_only(Codes).

	lower(Code) :-
		Code >= 97, Code =< 122.

	upper(Code) :-
		Code >= 65, Code =< 90.

	quoted_atom(Atom) -->
		{ atom(Atom), Atom \== '' },
		!,
		quoted_text(Atom, 39).
	quoted_atom(Atom) -->
		{ domain_error(tptp_file_name, Atom) }.

	quoted_text(Atom, Quote) -->
		{ atom_codes(Atom, Codes) },
		quoted_codes(Codes, Quote).

	quoted_codes(Codes, Quote) -->
		[Quote], escaped_codes(Codes, Quote), [Quote].

	escaped_codes([], _) -->
		[].
	escaped_codes([Code| Codes], Quote) -->
		(	{ Code =:= Quote ; Code =:= 92 } ->
			[92, Code]
		;	[Code]
		),
		escaped_codes(Codes, Quote).

	number_text(Number) -->
		{ number_codes(Number, Codes) },
		codes(Codes).

	text(Atom) -->
		{ atom_codes(Atom, Codes) },
		codes(Codes).

	real_value(Text, Value) :-
		atom(Text),
		atom_codes(Text, Codes),
		real_codes(Codes),
		catch(
			tptp_lexer::tokens(
				Codes,
				[token(real, Value, 1, 1), token(end, _, _, _)]
			),
			_,
			fail
		).

	real_codes([]).
	real_codes([Code| Codes]) :-
		real_code(Code),
		real_codes(Codes).

	real_code(Code) :-
		(	Code >= 48, Code =< 57
		;	Code =:= 43
		;	Code =:= 45
		;	Code =:= 46
		;	Code =:= 69
		;	Code =:= 101
		),
		!.

	codes([]) -->
		!,
		[].
	codes([Code| Codes]) -->
		[Code],
		codes(Codes).

:- end_object.
