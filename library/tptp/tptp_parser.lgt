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


:- object(tptp_parser).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Parser for TPTP THF, TFF, TCF, FOF, CNF, and TPI annotated formulae, include directives, and comments using the tokens produced by the ``tptp_lexer`` object.'
	]).

	:- uses(list, [
		append/3
	]).

	:- public(parse/3).
	:- mode(parse(+list(compound), +boolean, -list(compound)), one_or_error).
	:- info(parse/3, [
		comment is 'Parses tokens into a list of items: ``annotated(Language, Name, Role, Formula, Annotations)``, ``include(File, Names)``, and, if the second argument is ``true``, ``comment(Kind, Text)``.',
		argnames is ['Tokens', 'Comments', 'Items'],
		exceptions is [
			'The tokens are not valid TPTP syntax' - syntax_error(tptp('Line', 'Column', 'Message'))
		]
	]).

	:- public(parse_formula/3).
	:- mode(parse_formula(+atom, +list(compound), -compound), one_or_error).
	:- info(parse_formula/3, [
		comment is 'Parses the tokens of a single THF, TFF, TCF, FOF, or TPI formula, or CNF clause, without an annotated formula wrapper.',
		argnames is ['Language', 'Tokens', 'Formula'],
		exceptions is [
			'``Language`` is unsupported' - domain_error(tptp_language, 'Language'),
			'The tokens do not contain valid TPTP formula syntax' - syntax_error(tptp('Line', 'Column', 'Message'))
		]
	]).

	% top level: a sequence of statements ending with a period and comments

	parse(Tokens, Comments, Items) :-
		items(Tokens, Comments, Items).

	items([token(end, _, _, _)], _, []) :-
		!.
	items([token(comment, Kind-Text, _, _)| Tokens], Comments, Items) :-
		!,
		(	Comments == true ->
			Items = [comment(Kind, Text)| Items1]
		;	Items = Items1
		),
		items(Tokens, Comments, Items1).
	items(Tokens, Comments, [Item| Items]) :-
		statement_tokens(Tokens, Statement, Rest),
		statement(Statement, Item),
		items(Rest, Comments, Items).

	% the tokens of a statement up to its period (periods only occur at the end of statements)
	% with the comments inside the statement removed
	statement_tokens([token(end, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, unexpected_end_of_input).
	statement_tokens([token(punctuation, '.', Line, Column)| Rest], [token(punctuation, '.', Line, Column)], Rest) :-
		!.
	statement_tokens([token(comment, _, _, _)| Tokens], Statement, Rest) :-
		!,
		statement_tokens(Tokens, Statement, Rest).
	statement_tokens([Token| Tokens], [Token| Statement], Rest) :-
		statement_tokens(Tokens, Statement, Rest).

	statement([token(word, Word, Line, Column), token(punctuation, '(', _, _)| Tokens], Item) :-
		!,
		(	Word == include ->
			include_directive(Tokens, Item)
		;	language(Word) ->
			annotated_formula(Word, Tokens, Item)
		;	syntax_error(Line, Column, unsupported_statement(Word))
		).
	statement([token(_, _, Line, Column)| _], _) :-
		syntax_error(Line, Column, invalid_statement).

	language(fof).
	language(cnf).
	language(tff).
	language(thf).
	language(tcf).
	language(tpi).

	% include('file'). or include('file', [name1, name2]).
	include_directive(Tokens0, include(File, Names)) :-
		expect_word_or_string(Tokens0, Tokens1, File),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			expect_punctuation(Tokens2, '[', Tokens3),
			name_list(Tokens3, Tokens4, Names),
			expect_punctuation(Tokens4, ']', Tokens5)
		;	Names = all,
			Tokens5 = Tokens1
		),
		expect_punctuation(Tokens5, ')', Tokens6),
		expect_punctuation(Tokens6, '.', Tokens7),
		expect_end(Tokens7).

	name_list(Tokens0, Tokens, [Name| Names]) :-
		expect_name(Tokens0, Tokens1, Name),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			name_list(Tokens2, Tokens, Names)
		;	Tokens = Tokens1,
			Names = []
		).

	% fof(name, role, formula[, source[, useful_info]]).
	annotated_formula(Language, Tokens0, annotated(Language, Name, Role, Formula, Annotations)) :-
		expect_name(Tokens0, Tokens1, Name),
		expect_punctuation(Tokens1, ',', Tokens2),
		expect_role(Tokens2, Tokens3, Role),
		expect_punctuation(Tokens3, ',', Tokens4),
		(	Language == thf,
			Role == type ->
			thf_type_declaration(Tokens4, Tokens5, Formula)
		;	Language == tff,
			subtype_declaration(Tokens4, Tokens5, Formula) ->
			true
		;	Language == tff,
			Role == type ->
			type_declaration(Tokens4, Tokens5, Formula)
		;	formula(Language, Tokens4, Tokens5, Formula0),
			(	Language == cnf ->
				check_clause(Formula0, Tokens4)
			;	true
			),
			Formula = Formula0
		),
		(	Tokens5 = [token(punctuation, ',', _, _)| Tokens6] ->
			general_term(Tokens6, Tokens7, Source),
			(	Tokens7 = [token(punctuation, ',', _, _)| Tokens8] ->
				general_term(Tokens8, Tokens9, UsefulInfo),
				Annotations = source(Source, UsefulInfo)
			;	Tokens9 = Tokens7,
				Annotations = source(Source)
			)
		;	Tokens9 = Tokens5,
			Annotations = none
		),
		expect_punctuation(Tokens9, ')', Tokens10),
		expect_punctuation(Tokens10, '.', Tokens11),
		expect_end(Tokens11).

	expect_end([]) :-
		!.
	expect_end([token(_, _, Line, Column)| _]) :-
		syntax_error(Line, Column, unexpected_token_after_period).

	expect_name([token(word, Name, _, _)| Tokens], Tokens, Name) :-
		!.
	expect_name([token(integer, Name, _, _)| Tokens], Tokens, Name) :-
		Name >= 0,
		!.
	expect_name([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(name)).

	expect_role([token(word, Role, _, _)| Tokens], Tokens, Role) :-
		!.
	expect_role([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(role)).

	expect_word_or_string([token(word, Word, _, _)| Tokens], Tokens, Word) :-
		!.
	expect_word_or_string([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(file_name)).

	expect_punctuation([token(punctuation, Punctuation, _, _)| Tokens], Punctuation, Tokens) :-
		!.
	expect_punctuation([token(_, _, Line, Column)| _], Punctuation, _) :-
		syntax_error(Line, Column, expected(Punctuation)).
	expect_punctuation([], Punctuation, _) :-
		syntax_error(0, 0, expected(Punctuation)).

	syntax_error(Line, Column, Message) :-
		context(Context),
		throw(error(syntax_error(tptp(Line, Column, Message)), Context)).

	first_position([token(_, _, Line, Column)| _], Line, Column) :-
		!.
	first_position(_, 0, 0).

	parse_formula(Language, Tokens0, Formula) :-
		(	Language == thf ->
			true
		;	Language == tff ->
			true
		;	Language == fof ->
			true
		;	Language == cnf ->
			true
		;	Language == tcf ->
			true
		;	Language == tpi ->
			true
		;	context(Context),
			throw(error(domain_error(tptp_language, Language), Context))
		),
		strip_comments(Tokens0, Tokens),
		(	Language == cnf ->
			formula(fof, Tokens, Rest, Formula),
			check_clause(Formula, Tokens)
		;	formula(Language, Tokens, Rest, Formula)
		),
		(	Rest = [token(end, _, _, _)] ->
			true
		;	Rest = [token(_, _, Line, Column)| _],
			syntax_error(Line, Column, unexpected_token)
		),
		!.

	strip_comments([], []).
	strip_comments([token(comment, _, _, _)| Tokens], Stripped) :-
		!,
		strip_comments(Tokens, Stripped).
	strip_comments([Token| Tokens], [Token| Stripped]) :-
		strip_comments(Tokens, Stripped).

	% a clause is a literal or a disjunction of literals (using at most one level of parentheses)
	check_clause(Formula, Tokens) :-
		(	clause(Formula) ->
			true
		;	first_position(Tokens, Line, Column),
			syntax_error(Line, Column, invalid_clause)
		).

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

	tcf_formula(
		[token(punctuation, '!', _, _)| Tokens0],
		Tokens,
		forall(Variables, Body)
	) :-
		!,
		expect_punctuation(Tokens0, '[', Tokens1),
		variable_list(tff, Tokens1, Tokens2, Variables),
		expect_punctuation(Tokens2, ']', Tokens3),
		expect_punctuation(Tokens3, ':', Tokens4),
		tcf_formula(Tokens4, Tokens, Body).
	tcf_formula(Tokens0, Tokens, typing(Symbol, Type)) :-
		Tokens0 = [token(word, _, _, _), token(punctuation, ':', _, _)| _],
		!,
		type_declaration(Tokens0, Tokens, type(Symbol, Type)).
	tcf_formula(
		[token(punctuation, '(', _, _),
		 token(word, Symbol, SymbolLine, SymbolColumn),
		 token(punctuation, ':', _, _)| Tokens0],
		Tokens,
		typing(Symbol, Type)
	) :-
		!,
		type_declaration(
			[token(word, Symbol, SymbolLine, SymbolColumn), token(punctuation, ':', 0, 0)| Tokens0],
			Tokens1,
			type(Symbol, Type)
		),
		expect_punctuation(Tokens1, ')', Tokens).
	tcf_formula(Tokens0, Tokens, Formula) :-
		formula(fof, Tokens0, Tokens, Formula),
		check_clause(Formula, Tokens0).

	% formulas

	formula(Language, Tokens0, Tokens, Formula) :-
		Language == thf,
		!,
		thf_formula(Tokens0, Tokens, Formula).
	formula(Language, Tokens0, Tokens, Formula) :-
		Language == tpi,
		!,
		formula(fof, Tokens0, Tokens, Formula).
	formula(Language, Tokens0, Tokens, Formula) :-
		Language == tcf,
		!,
		tcf_formula(Tokens0, Tokens, Formula).
	formula(Language, Tokens0, Tokens, Formula) :-
		unitary_formula(Language, Tokens0, Tokens1, Formula0),
		(	Tokens1 = [token(punctuation, Connective, _, _)| Tokens2],
			binary_connective(Connective, Kind) ->
			binary_formula(Kind, Connective, Formula0, Language, Tokens2, Tokens, Formula)
		;	Tokens = Tokens1,
			Formula = Formula0
		).

	binary_connective('&', associative).
	binary_connective('|', associative).
	binary_connective('=>', non_associative).
	binary_connective('<=', non_associative).
	binary_connective('<=>', non_associative).
	binary_connective('<~>', non_associative).
	binary_connective('~|', non_associative).
	binary_connective('~&', non_associative).

	binary_formula(non_associative, Connective, Left, Language, Tokens0, Tokens, Formula) :-
		unitary_formula(Language, Tokens0, Tokens, Right),
		non_associative_formula(Connective, Left, Right, Formula).
	binary_formula(associative, Connective, First, Language, Tokens0, Tokens, Formula) :-
		unitary_formula(Language, Tokens0, Tokens1, Second),
		associative_operands(Connective, Language, Tokens1, Tokens, Rest),
		associative_formula(Connective, [First, Second| Rest], Formula).

	% the further operands of an associative connective chain
	associative_operands(Connective, Language, Tokens0, Tokens, Operands) :-
		(	Tokens0 = [token(punctuation, Connective, _, _)| Tokens1] ->
			unitary_formula(Language, Tokens1, Tokens2, Operand),
			Operands = [Operand| Operands1],
			associative_operands(Connective, Language, Tokens2, Tokens, Operands1)
		;	Tokens = Tokens0,
			Operands = []
		).

	non_associative_formula('=>', Left, Right, implies(Left, Right)).
	non_associative_formula('<=', Left, Right, implied_by(Left, Right)).
	non_associative_formula('<=>', Left, Right, equiv(Left, Right)).
	non_associative_formula('<~>', Left, Right, xor(Left, Right)).
	non_associative_formula('~|', Left, Right, nor(Left, Right)).
	non_associative_formula('~&', Left, Right, nand(Left, Right)).

	associative_formula('&', Operands, and(Operands)).
	associative_formula('|', Operands, or(Operands)).

	unitary_formula(Language, [token(punctuation, '(', _, _)| Tokens0], Tokens, Formula) :-
		!,
		formula(Language, Tokens0, Tokens1, Formula0),
		expect_punctuation(Tokens1, ')', Tokens2),
		(	Language == tff,
			Tokens2 = [token(punctuation, Operator, _, _)| Tokens3],
			( Operator == ('=') ; Operator == '!=' ) ->
			% in TFF, a parenthesized formula is also a term in an (in)equality
			tff_term(Tokens3, Tokens, Right),
			(	Operator == ('=') ->
				Formula = equal(Formula0, Right)
			;	Formula = not_equal(Formula0, Right)
			)
		;	Tokens = Tokens2,
			Formula = Formula0
		).
	unitary_formula(Language, [token(punctuation, '~', _, _)| Tokens0], Tokens, not(Formula)) :-
		!,
		unitary_formula(Language, Tokens0, Tokens, Formula).
	unitary_formula(Language, [token(punctuation, Quantifier, _, _)| Tokens0], Tokens, Formula) :-
		quantifier(Quantifier, Functor),
		!,
		expect_punctuation(Tokens0, '[', Tokens1),
		variable_list(Language, Tokens1, Tokens2, Variables),
		expect_punctuation(Tokens2, ']', Tokens3),
		expect_punctuation(Tokens3, ':', Tokens4),
		Formula =.. [Functor, Variables, Body],
		unitary_formula(Language, Tokens4, Tokens, Body).
	unitary_formula(Language, Tokens0, Tokens, Formula) :-
		atomic_formula(Language, Tokens0, Tokens, Formula).

	quantifier('!', forall).
	quantifier('?', exists).

	variable_list(Language, Tokens0, Tokens, [Variable| Variables]) :-
		variable_binding(Language, Tokens0, Tokens1, Variable),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			variable_list(Language, Tokens2, Tokens, Variables)
		;	Tokens = Tokens1,
			Variables = []
		).

	% variables are optionally typed in TFF formulas
	variable_binding(Language, [token(variable, Name, _, _)| Tokens0], Tokens, Variable) :-
		!,
		(	Language == tff,
			Tokens0 = [token(punctuation, ':', _, _)| Tokens1] ->
			atomic_type(Tokens1, Tokens, Type),
			Variable = var(Name, Type)
		;	Tokens = Tokens0,
			Variable = var(Name)
		).
	variable_binding(_, [token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(variable)).

	% an atomic formula is a term (a predicate application) or an equality between terms
	atomic_formula(Language, Tokens0, Tokens, Formula) :-
		first_position(Tokens0, Line, Column),
		term(Language, Tokens0, Tokens1, Term),
		(	Tokens1 = [token(punctuation, '=', _, _)| Tokens2] ->
			equality_term(Language, Tokens2, Tokens, Right),
			Formula = equal(Term, Right)
		;	Tokens1 = [token(punctuation, '!=', _, _)| Tokens2] ->
			equality_term(Language, Tokens2, Tokens, Right),
			Formula = not_equal(Term, Right)
		;	Tokens = Tokens1,
			(	Term = fun(Predicate, Arguments) ->
				Formula = atom(Predicate, Arguments)
			;	Language == tff,
				Term = var(_) ->
				Formula = Term
			;	Term = conditional(_, _, _) ->
				Formula = Term
			;	Term = let(_, _, _) ->
				Formula = Term
			;	syntax_error(Line, Column, expected(atomic_formula))
			)
		).

	% terms

	equality_term(tff, Tokens0, Tokens, Term) :-
		!,
		tff_term(Tokens0, Tokens, Term).
	equality_term(Language, Tokens0, Tokens, Term) :-
		term(Language, Tokens0, Tokens, Term).

	term(tff, [token(dollar, '$ite', _, _), token(punctuation, '(', _, _)| Tokens0], Tokens, Term) :-
		!,
		formula(tff, Tokens0, Tokens1, Condition),
		expect_punctuation(Tokens1, ',', Tokens2),
		tff_term(Tokens2, Tokens3, Then),
		expect_punctuation(Tokens3, ',', Tokens4),
		tff_term(Tokens4, Tokens5, Else),
		expect_punctuation(Tokens5, ')', Tokens),
		Term = conditional(Condition, Then, Else).
	term(tff, [token(dollar, '$let', _, _), token(punctuation, '(', _, _)| Tokens0], Tokens, Term) :-
		!,
		let_declarations(Tokens0, Tokens1, Declarations),
		expect_punctuation(Tokens1, ',', Tokens2),
		let_definitions(Tokens2, Tokens3, Definitions),
		expect_punctuation(Tokens3, ',', Tokens4),
		tff_term(Tokens4, Tokens5, Body),
		expect_punctuation(Tokens5, ')', Tokens),
		Term = let(Declarations, Definitions, Body).
	term(tff, [token(punctuation, '[', _, _)| Tokens0], Tokens, tuple(Items)) :-
		!,
		(	Tokens0 = [token(punctuation, ']', _, _)| Tokens] ->
			Items = []
		;	tff_terms(Tokens0, Tokens1, Items),
			expect_punctuation(Tokens1, ']', Tokens)
		).
	term(_, [token(variable, Name, _, _)| Tokens], Tokens, var(Name)) :-
		!.
	term(Language, [token(word, Name, _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		optional_arguments(Language, Tokens0, Tokens, Arguments).
	term(Language, [token(dollar, Name, _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		optional_arguments(Language, Tokens0, Tokens, Arguments).
	term(_, [token(integer, Value, _, _)| Tokens], Tokens, integer(Value)) :-
		!.
	term(_, [token(rational, Numerator/Denominator, _, _)| Tokens], Tokens, rational(Numerator, Denominator)) :-
		!.
	term(_, [token(real, Text, _, _)| Tokens], Tokens, real(Text)) :-
		!.
	term(_, [token(distinct, Text, _, _)| Tokens], Tokens, distinct_object(Text)) :-
		!.
	term(_, [token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(term)).

	optional_arguments(Language, [token(punctuation, '(', _, _)| Tokens0], Tokens, Arguments) :-
		!,
		arguments(Language, Tokens0, Tokens1, Arguments),
		expect_punctuation(Tokens1, ')', Tokens).
	optional_arguments(_, Tokens, Tokens, []).

	arguments(Language, Tokens0, Tokens, [Argument| Arguments]) :-
		argument(Language, Tokens0, Tokens1, Argument),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			arguments(Language, Tokens2, Tokens, Arguments)
		;	Tokens = Tokens1,
			Arguments = []
		).

	argument(tff, Tokens0, Tokens, Argument) :-
		!,
		tff_term(Tokens0, Tokens, Argument).
	argument(Language, Tokens0, Tokens, Argument) :-
		term(Language, Tokens0, Tokens, Argument).

	tff_term(Tokens0, Tokens, Term) :-
		Tokens0 = [token(punctuation, Punctuation, _, _)| _],
		(	Punctuation == '!' ; Punctuation == ('?') ;
			Punctuation == '~' ; Punctuation == '('
		),
		!,
		formula(tff, Tokens0, Tokens1, Formula0),
		(	Tokens1 = [token(punctuation, ('='), _, _)| Tokens2] ->
			tff_term(Tokens2, Tokens, Right),
			Term = equal(Formula0, Right)
		;	Tokens1 = [token(punctuation, '!=', _, _)| Tokens2] ->
			tff_term(Tokens2, Tokens, Right),
			Term = not_equal(Formula0, Right)
		;	Tokens = Tokens1,
			Term = Formula0
		).
	tff_term(Tokens0, Tokens, Term) :-
		term(tff, Tokens0, Tokens1, Term0),
		(	formula_continuation(Tokens1) ->
			formula(tff, Tokens0, Tokens, Term)
		;	Tokens = Tokens1,
			Term = Term0
		).

	formula_continuation([token(punctuation, '=', _, _)| _]).
	formula_continuation([token(punctuation, '!=', _, _)| _]).
	formula_continuation([token(punctuation, Connective, _, _)| _]) :-
		binary_connective(Connective, _).

	tff_terms(Tokens0, Tokens, [Term| Terms]) :-
		tff_term(Tokens0, Tokens1, Term),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			tff_terms(Tokens2, Tokens, Terms)
		;	Tokens = Tokens1,
			Terms = []
		).

	let_declarations([token(punctuation, '[', _, _)| Tokens0], Tokens, Declarations) :-
		!,
		type_declarations(Tokens0, Tokens1, Declarations),
		expect_punctuation(Tokens1, ']', Tokens).
	let_declarations(Tokens0, Tokens, [Declaration]) :-
		let_type_declaration(Tokens0, Tokens, Declaration).

	type_declarations(Tokens0, Tokens, [Declaration| Declarations]) :-
		let_type_declaration(Tokens0, Tokens1, Declaration),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			type_declarations(Tokens2, Tokens, Declarations)
		;	Tokens = Tokens1,
			Declarations = []
		).

	let_type_declaration(Tokens0, Tokens, typing(Symbol, Type)) :-
		type_declaration(Tokens0, Tokens, type(Symbol, Type)).

	let_definitions(Tokens0, Tokens, Definitions) :-
		Tokens0 = [token(punctuation, '[', _, _)| _],
		tuple_definition(Tokens0),
		!,
		assignment(Tokens0, Tokens, Definition),
		Definitions = [Definition].
	let_definitions([token(punctuation, '[', _, _)| Tokens0], Tokens, Definitions) :-
		!,
		assignments(Tokens0, Tokens1, Definitions),
		expect_punctuation(Tokens1, ']', Tokens).
	let_definitions(Tokens0, Tokens, [Definition]) :-
		assignment(Tokens0, Tokens, Definition).

	tuple_definition([token(punctuation, '[', _, _)| Tokens]) :-
		matching_bracket(Tokens, 1, Rest),
		Rest = [token(punctuation, ':=', _, _)| _].

	matching_bracket([token(punctuation, ']', _, _)| Tokens], 1, Tokens) :-
		!.
	matching_bracket([token(punctuation, ']', _, _)| Tokens], Depth, Rest) :-
		Depth > 1,
		Depth1 is Depth - 1,
		matching_bracket(Tokens, Depth1, Rest).
	matching_bracket([token(punctuation, '[', _, _)| Tokens], Depth, Rest) :-
		Depth1 is Depth + 1,
		matching_bracket(Tokens, Depth1, Rest).
	matching_bracket([_| Tokens], Depth, Rest) :-
		matching_bracket(Tokens, Depth, Rest).

	assignments(Tokens0, Tokens, [Definition| Definitions]) :-
		assignment(Tokens0, Tokens1, Definition),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			assignments(Tokens2, Tokens, Definitions)
		;	Tokens = Tokens1,
			Definitions = []
		).

	assignment(Tokens0, Tokens, assignment(Left, Right)) :-
		term(tff, Tokens0, Tokens1, Left),
		expect_punctuation(Tokens1, ':=', Tokens2),
		tff_term(Tokens2, Tokens, Right).

	% types (TFF): a type declaration is Symbol: Type, possibly parenthesized

	% a TFF subtype declaration, ``Type << Type``, which can have any role; the
	% syntax errors of the first type are ignored as the formula may be a logic formula
	subtype_declaration(Tokens0, Tokens, subtype(Left, Right)) :-
		catch(atomic_type(Tokens0, Tokens1, Left), error(syntax_error(_), _), fail),
		Tokens1 = [token(punctuation, '<<', _, _)| Tokens2],
		atomic_type(Tokens2, Tokens, Right).

	type_declaration([token(punctuation, '(', _, _)| Tokens0], Tokens, Declaration) :-
		!,
		type_declaration(Tokens0, Tokens1, Declaration),
		expect_punctuation(Tokens1, ')', Tokens).
	type_declaration([token(word, Symbol, _, _), token(punctuation, ':', _, _)| Tokens0], Tokens, type(Symbol, Type)) :-
		!,
		toplevel_type(Tokens0, Tokens, Type).
	type_declaration([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(type_declaration)).

	% a top level type is an atomic type or a mapping from an atomic type or a product of atomic types to an atomic type
	toplevel_type(
		[token(punctuation, Quantifier, Line, Column)| Tokens0],
		Tokens,
		Type
	) :-
		type_quantifier(Quantifier, Constructor),
		!,
		expect_punctuation(Tokens0, '[', Tokens1),
		variable_list(tff, Tokens1, Tokens2, Variables),
		expect_punctuation(Tokens2, ']', Tokens3),
		expect_punctuation(Tokens3, ':', Tokens4),
		monotype(Tokens4, Tokens, Monotype),
		(	Variables \== [] ->
			Type =.. [Constructor, Variables, Monotype]
		;	syntax_error(Line, Column, expected(type_variable))
		).
	toplevel_type(Tokens0, Tokens, Type) :-
		unitary_type(Tokens0, Tokens1, Left),
		(	Tokens1 = [token(punctuation, '>', _, _)| Tokens2] ->
			atomic_type(Tokens2, Tokens, Result),
			(	Left = product(Types) ->
				Type = mapping(Types, Result)
			;	Type = mapping([Left], Result)
			)
		;	Tokens = Tokens1,
			(	Left = product(_) ->
				first_position(Tokens0, Line, Column),
				syntax_error(Line, Column, invalid_type)
			;	Type = Left
			)
		).

	monotype(Tokens0, Tokens, Type) :-
		(	Tokens0 = [token(punctuation, Quantifier, _, _)| _],
			type_quantifier(Quantifier, _) ->
			toplevel_type(Tokens0, Tokens, Type)
		;	Tokens0 = [token(punctuation, '(', _, _)| Tokens1] ->
			toplevel_type(Tokens1, Tokens2, Type),
			expect_punctuation(Tokens2, ')', Tokens)
		;	atomic_type(Tokens0, Tokens, Type)
		).

	type_quantifier('!>', forall_type).
	type_quantifier('?*', exists_type).

	unitary_type([token(punctuation, '(', _, _)| Tokens0], Tokens, Type) :-
		!,
		unitary_type(Tokens0, Tokens1, First),
		(	Tokens1 = [token(punctuation, '*', _, _)| Tokens2] ->
			product_types(Tokens2, Tokens3, Rest),
			Type = product([First| Rest])
		;	Tokens1 = [token(punctuation, '>', _, _)| Tokens2] ->
			atomic_type(Tokens2, Tokens3, Result),
			(	First = product(Types) ->
				Type = mapping(Types, Result)
			;	Type = mapping([First], Result)
			)
		;	Tokens3 = Tokens1,
			Type = First
		),
		expect_punctuation(Tokens3, ')', Tokens).
	unitary_type(Tokens0, Tokens, Type) :-
		atomic_type(Tokens0, Tokens, Type).

	product_types(Tokens0, Tokens, [Type| Types]) :-
		atomic_type(Tokens0, Tokens1, Type),
		(	Tokens1 = [token(punctuation, '*', _, _)| Tokens2] ->
			product_types(Tokens2, Tokens, Types)
		;	Tokens = Tokens1,
			Types = []
		).

	atomic_type([token(word, Name, _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		type_arguments(Tokens0, Tokens, Arguments).
	atomic_type([token(dollar, Name, _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		type_arguments(Tokens0, Tokens, Arguments).
	atomic_type([token(variable, Name, _, _)| Tokens], Tokens, var(Name)) :-
		!.
	atomic_type([token(punctuation, '[', _, _)| Tokens0], Tokens, tuple_type(Types)) :-
		!,
		(	Tokens0 = [token(punctuation, ']', _, _)| Tokens] ->
			Types = []
		;	type_list(Tokens0, Tokens1, Types),
			expect_punctuation(Tokens1, ']', Tokens)
		).
	atomic_type([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(type)).

	type_list(Tokens0, Tokens, [Type| Types]) :-
		toplevel_type(Tokens0, Tokens1, Type),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			type_list(Tokens2, Tokens, Types)
		;	Tokens = Tokens1,
			Types = []
		).

	type_arguments([token(punctuation, '(', _, _)| Tokens0], Tokens, Arguments) :-
		!,
		type_argument_list(Tokens0, Tokens1, Arguments),
		expect_punctuation(Tokens1, ')', Tokens).
	type_arguments(Tokens, Tokens, []).

	type_argument_list(Tokens0, Tokens, [Type| Types]) :-
		atomic_type(Tokens0, Tokens1, Type),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			type_argument_list(Tokens2, Tokens, Types)
		;	Tokens = Tokens1,
			Types = []
		).

	% THF formulas and types

	thf_formula(Tokens0, Tokens, Formula) :-
		thf_logic_formula(Tokens0, Tokens1, Formula0),
		(	Tokens1 = [token(punctuation, ':', _, _)| Tokens2] ->
			thf_toplevel_type(Tokens2, Tokens, Type),
			Formula = typing(Formula0, Type)
		;	Tokens1 = [token(punctuation, '-->', _, _)| Tokens2] ->
			Formula = sequent(Formula0, Right),
			thf_formula(Tokens2, Tokens, Right)
		;	Tokens = Tokens1,
			Formula = Formula0
		).

	thf_logic_formula(Tokens0, Tokens, Formula) :-
		thf_infix(Tokens0, Tokens1, Left),
		(	Tokens1 = [token(punctuation, Connective, _, _)| Tokens2],
			binary_connective(Connective, Kind) ->
			thf_binary_formula(Kind, Connective, Left, Tokens2, Tokens, Formula)
		;	Tokens = Tokens1,
			Formula = Left
		).

	thf_binary_formula(non_associative, Connective, Left, Tokens0, Tokens, Formula) :-
		thf_infix(Tokens0, Tokens, Right),
		non_associative_formula(Connective, Left, Right, Formula).
	thf_binary_formula(associative, Connective, First, Tokens0, Tokens, Formula) :-
		thf_infix(Tokens0, Tokens1, Second),
		thf_associative_operands(Connective, Tokens1, Tokens, Rest),
		associative_formula(Connective, [First, Second| Rest], Formula).

	thf_associative_operands(Connective, Tokens0, Tokens, Operands) :-
		(	Tokens0 = [token(punctuation, Connective, _, _)| Tokens1] ->
			thf_infix(Tokens1, Tokens2, Operand),
			Operands = [Operand| Operands1],
			thf_associative_operands(Connective, Tokens2, Tokens, Operands1)
		;	Tokens = Tokens0,
			Operands = []
		).

	thf_infix(Tokens0, Tokens, Formula) :-
		thf_application(Tokens0, Tokens1, Left),
		(	Tokens1 = [token(punctuation, '=', _, _)| Tokens2] ->
			thf_application(Tokens2, Tokens, Right),
			Formula = equal(Left, Right)
		;	Tokens1 = [token(punctuation, '!=', _, _)| Tokens2] ->
			thf_application(Tokens2, Tokens, Right),
			Formula = not_equal(Left, Right)
		;	Tokens1 = [token(punctuation, '==', _, _)| Tokens2] ->
			thf_application(Tokens2, Tokens, Right),
			Formula = definition(Left, Right)
		;	Tokens1 = [token(punctuation, '<<', _, _)| Tokens2] ->
			thf_application(Tokens2, Tokens, Right),
			Formula = subtype(Left, Right)
		;	Tokens = Tokens1,
			Formula = Left
		).

	thf_application(Tokens0, Tokens, Formula) :-
		thf_primary(Tokens0, Tokens1, First),
		thf_applications(First, Tokens1, Tokens, Formula).

	thf_applications(Formula0, Tokens0, Tokens, Formula) :-
		(	Tokens0 = [token(punctuation, '@', _, _)| Tokens1] ->
			thf_primary(Tokens1, Tokens2, Argument),
			thf_applications(apply(Formula0, Argument), Tokens2, Tokens, Formula)
		;	Tokens = Tokens0,
			Formula = Formula0
		).

	thf_primary([token(punctuation, '~', _, _)| Tokens0], Tokens, not(Formula)) :-
		!,
		thf_primary(Tokens0, Tokens, Formula).
	thf_primary([token(punctuation, Term, _, _)| Tokens], Tokens, fun(Term, [])) :-
		thf_defined_term(Term),
		!.
	thf_primary(
		[token(punctuation, Quantifier, Line, Column)| Tokens0],
		Tokens,
		Formula
	) :-
		thf_quantifier(Quantifier, Constructor),
		!,
		expect_punctuation(Tokens0, '[', Tokens1),
		thf_variable_list(Tokens1, Tokens2, Variables),
		expect_punctuation(Tokens2, ']', Tokens3),
		expect_punctuation(Tokens3, ':', Tokens4),
		thf_unit_formula(Tokens4, Tokens, Body),
		(	Variables \== [] ->
			Formula =.. [Constructor, Variables, Body]
		;	syntax_error(Line, Column, expected(variable))
		).
	thf_primary([token(punctuation, '(', _, _)| Tokens0], Tokens, Formula) :-
		!,
		(	Tokens0 = [token(punctuation, Connective, _, _), token(punctuation, ')', _, _)| Tokens1],
			thf_connective(Connective) ->
			Tokens = Tokens1,
			Formula = connective(Connective)
		;	thf_formula(Tokens0, Tokens1, Formula),
			expect_punctuation(Tokens1, ')', Tokens)
		).
	thf_primary([token(punctuation, '[', _, _)| Tokens0], Tokens, tuple(Items)) :-
		!,
		(	Tokens0 = [token(punctuation, ']', _, _)| Tokens] ->
			Items = []
		;	thf_formula_list(Tokens0, Tokens1, Items),
			expect_punctuation(Tokens1, ']', Tokens)
		).
	thf_primary([token(variable, Name, _, _)| Tokens], Tokens, var(Name)) :-
		!.
	thf_primary([token(word, Name, _, _)| Tokens0], Tokens, Term) :-
		!,
		thf_atomic_arguments(Name, Tokens0, Tokens, Term).
	thf_primary([token(dollar, '$let', _, _), token(punctuation, '(', _, _)| Tokens0], Tokens, Term) :-
		!,
		thf_let(Tokens0, Tokens, Term).
	thf_primary([token(dollar, Name, _, _)| Tokens0], Tokens, Term) :-
		!,
		thf_atomic_arguments(Name, Tokens0, Tokens, Term0),
		(	Name == '$ite',
			Term0 = fun(_, [Condition, Then, Else]) ->
			Term = conditional(Condition, Then, Else)
		;	Term = Term0
		).
	thf_primary([token(integer, Value, _, _)| Tokens], Tokens, integer(Value)) :-
		!.
	thf_primary([token(rational, Numerator/Denominator, _, _)| Tokens], Tokens, rational(Numerator, Denominator)) :-
		!.
	thf_primary([token(real, Text, _, _)| Tokens], Tokens, real(Text)) :-
		!.
	thf_primary([token(distinct, Text, _, _)| Tokens], Tokens, distinct_object(Text)) :-
		!.
	thf_primary([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(thf_formula)).

	% the body of a quantifier: an application is not part of a unit formula
	% (thus, ``! [X:$i] : p @ X`` is ``(! [X:$i] : p) @ X``)
	thf_unit_formula(Tokens0, Tokens, Formula) :-
		thf_primary(Tokens0, Tokens1, Left),
		(	Tokens1 = [token(punctuation, '=', _, _)| Tokens2] ->
			thf_primary(Tokens2, Tokens, Right),
			Formula = equal(Left, Right)
		;	Tokens1 = [token(punctuation, '!=', _, _)| Tokens2] ->
			thf_primary(Tokens2, Tokens, Right),
			Formula = not_equal(Left, Right)
		;	Tokens = Tokens1,
			Formula = Left
		).

	thf_quantifier('!', forall).
	thf_quantifier('?', exists).
	thf_quantifier('^', lambda).
	thf_quantifier('@+', choice).
	thf_quantifier('@-', description).
	thf_quantifier('!>', forall_type).
	thf_quantifier('?*', exists_type).

	thf_defined_term('!!').
	thf_defined_term('??').
	thf_defined_term('@@+').
	thf_defined_term('@@-').
	thf_defined_term('@=').

	thf_connective('~').
	thf_connective('&').
	thf_connective('|').
	thf_connective('=').
	thf_connective('!=').
	thf_connective('=>').
	thf_connective('<=').
	thf_connective('<=>').
	thf_connective('<~>').
	thf_connective('~|').
	thf_connective('~&').

	thf_variable_list(Tokens0, Tokens, [Variable| Variables]) :-
		thf_variable(Tokens0, Tokens1, Variable),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			thf_variable_list(Tokens2, Tokens, Variables)
		;	Tokens = Tokens1,
			Variables = []
		).

	thf_variable([token(variable, Name, _, _)| Tokens0], Tokens, var(Name, Type)) :-
		expect_punctuation(Tokens0, ':', Tokens1),
		thf_toplevel_type(Tokens1, Tokens, Type),
		!.
	thf_variable([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(thf_variable)).

	thf_atomic_arguments(Name, [token(punctuation, '(', _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		(	Tokens0 = [token(punctuation, ')', _, _)| Tokens] ->
			Arguments = []
		;	thf_formula_list(Tokens0, Tokens1, Arguments),
			expect_punctuation(Tokens1, ')', Tokens)
		).
	thf_atomic_arguments(Name, Tokens, Tokens, fun(Name, [])).

	thf_formula_list(Tokens0, Tokens, [Formula| Formulas]) :-
		thf_formula(Tokens0, Tokens1, Formula),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			thf_formula_list(Tokens2, Tokens, Formulas)
		;	Tokens = Tokens1,
			Formulas = []
		).

	thf_let(Tokens0, Tokens, let(Declarations, Definitions, Body)) :-
		thf_let_declarations(Tokens0, Tokens1, Declarations),
		expect_punctuation(Tokens1, ',', Tokens2),
		thf_let_definitions(Tokens2, Tokens3, Definitions),
		expect_punctuation(Tokens3, ',', Tokens4),
		thf_formula(Tokens4, Tokens5, Body),
		expect_punctuation(Tokens5, ')', Tokens).

	thf_let_declarations([token(punctuation, '[', _, _)| Tokens0], Tokens, Declarations) :-
		!,
		thf_typings(Tokens0, Tokens1, Declarations),
		expect_punctuation(Tokens1, ']', Tokens).
	thf_let_declarations(Tokens0, Tokens, [Declaration]) :-
		thf_typing(Tokens0, Tokens, Declaration).

	thf_typings(Tokens0, Tokens, [Typing| Typings]) :-
		thf_typing(Tokens0, Tokens1, Typing),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			thf_typings(Tokens2, Tokens, Typings)
		;	Tokens = Tokens1,
			Typings = []
		).

	thf_typing(Tokens0, Tokens, typing(Atom, Type)) :-
		thf_atomic(Tokens0, Tokens1, Atom),
		expect_punctuation(Tokens1, ':', Tokens2),
		thf_toplevel_type(Tokens2, Tokens, Type).

	thf_let_definitions(Tokens0, Tokens, Definitions) :-
		Tokens0 = [token(punctuation, '[', _, _)| _],
		tuple_definition(Tokens0),
		!,
		thf_assignment(Tokens0, Tokens, Definition),
		Definitions = [Definition].
	thf_let_definitions([token(punctuation, '[', _, _)| Tokens0], Tokens, Definitions) :-
		!,
		thf_assignments(Tokens0, Tokens1, Definitions),
		expect_punctuation(Tokens1, ']', Tokens).
	thf_let_definitions(Tokens0, Tokens, [Definition]) :-
		thf_assignment(Tokens0, Tokens, Definition).

	thf_assignments(Tokens0, Tokens, [Definition| Definitions]) :-
		thf_assignment(Tokens0, Tokens1, Definition),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			thf_assignments(Tokens2, Tokens, Definitions)
		;	Tokens = Tokens1,
			Definitions = []
		).

	thf_assignment(Tokens0, Tokens, assignment(Left, Right)) :-
		thf_infix(Tokens0, Tokens1, Left),
		expect_punctuation(Tokens1, ':=', Tokens2),
		thf_formula(Tokens2, Tokens, Right).

	thf_atomic([token(variable, Name, _, _)| Tokens], Tokens, var(Name)).
	thf_atomic([token(word, Name, _, _)| Tokens], Tokens, fun(Name, [])).
	thf_atomic([token(dollar, Name, _, _)| Tokens], Tokens, fun(Name, [])).
	thf_atomic([token(distinct, Text, _, _)| Tokens], Tokens, distinct_object(Text)).
	thf_atomic([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(thf_atom)).

	thf_type_declaration([token(punctuation, '(', _, _)| Tokens0], Tokens, Declaration) :-
		!,
		thf_type_declaration(Tokens0, Tokens1, Declaration),
		expect_punctuation(Tokens1, ')', Tokens).
	thf_type_declaration([token(word, Symbol, _, _), token(punctuation, ':', _, _)| Tokens0], Tokens, type(Symbol, Type)) :-
		!,
		thf_toplevel_type(Tokens0, Tokens, Type).
	thf_type_declaration([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(type_declaration)).

	thf_toplevel_type(Tokens0, Tokens, Type) :-
		(	Tokens0 = [token(punctuation, Quantifier, Line, Column)| Tokens1],
			type_quantifier(Quantifier, Constructor) ->
			expect_punctuation(Tokens1, '[', Tokens2),
			thf_variable_list(Tokens2, Tokens3, Variables),
			expect_punctuation(Tokens3, ']', Tokens4),
			expect_punctuation(Tokens4, ':', Tokens5),
			thf_toplevel_type(Tokens5, Tokens, Body),
			(	Variables \== [] ->
				Type =.. [Constructor, Variables, Body]
			;	syntax_error(Line, Column, expected(type_variable))
			)
		;	thf_mapping_type(Tokens0, Tokens, Type)
		).

	thf_mapping_type(Tokens0, Tokens, Type) :-
		thf_union_type(Tokens0, Tokens1, Left),
		(	Tokens1 = [token(punctuation, '>', _, _)| Tokens2] ->
			(	Left = product(Types) ->
				Type = mapping(Types, Right)
			;	Type = mapping([Left], Right)
			),
			thf_mapping_type(Tokens2, Tokens, Right)
		;	Tokens = Tokens1,
			Type = Left
		).

	thf_union_type(Tokens0, Tokens, Type) :-
		thf_product_type(Tokens0, Tokens1, First),
		thf_union_types(First, Tokens1, Tokens, Type).

	thf_union_types(Type0, Tokens0, Tokens, Type) :-
		(	Tokens0 = [token(punctuation, '+', _, _)| Tokens1] ->
			thf_product_type(Tokens1, Tokens2, Right),
			thf_union_types(union(Type0, Right), Tokens2, Tokens, Type)
		;	Tokens = Tokens0,
			Type = Type0
		).

	thf_product_type(Tokens0, Tokens, Type) :-
		thf_apply_type(Tokens0, Tokens1, First),
		thf_product_types([First], Tokens1, Tokens, Types),
		(	Types = [Type] ->
			true
		;	Type = product(Types)
		).

	thf_product_types(Types0, Tokens0, Tokens, Types) :-
		(	Tokens0 = [token(punctuation, '*', _, _)| Tokens1] ->
			thf_apply_type(Tokens1, Tokens2, Type),
			append(Types0, [Type], Types1),
			thf_product_types(Types1, Tokens2, Tokens, Types)
		;	Tokens = Tokens0,
			Types = Types0
		).

	thf_apply_type(Tokens0, Tokens, Type) :-
		thf_atomic_type(Tokens0, Tokens1, First),
		thf_type_applications(First, Tokens1, Tokens, Type).

	thf_type_applications(Type0, Tokens0, Tokens, Type) :-
		(	Tokens0 = [token(punctuation, '@', _, _)| Tokens1] ->
			thf_atomic_type(Tokens1, Tokens2, Argument),
			thf_type_applications(apply(Type0, Argument), Tokens2, Tokens, Type)
		;	Tokens = Tokens0,
			Type = Type0
		).

	thf_atomic_type([token(punctuation, '(', _, _)| Tokens0], Tokens, Type) :-
		!,
		thf_toplevel_type(Tokens0, Tokens1, Type),
		expect_punctuation(Tokens1, ')', Tokens).
	thf_atomic_type([token(punctuation, '[', _, _)| Tokens0], Tokens, tuple_type(Types)) :-
		!,
		(	Tokens0 = [token(punctuation, ']', _, _)| Tokens] ->
			Types = []
		;	thf_type_list(Tokens0, Tokens1, Types),
			expect_punctuation(Tokens1, ']', Tokens)
		).
	thf_atomic_type([token(variable, Name, _, _)| Tokens], Tokens, var(Name)) :-
		!.
	thf_atomic_type([token(word, Name, _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		thf_type_arguments(Tokens0, Tokens, Arguments).
	thf_atomic_type([token(dollar, Name, _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		thf_type_arguments(Tokens0, Tokens, Arguments).
	thf_atomic_type([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(thf_type)).

	thf_type_arguments([token(punctuation, '(', _, _)| Tokens0], Tokens, Arguments) :-
		!,
		thf_atomic_type_list(Tokens0, Tokens1, Arguments),
		expect_punctuation(Tokens1, ')', Tokens).
	thf_type_arguments(Tokens, Tokens, []).

	thf_type_list(Tokens0, Tokens, [Type| Types]) :-
		thf_toplevel_type(Tokens0, Tokens1, Type),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			thf_type_list(Tokens2, Tokens, Types)
		;	Tokens = Tokens1,
			Types = []
		).

	thf_atomic_type_list(Tokens0, Tokens, [Type| Types]) :-
		thf_atomic_type(Tokens0, Tokens1, Type),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			thf_atomic_type_list(Tokens2, Tokens, Types)
		;	Tokens = Tokens1,
			Types = []
		).

	% general terms (sources and useful information): general data, optionally followed by
	% a colon and another general term, or lists of general terms

	general_term([token(punctuation, '[', _, _)| Tokens0], Tokens, List) :-
		!,
		(	Tokens0 = [token(punctuation, ']', _, _)| Tokens] ->
			List = []
		;	general_terms(Tokens0, Tokens1, List),
			expect_punctuation(Tokens1, ']', Tokens)
		).
	general_term(Tokens0, Tokens, Term) :-
		general_data(Tokens0, Tokens1, Data),
		(	Tokens1 = [token(punctuation, ':', _, _)| Tokens2] ->
			Term = colon(Data, Right),
			general_term(Tokens2, Tokens, Right)
		;	Tokens = Tokens1,
			Term = Data
		).

	general_terms(Tokens0, Tokens, [Term| Terms]) :-
		general_term(Tokens0, Tokens1, Term),
		(	Tokens1 = [token(punctuation, ',', _, _)| Tokens2] ->
			general_terms(Tokens2, Tokens, Terms)
		;	Tokens = Tokens1,
			Terms = []
		).

	% formula data: $fof(...), $cnf(...), $tff(...), and $fot(...)
	general_data([token(dollar, Dollar, _, _), token(punctuation, '(', _, _)| Tokens0], Tokens, formula_data(Language, Formula)) :-
		formula_data_language(Dollar, Language),
		!,
		(	Language == fot ->
			term(fof, Tokens0, Tokens1, Formula)
		;	Language == cnf ->
			formula(fof, Tokens0, Tokens1, Formula),
			check_clause(Formula, Tokens0)
		;	formula(Language, Tokens0, Tokens1, Formula)
		),
		expect_punctuation(Tokens1, ')', Tokens).
	general_data([token(word, Name, _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		general_arguments(Tokens0, Tokens, Arguments).
	general_data([token(dollar, Name, _, _)| Tokens0], Tokens, fun(Name, Arguments)) :-
		!,
		general_arguments(Tokens0, Tokens, Arguments).
	general_data([token(variable, Name, _, _)| Tokens], Tokens, var(Name)) :-
		!.
	general_data([token(integer, Value, _, _)| Tokens], Tokens, integer(Value)) :-
		!.
	general_data([token(rational, Numerator/Denominator, _, _)| Tokens], Tokens, rational(Numerator, Denominator)) :-
		!.
	general_data([token(real, Text, _, _)| Tokens], Tokens, real(Text)) :-
		!.
	general_data([token(distinct, Text, _, _)| Tokens], Tokens, distinct_object(Text)) :-
		!.
	general_data([token(_, _, Line, Column)| _], _, _) :-
		syntax_error(Line, Column, expected(general_term)).

	formula_data_language('$fof', fof).
	formula_data_language('$cnf', cnf).
	formula_data_language('$tff', tff).
	formula_data_language('$thf', thf).
	formula_data_language('$fot', fot).

	general_arguments([token(punctuation, '(', _, _)| Tokens0], Tokens, Arguments) :-
		!,
		general_terms(Tokens0, Tokens1, Arguments),
		expect_punctuation(Tokens1, ')', Tokens).
	general_arguments(Tokens, Tokens, []).

:- end_object.
