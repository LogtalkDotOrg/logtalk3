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


:- object(sparql_parser(_Representation_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Parser for SPARQL query forms and update requests.',
		parameters is [
			'Representation' - 'Representation of query and update text and RDF literal lexical forms: ``atom``, ``chars``, or ``codes``.'
		]
	]).

	:- public(parse/2).
	:- mode(parse(+nonvar, -compound), zero_or_one_or_error).
	:- info(parse/2, [
		comment is 'Parses a query given as text or a list of lines into a query form and algebra term. Fails when the query is outside the currently supported grammar.',
		argnames is ['Text', 'Query'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(parse/3).
	:- mode(parse(+nonvar, +atom, -compound), zero_or_one_or_error).
	:- info(parse/3, [
		comment is 'Parses a query given as text or a list of lines using the given absolute base IRI for resolving relative references.',
		argnames is ['Text', 'Base', 'Query'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(parse_update/2).
	:- mode(parse_update(+nonvar, -list(compound)), zero_or_one_or_error).
	:- info(parse_update/2, [
		comment is 'Parses an update request given as text or a list of lines into a list of operations.',
		argnames is ['Text', 'Operations'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(parse_result_term/2).
	:- mode(parse_result_term(+nonvar, -compound), zero_or_one_or_error).
	:- info(parse_result_term/2, [
		comment is 'Parses an RDF term in SPARQL Results TSV syntax.',
		argnames is ['Text', 'Term'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'A code cannot be represented as an atom or character by the backend' - representation_error(character_code)
		]
	]).

	:- public(select_variables/2).
	:- mode(select_variables(+compound, -list(atom)), zero_or_one).
	:- info(select_variables/2, [
		comment is 'Returns the variables in a parsed SELECT result, preserving the projection order for an explicit variable list.',
		argnames is ['Query', 'Variables']
	]).

	:- private(remaining_length//1).
	:- mode_non_terminal(remaining_length(-integer), one).
	:- info(remaining_length//1, [
		comment is 'Returns the length of the remaining input without consuming it.',
		argnames is ['Length']
	]).

	:- private(not_iriref//1).
	:- mode_non_terminal(not_iriref(+list(compound)), zero_or_one).
	:- info(not_iriref//1, [
		comment is 'Checks that the input does not start with an IRI reference token under the selected syntax.',
		argnames is ['Prefixes']
	]).

	:- uses(rdf_lexical, [
		iriref//1, string_literal//2, string_literal_codes//2, long_string_literal_codes//2, blank_node_label//1, lang_dir//2,
		pn_prefix//1, pn_local//1, pn_chars_u/1, pn_chars/1, native_character//2, escape//1
	]).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2, selectchk/3
	]).

	parse(Text, Query) :-
		rdf_text(_Representation_)::check_representation,
		request_codes(Text, Input),
		query_text_escapes(Input, [], Codes, Version),
		phrase(query(['$syntax'(Version)], Parsed), Codes),
		normalize_query_blanks(Parsed, Query),
		!.

	parse(Text, Base, Query) :-
		rdf_text(_Representation_)::check_representation,
		valid_iri(Base),
		request_codes(Text, Input),
		query_text_escapes(Input, ['$base'(Base)], Codes, Version),
		phrase(query(['$syntax'(Version), '$base'(Base)], Parsed), Codes),
		normalize_query_blanks(Parsed, Query),
		!.

	select_variables(dataset(_, _, Query), Variables) :-
		select_variables(Query, Variables).
	select_variables(select(Algebra), Variables) :-
		select_projection(Algebra, Projection),
		projection_variables(Projection, Variables).

	select_projection(slice(_, _, Algebra), Projection) :-
		select_projection(Algebra, Projection).
	select_projection(distinct(Algebra), Projection) :-
		select_projection(Algebra, Projection).
	select_projection(project(Variables, _), explicit(Variables)).
	select_projection(visible(Algebra), all(Algebra)).

	projection_variables(explicit(Variables), Unique) :-
		unique_projection_variables(Variables, [], Unique).
	projection_variables(all(Algebra), Variables) :-
		findall(Name, (in_scope(Name, Algebra), atom(Name)), Names),
		sort(Names, Variables).

	unique_projection_variables([], _, []).
	unique_projection_variables([Variable| Variables], Seen, Unique) :-
		(	memberchk(Variable, Seen) ->
			unique_projection_variables(Variables, Seen, Unique)
		;	Unique = [Variable| Remaining],
			unique_projection_variables(Variables, [Variable| Seen], Remaining)
		).

	parse_update(Text, Operations) :-
		rdf_text(_Representation_)::check_representation,
		request_codes(Text, Input),
		update_source([], Input, Parsed),
		update_blank_scopes(Parsed, [], []),
		normalize_update_blanks(Parsed, Operations),
		!.

	parse_result_term(Text, Term) :-
		rdf_text(_Representation_)::check_representation,
		text_codes(_Representation_, Text, Codes),
		phrase(term(['$syntax'(result)], Parsed), Codes),
		(	Parsed = blank(Label), atom(Label) ->
			Term = bnode(Label)
		;	rdf(_Representation_)::is_term(Parsed),
			Term = Parsed
		),
		!.

	% Join lines before processing escapes and comments. Result terms
	% are single TSV fields and continue to use text_codes/3 directly.
	request_codes(Text, Codes) :-
		(	request_lines(Text) ->
			type::valid(list, Text),
			lines_codes(Text, Codes)
		;	text_codes(_Representation_, Text, Codes)
		).

	request_lines(Text) :-
		nonvar(Text),
		(	Text == []
		;	Text = [First| _],
			(	_Representation_ == atom
			;	nonvar(First),
				(First == []; First = [_| _])
			)
		).

	lines_codes([], []).
	lines_codes([Line| Lines], Codes) :-
		text_codes(_Representation_, Line, LineCodes),
		(	Lines == [] ->
			Codes = LineCodes
		;	append(LineCodes, [0'\n| Rest], Codes),
			lines_codes(Lines, Rest)
		).

	text_codes(atom, Atom, Codes) :-
		atom(Atom),
		atom_codes(Atom, Codes).
	text_codes(chars, Chars, Codes) :-
		type::valid(chars, Chars),
		chars_to_codes(Chars, Codes).
	text_codes(codes, Codes, Codes) :-
		type::valid(codes, Codes).

	chars_to_codes([], []).
	chars_to_codes([Character| Characters], [Code| Codes]) :-
		char_code(Character, Code),
		chars_to_codes(Characters, Codes).

	query_text_escapes(Input, Prefixes, Codes, Syntax) :-
		query_codepoint_escapes(Input, Expanded),
		(	catch(phrase(declared_source_version(Prefixes, Version), Expanded, _), rdf_syntax_error(_, _), fail),
			(Version == '1.2'; Version == '1.2-basic') ->
			Codes = Input,
			Syntax = sparql12
		;	Codes = Expanded,
			Syntax = sparql11
		).

	declared_source_version(Prefixes, Version) -->
		space,
		prologue(Prefixes, Declarations),
		{memberchk('$version'(Version), Declarations)}.

	% SPARQL 1.1 expands codepoint escapes before tokenization.
	query_codepoint_escapes([], []).
	query_codepoint_escapes([Code| Codes], Expanded) :-
		(	Code == 0'\\, codepoint_escape(Codes, Character, Remaining) ->
			rdf_text(codes)::to_native_codes([Character], Native),
			append(Native, Rest, Expanded),
			query_codepoint_escapes(Remaining, Rest)
		;	Expanded = [Code| Rest],
			query_codepoint_escapes(Codes, Rest)
		).

	codepoint_escape([Letter| Codes], Character, Remaining) :-
		once((Letter == 0'u; Letter == 0'U)),
		catch(phrase(escape(Character), [Letter| Codes], Remaining), rdf_syntax_error(_, _), fail).

	% Map a token boundary in expanded text back to the original source.
	raw_source_after(Count, Input, Remaining) :-
		(	Count =:= 0 ->
			Remaining = Input
		;	Count > 0,
			Input = [Code| Codes],
			raw_source_step(Code, Codes, Count, Remaining)
		).

	raw_source_step(Code, Codes, Count, Remaining) :-
		(	Code == 0'\\, codepoint_escape(Codes, Character, After) ->
			rdf_text(codes)::to_native_codes([Character], Native),
			length(Native, Width),
			Next is Count - Width,
			raw_source_after(Next, After, Remaining)
		;	Next is Count - 1,
			raw_source_after(Next, Codes, Remaining)
		).

	raw_remaining(Input, Expanded, Remaining, RawRemaining) :-
		length(Expanded, ExpandedLength),
		length(Remaining, RemainingLength),
		Count is ExpandedLength - RemainingLength,
		raw_source_after(Count, Input, RawRemaining).

	update_blank_scopes([], _, _).
	update_blank_scopes([insert_data(Statements)| Operations], DataSeen, WhereSeen) :-
		!,
		findall(Label, explicit_blank_label(Statements, Label), Labels0),
		sort(Labels0, Labels),
		no_previous_blank_labels(Labels, DataSeen),
		append(Labels, DataSeen, NextDataSeen),
		update_blank_scopes(Operations, NextDataSeen, WhereSeen).
	update_blank_scopes([Operation| Operations], DataSeen, WhereSeen) :-
		(	update_where_algebra(Operation, Algebra) ->
			findall(Label, explicit_blank_label(Algebra, Label), Labels0),
			sort(Labels0, Labels),
			no_previous_blank_labels(Labels, WhereSeen),
			append(Labels, WhereSeen, NextWhereSeen)
		;	NextWhereSeen = WhereSeen
		),
		update_blank_scopes(Operations, DataSeen, NextWhereSeen).

	update_where_algebra(modify(_, _, Algebra), Algebra).
	update_where_algebra(with(_, Operation), Algebra) :-
		update_where_algebra(Operation, Algebra).
	update_where_algebra(using(_, _, Operation), Algebra) :-
		update_where_algebra(Operation, Algebra).

	explicit_blank_label(blank(Label), Label) :-
		!,
		atom(Label).
	explicit_blank_label(Term, Label) :-
		compound(Term),
		Term =.. [_| Arguments],
		member(Argument, Arguments),
		explicit_blank_label(Argument, Label).

	no_previous_blank_labels([], _).
	no_previous_blank_labels([Label| Labels], Seen) :-
		\+ member(Label, Seen),
		no_previous_blank_labels(Labels, Seen).

	normalize_query_blanks(Parsed, Query) :-
		normalize_blanks(Parsed, 0, _, [], _, Query).

	normalize_update_blanks([], []).
	normalize_update_blanks([Parsed| Operations], [Normalized| Rest]) :-
		normalize_query_blanks(Parsed, Normalized),
		normalize_update_blanks(Operations, Rest).

	normalize_blanks(bgp(Patterns), Index, Next, Seen0, Seen, bgp(Scoped)) :-
		!,
		Next is Index + 1,
		expand_reified_patterns(Patterns, Expanded),
		scope_blank_patterns(Expanded, Index, Seen0, Seen, Scoped).
	normalize_blanks(Term, Index, Last, Seen0, Seen, Normalized) :-
		compound(Term),
		!,
		Term =.. [Functor| Arguments],
		normalize_blank_arguments(Arguments, Index, Last, Seen0, Seen, NormalizedArguments),
		Normalized =.. [Functor| NormalizedArguments].
	normalize_blanks(Term, Index, Index, Seen, Seen, Term).

	expand_reified_patterns([], []).
	expand_reified_patterns([reified_pattern(Node)| Patterns], Expanded) :-
		!,
		expand_reified_node(Node, _, NodePatterns),
		expand_reified_patterns(Patterns, Remaining),
		append(NodePatterns, Remaining, Expanded).
	expand_reified_patterns([t(Subject, Predicate, Object)| Patterns], Expanded) :-
		expand_reified_node(Subject, NewSubject, SubjectPatterns),
		expand_reified_node(Object, NewObject, ObjectPatterns),
		expand_reified_patterns(Patterns, Remaining),
		append(SubjectPatterns, ObjectPatterns, NestedPatterns),
		append(NestedPatterns, [t(NewSubject, Predicate, NewObject)| Remaining], Expanded).

	expand_reified_node(reified(Subject, Predicate, Object, Reifier), Reifier, Patterns) :-
		!,
		expand_reified_node(Subject, NewSubject, SubjectPatterns),
		expand_reified_node(Object, NewObject, ObjectPatterns),
		append(SubjectPatterns, ObjectPatterns, NestedPatterns),
		append(NestedPatterns, [t(Reifier, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies'), triple_term(NewSubject, Predicate, NewObject))], Patterns).
	expand_reified_node(triple_term(Subject, Predicate, Object), triple_term(NewSubject, Predicate, NewObject), Patterns) :-
		!,
		expand_reified_node(Subject, NewSubject, SubjectPatterns),
		expand_reified_node(Object, NewObject, ObjectPatterns),
		append(SubjectPatterns, ObjectPatterns, Patterns).
	expand_reified_node(Term, Term, []).

	normalize_blank_arguments([], Index, Index, Seen, Seen, []).
	normalize_blank_arguments([Argument| Arguments], Index, Last, Seen0, Seen, [Normalized| Rest]) :-
		normalize_blanks(Argument, Index, Next, Seen0, Seen1, Normalized),
		normalize_blank_arguments(Arguments, Next, Last, Seen1, Seen, Rest).

	scope_blank_patterns([], _, Seen, Seen, []).
	scope_blank_patterns([t(Subject, Predicate, Object)| Patterns], Index, Seen0, Seen, [t(NewSubject, Predicate, NewObject)| Scoped]) :-
		scope_blank_term(Subject, Index, Seen0, Seen1, NewSubject),
		scope_blank_term(Object, Index, Seen1, Seen2, NewObject),
		scope_blank_patterns(Patterns, Index, Seen2, Seen, Scoped).

	scope_blank_term(blank(Label), Index, Seen0, Seen, var('$blank'(Index, Label))) :-
		!,
		(	member(Label-Existing, Seen0) ->
			Existing == Index,
			Seen = Seen0
		;	Seen = [Label-Index| Seen0]
		).
	scope_blank_term(triple_term(Subject, Predicate, Object), Index, Seen0, Seen, triple_term(NewSubject, Predicate, NewObject)) :-
		!,
		scope_blank_term(Subject, Index, Seen0, Seen1, NewSubject),
		scope_blank_term(Object, Index, Seen1, Seen, NewObject).
	scope_blank_term(Term, _, Seen, Seen, Term).

	update_source(Prefixes, Input, Operations) :-
		query_text_escapes(Input, Prefixes, Codes, Version),
		phrase(update_source_prologue(['$syntax'(Version)| Prefixes], NextPrefixes), Codes, AfterPrologue),
		(	phrase(update_operation(NextPrefixes, Parsed), AfterPrologue, AfterOperation) ->
			apply_version(NextPrefixes, Parsed, Operation),
			phrase(space, AfterOperation, AfterSpace),
			selectchk('$syntax'(Version), NextPrefixes, ContinuingPrefixes),
			update_source_rest(AfterSpace, Input, Codes, ContinuingPrefixes, Rest),
			Operations = [Operation| Rest]
		;	AfterPrologue == [],
			Operations = []
		).

	update_source_prologue(Prefixes, Declarations) -->
		space,
		prologue(Prefixes, Declarations).

	update_source_rest([], _, _, _, []).
	update_source_rest([0';| Remaining], Input, Codes, Prefixes, Operations) :-
		(	Input == Codes ->
			RawRemaining = Remaining
		;	raw_remaining(Input, Codes, Remaining, RawRemaining)
		),
		update_source(Prefixes, RawRemaining, Operations).

	update_operation(Prefixes, clear(Silent, Target)) -->
		keyword([0'c, 0'l, 0'e, 0'a, 0'r]),
		!,
		space,
		update_silent(Silent),
		graph_target(Prefixes, Target).
	update_operation(Prefixes, drop(Silent, Target)) -->
		keyword([0'd, 0'r, 0'o, 0'p]),
		!,
		space,
		update_silent(Silent),
		graph_target(Prefixes, Target).
	update_operation(Prefixes, create(Silent, Graph)) -->
		keyword([0'c, 0'r, 0'e, 0'a, 0't, 0'e]),
		!,
		space,
		update_silent(Silent),
		keyword([0'g, 0'r, 0'a, 0'p, 0'h]),
		space,
		term(Prefixes, Graph),
		{Graph = iri(_)},
		space.
	update_operation(Prefixes, load(Silent, Source, Destination)) -->
		keyword([0'l, 0'o, 0'a, 0'd]),
		!,
		space,
		update_silent(Silent),
		term(Prefixes, Source),
		{Source = iri(_)},
		space,
		load_destination(Prefixes, Destination).
	update_operation(Prefixes, with(Graph, Modification)) -->
		keyword([0'w, 0'i, 0't, 0'h]),
		!,
		space,
		term(Prefixes, Graph),
		{Graph = iri(_)},
		space,
		with_modification(Prefixes, Modification).
	update_operation(Prefixes, transfer(Operation, Silent, Source, Destination)) -->
		transfer_operation(Operation),
		!,
		space,
		update_silent(Silent),
		graph_reference(Prefixes, Source),
		keyword([0't, 0'o]),
		space,
		graph_reference(Prefixes, Destination).
	update_operation(Prefixes, Operation) -->
		keyword([0'i, 0'n, 0's, 0'e, 0'r, 0't]),
		!,
		space,
		insert_operation(Prefixes, Operation).
	update_operation(Prefixes, Operation) -->
		keyword([0'd, 0'e, 0'l, 0'e, 0't, 0'e]),
		!,
		space,
		delete_operation(Prefixes, Operation).

	transfer_operation(add) -->
		keyword([0'a, 0'd, 0'd]).
	transfer_operation(copy) -->
		keyword([0'c, 0'o, 0'p, 0'y]).
	transfer_operation(move) -->
		keyword([0'm, 0'o, 0'v, 0'e]).

	graph_reference(_, default) -->
		keyword([0'd, 0'e, 0'f, 0'a, 0'u, 0'l, 0't]),
		!,
		space.
	graph_reference(Prefixes, Graph) -->
		optional_graph_keyword,
		term(Prefixes, Graph),
		{Graph = iri(_)},
		space.

	optional_graph_keyword -->
		keyword([0'g, 0'r, 0'a, 0'p, 0'h]),
		!,
		space.
	optional_graph_keyword -->
		[].

	with_modification(Prefixes, Modification) -->
		keyword([0'd, 0'e, 0'l, 0'e, 0't, 0'e]),
		!,
		space,
		quad_template(Prefixes, Deletes),
		{\+ contains_blank(Deletes)},
		optional_insert_template(Prefixes, Inserts),
		using_clauses(Prefixes, Dataset),
		keyword([0'w, 0'h, 0'e, 0'r, 0'e]),
		space,
		group(Prefixes, Algebra),
		{attach_using(Dataset, modify(Deletes, Inserts, Algebra), Modification)}.
	with_modification(Prefixes, Modification) -->
		keyword([0'i, 0'n, 0's, 0'e, 0'r, 0't]),
		space,
		quad_template(Prefixes, Inserts),
		using_clauses(Prefixes, Dataset),
		keyword([0'w, 0'h, 0'e, 0'r, 0'e]),
		space,
		group(Prefixes, Algebra),
		{attach_using(Dataset, modify([], Inserts, Algebra), Modification)}.

	load_destination(Prefixes, Graph) -->
		keyword([0'i, 0'n, 0't, 0'o]),
		!,
		space,
		keyword([0'g, 0'r, 0'a, 0'p, 0'h]),
		space,
		term(Prefixes, Graph),
		{Graph = iri(_)},
		space.
	load_destination(_, default) -->
		[].

	insert_operation(Prefixes, insert_data(Statements)) -->
		keyword([0'd, 0'a, 0't, 0'a]),
		!,
		space,
		quad_data(Prefixes, insert, Statements).
	insert_operation(Prefixes, Modification) -->
		quad_template(Prefixes, Templates),
		using_clauses(Prefixes, Dataset),
		keyword([0'w, 0'h, 0'e, 0'r, 0'e]),
		space,
		group(Prefixes, Algebra),
		{attach_using(Dataset, modify([], Templates, Algebra), Modification)}.

	delete_operation(Prefixes, delete_data(Statements)) -->
		keyword([0'd, 0'a, 0't, 0'a]),
		!,
		space,
		quad_data(Prefixes, delete, Statements).
	delete_operation(Prefixes, modify(Templates, [], Algebra)) -->
		keyword([0'w, 0'h, 0'e, 0'r, 0'e]),
		!,
		space,
		quad_template(Prefixes, Templates),
		{	\+ contains_blank(Templates),
			template_algebra(Templates, Algebra)
		}.
	delete_operation(Prefixes, Modification) -->
		quad_template(Prefixes, Deletes),
		{\+ contains_blank(Deletes)},
		optional_insert_template(Prefixes, Inserts),
		using_clauses(Prefixes, Dataset),
		keyword([0'w, 0'h, 0'e, 0'r, 0'e]),
		space,
		group(Prefixes, Algebra),
		{attach_using(Dataset, modify(Deletes, Inserts, Algebra), Modification)}.

	using_clauses(Prefixes, dataset(Defaults, Named)) -->
		keyword([0'u, 0's, 0'i, 0'n, 0'g]),
		!,
		space,
		dataset_source(Prefixes, Source),
		using_clauses(Prefixes, Remaining),
		{ dataset_lists(Remaining, RestDefaults, RestNamed),
			dataset_source_lists(Source, RestDefaults, RestNamed, Defaults, Named)
		}.
	using_clauses(_, none) -->
		[].

	dataset_lists(none, [], []).
	dataset_lists(dataset(Defaults, Named), Defaults, Named).

	attach_using(none, Modification, Modification).
	attach_using(dataset(Defaults, Named), Modification, using(Defaults, Named, Modification)).

	optional_insert_template(Prefixes, Templates) -->
		keyword([0'i, 0'n, 0's, 0'e, 0'r, 0't]),
		!,
		space,
		quad_template(Prefixes, Templates).
	optional_insert_template(_, []) -->
		[].

	quad_template(Prefixes, Templates) -->
		[0'{],
		space,
		quad_template_contents(Prefixes, Templates),
		[0'}],
		space,
		{valid_templates(Templates)}.

	quad_template_contents(Prefixes, Statements) -->
		keyword([0'g, 0'r, 0'a, 0'p, 0'h]),
		!,
		space,
		term(Prefixes, Graph),
		{(Graph = iri(_); Graph = var(_))},
		space,
		[0'{],
		space,
		triples(Prefixes, Triples),
		[0'}],
		space,
		optional_dot,
		quad_template_contents(Prefixes, Remaining),
		{	expand_reified_patterns(Triples, Expanded),
			graph_quads(Expanded, Graph, Quads),
			append(Quads, Remaining, Statements)
		}.
	quad_template_contents(Prefixes, Statements) -->
		triples(Prefixes, [First| Triples]),
		!,
		quad_template_contents(Prefixes, Remaining),
		{	expand_reified_patterns([First| Triples], Expanded),
			append(Expanded, Remaining, Statements)
		}.
	quad_template_contents(_, []) -->
		[].

	valid_templates([]).
	valid_templates([t(Subject, Predicate, Object)| Templates]) :-
		valid_template_triple(Subject, Predicate, Object),
		valid_templates(Templates).
	valid_templates([q(Subject, Predicate, Object, Graph)| Templates]) :-
		valid_template_triple(Subject, Predicate, Object),
		(Graph = var(_); Graph = iri(_)),
		valid_templates(Templates).

	valid_template_triple(Subject, Predicate, Object) :-
		(Subject = var(_); Subject = iri(_); Subject = blank(_); rdf(_Representation_)::is_literal(Subject)),
		(Predicate = var(_); Predicate = iri(_)),
		(Object = var(_); Object = blank(_); rdf(_Representation_)::is_term(Object); Object = triple_term(_, _, _)).

	contains_blank(blank(_)) :-
		!.
	contains_blank(Term) :-
		compound(Term),
		Term =.. [_| Arguments],
		member(Argument, Arguments),
		contains_blank(Argument).

	template_algebra([], bgp([])).
	template_algebra([t(Subject, Predicate, Object)| Templates], join(bgp([t(Subject, Predicate, Object)]), Algebra)) :-
		template_algebra(Templates, Algebra).
	template_algebra([q(Subject, Predicate, Object, Graph)| Templates], join(graph(Graph, bgp([t(Subject, Predicate, Object)])), Algebra)) :-
		template_algebra(Templates, Algebra).

	quad_data(Prefixes, Kind, Statements) -->
		[0'{],
		space,
		quad_data_contents(Prefixes, Statements),
		[0'}],
		space,
		{valid_data_statements(Kind, Statements)}.

	quad_data_contents(Prefixes, Statements) -->
		keyword([0'g, 0'r, 0'a, 0'p, 0'h]),
		!,
		space,
		term(Prefixes, Graph),
		{Graph = iri(_)},
		space,
		[0'{],
		space,
		triples(Prefixes, Triples),
		[0'}],
		space,
		optional_dot,
		quad_data_contents(Prefixes, Remaining),
		{	expand_reified_patterns(Triples, Expanded),
			graph_quads(Expanded, Graph, Quads),
			append(Quads, Remaining, Statements)
		}.
	quad_data_contents(Prefixes, Statements) -->
		triples(Prefixes, [First| Triples]),
		!,
		quad_data_contents(Prefixes, Remaining),
		{	expand_reified_patterns([First| Triples], Expanded),
			append(Expanded, Remaining, Statements)
		}.
	quad_data_contents(_, []) -->
		[].

	graph_quads([], _, []).
	graph_quads([t(Subject, Predicate, Object)| Triples], Graph, [q(Subject, Predicate, Object, Graph)| Quads]) :-
		graph_quads(Triples, Graph, Quads).

	valid_data_statements(_, []).
	valid_data_statements(Kind, [t(Subject, Predicate, Object)| Statements]) :-
		data_term(Kind, Subject, ActualSubject),
		data_term(Kind, Predicate, ActualPredicate),
		data_term(Kind, Object, ActualObject),
		rdf(_Representation_)::well_formed_triple(t(ActualSubject, ActualPredicate, ActualObject)),
		valid_data_statements(Kind, Statements).
	valid_data_statements(Kind, [q(Subject, Predicate, Object, Graph)| Statements]) :-
		data_term(Kind, Subject, ActualSubject),
		data_term(Kind, Predicate, ActualPredicate),
		data_term(Kind, Object, ActualObject),
		data_term(Kind, Graph, ActualGraph),
		rdf(_Representation_)::well_formed_quad(q(ActualSubject, ActualPredicate, ActualObject, ActualGraph)),
		valid_data_statements(Kind, Statements).

	data_term(_, var(_), _) :-
		!,
		fail.
	data_term(insert, blank(_), bnode(sparql)) :-
		!.
	data_term(delete, blank(_), _) :-
		!,
		fail.
	data_term(Kind, triple_term(Subject, Predicate, Object), triple_term(ActualSubject, ActualPredicate, ActualObject)) :-
		!,
		data_term(Kind, Subject, ActualSubject),
		data_term(Kind, Predicate, ActualPredicate),
		data_term(Kind, Object, ActualObject).
	data_term(_, Term, Term).

	update_silent(true) -->
		keyword([0's, 0'i, 0'l, 0'e, 0'n, 0't]),
		!,
		space.
	update_silent(false) -->
		[].

	graph_target(Prefixes, graph(Graph)) -->
		keyword([0'g, 0'r, 0'a, 0'p, 0'h]),
		!,
		space,
		term(Prefixes, Graph),
		{Graph = iri(_)},
		space.
	graph_target(_, default) -->
		keyword([0'd, 0'e, 0'f, 0'a, 0'u, 0'l, 0't]),
		!,
		space.
	graph_target(_, named) -->
		keyword([0'n, 0'a, 0'm, 0'e, 0'd]),
		!,
		space.
	graph_target(_, all) -->
		keyword([0'a, 0'l, 0'l]),
		space.

	query(Input, Query) -->
		space,
		prologue(Input, Prefixes),
		query_form(Prefixes, Parsed),
		space,
		[],
		{apply_version(Prefixes, Parsed, Query)}.

	prologue(Input, Prefixes) -->
		keyword([0'v, 0'e, 0'r, 0's, 0'i, 0'o, 0'n]),
		!,
		space,
		[Quote],
		{(Quote == 0'"; Quote == 0'\')},
		version_string(Input, Quote, Version),
		{memberchk(Version, ['1.1', '1.2-basic', '1.2'])},
		space,
		prologue(['$version'(Version)| Input], Prefixes).

	prologue(Input, Prefixes) -->
		keyword([0'b, 0'a, 0's, 0'e]),
		!,
		space,
		iri_reference(Input, Reference),
		space,
		{resolve_reference(Input, Reference, Base)},
		prologue(['$base'(Base)| Input], Prefixes).
	prologue(Input, Prefixes) -->
		keyword([0'p, 0'r, 0'e, 0'f, 0'i, 0'x]),
		!,
		space,
		prefix_label(Prefix),
		[0':],
		space,
		iri_reference(Input, Reference),
		space,
		{resolve_reference(Input, Reference, IRI)},
		prologue([Prefix-IRI| Input], Prefixes).
	prologue(Prefixes, Prefixes) -->
		[].

	version_string(Prefixes, Quote, Version) -->
		(	{strict_source(Prefixes)} ->
			strict_string(Quote, Codes),
			{atom_codes(Version, Codes)}
		;	string_literal(Quote, Version)
		).

	apply_version(Prefixes, Parsed, Query) :-
		(	member('$version'(Version), Prefixes) ->
			apply_declared_version(Version, Parsed, Query)
		;	Query = Parsed
		).

	apply_declared_version('1.1', Parsed, Parsed) :-
		\+ contains_version_12_syntax(Parsed).
	apply_declared_version('1.2-basic', Parsed, Query) :-
		\+ contains_triple_term(Parsed),
		version_12_term(Parsed, Query).
	apply_declared_version('1.2', Parsed, Query) :-
		version_12_term(Parsed, Query).

	contains_version_12_syntax(triple_term(_, _, _)) :-
		!.
	contains_version_12_syntax(reified(_, _, _, _)) :-
		!.
	contains_version_12_syntax(reified_pattern(_)) :-
		!.
	contains_version_12_syntax(dir_lang_literal(_, _, _)) :-
		!.
	contains_version_12_syntax(function(Name, _)) :-
		memberchk(Name, [strlangdir, langdir, haslang, haslangdir, triple, is_triple, subject, predicate, object]),
		!.
	contains_version_12_syntax(Term) :-
		compound(Term),
		Term =.. [_| Arguments],
		member(Argument, Arguments),
		contains_version_12_syntax(Argument),
		!.

	contains_triple_term(triple_term(_, _, _)) :-
		!.
	contains_triple_term(reified(_, _, _, _)) :-
		!.
	contains_triple_term(reified_pattern(_)) :-
		!.
	contains_triple_term(Term) :-
		compound(Term),
		Term =.. [_| Arguments],
		member(Argument, Arguments),
		contains_triple_term(Argument),
		!.

	version_12_term(effective(Term), effective_12(Translated)) :-
		!,
		version_12_term(Term, Translated).
	version_12_term(equal(Left, Right), equal_12(TranslatedLeft, TranslatedRight)) :-
		!,
		version_12_term(Left, TranslatedLeft),
		version_12_term(Right, TranslatedRight).
	version_12_term(not_equal(Left, Right), not_equal_12(TranslatedLeft, TranslatedRight)) :-
		!,
		version_12_term(Left, TranslatedLeft),
		version_12_term(Right, TranslatedRight).
	version_12_term(in(Left, Arguments), in_12(TranslatedLeft, TranslatedArguments)) :-
		!,
		version_12_term(Left, TranslatedLeft),
		version_12_terms(Arguments, TranslatedArguments).
	version_12_term(exists(Algebra), exists_12(Translated)) :-
		!,
		version_12_term(Algebra, Translated).
	version_12_term(graph(Graph, Algebra), graph_12(Graph, Translated)) :-
		!,
		version_12_term(Algebra, Translated).
	version_12_term(load(Silent, Source, Destination), load_12(Silent, Source, Destination)) :-
		!.
	version_12_term(function(if, Arguments), function(if_12, Translated)) :-
		!,
		version_12_terms(Arguments, Translated).
	version_12_term(Term, Translated) :-
		compound(Term),
		!,
		Term =.. [Functor| Arguments],
		version_12_terms(Arguments, Replaced),
		Translated =.. [Functor| Replaced].
	version_12_term(Term, Term).

	version_12_terms([], []).
	version_12_terms([Term| Terms], [Translated| Translations]) :-
		version_12_term(Term, Translated),
		version_12_terms(Terms, Translations).

	resolve_reference(Prefixes, Reference, IRI) :-
		(	valid_iri(Reference) ->
			IRI = Reference
		;	memberchk('$base'(Base), Prefixes),
			resolve_iri(Base, Reference, IRI)
		).

	valid_iri(IRI) :-
		iri_codes(IRI, Codes),
		iri(codes)::valid(Codes).

	resolve_iri(Base, Reference, IRI) :-
		iri_codes(Base, BaseCodes),
		iri_codes(Reference, ReferenceCodes),
		iri(codes)::resolve(BaseCodes, ReferenceCodes, IRICodes),
		iri_atom(IRICodes, IRI).

	iri_codes(IRI, Codes) :-
		atom_codes(IRI, NativeCodes),
		rdf_text(codes)::from_native_codes(NativeCodes, Codes).

	iri_atom(Codes, IRI) :-
		rdf_text(codes)::to_native_codes(Codes, NativeCodes),
		atom_codes(IRI, NativeCodes).

	query_form(Prefixes, Query) -->
		keyword([0's, 0'e, 0'l, 0'e, 0'c, 0't]),
		!,
		space,
		select_distinct(Distinct),
		selection(Prefixes, Variables, Aggregates),
		dataset_clauses(Prefixes, Dataset),
		optional_where,
		group(Prefixes, Group),
		group_clause(Prefixes, Grouping),
		having_clause(Prefixes, Having),
		order_clause(Prefixes, Order),
		modifiers(none, none, OffsetValue, Limit),
		trailing_values(Prefixes, Values),
		{	aggregate_algebra(Variables, Aggregates, Grouping, Having, Order, Values, Group, RewrittenOrder, Aggregated),
			order_algebra(RewrittenOrder, Aggregated, Ordered),
			select_algebra(Variables, Distinct, Ordered, Selected),
			default_offset(OffsetValue, Offset),
			Algebra = slice(Offset, Limit, Selected),
			attach_dataset(Dataset, select(Algebra), Query)
		}.
	query_form(Prefixes, Query) -->
		keyword([0'a, 0's, 0'k]),
		!,
		space,
		dataset_clauses(Prefixes, Dataset),
		optional_where,
		group(Prefixes, Group),
		group_clause(Prefixes, Grouping),
		having_clause(Prefixes, Having),
		order_clause(Prefixes, Order),
		modifiers(none, none, OffsetValue, Limit),
		trailing_values(Prefixes, Values),
		{	aggregate_algebra(variables([]), [], Grouping, Having, Order, Values, Group, RewrittenOrder, Aggregated),
			order_algebra(RewrittenOrder, Aggregated, Ordered),
			default_offset(OffsetValue, Offset),
			Algebra = slice(Offset, Limit, Ordered),
			attach_dataset(Dataset, ask(Algebra), Query)
		}.
	query_form(Prefixes, Query) -->
		keyword([0'c, 0'o, 0'n, 0's, 0't, 0'r, 0'u, 0'c, 0't]),
		!,
		space,
		construct_body(Prefixes, Templates, Dataset, Group),
		group_clause(Prefixes, Grouping),
		having_clause(Prefixes, Having),
		order_clause(Prefixes, Order),
		modifiers(none, none, OffsetValue, Limit),
		trailing_values(Prefixes, Values),
		{	aggregate_algebra(variables([]), [], Grouping, Having, Order, Values, Group, RewrittenOrder, Aggregated),
			order_algebra(RewrittenOrder, Aggregated, Ordered),
			default_offset(OffsetValue, Offset),
			Algebra = slice(Offset, Limit, Ordered),
			attach_dataset(Dataset, construct(Templates, Algebra), Query)
		}.

	query_form(Prefixes, Query) -->
		keyword([0'd, 0'e, 0's, 0'c, 0'r, 0'i, 0'b, 0'e]),
		!,
		space,
		describe_targets(Prefixes, Targets),
		dataset_clauses(Prefixes, Dataset),
		describe_where(Prefixes, Group),
		group_clause(Prefixes, Grouping),
		having_clause(Prefixes, Having),
		order_clause(Prefixes, Order),
		modifiers(none, none, OffsetValue, Limit),
		trailing_values(Prefixes, Values),
		{	aggregate_algebra(variables([]), [], Grouping, Having, Order, Values, Group, RewrittenOrder, Aggregated),
			order_algebra(RewrittenOrder, Aggregated, Ordered),
			default_offset(OffsetValue, Offset),
			Algebra = slice(Offset, Limit, Ordered),
			attach_dataset(Dataset, describe(Targets, Algebra), Query)
		}.

	construct_body(Prefixes, Templates, Dataset, bgp(Templates)) -->
		dataset_clauses(Prefixes, Dataset),
		keyword([0'w, 0'h, 0'e, 0'r, 0'e]),
		!,
		space,
		construct_template(Prefixes, Templates).
	construct_body(Prefixes, Templates, Dataset, Group) -->
		construct_template(Prefixes, Templates),
		dataset_clauses(Prefixes, Dataset),
		optional_where,
		group(Prefixes, Group).

	dataset_clauses(Prefixes, dataset(Defaults, Named)) -->
		keyword([0'f, 0'r, 0'o, 0'm]),
		!,
		space,
		dataset_source(Prefixes, Source),
		dataset_clauses_rest(Prefixes, RestDefaults, RestNamed),
		{dataset_source_lists(Source, RestDefaults, RestNamed, Defaults, Named)}.
	dataset_clauses(_, none) -->
		[].

	dataset_source(Prefixes, named(Graph)) -->
		keyword([0'n, 0'a, 0'm, 0'e, 0'd]),
		!,
		space,
		term(Prefixes, Graph),
		{Graph = iri(_)},
		space.
	dataset_source(Prefixes, default(Graph)) -->
		term(Prefixes, Graph),
		{Graph = iri(_)},
		space.

	dataset_source_lists(default(Graph), Defaults, Named, [Graph| Defaults], Named).
	dataset_source_lists(named(Graph), Defaults, Named, Defaults, [Graph| Named]).

	dataset_clauses_rest(Prefixes, Defaults, Named) -->
		dataset_clauses(Prefixes, Dataset),
		{dataset_lists(Dataset, Defaults, Named)}.

	attach_dataset(none, Query, Query).
	attach_dataset(dataset(Defaults, Named), Query, dataset(Defaults, Named, Query)).

	describe_targets(_, all) -->
		[0'*],
		!,
		space.
	describe_targets(Prefixes, targets([First| Rest])) -->
		describe_target(Prefixes, First),
		space,
		describe_targets_rest(Prefixes, Rest).

	describe_targets_rest(Prefixes, [Target| Rest]) -->
		describe_target(Prefixes, Target),
		!,
		space,
		describe_targets_rest(Prefixes, Rest).
	describe_targets_rest(_, []) -->
		[].

	describe_target(Prefixes, Target) -->
		term(Prefixes, Target),
		{(Target = var(_); Target = iri(_))}.

	describe_where(Prefixes, Group) -->
		keyword([0'w, 0'h, 0'e, 0'r, 0'e]),
		!,
		space,
		group(Prefixes, Group).
	describe_where(Prefixes, Group) -->
		group(Prefixes, Group),
		!.
	describe_where(_, bgp([])) -->
		[].

	order_clause(Prefixes, [First| Rest]) -->
		keyword([0'o, 0'r, 0'd, 0'e, 0'r]),
		!,
		space,
		keyword([0'b, 0'y]),
		space,
		order_condition(Prefixes, First),
		space,
		order_conditions(Prefixes, Rest).
	order_clause(_, []) -->
		[].

	order_conditions(Prefixes, [First| Rest]) -->
		order_condition(Prefixes, First),
		!,
		space,
		order_conditions(Prefixes, Rest).
	order_conditions(_, []) -->
		[].

	order_condition(Prefixes, asc_expression(Binding)) -->
		keyword([0'a, 0's, 0'c]),
		!,
		space,
		[0'(],
		space,
		filter_expression(Prefixes, Expression),
		[0')],
		{binding_expression(Expression, Binding)}.
	order_condition(Prefixes, desc_expression(Binding)) -->
		keyword([0'd, 0'e, 0's, 0'c]),
		!,
		space,
		[0'(],
		space,
		filter_expression(Prefixes, Expression),
		[0')],
		{binding_expression(Expression, Binding)}.
	order_condition(_, asc(Name)) -->
		variable(Name).
	order_condition(Prefixes, asc_expression(Binding)) -->
		filter_constraint(Prefixes, Expression),
		{binding_expression(Expression, Binding)}.

	order_algebra([], Algebra, Algebra).
	order_algebra([First| Rest], Algebra, order([First| Rest], Algebra)).

	construct_template(Prefixes, Templates) -->
		[0'{],
		space,
		triples(Prefixes, Parsed),
		[0'}],
		space,
		{	expand_reified_patterns(Parsed, Templates),
			valid_templates(Templates)
		}.

	select_distinct(true) -->
		keyword([0'd, 0'i, 0's, 0't, 0'i, 0'n, 0'c, 0't]),
		!,
		space.
	select_distinct(false) -->
		keyword([0'r, 0'e, 0'd, 0'u, 0'c, 0'e, 0'd]),
		!,
		space.
	select_distinct(false) -->
		[].

	aggregate_distinct(true) -->
		keyword([0'd, 0'i, 0's, 0't, 0'i, 0'n, 0'c, 0't]),
		!,
		space.
	aggregate_distinct(false) -->
		[].

	selection(_, all, []) -->
		[0'*],
		!,
		space.
	selection(Prefixes, variables(Variables), Aggregates) -->
		selection_item(Prefixes, Variable, Aggregate),
		space,
		selection_rest(Prefixes, [Variable], Rest, OtherAggregates),
		{	Variables = [Variable| Rest],
			selection_aggregate(Aggregate, OtherAggregates, Aggregates)
		}.

	selection_rest(Prefixes, Seen, [Variable| Variables], Aggregates) -->
		selection_item(Prefixes, Variable, Aggregate),
		!,
		space,
		{valid_selection_item(Aggregate, Variable, Seen)},
		selection_rest(Prefixes, [Variable| Seen], Variables, OtherAggregates),
		{selection_aggregate(Aggregate, OtherAggregates, Aggregates)}.
	selection_rest(_, _, [], []) -->
		[].

	valid_selection_item(none, _, _).
	valid_selection_item(aggregate(_, _, _, _), Variable, Seen) :-
		\+ member(Variable, Seen).
	valid_selection_item(bind(_, _), Variable, Seen) :-
		\+ member(Variable, Seen).

	selection_item(_, Variable, none) -->
		variable(Variable),
		!.
	selection_item(Prefixes, Variable, aggregate(Function, Variable, Distinct, Argument)) -->
		[0'(],
		space,
		aggregate_name(Function),
		space,
		[0'(],
		space,
		aggregate_distinct(Distinct),
		aggregate_argument(Prefixes, Function, Argument),
		[0')],
		space,
		keyword([0'a, 0's]),
		space,
		variable(Variable),
		space,
		[0')],
		!.
	selection_item(Prefixes, Variable, bind(Variable, BindingExpression)) -->
		[0'(],
		space,
		filter_expression(Prefixes, Expression),
		keyword([0'a, 0's]),
		space,
		variable(Variable),
		space,
		[0')],
		{binding_expression(Expression, BindingExpression)}.

	aggregate_name(count) -->
		keyword([0'c, 0'o, 0'u, 0'n, 0't]).
	aggregate_name(sum) -->
		keyword([0's, 0'u, 0'm]).
	aggregate_name(avg) -->
		keyword([0'a, 0'v, 0'g]).
	aggregate_name(min) -->
		keyword([0'm, 0'i, 0'n]).
	aggregate_name(max) -->
		keyword([0'm, 0'a, 0'x]).
	aggregate_name(sample) -->
		keyword([0's, 0'a, 0'm, 0'p, 0'l, 0'e]).
	aggregate_name(group_concat) -->
		keyword([0'g, 0'r, 0'o, 0'u, 0'p, 0'_, 0'c, 0'o, 0'n, 0'c, 0'a, 0't]).

	aggregate_argument(_, count, all) -->
		[0'*],
		!,
		space.
	aggregate_argument(Prefixes, group_concat, concat(Term, Separator)) -->
		!,
		filter_expression(Prefixes, Expression),
		group_concat_separator(Prefixes, Separator),
		{expression_term(Expression, Term)}.
	aggregate_argument(Prefixes, _, term(Term)) -->
		filter_expression(Prefixes, Expression),
		{expression_term(Expression, Term)}.

	group_concat_separator(Prefixes, Separator) -->
		[0';],
		!,
		space,
		keyword([0's, 0'e, 0'p, 0'a, 0'r, 0'a, 0't, 0'o, 0'r]),
		space,
		[0'=],
		space,
		string_value(Prefixes, Separator),
		space.
	group_concat_separator(_, Separator) -->
		{rdf_text(_Representation_)::from_codes([0' ], Separator)}.

	selection_aggregate(none, Aggregates, Aggregates).
	selection_aggregate(aggregate(Function, Name, Distinct, Argument), Aggregates, [aggregate(Function, Name, Distinct, Argument)| Aggregates]).
	selection_aggregate(bind(Name, Expression), Aggregates, [bind(Name, Expression)| Aggregates]).

	group_clause(Prefixes, group(Variables, Bindings)) -->
		keyword([0'g, 0'r, 0'o, 0'u, 0'p]),
		!,
		space,
		keyword([0'b, 0'y]),
		space,
		group_condition(Prefixes, First),
		space,
		group_conditions(Prefixes, Rest),
		{group_conditions_parts([First| Rest], Variables, Bindings)}.
	group_clause(_, none) -->
		[].

	group_conditions(Prefixes, [Condition| Conditions]) -->
		group_condition(Prefixes, Condition),
		!,
		space,
		group_conditions(Prefixes, Conditions).
	group_conditions(_, []) -->
		[].

	group_condition(_, variable(Name)) -->
		variable(Name),
		!.
	group_condition(Prefixes, bind(Name, Binding)) -->
		[0'(],
		space,
		filter_expression(Prefixes, Expression),
		keyword([0'a, 0's]),
		space,
		variable(Name),
		space,
		[0')],
		{	\+ nested_aggregate(Expression),
			binding_expression(Expression, Binding)
		},
		!.
	group_condition(Prefixes, anonymous(Binding)) -->
		[0'(],
		space,
		filter_expression(Prefixes, Expression),
		[0')],
		{	\+ nested_aggregate(Expression),
			binding_expression(Expression, Binding)
		},
		!.
	group_condition(Prefixes, anonymous(Binding)) -->
		filter_builtin(Prefixes, Expression),
		{	\+ nested_aggregate(Expression),
			binding_expression(Expression, Binding)
		}.

	group_conditions_parts(Conditions, Variables, Bindings) :-
		group_conditions_parts(Conditions, 0, Variables, Bindings).

	group_conditions_parts([], _, [], []).
	group_conditions_parts([variable(Name)| Conditions], Index, [Name| Variables], Bindings) :-
		!,
		group_conditions_parts(Conditions, Index, Variables, Bindings).
	group_conditions_parts([bind(Name, Expression)| Conditions], Index, [Name| Variables], [bind(Name, Expression)| Bindings]) :-
		!,
		group_conditions_parts(Conditions, Index, Variables, Bindings).
	group_conditions_parts([anonymous(Expression)| Conditions], Index, [Name| Variables], [bind(Name, Expression)| Bindings]) :-
		Name = '$group'(Index),
		Next is Index + 1,
		group_conditions_parts(Conditions, Next, Variables, Bindings).

	having_clause(Prefixes, [First| Conditions]) -->
		keyword([0'h, 0'a, 0'v, 0'i, 0'n, 0'g]),
		!,
		space,
		filter_constraint(Prefixes, First),
		having_conditions(Prefixes, Conditions).
	having_clause(_, []) -->
		[].

	having_conditions(Prefixes, [Condition| Conditions]) -->
		filter_constraint(Prefixes, Condition),
		!,
		having_conditions(Prefixes, Conditions).
	having_conditions(_, []) -->
		[].

	trailing_values(Prefixes, values(Names, Rows)) -->
		keyword([0'v, 0'a, 0'l, 0'u, 0'e, 0's]),
		!,
		space,
		inline_data(Prefixes, Names, Rows).
	trailing_values(_, none) -->
		[].

	aggregate_algebra(_, [], none, [], Order, Values, Algebra, Order, Result) :-
		\+ nested_aggregate(Order),
		!,
		values_algebra(Values, Algebra, Result).
	aggregate_algebra(Selection, RawSpecifications, Grouping, RawHaving, RawOrder, Values, Algebra, Order, Result) :-
		rewrite_specifications(RawSpecifications, 0, Next, Specifications),
		rewrite_expressions(RawHaving, Next, NextOrder, Having, HavingAggregates),
		rewrite_expressions(RawOrder, NextOrder, _, InitialOrder, OrderAggregates),
		append(Specifications, HavingAggregates, SelectedSpecifications),
		append(SelectedSpecifications, OrderAggregates, AllSpecifications),
		prepare_grouping(Grouping, Algebra, EffectiveGrouping, GroupInput),
		partition_selection(AllSpecifications, InitialAggregates, Bindings),
		grouped_scope(EffectiveGrouping, InitialAggregates, GroupInput, GroupScope),
		values_algebra(Values, GroupScope, ScopeInput),
		aggregate_aliases(AllSpecifications, ScopeInput, []),
		values_names(Values, ValueNames),
		order_group_samples(InitialOrder, EffectiveGrouping, InitialAggregates, GroupInput, AllSpecifications, ValueNames, Order, Samples),
		append(InitialAggregates, Samples, Aggregates),
		grouped_projection_variables(Selection, EffectiveGrouping, Variables),
		grouping_algebra(Variables, AllSpecifications, Aggregates, EffectiveGrouping, ValueNames, GroupInput, Grouped),
		(	EffectiveGrouping == none, Aggregates == [] ->
			true
		;	valid_having_scope(Having, HavingAggregates, EffectiveGrouping)
		),
		apply_filters(Having, Grouped, Filtered),
		values_algebra(Values, Filtered, Joined),
		selection_bindings(Bindings, Joined, Result).

	grouped_projection_variables(all, none, []).
	grouped_projection_variables(variables(Variables), _, Variables).

	grouped_scope(group(Variables), _, Algebra, aggregate(group(Variables), [], Algebra)) :-
		!.
	grouped_scope(none, _, Algebra, Algebra).

	values_algebra(none, Algebra, Algebra).
	values_algebra(values(Names, Rows), Algebra, join(Algebra, table(Names, Rows))).

	values_names(none, []).
	values_names(values(Names, _), Names).

	order_group_samples(Input, Grouping, Aggregates, Algebra, Specifications, ValueNames, Order, Samples) :-
		(	Grouping == none, Aggregates == [] ->
			Order = Input,
			Samples = []
		;	findall(Name, (
				order_expression_variable(Input, Name),
				atom(Name),
				in_scope(Name, Algebra),
				\+ grouped_order_variable(Name, Grouping, Specifications, ValueNames)
			), Names0),
			sort(Names0, Names),
			order_sample_aggregates(Names, Samples),
			rewrite_order_samples(Input, Names, Order)
		).

	order_expression_variable(Order, Name) :-
		member(Condition, Order),
		order_condition_variable(Condition, Name).

	order_condition_variable(asc(Name), Name).
	order_condition_variable(desc(Name), Name).
	order_condition_variable(asc_expression(Expression), Name) :-
		order_term_variable(Expression, Name).
	order_condition_variable(desc_expression(Expression), Name) :-
		order_term_variable(Expression, Name).

	order_term_variable(var(Name), Name).
	order_term_variable(bound(Name), Name).
	order_term_variable(table(Variables, _), Name) :-
		member(Name, Variables).
	order_term_variable(Term, Name) :-
		compound(Term),
		Term =.. [Functor| Arguments],
		Functor \== var,
		Functor \== bound,
		member(Argument, Arguments),
		order_term_variable(Argument, Name).

	grouped_order_variable(Name, group(Variables), _, _) :-
		memberchk(Name, Variables).
	grouped_order_variable(Name, _, Specifications, _) :-
		memberchk(aggregate(_, Name, _, _), Specifications).
	grouped_order_variable(Name, _, Specifications, _) :-
		memberchk(bind(Name, _), Specifications).
	grouped_order_variable(Name, _, _, ValueNames) :-
		memberchk(Name, ValueNames).

	order_sample_aggregates([], []).
	order_sample_aggregates([Name| Names], [aggregate(sample, '$order_sample'(Name), false, term(var(Name)))| Samples]) :-
		order_sample_aggregates(Names, Samples).

	rewrite_order_samples([], _, []).
	rewrite_order_samples([Condition| Conditions], Names, [Rewritten| Rest]) :-
		rewrite_order_condition(Condition, Names, Rewritten),
		rewrite_order_samples(Conditions, Names, Rest).

	rewrite_order_condition(asc(Name), Names, asc(Rewritten)) :-
		order_sample_name(Name, Names, Rewritten).
	rewrite_order_condition(desc(Name), Names, desc(Rewritten)) :-
		order_sample_name(Name, Names, Rewritten).
	rewrite_order_condition(asc_expression(Expression), Names, asc_expression(Rewritten)) :-
		rewrite_order_expression(Expression, Names, Rewritten).
	rewrite_order_condition(desc_expression(Expression), Names, desc_expression(Rewritten)) :-
		rewrite_order_expression(Expression, Names, Rewritten).

	order_sample_name(Name, Names, Rewritten) :-
		(	member(Name, Names) ->
			Rewritten = '$order_sample'(Name)
		;	Rewritten = Name
		).

	rewrite_order_expression(Expression, Names, Rewritten) :-
		(	Expression = var(Name) ->
			order_sample_name(Name, Names, Sample),
			Rewritten = var(Sample)
		;	Expression = bound(Name) ->
			order_sample_name(Name, Names, Sample),
			Rewritten = bound(Sample)
		;	(Expression = exists(Algebra); Expression = exists_12(Algebra)) ->
			findall(Name, (
				order_term_variable(Algebra, Name),
				memberchk(Name, Names)
			), Referenced0),
			sort(Referenced0, Referenced),
			(	Referenced == [] ->
				Rewritten = Expression
			;	Rewritten = order_sample_scope(Referenced, Expression)
			)
		;	compound(Expression) ->
			Expression =.. [Functor| Arguments],
			rewrite_order_arguments(Arguments, Names, RewrittenArguments),
			Rewritten =.. [Functor| RewrittenArguments]
		;	Rewritten = Expression
		).

	rewrite_order_arguments([], _, []).
	rewrite_order_arguments([Argument| Arguments], Names, [Rewritten| Rest]) :-
		rewrite_order_expression(Argument, Names, Rewritten),
		rewrite_order_arguments(Arguments, Names, Rest).

	rewrite_specifications([], Index, Index, []).
	rewrite_specifications([aggregate(Function, Name, Distinct, Argument)| Specifications], Index, Last, [aggregate(Function, Name, Distinct, Argument)| Rewritten]) :-
		!,
		\+ nested_aggregate(Argument),
		rewrite_specifications(Specifications, Index, Last, Rewritten).
	rewrite_specifications([bind(Name, Expression)| Specifications], Index, Last, Rewritten) :-
		rewrite_expression(Expression, Index, Next, Replaced, Extracted),
		rewrite_specifications(Specifications, Next, Last, Remaining),
		append(Extracted, [bind(Name, Replaced)| Remaining], Rewritten).

	rewrite_expressions([], Index, Index, [], []).
	rewrite_expressions([Expression| Expressions], Index, Last, [Replaced| Replacements], Aggregates) :-
		rewrite_expression(Expression, Index, Next, Replaced, First),
		rewrite_expressions(Expressions, Next, Last, Replacements, Rest),
		append(First, Rest, Aggregates).

	rewrite_expression(aggregate_expression(Function, Distinct, Argument), Index, Next, var(Name), [aggregate(Function, Name, Distinct, Argument)]) :-
		!,
		\+ nested_aggregate(Argument),
		Name = '$aggregate'(Index),
		Next is Index + 1.
	rewrite_expression(Expression, Index, Last, Replaced, Aggregates) :-
		compound(Expression),
		!,
		Expression =.. [Functor| Arguments],
		rewrite_expressions(Arguments, Index, Last, ReplacedArguments, Aggregates),
		Replaced =.. [Functor| ReplacedArguments].
	rewrite_expression(Expression, Index, Index, Expression, []).

	nested_aggregate(aggregate_expression(_, _, _)) :-
		!.
	nested_aggregate(Expression) :-
		compound(Expression),
		Expression =.. [_| Arguments],
		member(Argument, Arguments),
		nested_aggregate(Argument).

	valid_having_scope([], _, _).
	valid_having_scope([Expression| Expressions], Aggregates, Grouping) :-
		\+ (
			expression_variable(Expression, Variable),
			\+ having_variable(Variable, Aggregates, Grouping)
		),
		valid_having_scope(Expressions, Aggregates, Grouping).

	having_variable(Name, Aggregates, _) :-
		memberchk(aggregate(_, Name, _, _), Aggregates).
	having_variable(Name, _, group(Variables)) :-
		memberchk(Name, Variables).

	prepare_grouping(none, Algebra, none, Algebra).
	prepare_grouping(group(Variables, Bindings), Algebra, group(Variables), GroupInput) :-
		group_binding_aliases(Bindings, Algebra, []),
		selection_bindings(Bindings, Algebra, GroupInput).

	group_binding_aliases([], _, _).
	group_binding_aliases([bind(Name, _)| Bindings], Algebra, Seen) :-
		\+ in_scope(Name, Algebra),
		\+ member(Name, Seen),
		group_binding_aliases(Bindings, Algebra, [Name| Seen]).

	partition_selection([], [], []).
	partition_selection([aggregate(Function, Name, Distinct, Argument)| Specifications], [aggregate(Function, Name, Distinct, Argument)| Aggregates], Bindings) :-
		partition_selection(Specifications, Aggregates, Bindings).
	partition_selection([bind(Name, Expression)| Specifications], Aggregates, [bind(Name, Expression)| Bindings]) :-
		partition_selection(Specifications, Aggregates, Bindings).

	grouping_algebra(_, _, [], none, _, Algebra, Algebra) :-
		!.
	grouping_algebra(Variables, Specifications, Aggregates, Grouping, ValueNames, Algebra, aggregate(Grouping, Aggregates, Algebra)) :-
		grouped_selection(Variables, Specifications, Grouping, ValueNames),
		grouped_binding_scope(Specifications, Grouping, ValueNames).

	grouped_binding_scope(Specifications, none, ValueNames) :-
		grouped_bindings(Specifications, ValueNames).
	grouped_binding_scope(Specifications, group(Variables), ValueNames) :-
		append(Variables, ValueNames, Allowed),
		grouped_bindings(Specifications, Allowed).

	grouped_bindings([], _).
	grouped_bindings([aggregate(_, Name, _, _)| Specifications], Allowed) :-
		grouped_bindings(Specifications, [Name| Allowed]).
	grouped_bindings([bind(Name, Expression)| Specifications], Allowed) :-
		\+ (
			expression_variable(Expression, Variable),
			\+ member(Variable, Allowed)
		),
		grouped_bindings(Specifications, [Name| Allowed]).

	expression_variable(var(Name), Name) :-
		!.
	expression_variable(bound(Name), Name) :-
		!.
	expression_variable(Expression, Name) :-
		compound(Expression),
		Expression =.. [Functor| Arguments],
		Functor \== exists,
		Functor \== exists_12,
		member(Argument, Arguments),
		expression_variable(Argument, Name).

	selection_bindings([], Algebra, Algebra).
	selection_bindings([bind(Name, Expression)| Bindings], Input, Algebra) :-
		selection_bindings(Bindings, extend(Name, Expression, Input), Algebra).

	aggregate_aliases([], _, _).
	aggregate_aliases([aggregate(_, Name, _, _)| Aggregates], Algebra, Seen) :-
		!,
		\+ in_scope(Name, Algebra),
		\+ member(Name, Seen),
		aggregate_aliases(Aggregates, Algebra, [Name| Seen]).
	aggregate_aliases([bind(Name, _)| Aggregates], Algebra, Seen) :-
		\+ in_scope(Name, Algebra),
		\+ member(Name, Seen),
		aggregate_aliases(Aggregates, Algebra, [Name| Seen]).

	grouped_selection([], _, _, _).
	grouped_selection([Variable| Variables], Aggregates, Grouping, ValueNames) :-
		(	(	memberchk(aggregate(_, Variable, _, _), Aggregates)
			;	memberchk(bind(Variable, _), Aggregates)
			;	memberchk(Variable, ValueNames)
			) ->
			true
		;	Grouping = group(GroupVariables),
			memberchk(Variable, GroupVariables)
		),
		grouped_selection(Variables, Aggregates, Grouping, ValueNames).

	optional_where -->
		keyword([0'w, 0'h, 0'e, 0'r, 0'e]),
		!,
		space.
	optional_where -->
		[].

	group(Prefixes, Algebra) -->
		[0'{],
		space,
		query_form(Prefixes, select(Algebra)),
		!,
		[0'}],
		space.
	group(Prefixes, Algebra) -->
		[0'{],
		space,
		group_elements(Prefixes, bgp([]), true, [], Filters, Group),
		[0'}],
		space,
		{apply_filters(Filters, Group, Algebra)}.

	group_elements(Prefixes, Input, _, Filters0, Filters, Algebra) -->
		keyword([0'b, 0'i, 0'n, 0'd]),
		!,
		space,
		[0'(],
		space,
		filter_expression(Prefixes, Expression),
		space,
		keyword([0'a, 0's]),
		space,
		variable(Name),
		space,
		[0')],
		space,
		optional_dot,
		{	\+ in_scope(Name, Input),
			\+ nested_aggregate(Expression),
			binding_expression(Expression, BindingExpression)
		},
		group_elements(Prefixes, extend(Name, BindingExpression, Input), true, Filters0, Filters, Algebra).
	group_elements(Prefixes, Input, _, Filters0, Filters, Algebra) -->
		keyword([0'v, 0'a, 0'l, 0'u, 0'e, 0's]),
		!,
		space,
		inline_data(Prefixes, Names, Rows),
		optional_dot,
		group_elements(Prefixes, join(Input, table(Names, Rows)), true, Filters0, Filters, Algebra).
	group_elements(Prefixes, Input, _, Filters0, Filters, Algebra) -->
		keyword([0'g, 0'r, 0'a, 0'p, 0'h]),
		!,
		space,
		describe_target(Prefixes, Graph),
		space,
		group(Prefixes, Nested),
		optional_dot,
		group_elements(Prefixes, join(Input, graph(Graph, Nested)), true, Filters0, Filters, Algebra).
	group_elements(Prefixes, Input, _, Filters0, Filters, Algebra) -->
		keyword([0'o, 0'p, 0't, 0'i, 0'o, 0'n, 0'a, 0'l]),
		!,
		space,
		group(Prefixes, Optional),
		optional_dot,
		{optional_algebra(Input, Optional, Joined)},
		group_elements(Prefixes, Joined, true, Filters0, Filters, Algebra).
	group_elements(Prefixes, Input, _, Filters0, Filters, Algebra) -->
		keyword([0'm, 0'i, 0'n, 0'u, 0's]),
		!,
		space,
		group(Prefixes, Minus),
		optional_dot,
		group_elements(Prefixes, minus(Input, Minus), true, Filters0, Filters, Algebra).
	group_elements(Prefixes, Input, State, Filters0, Filters, Algebra) -->
		keyword([0'f, 0'i, 0'l, 0't, 0'e, 0'r]),
		!,
		space,
		filter_constraint(Prefixes, Expression),
		space,
		optional_dot,
		{	\+ nested_aggregate(Expression),
			filter_pattern_state(State, NextState)
		},
		group_elements(Prefixes, Input, NextState, [Expression| Filters0], Filters, Algebra).
	group_elements(Prefixes, Input, _, Filters0, Filters, Algebra) -->
		group(Prefixes, First),
		!,
		union_groups(Prefixes, First, Nested),
		optional_dot,
		group_elements(Prefixes, join(Input, Nested), true, Filters0, Filters, Algebra).
	group_elements(Prefixes, Input, true, Filters0, Filters, Algebra) -->
		triples(Prefixes, [First| Patterns]),
		!,
		group_elements(Prefixes, join(Input, bgp([First| Patterns])), false, Filters0, Filters, Algebra).
	group_elements(Prefixes, join(Input, bgp(Previous)), continue, Filters0, Filters, Algebra) -->
		triples(Prefixes, [First| Patterns]),
		!,
		{append(Previous, [First| Patterns], Combined)},
		group_elements(Prefixes, join(Input, bgp(Combined)), false, Filters0, Filters, Algebra).
	group_elements(_, Algebra, _, Filters, Filters, Algebra) -->
		[].

	filter_pattern_state(false, continue).
	filter_pattern_state(continue, continue).
	filter_pattern_state(true, true).

	in_scope(Name, bgp(Patterns)) :-
		member(t(Subject, Predicate, Object), Patterns),
		(pattern_variable(Subject, Name); pattern_variable(Predicate, Name); pattern_variable(Object, Name)).
	in_scope(Name, bgp(Patterns)) :-
		member(reified_pattern(Node), Patterns),
		pattern_variable(Node, Name).
	in_scope(Name, table(Names, _)) :-
		member(Name, Names).
	in_scope(Name, join(Left, _)) :-
		in_scope(Name, Left).
	in_scope(Name, join(_, Right)) :-
		in_scope(Name, Right).
	in_scope(Name, union(Left, _)) :-
		in_scope(Name, Left).
	in_scope(Name, union(_, Right)) :-
		in_scope(Name, Right).
	in_scope(Name, left_join(Left, _)) :-
		in_scope(Name, Left).
	in_scope(Name, left_join(_, Right)) :-
		in_scope(Name, Right).
	in_scope(Name, left_join(Left, _, _)) :-
		in_scope(Name, Left).
	in_scope(Name, left_join(_, Right, _)) :-
		in_scope(Name, Right).
	in_scope(Name, minus(Left, _)) :-
		in_scope(Name, Left).
	in_scope(Name, filter(_, Algebra)) :-
		in_scope(Name, Algebra).
	in_scope(Name, extend(Name, _, _)).
	in_scope(Name, extend(_, _, Algebra)) :-
		in_scope(Name, Algebra).
	in_scope(Name, graph(var(Name), _)).
	in_scope(Name, graph(_, Algebra)) :-
		in_scope(Name, Algebra).
	in_scope(Name, graph_12(var(Name), _)).
	in_scope(Name, graph_12(_, Algebra)) :-
		in_scope(Name, Algebra).
	in_scope(Name, project(Variables, _)) :-
		member(Name, Variables).
	in_scope(Name, distinct(Algebra)) :-
		in_scope(Name, Algebra).
	in_scope(Name, visible(Algebra)) :-
		in_scope(Name, Algebra).
	in_scope(Name, order(_, Algebra)) :-
		in_scope(Name, Algebra).
	in_scope(Name, slice(_, _, Algebra)) :-
		in_scope(Name, Algebra).
	in_scope(Name, aggregate(group(Variables), _, _)) :-
		member(Name, Variables).
	in_scope(Name, aggregate(_, Aggregates, _)) :-
		member(aggregate(_, Name, _, _), Aggregates).

	pattern_variable(var(Name), Name).
	pattern_variable(triple_term(Subject, _, _), Name) :-
		pattern_variable(Subject, Name).
	pattern_variable(triple_term(_, Predicate, _), Name) :-
		pattern_variable(Predicate, Name).
	pattern_variable(triple_term(_, _, Object), Name) :-
		pattern_variable(Object, Name).
	pattern_variable(reified(Subject, _, _, _), Name) :-
		pattern_variable(Subject, Name).
	pattern_variable(reified(_, Predicate, _, _), Name) :-
		pattern_variable(Predicate, Name).
	pattern_variable(reified(_, _, Object, _), Name) :-
		pattern_variable(Object, Name).
	pattern_variable(reified(_, _, _, Reifier), Name) :-
		pattern_variable(Reifier, Name).

	inline_data(Prefixes, [Name], Rows) -->
		variable(Name),
		!,
		space,
		[0'{],
		space,
		value_cells(Prefixes, Values),
		[0'}],
		space,
		{single_variable_rows(Values, Name, Rows)}.
	inline_data(Prefixes, Names, Rows) -->
		[0'(],
		space,
		value_variables(Names),
		{distinct_variable_names(Names)},
		[0')],
		space,
		[0'{],
		space,
		value_rows(Prefixes, Names, Rows),
		[0'}],
		space.

	value_variables([Name| Names]) -->
		variable(Name),
		!,
		space,
		value_variables(Names).
	value_variables([]) -->
		[].

	distinct_variable_names([]).
	distinct_variable_names([Name| Names]) :-
		\+ member(Name, Names),
		distinct_variable_names(Names).

	value_rows(Prefixes, Names, [Row| Rows]) -->
		[0'(],
		!,
		space,
		value_cells(Prefixes, Values),
		[0')],
		space,
		{value_row(Names, Values, Row)},
		value_rows(Prefixes, Names, Rows).
	value_rows(_, _, []) -->
		[].

	value_cells(Prefixes, [Value| Values]) -->
		value_cell(Prefixes, Value),
		!,
		space,
		value_cells(Prefixes, Values).
	value_cells(_, []) -->
		[].

	value_cell(_, unbound) -->
		keyword([0'u, 0'n, 0'd, 0'e, 0'f]),
		!.
	value_cell(Prefixes, value(Term)) -->
		term(Prefixes, Term),
		{rdf(_Representation_)::is_term(Term), Term \= bnode(_)}.

	single_variable_rows([], _, []).
	single_variable_rows([Value| Values], Name, [Row| Rows]) :-
		value_row([Name], [Value], Row),
		single_variable_rows(Values, Name, Rows).

	value_row([], [], []).
	value_row([_| Names], [unbound| Values], Row) :-
		!,
		value_row(Names, Values, Row).
	value_row([Name| Names], [value(Value)| Values], [Name-Value| Row]) :-
		value_row(Names, Values, Row).

	apply_filters([], Algebra, Algebra).
	apply_filters([Expression| Expressions], Input, Algebra) :-
		apply_filters(Expressions, filter(Expression, Input), Algebra).

	filter_constraint(Prefixes, Expression) -->
		[0'(],
		!,
		space,
		filter_expression(Prefixes, Expression),
		[0')],
		space.
	filter_constraint(Prefixes, Expression) -->
		filter_builtin(Prefixes, Expression).

	filter_expression(Prefixes, Expression) -->
		filter_and(Prefixes, First),
		filter_or_rest(Prefixes, First, Expression).

	filter_or_rest(Prefixes, Left, Expression) -->
		[0'|, 0'|],
		!,
		space,
		filter_and(Prefixes, Right),
		filter_or_rest(Prefixes, or(Left, Right), Expression).
	filter_or_rest(_, Expression, Expression) -->
		[].

	filter_and(Prefixes, Expression) -->
		filter_comparison(Prefixes, First),
		filter_and_rest(Prefixes, First, Expression).

	filter_and_rest(Prefixes, Left, Expression) -->
		[0'&, 0'&],
		!,
		space,
		filter_comparison(Prefixes, Right),
		filter_and_rest(Prefixes, and(Left, Right), Expression).
	filter_and_rest(_, Expression, Expression) -->
		[].

	filter_comparison(Prefixes, Expression) -->
		filter_additive(Prefixes, Left),
		filter_comparison_rest(Prefixes, Left, Expression).

	filter_comparison_rest(Prefixes, LeftExpression, not(in(Left, Arguments))) -->
		keyword([0'n, 0'o, 0't]),
		!,
		space,
		keyword([0'i, 0'n]),
		space,
		[0'(],
		space,
		function_arguments(Prefixes, Arguments),
		[0')],
		space,
		{expression_term(LeftExpression, Left)}.
	filter_comparison_rest(Prefixes, LeftExpression, in(Left, Arguments)) -->
		keyword([0'i, 0'n]),
		!,
		space,
		[0'(],
		space,
		function_arguments(Prefixes, Arguments),
		[0')],
		space,
		{expression_term(LeftExpression, Left)}.

	filter_comparison_rest(Prefixes, LeftExpression, Expression) -->
		comparison_operator(Prefixes, Operator),
		!,
		space,
		filter_additive(Prefixes, RightExpression),
		space,
		{	expression_term(LeftExpression, Left),
			expression_term(RightExpression, Right),
			comparison_expression(Operator, Left, Right, Expression)
		}.
	filter_comparison_rest(_, Expression, Expression) -->
		[].

	comparison_operator(_, equal) -->
		[0'=].
	comparison_operator(_, not_equal) -->
		[0'!,
		0'=].
	comparison_operator(Prefixes, less_or_equal) -->
		not_iriref(Prefixes),
		[0'<, 0'=],
		!.
	comparison_operator(_, greater_or_equal) -->
		[0'>, 0'=],
		!.
	comparison_operator(Prefixes, less) -->
		not_iriref(Prefixes),
		[0'<].
	comparison_operator(_, greater) -->
		[0'>].

	not_iriref(Prefixes) -->
		call(check_not_iriref(Prefixes)).

	check_not_iriref(Prefixes, Input, Input) :-
		\+ catch(phrase(iri_reference(Prefixes, _), Input, _), rdf_syntax_error(_, _), fail).

	comparison_expression(equal, Left, Right, equal(Left, Right)) :-
		!.
	comparison_expression(not_equal, Left, Right, not_equal(Left, Right)) :-
		!.
	comparison_expression(Relation, Left, Right, relate(Relation, Left, Right)).

	filter_additive(Prefixes, Expression) -->
		filter_multiplicative(Prefixes, First),
		filter_additive_rest(Prefixes, First, Expression).

	filter_additive_rest(Prefixes, LeftExpression, Expression) -->
		[0'+],
		!,
		space,
		filter_multiplicative(Prefixes, RightExpression),
		{	expression_term(LeftExpression, Left),
			expression_term(RightExpression, Right)
		},
		filter_additive_rest(Prefixes, effective(operation(add, Left, Right)), Expression).
	filter_additive_rest(Prefixes, LeftExpression, Expression) -->
		[0'-],
		!,
		space,
		filter_multiplicative(Prefixes, RightExpression),
		{	expression_term(LeftExpression, Left),
			expression_term(RightExpression, Right)
		},
		filter_additive_rest(Prefixes, effective(operation(subtract, Left, Right)), Expression).
	filter_additive_rest(_, Expression, Expression) -->
		[].

	filter_multiplicative(Prefixes, Expression) -->
		filter_unary(Prefixes, First),
		filter_multiplicative_rest(Prefixes, First, Expression).

	filter_multiplicative_rest(Prefixes, LeftExpression, Expression) -->
		[0'*],
		!,
		space,
		filter_unary(Prefixes, RightExpression),
		{	expression_term(LeftExpression, Left),
			expression_term(RightExpression, Right)
		},
		filter_multiplicative_rest(Prefixes, effective(operation(multiply, Left, Right)), Expression).
	filter_multiplicative_rest(Prefixes, LeftExpression, Expression) -->
		[0'/],
		!,
		space,
		filter_unary(Prefixes, RightExpression),
		{	expression_term(LeftExpression, Left),
			expression_term(RightExpression, Right)
		},
		filter_multiplicative_rest(Prefixes, effective(operation(divide, Left, Right)), Expression).
	filter_multiplicative_rest(_, Expression, Expression) -->
		[].

	filter_unary(Prefixes, not(Expression)) -->
		[0'!],
		!,
		space,
		filter_unary(Prefixes, Expression).
	filter_unary(Prefixes, effective(positive(Term))) -->
		[0'+],
		!,
		space,
		filter_unary(Prefixes, Expression),
		{expression_term(Expression, Term)}.
	filter_unary(Prefixes, effective(negate(Term))) -->
		[0'-],
		!,
		space,
		filter_unary(Prefixes, Expression),
		{expression_term(Expression, Term)}.
	filter_unary(Prefixes, Expression) -->
		filter_constraint(Prefixes, Expression),
		!.
	filter_unary(Prefixes, effective(Term)) -->
		term(Prefixes, Term),
		{\+ contains_blank(Term), expression_term_valid(Term)},
		space.

	expression_term_valid(triple_term(Subject, _, Object)) :-
		!,
		(Subject = var(_); Subject = iri(_)),
		expression_term_valid(Object).
	expression_term_valid(Term) :-
		Term \= reified(_, _, _, _).

	filter_builtin(Prefixes, not(exists(Algebra))) -->
		keyword([0'n, 0'o, 0't]),
		!,
		space,
		keyword([0'e, 0'x, 0'i, 0's, 0't, 0's]),
		space,
		group(Prefixes, Algebra).
	filter_builtin(Prefixes, exists(Algebra)) -->
		keyword([0'e, 0'x, 0'i, 0's, 0't, 0's]),
		!,
		space,
		group(Prefixes, Algebra).
	filter_builtin(_, bound(Name)) -->
		keyword([0'b, 0'o, 0'u, 0'n, 0'd]),
		!,
		space,
		[0'(],
		space,
		variable(Name),
		space,
		[0')],
		space.
	filter_builtin(Prefixes, same_term(Left, Right)) -->
		keyword([0's, 0'a, 0'm, 0'e, 0't, 0'e, 0'r, 0'm]),
		!,
		space,
		[0'(],
		space,
		filter_expression(Prefixes, LeftExpression),
		[0',],
		space,
		filter_expression(Prefixes, RightExpression),
		[0')],
		space,
		{	expression_term(LeftExpression, Left),
			expression_term(RightExpression, Right)
		}.
	filter_builtin(Prefixes, regex(Input, Pattern, Flags)) -->
		keyword([0'r, 0'e, 0'g, 0'e, 0'x]),
		!,
		space,
		[0'(],
		space,
		filter_expression(Prefixes, InputExpression),
		[0',],
		space,
		filter_expression(Prefixes, PatternExpression),
		regex_flags(Prefixes, Flags),
		[0')],
		space,
		{	expression_term(InputExpression, Input),
			expression_term(PatternExpression, Pattern)
		}.
	filter_builtin(Prefixes, effective(Function)) -->
		term_function(Prefixes, Function).

	term_function(Prefixes, function(cast(Datatype), Arguments)) -->
		term(Prefixes, iri(Datatype)),
		space,
		[0'(],
		!,
		space,
		iri_function_arguments(Prefixes, Arguments),
		[0')],
		space.
	term_function(Prefixes, aggregate_expression(Function, Distinct, Argument)) -->
		aggregate_name(Function),
		!,
		space,
		[0'(],
		space,
		aggregate_distinct(Distinct),
		aggregate_argument(Prefixes, Function, Argument),
		[0')],
		space.
	term_function(Prefixes, function(Function, Arguments)) -->
		function_name(Name),
		!,
		space,
		[0'(],
		space,
		function_arguments(Prefixes, Arguments),
		[0')],
		space,
		{	function_argument_kind(Name, Kind),
			valid_function_arguments(Kind, Arguments),
			function_context(Name, Prefixes, Function)
		}.

	function_argument_kind(str, one).
	function_argument_kind(strdt, two).
	function_argument_kind(strlang, two).
	function_argument_kind(strlangdir, three).
	function_argument_kind(langdir, one).
	function_argument_kind(haslang, one).
	function_argument_kind(haslangdir, one).
	function_argument_kind(triple, three).
	function_argument_kind(is_triple, one).
	function_argument_kind(subject, one).
	function_argument_kind(predicate, one).
	function_argument_kind(object, one).
	function_argument_kind(iri, one).
	function_argument_kind(lang, one).
	function_argument_kind(datatype, one).
	function_argument_kind(is_iri, one).
	function_argument_kind(is_blank, one).
	function_argument_kind(is_literal, one).
	function_argument_kind(is_numeric, one).
	function_argument_kind(bnode, zero_or_one).
	function_argument_kind(strlen, one).
	function_argument_kind(substr, two_or_three).
	function_argument_kind(ucase, one).
	function_argument_kind(lcase, one).
	function_argument_kind(encode_for_uri, one).
	function_argument_kind(md5, one).
	function_argument_kind(sha1, one).
	function_argument_kind(sha256, one).
	function_argument_kind(sha384, one).
	function_argument_kind(sha512, one).
	function_argument_kind(uuid, zero).
	function_argument_kind(struuid, zero).
	function_argument_kind(rand, zero).
	function_argument_kind(now, zero).
	function_argument_kind(abs, one).
	function_argument_kind(ceil, one).
	function_argument_kind(floor, one).
	function_argument_kind(round, one).
	function_argument_kind(year, one).
	function_argument_kind(month, one).
	function_argument_kind(day, one).
	function_argument_kind(hours, one).
	function_argument_kind(minutes, one).
	function_argument_kind(seconds, one).
	function_argument_kind(timezone, one).
	function_argument_kind(tz, one).
	function_argument_kind(concat, any).
	function_argument_kind(strstarts, two).
	function_argument_kind(strends, two).
	function_argument_kind(strbefore, two).
	function_argument_kind(strafter, two).
	function_argument_kind(contains, two).
	function_argument_kind(langmatches, two).
	function_argument_kind(if, three).
	function_argument_kind(coalesce, any).
	function_argument_kind(replace, three_or_four).

	valid_function_arguments(zero, []).
	valid_function_arguments(one, [_]).
	valid_function_arguments(two, [_, _]).
	valid_function_arguments(three, [_, _, _]).
	valid_function_arguments(zero_or_one, Arguments) :-
		(	Arguments == [] ->
			true
		;	Arguments = [_]
		).
	valid_function_arguments(two_or_three, [_, _| Remaining]) :-
		(	Remaining == [] ->
			true
		;	Remaining = [_]
		).
	valid_function_arguments(three_or_four, [_, _, _| Remaining]) :-
		(	Remaining == [] ->
			true
		;	Remaining = [_]
		).
	valid_function_arguments(any, _).

	function_context(iri, Prefixes, iri(Base)) :-
		!,
		(	member('$base'(Declared), Prefixes) ->
			Base = Declared
		;	Base = none
		).
	function_context(Name, _, Name).

	function_name(str) -->
		keyword([0's, 0't, 0'r]).
	function_name(strdt) -->
		keyword([0's, 0't, 0'r, 0'd, 0't]).
	function_name(strlang) -->
		keyword([0's, 0't, 0'r, 0'l, 0'a, 0'n, 0'g]).
	function_name(strlangdir) -->
		keyword([0's, 0't, 0'r, 0'l, 0'a, 0'n, 0'g, 0'd, 0'i, 0'r]).
	function_name(langdir) -->
		keyword([0'l, 0'a, 0'n, 0'g, 0'd, 0'i, 0'r]).
	function_name(haslang) -->
		keyword([0'h, 0'a, 0's, 0'l, 0'a, 0'n, 0'g]).
	function_name(haslangdir) -->
		keyword([0'h, 0'a, 0's, 0'l, 0'a, 0'n, 0'g, 0'd, 0'i, 0'r]).
	function_name(triple) -->
		keyword([0't, 0'r, 0'i, 0'p, 0'l, 0'e]).
	function_name(is_triple) -->
		keyword([0'i, 0's, 0't, 0'r, 0'i, 0'p, 0'l, 0'e]).
	function_name(subject) -->
		keyword([0's, 0'u, 0'b, 0'j, 0'e, 0'c, 0't]).
	function_name(predicate) -->
		keyword([0'p, 0'r, 0'e, 0'd, 0'i, 0'c, 0'a, 0't, 0'e]).
	function_name(object) -->
		keyword([0'o, 0'b, 0'j, 0'e, 0'c, 0't]).
	function_name(iri) -->
		keyword([0'i, 0'r, 0'i]).
	function_name(iri) -->
		keyword([0'u, 0'r, 0'i]).
	function_name(lang) -->
		keyword([0'l, 0'a, 0'n, 0'g]).
	function_name(datatype) -->
		keyword([0'd, 0'a, 0't, 0'a, 0't, 0'y, 0'p, 0'e]).
	function_name(is_iri) -->
		keyword([0'i, 0's, 0'i, 0'r, 0'i]).
	function_name(is_iri) -->
		keyword([0'i, 0's, 0'u, 0'r, 0'i]).
	function_name(is_blank) -->
		keyword([0'i, 0's, 0'b, 0'l, 0'a, 0'n, 0'k]).
	function_name(is_literal) -->
		keyword([0'i, 0's, 0'l, 0'i, 0't, 0'e, 0'r, 0'a, 0'l]).
	function_name(is_numeric) -->
		keyword([0'i, 0's, 0'n, 0'u, 0'm, 0'e, 0'r, 0'i, 0'c]).
	function_name(bnode) -->
		keyword([0'b, 0'n, 0'o, 0'd, 0'e]).
	function_name(strlen) -->
		keyword([0's, 0't, 0'r, 0'l, 0'e, 0'n]).
	function_name(substr) -->
		keyword([0's, 0'u, 0'b, 0's, 0't, 0'r]).
	function_name(ucase) -->
		keyword([0'u, 0'c, 0'a, 0's, 0'e]).
	function_name(lcase) -->
		keyword([0'l, 0'c, 0'a, 0's, 0'e]).
	function_name(encode_for_uri) -->
		keyword([0'e, 0'n, 0'c, 0'o, 0'd, 0'e, 0'_, 0'f, 0'o, 0'r, 0'_, 0'u, 0'r, 0'i]).
	function_name(md5) -->
		keyword([0'm, 0'd, 0'5]).
	function_name(sha1) -->
		keyword([0's, 0'h, 0'a, 0'1]).
	function_name(sha256) -->
		keyword([0's, 0'h, 0'a, 0'2, 0'5, 0'6]).
	function_name(sha384) -->
		keyword([0's, 0'h, 0'a, 0'3, 0'8, 0'4]).
	function_name(sha512) -->
		keyword([0's, 0'h, 0'a, 0'5, 0'1, 0'2]).
	function_name(uuid) -->
		keyword([0'u, 0'u, 0'i, 0'd]).
	function_name(struuid) -->
		keyword([0's, 0't, 0'r, 0'u, 0'u, 0'i, 0'd]).
	function_name(rand) -->
		keyword([0'r, 0'a, 0'n, 0'd]).
	function_name(now) -->
		keyword([0'n, 0'o, 0'w]).
	function_name(abs) -->
		keyword([0'a, 0'b, 0's]).
	function_name(ceil) -->
		keyword([0'c, 0'e, 0'i, 0'l]).
	function_name(floor) -->
		keyword([0'f, 0'l, 0'o, 0'o, 0'r]).
	function_name(round) -->
		keyword([0'r, 0'o, 0'u, 0'n, 0'd]).
	function_name(year) -->
		keyword([0'y, 0'e, 0'a, 0'r]).
	function_name(month) -->
		keyword([0'm, 0'o, 0'n, 0't, 0'h]).
	function_name(day) -->
		keyword([0'd, 0'a, 0'y]).
	function_name(hours) -->
		keyword([0'h, 0'o, 0'u, 0'r, 0's]).
	function_name(minutes) -->
		keyword([0'm, 0'i, 0'n, 0'u, 0't, 0'e, 0's]).
	function_name(seconds) -->
		keyword([0's, 0'e, 0'c, 0'o, 0'n, 0'd, 0's]).
	function_name(timezone) -->
		keyword([0't, 0'i, 0'm, 0'e, 0'z, 0'o, 0'n, 0'e]).
	function_name(tz) -->
		keyword([0't, 0'z]).
	function_name(concat) -->
		keyword([0'c, 0'o, 0'n, 0'c, 0'a, 0't]).
	function_name(strstarts) -->
		keyword([0's, 0't, 0'r, 0's, 0't, 0'a, 0'r, 0't, 0's]).
	function_name(strends) -->
		keyword([0's, 0't, 0'r, 0'e, 0'n, 0'd, 0's]).
	function_name(strbefore) -->
		keyword([0's, 0't, 0'r, 0'b, 0'e, 0'f, 0'o, 0'r, 0'e]).
	function_name(strafter) -->
		keyword([0's, 0't, 0'r, 0'a, 0'f, 0't, 0'e, 0'r]).
	function_name(contains) -->
		keyword([0'c, 0'o, 0'n, 0't, 0'a, 0'i, 0'n, 0's]).
	function_name(langmatches) -->
		keyword([0'l, 0'a, 0'n, 0'g, 0'm, 0'a, 0't, 0'c, 0'h, 0'e, 0's]).
	function_name(if) -->
		keyword([0'i, 0'f]).
	function_name(coalesce) -->
		keyword([0'c, 0'o, 0'a, 0'l, 0'e, 0's, 0'c, 0'e]).
	function_name(replace) -->
		keyword([0'r, 0'e, 0'p, 0'l, 0'a, 0'c, 0'e]).

	iri_function_arguments(Prefixes, distinct(Arguments)) -->
		keyword([0'd, 0'i, 0's, 0't, 0'i, 0'n, 0'c, 0't]),
		!,
		space,
		function_arguments(Prefixes, Arguments),
		{Arguments = [_| _]}.
	iri_function_arguments(Prefixes, Arguments) -->
		function_arguments(Prefixes, Arguments).

	function_arguments(Prefixes, [Argument| Arguments]) -->
		filter_expression(Prefixes, Expression),
		!,
		{expression_term(Expression, Argument)},
		function_arguments_rest(Prefixes, Arguments).
	function_arguments(_, []) -->
		[].

	function_arguments_rest(Prefixes, [Argument| Arguments]) -->
		[0',],
		!,
		space,
		filter_expression(Prefixes, Expression),
		{expression_term(Expression, Argument)},
		function_arguments_rest(Prefixes, Arguments).
	function_arguments_rest(_, []) -->
		[].

	expression_term(effective(Term), Term) :-
		!.
	expression_term(Expression, boolean_expression(Expression)).

	regex_flags(Prefixes, Flags) -->
		[0',],
		!,
		space,
		filter_expression(Prefixes, Expression),
		{expression_term(Expression, Flags)}.
	regex_flags(_, literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) -->
		{rdf_text(_Representation_)::from_codes([], Text)}.

	binding_expression(effective(Term), term(Term)) :-
		!.
	binding_expression(Expression, boolean_expression(Expression)).

	optional_algebra(Left, Right, Algebra) :-
		optional_filters(Right, Base, Condition),
		(	Condition == none ->
			Algebra = left_join(Left, Base)
		;	Algebra = left_join(Left, Base, Condition)
		).

	optional_filters(filter(Expression, Inner), Base, Condition) :-
		!,
		optional_filters(Inner, Base, Previous),
		(	Previous == none ->
			Condition = Expression
		;	Condition = and(Previous, Expression)
		).
	optional_filters(Algebra, Algebra, none).

	union_groups(Prefixes, Input, Algebra) -->
		keyword([0'u, 0'n, 0'i, 0'o, 0'n]),
		!,
		space,
		group(Prefixes, Right),
		union_groups(Prefixes, union(Input, Right), Algebra).
	union_groups(_, Algebra, Algebra) -->
		[].

	optional_dot -->
		[0'.],
		!,
		space.
	optional_dot -->
		[].

	triples(Prefixes, Patterns) -->
		blank_property_list(Prefixes, Subject, First, Rest),
		!,
		space,
		predicate_objects_optional(Prefixes, Subject, Rest, []),
		triples_rest(Prefixes, Remaining),
		{append(First, Remaining, Patterns)}.
	triples(Prefixes, Patterns) -->
		collection(Prefixes, Subject, First, Rest),
		!,
		space,
		predicate_objects_optional(Prefixes, Subject, Rest, []),
		{First = [_| _]},
		triples_rest(Prefixes, Remaining),
		{append(First, Remaining, Patterns)}.
	triples(Prefixes, [reified_pattern(Subject)| Patterns]) -->
		subject(Prefixes, Subject),
		{Subject = reified(_, _, _, _)},
		!,
		space,
		predicate_objects_optional(Prefixes, Subject, First, []),
		triples_rest(Prefixes, Remaining),
		{append(First, Remaining, Patterns)}.
	triples(Prefixes, Patterns) -->
		subject(Prefixes, Subject),
		space,
		predicate_objects(Prefixes, Subject, First, []),
		triples_rest(Prefixes, Remaining),
		{append(First, Remaining, Patterns)}.
	triples(_, []) -->
		[].

	subject(Prefixes, Subject) -->
		term(Prefixes, Subject).

	predicate_objects(Prefixes, Subject, Patterns, Tail) -->
		predicate(Prefixes, Predicate),
		space,
		object_list(Prefixes, Subject, Predicate, Patterns, Rest),
		predicate_objects_rest(Prefixes, Subject, Rest, Tail).

	object_list(Prefixes, Subject, Predicate, [t(Subject, Predicate, Object)| Patterns], Tail) -->
		graph_node(Prefixes, Object, Patterns, Remaining),
		space,
		annotations(Prefixes, Subject, Predicate, Object, Remaining, Annotated),
		object_list_rest(Prefixes, Subject, Predicate, Annotated, Tail).

	annotations(Prefixes, Subject, Predicate, Object, [reified_pattern(Node)| Patterns], Tail) -->
		[0'~],
		!,
		{Predicate \= path(_)},
		space,
		term(Prefixes, Reifier),
		{(Reifier = var(_); Reifier = blank(_); rdf(_Representation_)::is_iri(Reifier)), Node = reified(Subject, Predicate, Object, Reifier)},
		space,
		annotation_block_optional(Prefixes, Node, Patterns, Remaining),
		annotations(Prefixes, Subject, Predicate, Object, Remaining, Tail).
	annotations(Prefixes, Subject, Predicate, Object, [reified_pattern(Node)| Patterns], Tail) -->
		[0'{, 0'|],
		!,
		{Predicate \= path(_)},
		space,
		remaining_length(Position),
		{Node = reified(Subject, Predicate, Object, blank('$reified'(Position)))},
		predicate_objects(Prefixes, Node, Patterns, Remaining),
		[0'|, 0'}],
		space,
		annotations(Prefixes, Subject, Predicate, Object, Remaining, Tail).
	annotations(_, _, _, _, Tail, Tail) -->
		[].

	annotation_block_optional(Prefixes, Node, Patterns, Tail) -->
		[0'{, 0'|],
		!,
		space,
		predicate_objects(Prefixes, Node, Patterns, Tail),
		[0'|, 0'}],
		space.
	annotation_block_optional(_, _, Tail, Tail) -->
		[].

	graph_node(Prefixes, Node, Patterns, Tail) -->
		blank_property_list(Prefixes, Node, Patterns, Tail),
		!.
	graph_node(Prefixes, Node, Patterns, Tail) -->
		collection(Prefixes, Node, Patterns, Tail),
		!.
	graph_node(Prefixes, Node, Tail, Tail) -->
		term(Prefixes, Node).

	blank_property_list(Prefixes, blank('$anonymous'(Position)), Patterns, Tail) -->
		[0'[],
		space,
		remaining_length(Position),
		predicate_objects(Prefixes, blank('$anonymous'(Position)), Patterns, Tail),
		[0']],
		space.

	collection(Prefixes, Node, Patterns, Tail) -->
		[0'(],
		space,
		collection_items(Prefixes, Node, Patterns, Tail),
		[0')],
		space.

	collection_items(Prefixes, blank('$list'(Position)), [
		t(blank('$list'(Position)), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#first'), Item),
		t(blank('$list'(Position)), iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#rest'), Rest)
		| Patterns], Tail) -->
		remaining_length(Position),
		graph_node(Prefixes, Item, Patterns, Remaining),
		!,
		space,
		collection_items(Prefixes, Rest, Remaining, Tail).
	collection_items(_, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'), Tail, Tail) -->
		[].

	object_list_rest(Prefixes, Subject, Predicate, Patterns, Tail) -->
		[0',],
		!,
		space,
		object_list(Prefixes, Subject, Predicate, Patterns, Tail).
	object_list_rest(_, _, _, Tail, Tail) -->
		[].

	predicate_objects_rest(Prefixes, Subject, Patterns, Tail) -->
		[0';],
		!,
		space,
		predicate_objects_optional(Prefixes, Subject, Patterns, Tail).
	predicate_objects_rest(_, _, Tail, Tail) -->
		[].

	predicate_objects_optional(Prefixes, Subject, Patterns, Tail) -->
		predicate_objects(Prefixes, Subject, Patterns, Tail),
		!.
	predicate_objects_optional(Prefixes, Subject, Patterns, Tail) -->
		predicate_objects_rest(Prefixes, Subject, Patterns, Tail).

	triples_rest(Prefixes, Patterns) -->
		[0'.],
		!,
		space,
		triples(Prefixes, Patterns).
	triples_rest(_, []) -->
		[].

	predicate(_, var(Name)) -->
		variable(Name),
		!.
	predicate(Prefixes, Predicate) -->
		path_alternative(Prefixes, Path),
		{path_predicate(Path, Predicate)}.

	path_predicate(link(Predicate), Predicate) :-
		!.
	path_predicate(Path, path(Path)).

	path_alternative(Prefixes, Path) -->
		path_sequence(Prefixes, First),
		path_alternative_rest(Prefixes, First, Path).

	path_alternative_rest(Prefixes, First, Path) -->
		space,
		[0'|],
		!,
		space,
		path_sequence(Prefixes, Second),
		path_alternative_rest(Prefixes, alternative(First, Second), Path).
	path_alternative_rest(_, Path, Path) -->
		[].

	path_sequence(Prefixes, Path) -->
		path_elt_or_inverse(Prefixes, First),
		path_sequence_rest(Prefixes, First, Path).

	path_sequence_rest(Prefixes, First, Path) -->
		space,
		[0'/],
		!,
		space,
		path_elt_or_inverse(Prefixes, Second),
		path_sequence_rest(Prefixes, sequence(First, Second), Path).
	path_sequence_rest(_, Path, Path) -->
		[].

	path_elt_or_inverse(Prefixes, inverse(Path)) -->
		[0'^],
		!,
		space,
		path_elt(Prefixes, Path).
	path_elt_or_inverse(Prefixes, Path) -->
		path_elt(Prefixes, Path).

	path_elt(Prefixes, Path) -->
		path_primary(Prefixes, Primary),
		path_modifier(Primary, Path).

	path_primary(Prefixes, Path) -->
		[0'(],
		!,
		space,
		path_alternative(Prefixes, Path),
		space,
		[0')].
	path_primary(Prefixes, Path) -->
		[0'!],
		!,
		space,
		negated_path_set(Prefixes, Members),
		{negated_path(Members, Path)}.
	path_primary(Prefixes, link(Predicate)) -->
		path_link(Prefixes, Predicate).

	path_link(Prefixes, Predicate) -->
		term(Prefixes, Predicate),
		{Predicate = iri(_)},
		!.
	path_link(_, iri('http://www.w3.org/1999/02/22-rdf-syntax-ns#type')) -->
		[0'a],
		keyword_end.

	negated_path_set(Prefixes, Members) -->
		[0'(],
		!,
		space,
		negated_path_members(Prefixes, Members),
		space,
		[0')].
	negated_path_set(Prefixes, [Member]) -->
		negated_path_member(Prefixes, Member).

	negated_path_members(Prefixes, [Member| Members]) -->
		negated_path_member(Prefixes, Member),
		space,
		negated_path_members_rest(Prefixes, Members).
	negated_path_members(_, []) -->
		[].

	negated_path_members_rest(Prefixes, [Member| Members]) -->
		[0'|],
		!,
		space,
		negated_path_member(Prefixes, Member),
		space,
		negated_path_members_rest(Prefixes, Members).
	negated_path_members_rest(_, []) -->
		[].

	negated_path_member(Prefixes, inverse(Predicate)) -->
		[0'^],
		!,
		space,
		path_link(Prefixes, Predicate).
	negated_path_member(Prefixes, forward(Predicate)) -->
		path_link(Prefixes, Predicate).

	negated_path(Members, Path) :-
		findall(Predicate, member(forward(Predicate), Members), Forward),
		findall(Predicate, member(inverse(Predicate), Members), Inverse),
		negated_path_terms(Forward, Inverse, Path).

	negated_path_terms([], [], negated([])) :-
		!.
	negated_path_terms([], Inverse, inverse(negated(Inverse))) :-
		!.
	negated_path_terms(Forward, [], negated(Forward)) :-
		!.
	negated_path_terms(Forward, Inverse, alternative(negated(Forward), inverse(negated(Inverse)))).

	path_modifier(Path, zero_or_more(Path)) -->
		space,
		[0'*],
		!.
	path_modifier(Path, one_or_more(Path)) -->
		space,
		path_plus_marker,
		!.
	path_modifier(Path, optional(Path)) -->
		space,
		path_optional_marker,
		!.
	path_modifier(Path, Path) -->
		[].

	path_plus_marker, [Code] -->
		[0'+, Code],
		!,
		{\+ ascii_digit(Code), Code \== 0'.}.
	path_plus_marker -->
		[0'+].

	path_optional_marker, [Code] -->
		[0'?, Code],
		!,
		{\+ (pn_chars_u(Code); ascii_digit(Code))}.
	path_optional_marker -->
		[0'?].

	term(_, blank(Label)) -->
		blank_label_start,
		!,
		blank_node_label(Label).
	term(_, blank('$anonymous'(Position))) -->
		[0'[],
		space,
		[0']],
		!,
		remaining_length(Position).
	term(_, var(Name)) -->
		variable(Name),
		!.
	term(Prefixes, Triple) -->
		[0'<, 0'<, 0'(],
		!,
		space,
		term(Prefixes, Subject),
		space,
		predicate(Prefixes, Predicate),
		space,
		term(Prefixes, Object),
		space,
		[0'), 0'>, 0'>],
		{	Triple = triple_term(Subject, Predicate, Object),
			triple_pattern(Subject, Predicate, Object)
		}.
	term(Prefixes, reified(Subject, Predicate, Object, Reifier)) -->
		[0'<, 0'<],
		!,
		space,
		remaining_length(Position),
		term(Prefixes, Subject),
		space,
		predicate(Prefixes, Predicate),
		space,
		term(Prefixes, Object),
		space,
		reifier(Prefixes, Position, Reifier),
		[0'>, 0'>],
		{reified_pattern(Subject, Predicate, Object)}.
	term(Prefixes, iri(IRI)) -->
		iri_reference(Prefixes, Reference),
		!,
		{resolve_reference(Prefixes, Reference, IRI)}.
	term(Prefixes, iri(IRI)) -->
		prefix_label(Prefix),
		[0':],
		local_name(Local),
		!,
		{	memberchk(Prefix-Namespace, Prefixes),
			atom_concat(Namespace, Local, IRI)
		}.
	term(Prefixes, Literal) -->
		string_value(Prefixes, Text),
		literal_suffix(Prefixes, Text, Literal).
	term(_, literal(Text, Datatype)) -->
		numeric_literal(Codes, LocalName),
		!,
		{	rdf_text(_Representation_)::from_codes(Codes, Text),
			atom_concat('http://www.w3.org/2001/XMLSchema#', LocalName, Datatype)
		}.
	term(_, literal(Text, 'http://www.w3.org/2001/XMLSchema#boolean')) -->
		keyword([0't, 0'r, 0'u, 0'e]),
		!,
		{rdf_text(_Representation_)::from_codes([0't, 0'r, 0'u, 0'e], Text)}.
	term(_, literal(Text, 'http://www.w3.org/2001/XMLSchema#boolean')) -->
		keyword([0'f, 0'a, 0'l, 0's, 0'e]),
		!,
		{rdf_text(_Representation_)::from_codes([0'f, 0'a, 0'l, 0's, 0'e], Text)}.

	string_value(Prefixes, Text) -->
		[Quote, Quote, Quote],
		{Quote == 0'"; Quote == 0'\'},
		!,
		(	{strict_source(Prefixes)} ->
			strict_long_string(Quote, Codes)
		;	long_string_literal_codes(Quote, Codes)
		),
		{rdf_text(_Representation_)::from_native_codes(Codes, Text)}.
	string_value(Prefixes, Text) -->
		[Quote],
		{Quote == 0'"; Quote == 0'\'},
		(	{strict_source(Prefixes)} ->
			strict_string(Quote, Codes)
		;	string_literal_codes(Quote, Codes)
		),
		{rdf_text(_Representation_)::from_native_codes(Codes, Text)}.

	strict_source(Prefixes) :-
		memberchk('$syntax'(Syntax), Prefixes),
		Syntax == sparql11.

	iri_reference(Prefixes, IRI) -->
		(	{strict_source(Prefixes)} ->
			call(strict_iri_source)
		;	[]
		),
		iriref(IRI).

	strict_iri_source([0'<| Codes], [0'<| Codes]) :-
		iri_without_reverse_solidus(Codes).

	iri_without_reverse_solidus([Code| Codes]) :-
		(	Code == 0'> ->
			true
		;	Code \== 0'\\,
			iri_without_reverse_solidus(Codes)
		).

	strict_string(Quote, Codes) -->
		[Code],
		(	{Code == Quote} ->
			{Codes = []}
		;	{Code == 0'\\} ->
			strict_string_escape(Character),
			{Codes = [Character| Remaining]},
			strict_string(Quote, Remaining)
		;	{Code \== 0'\n, Code \== 0'\r, Codes = [Code| Remaining]},
			strict_string(Quote, Remaining)
		).

	strict_long_string(Quote, Codes) -->
		[Code],
		(	{Code == Quote}, [Quote, Quote] ->
			{Codes = []}
		;	{Code == 0'\\} ->
			strict_string_escape(Character),
			{Codes = [Character| Remaining]},
			strict_long_string(Quote, Remaining)
		;	{Codes = [Code| Remaining]},
			strict_long_string(Quote, Remaining)
		).

	strict_string_escape(Character) -->
		[Letter],
		{Letter \== 0'u, Letter \== 0'U, phrase(escape(Character), [Letter])}.

	triple_pattern(Subject, Predicate, Object) :-
		(Subject = var(_); Subject = blank(_); Subject = triple_term(_, _, _); rdf(_Representation_)::is_term(Subject)),
		(Predicate = var(_); rdf(_Representation_)::is_iri(Predicate)),
		(Object = var(_); Object = blank(_); rdf(_Representation_)::is_term(Object); Object = triple_term(_, _, _); Object = reified(_, _, _, _)).

	reified_pattern(Subject, Predicate, Object) :-
		(Subject = var(_); Subject = blank(_); Subject = triple_term(_, _, _); Subject = reified(_, _, _, _); rdf(_Representation_)::is_term(Subject)),
		(Predicate = var(_); rdf(_Representation_)::is_iri(Predicate)),
		(Object = var(_); Object = blank(_); Object = reified(_, _, _, _); Object = triple_term(_, _, _); rdf(_Representation_)::is_term(Object)).

	reifier(Prefixes, _, Reifier) -->
		[0'~],
		!,
		space,
		term(Prefixes, Reifier),
		space,
		{(Reifier = var(_); Reifier = blank(_); rdf(_Representation_)::is_iri(Reifier))}.
	reifier(_, Position, blank('$reified'(Position))) -->
		[].

	blank_label_start, [0'_, 0':] -->
		[0'_, 0':].

	remaining_length(Length), [Code] -->
		[Code],
		!,
		remaining_length(Rest),
		{Length is Rest + 1}.
	remaining_length(0) -->
		[].

	literal_suffix(_, Text, Literal) -->
		at_sign,
		!,
		lang_dir(Language, Direction),
		{	Direction == none ->
			rdf(_Representation_)::new_lang_literal(Text, Language, Literal)
		;	catch(rdf(_Representation_)::new_dir_lang_literal(Text, Language, Direction, Literal), error(domain_error(base_direction, _), _), fail)
		}.
	literal_suffix(Prefixes, Text, literal(Text, Datatype)) -->
		[0'^, 0'^],
		!,
		term(Prefixes, iri(Datatype)).
	literal_suffix(_, Text, literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) -->
		[].

	at_sign, [0'@] -->
		[0'@].

	numeric_literal(Codes, Datatype) -->
		numeric_sign(Sign),
		unsigned_numeric(Unsigned, Datatype),
		{append(Sign, Unsigned, Codes)}.

	numeric_sign([Sign]) -->
		[Sign],
		{Sign == 0'+; Sign == 0'-},
		!.
	numeric_sign([]) -->
		[].

	unsigned_numeric(Codes, double) -->
		double_mantissa(Mantissa),
		numeric_exponent(Exponent),
		!,
		{append(Mantissa, Exponent, Codes)}.
	unsigned_numeric(Codes, decimal) -->
		optional_digits(Integer),
		[0'.],
		decimal_digits(Fraction),
		!,
		{append(Integer, [0'.| Fraction], Codes)}.
	unsigned_numeric(Codes, integer) -->
		decimal_digits(Codes).

	double_mantissa(Codes) -->
		decimal_digits(Integer),
		[0'.],
		optional_digits(Fraction),
		!,
		{append(Integer, [0'.| Fraction], Codes)}.
	double_mantissa([0'.| Fraction]) -->
		[0'.],
		decimal_digits(Fraction),
		!.
	double_mantissa(Integer) -->
		decimal_digits(Integer).

	numeric_exponent([Marker| Codes]) -->
		[Marker],
		{Marker == 0'e; Marker == 0'E},
		numeric_sign(Sign),
		decimal_digits(Digits),
		{append(Sign, Digits, Codes)}.

	optional_digits(Digits) -->
		decimal_digits(Digits),
		!.
	optional_digits([]) -->
		[].

	variable(Name) -->
		[Marker],
		{Marker == 0'?; Marker == 0'$},
		name_codes(Codes),
		{atom_codes(Name, Codes)}.

	prefix_label(Prefix) -->
		pn_prefix(Codes),
		!,
		{atom_codes(Prefix, Codes)}.
	prefix_label('') -->
		[].

	local_name(Local) -->
		pn_local(Codes),
		{atom_codes(Local, Codes)}.

	name_codes(Codes) -->
		native_character(Code, InitialCodes),
		{pn_chars_u(Code); ascii_digit(Code)},
		name_codes_rest(RestCodes),
		{append(InitialCodes, RestCodes, Codes)}.

	name_codes_rest(Codes) -->
		native_character(Code, NativeCodes),
		{variable_name_continuation(Code)},
		!,
		name_codes_rest(RestCodes),
		{append(NativeCodes, RestCodes, Codes)}.
	name_codes_rest([]) -->
		[].

	variable_name_continuation(Code) :-
		(	pn_chars_u(Code) ->
			true
		;	ascii_digit(Code) ->
			true
		;	Code == 0xB7 ->
			true
		;	Code >= 0x0300, Code =< 0x036F ->
			true
		;	Code >= 0x203F, Code =< 0x2040
		).

	modifiers(Offset0, Limit0, Offset, Limit) -->
		keyword([0'l, 0'i, 0'm, 0'i, 0't]),
		{Limit0 == none},
		!,
		space,
		unsigned_integer(Limit1),
		space,
		modifiers(Offset0, Limit1, Offset, Limit).
	modifiers(Offset0, Limit0, Offset, Limit) -->
		keyword([0'o, 0'f, 0'f, 0's, 0'e, 0't]),
		{Offset0 == none},
		!,
		space,
		unsigned_integer(Offset1),
		space,
		modifiers(Offset1, Limit0, Offset, Limit).
	modifiers(Offset, Limit, Offset, Limit) -->
		[].

	default_offset(none, 0) :-
		!.
	default_offset(Offset, Offset).

	unsigned_integer(Number) -->
		decimal_digits(Codes),
		{number_codes(Number, Codes)}.

	decimal_digits([Code| Codes]) -->
		[Code],
		{ascii_digit(Code)},
		decimal_digits_rest(Codes).

	decimal_digits_rest([Code| Codes]) -->
		[Code],
		{ascii_digit(Code)},
		!,
		decimal_digits_rest(Codes).
	decimal_digits_rest([]) -->
		[].

	ascii_digit(Code) :-
		0'0 =< Code, Code =< 0'9.

	select_algebra(Variables, Distinct, Algebra, Selected) :-
		selection_algebra(Variables, Algebra, Projected),
		distinct_selection_algebra(Distinct, Projected, Selected).

	selection_algebra(all, Algebra, visible(Algebra)).
	selection_algebra(variables(Variables), Algebra, project(Variables, Algebra)).

	distinct_selection_algebra(false, Algebra, Algebra).
	distinct_selection_algebra(true, Algebra, distinct(Algebra)).

	keyword(Codes) -->
		keyword_codes(Codes),
		keyword_end.

	keyword_codes([]) -->
		[].
	keyword_codes([Expected| Codes]) -->
		[Code],
		{ascii_lower(Code, Expected)},
		keyword_codes(Codes).

	keyword_end, [Code] -->
		[Code],
		!,
		{\+ (pn_chars(Code); Code == 0':)}.
	keyword_end -->
		[].

	ascii_lower(Code, Lower) :-
		(	Code >= 0'A, Code =< 0'Z ->
			Lower is Code + 32
		;	Lower = Code
		).

	space -->
		[Code],
		{Code == 9; Code == 10; Code == 13; Code == 32},
		!,
		space.
	space -->
		[0'#],
		!,
		comment,
		space.
	space -->
		[].

	comment -->
		[Code],
		{Code =\= 10, Code =\= 13},
		!,
		comment.
	comment -->
		[].

:- end_object.
