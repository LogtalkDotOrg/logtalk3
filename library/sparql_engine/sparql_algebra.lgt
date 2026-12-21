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


:- object(sparql_algebra(_Representation_)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL algebra evaluation over an RDF store.',
		parameters is ['Representation' - 'Representation of RDF literal lexical forms.']
	]).

	:- public(evaluate/3).
	:- mode(evaluate(+object_identifier, +compound, -list(list(compound))), one_or_error).
	:- info(evaluate/3, [
		comment is 'Evaluates an algebra term against an RDF store, returning a bag of solution mappings represented by lists of Name-Value pairs.',
		argnames is ['Store', 'Algebra', 'Solutions'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation')
		]
	]).

	:- public(evaluate/4).
	:- mode(evaluate(+object_identifier, +nonvar, +compound, -list(list(compound))), one_or_error).
	:- info(evaluate/4, [
		comment is 'Evaluates an algebra term using the specified active graph, either ``default`` or a named graph.',
		argnames is ['Store', 'Graph', 'Algebra', 'Solutions'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation')
		]
	]).

	:- public(with_current_datetime/3).
	:- mode(with_current_datetime(+compound, +compound, -compound), zero_or_one_or_error).
	:- info(with_current_datetime/3, [
		comment is 'Replaces NOW() calls in an algebra term or query form with the given dateTime value, which must include a timezone offset in minutes.',
		argnames is ['Term', 'DateTime', 'Prepared'],
		exceptions is [
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation')
		]
	]).

	:- uses(list, [
		append/3, length/2, member/2, remove_duplicates/2, selectchk/3
	]).

	:- uses(os, [
		date_time/7
	]).

	:- uses(pairs, [
		group_sorted_by_key/2, values/2
	]).

	:- uses(uuid, [
		uuid_v4/1
	]).

	evaluate(Store, Algebra, Solutions) :-
		rdf_text(_Representation_)::check_representation,
		prepare_query_time(Algebra, Prepared),
		evaluate_graph(Prepared, Store, default, Solutions).

	evaluate(Store, Graph, Algebra, Solutions) :-
		rdf_text(_Representation_)::check_representation,
		prepare_query_time(Algebra, Prepared),
		evaluate_graph(Prepared, Store, Graph, Solutions).

	with_current_datetime(Term, DateTime, Prepared) :-
		rdf_text(_Representation_)::check_representation,
		ground(DateTime),
		DateTime = dateTime(_, _, _, _, _, _, Offset),
		integer(Offset),
		xsd_datatypes(_Representation_)::lexical(dateTime, DateTime, Lexical),
		xsd_datatypes(_Representation_)::value(dateTime, Lexical, _),
		Value = literal(Lexical, 'http://www.w3.org/2001/XMLSchema#dateTime'),
		replace_query_time(Term, Value, Prepared).

	prepare_query_time(Algebra, Prepared) :-
		(	contains_query_time(Algebra) ->
			current_query_datetime(DateTime),
			xsd_datatypes(_Representation_)::lexical(dateTime, DateTime, Lexical),
			Value = literal(Lexical, 'http://www.w3.org/2001/XMLSchema#dateTime'),
			replace_query_time(Algebra, Value, Prepared)
		;	Prepared = Algebra
		).

	current_query_datetime(dateTime(Year, Month, Day, Hours, Minutes, Seconds, none)) :-
		date_time(Year, Month, Day, Hours, Minutes, Seconds, _).

	contains_query_time(function(now, [])) :-
		!.
	contains_query_time(Term) :-
		compound(Term),
		Term =.. [_| Arguments],
		member(Argument, Arguments),
		contains_query_time(Argument),
		!.

	replace_query_time(function(now, []), Value, Value) :-
		!.
	replace_query_time(Term, Value, Prepared) :-
		compound(Term),
		!,
		Term =.. [Functor| Arguments],
		replace_query_time_arguments(Arguments, Value, PreparedArguments),
		Prepared =.. [Functor| PreparedArguments].
	replace_query_time(Term, _, Term).

	replace_query_time_arguments([], _, []).
	replace_query_time_arguments([Argument| Arguments], Value, [Prepared| Rest]) :-
		replace_query_time(Argument, Value, Prepared),
		replace_query_time_arguments(Arguments, Value, Rest).

	evaluate_graph(graph_12(var(Name), Algebra), Store, _, Solutions) :-
		!,
		Store::graph_names(Graphs),
		findall(
			Solution,
			(	member(Graph, Graphs),
				evaluate_graph(Algebra, Store, Graph, GraphSolutions),
				member(GraphSolution, GraphSolutions),
				merge([Name-Graph], GraphSolution, Solution)
			),
			Matches
		),
		separate_bnode_scopes(Matches, Solutions).
	evaluate_graph(graph_12(Graph, Algebra), Store, _, Solutions) :-
		!,
		(	(Graph = iri(_); Graph = bnode(_)),
			Store::has_graph(Graph) ->
			evaluate_graph(Algebra, Store, Graph, Solutions)
		;	Solutions = []
		).
	evaluate_graph(graph(var(Name), Algebra), Store, _, Solutions) :-
		!,
		Store::graph_names(Graphs),
		findall(
			Solution,
			(	member(Graph, Graphs),
				Graph = iri(_),
				evaluate_graph(Algebra, Store, Graph, GraphSolutions),
				member(GraphSolution, GraphSolutions),
				merge([Name-Graph], GraphSolution, Solution)
			),
			Matches
		),
		separate_bnode_scopes(Matches, Solutions).
	evaluate_graph(graph(Graph, Algebra), Store, _, Solutions) :-
		(	Graph = iri(_),
			Store::has_graph(Graph) ->
			evaluate_graph(Algebra, Store, Graph, Solutions)
		;	Solutions = []
		).
	evaluate_graph(table(Solutions), _, _, Solutions).
	evaluate_graph(table(_, Solutions), _, _, Solutions).

	evaluate_graph(bgp(Patterns), Store, Graph, Solutions) :-
		(	conforms_to_protocol(Store, rdf_store_estimate_protocol) ->
			findall(Solution, match_indexed_patterns(Store, Graph, Patterns, [], Solution), Solutions)
		;	findall(Solution, match_patterns(Patterns, Store, Graph, [], Solution), Solutions)
		).
	evaluate_graph(join(Left, Right), Store, Graph, Solutions) :-
		evaluate_graph(Left, Store, Graph, LeftSolutions),
		evaluate_graph(Right, Store, Graph, RightSolutions),
		findall(
			Solution,
			(	member(LeftSolution, LeftSolutions),
				member(RightSolution, RightSolutions),
				merge(LeftSolution, RightSolution, Solution)
			),
			Matches
		),
		separate_bnode_scopes(Matches, Solutions).
	evaluate_graph(union(Left, Right), Store, Graph, Solutions) :-
		evaluate_graph(Left, Store, Graph, LeftSolutions),
		evaluate_graph(Right, Store, Graph, RightSolutions),
		append(LeftSolutions, RightSolutions, Combined),
		separate_bnode_scopes(Combined, Solutions).
	evaluate_graph(left_join(Left, Right), Store, Graph, Solutions) :-
		evaluate_graph(Left, Store, Graph, LeftSolutions),
		evaluate_graph(Right, Store, Graph, RightSolutions),
		left_join_solutions(LeftSolutions, RightSolutions, Matches),
		separate_bnode_scopes(Matches, Solutions).
	evaluate_graph(left_join(Left, Right, Expression), Store, Graph, Solutions) :-
		evaluate_graph(Left, Store, Graph, LeftSolutions),
		evaluate_graph(Right, Store, Graph, RightSolutions),
		left_join_filtered(LeftSolutions, Store, Graph, RightSolutions, Expression, Matches),
		separate_bnode_scopes(Matches, Solutions).
	evaluate_graph(filter(Expression, Algebra), Store, Graph, Solutions) :-
		evaluate_graph(Algebra, Store, Graph, Input),
		findall(
			Scoped,
			(	member(Solution, Input),
				ensure_bnode_scope(Store, Expression, Solution, Scoped),
				test_expression(Store, Graph, Expression, Scoped, Truth),
				Truth == true
			),
			Solutions
		).
	evaluate_graph(extend(Name, Expression, Algebra), Store, Graph, Solutions) :-
		evaluate_graph(Algebra, Store, Graph, Input),
		extend_solutions(Input, Store, Graph, Name, Expression, Solutions).
	evaluate_graph(aggregate(Grouping, Aggregates, Algebra), Store, Graph, Solutions) :-
		evaluate_graph(Algebra, Store, Graph, Input),
		scope_aggregate_solutions(Input, Store, Aggregates, Scoped),
		aggregate_groups(Grouping, Store, Graph, Aggregates, Scoped, Solutions).
	evaluate_graph(minus(Left, Right), Store, Graph, Solutions) :-
		evaluate_graph(Left, Store, Graph, LeftSolutions),
		evaluate_graph(Right, Store, Graph, RightSolutions),
		minus_solutions(LeftSolutions, RightSolutions, Solutions).
	evaluate_graph(project(Variables, Algebra), Store, Graph, Solutions) :-
		evaluate_graph(Algebra, Store, Graph, Input),
		project_solutions(Input, Variables, Solutions).
	evaluate_graph(visible(Algebra), Store, Graph, Solutions) :-
		evaluate_graph(Algebra, Store, Graph, Input),
		visible_solutions(Input, Solutions).
	evaluate_graph(distinct(Algebra), Store, Graph, Solutions) :-
		evaluate_graph(Algebra, Store, Graph, Input),
		distinct_solutions(Input, Solutions).
	evaluate_graph(order(Conditions, Algebra), Store, Graph, Solutions) :-
		evaluate_graph(Algebra, Store, Graph, Input),
		order_solutions(Store, Graph, Input, Conditions, Solutions).
	evaluate_graph(slice(Offset, Limit, Algebra), Store, Graph, Solutions) :-
		integer(Offset),
		Offset >= 0,
		valid_limit(Limit),
		evaluate_graph(Algebra, Store, Graph, Input),
		drop_solutions(Offset, Input, Remaining),
		limit_solutions(Limit, Remaining, Solutions).

	valid_limit(none) :-
		!.
	valid_limit(Limit) :-
		integer(Limit),
		Limit >= 0.

	limit_solutions(none, Solutions, Solutions) :-
		!.
	limit_solutions(Limit, Input, Solutions) :-
		take_solutions(Limit, Input, Solutions).

	match_indexed_patterns(_, _, [], Solution, Solution).
	match_indexed_patterns(Store, Graph, Patterns, Input, Solution) :-
		Patterns = [_| _],
		findall(
			Cost-Pattern,
			(	member(Pattern, Patterns),
				pattern_cost(Store, Graph, Pattern, Input, Cost)
			),
			Costs
		),
		keysort(Costs, [_-Selected| _]),
		selectchk(Selected, Patterns, Remaining),
		match_patterns([Selected], Store, Graph, Input, Next),
		match_indexed_patterns(Store, Graph, Remaining, Next, Solution).

	pattern_cost(_, _, t(_, path(_), _), _, cost(1, 0)) :-
		!.
	pattern_cost(Store, Graph, t(Subject, Predicate, Object), Solution, cost(0, Estimate)) :-
		bound_pattern(Subject, Solution, BoundSubject),
		bound_pattern(Predicate, Solution, BoundPredicate),
		bound_pattern(Object, Solution, BoundObject),
		(	Graph == default ->
			Pattern = t(BoundSubject, BoundPredicate, BoundObject)
		;	Pattern = q(BoundSubject, BoundPredicate, BoundObject, Graph)
		),
		Store::estimate(Pattern, Estimate).

	match_patterns([], _, _, Solution, Solution).
	match_patterns([t(Subject, path(Path), Object)| Patterns], Store, Graph, Input, Solution) :-
		!,
		bound_pattern(Subject, Input, MatchSubject),
		bound_pattern(Object, Input, MatchObject),
		path_pair(Path, Store, Graph, Subject-MatchSubject, Object-MatchObject),
		match_term(Subject, MatchSubject, Input, SubjectSolution),
		match_term(Object, MatchObject, SubjectSolution, ObjectSolution),
		match_patterns(Patterns, Store, Graph, ObjectSolution, Solution).
	match_patterns([t(Subject, Predicate, Object)| Patterns], Store, Graph, Input, Solution) :-
		bound_pattern(Subject, Input, MatchSubject),
		bound_pattern(Predicate, Input, MatchPredicate),
		bound_pattern(Object, Input, MatchObject),
		match_graph(Store, Graph, MatchSubject, MatchPredicate, MatchObject),
		match_term(Subject, MatchSubject, Input, SubjectSolution),
		match_term(Predicate, MatchPredicate, SubjectSolution, PredicateSolution),
		match_term(Object, MatchObject, PredicateSolution, ObjectSolution),
		match_patterns(Patterns, Store, Graph, ObjectSolution, Solution).

	match_graph(Store, default, Subject, Predicate, Object) :-
		!,
		Store::match(t(Subject, Predicate, Object)).
	match_graph(Store, Graph, Subject, Predicate, Object) :-
		Store::match(q(Subject, Predicate, Object, Graph)).

	% Keep each endpoint pattern paired with its current binding. A variable
	% bound by a join still ranges over graph nodes for a zero-length match.
	path_pair(link(Predicate), Store, Graph, _-Subject, _-Object) :-
		match_graph(Store, Graph, Subject, Predicate, Object).
	path_pair(inverse(Path), Store, Graph, Subject, Object) :-
		path_pair(Path, Store, Graph, Object, Subject).
	path_pair(sequence(First, Second), Store, Graph, Subject, Object) :-
		path_pair(First, Store, Graph, Subject, var(_)-Intermediate),
		path_pair(Second, Store, Graph, var(_)-Intermediate, Object).
	path_pair(alternative(First, _), Store, Graph, Subject, Object) :-
		path_pair(First, Store, Graph, Subject, Object).
	path_pair(alternative(_, Second), Store, Graph, Subject, Object) :-
		path_pair(Second, Store, Graph, Subject, Object).
	path_pair(negated(Predicates), Store, Graph, _-Subject, _-Object) :-
		findall(
			Subject-Object,
			(	match_graph(Store, Graph, Subject, Predicate, Object),
				\+ member(Predicate, Predicates)
			),
			Pairs
		),
		sort(Pairs, DistinctPairs),
		member(Subject-Object, DistinctPairs).
	path_pair(optional(Path), Store, Graph, Subject, Object) :-
		path_start(Store, Graph, Path, Subject, Object, ForwardPath, Start, End),
		findall(
			Target,
			(	Target = Start
			;	path_step(ForwardPath, Store, Graph, Start, Target)
			),
			Targets
		),
		sort(Targets, DistinctTargets),
		member(End, DistinctTargets).
	path_pair(zero_or_more(Path), Store, Graph, Subject, Object) :-
		path_start(Store, Graph, Path, Subject, Object, ForwardPath, Start, End),
		path_closure(Store, Graph, ForwardPath, [Start], [], Targets),
		member(End, Targets).
	path_pair(one_or_more(Path), Store, Graph, Subject, Object) :-
		path_start(Store, Graph, Path, Subject, Object, ForwardPath, Start, End),
		findall(Next, path_step(ForwardPath, Store, Graph, Start, Next), Initial),
		path_closure(Store, Graph, ForwardPath, Initial, [], Targets),
		member(End, Targets).

	path_step(Path, Store, Graph, Start, Target) :-
		path_pair(Path, Store, Graph, Start-Start, var(_)-Target).

	path_start(Store, Graph, Path, SubjectPattern-Subject, ObjectPattern-Object, ForwardPath, Start, End) :-
		(	var(Subject), nonvar(Object) ->
			ForwardPath = inverse(Path),
			Start = Object,
			End = Subject
		;	ForwardPath = Path,
			Start = Subject,
			End = Object
		),
		(	var(Start) ->
			graph_node(Store, Graph, Start)
		;	SubjectPattern = var(_), ObjectPattern = var(_) ->
			once((
				match_graph(Store, Graph, Start, _, _)
			;	match_graph(Store, Graph, _, _, Start)
			))
		;	true
		).

	graph_node(Store, Graph, Node) :-
		findall(
			Candidate,
			(	match_graph(Store, Graph, Subject, _, Object),
				(Candidate = Subject; Candidate = Object)
			),
			Nodes
		),
		sort(Nodes, Distinct),
		member(Node, Distinct).

	path_closure(_, _, _, [], Visited, Visited).
	path_closure(Store, Graph, Path, [Node| Pending], Visited, Targets) :-
		(	member(Node, Visited) ->
			path_closure(Store, Graph, Path, Pending, Visited, Targets)
		;	findall(Next, path_step(Path, Store, Graph, Node, Next), Neighbors),
			append(Pending, Neighbors, Remaining),
			path_closure(Store, Graph, Path, Remaining, [Node| Visited], Targets)
		).

	bound_pattern(var(Name), Solution, Value) :-
		!,
		(	member(Name-Existing, Solution) ->
			Value = Existing
		;	true
		).
	bound_pattern(triple_term(Subject, Predicate, Object), Solution, Value) :-
		!,
		bound_pattern(Subject, Solution, BoundSubject),
		bound_pattern(Predicate, Solution, BoundPredicate),
		bound_pattern(Object, Solution, BoundObject),
		(	ground(triple_term(BoundSubject, BoundPredicate, BoundObject)) ->
			Value = triple_term(BoundSubject, BoundPredicate, BoundObject)
		;	true
		).
	bound_pattern(Term, _, Term).

	match_term(var(Name), Value, Input, Output) :-
		!,
		(	member(Name-Existing, Input) ->
			Existing == Value,
			Output = Input
		;	Output = [Name-Value| Input]
		).
	match_term(triple_term(Subject, Predicate, Object), triple_term(ActualSubject, ActualPredicate, ActualObject), Input, Output) :-
		!,
		match_term(Subject, ActualSubject, Input, SubjectSolution),
		match_term(Predicate, ActualPredicate, SubjectSolution, PredicateSolution),
		match_term(Object, ActualObject, PredicateSolution, Output).
	match_term(Term, Value, Solution, Solution) :-
		Term == Value.

	merge(Left, [], Left).
	merge(Left, [Name-Value| Right], Solution) :-
		match_term(var(Name), Value, Left, Extended),
		merge(Extended, Right, Solution).

	left_join_solutions([], _, []).
	left_join_solutions([Left| LeftSolutions], RightSolutions, Solutions) :-
		findall(Merged, (member(Right, RightSolutions), merge(Left, Right, Merged)), Matches),
		(	Matches == [] ->
			Joined = [Left]
		;	Joined = Matches
		),
		left_join_solutions(LeftSolutions, RightSolutions, Remaining),
		append(Joined, Remaining, Solutions).

	left_join_filtered([], _, _, _, _, []).
	left_join_filtered([Left| LeftSolutions], Store, Graph, RightSolutions, Expression, Solutions) :-
		findall(Merged, (member(Right, RightSolutions), merge(Left, Right, Merged)), Candidates),
		separate_bnode_scopes(Candidates, SeparateCandidates),
		findall(
			Scoped,
			(	member(Candidate, SeparateCandidates),
				ensure_bnode_scope(Store, Expression, Candidate, Scoped),
				test_expression(Store, Graph, Expression, Scoped, Truth),
				Truth == true
			),
			Matches
		),
		(	Matches == [] ->
			Joined = [Left]
		;	Joined = Matches
		),
		append(Joined, Remaining, Solutions),
		left_join_filtered(LeftSolutions, Store, Graph, RightSolutions, Expression, Remaining).

	% A scope inherited by several solutions must not be reused by later calls.
	separate_bnode_scopes(Solutions, Separated) :-
		findall(
			Scope-true,
			(	member(Solution, Solutions),
				member('$bnode_scope'(Scope)-true, Solution)
			),
			Scopes
		),
		keysort(Scopes, Sorted),
		repeated_bnode_scopes(Sorted, Repeated),
		(	Repeated == [] ->
			Separated = Solutions
		;	separate_solution_scopes(Solutions, Repeated, Separated)
		).

	repeated_bnode_scopes([], []).
	repeated_bnode_scopes([Scope-_| Scopes], Repeated) :-
		(	Scopes = [Next-_| Rest],
			Scope == Next ->
			Repeated = [Scope| Remaining],
			skip_bnode_scope(Rest, Scope, After),
			repeated_bnode_scopes(After, Remaining)
		;	repeated_bnode_scopes(Scopes, Repeated)
		).

	skip_bnode_scope(Scopes, Scope, Remaining) :-
		(	Scopes = [Next-_| Rest],
			Next == Scope ->
			skip_bnode_scope(Rest, Scope, Remaining)
		;	Remaining = Scopes
		).

	separate_solution_scopes([], _, []).
	separate_solution_scopes([Solution| Solutions], Repeated, [Separated| Rest]) :-
		remove_repeated_scopes(Solution, Repeated, Separated),
		separate_solution_scopes(Solutions, Repeated, Rest).

	remove_repeated_scopes([], _, []).
	remove_repeated_scopes([Name-Value| Bindings], Repeated, Separated) :-
		(	Name = '$bnode_scope'(Scope),
			member(Scope, Repeated) ->
			Separated = Rest
		;	Separated = [Name-Value| Rest]
		),
		remove_repeated_scopes(Bindings, Repeated, Rest).

	extend_solutions([], _, _, _, _, []).
	extend_solutions([Input| Inputs], Store, Graph, Name, Expression, [Output| Outputs]) :-
		ensure_bnode_scope(Store, Expression, Input, Scoped),
		(	\+ member(Name-_, Scoped),
			value_expression(Store, Graph, Expression, Scoped, Value) ->
			Output = [Name-Value| Scoped]
		;	Output = Scoped
		),
		extend_solutions(Inputs, Store, Graph, Name, Expression, Outputs).

	ensure_bnode_scope(_, _, Solution, Solution) :-
		member('$bnode_scope'(_)-true, Solution),
		!.
	ensure_bnode_scope(Store, Expression, Solution, Scoped) :-
		(	contains_bnode_function(Expression) ->
			Store::bnodes(Used),
			fresh_bnode_scope(Used, Scope),
			Scoped = ['$bnode_scope'(Scope)-true| Solution]
		;	Scoped = Solution
		).

	contains_bnode_function(function(bnode, Arguments)) :-
		(	Arguments == []
		;	Arguments = [_]
		),
		!.
	contains_bnode_function(Term) :-
		compound(Term),
		Term =.. [_| Arguments],
		member(Argument, Arguments),
		contains_bnode_function(Argument),
		!.

	fresh_bnode_scope(Used, Scope) :-
		uuid_v4(Candidate),
		atom_concat('sparql-bnode-', Candidate, Prefix0),
		atom_concat(Prefix0, '-', Prefix),
		(	member(bnode(Label), Used),
			atom_concat(Prefix, _, Label) ->
			fresh_bnode_scope(Used, Scope)
		;	Scope = Candidate
		).

	value_expression(Store, Graph, boolean_expression(Expression), Solution, literal(Text, 'http://www.w3.org/2001/XMLSchema#boolean')) :-
		!,
		test_expression(Store, Graph, Expression, Solution, Truth),
		Truth \== error,
		atom_codes(Truth, Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).
	value_expression(Store, Graph, Expression, Solution, Value) :-
		ensure_bnode_scope(Store, Expression, Solution, Scoped),
		resolve_exists(Store, Graph, Expression, Scoped, Resolved),
		sparql_expressions(_Representation_)::value(Resolved, Scoped, Value).

	test_expression(Store, Graph, exists(Algebra), Solution, Truth) :-
		!,
		substitute(Algebra, Solution, Substituted),
		evaluate_graph(Substituted, Store, Graph, Results),
		(	Results == [] ->
			Truth = false
		;	Truth = true
		).
	test_expression(Store, Graph, exists_12(Algebra), Solution, Truth) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated),
		evaluate_graph(Correlated, Store, Graph, Results),
		(	Results == [] ->
			Truth = false
		;	Truth = true
		).
	test_expression(Store, Graph, not(Expression), Solution, Truth) :-
		!,
		test_expression(Store, Graph, Expression, Solution, Inner),
		sparql_expressions(_Representation_)::test(not(boolean(Inner)), [], Truth).
	test_expression(Store, Graph, and(Left, Right), Solution, Truth) :-
		!,
		test_expression(Store, Graph, Left, Solution, LeftTruth),
		test_expression(Store, Graph, Right, Solution, RightTruth),
		sparql_expressions(_Representation_)::test(and(boolean(LeftTruth), boolean(RightTruth)), [], Truth).
	test_expression(Store, Graph, or(Left, Right), Solution, Truth) :-
		!,
		test_expression(Store, Graph, Left, Solution, LeftTruth),
		test_expression(Store, Graph, Right, Solution, RightTruth),
		sparql_expressions(_Representation_)::test(or(boolean(LeftTruth), boolean(RightTruth)), [], Truth).
	test_expression(Store, Graph, Expression, Solution, Truth) :-
		resolve_exists(Store, Graph, Expression, Solution, Resolved),
		sparql_expressions(_Representation_)::test(Resolved, Solution, Truth).

	resolve_exists(Store, Graph, exists(Algebra), Solution, boolean(Truth)) :-
		!,
		test_expression(Store, Graph, exists(Algebra), Solution, Truth).
	resolve_exists(Store, Graph, exists_12(Algebra), Solution, boolean(Truth)) :-
		!,
		test_expression(Store, Graph, exists_12(Algebra), Solution, Truth).
	resolve_exists(Store, Graph, function(if, [Condition, Then, Else]), Solution, Resolved) :-
		!,
		resolve_if(Store, Graph, effective, Condition, Then, Else, Solution, Resolved).
	resolve_exists(Store, Graph, function(if_12, [Condition, Then, Else]), Solution, Resolved) :-
		!,
		resolve_if(Store, Graph, effective_12, Condition, Then, Else, Solution, Resolved).
	resolve_exists(Store, Graph, function(coalesce, Arguments), Solution, Resolved) :-
		!,
		resolve_coalesce(Arguments, Store, Graph, Solution, Resolved).
	resolve_exists(Store, Graph, Term, Solution, Resolved) :-
		compound(Term),
		!,
		(	Term = order_sample_scope(Names, Expression) ->
			order_sample_scope(Names, Solution, Scoped),
			resolve_exists(Store, Graph, Expression, Scoped, Resolved)
		;	Term =.. [Functor| Arguments],
			resolve_exists_arguments(Store, Graph, Arguments, Solution, Replaced),
			Resolved =.. [Functor| Replaced]
		).
	resolve_exists(_, _, Term, _, Term).

	order_sample_scope([], Solution, Solution).
	order_sample_scope([Name| Names], Input, Solution) :-
		(	member('$order_sample'(Name)-Value, Input) ->
			Scoped = [Name-Value| Input]
		;	Scoped = Input
		),
		order_sample_scope(Names, Scoped, Solution).

	resolve_if(Store, Graph, Effective, Condition, Then, Else, Solution, Resolved) :-
		resolve_exists(Store, Graph, Condition, Solution, ResolvedCondition),
		BooleanExpression =.. [Effective, ResolvedCondition],
		sparql_expressions(_Representation_)::test(BooleanExpression, Solution, Truth),
		(	Truth == true ->
			resolve_exists(Store, Graph, Then, Solution, Resolved)
		;	Truth == false ->
			resolve_exists(Store, Graph, Else, Solution, Resolved)
		;	Resolved = function(coalesce, [])
		).

	resolve_coalesce([], _, _, _, function(coalesce, [])).
	resolve_coalesce([Argument| Arguments], Store, Graph, Solution, Resolved) :-
		resolve_exists(Store, Graph, Argument, Solution, Candidate),
		(	sparql_expressions(_Representation_)::value(term(Candidate), Solution, Value) ->
			Resolved = Value
		;	resolve_coalesce(Arguments, Store, Graph, Solution, Resolved)
		).

	resolve_exists_arguments(_, _, [], _, []).
	resolve_exists_arguments(Store, Graph, [Argument| Arguments], Solution, [Value| Values]) :-
		resolve_exists(Store, Graph, Argument, Solution, Value),
		resolve_exists_arguments(Store, Graph, Arguments, Solution, Values).

	% Each parsed group starts with an empty BGP, representing the context
	% solution in the SPARQL 1.2 translation of group graph patterns.
	correlate_algebra(bgp([]), Solution, table([Solution])) :-
		!.
	correlate_algebra(join(Left, Right), Solution, join(CorrelatedLeft, CorrelatedRight)) :-
		!,
		correlate_algebra(Left, Solution, CorrelatedLeft),
		correlate_algebra(Right, Solution, CorrelatedRight).
	correlate_algebra(union(Left, Right), Solution, union(CorrelatedLeft, CorrelatedRight)) :-
		!,
		correlate_algebra(Left, Solution, CorrelatedLeft),
		correlate_algebra(Right, Solution, CorrelatedRight).
	correlate_algebra(minus(Left, Right), Solution, minus(CorrelatedLeft, CorrelatedRight)) :-
		!,
		correlate_algebra(Left, Solution, CorrelatedLeft),
		correlate_algebra(Right, Solution, CorrelatedRight).
	correlate_algebra(left_join(Left, Right), Solution, left_join(CorrelatedLeft, CorrelatedRight)) :-
		!,
		correlate_algebra(Left, Solution, CorrelatedLeft),
		correlate_algebra(Right, Solution, CorrelatedRight).
	correlate_algebra(left_join(Left, Right, Expression), Solution, left_join(CorrelatedLeft, CorrelatedRight, Expression)) :-
		!,
		correlate_algebra(Left, Solution, CorrelatedLeft),
		correlate_algebra(Right, Solution, CorrelatedRight).
	correlate_algebra(graph(Graph, Algebra), Solution, graph(Graph, Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(graph_12(Graph, Algebra), Solution, graph_12(Graph, Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(filter(Expression, Algebra), Solution, filter(Expression, Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(extend(Name, Expression, Algebra), Solution, extend(Name, Expression, Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(aggregate(Grouping, Aggregates, Algebra), Solution, aggregate(Grouping, Aggregates, Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(project(Variables, Algebra), Solution, project(Variables, Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(visible(Algebra), Solution, visible(Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(distinct(Algebra), Solution, distinct(Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(order(Conditions, Algebra), Solution, order(Conditions, Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(slice(Offset, Limit, Algebra), Solution, slice(Offset, Limit, Correlated)) :-
		!,
		correlate_algebra(Algebra, Solution, Correlated).
	correlate_algebra(Algebra, _, Algebra).

	substitute(var(Name), Solution, Value) :-
		member(Name-Value, Solution),
		!.
	substitute(bound(Name), Solution, boolean(true)) :-
		member(Name-_, Solution),
		!.
	substitute(table(Variables, Rows), Solution, table(Variables, Compatible)) :-
		!,
		findall(Row, (member(Row, Rows), merge(Solution, Row, _)), Compatible).
	substitute(table(Rows), Solution, table(Compatible)) :-
		!,
		findall(Row, (member(Row, Rows), merge(Solution, Row, _)), Compatible).
	substitute(Term, Solution, Substituted) :-
		compound(Term),
		!,
		Term =.. [Functor| Arguments],
		substitute_arguments(Arguments, Solution, Replaced),
		Substituted =.. [Functor| Replaced].
	substitute(Term, _, Term).

	substitute_arguments([], _, []).
	substitute_arguments([Argument| Arguments], Solution, [Value| Values]) :-
		substitute(Argument, Solution, Value),
		substitute_arguments(Arguments, Solution, Values).

	minus_solutions([], _, []).
	minus_solutions([Left| LeftSolutions], RightSolutions, Solutions) :-
		(	member(Right, RightSolutions),
			shared_variable(Left, Right),
			merge(Left, Right, _) ->
			minus_solutions(LeftSolutions, RightSolutions, Solutions)
		;	Solutions = [Left| Remaining],
			minus_solutions(LeftSolutions, RightSolutions, Remaining)
		).

	shared_variable([Name-_| _], Right) :-
		atom(Name),
		member(Name-_, Right),
		!.
	shared_variable([_| Left], Right) :-
		shared_variable(Left, Right).

	project_solutions([], _, []).
	project_solutions([Input| Inputs], Variables, [Output| Outputs]) :-
		project_solution(Variables, Input, Output),
		project_solutions(Inputs, Variables, Outputs).

	visible_solutions([], []).
	visible_solutions([Input| Inputs], [Output| Outputs]) :-
		visible_solution(Input, Output),
		visible_solutions(Inputs, Outputs).

	visible_solution([], []).
	visible_solution([Name-Value| Bindings], Output) :-
		(	atom(Name) ->
			Output = [Name-Value| Remaining]
		;	Output = Remaining
		),
		visible_solution(Bindings, Remaining).

	% Aggregate expressions must share each input solution's BNODE scope.
	scope_aggregate_solutions(Solutions, Store, Aggregates, Scoped) :-
		(	contains_bnode_function(Aggregates) ->
			scope_aggregate_rows(Solutions, Store, Aggregates, Scoped)
		;	Scoped = Solutions
		).

	scope_aggregate_rows([], _, _, []).
	scope_aggregate_rows([Solution| Solutions], Store, Aggregates, [Scoped| Remaining]) :-
		ensure_bnode_scope(Store, Aggregates, Solution, Scoped),
		scope_aggregate_rows(Solutions, Store, Aggregates, Remaining).

	aggregate_groups(none, Store, Graph, Aggregates, Input, [Solution]) :-
		aggregate_bindings(Aggregates, Store, Graph, Input, [], Solution).
	aggregate_groups(group(Variables), Store, Graph, Aggregates, Input, Solutions) :-
		key_solutions(Input, group(Variables), 0, Keyed),
		group_sorted_by_key(Keyed, Groups),
		aggregate_key_groups(Groups, Store, Graph, Aggregates, Indexed),
		keysort(Indexed, Ordered),
		values(Ordered, Solutions).

	aggregate_key_groups([], _, _, _, []).
	aggregate_key_groups([Key-Group| Groups], Store, Graph, Aggregates, [Position-Solution| Solutions]) :-
		Group = [Position-_| _],
		values(Group, Rows),
		aggregate_bindings(Aggregates, Store, Graph, Rows, Key, Solution),
		aggregate_key_groups(Groups, Store, Graph, Aggregates, Solutions).

	aggregate_bindings([], _, _, _, Solution, Solution).
	aggregate_bindings([aggregate(Function, Name, Distinct, Argument)| Aggregates], Store, Graph, Rows, Input, Solution) :-
		(	aggregate_value(Store, Graph, Function, Argument, Distinct, Rows, Value) ->
			Output = [Name-Value| Input]
		;	Output = Input
		),
		aggregate_bindings(Aggregates, Store, Graph, Rows, Output, Solution).

	aggregate_value(Store, Graph, count, Argument, Distinct, Rows, Value) :-
		count_values(Store, Graph, Argument, Distinct, Rows, Count),
		integer_literal(Count, Value).
	aggregate_value(Store, Graph, group_concat, concat(Expression, Separator), Distinct, Rows, literal(Text, 'http://www.w3.org/2001/XMLSchema#string')) :-
		aggregate_input_values(Store, Graph, Expression, Rows, Terms),
		aggregate_distinct(Distinct, Terms, Values),
		concat_values(Values, Separator, Text).
	aggregate_value(Store, Graph, Function, term(Expression), Distinct, Rows, Value) :-
		Function \== count,
		aggregate_input_values(Store, Graph, Expression, Rows, Terms),
		aggregate_distinct(Distinct, Terms, Values),
		aggregate_terms(Function, Values, Value).

	aggregate_input_values(Store, Graph, Expression, Rows, Terms) :-
		findall(
			Term,
			(	member(Row, Rows),
				(	value_expression(Store, Graph, term(Expression), Row, Term) ->
					true
				;	Term = '$aggregate_error'
				)
			),
			Terms
		).

	aggregate_distinct(false, Values, Values).
	aggregate_distinct(true, Values, Distinct) :-
		remove_duplicates(Values, Distinct).

	aggregate_terms(sum, Values, Value) :-
		sum_values(Values, Value).
	aggregate_terms(avg, Values, Value) :-
		aggregate_bound_values(Values, Bound),
		(	Bound == [] ->
			integer_literal(0, Value)
		;	sum_values(Values, Sum),
			length(Bound, Count),
			integer_literal(Count, Divisor),
			sparql_expressions(_Representation_)::value(term(operation(divide, Sum, Divisor)), [], Value)
		).
	aggregate_terms(min, [First| Values], Value) :-
		\+ member('$aggregate_error', [First| Values]),
		extreme_value(Values, min, First, Value).
	aggregate_terms(max, Values, Value) :-
		aggregate_bound_values(Values, [First| Bound]),
		extreme_value(Bound, max, First, Value).
	aggregate_terms(sample, Values, Value) :-
		aggregate_bound_values(Values, [Value| _]).

	aggregate_bound_values([], []).
	aggregate_bound_values(['$aggregate_error'| Values], Bound) :-
		!,
		aggregate_bound_values(Values, Bound).
	aggregate_bound_values([Value| Values], [Value| Bound]) :-
		aggregate_bound_values(Values, Bound).

	concat_values([], _, Text) :-
		rdf_text(_Representation_)::from_codes([], Text).
	concat_values([First| Values], Separator, Text) :-
		rdf_text(_Representation_)::to_codes(Separator, SeparatorCodes),
		concat_codes(First, Values, SeparatorCodes, Codes),
		rdf_text(_Representation_)::from_codes(Codes, Text).

	concat_codes(Value, Values, Separator, Codes) :-
		concat_text(Value, Component),
		rdf_text(_Representation_)::to_codes(Component, ComponentCodes),
		append(ComponentCodes, Rest, Codes),
		concat_remaining(Values, Separator, Rest).

	concat_remaining([], _, []).
	concat_remaining([Value| Values], Separator, Codes) :-
		append(Separator, Rest, Codes),
		concat_codes(Value, Values, Separator, Rest).

	concat_text(literal(Text, 'http://www.w3.org/2001/XMLSchema#string'), Text).
	concat_text(lang_literal(Text, _), Text).
	concat_text(dir_lang_literal(Text, _, _), Text).

	sum_values([], Value) :-
		integer_literal(0, Value).
	sum_values([First| Values], Value) :-
		sum_values(Values, Remaining),
		sparql_expressions(_Representation_)::value(term(operation(add, First, Remaining)), [], Value).

	extreme_value([], _, Value, Value).
	extreme_value([Candidate| Values], Function, Current, Value) :-
		sparql_expressions(_Representation_)::compare_terms(Order, Candidate, Current),
		(	(Function == min, Order == (<); Function == max, Order == (>)) ->
			Next = Candidate
		;	Next = Current
		),
		extreme_value(Values, Function, Next, Value).

	integer_literal(Integer, literal(Lexical, 'http://www.w3.org/2001/XMLSchema#integer')) :-
		number_codes(Integer, Codes),
		rdf_text(_Representation_)::from_codes(Codes, Lexical).

	count_values(_, _, all, false, Rows, Count) :-
		length(Rows, Count).
	count_values(_, _, all, true, Rows, Count) :-
		visible_solutions(Rows, Visible),
		distinct_solutions(Visible, Distinct),
		length(Distinct, Count).
	count_values(Store, Graph, term(Expression), Distinct, Rows, Count) :-
		findall(
			Value,
			(	member(Row, Rows),
				value_expression(Store, Graph, term(Expression), Row, Value)
			),
			Values
		),
		count_distinct_values(Distinct, Values, Count).

	count_distinct_values(false, Values, Count) :-
		length(Values, Count).
	count_distinct_values(true, Values, Count) :-
		sort(Values, Distinct),
		length(Distinct, Count).

	project_solution(Variables, Input, Output) :-
		project_solution(Variables, Input, [], Output).

	project_solution([], _, _, []).
	project_solution([Name| Variables], Input, Seen, Output) :-
		(	\+ member(Name, Seen),
			member(Name-Value, Input) ->
			Output = [Name-Value| Remaining]
		;	Output = Remaining
		),
		project_solution(Variables, Input, [Name| Seen], Remaining).

	% Compare complete bindings independently of their order, keeping the
	% first occurrence and its original projection order in the result.
	distinct_solutions(Input, Solutions) :-
		key_solutions(Input, distinct, 0, Keyed),
		group_sorted_by_key(Keyed, Groups),
		findall(First, member(_-[First| _], Groups), Indexed),
		keysort(Indexed, Ordered),
		values(Ordered, Solutions).

	key_solutions([], _, _, []).
	key_solutions([Solution| Solutions], Mode, Position, [Key-(Position-Solution)| Keyed]) :-
		solution_key(Mode, Solution, Key),
		Next is Position + 1,
		key_solutions(Solutions, Mode, Next, Keyed).

	solution_key(distinct, Solution, Key) :-
		keysort(Solution, Key).
	solution_key(group(Variables), Solution, Key) :-
		project_solution(Variables, Solution, Key).

	order_solutions(Store, Graph, Solutions, Conditions, Ordered) :-
		order_keys(Solutions, Conditions, Store, Graph, Keyed),
		sort_keyed_solutions(Keyed, Sorted),
		values(Sorted, Ordered).

	order_keys([], _, _, _, []).
	order_keys([Solution| Solutions], Conditions, Store, Graph, [Keys-Solution| Keyed]) :-
		ensure_bnode_scope(Store, Conditions, Solution, Scoped),
		solution_keys(Conditions, Store, Graph, Scoped, Keys),
		order_keys(Solutions, Conditions, Store, Graph, Keyed).

	solution_keys([], _, _, _, []).
	solution_keys([Condition| Conditions], Store, Graph, Solution, [Key| Keys]) :-
		condition_key(Condition, Store, Graph, Solution, Key),
		solution_keys(Conditions, Store, Graph, Solution, Keys).

	condition_key(asc(Name), _, _, Solution, asc(Value)) :-
		variable_key(Name, Solution, Value).
	condition_key(desc(Name), _, _, Solution, desc(Value)) :-
		variable_key(Name, Solution, Value).
	condition_key(asc_expression(Expression), Store, Graph, Solution, asc(Value)) :-
		expression_key(Expression, Store, Graph, Solution, Value).
	condition_key(desc_expression(Expression), Store, Graph, Solution, desc(Value)) :-
		expression_key(Expression, Store, Graph, Solution, Value).

	variable_key(Name, Solution, Value) :-
		(	member(Name-Term, Solution) ->
			Value = bound(Term)
		;	Value = unbound
		).

	expression_key(Expression, Store, Graph, Solution, Value) :-
		(	value_expression(Store, Graph, Expression, Solution, Term) ->
			Value = bound(Term)
		;	Value = unbound
		).

	sort_keyed_solutions([], []).
	sort_keyed_solutions([First| Rest], Ordered) :-
		sort_nonempty_solutions(Rest, First, Ordered).

	sort_nonempty_solutions([], Solution, [Solution]).
	sort_nonempty_solutions([Second| Rest], First, Ordered) :-
		Solutions = [First, Second| Rest],
		length(Solutions, Length),
		Half is Length // 2,
		split_solutions(Half, Solutions, Left, Right),
		sort_keyed_solutions(Left, OrderedLeft),
		sort_keyed_solutions(Right, OrderedRight),
		merge_ordered(OrderedLeft, OrderedRight, Ordered).

	split_solutions(0, Solutions, [], Solutions) :-
		!.
	split_solutions(Count, [Solution| Solutions], [Solution| Left], Right) :-
		Next is Count - 1,
		split_solutions(Next, Solutions, Left, Right).

	merge_ordered([], Right, Right) :-
		!.
	merge_ordered(Left, [], Left) :-
		!.
	merge_ordered([LeftKeys-Left| LeftRest], [RightKeys-Right| RightRest], Ordered) :-
		keys_order(LeftKeys, RightKeys, Order),
		(	Order == (>) ->
			Ordered = [RightKeys-Right| Remaining],
			merge_ordered([LeftKeys-Left| LeftRest], RightRest, Remaining)
		;	Ordered = [LeftKeys-Left| Remaining],
			merge_ordered(LeftRest, [RightKeys-Right| RightRest], Remaining)
		).

	keys_order([], [], (=)).
	keys_order([Left| LeftKeys], [Right| RightKeys], Order) :-
		key_order(Left, Right, Current),
		(	Current == (=) ->
			keys_order(LeftKeys, RightKeys, Order)
		;	Order = Current
		).

	key_order(asc(Left), asc(Right), Order) :-
		key_value_order(Left, Right, Order).
	key_order(desc(Left), desc(Right), Order) :-
		key_value_order(Right, Left, Order).

	key_value_order(unbound, Right, Order) :-
		(	Right == unbound -> Order = (=); Order = (<) ).
	key_value_order(bound(Left), Right, Order) :-
		(	Right = bound(RightValue) ->
			sparql_expressions(_Representation_)::compare_terms(Order, Left, RightValue)
		;	Order = (>)
		).

	drop_solutions(0, Solutions, Solutions) :-
		!.
	drop_solutions(_, [], []) :-
		!.
	drop_solutions(Count, [_| Solutions], Remaining) :-
		Next is Count - 1,
		drop_solutions(Next, Solutions, Remaining).

	take_solutions(0, _, []) :-
		!.
	take_solutions(_, [], []) :-
		!.
	take_solutions(Count, [Solution| Solutions], [Solution| Remaining]) :-
		Next is Count - 1,
		take_solutions(Next, Solutions, Remaining).

:- end_object.


:- object(sparql_algebra,
	extends(sparql_algebra(atom))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'SPARQL algebra evaluation using atom literal lexical forms.'
	]).

:- end_object.
