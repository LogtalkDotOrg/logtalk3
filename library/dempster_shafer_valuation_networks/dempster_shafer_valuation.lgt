%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(dempster_shafer_valuation,
	implements((valuation_protocol, valuation_combination_protocol)),
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Opaque clique-local valuations using compact Cartesian product constraints.',
		see_also is [join_tree_protocol, dempster_shafer]
	]).

	:- uses(avltree, [
		as_list/2 as dictionary_as_list/2, insert/4 as dictionary_insert/4, lookup/3 as dictionary_lookup/3,
		new/1 as dictionary_new/1, update/4 as dictionary_update/4
	]).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2, reverse/2, valid/1 as is_list/1
	]).

	:- uses(set, [
		intersection/3, subset/2
	]).

	valuation_new(Scope, Domains, FocalConstraints, Valuation) :-
		valuation_new(Scope, Domains, FocalConstraints, Valuation, []).

	valuation_new(Scope0, Domains0, FocalConstraints0, Valuation, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(tolerance(Tolerance), Options),
		^^option(world(World), Options),
		canonical_scope(Scope0, Scope),
		canonical_domains(Domains0, Scope, Domains),
		canonical_focal_constraints(FocalConstraints0, Scope, Domains, World, Tolerance, FocalConstraints),
		Valuation = ds_valuation(Scope, Domains, FocalConstraints, Options).

	check_valuation(Valuation) :-
		(	Valuation = ds_valuation(_Scope, _Domains, _FocalConstraints, StoredOptions) ->
			check_valuation(Valuation, StoredOptions)
		;	check_valuation(Valuation, [])
		).

	check_valuation(Valuation, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(tolerance(Tolerance), Options),
		check_valuation_(Valuation, Tolerance).

	check_valuation_(ds_valuation(Scope0, Domains0, FocalConstraints0, StoredOptions), Tolerance) :-
		!,
		^^check_options(StoredOptions),
		^^merge_options(StoredOptions, Options),
		^^option(world(World), Options),
		canonical_scope(Scope0, Scope),
		Scope0 == Scope,
		canonical_domains(Domains0, Scope, Domains),
		Domains0 == Domains,
		canonical_focal_constraints(FocalConstraints0, Scope, Domains, World, Tolerance, FocalConstraints),
		FocalConstraints0 == FocalConstraints.
	check_valuation_(Valuation, _Tolerance) :-
		(	var(Valuation) ->
			instantiation_error
		;	domain_error(valuation, Valuation)
		).

	valid_valuation(Valuation) :-
		catch(check_valuation(Valuation), _Error, fail).

	valid_valuation(Valuation, Options) :-
		catch(check_valuation(Valuation, Options), _Error, fail).

	scope(Valuation, Scope) :-
		valuation_data(Valuation, Scope, _Domains, _FocalConstraints, _Options).

	domains(Valuation, Domains) :-
		valuation_data(Valuation, _Scope, Domains, _FocalConstraints, _Options).

	focal_constraints(Valuation, FocalConstraints) :-
		valuation_data(Valuation, _Scope, _Domains, FocalConstraints, _Options).

	mass(Valuation, Constraint0, Mass) :-
		valuation_data(Valuation, Scope, Domains, FocalConstraints, Options),
		^^option(world(World), Options),
		canonical_constraint(Constraint0, Scope, Domains, World, Constraint),
		(	constraint_lookup(Constraint, FocalConstraints, Mass0) ->
			Mass = Mass0
		;	Mass = 0.0
		).

	valuation_to_mass_function(Valuation, MassFunction) :-
		valuation_to_mass_function(Valuation, MassFunction, []).

	valuation_to_mass_function(Valuation, MassFunction, UserOptions) :-
		^^check_options(UserOptions),
		valuation_data(Valuation, Scope, Domains, FocalConstraints, StoredOptions),
		^^option(tolerance(StoredTolerance), StoredOptions),
		operation_tolerance(StoredTolerance, UserOptions, Tolerance),
		^^option(world(World), StoredOptions),
		^^merge_options([tolerance(Tolerance)| UserOptions], Options),
		^^option(maximum_local_assignments(Maximum), Options),
		check_assignment_bound(Domains, Maximum, AssignmentCount),
		assignment_frame(Scope, Domains, Frame),
		expand_focal_constraints(FocalConstraints, Scope, Domains, Expanded),
		length(Frame, AssignmentCount),
		dempster_shafer::new(Frame, Expanded, MassFunction, [tolerance(Tolerance), world(World)]).

	mass_function_to_valuation(MassFunction, Scope, Domains, Valuation) :-
		mass_function_to_valuation(MassFunction, Scope, Domains, Valuation, []).

	mass_function_to_valuation(MassFunction, Scope0, Domains0, Valuation, UserOptions) :-
		^^check_options(UserOptions),
		canonical_scope(Scope0, Scope),
		canonical_domains(Domains0, Scope, Domains),
		^^merge_options(UserOptions, Options),
		^^option(maximum_local_assignments(Maximum), Options),
		dempster_shafer::frame(MassFunction, Frame),
		dempster_shafer::world(MassFunction, World),
		check_assignment_bound(Domains, Maximum, _AssignmentCount),
		assignment_frame(Scope, Domains, ExpectedFrame),
		(	Frame == ExpectedFrame ->
			true
		;	domain_error(assignment_frame, Frame-ExpectedFrame)
		),
		dempster_shafer::focal_elements(MassFunction, FocalElements),
		compress_focal_elements(FocalElements, Scope, Domains, Compressed, World),
		dempster_shafer::options(MassFunction, MassOptions),
		^^option(tolerance(Tolerance), MassOptions),
		valuation_new(Scope, Domains, Compressed, Valuation, [tolerance(Tolerance), world(World)| UserOptions]).

	combine(Valuation1, Valuation2, Valuation) :-
		combine(Valuation1, Valuation2, Valuation, []).

	combine(Valuation1, Valuation2, Valuation, UserOptions) :-
		^^check_options(UserOptions),
		valuation_data(Valuation1, Scope1, Domains1, FocalConstraints1, Options1),
		valuation_data(Valuation2, Scope2, Domains2, FocalConstraints2, Options2),
		^^option(tolerance(Tolerance1), Options1),
		^^option(tolerance(Tolerance2), Options2),
		StoredTolerance is max(Tolerance1, Tolerance2),
		operation_tolerance(StoredTolerance, UserOptions, Tolerance),
		merge_scopes_and_domains(
			Scope1, Domains1, Scope2, Domains2, Scope, Domains
		),
		dictionary_new(Dictionary0),
		combine_focal_constraints(
			FocalConstraints1, Scope1, FocalConstraints2, Scope2, Scope, Domains,
			Dictionary0, Dictionary
		),
		dictionary_as_list(Dictionary, FocalConstraints),
		valuation_new(
			Scope, Domains, FocalConstraints, Valuation0,
			[tolerance(Tolerance), world(open)| UserOptions]
		),
		(	^^option(final_rule(FinalRule), UserOptions) ->
			(	FinalRule == conjunctive_rule ->
				Valuation = Valuation0
			;	FinalRule == dempster_rule ->
				normalize(Valuation0, Valuation, [tolerance(Tolerance)])
			;	domain_error(final_rule, FinalRule)
			)
		;	Valuation = Valuation0
		).

	extend(Valuation, Scope, Extended) :-
		extend(Valuation, Scope, Extended, []).

	extend(Valuation, Scope0, Extended, UserOptions) :-
		valuation_data(Valuation, SourceScope, SourceDomains, FocalConstraints, Options),
		^^option(domains(TargetDomains), UserOptions, domains(SourceDomains)),
		canonical_scope(Scope0, TargetScope),
		canonical_domains(TargetDomains, TargetScope, CanonicalDomains),
		(	subset(SourceScope, TargetScope) ->
			true
		;	domain_error(frame_superset, TargetScope)
		),
		extend_focal_constraints(FocalConstraints, SourceScope, TargetScope, CanonicalDomains, ExtendedFocalConstraints),
		^^option(tolerance(Tolerance), Options),
		^^option(world(World), Options),
		valuation_new(TargetScope, CanonicalDomains, ExtendedFocalConstraints, Extended, [tolerance(Tolerance), world(World)| UserOptions]).

	marginalize(Valuation, Scope, Marginalized) :-
		marginalize(Valuation, Scope, Marginalized, []).

	marginalize(Valuation, Scope0, Marginalized, UserOptions) :-
		valuation_data(Valuation, SourceScope, Domains0, FocalConstraints, Options),
		canonical_scope(Scope0, TargetScope),
		(	subset(TargetScope, SourceScope) ->
			true
		;	domain_error(valuation_scope, TargetScope)
		),
		restrict_domains(Domains0, TargetScope, Domains),
		dictionary_new(Dictionary0),
		project_focal_constraints(
			FocalConstraints, TargetScope, Dictionary0, Dictionary
		),
		dictionary_as_list(Dictionary, Projected),
		^^option(tolerance(Tolerance), Options),
		^^option(world(World), Options),
		valuation_new(TargetScope, Domains, Projected, Marginalized, [tolerance(Tolerance), world(World)| UserOptions]).

	normalize(Valuation, Normalized) :-
		normalize(Valuation, Normalized, []).

	normalize(Valuation, Normalized, UserOptions) :-
		valuation_data(Valuation, Scope, Domains, FocalConstraints, StoredOptions),
		^^option(tolerance(StoredTolerance), StoredOptions),
		operation_tolerance(StoredTolerance, UserOptions, Tolerance),
		nonconflicting_valuation_constraints(FocalConstraints, 0.0, Tolerance, Kept, _Total),
		valuation_new(Scope, Domains, Kept, Normalized, [tolerance(Tolerance), world(closed)| UserOptions]).

	nonconflicting_valuation_constraints([], Total, Tolerance, [], Total) :-
		(	Total > Tolerance ->
			true
		;	domain_error(total_valuation_conflict, Total)
		).
	nonconflicting_valuation_constraints([contradiction-_| FocalConstraints], Total0, Tolerance, Kept, Total) :-
		!,
		nonconflicting_valuation_constraints(FocalConstraints, Total0, Tolerance, Kept, Total).
	nonconflicting_valuation_constraints([Constraint-Mass| FocalConstraints], Total0, Tolerance, Kept0, Total) :-
		Total1 is Total0 + Mass,
		nonconflicting_valuation_constraints(FocalConstraints, Total1, Tolerance, Kept1, Total),
		Normalized is Mass / Total,
		Kept0 = [Constraint-Normalized| Kept1].

	valuation_data(Valuation, Scope, Domains, FocalConstraints, Options) :-
		check_valuation(Valuation),
		Valuation = ds_valuation(Scope, Domains, FocalConstraints, Options0),
		^^merge_options(Options0, Options).

	canonical_scope(Scope0, Scope) :-
		(	var(Scope0) ->
			instantiation_error
		;	\+ is_list(Scope0) ->
			type_error(list, Scope0)
		;	Scope0 == [] ->
			domain_error(non_empty_list, Scope0)
		;	true
		),
		canonical_scope_elements(Scope0, []),
		sort(Scope0, Scope).

	canonical_scope_elements([], _Seen).
	canonical_scope_elements([Variable| Variables], Seen) :-
		(	atom(Variable) ->
			true
		;	var(Variable) ->
			instantiation_error
		;	type_error(atom, Variable)
		),
		(	memberchk(Variable, Seen) ->
			domain_error(duplicate_valuation, Variable)
		;	true
		),
		canonical_scope_elements(Variables, [Variable| Seen]).

	canonical_domains(Domains0, Scope, Domains) :-
		(	is_list(Domains0) ->
			true
		;	var(Domains0) ->
			instantiation_error
		;	type_error(list, Domains0)
		),
		length(Domains0, DomainCount),
		length(Scope, ScopeCount),
		(	DomainCount =:= ScopeCount ->
			true
		;	consistency_error(valuation_domains, ScopeCount, DomainCount)
		),
		canonical_domains_(Scope, Domains0, [], Canonical0),
		reverse(Canonical0, Domains).

	canonical_domains_([], Domains0, Canonical, Canonical) :-
		(	Domains0 == [] ->
			true
		;	domain_error(variable_domain, Domains0)
		).
	canonical_domains_([Variable| Variables], Domains0, Acc, Canonical) :-
		(	member(Variable-Values0, Domains0) ->
			true
		;	domain_error(variable_domain, Variable)
		),
		(	is_list(Values0), Values0 \== [] ->
			true
		;	var(Values0) ->
			instantiation_error
		;	domain_error(variable_domain, Variable-Values0)
		),
		canonical_ground_values(Values0, Variable, Values),
		delete_member(Domains0, Variable-Values0, Remaining),
		canonical_domains_(Variables, Remaining, [Variable-Values| Acc], Canonical).

	canonical_ground_values(Values0, Variable, Values) :-
		canonical_ground_values_(Values0, Variable, []),
		sort(Values0, Values),
		length(Values0, Count0),
		length(Values, Count),
		(	Count0 =:= Count ->
			true
		;	domain_error(duplicate_domain_value, Variable)
		).

	canonical_ground_values_([], _Variable, _Seen).
	canonical_ground_values_([Value| Values], Variable, Seen) :-
		(	ground(Value) ->
			true
		;	instantiation_error
		),
		(	memberchk(Value, Seen) ->
			domain_error(duplicate_domain_value, Variable)
		;	true
		),
		canonical_ground_values_(Values, Variable, [Value| Seen]).

	delete_member([], _Pair, []).
	delete_member([Pair| Pairs], Pair, Pairs) :-
		!.
	delete_member([Other| Pairs], Pair, [Other| Remaining]) :-
		delete_member(Pairs, Pair, Remaining).

	canonical_focal_constraints(FocalConstraints0, Scope, Domains, World, Tolerance, FocalConstraints) :-
		(	is_list(FocalConstraints0),
			FocalConstraints0 \== [] ->
			true
		;	var(FocalConstraints0) ->
			instantiation_error
		;	domain_error(non_empty_list, FocalConstraints0)
		),
		canonical_focal_constraints_(FocalConstraints0, Scope, Domains, World, [], 0.0, Tolerance, Canonical0),
		keysort(Canonical0, FocalConstraints).

	canonical_focal_constraints_([], _Scope, _Domains, _World, _Seen, Total, Tolerance, []) :-
		(	abs(Total - 1.0) =< Tolerance ->
			true
		;	domain_error(mass_sum, Total)
		).
	canonical_focal_constraints_([Constraint0-Mass| FocalConstraints], Scope, Domains, World, Seen0, Total0, Tolerance, [Constraint-Mass| Canonical]) :-
		!,
		canonical_constraint(Constraint0, Scope, Domains, World, Constraint),
		(	member(Constraint, Seen0) ->
			domain_error(duplicate_focal_constraint, Constraint)
		;	true
		),
		(	number(Mass), 0.0 < Mass, Mass =< 1.0 ->
			true
		;	var(Mass) ->
			instantiation_error
		;	domain_error(mass, Mass)
		),
		Total1 is Total0 + Mass,
		canonical_focal_constraints_(FocalConstraints, Scope, Domains, World, [Constraint| Seen0], Total1, Tolerance, Canonical).
	canonical_focal_constraints_([Pair| _], _Scope, _Domains, _World, _Seen, _Total, _Tolerance, _Canonical) :-
		domain_error(focal_constraint, Pair).

	canonical_constraint(contradiction, _Scope, _Domains, open, contradiction) :-
		!.
	canonical_constraint(contradiction, _Scope, _Domains, closed, _Constraint) :-
		domain_error(closed_world_empty_mass, contradiction).
	canonical_constraint(Constraint0, Scope, Domains, World, Constraint) :-
		(	is_list(Constraint0) ->
			true
		;	var(Constraint0) ->
			instantiation_error
		;	type_error(list, Constraint0)
		),
		length(Constraint0, ConstraintCount),
		length(Scope, ScopeCount),
		(	ConstraintCount =:= ScopeCount ->
			true
		;	consistency_error(valuation_constraint, ScopeCount, ConstraintCount)
		),
		canonical_constraint_(Scope, Domains, Constraint0, World, [], Constraint0Reversed),
		keysort(Constraint0Reversed, Constraint0Canonical),
		(	memberchk(_Variable-[], Constraint0Canonical),
			World == open ->
			Constraint = contradiction
		;	Constraint = Constraint0Canonical
		).

	canonical_constraint_([], _Domains, Constraint, _World, Canonical, Canonical) :-
		(	Constraint == [] ->
			true
		;	domain_error(valuation_constraint, Constraint)
		).
	canonical_constraint_([Variable| Variables], Domains, Constraint0, World, Acc, Constraint) :-
		(	member(Variable-Allowed0, Constraint0) ->
			true
		;	domain_error(valuation_constraint, Variable)
		),
		memberchk(Variable-Domain, Domains),
		(	is_list(Allowed0) ->
			true
		;	var(Allowed0) ->
			instantiation_error
		;	type_error(list, Allowed0)
		),
		(	Allowed0 == [], World == closed ->
			domain_error(closed_world_empty_mass, Variable)
		;	true
		),
		canonical_ground_values(Allowed0, Variable, Allowed),
		(	subset(Allowed, Domain) ->
			true
		;	domain_error(allowed_values, Variable-Allowed)
		),
		delete_member(Constraint0, Variable-Allowed0, Remaining),
		canonical_constraint_(Variables, Domains, Remaining, World, [Variable-Allowed| Acc], Constraint).

	constraint_lookup(Constraint, [Constraint-Mass| _FocalConstraints], Mass) :-
		!.
	constraint_lookup(Constraint, [_| FocalConstraints], Mass) :-
		constraint_lookup(Constraint, FocalConstraints, Mass).

	operation_tolerance(StoredTolerance, UserOptions, Tolerance) :-
		^^check_options(UserOptions),
		(	^^option(tolerance(Explicit), UserOptions) ->
			Tolerance = Explicit
		;	Tolerance = StoredTolerance
		).

	check_assignment_bound(Domains, Maximum, Count) :-
		check_assignment_bound_(Domains, Maximum, 1, Count).

	check_assignment_bound_([], _Maximum, Count, Count).
	check_assignment_bound_([_-Values| Domains], Maximum, Count0, Count) :-
		length(Values, ValueCount),
		Count1 is Count0 * ValueCount,
		(	Count1 =< Maximum ->
			true
		;	domain_error(maximum_local_assignments, Count1)
		),
		check_assignment_bound_(Domains, Maximum, Count1, Count).

	assignment_frame(Scope, Domains, Frame) :-
		assignment_pairs(Scope, Domains, [], AssignmentPairs),
		map_assignments(AssignmentPairs, Frame0),
		sort(Frame0, Frame).

	assignment_pairs([], _Domains, Assignment, [Assignment]).
	assignment_pairs([Variable| Variables], Domains, Assignment0, Assignments) :-
		memberchk(Variable-Values, Domains),
		assignment_values(Values, Variable, Variables, Domains, Assignment0, Assignments).

	assignment_values([], _Variable, _Variables, _Domains, _Assignment0, []).
	assignment_values([Value| Values], Variable, Variables, Domains, Assignment0, Assignments) :-
		assignment_pairs(Variables, Domains, [Variable-Value| Assignment0], Current),
		assignment_values(Values, Variable, Variables, Domains, Assignment0, Rest),
		append(Current, Rest, Assignments).

	map_assignments([], []).
	map_assignments([Pairs| Assignments], [assignment(Sorted)| Frame]) :-
		keysort(Pairs, Sorted),
		map_assignments(Assignments, Frame).

	expand_focal_constraints([], _Scope, _Domains, []).
	expand_focal_constraints([contradiction-Mass| FocalConstraints], Scope, Domains, [[]-Mass| Expanded]) :-
		!,
		expand_focal_constraints(FocalConstraints, Scope, Domains, Expanded).
	expand_focal_constraints([Constraint-Mass| FocalConstraints], Scope, Domains, [Assignments-Mass| Expanded]) :-
		constraint_assignments(Constraint, Scope, Domains, Assignments),
		expand_focal_constraints(FocalConstraints, Scope, Domains, Expanded).

	constraint_assignments(Constraint, Scope, _Domains, Assignments) :-
		constraint_assignment_pairs(Scope, Constraint, [], Raw),
		map_assignments(Raw, Assignments0),
		sort(Assignments0, Assignments).

	constraint_assignment_pairs([], _Constraint, Assignment, [Assignment]).
	constraint_assignment_pairs([Variable| Variables], Constraint, Assignment0, Assignments) :-
		memberchk(Variable-Allowed, Constraint),
		constraint_values(Allowed, Variable, Variables, Constraint, Assignment0, Assignments).

	constraint_values([], _Variable, _Variables, _Constraint, _Assignment0, []).
	constraint_values([Value| Values], Variable, Variables, Constraint, Assignment0, Assignments) :-
		constraint_assignment_pairs(Variables, Constraint, [Variable-Value| Assignment0], Current),
		constraint_values(Values, Variable, Variables, Constraint, Assignment0, Rest),
		append(Current, Rest, Assignments).

	compress_focal_elements([], _Scope, _Domains, [], _World).
	compress_focal_elements([[]-Mass| FocalElements], Scope, Domains, [contradiction-Mass| Compressed], open) :-
		!,
		compress_focal_elements(FocalElements, Scope, Domains, Compressed, open).
	compress_focal_elements([FocalSet-Mass| FocalElements], Scope, Domains, [Constraint-Mass| Compressed], World) :-
		assignment_set_to_constraint(FocalSet, Scope, Constraint),
		constraint_assignments(Constraint, Scope, Domains, Assignments),
		(	Assignments == FocalSet ->
			true
		;	domain_error(non_product_focal_set, FocalSet)
		),
		compress_focal_elements(FocalElements, Scope, Domains, Compressed, World).

	assignment_set_to_constraint(FocalSet, Scope, Constraint) :-
		assignment_values_by_variable(Scope, FocalSet, Constraint0),
		keysort(Constraint0, Constraint).

	assignment_values_by_variable([], _FocalSet, []).
	assignment_values_by_variable([Variable| Variables], FocalSet, [Variable-Values| Constraint]) :-
		findall(
			Value,
			(member(assignment(Pairs), FocalSet), memberchk(Variable-Value, Pairs)),
			Values0
		),
		sort(Values0, Values),
		assignment_values_by_variable(Variables, FocalSet, Constraint).

	merge_scopes_and_domains(Scope1, Domains1, Scope2, Domains2, Scope, Domains) :-
		append(Scope1, Scope2, Scope0),
		sort(Scope0, Scope),
		merge_domains(Scope, Domains1, Domains2, Domains).

	merge_domains([], _Domains1, _Domains2, []).
	merge_domains([Variable| Variables], Domains1, Domains2, [Variable-Values| Domains]) :-
		(	memberchk(Variable-Values1, Domains1) ->
			true
		;	Values1 = []
		),
		(	memberchk(Variable-Values2, Domains2) ->
			true
		;	Values2 = []
		),
		(	Values1 == [], Values2 == [] ->
			domain_error(variable_domain, Variable)
		;	Values1 \== [], Values2 \== [], Values1 \== Values2 ->
			consistency_error(variable_domain, Values1, Values2)
		;	true
		),
		(	Values1 == [] ->
			Values = Values2
		;	Values = Values1
		),
		merge_domains(Variables, Domains1, Domains2, Domains).

	combine_focal_constraints([], _Scope1, _FocalConstraints2, _Scope2, _Scope, _Domains, Dictionary, Dictionary).
	combine_focal_constraints([Constraint1-Mass1| FocalConstraints1], Scope1, FocalConstraints2, Scope2, Scope, Domains, Dictionary0, Dictionary) :-
		combine_constraint_with(FocalConstraints2, Constraint1, Mass1, Scope1, Scope2, Scope, Domains, Dictionary0, Dictionary1),
		combine_focal_constraints(FocalConstraints1, Scope1, FocalConstraints2, Scope2,	Scope, Domains, Dictionary1, Dictionary).

	combine_constraint_with([], _Constraint1, _Mass1, _Scope1, _Scope2, _Scope, _Domains, Dictionary, Dictionary).
	combine_constraint_with([Constraint2-Mass2| FocalConstraints2], Constraint1, Mass1, Scope1, Scope2, Scope, Domains, Dictionary0, Dictionary) :-
		extend_constraint(Constraint1, Scope1, Scope, Domains, Extended1),
		extend_constraint(Constraint2, Scope2, Scope, Domains, Extended2),
		intersect_constraints(Extended1, Extended2, Intersection),
		Product is Mass1 * Mass2,
		accumulate_constraint(Intersection, Product, Dictionary0, Dictionary1),
		combine_constraint_with(FocalConstraints2, Constraint1, Mass1, Scope1, Scope2, Scope, Domains, Dictionary1, Dictionary).

	extend_constraint(contradiction, _SourceScope, _TargetScope, _Domains, contradiction) :-
		!.
	extend_constraint(Constraint, SourceScope, TargetScope, Domains, Extended) :-
		extend_constraint_(TargetScope, SourceScope, Constraint, Domains, [], Extended0),
		keysort(Extended0, Extended).

	extend_constraint_([], _SourceScope, _Constraint, _Domains, Extended, Extended).
	extend_constraint_([Variable| Variables], SourceScope, Constraint, Domains, Acc, Extended) :-
		(	member(Variable, SourceScope) ->
			memberchk(Variable-Allowed, Constraint)
		;	memberchk(Variable-Allowed, Domains)
		),
		extend_constraint_(Variables, SourceScope, Constraint, Domains, [Variable-Allowed| Acc], Extended).

	intersect_constraints(contradiction, _Constraint, contradiction) :-
		!.
	intersect_constraints(_Constraint, contradiction, contradiction) :-
		!.
	intersect_constraints(Constraint1, Constraint2, Intersection) :-
		intersect_constraints_(Constraint1, Constraint2, [], Intersection0),
		(	member(_-[], Intersection0) ->
			Intersection = contradiction
		;	keysort(Intersection0, Intersection)
		).

	intersect_constraints_([], [], Intersection, Intersection).
	intersect_constraints_([Variable-Allowed1| Constraint1], [Variable-Allowed2| Constraint2], Acc, Intersection) :-
		intersection(Allowed1, Allowed2, Allowed),
		intersect_constraints_(Constraint1, Constraint2, [Variable-Allowed| Acc], Intersection).

	accumulate_constraint(Constraint, Mass, Dictionary0, Dictionary) :-
		(	dictionary_lookup(Constraint, Previous, Dictionary0) ->
			Updated is Previous + Mass,
			dictionary_update(Dictionary0, Constraint, Updated, Dictionary)
		;	dictionary_insert(Dictionary0, Constraint, Mass, Dictionary)
		).

	extend_focal_constraints([], _SourceScope, _TargetScope, _Domains, []).
	extend_focal_constraints([contradiction-Mass| FocalConstraints], SourceScope, TargetScope, Domains, [contradiction-Mass| Extended]) :-
		extend_focal_constraints(FocalConstraints, SourceScope, TargetScope, Domains, Extended).
	extend_focal_constraints([Constraint-Mass| FocalConstraints], SourceScope, TargetScope, Domains, [ExtendedConstraint-Mass| Extended]) :-
		extend_constraint(Constraint, SourceScope, TargetScope, Domains, ExtendedConstraint),
		extend_focal_constraints(FocalConstraints, SourceScope, TargetScope, Domains, Extended).

	restrict_domains(Domains, [], []) :-
		!,
		(	Domains \== [] ->
			true
		;	true
		).
	restrict_domains(Domains, [Variable| Variables], [Variable-Values| Restricted]) :-
		memberchk(Variable-Values, Domains),
		restrict_domains(Domains, Variables, Restricted).

	project_focal_constraints([], _Scope, Dictionary, Dictionary).
	project_focal_constraints([Constraint-Mass| FocalConstraints], Scope, Dictionary0, Dictionary) :-
		(	Constraint == contradiction ->
			Projected = contradiction
		;	project_constraint(Constraint, Scope, Projected)
		),
		accumulate_constraint(Projected, Mass, Dictionary0, Dictionary1),
		project_focal_constraints(FocalConstraints, Scope, Dictionary1, Dictionary).

	project_constraint(_Constraint, [], contradiction) :-
		!.
	project_constraint(Constraint, Scope, Projected) :-
		project_constraint_(Scope, Constraint, [], Projected0),
		keysort(Projected0, Projected).

	project_constraint_([], _Constraint, Projected, Projected).
	project_constraint_([Variable| Variables], Constraint, Acc, Projected) :-
		memberchk(Variable-Allowed, Constraint),
		project_constraint_(Variables, Constraint, [Variable-Allowed| Acc], Projected).

	valid_option(tolerance(Tolerance)) :-
		number(Tolerance),
		Tolerance > 0.0.
	valid_option(world(World)) :-
		once((World == closed; World == open)).
	valid_option(maximum_local_assignments(Maximum)) :-
		integer(Maximum),
		Maximum > 0.
	valid_option(domains(Domains)) :-
		is_list(Domains).
	valid_option(final_rule(Rule)) :-
		Rule == dempster_rule.

	default_option(tolerance(1.0e-9)).
	default_option(world(closed)).
	default_option(maximum_local_assignments(65536)).
	default_option(final_rule(dempster_rule)).

:- end_object.
