%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Unit tests for the "dempster_shafer" library.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2, assertion/1
	]).

	:- uses(list, [
		length/2, memberchk/2
	]).

	:- uses(set, [
		powerset/2
	]).

	cover(dempster_shafer).
	cover(dempster_rule).
	cover(conjunctive_rule).
	cover(disjunctive_rule).
	cover(yager_rule).
	cover(dubois_prade_rule).
	cover(murphy_averaging).
	cover(pignistic_decision_rule).
	cover(plausibility_decision_rule).
	cover(hurwicz_decision_rule).
	cover(interval_dominance_decision_rule).
	cover(joussel_distance).
	cover(deng_rule).
	cover(zhang_rule).

	test(dempster_shafer_mass_function_protocol_conformance, deterministic) :-
		conforms_to_protocol(dempster_shafer, mass_function_protocol).

	test(dempster_shafer_combination_rule_protocol_conformance, deterministic) :-
		conforms_to_protocol(dempster_rule, combination_rule_protocol),
		conforms_to_protocol(conjunctive_rule, combination_rule_protocol).

	test(dempster_shafer_protocol_combine_all, deterministic) :-
		dempster_shafer::simple_support([a], 0.6, [a,b], M1),
		dempster_shafer::simple_support([b], 0.2, [a,b], M2),
		dempster_rule::combine_all([M1,M2], M),
		dempster_shafer::valid_mass_function(M).

	test(dempster_shafer_core_protocols_loaded, deterministic) :-
		current_protocol(evidence_distance_protocol),
		current_protocol(partial_decision_rule_protocol).
	test(dempster_shafer_ground_term_mass_protocol, deterministic) :-
		dempster_shafer::categorical(
			assignment([x-a]), [assignment([x-a]), assignment([x-b])], M
		),
		dempster_shafer::valid_mass_function(M).

	test(dempster_shafer_advanced_policy_protocols, deterministic) :-
		conforms_to_protocol(joussel_distance, evidence_distance_protocol),
		conforms_to_protocol(deng_rule, combination_rule_protocol),
		conforms_to_protocol(zhang_rule, combination_rule_protocol),
		conforms_to_protocol(
			interval_dominance_decision_rule, partial_decision_rule_protocol
		).

	test(dempster_shafer_simple_support_measures, deterministic) :-
		dempster_shafer::simple_support([a,b], 0.7, [a,b,c], M),
		dempster_shafer::belief([a], M, Belief),
		dempster_shafer::plausibility([a], M, Plausibility),
		dempster_shafer::interval([a,b], M, BeliefInterval-PlausibilityInterval),
		assertion(Belief =~= 0.0),
		assertion(Plausibility =~= 1.0),
		assertion(BeliefInterval =~= 0.7),
		assertion(PlausibilityInterval =~= 1.0).

	test(dempster_shafer_bayesian_accessor, deterministic) :-
		dempster_shafer::bayesian([a-0.25, b-0.75], M),
		dempster_shafer::frame(M, [a,b]),
		dempster_shafer::mass(M, [a], A),
		dempster_shafer::mass(M, [b], B),
		assertion(A =~= 0.25),
		assertion(B =~= 0.75).

	test(dempster_shafer_ground_compound_frame, deterministic(Mass =~= 1.0)) :-
		Frame = [
			assignment([x-a, y-b]),
			assignment([x-a, y-c])
		],
		dempster_shafer::bayesian([
			assignment([x-a, y-b])-0.4,
			assignment([x-a, y-c])-0.6
		], M),
		dempster_shafer::frame(M, Frame),
		dempster_shafer::categorical(
			assignment([x-a, y-c]), Frame, Categorical
		),
		dempster_rule::combine(M, Categorical, Combined),
		dempster_shafer::mass(
			Combined, [assignment([x-a, y-c])], Mass
		).

	test(dempster_shafer_nonground_frame_element, error(instantiation_error)) :-
		dempster_shafer::vacuous([assignment([x-_]), a], _M).

	test(dempster_shafer_vacuous_dempster_identity, deterministic) :-
		dempster_shafer::simple_support([a], 0.6, [a,b], M),
		dempster_shafer::vacuous([a,b], Vacuous),
		dempster_rule::combine(M, Vacuous, Combined),
		dempster_shafer::equivalent(M, Combined, []).

	test(dempster_shafer_dempster_conflict_case, deterministic) :-
		dempster_shafer::simple_support([a,b], 0.7, [a,b,c], M1),
		dempster_shafer::simple_support([b,c], 0.6, [a,b,c], M2),
		dempster_rule::conflict(M1, M2, Conflict),
		assertion(Conflict =~= 0.0),
		dempster_rule::combine(M1, M2, M),
		dempster_shafer::mass(M, [b], B),
		assertion(B =~= 0.42).

	test(dempster_shafer_zadeh_paradox, deterministic(B =~= 1.0)) :-
		dempster_shafer::new([a,b,c], [[a]-0.99, [b]-0.01], M1),
		dempster_shafer::new([a,b,c], [[c]-0.99, [b]-0.01], M2),
		dempster_rule::combine(M1, M2, M),
		dempster_shafer::mass(M, [b], B).

	test(dempster_shafer_conjunctive_total_mass, deterministic(Empty =~= 1.0)) :-
		dempster_shafer::categorical(a, [a,b], M1),
		dempster_shafer::categorical(b, [a,b], M2),
		conjunctive_rule::combine(M1, M2, M),
		dempster_shafer::world(M, open),
		dempster_shafer::mass(M, [], Empty).

	test(dempster_shafer_open_world_measures_ignore_conflict, deterministic) :-
		dempster_shafer::categorical(a, [a,b], M1),
		dempster_shafer::categorical(b, [a,b], M2),
		conjunctive_rule::combine(M1, M2, M),
		dempster_shafer::belief([a], M, Belief),
		dempster_shafer::plausibility([a], M, Plausibility),
		assertion(Belief =~= 0.0),
		assertion(Plausibility =~= 0.0).

	test(dempster_shafer_open_world_union_rules, deterministic) :-
		dempster_shafer::categorical(a, [a,b], M1),
		dempster_shafer::categorical(b, [a,b], M2),
		conjunctive_rule::combine(M1, M2, Open),
		disjunctive_rule::combine(Open, Open, Disjunctive),
		dubois_prade_rule::combine(Open, Open, DuboisPrade),
		dempster_shafer::world(Disjunctive, open),
		dempster_shafer::world(DuboisPrade, open),
		dempster_shafer::mass(Disjunctive, [], 1.0),
		dempster_shafer::mass(DuboisPrade, [], 1.0).

	test(dempster_shafer_alternative_rules_zadeh, deterministic) :-
		dempster_shafer::new([a,b,c], [[a]-0.99, [b]-0.01], M1),
		dempster_shafer::new([a,b,c], [[c]-0.99, [b]-0.01], M2),
		yager_rule::combine(M1, M2, Yager),
		dubois_prade_rule::combine(M1, M2, DuboisPrade),
		dempster_shafer::mass(Yager, [a,b,c], YagerFrame),
		dempster_shafer::mass(Yager, [b], YagerB),
		dempster_shafer::mass(DuboisPrade, [a,b], DuboisPradeAB),
		dempster_shafer::mass(DuboisPrade, [a,c], DuboisPradeAC),
		dempster_shafer::mass(DuboisPrade, [b,c], DuboisPradeBC),
		assertion(YagerFrame =~= 0.9999),
		assertion(YagerB =~= 0.0001),
		assertion(DuboisPradeAB =~= 0.0099),
		assertion(DuboisPradeAC =~= 0.9801),
		assertion(DuboisPradeBC =~= 0.0099).

	test(dempster_shafer_disjunctive_rule_reference, deterministic(AC =~= 1.0)) :-
		dempster_shafer::categorical(a, [a,b,c], M1),
		dempster_shafer::categorical(c, [a,b,c], M2),
		disjunctive_rule::combine(M1, M2, M),
		dempster_shafer::mass(M, [a,c], AC).

	test(dempster_shafer_murphy_averaging_reference, deterministic) :-
		dempster_shafer::categorical(a, [a,b,c], M1),
		dempster_shafer::categorical(c, [a,b,c], M2),
		murphy_averaging::combine(M1, M2, M),
		dempster_shafer::mass(M, [a], A),
		dempster_shafer::mass(M, [c], C),
		assertion(A =~= 0.5),
		assertion(C =~= 0.5).

	test(dempster_shafer_decision_rules, deterministic) :-
		dempster_shafer::new([a,b,c], [[a,b]-0.6, [a]-0.3, [c]-0.1], M),
		pignistic_decision_rule::decide(M, Pignistic, []),
		plausibility_decision_rule::decide(M, Plausibility, []),
		assertion(Pignistic == a),
		assertion(Plausibility == a).

	test(dempster_shafer_hurwicz_rule_endpoints, deterministic) :-
		dempster_shafer::new([a,b,c], [[a]-0.4, [b,c]-0.6], M),
		hurwicz_decision_rule::decide(M, Pessimistic, [optimism(0.0)]),
		hurwicz_decision_rule::decide(M, Optimistic, [optimism(1.0)]),
		assertion(Pessimistic == a),
		assertion(Optimistic == b).

	test(dempster_shafer_unbound_world_option, error(domain_error(option, world(_)))) :-
		dempster_shafer::vacuous([a,b], _MassFunction, [world(_)]).

	test(dempster_shafer_unbound_tie_break_option, error(domain_error(option, tie_break(_)))) :-
		dempster_shafer::vacuous([a,b], MassFunction),
		hurwicz_decision_rule::decide(
			MassFunction, _Hypothesis, [tie_break(_)]
		).

	test(dempster_shafer_interval_dominance_rule, deterministic(Nondominated == [a])) :-
		dempster_shafer::new([a,b,c], [[a]-0.8, [b,c]-0.2], M),
		interval_dominance_decision_rule::nondominated(M, Nondominated),
		dempster_shafer::interval_dominance(M, a, b).

	test(dempster_shafer_contextual_discount_full_frame, deterministic) :-
		dempster_shafer::simple_support([a], 0.8, [a,b], M),
		dempster_shafer::discount(M, 0.6, Ordinary),
		dempster_shafer::contextual_discount(M, [[a,b]-0.6], Contextual),
		dempster_shafer::equivalent(Ordinary, Contextual, []).

	test(dempster_shafer_contextual_discount_partition, deterministic) :-
		dempster_shafer::simple_support([a], 0.8, [a,b,c], M),
		dempster_shafer::contextual_discount(
			M, [[a,b]-0.5, [c]-1.0], Discounted
		),
		dempster_shafer::mass(Discounted, [a], A),
		dempster_shafer::mass(Discounted, [a,b], AB),
		dempster_shafer::mass(Discounted, [a,b,c], FrameMass),
		assertion(A =~= 0.4),
		assertion(AB =~= 0.4),
		assertion(FrameMass =~= 0.2).

	test(dempster_shafer_contextual_discount_overlap, error(domain_error(overlapping_context, [b]))) :-
		dempster_shafer::vacuous([a,b,c], M),
		dempster_shafer::contextual_discount(
			M, [[a,b]-0.5, [b,c]-0.5], _Discounted
		).

	test(dempster_shafer_contextual_discount_variable_entry, error(instantiation_error)) :-
		dempster_shafer::vacuous([a,b], M),
		Contexts = [_],
		dempster_shafer::contextual_discount(M, Contexts, _Discounted).

	test(dempster_shafer_contextual_discount_malformed_entry, error(type_error(pair, bad))) :-
		dempster_shafer::vacuous([a,b], M),
		dempster_shafer::contextual_discount(M, [bad], _Discounted).

	test(dempster_shafer_joussel_distance_reference, deterministic) :-
		dempster_shafer::categorical(a, [a,b], M1),
		dempster_shafer::categorical(b, [a,b], M2),
		joussel_distance::distance(M1, M1, Zero),
		joussel_distance::distance(M1, M2, One),
		assertion(Zero =~= 0.0),
		assertion(One =~= 1.0).

	test(dempster_shafer_deng_rule_zadeh, deterministic(B < 0.01)) :-
		dempster_shafer::new([a,b,c], [[a]-0.99, [b]-0.01], M1),
		dempster_shafer::new([a,b,c], [[c]-0.99, [b]-0.01], M2),
		deng_rule::combine(M1, M2, Combined),
		dempster_shafer::valid_mass_function(Combined),
		dempster_shafer::mass(Combined, [b], B).

	test(dempster_shafer_zhang_rule_zadeh, deterministic(B < 0.01)) :-
		dempster_shafer::new([a,b,c], [[a]-0.99, [b]-0.01], M1),
		dempster_shafer::new([a,b,c], [[c]-0.99, [b]-0.01], M2),
		zhang_rule::combine(M1, M2, Combined),
		dempster_shafer::valid_mass_function(Combined),
		dempster_shafer::mass(Combined, [b], B).

	test(dempster_shafer_weighted_rules_single_source, deterministic) :-
		dempster_shafer::simple_support([a], 0.7, [a,b], M),
		deng_rule::combine_all([M], Deng),
		zhang_rule::combine_all([M], Zhang),
		dempster_shafer::equivalent(M, Deng, []),
		dempster_shafer::equivalent(M, Zhang, []).

	test(dempster_shafer_weighted_rule_source_order, deterministic) :-
		dempster_shafer::categorical(a, [a,b,c], M1),
		dempster_shafer::categorical(c, [a,b,c], M2),
		dempster_shafer::simple_support([b], 0.4, [a,b,c], M3),
		deng_rule::combine_all([M1,M2,M3], Forward),
		deng_rule::combine_all([M3,M2,M1], Reverse),
		dempster_shafer::equivalent(Forward, Reverse, [tolerance(1.0e-9)]).

	test(dempster_shafer_deng_rule_zero_weight, deterministic) :-
		dempster_shafer::categorical(a, [a,b], A),
		dempster_shafer::categorical(b, [a,b], B),
		deng_rule::combine_all([A,B,B], Combined),
		dempster_shafer::valid_mass_function(Combined).

	test(dempster_shafer_zhang_rule_zero_information_weight, deterministic) :-
		dempster_shafer::categorical(a, [a,b], A),
		dempster_shafer::vacuous([a,b], V),
		zhang_rule::combine_all([A,V,V], Combined),
		dempster_shafer::valid_mass_function(Combined).

	test(dempster_shafer_plausibility_transform_reference, deterministic) :-
		dempster_shafer::new([a,b], [[a]-0.4, [a,b]-0.6], M),
		dempster_shafer::plausibility_transform(M, [a-A, b-B]),
		ExpectedA is 1.0 / 1.6,
		ExpectedB is 0.6 / 1.6,
		assertion(A =~= ExpectedA),
		assertion(B =~= ExpectedB).

	test(dempster_shafer_uncertainty_vacuous_frame, deterministic) :-
		dempster_shafer::vacuous([a,b,c,d], M),
		dempster_shafer::nonspecificity(M, Nonspecificity),
		dempster_shafer::total_uncertainty(M, Total),
		assertion(Nonspecificity =~= 2.0),
		assertion(Total =~= 4.0).

	test(dempster_shafer_frame_transforms, deterministic(ExtendedA =~= 0.4)) :-
		dempster_shafer::new([a,b], [[a]-0.4, [b]-0.6], M),
		dempster_shafer::vacuous_extension(M, [a,b,c], Extended),
		dempster_shafer::mass(Extended, [a], ExtendedA),
		dempster_shafer::marginalize(M, [a-x, b-y], Marginalized),
		dempster_shafer::frame(Marginalized, [x,y]).

	test(dempster_shafer_ground_term_marginalization, deterministic) :-
		Frame = [state(a, x), state(b, x)],
		dempster_shafer::categorical(state(a, x), Frame, M),
		dempster_shafer::marginalize(
			M, [state(a, x)-group(left), state(b, x)-group(right)], Projected
		),
		dempster_shafer::frame(Projected, [group(left), group(right)]),
		dempster_shafer::mass(Projected, [group(left)], 1.0).

	test(dempster_shafer_lattice_belief_table_and_inverse, deterministic) :-
		dempster_shafer::new(
			[a,b,c],
			[[a]-0.2, [a,b]-0.3, [a,b,c]-0.5],
			M
		),
		dempster_shafer::belief_table(M, BeliefTable),
		memberchk([]-EmptyBelief, BeliefTable),
		memberchk([a]-ABelief, BeliefTable),
		memberchk([a,b]-ABBelief, BeliefTable),
		memberchk([a,b,c]-FrameBelief, BeliefTable),
		assertion(EmptyBelief =~= 0.0),
		assertion(ABelief =~= 0.2),
		assertion(ABBelief =~= 0.5),
		assertion(FrameBelief =~= 1.0),
		dempster_shafer::mass_from_belief([a,b,c], BeliefTable, Recovered),
		dempster_shafer::equivalent(M, Recovered, []).

	test(dempster_shafer_lattice_commonality_table_and_inverse, deterministic) :-
		dempster_shafer::new(
			[a,b,c],
			[[a]-0.2, [a,b]-0.3, [a,b,c]-0.5],
			M
		),
		dempster_shafer::commonality_table(M, CommonalityTable),
		memberchk([]-EmptyCommonality, CommonalityTable),
		memberchk([a]-ACommonality, CommonalityTable),
		memberchk([b]-BCommonality, CommonalityTable),
		memberchk([a,b]-ABCommonality, CommonalityTable),
		memberchk([a,b,c]-FrameCommonality, CommonalityTable),
		assertion(EmptyCommonality =~= 1.0),
		assertion(ACommonality =~= 1.0),
		assertion(BCommonality =~= 0.8),
		assertion(ABCommonality =~= 0.8),
		assertion(FrameCommonality =~= 0.5),
		dempster_shafer::mass_from_commonality([a,b,c], CommonalityTable, Recovered),
		dempster_shafer::equivalent(M, Recovered, []).

	test(dempster_shafer_lattice_frame_bound, error(domain_error(lattice_bound, 4))) :-
		dempster_shafer::vacuous([a,b,c,d], M),
		dempster_shafer::belief_table(M, _Table, [maximum_frame_size(3)]).

	test(dempster_shafer_lattice_size_bound, error(domain_error(lattice_bound, 8))) :-
		dempster_shafer::vacuous([a,b,c], M),
		dempster_shafer::commonality_table(M, _Table, [maximum_lattice_size(7)]
		).

	test(dempster_shafer_open_world_lattice_rejected, error(domain_error(open_world_mass_function, open))) :-
		dempster_shafer::categorical(a, [a,b], M1),
		dempster_shafer::categorical(b, [a,b], M2),
		conjunctive_rule::combine(M1, M2, Open),
		dempster_shafer::belief_table(Open, _Table).

	test(dempster_shafer_lattice_matches_direct_queries, deterministic) :-
		dempster_shafer::new(
			[a,b,c,d],
			[[a]-0.1, [a,b]-0.2, [b,c]-0.2, [a,b,c,d]-0.5],
			M
		),
		dempster_shafer::belief_table(M, BeliefTable),
		dempster_shafer::commonality_table(M, CommonalityTable),
		powerset([a,b,c,d], Subsets),
		compare_belief_table(Subsets, M, BeliefTable),
		compare_commonality_table(Subsets, M, CommonalityTable).

	test(dempster_shafer_approximations, deterministic) :-
		dempster_shafer::new([a,b], [[a]-0.6, [a,b]-0.3, [b]-0.1], M),
		dempster_shafer::bayesian_approximation(M, Bayesian),
		dempster_shafer::focal_elements(Bayesian, BayesianFocalElements),
		BayesianFocalElements = [[a]-_, [b]-_],
		dempster_shafer::summarize(M, 2, Summary),
		dempster_shafer::focal_elements(Summary, SummaryFocalElements),
		length(SummaryFocalElements, 2).

	test(dempster_shafer_total_conflict_error, error(domain_error(dempster_total_conflict, 1.0))) :-
		dempster_shafer::categorical(a, [a,b], M1),
		dempster_shafer::categorical(b, [a,b], M2),
		dempster_rule::combine(M1, M2, _M).

	test(dempster_shafer_pignistic_transform, deterministic) :-
		dempster_shafer::new([a,b,c], [[a]-0.4, [a,b]-0.6], M),
		dempster_shafer::pignistic(M, Probabilities),
		memberchk(a-A, Probabilities),
		memberchk(b-B, Probabilities),
		memberchk(c-C, Probabilities),
		assertion(A =~= 0.7),
		assertion(B =~= 0.3),
		assertion(C =~= 0.0).

	test(dempster_shafer_discount_endpoints, deterministic(FrameMass =~= 1.0)) :-
		dempster_shafer::simple_support([a], 0.8, [a,b], M),
		dempster_shafer::discount(M, 1.0, Same),
		dempster_shafer::discount(M, 0.0, Vacuous),
		dempster_shafer::equivalent(M, Same, []),
		dempster_shafer::mass(Vacuous, [a,b], FrameMass).

	test(dempster_shafer_simple_support_zero, deterministic(FrameMass =~= 1.0)) :-
		dempster_shafer::simple_support([a], 0.0, [a,b], M),
		dempster_shafer::mass(M, [a,b], FrameMass).

	test(dempster_shafer_conditioning_reference, deterministic) :-
		dempster_shafer::new([a,b,c], [[a]-0.4, [a,b]-0.2, [c]-0.4], M),
		dempster_shafer::condition([a,b], M, Conditioned),
		dempster_shafer::mass(Conditioned, [a], A),
		dempster_shafer::mass(Conditioned, [a,b], AB),
		assertion(A =~= 0.6666666666666666),
		assertion(AB =~= 0.3333333333333333).

	test(dempster_shafer_conditioning_impossible, error(domain_error(zero_plausibility, [a]))) :-
		dempster_shafer::categorical(b, [a,b], M),
		dempster_shafer::condition([a], M, _Conditioned).

	test(dempster_shafer_belief_plausibility_complement, deterministic(abs(Belief + ComplementPlausibility - 1.0) =< 1.0e-9)) :-
		dempster_shafer::new([a,b,c], [[a]-0.2, [a,b]-0.3, [a,b,c]-0.5], M),
		dempster_shafer::belief([a], M, Belief),
		dempster_shafer::plausibility([b,c], M, ComplementPlausibility).

	test(dempster_shafer_malformed_mass_sum, error(domain_error(mass_sum, 0.8))) :-
		dempster_shafer::new([a,b], [[a]-0.2, [b]-0.6], _M).

	test(dempster_shafer_frame_duplicate, error(domain_error(duplicate_frame_element, a))) :-
		dempster_shafer::vacuous([a,a], _M).

	test(dempster_shafer_outside_frame_focal_set, error(domain_error(invalid_focal_set, c))) :-
		dempster_shafer::new([a,b], [[c]-1.0], _M).

	test(dempster_shafer_closed_world_empty_mass, error(domain_error(closed_world_empty_mass, []-1.0))) :-
		dempster_shafer::new([a,b], [[]-1.0], _M).

	test(dempster_shafer_combine_frame_mismatch, error(consistency_error(mass_function_frame, [a,b], [b,c]))) :-
		dempster_shafer::categorical(a, [a,b], M1),
		dempster_shafer::categorical(b, [b,c], M2),
		dempster_rule::combine(M1, M2, _M).

	test(dempster_shafer_combine_all_empty, error(domain_error(non_empty_list, []))) :-
		dempster_rule::combine_all([], _M).

	test(dempster_shafer_stored_tolerance_round_trip, deterministic(abs(A + B - 1.0) =< 1.0e-9)) :-
		dempster_shafer::new([a,b], [[a]-0.999, [b]-0.01], M, [tolerance(0.01)]),
		dempster_shafer::valid_mass_function(M),
		dempster_shafer::focal_elements(M, _FocalElements),
		dempster_shafer::pignistic(M, [a-A, b-B]).

	test(dempster_shafer_stored_tolerance_combination, deterministic) :-
		dempster_shafer::new([a,b], [[a]-0.999, [b]-0.01], M1, [tolerance(0.01)]),
		dempster_shafer::vacuous([a,b], M2, [tolerance(0.01)]),
		dempster_rule::combine(M1, M2, Combined),
		dempster_rule::combine_all([M1], Singleton),
		dempster_shafer::valid_mass_function(Singleton),
		dempster_shafer::valid_mass_function(Combined).

	% auxiliary predicates

	compare_belief_table([], _MassFunction, _Table).
	compare_belief_table([Subset| Subsets], MassFunction, Table) :-
		memberchk(Subset-TableValue, Table),
		dempster_shafer::belief(Subset, MassFunction, DirectValue),
		abs(TableValue - DirectValue) =< 1.0e-12,
		compare_belief_table(Subsets, MassFunction, Table).

	compare_commonality_table([], _MassFunction, _Table).
	compare_commonality_table([Subset| Subsets], MassFunction, Table) :-
		memberchk(Subset-TableValue, Table),
		dempster_shafer::commonality(Subset, MassFunction, DirectValue),
		abs(TableValue - DirectValue) =< 1.0e-12,
		compare_commonality_table(Subsets, MassFunction, Table).

:- end_object.
