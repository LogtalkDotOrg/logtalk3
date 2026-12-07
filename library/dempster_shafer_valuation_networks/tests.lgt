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
		comment is 'Unit tests for the "dempster_shafer_valuation_networks" library.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2, assertion/1
	]).

	:- uses(list, [
		memberchk/2
	]).

	cover(dempster_shafer_valuation).
	cover(dempster_shafer_join_tree).

	test(dempster_shafer_valuation_networks_valuation_network_protocols_loaded, deterministic) :-
		current_protocol(valuation_protocol),
		current_protocol(valuation_combination_protocol),
		current_protocol(join_tree_protocol).

	test(dempster_shafer_valuation_networks_valuation_protocol_conformance, deterministic) :-
		conforms_to_protocol(dempster_shafer_valuation, valuation_protocol),
		conforms_to_protocol(dempster_shafer_valuation, valuation_combination_protocol).

	test(dempster_shafer_valuation_networks_valuation_to_mass_function, deterministic(Specific =~= 0.7)) :-
		dempster_shafer_valuation::valuation_new(
			[x,y],
			[x-[a,b], y-[u,v]],
			[
				[x-[a], y-[u,v]]-0.7,
				[x-[a,b], y-[u,v]]-0.3
			],
			Valuation
		),
		dempster_shafer_valuation::valuation_to_mass_function(Valuation, MassFunction),
		dempster_shafer::mass(
			MassFunction,
			[assignment([x-a, y-u]), assignment([x-a, y-v])],
			Specific
		).

	test(dempster_shafer_valuation_networks_mass_function_to_valuation, deterministic(Specific =~= 0.7)) :-
		Frame = [
			assignment([x-a, y-u]),
			assignment([x-a, y-v]),
			assignment([x-b, y-u]),
			assignment([x-b, y-v])
		],
		dempster_shafer::simple_support(
			[assignment([x-a, y-u]), assignment([x-a, y-v])],
			0.7,
			Frame,
			MassFunction
		),
		dempster_shafer_valuation::mass_function_to_valuation(
			MassFunction,
			[x,y],
			[x-[a,b], y-[u,v]],
			Valuation
		),
		dempster_shafer_valuation::focal_constraints(Valuation, FocalConstraints),
		memberchk([x-[a], y-[u,v]]-Specific, FocalConstraints).

	test(dempster_shafer_valuation_networks_valuation_conjunctive_combine, deterministic(BMass =~= 0.48)) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a,b,c]], [[x-[a,b]]-0.6, [x-[a,b,c]]-0.4], V1),
		dempster_shafer_valuation::valuation_new([x], [x-[a,b,c]], [[x-[b,c]]-0.8, [x-[a,b,c]]-0.2], V2),
		dempster_shafer_valuation::combine(V1, V2, Combined),
		dempster_shafer_valuation::mass(Combined, [x-[b]], BMass).

	test(dempster_shafer_valuation_networks_valuation_total_conflict, deterministic(Conflict =~= 1.0)) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[a]]-1.0], V1),
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[b]]-1.0], V2),
		dempster_shafer_valuation::combine(V1, V2, Combined),
		dempster_shafer_valuation::mass(Combined, contradiction, Conflict).

	test(dempster_shafer_valuation_networks_valuation_marginalize, deterministic) :-
		dempster_shafer_valuation::valuation_new(
			[x,y],
			[x-[a,b], y-[u,v]],
			[
				[x-[a], y-[u]]-0.6,
				[x-[b], y-[v]]-0.4
			],
			Valuation
		),
		dempster_shafer_valuation::marginalize(Valuation, [x], Marginalized),
		dempster_shafer_valuation::mass(Marginalized, [x-[a]], A),
		dempster_shafer_valuation::mass(Marginalized, [x-[b]], B),
		assertion(A =~= 0.6),
		assertion(B =~= 0.4).

	test(dempster_shafer_valuation_networks_valuation_extend_and_marginalize, deterministic(Mass =~= 1.0)) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[a]]-1.0], Valuation),
		dempster_shafer_valuation::extend(
			Valuation,
			[x,y],
			Extended,
			[domains([x-[a,b], y-[u,v]])]
		),
		dempster_shafer_valuation::marginalize(Extended, [x], Marginalized),
		dempster_shafer_valuation::mass(Marginalized, [x-[a]], Mass).

	test(dempster_shafer_valuation_networks_valuation_combine_scopes, deterministic(Joint =~= 1.0)) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[a]]-1.0], V1),
		dempster_shafer_valuation::valuation_new([y], [y-[u,v]], [[y-[u]]-1.0], V2),
		dempster_shafer_valuation::combine(V1, V2, Combined),
		dempster_shafer_valuation::mass(Combined, [x-[a], y-[u]], Joint).

	test(dempster_shafer_valuation_networks_valuation_normalize, deterministic) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[a]]-0.6, [x-[a,b]]-0.4], V1),
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[b]]-0.8, [x-[a,b]]-0.2], V2),
		dempster_shafer_valuation::combine(V1, V2, Combined),
		dempster_shafer_valuation::normalize(Combined, Normalized),
		dempster_shafer_valuation::mass(Normalized, [x-[a]], A),
		dempster_shafer_valuation::mass(Normalized, [x-[b]], B),
		ExpectedA is 0.12 / 0.52,
		ExpectedB is 0.32 / 0.52,
		assertion(A =~= ExpectedA),
		assertion(B =~= ExpectedB).

	test(dempster_shafer_valuation_networks_valuation_normalize_total_conflict, error(domain_error(total_valuation_conflict, 0.0))) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[a]]-1.0], V1),
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[b]]-1.0], V2),
		dempster_shafer_valuation::combine(V1, V2, Combined),
		dempster_shafer_valuation::normalize(Combined, _Normalized).

	test(dempster_shafer_valuation_networks_valuation_empty_constraint_canonicalization, deterministic(Conflict =~= 1.0)) :-
		dempster_shafer_valuation::valuation_new(
			[x],
			[x-[a,b]],
			[[x-[]]-1.0],
			Valuation,
			[world(open)]
		),
		dempster_shafer_valuation::focal_constraints(Valuation, [contradiction-1.0]),
		dempster_shafer_valuation::mass(Valuation, contradiction, Conflict).

	test(dempster_shafer_valuation_networks_valuation_explicit_dempster_rule, error(domain_error(total_valuation_conflict, 0.0))) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[a]]-1.0], V1),
		dempster_shafer_valuation::valuation_new([x], [x-[a,b]], [[x-[b]]-1.0], V2),
		dempster_shafer_valuation::combine(V1, V2, _Combined, [final_rule(dempster_rule)]).

	test(dempster_shafer_valuation_networks_valuation_assignment_bound, error(domain_error(maximum_local_assignments, 4))) :-
		dempster_shafer_valuation::valuation_new(
			[x,y],
			[x-[a,b], y-[u,v]],
			[[x-[a,b], y-[u,v]]-1.0],
			Valuation
		),
		dempster_shafer_valuation::valuation_to_mass_function(Valuation, _MassFunction, [maximum_local_assignments(3)]).

	test(dempster_shafer_valuation_networks_join_tree_protocol_conformance, deterministic) :-
		conforms_to_protocol(dempster_shafer_join_tree, join_tree_protocol).

	test(dempster_shafer_valuation_networks_join_tree_chain_query, deterministic(A =~= DirectA)) :-
		dempster_shafer_valuation::valuation_new(
			[x,y],
			[x-[a,b], y-[u,v]],
			[[x-[a], y-[u]]-1.0],
			XY
		),
		dempster_shafer_valuation::valuation_new(
			[y,z],
			[y-[u,v], z-[i,j]],
			[[y-[u], z-[i]]-1.0],
			YZ
		),
		dempster_shafer_join_tree::new([XY, YZ], Tree),
		dempster_shafer_join_tree::calibrate(Tree, Calibrated),
		dempster_shafer_join_tree::query(Calibrated, [x], Marginal),
		dempster_shafer_valuation::combine(XY, YZ, Direct0),
		dempster_shafer_valuation::marginalize(Direct0, [x], Direct1),
		dempster_shafer_valuation::normalize(Direct1, Direct),
		dempster_shafer_valuation::mass(Marginal, [x-[a]], A),
		dempster_shafer_valuation::mass(Direct, [x-[a]], DirectA),
		dempster_shafer_join_tree::diagnostics(Calibrated, Diagnostics),
		memberchk(calibrated(true), Diagnostics),
		memberchk(message_count(2), Diagnostics).

	test(dempster_shafer_valuation_networks_valuation_unbound_world_option, error(domain_error(option, world(_)))) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a]], [[x-[a]]-1.0], _Valuation, [world(_)]).

	test(dempster_shafer_valuation_networks_valuation_unbound_final_rule_option, error(domain_error(option, final_rule(_)))) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a]], [[x-[a]]-1.0], Valuation),
		dempster_shafer_valuation::combine(Valuation, Valuation, _Combined, [final_rule(_)]).

	test(dempster_shafer_valuation_networks_join_tree_unbound_order_option, error(domain_error(option, elimination_order(_)))) :-
		dempster_shafer_valuation::valuation_new([x], [x-[a]], [[x-[a]]-1.0], Valuation),
		dempster_shafer_join_tree::new([Valuation], _Tree, [elimination_order(_)]).

	test(dempster_shafer_valuation_networks_join_tree_diamond, deterministic(Largest =< 3)) :-
		chain_domains([x,y,z,w], Domains),
		valuation_for_edge(x-y, Domains, XY),
		valuation_for_edge(y-z, Domains, YZ),
		valuation_for_edge(z-w, Domains, ZW),
		valuation_for_edge(w-x, Domains, WX),
		dempster_shafer_join_tree::new(
			[XY, YZ, ZW, WX], Tree, [maximum_clique_size(3)]
		),
		dempster_shafer_join_tree::valid_join_tree(Tree),
		dempster_shafer_join_tree::diagnostics(Tree, Diagnostics),
		memberchk(largest_clique_size(Largest), Diagnostics).

	test(dempster_shafer_valuation_networks_join_tree_chain_scale, deterministic(Mass =~= 1.0)) :-
		Variables = [
			x1,x2,x3,x4,x5,x6,x7,x8,x9,x10,
			x11,x12,x13,x14,x15,x16,x17,x18,x19,x20
		],
		chain_domains(Variables, Domains),
		chain_valuations(Variables, Domains, Valuations),
		dempster_shafer_join_tree::new(Valuations, Tree, [maximum_clique_size(2)]),
		dempster_shafer_join_tree::query(Tree, [x1], Marginal),
		dempster_shafer_valuation::mass(Marginal, [x1-[0]], Mass),
		dempster_shafer_join_tree::diagnostics(Tree, BuildDiagnostics),
		memberchk(largest_clique_size(2), BuildDiagnostics).

	% auxiliary predicates

	chain_domains([], []) :-
		!.
	chain_domains([Variable| Variables], [Variable-[0,1]| Domains]) :-
		!,
		chain_domains(Variables, Domains).

	valuation_for_edge(First-Second, Domains, Valuation) :-
		memberchk(First-_, Domains),
		memberchk(Second-_, Domains),
		dempster_shafer_valuation::valuation_new(
			[First,Second],
			[First-[0,1], Second-[0,1]],
			[[First-[0], Second-[0]]-1.0],
			Valuation
		).

	chain_valuations([_| []], _Domains, []) :-
		!.
	chain_valuations([First, Second| Variables], Domains, [Valuation| Valuations]) :-
		!,
		valuation_for_edge(First-Second, Domains, Valuation),
		chain_valuations([Second| Variables], Domains, Valuations).

:- end_object.
