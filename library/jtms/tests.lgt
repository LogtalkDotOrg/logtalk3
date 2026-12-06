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
		comment is 'Unit tests for the "jtms" library.'
	]).

	:- uses(jtms, [
		new/1, clear/2, create_node/4, create_assumption/4, create_contradiction/4,
		enable_assumption/3, enable_assumption/4, disable_assumption/3, disable_assumption/4,
		justify/6, justify/7, retract_justification/6, retract_justification/7,
		retract_justifications/3, retract_justifications/4, retract_node/3, retract_node/4,
		retract_nodes/3, retract_nodes/4, retract_batch/4, retract_batch/5,
		contradiction_assumptions/3, resolve_contradiction/4, resolve_contradictions/3,
		node/2, nodes/2, assumption/2,
		assumptions/2, contradiction/2, contradictions/2, justifications/2,
		status/3, in/2, out/2, support/3, why/3, valid/2, consistent/1
	]).

	:- uses(integer, [
		between/3
	]).

	:- uses(list, [
		append/3, length/2, member/2, memberchk/2, nth0/3, subtract/3
	]).

	cover(jtms).

	test(jtms_empty_state_01, deterministic([Nodes, Assumptions, Contradictions, Rules] == [[], [], [], []])) :-
		new(State),
		nodes(State, Nodes),
		assumptions(State, Assumptions),
		contradictions(State, Contradictions),
		justifications(State, Rules),
		consistent(State).

	test(jtms_creation_order_and_roles_01, deterministic([NodeList, AssumptionList, ContradictionList, AllNodes, Statuses] == [
		[node(0)-ordinary, node(1)-choice, node(2)-false],
		[node(1)], [node(2)], [node(0), node(1), node(2)], [out, out, out]
	])) :-
		new(State0),
		create_node(ordinary, State0, Ordinary, State1),
		create_assumption(choice, State1, Assumption, State2),
		create_contradiction(false, State2, Contradiction, State),
		nodes(State, NodeList),
		assumptions(State, AssumptionList),
		contradictions(State, ContradictionList),
		findall(Node, node(Node, State), AllNodes),
		findall(Status, (member(Node, AllNodes), status(Node, State, Status)), Statuses),
		assumption(Assumption, State),
		contradiction(Contradiction, State),
		\+ assumption(Ordinary, State).

	test(jtms_clear_01, deterministic([Nodes, Rules, Next] == [[], [], node(0)])) :-
		new(State0),
		create_node(old, State0, _, State1),
		justify(node(0), [], [], premise, State1, State2),
		clear(State2, State),
		nodes(State, Nodes),
		justifications(State, Rules),
		create_node(new, State, Next, _).

	test(jtms_unconditional_justification_01, deterministic([Status, CurrentSupport, Rules, Reasons] == [
		in,
		justification(node(0), [], [], axiom),
		[justification(node(0), [], [], axiom)],
		[justification(node(0), [], [], axiom)]
	])) :-
		new(State0),
		create_node(fact, State0, Fact, State1),
		justify(Fact, [], [], axiom, State1, State),
		status(Fact, State, Status),
		support(Fact, State, CurrentSupport),
		justifications(State, Rules),
		why(Fact, State, Reasons).

	test(jtms_positive_propagation_01, deterministic([First, Second, SecondSupport] == [
		in, in, justification(node(2), [node(1)], [], second_rule)
	])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		create_node(c, State2, C, State3),
		justify(B, [A], [], b_rule, State3, State4),
		justify(C, [B], [], second_rule, State4, State5),
		justify(A, [], [], premise, State5, State),
		status(B, State, First),
		status(C, State, Second),
		support(C, State, SecondSupport).

	test(jtms_out_list_justification_01, deterministic([PStatus, QStatus, IsValid] == [in, out, true])) :-
		new(State0),
		create_node(p, State0, P, State1),
		create_node(q, State1, Q, State2),
		justify(P, [], [Q], p_default, State2, State),
		status(P, State, PStatus),
		status(Q, State, QStatus),
		(	valid(justification(P, [], [Q], anything), State) ->
			IsValid = true
		;	IsValid = false
		).

	test(jtms_mixed_justification_01, deterministic([Status, IsValid] == [in, true])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(blocker, State1, Blocker, State2),
		create_node(h, State2, H, State3),
		justify(A, [], [], premise, State3, State4),
		justify(H, [A], [Blocker], guarded, State4, State),
		status(H, State, Status),
		valid(justification(H, [A], [Blocker], ignored), State),
		IsValid = true.

	test(jtms_assumption_enable_disable_01, deterministic([Initial, Enabled, Disabled, EnabledSupport, RestoredHead] == [
		out, in, out, assumption, in
	])) :-
		new(State0),
		create_assumption(choice, State0, Assumption, State1),
		create_node(head, State1, Head, State2),
		justify(Head, [Assumption], [], rule, State2, State3),
		status(Assumption, State3, Initial),
		enable_assumption(Assumption, State3, State4),
		status(Assumption, State4, Enabled),
		support(Assumption, State4, EnabledSupport),
		disable_assumption(Assumption, State4, State5),
		status(Assumption, State5, Disabled),
		out(Head, State5),
		enable_assumption(Assumption, State5, State),
		status(Head, State, RestoredHead).

	test(jtms_assumption_nonmonotonic_propagation_01, deterministic([DefaultBefore, Blocked, DefaultAfter, OldDefault] == [
		in, out, in, in
	])) :-
		new(State0),
		create_assumption(exception, State0, Exception, State1),
		create_node(bird_flies, State1, Flies, State2),
		justify(Flies, [], [Exception], default, State2, State3),
		status(Flies, State3, DefaultBefore),
		enable_assumption(Exception, State3, State4),
		status(Flies, State4, Blocked),
		disable_assumption(Exception, State4, State),
		status(Flies, State, DefaultAfter),
		status(Flies, State3, OldDefault).

	test(jtms_alternative_support_retraction_01, deterministic([Selected, Status, WhyCount] == [
		justification(node(0), [], [], second), in, 1
	])) :-
		new(State0),
		create_node(p, State0, P, State1),
		justify(P, [], [], first, State1, State2),
		justify(P, [], [], second, State2, State3),
		retract_justification(P, [], [], first, State3, State),
		support(P, State, Selected),
		status(P, State, Status),
		why(P, State, Why),
		length(Why, WhyCount).

	test(jtms_invalid_support_cascade_01, deterministic([AStatus, BStatus, CStatus, OldC] == [out, out, out, in])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		create_node(c, State2, C, State3),
		justify(A, [], [], a_rule, State3, State4),
		justify(B, [A], [], b_rule, State4, State5),
		justify(C, [B], [], c_rule, State5, State6),
		retract_justification(A, [], [], a_rule, State6, State),
		status(A, State, AStatus),
		status(B, State, BStatus),
		status(C, State, CStatus),
		status(C, State6, OldC).

	test(jtms_positive_cycle_unfounded_01, deterministic([AStatus, BStatus] == [out, out])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		justify(A, [B], [], a_from_b, State2, State3),
		justify(B, [A], [], b_from_a, State3, State),
		status(A, State, AStatus),
		status(B, State, BStatus).

	test(jtms_positive_cycle_grounded_and_retracted_01, deterministic([AStatus, BStatus, NewA, NewB] == [in, in, out, out])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		justify(A, [B], [], a_from_b, State2, State3),
		justify(B, [A], [], b_from_a, State3, State4),
		justify(A, [], [], seed, State4, State5),
		status(A, State5, AStatus),
		status(B, State5, BStatus),
		retract_justification(A, [], [], seed, State5, State),
		status(A, State, NewA),
		status(B, State, NewB).

	test(jtms_even_negative_cycle_01, deterministic([PStatus, QStatus] == [in, out])) :-
		new(State0),
		create_node(p, State0, P, State1),
		create_node(q, State1, Q, State2),
		justify(P, [], [Q], p_default, State2, State3),
		justify(Q, [], [P], q_default, State3, State),
		status(P, State, PStatus),
		status(Q, State, QStatus).

	test(jtms_odd_negative_cycle_rejected_01, deterministic) :-
		new(State0),
		create_node(p, State0, P, State1),
		\+ justify(P, [], [P], impossible, State1, _),
		\+ in(P, State1).

	test(jtms_dormant_odd_cycle_01, deterministic) :-
		new(State0),
		create_node(p, State0, P, State1),
		justify(P, [], [], premise, State1, State2),
		\+ jtms::justify(P, [], [P], odd, State2, _).

	test(jtms_self_support_after_blocker_01, deterministic([Before, After, Rebuilt] == [in, out, out])) :-
		new(State0),
		create_node(p, State0, P, State1),
		create_assumption(r, State1, R, State2),
		justify(P, [], [R], default, State2, State3),
		justify(P, [P], [], self, State3, State4),
		status(P, State4, Before),
		enable_assumption(R, State4, State5),
		status(P, State5, After),
		disable_assumption(R, State5, State6),
		enable_assumption(R, State6, State7),
		status(P, State7, Rebuilt).

	test(jtms_unfounded_set_after_blocker_01, deterministic([PStatus, AStatus, PSupport] == [out, out, none])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(p, State1, P, State2),
		create_node(q, State2, Q, State3),
		create_assumption(r, State3, R, State4),
		justify(P, [], [Q], default, State4, State5),
		justify(A, [P], [], a_from_p, State5, State6),
		justify(P, [A], [], p_from_a, State6, State7),
		justify(Q, [R], [], q_from_r, State7, State8),
		enable_assumption(R, State8, State),
		status(P, State, PStatus),
		status(A, State, AStatus),
		(	support(P, State, _) ->
			PSupport = some
		;	PSupport = none
		).

	test(jtms_unfounded_set_order_independence_01, deterministic([Early, Late] == [[out, out], [out, out]])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(p, State1, P, State2),
		create_node(q, State2, Q, State3),
		create_assumption(r, State3, R, State4),
		justify(Q, [R], [], q_from_r, State4, State5),
		enable_assumption(R, State5, State6),
		justify(P, [], [Q], default, State6, State7),
		justify(A, [P], [], a_from_p, State7, State8),
		justify(P, [A], [], p_from_a, State8, State9),
		status(P, State9, EarlyP),
		status(A, State9, EarlyA),
		Early = [EarlyP, EarlyA],
		justify(Q, [R], [], q_from_r, State5, State10),
		justify(P, [], [Q], default, State10, State11),
		justify(A, [P], [], a_from_p, State11, State12),
		justify(P, [A], [], p_from_a, State12, State13),
		enable_assumption(R, State13, State14),
		status(P, State14, LateP),
		status(A, State14, LateA),
		Late = [LateP, LateA].

	test(jtms_support_avoids_circular_justification_01, deterministic([Support, Assumptions] == [
		justification(node(0), [node(2)], [], from_x), [node(2)]
	])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		create_assumption(x, State2, X, State3),
		create_contradiction(bottom, State3, Bottom, State4),
		justify(A, [B], [], from_b, State4, State5),
		justify(B, [A], [], from_a, State5, State6),
		justify(A, [X], [], from_x, State6, State7),
		justify(Bottom, [A], [], conflict, State7, State8),
		enable_assumption(X, State8, State),
		support(A, State, Support),
		contradiction_assumptions(Bottom, State, Assumptions).

	test(jtms_resolution_through_positive_cycle_01, deterministic([XStatus, AStatus, Consistency] == [out, out, true])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		create_assumption(x, State2, X, State3),
		create_contradiction(bottom, State3, Bottom, State4),
		justify(A, [B], [], from_b, State4, State5),
		justify(B, [A], [], from_a, State5, State6),
		justify(A, [X], [], from_x, State6, State7),
		justify(Bottom, [A], [], conflict, State7, State8),
		enable_assumption(X, State8, State9, [auto_resolve(true)]),
		status(X, State9, XStatus),
		status(A, State9, AStatus),
		(	consistent(State9) ->
			Consistency = true
		;	Consistency = false
		).

	test(jtms_justify_instantiation_error_01, error(instantiation_error)) :-
		new(State0),
		justify(_, [], [], rule, State0, _).

	test(jtms_justify_instantiation_error_02, error(instantiation_error)) :-
		new(State0),
		create_node(a, State0, A, State1),
		justify(A, [node(_)], [], rule, State1, _).

	test(jtms_justify_instantiation_error_03, error(instantiation_error)) :-
		new(State0),
		create_node(a, State0, A, State1),
		justify(A, [], [A| _], rule, State1, _).

	test(jtms_justify_type_error_01, error(type_error(jtms_node, a))) :-
		new(State0),
		create_node(a, State0, A, State1),
		justify(A, [a], [], rule, State1, _).

	test(jtms_justify_type_error_02, error(type_error(list, node(0)))) :-
		new(State0),
		create_node(a, State0, A, State1),
		justify(A, node(0), [], rule, State1, _).

	test(jtms_assumption_argument_errors_01, error(instantiation_error)) :-
		new(State0),
		enable_assumption(_, State0, _).

	test(jtms_assumption_argument_errors_02, error(type_error(jtms_node, node(-1)))) :-
		new(State0),
		disable_assumption(node(-1), State0, _).

	test(jtms_retract_argument_errors_01, error(instantiation_error)) :-
		new(State0),
		retract_node(_, State0, _).

	test(jtms_retract_argument_errors_02, error(type_error(jtms_node, a))) :-
		new(State0),
		retract_nodes([a], State0, _).

	test(jtms_retract_argument_errors_03, error(type_error(jtms_justification, rule))) :-
		new(State0),
		retract_justifications([rule], State0, _, []).

	test(jtms_retract_argument_errors_04, error(instantiation_error)) :-
		new(State0),
		retract_batch([node(0)], _, State0, _, []).

	test(jtms_unknown_well_formed_nodes_still_fail_01, deterministic) :-
		new(State0),
		\+ justify(node(0), [], [], rule, State0, _),
		\+ enable_assumption(node(0), State0, _).

	test(jtms_randomized_operations_invariants_01, deterministic(Failures == [])) :-
		findall(
			Seed-Reason,
			(	between(1, 120, Seed),
				random_operations_failure(Seed, 14, Reason)
			),
			Failures
		).

	test(jtms_contradiction_01, deterministic([ConsistentBefore, ConsistentAfter, Restored] == [true, false, true])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_contradiction(false, State1, Bottom, State2),
		justify(Bottom, [A], [], conflict, State2, State3),
		(	consistent(State3) ->
			ConsistentBefore = true
		;	ConsistentBefore = false
		),
		justify(A, [], [], premise, State3, State4),
		(	consistent(State4) ->
			ConsistentAfter = true
		;	ConsistentAfter = false
		),
		in(Bottom, State4),
		retract_justification(A, [], [], premise, State4, State),
		(	consistent(State) ->
			Restored = true
		;	Restored = false
		).

	test(jtms_contradiction_assumptions_01, deterministic(Assumptions == [node(0), node(1)])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		create_node(head, State2, Head, State3),
		create_contradiction(false, State3, Bottom, State4),
		enable_assumption(A, State4, State5),
		enable_assumption(B, State5, State6),
		justify(Head, [A, B], [], conjunction, State6, State7),
		justify(Bottom, [Head], [], conflict, State7, State),
		contradiction_assumptions(Bottom, State, Assumptions).

	test(jtms_resolution_newest_enabled_01, deterministic([AStatus, BStatus, ContradictionStatus] == [in, out, out])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [A, B], [], conflict, State5, State6),
		resolve_contradiction(Bottom, State6, State, [resolution_policy(newest_enabled)]),
		status(A, State, AStatus),
		status(B, State, BStatus),
		status(Bottom, State, ContradictionStatus).

	test(jtms_resolution_oldest_enabled_01, deterministic([AStatus, BStatus] == [out, in])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [A, B], [], conflict, State5, State6),
		resolve_contradiction(Bottom, State6, State, [resolution_policy(oldest_enabled)]),
		status(A, State, AStatus),
		status(B, State, BStatus).

	test(jtms_resolution_id_policies_01, deterministic([LowA, LowB, HighA, HighB] == [out, in, in, out])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [A, B], [], conflict, State5, State6),
		resolve_contradiction(Bottom, State6, Low, [resolution_policy(lowest_id)]),
		resolve_contradiction(Bottom, State6, High, [resolution_policy(highest_id)]),
		status(A, Low, LowA),
		status(B, Low, LowB),
		status(A, High, HighA),
		status(B, High, HighB).

	test(jtms_resolution_multiple_contradiction_order_01, deterministic([
		AStatus, BStatus, FirstStatus, SecondStatus
	] == [out, in, out, in])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(first, State4, First, State5),
		create_contradiction(second, State5, Second, State6),
		justify(First, [A], [], first, State6, State7),
		justify(Second, [B], [], second, State7, State8),
		resolve_contradictions(
			State8,
			State,
			[resolution_limit(1), on_unresolved(ignore)]
		),
		status(A, State, AStatus),
		status(B, State, BStatus),
		status(First, State, FirstStatus),
		status(Second, State, SecondStatus).

	test(jtms_resolution_preferred_01, deterministic([AStatus, BStatus] == [out, in])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(B, State2, State3),
		enable_assumption(A, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [A, B], [], conflict, State5, State6),
		resolve_contradiction(Bottom, State6, State, [
			resolution_policy(preferred([node(99), A, B]))
		]),
		status(A, State, AStatus),
		status(B, State, BStatus).

	test(jtms_resolution_duplicate_options_01, deterministic([AStatus, BStatus] == [in, out])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [A, B], [], conflict, State5, State6),
		resolve_contradiction(
			Bottom,
			State6,
			State,
			[resolution_policy(newest_enabled), resolution_policy(oldest_enabled)]
		),
		status(A, State, AStatus),
		status(B, State, BStatus).

	test(jtms_resolution_reenable_order_01, deterministic([AStatus, BStatus] == [out, in])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		disable_assumption(A, State4, State5),
		enable_assumption(A, State5, State6),
		create_contradiction(false, State6, Bottom, State7),
		justify(Bottom, [A, B], [], conflict, State7, State8),
		resolve_contradiction(Bottom, State8, State, [resolution_policy(newest_enabled)]),
		status(A, State, AStatus),
		status(B, State, BStatus).

	test(jtms_resolution_reconstruction_enablement_order_01, deterministic([OriginalA, RebuiltA] == [out, out])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(B, State2, State3),
		enable_assumption(A, State3, OriginalEnabled),
		reconstruct_state(OriginalEnabled, RebuiltEnabled),
		create_contradiction(false, OriginalEnabled, OriginalBottom, OriginalState1),
		justify(OriginalBottom, [A, B], [], conflict, OriginalState1, OriginalState2),
		resolve_contradiction(
			OriginalBottom,
			OriginalState2,
			OriginalResolved,
			[resolution_policy(newest_enabled)]
		),
		create_contradiction(false, RebuiltEnabled, RebuiltBottom, RebuiltState1),
		justify(RebuiltBottom, [A, B], [], conflict, RebuiltState1, RebuiltState2),
		resolve_contradiction(
			RebuiltBottom,
			RebuiltState2,
			RebuiltResolved,
			[resolution_policy(newest_enabled)]
		),
		status(A, OriginalResolved, OriginalA),
		status(A, RebuiltResolved, RebuiltA).

	test(jtms_resolution_premise_only_fails_01, deterministic) :-
		new(State0),
		create_contradiction(false, State0, Bottom, State1),
		justify(Bottom, [], [], conflict, State1, State2),
		\+ resolve_contradiction(Bottom, State2, _, []).

	test(jtms_resolution_premise_only_ignore_01, deterministic((State == State2))) :-
		new(State0),
		create_contradiction(false, State0, Bottom, State1),
		justify(Bottom, [], [], conflict, State1, State2),
		resolve_contradiction(Bottom, State2, State, [on_unresolved(ignore)]).

	test(jtms_resolution_default_only_fails_01, deterministic) :-
		new(State0),
		create_assumption(blocker, State0, Blocker, State1),
		create_contradiction(false, State1, Bottom, State2),
		justify(Bottom, [], [Blocker], default_conflict, State2, State3),
		\+ resolve_contradiction(Bottom, State3, _, []),
		\+ in(Blocker, State3).

	test(jtms_resolution_disabled_assumption_derived_in_01, deterministic) :-
		new(State0),
		create_assumption(choice, State0, Assumption, State1),
		create_contradiction(false, State1, Bottom, State2),
		justify(Assumption, [], [], derived_assumption, State2, State3),
		justify(Bottom, [Assumption], [], conflict, State3, State4),
		\+ resolve_contradiction(Bottom, State4, _, []).

	test(jtms_resolution_repeated_alternatives_01, deterministic([AStatus, BStatus, ContradictionStatus] == [
		out, out, out
	])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		create_contradiction(false, State2, Bottom, State3),
		enable_assumption(A, State3, State4),
		enable_assumption(B, State4, State5),
		justify(Bottom, [A], [], first, State5, State6),
		justify(Bottom, [B], [], second, State6, State7),
		resolve_contradictions(State7, State, [resolution_limit(2)]),
		status(A, State, AStatus),
		status(B, State, BStatus),
		status(Bottom, State, ContradictionStatus).

	test(jtms_resolution_limit_fail_01, deterministic) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		create_contradiction(false, State2, Bottom, State3),
		enable_assumption(A, State3, State4),
		enable_assumption(B, State4, State5),
		justify(Bottom, [A], [], first, State5, State6),
		justify(Bottom, [B], [], second, State6, State7),
		\+ resolve_contradictions(State7, _, [resolution_limit(1)]).

	test(jtms_resolution_limit_ignore_01, deterministic([AStatus, BStatus, ContradictionStatus] == [
		out, in, in
	])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		create_contradiction(false, State2, Bottom, State3),
		enable_assumption(A, State3, State4),
		enable_assumption(B, State4, State5),
		justify(Bottom, [A], [], first, State5, State6),
		justify(Bottom, [B], [], second, State6, State7),
		resolve_contradictions(State7, State, [
			resolution_limit(1),
			on_unresolved(ignore)
		]),
		status(A, State, AStatus),
		status(B, State, BStatus),
		status(Bottom, State, ContradictionStatus).

	test(jtms_auto_resolution_justify_01, deterministic([AStatus, BStatus, Consistency] == [in, out, true])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [A, B], [], conflict, State5, State, [auto_resolve(true)]),
		status(A, State, AStatus),
		status(B, State, BStatus),
		(	consistent(State) ->
			Consistency = true
		;	Consistency = false
		).

	test(jtms_auto_resolution_enable_01, deterministic([AStatus, ContradictionStatus] == [out, out])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_contradiction(false, State1, Bottom, State2),
		justify(Bottom, [A], [], conflict, State2, State3),
		enable_assumption(A, State3, State, [auto_resolve(true)]),
		status(A, State, AStatus),
		status(Bottom, State, ContradictionStatus).

	test(jtms_auto_resolution_disable_01, deterministic([AStatus, BStatus, ContradictionStatus] == [out, out, out])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [B], [A], default_conflict, State5, State6),
		disable_assumption(A, State6, State, [auto_resolve(true)]),
		status(A, State, AStatus),
		status(B, State, BStatus),
		status(Bottom, State, ContradictionStatus).

	test(jtms_auto_resolution_retract_justification_01, deterministic([AStatus, BStatus, ContradictionStatus] == [out, out, out])) :-
		new(State0),
		create_node(blocker, State0, Blocker, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(B, State2, State3),
		create_contradiction(false, State3, Bottom, State4),
		justify(Blocker, [], [], blocker_fact, State4, State5),
		justify(Bottom, [B], [Blocker], default_conflict, State5, State6),
		retract_justification(Blocker, [], [], blocker_fact, State6, State, [auto_resolve(true)]),
		status(Blocker, State, AStatus),
		status(B, State, BStatus),
		status(Bottom, State, ContradictionStatus).

	test(jtms_auto_resolution_batch_retractions_01, deterministic([
		ResolvedRulesStatus, ResolvedNodeStatus, ResolvedNodesStatus, ResolvedBatchStatus
	] == [true, true, true, true])) :-
		new(State0),
		create_node(blocker, State0, Blocker, State1),
		justify(Blocker, [], [], fact, State1, State2),
		create_assumption(b, State2, B, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [B], [Blocker], conflict, State5, Base),
		retract_justifications(
			[justification(Blocker, [], [], fact)],
			Base,
			ResolvedRules,
			[auto_resolve(true)]
		),
		retract_batch(
			[],
			[justification(Blocker, [], [], fact)],
			Base,
			ResolvedBatch,
			[auto_resolve(true)]
		),
		new(NodeState0),
		create_node(a, NodeState0, A, NodeState1),
		justify(A, [], [], a_fact, NodeState1, NodeState2),
		create_node(blocker, NodeState2, NodeBlocker, NodeState3),
		justify(NodeBlocker, [A], [], blocking, NodeState3, NodeState4),
		create_assumption(b, NodeState4, NodeB, NodeState5),
		enable_assumption(NodeB, NodeState5, NodeState6),
		create_contradiction(false, NodeState6, NodeBottom, NodeState7),
		justify(NodeBottom, [NodeB], [NodeBlocker], node_conflict, NodeState7, NodeBase),
		retract_node(A, NodeBase, ResolvedNode, [auto_resolve(true)]),
		retract_nodes([A], NodeBase, ResolvedNodes, [auto_resolve(true)]),
		(	consistent(ResolvedRules) -> ResolvedRulesStatus = true; ResolvedRulesStatus = false ),
		(	consistent(ResolvedNode) -> ResolvedNodeStatus = true; ResolvedNodeStatus = false ),
		(	consistent(ResolvedNodes) -> ResolvedNodesStatus = true; ResolvedNodesStatus = false ),
		(	consistent(ResolvedBatch) -> ResolvedBatchStatus = true; ResolvedBatchStatus = false ),
		out(B, ResolvedRules),
		out(NodeB, ResolvedNode),
		out(NodeB, ResolvedNodes),
		out(B, ResolvedBatch).

	test(jtms_default_options_preserve_contradiction_01, deterministic([AStatus, BStatus, Consistency] == [in, in, false])) :-
		new(State0),
		create_assumption(a, State0, A, State1),
		create_assumption(b, State1, B, State2),
		enable_assumption(A, State2, State3),
		enable_assumption(B, State3, State4),
		create_contradiction(false, State4, Bottom, State5),
		justify(Bottom, [A, B], [], conflict, State5, State),
		status(A, State, AStatus),
		status(B, State, BStatus),
		(	consistent(State) ->
			Consistency = true
		;	Consistency = false
		).

	test(jtms_resolution_option_errors_01, error(domain_error(option, auto_resolve(maybe)))) :-
		new(State0),
		enable_assumption(node(0), State0, _, [auto_resolve(maybe)]).

	test(jtms_resolution_option_errors_02, error(domain_error(option, resolution_policy(preferred(a))))) :-
		new(State0),
		resolve_contradictions(State0, _, [resolution_policy(preferred(a))]).

	test(jtms_resolution_option_validation_does_not_bind_01, deterministic([
		Auto, Policy, Limit, Unresolved, Preferred
	] == [Auto, Policy, Limit, Unresolved, Preferred])) :-
		\+ jtms<<valid_option(auto_resolve(Auto)),
		\+ jtms<<valid_option(resolution_policy(Policy)),
		\+ jtms<<valid_option(resolution_limit(Limit)),
		\+ jtms<<valid_option(on_unresolved(Unresolved)),
		\+ jtms<<valid_option(resolution_policy(preferred([Preferred]))),
		var(Auto),
		var(Policy),
		var(Limit),
		var(Unresolved),
		var(Preferred).

	test(jtms_list_canonicalization_01, deterministic(Rules == [justification(node(2), [node(0)], [node(1)], canonical)])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		create_node(h, State2, H, State3),
		justify(H, [A, A], [B, B], canonical, State3, State4),
		justify(H, [A], [B], canonical, State4, State),
		justifications(State, Rules).

	test(jtms_overlapping_lists_fail_01, deterministic) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(h, State1, H, State2),
		\+ justify(H, [A], [A], invalid, State2, _).

	test(jtms_unknown_nodes_fail_01, deterministic) :-
		new(State0),
		create_node(h, State0, H, State1),
		\+ justify(H, [node(99)], [], unknown, State1, _),
		\+ enable_assumption(H, State1, _),
		\+ disable_assumption(node(99), State1, _).

	test(jtms_strict_info_identity_01, deterministic([Rules, SameState] == [
		[justification(node(1), [node(0)], [], info(Info))], true
	])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(h, State1, H, State2),
		justify(H, [A], [], info(Info), State2, State3),
		retract_justification(H, [A], [], info(_Other), State3, SameState1),
		SameState1 == State3,
		retract_justification(H, [A], [], info(Info), State3, State4),
		justify(H, [A], [], info(Info), State4, State),
		justifications(State, Rules),
		(	State == State3 ->
			SameState = true
		;	SameState = false
		).

	test(jtms_duplicate_after_aliasing_01, deterministic(Rules == [
		justification(node(0), [], [], premise)
	])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(h, State1, H, State2),
		justify(A, [], [], premise, State2, State3),
		justify(H, [A], [], info(Info1), State3, State4),
		justify(H, [A], [], info(Info2), State4, State5),
		Info1 = Info2,
		retract_justifications([justification(H, [A], [], info(Info1))], State5, State),
		justifications(State, Rules).

	test(jtms_retract_missing_01, deterministic([State, Rules, Status] == [State1, [], out])) :-
		new(State0),
		create_node(h, State0, H, State1),
		retract_justification(H, [], [], missing, State1, State2),
		retract_justifications([justification(node(99), [], [], missing)], State2, State),
		justifications(State, Rules),
		status(H, State, Status).

	test(jtms_retract_nodes_incident_01, deterministic([Nodes, Rules, Status] == [
		[node(0)-a, node(2)-k], [justification(node(0), [], [], premise)], out
	])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(h, State1, H, State2),
		create_node(k, State2, K, State3),
		justify(H, [A], [], incoming, State3, State4),
		justify(K, [H], [], outgoing, State4, State5),
		justify(A, [], [], premise, State5, State6),
		retract_node(H, State6, State),
		nodes(State, Nodes),
		justifications(State, Rules),
		status(K, State, Status).

	test(jtms_retract_assumption_preserves_id_01, deterministic([AssumptionList, Nodes, Next] == [
		[], [node(1)-head], node(2)
	])) :-
		new(State0),
		create_assumption(choice, State0, Assumption, State1),
		create_node(head, State1, Head, State2),
		enable_assumption(Assumption, State2, State3),
		justify(Head, [Assumption], [], supported, State3, State4),
		retract_nodes([Assumption, Assumption], State4, State),
		assumptions(State, AssumptionList),
		nodes(State, Nodes),
		\+ out(Assumption, State),
		out(Head, State),
		create_node(next, State, Next, _).

	test(jtms_retract_batch_01, deterministic([Nodes, Rules, Status, OldStatus] == [
		[node(1)-b, node(2)-head],
		[justification(node(1), [], [], b_premise), justification(node(2), [node(1)], [], retained)],
		in, in
	])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		create_node(head, State2, Head, State3),
		justify(A, [], [], a_premise, State3, State4),
		justify(B, [], [], b_premise, State4, State5),
		justify(Head, [A], [], removed, State5, State6),
		justify(Head, [B], [], retained, State6, State7),
		retract_batch(
			[A],
			[justification(Head, [A], [], removed)],
			State7,
			State
		),
		nodes(State, Nodes),
		justifications(State, Rules),
		status(Head, State, Status),
		status(Head, State7, OldStatus).

	test(jtms_retraction_reconstruction_01, deterministic(Snapshot == Expected)) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(b, State1, B, State2),
		create_node(head, State2, Head, State3),
		justify(A, [], [], a_rule, State3, State4),
		justify(B, [A], [], b_rule, State4, State5),
		justify(Head, [B], [], h_rule, State5, State6),
		justify(Head, [], [A], default, State6, State7),
		retract_justification(A, [], [], a_rule, State7, State),
		state_snapshot(State, Snapshot),
		\+ in(B, State),
		in(Head, State),
		new(Expected0),
		create_node(a, Expected0, A, Expected1),
		create_node(b, Expected1, B, Expected2),
		create_node(head, Expected2, Head, Expected3),
		justify(B, [A], [], b_rule, Expected3, Expected4),
		justify(Head, [B], [], h_rule, Expected4, Expected5),
		justify(Head, [], [A], default, Expected5, ExpectedState),
		state_snapshot(ExpectedState, Expected).

	test(jtms_old_state_persistence_01, deterministic([OldA, OldH, NewA, NewH] == [in, in, out, out])) :-
		new(State0),
		create_node(a, State0, A, State1),
		create_node(h, State1, H, State2),
		justify(A, [], [], premise, State2, State3),
		justify(H, [A], [], rule, State3, OldState),
		retract_justification(A, [], [], premise, OldState, NewState),
		status(A, OldState, OldA),
		status(H, OldState, OldH),
		status(A, NewState, NewA),
		status(H, NewState, NewH).

	test(jtms_support_order_01, deterministic(Support == justification(node(0), [], [], first))) :-
		new(State0),
		create_node(p, State0, P, State1),
		justify(P, [], [], first, State1, State2),
		justify(P, [], [], second, State2, State),
		support(P, State, Support).

	test(jtms_justification_order_01, deterministic([Rules, Why] == [Expected, Expected])) :-
		new(State0),
		create_node(p, State0, P, State1),
		justify(P, [], [], first, State1, State2),
		justify(P, [], [], second, State2, State),
		Expected = [justification(P, [], [], first), justification(P, [], [], second)],
		justifications(State, Rules),
		why(P, State, Why).

	quick_check(jtms_reconstructed_histories_01, edit_sequence(+list(byte,20)), [
		n(25), l(edit_sequence_labels),
		setup(reset_sequence_seed(Saved)), cleanup(fast_random::set_seed(Saved))
	]).

	% auxiliary predicates

	reset_sequence_seed(Saved) :-
		fast_random::get_seed(Saved),
		fast_random::reset_seed.

	edit_sequence_labels(_, ['JTMS reconstruction history']).

	edit_sequence(Sequence) :-
		verify_edit_history(Sequence).

	verify_edit_history(Bytes) :-
		new(State0),
		verify_edits(Bytes, State0, State0).

	verify_edits([], State, _) :-
		state_snapshot(State, _).
	verify_edits([Byte| Bytes], State0, Previous) :-
		Operation is Byte mod 7,
		apply_edit(Operation, Byte, State0, State1),
		state_snapshot(State1, Snapshot1),
		state_snapshot(Previous, _),
		reconstruct_state(State1, Rebuilt),
		state_snapshot(Rebuilt, Snapshot2),
		Snapshot1 == Snapshot2,
		verify_edits(Bytes, State1, Rebuilt).

	apply_edit(0, Byte, State0, State) :-
		(	Byte mod 3 =:= 0 ->
			create_contradiction(generated_contradiction, State0, _, State)
		;	create_node(generated, State0, _, State)
		).
	apply_edit(1, _, State0, State) :-
		create_assumption(generated_assumption, State0, _, State).
	apply_edit(2, Byte, State0, State) :-
		assumptions(State0, Assumptions),
		(	select_generated(Assumptions, Byte, Assumption) ->
			(	in(Assumption, State0) ->
				disable_assumption(Assumption, State0, State, [auto_resolve(true), on_unresolved(ignore)])
			;	(	enable_assumption(Assumption, State0, State1, [auto_resolve(true), on_unresolved(ignore)]) ->
					State = State1
				;	State = State0
				)
			)
		;	State = State0
		).
	apply_edit(3, Byte, State0, State) :-
		nodes(State0, Pairs),
		(	select_pair(Pairs, Byte, Head-_) ->
			Index is Byte div 7,
			select_pair(Pairs, Index, In-Node),
			Mode is Byte mod 3,
			(	Node == In ->
				justify(Head, [], [], generated(Byte), State0, State, [auto_resolve(true), on_unresolved(ignore)])
			;	Mode == 0 ->
				(	justify(Head, [In], [], generated(Byte), State0, State1, [auto_resolve(true), on_unresolved(ignore)]) ->
					State = State1
				;	State = State0
				)
			;	(	justify(Head, [], [In], generated(Byte), State0, State1, [auto_resolve(true), on_unresolved(ignore)]) ->
					State = State1
				;	State = State0
				)
			)
		;	State = State0
		).
	apply_edit(4, Byte, State0, State) :-
		justifications(State0, Rules),
		(	select_term(Rules, Byte, justification(Head, InNodes, OutNodes, Info)) ->
			retract_justification(
				Head, InNodes, OutNodes, Info, State0, State,
				[auto_resolve(true), on_unresolved(ignore)]
			)
		;	State = State0
		).
	apply_edit(5, Byte, State0, State) :-
		nodes(State0, Pairs),
		(	select_pair(Pairs, Byte, Node-_) ->
			retract_node(Node, State0, State, [auto_resolve(true), on_unresolved(ignore)])
		;	State = State0
		).
	apply_edit(6, Byte, State0, State) :-
		justifications(State0, Rules),
		(	select_term(Rules, Byte, Rule) ->
			retract_justifications(
				[Rule], State0, State,
				[auto_resolve(true), on_unresolved(ignore)]
			)
		;	State = State0
		).

	select_generated(Nodes, Byte, Node) :-
		length(Nodes, Length),
		Length > 0,
		Index is Byte mod Length,
		nth0(Index, Nodes, Node).

	select_pair(Pairs, Byte, Pair) :-
		length(Pairs, Length),
		Length > 0,
		Index is Byte mod Length,
		nth0(Index, Pairs, Pair).

	select_term(Terms, Byte, Term) :-
		length(Terms, Length),
		Length > 0,
		Index is Byte mod Length,
		nth0(Index, Terms, Term).

	reconstruct_state(State0, State) :-
		nodes(State0, Pairs),
		assumptions(State0, AssumptionNodes),
		contradictions(State0, ContradictionNodes),
		justifications(State0, Rules),
		new(Empty),
		reconstruct_nodes(Pairs, AssumptionNodes, ContradictionNodes, Empty, State1),
		ordered_enabled_assumptions(AssumptionNodes, State0, EnabledAssumptions),
		reconstruct_enables(EnabledAssumptions, State1, State2),
		reconstruct_rules(Rules, State2, State3),
		padding_nodes(Pairs, Padding),
		retract_nodes(Padding, State3, State).

	reconstruct_nodes([], _, _, State, State).
	reconstruct_nodes(Pairs, Assumptions, Contradictions, State0, State) :-
		maximum_node_id(Pairs, -1, Maximum),
		reconstruct_nodes(0, Maximum, Pairs, Assumptions, Contradictions, State0, State).

	reconstruct_nodes(Id, Maximum, _, _, _, State, State) :-
		Id > Maximum,
		!.
	reconstruct_nodes(Id, Maximum, Pairs, Assumptions, Contradictions, State0, State) :-
		Node = node(Id),
		(	member(Node-Datum, Pairs) ->
			(	member(Node, Assumptions) ->
				create_assumption(Datum, State0, Node, State1)
			;	(	member(Node, Contradictions) ->
					create_contradiction(Datum, State0, Node, State1)
				;	create_node(Datum, State0, Node, State1)
				)
			)
		;	create_node(padding, State0, Node, State1)
		),
		Next is Id + 1,
		reconstruct_nodes(Next, Maximum, Pairs, Assumptions, Contradictions, State1, State).

	maximum_node_id([], Maximum, Maximum).
	maximum_node_id([node(Id)-_| Pairs], Maximum0, Maximum) :-
		Maximum1 is max(Id, Maximum0),
		maximum_node_id(Pairs, Maximum1, Maximum).

	padding_nodes([], []) :-
		!.
	padding_nodes(Pairs, Padding) :-
		maximum_node_id(Pairs, -1, Maximum),
		findall(
			node(Id),
			(	between(0, Maximum, Id),
				\+ member(node(Id)-_, Pairs)
			),
			Padding
		).

	ordered_enabled_assumptions(Assumptions, State, Ordered) :-
		findall(
			Sequence-Assumption,
			(	member(Assumption, Assumptions),
				jtms<<assumption_enablement(Assumption, State, Sequence)
			),
			Pairs
		),
		keysort(Pairs, Sorted),
		sequence_values(Sorted, Ordered).

	sequence_values([], []).
	sequence_values([_-Value| Pairs], [Value| Values]) :-
		sequence_values(Pairs, Values).

	reconstruct_enables([], State, State).
	reconstruct_enables([Assumption| Assumptions], State0, State) :-
		enable_assumption(Assumption, State0, State1),
		reconstruct_enables(Assumptions, State1, State).

	reconstruct_rules([], State, State).
	reconstruct_rules([justification(Head, InNodes, OutNodes, Info)| Rules], State0, State) :-
		justify(Head, InNodes, OutNodes, Info, State0, State1),
		reconstruct_rules(Rules, State1, State).

	% Randomized update sequences over a small fixed set of nodes (four
	% ordinary nodes and two assumptions). After every update, the IN nodes
	% must be the least model of the reduct of the stored justifications
	% (with respect to the current IN nodes and the enabled assumptions) and
	% the selected supports must be valid, stored, and well-founded. A
	% portable linear congruential generator keeps the sequences repeatable.

	random_operations_failure(Seed, Steps, Reason) :-
		new(State0),
		create_random_nodes(4, State0, State1),
		create_assumption(a, State1, _, State2),
		create_assumption(b, State2, _, State3),
		random_steps(Steps, 1, Seed, State3, [], Reason).

	create_random_nodes(0, State, State) :-
		!.
	create_random_nodes(Count, State0, State) :-
		create_node(n, State0, _, State1),
		Count1 is Count - 1,
		create_random_nodes(Count1, State1, State).

	random_steps(Count, Step, Seed0, State0, Enabled0, Reason) :-
		Count > 0,
		random_step(Step, Seed0, Seed, State0, Enabled0, State, Enabled),
		(	invariants_violation(State, Enabled, Violation) ->
			Reason = Step-Violation
		;	Count1 is Count - 1,
			Step1 is Step + 1,
			random_steps(Count1, Step1, Seed, State, Enabled, Reason)
		).

	next_random(Seed0, Range, Value, Seed) :-
		Seed is (Seed0 * 1664525 + 1013904223) mod 4294967296,
		Value is (Seed // 65536) mod Range.

	% Updates that fail (odd cycles or oscillating revision) leave the state
	% unchanged.

	random_step(Step, Seed0, Seed, State0, Enabled0, State, Enabled) :-
		next_random(Seed0, 10, Operation, Seed1),
		random_operation(Operation, Step, Seed1, Seed, State0, Enabled0, State, Enabled).

	random_operation(Operation, Step, Seed0, Seed, State0, Enabled, State, Enabled) :-
		Operation < 6,
		!,
		next_random(Seed0, 6, Id, Seed1),
		random_subset(0, Seed1, Seed2, In),
		random_subset(0, Seed2, Seed, Out0),
		subtract(Out0, In, Out),
		(	justify(node(Id), In, Out, Step, State0, State1) ->
			State = State1
		;	State = State0
		).
	random_operation(Operation, _, Seed0, Seed, State0, Enabled0, State, Enabled) :-
		(	Operation =:= 6
		;	Operation =:= 9
		),
		!,
		next_random(Seed0, 2, Index, Seed),
		Id is 4 + Index,
		subtract(Enabled0, [node(Id)], Enabled1),
		(	enable_assumption(node(Id), State0, State) ->
			Enabled = [node(Id)| Enabled1]
		;	State = State0,
			Enabled = Enabled0
		).
	random_operation(7, _, Seed0, Seed, State0, Enabled0, State, Enabled) :-
		!,
		next_random(Seed0, 2, Index, Seed),
		Id is 4 + Index,
		(	disable_assumption(node(Id), State0, State) ->
			subtract(Enabled0, [node(Id)], Enabled)
		;	State = State0,
			Enabled = Enabled0
		).
	random_operation(8, _, Seed0, Seed, State0, Enabled, State, Enabled) :-
		justifications(State0, Rules),
		length(Rules, Count),
		(	Count =:= 0 ->
			Seed = Seed0,
			State = State0
		;	next_random(Seed0, Count, Index, Seed),
			nth0(Index, Rules, justification(Consequent, In, Out, Info)),
			(	retract_justification(Consequent, In, Out, Info, State0, State) ->
				true
			;	State = State0
			)
		).

	random_subset(Id, Seed, Seed, []) :-
		Id >= 6,
		!.
	random_subset(Id, Seed0, Seed, Nodes) :-
		next_random(Seed0, 4, Value, Seed1),
		(	Value =:= 0 ->
			Nodes = [node(Id)| Nodes1]
		;	Nodes = Nodes1
		),
		Next is Id + 1,
		random_subset(Next, Seed1, Seed, Nodes1).

	invariants_violation(State, Enabled, Reason) :-
		Nodes = [node(0), node(1), node(2), node(3), node(4), node(5)],
		justifications(State, Rules),
		findall(Node, (member(Node, Nodes), in(Node, State)), Model),
		sort(Enabled, Base),
		least_model(Base, Rules, Model, Least),
		invariants_violation(Least, Model, Nodes, State, Enabled, Rules, Reason).

	invariants_violation(Least, Model, _, _, Enabled, Rules, unstable(Model, Least, Enabled, Rules)) :-
		Least \== Model,
		!.
	invariants_violation(_, _, Nodes, State, Enabled, Rules, support(Node, Why)) :-
		member(Node, Nodes),
		support_violation(Node, State, Enabled, Rules, Why),
		!.
	invariants_violation(_, Model, Nodes, State, _, _, ungrounded_supports(Model, Grounded)) :-
		grounded_closure(Nodes, State, Model, Grounded),
		Grounded \== Model.

	least_model(Least0, Rules, Model, Least) :-
		findall(
			Consequent,
			(	member(justification(Consequent, In, Out, _), Rules),
				subset_of(In, Least0),
				disjoint(Out, Model)
			),
			Consequents
		),
		append(Least0, Consequents, Least1),
		sort(Least1, Least2),
		(	Least2 == Least0 ->
			Least = Least0
		;	least_model(Least2, Rules, Model, Least)
		).

	support_violation(Node, State, Enabled, Rules, Why) :-
		(	in(Node, State) ->
			(	support(Node, State, Support) ->
				bad_support(Support, Node, State, Enabled, Rules, Why)
			;	Why = missing_support
			)
		;	support(Node, State, _),
			Why = out_node_has_support
		).

	bad_support(assumption, Node, _, Enabled, _, not_enabled) :-
		\+ member(Node, Enabled).
	bad_support(justification(Consequent, In, Out, Info), Node, State, _, Rules, Why) :-
		(	Consequent \== Node ->
			Why = wrong_consequent
		;	\+ strict_member(justification(Consequent, In, Out, Info), Rules) ->
			Why = not_stored
		;	\+ valid(justification(Consequent, In, Out, Info), State),
			Why = invalid
		).

	% Starting from enabled assumptions, repeatedly add the IN nodes whose
	% selected support only depends on nodes already reached.

	grounded_closure(Nodes, State, Model, Grounded) :-
		findall(Node, (member(Node, Nodes), support(Node, State, assumption)), Roots),
		extend_grounded(Roots, State, Model, Grounded0),
		sort(Grounded0, Grounded).

	extend_grounded(Grounded0, State, Model, Grounded) :-
		findall(
			Node,
			(	member(Node, Model),
				\+ member(Node, Grounded0),
				support(Node, State, justification(_, In, _, _)),
				subset_of(In, Grounded0)
			),
			New
		),
		(	New == [] ->
			Grounded = Grounded0
		;	append(Grounded0, New, Grounded1),
			extend_grounded(Grounded1, State, Model, Grounded)
		).

	subset_of([], _).
	subset_of([Node| Nodes], List) :-
		memberchk(Node, List),
		subset_of(Nodes, List).

	disjoint([], _).
	disjoint([Node| Nodes], List) :-
		\+ member(Node, List),
		disjoint(Nodes, List).

	strict_member(Term, [Head| Tail]) :-
		(	Term == Head ->
			true
		;	strict_member(Term, Tail)
		).

	state_snapshot(State, snapshot(
		Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports
	)) :-
		nodes(State, Nodes),
		assumptions(State, Assumptions),
		contradictions(State, Contradictions),
		justifications(State, Justifications),
		findall(Node-Status, (node(Node, State), status(Node, State, Status)), Statuses),
		findall(Node-Support, (node(Node, State), support(Node, State, Support)), Supports).

:- end_object.
