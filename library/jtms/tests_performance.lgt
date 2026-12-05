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


:- object(tests_performance,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-04,
		comment is 'Performance benchmarks for the "jtms" library.'
	]).

	:- uses(jtms, [
		new/1, create_node/4, create_assumption/4, create_contradiction/4,
		enable_assumption/3, justify/6, status/3, consistent/1,
		justifications/2, retract_justifications/3,
		contradiction_assumptions/3, resolve_contradiction/4, resolve_contradictions/3
	]).

	:- uses(list, [
		length/2
	]).

	test(dependency_chain_250, true, [note(metrics(nodes-251, cpu_seconds-Time))]) :-
		benchmark_chain(250, Time).

	test(alternative_supports_400, true, [note(metrics(alternatives-400, cpu_seconds-Time))]) :-
		benchmark_alternatives(400, Time).

	test(default_revision_fanout_200, true, [note(metrics(dependents-200, cpu_seconds-Time))]) :-
		benchmark_default_fanout(200, Time).

	test(retraction_batch_1000, true, [note(metrics(rules-1000, removed-500, cpu_seconds-Time))]) :-
		benchmark_retractions(1000, Time).

	test(duplicate_insertions_1000, true, [note(metrics(unrelated_rules-1000, repetitions-100, cpu_seconds-Time))]) :-
		benchmark_duplicates(1000, Time).

	test(conflict_support_depth_400, true, [note(metrics(depth-400, repetitions-100, cpu_seconds-Time))]) :-
		benchmark_conflict_depth(400, Time).

	test(conflict_candidate_fanout_200, true, [note(metrics(candidates-200, repetitions-100, cpu_seconds-Time))]) :-
		benchmark_conflict_fanout(200, Time).

	test(repeated_conflict_resolution_100, true, [note(metrics(resolutions-100, cpu_seconds-Time))]) :-
		benchmark_conflict_resolution(100, Time).

	% auxiliary predicates

	benchmark_chain(Count, Time) :-
		new(State0),
		create_node(start, State0, First, State1),
		justify(First, [], [], premise, State1, State2),
		add_chain(Count, First, State2, Last, State),
		lgtunit::benchmark(status(Last, State, in), 100, Time).

	add_chain(0, Last, State, Last, State) :-
		!.
	add_chain(Count, Previous, State0, Last, State) :-
		create_node(chain, State0, Node, State1),
		justify(Node, [Previous], [], chain, State1, State2),
		Next is Count - 1,
		add_chain(Next, Node, State2, Last, State).

	benchmark_alternatives(Count, Time) :-
		new(State0),
		create_node(head, State0, Head, State1),
		add_alternatives(Count, Head, State1, State),
		lgtunit::benchmark(justify(Head, [], [], final, State, _), 100, Time).

	add_alternatives(0, _, State, State) :-
		!.
	add_alternatives(Count, Head, State0, State) :-
		justify(Head, [], [], alternative(Count), State0, State1),
		Next is Count - 1,
		add_alternatives(Next, Head, State1, State).

	benchmark_default_fanout(Count, Time) :-
		new(State0),
		create_assumption(exception, State0, Exception, State1),
		add_defaults(Count, Exception, State1, State2),
		lgtunit::benchmark(enable_assumption(Exception, State2, _), Time),
		enable_assumption(Exception, State2, State),
		verify_defaults(Count, State).

	add_defaults(0, _, State, State) :-
		!.
	add_defaults(Count, Exception, State0, State) :-
		create_node(default, State0, Node, State1),
		justify(Node, [], [Exception], default(Count), State1, State2),
		Next is Count - 1,
		add_defaults(Next, Exception, State2, State).

	verify_defaults(0, _) :-
		!.
	verify_defaults(Count, State) :-
		Id is Count,
		Node = node(Id),
		status(Node, State, out),
		Next is Count - 1,
		verify_defaults(Next, State).

	benchmark_retractions(Count, Time) :-
		new(State0),
		create_node(head, State0, Head, State1),
		add_numbered_rules(Count, Head, State1, State2),
		TargetCount is Count // 2,
		numbered_targets(TargetCount, Head, Targets),
		lgtunit::benchmark(retract_justifications(Targets, State2, State), Time),
		justifications(State, Rules),
		length(Rules, Remaining),
		Remaining == TargetCount.

	add_numbered_rules(0, _, State, State) :-
		!.
	add_numbered_rules(Count, Head, State0, State) :-
		justify(Head, [], [], index(Count), State0, State1),
		Next is Count - 1,
		add_numbered_rules(Next, Head, State1, State).

	numbered_targets(0, _, []) :-
		!.
	numbered_targets(Count, Head, [justification(Head, [], [], index(Count))| Targets]) :-
		Next is Count - 1,
		numbered_targets(Next, Head, Targets).

	benchmark_duplicates(Count, Time) :-
		new(State0),
		create_node(head, State0, Head, State1),
		add_numbered_rules(Count, Head, State1, State),
		lgtunit::benchmark(
			justify(Head, [], [], index(1), State, _),
			100,
			Time
		).

	benchmark_conflict_depth(Count, Time) :-
		new(State0),
		create_assumption(seed, State0, Seed, State1),
		enable_assumption(Seed, State1, State2),
		add_chain(Count, Seed, State2, Last, State3),
		create_contradiction(false, State3, Bottom, State4),
		justify(Bottom, [Last], [], conflict, State4, State),
		lgtunit::benchmark(
			contradiction_assumptions(Bottom, State, _),
			100,
			Time
		).

	benchmark_conflict_fanout(Count, Time) :-
		new(State0),
		add_enabled_assumptions(Count, State0, Assumptions, State1),
		create_contradiction(false, State1, Bottom, State2),
		justify(Bottom, Assumptions, [], conflict, State2, State),
		lgtunit::benchmark(
			resolve_contradiction(Bottom, State, _, []),
			100,
			Time
		).

	add_enabled_assumptions(0, State, [], State).
	add_enabled_assumptions(Count, State0, [Assumption| Assumptions], State) :-
		create_assumption(candidate, State0, Assumption, State1),
		enable_assumption(Assumption, State1, State2),
		Next is Count - 1,
		add_enabled_assumptions(Next, State2, Assumptions, State).

	benchmark_conflict_resolution(Count, Time) :-
		new(State0),
		add_enabled_assumptions(Count, State0, Assumptions, State1),
		create_contradiction(false, State1, Bottom, State2),
		add_assumption_alternatives(Assumptions, Bottom, State2, State),
		lgtunit::benchmark(
			resolve_contradictions(State, Resolved, [resolution_limit(Count)]),
			Time
		),
		consistent(Resolved).

	add_assumption_alternatives([], _, State, State).
	add_assumption_alternatives([Assumption| Assumptions], Bottom, State0, State) :-
		justify(Bottom, [Assumption], [], alternative, State0, State1),
		add_assumption_alternatives(Assumptions, Bottom, State1, State).

:- end_object.
