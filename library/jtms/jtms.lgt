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


:- object(jtms,
	implements(jtms_protocol),
	imports(private::options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Portable incremental Justification-based Truth Maintenance System.',
		remarks is [
			'Algorithm' - 'Justifications are maintained with reverse indexes for their IN-list and OUT-list nodes. Status changes are propagated through a deterministic worklist.',
			'Grounding' - 'OUT transitions and retractions rebuild the derived state from enabled assumptions and surviving justifications. A justification can only be selected as the support of a node if no IN-list node supports itself through that node, which keeps selected supports acyclic and prevents unsupported cycles from retaining stale belief.',
			'Contradictions' - 'Contradiction nodes can be resolved explicitly or through option-aware updates by tracing selected supports and retracting enabled assumptions. Default short-form updates preserve observation-only behavior.',
			'Portability' - 'The implementation is purely functional and uses portable AVL-tree dictionaries for its indexes.',
			'Resolution' - 'Conflict resolution does not learn nogoods; it deterministically disables one enabled assumption from the selected support graph per pass.'
		]
	]).

	:- uses(avltree, [
		as_list/2 as dictionary_as_list/2, delete/4 as dictionary_delete/4,
		insert/4 as dictionary_insert/4, keys/2 as dictionary_keys/2,
		lookup/3 as dictionary_lookup/3, new/1 as dictionary_new/1,
		update/4 as dictionary_update/4
	]).

	:- uses(list, [
		append/3, member/2, reverse/2, valid/1 as proper_list/1
	]).

	% State is opaque. It contains the next node identifier, the next
	% assumption enablement sequence, nodes, assumption choices,
	% contradiction roles, stored justifications, node statuses, selected
	% supports, and the reverse justification dependency index.

	new(jtms_state(0, 0, Empty, Empty, Empty, [], Statuses, Supports, Dependents)) :-
		dictionary_new(Empty),
		dictionary_new(Statuses),
		dictionary_new(Supports),
		dictionary_new(Dependents).

	clear(_, Cleared) :-
		new(Cleared).

	create_node(Datum, State0, Node, State) :-
		create_node_entry(Datum, State0, Node, State).

	create_assumption(Datum, State0, Assumption, State) :-
		create_node_entry(Datum, State0, Assumption, State1),
		State1 = jtms_state(NextId, NextEnable, Nodes, Assumptions0, Contradictions, Justifications, Statuses, Supports, Dependents),
		dictionary_insert(Assumptions0, Assumption, disabled, Assumptions),
		State = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents).

	create_contradiction(Datum, State0, Contradiction, State) :-
		create_node_entry(Datum, State0, Contradiction, State1),
		State1 = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions0, Justifications, Statuses, Supports, Dependents),
		dictionary_insert(Contradictions0, Contradiction, true, Contradictions),
		State = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents).

	create_node_entry(Datum, jtms_state(Id, NextEnable, Nodes0, Assumptions, Contradictions, Justifications, Statuses0, Supports, Dependents), Node, State) :-
		Node = node(Id),
		NextId is Id + 1,
		dictionary_insert(Nodes0, Node, Datum, Nodes),
		dictionary_insert(Statuses0, Node, out, Statuses),
		State = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents).

	enable_assumption(Assumption, State0, State) :-
		enable_assumption(Assumption, State0, State, []).

	enable_assumption(Assumption, State0, State, UserOptions) :-
		context(Context),
		check_node(Assumption, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		enable_assumption_raw(Assumption, State0, State1),
		finish_update(State1, Options, State).

	enable_assumption_raw(Assumption, State0, State) :-
		State0 = jtms_state(NextId, NextEnable0, Nodes, Assumptions0, Contradictions, Justifications, Statuses, Supports, Dependents),
		dictionary_lookup(Assumption, Choice, Assumptions0),
		(	Choice = enabled(_) ->
			State = State0
		;	NextEnable is NextEnable0 + 1,
			dictionary_update(Assumptions0, Assumption, enabled(NextEnable0), Assumptions),
			State1 = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents),
			(	propagate([Assumption], State1, State2, WentOut, []) ->
				(	WentOut == yes ->
					rebuild(State1, State)
				;	State = State2
				)
			;	rebuild(State1, State)
			)
		).

	disable_assumption(Assumption, State0, State) :-
		disable_assumption(Assumption, State0, State, []).

	disable_assumption(Assumption, State0, State, UserOptions) :-
		context(Context),
		check_node(Assumption, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		disable_assumption_raw(Assumption, State0, State1),
		finish_update(State1, Options, State).

	disable_assumption_raw(Assumption, State0, State) :-
		State0 = jtms_state(NextId, NextEnable, Nodes, Assumptions0, Contradictions, Justifications, Statuses, Supports, Dependents),
		dictionary_lookup(Assumption, Choice, Assumptions0),
		(	Choice == disabled ->
			State = State0
		;	dictionary_update(Assumptions0, Assumption, disabled, Assumptions),
			rebuild(jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents), State)
		).

	justify(Consequent, InNodes0, OutNodes0, Info, State0, State) :-
		justify(Consequent, InNodes0, OutNodes0, Info, State0, State, []).

	justify(Consequent, InNodes0, OutNodes0, Info, State0, State, UserOptions) :-
		context(Context),
		check_node(Consequent, Context),
		check_nodes(InNodes0, Context),
		check_nodes(OutNodes0, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		justify_raw(Consequent, InNodes0, OutNodes0, Info, State0, State1),
		finish_update(State1, Options, State).

	justify_raw(Consequent, InNodes0, OutNodes0, Info, State0, State) :-
		sort(InNodes0, InNodes),
		sort(OutNodes0, OutNodes),
		\+ lists_overlap(InNodes, OutNodes),
		known_node(Consequent, State0),
		all_nodes(InNodes, State0),
		all_nodes(OutNodes, State0),
		State0 = jtms_state(_, _, _, _, _, Stored, _, _, _),
		\+ creates_odd_cycle(Consequent, InNodes, OutNodes, Stored),
		Justification = justification(Consequent, InNodes, OutNodes, Info),
		add_justification(Justification, State0, State1, Added),
		(	Added == false ->
			State = State0
		;	(	propagate([Consequent], State1, State2, WentOut, []) ->
				(	WentOut == yes ->
					rebuild(State1, State)
				;	State = State2
				)
			;	rebuild(State1, State)
			)
		).

	retract_justification(Consequent, InNodes0, OutNodes0, Info, State0, State) :-
		retract_justification(Consequent, InNodes0, OutNodes0, Info, State0, State, []).

	retract_justification(Consequent, InNodes0, OutNodes0, Info, State0, State, UserOptions) :-
		context(Context),
		check_node(Consequent, Context),
		check_nodes(InNodes0, Context),
		check_nodes(OutNodes0, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		retract_justification_raw(Consequent, InNodes0, OutNodes0, Info, State0, State1),
		finish_update(State1, Options, State).

	retract_justification_raw(Consequent, InNodes0, OutNodes0, Info, State0, State) :-
		sort(InNodes0, InNodes),
		sort(OutNodes0, OutNodes),
		State0 = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications0, Statuses, Supports, Dependents),
		(	remove_justification(
				justification(Consequent, InNodes, OutNodes, Info),
				Justifications0,
				Justifications,
				_
			) ->
			rebuild(jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents), State)
		;	State = State0
		).

	retract_justifications([], State, State) :-
		!.
	retract_justifications(Targets0, State0, State) :-
		retract_justifications(Targets0, State0, State, []).

	retract_justifications(Targets0, State0, State, UserOptions) :-
		context(Context),
		check_justification_targets(Targets0, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		retract_justifications_raw(Targets0, State0, State1),
		finish_update(State1, Options, State).

	retract_justifications_raw([], State, State) :-
		!.
	retract_justifications_raw(Targets0, State0, State) :-
		normalize_justification_targets(Targets0, Targets),
		State0 = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications0, Statuses, Supports, Dependents),
		remove_matching_justifications(Justifications0, Targets, Justifications, Removed),
		(	Removed == yes ->
			rebuild(jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents), State)
		;	State = State0
		).

	retract_node(Node, State0, State) :-
		retract_node(Node, State0, State, []).

	retract_node(Node, State0, State, Options) :-
		context(Context),
		check_node(Node, Context),
		retract_nodes([Node], State0, State, Options).

	retract_nodes([], State, State) :-
		!.
	retract_nodes(Targets0, State0, State) :-
		retract_nodes(Targets0, State0, State, []).

	retract_nodes(Targets0, State0, State, UserOptions) :-
		context(Context),
		check_nodes(Targets0, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		retract_nodes_raw(Targets0, State0, State1),
		finish_update(State1, Options, State).

	retract_nodes_raw([], State, State) :-
		!.
	retract_nodes_raw(Targets0, State0, State) :-
		sort(Targets0, Targets),
		remove_node_entries(Targets, State0, State1, Removed),
		(	Removed == [] ->
			State = State0
		;	State1 = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications0, Statuses, Supports, Dependents),
			remove_batch_justifications(Justifications0, Removed, [], Justifications, _),
			rebuild(jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents), State)
		).

	retract_batch([], [], State, State) :-
		!.
	retract_batch(NodeTargets0, JustificationTargets0, State0, State) :-
		retract_batch(NodeTargets0, JustificationTargets0, State0, State, []).

	retract_batch(NodeTargets0, JustificationTargets0, State0, State, UserOptions) :-
		context(Context),
		check_nodes(NodeTargets0, Context),
		check_justification_targets(JustificationTargets0, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		retract_batch_raw(NodeTargets0, JustificationTargets0, State0, State1),
		finish_update(State1, Options, State).

	retract_batch_raw([], [], State, State) :-
		!.
	retract_batch_raw(NodeTargets0, JustificationTargets0, State0, State) :-
		sort(NodeTargets0, NodeTargets),
		normalize_justification_targets(JustificationTargets0, JustificationTargets),
		remove_node_entries(NodeTargets, State0, State1, RemovedNodes),
		(	RemovedNodes == [],
			JustificationTargets == [] ->
			State = State0
		;	State1 = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications0, Statuses, Supports, Dependents),
			remove_batch_justifications(Justifications0, RemovedNodes, JustificationTargets, Justifications, RemovedRules),
			(	RemovedNodes == [], RemovedRules == no ->
				State = State0
			;	rebuild(jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents), State)
			)
		).

	node(Node, jtms_state(_, _, Nodes, _, _, _, _, _, _)) :-
		dictionary_key(Node, Nodes).

	nodes(jtms_state(_, _, Nodes, _, _, _, _, _, _), Pairs) :-
		dictionary_as_list(Nodes, Pairs).

	assumption(Assumption, jtms_state(_, _, _, Assumptions, _, _, _, _, _)) :-
		dictionary_key(Assumption, Assumptions).

	assumptions(jtms_state(_, _, _, Assumptions, _, _, _, _, _), Nodes) :-
		dictionary_keys(Assumptions, Nodes).

	contradiction(Contradiction, jtms_state(_, _, _, _, Contradictions, _, _, _, _)) :-
		dictionary_key(Contradiction, Contradictions).

	contradictions(jtms_state(_, _, _, _, Contradictions, _, _, _, _), Nodes) :-
		dictionary_keys(Contradictions, Nodes).

	justifications(jtms_state(_, _, _, _, _, Stored, _, _, _), Justifications) :-
		reverse(Stored, Justifications).

	status(Node, jtms_state(_, _, _, _, _, _, Statuses, _, _), Status) :-
		dictionary_lookup(Node, Status, Statuses).

	in(Node, State) :-
		status(Node, State, in).

	out(Node, State) :-
		status(Node, State, out).

	support(Node, jtms_state(_, _, _, _, _, _, _, Supports, _), Support) :-
		dictionary_lookup(Node, Support, Supports).

	why(Node, jtms_state(_, _, _, _, _, Stored, _, _, _), Why) :-
		why_justifications(Stored, Node, Why).

	valid(justification(Consequent, InNodes, OutNodes, _), State) :-
		known_node(Consequent, State),
		all_in(InNodes, State),
		all_out(OutNodes, State).

	consistent(jtms_state(_, _, _, _, Contradictions, _, Statuses, _, _)) :-
		dictionary_as_list(Contradictions, Pairs),
		\+ contradiction_in(Pairs, Statuses).

	contradiction_assumptions(Contradiction, State, Assumptions) :-
		context(Context),
		check_node(Contradiction, Context),
		contradiction(Contradiction, State),
		in(Contradiction, State),
		trace_support(Contradiction, State, [], _, [], Candidates),
		sort(Candidates, Assumptions).

	resolve_contradiction(Contradiction, State0, State, UserOptions) :-
		context(Context),
		check_node(Contradiction, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		(	resolve_contradiction_merged(Contradiction, State0, Options, State) ->
			true
		;	^^option(on_unresolved(OnUnresolved), Options),
			handle_unresolved(OnUnresolved, State0, State)
		).

	resolve_contradictions(State0, State, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		resolve_contradictions_merged(State0, 0, Options, State).

	finish_update(State, Options, State) :-
		^^option(auto_resolve(false), Options),
		!.
	finish_update(State0, Options, State) :-
		^^option(auto_resolve(true), Options),
		!,
		resolve_contradictions_merged(State0, 0, Options, State).

	resolve_contradictions_merged(State, _, _, State) :-
		consistent(State),
		!.
	resolve_contradictions_merged(State0, Steps, Options, State) :-
		^^option(resolution_limit(Limit), Options),
		(	Steps < Limit ->
			(	first_active_contradiction(State0, Contradiction),
				resolve_contradiction_merged(Contradiction, State0, Options, State1) ->
				Next is Steps + 1,
				resolve_contradictions_merged(State1, Next, Options, State)
			;	^^option(on_unresolved(OnUnresolved), Options),
				handle_unresolved(OnUnresolved, State0, State)
			)
		;	^^option(on_unresolved(OnUnresolved), Options),
			handle_unresolved(OnUnresolved, State0, State)
		).

	handle_unresolved(ignore, State, State).
	handle_unresolved(fail, _, _) :-
		fail.

	resolve_contradiction_merged(Contradiction, State0, Options, State) :-
		contradiction_assumptions(Contradiction, State0, Candidates),
		Candidates \== [],
		^^option(resolution_policy(Policy), Options),
		select_resolution_assumption(Policy, Candidates, State0, Assumption),
		disable_assumption_raw(Assumption, State0, State).

	trace_support(Node, State, Seen0, Seen, Candidates0, Candidates) :-
		(	member_term(Node, Seen0) ->
			Seen = Seen0,
			Candidates = Candidates0
		;	Seen1 = [Node| Seen0],
			(	support(Node, State, assumption) ->
				(	assumption_enablement(Node, State, _) ->
					Candidates = [Node| Candidates0]
				;	Candidates = Candidates0
				),
				Seen = Seen1
			;	(	support(Node, State, justification(_, InNodes, _, _)) ->
					trace_support_nodes(InNodes, State, Seen1, Seen, Candidates0, Candidates)
				;	Seen = Seen1,
					Candidates = Candidates0
				)
			)
		).

	trace_support_nodes([], _, Seen, Seen, Candidates, Candidates).
	trace_support_nodes([Node| Nodes], State, Seen0, Seen, Candidates0, Candidates) :-
		trace_support(Node, State, Seen0, Seen1, Candidates0, Candidates1),
		trace_support_nodes(Nodes, State, Seen1, Seen, Candidates1, Candidates).

	select_resolution_assumption(newest_enabled, Candidates, State, Assumption) :-
		ordered_candidate_sequences(Candidates, State, Ordered),
		Ordered = [_| _],
		reverse(Ordered, [_-Assumption| _]).
	select_resolution_assumption(oldest_enabled, [First| Candidates], State, Assumption) :-
		assumption_enablement(First, State, FirstSequence),
		oldest_candidate(Candidates, State, FirstSequence, First, Assumption).
	select_resolution_assumption(lowest_id, [Assumption| _], _, Assumption).
	select_resolution_assumption(highest_id, Candidates, _, Assumption) :-
		reverse(Candidates, [Assumption| _]).
	select_resolution_assumption(preferred(Preferred), Candidates, _, Assumption) :-
		first_preferred(Preferred, Candidates, Assumption).

	ordered_candidate_sequences(Candidates, State, Ordered) :-
		candidate_sequences(Candidates, State, Unordered),
		keysort(Unordered, Ordered).

	candidate_sequences([], _, []).
	candidate_sequences([Node| Nodes], State, [Sequence-Node| Sequences]) :-
		assumption_enablement(Node, State, Sequence),
		candidate_sequences(Nodes, State, Sequences).

	oldest_candidate([], _, _, Assumption, Assumption).
	oldest_candidate([Candidate| Candidates], State, OldestSequence, Oldest, Assumption) :-
		assumption_enablement(Candidate, State, Sequence),
		(	Sequence < OldestSequence ->
			NextSequence = Sequence,
			NextOldest = Candidate
		;	NextSequence = OldestSequence,
			NextOldest = Oldest
		),
		oldest_candidate(Candidates, State, NextSequence, NextOldest, Assumption).

	first_preferred([Assumption| _], Candidates, Assumption) :-
		member_term(Assumption, Candidates),
		!.
	first_preferred([_| Preferred], Candidates, Assumption) :-
		first_preferred(Preferred, Candidates, Assumption).

	assumption_enablement(Node, State, Sequence) :-
		State = jtms_state(_, _, _, Assumptions, _, _, _, _, _),
		dictionary_lookup(Node, enabled(Sequence), Assumptions).

	first_active_contradiction(State, Contradiction) :-
		contradictions(State, Contradictions),
		member(Contradiction, Contradictions),
		in(Contradiction, State),
		!.

	default_option(auto_resolve(false)).
	default_option(resolution_policy(newest_enabled)).
	default_option(resolution_limit(32)).
	default_option(on_unresolved(fail)).

	valid_option(auto_resolve(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(resolution_policy(Policy)) :-
		nonvar(Policy),
		valid_resolution_policy(Policy).
	valid_option(resolution_limit(Limit)) :-
		integer(Limit),
		Limit >= 0.
	valid_option(on_unresolved(Policy)) :-
		once((Policy == fail; Policy == ignore)).

	valid_resolution_policy(newest_enabled).
	valid_resolution_policy(oldest_enabled).
	valid_resolution_policy(lowest_id).
	valid_resolution_policy(highest_id).
	valid_resolution_policy(preferred(Assumptions)) :-
		nonvar(Assumptions),
		proper_list(Assumptions),
		valid_preferred_assumptions(Assumptions).

	valid_preferred_assumptions([]).
	valid_preferred_assumptions([Assumption| Assumptions]) :-
		nonvar(Assumption),
		Assumption = node(Id),
		integer(Id),
		Id >= 0,
		valid_preferred_assumptions(Assumptions).

	% A duplicate check is performed before adding to the dependency index.

	add_justification(Justification, State, State, false) :-
		State = jtms_state(_, _, _, _, _, Justifications, _, _, _),
		member_term(Justification, Justifications),
		!.
	add_justification(Justification, State0, State, true) :-
		insert_stored_justification(Justification, State0, State).

	insert_stored_justification(Justification, jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Stored0, Statuses, Supports, Dependents0), State) :-
		Justification = justification(_, InNodes, OutNodes, _),
		append(InNodes, OutNodes, Antecedents),
		index_justification(Antecedents, Justification, Dependents0, Dependents),
		State = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, [Justification| Stored0], Statuses, Supports, Dependents).

	index_justification([], _, Dependents, Dependents).
	index_justification([Node| Nodes], Justification, Dependents0, Dependents) :-
		(	dictionary_lookup(Node, Justifications, Dependents0) ->
			dictionary_update(Dependents0, Node, [Justification| Justifications], Dependents1)
		;	dictionary_insert(Dependents0, Node, [Justification], Dependents1)
		),
		index_justification(Nodes, Justification, Dependents1, Dependents).

	% Status propagation. The context record makes oscillating worklists fail
	% instead of returning a state whose justification equations do not hold.

	propagate([], State, State, no, _).
	propagate([Node| Queue0], State0, State, WentOut, Seen0) :-
		node_revision(Node, State0, State1, Revision),
		(	Revision == unchanged ->
			propagate(Queue0, State1, State, WentOut, Seen0)
		;	node_dependents(Node, State1, Dependents),
			enqueue_consequents(Dependents, Queue0, Queue),
			State1 = jtms_state(_, _, _, _, _, _, Statuses, _, _),
			Context = context(Statuses, Queue),
			\+ member_term(Context, Seen0),
			(	Revision == went_out ->
				Intermediate = yes
			;	Intermediate = no
			),
			propagate(Queue, State1, State, Rest, [Context| Seen0]),
			merge_went_out(Intermediate, Rest, WentOut)
		).

	merge_went_out(yes, _, yes).
	merge_went_out(no, WentOut, WentOut).

	node_revision(Node, State0, State, Revision) :-
		State0 = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses0, Supports0, Dependents),
		select_support(Node, Assumptions, Justifications, State0, NewStatus, NewSupport),
		dictionary_lookup(Node, OldStatus, Statuses0),
		(	OldStatus == NewStatus ->
			update_same_status_support(OldStatus, Node, NewSupport, Supports0, Supports, Statuses0, Statuses),
			Revision = unchanged
		;	dictionary_update(Statuses0, Node, NewStatus, Statuses),
			(	NewStatus == in ->
				set_support(Node, NewSupport, Supports0, Supports),
				(	OldStatus == out ->
					Revision = went_in
				;	Revision = unchanged
				)
			;	delete_optional_support(Node, Supports0, Supports),
				Revision = went_out
			),
			State = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents)
		),
		(	var(State) ->
			State = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents)
		;	true
		).

	update_same_status_support(out, _, _, Supports, Supports, Statuses, Statuses).
	update_same_status_support(in, Node, NewSupport, Supports0, Supports, Statuses, Statuses) :-
		(	dictionary_lookup(Node, OldSupport, Supports0) ->
			(	OldSupport == NewSupport ->
				Supports = Supports0
			;	dictionary_update(Supports0, Node, NewSupport, Supports)
			)
		;	dictionary_insert(Supports0, Node, NewSupport, Supports)
		).

	select_support(Node, Assumptions, _, _, in, assumption) :-
		dictionary_lookup(Node, enabled(_), Assumptions),
		!.
	select_support(Node, _, Stored, State, Status, Support) :-
		reverse(Stored, Ordered),
		(	supporting_justification(Ordered, Node, State, Justification) ->
			Status = in,
			Support = Justification
		;	Status = out,
			Support = none
		).

	% Only valid justifications that do not depend on the node's own selected
	% support can be selected. This keeps the selected supports acyclic and
	% prevents unfounded sets from sustaining belief.

	supporting_justification([Justification| Justifications], Node, State, Support) :-
		Justification = justification(Consequent, InNodes, OutNodes, _),
		(	Consequent == Node,
			all_in(InNodes, State),
			all_out(OutNodes, State),
			\+ circular_support(Node, InNodes, State) ->
			Support = Justification
		;	supporting_justification(Justifications, Node, State, Support)
		).

	circular_support(Node, InNodes, State) :-
		(	member_term(Node, InNodes) ->
			true
		;	supports_dependent(Node, State),
			dictionary_new(Seen),
			support_reaches(InNodes, Node, State, Seen, _, true)
		).

	% Some selected support has Node in its IN-list; otherwise no support
	% chain can reach Node and the (more expensive) traversal is unnecessary.

	supports_dependent(Node, State) :-
		State = jtms_state(_, _, _, _, _, _, _, Supports, _),
		node_dependents(Node, State, Justifications),
		member(Justification, Justifications),
		Justification = justification(Consequent, InNodes, _, _),
		member_term(Node, InNodes),
		dictionary_lookup(Consequent, Support, Supports),
		Support == Justification,
		!.

	support_reaches([], _, _, Seen, Seen, false).
	support_reaches([Node| Nodes], Target, State, Seen0, Seen, Found) :-
		(	Node == Target ->
			Seen = Seen0,
			Found = true
		;	dictionary_lookup(Node, _, Seen0) ->
			support_reaches(Nodes, Target, State, Seen0, Seen, Found)
		;	dictionary_insert(Seen0, Node, true, Seen1),
			(	support(Node, State, justification(_, InNodes, _, _)) ->
				support_reaches(InNodes, Target, State, Seen1, Seen2, Found0),
				(	Found0 == true ->
					Seen = Seen2,
					Found = true
				;	support_reaches(Nodes, Target, State, Seen2, Seen, Found)
				)
			;	support_reaches(Nodes, Target, State, Seen1, Seen, Found)
			)
		).

	node_dependents(Node, jtms_state(_, _, _, _, _, _, _, _, Dependents), Justifications) :-
		(	dictionary_lookup(Node, Stored, Dependents) ->
			reverse(Stored, Justifications)
		;	Justifications = []
		).

	enqueue_consequents([], Queue, Queue).
	enqueue_consequents([justification(Consequent, _, _, _)| Justifications], Queue0, Queue) :-
		(	member_term(Consequent, Queue0) ->
			Queue1 = Queue0
		;	append(Queue0, [Consequent], Queue1)
		),
		enqueue_consequents(Justifications, Queue1, Queue).

	% Rebuilding resets derived dictionaries and replays the final context
	% deterministically. It is used after OUT transitions and every removal.

	rebuild(State0, State) :-
		State0 = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Stored, _, _, _),
		dictionary_new(EmptyStatus0),
		empty_statuses(Nodes, EmptyStatus0, EmptyStatus),
		dictionary_new(EmptySupports),
		index_all_justifications(Stored, Dependents),
		Base = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Stored, EmptyStatus, EmptySupports, Dependents),
		seed_enabled_assumptions(Assumptions, Base, Seeded),
		dictionary_keys(Nodes, AllNodes),
		propagate(AllNodes, Seeded, State, _, []).

	empty_statuses(Nodes, Statuses0, Statuses) :-
		dictionary_as_list(Nodes, Pairs),
		empty_status_pairs(Pairs, Statuses0, Statuses).

	empty_status_pairs([], Statuses, Statuses).
	empty_status_pairs([Node-_| Pairs], Statuses0, Statuses) :-
		dictionary_insert(Statuses0, Node, out, Statuses1),
		empty_status_pairs(Pairs, Statuses1, Statuses).

	seed_enabled_assumptions(Assumptions, State0, State) :-
		dictionary_as_list(Assumptions, Pairs),
		seed_assumption_pairs(Pairs, State0, State).

	seed_assumption_pairs([], State, State).
	seed_assumption_pairs([Node-enabled(_)| Pairs], State0, State) :-
		!,
		set_status_support(Node, in, assumption, State0, State1),
		seed_assumption_pairs(Pairs, State1, State).
	seed_assumption_pairs([_-disabled| Pairs], State0, State) :-
		seed_assumption_pairs(Pairs, State0, State).

	set_status_support(Node, Status, Support, jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses0, Supports0, Dependents), State) :-
		dictionary_update(Statuses0, Node, Status, Statuses),
		set_support(Node, Support, Supports0, Supports),
		State = jtms_state(NextId, NextEnable, Nodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents).

	index_all_justifications(Stored, Dependents) :-
		dictionary_new(Empty),
		index_stored_justifications(Stored, Empty, Dependents).

	index_stored_justifications([], Dependents, Dependents).
	index_stored_justifications([Justification| Justifications], Dependents0, Dependents) :-
		Justification = justification(_, InNodes, OutNodes, _),
		append(InNodes, OutNodes, Antecedents),
		index_justification(Antecedents, Justification, Dependents0, Dependents1),
		index_stored_justifications(Justifications, Dependents1, Dependents).

	% Retraction helpers preserve strict identity and original list order.

	normalize_justification_targets([], []).
	normalize_justification_targets([justification(Consequent, InNodes0, OutNodes0, Info)| Targets0], [justification(Consequent, InNodes, OutNodes, Info)| Targets]) :-
		sort(InNodes0, InNodes),
		sort(OutNodes0, OutNodes),
		normalize_justification_targets(Targets0, Targets).

	remove_justification(Justification, [Head| Tail], Remaining, Removed) :-
		(	Justification == Head ->
			Remaining = Tail,
			Removed = Head
		;	Remaining = [Head| Rest],
			remove_justification(Justification, Tail, Rest, Removed)
		).

	remove_matching_justifications([], _, [], no).
	remove_matching_justifications([Justification| Justifications], Targets, Remaining, Removed) :-
		(	member_term(Justification, Targets) ->
			Remaining = Tail,
			Removed = yes,
			remove_matching_justifications(Justifications, Targets, Tail, _)
		;	Remaining = [Justification| Tail],
			remove_matching_justifications(Justifications, Targets, Tail, NextRemoved),
			Removed = NextRemoved
		).

	remove_batch_justifications([], _, _, [], no).
	remove_batch_justifications([Justification| Justifications], Nodes, Targets, Remaining, Removed) :-
		(	matches_removal(Justification, Nodes, Targets) ->
			Remaining = Tail,
			Removed = yes,
			remove_batch_justifications(Justifications, Nodes, Targets, Tail, _)
		;	Remaining = [Justification| Tail],
			remove_batch_justifications(Justifications, Nodes, Targets, Tail, NextRemoved),
			Removed = NextRemoved
		).

	matches_removal(Justification, Nodes, Targets) :-
		(	incident_justification(Justification, Nodes) ->
			true
		;	member_term(Justification, Targets)
		).

	incident_justification(justification(Consequent, InNodes, OutNodes, _), Nodes) :-
		(	member_term(Consequent, Nodes) ->
			true
		;	lists_overlap(InNodes, Nodes)
		;	lists_overlap(OutNodes, Nodes)
		).

	creates_odd_cycle(Consequent, InNodes, _, Stored) :-
		member(Antecedent, InNodes),
		dependency_reachable(Consequent, Antecedent, 0, 1, Stored, [state(Consequent, 0)]).
	creates_odd_cycle(Consequent, _, OutNodes, Stored) :-
		member(Antecedent, OutNodes),
		dependency_reachable(Consequent, Antecedent, 0, 0, Stored, [state(Consequent, 0)]).

	dependency_reachable(Node, Node, Parity, Parity, _, _) :-
		!.
	dependency_reachable(Node, Goal, Parity, TargetParity, Stored, Seen) :-
		dependency_step(Node, Stored, Next, Sign),
		xor(Parity, Sign, NextParity),
		\+ member_term(state(Next, NextParity), Seen),
		dependency_reachable(Next, Goal, NextParity, TargetParity, Stored, [state(Next, NextParity)| Seen]).

	dependency_step(Node, [justification(Consequent, InNodes, OutNodes, _)| _], Next, Sign) :-
		(	member_term(Node, InNodes) ->
			Next = Consequent,
			Sign = 0
		;	member_term(Node, OutNodes) ->
			Next = Consequent,
			Sign = 1
		;	fail
		).
	dependency_step(Node, [_| Justifications], Next, Sign) :-
		dependency_step(Node, Justifications, Next, Sign).

	xor(0, 0, 0).
	xor(0, 1, 1).
	xor(1, 0, 1).
	xor(1, 1, 0).

	remove_node_entries([], State, State, []).
	remove_node_entries([Node| Nodes], State0, State, Removed) :-
		State0 = jtms_state(NextId, NextEnable, Nodes0, Assumptions0, Contradictions0, Justifications, Statuses0, Supports0, Dependents),
		(	dictionary_delete(Nodes0, Node, _, RemainingNodes) ->
			delete_optional_key(Assumptions0, Node, Assumptions),
			delete_optional_key(Contradictions0, Node, Contradictions),
			delete_optional_key(Statuses0, Node, Statuses),
			delete_optional_support(Node, Supports0, Supports),
			Removed = [Node| Tail],
			State1 = jtms_state(NextId, NextEnable, RemainingNodes, Assumptions, Contradictions, Justifications, Statuses, Supports, Dependents)
		;	State1 = State0,
			Removed = Tail
		),
		remove_node_entries(Nodes, State1, State, Tail).

	delete_optional_key(Dictionary0, Key, Dictionary) :-
		(	dictionary_delete(Dictionary0, Key, _, Dictionary1) ->
			Dictionary = Dictionary1
		;	Dictionary = Dictionary0
		).

	set_support(Node, Support, Supports0, Supports) :-
		(	dictionary_lookup(Node, _, Supports0) ->
			dictionary_update(Supports0, Node, Support, Supports)
		;	dictionary_insert(Supports0, Node, Support, Supports)
		).

	delete_optional_support(Node, Supports0, Supports) :-
		delete_optional_key(Supports0, Node, Supports).

	% Argument checking for the state-changing predicates. The context is
	% the one of the public predicate being called.

	check_node(Node, Context) :-
		(	var(Node) ->
			throw(error(instantiation_error, Context))
		;	Node = node(Id) ->
			(	var(Id) ->
				throw(error(instantiation_error, Context))
			;	integer(Id),
				Id >= 0 ->
				true
			;	throw(error(type_error(jtms_node, Node), Context))
			)
		;	throw(error(type_error(jtms_node, Node), Context))
		).

	check_nodes(Nodes, Context) :-
		(	var(Nodes) ->
			throw(error(instantiation_error, Context))
		;	check_nodes(Nodes, Nodes, Context)
		).

	check_nodes(Tail, Nodes, Context) :-
		(	var(Tail) ->
			throw(error(instantiation_error, Context))
		;	Tail == [] ->
			true
		;	Tail = [Node| Rest] ->
			check_node(Node, Context),
			check_nodes(Rest, Nodes, Context)
		;	throw(error(type_error(list, Nodes), Context))
		).

	check_justification_targets(Targets, Context) :-
		(	var(Targets) ->
			throw(error(instantiation_error, Context))
		;	check_justification_targets(Targets, Targets, Context)
		).

	check_justification_targets(Tail, Targets, Context) :-
		(	var(Tail) ->
			throw(error(instantiation_error, Context))
		;	Tail == [] ->
			true
		;	Tail = [Target| Rest] ->
			check_justification_target(Target, Context),
			check_justification_targets(Rest, Targets, Context)
		;	throw(error(type_error(list, Targets), Context))
		).

	check_justification_target(Target, Context) :-
		(	var(Target) ->
			throw(error(instantiation_error, Context))
		;	Target = justification(Consequent, InNodes, OutNodes, _) ->
			check_node(Consequent, Context),
			check_nodes(InNodes, Context),
			check_nodes(OutNodes, Context)
		;	throw(error(type_error(jtms_justification, Target), Context))
		).

	% Small state and strict-identity utilities.

	all_nodes([], _).
	all_nodes([Node| Nodes], State) :-
		known_node(Node, State),
		all_nodes(Nodes, State).

	known_node(Node, jtms_state(_, _, Nodes, _, _, _, _, _, _)) :-
		dictionary_lookup(Node, _, Nodes).

	dictionary_key(Key, Dictionary) :-
		(	ground(Key) ->
			dictionary_lookup(Key, _, Dictionary)
		;	dictionary_lookup(StoredKey, _, Dictionary),
			Key = StoredKey
		).

	all_in([], _).
	all_in([Node| Nodes], State) :-
		status(Node, State, in),
		all_in(Nodes, State).

	all_out([], _).
	all_out([Node| Nodes], State) :-
		status(Node, State, out),
		all_out(Nodes, State).

	lists_overlap([Node| Nodes], Other) :-
		(	member_term(Node, Other) ->
			true
		;	lists_overlap(Nodes, Other)
		).

	member_term(Term, [Head| _]) :-
		Term == Head,
		!.
	member_term(Term, [_| Tail]) :-
		member_term(Term, Tail).

	why_justifications(Stored, Node, Why) :-
		why_justifications(Stored, Node, [], Why).

	why_justifications([], _, Why, Why).
	why_justifications([Justification| Justifications], Node, Why0, Why) :-
		Justification = justification(Consequent, _, _, _),
		(	Consequent == Node ->
			Why1 = [Justification| Why0]
		;	Why1 = Why0
		),
		why_justifications(Justifications, Node, Why1, Why).

	contradiction_in([Node-_| Pairs], Statuses) :-
		(	dictionary_lookup(Node, in, Statuses) ->
			true
		;	contradiction_in(Pairs, Statuses)
		).

:- end_object.
