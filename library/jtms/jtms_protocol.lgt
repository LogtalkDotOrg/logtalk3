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


:- protocol(jtms_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'Portable, functional Justification-based Truth Maintenance System API.',
		remarks is [
			'State' - 'All update predicates take an input JTMS state and return a new state. This permits several independent JTMS instances without backend-specific mutable databases.',
			'Justifications' - 'A justification is represented as ``justification(Consequent, InList, OutList, Info)``. A justification is valid when every IN-list node is IN and every OUT-list node is OUT.',
			'Grounded support' - 'Circular support does not sustain belief, including when a default is later blocked. The selected support of a node is the first valid justification, in insertion order, that does not depend on the node itself through the selected supports of its IN-list nodes. Selected supports are therefore acyclic.',
			'Argument checking' - 'Update predicates throw an instantiation error for unbound node, node list, or justification arguments and a type error for arguments that are not valid nodes, lists, or justifications. Well-formed but unknown nodes make the update fail.',
			'Cycles' - 'Updates that enter an oscillating nonmonotonic dependency cycle fail without changing the input state.',
			'Contradictions' - 'Contradiction nodes use the same truth-maintenance rules as ordinary nodes. Option-aware updates can resolve contradictions by tracing selected supports and retracting enabled assumptions.',
			'Options' - 'Supported options are ``auto_resolve(true|false)``, ``resolution_policy(newest_enabled|oldest_enabled|lowest_id|highest_id|preferred(Assumptions))``, ``resolution_limit(NonNegativeInteger)``, and ``on_unresolved(fail|ignore)``.'
		]
	]).

	:- public(new/1).
	:- mode(new(-jtms_state), one).
	:- info(new/1, [
		comment is 'Creates a new empty JTMS.',
		argnames is ['State']
	]).

	:- public(clear/2).
	:- mode(clear(+jtms_state, -jtms_state), one).
	:- info(clear/2, [
		comment is 'Returns a new empty JTMS.',
		argnames is ['State', 'ClearedState']
	]).

	:- public(create_node/4).
	:- mode(create_node(+term, +jtms_state, -jtms_node, -jtms_state), one).
	:- info(create_node/4, [
		comment is 'Creates an ordinary OUT node for the given datum.',
		argnames is ['Datum', 'State', 'Node', 'NewState']
	]).

	:- public(create_assumption/4).
	:- mode(create_assumption(+term, +jtms_state, -jtms_node, -jtms_state), one).
	:- info(create_assumption/4, [
		comment is 'Creates a disabled (OUT) assumption node for the given datum.',
		argnames is ['Datum', 'State', 'Assumption', 'NewState']
	]).

	:- public(create_contradiction/4).
	:- mode(create_contradiction(+term, +jtms_state, -jtms_node, -jtms_state), one).
	:- info(create_contradiction/4, [
		comment is 'Creates an OUT contradiction node for the given datum.',
		argnames is ['Datum', 'State', 'Contradiction', 'NewState']
	]).

	:- public(enable_assumption/3).
	:- mode(enable_assumption(+jtms_node, +jtms_state, -jtms_state), zero_or_one_or_error).
	:- info(enable_assumption/3, [
		comment is 'Enables an assumption and propagates the resulting context change. Fails if the node is not an assumption or propagation does not reach a stable context.',
		argnames is ['Assumption', 'State', 'NewState'],
		exceptions is [
			'``Assumption`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Assumption`` is not a valid node term' - type_error(jtms_node, 'Assumption')
		]
	]).

	:- public(enable_assumption/4).
	:- mode(enable_assumption(+jtms_node, +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(enable_assumption/4, [
		comment is 'Option-aware form of ``enable_assumption/3``. ``Options`` controls automatic contradiction resolution.',
		argnames is ['Assumption', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Assumption`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Assumption`` is not a valid node term' - type_error(jtms_node, 'Assumption'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(disable_assumption/3).
	:- mode(disable_assumption(+jtms_node, +jtms_state, -jtms_state), zero_or_one_or_error).
	:- info(disable_assumption/3, [
		comment is 'Disables an assumption and recomputes grounded supports. Fails if the node is not an assumption.',
		argnames is ['Assumption', 'State', 'NewState'],
		exceptions is [
			'``Assumption`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Assumption`` is not a valid node term' - type_error(jtms_node, 'Assumption')
		]
	]).

	:- public(disable_assumption/4).
	:- mode(disable_assumption(+jtms_node, +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(disable_assumption/4, [
		comment is 'Option-aware form of ``disable_assumption/3``. ``Options`` controls automatic contradiction resolution.',
		argnames is ['Assumption', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Assumption`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Assumption`` is not a valid node term' - type_error(jtms_node, 'Assumption'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(justify/6).
	:- mode(justify(+jtms_node, +list(jtms_node), +list(jtms_node), +term, +jtms_state, -jtms_state), zero_or_one_or_error).
	:- info(justify/6, [
		comment is 'Adds a justification and incrementally revises the current context. Fails for unknown or overlapping IN-list and OUT-list nodes, or when revision oscillates.',
		argnames is ['Consequent', 'InNodes', 'OutNodes', 'Info', 'State', 'NewState'],
		exceptions is [
			'``Consequent`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Consequent`` is not a valid node term' - type_error(jtms_node, 'Consequent'),
			'``InNodes`` or ``OutNodes`` is a variable or a partial list, or one of their elements is a variable or a node term with a variable identifier' - instantiation_error,
			'``InNodes`` or ``OutNodes`` is neither a variable nor a list' - type_error(list, 'InNodes'),
			'An element of ``InNodes`` or ``OutNodes`` is not a valid node term' - type_error(jtms_node, 'Node')
		],
		remarks is [
			'Canonicalization' - 'IN-list and OUT-list nodes are separately sorted and deduplicated.',
			'Identity' - 'Duplicate justifications are suppressed using strict term identity (``==/2``).'
		]
	]).

	:- public(justify/7).
	:- mode(justify(+jtms_node, +list(jtms_node), +list(jtms_node), +term, +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(justify/7, [
		comment is 'Option-aware form of ``justify/6``. ``Options`` controls automatic contradiction resolution after insertion.',
		argnames is ['Consequent', 'InNodes', 'OutNodes', 'Info', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Consequent`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Consequent`` is not a valid node term' - type_error(jtms_node, 'Consequent'),
			'``InNodes`` or ``OutNodes`` is a variable or a partial list, or one of their elements is a variable or a node term with a variable identifier' - instantiation_error,
			'``InNodes`` or ``OutNodes`` is neither a variable nor a list' - type_error(list, 'InNodes'),
			'An element of ``InNodes`` or ``OutNodes`` is not a valid node term' - type_error(jtms_node, 'Node'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(retract_justification/6).
	:- mode(retract_justification(+jtms_node, +list(jtms_node), +list(jtms_node), +term, +jtms_state, -jtms_state), one_or_error).
	:- info(retract_justification/6, [
		comment is 'Removes the most recently added occurrence of an exact justification and rebuilds grounded support when needed. Returns the input state unchanged if the justification is absent.',
		argnames is ['Consequent', 'InNodes', 'OutNodes', 'Info', 'State', 'NewState'],
		exceptions is [
			'``Consequent`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Consequent`` is not a valid node term' - type_error(jtms_node, 'Consequent'),
			'``InNodes`` or ``OutNodes`` is a variable or a partial list, or one of their elements is a variable or a node term with a variable identifier' - instantiation_error,
			'``InNodes`` or ``OutNodes`` is neither a variable nor a list' - type_error(list, 'InNodes'),
			'An element of ``InNodes`` or ``OutNodes`` is not a valid node term' - type_error(jtms_node, 'Node')
		]
	]).

	:- public(retract_justification/7).
	:- mode(retract_justification(+jtms_node, +list(jtms_node), +list(jtms_node), +term, +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(retract_justification/7, [
		comment is 'Option-aware form of ``retract_justification/6``. ``Options`` controls automatic contradiction resolution after removal.',
		argnames is ['Consequent', 'InNodes', 'OutNodes', 'Info', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Consequent`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Consequent`` is not a valid node term' - type_error(jtms_node, 'Consequent'),
			'``InNodes`` or ``OutNodes`` is a variable or a partial list, or one of their elements is a variable or a node term with a variable identifier' - instantiation_error,
			'``InNodes`` or ``OutNodes`` is neither a variable nor a list' - type_error(list, 'InNodes'),
			'An element of ``InNodes`` or ``OutNodes`` is not a valid node term' - type_error(jtms_node, 'Node'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(retract_justifications/3).
	:- mode(retract_justifications(+list(term), +jtms_state, -jtms_state), one_or_error).
	:- info(retract_justifications/3, [
		comment is 'Removes every stored occurrence matching a target justification term using canonical node lists and strict term identity.',
		argnames is ['Justifications', 'State', 'NewState'],
		exceptions is [
			'``Targets`` is a variable or a partial list, or one of its elements is a variable' - instantiation_error,
			'``Targets`` is neither a variable nor a list' - type_error(list, 'Targets'),
			'An element of ``Targets`` is not a ``justification/4`` term' - type_error(jtms_justification, 'Target'),
			'A node in an element of ``Targets`` is invalid' - type_error(jtms_node, 'Node')
		]
	]).

	:- public(retract_justifications/4).
	:- mode(retract_justifications(+list(term), +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(retract_justifications/4, [
		comment is 'Option-aware form of ``retract_justifications/3``.',
		argnames is ['Justifications', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Targets`` is a variable or a partial list, or one of its elements is a variable' - instantiation_error,
			'``Targets`` is neither a variable nor a list' - type_error(list, 'Targets'),
			'An element of ``Targets`` is not a ``justification/4`` term' - type_error(jtms_justification, 'Target'),
			'A node in an element of ``Targets`` is invalid' - type_error(jtms_node, 'Node'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(retract_node/3).
	:- mode(retract_node(+jtms_node, +jtms_state, -jtms_state), one_or_error).
	:- info(retract_node/3, [
		comment is 'Removes a node and every justification mentioning it. Returns the input state unchanged if the node is absent.',
		argnames is ['Node', 'State', 'NewState'],
		exceptions is [
			'``Node`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Node`` is not a valid node term' - type_error(jtms_node, 'Node')
		]
	]).

	:- public(retract_node/4).
	:- mode(retract_node(+jtms_node, +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(retract_node/4, [
		comment is 'Option-aware form of ``retract_node/3``.',
		argnames is ['Node', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Node`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Node`` is not a valid node term' - type_error(jtms_node, 'Node'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(retract_nodes/3).
	:- mode(retract_nodes(+list(jtms_node), +jtms_state, -jtms_state), one_or_error).
	:- info(retract_nodes/3, [
		comment is 'Removes the requested nodes and all incident justifications in a single rebuild.',
		argnames is ['Nodes', 'State', 'NewState'],
		exceptions is [
			'``Nodes`` is a variable or a partial list, or one of its elements is a variable or a node term with a variable identifier' - instantiation_error,
			'``Nodes`` is neither a variable nor a list' - type_error(list, 'Nodes'),
			'An element of ``Nodes`` is not a valid node term' - type_error(jtms_node, 'Node')
		]
	]).

	:- public(retract_nodes/4).
	:- mode(retract_nodes(+list(jtms_node), +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(retract_nodes/4, [
		comment is 'Option-aware form of ``retract_nodes/3``.',
		argnames is ['Nodes', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Nodes`` is a variable or a partial list, or one of its elements is a variable or a node term with a variable identifier' - instantiation_error,
			'``Nodes`` is neither a variable nor a list' - type_error(list, 'Nodes'),
			'An element of ``Nodes`` is not a valid node term' - type_error(jtms_node, 'Node'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(retract_batch/4).
	:- mode(retract_batch(+list(jtms_node), +list(term), +jtms_state, -jtms_state), one_or_error).
	:- info(retract_batch/4, [
		comment is 'Removes nodes, incident justifications, and exact justification targets in one batch and rebuilds at most once.',
		argnames is ['Nodes', 'Justifications', 'State', 'NewState'],
		exceptions is [
			'``Nodes`` is a variable or a partial list, or one of its elements is a variable or a node term with a variable identifier' - instantiation_error,
			'``Nodes`` is neither a variable nor a list' - type_error(list, 'Nodes'),
			'An element of ``Nodes`` is not a valid node term' - type_error(jtms_node, 'Node'),
			'``Targets`` is a variable or a partial list, or one of its elements is a variable' - instantiation_error,
			'``Targets`` is neither a variable nor a list' - type_error(list, 'Targets'),
			'An element of ``Targets`` is not a ``justification/4`` term' - type_error(jtms_justification, 'Target'),
			'A node in an element of ``Targets`` is invalid' - type_error(jtms_node, 'Node')
		]
	]).

	:- public(retract_batch/5).
	:- mode(retract_batch(+list(jtms_node), +list(term), +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(retract_batch/5, [
		comment is 'Option-aware form of ``retract_batch/4``.',
		argnames is ['Nodes', 'Justifications', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Nodes`` is a variable or a partial list, or one of its elements is a variable or a node term with a variable identifier' - instantiation_error,
			'``Nodes`` is neither a variable nor a list' - type_error(list, 'Nodes'),
			'An element of ``Nodes`` is not a valid node term' - type_error(jtms_node, 'Node'),
			'``Targets`` is a variable or a partial list, or one of its elements is a variable' - instantiation_error,
			'``Targets`` is neither a variable nor a list' - type_error(list, 'Targets'),
			'An element of ``Targets`` is not a ``justification/4`` term' - type_error(jtms_justification, 'Target'),
			'A node in an element of ``Targets`` is invalid' - type_error(jtms_node, 'Node'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(contradiction_assumptions/3).
	:- mode(contradiction_assumptions(+jtms_node, +jtms_state, -list(jtms_node)), zero_or_one_or_error).
	:- info(contradiction_assumptions/3, [
		comment is 'Returns the enabled assumptions in the selected support graph of an active contradiction, in node identifier order.',
		argnames is ['Contradiction', 'State', 'Assumptions'],
		exceptions is [
			'``Contradiction`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Contradiction`` is not a valid node term' - type_error(jtms_node, 'Contradiction')
		]
	]).

	:- public(resolve_contradiction/4).
	:- mode(resolve_contradiction(+jtms_node, +jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(resolve_contradiction/4, [
		comment is 'Resolves one active contradiction by disabling one enabled assumption selected from its current support graph.',
		argnames is ['Contradiction', 'State', 'NewState', 'Options'],
		exceptions is [
			'``Contradiction`` is a variable or a node term with a variable identifier' - instantiation_error,
			'``Contradiction`` is not a valid node term' - type_error(jtms_node, 'Contradiction'),
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		],
		remarks is [
			'No learning' - 'The resolution is not retained as a nogood; the assumption can be enabled again.',
			'Policies' - '``resolution_policy/1`` accepts ``newest_enabled``, ``oldest_enabled``, ``lowest_id``, ``highest_id``, and ``preferred/1``.'
		]
	]).

	:- public(resolve_contradictions/3).
	:- mode(resolve_contradictions(+jtms_state, -jtms_state, +list(compound)), zero_or_one_or_error).
	:- info(resolve_contradictions/3, [
		comment is 'Resolves active contradictions in node identifier order until consistent or the configured resolution limit or unresolved policy is reached.',
		argnames is ['State', 'NewState', 'Options'],
		exceptions is [
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(node/2).
	:- mode(node(?jtms_node, +jtms_state), zero_or_more).
	:- info(node/2, [
		comment is 'Enumerates or tests nodes in the state.',
		argnames is ['Node', 'State']
	]).

	:- public(nodes/2).
	:- mode(nodes(+jtms_state, -list(pair)), one).
	:- info(nodes/2, [
		comment is 'Returns node-datum pairs in node identifier order.',
		argnames is ['State', 'Nodes']
	]).

	:- public(assumption/2).
	:- mode(assumption(?jtms_node, +jtms_state), zero_or_more).
	:- info(assumption/2, [
		comment is 'Enumerates or tests assumption nodes.',
		argnames is ['Assumption', 'State']
	]).

	:- public(assumptions/2).
	:- mode(assumptions(+jtms_state, -list(jtms_node)), one).
	:- info(assumptions/2, [
		comment is 'Returns assumption nodes in node identifier order.',
		argnames is ['State', 'Assumptions']
	]).

	:- public(contradiction/2).
	:- mode(contradiction(?jtms_node, +jtms_state), zero_or_more).
	:- info(contradiction/2, [
		comment is 'Enumerates or tests contradiction nodes.',
		argnames is ['Contradiction', 'State']
	]).

	:- public(contradictions/2).
	:- mode(contradictions(+jtms_state, -list(jtms_node)), one).
	:- info(contradictions/2, [
		comment is 'Returns contradiction nodes in node identifier order.',
		argnames is ['State', 'Contradictions']
	]).

	:- public(justifications/2).
	:- mode(justifications(+jtms_state, -list(term)), one).
	:- info(justifications/2, [
		comment is 'Returns all justifications in insertion order.',
		argnames is ['State', 'Justifications']
	]).

	:- public(status/3).
	:- mode(status(+jtms_node, +jtms_state, ?atom), zero_or_one).
	:- info(status/3, [
		comment is 'Returns in or out for a known node.',
		argnames is ['Node', 'State', 'Status']
	]).

	:- public(in/2).
	:- mode(in(+jtms_node, +jtms_state), zero_or_one).
	:- info(in/2, [
		comment is 'True iff the node is IN.',
		argnames is ['Node', 'State']
	]).

	:- public(out/2).
	:- mode(out(+jtms_node, +jtms_state), zero_or_one).
	:- info(out/2, [
		comment is 'True iff the node is OUT.',
		argnames is ['Node', 'State']
	]).

	:- public(support/3).
	:- mode(support(+jtms_node, +jtms_state, -term), zero_or_one).
	:- info(support/3, [
		comment is 'Returns the selected current support: assumption for an enabled assumption, or its selected justification. Fails for an OUT node.',
		argnames is ['Node', 'State', 'Support']
	]).

	:- public(why/3).
	:- mode(why(+jtms_node, +jtms_state, -list(term)), one).
	:- info(why/3, [
		comment is 'Returns all direct stored justifications for the node in insertion order. Returns an empty list for an unknown node.',
		argnames is ['Node', 'State', 'Justifications']
	]).

	:- public(valid/2).
	:- mode(valid(+term, +jtms_state), zero_or_one).
	:- info(valid/2, [
		comment is 'True iff the argument is a justification whose complete IN-list and OUT-list conditions hold in the state.',
		argnames is ['Justification', 'State']
	]).

	:- public(consistent/1).
	:- mode(consistent(+jtms_state), zero_or_one).
	:- info(consistent/1, [
		comment is 'True iff no contradiction node is IN.',
		argnames is ['State']
	]).

:- end_protocol.
