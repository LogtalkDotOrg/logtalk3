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


:- object(json_ld_node_maps).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Internal JSON-LD 1.1 node map generation and flattening algorithms. Node maps are AVL trees of graph names to AVL trees of node identifiers to node pairs. Not part of the public API of the ``json_ld`` library.'
	]).

	:- uses(json_ld_utils, [
		throw_json_ld_error/2, is_keyword/1, is_object/1, is_array/1, ensure_array/2, lookup_pair_value/3,
		set_pair_value/4, is_blank_node_identifier/1, canonical_form/2
	]).

	:- uses(avltree, [
		as_list/2 as tree_list/2, insert/4 as tree_insert/4, lookup/3 as tree_lookup/3, values/2 as tree_values/2
	]).

	:- uses(list, [
		append/3, member/2, reverse/2
	]).

	:- public(generate_node_map/2).
	:- mode(generate_node_map(+list, -compound), one_or_error).
	:- info(generate_node_map/2, [
		comment is 'Generates a node map from an expanded document.',
		argnames is ['Expanded', 'NodeMap'],
		exceptions is [
			'Two node objects with the same identifier ``Id`` have different ``@index`` values' - domain_error(json_ld_conflicting_indexes, 'Id')
		]
	]).

	:- public(flatten_node_map/2).
	:- mode(flatten_node_map(+compound, -list), one).
	:- info(flatten_node_map/2, [
		comment is 'Flattens a node map into a list of node objects (named graphs are embedded in the nodes with their names as identifiers).',
		argnames is ['NodeMap', 'Flattened']
	]).

	:- public(flatten_expanded/2).
	:- mode(flatten_expanded(+list, -list), one_or_error).
	:- info(flatten_expanded/2, [
		comment is 'Flattens an expanded document.',
		argnames is ['Expanded', 'Flattened'],
		exceptions is [
			'Two node objects with the same identifier ``Id`` have different ``@index`` values' - domain_error(json_ld_conflicting_indexes, 'Id')
		]
	]).

	:- public(graph_nodes/3).
	:- mode(graph_nodes(+atom, +compound, -list), one).
	:- info(graph_nodes/3, [
		comment is 'Returns the sorted list of ``Id-Pairs`` nodes of a graph in a node map (empty if the graph does not exist).',
		argnames is ['Graph', 'NodeMap', 'Nodes']
	]).

	:- public(graph_names/2).
	:- mode(graph_names(+compound, -list(atom)), one).
	:- info(graph_names/2, [
		comment is 'Returns the sorted list of the graph names in a node map.',
		argnames is ['NodeMap', 'Names']
	]).

	generate_node_map(Expanded, NodeMap) :-
		tree_insert(t, '@default', t, NodeMap0),
		node_map_top_level(Expanded, '@default', node_map_state(NodeMap0, 0, t), node_map_state(Accumulated, _, _)),
		avltree::map(finish_graph, Accumulated, NodeMap).

	finish_graph(Graph-Nodes0, Graph-Nodes) :-
		avltree::map(finish_node, Nodes0, Nodes).

	finish_node(Id-Pairs0, Id-Pairs) :-
		finish_node_pairs(Pairs0, Pairs).

	finish_node_pairs([], []).
	finish_node_pairs([Key-Value0| Pairs0], [Key-Value| Pairs]) :-
		(	Value0 = node_values(Reversed, _) ->
			reverse(Reversed, Value)
		;	Value = Value0
		),
		finish_node_pairs(Pairs0, Pairs).

	flatten_expanded(Expanded, Flattened) :-
		generate_node_map(Expanded, NodeMap),
		flatten_node_map(NodeMap, Flattened).

	graph_nodes(Graph, NodeMap, Nodes) :-
		(	tree_lookup(Graph, Tree, NodeMap) ->
			tree_list(Tree, Nodes)
		;	Nodes = []
		).

	graph_names(NodeMap, Names) :-
		tree_list(NodeMap, Pairs),
		graph_name_keys(Pairs, Names).

	graph_name_keys([], []).
	graph_name_keys([Name-_| Pairs], [Name| Names]) :-
		graph_name_keys(Pairs, Names).

	flatten_node_map(NodeMap, Flattened) :-
		tree_lookup('@default', DefaultNodes0, NodeMap),
		tree_list(NodeMap, Graphs),
		add_graph_entries(Graphs, DefaultNodes0, DefaultNodes),
		flat_nodes(DefaultNodes, Flattened).

	add_graph_entries([], Nodes, Nodes).
	add_graph_entries([Name-GraphNodes| Graphs], Nodes0, Nodes) :-
		(	Name == '@default' ->
			Nodes1 = Nodes0
		;	flat_nodes(GraphNodes, GraphObjects),
			(	tree_lookup(Name, Pairs0, Nodes0) ->
				true
			;	Pairs0 = ['@id'-Name]
			),
			set_pair_value('@graph', GraphObjects, Pairs0, Pairs),
			tree_insert(Nodes0, Name, Pairs, Nodes1)
		),
		add_graph_entries(Graphs, Nodes1, Nodes).

	flat_nodes(Tree, Objects) :-
		tree_values(Tree, Nodes),
		flat_node_objects(Nodes, Objects).

	flat_node_objects([], []).
	flat_node_objects([Pairs| Nodes], Objects) :-
		(	Pairs = [_] ->
			Objects = Objects1
		;	Objects = [json_object(Pairs)| Objects1]
		),
		flat_node_objects(Nodes, Objects1).

	% node map generation; the state is node_map_state(NodeMap, Counter, BlankNodeMap)

	node_map_top_level(Elements, Graph, S0, S) :-
		(	is_array(Elements) ->
			node_map_top_level_items(Elements, Graph, S0, S)
		;	is_object(Elements) ->
			node_map_element(Elements, Graph, S0, S, _)
		;	S = S0
		).

	node_map_top_level_items([], _, S, S).
	node_map_top_level_items([Element| Elements], Graph, S0, S) :-
		node_map_top_level(Element, Graph, S0, S1),
		node_map_top_level_items(Elements, Graph, S1, S).

	node_map_values([], _, S, S, []).
	node_map_values([Value| Values], Graph, S0, S, Results) :-
		(	is_array(Value) ->
			node_map_values(Value, Graph, S0, S1, Results0),
			node_map_values(Values, Graph, S1, S, Results1),
			append(Results0, Results1, Results)
		;	is_object(Value) ->
			node_map_element(Value, Graph, S0, S1, Result),
			node_map_values(Values, Graph, S1, S, Results1),
			Results = [Result| Results1]
		;	node_map_values(Values, Graph, S0, S, Results1),
			Results = [Value| Results1]
		).

	node_map_element(Element, Graph, S0, S, Result) :-
		Element = json_object(Pairs),
		(	lookup_pair_value('@value', Pairs, _) ->
			S = S0,
			Result = Element
		;	lookup_pair_value('@list', Pairs, List) ->
			ensure_array(List, Items),
			node_map_values(Items, Graph, S0, S, Results),
			Result = json_object(['@list'-Results])
		;	node_map_node(Pairs, Graph, S0, S, Id),
			Result = json_object(['@id'-Id])
		).

	node_map_node(Pairs, Graph, S0, S, Id) :-
		(	lookup_pair_value('@id', Pairs, Id0) ->
			relabel(Id0, S0, S1, Id)
		;	new_blank_node(S0, S1, Id)
		),
		ensure_node(Graph, Id, S1, S2),
		(	lookup_pair_value('@type', Pairs, Types0) ->
			ensure_array(Types0, Types1),
			relabel_all(Types1, S2, S3, Types),
			add_values(Graph, Id, '@type', Types, S3, S4)
		;	S4 = S2
		),
		(	lookup_pair_value('@index', Pairs, Index) ->
			set_index(Graph, Id, Index, S4, S5)
		;	S5 = S4
		),
		(	lookup_pair_value('@reverse', Pairs, json_object(ReversePairs)) ->
			node_map_reverse(ReversePairs, Graph, Id, S5, S6)
		;	S6 = S5
		),
		(	lookup_pair_value('@graph', Pairs, GraphItems) ->
			ensure_graph(Id, S6, S7),
			node_map_top_level(GraphItems, Id, S7, S8)
		;	S8 = S6
		),
		(	lookup_pair_value('@included', Pairs, Included) ->
			node_map_top_level(Included, Graph, S8, S9)
		;	S9 = S8
		),
		sorted_properties(Pairs, Properties),
		node_map_properties(Properties, Graph, Id, S9, S).

	sorted_properties(Pairs, Sorted) :-
		properties(Pairs, Properties),
		keysort(Properties, Sorted).

	properties([], []).
	properties([Key-Value| Pairs], Properties) :-
		(	is_keyword(Key) ->
			Properties = Properties1
		;	Properties = [Key-Value| Properties1]
		),
		properties(Pairs, Properties1).

	node_map_properties([], _, _, S, S).
	node_map_properties([Property0-Values0| Properties], Graph, Id, S0, S) :-
		relabel(Property0, S0, S1, Property),
		ensure_property(Graph, Id, Property, S1, S2),
		ensure_array(Values0, Values),
		node_map_values(Values, Graph, S2, S3, Results),
		add_values(Graph, Id, Property, Results, S3, S4),
		node_map_properties(Properties, Graph, Id, S4, S).

	list_result(json_object(Pairs)) :-
		lookup_pair_value('@list', Pairs, _).

	node_map_reverse([], _, _, S, S).
	node_map_reverse([Property0-Values0| Pairs], Graph, Id, S0, S) :-
		relabel(Property0, S0, S1, Property),
		ensure_array(Values0, Values),
		node_map_reverse_values(Values, Property, Graph, Id, S1, S2),
		node_map_reverse(Pairs, Graph, Id, S2, S).

	node_map_reverse_values([], _, _, _, S, S).
	node_map_reverse_values([Value| Values], Property, Graph, Id, S0, S) :-
		(	is_object(Value) ->
			Value = json_object(ValuePairs),
			node_map_node(ValuePairs, Graph, S0, S1, ValueId),
			add_values(Graph, ValueId, Property, [json_object(['@id'-Id])], S1, S2)
		;	S2 = S0
		),
		node_map_reverse_values(Values, Property, Graph, Id, S2, S).

	% blank node identifiers

	new_blank_node(node_map_state(NM, Counter0, BM), node_map_state(NM, Counter, BM), Id) :-
		number_codes(Counter0, Codes),
		atom_codes(Suffix, Codes),
		atom_concat('_:b', Suffix, Id),
		Counter is Counter0 + 1.

	relabel(Id0, S0, S, Id) :-
		(	is_blank_node_identifier(Id0) ->
			S0 = node_map_state(NM, _, BM),
			(	tree_lookup(Id0, Id, BM) ->
				S = S0
			;	new_blank_node(S0, node_map_state(_, Counter1, _), Id),
				tree_insert(BM, Id0, Id, BM1),
				S = node_map_state(NM, Counter1, BM1)
			)
		;	Id = Id0,
			S = S0
		).

	relabel_all([], S, S, []).
	relabel_all([Id0| Ids0], S0, S, [Id| Ids]) :-
		relabel(Id0, S0, S1, Id),
		relabel_all(Ids0, S1, S, Ids).

	% node map updates

	ensure_graph(Graph, node_map_state(NM0, C, BM), node_map_state(NM, C, BM)) :-
		(	tree_lookup(Graph, _, NM0) ->
			NM = NM0
		;	tree_insert(NM0, Graph, t, NM)
		).

	ensure_node(Graph, Id, node_map_state(NM0, C, BM), node_map_state(NM, C, BM)) :-
		(	tree_lookup(Graph, Nodes0, NM0) ->
			true
		;	Nodes0 = t
		),
		(	tree_lookup(Id, _, Nodes0) ->
			NM = NM0
		;	tree_insert(Nodes0, Id, ['@id'-Id], Nodes),
			tree_insert(NM0, Graph, Nodes, NM)
		).

	node_pairs(Graph, Id, node_map_state(NM, _, _), Pairs) :-
		tree_lookup(Graph, Nodes, NM),
		tree_lookup(Id, Pairs, Nodes).

	set_node_pairs(Graph, Id, Pairs, node_map_state(NM0, C, BM), node_map_state(NM, C, BM)) :-
		tree_lookup(Graph, Nodes0, NM0),
		tree_insert(Nodes0, Id, Pairs, Nodes),
		tree_insert(NM0, Graph, Nodes, NM).

	ensure_property(Graph, Id, Property, S0, S) :-
		node_pairs(Graph, Id, S0, Pairs0),
		(	lookup_pair_value(Property, Pairs0, _) ->
			S = S0
		;	append(Pairs0, [Property-node_values([], t)], Pairs),
			set_node_pairs(Graph, Id, Pairs, S0, S)
		).

	add_values(_, _, _, [], S, S) :-
		!.
	add_values(Graph, Id, Property, Values, S0, S) :-
		node_pairs(Graph, Id, S0, Pairs0),
		(	lookup_pair_value(Property, Pairs0, Existing) ->
			true
		;	Existing = node_values([], t)
		),
		accumulate_values(Values, Existing, All),
		set_pair_value(Property, All, Pairs0, Pairs),
		set_node_pairs(Graph, Id, Pairs, S0, S).

	% Keep first-seen order and index each value by its JSON equality key.
	% List objects represent distinct lists even when their contents are equal.

	accumulate_values([], Values, Values).
	accumulate_values([Value| Values], node_values(Reversed0, Seen0), Result) :-
		(	list_result(Value) ->
			Seen = Seen0,
			Reversed = [Value| Reversed0]
		;	canonical_form(Value, Key),
			(	tree_lookup(Key, Keys, Seen0) ->
				true
			;	Keys = []
			),
			% Some backends order distinct numeric terms as equal.
			(	member(Key, Keys) ->
				Seen = Seen0,
				Reversed = Reversed0
			;	tree_insert(Seen0, Key, [Key| Keys], Seen),
				Reversed = [Value| Reversed0]
			)
		),
		accumulate_values(Values, node_values(Reversed, Seen), Result).

	set_index(Graph, Id, Index, S0, S) :-
		node_pairs(Graph, Id, S0, Pairs0),
		(	lookup_pair_value('@index', Pairs0, Existing) ->
			(	Existing == Index ->
				S = S0
			;	throw_json_ld_error(conflicting_indexes, Id)
			)
		;	append(Pairs0, ['@index'-Index], Pairs),
			set_node_pairs(Graph, Id, Pairs, S0, S)
		).

:- end_object.
