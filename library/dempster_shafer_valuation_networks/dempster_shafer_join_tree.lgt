%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(dempster_shafer_join_tree,
	implements(join_tree_protocol),
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Immutable Dempster-Shafer join trees using unnormalized conjunctive local message passing.',
		see_also is [valuation_protocol, valuation_combination_protocol, dempster_shafer_valuation]
	]).

	:- uses(avltree, [
		as_list/2 as dictionary_as_list/2,
		insert/4 as dictionary_insert/4,
		lookup/3 as dictionary_lookup/3,
		new/1 as dictionary_new/1
	]).

	:- uses(list, [
		append/3, delete/3, length/2, member/2, memberchk/2, reverse/2, valid/1 as is_list/1
	]).

	:- uses(set, [
		intersection/3, subset/2, union/3
	]).

	:- uses(unweighted_undirected_graph(avltree), [
		connected_components/2,
		new/3 as graph_new/3
	]).

	new(Valuations, JoinTree) :-
		new(Valuations, JoinTree, []).

	new(Valuations, JoinTree, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		check_valuations(Valuations),
		factor_scopes(Valuations, Variables0, Edges0, FactorScopes, Domains),
		sort(Variables0, Variables),
		sort(Edges0, Edges),
		graph_new(Variables, Edges, Graph),
		connected_components(Graph, Components),
		(	Components = [_] ->
			true
		;	domain_error(disconnected_join_tree, Components)
		),
		^^option(elimination_order(EliminationOrder), Options),
		triangulate(EliminationOrder, Variables, Edges, EliminatedCliques),
		maximal_cliques(EliminatedCliques, MaximalCliques),
		check_maximum_clique_size(MaximalCliques, Options),
		number_cliques(MaximalCliques, 1, Cliques),
		build_junction_tree(Cliques, TreeEdges),
		check_running_intersection(Cliques, TreeEdges),
		build_clique_potentials(Cliques, Domains, FactorScopes, Valuations, Options, Potentials),
		Cliques = [Root-_| _],
		Diagnostics = [
			clique_count(CliqueCount),
			separator_count(SeparatorCount),
			largest_clique_size(LargestCliqueSize),
			factor_count(FactorCount),
			calibrated(false),
			message_count(0)
		],
		length(Cliques, CliqueCount),
		length(TreeEdges, SeparatorCount),
		length(Valuations, FactorCount),
		largest_clique_size(Cliques, 0, LargestCliqueSize),
		JoinTree = ds_join_tree(Cliques, TreeEdges, Potentials, Root, Options, Diagnostics, none).

	check_join_tree(JoinTree) :-
		JoinTree = ds_join_tree(Cliques, Edges, Potentials, Root, Options, _Diagnostics, Messages),
		!,
		^^check_options(Options),
		Cliques \== [],
		memberchk(Root-_, Cliques),
		check_tree_potentials(Cliques, Potentials),
		length(Cliques, CliqueCount),
		length(Edges, EdgeCount),
		EdgeCount =:= CliqueCount - 1,
		check_running_intersection(Cliques, Edges),
		(	Messages == none ->
			true
		;	Messages = directed_messages(_)
		).
	check_join_tree_(JoinTree) :-
		(	var(JoinTree) ->
			instantiation_error
		;	domain_error(join_tree, JoinTree)
		).

	valid_join_tree(JoinTree) :-
		catch(check_join_tree(JoinTree), _Error, fail).

	root(JoinTree, Root) :-
		join_tree_data(
			JoinTree, _Cliques, _Edges, _Potentials, Root,
			_Options, _Diagnostics, _Messages
		).

	cliques(JoinTree, Cliques) :-
		join_tree_data(
			JoinTree, Cliques, _Edges, _Potentials, _Root,
			_Options, _Diagnostics, _Messages
		).

	separators(JoinTree, Edges) :-
		join_tree_data(
			JoinTree, _Cliques, Edges, _Potentials, _Root,
			_Options, _Diagnostics, _Messages
		).

	calibrate(JoinTree, Calibrated) :-
		calibrate(JoinTree, Calibrated, []).

	calibrate(JoinTree, Calibrated, UserOptions) :-
		join_tree_data(
			JoinTree, Cliques, Edges, Potentials, Root,
			StoredOptions, Diagnostics0, Messages0
		),
		merge_join_tree_options(UserOptions, StoredOptions, Options),
		(	Messages0 == none ->
			dictionary_new(MessageDictionary0),
			collect_node(
				Root, none, Edges, Potentials, Options,
				MessageDictionary0, MessageDictionary1, _RootMessage
			),
			distribute_node(
				Root, none, Edges, Potentials, Options,
				MessageDictionary1, MessageDictionary
			),
			replace_diagnostic(calibrated(true), Diagnostics0, Diagnostics1),
			dictionary_as_list(MessageDictionary, MessagePairs),
			length(MessagePairs, MessageCount),
			replace_diagnostic(message_count(MessageCount), Diagnostics1, Diagnostics),
			Calibrated = ds_join_tree(
				Cliques, Edges, Potentials, Root,
				Options, Diagnostics, directed_messages(MessageDictionary)
			)
		;	Calibrated = JoinTree
		).

	query(JoinTree, Scope, Marginal) :-
		query(JoinTree, Scope, Marginal, []).

	query(JoinTree0, Scope0, Marginal, UserOptions) :-
		(	join_tree_data(
				JoinTree0, _Cliques, _Edges, _Potentials, _Root,
				_Options, _Diagnostics, directed_messages(_)
			) ->
			JoinTree = JoinTree0
		;	calibrate(JoinTree0, JoinTree)
		),
		join_tree_data(
			JoinTree, Cliques, Edges, Potentials, _Root,
			Options0, _Diagnostics, directed_messages(Messages)
		),
		merge_join_tree_options(UserOptions, Options0, Options),
		canonical_query_scope(Scope0, Scope),
		smallest_covering_clique(Cliques, Scope, CliqueId),
		memberchk(CliqueId-CliqueValuation, Potentials),
		tree_neighbors(CliqueId, Edges, Neighbors),
		incoming_messages(
			Neighbors, CliqueId, Messages, Incoming
		),
		combine_valuation_list([CliqueValuation| Incoming], Options, Combined),
		^^option(tolerance(Tolerance), Options),
		dempster_shafer_valuation::marginalize(
			Combined, Scope, Marginal0, [tolerance(Tolerance)]
		),
		^^option(final_rule(FinalRule), Options),
		(	FinalRule == conjunctive_rule ->
			Marginal = Marginal0
		;	FinalRule == dempster_rule ->
			dempster_shafer_valuation::normalize(
				Marginal0, Marginal, [tolerance(Tolerance)]
			)
		;	domain_error(final_rule, FinalRule)
		).

	diagnostics(JoinTree, Diagnostics) :-
		join_tree_data(
			JoinTree, _Cliques, _Edges, _Potentials, _Root,
			_Options, Diagnostics, _Messages
		).

	diagnostic(JoinTree, Diagnostic) :-
		diagnostics(JoinTree, Diagnostics),
		member(Diagnostic, Diagnostics).

	join_tree_data(
		JoinTree,
		Cliques, Edges, Potentials, Root, Options, Diagnostics, Messages
	) :-
		check_join_tree(JoinTree),
		JoinTree = ds_join_tree(
			Cliques, Edges, Potentials, Root, Options, Diagnostics, Messages
		).

	check_valuations([]).
	check_valuations([Valuation| Valuations]) :-
		dempster_shafer_valuation::check_valuation(Valuation),
		check_valuations(Valuations).

	factor_scopes(Valuations, Variables, Edges, FactorScopes, Domains) :-
		factor_scopes_(Valuations, 1, [], [], [], [], Variables, Edges0, FactorScopes, Domains),
		sort(Edges0, Edges).

	factor_scopes_([], _Index, Variables, Edges, Factors0, Domains, Variables, Edges, Factors, Domains) :-
		reverse(Factors0, Factors).
	factor_scopes_([Valuation| Valuations], Index, Variables0, Edges0, Factors0, Domains0,Variables, Edges, Factors, Domains) :-
		dempster_shafer_valuation::scope(Valuation, Scope),
		dempster_shafer_valuation::domains(Valuation, FactorDomains),
		append(Variables0, Scope, Variables1),
		complete_graph_edges(Scope, ScopeEdges),
		append(Edges0, ScopeEdges, Edges1),
		merge_global_domains(FactorDomains, Domains0, Domains1),
		Factors1 = [Index-Scope| Factors0],
		Next is Index + 1,
		factor_scopes_(Valuations, Next, Variables1, Edges1, Factors1, Domains1, Variables, Edges, Factors, Domains).

	complete_graph_edges([], []).
	complete_graph_edges([_| []], []) :-
		!.
	complete_graph_edges([Variable| Variables], Edges) :-
		complete_graph_edges_to(Variables, Variable, Current),
		complete_graph_edges(Variables, Rest),
		append(Current, Rest, Edges).

	complete_graph_edges_to([], _Variable, []).
	complete_graph_edges_to([Other| Others], Variable, [Edge| Edges]) :-
		ordered_edge(Variable, Other, Edge),
		complete_graph_edges_to(Others, Variable, Edges).

	ordered_edge(First, Second, First-Second) :-
		First @=< Second,
		!.
	ordered_edge(First, Second, Second-First) :-
		First @> Second.

	merge_global_domains([], Domains0, Domains0).
	merge_global_domains([Variable-Values| Domains], Domains0, Merged) :-
		(	memberchk(Variable-Existing, Domains0) ->
			(	Existing == Values ->
				Domains1 = Domains0
			;	consistency_error(variable_domain, Existing, Values)
			)
		;	Domains1 = [Variable-Values| Domains0]
		),
		merge_global_domains(Domains, Domains1, Merged).

	triangulate(_Order, [], _Edges, []) :-
		!.
	triangulate(Order, Variables, Edges, [Clique| Cliques]) :-
		choose_elimination_variable(Order, Variables, Edges, Variable),
		neighbor_vertices(Edges, Variable, Neighbors),
		sort([Variable| Neighbors], Clique),
		fill_edges(Neighbors, FillEdges),
		append(Edges, FillEdges, Filled0),
		sort(Filled0, Filled),
		remove_vertex_edges(Filled, Variable, RemainingEdges),
		delete(Variables, Variable, RemainingVariables),
		triangulate(Order, RemainingVariables, RemainingEdges, Cliques).

	choose_elimination_variable(Order, Variables, Edges, Variable) :-
		elimination_keys(Variables, Order, Edges, Keys),
		keysort(Keys, [_-Variable| _]).

	elimination_keys([], _Order, _Edges, []).
	elimination_keys([Variable| Variables], Order, Edges, [Score-Variable| Keys]) :-
		neighbor_vertices(Edges, Variable, Neighbors),
		length(Neighbors, Degree),
		(	Order == min_fill ->
			missing_fill_edges(Neighbors, Edges, 0, Fill),
			Score = Fill-Degree
		;	Order == min_degree ->
			Score = Degree
		;	Order == input_order ->
			Score = Variable
		;	domain_error(elimination_order, Order)
		),
		elimination_keys(Variables, Order, Edges, Keys).

	neighbor_vertices([], _Variable, []).
	neighbor_vertices([Variable-Other| Edges], Variable, [Other| Neighbors]) :-
		!,
		neighbor_vertices(Edges, Variable, Neighbors).
	neighbor_vertices([Other-Variable| Edges], Variable, [Other| Neighbors]) :-
		!,
		neighbor_vertices(Edges, Variable, Neighbors).
	neighbor_vertices([_| Edges], Variable, Neighbors) :-
		neighbor_vertices(Edges, Variable, Neighbors).

	fill_edges([], []).
	fill_edges([Variable| Variables], Edges) :-
		fill_edges_to(Variables, Variable, Current),
		fill_edges(Variables, Rest),
		append(Current, Rest, Edges).

	fill_edges_to([], _Variable, []).
	fill_edges_to([Other| Others], Variable, [Edge| Edges]) :-
		ordered_edge(Variable, Other, Edge),
		fill_edges_to(Others, Variable, Edges).

	missing_fill_edges([], _Edges, Missing, Missing).
	missing_fill_edges([_| []], _Edges, Missing, Missing) :-
		!.
	missing_fill_edges([Variable| Variables], Edges, Missing0, Missing) :-
		missing_fill_edges_to(Variables, Variable, Edges, 0, Current),
		Missing1 is Missing0 + Current,
		missing_fill_edges(Variables, Edges, Missing1, Missing).

	missing_fill_edges_to([], _Variable, _Edges, Missing, Missing).
	missing_fill_edges_to([Other| Others], Variable, Edges, Missing0, Missing) :-
		ordered_edge(Variable, Other, Edge),
		(	memberchk(Edge, Edges) ->
			Missing1 = Missing0
		;	Missing1 is Missing0 + 1
		),
		missing_fill_edges_to(Others, Variable, Edges, Missing1, Missing).

	remove_vertex_edges([], _Variable, []).
	remove_vertex_edges([Variable-_| Edges], Variable, Remaining) :-
		!,
		remove_vertex_edges(Edges, Variable, Remaining).
	remove_vertex_edges([_-Variable| Edges], Variable, Remaining) :-
		!,
		remove_vertex_edges(Edges, Variable, Remaining).
	remove_vertex_edges([Edge| Edges], Variable, [Edge| Remaining]) :-
		remove_vertex_edges(Edges, Variable, Remaining).

	maximal_cliques(Cliques0, Maximal) :-
		sort(Cliques0, Cliques),
		maximal_cliques_(Cliques, Cliques, Maximal0),
		sort(Maximal0, Maximal).

	maximal_cliques_([], _All, []).
	maximal_cliques_([Clique| Cliques], All, Maximal) :-
		(	dominated_clique(Clique, All) ->
			Maximal = Rest
		;	Maximal = [Clique| Rest]
		),
		maximal_cliques_(Cliques, All, Rest).

	dominated_clique(Clique, [Other| Cliques]) :-
		(	Other \== Clique,
			subset(Clique, Other) ->
			true
		;	dominated_clique(Clique, Cliques)
		).

	check_maximum_clique_size(Cliques, Options) :-
		^^option(maximum_clique_size(Maximum), Options),
		check_maximum_clique_size_(Cliques, Maximum).

	check_maximum_clique_size_([], _Maximum).
	check_maximum_clique_size_([Clique| Cliques], Maximum) :-
		length(Clique, Size),
		(	Size =< Maximum ->
			true
		;	domain_error(maximum_clique_size, Clique-Size)
		),
		check_maximum_clique_size_(Cliques, Maximum).

	number_cliques([], _Index, []).
	number_cliques([Clique| Cliques], Index, [Index-Clique| Numbered]) :-
		Next is Index + 1,
		number_cliques(Cliques, Next, Numbered).

	build_junction_tree([_], []) :-
		!.
	build_junction_tree(Cliques, TreeEdges) :-
		candidate_edges(Cliques, Candidates0),
		keysort(Candidates0, Candidates),
		build_junction_tree_(Candidates, [], TreeEdges0),
		sort(TreeEdges0, TreeEdges),
		length(Cliques, CliqueCount),
		length(TreeEdges, EdgeCount),
		(	EdgeCount =:= CliqueCount - 1 ->
			true
		;	domain_error(disconnected_join_tree, TreeEdges)
		).

	candidate_edges([], []).
	candidate_edges([Clique| Cliques], Candidates) :-
		candidate_edges_to(Cliques, Clique, Current),
		candidate_edges(Cliques, Rest),
		append(Current, Rest, Candidates).

	candidate_edges_to([], _Clique, []).
	candidate_edges_to([Id2-Scope2| Cliques], Id1-Scope1, [Negative-Id1-Id2-Separator| Candidates]) :-
		intersection(Scope1, Scope2, Separator),
		length(Separator, Weight),
		Negative is -Weight,
		candidate_edges_to(Cliques, Id1-Scope1, Candidates).

	build_junction_tree_([], TreeEdges, TreeEdges).
	build_junction_tree_([_-Id1-Id2-Separator| Candidates], TreeEdges0, TreeEdges) :-
		(	tree_path(Id1, Id2, TreeEdges0) ->
			TreeEdges1 = TreeEdges0
		;	TreeEdges1 = [edge(Id1, Id2, Separator)| TreeEdges0]
		),
		build_junction_tree_(Candidates, TreeEdges1, TreeEdges).

	check_running_intersection(Cliques, Edges) :-
		all_variables(Cliques, Variables),
		check_running_intersection_(Variables, Cliques, Edges).

	all_variables(Cliques, Variables) :-
		all_variables_(Cliques, [], Variables).

	all_variables_([], Variables, Variables).
	all_variables_([_-Scope| Cliques], Variables0, Variables) :-
		union(Variables0, Scope, Variables1),
		all_variables_(Cliques, Variables1, Variables).

	check_running_intersection_([], _Cliques, _Edges).
	check_running_intersection_([Variable| Variables], Cliques, Edges) :-
		containing_cliques(Cliques, Variable, Containing),
		(	Containing = [First| _] ->
			reachable_cliques(First, Containing, Edges, [], Reached),
			sort(Containing, SortedContaining),
			sort(Reached, SortedReached),
			(	SortedContaining == SortedReached ->
				true
			;	domain_error(running_intersection, Variable)
			)
		;	true
		),
		check_running_intersection_(Variables, Cliques, Edges).

	containing_cliques([], _Variable, []).
	containing_cliques([Id-Scope| Cliques], Variable, Containing) :-
		(	member(Variable, Scope) ->
			Containing = [Id| Rest]
		;	Containing = Rest
		),
		containing_cliques(Cliques, Variable, Rest).

	reachable_cliques(Id, Allowed, Edges, Seen0, Seen) :-
		(	member(Id, Seen0) ->
			Seen = Seen0
		;	Seen1 = [Id| Seen0],
			tree_neighbors(Id, Edges, Neighbors),
			reachable_neighbors(Neighbors, Allowed, Edges, Seen1, Seen)
		).

	reachable_neighbors([], _Allowed, _Edges, Seen, Seen).
	reachable_neighbors([Neighbor| Neighbors], Allowed, Edges, Seen0, Seen) :-
		(	member(Neighbor, Allowed) ->
			reachable_cliques(Neighbor, Allowed, Edges, Seen0, Seen1)
		;	Seen1 = Seen0
		),
		reachable_neighbors(Neighbors, Allowed, Edges, Seen1, Seen).

	build_clique_potentials(Cliques, Domains, FactorScopes, Valuations, Options, Potentials) :-
		initial_clique_potentials(Cliques, Domains, EmptyPotentials),
		assign_valuations(FactorScopes, 1, Valuations, Cliques, Domains, EmptyPotentials, Options, Potentials).

	initial_clique_potentials([], _Domains, []).
	initial_clique_potentials([Id-Scope| Cliques], Domains, [Id-Identity| Potentials]) :-
		restrict_domains(Scope, Domains, CliqueDomains),
		full_constraint(Scope, CliqueDomains, Constraint),
		dempster_shafer_valuation::valuation_new(Scope, CliqueDomains, [Constraint-1.0], Identity),
		initial_clique_potentials(Cliques, Domains, Potentials).

	assign_valuations([], _Index, [], _Cliques, _Domains, Potentials, _Options, Potentials).
	assign_valuations([Index-Scope| Factors], Index, [Valuation| Valuations], Cliques, Domains, Potentials0, Options, Potentials) :-
		smallest_covering_clique(Cliques, Scope, CliqueId),
		memberchk(CliqueId-Local, Potentials0),
		^^option(tolerance(Tolerance), Options),
		^^option(maximum_focal_elements(Maximum), Options),
		dempster_shafer_valuation::combine(Local, Valuation, Combined, [tolerance(Tolerance)]),
		dempster_shafer_valuation::focal_constraints(Combined, FocalConstraints),
		length(FocalConstraints, FocalCount),
		(	FocalCount =< Maximum ->
			true
		;	domain_error(maximum_focal_elements, FocalCount)
		),
		replace_pair(Potentials0, CliqueId-Local, CliqueId-Combined, Potentials1),
		Next is Index + 1,
		assign_valuations(Factors, Next, Valuations, Cliques, Domains, Potentials1, Options, Potentials).

	restrict_domains([], _Domains, []).
	restrict_domains([Variable| Variables], Domains, [Variable-Values| Restricted]) :-
		memberchk(Variable-Values, Domains),
		restrict_domains(Variables, Domains, Restricted).

	full_constraint([], _Domains, []).
	full_constraint([Variable| Variables], Domains, [Variable-Values| Constraint]) :-
		memberchk(Variable-Values, Domains),
		full_constraint(Variables, Domains, Constraint).

	smallest_covering_clique(Cliques, Scope, CliqueId) :-
		covering_clique_keys(Cliques, Scope, Keys0),
		keysort(Keys0, Keys),
		(	Keys = [_-CliqueId| _] ->
			true
		;	domain_error(query_scope, Scope)
		).

	covering_clique_keys([], _Scope, []).
	covering_clique_keys([Id-CliqueScope| Cliques], Scope, Keys) :-
		(	subset(Scope, CliqueScope) ->
			length(CliqueScope, Size),
			Keys = [Size-Id| Rest]
		;	Keys = Rest
		),
		covering_clique_keys(Cliques, Scope, Rest).

	collect_node(Node, Parent, Edges, Potentials, Options, Messages0, Messages, Sent) :-
		tree_neighbors_except(Node, Parent, Edges, Children),
		collect_children(
			Children, Node, Edges, Potentials, Options,
			Messages0, Messages1, ChildMessages
		),
		memberchk(Node-Local, Potentials),
		combine_valuation_list([Local| ChildMessages], Options, Combined),
		(	Parent == none ->
			Messages = Messages1,
			Sent = none
		;	separator(Node, Parent, Edges, Separator),
			^^option(tolerance(Tolerance), Options),
			dempster_shafer_valuation::marginalize(
				Combined, Separator, Sent, [tolerance(Tolerance)]
			),
			dictionary_insert(
				Messages1, [Node, Parent], Sent, Messages
			)
		).

	collect_children([], _Parent, _Edges, _Potentials, _Options, Messages, Messages, []).
	collect_children([Child| Children], Parent, Edges, Potentials, Options, Messages0, Messages, [ChildMessage| ChildMessages]) :-
		collect_node(Child, Parent, Edges, Potentials, Options, Messages0, Messages1, ChildMessage),
		collect_children(Children, Parent, Edges, Potentials, Options, Messages1, Messages, ChildMessages).

	distribute_node(Node, Parent, Edges, Potentials, Options, Messages0, Messages) :-
		tree_neighbors_except(Node, Parent, Edges, Children),
		distribute_children(Children, Node, Parent, Edges, Potentials, Options, Messages0, Messages).

	distribute_children([], _Node, _Parent, _Edges, _Potentials, _Options, Messages, Messages).
	distribute_children([Child| Children], Node, Parent, Edges, Potentials, Options, Messages0, Messages) :-
		memberchk(Node-Local, Potentials),
		tree_neighbors(Node, Edges, Neighbors),
		incoming_messages_except(Neighbors, Node, Child, Messages0, Incoming),
		combine_valuation_list([Local| Incoming], Options, Combined),
		separator(Node, Child, Edges, Separator),
		^^option(tolerance(Tolerance), Options),
		dempster_shafer_valuation::marginalize(Combined, Separator, Message, [tolerance(Tolerance)]),
		dictionary_insert(Messages0, [Node, Child], Message, Messages1),
		distribute_node(Child, Node, Edges, Potentials, Options, Messages1, Messages2),
		distribute_children(Children, Node, Parent, Edges, Potentials, Options, Messages2, Messages).

	incoming_messages([], _Node, _Messages, []).
	incoming_messages([Neighbor| Neighbors], Node, Messages, Incoming) :-
		(	dictionary_lookup([Neighbor, Node], Message, Messages) ->
			Incoming = [Message| Rest]
		;	Incoming = Rest
		),
		incoming_messages(Neighbors, Node, Messages, Rest).

	incoming_messages_except([], _Node, _Except, _Messages, []).
	incoming_messages_except([Neighbor| Neighbors], Node, Except, Messages, Incoming) :-
		(	Neighbor =:= Except ->
			Incoming = Rest
		;	dictionary_lookup([Neighbor, Node], Message, Messages) ->
			Incoming = [Message| Rest]
		;	Incoming = Rest
		),
		incoming_messages_except(Neighbors, Node, Except, Messages, Rest).

	combine_valuation_list([Valuation], _Options, Valuation) :-
		!.
	combine_valuation_list([Valuation1, Valuation2| Valuations], Options, Combined) :-
		^^option(tolerance(Tolerance), Options),
		dempster_shafer_valuation::combine(
			Valuation1, Valuation2, Combined0, [tolerance(Tolerance)]
		),
		(	Valuations == [] ->
			Combined = Combined0
		;	combine_valuation_list([Combined0| Valuations], Options, Combined)
		).

	tree_neighbors(Node, Edges, Neighbors) :-
		findall(
			Other,
			(	member(edge(Node, Other, _), Edges)
			;	member(edge(Other, Node, _), Edges)
			),
			Neighbors0
		),
		sort(Neighbors0, Neighbors).

	tree_neighbors_except(Node, Parent, Edges, Neighbors) :-
		tree_neighbors(Node, Edges, All),
		(	Parent == none ->
			Neighbors = All
		;	delete(All, Parent, Neighbors)
		).

	separator(Node1, Node2, Edges, Separator) :-
		(	member(edge(Node1, Node2, Separator), Edges) ->
			true
		;	memberchk(edge(Node2, Node1, Separator), Edges)
		).

	tree_path(Node, Node, _Edges) :-
		!.
	tree_path(Node1, Node2, Edges) :-
		tree_path_(Node1, Node2, Edges, [], _Seen).

	tree_path_(Node, Target, Edges, Seen, [Node| Seen]) :-
		tree_neighbors(Node, Edges, Neighbors),
		member(Target, Neighbors),
		!.
	tree_path_(Node, Target, Edges, Seen0, Seen) :-
		tree_neighbors(Node, Edges, Neighbors),
		member(Neighbor, Neighbors),
		\+ member(Neighbor, Seen0),
		tree_path_(Neighbor, Target, Edges, [Node| Seen0], Seen).

	check_tree_potentials([], []).
	check_tree_potentials([Id-_| Cliques], [Id-Valuation| Potentials]) :-
		dempster_shafer_valuation::check_valuation(Valuation),
		check_tree_potentials(Cliques, Potentials).

	largest_clique_size([], Largest, Largest).
	largest_clique_size([_-Scope| Cliques], Largest0, Largest) :-
		length(Scope, Size),
		(	Size > Largest0 ->
			Largest1 = Size
		;	Largest1 = Largest0
		),
		largest_clique_size(Cliques, Largest1, Largest).

	replace_pair([], _Old, _New, []).
	replace_pair([Old| Pairs], Old, New, [New| Pairs]) :-
		!.
	replace_pair([Pair| Pairs], Old, New, [Pair| Updated]) :-
		replace_pair(Pairs, Old, New, Updated).

	replace_diagnostic(Diagnostic, Diagnostics0, Diagnostics) :-
		functor(Diagnostic, Functor, _),
		remove_diagnostic(Diagnostics0, Functor, Remaining),
		Diagnostics = [Diagnostic| Remaining].

	remove_diagnostic([], _Functor, []).
	remove_diagnostic([Diagnostic| Diagnostics], Functor, Remaining) :-
		functor(Diagnostic, Functor, _),
		!,
		remove_diagnostic(Diagnostics, Functor, Remaining).
	remove_diagnostic([Diagnostic| Diagnostics], Functor, [Diagnostic| Remaining]) :-
		remove_diagnostic(Diagnostics, Functor, Remaining).

	merge_join_tree_options(UserOptions, StoredOptions, Options) :-
		^^check_options(UserOptions),
		append(UserOptions, StoredOptions, CombinedOptions),
		^^merge_options(CombinedOptions, Options).

	canonical_query_scope(Scope0, Scope) :-
		(	var(Scope0) ->
			instantiation_error
		;	\+ is_list(Scope0) ->
			type_error(list, Scope0)
		;	Scope0 == [] ->
			domain_error(non_empty_list, Scope0)
		;	true
		),
		canonical_query_scope_(Scope0, []),
		sort(Scope0, Scope).

	canonical_query_scope_([], _Seen).
	canonical_query_scope_([Variable| Variables], Seen) :-
		(	atom(Variable) ->
			true
		;	var(Variable) ->
			instantiation_error
		;	type_error(atom, Variable)
		),
		(	member(Variable, Seen) ->
			domain_error(duplicate_valuation, Variable)
		;	true
		),
		canonical_query_scope_(Variables, [Variable| Seen]).

	valid_option(elimination_order(Order)) :-
		once((Order == min_fill; Order == min_degree; Order == input_order)).
	valid_option(maximum_clique_size(Maximum)) :-
		integer(Maximum),
		Maximum > 0.
	valid_option(maximum_focal_elements(Maximum)) :-
		integer(Maximum),
		Maximum > 0.
	valid_option(tolerance(Tolerance)) :-
		number(Tolerance),
		Tolerance > 0.0.
	valid_option(final_rule(Rule)) :-
		once((Rule == conjunctive_rule; Rule == dempster_rule)).

	default_option(elimination_order(min_fill)).
	default_option(maximum_clique_size(12)).
	default_option(maximum_focal_elements(100000)).
	default_option(tolerance(1.0e-9)).
	default_option(final_rule(dempster_rule)).

:- end_object.
