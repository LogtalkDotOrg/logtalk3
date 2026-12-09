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


:- object(json_ld_framing,
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-08,
		comment is 'Internal JSON-LD 1.1 framing algorithm. Not part of the public API of the ``json_ld`` library.'
	]).

	:- uses(json_ld_utils, [
		throw_json_ld_error/2, is_keyword/1, is_object/1, is_array/1, ensure_array/2, lookup_pair_value/3, set_pair_value/4,
		delete_pair/3, is_blank_node_identifier/1
	]).

	:- uses(json_ld_contexts, [
		expand_iri/5, initial_context/2, process_context/9
	]).

	:- uses(avltree, [
		lookup/3 as tree_lookup/3, as_list/2 as tree_list/2
	]).

	:- uses(list, [
		append/3, member/2, memberchk/2, valid/1 as is_list/1
	]).

	:- public(frame_document/5).
	:- mode(frame_document(+term, +term, +term, -term, +list), one_or_error).
	:- info(frame_document/5, [
		comment is 'Frames a document (in the canonical representation) using a frame, given the base IRI and the options.',
		argnames is ['Document', 'Frame', 'Base', 'Framed', 'Options'],
		exceptions is [
			'The frame is not a valid frame' - domain_error(json_ld_invalid_frame, 'Frame'),
			'A framing flag has an invalid value' - domain_error(json_ld_invalid_embed_value, 'Value'),
			'The document or a context violates a JSON-LD 1.1 context processing, expansion, or compaction rule' - domain_error('json_ld_Code', 'Culprit')
		]
	]).

	frame_document(Input, Frame, Base, Framed, Options) :-
		json_ld_expansion::expand_document(Input, Base, Expanded, Options),
		(	is_object(Frame) ->
			true
		;	is_array(Frame) ->
			true
		;	throw_json_ld_error(invalid_frame, Frame)
		),
		^^option(frame_base(FrameBase), Options, frame_base(Base)),
		(	^^option(frame_context_url(FrameContextURL), Options, frame_context_url(none)),
			FrameContextURL \== none ->
			FrameExpansionOptions = [frame_expansion(true), context_url(FrameContextURL), ordered(false)| Options]
		;	FrameExpansionOptions = [frame_expansion(true), context_url(none), ordered(false)| Options]
		),
		json_ld_expansion::expand_document(Frame, FrameBase, ExpandedFrames, FrameExpansionOptions),
		(	ExpandedFrames = [FrameObject| Rest] ->
			(	Rest == [] ->
				true
			;	throw_json_ld_error(invalid_frame, Frame)
			)
		;	FrameObject = json_object([])
		),
		(	is_object(FrameObject) ->
			true
		;	throw_json_ld_error(invalid_frame, Frame)
		),
		validate_frame(FrameObject),
		json_ld_node_maps::generate_node_map(Expanded, NodeMap),
		top_flags(Flags, Options),
		frame_graph_selection(Frame, FrameBase, GraphSelection, Options),
		frame_top(FrameObject, GraphSelection, NodeMap, Flags, Results0),
		(	^^option(prune_blank_node_identifiers(false), Options) ->
			Results = Results0
		;	prune_blank_nodes(Results0, Results)
		),
		(	is_object(Frame),
			object_context(Frame, ContextValue) ->
			true
		;	ContextValue = none
		),
		initial_context(Base, Initial),
		(	ContextValue == none ->
			Active = Initial
		;	process_context(Initial, ContextValue, FrameBase, [], false, true, false, Active, Options)
		),
		(	ContextValue == none ->
			ContextOutput = none
		;	ContextOutput = ContextValue
		),
		json_ld_compaction::compact_document(Results, Active, ContextOutput, Compacted0, Options),
		unpreserve(Compacted0, Compacted1),
		json_ld_compaction::make_compaction_context(Active, CompactionContext),
		json_ld_compaction::compact_iri(CompactionContext, '@graph', none, true, false, GraphAlias, Options),
		(	^^option(omit_graph(false), Options) ->
			ensure_graph(Compacted1, GraphAlias, Framed)
		;	Framed = Compacted1
		).

	validate_frame(Value) :-
		(	is_object(Value) ->
			Value = json_object(Pairs),
			validate_frame_pairs(Pairs)
		;	is_list(Value) ->
			validate_frame_list(Value)
		;	true
		).

	validate_frame_list([]).
	validate_frame_list([Value| Values]) :-
		validate_frame(Value),
		validate_frame_list(Values).

	validate_frame_pairs([]).
	validate_frame_pairs([Key-Value| Pairs]) :-
		(	( Key == '@id'; Key == '@type' ) ->
			ensure_array(Value, Items),
			validate_frame_iris(Items, Value)
		;	validate_frame(Value)
		),
		validate_frame_pairs(Pairs).

	validate_frame_iris([], _).
	validate_frame_iris([Item| Items], Value) :-
		(	atom(Item),
			is_blank_node_identifier(Item) ->
			throw_json_ld_error(invalid_frame, Value)
		;	true
		),
		validate_frame_iris(Items, Value).

	object_context(json_object(Pairs), Context) :-
		lookup_pair_value('@context', Pairs, Context).

	ensure_graph(Result0, GraphAlias, Result) :-
		(	is_object(Result0),
			Result0 = json_object(Pairs),
			lookup_pair_value(GraphAlias, Pairs, Graph) ->
			(	is_list(Graph) ->
				Result = Result0
			;	set_pair_value(GraphAlias, [Graph], Pairs, Pairs1),
				Result = json_object(Pairs1)
			)
		;	Result0 = json_object(Pairs0),
			lookup_pair_value('@context', Pairs0, ContextEntry) ->
			delete_pair('@context', Pairs0, Pairs1),
			(	Pairs1 == [] ->
				Result = json_object(['@context'-ContextEntry, GraphAlias-[]])
			;	Result = json_object(['@context'-ContextEntry, GraphAlias-[json_object(Pairs1)]])
			)
		;	Result0 == json_object([]) ->
			Result = json_object([GraphAlias-[]])
		;	is_list(Result0) ->
			Result = json_object([GraphAlias-Result0])
		;	Result = json_object([GraphAlias-[Result0]])
		).

	% framing flags: framing_flags(Embed, Explicit, RequireAll, OmitDefault)

	top_flags(framing_flags(Embed, Explicit, RequireAll, OmitDefault), Options) :-
		^^option(embed(Embed0), Options),
		normalize_option_embed(Embed0, Embed),
		^^option(explicit(Explicit), Options),
		^^option(require_all(RequireAll), Options),
		^^option(omit_default(OmitDefault), Options).

	normalize_option_embed(Value, Embed) :-
		normalize_embed(Value, Embed).

	% the strings "true" and "false" are accepted for compatibility with JSON-LD 1.0 frames
	normalize_embed(true, '@once') :-
		!.
	normalize_embed(false, '@never') :-
		!.
	normalize_embed(json_literal(true), '@once') :-
		!.
	normalize_embed(json_literal(false), '@never') :-
		!.
	normalize_embed('@last', '@once') :-
		!.
	normalize_embed('@always', '@always') :-
		!.
	normalize_embed('@never', '@never') :-
		!.
	normalize_embed('@once', '@once') :-
		!.
	normalize_embed(Value, _) :-
		throw_json_ld_error(invalid_embed_value, Value).

	frame_flags(Pairs, framing_flags(Embed0, Explicit0, RequireAll0, OmitDefault0), framing_flags(Embed, Explicit, RequireAll, OmitDefault)) :-
		(	flag_value(Pairs, '@embed', Value) ->
			normalize_embed(Value, Embed)
		;	Embed = Embed0
		),
		boolean_flag(Pairs, '@explicit', Explicit0, Explicit),
		boolean_flag(Pairs, '@requireAll', RequireAll0, RequireAll),
		boolean_flag(Pairs, '@omitDefault', OmitDefault0, OmitDefault).

	boolean_flag(Pairs, Key, Default, Value) :-
		(	flag_value(Pairs, Key, Raw) ->
			(	( Raw == json_literal(true); Raw == true ) ->
				Value = true
			;	( Raw == json_literal(false); Raw == false ) ->
				Value = false
			;	throw_json_ld_error(framing_boolean, Raw)
			)
		;	Value = Default
		).

	flag_value(Pairs, Key, Value) :-
		lookup_pair_value(Key, Pairs, Raw),
		unwrap_value(Raw, Value).

	unwrap_value(Raw, Value) :-
		(	is_list(Raw),
			Raw = [First| _] ->
			unwrap_value(First, Value)
		;	Raw = json_object(ValuePairs),
			lookup_pair_value('@value', ValuePairs, Value0) ->
			Value = Value0
		;	Value = Raw
		).

	% node map access

	node_pairs(Graph, Id, NodeMap, Pairs) :-
		tree_lookup(Graph, Nodes, NodeMap),
		tree_lookup(Id, Pairs, Nodes).

	graph_ids(Graph, NodeMap, Ids) :-
		(	tree_lookup(Graph, Nodes, NodeMap) ->
			tree_list(Nodes, Pairs),
			pair_keys(Pairs, Ids)
		;	Ids = []
		).

	pair_keys([], []).
	pair_keys([Key-_| Pairs], [Key| Keys]) :-
		pair_keys(Pairs, Keys).

	% framing algorithm; the state is framing_state(Graph, NodeMap, Flags, Stack, Uniques)

	% the default graph is framed when the frame has a top-level key that expands to @graph;
	% otherwise the merged graph is framed
	frame_graph_selection(Frame, Base, GraphSelection, Options) :-
		(	is_object(Frame),
			Frame = json_object(Pairs),
			frame_context_expansion(Pairs, Base, Active, Options),
			member(Key-_, Pairs),
			atom(Key),
			expand_iri(Active, Key, false, true, '@graph') ->
			GraphSelection = default_graph
		;	GraphSelection = merged_graph
		).

	frame_context_expansion(Pairs, Base, Active, Options) :-
		initial_context(Base, Initial),
		(	lookup_pair_value('@context', Pairs, ContextValue) ->
			process_context(Initial, ContextValue, Base, [], false, true, false, Active, Options)
		;	Active = Initial
		).

	frame_top(Frame, GraphSelection, NodeMap, Flags0, Results) :-
		Frame = json_object(FramePairs),
		frame_flags(FramePairs, Flags0, Flags),
		(	GraphSelection == default_graph ->
			Graph = '@default',
			NodeMap1 = NodeMap
		;	Graph = '@merged',
			merge_graphs(NodeMap, NodeMap1)
		),
		graph_ids(Graph, NodeMap1, Ids),
		matching_ids(Ids, Graph, NodeMap1, Frame, Flags, Matches),
		frame_top_nodes(Matches, Frame, Graph, NodeMap1, Flags0, Results).

	% merges the nodes of all the graphs into a single graph
	merge_graphs(NodeMap0, NodeMap) :-
		tree_list(NodeMap0, Graphs),
		merge_graph_list(Graphs, [], Merged),
		avltree::as_dictionary(Merged, MergedTree),
		avltree::insert(NodeMap0, '@merged', MergedTree, NodeMap).

	merge_graph_list([], Nodes, Nodes).
	merge_graph_list([_-Tree| Graphs], Nodes0, Nodes) :-
		tree_list(Tree, GraphNodes),
		merge_nodes(GraphNodes, Nodes0, Nodes1),
		merge_graph_list(Graphs, Nodes1, Nodes).

	merge_nodes([], Nodes, Nodes).
	merge_nodes([Id-Pairs| GraphNodes], Nodes0, Nodes) :-
		(	lookup_pair_value(Id, Nodes0, Pairs0) ->
			merge_node_pairs(Pairs, Pairs0, Pairs1),
			set_pair_value(Id, Pairs1, Nodes0, Nodes1)
		;	append(Nodes0, [Id-Pairs], Nodes1)
		),
		merge_nodes(GraphNodes, Nodes1, Nodes).

	merge_node_pairs([], Pairs, Pairs).
	merge_node_pairs([Key-Values| Pairs], Pairs0, Merged) :-
		(	Key == '@id' ->
			Pairs1 = Pairs0
		;	lookup_pair_value(Key, Pairs0, Values0) ->
			json_ld_utils::append_missing_values(Values0, Values, Values1),
			set_pair_value(Key, Values1, Pairs0, Pairs1)
		;	append(Pairs0, [Key-Values], Pairs1)
		),
		merge_node_pairs(Pairs, Pairs1, Merged).

	% each matched subject is framed independently of the other matched subjects
	frame_top_nodes([], _, _, _, _, []).
	frame_top_nodes([Id| Ids], Frame, Graph, NodeMap, Flags, [Output| Outputs]) :-
		frame_node(Id, Frame, framing_state(Graph, NodeMap, Flags, [], []), _, Output),
		frame_top_nodes(Ids, Frame, Graph, NodeMap, Flags, Outputs).

	% frames the subjects of nested graphs and included blocks sharing the record of the nodes
	% already embedded; subjects already embedded in a previous sibling are not output again
	frame_subjects([], _, State, State, []).
	frame_subjects([Id| Ids], Frame, State0, State, Outputs) :-
		State0 = framing_state(_, _, _, _, Uniques),
		(	memberchk(Id, Uniques) ->
			State1 = State0,
			Outputs = Outputs1
		;	frame_node(Id, Frame, State0, State1, Output),
			Outputs = [Output| Outputs1]
		),
		frame_subjects(Ids, Frame, State1, State, Outputs1).

	matching_ids([], _, _, _, _, []).
	matching_ids([Id| Ids], Graph, NodeMap, Frame, Flags, Matches) :-
		node_pairs(Graph, Id, NodeMap, Pairs),
		Flags = framing_flags(_, _, RequireAll, _),
		Frame = json_object(FramePairs),
		boolean_flag(FramePairs, '@requireAll', RequireAll, FrameRequireAll),
		(	filter_node(Id, Pairs, FramePairs, FrameRequireAll, Graph, NodeMap) ->
			Matches = [Id| Matches1]
		;	Matches = Matches1
		),
		matching_ids(Ids, Graph, NodeMap, Frame, Flags, Matches1).

	% frame matching algorithm

	filter_node(Id, NodePairs, FramePairs, RequireAll, Graph, NodeMap) :-
		matching_entries(FramePairs, Entries),
		(	Entries == [] ->
			true
		;	entry_results(Entries, Id, NodePairs, Graph, NodeMap, RequireAll, Results),
			Results \== abort,
			(	RequireAll == true ->
				all_true(Results)
			;	memberchk(true, Results)
			)
		).

	matching_entries([], []).
	matching_entries([Key-Value| Pairs], Entries) :-
		(	( Key == '@id'; Key == '@type'; \+ is_keyword(Key) ) ->
			Entries = [Key-Value| Entries1]
		;	Entries = Entries1
		),
		matching_entries(Pairs, Entries1).

	% fails (aborting the match) when an @id or @type entry does not match or a match none entry has values
	entry_results([], _, _, _, _, _, []).
	entry_results([Key-Value| Entries], Id, NodePairs, Graph, NodeMap, RequireAll, Results) :-
		(	Key == '@id' ->
			id_matches(Id, Value),
			Results = [true| Results1]
		;	Key == '@type' ->
			type_matches(Value, NodePairs),
			Results = [true| Results1]
		;	property_result(Key, Value, NodePairs, Graph, NodeMap, RequireAll, Result),
			Result \== abort,
			Results = [Result| Results1]
		),
		entry_results(Entries, Id, NodePairs, Graph, NodeMap, RequireAll, Results1).

	id_matches(Id, FrameIds) :-
		ensure_array(FrameIds, Array),
		member(FrameId, Array),
		(	FrameId = json_object([])
		;	FrameId == Id
		),
		!.

	all_true([]).
	all_true([true| Results]) :-
		all_true(Results).

	type_matches(FrameTypes0, NodePairs) :-
		ensure_array(FrameTypes0, FrameTypes),
		(	lookup_pair_value('@type', NodePairs, NodeTypes) ->
			true
		;	NodeTypes = []
		),
		(	FrameTypes == [] ->
			NodeTypes == []
		;	member(json_object(DefaultPairs), FrameTypes),
			lookup_pair_value('@default', DefaultPairs, _) ->
			true
		;	member(json_object([]), FrameTypes) ->
			NodeTypes \== []
		;	member(Type, FrameTypes),
			memberchk(Type, NodeTypes)
		),
		!.

	property_result(Key, FrameValue0, NodePairs, Graph, NodeMap, RequireAll, Result) :-
		ensure_array(FrameValue0, Patterns),
		(	lookup_pair_value(Key, NodePairs, NodeValues0) ->
			ensure_array(NodeValues0, NodeValues)
		;	NodeValues = []
		),
		(	Patterns == [] ->
			(	NodeValues == [] ->
				Result = true
			;	Result = abort
			)
		;	Patterns = [Pattern| _],
			pattern_result(Pattern, NodeValues, Graph, NodeMap, RequireAll, Result)
		).

	pattern_result(Pattern, NodeValues, Graph, NodeMap, RequireAll, Result) :-
		(	is_object(Pattern) ->
			Pattern = json_object(PatternPairs),
			non_framing_pairs(PatternPairs, Rest),
			(	Rest = ['@list'-ListPatterns] ->
				(	member(NodeValue, NodeValues),
					is_object(NodeValue),
					NodeValue = json_object(ListNodePairs),
					lookup_pair_value('@list', ListNodePairs, ListItems),
					member(ListItem, ListItems),
					member(ListPattern, ListPatterns),
					list_item_matches(ListPattern, ListItem, Graph, NodeMap, RequireAll) ->
					Result = true
				;	Result = false
				)
			;	Rest == [] ->
				(	( PatternPairs = [DefaultKey-_], DefaultKey == '@default' ; NodeValues \== [] ) ->
					Result = true
				;	Result = false
				)
			;	lookup_pair_value('@value', Rest, _) ->
				(	member(NodeValue, NodeValues),
					value_matches(Pattern, NodeValue) ->
					Result = true
				;	Result = false
				)
			;	(	member(NodeValue, NodeValues),
					is_object(NodeValue),
					NodeValue = json_object(ValuePairs),
					lookup_pair_value('@id', ValuePairs, ValueId),
					\+ lookup_pair_value('@value', ValuePairs, _),
					node_pairs(Graph, ValueId, NodeMap, ValueNodePairs),
					filter_node(ValueId, ValueNodePairs, Rest, RequireAll, Graph, NodeMap) ->
					Result = true
				;	Result = false
				)
			)
		;	(	member(Pattern, NodeValues) ->
				Result = true
			;	Result = false
			)
		).

	list_item_matches(Pattern, Item, Graph, NodeMap, RequireAll) :-
		(	is_object(Pattern) ->
			Pattern = json_object(PatternPairs),
			(	lookup_pair_value('@value', PatternPairs, _) ->
				value_matches(Pattern, Item)
			;	is_object(Item),
				Item = json_object(ItemPairs),
				lookup_pair_value('@id', ItemPairs, ItemId),
				node_pairs(Graph, ItemId, NodeMap, ItemNodePairs),
				filter_node(ItemId, ItemNodePairs, PatternPairs, RequireAll, Graph, NodeMap)
			)
		;	Pattern == Item
		).

	non_framing_pairs([], []).
	non_framing_pairs([Key-Value| Pairs], Rest) :-
		(	framing_keyword_key(Key) ->
			Rest = Rest1
		;	Rest = [Key-Value| Rest1]
		),
		non_framing_pairs(Pairs, Rest1).

	framing_keyword_key('@default').
	framing_keyword_key('@embed').
	framing_keyword_key('@explicit').
	framing_keyword_key('@omitDefault').
	framing_keyword_key('@requireAll').

	value_matches(json_object(PatternPairs), NodeValue) :-
		is_object(NodeValue),
		NodeValue = json_object(NodePairs),
		lookup_pair_value('@value', NodePairs, Value),
		(	lookup_pair_value('@value', PatternPairs, PatternValue) ->
			value_in(Value, PatternValue)
		;	true
		),
		pattern_key_matches('@type', PatternPairs, NodePairs),
		pattern_key_matches('@language', PatternPairs, NodePairs).

	value_in(Value, Pattern) :-
		(	Pattern == json_object([]) ->
			true
		;	is_list(Pattern) ->
			(	member(json_object([]), Pattern) ->
				true
			;	memberchk(Value, Pattern)
			)
		;	Pattern == Value
		).

	pattern_key_matches(Key, PatternPairs, NodePairs) :-
		(	lookup_pair_value(Key, PatternPairs, Pattern) ->
			(	wildcard_pattern(Pattern) ->
				lookup_pair_value(Key, NodePairs, _)
			;	Pattern == [] ->
				\+ lookup_pair_value(Key, NodePairs, _)
			;	lookup_pair_value(Key, NodePairs, NodeValue),
				(	Key == '@language' ->
					lowercase_value(NodeValue, Lowercase),
					value_in_language(Lowercase, Pattern)
				;	value_in(NodeValue, Pattern)
				)
			)
		;	\+ lookup_pair_value(Key, NodePairs, _)
		).

	wildcard_pattern(json_object([])).
	wildcard_pattern([json_object([])]).

	lowercase_value(Value, Lowercase) :-
		(	atom(Value) ->
			json_ld_utils::lowercase_ascii(Value, Lowercase)
		;	Lowercase = Value
		).

	value_in_language(Language, Pattern) :-
		ensure_array(Pattern, Items),
		(	member(json_object([]), Items) ->
			true
		;	member(Item, Items),
			lowercase_value(Item, Language)
		),
		!.

	% node framing

	frame_node(Id, Frame, State0, State, Output) :-
		State0 = framing_state(Graph, NodeMap, Flags0, Stack, Uniques),
		Frame = json_object(FramePairs),
		frame_flags(FramePairs, Flags0, Flags),
		Flags = framing_flags(Embed, Explicit, _, OmitDefault),
		node_pairs(Graph, Id, NodeMap, NodePairs),
		(	Stack \== [],
			( Embed == '@never'; memberchk(Id, Stack) ) ->
			Output = json_object(['@id'-Id]),
			State = State0
		;	Stack \== [],
			Embed == '@once',
			member(Id, Uniques) ->
			Output = json_object(['@id'-Id]),
			State = State0
		;	State1 = framing_state(Graph, NodeMap, Flags, [Id| Stack], [Id| Uniques]),
			frame_included(FramePairs, State1, State1a, IncludedPairs),
			frame_properties(NodePairs, FramePairs, Explicit, State1a, State2, Properties),
			(	OmitDefault == true ->
				Defaults = []
			;	frame_defaults(FramePairs, Properties, Defaults)
			),
			frame_reverse(FramePairs, Id, State2, State3, Reverse),
			frame_graph(Id, FramePairs, State3, State4, GraphPairs),
			State4 = framing_state(_, _, _, _, Uniques4),
			State = framing_state(Graph, NodeMap, Flags0, Stack, Uniques4),
			type_default(FramePairs, NodePairs, TypeDefault),
			append(Properties, Defaults, Pairs0),
			append(Pairs0, Reverse, Pairs1),
			append(Pairs1, GraphPairs, Pairs2),
			append(Pairs2, IncludedPairs, Pairs3),
			Output = json_object(['@id'-Id| Pairs4]),
			append(TypeDefault, Pairs3, Pairs4)
		).

	frame_included(FramePairs, State0, State, IncludedPairs) :-
		(	lookup_pair_value('@included', FramePairs, IncludedFrames) ->
			first_subframe(IncludedFrames, IncludedFrame),
			State0 = framing_state(Graph, NodeMap, Flags, Stack, Uniques),
			graph_ids(Graph, NodeMap, Ids),
			matching_ids(Ids, Graph, NodeMap, IncludedFrame, Flags, Matches),
			frame_subjects(Matches, IncludedFrame, framing_state(Graph, NodeMap, Flags, [], Uniques), framing_state(_, _, _, _, Uniques1), Items),
			State = framing_state(Graph, NodeMap, Flags, Stack, Uniques1),
			(	Items == [] ->
				IncludedPairs = []
			;	IncludedPairs = ['@included'-Items]
			)
		;	State = State0,
			IncludedPairs = []
		).

	type_default(FramePairs, NodePairs, TypeDefault) :-
		(	\+ lookup_pair_value('@type', NodePairs, _),
			lookup_pair_value('@type', FramePairs, FrameTypes),
			ensure_array(FrameTypes, [json_object(DefaultPairs)| _]),
			lookup_pair_value('@default', DefaultPairs, Default) ->
			TypeDefault = ['@type'-Default]
		;	TypeDefault = []
		).

	frame_properties(NodePairs, FramePairs, Explicit, State0, State, Properties) :-
		sorted_node_pairs(NodePairs, Sorted),
		frame_properties_(Sorted, FramePairs, Explicit, State0, State, Properties).

	sorted_node_pairs(NodePairs, Sorted) :-
		delete_pair('@id', NodePairs, Pairs1),
		keysort(Pairs1, Sorted).

	frame_properties_([], _, _, State, State, []).
	frame_properties_([Property-Values| Pairs], FramePairs, Explicit, State0, State, Properties) :-
		(	Property == '@type' ->
			State1 = State0,
			Properties = ['@type'-Values| Properties1]
		;	is_keyword(Property) ->
			State1 = State0,
			Properties = [Property-Values| Properties1]
		;	lookup_pair_value(Property, FramePairs, Subframes) ->
			first_subframe(Subframes, Subframe),
			frame_values(Values, Subframe, State0, State1, Items),
			add_property(Property, Items, Properties, Properties1)
		;	Explicit == true ->
			State1 = State0,
			Properties = Properties1
		;	frame_values(Values, json_object([]), State0, State1, Items),
			add_property(Property, Items, Properties, Properties1)
		),
		frame_properties_(Pairs, FramePairs, Explicit, State1, State, Properties1).

	first_subframe(Subframes, Subframe) :-
		(	is_list(Subframes),
			Subframes = [First| _],
			is_object(First) ->
			Subframe = First
		;	is_object(Subframes) ->
			Subframe = Subframes
		;	Subframe = json_object([])
		).

	add_property(_, [], Properties, Properties) :-
		!.
	add_property(Property, Items, [Property-Items| Properties], Properties).

	frame_values([], _, State, State, []).
	frame_values([Value| Values], Subframe, State0, State, Items) :-
		frame_value(Value, Subframe, State0, State1, Item),
		frame_values(Values, Subframe, State1, State, Rest),
		(	Item == none ->
			Items = Rest
		;	Items = [Item| Rest]
		).

	frame_value(json_object(Pairs), Subframe, State0, State, Item) :-
		lookup_pair_value('@list', Pairs, List),
		!,
		Subframe = json_object(SubframePairs),
		(	lookup_pair_value('@list', SubframePairs, ListFrames) ->
			first_subframe(ListFrames, ListFrame)
		;	ListFrame = Subframe
		),
		frame_list_items(List, ListFrame, State0, State, ListItems),
		Item = json_object(['@list'-ListItems]).
	frame_value(json_object(Pairs), Subframe, State0, State, Item) :-
		lookup_pair_value('@id', Pairs, Id),
		\+ lookup_pair_value('@value', Pairs, _),
		!,
		State0 = framing_state(Graph, NodeMap, _, _, _),
		(	node_pairs(Graph, Id, NodeMap, _) ->
			Subframe = json_object(SubframePairs),
			State0 = framing_state(_, _, Flags, _, _),
			Flags = framing_flags(_, _, RequireAll, _),
			node_pairs(Graph, Id, NodeMap, NodePairs),
			boolean_flag(SubframePairs, '@requireAll', RequireAll, FrameRequireAll),
			(	filter_node(Id, NodePairs, SubframePairs, FrameRequireAll, Graph, NodeMap) ->
				frame_node(Id, Subframe, State0, State, Item)
			;	State = State0,
				Item = none
			)
		;	State = State0,
			Item = json_object(['@id'-Id])
		).
	frame_value(Value, Subframe, State, State, Item) :-
		(	is_object(Value),
			Value = json_object(ValuePairs),
			lookup_pair_value('@value', ValuePairs, _),
			is_object(Subframe),
			Subframe = json_object(SubframePairs),
			lookup_pair_value('@value', SubframePairs, _) ->
			(	value_matches(Subframe, Value) ->
				Item = Value
			;	Item = none
			)
		;	Item = Value
		).

	frame_list_items([], _, State, State, []).
	frame_list_items([Value| Values], Subframe, State0, State, Items) :-
		(	is_object(Value),
			Value = json_object(ValuePairs),
			lookup_pair_value('@id', ValuePairs, Id),
			\+ lookup_pair_value('@value', ValuePairs, _) ->
			frame_list_node_reference(Id, Value, Subframe, State0, State1, Item),
			(	Item == none ->
				Items = Items1
			;	Items = [Item| Items1]
			)
		;	State1 = State0,
			Items = [Value| Items1]
		),
		frame_list_items(Values, Subframe, State1, State, Items1).

	frame_list_node_reference(Id, Reference, Subframe, State0, State, Item) :-
		State0 = framing_state(Graph, NodeMap, _, _, _),
		(	node_pairs(Graph, Id, NodeMap, _) ->
			frame_value(Reference, Subframe, State0, State, Item)
		;	State = State0,
			(	Subframe = json_object(SubframePairs),
				lookup_pair_value('@id', SubframePairs, FrameIds),
				\+ id_matches(Id, FrameIds) ->
				Item = none
			;	Item = Reference
			)
		).

	frame_defaults(FramePairs, Properties, Defaults) :-
		default_entries(FramePairs, Properties, Defaults).

	default_entries([], _, []).
	default_entries([Key-Value| FramePairs], Properties, Defaults) :-
		(	is_keyword(Key) ->
			Defaults = Defaults1
		;	lookup_pair_value(Key, Properties, _) ->
			Defaults = Defaults1
		;	first_subframe(Value, Subframe),
			Subframe = json_object(SubframePairs),
			(	boolean_flag(SubframePairs, '@omitDefault', false, true) ->
				Defaults = Defaults1
			;	(	lookup_pair_value('@default', SubframePairs, Default0) ->
					default_value(Default0, Default)
				;	Default = '@null'
				),
				Defaults = [Key-[json_object(['@preserve'-Default])]| Defaults1]
			)
		),
		default_entries(FramePairs, Properties, Defaults1).

	default_value(Default0, Default) :-
		(	is_list(Default0),
			Default0 = [First| _] ->
			Default1 = First
		;	Default1 = Default0
		),
		(	Default1 = json_object(Pairs),
			lookup_pair_value('@value', Pairs, '@null') ->
			Default = '@null'
		;	Default = Default1
		).

	frame_reverse(FramePairs, Id, State0, State, Reverse) :-
		(	lookup_pair_value('@reverse', FramePairs, ReverseFrames),
			first_subframe(ReverseFrames, json_object(ReversePairs)),
			ReversePairs \== [] ->
			reverse_properties(ReversePairs, Id, State0, State, Entries),
			(	Entries == [] ->
				Reverse = []
			;	Reverse = ['@reverse'-json_object(Entries)]
			)
		;	State = State0,
			Reverse = []
		).

	reverse_properties([], _, State, State, []).
	reverse_properties([Property-Subframes| Pairs], Id, State0, State, Entries) :-
		State0 = framing_state(Graph, NodeMap, _, _, _),
		first_subframe(Subframes, Subframe),
		graph_ids(Graph, NodeMap, Ids),
		nodes_referencing(Ids, Graph, NodeMap, Property, Id, Referencing),
		reverse_nodes(Referencing, Subframe, State0, State1, Items),
		reverse_properties(Pairs, Id, State1, State, Entries1),
		(	Items == [] ->
			Entries = Entries1
		;	Entries = [Property-Items| Entries1]
		).

	nodes_referencing([], _, _, _, _, []).
	nodes_referencing([NodeId| NodeIds], Graph, NodeMap, Property, Id, Referencing) :-
		node_pairs(Graph, NodeId, NodeMap, Pairs),
		(	lookup_pair_value(Property, Pairs, Values),
			member(json_object(ValuePairs), Values),
			lookup_pair_value('@id', ValuePairs, Id0),
			Id0 == Id ->
			Referencing = [NodeId| Referencing1]
		;	Referencing = Referencing1
		),
		nodes_referencing(NodeIds, Graph, NodeMap, Property, Id, Referencing1).

	reverse_nodes([], _, State, State, []).
	reverse_nodes([NodeId| NodeIds], Subframe, State0, State, Items) :-
		frame_value(json_object(['@id'-NodeId]), Subframe, State0, State1, Item),
		reverse_nodes(NodeIds, Subframe, State1, State, Rest),
		(	Item == none ->
			Items = Rest
		;	Items = [Item| Rest]
		).

	frame_graph(Id, FramePairs, State0, State, GraphPairs) :-
		State0 = framing_state(CurrentGraph, NodeMap, Flags, Stack, Uniques),
		(	Id \== '@default',
			Id \== '@merged',
			Id \== CurrentGraph,
			tree_lookup(Id, _, NodeMap),
			(	lookup_pair_value('@graph', FramePairs, GraphFrames) ->
				first_subframe(GraphFrames, GraphFrame)
			;	CurrentGraph \== '@merged',
				GraphFrame = json_object([])
			) ->
			graph_ids(Id, NodeMap, Ids),
			matching_ids(Ids, Id, NodeMap, GraphFrame, Flags, Matches),
			frame_graph_nodes(Matches, GraphFrame, framing_state(Id, NodeMap, Flags, [], []), Items),
			State = framing_state(CurrentGraph, NodeMap, Flags, Stack, Uniques),
			(	Items == [] ->
				GraphPairs = []
			;	GraphPairs = ['@graph'-Items]
			)
		;	State = State0,
			GraphPairs = []
		).

	frame_graph_nodes(Ids, Frame, State, Items) :-
		frame_subjects(Ids, Frame, State, _, Items).

	% post-processing

	prune_blank_nodes(Results, Pruned) :-
		count_blank_node_identifiers(Results, [], Counts),
		prune_unique_blank_node_identifiers(Results, Counts, Pruned).

	count_blank_node_identifiers(Value, Counts0, Counts) :-
		(	is_object(Value) ->
			Value = json_object(Pairs),
			count_blank_node_identifiers_pairs(Pairs, Counts0, Counts)
		;	is_list(Value) ->
			count_blank_node_identifiers_list(Value, Counts0, Counts)
		;	Counts = Counts0
		).

	count_blank_node_identifiers_list([], Counts, Counts).
	count_blank_node_identifiers_list([Value| Values], Counts0, Counts) :-
		count_blank_node_identifiers(Value, Counts0, Counts1),
		count_blank_node_identifiers_list(Values, Counts1, Counts).

	count_blank_node_identifiers_pairs([], Counts, Counts).
	count_blank_node_identifiers_pairs([Key-Value| Pairs], Counts0, Counts) :-
		(	Key == '@id',
			atom(Value),
			is_blank_node_identifier(Value) ->
			increment_count(Value, Counts0, Counts1)
		;	Key == '@type',
			is_list(Value) ->
			count_blank_node_types(Value, Counts0, Counts1)
		;	count_blank_node_identifiers(Value, Counts0, Counts1)
		),
		count_blank_node_identifiers_pairs(Pairs, Counts1, Counts).

	count_blank_node_types([], Counts, Counts).
	count_blank_node_types([Type| Types], Counts0, Counts) :-
		(	atom(Type),
			is_blank_node_identifier(Type) ->
			increment_count(Type, Counts0, Counts1)
		;	Counts1 = Counts0
		),
		count_blank_node_types(Types, Counts1, Counts).

	increment_count(Id, Counts0, Counts) :-
		(	lookup_pair_value(Id, Counts0, Count0) ->
			Count is Count0 + 1,
			set_pair_value(Id, Count, Counts0, Counts)
		;	append(Counts0, [Id-1], Counts)
		).

	prune_unique_blank_node_identifiers(Value, Counts, Pruned) :-
		(	is_object(Value) ->
			Value = json_object(Pairs),
			prune_unique_blank_node_identifiers_pairs(Pairs, Counts, PrunedPairs),
			Pruned = json_object(PrunedPairs)
		;	is_list(Value) ->
			prune_unique_blank_node_identifiers_list(Value, Counts, Pruned)
		;	Pruned = Value
		).

	prune_unique_blank_node_identifiers_list([], _, []).
	prune_unique_blank_node_identifiers_list([Value| Values], Counts, [Pruned| PrunedValues]) :-
		prune_unique_blank_node_identifiers(Value, Counts, Pruned),
		prune_unique_blank_node_identifiers_list(Values, Counts, PrunedValues).

	prune_unique_blank_node_identifiers_pairs([], _, []).
	prune_unique_blank_node_identifiers_pairs([Key-Value| Pairs], Counts, PrunedPairs) :-
		(	Key == '@id',
			atom(Value),
			is_blank_node_identifier(Value),
			lookup_pair_value(Value, Counts, 1) ->
			PrunedPairs = PrunedPairs1
		;	prune_unique_blank_node_identifiers(Value, Counts, PrunedValue),
			PrunedPairs = [Key-PrunedValue| PrunedPairs1]
		),
		prune_unique_blank_node_identifiers_pairs(Pairs, Counts, PrunedPairs1).

	unpreserve(Value, Result) :-
		(	is_object(Value) ->
			Value = json_object(Pairs),
			(	Pairs = [Key-Preserved],
				Key == '@preserve' ->
				preserved_value(Preserved, Result)
			;	unpreserve_pairs(Pairs, ResultPairs),
				Result = json_object(ResultPairs)
			)
		;	is_list(Value) ->
			unpreserve_list(Value, Result0),
			(	Result0 == [json_literal(null)] ->
				Result = []
			;	Result = Result0
			)
		;	Result = Value
		).

	preserved_value(Preserved0, Result) :-
		(	is_list(Preserved0),
			Preserved0 = [First| _] ->
			Preserved = First
		;	Preserved = Preserved0
		),
		(	Preserved == '@null' ->
			Result = json_literal(null)
		;	unpreserve(Preserved, Result)
		).

	unpreserve_list([], []).
	unpreserve_list([Value| Values], [Result| Results]) :-
		unpreserve(Value, Result),
		unpreserve_list(Values, Results).

	unpreserve_pairs([], []).
	unpreserve_pairs([Key-Value| Pairs], [Key-Result| Results]) :-
		unpreserve(Value, Result),
		unpreserve_pairs(Pairs, Results).

:- end_object.
