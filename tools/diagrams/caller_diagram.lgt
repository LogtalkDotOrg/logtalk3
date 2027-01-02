%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2027 Paulo Moura <pmoura@logtalk.org>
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


:- object(caller_diagram(Format),
	imports(diagram(Format))).

	:- info([
		version is 1:0:3,
		author is 'Paulo Moura',
		date is 2027-01-02,
		comment is 'Predicates for generating caller diagrams showing direct and indirect callers of a predicate or a non-terminal.',
		parameters is [
			'Format' - 'Graph language file format.'
		],
		see_also is [xref_diagram(_), entity_diagram(_)]
	]).

	:- public(predicate/2).
	:- mode(predicate(+qualified_predicate_indicator, +list(compound)), one).
	:- info(predicate/2, [
		comment is 'Creates a caller diagram for the given predicate or non-terminal using the specified options. Predicates are specified as ``Entity::Name/Arity``. Non-terminals are specified as ``Entity::Name//Arity``.',
		argnames is ['QualifiedIndicator', 'Options']
	]).

	:- public(predicate/1).
	:- mode(predicate(+qualified_predicate_indicator), one).
	:- info(predicate/1, [
		comment is 'Creates a caller diagram for the given predicate using default options. Predicates are specified as ``Entity::Name/Arity``. Non-terminals are specified as ``Entity::Name//Arity``.',
		argnames is ['QualifiedIndicator']
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	predicate(QualifiedIndicator, UserOptions) :-
		^^check_options(UserOptions),
		decompose_qualified_indicator(QualifiedIndicator, Entity, Kind, Functor, Arity, Indicator),
		self(Self),
		logtalk::print_message(comment, diagrams, generating_diagram(Self, predicate, QualifiedIndicator)),
		^^format_object(Format),
		^^merge_options(UserOptions, Options),
		::reset,
		predicate_diagram_name(Entity, Functor, Arity, DiagramName),
		^^output_file_path(DiagramName, Options, Format, OutputPath),
		qualified_indicator_description(QualifiedIndicator, Description),
		open(OutputPath, write, Stream, [alias(diagram_output_file)]),
		(	Format::file_header(diagram_output_file, DiagramName, [description(Description)| Options]),
			Format::graph_header(diagram_output_file, DiagramName, DiagramName, entity, Options),
			find_callers(Kind, Entity, Indicator, Options),
			^^output_edges(Options),
			Format::graph_footer(diagram_output_file, DiagramName, DiagramName, entity, Options),
			Format::file_footer(diagram_output_file, DiagramName, [description(Description)| Options]) ->
			logtalk::print_message(comment, diagrams, generated_diagram(Self, predicate, QualifiedIndicator))
		;	logtalk::print_message(warning, diagrams, generating_diagram_failed(Self::predicate(QualifiedIndicator, UserOptions)))
		),
		close(Stream).

	predicate(QualifiedIndicator) :-
		predicate(QualifiedIndicator, []).

	decompose_qualified_indicator(Entity::Name//Arity, Entity, Kind, Name, A, Name/A) :-
		!,
		A is Arity + 2,
		entity_kind(Entity, Kind).
	decompose_qualified_indicator(Entity::Name/Arity, Entity, Kind, Name, Arity, Name/Arity) :-
		entity_kind(Entity, Kind).

	entity_kind(Entity, object) :-
		current_object(Entity),
		!.
	entity_kind(Entity, category) :-
		current_category(Entity),
		!.

	predicate_diagram_name(Entity, Functor, Arity, DiagramName) :-
		(	atom(Entity) ->
			Name = Entity
		;	functor(Entity, EFunctor, EArity),
			atomic_list_concat([EFunctor, '_', EArity], Name)
		),
		atomic_list_concat([Name, '_', Functor, '_', Arity], DiagramName).

	qualified_indicator_description(Entity::Name//Arity, Description) :-
		!,
		ground_entity_name(Entity, EntityName),
		atomic_list_concat(['Caller diagram for non-terminal ', EntityName, '::', Name, '//', Arity], Description).
	qualified_indicator_description(Entity::Name/Arity, Description) :-
		ground_entity_name(Entity, EntityName),
		atomic_list_concat(['Caller diagram for predicate ', EntityName, '::', Name, '/', Arity], Description).

	ground_entity_name(Entity, Name) :-
		(	atom(Entity) ->
			Name = Entity
		;	functor(Entity, EFunctor, EArity),
			atomic_list_concat([EFunctor, '/', EArity], Name)
		).

	find_callers(Kind, Entity, Indicator, Options) :-
		^^ground_entity_identifier(Kind, Entity, GroundEntity),
		Target = GroundEntity::Indicator,
		^^output_node(Target, Target, target, [], public_predicate, Options),
		^^option(externals(Externals), Options),
		^^option(exclude_entities(ExcludedEntities), Options),
		^^option(exclude_directories(ExcludedDirectories), Options),
		^^option(exclude_files(ExcludedFiles), Options),
		find_callers(Kind, Entity::Indicator, Target, Target, Externals, ExcludedEntities, ExcludedDirectories, ExcludedFiles, Options).

	% keep the qualified compiled indicator for reflection separate from
	% the diagram node, which may be unqualified or a non-terminal
	find_callers(Kind, Predicate, Node, Target, Externals, ExcludedEntities, ExcludedDirectories, ExcludedFiles, Options) :-
		caller(Kind, Predicate, CallerKind, Caller, Externals),
		included_caller(CallerKind, Caller, ExcludedEntities, ExcludedDirectories, ExcludedFiles),
		caller_node(CallerKind, Caller, Target, CallerNode, Caption, Type),
		% a caller can call several predicates, or the same predicate at several sites
		\+ ^^edge(CallerNode, Node, _, calls_predicate, _),
		^^save_edge(CallerNode, Node, [calls], calls_predicate, [tooltip(calls)| Options]),
		% only new nodes need to be expanded, even when a call closes a cycle
		\+ ^^node(CallerNode, _, _, _, _, _),
		^^output_node(CallerNode, CallerNode, Caption, [], Type, Options),
		find_callers(CallerKind, Caller, CallerNode, Target, Externals, ExcludedEntities, ExcludedDirectories, ExcludedFiles, Options),
		fail.
	find_callers(_, _, _, _, _, _, _, _, _).

	caller(Kind, Entity::Indicator, Kind, Entity::Caller, _) :-
		entity_property(Kind, Entity, calls(Indicator, Properties)),
		memberchk(caller(Caller), Properties),
		Caller \== Indicator.
	caller(_, Entity::Indicator, OtherKind, Other::Caller, true) :-
		entity_property(OtherKind, Other, calls(Entity::Indicator, Properties)),
		Other \= Entity,
		memberchk(caller(Caller), Properties).

	included_caller(_, _, [], [], []) :-
		!.
	included_caller(Kind, Entity::_, ExcludedEntities, ExcludedDirectories, ExcludedFiles) :-
		\+ member(Entity, ExcludedEntities),
		(	ExcludedDirectories == [], ExcludedFiles == [] ->
			true
		;	entity_property(Kind, Entity, file(Basename, Directory)),
			atom_concat(Directory, Basename, Path),
			^^not_excluded_file(Path, Basename, ExcludedDirectories, ExcludedFiles)
		).

	caller_node(Kind, Entity::Indicator, Target, Node, Caption, Type) :-
		entity_property(Kind, Entity, defines(Indicator, Properties)),
		\+ member(auxiliary, Properties),
		(	member(non_terminal(NonTerminal), Properties) ->
			Label = NonTerminal
		;	Label = Indicator
		),
		^^ground_entity_identifier(Kind, Entity, GroundEntity),
		(	Target == (GroundEntity::Indicator) ->
			Node = Target,
			Caption = target,
			Type = public_predicate
		;	Target = (GroundEntity::_) ->
			Node = Label,
			Caption = local,
			Type = local_predicate
		;	Node = (GroundEntity::Label),
			Caption = external,
			Type = external_predicate
		).

	entity_property(object, Entity, Property) :-
		object_property(Entity, Property).
	entity_property(category, Entity, Property) :-
		category_property(Entity, Property).

	output_externals(_).

	output_missing_externals(_).

	output_sub_diagrams(_).

	% by default, diagram layout is left to right (callers on the left, target on the right):
	default_option(layout(left_to_right)).
	% by default, diagram title is empty:
	default_option(title('')).
	% by default, print current date:
	default_option(date(true)).
	% by default, don't print Logtalk and backend version data:
	default_option(versions(false)).
	% by default, print entity public predicates:
	default_option(interface(true)).
	% by default, print file labels:
	default_option(file_labels(true)).
	% by default, print file name extensions:
	default_option(file_extensions(true)).
	% by default, print entity relation labels:
	default_option(relation_labels(true)).
	% by default, print external nodes:
	default_option(externals(true)).
	% by default, print node type captions:
	default_option(node_type_captions(true)).
	% by default, write diagram to the current directory:
	default_option(output_directory('./dot_dias')).
	% by default, don't exclude any directories:
	default_option(exclude_directories([])).
	% by default, don't exclude any source files:
	default_option(exclude_files([])).
	% by default, exclude only the "startup" and "scratch_directory" libraries:
	default_option(exclude_libraries([startup, scratch_directory])).
	% by default, don't exclude any entities:
	default_option(exclude_entities([])).
	% by default, omit only the HOME path prefix when printing paths:
	default_option(omit_path_prefixes(Prefixes)) :-
		(	logtalk::expand_library_path(home, Home) ->
			Prefixes = [Home]
		;	Prefixes = []
		).
	% by default, use a '.html' suffix for entity documentation URLs:
	default_option(entity_url_suffix_target('.html', '#')).
	% by default, don't link to sub-diagrams:
	default_option(zoom(false)).
	% by default, use a '.svg' extension for linked diagrams
	default_option(zoom_url_suffix('.svg')).

	diagram_description('Caller diagram').

	diagram_name_suffix('_caller_diagram').

	message_diagram_description('caller diagram').

:- end_object.



:- object(caller_diagram,
	extends(caller_diagram(dot))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-03-12,
		comment is 'Predicates for generating caller diagrams in DOT format.',
		see_also is [xref_diagram, entity_diagram]
	]).

:- end_object.
