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


:- initialization((
	% define a flag to allow the logtalk_tester script to pass the
	% option to suppress the test file and directory path prefix
	create_logtalk_flag(suppress_path_prefix, '', [type(atom), keep(true)]),
	% define a flag to allow overriding the directory where tests reports
	% are created (e.g., when running tests defined in a directory different
	% from the directory that contains the tests driver file)
	create_logtalk_flag(tests_report_directory, '', [type(atom), keep(true)])
)).


:- object(lcov_report).

	:- info([
		version is 1:0:2,
		author is 'Paulo Moura',
		date is 2027-01-01,
		comment is 'Intercepts unit test execution messages and generates a ``lcov.info`` file with code coverage results.',
		remarks is [
			'Usage' - 'Simply load this object before running your tests using the goal ``logtalk_load(lgtunit(lcov_report))``.',
			'Line coverage' - 'Each predicate contributes its covered clause count to the line of its first clause. Predicates without line information are excluded from line totals.',
			'Shared files' - 'When several entities share a file, function names are qualified with the entity identifier.'
		]
	]).

	:- private(entity_file_/2).
	:- dynamic(entity_file_/2).
	:- mode(entity_file_(?entity_identifier, ?atom), zero_or_more).
	:- info(entity_file_/2, [
		comment is 'Table of entity source files.',
		argnames is ['Entity', 'File']
	]).

	:- private(predicate_coverage_/5).
	:- dynamic(predicate_coverage_/5).
	:- mode(predicate_coverage_(?entity_identifier, ?atom, ?predicate_indicator, ?integer, ?integer), zero_or_more).
	:- info(predicate_coverage_/5, [
		comment is 'Table of predicate coverage data.',
		argnames is ['Entity', 'File', 'Predicate', 'Line', 'Covered']
	]).

	% intercept all messages from the "lgtunit" object while running tests

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(Message, _, lgtunit, _) :-
		% ground the message term
		numbervars(Message, 0, _),
		message_hook(Message),
		% allow default processing of the messages
		fail.

	message_hook(tests_started) :-
		retractall(entity_file_(_, _)),
		retractall(predicate_coverage_(_, _, _, _, _)).

	message_hook(running_tests_from_object_file(_Object, File)) :-
		stream_property(_, alias(lcov_report)),
		!,
		logtalk::loaded_file_property(File, directory(_)).
	message_hook(running_tests_from_object_file(_Object, File)) :-
		( 	% bypass the compiler as the flag is only created after loading this file
			{current_logtalk_flag(tests_report_directory, Directory)}, Directory \== '' ->
			true
		;	logtalk::loaded_file_property(File, directory(Directory))
		),
		atom_concat(Directory, 'lcov.info', ReportFile),
		open(ReportFile, write, _, [alias(lcov_report)]).

	message_hook(entity_coverage_starts(Entity)) :-
		entity_file(Entity, File),
		assertz(entity_file_(Entity, File)).

	message_hook(entity_predicate_coverage(Entity, Predicate, Covered, _Total, _Percentage, _Clauses)) :-
		entity_predicate_location(Predicate, Entity, File, Line),
		(	entity_file_(Entity, File) ->
			true
		;	assertz(entity_file_(Entity, File))
		),
		assertz(predicate_coverage_(Entity, File, Predicate, Line, Covered)).

	message_hook(tests_ended) :-
		forall(
			setof(Entity, entity_file_(Entity, File), Entities),
			write_file(File, Entities)
		),
		close(lcov_report).

	write_file(File, Entities) :-
		write(lcov_report, 'TN:'), nl(lcov_report),
		write(lcov_report, 'SF:'),
		write(lcov_report, File), nl(lcov_report),
		forall(
			file_function(File, Entities, Name, Line, _),
			(	write(lcov_report, 'FN:'),
				write(lcov_report, Line),
				write(lcov_report, ','),
				write(lcov_report, Name), nl(lcov_report)
			)
		),
		forall(
			file_function(File, Entities, Name, _, Hits),
			(	write(lcov_report, 'FNDA:'),
				write(lcov_report, Hits),
				write(lcov_report, ','),
				write(lcov_report, Name), nl(lcov_report)
			)
		),
		findall(Line-Hits, file_function(File, Entities, _, Line, Hits), Pairs),
		coverage_counts(Pairs, FunctionCovered, FunctionTotal),
		write(lcov_report, 'FNF:'), write(lcov_report, FunctionTotal), nl(lcov_report),
		write(lcov_report, 'FNH:'), write(lcov_report, FunctionCovered), nl(lcov_report),
		line_coverage(Pairs, Lines, LinesCovered, LinesTotal),
		forall(
			member(Line-Hits, Lines),
			(	write(lcov_report, 'DA:'),
				write(lcov_report, Line),
				write(lcov_report, ','),
				write(lcov_report, Hits), nl(lcov_report)
			)
		),
		write(lcov_report, 'LF:'), write(lcov_report, LinesTotal), nl(lcov_report),
		write(lcov_report, 'LH:'), write(lcov_report, LinesCovered), nl(lcov_report),
		write(lcov_report, 'end_of_record'), nl(lcov_report).

	% qualify predicate indicators when several entities share a file
	file_function(File, [Entity], Predicate, Line, Hits) :-
		!,
		predicate_coverage_(Entity, File, Predicate, Line, Hits).
	file_function(File, Entities, Entity::Predicate, Line, Hits) :-
		member(Entity, Entities),
		predicate_coverage_(Entity, File, Predicate, Line, Hits).

	line_coverage(Pairs, Lines, Covered, Total) :-
		keysort(Pairs, Sorted),
		merge_lines(Sorted, Lines),
		coverage_counts(Lines, Covered, Total).

	merge_lines([], []).
	merge_lines([Line-_| Pairs], Lines) :-
		Line < 1,
		!,
		merge_lines(Pairs, Lines).
	merge_lines([Line-Hits1, Line-Hits2| Pairs], Lines) :-
		!,
		Hits is Hits1 + Hits2,
		merge_lines([Line-Hits| Pairs], Lines).
	merge_lines([Pair| Pairs], [Pair| Lines]) :-
		merge_lines(Pairs, Lines).

	coverage_counts(Pairs, Covered, Total) :-
		coverage_counts(Pairs, 0, 0, Covered, Total).

	coverage_counts([], Covered, Total, Covered, Total).
	coverage_counts([_-Hits| Pairs], Covered0, Total0, Covered, Total) :-
		(	Hits > 0 ->
			Covered1 is Covered0 + 1
		;	Covered1 = Covered0
		),
		Total1 is Total0 + 1,
		coverage_counts(Pairs, Covered1, Total1, Covered, Total).

	entity_file(Entity, File) :-
		( 	current_object(Entity) ->
			object_property(Entity, file(File0))
		;	current_category(Entity) ->
			category_property(Entity, file(File0))
		;	atom(Entity), current_protocol(Entity) ->
			protocol_property(Entity, file(File0))
		;	File0 = ''
		),
		suppress_path_prefix(File0, File).

	entity_predicate_location(Other::Functor//Arity, Entity, File, Line) :-
		ExtendedArity is Arity + 2,
		entity_predicate_location(Other::Functor/ExtendedArity, Entity, File, Line).
	entity_predicate_location(Other::Functor/Arity, Entity, File, Line) :-
		( 	current_object(Entity) ->
			object_property(Entity, provides(Functor/Arity, Other, Properties))
		;	current_category(Entity) ->
			category_property(Entity, provides(Functor/Arity, Other, Properties))
		;	Properties = []
		),
		predicate_source_location(Entity, Properties, File, Line).
	entity_predicate_location(Functor//Arity, Entity, File, Line) :-
		ExtendedArity is Arity + 2,
		entity_predicate_location(Functor/ExtendedArity, Entity, File, Line).
	entity_predicate_location(Functor/Arity, Entity, File, Line) :-
		( 	current_object(Entity) ->
			object_property(Entity, defines(Functor/Arity, Properties))
		;	current_category(Entity) ->
			category_property(Entity, defines(Functor/Arity, Properties))
		;	Properties = []
		),
		predicate_source_location(Entity, Properties, File, Line).

	predicate_source_location(Entity, Properties, File, Line) :-
		(	member(include(File0), Properties) ->
			suppress_path_prefix(File0, File)
		;	entity_file(Entity, File)
		),
		( 	member(line_count(Line), Properties) ->
			true
		;	Line = -1
		).

	suppress_path_prefix(Path, ShortPath) :-
		{current_logtalk_flag(suppress_path_prefix, Prefix)},
		(	atom_concat(Prefix, ShortPath, Path) ->
			true
		;	ShortPath = Path
		).

	member(Element, [Element| _]).
	member(Element, [_| List]) :-
		member(Element, List).

:- end_object.
