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


:- object(cobertura_report).

	:- info([
		version is 1:0:5,
		author is 'Paulo Moura',
		date is 2027-01-02,
		comment is 'Intercepts unit test execution messages and generates a ``cobertura.xml`` file with code coverage results.',
		remarks is [
			'Usage' - 'Simply load this object before running your tests using the goal ``logtalk_load(lgtunit(cobertura_report))``.',
			'Line coverage' - 'Each predicate contributes its covered clause count to the line of its first clause. Predicates without line information are excluded from line totals.'
		]
	]).

	:- private(timestamp_/6).
	:- dynamic(timestamp_/6).
	:- mode(timestamp_(?integer, ?integer, ?integer, ?integer, ?integer, ?integer), zero_or_one).
	:- info(timestamp_/6, [
		comment is 'Test start date and time.',
		argnames is ['Year', 'Month', 'Day', 'Hours', 'Minutes', 'Seconds']
	]).

	:- private(class_/2).
	:- dynamic(class_/2).
	:- mode(class_(?entity_identifier, ?atom), zero_or_more).
	:- info(class_/2, [
		comment is 'Table of entity source files.',
		argnames is ['Entity', 'File']
	]).

	:- private(method_/6).
	:- dynamic(method_/6).
	:- mode(method_(?entity_identifier, ?atom, ?predicate_indicator, ?integer, ?integer, ?integer), zero_or_more).
	:- info(method_/6, [
		comment is 'Table of predicate coverage data.',
		argnames is ['Entity', 'File', 'Predicate', 'Line', 'Covered', 'Total']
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
		retractall(timestamp_(_, _, _, _, _, _)),
		retractall(class_(_, _)),
		retractall(method_(_, _, _, _, _, _)).

	message_hook(tests_start_date_time(Year, Month, Day, Hours, Minutes, Seconds)) :-
		!,
		assertz(timestamp_(Year, Month, Day, Hours, Minutes, Seconds)).

	message_hook(running_tests_from_object_file(_Object, File)) :-
		stream_property(_, alias(cobertura_report)),
		!,
		logtalk::loaded_file_property(File, directory(_)).
	message_hook(running_tests_from_object_file(_Object, File)) :-
		( 	% bypass the compiler as the flag is only created after loading this file
			{current_logtalk_flag(tests_report_directory, Directory)}, Directory \== '' ->
			true
		;	logtalk::loaded_file_property(File, directory(Directory))
		),
		atom_concat(Directory, 'cobertura.xml', ReportFile),
		open(ReportFile, write, _, [alias(cobertura_report)]).

	message_hook(entity_coverage_starts(Entity)) :-
		entity_file(Entity, File),
		assertz(class_(Entity, File)).

	message_hook(entity_predicate_coverage(Entity, Predicate, Covered, Total, _Percentage, _Clauses)) :-
		entity_predicate_location(Predicate, Entity, File, Line),
		(	class_(Entity, File) ->
			true
		;	assertz(class_(Entity, File))
		),
		assertz(method_(Entity, File, Predicate, Line, Covered, Total)).

	message_hook(tests_ended) :-
		line_coverage(_, _, _, LinesCovered, LinesTotal),
		line_rate(LinesCovered, LinesTotal, LineRate),
		timestamp_value(TimeStamp),
		write(cobertura_report, '<?xml version="1.0" encoding="UTF-8"?>'), nl(cobertura_report),
		write(cobertura_report, '<coverage line-rate="'),
		write(cobertura_report, LineRate),
		write(cobertura_report, '" branch-rate="0.0" lines-covered="'),
		write(cobertura_report, LinesCovered),
		write(cobertura_report, '" lines-valid="'),
		write(cobertura_report, LinesTotal),
		write(cobertura_report, '" branches-covered="0" branches-valid="0" complexity="0.0" version="lgtunit" timestamp="'),
		write(cobertura_report, TimeStamp),
		write(cobertura_report, '">'), nl(cobertura_report),
		write(cobertura_report, '  <sources>'), nl(cobertura_report),
		write(cobertura_report, '    <source>.</source>'), nl(cobertura_report),
		write(cobertura_report, '  </sources>'), nl(cobertura_report),
		write(cobertura_report, '  <packages>'), nl(cobertura_report),
		write(cobertura_report, '    <package name="tests" line-rate="'),
		write(cobertura_report, LineRate),
		write(cobertura_report, '" branch-rate="0.0" complexity="0.0">'), nl(cobertura_report),
		write(cobertura_report, '      <classes>'), nl(cobertura_report),
		forall(
			class_(Entity, File),
			write_class(Entity, File)
		),
		write(cobertura_report, '      </classes>'), nl(cobertura_report),
		write(cobertura_report, '    </package>'), nl(cobertura_report),
		write(cobertura_report, '  </packages>'), nl(cobertura_report),
		write(cobertura_report, '</coverage>'), nl(cobertura_report),
		close(cobertura_report).

	timestamp_value(TimeStamp) :-
		( 	timestamp_(Year, Month, Day, Hours, Minutes, Seconds) ->
			TimeStamp is Year*10000000000 + Month*100000000 + Day*1000000 + Hours*10000 + Minutes*100 + Seconds
		;	TimeStamp is 0
		).

	write_xml_text(Stream, Text) :-
		(	atom(Text) ->
			atom_chars(Text, Chars)
		;	% the lgtunit loader can load term_io after this object
			{term_io::write_term_to_chars(Text, Chars, [numbervars(true)])}
		),
		phrase(escape_xml_characters(Chars), EscapedChars),
		atom_chars(Escaped, EscapedChars),
		write(Stream, Escaped).

	escape_xml_characters([]) -->
		[].
	escape_xml_characters([Char| Chars]) -->
		escape_xml_character(Char),
		!,
		escape_xml_characters(Chars).
	escape_xml_characters([Char| Chars]) -->
		[Char],
		escape_xml_characters(Chars).

	escape_xml_character('&')  --> ['&', a, m, p, ';'].
	escape_xml_character('<')  --> ['&', l, t, ';'].
	escape_xml_character('>')  --> ['&', g, t, ';'].
	escape_xml_character('"')  --> ['&', q, u, o, t, ';'].
	escape_xml_character('\'') --> ['&', a, p, o, s, ';'].
	escape_xml_character('\t') --> ['&', '#', '9', ';'].
	escape_xml_character('\n') --> ['&', '#', '1', '0', ';'].
	escape_xml_character('\r') --> ['&', '#', '1', '3', ';'].

	write_class(Entity, File) :-
		line_coverage(Entity, File, Lines, Covered, Total),
		line_rate(Covered, Total, ClassRate),
		write(cobertura_report, '        <class name="'),
		write_xml_text(cobertura_report, Entity),
		write(cobertura_report, '" filename="'),
		write_xml_text(cobertura_report, File),
		write(cobertura_report, '" line-rate="'),
		write(cobertura_report, ClassRate),
		write(cobertura_report, '" branch-rate="0.0" complexity="0.0">'), nl(cobertura_report),
		write(cobertura_report, '          <methods>'), nl(cobertura_report),
		forall(
			method_(Entity, File, Predicate, Line, MethodCovered, MethodTotal),
			write_method(Predicate, Line, MethodCovered, MethodTotal)
		),
		write(cobertura_report, '          </methods>'), nl(cobertura_report),
		write(cobertura_report, '          <lines>'), nl(cobertura_report),
		forall(
			member(line(File, Line)-Hits, Lines),
			write_line(Line, Hits)
		),
		write(cobertura_report, '          </lines>'), nl(cobertura_report),
		write(cobertura_report, '        </class>'), nl(cobertura_report).

	write_method(Predicate, Line, Covered, Total) :-
		line_rate(Covered, Total, MethodRate),
		write(cobertura_report, '            <method name="'),
		write_xml_text(cobertura_report, Predicate),
		write(cobertura_report, '" signature="" line-rate="'),
		write(cobertura_report, MethodRate),
		write(cobertura_report, '" branch-rate="0.0">'), nl(cobertura_report),
		write(cobertura_report, '              <lines>'), nl(cobertura_report),
		(	Line >= 1 ->
			write_line(Line, Covered)
		;	true
		),
		write(cobertura_report, '              </lines>'), nl(cobertura_report),
		write(cobertura_report, '            </method>'), nl(cobertura_report).

	% count each source line once across all classes or within one class
	line_coverage(Entity, File, Lines, Covered, Total) :-
		findall(line(File, Line)-Hits, method_(Entity, File, _, Line, Hits, _), Pairs),
		line_coverage(Pairs, Lines, Covered, Total).

	line_coverage(Pairs, Lines, Covered, Total) :-
		keysort(Pairs, Sorted),
		merge_lines(Sorted, Lines),
		coverage_counts(Lines, Covered, Total).

	merge_lines([], []).
	merge_lines([line(_, Line)-_| Pairs], Lines) :-
		Line < 1,
		!,
		merge_lines(Pairs, Lines).
	merge_lines([Key-Hits1, Key-Hits2| Pairs], Lines) :-
		!,
		Hits is Hits1 + Hits2,
		merge_lines([Key-Hits| Pairs], Lines).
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

	line_rate(Covered, Total, Rate) :-
		(	Total =:= 0 ->
			Rate is 0.0
		;	Rate is float(Covered / Total)
		).

	write_line(Line, Hits) :-
		write(cobertura_report, '                <line number="'),
		write(cobertura_report, Line),
		write(cobertura_report, '" hits="'),
		write(cobertura_report, Hits),
		write(cobertura_report, '" branch="false"/>'), nl(cobertura_report).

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
