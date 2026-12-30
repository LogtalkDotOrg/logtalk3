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
		version is 1:18:0,
		author is 'Paulo Moura',
		date is 2026-12-30,
		comment is 'Unit tests for the "logtalk" built-in object.'
	]).

	% basic properties

	succeeds(logtalk_01) :-
		current_object(logtalk).

	succeeds(logtalk_02) :-
		object_property(logtalk, built_in).

	succeeds(logtalk_03) :-
		object_property(logtalk, static).

	succeeds(logtalk_04) :-
		(	current_logtalk_flag(threads, supported) ->
			object_property(logtalk, threaded)
		;	true
		).

	succeeds(logtalk_05) :-
		object_property(logtalk, context_switching_calls).

	succeeds(logtalk_06) :-
		\+ object_property(logtalk, dynamic_declarations).

	succeeds(logtalk_07) :-
		\+ object_property(logtalk, complements).

	succeeds(logtalk_08) :-
		\+ object_property(logtalk, events).

	% entity_prefix/2 tests

	succeeds(logtalk_09) :-
		logtalk::entity_prefix(foo, Prefix),
		logtalk::entity_prefix(Entity, Prefix),
		Entity == foo.

	succeeds(logtalk_10) :-
		logtalk::entity_prefix(foo(_), Prefix),
		logtalk::entity_prefix(Entity, Prefix),
		^^variant(Entity, foo(_)).

	succeeds(logtalk_11) :-
		logtalk::compile_predicate_heads(bar(_), logtalk, Compiled, _),
		logtalk::decompile_predicate_heads(Compiled, Entity, Type, Decompiled),
		Entity == logtalk,
		Type == object,
		^^variant(Decompiled, bar(_)).

	succeeds(logtalk_12) :-
		logtalk::compile_predicate_indicators(bar/1, logtalk, Compiled),
		logtalk::decompile_predicate_indicators(Compiled, Entity, Type, Decompiled),
		Entity == logtalk,
		Type == object,
		Decompiled == bar/1.

	% loaded_file/1 tests

	succeeds(logtalk_13) :-
		forall(
			logtalk::loaded_file(File),
			(atom(File), logtalk::loaded_file(File))
		).

	fails(logtalk_14) :-
		logtalk::loaded_file(non_loaded_file).

	succeeds(logtalk_15) :-
		forall(
			(	logtalk::loaded_file(File),
				os::decompose_file_name(File, Directory, Basename)
			),
			(	logtalk::loaded_file_property(File, directory(Directory0)), Directory0 == Directory,
				logtalk::loaded_file_property(File, basename(Basename0)), Basename0 == Basename
			)
		).

	test(logtalk_38, true(\+ logtalk::loaded_file(File))) :-
		logtalk::expand_library_path(core('sort_a.lgt'), File).

	% loaded_file_property/2 tests

	succeeds(logtalk_16) :-
		logtalk::loaded_file_property(SourceFile, basename('tests.lgt')), !,
		logtalk::loaded_file_property(SourceFile, directory(Directory)), atom(Directory),
		logtalk::loaded_file_property(SourceFile, mode(Mode)), atom(Mode), mode(Mode),
		logtalk::loaded_file_property(SourceFile, flags(Flags)), ground(Flags), flags(Flags),
		logtalk::loaded_file_property(SourceFile, text_properties(Properties)), ground(Properties), text_properties(Properties),
		logtalk::loaded_file_property(SourceFile, target(ObjectFile)), atom(ObjectFile),
		logtalk::loaded_file_property(SourceFile, modified(TimeStamp)),	ground(TimeStamp),
		logtalk::loaded_file_property(SourceFile, parent(ParentFile)), atom_concat(_, 'tester.lgt', ParentFile),
		(	logtalk::loaded_file_property(SourceFile, library(Library)) ->
			Library == startup
		;	true
		),
		logtalk::loaded_file_property(SourceFile, object(Object)), Object == tests.

	succeeds(logtalk_17) :-
		object_property(logtalk, file(SourceFile)),
		logtalk::loaded_file_property(SourceFile, object(Object, Start, End)), Object == logtalk, Start =< End.

	succeeds(logtalk_18) :-
		category_property(core_messages, file(SourceFile)),
		logtalk::loaded_file_property(SourceFile, category(Category, Start, End)), Category == core_messages, Start =< End.

	succeeds(logtalk_19) :-
		protocol_property(expanding, file(SourceFile)),
		logtalk::loaded_file_property(SourceFile, protocol(Protocol, Start, End)), Protocol == expanding, Start =< End.

	test(logtalk_39, true(\+ logtalk::loaded_file_property(Path, _))) :-
		object_property(sort_a, file(File)),
		atom_concat(File, '/', Path).

	test(logtalk_40, true(Direct == Enumerated)) :-
		findall(File-Mode, (logtalk::loaded_file(File), logtalk::loaded_file_property(File, mode(Mode))), Direct),
		findall(File-Mode, logtalk::loaded_file_property(File, mode(Mode)), Enumerated).

	% loaded_files_topological_sort/1 tests

	succeeds(logtalk_20) :-
		logtalk::loaded_files_topological_sort(_TopSorted).

	test(logtalk_42, true(list::subsequence(Sorted, [E, AddOn], _))) :-
		object_property(sort_e, file(E)),
		category_property(sort_add_on, file(AddOn)),
		logtalk::loaded_files_topological_sort(Sorted).

	% loaded_files_topological_sort/2 tests

	succeeds(logtalk_21) :-
		findall(File, logtalk::loaded_file_property(File, library(core)), Files),
		sort(Files, Sorted),
		logtalk::loaded_files_topological_sort(Sorted, _TopSorted).

	test(logtalk_29, true(Sorted == [B, A])) :-
		object_property(sort_a, file(A)),
		object_property(sort_b, file(B)),
		logtalk::loaded_files_topological_sort([A, B, A], Sorted).

	test(logtalk_30, true(Sorted == [C, A])) :-
		object_property(sort_a, file(A)),
		object_property(sort_c, file(C)),
		logtalk::loaded_files_topological_sort([A, C], Sorted).

	test(logtalk_31, true(Sorted == [Tester, A, B, C])) :-
		object_property(sort_a, file(A)),
		object_property(sort_b, file(B)),
		object_property(sort_c, file(C)),
		^^file_path('tester.lgt', Tester),
		% B and C depend on each other and A depends on both
		logtalk::loaded_files_topological_sort([C, B, Tester, A], Sorted).

	test(logtalk_33, true(Sorted == [B, D, A])) :-
		object_property(sort_a, file(A)),
		protocol_property(sort_b_protocol, file(B)),
		protocol_property(sort_d_protocol, file(D)),
		% both A and D become ready when B is selected
		logtalk::loaded_files_topological_sort([D, A, B], Sorted).

	test(logtalk_34, true(Sorted == [C, D, A])) :-
		object_property(sort_a, file(A)),
		protocol_property(sort_c_protocol, file(C)),
		category_property(sort_d_category, file(D)),
		% the category in D depends on the protocol in C
		logtalk::loaded_files_topological_sort([A, C, D], Sorted).

	test(logtalk_41, true(Sorted == [E, D, A])) :-
		object_property(sort_a, file(A)),
		category_property(sort_d_category, file(D)),
		object_property(sort_e, file(E)),
		% A and D both contribute clauses to multifile predicates declared in E
		logtalk::loaded_files_topological_sort([A, D, E], Sorted).

	test(logtalk_43, true((Sorted1 == [E, AddOn], Sorted2 == Sorted1))) :-
		object_property(sort_e, file(E)),
		category_property(sort_add_on, file(AddOn)),
		logtalk::loaded_files_topological_sort([AddOn, E], Sorted1),
		logtalk::loaded_files_topological_sort([E, AddOn], Sorted2).

	% expand_library_path/2 tests

	deterministic(logtalk_22) :-
		logtalk::expand_library_path(core, Path),
		atom(Path).

	deterministic(logtalk_23) :-
		logtalk::expand_library_path(core(logtalk), Path),
		atom(Path).

	fails(logtalk_24) :-
		logtalk::expand_library_path(non_existing_library_alias, _).

	fails(logtalk_25) :-
		logtalk::expand_library_path(non_existing_library_alias(some_file), _).

	% file_type_extension/2 tests

	succeeds(logtalk_26) :-
		forall(
			logtalk::file_type_extension(Type, Extension),
			(atom(Type), atom(Extension))
		).

	succeeds(logtalk_27) :-
		setof(
			Type,
			Extension^(logtalk::file_type_extension(Type, Extension)),
			Extensions
		),
		(	Extensions == [logtalk, object, prolog, source, tmp] ->
			true
		;	% not all backend Prolog compilers generate temporary
			% files when compiling source files
			Extensions == [logtalk, object, prolog, source]
		).

	succeeds(logtalk_28) :-
		findall(
			LogtalkExtension,
			logtalk::file_type_extension(logtalk, LogtalkExtension),
			LogtalkExtensions
		),
		findall(
			PrologExtension,
			logtalk::file_type_extension(prolog, PrologExtension),
			LogtalkPrologExtensions0,
			LogtalkExtensions
		),
		sort(LogtalkPrologExtensions0, LogtalkPrologExtensions),
		setof(
			SourceExtension,
			logtalk::file_type_extension(source, SourceExtension),
			SourceExtensions
		),
		LogtalkPrologExtensions == SourceExtensions.

	% print_message/3 tests

	test(logtalk_32, true(Assertion), [cleanup((^^clean_text_output, ^^clean_file('message_log.txt')))]) :-
		^^file_path('message_log.txt', File),
		^^create_text_file(File, ''),
		^^set_text_output(message_output, ''),
		logtalk::print_message(information, file_log_test(File, 'FILE '), [first, second]),
		^^check_text_output(message_output, '% - first\n% - second\n'),
		^^text_file_assertion(File, 'FILE - first\nFILE - second\n', Assertion).

	test(logtalk_35, true(Error == file_logging_error), [cleanup((^^clean_text_output, ^^clean_file('message_log.txt')))]) :-
		^^file_path('message_log.txt', File),
		^^set_text_output(message_output, ''),
		catch(logtalk::print_message(information, file_log_test(File, 'THROW '), @message), Error, true),
		\+ stream_property(_, file_name(File)),
		^^check_text_output(message_output, '% message\n').

	test(logtalk_36, true((FileAssertion, OutputAssertion, var(Stream))), [cleanup((^^clean_text_output, ^^clean_file('message_log.txt')))]) :-
		^^file_path('message_log.txt', File),
		^^create_text_file(File, ''),
		^^set_text_output(message_output, ''),
		logtalk::print_message(information, file_log_test(File, 'FILE '), [Stream]>>write(Stream, message)),
		^^text_output_assertion(message_output, '% message\n', OutputAssertion),
		^^text_file_assertion(File, 'FILE message\n', FileAssertion).

	test(logtalk_37, true((FileAssertion, OutputAssertion, var(Stream), var(Prefix))), [cleanup((^^clean_text_output, ^^clean_file('message_log.txt')))]) :-
		^^file_path('message_log.txt', File),
		^^create_text_file(File, ''),
		^^set_text_output(message_output, ''),
		Message = [Stream, Prefix]>>(write(Stream, Prefix), write(Stream, message)),
		logtalk::print_message(information, file_log_test(File, 'FILE '), Message),
		^^text_output_assertion(message_output, '% message\n', OutputAssertion),
		^^text_file_assertion(File, 'FILE message\n', FileAssertion).

	:- multifile(logtalk::message_prefix_stream/4).
	:- dynamic(logtalk::message_prefix_stream/4).
	logtalk::message_prefix_stream(information, file_log_test(_, _), '% ', message_output).

	:- multifile(logtalk::message_prefix_file/6).
	:- dynamic(logtalk::message_prefix_file/6).
	logtalk::message_prefix_file(information, file_log_test(File, Prefix), Prefix, File, append, []).

	:- multifile(logtalk::print_message_token/4).
	:- dynamic(logtalk::print_message_token/4).
	logtalk::print_message_token(_, 'THROW ', end(_), _) :-
		throw(file_logging_error).

	% auxiliary predicates

	mode(debug).
	mode(normal).
	mode(optimal).

	flags([]).
	flags([Flag| Flags]) :-
		flag(Flag),
		flags(Flags).

	flag(Flag) :-
		functor(Flag, Functor, 1),
		atom(Functor).

	text_properties([]).
	text_properties([Property| Properties]) :-
		text_property(Property),
		text_properties(Properties).

	text_property(bom(BOM)) :-
		(BOM == true -> true; BOM == false).
	text_property(encoding(Encoding)) :-
		atom(Encoding).

:- end_object.
