%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 2017-2027 Paulo Moura <pmoura@logtalk.org>
%  SPDX-FileCopyrightText: 2017 Ebrahim Azarisooreh <ebrahim.azarisooreh@gmail.com>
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


:- category(code_metric,
	extends((code_metrics_utilities, options))).

	:- info([
		version is 0:15:4,
		author is 'Ebrahim Azarisooreh and Paulo Moura',
		date is 2027-01-02,
		comment is 'Core predicates for computing source code metrics.'
	]).

	% Much of this interface was adapted from `dead_code_scanner` interface code authored
	% by Paulo Moura and Barry Evans. The original code can be found in the Logtalk source
	% @ tools/dead_code_scanner/dead_code_scanner.lgt

	:- public(entity/1).
	:- mode(entity(+term), zero_or_one).
	:- info(entity/1, [
		comment is 'Scans an entity and prints its metric score.',
		argnames is ['Entity']
	]).

	:- public(file/2).
	:- mode(file(+atom, +list(compound)), zero_or_one).
	:- info(file/2, [
		comment is 'Prints metric scores for all the entities defined in a loaded source file using the given options.',
		argnames is ['File', 'Options']
	]).

	:- public(file/1).
	:- mode(file(+atom), zero_or_one).
	:- info(file/1, [
		comment is 'Prints metric scores for all the entities defined in a loaded source file using default options.',
		argnames is ['File']
	]).

	:- public(directory/2).
	:- mode(directory(+atom, +list(compound)), one).
	:- info(directory/2, [
		comment is 'Scans a directory and prints metric scores for all entities defined in its loaded source files using the given options.',
		argnames is ['Directory', 'Options']
	]).

	:- public(directory/1).
	:- mode(directory(+atom), one).
	:- info(directory/1, [
		comment is 'Scans a directory and prints metric scores for all entities defined in its loaded source files using default options.',
		argnames is ['Directory']
	]).

	:- public(rdirectory/2).
	:- mode(rdirectory(+atom, +list(compound)), one).
	:- info(rdirectory/2, [
		comment is 'Recursive version of the ``directory/1`` predicate using the given options.',
		argnames is ['Directory', 'Options']
	]).

	:- public(rdirectory/1).
	:- mode(rdirectory(+atom), one).
	:- info(rdirectory/1, [
		comment is 'Recursive version of the ``directory/1`` predicate using default options.',
		argnames is ['Directory']
	]).

	:- public(library/2).
	:- mode(library(+atom, +list(compound)), one).
	:- info(library/2, [
		comment is 'Prints metrics scores for all loaded entities from a given library using the given options.',
		argnames is ['Library', 'Options']
	]).

	:- public(library/1).
	:- mode(library(+atom), one).
	:- info(library/1, [
		comment is 'Prints metrics scores for all loaded entities from a given library using default options.',
		argnames is ['Library']
	]).

	:- public(rlibrary/2).
	:- mode(rlibrary(+atom, +list(compound)), one).
	:- info(rlibrary/2, [
		comment is 'Recursive version of the ``library/1`` predicate using the given options.',
		argnames is ['Library', 'Options']
	]).

	:- public(rlibrary/1).
	:- mode(rlibrary(+atom), one).
	:- info(rlibrary/1, [
		comment is 'Recursive version of the ``library/1`` predicate using default options.',
		argnames is ['Library']
	]).

	:- public(all/1).
	:- mode(all(+list(compound)), one).
	:- info(all/1, [
		comment is 'Scans all loaded entities and prints their metric scores using the given options.',
		argnames is ['Options']
	]).

	:- public(all/0).
	:- mode(all, one).
	:- info(all/0, [
		comment is 'Scans all loaded entities and prints their metric scores using default options.'
	]).

	:- public(entity_score/2).
	:- mode(entity_score(@entity_identifier, -ground), zero_or_one).
	:- info(entity_score/2, [
		comment is 'Score is a term that represents the metric score associated with a loaded entity. Fails if the metric does not apply.',
		argnames is ['Entity', 'Score']
	]).

	:- public(library_score/2).
	:- mode(library_score(@atom, -ground), zero_or_one).
	:- info(library_score/2, [
		comment is 'Score is a term that represents the metric score associated with a loaded library source files. Fails if the metric does not apply.',
		argnames is ['Library', 'Score']
	]).

	:- public(rlibrary_score/2).
	:- mode(rlibrary_score(@atom, -ground), zero_or_one).
	:- info(rlibrary_score/2, [
		comment is 'Score is a term that represents the metric score associated with loaded source files from a library and its sub-libraries. Fails if the metric does not apply.',
		argnames is ['Library', 'Score']
	]).

	:- public(file_score/2).
	:- mode(file_score(@atom, -ground), zero_or_one).
	:- info(file_score/2, [
		comment is 'Score is a term that represents the metric score associated with a loaded source file. Fails if the metric does not apply.',
		argnames is ['File', 'Score']
	]).

	:- public(directory_score/2).
	:- mode(directory_score(@atom, -ground), zero_or_one).
	:- info(directory_score/2, [
		comment is 'Score is a term that represents the metric score associated with loaded source files from a directory. Fails if the metric does not apply.',
		argnames is ['Directory', 'Score']
	]).

	:- public(rdirectory_score/2).
	:- mode(rdirectory_score(@atom, -ground), zero_or_one).
	:- info(rdirectory_score/2, [
		comment is 'Score is a term that represents the metric score associated with loaded source files from a directory and its sub-directories. Fails if the metric does not apply.',
		argnames is ['Directory', 'Score']
	]).

	:- public(all_score/1).
	:- mode(all_score(-ground), zero_or_one).
	:- info(all_score/1, [
		comment is 'Score is a term that represents the metric score associated with all loaded source files. Fails if the metric does not apply.',
		argnames is ['Score']
	]).

	:- public(format_entity_score//2).
	:- mode_non_terminal(format_entity_score(@entity_identifier, +ground), one).
	:- info(format_entity_score//2, [
		comment is 'Formats the entity score for pretty printing.',
		argnames is ['Entity', 'Score']
	]).

	:- protected(file_score/3).
	:- mode(file_score(@atom, -ground, +list(compound)), zero_or_one).
	:- info(file_score/3, [
		comment is 'Computes the metric score for a loaded source file using the given options.',
		argnames is ['File', 'Score', 'Options']
	]).

	:- protected(directory_score/3).
	:- mode(directory_score(@atom, -ground, +list(compound)), zero_or_one).
	:- info(directory_score/3, [
		comment is 'Computes the metric score for the loaded source files in a directory using the given options.',
		argnames is ['Directory', 'Score', 'Options']
	]).

	:- protected(rdirectory_score/3).
	:- mode(rdirectory_score(@atom, -ground, +list(compound)), zero_or_one).
	:- info(rdirectory_score/3, [
		comment is 'Computes the metric score for the loaded source files in a directory and its sub-directories using the given options.',
		argnames is ['Directory', 'Score', 'Options']
	]).

	:- protected(library_score/3).
	:- mode(library_score(@atom, -ground, +list(compound)), zero_or_one).
	:- info(library_score/3, [
		comment is 'Computes the metric score for the loaded source files in a library using the given options.',
		argnames is ['Library', 'Score', 'Options']
	]).

	:- protected(rlibrary_score/3).
	:- mode(rlibrary_score(@atom, -ground, +list(compound)), zero_or_one).
	:- info(rlibrary_score/3, [
		comment is 'Computes the metric score for the loaded source files in a library and its sub-libraries using the given options.',
		argnames is ['Library', 'Score', 'Options']
	]).

	:- protected(all_score/2).
	:- mode(all_score(-ground, +list(compound)), zero_or_one).
	:- info(all_score/2, [
		comment is 'Computes the metric score for all loaded source files using the given options.',
		argnames is ['Score', 'Options']
	]).

	:- protected(process_entity/2).
	:- mode(process_entity(+atom, @entity_identifier), one).
	:- info(process_entity/2, [
		comment is 'Processes an entity of the given kind.',
		argnames is ['Kind', 'Entity']
	]).

	:- protected(process_file/2).
	:- mode(process_file(+atom, +list(compound)), one).
	:- info(process_file/2, [
		comment is 'Processes a source file using the given options.',
		argnames is ['Path', 'Options']
	]).

	:- protected(process_directory/2).
	:- mode(process_directory(+atom, +list(compound)), one).
	:- info(process_directory/2, [
		comment is 'Processes a directory of source files using the given options.',
		argnames is ['Path', 'Options']
	]).

	:- protected(process_rdirectory/2).
	:- mode(process_rdirectory(+atom, +list(compound)), one).
	:- info(process_rdirectory/2, [
		comment is 'Recursively process a directory of source files using the given options.',
		argnames is ['Path', 'Options']
	]).

	:- protected(process_library/2).
	:- mode(process_library(+atom, +list(compound)), one).
	:- info(process_library/2, [
		comment is 'Processes a library of source files using the given options.',
		argnames is ['Library', 'Options']
	]).

	:- protected(process_rlibrary/2).
	:- mode(process_rlibrary(+atom, +list(compound)), one).
	:- info(process_rlibrary/2, [
		comment is 'Recursively process a library of source files using the given options.',
		argnames is ['Library', 'Options']
	]).

	:- protected(process_all/1).
	:- mode(process_all(+list(compound)), one).
	:- info(process_all/1, [
		comment is 'Processes all loaded source code using the given options.',
		argnames is ['Options']
	]).

	:- protected(sub_directory/3).
	:- mode(sub_directory(+atom, -atom, +list(compound)), zero_or_more).
	:- info(sub_directory/3, [
		comment is 'Enumerates each sub-directory containing loaded files once, respecting directory and file exclusions.',
		argnames is ['Directory', 'SubDirectory', 'Options']
	]).

	:- protected(sub_library/2).
	:- mode(sub_library(+atom, -atom), zero_or_more).
	:- info(sub_library/2, [
		comment is 'Enumerates, by backtracking, all library sub-libraries.',
		argnames is ['Library', 'SubLibrary']
	]).

	:- protected(rlibrary_scores/3).
	:- mode(rlibrary_scores(+atom, -list(ground), +list(compound)), zero_or_one).
	:- info(rlibrary_scores/3, [
		comment is 'Collects one score per selected library in a recursive library scan.',
		argnames is ['Library', 'Scores', 'Options']
	]).

	:- protected(all_file/2).
	:- mode(all_file(-atom, +list(compound)), zero_or_more).
	:- info(all_file/2, [
		comment is 'Enumerates loaded source files respecting directory and file exclusions.',
		argnames is ['File', 'Options']
	]).

	:- uses(logtalk, [
		expand_library_path/2, file_type_extension/2,
		loaded_file_property/2,
		print_message/3
	]).

	:- uses(list, [
		member/2
	]).

	:- uses(os, [
		absolute_file_name/2, internal_os_path/2,
		decompose_file_name/4,
		directory_exists/1,
		date_time/7
	]).

	:- uses(type, [
		valid/2
	]).

	%%%%%%%%%%%%%%%%%%
	%% Entity scans %%
	%%%%%%%%%%%%%%%%%%

	entity(Entity) :-
		(	^^entity_kind(Entity, Kind) ->
			true
		;	print_message(warning, code_metrics, unknown(entity,Entity)),
			fail
		),
		write_scan_header('Entity'),
		::process_entity(Kind, Entity),
		write_scan_footer('Entity').

	%%%%%%%%%%%%%%%%
	%% File scans %%
	%%%%%%%%%%%%%%%%

	file(Source, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		(	locate_file(Source, Path) ->
			write_scan_header('File'),
			::process_file(Path, Options),
			write_scan_footer('File')
		;	print_message(warning, code_metrics, unknown(file,Source)),
			fail
		).

	file(Source) :-
		file(Source, []).

	process_file(Path, Options) :-
		^^option(exclude_entities(ExcludedEntities), Options),
		print_message(information, code_metrics, scanning_file(Path)),
		forall(
			(	file_entity(Path, Kind, Entity),
				\+ member(Entity, ExcludedEntities)
			),
			::process_entity(Kind, Entity)
		).

	file_entity(Path, object, Entity) :-
		loaded_file_property(Path, object(Entity)).
	file_entity(Path, protocol, Entity) :-
		loaded_file_property(Path, protocol(Entity)).
	file_entity(Path, category, Entity) :-
		loaded_file_property(Path, category(Entity)).

	% file given in library notation
	locate_file(LibraryNotation, Path) :-
		compound(LibraryNotation),
		!,
		LibraryNotation =.. [Library, Name],
		expand_library_path(Library, LibraryPath),
		atom_concat(LibraryPath, Name, Source),
		locate_file(Source, Path).
	% file given using its name or basename
	locate_file(Source, Path) :-
		add_extension(Source, Basename),
		loaded_file_property(Path, basename(Basename)),
		% check that there isn't another file with the same basename
		% from a different directory
		\+ (
			loaded_file_property(OtherPath, basename(Basename)),
			Path \== OtherPath
		),
		!.
	% file given using a full path
	locate_file(Source, Path) :-
		add_extension(Source, SourceWithExtension),
		loaded_file_property(Path, basename(Basename)),
		loaded_file_property(Path, directory(Directory)),
		atom_concat(Directory, Basename, SourceWithExtension),
		!.

	add_extension(Source, SourceWithExtension) :-
		% ensure that Source is not specified using library notation
		atom(Source),
		decompose_file_name(Source, _, _, SourceExtension),
		(	file_type_extension(source, SourceExtension) ->
			% source file extension present
			SourceWithExtension = Source
		;	% try possible source extensions
			file_type_extension(source, Extension),
			atom_concat(Source, Extension, SourceWithExtension)
		).

	%%%%%%%%%%%%%%%%%%%%%
	%% Directory scans %%
	%%%%%%%%%%%%%%%%%%%%%

	directory(Directory, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		(	normalize_directory_path(Directory, Path),
			directory_exists(Path) ->
			write_scan_header('Directory'),
			::process_directory(Path, Options),
			write_scan_footer('Directory')
		;	print_message(warning, code_metrics, unknown(directory,Directory)),
			fail
		).

	directory(Directory) :-
		directory(Directory, []).

	%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
	%% Recursive directory scans %%
	%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

	rdirectory(Directory, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		(	normalize_directory_path(Directory, Path),
			directory_exists(Path) ->
			write_scan_header('Recursive directory'),
			::process_rdirectory(Path, Options),
			write_scan_footer('Recursive directory')
		;	print_message(warning, code_metrics, unknown(directory,Directory)),
			fail
		).

	rdirectory(Directory) :-
		rdirectory(Directory, []).

	process_rdirectory(Directory, Options) :-
		::process_directory(Directory, Options),
		forall(
			sub_directory(Directory, SubDirectory, Options),
			::process_directory(SubDirectory, Options)
		).

	sub_directory(Directory, SubDirectory, Options) :-
		^^option(exclude_directories(ExcludedDirectories), Options),
		setof(Path, File^directory_file(Path, Options, File), Directories),
		member(SubDirectory, Directories),
		Directory \== SubDirectory,
		sub_atom(SubDirectory, 0, _, _, Directory),
		\+ excluded_directory(SubDirectory, ExcludedDirectories).

	excluded_directory(Path, ExcludedDirectories) :-
		member(ExcludedDirectory, ExcludedDirectories),
		sub_atom(Path, 0, _, _, ExcludedDirectory).

	%%%%%%%%%%%%%%%%%%%
	%% Library scans %%
	%%%%%%%%%%%%%%%%%%%

	library(Library, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		(	logtalk_library_path(Library, _) ->
			write_scan_header('Library'),
			::process_library(Library, Options),
			write_scan_footer('Library')
		;	print_message(warning, code_metrics, unknown(library,Library)),
			fail
		).

	library(Library) :-
		library(Library, []).

	process_library(Library, Options) :-
		expand_library_path(Library, LibraryPath),
		::process_directory(LibraryPath, Options).

	%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
	%% Recursive library scans %%
	%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

	rlibrary(Library, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		(	logtalk_library_path(Library, _) ->
			write_scan_header('Recursive library'),
			::process_rlibrary(Library, Options),
			write_scan_footer('Recursive library')
		;	print_message(warning, code_metrics, unknown(library,Library)),
			fail
		).

	rlibrary(Library) :-
		rlibrary(Library, []).

	process_rlibrary(Library, Options) :-
		expand_library_path(Library, Path),
		forall(
			rlibrary_member(Library, Path, Member, Options),
			::process_library(Member, Options)
		).

	rlibrary_scores(Library, Scores, Options) :-
		expand_library_path(Library, Path),
		findall(
			Score,
			(	rlibrary_member(Library, Path, Member, Options),
				::library_score(Member, Score, Options)
			),
			Scores
		).

	rlibrary_member(TopLibrary, TopPath, Library, Options) :-
		^^option(exclude_directories(ExcludedDirectories), Options),
		(	Library = TopLibrary,
			Path = TopPath
		;	^^option(exclude_libraries(ExcludedLibraries), Options),
			% group eligible aliases by path and use the first one for each sub-directory
			setof(
				Alias,
				(	sub_library(TopLibrary, TopPath, Alias, Path),
					Path \== TopPath,
					\+ member(Alias, ExcludedLibraries)
				),
				[Library| _]
			)
		),
		\+ excluded_directory(Path, ExcludedDirectories).

	sub_library(Library, SubLibrary) :-
		expand_library_path(Library, Path),
		sub_library(Library, Path, SubLibrary, _).

	sub_library(Library, Path, SubLibrary, SubPath) :-
		logtalk_library_path(SubLibrary, _),
		Library \== SubLibrary,
		expand_library_path(SubLibrary, SubPath),
		sub_atom(SubPath, 0, _, _, Path).

	%%%%%%%%%%%%%%%%%%%%%%%
	%% Scan all entities %%
	%%%%%%%%%%%%%%%%%%%%%%%

	all(UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		write_scan_header('All entities'),
		::process_all(Options),
		write_scan_footer('All entities').

	all :-
		all([]).

	process_all(Options) :-
		^^option(exclude_entities(ExcludedEntities), Options),
		^^option(exclude_directories(ExcludedDirectories), Options),
		^^option(exclude_files(ExcludedFiles), Options),
		forall(
			(	all(Kind, Entity),
				\+ member(Entity, ExcludedEntities),
				included_entity_file(Entity, ExcludedDirectories, ExcludedFiles)
			),
			::process_entity(Kind, Entity)
		).

	included_entity_file(_, [], []) :-
		!.
	included_entity_file(Entity, ExcludedDirectories, ExcludedFiles) :-
		(	^^entity_property(Entity, file(Basename, Directory)) ->
			\+ excluded_directory(Directory, ExcludedDirectories),
			atom_concat(Directory, Basename, File),
			^^not_excluded_file(ExcludedFiles, File, Basename)
		;	true
		).

	all(object, Entity) :-
		current_object(Entity).
	all(category, Entity) :-
		current_category(Entity).
	all(protocol, Entity) :-
		current_protocol(Entity).

	all_file(File, Options) :-
		^^option(exclude_directories(ExcludedDirectories), Options),
		^^option(exclude_files(ExcludedFiles), Options),
		loaded_file_property(File, basename(Basename)),
		\+ excluded_directory(File, ExcludedDirectories),
		^^not_excluded_file(ExcludedFiles, File, Basename).

	% internal/common predicates

	process_directory(Directory, Options) :-
		print_message(information, code_metrics, scanning_directory(Directory)),
		forall(
			directory_file(Directory, Options, File),
			::process_file(File, Options)
		).

	directory_file(Directory, Options, File) :-
		^^option(exclude_files(ExcludedFiles), Options),
		loaded_file_property(File, directory(Directory)),
		loaded_file_property(File, basename(Basename)),
		^^not_excluded_file(ExcludedFiles, File, Basename).

	write_scan_header(Type) :-
		print_message(silent, code_metrics, scan_started),
		date_time(Year, Month, Day, Hours, Minutes, Seconds, _),
		print_message(
			information,
			code_metrics,
			scan_start_date_time(Type, Year, Month, Day, Hours, Minutes, Seconds)
		).

	write_scan_footer(Type) :-
		date_time(Year, Month, Day, Hours, Minutes, Seconds, _),
		print_message(
			information,
			code_metrics,
			scan_end_date_time(Type, Year, Month, Day, Hours, Minutes, Seconds)
		),
		print_message(silent, code_metrics, scan_ended).

	% default definitions

	file_score(Source, Score) :-
		locate_file(Source, Path),
		^^default_options(Options),
		::file_score(Path, Score, Options).

	directory_score(Directory, Score) :-
		normalize_directory_path(Directory, Path),
		directory_exists(Path),
		^^default_options(Options),
		::directory_score(Path, Score, Options).

	rdirectory_score(Directory, Score) :-
		normalize_directory_path(Directory, Path),
		directory_exists(Path),
		^^default_options(Options),
		::rdirectory_score(Path, Score, Options).

	library_score(Library, Score) :-
		^^default_options(Options),
		::library_score(Library, Score, Options).

	rlibrary_score(Library, Score) :-
		^^default_options(Options),
		::rlibrary_score(Library, Score, Options).

	all_score(Score) :-
		^^default_options(Options),
		::all_score(Score, Options).

	process_entity(Kind, Entity) :-
		print_message(information, code_metrics, scanning_entity(Kind, Entity)),
		(	::entity_score(Entity, Score) ->
			self(Metric),
			print_message(information, code_metrics, entity_score(Metric, Entity, Score))
		;	true
		).

	format_entity_score(_Entity, Score) -->
		{self(Metric)},
		['~w score: ~w'-[Metric, Score], nl].

	% options

	% by default, don't exclude any directories:
	default_option(exclude_directories([])).
	% by default, don't exclude any source files:
	default_option(exclude_files([])).
	% by default, don't exclude any entities:
	default_option(exclude_entities([])).
	% by default, exclude only the "startup" and "scratch_directory" libraries:
	default_option(exclude_libraries([startup, scratch_directory])).

	valid_option(exclude_directories(Directories)) :-
		valid(list(atom), Directories).
	valid_option(exclude_files(Files)) :-
		valid(list(atom), Files).
	valid_option(exclude_entities(Entities)) :-
		valid(list(entity_identifier), Entities).
	valid_option(exclude_libraries(Libraries)) :-
		valid(list(atom), Libraries).

	fix_option(exclude_directories(Directories0), exclude_directories(Directories)) :-
		normalize_directory_paths(Directories0, Directories).

	normalize_directory_paths([], []).
	normalize_directory_paths([Directory0| Directories0], [Directory| Directories]) :-
		normalize_directory_path(Directory0, Directory),
		normalize_directory_paths(Directories0, Directories).

	normalize_directory_path(Directory0, Directory) :-
		internal_os_path(Directory1, Directory0),
		absolute_file_name(Directory1, Directory2),
		(	sub_atom(Directory2, _, _, 0, '/') ->
			Directory = Directory2
		;	atom_concat(Directory2, '/', Directory)
		).

:- end_category.


:- if(current_logtalk_flag(prolog_dialect, gnu)).
	% workaround gplc limitation when dealing with multifile predicates
	% that are called from a file but not defined in that file
	:- multifile(logtalk_library_path/2).
	:- dynamic(logtalk_library_path/2).
:- endif.
