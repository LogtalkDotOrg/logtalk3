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


:- object(tptp,
	implements(tptp_protocol),
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-06,
		comment is 'TPTP and TSTP parser, generator, and process-backed Vampire and E prover with SZS status and proof support.',
		see_also is [tptp_lexer, tptp_parser, tptp_writer, tptp_vampire, tptp_eprover, tptp_process, tptp_output]
	]).

	:- uses(type, [
		check/3, valid/2
	]).

	:- uses(list, [
		append/3, length/2, member/2, valid/1 as is_list/1
	]).

	:- uses(reader, [
		file_to_codes/2, stream_to_codes/2
	]).

	:- uses(os, [
		absolute_file_name/2, file_exists/1, resolve_command_path/2
	]).

	parse(Source, Items) :-
		parse(Source, Items, []).

	parse(Source, Items, Options) :-
		context(Context),
		check(ground, Source, Context),
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		^^option(comments(Comments), MergedOptions),
		source_codes(Source, Codes),
		tptp_lexer::tokens(Codes, Tokens),
		tptp_parser::parse(Tokens, Comments, Items).

	parse_formula(Language, Source, Formula) :-
		context(Context),
		check(ground, Language-Source, Context),
		source_codes(Source, Codes),
		tptp_lexer::tokens(Codes, Tokens),
		tptp_parser::parse_formula(Language, Tokens, Formula).

	generate(Sink, Items) :-
		context(Context),
		check(nonvar, Sink, Context),
		check(ground, Items, Context),
		tptp_writer::generate(Items, Codes),
		sink_codes(Sink, Codes).

	generate_formula(Sink, Formula) :-
		context(Context),
		check(nonvar, Sink, Context),
		check(ground, Formula, Context),
		tptp_writer::generate_formula(Formula, Codes),
		sink_codes(Sink, Codes).

	solve(Source, Result) :-
		context(Context),
		solve(Source, Result, Context, []).

	solve(Source, Result, UserOptions) :-
		context(Context),
		solve(Source, Result, Context, UserOptions).

	solve(Source, Result, Context, UserOptions) :-
		check(ground, Source, Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(prover(Prover), Options),
		prover_backend(Prover, Backend),
		Backend::default_executable(DefaultExecutable),
		^^option(executable(Command), Options, executable(DefaultExecutable)),
		executable_path(Command, Executable),
		solve_source(Source, ProcessSource, SourceMap),
		Backend::arguments(Options, Arguments),
		tptp_process::run(
			Executable, Arguments, ProcessSource,
			Codes, Diagnostics, RawStatus, NormalizedStatus
		),
		^^option(proof(Proof), Options),
		catch(
			tptp_output::decode(
				Backend, Codes, RawStatus, NormalizedStatus,
				Diagnostics, SourceMap, Proof, Result
			),
			error(Formal, _),
			throw(error(tptp_prover_error(Formal, NormalizedStatus, Diagnostics, SourceMap), Context))
		).

	% a command name without a directory part is only looked up in the system
	% path (a file with the same name in the current directory is not used)
	executable_path(Command, Executable) :-
		(	directory_part(Command) ->
			(	file_exists(Command) ->
				absolute_file_name(Command, Executable)
			;	existence_error(command, Command)
			)
		;	resolve_command_path(Command, Executable) ->
			true
		;	existence_error(command, Command)
		).

	directory_part(Command) :-
		(	sub_atom(Command, _, _, _, '/')
		;	sub_atom(Command, _, _, _, '\\')
		),
		!.

	solve_source(items(Items), codes(Codes), SourceMap) :-
		!,
		context(Context),
		check(ground, Items, Context),
		check(list, Items, Context),
		unknown_origins(Items, Origins),
		serialize_items(Items, Origins, Codes, SourceMap).
	solve_source(object(Object), codes(Codes), SourceMap) :-
		!,
		(	conforms_to_protocol(Object, tptp_problem_protocol) ->
			findall(Item-Origin, Object::tptp_item(Item, Origin), Pairs),
			items_origins(Pairs, Items, Origins),
			serialize_items(Items, Origins, Codes, SourceMap)
		;	domain_error(tptp_source, object(Object))
		).
	solve_source(file(Path), file(Absolute), []) :-
		!,
		context(Context),
		check(atom, Path, Context),
		absolute_file_name(Path, Absolute),
		(	file_exists(Absolute) ->
			true
		;	existence_error(source_sink, Absolute)
		).
	solve_source(Source, codes(Codes), []) :-
		source_codes(Source, Codes).

	unknown_origins([], []).
	unknown_origins([_| Items], [unknown| Origins]) :-
		unknown_origins(Items, Origins).

	items_origins([], [], []).
	items_origins([Item-Origin| Pairs], [Item| Items], [Origin| Origins]) :-
		context(Context),
		check(ground, Item, Context),
		check_origin(Origin),
		items_origins(Pairs, Items, Origins).

	check_origin(unknown) :-
		!.
	check_origin(source(File, Start, End)) :-
		atom(File),
		integer(Start),
		integer(End),
		Start > 0,
		End >= Start,
		!.
	check_origin(object(Object)) :-
		ground(Object),
		!.
	check_origin(Origin) :-
		domain_error(tptp_origins, Origin).

	serialize_items(Items, Origins, Codes, SourceMap) :-
		serialize_items(Items, Origins, 1, Codes, SourceMap).

	serialize_items([], [], _, [], []).
	serialize_items([Item| Items], [Origin| Origins], Start, Codes, [line(Start, End, Origin)| SourceMap]) :-
		tptp_writer::generate([Item], ItemCodes),
		line_count(ItemCodes, Count),
		End is Start + Count - 1,
		Next is End + 1,
		append(ItemCodes, RestCodes, Codes),
		serialize_items(Items, Origins, Next, RestCodes, SourceMap).

	line_count(Codes, Count) :-
		line_count(Codes, 0, Count).

	line_count([], Count, Count).
	line_count([10| Codes], Count0, Count) :-
		!,
		Count1 is Count0 + 1,
		line_count(Codes, Count1, Count).
	line_count([_| Codes], Count0, Count) :-
		line_count(Codes, Count0, Count).

	prover_backend(vampire, tptp_vampire).
	prover_backend(eprover, tptp_eprover).

	valid_option(comments(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(prover(Prover)) :-
		once((Prover == vampire; Prover == eprover)).
	valid_option(executable(Path)) :-
		atom(Path),
		Path \== ''.
	valid_option(time_limit(Seconds)) :-
		integer(Seconds),
		Seconds >= 0.
	valid_option(memory_limit(Megabytes)) :-
		integer(Megabytes),
		Megabytes >= 0.
	valid_option(proof(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(arguments(Arguments)) :-
		valid(list(atom), Arguments).

	default_option(comments(false)).
	default_option(prover(vampire)).
	default_option(time_limit(0)).
	default_option(memory_limit(0)).
	default_option(proof(true)).
	default_option(arguments([])).

	proof(Result, Item) :-
		check_result(Result),
		Result = tptp_result(_, _, Proof, _),
		Proof = [_| _],
		member(Item, Proof).

	result_property(Result, Property) :-
		check_result(Result),
		Result = tptp_result(Status, Problem, Proof, Properties),
		(	Property = status(Status)
		;	Property = problem(Problem)
		;	Property = proof(Proof)
		;	member(Property, Properties)
		).

	print_result(Result) :-
		check_result(Result),
		Result = tptp_result(Status, Problem, Proof, Properties),
		(	member(prover(Prover), Properties) ->
			write(Prover), write(': ')
		;	true
		),
		write(Status),
		(	Problem == none ->
			true
		;	write(' for '), write(Problem)
		),
		(	Proof == none ->
			true
		;	length(Proof, Count),
			write(' ('), write(Count), write(' proof items)')
		),
		nl.

	check_result(Result) :-
		ground(Result),
		Result = tptp_result(Status, Problem, Proof, Properties),
		atom(Status),
		(	Problem == none ; atom(Problem) ),
		(	Proof == none ; is_list(Proof) ),
		is_list(Properties),
		!.
	check_result(Result) :-
		domain_error(tptp_result, Result).

	source_codes(codes(Codes), Codes) :-
		!,
		context(Context),
		check(codes, Codes, Context).
	source_codes(chars(Chars), Codes) :-
		!,
		context(Context),
		check(chars, Chars, Context),
		atom_chars(Atom, Chars),
		atom_codes(Atom, Codes).
	source_codes(atom(Atom), Codes) :-
		!,
		context(Context),
		check(atom, Atom, Context),
		atom_codes(Atom, Codes).
	source_codes(file(Path), Codes) :-
		!,
		context(Context),
		check(atom, Path, Context),
		file_to_codes(Path, Codes).
	source_codes(stream(Stream), Codes) :-
		!,
		stream_to_codes(Stream, Codes).
	source_codes(Source, _) :-
		domain_error(tptp_source, Source).

	sink_codes(codes(Codes), Codes) :-
		!.
	sink_codes(chars(Chars), Codes) :-
		!,
		atom_codes(Atom, Codes),
		atom_chars(Atom, Chars).
	sink_codes(atom(Atom), Codes) :-
		!,
		atom_codes(Atom, Codes).
	sink_codes(file(Path), Codes) :-
		!,
		context(Context),
		check(atom, Path, Context),
		open(Path, write, Stream),
		catch(write_codes(Codes, Stream), Error, (close(Stream), throw(Error))),
		close(Stream).
	sink_codes(stream(Stream), Codes) :-
		!,
		write_codes(Codes, Stream).
	sink_codes(Sink, _) :-
		domain_error(tptp_sink, Sink).

	write_codes([], _).
	write_codes([Code| Codes], Stream) :-
		put_code(Stream, Code),
		write_codes(Codes, Stream).

	% SZS status lines: "% SZS status Theorem for problem" (the problem name is optional)

	szs_status(Source, Status, Problem) :-
		context(Context),
		check(ground, Source, Context),
		source_codes(Source, Codes),
		split_lines(Codes, Lines),
		member(Line, Lines),
		status_line(Line, Status, Problem),
		!.

	status_line(Line, Status, Problem) :-
		atom_codes('% SZS status ', Prefix),
		append(Prefix, Rest, Line),
		words(Rest, [StatusCodes| Words]),
		atom_codes(Status, StatusCodes),
		(	Words = [For, ProblemCodes| _],
			atom_codes(for, For) ->
			atom_codes(Problem, ProblemCodes)
		;	Problem = none
		).

	words(Codes, Words) :-
		drop_blanks(Codes, Trimmed),
		(	Trimmed == [] ->
			Words = []
		;	take_word(Trimmed, Word, Rest),
			Words = [Word| Words1],
			words(Rest, Words1)
		).

	take_word([], [], []).
	take_word([Code| Codes], Word, Rest) :-
		(	( Code =:= 32 ; Code =:= 9 ; Code =:= 13 ) ->
			Word = [],
			Rest = Codes
		;	Word = [Code| Word1],
			take_word(Codes, Word1, Rest)
		).

	drop_blanks([Code| Codes0], Codes) :-
		( Code =:= 32 ; Code =:= 9 ; Code =:= 13 ),
		!,
		drop_blanks(Codes0, Codes).
	drop_blanks(Codes, Codes).

	split_lines(Codes, Lines) :-
		split_lines(Codes, [], Lines).

	split_lines([], Line, [Reversed]) :-
		!,
		reverse_codes(Line, [], Reversed).
	split_lines([10| Codes], Line, [Reversed| Lines]) :-
		!,
		reverse_codes(Line, [], Reversed),
		split_lines(Codes, [], Lines).
	split_lines([Code| Codes], Line, Lines) :-
		split_lines(Codes, [Code| Line], Lines).

	reverse_codes([], Reversed, Reversed).
	reverse_codes([Code| Codes], Acc, Reversed) :-
		reverse_codes(Codes, [Code| Acc], Reversed).

	% the statuses of the SZS ontology (subset)

	szs_class(Status, Class) :-
		(	szs_success(Status) ->
			Class = success
		;	szs_no_success(Status),
			Class = no_success
		).

	szs_success('Success').
	szs_success('UnsatisfiabilityPreserving').
	szs_success('SatisfiabilityPreserving').
	szs_success('EquiSatisfiable').
	szs_success('Tautology').
	szs_success('Satisfiable').
	szs_success('FinitelySatisfiable').
	szs_success('Theorem').
	szs_success('Equivalent').
	szs_success('TautologousConclusion').
	szs_success('WeakerConclusion').
	szs_success('EquivalentTheorem').
	szs_success('ContradictoryAxioms').
	szs_success('SatisfiableConclusionContradictoryAxioms').
	szs_success('TautologousConclusionContradictoryAxioms').
	szs_success('WeakerConclusionContradictoryAxioms').
	szs_success('CounterUnsatisfiabilityPreserving').
	szs_success('CounterSatisfiabilityPreserving').
	szs_success('CounterEquivalent').
	szs_success('CounterTheorem').
	szs_success('CounterSatisfiable').
	szs_success('Unsatisfiable').
	szs_success('UnsatisfiableConclusion').
	szs_success('UnsatisfiableConclusionContradictoryAxioms').
	szs_success('NoConsequence').
	szs_success('SatisfiableCounterConclusionContradictoryAxioms').
	szs_success('UnsatisfiableCounterConclusionContradictoryAxioms').

	szs_no_success('NoSuccess').
	szs_no_success('Open').
	szs_no_success('Unknown').
	szs_no_success('Assumed').
	szs_no_success('Stopped').
	szs_no_success('Error').
	szs_no_success('OSError').
	szs_no_success('InputError').
	szs_no_success('SyntaxError').
	szs_no_success('SemanticError').
	szs_no_success('TypeError').
	szs_no_success('Forced').
	szs_no_success('User').
	szs_no_success('ResourceOut').
	szs_no_success('Timeout').
	szs_no_success('MemoryOut').
	szs_no_success('GaveUp').
	szs_no_success('Incomplete').
	szs_no_success('Inappropriate').
	szs_no_success('NotTried').
	szs_no_success('NotTriedYet').

	% inference records in TSTP proofs: inference(Rule, Info, Parents)

	inference(fun(inference, [fun(Rule, []), Info, Parents0]), Rule, Info, Parents) :-
		is_list(Info),
		is_list(Parents0),
		parent_names(Parents0, Parents).

	parent_names([], []).
	parent_names([Parent| Parents0], [Name| Names]) :-
		parent_name(Parent, Name),
		parent_names(Parents0, Names).

	parent_name(fun(Name, []), Name) :-
		!.
	parent_name(integer(Name), Name) :-
		!.
	parent_name(colon(Parent, _), Name) :-
		!,
		parent_name(Parent, Name).
	% parents that are not formula names (e.g., theory(equality) or nested inferences)
	parent_name(Parent, Parent).

:- end_object.
