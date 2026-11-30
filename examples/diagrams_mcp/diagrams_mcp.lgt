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


:- object(diagrams_mcp,
	implements([mcp_tool_protocol, mcp_multiround_protocol, mcp_task_protocol])).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-11-29,
		comment is 'MCP Tasks example that generates DOT diagrams and then asks the client to choose their final Graphviz format.'
	]).

	:- uses(list, [
		member/2, length/2
	]).

	:- uses(os, [
		directory_files/3, path_concat/3,
		resolve_command_path/2, shell/1
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	capabilities([tasks]).

	tools([
		tool(generate_diagrams, generate_diagrams, 1)
	]).

	:- public(output_schema/2).
	:- mode(output_schema(+atom, -compound), zero_or_one).
	:- info(output_schema/2, [
		comment is 'Overrides the tool output schema with the final diagram artifact fields.',
		argnames is ['Tool', 'Schema']
	]).

	output_schema(generate_diagrams, {
		type-object,
		properties-{
			directory-{type-string},
			format-{type-string, enum-[svg, png, pdf]},
			dotFiles-{type-array, items-{type-string}},
			files-{type-array, items-{type-string}}
		},
		required-[directory, format, dotFiles, files]
	}).

	:- public(generate_diagrams/1).
	:- mode(generate_diagrams(+atom), one).
	:- info(generate_diagrams/1, [
		comment is 'Generates DOT diagrams for a source directory. Under MCP, the task-enabled multi-round implementation asks the client to select the final output format before conversion.',
		argnames is ['Source']
	]).

	% Synchronous predicate used by direct calls and normal auto-dispatch.
	% MCP Tasks clients use tool_call_round/4 below instead.
	generate_diagrams(Source) :-
		diagrams::directory(Source).

	% A ten-minute lifetime and a short suggested poll interval make the
	% two-stage process visible to clients without retaining stale tasks.
	task_policy(generate_diagrams, _Arguments, 600000, 250).

	tool_call_round(generate_diagrams, Arguments, Context, RoundResult) :-
		Context = request_context(_ClientCapabilities, InputResponses, RequestState, _Progress),
		(	RequestState == none ->
			start_generation(Arguments, RoundResult)
		;	RequestState = diagram_request(Source, Directory, DotFiles) ->
			finish_generation(Source, Directory, DotFiles, InputResponses, RoundResult)
		;	RoundResult = complete(error('Invalid diagram task state.'))
		).

	start_generation(Arguments, RoundResult) :-
		(	member(source-Source, Arguments) ->
			output_directory(Directory),
			(	diagrams::directory(diagrams_mcp, Source, [output_directory(Directory)]),
				dot_files(Directory, DotFiles) ->
				RoundResult = input_required(
					[input_request(format, form_elicitation(
						'Choose the final format for the generated DOT diagrams.',
						{type-object, properties-{
							format-{type-string, enum-[svg, png, pdf]}
						}, required-[format]}
					))],
					diagram_request(Source, Directory, DotFiles)
				)
			;	RoundResult = complete(error(
					'The diagrams tool did not generate any DOT files in dot_dias.'
				))
			)
		;	RoundResult = complete(error('Missing source argument.'))
		).

	finish_generation(Source, Directory, DotFiles, InputResponses, RoundResult) :-
		(	member(input_response(format, accept(Content)), InputResponses),
			content_format(Content, Format),
			member(Format, [svg, png, pdf]) ->
			(	convert_dot_files(DotFiles, Format, Files) ->
				length(Files, Count),
				atomic_list_concat(['Generated ', Count, ' ', Format,' diagrams in ', Directory, '.'], Text),
				RoundResult = complete(structured(
					[text(Text)],
					{directory-Directory, format-Format, dotFiles-DotFiles, files-Files}
				))
			;	RoundResult = complete(error('Graphviz failed to convert the DOT diagrams.'))
			)
		;	RoundResult = input_required(
				[input_request(format, form_elicitation(
					'Choose svg, png, or pdf as the final diagram format.',
					{type-object, properties-{
						format-{type-string, enum-[svg, png, pdf]}
					}, required-[format]}
				))],
				diagram_request(Source, Directory, DotFiles)
			)
		).

	content_format({Pairs}, Format) :-
		!,
		curly_member(format-Format, Pairs).
	content_format(Format, Format).

	curly_member(Pair, (Pair, _)) :-
		!.
	curly_member(Pair, (_, Rest)) :-
		!,
		curly_member(Pair, Rest).
	curly_member(Pair, Pair).

	dot_files(Directory, DotFiles) :-
		directory_files(
			Directory,
			DotFiles,
			[paths(absolute), type(regular), extensions(['.dot'])]
		),
		DotFiles = [_| _].

	output_directory(Directory) :-
		this(This),
		object_property(This, file(_, ExampleDirectory)),
		path_concat(ExampleDirectory, dot_dias, Directory).

	convert_dot_files([], _Format, []).
	convert_dot_files([DotFile| DotFiles], Format, [File| Files]) :-
		converted_file(DotFile, Format, File),
		convert_dot_file(DotFile, Format, File),
		convert_dot_files(DotFiles, Format, Files).

	converted_file(DotFile, Format, File) :-
		sub_atom(DotFile, 0, _, 4, Stem),
		atomic_list_concat([Stem, '.', Format], File).

	convert_dot_file(DotFile, Format, File) :-
		resolve_command_path(dot, Executable),
		atomic_list_concat(['"', Executable, '" ', '-T', Format, ' "', DotFile, '" -o "', File, '"'], Command),
		shell(Command).

:- end_object.
