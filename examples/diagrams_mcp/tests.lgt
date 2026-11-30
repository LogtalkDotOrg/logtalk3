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
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-11-30,
		comment is 'Unit tests for the "diagrams_mcp" example.'
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	:- uses(json_rpc, [
		request/4, is_response/1, is_error_response/1, result/2
	]).

	cover(diagrams_mcp).

	setup :-
		remove_output_directory.

	cleanup :-
		mcp_server_2026_07_28_spec::cleanup,
		remove_output_directory.

	test(diagrams_mcp_capabilities_01, deterministic(Capabilities == [tasks])) :-
		diagrams_mcp::capabilities(Capabilities).

	test(diagrams_mcp_tools_01, true) :-
		diagrams_mcp::tools(Tools),
		memberchk(tool(generate_diagrams, generate_diagrams, 1), Tools).

	test(diagrams_mcp_task_policy_01, deterministic(TTL-Poll == 600000-250)) :-
		diagrams_mcp::task_policy(generate_diagrams, ['Source'-'.'], TTL, Poll).

	test(diagrams_mcp_tools_list_schema_01, true) :-
		prepare_server(Options),
		meta_2026(Meta),
		call_message(Options, 'tools/list', {'_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		is_response(Response),
		\+ is_error_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		member(Tool, Tools),
		has_pair(Tool, name, generate_diagrams),
		has_pair(Tool, inputSchema, InputSchema),
		has_pair(InputSchema, properties, Properties),
		has_pair(Properties, 'Source', SourceProperty),
		has_pair(SourceProperty, type, string),
		has_pair(
			SourceProperty,
			description,
			'Source directory containing the Logtalk files.'
		),
		has_pair(InputSchema, required, Required),
		memberchk('Source', Required),
		\+ has_pair(Properties, source, _).

	test(diagrams_mcp_tasks_discover_01, true) :-
		prepare_server(Options),
		meta_2026(Meta),
		call_message(Options, 'server/discover', {'_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		is_response(Response),
		\+ is_error_response(Response),
		result(Response, Result),
		has_pair(Result, capabilities, Capabilities),
		has_pair(Capabilities, extensions, Extensions),
		has_pair(Extensions, 'io.modelcontextprotocol/tasks', _).

	test(diagrams_mcp_tasks_lifecycle_01, true, [condition(os::resolve_command_path(dot, _))]) :-
		prepare_server(Options),
		meta_2026(Meta),
		example_directory(Source),
		call_message(
			Options,
			'tools/call',
			{name-generate_diagrams, arguments-{'Source'-Source}, '_meta'-Meta},
			1,
			Outcome1
		),
		Outcome1 = reply(Response1),
		is_response(Response1),
		\+ is_error_response(Response1),
		result(Response1, TaskCreated),
		has_pair(TaskCreated, resultType, task),
		has_pair(TaskCreated, taskId, TaskId),

		poll_task(Options, TaskId, input_required, 1000, InputRequired),
		has_pair(InputRequired, status, input_required),
		has_pair(InputRequired, inputRequests, InputRequests),
		has_pair(InputRequests, format, Request),
		has_pair(Request, method, 'elicitation/create'),
		has_pair(Request, params, RequestParams),
		has_pair(RequestParams, requestedSchema, Schema),
		has_pair(Schema, properties, Properties),
		has_pair(Properties, format, FormatProperty),
		has_pair(FormatProperty, enum, Formats),
		memberchk(svg, Formats),
		memberchk(png, Formats),
		memberchk(pdf, Formats),
		dot_files(DotFiles),
		DotFiles \== [],
		all_files_exist(DotFiles),

		call_message(
			Options,
			'tasks/update',
			{
				taskId-TaskId,
				inputResponses-{format-{action-accept, content-{format-svg}}},
				'_meta'-Meta
			},
			2,
			Outcome2
		),
		Outcome2 = reply(Response2),
		is_response(Response2),
		\+ is_error_response(Response2),
		result(Response2, UpdateResult),
		has_pair(UpdateResult, resultType, complete),

		poll_task(Options, TaskId, completed, 1000, Completed),
		has_pair(Completed, result, ToolResult),
		has_pair(ToolResult, resultType, complete),
		has_pair(ToolResult, structuredContent, StructuredContent),
		output_directory(OutputDirectory),
		has_pair(StructuredContent, directory, OutputDirectory),
		has_pair(StructuredContent, format, svg),
		has_pair(StructuredContent, dotFiles, ReportedDotFiles),
		has_pair(StructuredContent, files, SvgFiles),
		ReportedDotFiles \== [],
		SvgFiles \== [],
		all_files_exist(ReportedDotFiles),
		all_files_exist(SvgFiles),
		forall(member(File, SvgFiles), sub_atom(File, _, 4, 0, '.svg')),
		has_pair(ToolResult, content, [TextItem| _]),
		has_pair(TextItem, text, Text),
		sub_atom(Text, _, _, _, 'dot_dias').

	test(diagrams_mcp_tasks_cancel_preserves_dot_files_01, true) :-
		prepare_server(Options),
		meta_2026(Meta),
		example_directory(Source),
		call_message(
			Options,
			'tools/call',
			{name-generate_diagrams, arguments-{'Source'-Source}, '_meta'-Meta},
			1,
			Outcome1
		),
		Outcome1 = reply(Response1),
		result(Response1, TaskCreated),
		has_pair(TaskCreated, taskId, TaskId),
		poll_task(Options, TaskId, input_required, 1000, _),
		dot_files(DotFiles),
		DotFiles \== [],
		all_files_exist(DotFiles),
		call_message(
			Options,
			'tasks/cancel',
			{taskId-TaskId, '_meta'-Meta},
			2,
			Outcome2
		),
		Outcome2 = reply(Response2),
		\+ is_error_response(Response2),
		call_task_get(Options, TaskId, 3, Outcome3),
		Outcome3 = reply(Response3),
		result(Response3, Cancelled),
		has_pair(Cancelled, status, cancelled),
		all_files_exist(DotFiles).

	% auxiliary predicates

	prepare_server(Options) :-
		Options = [
			application(diagrams_mcp),
			application_capabilities([tasks]),
			server_name('diagrams-mcp-tests'),
			server_version('1.0.0'),
			server_title('Diagrams Tasks'),
			cache_ttl(0),
			cache_scope(private)
		],
		mcp_server_2026_07_28_spec::prepare(diagrams_mcp, Options).

	call_message(Options, Method, Params, Id, Outcome) :-
		request(Method, Params, Id, Message),
		mcp_server_2026_07_28_spec::handle_message(Message, Options, Outcome).

	call_task_get(Options, TaskId, Id, Outcome) :-
		meta_2026(Meta),
		call_message(
			Options,
			'tasks/get',
			{taskId-TaskId, '_meta'-Meta},
			Id,
			Outcome
		).

	poll_task(Options, TaskId, ExpectedStatus, Tries, Result) :-
		Tries > 0,
		call_task_get(Options, TaskId, 100, Outcome),
		Outcome = reply(Response),
		\+ is_error_response(Response),
		result(Response, Current),
		has_pair(Current, status, Status),
		(	Status == ExpectedStatus ->
			Result = Current
		;	( Status == failed; Status == cancelled ) ->
			fail
		;	os::sleep(0.01),
			NextTries is Tries - 1,
			poll_task(Options, TaskId, ExpectedStatus, NextTries, Result)
		).

	meta_2026(Meta) :-
		Meta = {
			'io.modelcontextprotocol/protocolVersion'-'2026-07-28',
			'io.modelcontextprotocol/clientCapabilities'-{
				tools-{},
				extensions-{'io.modelcontextprotocol/tasks'-{}}
			}
		}.

	example_directory(Directory) :-
		this(This),
		object_property(This, file(_, Directory)).

	remove_output_directory :-
		output_directory(Directory),
		(	os::directory_exists(Directory) ->
			os::delete_directory_and_contents(Directory)
		;	true
		).

	dot_files(Files) :-
		output_directory(Directory),
		os::directory_files(Directory, Files, [paths(absolute), type(regular), extensions(['.dot'])]).

	all_files_exist([]).
	all_files_exist([File| Files]) :-
		os::file_exists(File),
		all_files_exist(Files).

	output_directory(Directory) :-
		example_directory(ExampleDirectory),
		os::path_concat(ExampleDirectory, dot_dias, Directory).

	has_pair({Pairs}, Key, Value) :-
		curly_member(Key-Value, Pairs).

	curly_member(Pair, (Pair, _)) :-
		!.
	curly_member(Pair, (_, Rest)) :-
		!,
		curly_member(Pair, Rest).
	curly_member(Pair, Pair).

:- end_object.
