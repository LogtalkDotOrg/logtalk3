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


:- object(tests_2026_07_28,
	extends(lgtunit)).

	:- info([
		version is 1:4:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Unit tests for the MCP 2026-07-28 adapter.'
	]).

	:- uses(json_rpc, [
		request/4, is_response/1, is_error_response/1, result/2, error_code/2, write_message/2,
		read_message/2
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	:- uses(os, [
		sleep/1
	]).

	cover(mcp_server).
	cover(mcp_server_2026_07_28_spec).
	cover(mcp_server_application).
	cover(mcp_server_stdio_transport).

	setup :-
		mcp_server_2026_07_28_spec::cleanup.

	cleanup :-
		^^clean_file('mcp26_in.tmp'),
		^^clean_file('mcp26_out.tmp'),
		mcp_server_2026_07_28_spec::cleanup.

	% facade default spec and transport

	test(mcp26_facade_defaults_01, deterministic) :-
		mcp_server::default_option(spec('2025-06-18')),
		mcp_server::default_option(transport(stdio)).

	% server/discover

	test(mcp26_discover_01, deterministic) :-
		run_2026(
			test_tools_2026,
			[discover_request(1)],
			[Response]
		),
		is_response(Response),
		\+ is_error_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, supportedVersions, Versions),
		memberchk('2026-07-28', Versions),
		has_pair(Result, capabilities, _),
		has_pair(Result, ttlMs, _),
		has_pair(Result, cacheScope, _).

	test(mcp26_discover_server_info_01, deterministic) :-
		run_2026(
			test_tools_2026,
			[discover_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, '_meta', Meta),
		has_pair(Meta, 'io.modelcontextprotocol/serverInfo', ServerInfo),
		has_pair(ServerInfo, name, 'test-server-2026').

	test(mcp26_discover_cache_override_01, deterministic(TTL-Scope == 5000-(public))) :-
		run_2026(
			test_tools_2026,
			[discover_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, ttlMs, TTL),
		has_pair(Result, cacheScope, Scope).

	% required metadata validation

	test(mcp26_missing_meta_01, deterministic(Code == -32602)) :-
		run_2026(
			test_tools_2026,
			[bare_request('server/discover', 1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	test(mcp26_unsupported_version_01, deterministic(Code == -32022)) :-
		run_2026(
			test_tools_2026,
			[discover_version_request('2025-06-18', 1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	test(mcp26_initialize_rejected_01, deterministic) :-
		run_2026(
			test_tools_2026,
			[initialize_2026_style(1)],
			[Response]
		),
		is_error_response(Response).

	% tools/list and tools/call

	test(mcp26_tools_list_01, deterministic) :-
		run_2026(
			test_tools_2026,
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, tools, Tools),
		Tools = [_| _],
		once((
			member(EchoTool, Tools),
			has_pair(EchoTool, name, echo),
			has_pair(EchoTool, inputSchema, EchoInputSchema),
			has_pair(EchoInputSchema, properties, EchoProperties),
			has_pair(EchoProperties, 'Input', InputProperty),
			has_pair(InputProperty, description, '')
		)),
		has_pair(Result, ttlMs, 1000),
		has_pair(Result, cacheScope, private).

	test(mcp26_tools_call_complete_01, deterministic(sub_atom(Text, _, _, _, hello))) :-
		run_2026(
			test_tools_2026,
			[tools_call_request(echo, {'Input'-hello}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, content, [Item| _]),
		has_pair(Item, text, Text),
		has_pair(Result, structuredContent, StructuredContent),
		has_pair(StructuredContent, 'Output', hello).

	test(mcp26_tools_call_unknown_01, deterministic(Code == -32602)) :-
		run_2026(
			test_tools_2026,
			[tools_call_request(no_such_tool, {}, 1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	% MRTR: one-round input_required then complete

	test(mcp26_mrtr_first_round_01, deterministic) :-
		run_2026(
			test_tools_2026,
			[tools_call_request(ask_once, {}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, input_required),
		has_pair(Result, inputRequests, Requests),
		Requests = {_},
		has_pair(Result, requestState, waiting_for_name),
		% No cache fields on input_required
		\+ has_pair(Result, ttlMs, _),
		\+ has_pair(Result, cacheScope, _).

	test(mcp26_mrtr_second_round_accept_01, deterministic(sub_atom(Text, _, _, _, 'Alice'))) :-
		run_2026(
			test_tools_2026,
			[tools_call_with_responses(
				ask_once, {},
				[{key-name_key, action-accept, content-{name-'Alice'}}],
				waiting_for_name,
				1
			)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, content, [Item| _]),
		has_pair(Item, text, Text).

	test(mcp26_mrtr_decline_01, deterministic(Text == 'Declined.')) :-
		run_2026(
			test_tools_2026,
			[tools_call_with_responses(
				ask_once, {},
				[{key-name_key, action-decline}],
				waiting_for_name,
				1
			)],
			[Response]
		),
		assertion(is_response(Response)),
		result(Response, Result),
		assertion(has_pair(Result, resultType, complete)),
		has_pair(Result, content, [Item| _]),
		has_pair(Item, text, Text).

	% prompts

	test(mcp26_prompts_list_01, deterministic) :-
		run_2026(
			test_prompts_2026,
			[prompts_list_request(1)],
			[Response]
		),
		assertion(is_response(Response)),
		result(Response, Result),
		assertion(has_pair(Result, resultType, complete)),
		has_pair(Result, prompts, Prompts),
		assertion(subsumes_term([_| _], Prompts)).

	test(mcp26_prompts_get_complete_01, deterministic) :-
		run_2026(
			test_prompts_2026,
			[prompts_get_request(greet_prompt, {name-'Bob'}, 1)],
			[Response]
		),
		assertion(is_response(Response)),
		result(Response, Result),
		assertion(has_pair(Result, resultType, complete)),
		assertion(has_pair(Result, messages, [_| _])).

	test(mcp26_prompts_get_mrtr_01, deterministic) :-
		run_2026(
			test_prompts_2026,
			[prompts_get_request(confirm_prompt, {}, 1)],
			[Response]
		),
		assertion(is_response(Response)),
		result(Response, Result),
		assertion(has_pair(Result, resultType, input_required)).

	% resources

	test(mcp26_resources_list_01, deterministic) :-
		run_2026(
			test_resources_2026,
			[resources_list_request(1)],
			[Response]
		),
		assertion(is_response(Response)),
		result(Response, Result),
		assertion(has_pair(Result, resultType, complete)),
		has_pair(Result, resources, Resources),
		assertion(subsumes_term([_, _], Resources)),
		assertion(has_pair(Result, ttlMs, _)),
		assertion(has_pair(Result, cacheScope, _)).

	test(mcp26_resource_templates_list_01, deterministic) :-
		run_2026(
			test_resources_2026,
			[resource_templates_list_request(1)],
			[Response]
		),
		assertion(is_response(Response)),
		result(Response, Result),
		assertion(has_pair(Result, resultType, complete)),
		has_pair(Result, resourceTemplates, [ResourceTemplate]),
		assertion(has_pair(ResourceTemplate, uriTemplate, 'logtalk://test/data/{name}')),
		assertion(has_pair(ResourceTemplate, title, 'Named Test Data')),
		assertion(has_pair(Result, ttlMs, 1500)),
		assertion(has_pair(Result, cacheScope, public)).

	test(mcp26_resource_template_read_01, deterministic(Text == 'Hello template')) :-
		run_2026(
			test_resources_2026,
			[resources_read_request('logtalk://test/data/example', 1)],
			[Response]
		),
		assertion(is_response(Response)),
		result(Response, Result),
		has_pair(Result, contents, [Item]),
		has_pair(Item, text, Text).

	test(mcp26_resources_read_01, deterministic(Text == 'Hello 2026')) :-
		run_2026(
			test_resources_2026,
			[resources_read_request('logtalk://test/data', 1)],
			[Response]
		),
		assertion(is_response(Response)),
		result(Response, Result),
		assertion(has_pair(Result, resultType, complete)),
		has_pair(Result, contents, [Item| _]),
		has_pair(Item, text, Text),
		assertion(has_pair(Result, ttlMs, 2000)),
		assertion(has_pair(Result, cacheScope, private)).

	test(mcp26_resources_read_mrtr_01, deterministic) :-
		run_2026(
			test_resources_2026,
			[resources_read_request('logtalk://test/gated', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, input_required).

	test(mcp26_resources_unknown_01, deterministic(Code == -32602)) :-
		run_2026(
			test_resources_2026,
			[resources_read_request('logtalk://test/missing', 1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	% Skills extension

	test(mcp26_skills_capability_01, deterministic) :-
		run_2026(
			test_skills_2026,
			[discover_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Capabilities),
		has_pair(Capabilities, resources, _),
		has_pair(Capabilities, extensions, Extensions),
		has_pair(Extensions, 'io.modelcontextprotocol/skills', SkillsExtension),
		has_pair(SkillsExtension, directoryRead, @true).

	test(mcp26_skills_list_01, deterministic) :-
		run_2026(
			test_skills_2026,
			[skills_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, skills, [Skill]),
		has_pair(Skill, uri, 'skill://code-review/SKILL.md'),
		has_pair(Skill, frontmatter, Frontmatter),
		has_pair(Frontmatter, name, 'code-review'),
		has_pair(Frontmatter, license, 'Apache-2.0'),
		has_pair(Skill, resources, [MainResource, SupportingResource]),
		has_pair(MainResource, size, 147),
		has_pair(SupportingResource, uri, 'skill://code-review/references/checklist.md'),
		has_pair(Result, ttlMs, 60000),
		has_pair(Result, cacheScope, public).

	test(mcp26_skills_get_unlisted_01, deterministic) :-
		run_2026(
			test_skills_2026,
			[skills_get_request('skill://hidden-review/SKILL.md', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, skill, Skill),
		has_pair(Skill, uri, 'skill://hidden-review/SKILL.md'),
		has_pair(Skill, resources, (dynamic)),
		has_pair(Result, ttlMs, 30000),
		has_pair(Result, cacheScope, private).

	test(mcp26_skills_get_unknown_01, deterministic(Code == -32602)) :-
		run_2026(
			test_skills_2026,
			[skills_get_request('skill://missing/SKILL.md', 1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	test(mcp26_skill_resource_read_01, deterministic(Text == '# Checklist\n\nCheck correctness and tests.\n')) :-
		run_2026(
			test_skills_2026,
			[resources_read_request('skill://code-review/references/checklist.md', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, contents, [Content]),
		has_pair(Content, text, Text),
		has_pair(Result, resultType, complete).

	test(mcp26_skill_directory_read_01, deterministic) :-
		run_2026(
			test_skills_2026,
			[resources_directory_read_request('skill://code-review', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resources, [SkillFile, ReferencesDirectory]),
		has_pair(SkillFile, name, 'SKILL.md'),
		has_pair(ReferencesDirectory, mimeType, 'inode/directory'),
		has_pair(Result, ttlMs, 15000),
		has_pair(Result, cacheScope, public).

	test(mcp26_skill_directory_unknown_01, deterministic(Code == -32602)) :-
		run_2026(
			test_skills_2026,
			[resources_directory_read_request('skill://code-review/missing', 1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	% unknown method

	% completion

	test(mcp26_completion_capability_01, deterministic) :-
		run_2026(
			test_completion_tools,
			[discover_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Capabilities),
		has_pair(Capabilities, completions, _).

	test(mcp26_prompt_completion_01, deterministic(Values == ['Lisbon'])) :-
		run_2026(
			test_completion_tools,
			[completion_request(
				{type-'ref/prompt', name-city_prompt},
				{name-city, value-'L'},
				{arguments-{country-'PT'}},
				1
			)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, completion, Completion),
		has_pair(Completion, values, Values),
		\+ has_pair(Result, ttlMs, _),
		\+ has_pair(Result, cacheScope, _).

	test(mcp26_resource_completion_01, deterministic(Total-HasMore == 2- @true)) :-
		run_2026(
			test_completion_tools,
			[completion_request(
				{type-'ref/resource', uri-'logtalk://cities/{city}'},
				{name-city, value-'L'},
				{},
				1
			)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, completion, Completion),
		has_pair(Completion, total, Total),
		has_pair(Completion, hasMore, HasMore).

	test(mcp26_completion_requires_meta_01, deterministic(Code == -32602)) :-
		run_2026(
			test_completion_tools,
			[bare_request('completion/complete', 1)],
			[Response]
		),
		error_code(Response, Code).

	test(mcp26_unknown_method_01, deterministic(Code == -32601)) :-
		run_2026(
			test_tools_2026,
			[unknown_method_request(1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	% ping was removed in MCP 2026-07-28; expect method not found

	test(mcp26_ping_01, deterministic(Code == -32601)) :-
		run_2026(
			test_tools_2026,
			[ping_request(1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	% combined capabilities

	test(mcp26_all_capabilities_discover_01, deterministic) :-
		run_2026(
			test_all_2026,
			[discover_request(1)],
			[Response]
		),
		result(Response, Result),
		assertion(has_pair(Result, capabilities, Caps)),
		assertion(has_pair(Caps, tools, _)),
		assertion(has_pair(Caps, prompts, _)),
		assertion(has_pair(Caps, resources, _)),
		assertion(has_pair(Caps, subscriptions, _)).

	% resultType present on every success

	test(mcp26_result_type_always_present_01, deterministic) :-
		run_2026(
			test_tools_2026,
			[tools_list_request(1), tools_call_request(echo, {'Input'-x}, 2)],
			Responses
		),
		forall(
			(member(Response, Responses), is_response(Response), \+ is_error_response(Response)),
			(result(Response, Result), assertion(has_pair(Result, resultType, _)))
		).

	% invalid: empty inputRequests and requestState = none → -32603

	test(mrtr_validation_empty_requests_and_none_state_01, deterministic(sub_atom(Message, _, _, _, 'inputRequests'))) :-
		call_tools_call(bad_empty, {}, Outcome),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, -32603),
		error_message_atom(Response, Message).

	% invalid: duplicate keys → -32603

	test(mrtr_validation_duplicate_keys_01, deterministic(sub_atom(Message, _, _, _, 'duplicate'))) :-
		call_tools_call(bad_duplicate_keys, {}, Outcome),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, -32603),
		error_message_atom(Response, Message).

	% valid: nonempty inputRequests + state → resultType input_required

	test(mrtr_validation_ok_input_required_01, true) :-
		call_tools_call(ok_input_required, {}, Outcome),
		Outcome = reply(Response),
		is_response(Response),
		\+ is_error_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, input_required),
		has_pair(Result, inputRequests, Requests),
		Requests \== {},
		has_pair(Result, requestState, waiting_for_name).

	% valid: empty inputRequests but non-none state

	test(mrtr_validation_ok_state_only_01, true) :-
		call_tools_call(ok_state_only, {}, Outcome),
		Outcome = reply(Response),
		is_response(Response),
		\+ is_error_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, input_required),
		has_pair(Result, requestState, waiting),
		% inputRequests may be omitted when empty
		\+ (has_pair(Result, inputRequests, R), R = {_}).

	% Tasks extension (io.modelcontextprotocol/tasks)

	% server/discover advertises the extension only when the application
	% declares the ``tasks`` capability

	test(mcp26_tasks_discover_extension_01, true) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026(Meta),
		call_message(test_tasks_2026, Options, 'server/discover', {'_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		has_pair(Caps, extensions, Ext),
		has_pair(Ext, 'io.modelcontextprotocol/tasks', _),
		mcp_server_2026_07_28_spec::cleanup.

	test(mcp26_tasks_discover_no_extension_01, true) :-
		run_2026(
			test_tools_2026,
			[discover_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		(	has_pair(Caps, extensions, Ext) ->
			\+ has_pair(Ext, 'io.modelcontextprotocol/tasks', _)
		;	true
		).

	% a client that does not negotiate the extension cannot be serviced
	% with a ``CreateTaskResult``

	test(mcp26_tasks_missing_capability_01, deterministic(Code == -32021)) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026(Meta),
		call_message(
			test_tasks_2026, Options, 'tools/call',
			{name-add_task, arguments-{'X'-2, 'Y'-3}, '_meta'-Meta}, 1, Outcome
		),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, Code),
		mcp_server_2026_07_28_spec::cleanup.

	% a tool not covered by ``task_policy/4`` still runs synchronously even
	% when the client negotiates the extension

	test(mcp26_tasks_sync_fallback_01, true) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026_tasks(Meta),
		call_message(
			test_tasks_2026, Options, 'tools/call',
			{name-echo_task, arguments-{'Input'-hi}, '_meta'-Meta}, 1, Outcome
		),
		Outcome = reply(Response),
		\+ is_error_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		mcp_server_2026_07_28_spec::cleanup.

	% full single-round task lifecycle: create then poll until completed

	test(mcp26_tasks_create_and_complete_01, true) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026_tasks(Meta),
		call_message(
			test_tasks_2026, Options, 'tools/call',
			{name-add_task, arguments-{'X'-2, 'Y'-3}, '_meta'-Meta}, 1, Outcome1
		),
		Outcome1 = reply(Response1),
		\+ is_error_response(Response1),
		result(Response1, Result1),
		has_pair(Result1, resultType, task),
		has_pair(Result1, taskId, TaskId),
		has_pair(Result1, status, _),
		has_pair(Result1, ttlMs, 5000),
		has_pair(Result1, pollIntervalMs, 50),
		poll_task_until_terminal(test_tasks_2026, Options, TaskId, 200, FinalResult),
		has_pair(FinalResult, status, completed),
		has_pair(FinalResult, result, ResultJson),
		has_pair(ResultJson, content, [FirstItem| _]),
		has_pair(FirstItem, text, Text),
		assertion(sub_atom(Text, _, _, _, '5')),
		mcp_server_2026_07_28_spec::cleanup.

	% unlimited TTL / no poll interval suggestion are reported as such

	test(mcp26_tasks_unlimited_ttl_01, true) :-
		task_test_options(test_tasks_mrtr_2026, Options),
		meta_2026_tasks(Meta),
		call_message(
			test_tasks_mrtr_2026, Options, 'tools/call',
			{name-ask_name_task, arguments-{}, '_meta'-Meta}, 1, Outcome1
		),
		Outcome1 = reply(Response1),
		result(Response1, Result1),
		has_pair(Result1, ttlMs, @null),
		\+ has_pair(Result1, pollIntervalMs, _),
		mcp_server_2026_07_28_spec::cleanup.

	% a task combined with MRTR surfaces ``inputRequests`` via ``tasks/get``
	% and is advanced using ``tasks/update``

	test(mcp26_tasks_mrtr_flow_01, true) :-
		task_test_options(test_tasks_mrtr_2026, Options),
		meta_2026_tasks(Meta),
		call_message(
			test_tasks_mrtr_2026, Options, 'tools/call',
			{name-ask_name_task, arguments-{}, '_meta'-Meta}, 1, Outcome1
		),
		Outcome1 = reply(Response1),
		result(Response1, Result1),
		has_pair(Result1, taskId, TaskId),
		poll_task_until_status(test_tasks_mrtr_2026, Options, TaskId, input_required, 200, InputRequiredResult),
		has_pair(InputRequiredResult, inputRequests, InputRequests),
		InputRequests \== {},
		call_message(
			test_tasks_mrtr_2026, Options, 'tasks/update',
			{taskId-TaskId, inputResponses-{name_key-{action-accept, content-{name-'Ada'}}}, '_meta'-Meta},
			2, Outcome2
		),
		Outcome2 = reply(Response2),
		\+ is_error_response(Response2),
		poll_task_until_terminal(test_tasks_mrtr_2026, Options, TaskId, 200, FinalResult),
		has_pair(FinalResult, status, completed),
		has_pair(FinalResult, result, ResultJson),
		has_pair(ResultJson, content, [FirstItem| _]),
		has_pair(FirstItem, text, Text),
		assertion(sub_atom(Text, _, _, _, 'Ada')),
		mcp_server_2026_07_28_spec::cleanup.

	% a task awaiting input can be cancelled

	test(mcp26_tasks_cancel_01, true) :-
		task_test_options(test_tasks_mrtr_2026, Options),
		meta_2026_tasks(Meta),
		call_message(
			test_tasks_mrtr_2026, Options, 'tools/call',
			{name-ask_name_task, arguments-{}, '_meta'-Meta}, 1, Outcome1
		),
		Outcome1 = reply(Response1),
		result(Response1, Result1),
		has_pair(Result1, taskId, TaskId),
		poll_task_until_status(test_tasks_mrtr_2026, Options, TaskId, input_required, 200, _),
		call_message(
			test_tasks_mrtr_2026, Options, 'tasks/cancel',
			{taskId-TaskId, '_meta'-Meta}, 2, Outcome2
		),
		Outcome2 = reply(Response2),
		\+ is_error_response(Response2),
		call_message(
			test_tasks_mrtr_2026, Options, 'tasks/get',
			{taskId-TaskId, '_meta'-Meta}, 3, Outcome3
		),
		Outcome3 = reply(Response3),
		result(Response3, Result3),
		has_pair(Result3, status, cancelled),
		mcp_server_2026_07_28_spec::cleanup.

	% error handling

	test(mcp26_tasks_get_unknown_task_01, deterministic(Code == -32602)) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026_tasks(Meta),
		call_message(test_tasks_2026, Options, 'tasks/get', {taskId-no_such_task, '_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, Code),
		mcp_server_2026_07_28_spec::cleanup.

	test(mcp26_tasks_get_missing_taskid_01, deterministic(Code == -32602)) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026_tasks(Meta),
		call_message(test_tasks_2026, Options, 'tasks/get', {'_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, Code),
		mcp_server_2026_07_28_spec::cleanup.

	test(mcp26_tasks_get_missing_capability_01, deterministic(Code == -32021)) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026(Meta),
		call_message(test_tasks_2026, Options, 'tasks/get', {taskId-no_such_task, '_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, Code),
		mcp_server_2026_07_28_spec::cleanup.

	test(mcp26_tasks_method_not_found_01, deterministic(Code == -32601)) :-
		task_test_options(test_tools_2026, Options),
		meta_2026_tasks(Meta),
		call_message(test_tools_2026, Options, 'tasks/get', {taskId-no_such_task, '_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, Code),
		mcp_server_2026_07_28_spec::cleanup.

	test(mcp26_tasks_update_unknown_task_01, deterministic(Code == -32602)) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026_tasks(Meta),
		call_message(
			test_tasks_2026, Options, 'tasks/update',
			{taskId-no_such_task, inputResponses-{}, '_meta'-Meta}, 1, Outcome
		),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, Code),
		mcp_server_2026_07_28_spec::cleanup.

	test(mcp26_tasks_update_missing_fields_01, deterministic(Code == -32602)) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026_tasks(Meta),
		call_message(test_tasks_2026, Options, 'tasks/update', {taskId-no_such_task, '_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, Code),
		mcp_server_2026_07_28_spec::cleanup.

	test(mcp26_tasks_cancel_unknown_task_01, deterministic(Code == -32602)) :-
		task_test_options(test_tasks_2026, Options),
		meta_2026_tasks(Meta),
		call_message(test_tasks_2026, Options, 'tasks/cancel', {taskId-no_such_task, '_meta'-Meta}, 1, Outcome),
		Outcome = reply(Response),
		is_error_response(Response),
		error_code(Response, Code),
		mcp_server_2026_07_28_spec::cleanup.


	% Events extension (poll delivery)

	test(mcp26_events_discover_extension_01, true) :-
		run_2026(
			test_events_2026,
			[discover_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		has_pair(Caps, extensions, Ext),
		has_pair(Ext, 'io.modelcontextprotocol/events', _).

	test(mcp26_events_list_01, true) :-
		run_2026(
			test_events_2026,
			[events_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, events, Events),
		Events = [Event| _],
		has_pair(Event, name, 'email.received'),
		has_pair(Event, delivery, [poll]),
		has_pair(Event, inputSchema, _),
		has_pair(Event, payloadSchema, _),
		has_pair(Result, ttlMs, 60000),
		has_pair(Result, cacheScope, public).

	test(mcp26_events_list_method_not_found_01, deterministic(Code == -32601)) :-
		run_2026(
			test_tools_2026,
			[events_list_request(1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	test(mcp26_events_poll_start_from_now_01, true) :-
		run_2026(
			test_events_2026,
			[events_poll_request('noop.tick', {}, @null, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resultType, complete),
		has_pair(Result, events, []),
		has_pair(Result, cursor, next_0),
		has_pair(Result, truncated, @false),
		has_pair(Result, hasMore, @false),
		has_pair(Result, nextPollMs, 1000).

	test(mcp26_events_poll_batch_01, true) :-
		run_2026(
			test_events_2026,
			[events_poll_request('email.received', {from-'alice@example.com'}, 'cursor_0', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, events, [E1, E2]),
		has_pair(E1, eventId, 'evt_001'),
		has_pair(E1, name, 'email.received'),
		has_pair(E1, data, Data1),
		has_pair(Data1, from, 'alice@example.com'),
		has_pair(E2, eventId, 'evt_002'),
		has_pair(Result, cursor, 'cursor_2'),
		has_pair(Result, hasMore, @false),
		has_pair(Result, nextPollMs, 500).

	test(mcp26_events_poll_max_events_01, true) :-
		run_2026(
			test_events_2026,
			[events_poll_request('email.received', {}, 'cursor_0', 1, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, events, [E1]),
		has_pair(E1, eventId, 'evt_001'),
		has_pair(Result, hasMore, @true),
		has_pair(Result, cursor, 'cursor_1').

	test(mcp26_events_poll_unknown_01, deterministic(Code == -32602)) :-
		run_2026(
			test_events_2026,
			[events_poll_request('missing.event', {}, @null, 1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	test(mcp26_events_poll_missing_name_01, deterministic(Code == -32602)) :-
		run_2026(
			test_events_2026,
			[events_poll_missing_name(1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, Code).

	% auxiliary predicates

	% run exchanges against the 2026 adapter

	run_2026(Application, Specs, Responses) :-
		^^file_path('mcp26_in.tmp', InFile),
		^^file_path('mcp26_out.tmp', OutFile),
		open(InFile, write, Out),
		write_specs(Specs, Out),
		close(Out),
		open(InFile, read, In),
		open(OutFile, write, OutStream),
		mcp_server::start(
			'test-server-2026',
			Application,
			In,
			OutStream,
			[spec('2026-07-28'), transport(stdio)]
		),
		close(In),
		close(OutStream),
		open(OutFile, read, InStream),
		read_all(InStream, Responses),
		close(InStream).

	write_specs([], _).
	write_specs([Spec| Specs], Stream) :-
		spec_to_message(Spec, Message),
		write_message(Stream, Message),
		write_specs(Specs, Stream).

	read_all(Stream, Messages) :-
		(	catch(read_message(Stream, Message), _, fail) ->
			Messages = [Message| Rest],
			read_all(Stream, Rest)
		;	Messages = []
		).

	call_tools_call(Name, Args, Outcome) :-
		Options = [
			application(test_mrtr_validation_tools),
			server_name('mrtr-validation'),
			server_version('1.0.0'),
			server_title('MRTR validation'),
			cache_ttl(0),
			cache_scope(private)
		],
		mcp_server_2026_07_28_spec::prepare(test_mrtr_validation_tools, Options),
		mrtr_meta_2026(Meta),
		request('tools/call', {name-Name, arguments-Args, '_meta'-Meta}, 1, Message),
		mcp_server_2026_07_28_spec::handle_message(Message, Options, Outcome),
		mcp_server_2026_07_28_spec::cleanup.

	mrtr_meta_2026(Meta) :-
		Meta = {
			'io.modelcontextprotocol/protocolVersion'-'2026-07-28',
			'io.modelcontextprotocol/clientCapabilities'-{tools-{}, elicitation-{}},
			'io.modelcontextprotocol/clientInfo'-{name-test, version-'1.0'}
		}.

	% Tasks extension test helpers: ``call_message/6`` issues one request
	% directly (bypassing the stdio file-based harness, which cannot react
	% to a server-generated ``taskId`` mid-sequence) while preserving task
	% state across calls (only an explicit ``cleanup`` wipes it).

	call_message(Application, Options, Method, Params, Id, Outcome) :-
		mcp_server_2026_07_28_spec::prepare(Application, Options),
		request(Method, Params, Id, Message),
		mcp_server_2026_07_28_spec::handle_message(Message, Options, Outcome).

	task_test_options(Application, Options) :-
		(	conforms_to_protocol(Application, mcp_tool_protocol),
			Application::capabilities(Capabilities) ->
			true
		;	Capabilities = []
		),
		Options = [
			application(Application),
			application_capabilities(Capabilities),
			server_name('tasks-test'),
			server_version('1.0.0'),
			server_title('Tasks test'),
			cache_ttl(0),
			cache_scope(private)
		].

	meta_2026_tasks(Meta) :-
		Meta = {
			'io.modelcontextprotocol/protocolVersion'-'2026-07-28',
			'io.modelcontextprotocol/clientCapabilities'-{
				tools-{},
				elicitation-{},
				extensions-{'io.modelcontextprotocol/tasks'-{}}
			}
		}.

	poll_task_until_terminal(Application, Options, TaskId, Tries, FinalResult) :-
		poll_task_until(Application, Options, TaskId, [completed, failed, cancelled], Tries, FinalResult).

	poll_task_until_status(Application, Options, TaskId, Status, Tries, FinalResult) :-
		poll_task_until(Application, Options, TaskId, [Status], Tries, FinalResult).

	poll_task_until(Application, Options, TaskId, StopStatuses, Tries, FinalResult) :-
		Tries > 0,
		meta_2026_tasks(Meta),
		call_message(Application, Options, 'tasks/get', {taskId-TaskId, '_meta'-Meta}, 99, Outcome),
		Outcome = reply(Response),
		result(Response, Result),
		has_pair(Result, status, Status),
		(	member(Status, StopStatuses) ->
			FinalResult = Result
		;	sleep(0.01),
			Tries1 is Tries - 1,
			poll_task_until(Application, Options, TaskId, StopStatuses, Tries1, FinalResult)
		).

	error_message_atom(Response, Message) :-
		has_pair(Response, error, Error),
		has_pair(Error, message, Message),
		atom(Message).

	% meta builder for 2026 requests

	meta_2026(Meta) :-
		Meta = {
			'io.modelcontextprotocol/protocolVersion'-'2026-07-28',
			'io.modelcontextprotocol/clientCapabilities'-{
				tools-{},
				prompts-{},
				resources-{},
				subscriptions-{},
				elicitation-{}
			}
		}.

	spec_to_message(discover_request(Id), Message) :-
		meta_2026(Meta),
		request('server/discover', {'_meta'-Meta}, Id, Message).
	spec_to_message(discover_version_request(Version, Id), Message) :-
		Meta = {
			'io.modelcontextprotocol/protocolVersion'-Version,
			'io.modelcontextprotocol/clientCapabilities'-{tools-{}}
		},
		request('server/discover', {'_meta'-Meta}, Id, Message).
	spec_to_message(bare_request(Method, Id), Message) :-
		request(Method, {}, Id, Message).
	spec_to_message(initialize_2026_style(Id), Message) :-
		meta_2026(Meta),
		request(initialize, {'_meta'-Meta}, Id, Message).
	spec_to_message(ping_request(Id), Message) :-
		meta_2026(Meta),
		request(ping, {'_meta'-Meta}, Id, Message).
	spec_to_message(tools_list_request(Id), Message) :-
		meta_2026(Meta),
		request('tools/list', {'_meta'-Meta}, Id, Message).
	spec_to_message(tools_call_request(Name, Args, Id), Message) :-
		meta_2026(Meta),
		request('tools/call', {name-Name, arguments-Args, '_meta'-Meta}, Id, Message).
	spec_to_message(tools_call_with_responses(Name, Args, Responses, State, Id), Message) :-
		meta_2026(Meta),
		request('tools/call', {
			name-Name,
			arguments-Args,
			inputResponses-Responses,
			requestState-State,
			'_meta'-Meta
		}, Id, Message).
	spec_to_message(prompts_list_request(Id), Message) :-
		meta_2026(Meta),
		request('prompts/list', {'_meta'-Meta}, Id, Message).
	spec_to_message(prompts_get_request(Name, Args, Id), Message) :-
		meta_2026(Meta),
		request('prompts/get', {name-Name, arguments-Args, '_meta'-Meta}, Id, Message).
	spec_to_message(completion_request(Reference, Argument, Context, Id), Message) :-
		meta_2026(Meta),
		request('completion/complete', {
			ref-Reference,
			argument-Argument,
			context-Context,
			'_meta'-Meta
		}, Id, Message).
	spec_to_message(resources_list_request(Id), Message) :-
		meta_2026(Meta),
		request('resources/list', {'_meta'-Meta}, Id, Message).
	spec_to_message(resource_templates_list_request(Id), Message) :-
		meta_2026(Meta),
		request('resources/templates/list', {'_meta'-Meta}, Id, Message).
	spec_to_message(resources_read_request(URI, Id), Message) :-
		meta_2026(Meta),
		request('resources/read', {uri-URI, '_meta'-Meta}, Id, Message).
	spec_to_message(skills_list_request(Id), Message) :-
		meta_2026(Meta),
		request('skills/list', {'_meta'-Meta}, Id, Message).
	spec_to_message(skills_get_request(URI, Id), Message) :-
		meta_2026(Meta),
		request('skills/get', {uri-URI, '_meta'-Meta}, Id, Message).
	spec_to_message(resources_directory_read_request(URI, Id), Message) :-
		meta_2026(Meta),
		request('resources/directory/read', {uri-URI, '_meta'-Meta}, Id, Message).
	spec_to_message(unknown_method_request(Id), Message) :-
		meta_2026(Meta),
		request(totally_unknown, {'_meta'-Meta}, Id, Message).
	spec_to_message(events_list_request(Id), Message) :-
		meta_2026(Meta),
		request('events/list', {'_meta'-Meta}, Id, Message).
	spec_to_message(events_poll_request(Name, Args, Cursor, Id), Message) :-
		meta_2026(Meta),
		request('events/poll', {name-Name, arguments-Args, cursor-Cursor, '_meta'-Meta}, Id, Message).
	spec_to_message(events_poll_request(Name, Args, Cursor, MaxEvents, Id), Message) :-
		meta_2026(Meta),
		request('events/poll', {
			name-Name,
			arguments-Args,
			cursor-Cursor,
			maxEvents-MaxEvents,
			'_meta'-Meta
		}, Id, Message).
	spec_to_message(events_poll_missing_name(Id), Message) :-
		meta_2026(Meta),
		request('events/poll', {arguments-{}, cursor- @null, '_meta'-Meta}, Id, Message).

	% curly-term predicates

	has_pair({Pairs}, Key, Value) :-
		curly_member(Key-Value, Pairs).

	curly_member(Pair, (Pair, _)) :-
		!.
	curly_member(Pair, (_, Rest)) :-
		!,
		curly_member(Pair, Rest).
	curly_member(Pair, Pair).

:- end_object.
