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


% Fixtures for MCP 2026-07-28 tests: MRTR, cache, progress, and multi-capability apps.


% Simple tools with optional multi-round echo

:- object(test_tools_2026,
	implements([mcp_tool_protocol, mcp_multiround_protocol, mcp_cache_protocol])).

	:- uses(list, [
		member/2
	]).

	:- public(echo/2).
	:- mode(echo(+atom, -atom), one).
	:- info(echo/2, [
		comment is 'Echoes the input atom.',
		argnames is ['Input', 'Output']
	]).

	:- public(add/3).
	:- mode(add(+number, +number, -number), one).
	:- info(add/3, [
		comment is 'Adds two numbers.',
		argnames is ['X', 'Y', 'Sum']
	]).

	capabilities([]).

	tools([
		tool(echo, echo, 2),
		tool(add, add, 3),
		tool(ask_once, ask_once, 0)
	]).

	echo(Input, Input).

	add(X, Y, Sum) :-
		Sum is X + Y.

	% Multi-round tool: first call requests a name, second completes
	:- public(ask_once/0).
	:- mode(ask_once, one).
	:- info(ask_once/0, [
		comment is 'Asks for a name via MRTR then greets.'
	]).

	tool_call_round(ask_once, _Arguments, Context, RoundResult) :-
		Context = request_context(_ClientCaps, InputResponses, RequestState, _Progress),
		(	RequestState == none ->
			RoundResult = input_required(
				[input_request(name_key, form_elicitation('What is your name?', {type-object, properties-{name-{type-string}}, required-[name]}))],
				waiting_for_name
			)
		;	RequestState == waiting_for_name,
			member(input_response(name_key, accept(Content)), InputResponses),
			extract_name(Content, Name) ->
			atom_concat('Hello, ', Name, Temp),
			atom_concat(Temp, '!', Text),
			RoundResult = complete(text(Text))
		;	member(input_response(name_key, decline), InputResponses) ->
			RoundResult = complete(text('Declined.'))
		;	member(input_response(name_key, cancel), InputResponses) ->
			RoundResult = complete(text('Cancelled.'))
		;	% Missing required response - re-request
			RoundResult = input_required(
				[input_request(name_key, form_elicitation('What is your name?', {type-object, properties-{name-{type-string}}, required-[name]}))],
				waiting_for_name
			)
		).

	extract_name({Pairs}, Name) :-
		!,
		curly_member(name-Name, Pairs).
	extract_name(_, unknown).

	curly_member(Pair, (Pair, _)) :-
		!.
	curly_member(Pair, (_, Rest)) :-
		!, curly_member(Pair, Rest).
	curly_member(Pair, Pair).

	% Cache policy: tools_list cacheable for 1000ms private
	cache_policy(tools_list, _, 1000, private).
	cache_policy(discover, _, 5000, public).

:- end_object.


% Prompts with multi-round

:- object(test_prompts_2026,
	implements([mcp_tool_protocol, mcp_prompt_protocol, mcp_multiround_protocol])).

	:- uses(list, [
		member/2
	]).

	capabilities([prompts]).

	tools([]).

	prompts([
		prompt(greet_prompt, 'Greeting prompt', [
			argument(name, 'Name to greet', true)
		]),
		prompt(confirm_prompt, 'Needs confirmation', [])
	]).

	prompt_get(greet_prompt, Arguments, Result) :-
		(	member(name-Name, Arguments) ->
			atom_concat('Please greet ', Name, Text)
		;	Text = 'Please greet someone.'
		),
		Result = messages([message(user, text(Text))]).

	prompt_get_round(confirm_prompt, _Arguments, Context, RoundResult) :-
		Context = request_context(_Caps, InputResponses, RequestState, _Progress),
		(	RequestState == none ->
			RoundResult = input_required(
				[input_request(ok_key, form_elicitation('Confirm?', {type-object, properties-{ok-{type-boolean}}, required-[ok]}))],
				awaiting_confirm
			)
		;	member(input_response(ok_key, accept(_)), InputResponses) ->
			RoundResult = complete(messages([message(user, text('Confirmed.'))]))
		;	RoundResult = complete(messages([message(user, text('Not confirmed.'))]))
		).

:- end_object.


% Resources with cache and multi-round

:- object(test_resources_2026,
	implements([mcp_tool_protocol, mcp_resource_protocol, mcp_multiround_protocol, mcp_cache_protocol])).

	:- uses(list, [
		member/2
	]).

	capabilities([resources]).

	tools([]).

	resources([
		resource('logtalk://test/data', data, 'Test data', 'text/plain'),
		resource('logtalk://test/gated', gated, 'Gated resource', 'text/plain')
	]).

	resource_templates([
		resource_template('logtalk://test/data/{name}', data, 'Named Test Data', 'Named test data', 'text/plain')
	]).

	resource_read('logtalk://test/data', _Arguments, Result) :-
		Result = contents([
			text_content('logtalk://test/data', 'text/plain', 'Hello 2026')
		]).
	resource_read('logtalk://test/data/example', _Arguments, Result) :-
		Result = contents([
			text_content('logtalk://test/data/example', 'text/plain', 'Hello template')
		]).

	resource_read_round('logtalk://test/gated', _Arguments, Context, RoundResult) :-
		Context = request_context(_Caps, InputResponses, RequestState, _Progress),
		(	RequestState == none ->
			RoundResult = input_required(
				[input_request(token_key, form_elicitation('Provide access token', {type-object, properties-{token-{type-string}}, required-[token]}))],
				need_token
			)
		;	member(input_response(token_key, accept(_)), InputResponses) ->
			RoundResult = complete(contents([
				text_content('logtalk://test/gated', 'text/plain', 'Secret data')
			]))
		;	RoundResult = complete(error('Access denied'))
		).

	cache_policy(resources_read, 'logtalk://test/data', 2000, private).
	cache_policy(resources_read, 'logtalk://test/data/example', 2000, private).
	cache_policy(resources_list, _, 1000, private).
	cache_policy(resources_templates_list, _, 1500, public).

:- end_object.


% Agent Skills provider with static and dynamic entries

:- object(test_skills_2026,
	implements([mcp_tool_protocol, mcp_resource_protocol, mcp_skill_protocol, mcp_cache_protocol])).

	capabilities([skills, skills_directory_read]).

	tools([]).

	resources([]).

	resource_templates([]).

	skills([
		skill(
			'skill://code-review/SKILL.md',
			{
				name-'code-review',
				description-'Review code with the project checklist.',
				license-'Apache-2.0'
			},
			[
				skill_resource(
					'skill://code-review/SKILL.md',
					'sha256:2599022a5714860fc6a88c22ef6433535ca7d7fc332816698e02bc9ee21216bb',
					147
				),
				skill_resource(
					'skill://code-review/references/checklist.md',
					'sha256:7836f6be0b84be1410189a3a41ad24a2186fdbe80441d04041cd5b91f93a3103',
					42
				)
			],
			{category-'development'}
		)
	]).

	skill('skill://code-review/SKILL.md', Skill) :-
		skills([Skill]).
	skill('skill://hidden-review/SKILL.md',
		skill(
			'skill://hidden-review/SKILL.md',
			{name-'hidden-review', description-'An unlisted skill.'},
			(dynamic)
		)
	).

	resource_directory('skill://code-review', [
		resource('skill://code-review/SKILL.md', 'SKILL.md', 'Skill instructions', 'text/markdown'),
		resource('skill://code-review/references', references, 'References', 'inode/directory')
	]).
	resource_directory('skill://code-review/references', [
		resource(
			'skill://code-review/references/checklist.md',
			'checklist.md',
			'Review checklist',
			'text/markdown'
		)
	]).

	resource_read('skill://code-review/SKILL.md', _Arguments, Result) :-
		Result = contents([
			text_content(
				'skill://code-review/SKILL.md',
				'text/markdown',
				'---\nname: code-review\ndescription: Review code with the project checklist.\nlicense: Apache-2.0\n---\n\nRead references/checklist.md before reviewing.\n'
			)
		]).
	resource_read('skill://code-review/references/checklist.md', _Arguments, Result) :-
		Result = contents([
			text_content(
				'skill://code-review/references/checklist.md',
				'text/markdown',
				'# Checklist\n\nCheck correctness and tests.\n'
			)
		]).
	resource_read('skill://hidden-review/SKILL.md', _Arguments, Result) :-
		Result = contents([
			text_content(
				'skill://hidden-review/SKILL.md',
				'text/markdown',
				'---\nname: hidden-review\ndescription: An unlisted skill.\n---\n'
			)
		]).

	cache_policy(skills_list, _, 60000, public).
	cache_policy(skills_get, _, 30000, private).
	cache_policy(resources_directory_read, _, 15000, public).

:- end_object.


% All capabilities for 2026

:- object(test_all_2026,
	implements([mcp_tool_protocol,mcp_prompt_protocol,mcp_resource_protocol,mcp_multiround_protocol,mcp_cache_protocol])).

	capabilities([prompts, resources]).

	:- public(ping_tool/1).
	:- mode(ping_tool(-atom), one).
	:- info(ping_tool/1, [
		comment is 'Returns pong.',
		argnames is ['Reply']
	]).

	tools([
		tool(ping_tool, ping_tool, 1)
	]).

	ping_tool(pong).

	prompts([
		prompt(help, 'Help prompt', [])
	]).

	prompt_get(help, _, Result) :-
		Result = messages([message(user, text('Help me.'))]).

	resources([
		resource('logtalk://all/info', info, 'Info', 'text/plain')
	]).

	resource_read('logtalk://all/info', _, Result) :-
		Result = contents([
			text_content('logtalk://all/info', 'text/plain', 'info')
		]).

	cache_policy(discover, _, 0, private).

:- end_object.


% tools that return deliberately invalid or valid ``input_required`` multi-round results for adapter validation tests

:- object(test_mrtr_validation_tools,
	implements((mcp_tool_protocol, mcp_multiround_protocol))).

	capabilities([]).

	tools([
		tool(bad_empty, bad_empty, 0),
		tool(bad_duplicate_keys, bad_duplicate_keys, 0),
		tool(ok_input_required, ok_input_required, 0),
		tool(ok_state_only, ok_state_only, 0)
	]).

	% empty requests and none state — must be rejected by the adapter
	tool_call_round(bad_empty, _Args, _Context, input_required([], none)).

	% duplicate input request keys — must be rejected by the adapter
	tool_call_round(bad_duplicate_keys, _Args, _Context, input_required([
		input_request(q, form_elicitation('First?', Schema)),
		input_request(q, form_elicitation('Second?', Schema))
	], waiting)) :-
		Schema = {type-object, properties-{answer-{type-string}}, required-[answer]}.

	% valid: nonempty requests + state
	tool_call_round(ok_input_required, _Args, _Context, input_required([
		input_request(name_key, form_elicitation('Your name?', Schema))
	], waiting_for_name)) :-
		Schema = {type-object, properties-{name-{type-string}}, required-[name]}.

	% valid: empty requests but non-none state
	tool_call_round(ok_state_only, _Args, _Context, input_required([], waiting)).

:- end_object.


% Tasks extension (io.modelcontextprotocol/tasks): a single-round tool that
% opts into task execution, plus a tool that does not (synchronous fallback)

:- object(test_tasks_2026,
	implements([mcp_tool_protocol, mcp_task_protocol])).

	:- public(add_task/3).
	:- mode(add_task(+integer, +integer, -integer), one).
	:- info(add_task/3, [
		comment is 'Adds two integers; eligible for task execution.',
		argnames is ['X', 'Y', 'Sum']
	]).

	:- public(echo_task/2).
	:- mode(echo_task(+atom, -atom), one).
	:- info(echo_task/2, [
		comment is 'Echoes the input atom; not eligible for task execution.',
		argnames is ['Input', 'Output']
	]).

	capabilities([tasks]).

	tools([
		tool(add_task, add_task, 3),
		tool(echo_task, echo_task, 2)
	]).

	add_task(X, Y, Sum) :-
		Sum is X + Y.

	echo_task(Input, Input).

	% only ``add_task`` opts into task execution
	task_policy(add_task, _Arguments, 5000, 50).

:- end_object.


% Tasks extension combined with MRTR: the first round always requests a
% name and the second round completes, exercising ``tasks/update``

:- object(test_tasks_mrtr_2026,
	implements([mcp_tool_protocol, mcp_multiround_protocol, mcp_task_protocol])).

	:- uses(list, [
		member/2
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	:- public(ask_name_task/0).
	:- mode(ask_name_task, one).
	:- info(ask_name_task/0, [
		comment is 'Asks for a name (as a task ``inputRequests`` entry) then greets.'
	]).

	capabilities([tasks]).

	tools([
		tool(ask_name_task, ask_name_task, 0)
	]).

	% unlimited TTL (``0``), no poll interval suggestion (``0``)
	task_policy(ask_name_task, _Arguments, 0, 0).

	tool_call_round(ask_name_task, _Arguments, Context, RoundResult) :-
		Context = request_context(_ClientCaps, InputResponses, RequestState, _Progress),
		(	RequestState == none ->
			RoundResult = input_required(
				[input_request(name_key, form_elicitation('What is your name?', {type-object, properties-{name-{type-string}}, required-[name]}))],
				waiting_for_name
			)
		;	RequestState == waiting_for_name,
			member(input_response(name_key, accept(Content)), InputResponses),
			extract_name(Content, Name) ->
			atomic_list_concat(['Hello, ', Name, '!'], Text),
			RoundResult = complete(text(Text))
		;	RoundResult = complete(text('No name provided.'))
		).

	extract_name({Pairs}, Name) :-
		!,
		curly_member(name-Name, Pairs).
	extract_name(_, unknown).

	curly_member(Pair, (Pair, _)) :-
		!.
	curly_member(Pair, (_, Rest)) :-
		!,
		curly_member(Pair, Rest).
	curly_member(Pair, Pair).

:- end_object.

% Events extension (poll delivery)

:- object(test_events_2026,
	implements([mcp_tool_protocol, mcp_event_protocol, mcp_cache_protocol])).

	:- uses(list, [
		member/2
	]).

	capabilities([events]).

	tools([]).

	events([
		event(
			'email.received',
			'Fires when a new email arrives',
			[poll],
			{type-object, properties-{from-{type-string}}, required-[]},
			{type-object, properties-{
				messageId-{type-string},
				from-{type-string},
				subject-{type-string}
			}, required-['messageId', from, subject]}
		),
		event(
			'noop.tick',
			'Empty stream used to exercise start-from-now polls',
			[poll],
			{type-object, properties-{}},
			{type-object, properties-{}}
		)
	]).

	% null cursor: start from now → no events, fresh cursor
	event_poll('noop.tick', _Args, Cursor, _Options, poll_result([], next_0, false, false, 1000)) :-
		(	Cursor == @null
		;	Cursor == null
		;	var(Cursor)
		),
		!.
	event_poll('noop.tick', _Args, _Cursor, _Options, poll_result([], next_0, false, false, 1000)).

	event_poll('email.received', Args, Cursor, Options, Result) :-
		(	member(from-From, Args) ->
			true
		;	From = ('*')
		),
		(	(	Cursor == @null
			;	Cursor == null
			) ->
			Result = poll_result([], 'cursor_0', false, false, 500)
		;	Cursor == 'cursor_0' ->
			(	member(max_events(1), Options) ->
				Occurrences = [
					event_occurrence(
						'evt_001',
						'email.received',
						'2026-11-30T08:00:00Z',
						{messageId-'msg_1', from-From, subject-'Hello'}
					)
				],
				Result = poll_result(Occurrences, 'cursor_1', false, true, 500)
			;	Occurrences = [
					event_occurrence(
						'evt_001',
						'email.received',
						'2026-11-30T08:00:00Z',
						{messageId-'msg_1', from-From, subject-'Hello'}
					),
					event_occurrence(
						'evt_002',
						'email.received',
						'2026-11-30T08:01:00Z',
						{messageId-'msg_2', from-From, subject-'World'}
					)
				],
				Result = poll_result(Occurrences, 'cursor_2', false, false, 500)
			)
		;	Cursor == 'cursor_1' ->
			Occurrences = [
				event_occurrence(
					'evt_002',
					'email.received',
					'2026-11-30T08:01:00Z',
					{messageId-'msg_2', from-From, subject-'World'}
				)
			],
			Result = poll_result(Occurrences, 'cursor_2', false, false, 500)
		;	% stale cursor → truncated
			Result = poll_result([], 'cursor_fresh', true, false, 1000)
		).

	cache_policy(events_list, _, 60000, public).

:- end_object.
