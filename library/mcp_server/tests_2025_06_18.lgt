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


:- object(tests_2025_06_18,
	extends(lgtunit)).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Unit tests for the MCP 2025-06-18 adapter.'
	]).

	:- uses(json_rpc, [
		request/4, request/3, notification/3, response/3, is_request/1, is_response/1, is_error_response/1,
		method/2, params/2, result/2, id/2, error_code/2, write_message/2, read_message/2
	]).

	:- uses(list, [
		length/2, member/2
	]).

	cover(mcp_server).
	cover(mcp_server_2025_06_18_spec).
	cover(mcp_server_application).
	cover(mcp_server_stdio_transport).

	setup :-
		mcp_server_2025_06_18_spec::cleanup.

	cleanup :-
		^^clean_file('mcp_input_1.tmp'),
		^^clean_file('mcp_input_2.tmp'),
		^^clean_file('mcp_input_3.tmp'),
		^^clean_file('mcp_input_4.tmp'),
		^^clean_file('mcp_input_5.tmp'),
		^^clean_file('mcp_output.tmp'),
		mcp_server_2025_06_18_spec::cleanup.

	% json_rpc newline-delimited message tests

	test(json_rpc_write_read_message_01, deterministic(json_rpc::is_request(ReadMsg))) :-
		^^file_path('mcp_input_1.tmp', File),
		open(File, write, Output),
		json_rpc::request(subtract, [42,23], 1, Request),
		json_rpc::write_message(Output, Request),
		close(Output),
		open(File, read, Input),
		json_rpc::read_message(Input, ReadMsg),
		close(Input).

	test(json_rpc_write_read_message_02, deterministic(Method-Id == subtract-1)) :-
		^^file_path('mcp_input_2.tmp', File),
		open(File, write, Output),
		json_rpc::request(subtract, [42,23], 1, Request),
		json_rpc::write_message(Output, Request),
		close(Output),
		open(File, read, Input),
		json_rpc::read_message(Input, ReadMsg),
		close(Input),
		json_rpc::method(ReadMsg, Method),
		json_rpc::id(ReadMsg, Id).

	test(json_rpc_write_read_framed_multiple_01, deterministic(M1-M2 == subtract-update)) :-
		^^file_path('mcp_input_3.tmp', File),
		open(File, write, Output),
		json_rpc::request(subtract, [42,23], 1, R1),
		json_rpc::notification(update, [1,2,3], N1),
		json_rpc::write_message(Output, R1),
		json_rpc::write_message(Output, N1),
		close(Output),
		open(File, read, Input),
		json_rpc::read_message(Input, ReadMsg1),
		json_rpc::read_message(Input, ReadMsg2),
		close(Input),
		json_rpc::method(ReadMsg1, M1),
		json_rpc::method(ReadMsg2, M2).

	test(json_rpc_read_framed_eof_01, fail) :-
		^^file_path('mcp_input_4.tmp', File),
		open(File, write, Output),
		close(Output),
		open(File, read, Input),
		json_rpc::read_message(Input, _),
		close(Input).

	% MCP server protocol tests

	test(mcp_server_initialize_01, deterministic) :-
		run_mcp_exchange(
			[initialize_request(1)],
			Responses
		),
		Responses = [Response],
		is_response(Response),
		id(Response, 1),
		result(Response, Result),
		has_pair(Result, protocolVersion, '2025-06-18'),
		has_pair(Result, serverInfo, ServerInfo),
		has_pair(ServerInfo, name, 'test-server').

	% protocol version negotiation tests

	% client sends a newer version; server should negotiate down to its supported version
	test(mcp_server_initialize_newer_version_01, deterministic) :-
		run_mcp_exchange(
			[initialize_version_request('2026-01-01', 1)],
			[Response]
		),
		is_response(Response),
		\+ is_error_response(Response),
		id(Response, 1),
		result(Response, Result),
		has_pair(Result, protocolVersion, '2025-06-18').

	% client sends an older unsupported version; server should respond with its latest version
	test(mcp_server_initialize_older_version_01, deterministic) :-
		run_mcp_exchange(
			[initialize_version_request('2024-11-05', 1)],
			[Response]
		),
		is_response(Response),
		\+ is_error_response(Response),
		id(Response, 1),
		result(Response, Result),
		has_pair(Result, protocolVersion, '2025-06-18').

	% client sends the exact supported version; should succeed
	test(mcp_server_initialize_exact_version_01, deterministic) :-
		run_mcp_exchange(
			[initialize_version_request('2025-06-18', 1)],
			[Response]
		),
		is_response(Response),
		\+ is_error_response(Response),
		result(Response, Result),
		has_pair(Result, protocolVersion, '2025-06-18').

	test(mcp_server_ping_01, deterministic) :-
		run_mcp_exchange(
			[ping_request(1)],
			[Response]
		),
		is_response(Response),
		id(Response, 1).

	test(mcp_server_tools_list_01, true) :-
		run_mcp_exchange(
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		Tools = [_| _],
		member(Tool, Tools),
		has_pair(Tool, name, factorial).

	test(mcp_server_tools_call_auto_dispatch_01, deterministic(sub_atom(Text, _, _, _, 'Hello, world!'))) :-
		run_mcp_exchange(
			[tools_call_request(greet, {'Name'-world}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, Text).

	test(mcp_server_tools_call_auto_dispatch_structured_01, true) :-
		run_mcp_exchange(
			[tools_call_request(greet, {'Name'-world}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, Text),
		sub_atom(Text, _, _, _, 'Hello, world!'),
		has_pair(Result, structuredContent, StructuredContent),
		has_pair(StructuredContent, 'Greeting', 'Hello, world!').

	test(mcp_server_tools_call_add_01, true) :-
		run_mcp_exchange(
			[tools_call_request(add, {'X'-3, 'Y'-4}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, Text),
		atom(Text),
		sub_atom(Text, _, _, _, '7').

	test(mcp_server_tools_call_failure_01, deterministic) :-
		run_mcp_exchange(
			[tools_call_request(always_fails, {'Input'-test}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, isError, @true),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, 'Tool predicate failed').

	test(mcp_server_unknown_method_01, deterministic) :-
		run_mcp_exchange(
			[unknown_request(1)],
			[Response]
		),
		is_error_response(Response),
		error_code(Response, -32601).

	test(mcp_server_tool_not_found_01, deterministic) :-
		run_mcp_exchange(
			[tools_call_request(nonexistent_tool, {}, 1)],
			[Response]
		),
		is_error_response(Response).

	% initialize capability tests

	% without elicitation, capabilities should only include tools
	test(mcp_server_initialize_capabilities_01, deterministic) :-
		run_mcp_exchange(
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		has_pair(Caps, tools, {}),
		\+ has_pair(Caps, elicitation, _).

	% elicitation is a client capability and must not be advertised by the server
	test(mcp_server_initialize_elicit_capabilities_01, deterministic) :-
		run_mcp_exchange_with(
			test_elicit_tools,
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		has_pair(Caps, tools, _),
		\+ has_pair(Caps, elicitation, _).

	% elicitation tests

	% full elicitation round-trip: tool asks for name, client accepts
	test(mcp_server_elicitation_accept_01, deterministic(sub_atom(Text, _, _, _, 'Hello, Alice!'))) :-
		run_mcp_exchange_with(
			test_elicit_tools,
			[initialize_elicitation_request(1),
			 tools_call_request(ask_name, {}, 2),
			 elicit_accept_response(elicit_1, {name-'Alice'})],
			Responses
		),
		Responses = [_InitResponse, ElicitReq, ToolResponse],
		% the middle message should be the elicitation request from server
		is_request(ElicitReq),
		method(ElicitReq, 'elicitation/create'),
		% the final message should be the tool result
		is_response(ToolResponse),
		id(ToolResponse, 2),
		result(ToolResponse, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, Text).

	% verify the structure of the elicitation/create request
	test(mcp_server_elicitation_request_structure_01, deterministic(Message == 'What is your name?')) :-
		run_mcp_exchange_with(
			test_elicit_tools,
			[initialize_elicitation_request(1),
			 tools_call_request(ask_name, {}, 2),
			 elicit_accept_response(elicit_1, {name-test})],
			[_, ElicitReq, _]
		),
		is_request(ElicitReq),
		method(ElicitReq, 'elicitation/create'),
		id(ElicitReq, elicit_1),
		params(ElicitReq, Params),
		has_pair(Params, message, Message),
		has_pair(Params, requestedSchema, Schema),
		has_pair(Schema, type, object).

	% elicitation with decline response
	test(mcp_server_elicitation_decline_01, deterministic(Text == 'User declined.')) :-
		run_mcp_exchange_with(
			test_elicit_tools,
			[initialize_elicitation_request(1),
			 tools_call_request(ask_name, {}, 2),
			 elicit_decline_response(elicit_1)],
			[_, _, ToolResponse]
		),
		is_response(ToolResponse),
		result(ToolResponse, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, Text).

	% elicitation with cancel response
	test(mcp_server_elicitation_cancel_01, deterministic(Text == 'Cancelled.')) :-
		run_mcp_exchange_with(
			test_elicit_tools,
			[initialize_elicitation_request(1),
			 tools_call_request(ask_name, {}, 2),
			 elicit_cancel_response(elicit_1)],
			[_, _, ToolResponse]
		),
		is_response(ToolResponse),
		result(ToolResponse, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, Text).

	% the server must not elicit when the client did not advertise support
	test(mcp_server_elicitation_client_capability_required_01, deterministic) :-
		run_mcp_exchange_with(
			test_elicit_tools,
			[initialize_request(1),
			 tools_call_request(ask_name, {}, 2)],
			[_, ToolResponse]
		),
		is_response(ToolResponse),
		result(ToolResponse, Result),
		has_pair(Result, isError, @true).

	% elicitation fallback tests

	% non-eliciting tool in elicit-capable app falls back to auto-dispatch
	test(mcp_server_elicit_fallback_auto_dispatch_01, deterministic(sub_atom(Text, _, _, _, hello))) :-
		run_mcp_exchange_with(
			test_elicit_tools,
			[initialize_request(1),
			 tools_call_request(echo, {'Input'-hello}, 2)],
			[_, ToolResponse]
		),
		is_response(ToolResponse),
		result(ToolResponse, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, Text).

	% result format tests

	% multi-content result from results/1 format
	test(mcp_server_results_format_01, deterministic(length(Content, 2))) :-
		run_mcp_exchange_with(
			test_result_tools,
			[initialize_request(1),
			 tools_call_request(multi_result, {}, 2)],
			[_, ToolResponse]
		),
		is_response(ToolResponse),
		result(ToolResponse, Result),
		has_pair(Result, content, Content).

	% tool exception results in isError response
	test(mcp_server_tool_exception_01, deterministic) :-
		run_mcp_exchange_with(
			test_result_tools,
			[initialize_request(1),
			 tools_call_request(throw_error, {}, 2)],
			[_, ToolResponse]
		),
		is_response(ToolResponse),
		result(ToolResponse, Result),
		has_pair(Result, isError, @true).

	% sequential tool call tests

	% multiple tool calls in a single session
	test(mcp_server_multiple_calls_01, true) :-
		run_mcp_exchange(
			[initialize_request(1),
			 tools_call_request(greet, {'Name'-world}, 2),
			 tools_call_request(add, {'X'-3, 'Y'-4}, 3)],
			[_, GreetResponse, AddResponse]
		),
		is_response(GreetResponse),
		id(GreetResponse, 2),
		result(GreetResponse, GreetResult),
		has_pair(GreetResult, content, [GreetContent| _]),
		has_pair(GreetContent, text, GreetText),
		sub_atom(GreetText, _, _, _, 'Hello, world!'),
		is_response(AddResponse),
		id(AddResponse, 3),
		result(AddResponse, AddResult),
		has_pair(AddResult, content, [AddContent| _]),
		has_pair(AddContent, text, AddText),
		sub_atom(AddText, _, _, _, '7').

	% prompt capability tests

	% with prompts capability, capabilities should include prompts
	test(mcp_server_initialize_prompt_capabilities_01, deterministic) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		has_pair(Caps, tools, _),
		has_pair(Caps, prompts, _).

	% without prompts capability, capabilities should not include prompts
	test(mcp_server_initialize_no_prompt_capabilities_01, deterministic) :-
		run_mcp_exchange(
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		\+ has_pair(Caps, prompts, _).

	% prompts/list tests

	% list prompts from prompt-capable application
	test(mcp_server_prompts_list_01, true) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, prompts, Prompts),
		Prompts = [_| _],
		member(Prompt, Prompts),
		has_pair(Prompt, name, greet_prompt).

	% prompts list includes all declared prompts
	test(mcp_server_prompts_list_02, deterministic(length(Prompts, 3))) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, prompts, Prompts).

	% prompts list from non-prompt application returns empty list
	test(mcp_server_prompts_list_03, deterministic(Prompts == [])) :-
		run_mcp_exchange(
			[prompts_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, prompts, Prompts).

	% prompt descriptor includes arguments
	test(mcp_server_prompts_list_arguments_01, true) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_list_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, prompts, Prompts),
		member(Prompt, Prompts),
		has_pair(Prompt, name, greet_prompt),
		has_pair(Prompt, description, 'Generates a greeting prompt'),
		has_pair(Prompt, arguments, Arguments),
		Arguments = [Arg],
		has_pair(Arg, name, name),
		has_pair(Arg, required, @true).

	% prompt with no arguments has empty arguments list
	test(mcp_server_prompts_list_no_args_01, true(Arguments == [])) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_list_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, prompts, Prompts),
		member(Prompt, Prompts),
		has_pair(Prompt, name, simple_prompt),
		has_pair(Prompt, arguments, Arguments).

	% prompts/get tests

	% get a prompt with arguments
	test(mcp_server_prompts_get_01, deterministic(sub_atom(Text, _, _, _, 'Alice'))) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_get_request(greet_prompt, {name-'Alice'}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, messages, [Message| _]),
		has_pair(Message, role, user),
		has_pair(Message, content, Content),
		has_pair(Content, type, text),
		has_pair(Content, text, Text).

	% get a simple prompt without arguments
	test(mcp_server_prompts_get_02, deterministic) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_get_request(simple_prompt, {}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, description, 'A simple test prompt'),
		has_pair(Result, messages, [Message]),
		has_pair(Message, role, user),
		has_pair(Message, content, Content),
		has_pair(Content, text, 'This is a simple test prompt.').

	% get a prompt without providing arguments object
	test(mcp_server_prompts_get_03, deterministic) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_get_request(simple_prompt, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, messages, [_]).

	% get a multi-turn prompt
	test(mcp_server_prompts_get_multi_turn_01, deterministic(length(Messages, 2))) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_get_request(multi_turn_prompt, {topic-'Logtalk'}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, messages, Messages),
		Messages = [Msg1, Msg2],
		has_pair(Msg1, role, user),
		has_pair(Msg2, role, assistant).

	% prompt not found returns error
	test(mcp_server_prompts_get_not_found_01, deterministic) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[prompts_get_request(nonexistent_prompt, {}, 1)],
			[Response]
		),
		is_error_response(Response).

	% combined tools and prompts tests

	% application with both tools and prompts: both capabilities advertised
	test(mcp_server_tools_and_prompts_capabilities_01, deterministic) :-
		run_mcp_exchange_with(
			test_tools_and_prompts,
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		has_pair(Caps, tools, _),
		has_pair(Caps, prompts, _).

	% application with both tools and prompts: tools work
	test(mcp_server_tools_and_prompts_tool_call_01, deterministic(sub_atom(Text, _, _, _, '7'))) :-
		run_mcp_exchange_with(
			test_tools_and_prompts,
			[tools_call_request(add, {'X'-3, 'Y'-4}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, text, Text).

	% application with both tools and prompts: prompts work
	test(mcp_server_tools_and_prompts_prompt_get_01, deterministic(sub_atom(Text, _, _, _, 'summarize'))) :-
		run_mcp_exchange_with(
			test_tools_and_prompts,
			[prompts_get_request(summarize, {text-'Hello world'}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, messages, [Message| _]),
		has_pair(Message, content, Content),
		has_pair(Content, text, Text).

	% resource capability tests

	% completion tests

	test(mcp_server_completion_capability_01, deterministic) :-
		run_mcp_exchange_with(
			test_completion_tools,
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Capabilities),
		has_pair(Capabilities, completions, _).

	test(mcp_server_prompt_completion_01, deterministic(Values == ['Lisbon'])) :-
		run_mcp_exchange_with(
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
		has_pair(Result, completion, Completion),
		has_pair(Completion, values, Values).

	test(mcp_server_resource_completion_01, deterministic(Total-HasMore == 2- @true)) :-
		run_mcp_exchange_with(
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

	test(mcp_server_resource_completion_unknown_argument_01, deterministic(Code == -32602)) :-
		run_mcp_exchange_with(
			test_completion_tools,
			[completion_request(
				{type-'ref/resource', uri-'logtalk://cities/{city}'},
				{name-unknown, value-''},
				{},
				1
			)],
			[Response]
		),
		error_code(Response, Code).

	test(mcp_server_completion_unknown_prompt_argument_01, deterministic(Code == -32602)) :-
		run_mcp_exchange_with(
			test_completion_tools,
			[completion_request(
				{type-'ref/prompt', name-city_prompt},
				{name-unknown, value-''},
				{},
				1
			)],
			[Response]
		),
		error_code(Response, Code).

	test(mcp_server_completion_unadvertised_01, deterministic(Code == -32601)) :-
		run_mcp_exchange_with(
			test_prompt_tools,
			[completion_request(
				{type-'ref/prompt', name-greet_prompt},
				{name-name, value-''},
				{},
				1
			)],
			[Response]
		),
		error_code(Response, Code).

	test(mcp_server_completion_truncates_values_01, deterministic(Length-HasMore == 100- @true)) :-
		run_mcp_exchange_with(
			test_completion_tools,
			[completion_request(
				{type-'ref/prompt', name-city_prompt},
				{name-city, value-overflow},
				{},
				1
			)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, completion, Completion),
		has_pair(Completion, values, Values),
		length(Values, Length),
		has_pair(Completion, hasMore, HasMore).

	test(mcp_server_completion_truncates_values_with_metadata_01, deterministic(Length-Total-HasMore == 100-101- @true)) :-
		run_mcp_exchange_with(
			test_completion_tools,
			[completion_request(
				{type-'ref/prompt', name-city_prompt},
				{name-city, value-overflow_metadata},
				{},
				1
			)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, completion, Completion),
		has_pair(Completion, values, Values),
		length(Values, Length),
		has_pair(Completion, total, Total),
		has_pair(Completion, hasMore, HasMore).

	test(mcp_server_completion_unknown_reference_01, deterministic(Code == -32602)) :-
		run_mcp_exchange_with(
			test_completion_tools,
			[completion_request(
				{type-'ref/prompt', name-unknown_prompt},
				{name-city, value-''},
				{},
				1
			)],
			[Response]
		),
		error_code(Response, Code).

	test(mcp_server_completion_malformed_result_01, deterministic(Code == -32603)) :-
		run_mcp_exchange_with(
			test_completion_tools,
			[completion_request(
				{type-'ref/prompt', name-city_prompt},
				{name-city, value-malformed},
				{},
				1
			)],
			[Response]
		),
		error_code(Response, Code).

	test(mcp_server_completion_exception_01, deterministic(Code == -32603)) :-
		run_mcp_exchange_with(
			test_completion_tools,
			[completion_request(
				{type-'ref/prompt', name-city_prompt},
				{name-city, value-throws},
				{},
				1
			)],
			[Response]
		),
		error_code(Response, Code).

	% with resources capability, capabilities should include resources
	test(mcp_server_initialize_resource_capabilities_01, deterministic) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		has_pair(Caps, tools, _),
		has_pair(Caps, resources, _).

	% without resources capability, capabilities should not include resources
	test(mcp_server_initialize_no_resource_capabilities_01, deterministic) :-
		run_mcp_exchange(
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		\+ has_pair(Caps, resources, _).

	% resources/list tests

	% list resources from resource-capable application
	test(mcp_server_resources_list_01, true) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resources_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resources, Resources),
		Resources = [_| _],
		member(Resource, Resources),
		has_pair(Resource, uri, 'logtalk://test/greeting').

	% resources list includes all declared resources
	test(mcp_server_resources_list_02, deterministic(length(Resources, 3))) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resources_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resources, Resources).

	% resources list from non-resource application returns empty list
	test(mcp_server_resources_list_03, deterministic(Resources == [])) :-
		run_mcp_exchange(
			[resources_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resources, Resources).

	% resource descriptor includes all fields
	test(mcp_server_resources_list_fields_01, true) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resources_list_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, resources, Resources),
		member(Resource, Resources),
		has_pair(Resource, uri, 'logtalk://test/greeting'),
		has_pair(Resource, name, greeting),
		has_pair(Resource, description, 'A greeting message'),
		has_pair(Resource, mimeType, 'text/plain').

	% resources/templates/list tests

	test(mcp_server_resource_templates_list_01, deterministic(length(ResourceTemplates, 2))) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resource_templates_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resourceTemplates, ResourceTemplates).

	test(mcp_server_resource_templates_list_fields_01, true) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resource_templates_list_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, resourceTemplates, [First, Second]),
		has_pair(First, uriTemplate, 'logtalk://test/users/{user}'),
		has_pair(First, name, user),
		has_pair(First, description, 'A user record'),
		has_pair(First, mimeType, 'application/json'),
		has_pair(Second, title, 'Project File').

	test(mcp_server_resource_templates_list_empty_01, deterministic(ResourceTemplates == [])) :-
		run_mcp_exchange(
			[resource_templates_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resourceTemplates, ResourceTemplates).

	test(mcp_server_resource_templates_list_invalid_01, error(domain_error(uri_template, 'logtalk://test/broken/{path'))) :-
		run_mcp_exchange_with(
			test_invalid_resource_template_tools,
			[resource_templates_list_request(1)],
			_
		).

	test(mcp_server_resource_template_read_01, deterministic(Text == '{"name":"alice"}')) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resources_read_request('logtalk://test/users/alice', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, contents, [ContentItem]),
		has_pair(ContentItem, text, Text).

	% resources/read tests

	% read a text resource
	test(mcp_server_resources_read_01, deterministic(Text == 'Hello from Logtalk!')) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resources_read_request('logtalk://test/greeting', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, contents, [ContentItem| _]),
		has_pair(ContentItem, uri, 'logtalk://test/greeting'),
		has_pair(ContentItem, mimeType, 'text/plain'),
		has_pair(ContentItem, text, Text).

	% read a JSON resource
	test(mcp_server_resources_read_02, deterministic) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resources_read_request('logtalk://test/config', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, contents, [ContentItem]),
		has_pair(ContentItem, mimeType, 'application/json'),
		has_pair(ContentItem, text, _).

	% read a resource with multiple content items
	test(mcp_server_resources_read_multi_01, deterministic(length(Contents, 2))) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resources_read_request('logtalk://test/multi', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, contents, Contents).

	% resource not found returns error
	test(mcp_server_resources_read_not_found_01, deterministic) :-
		run_mcp_exchange_with(
			test_resource_tools,
			[resources_read_request('logtalk://test/nonexistent', 1)],
			[Response]
		),
		is_error_response(Response).

	% combined tools, prompts, and resources tests

	% application with all capabilities: all advertised
	test(mcp_server_all_capabilities_01, deterministic) :-
		run_mcp_exchange_with(
			test_all_capabilities,
			[initialize_request(1)],
			[Response]
		),
		result(Response, Result),
		has_pair(Result, capabilities, Caps),
		has_pair(Caps, tools, _),
		has_pair(Caps, prompts, _),
		has_pair(Caps, resources, _).

	% application with all capabilities: resources work
	test(mcp_server_all_capabilities_resource_read_01, deterministic(Text == 'Some test data')) :-
		run_mcp_exchange_with(
			test_all_capabilities,
			[resources_read_request('logtalk://test/data', 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, contents, [ContentItem]),
		has_pair(ContentItem, text, Text).

	% MCP 2025-06-18: Tool title tests

	% tool with title in info/2 should include title in descriptor
	test(mcp_server_tool_title_from_info_01, true(Title == 'Division Tool')) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		member(Tool, Tools),
		has_pair(Tool, name, divide),
		has_pair(Tool, title, Title).

	% tool without explicit title in info/2 should use the predicate name as title
	test(mcp_server_tool_title_fallback_01, true(Title == square)) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		member(Tool, Tools),
		has_pair(Tool, name, square),
		has_pair(Tool, title, Title).

	% all tools should have a title field
	test(mcp_server_tool_title_always_present_01, deterministic) :-
		run_mcp_exchange(
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		Tools = [Tool| _],
		has_pair(Tool, title, _).

	% MCP 2025-06-18: Output schema tests

	% tool with output_schema should include outputSchema in descriptor
	test(mcp_server_tool_output_schema_01, true) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		member(Tool, Tools),
		has_pair(Tool, name, divide),
		has_pair(Tool, outputSchema, Schema),
		has_pair(Schema, type, object).

	% output schema should be inferred from output-mode arguments
	test(mcp_server_tool_output_schema_inferred_01, true) :-
		run_mcp_exchange(
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		member(Tool, Tools),
		has_pair(Tool, name, factorial),
		has_pair(Tool, outputSchema, Schema),
		has_pair(Schema, properties, Properties),
		has_pair(Properties, 'F', Output),
		has_pair(Output, type, integer).

	% input_schema/2 should override the schema inferred from documentation
	test(mcp_server_tool_input_schema_override_01, true) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		member(Tool, Tools),
		has_pair(Tool, name, divide),
		has_pair(Tool, inputSchema, Schema),
		has_pair(Schema, properties, Properties),
		has_pair(Properties, dividend, _).

	% output_schema/2 should override the schema inferred from documentation
	test(mcp_server_tool_output_schema_override_01, true) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[tools_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, tools, Tools),
		member(Tool, Tools),
		has_pair(Tool, name, divide),
		has_pair(Tool, outputSchema, Schema),
		has_pair(Schema, properties, Properties),
		has_pair(Properties, quotient, _).

	% MCP 2025-06-18: Structured content tests

	% structured/1 result should include structuredContent
	test(mcp_server_structured_content_01, deterministic) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[tools_call_request(divide, {'X'-10, 'Y'-2}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, structuredContent, StructuredContent),
		has_pair(StructuredContent, quotient, 5.0).

	% structured/1 result should also include auto-generated text content
	test(mcp_server_structured_content_auto_text_01, deterministic) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[tools_call_request(divide, {'X'-10, 'Y'-2}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, content, [ContentItem| _]),
		has_pair(ContentItem, type, text),
		has_pair(ContentItem, text, _).

	% structured/2 result should include both user-provided content and structuredContent
	test(mcp_server_structured_content_with_items_01, deterministic) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[tools_call_request(square, {'N'-5}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, content, Content),
		Content = [ContentItem| _],
		has_pair(ContentItem, text, _),
		has_pair(Result, structuredContent, StructuredContent),
		has_pair(StructuredContent, result, 25).

	% MCP 2025-06-18: Resource link content tests

	% resource_link/2 content item in tool results
	test(mcp_server_resource_link_01, true) :-
		run_mcp_exchange_with(
			test_resource_link_tools,
			[tools_call_request(find_docs, {'Topic'-logtalk}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, content, Content),
		member(ContentItem, Content),
		has_pair(ContentItem, type, resource_link),
		has_pair(ContentItem, uri, 'logtalk://docs/logtalk'),
		has_pair(ContentItem, name, logtalk).

	% resource_link/4 content item includes description and mimeType
	test(mcp_server_resource_link_with_details_01, true) :-
		run_mcp_exchange_with(
			test_resource_link_tools,
			[tools_call_request(find_docs, {'Topic'-logtalk}, 1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, content, Content),
		member(ContentItem, Content),
		has_pair(ContentItem, type, resource_link),
		has_pair(ContentItem, description, 'Documentation page'),
		has_pair(ContentItem, mimeType, 'text/html').

	% MCP 2025-06-18: Prompt title tests

	% 4-arg prompt descriptor should include title
	test(mcp_server_prompt_title_01, true(Title == 'Explain Tool')) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[prompts_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, prompts, Prompts),
		member(Prompt, Prompts),
		has_pair(Prompt, name, explain),
		has_pair(Prompt, title, Title).

	% MCP 2025-06-18: Resource title tests

	% 5-arg resource descriptor should include title
	test(mcp_server_resource_title_01, true(Title == 'System Status')) :-
		run_mcp_exchange_with(
			test_structured_tools,
			[resources_list_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, resources, Resources),
		member(Resource, Resources),
		has_pair(Resource, uri, 'logtalk://test/status'),
		has_pair(Resource, title, Title).

	% MCP 2025-06-18: Server title tests

	% server title should be included in serverInfo when provided
	test(mcp_server_server_title_01, deterministic(Title == 'Test Server Title')) :-
		run_mcp_exchange_with_options(
			test_tools,
			[server_title('Test Server Title')],
			[initialize_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, serverInfo, ServerInfo),
		has_pair(ServerInfo, title, Title).

	% server without explicit title should use the default title in serverInfo
	test(mcp_server_server_no_title_01, deterministic) :-
		run_mcp_exchange(
			[initialize_request(1)],
			[Response]
		),
		is_response(Response),
		result(Response, Result),
		has_pair(Result, serverInfo, ServerInfo),
		has_pair(ServerInfo, title, 'logtalk-mcp-server').

	% test auxiliary predicates

	% run an MCP exchange using the public start/4 API with file streams
	run_mcp_exchange(RequestSpecs, Responses) :-
		run_mcp_exchange_with(test_tools, RequestSpecs, Responses).

	% run an MCP exchange with a specific application object
	run_mcp_exchange_with(Application, RequestSpecs, Responses) :-
		run_mcp_exchange_with_options(Application, [], RequestSpecs, Responses).

	% run an MCP exchange with a specific application object and options
	run_mcp_exchange_with_options(Application, Options, RequestSpecs, Responses) :-
		^^file_path('mcp_input_5.tmp', InputFile),
		^^file_path('mcp_output.tmp', OutputFile),
		% Write all requests to input file
		open(InputFile, write, Out),
		write_request_specs(RequestSpecs, Out),
		close(Out),
		% run server with file streams using the public API
		open(InputFile, read, In),
		open(OutputFile, write, OutStream),
		mcp_server::start('test-server', Application, In, OutStream, Options),
		close(In),
		close(OutStream),
		% read all responses from output file
		open(OutputFile, read, InStream),
		read_all_framed(InStream, Responses),
		close(InStream).

	% write request specs to a stream
	write_request_specs([], _).
	write_request_specs([Spec| Specs], Stream) :-
		spec_to_message(Spec, Message),
		write_message(Stream, Message),
		write_request_specs(Specs, Stream).

	% convert test request specs to JSON-RPC messages
	spec_to_message(initialize_request(Id), Message) :-
		request(
			initialize,
			{protocolVersion-'2025-06-18', capabilities-{}, clientInfo-{name-test, version-'1.0'}},
			Id,
			Message
		).
	spec_to_message(initialize_elicitation_request(Id), Message) :-
		request(
			initialize,
			{protocolVersion-'2025-06-18', capabilities-{elicitation-{}}, clientInfo-{name-test, version-'1.0'}},
			Id,
			Message
		).
	spec_to_message(initialize_version_request(Version, Id), Message) :-
		request(
			initialize,
			{protocolVersion-Version, capabilities-{}, clientInfo-{name-test, version-'1.0'}},
			Id,
			Message
		).
	spec_to_message(ping_request(Id), Message) :-
		request(ping, Id, Message).
	spec_to_message(tools_list_request(Id), Message) :-
		request('tools/list', {}, Id, Message).
	spec_to_message(tools_call_request(ToolName, Arguments, Id), Message) :-
		request('tools/call', {name-ToolName, arguments-Arguments}, Id, Message).
	spec_to_message(unknown_request(Id), Message) :-
		request(unknown_method, {}, Id, Message).
	spec_to_message(elicit_accept_response(Id, Content), Message) :-
		response({action-accept, content-Content}, Id, Message).
	spec_to_message(elicit_decline_response(Id), Message) :-
		response({action-decline}, Id, Message).
	spec_to_message(elicit_cancel_response(Id), Message) :-
		response({action-cancel}, Id, Message).
	spec_to_message(prompts_list_request(Id), Message) :-
		request('prompts/list', {}, Id, Message).
	spec_to_message(prompts_get_request(PromptName, Arguments, Id), Message) :-
		request('prompts/get', {name-PromptName, arguments-Arguments}, Id, Message).
	spec_to_message(prompts_get_request(PromptName, Id), Message) :-
		request('prompts/get', {name-PromptName}, Id, Message).
	spec_to_message(completion_request(Reference, Argument, Context, Id), Message) :-
		request('completion/complete', {ref-Reference, argument-Argument, context-Context}, Id, Message).
	spec_to_message(resources_list_request(Id), Message) :-
		request('resources/list', {}, Id, Message).
	spec_to_message(resource_templates_list_request(Id), Message) :-
		request('resources/templates/list', {}, Id, Message).
	spec_to_message(resources_read_request(URI, Id), Message) :-
		request('resources/read', {uri-URI}, Id, Message).

	% read all framed messages from a stream
	read_all_framed(Stream, Messages) :-
		(	catch(read_message(Stream, Message), _, fail) ->
			Messages = [Message| Rest],
			read_all_framed(Stream, Rest)
		;	Messages = []
		).

	% curly-term pair lookup (for test assertions)
	has_pair({Pairs}, Key, Value) :-
		curly_member(Key-Value, Pairs).

	curly_member(Pair, (Pair, _)) :-
		!.
	curly_member(Pair, (_, Rest)) :-
		!,
		curly_member(Pair, Rest).
	curly_member(Pair, Pair).

:- end_object.
