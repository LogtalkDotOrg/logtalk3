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


:- object(mcp_server_2026_07_28_spec,
	implements(mcp_server_spec_protocol),
	imports(mcp_server_application)).

	:- info([
		version is 1:4:0,
		author is 'Paulo Moura',
		date is 2026-11-30,
		comment is 'MCP 2026-07-28 protocol handler. Returns reply/1, reply_with_progress/2, subscribe/3, accepted, or no_reply outcomes. Does not write to streams; transports render outcomes.'
	]).

	:- public(run_stdio_loop/3).
	:- mode(run_stdio_loop(+stream, +stream, +list), one).
	:- info(run_stdio_loop/3, [
		comment is 'Stdio read/dispatch loop. Called by the stdio transport.',
		argnames is ['Input', 'Output', 'Options']
	]).

	:- public(run_task_round/3).
	:- mode(run_task_round(+atom, +list, +nonvar), one).
	:- info(run_task_round/3, [
		comment is 'Runs (or re-runs, after a ``tasks/update``) one round of a Tasks extension (``io.modelcontextprotocol/tasks``) background task. Public so that ``mcp_server_task_runner`` can run it asynchronously (as a qualified message send) in a new thread on backends supporting multi-threading; called in-line otherwise. Always succeeds: outcomes are recorded as task state, never thrown or failed.',
		argnames is ['TaskId', 'InputResponses', 'RequestState']
	]).

	:- public(emit_progress/6).
	:- mode(emit_progress(+term, +term, +stream, +number, +number, +atom), one).
	:- info(emit_progress/6, [
		comment is 'Buffers a notifications/progress event or invokes progress_hook/1 from current options.',
		argnames is ['Token', 'RequestId', 'Output', 'ProgressValue', 'Total', 'Message']
	]).

	% dynamic state

	:- private(output_stream_/1).
	:- dynamic(output_stream_/1).
	:- mode(output_stream_(-stream), zero_or_one).
	:- info(output_stream_/1, [
		comment is 'Current output stream used for stdio rendering and subscription event fan-out.',
		argnames is ['Stream']
	]).

	:- private(subscription_/3).
	:- dynamic(subscription_/3).
	:- mode(subscription_(-atom, -nonvar, -list), zero_or_more).
	:- info(subscription_/3, [
		comment is 'Active subscription entry: identifier, opening request id, and filter list.',
		argnames is ['SubscriptionId', 'RequestId', 'Filters']
	]).

	:- private(running_/0).
	:- dynamic(running_/0).
	:- mode(running_, zero_or_one).
	:- info(running_/0, [
		comment is 'Flag set while the stdio server loop is active.'
	]).

	:- private(reply_outcome_/1).
	:- dynamic(reply_outcome_/1).
	:- mode(reply_outcome_(-nonvar), zero_or_one).
	:- info(reply_outcome_/1, [
		comment is 'Buffered abstract outcome (``reply/1``, ``subscribe/3``, etc.) for the current request.',
		argnames is ['Outcome']
	]).

	:- private(progress_buffer_/1).
	:- dynamic(progress_buffer_/1).
	:- mode(progress_buffer_(-list), zero_or_one).
	:- info(progress_buffer_/1, [
		comment is 'Buffered ``notifications/progress`` events for the current request (before final reply).',
		argnames is ['Events']
	]).

	:- private(current_options_/1).
	:- dynamic(current_options_/1).
	:- mode(current_options_(-list), zero_or_one).
	:- info(current_options_/1, [
		comment is 'Merged options for the active prepare/handle session.',
		argnames is ['Options']
	]).

	:- private(task_/8).
	:- dynamic(task_/8).
	:- mode(task_(?atom, ?atom, ?atom, ?atom, ?atom, ?nonneg, ?nonneg, ?nonvar), zero_or_more).
	:- info(task_/8, [
		comment is 'Durable Tasks extension (``io.modelcontextprotocol/tasks``) record: identifier, status (``working``, ``input_required``, ``completed``, ``failed``, or ``cancelled``), status message, creation and last-update ISO 8601 timestamps, TTL in milliseconds (``0`` means unlimited), suggested poll interval in milliseconds, and a status-specific payload (``none``, ``input_requests(JsonMap, RequestState)``, ``result(Json)``, or ``error(Json)``).',
		argnames is [
			'TaskId', 'Status', 'StatusMessage', 'CreatedAt', 'LastUpdatedAt', 'TTLms', 'PollIntervalMs',
			'Payload'
		]
	]).

	:- private(task_runtime_/8).
	:- dynamic(task_runtime_/8).
	:- mode(task_runtime_(?atom, ?object_identifier, ?atom, ?atom, ?integer, ?list(pair), ?nonvar, ?nonvar), zero_or_one).
	:- info(task_runtime_/8, [
		comment is 'Resume context for a task: application object, tool name, tool predicate functor/arity, the already-parsed tool argument pairs and original curly-term arguments, and the client capabilities curly-term captured when the task was created.',
		argnames is [
			'TaskId', 'Application', 'ToolName', 'Functor', 'Arity', 'ArgPairs', 'ToolArguments',
			'ClientCapabilities'
		]
	]).

	:- private(task_tag_/2).
	:- dynamic(task_tag_/2).
	:- mode(task_tag_(?atom, ?nonvar), zero_or_one).
	:- info(task_tag_/2, [
		comment is 'Threaded call identifier tag for the currently running round thread of a task, when the backend Prolog compiler supports multi-threading.',
		argnames is ['TaskId', 'Tag']
	]).

	:- private(task_created_epoch_/2).
	:- dynamic(task_created_epoch_/2).
	:- mode(task_created_epoch_(?atom, ?integer), zero_or_one).
	:- info(task_created_epoch_/2, [
		comment is 'Wall-clock Unix epoch seconds at task creation, used with ``TTLms`` for lazy expiry (``0``/absent TTL means unlimited).',
		argnames is ['TaskId', 'EpochSeconds']
	]).

	:- synchronized([
		create_task_/4, task_exists/1, task_snapshot/8, task_store_result/2, task_store_error/2,
		task_store_input_required/3, task_store_cancelled/1, task_mark_working/1, task_set_runtime/8,
		task_get_runtime/8, task_set_tag/2, task_get_tag/2, task_clear_tag/1, discard_task/1,
		ensure_task_present/1
	]).

	:- uses(json_rpc, [
		response/3, error_response/4, method_not_found/2, is_request/1, is_notification/1, id/2, method/2,
		params/2, write_message/2, read_message/2
	]).

	:- uses(list, [
		member/2, memberchk/2, length/2, append/3
	]).

	:- uses(term_io, [
		write_to_atom/2
	]).

	:- uses(user, [
		atomic_concat/3
	]).

	:- uses(uuid, [
		uuid_v7/1
	]).

	% implemented spec

	spec('2026-07-28').

	prepare(Application, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options0),
		(	conforms_to_protocol(Application, mcp_tool_protocol),
			Application::capabilities(Capabilities) ->
			true
		;	Capabilities = []
		),
		Options = [application(Application), application_capabilities(Capabilities)| Options0],
		retractall(current_options_(_)),
		assertz(current_options_(Options)),
		setup_state(user_output).

	run_stdio_loop(Input, Output, Options) :-
		retractall(current_options_(_)),
		assertz(current_options_(Options)),
		setup_state(Output),
		catch(
			server_loop(Input, Output, Options),
			Error,
			(cleanup, throw(Error))
		).

	handle_message(Message, Options, Outcome) :-
		retractall(reply_outcome_(_)),
		retractall(progress_buffer_(_)),
		assertz(progress_buffer_([])),
		retractall(current_options_(_)),
		assertz(current_options_(Options)),
		(	is_notification(Message) ->
			handle_notification(Message, _),
			Outcome = accepted
		;	is_request(Message) ->
			handle_request(Message, _, user_output, Options),
			collect_outcome(Outcome)
		;	Outcome = no_reply
		).

	collect_outcome(Outcome) :-
		(	retract(reply_outcome_(Outcome0)) ->
			true
		;	Outcome0 = no_reply
		),
		(	retract(progress_buffer_(Events)) ->
			true
		;	Events = []
		),
		(	Outcome0 = reply(Final),
			Events = [_| _] ->
			Outcome = reply_with_progress(Events, Final)
		;	Outcome0 = subscribe(_, _, _) ->
			Outcome = Outcome0
		;	Outcome = Outcome0
		).

	notify(Event) :-
		(	output_stream_(Output) ->
			findall(SubscriptionId-Filters, subscription_(SubscriptionId, _, Filters), Subscriptions),
			dispatch_event(Subscriptions, Event, Output)
		;	true
		).

	:- if(current_logtalk_flag(threads, supported)).

		cleanup :-
			retractall(running_),
			retractall(output_stream_(_)),
			retractall(subscription_(_, _, _)),
			retractall(reply_outcome_(_)),
			retractall(progress_buffer_(_)),
			retractall(current_options_(_)),
			cancel_all_task_threads,
			retractall(task_(_, _, _, _, _, _, _, _)),
			retractall(task_runtime_(_, _, _, _, _, _, _, _)),
			retractall(task_tag_(_, _)),
			retractall(task_created_epoch_(_, _)).

		cancel_all_task_threads :-
			forall(
				task_tag_(TaskId, Tag),
				(	cancel(Tag),
					drain_task_tag(TaskId)
				)
			).

	:- else.

		cleanup :-
			retractall(running_),
			retractall(output_stream_(_)),
			retractall(subscription_(_, _, _)),
			retractall(reply_outcome_(_)),
			retractall(progress_buffer_(_)),
			retractall(current_options_(_)),
			retractall(task_(_, _, _, _, _, _, _, _)),
			retractall(task_runtime_(_, _, _, _, _, _, _, _)),
			retractall(task_tag_(_, _)),
			retractall(task_created_epoch_(_, _)).

	:- endif.

	% setup

	setup_state(Output) :-
		% do not call full cleanup/0 here: run_stdio_loop/prepare may have
		% already installed current_options_/1 and other session state
		retractall(running_),
		retractall(output_stream_(_)),
		retractall(reply_outcome_(_)),
		retractall(progress_buffer_(_)),
		assertz(output_stream_(Output)),
		assertz(running_).

	% synchronous server loop
	%
	% reader accepts one message at a time and dispatches requests to
	% completion before reading the next message

	server_loop(Input, Output, Options) :-
		(	running_ ->
			(	catch(read_message(Input, Message), Error, (log_error(Error), fail)) ->
				handle_incoming(Message, Input, Output, Options),
				server_loop(Input, Output, Options)
			;	% EOF
				true
			)
		;	true
		).

	log_error(Error) :-
		writeq(user_error, Error), nl(user_error).

	handle_incoming(Message, Input, Output, Options) :-
		retractall(reply_outcome_(_)),
		retractall(progress_buffer_(_)),
		assertz(progress_buffer_([])),
		(	is_request(Message) ->
			handle_request(Message, Input, Output, Options),
			collect_outcome(Outcome),
			render_stdio_outcome(Outcome, Output)
		;	is_notification(Message) ->
			handle_notification(Message, Output)
		;	true
		).

	render_stdio_outcome(reply(Response), Output) :-
		!,
		write_message(Output, Response),
		flush_output(Output).
	render_stdio_outcome(reply_with_progress(Events, Final), Output) :-
		!,
		forall(member(Event, Events), (write_message(Output, Event), flush_output(Output))),
		write_message(Output, Final),
		flush_output(Output).
	render_stdio_outcome(subscribe(_Id, _Filters, Messages), Output) :-
		!,
		forall(member(Message, Messages), (write_message(Output, Message), flush_output(Output))).
	render_stdio_outcome(accepted, _) :-
		!.
	render_stdio_outcome(no_reply, _) :-
		!.
	render_stdio_outcome(_, _).

	% request handling with validation

	handle_request(Message, _Input, Output, Options) :-
		id(Message, Id),
		(	valid_request_id(Id) ->
			method(Message, Method),
			(	params(Message, Params0) ->
				Params = Params0
			;	Params = {}
			),
			(	validate_2026_request(Method, Params, Id, Output) ->
				dispatch_method(Method, Params, Id, Output, Options)
			;	% Validation already recorded an error outcome
				true
			)
		;	% ignore invalid id (cannot send a correlated response)
			true
		).

	valid_request_id(Id) :-
		(	atom(Id), Id \== '' -> true
		;	integer(Id) -> true
		;	fail
		).

	% 2026 request validation

	validate_2026_request(Method, Params, Id, Output) :-
		% _meta is required
		(	^^has_pair(Params, '_meta', Meta) ->
			true
		;	send_error(Id, -32602, 'Missing required params._meta', Output),
			!,
			fail
		),
		% protocol version
		(	^^has_pair(Meta, 'io.modelcontextprotocol/protocolVersion', Version) ->
			true
		;	send_error(Id, -32602, 'Missing required protocolVersion in _meta', Output),
			!,
			fail
		),
		(	Version == '2026-07-28' ->
			true
		;	ErrorData = {supported-['2026-07-28'], requested-Version},
			send_error_data(Id, -32022, 'Unsupported protocol version', ErrorData, Output),
			!,
			fail
		),
		% client capabilities
		(	^^has_pair(Meta, 'io.modelcontextprotocol/clientCapabilities', _) ->
			true
		;	send_error(Id, -32602, 'Missing required clientCapabilities in _meta', Output),
			!,
			fail
		),
		% method-specific capability checks
		check_method_capabilities(Method, Meta, Id, Output).

	% client capabilities are declared per-request in ``_meta``; only real
	% *client* capabilities (e.g., elicitation) may be required by specific flows;
	% tools / prompts / resources / subscriptions are *server* capabilities;
	% clients call ``tools/list`` etc. without advertising a matching client
	% capability (MCP 2026-07-28 ClientCapabilities / -32021);
	% keeping this hook for future client-capability checks; currently a no-op.
	check_method_capabilities(_Method, _Meta, _Id, _Output).

	% method dispatch

	dispatch_method(Method, Params, Id, Output, Options) :-
		catch(
			do_dispatch(Method, Params, Id, Output, Options),
			Error,
			send_error(Id, -32603, Error, Output)
		).

	do_dispatch(Method, Params, Id, Output, Options) :-
		(	do_dispatch_(Method, Params, Id, Output, Options) ->
			true
		;	method_not_found(Id, ErrorResponse),
			write_locked(Output, ErrorResponse)
		).

	do_dispatch_('server/discover', Params, Id, Output, Options) :-
		handle_discover(Params, Id, Output, Options).
	do_dispatch_(initialize, _Params, Id, Output, _) :-
		send_error(Id, -32600, 'initialize is not used in MCP 2026-07-28; use server/discover', Output).
	% ping was removed in MCP 2026-07-28 (SEP-2575); fall through to method_not_found
	do_dispatch_('tools/list', Params, Id, Output, Options) :-
		handle_tools_list(Params, Id, Output, Options).
	do_dispatch_('tools/call', Params, Id, Output, Options) :-
		handle_tools_call(Params, Id, Output, Options).
	do_dispatch_('prompts/list', Params, Id, Output, Options) :-
		handle_prompts_list(Params, Id, Output, Options).
	do_dispatch_('prompts/get', Params, Id, Output, Options) :-
		handle_prompts_get(Params, Id, Output, Options).
	do_dispatch_('completion/complete', Params, Id, Output, Options) :-
		handle_completion_complete(Params, Id, Output, Options).
	do_dispatch_('resources/list', Params, Id, Output, Options) :-
		handle_resources_list(Params, Id, Output, Options).
	do_dispatch_('resources/templates/list', Params, Id, Output, Options) :-
		handle_resources_templates_list(Params, Id, Output, Options).
	do_dispatch_('resources/read', Params, Id, Output, Options) :-
		handle_resources_read(Params, Id, Output, Options).
	do_dispatch_('skills/list', Params, Id, Output, Options) :-
		handle_skills_list(Params, Id, Output, Options).
	do_dispatch_('skills/get', Params, Id, Output, Options) :-
		handle_skills_get(Params, Id, Output, Options).
	do_dispatch_('resources/directory/read', Params, Id, Output, Options) :-
		handle_resources_directory_read(Params, Id, Output, Options).
	do_dispatch_('subscriptions/listen', Params, Id, Output, _) :-
		handle_subscriptions_listen(Params, Id, Output).
	do_dispatch_('tasks/get', Params, Id, Output, Options) :-
		handle_tasks_get(Params, Id, Output, Options).
	do_dispatch_('tasks/update', Params, Id, Output, Options) :-
		handle_tasks_update(Params, Id, Output, Options).
	do_dispatch_('tasks/cancel', Params, Id, Output, Options) :-
		handle_tasks_cancel(Params, Id, Output, Options).
	do_dispatch_('events/list', Params, Id, Output, Options) :-
		handle_events_list(Params, Id, Output, Options).
	do_dispatch_('events/poll', Params, Id, Output, Options) :-
		handle_events_poll(Params, Id, Output, Options).

	% notifications

	handle_notification(Message, _Output) :-
		method(Message, Method),
		(	Method == 'notifications/cancelled' ->
			handle_cancelled(Message)
		;	Method == 'notifications/initialized' ->
			% not used in 2026; ignore
			true
		;	true
		).

	% best-effort cancellation: drop any subscription opened under this request id;
	% under synchronous dispatch, ordinary in-flight requests cannot be interrupted
	% mid-handler; their responses may already have been written
	handle_cancelled(Message) :-
		(	params(Message, Params),
			^^has_pair(Params, requestId, ReqId) ->
			retractall(subscription_(_, ReqId, _))
		;	true
		).

	% server/discover

	handle_discover(_Params, Id, Output, Options) :-
		^^option(server_name(Name), Options),
		^^option(server_version(Version), Options),
		^^option(server_title(Title), Options),
		^^option(instructions(Instructions), Options, instructions('')),
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		build_server_capabilities(ApplicationCapabilities, Capabilities),
		resolve_cache(discover, {}, TTL, Scope, Options),
		ServerInfo = {name-Name, title-Title, version-Version},
		Meta = {'io.modelcontextprotocol/serverInfo'-ServerInfo},
		(	Instructions == '' ->
			Result0 = {
				supportedVersions-['2026-07-28'],
				capabilities-Capabilities,
				resultType-complete,
				ttlMs-TTL,
				cacheScope-Scope,
				'_meta'-Meta
			}
		;	Result0 = {
				supportedVersions-['2026-07-28'],
				capabilities-Capabilities,
				instructions-Instructions,
				resultType-complete,
				ttlMs-TTL,
				cacheScope-Scope,
				'_meta'-Meta
			}
		),
		send_result(Id, Result0, Output).

	build_server_capabilities(ApplicationCapabilities, Capabilities) :-
		Base = [tools-{}],
		(	member(prompts, ApplicationCapabilities) ->
			Capabilities0 = [prompts-{}| Base]
		;	Capabilities0 = Base
		),
		(	(member(resources, ApplicationCapabilities); member(skills, ApplicationCapabilities)) ->
			Capabilities1 = [resources-{}| Capabilities0]
		;	Capabilities1 = Capabilities0
		),
		(	member(completions, ApplicationCapabilities) ->
			Capabilities2 = [completions-{}| Capabilities1]
		;	Capabilities2 = Capabilities1
		),
		% subscriptions are always offered by the 2026 adapter
		Capabilities3 = [subscriptions-{}| Capabilities2],
		extension_capabilities(ApplicationCapabilities, ExtensionCapabilities),
		(	ExtensionCapabilities == [] ->
			Capabilities4 = Capabilities3
		;	^^pairs_to_curly(ExtensionCapabilities, Extensions),
			Capabilities4 = [extensions-Extensions| Capabilities3]
		),
		^^pairs_to_curly(Capabilities4, Capabilities).

	extension_capabilities(ApplicationCapabilities, ExtensionCapabilities) :-
		ExtensionCapabilities0 = [],
		(	member(ui, ApplicationCapabilities) ->
			ExtensionCapabilities1 = [
				'io.modelcontextprotocol/ui'-{mimeTypes-['text/html;profile=mcp-app']}
			| ExtensionCapabilities0]
		;	ExtensionCapabilities1 = ExtensionCapabilities0
		),
		(	member(skills, ApplicationCapabilities) ->
			(	member(skills_directory_read, ApplicationCapabilities) ->
				SkillsExtension = {directoryRead- @true}
			;	SkillsExtension = {}
			),
			ExtensionCapabilities2 = [
				'io.modelcontextprotocol/skills'-SkillsExtension
			| ExtensionCapabilities1]
		;	ExtensionCapabilities2 = ExtensionCapabilities1
		),
		(	member(tasks, ApplicationCapabilities) ->
			ExtensionCapabilities3 = [
				'io.modelcontextprotocol/tasks'-{}
			| ExtensionCapabilities2]
		;	ExtensionCapabilities3 = ExtensionCapabilities2
		),
		(	member(events, ApplicationCapabilities) ->
			(	member(events_list_changed, ApplicationCapabilities) ->
				EventsExtension = {listChanged- @true}
			;	EventsExtension = {}
			),
			ExtensionCapabilities = [
				'io.modelcontextprotocol/events'-EventsExtension
			| ExtensionCapabilities3]
		;	ExtensionCapabilities = ExtensionCapabilities3
		).

	% tools/list

	handle_tools_list(_Params, Id, Output, Options) :-
		^^option(application(Application), Options),
		Application::tools(ToolDescriptors),
		^^tool_descriptors_to_json(ToolDescriptors, Application, JsonTools),
		resolve_cache(tools_list, {}, TTL, Scope, Options),
		Result = {
			tools-JsonTools,
			resultType-complete,
			ttlMs-TTL,
			cacheScope-Scope
		},
		send_result(Id, Result, Output).

	% tools/call (with MRTR)

	handle_tools_call(Params, Id, Output, Options) :-
		^^has_pair(Params, name, ToolName),
		!,
		(	^^has_pair(Params, arguments, ToolArguments) ->
			true
		;	ToolArguments = {}
		),
		extract_input_responses(Params, InputResponses),
		extract_request_state(Params, RequestState),
		extract_progress_token(Params, ProgressToken),
		extract_client_capabilities(Params, ClientCaps),
		^^option(application(Application), Options),
		(	Application::tools(ToolDescriptors),
			member(tool(ToolName, Functor, Arity), ToolDescriptors) ->
			^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
			^^curly_to_pairs(ToolArguments, ArgPairs),
			(	member(tasks, ApplicationCapabilities),
				conforms_to_protocol(Application, mcp_task_protocol),
				Application::task_policy(ToolName, ArgPairs, TaskTTL, TaskPoll) ->
				(	client_declares_tasks_extension(ClientCaps) ->
					create_tool_task(
						Application, ToolName, Functor, Arity, ArgPairs, ToolArguments,
						ClientCaps, TaskTTL, TaskPoll, Id, Output
					)
				;	send_missing_tasks_capability(Id, Output)
				)
			;	execute_tool_round(
					Application, ToolName, Functor, Arity,
					ToolArguments, ClientCaps, InputResponses, RequestState,
					ProgressToken, Id, Output, Options
				)
			)
		;	send_error(Id, -32602, 'Unknown tool', Output)
		).
	handle_tools_call(_Params, Id, Output, _Options) :-
		send_error(Id, -32602, 'Missing tool name', Output).

	execute_tool_round(Application, ToolName, Functor, Arity, ToolArguments,
			ClientCaps, InputResponses, RequestState, ProgressToken, Id, Output, Options) :-
		^^curly_to_pairs(ToolArguments, ArgPairs),
		make_progress_closure(ProgressToken, Id, Output, Progress),
		Context = request_context(ClientCaps, InputResponses, RequestState, Progress),
		(	conforms_to_protocol(Application, mcp_multiround_protocol),
			Application::tool_call_round(ToolName, ArgPairs, Context, RoundResult) ->
			handle_round_result(RoundResult, tool, ToolName, Id, Output, Options)
		;	% Fall back to tool_call/3 or auto-dispatch, wrap as complete
			(	catch(
					^^try_tool_call_3(Application, ToolName, Functor, Arity, ArgPairs, ToolArguments, Result),
					Error,
					Result = error(Error)
				) ->
				handle_round_result(complete(Result), tool, ToolName, Id, Output, Options)
			;	handle_round_result(complete(failure), tool, ToolName, Id, Output, Options)
			)
		).

	% prompts/list

	handle_prompts_list(_Params, Id, Output, Options) :-
		^^option(application(Application), Options),
		(	conforms_to_protocol(Application, mcp_prompt_protocol),
			Application::prompts(PromptDescriptors) ->
			^^prompt_descriptors_to_json(PromptDescriptors, JsonPrompts)
		;	JsonPrompts = []
		),
		resolve_cache(prompts_list, {}, TTL, Scope, Options),
		Result = {
			prompts-JsonPrompts,
			resultType-complete,
			ttlMs-TTL,
			cacheScope-Scope
		},
		send_result(Id, Result, Output).

	% prompts/get (with MRTR)

	handle_prompts_get(Params, Id, Output, Options) :-
		^^has_pair(Params, name, PromptName),
		!,
		(	^^has_pair(Params, arguments, PromptArguments) ->
			true
		;	PromptArguments = {}
		),
		extract_input_responses(Params, InputResponses),
		extract_request_state(Params, RequestState),
		extract_progress_token(Params, ProgressToken),
		extract_client_capabilities(Params, ClientCaps),
		^^option(application(Application), Options),
		(	conforms_to_protocol(Application, mcp_prompt_protocol),
			Application::prompts(PromptDescriptors),
			(	member(prompt(PromptName, _, _), PromptDescriptors)
			;	member(prompt(PromptName, _, _, _), PromptDescriptors)
			) ->
			execute_prompt_round(
				Application, PromptName, PromptArguments,
				ClientCaps, InputResponses, RequestState,
				ProgressToken, Id, Output, Options
			)
		;	send_error(Id, -32602, 'Unknown prompt', Output)
		).
	handle_prompts_get(_Params, Id, Output, _Options) :-
		send_error(Id, -32602, 'Missing prompt name', Output).

	execute_prompt_round(
		Application, PromptName, PromptArguments,
		ClientCaps, InputResponses, RequestState, ProgressToken, Id, Output, Options
	) :-
		^^curly_to_pairs(PromptArguments, ArgPairs),
		make_progress_closure(ProgressToken, Id, Output, Progress),
		Context = request_context(ClientCaps, InputResponses, RequestState, Progress),
		(	catch(
				Application::prompt_get_round(PromptName, ArgPairs, Context, RoundResult),
				error(existence_error(procedure, _), _),
				fail
			) ->
			handle_round_result(RoundResult, prompt, PromptName, Id, Output, Options)
		;	(	catch(
					Application::prompt_get(PromptName, ArgPairs, Result),
					Error,
					Result = error(Error)
				) ->
				handle_round_result(complete(Result), prompt, PromptName, Id, Output, Options)
			;	send_error(Id, -32603, 'Prompt execution failed', Output)
			)
		).

	% completion/complete

	handle_completion_complete(Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(completions, ApplicationCapabilities) ->
			^^option(application(Application), Options),
			(	^^completion_request(Application, Params, Reference, Argument, Context) ->
				(	catch(Application::completion(Reference, Argument, Context, CompletionResult), _, fail),
					^^completion_result_to_json(CompletionResult, JsonCompletion) ->
					send_result(Id, {completion-JsonCompletion, resultType-complete}, Output)
				;	send_error(Id, -32603, 'Completion failed', Output)
				)
			;	send_error(Id, -32602, 'Invalid completion parameters', Output)
			)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	% resources/list

	handle_resources_list(_Params, Id, Output, Options) :-
		^^option(application(Application), Options),
		(	conforms_to_protocol(Application, mcp_resource_protocol),
			Application::resources(ResourceDescriptors) ->
			^^resource_descriptors_to_json(ResourceDescriptors, Application, JsonResources)
		;	JsonResources = []
		),
		resolve_cache(resources_list, {}, TTL, Scope, Options),
		Result = {
			resources-JsonResources,
			resultType-complete,
			ttlMs-TTL,
			cacheScope-Scope
		},
		send_result(Id, Result, Output).

	% resources/templates/list

	handle_resources_templates_list(_Params, Id, Output, Options) :-
		^^option(application(Application), Options),
		(	conforms_to_protocol(Application, mcp_resource_protocol),
			Application::resource_templates(ResourceTemplateDescriptors) ->
			^^resource_template_descriptors_to_json(ResourceTemplateDescriptors, JsonResourceTemplates)
		;	JsonResourceTemplates = []
		),
		resolve_cache(resources_templates_list, {}, TTL, Scope, Options),
		Result = {
			resourceTemplates-JsonResourceTemplates,
			resultType-complete,
			ttlMs-TTL,
			cacheScope-Scope
		},
		send_result(Id, Result, Output).

	% resources/read (with MRTR + cache)

	handle_resources_read(Params, Id, Output, Options) :-
		^^has_pair(Params, uri, URI),
		!,
		extract_input_responses(Params, InputResponses),
		extract_request_state(Params, RequestState),
		extract_progress_token(Params, ProgressToken),
		extract_client_capabilities(Params, ClientCaps),
		^^option(application(Application), Options),
		(	conforms_to_protocol(Application, mcp_resource_protocol),
			Application::resources(ResourceDescriptors),
			(	member(resource(URI, _, _, _), ResourceDescriptors)
			;	member(resource(URI, _, _, _, _), ResourceDescriptors)
			;	^^application_resource_template_uri(Application, URI)
			) ->
			% URI is advertised in the ordinary resource catalog: a failed
			% read is an internal error, not "unknown".
			execute_resource_round(
				Application, URI,
				ClientCaps, InputResponses, RequestState,
				ProgressToken, Id, Output, Options
			)
		;	^^option(application_capabilities(ApplicationCapabilities), Options),
			member(skills, ApplicationCapabilities),
			conforms_to_protocol(Application, mcp_skill_protocol),
			skill_resource_known(Application, URI) ->
			% URI is known via skills/get or a static skill manifest: same
			% "advertised but unreadable" semantics as the catalog path.
			execute_resource_round(
				Application, URI,
				ClientCaps, InputResponses, RequestState,
				ProgressToken, Id, Output, Options
			)
		;	^^option(application_capabilities(ApplicationCapabilities), Options),
			member(skills, ApplicationCapabilities),
			conforms_to_protocol(Application, mcp_skill_protocol) ->
			% Skills-capable server, but URI is not in any static manifest
			% (e.g. dynamic skill content or an unlisted supporting file).
			% Try the read; failure means the resource is unknown.
			execute_skill_resource_round(
				Application, URI,
				ClientCaps, InputResponses, RequestState,
				ProgressToken, Id, Output, Options
			)
		;	send_error(Id, -32602, 'Unknown resource', Output)
		).

	handle_resources_read(_Params, Id, Output, _Options) :-
		send_error(Id, -32602, 'Missing resource uri', Output).

	execute_resource_round(Application, URI, ClientCaps, InputResponses, RequestState, ProgressToken, Id, Output, Options) :-
		make_progress_closure(ProgressToken, Id, Output, Progress),
		Context = request_context(ClientCaps, InputResponses, RequestState, Progress),
		(	conforms_to_protocol(Application, mcp_multiround_protocol),
			Application::resource_read_round(URI, [], Context, RoundResult) ->
			handle_round_result(RoundResult, resource, URI, Id, Output, Options)
		;	conforms_to_protocol(Application, mcp_resource_protocol),
			Application::resource_read(URI, [], Result) ->
			handle_round_result(complete(Result), resource, URI, Id, Output, Options)
		;	send_error(Id, -32603, 'Resource read failed', Output)
		).

	% Fallback for skill URIs that are not pre-declared in a static manifest
	% (dynamic skills, unlisted supporting files). Failure => unknown resource.
	execute_skill_resource_round(Application, URI, ClientCaps, InputResponses, RequestState, ProgressToken, Id, Output, Options) :-
		make_progress_closure(ProgressToken, Id, Output, Progress),
		Context = request_context(ClientCaps, InputResponses, RequestState, Progress),
		(	conforms_to_protocol(Application, mcp_multiround_protocol),
			Application::resource_read_round(URI, [], Context, RoundResult) ->
			handle_round_result(RoundResult, resource, URI, Id, Output, Options)
		;	conforms_to_protocol(Application, mcp_resource_protocol),
			Application::resource_read(URI, [], Result) ->
			handle_round_result(complete(Result), resource, URI, Id, Output, Options)
		;	send_error(Id, -32602, 'Unknown resource', Output)
		).

	% True when the application recognizes URI as part of a skill it serves:
	% either skill/2 succeeds for a SKILL.md URI, or a static manifest from
	% skills/1 or skill/2 lists the URI. Dynamic manifests cannot prove
	% existence without reading, so they fall through to the try-read path.
	skill_resource_known(Application, URI) :-
		Application::skill(URI, Skill),
		skill_descriptor_lists_uri(Skill, URI),
		!.
	skill_resource_known(Application, URI) :-
		Application::skills(SkillDescriptors),
		member(Skill, SkillDescriptors),
		skill_descriptor_lists_uri(Skill, URI),
		!.

	skill_descriptor_lists_uri(skill(URI, _Frontmatter, Resources), URI) :-
		!,
		(	Resources == (dynamic) ->
			true
		;	memberchk(skill_resource(URI, _, _), Resources)
		).
	skill_descriptor_lists_uri(skill(URI, _Frontmatter, Resources, _Meta), URI) :-
		!,
		(	Resources == (dynamic) ->
			true
		;	memberchk(skill_resource(URI, _, _), Resources)
		).
	skill_descriptor_lists_uri(skill(_SkillURI, _Frontmatter, Resources), URI) :-
		Resources \== (dynamic),
		memberchk(skill_resource(URI, _, _), Resources).
	skill_descriptor_lists_uri(skill(_SkillURI, _Frontmatter, Resources, _Meta), URI) :-
		Resources \== (dynamic),
		memberchk(skill_resource(URI, _, _), Resources).

	% Skills extension

	handle_skills_list(_Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(skills, ApplicationCapabilities) ->
			^^option(application(Application), Options),
			(	conforms_to_protocol(Application, mcp_skill_protocol),
				Application::skills(SkillDescriptors) ->
				^^skill_descriptors_to_json(SkillDescriptors, JsonSkills)
			;	JsonSkills = []
			),
			resolve_cache(skills_list, {}, TTL, Scope, Options),
			Result = {
				skills-JsonSkills,
				resultType-complete,
				ttlMs-TTL,
				cacheScope-Scope
			},
			send_result(Id, Result, Output)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	handle_skills_get(Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(skills, ApplicationCapabilities) ->
			(	^^has_pair(Params, uri, URI) ->
				^^option(application(Application), Options),
				(	conforms_to_protocol(Application, mcp_skill_protocol),
					Application::skill(URI, SkillDescriptor),
					^^skill_descriptor_to_json(SkillDescriptor, JsonSkill),
					^^has_pair(JsonSkill, uri, URI) ->
					resolve_cache(skills_get, URI, TTL, Scope, Options),
					send_result(Id, {
						skill-JsonSkill,
						resultType-complete,
						ttlMs-TTL,
						cacheScope-Scope
					}, Output)
				;	send_error(Id, -32602, 'Unknown skill', Output)
				)
			;	send_error(Id, -32602, 'Missing skill uri', Output)
			)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	handle_resources_directory_read(Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(skills_directory_read, ApplicationCapabilities) ->
			(	^^has_pair(Params, uri, URI) ->
				^^option(application(Application), Options),
				(	conforms_to_protocol(Application, mcp_skill_protocol),
					Application::resource_directory(URI, ResourceDescriptors),
					^^resource_descriptors_to_json(ResourceDescriptors, Application, JsonResources) ->
					resolve_cache(resources_directory_read, URI, TTL, Scope, Options),
					send_result(Id, {
						resources-JsonResources,
						resultType-complete,
						ttlMs-TTL,
						cacheScope-Scope
					}, Output)
				;	send_error(Id, -32602, 'Unknown resource directory', Output)
				)
			;	send_error(Id, -32602, 'Missing resource directory uri', Output)
			)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	% Events extension (io.modelcontextprotocol/events) — poll delivery only

	handle_events_list(Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(events, ApplicationCapabilities) ->
			^^option(application(Application), Options),
			(	conforms_to_protocol(Application, mcp_event_protocol),
				Application::events(EventDescriptors) ->
				^^event_descriptors_to_json(EventDescriptors, JsonEvents)
			;	JsonEvents = []
			),
			resolve_cache(events_list, {}, TTL, Scope, Options),
			% optional pagination cursor is accepted but currently unused
			(	^^has_pair(Params, cursor, _) -> true ; true ),
			Result = {
				events-JsonEvents,
				resultType-complete,
				ttlMs-TTL,
				cacheScope-Scope
			},
			send_result(Id, Result, Output)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	handle_events_poll(Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(events, ApplicationCapabilities) ->
			(	^^has_pair(Params, name, Name) ->
				(	^^has_pair(Params, arguments, Arguments0) ->
					true
				;	Arguments0 = {}
				),
				(	^^has_pair(Params, cursor, Cursor0) ->
					Cursor = Cursor0
				;	Cursor = @null
				),
				poll_options_from_params(Params, PollOptions),
				^^option(application(Application), Options),
				^^curly_to_pairs(Arguments0, ArgPairs),
				(	conforms_to_protocol(Application, mcp_event_protocol),
					catch(
						Application::event_poll(Name, ArgPairs, Cursor, PollOptions, PollResult),
						Error,
						PollResult = error(Error)
					) ->
					(	PollResult = error(Error) ->
						(	atom(Error) -> ErrorText = Error ; write_to_atom(Error, ErrorText) ),
						send_error(Id, -32603, ErrorText, Output)
					;	PollResult = poll_result(Occurrences, NextCursor, Truncated, HasMore, NextPollMs) ->
						^^event_occurrences_to_json(Occurrences, JsonEvents),
						cursor_json(NextCursor, CursorJson),
						truncated_json(Truncated, TruncatedJson),
						has_more_json(HasMore, HasMoreJson),
						Pairs0 = [
							events-JsonEvents,
							cursor-CursorJson,
							truncated-TruncatedJson,
							hasMore-HasMoreJson,
							resultType-complete
						],
						(	integer(NextPollMs), NextPollMs > 0 ->
							Pairs1 = [nextPollMs-NextPollMs| Pairs0]
						;	Pairs1 = Pairs0
						),
						^^pairs_to_curly(Pairs1, Result),
						send_result(Id, Result, Output)
					;	send_error(Id, -32603, 'Invalid event poll result', Output)
					)
				;	send_error(Id, -32602, 'Unknown event', Output)
				)
			;	send_error(Id, -32602, 'Missing event name', Output)
			)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	poll_options_from_params(Params, Options) :-
		(	^^has_pair(Params, maxAgeMs, MaxAge), integer(MaxAge), MaxAge >= 0 ->
			Options0 = [max_age_ms(MaxAge)]
		;	Options0 = []
		),
		(	^^has_pair(Params, maxEvents, MaxEvents), integer(MaxEvents), MaxEvents > 0 ->
			Options = [max_events(MaxEvents)| Options0]
		;	Options = Options0
		).

	cursor_json(@null, @null) :-
		!.
	cursor_json(null, @null) :-
		!.
	cursor_json(Cursor, Cursor) :-
		(	atom(Cursor)
		;	integer(Cursor)
		),
		!.
	cursor_json(Cursor, Atom) :-
		write_to_atom(Cursor, Atom).

	truncated_json(true, @true) :-
		!.
	truncated_json(@true, @true) :-
		!.
	truncated_json(_, @false).

	has_more_json(true, @true) :-
		!.
	has_more_json(@true, @true) :-
		!.
	has_more_json(_, @false).

	% round result handling (complete vs input_required)

	handle_round_result(complete(Result), Kind, Key, Id, Output, Options) :-
		!,
		format_complete_result(Result, Kind, Key, Id, Output, Options).
	handle_round_result(input_required(InputRequests, RequestState), _Kind, _Key, Id, Output, _) :-
		!,
		validate_input_required(InputRequests, RequestState, Id, Output).
	handle_round_result(Other, _Kind, _Key, Id, Output, _) :-
		send_error(Id, -32603, Other, Output).

	% InputRequiredResult (MCP 2026-07-28): inputRequests is a *map* keyed by
	% server-assigned ids (not an array); requestState is an opaque *string*;
	% at least one of the two fields MUST be present on the wire.
	validate_input_required(InputRequests, RequestState, Id, Output) :-
		(	(InputRequests = [_| _] ; RequestState \== none) ->
			(	unique_keys(InputRequests) ->
				build_input_required_result(InputRequests, RequestState, Result),
				send_result(Id, Result, Output)
			;	send_error(Id, -32603, 'Invalid multi-round result: duplicate input request keys', Output)
			)
		;	send_error(Id, -32603, 'Invalid multi-round result: must include nonempty inputRequests or a requestState', Output)
		).

	build_input_required_result(InputRequests, RequestState, Result) :-
		Pairs0 = [resultType-input_required],
		(	InputRequests = [_| _] ->
			input_requests_to_json(InputRequests, JsonRequests),
			Pairs1 = [inputRequests-JsonRequests| Pairs0]
		;	Pairs1 = Pairs0
		),
		(	RequestState == none ->
			Pairs2 = Pairs1
		;	% requestState must be a string on the wire
			(	atom(RequestState) ->
				StateAtom = RequestState
			;	write_to_atom(RequestState, StateAtom)
			),
			Pairs2 = [requestState-StateAtom| Pairs1]
		),
		^^pairs_to_curly(Pairs2, Result).

	unique_keys(Requests) :-
		findall(K, member(input_request(K, _), Requests), Keys),
		sort(Keys, Sorted),
		length(Keys, N),
		length(Sorted, N).

	% Encode as a map: { Key1-RequestJson1, Key2-RequestJson2, ... }
	input_requests_to_json([], {}) :-
		!.
	input_requests_to_json(Requests, Curly) :-
		findall(Key-Json, (
			member(input_request(Key, Request), Requests),
			request_to_json(Request, Json)
		), Pairs),
		^^pairs_to_curly(Pairs, Curly).

	request_to_json(form_elicitation(Message, Schema), Json) :-
		Json = {
			method-'elicitation/create',
			params-{(mode)-form, message-Message, requestedSchema-Schema}
		}.
	request_to_json(url_elicitation(Message, URL), Json) :-
		Json = {
			method-'elicitation/create',
			params-{(mode)-url, message-Message, url-URL}
		}.
	request_to_json(sampling(Messages, ModelPreferences, SystemPrompt, IncludeContext), Json) :-
		Json = {
			method-'sampling/createMessage',
			params-{
				messages-Messages,
				modelPreferences-ModelPreferences,
				systemPrompt-SystemPrompt,
				includeContext-IncludeContext
			}
		}.
	request_to_json(roots, Json) :-
		Json = {method-'roots/list', params-{}}.

	% format complete results for 2026 wire shape

	format_complete_result(Result, tool, _, Id, Output, _) :-
		tool_result_json(Result, Json),
		!,
		send_result(Id, Json, Output).
	format_complete_result(messages(Messages), prompt, _, Id, Output, _) :-
		!,
		^^format_prompt_messages(Messages, JsonMessages),
		Result = {messages-JsonMessages, resultType-complete},
		send_result(Id, Result, Output).
	format_complete_result(messages(Description, Messages), prompt, _, Id, Output, _) :-
		!,
		^^format_prompt_messages(Messages, JsonMessages),
		Result = {description-Description, messages-JsonMessages, resultType-complete},
		send_result(Id, Result, Output).
	format_complete_result(contents(Contents), resource, URI, Id, Output, Options) :-
		!,
		^^format_resource_contents(Contents, JsonContents),
		resolve_cache(resources_read, URI, TTL, Scope, Options),
		Result = {
			contents-JsonContents,
			resultType-complete,
			ttlMs-TTL,
			cacheScope-Scope
		},
		send_result(Id, Result, Output).
	format_complete_result(error(Error), prompt, _, Id, Output, _) :-
		!,
		(	atom(Error) ->
			ErrorText = Error
		;	write_to_atom(Error, ErrorText)
		),
		send_error(Id, -32603, ErrorText, Output).
	format_complete_result(error(Error), resource, _, Id, Output, _) :-
		!,
		(	atom(Error) ->
			ErrorText = Error
		;	write_to_atom(Error, ErrorText)
		),
		send_error(Id, -32603, ErrorText, Output).
	format_complete_result(Other, _, _, Id, Output, _) :-
		send_error(Id, -32603, Other, Output).

	% shared JSON construction for tool-kind complete results; also used by
	% the Tasks extension to compute a background task's ``result`` field

	tool_result_json(text(Text), {content-Content, resultType-complete}) :-
		!,
		Content = [{type-text, text-Text}].
	tool_result_json(error(Error), {content-Content, isError- @true, resultType-complete}) :-
		!,
		(	atom(Error) ->
			ErrorText = Error
		;	write_to_atom(Error, ErrorText)
		),
		Content = [{type-text, text-ErrorText}].
	tool_result_json(failure, {content-[{type-text, text-'Tool predicate failed'}], isError- @true, resultType-complete}) :-
		!.
	tool_result_json(results(Items), {content-Content, resultType-complete}) :-
		!,
		^^format_content_items(Items, Content).
	tool_result_json(structured(StructuredContent), {content-Content, structuredContent-StructuredContent, resultType-complete}) :-
		!,
		write_to_atom(StructuredContent, Text),
		Content = [{type-text, text-Text}].
	tool_result_json(structured(Items, StructuredContent), {content-Content, structuredContent-StructuredContent, resultType-complete}) :-
		!,
		^^format_content_items(Items, Content).

	% progress

	make_progress_closure(none, _, _, Progress) :-
		!,
		Progress = [_,_,_]>>(true).
	make_progress_closure(Token, RequestId, Output, Progress) :-
		Progress = {Token, RequestId, Output}/[ProgressValue, Total, Message]>>(
			mcp_server_2026_07_28_spec::emit_progress(Token, RequestId, Output, ProgressValue, Total, Message)
		).

	emit_progress(Token, _RequestId, _Output, ProgressValue, Total, Message) :-
		Params = {
			progressToken-Token,
			progress-ProgressValue,
			total-Total,
			message-Message
		},
		Notification = {
			jsonrpc-'2.0',
			method-'notifications/progress',
			params-Params
		},
		(	current_options_(Options),
			member(progress_hook(Hook), Options) ->
			catch(call(Hook, Notification), _, true)
		;	(	retract(progress_buffer_(Events0)) ->
				true
			;	Events0 = []
			),
			append(Events0, [Notification], Events1),
			assertz(progress_buffer_(Events1))
		).

	% subscriptions

	handle_subscriptions_listen(Params, Id, _Output) :-
		(	^^has_pair(Params, filters, Filters0) ->
			Filters = Filters0
		;	Filters = []
		),
		atomic_concat('sub_', Id, SubscriptionId),
		AckResult = {resultType-complete, subscriptionId-SubscriptionId},
		response(AckResult, Id, AckResponse),
		AckNotification = {
			jsonrpc-'2.0',
			method-'notifications/subscriptions/acknowledged',
			params-{'subscriptionId'-SubscriptionId}
		},
		assertz(subscription_(SubscriptionId, Id, Filters)),
		retractall(reply_outcome_(_)),
		assertz(reply_outcome_(subscribe(SubscriptionId, Filters, [AckResponse, AckNotification]))).

	dispatch_event([], _Event, _Output).
	dispatch_event([SubscriptionId-Filters| Subscriptions], Event, Output) :-
		(	event_matches(Filters, Event) ->
			event_to_notification(Event, SubscriptionId, Notification),
			write_message(Output, Notification),
			flush_output(Output)
		;	true
		),
		dispatch_event(Subscriptions, Event, Output).

	event_matches([], _Event) :-
		% empty filters match all
		!.
	event_matches(Filters, Event) :-
		event_type(Event, Type),
		member(Filter, Filters),
		filter_matches_type(Filter, Type),
		!.

	% Accept short names (tools), camelCase opt-in types from SEP-2575
	% (toolsListChanged, …), and {type-…} objects.
	filter_matches_type(Filter, Type) :-
		^^has_pair(Filter, type, Type0),
		!,
		filter_type_atom(Type0, Type).
	filter_matches_type(Filter, Type) :-
		atom(Filter),
		filter_type_atom(Filter, Type).

	filter_type_atom(tools, tools).
	filter_type_atom(toolsListChanged, tools).
	filter_type_atom(prompts, prompts).
	filter_type_atom(promptsListChanged, prompts).
	filter_type_atom(resources, resources).
	filter_type_atom(resourcesListChanged, resources).
	filter_type_atom(resourceSubscriptions, resources).

	event_type(tools_list_changed, tools).
	event_type(prompts_list_changed, prompts).
	event_type(resources_list_changed, resources).
	event_type(resource_updated(_), resources).

	event_to_notification(tools_list_changed, SubscriptionId, Notification) :-
		Notification = {
			jsonrpc-'2.0',
			method-'notifications/tools/list_changed',
			params-{'_meta'-{'io.modelcontextprotocol/subscriptionId'-SubscriptionId}}
		}.
	event_to_notification(prompts_list_changed, SubscriptionId, Notification) :-
		Notification = {
			jsonrpc-'2.0',
			method-'notifications/prompts/list_changed',
			params-{'_meta'-{'io.modelcontextprotocol/subscriptionId'-SubscriptionId}}
		}.
	event_to_notification(resources_list_changed, SubscriptionId, Notification) :-
		Notification = {
			jsonrpc-'2.0',
			method-'notifications/resources/list_changed',
			params-{'_meta'-{'io.modelcontextprotocol/subscriptionId'-SubscriptionId}}
		}.
	event_to_notification(resource_updated(URI), SubscriptionId, Notification) :-
		Notification = {
			jsonrpc-'2.0',
			method-'notifications/resources/updated',
			params-{uri-URI, '_meta'-{'io.modelcontextprotocol/subscriptionId'-SubscriptionId}}
		}.

	% Tasks extension (io.modelcontextprotocol/tasks)

	% tools/call task creation: durably creates the task record, captures
	% the resume context, and kicks off the first round (in a background
	% thread when supported, synchronously otherwise) before replying with
	% a CreateTaskResult

	create_tool_task(Application, ToolName, Functor, Arity, ArgPairs, ToolArguments,
			ClientCaps, TTLms0, PollIntervalMs0, Id, Output) :-
		normalize_ttl(TTLms0, TTLms),
		normalize_poll_interval(PollIntervalMs0, PollIntervalMs),
		uuid_v7(TaskId),
		now_iso8601(Now),
		create_task_(TaskId, TTLms, PollIntervalMs, Now),
		task_set_runtime(TaskId, Application, ToolName, Functor, Arity, ArgPairs, ToolArguments, ClientCaps),
		spawn_task_round(TaskId, [], none),
		build_task_json(TaskId, task, Json),
		send_result(Id, Json, Output).

	normalize_ttl(TTLms0, TTLms) :-
		(	integer(TTLms0), TTLms0 > 0 ->
			TTLms = TTLms0
		;	TTLms = 0
		).

	normalize_poll_interval(PollIntervalMs0, PollIntervalMs) :-
		(	integer(PollIntervalMs0), PollIntervalMs0 > 0 ->
			PollIntervalMs = PollIntervalMs0
		;	PollIntervalMs = 0
		).

	% runs (or re-runs after a ``tasks/update``) one round of a task; uses
	% ``threaded_call/2`` when the backend supports multi-threading so that
	% the triggering request (``tools/call`` or ``tasks/update``) returns
	% immediately, and falls back to running the round in-line otherwise

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.

		spawn_round(TaskId, InputResponses, RequestState, Tag) :-
			threaded_call(run_task_round(TaskId, InputResponses, RequestState), Tag).

		cancel(Tag) :-
			catch(threaded_cancel(Tag), _, true).

		drain(TaskId, Tag) :-
			(	catch(threaded_peek(run_task_round(TaskId, _, _), Tag), _, fail) ->
				catch(threaded_exit(run_task_round(TaskId, _, _), Tag), _, true)
			;	true
			).

		spawn_task_round(TaskId, InputResponses, RequestState) :-
			% drain the previous round's thread answer, if any, before
			% starting a new one, so that the object message queue does
			% not accumulate unclaimed answers across rounds
				drain_task_tag(TaskId),
				spawn_round(TaskId, InputResponses, RequestState, Tag),
				task_set_tag(TaskId, Tag).

		% best-effort, non-blocking retrieval (and discarding) of a finished
		% round thread's answer so it does not accumulate in the object
		% message queue (``threaded_call/2`` answers must be claimed via
		% ``threaded_peek/2``/``threaded_exit/2``, unlike ``threaded_ignore/1``)
		drain_task_tag(TaskId) :-
			(	task_get_tag(TaskId, Tag) ->
				task_clear_tag(TaskId),
				drain(TaskId, Tag)
			;	true
			).

		task_set_tag(TaskId, Tag) :-
			retractall(task_tag_(TaskId, _)),
			assertz(task_tag_(TaskId, Tag)).

		task_get_tag(TaskId, Tag) :-
			task_tag_(TaskId, Tag).

	:- else.

		drain_task_tag(_).

		spawn_task_round(TaskId, InputResponses, RequestState) :-
			task_clear_tag(TaskId),
			run_task_round(TaskId, InputResponses, RequestState).

	:- endif.

	run_task_round(TaskId, InputResponses, RequestState) :-
		(	catch(
				run_task_round_(TaskId, InputResponses, RequestState),
				Error,
				recover_task_round_error(TaskId, Error)
			) ->
			true
		;	ensure_task_terminal(TaskId)
		).

	recover_task_round_error(TaskId, Error) :-
		build_error_object(-32603, Error, ErrorJson),
		task_store_error(TaskId, ErrorJson).

	ensure_task_terminal(TaskId) :-
		(	\+ task_exists(TaskId) ->
			% discarded (e.g. TTL expiry) while the round was running
			true
		;	task_snapshot(TaskId, Status, _, _, _, _, _, _),
			terminal_status(Status) ->
			true
		;	build_error_object(-32603, 'Task execution failed', ErrorJson),
			task_store_error(TaskId, ErrorJson)
		).

	run_task_round_(TaskId, InputResponses, RequestState) :-
		task_get_runtime(TaskId, Application, ToolName, Functor, Arity, ArgPairs, ToolArguments, ClientCaps),
		NoProgress = [_, _, _]>>true,
		Context = request_context(ClientCaps, InputResponses, RequestState, NoProgress),
		(	conforms_to_protocol(Application, mcp_multiround_protocol),
			Application::tool_call_round(ToolName, ArgPairs, Context, RoundResult) ->
			true
		;	(	catch(
					^^try_tool_call_3(Application, ToolName, Functor, Arity, ArgPairs, ToolArguments, Result),
					Error,
					Result = error(Error)
				) ->
				RoundResult = complete(Result)
			;	RoundResult = complete(failure)
			)
		),
		apply_task_round_result(RoundResult, TaskId).

	apply_task_round_result(complete(Result), TaskId) :-
		!,
		(	tool_result_json(Result, Json) ->
			task_store_result(TaskId, Json)
		;	build_error_object(-32603, Result, ErrorJson),
			task_store_error(TaskId, ErrorJson)
		).
	apply_task_round_result(input_required(InputRequests, RequestState), TaskId) :-
		!,
		(	(InputRequests = [_| _] ; RequestState \== none),
			unique_keys(InputRequests) ->
			(	InputRequests == [] ->
				JsonRequests = {}
			;	input_requests_to_json(InputRequests, JsonRequests)
			),
			task_store_input_required(TaskId, JsonRequests, RequestState)
		;	build_error_object(-32603, 'Invalid multi-round result: must include nonempty inputRequests or a requestState', ErrorJson),
			task_store_error(TaskId, ErrorJson)
		).
	apply_task_round_result(Other, TaskId) :-
		build_error_object(-32603, Other, ErrorJson),
		task_store_error(TaskId, ErrorJson).

	% tasks/get, tasks/update, tasks/cancel

	handle_tasks_get(Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(tasks, ApplicationCapabilities) ->
			extract_client_capabilities(Params, ClientCaps),
			(	\+ client_declares_tasks_extension(ClientCaps) ->
				send_missing_tasks_capability(Id, Output)
			;	^^has_pair(Params, taskId, TaskId) ->
				(	ensure_task_present(TaskId) ->
					build_task_json(TaskId, complete, Json),
					send_result(Id, Json, Output)
				;	send_error(Id, -32602, 'Unknown task', Output)
				)
			;	send_error(Id, -32602, 'Missing taskId', Output)
			)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	handle_tasks_update(Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(tasks, ApplicationCapabilities) ->
			extract_client_capabilities(Params, ClientCaps),
			(	\+ client_declares_tasks_extension(ClientCaps) ->
				send_missing_tasks_capability(Id, Output)
			;	^^has_pair(Params, taskId, TaskId),
				^^has_pair(Params, inputResponses, Raw) ->
				(	ensure_task_present(TaskId) ->
					normalize_input_responses(Raw, InputResponses),
					deliver_task_input_responses(TaskId, InputResponses),
					send_result(Id, {resultType-complete}, Output)
				;	send_error(Id, -32602, 'Unknown task', Output)
				)
			;	send_error(Id, -32602, 'Missing taskId or inputResponses', Output)
			)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	deliver_task_input_responses(TaskId, InputResponses) :-
		(	task_snapshot(TaskId, input_required, _, _, _, _, _, input_requests(_, RequestState)) ->
			task_mark_working(TaskId),
			spawn_task_round(TaskId, InputResponses, RequestState)
		;	% ignore: task not currently awaiting input (unknown, duplicate,
			% or stale update); the acknowledgement is still sent
			true
		).

	handle_tasks_cancel(Params, Id, Output, Options) :-
		^^option(application_capabilities(ApplicationCapabilities), Options, application_capabilities([])),
		(	member(tasks, ApplicationCapabilities) ->
			extract_client_capabilities(Params, ClientCaps),
			(	\+ client_declares_tasks_extension(ClientCaps) ->
				send_missing_tasks_capability(Id, Output)
			;	^^has_pair(Params, taskId, TaskId) ->
				(	ensure_task_present(TaskId) ->
					cancel_task(TaskId),
					send_result(Id, {resultType-complete}, Output)
				;	send_error(Id, -32602, 'Unknown task', Output)
				)
			;	send_error(Id, -32602, 'Missing taskId', Output)
			)
		;	send_error(Id, -32601, 'Method not found', Output)
		).

	:- if(current_logtalk_flag(threads, supported)).

		cancel_task_worker(TaskId) :-
			(	task_get_tag(TaskId, Tag) ->
				cancel(Tag)
			;	true
			),
			drain_task_tag(TaskId).

		cancel_task(TaskId) :-
			cancel_task_worker(TaskId),
			(	task_snapshot(TaskId, Status, _, _, _, _, _, _),
				\+ terminal_status(Status) ->
				task_store_cancelled(TaskId)
			;	true
			).

	:- else.

		cancel_task_worker(TaskId) :-
			drain_task_tag(TaskId).

		cancel_task(TaskId) :-
			cancel_task_worker(TaskId),
			(	task_snapshot(TaskId, Status, _, _, _, _, _, _),
				\+ terminal_status(Status) ->
				task_store_cancelled(TaskId)
			;	true
			).

	:- endif.

	terminal_status(completed).
	terminal_status(failed).
	terminal_status(cancelled).

	send_missing_tasks_capability(Id, Output) :-
		Data = {requiredCapabilities-{extensions-{'io.modelcontextprotocol/tasks'-{}}}},
		send_error_data(Id, -32021, 'Missing required client capability', Data, Output).

	client_declares_tasks_extension(ClientCaps) :-
		^^has_pair(ClientCaps, extensions, Extensions),
		^^has_pair(Extensions, 'io.modelcontextprotocol/tasks', _).

	% task record bookkeeping (synchronized: see the ``synchronized/1``
	% directive declared alongside the dynamic task predicates)

	create_task_(TaskId, TTLms, PollIntervalMs, Now) :-
		now_epoch_seconds(Epoch),
		assertz(task_(TaskId, working, '', Now, Now, TTLms, PollIntervalMs, none)),
		retractall(task_created_epoch_(TaskId, _)),
		assertz(task_created_epoch_(TaskId, Epoch)).

	task_exists(TaskId) :-
		task_(TaskId, _, _, _, _, _, _, _).

	% Succeeds only if the task exists and has not exceeded its TTL.
	% Expired tasks are discarded so subsequent lookups report unknown.
	ensure_task_present(TaskId) :-
		task_exists(TaskId),
		(	task_expired(TaskId) ->
			discard_task(TaskId),
			fail
		;	true
		).

	task_expired(TaskId) :-
		task_(TaskId, _, _, _, _, TTLms, _, _),
		TTLms > 0,
		task_created_epoch_(TaskId, CreatedEpoch),
		now_epoch_seconds(NowEpoch),
		Deadline is CreatedEpoch + (TTLms // 1000),
		NowEpoch >= Deadline.

	% Drop task state entirely (TTL expiry). Cancels any in-flight round
	% thread without leaving a ``cancelled`` terminal record.
	discard_task(TaskId) :-
		cancel_task_worker(TaskId),
		retractall(task_(TaskId, _, _, _, _, _, _, _)),
		retractall(task_runtime_(TaskId, _, _, _, _, _, _, _)),
		retractall(task_tag_(TaskId, _)),
		retractall(task_created_epoch_(TaskId, _)).

	task_snapshot(TaskId, Status, StatusMessage, CreatedAt, LastUpdatedAt, TTLms, PollIntervalMs, Payload) :-
		task_(TaskId, Status, StatusMessage, CreatedAt, LastUpdatedAt, TTLms, PollIntervalMs, Payload).

	% Soft-fail when the task was discarded (TTL) while a worker was running.
	task_update_(TaskId, Status, StatusMessage, Payload) :-
		(	retract(task_(TaskId, _, _, CreatedAt, _, TTLms, PollIntervalMs, _)) ->
			now_iso8601(Now),
			assertz(task_(TaskId, Status, StatusMessage, CreatedAt, Now, TTLms, PollIntervalMs, Payload))
		;	true
		).

	task_store_result(TaskId, ResultJson) :-
		task_update_(TaskId, completed, '', result(ResultJson)).

	task_store_error(TaskId, ErrorJson) :-
		task_update_(TaskId, failed, '', error(ErrorJson)).

	task_store_input_required(TaskId, InputRequestsJson, RequestState) :-
		task_update_(TaskId, input_required, '', input_requests(InputRequestsJson, RequestState)).

	task_store_cancelled(TaskId) :-
		task_update_(TaskId, cancelled, '', none).

	task_mark_working(TaskId) :-
		task_update_(TaskId, working, '', none).

	task_set_runtime(TaskId, Application, ToolName, Functor, Arity, ArgPairs, ToolArguments, ClientCaps) :-
		retractall(task_runtime_(TaskId, _, _, _, _, _, _, _)),
		assertz(task_runtime_(TaskId, Application, ToolName, Functor, Arity, ArgPairs, ToolArguments, ClientCaps)).

	task_get_runtime(TaskId, Application, ToolName, Functor, Arity, ArgPairs, ToolArguments, ClientCaps) :-
		task_runtime_(TaskId, Application, ToolName, Functor, Arity, ArgPairs, ToolArguments, ClientCaps).

	task_clear_tag(TaskId) :-
		retractall(task_tag_(TaskId, _)).

	% JSON rendering of a task (``resultType`` is ``task`` for the initial
	% ``CreateTaskResult`` and ``complete`` for ``tasks/get`` responses)

	build_task_json(TaskId, ResultType, Json) :-
		task_snapshot(TaskId, Status, StatusMessage, CreatedAt, LastUpdatedAt, TTLms, PollIntervalMs, Payload),
		ttl_json(TTLms, TTLJson),
		Pairs0 = [taskId-TaskId, status-Status, createdAt-CreatedAt, lastUpdatedAt-LastUpdatedAt, ttlMs-TTLJson],
		(	PollIntervalMs > 0 ->
			Pairs1 = [pollIntervalMs-PollIntervalMs| Pairs0]
		;	Pairs1 = Pairs0
		),
		(	StatusMessage == '' ->
			Pairs2 = Pairs1
		;	Pairs2 = [statusMessage-StatusMessage| Pairs1]
		),
		payload_pairs(Payload, PayloadPairs),
		append(PayloadPairs, Pairs2, Pairs3),
		Pairs = [resultType-ResultType| Pairs3],
		^^pairs_to_curly(Pairs, Json).

	ttl_json(TTLms, @null) :-
		TTLms =< 0,
		!.
	ttl_json(TTLms, TTLms).

	payload_pairs(none, []) :-
		!.
	payload_pairs(input_requests(InputRequestsJson, RequestState), Pairs) :-
		!,
		(	InputRequestsJson == {} ->
			Pairs0 = []
		;	Pairs0 = [inputRequests-InputRequestsJson]
		),
		(	RequestState == none ->
			Pairs = Pairs0
		;	(	atom(RequestState) ->
				StateAtom = RequestState
			;	write_to_atom(RequestState, StateAtom)
			),
			Pairs = [requestState-StateAtom| Pairs0]
		).
	payload_pairs(result(ResultJson), [result-ResultJson]) :-
		!.
	payload_pairs(error(ErrorJson), [error-ErrorJson]) :-
		!.

	build_error_object(Code, Message, {code-Code, message-MessageAtom}) :-
		(	atom(Message) ->
			MessageAtom = Message
		;	write_to_atom(Message, MessageAtom)
		).

	% local, dependency-free ISO 8601 timestamp (backend wall-clock time;
	% see os::date_time/7 portability notes for sub-second accuracy and
	% local versus UTC time caveats)

	now_iso8601(Atom) :-
		os::date_time(Year, Month, Day, Hour, Minute, Second, _Milliseconds),
		pad2(Month, MM),
		pad2(Day, DD),
		pad2(Hour, HH),
		pad2(Minute, Mi),
		pad2(Second, SS),
		atomic_concat(Year, '-', A1),
		atomic_concat(A1, MM, A2),
		atomic_concat(A2, '-', A3),
		atomic_concat(A3, DD, A4),
		atomic_concat(A4, 'T', A5),
		atomic_concat(A5, HH, A6),
		atomic_concat(A6, ':', A7),
		atomic_concat(A7, Mi, A8),
		atomic_concat(A8, ':', A9),
		atomic_concat(A9, SS, A10),
		atomic_concat(A10, 'Z', Atom).

	% Portable wall-clock Unix epoch seconds from os::date_time/7
	% (second resolution; sufficient for TTL checks expressed in ms).
	now_epoch_seconds(Epoch) :-
		os::date_time(Year, Month, Day, Hour, Minute, Second, _Milliseconds),
		date_time_to_epoch(Year, Month, Day, Hour, Minute, Second, Epoch).

	% Civil Gregorian date-time to Unix epoch seconds (UTC assumption,
	% matching the Z suffix used by now_iso8601/1).
	date_time_to_epoch(Year, Month, Day, Hour, Minute, Second, Epoch) :-
		% Algorithm adapted from the civil-from-days / days-from-civil
		% pair widely used for proleptic Gregorian conversions.
		A is (14 - Month) // 12,
		Y is Year - A,
		M is Month + 12 * A - 3,
		% days since 1970-01-01
		Days is (153 * M + 2) // 5 + Day + 365 * Y + Y // 4 - Y // 100 + Y // 400 - 719469,
		Epoch is Days * 86400 + Hour * 3600 + Minute * 60 + Second.

	pad2(N, Atom) :-
		(	N < 10 ->
			atomic_concat('0', N, Atom)
		;	atomic_concat('', N, Atom)
		).

	% cache resolution

	resolve_cache(Operation, Request, TTL, Scope, Options) :-
		(	member(application(Application), Options) ->
			(	conforms_to_protocol(Application, mcp_cache_protocol),
				Application::cache_policy(Operation, Request, TTL0, Scope0),
				integer(TTL0), TTL0 >= 0,
				memberchk(Scope0, [public, private]) ->
				TTL = TTL0, Scope = Scope0
			;	^^option(cache_ttl(TTL), Options, cache_ttl(0)),
				^^option(cache_scope(Scope), Options, cache_scope(private))
			)
		;	^^option(cache_ttl(TTL), Options, cache_ttl(0)),
			^^option(cache_scope(Scope), Options, cache_scope(private))
		).

	% parameter extraction helpers

	% inputResponses on the wire is a map keyed by the same ids used in
	% inputRequests (MCP 2026-07-28). Also accept a legacy list of items.
	extract_input_responses(Params, Responses) :-
		(	^^has_pair(Params, inputResponses, Raw) ->
			normalize_input_responses(Raw, Responses)
		;	Responses = []
		).

	normalize_input_responses({}, []) :-
		!.
	normalize_input_responses({Pairs}, Responses) :-
		!,
		^^curly_to_pairs({Pairs}, List),
		normalize_input_response_pairs(List, Responses).
	normalize_input_responses([], []) :-
		!.
	normalize_input_responses([Item| Items], [input_response(Key, Value)| Responses]) :-
		!,
		(	^^has_pair(Item, key, Key) ->
			true
		;	Key = unknown
		),
		normalize_input_response_value(Item, Value),
		normalize_input_responses(Items, Responses).
	normalize_input_responses(_, []).

	normalize_input_response_pairs([], []).
	normalize_input_response_pairs([Key-Item| Rest], [input_response(Key, Value)| Responses]) :-
		normalize_input_response_value(Item, Value),
		normalize_input_response_pairs(Rest, Responses).

	normalize_input_response_value(Item, Value) :-
		(	^^has_pair(Item, value, Value0) ->
			Value = Value0
		;	^^has_pair(Item, action, Action) ->
			(	Action == accept,
				^^has_pair(Item, content, Content) ->
				Value = accept(Content)
			;	Action == accept ->
				Value = accept({})
			;	Action == decline ->
				Value = decline
			;	Value = cancel
			)
		;	Value = Item
		).

	extract_request_state(Params, State) :-
		(	^^has_pair(Params, requestState, State0) ->
			State = State0
		;	State = none
		).

	extract_progress_token(Params, Token) :-
		(	^^has_pair(Params, '_meta', Meta),
			^^has_pair(Meta, progressToken, Token0) ->
			Token = Token0
		;	Token = none
		).

	extract_client_capabilities(Params, Capabilities) :-
		(	^^has_pair(Params, '_meta', Meta),
			^^has_pair(Meta, 'io.modelcontextprotocol/clientCapabilities', Capabilities0) ->
			Capabilities = Capabilities0
		;	Capabilities = {}
		).

	% output predicates

	% record final JSON-RPC response (or non-progress notification) as outcome
	write_locked(_Output, Message) :-
		retractall(reply_outcome_(_)),
		assertz(reply_outcome_(reply(Message))).

	send_result(Id, Result, Output) :-
		response(Result, Id, Response),
		write_locked(Output, Response).

	send_error(Id, Code, Message, Output) :-
		(	atom(Message) ->
			MessageAtom = Message
		;	write_to_atom(Message, MessageAtom)
		),
		error_response(Code, MessageAtom, Id, Response),
		write_locked(Output, Response).

	send_error_data(Id, Code, Message, Data, Output) :-
		(	atom(Message) ->
			MessageAtom = Message
		;	write_to_atom(Message, MessageAtom)
		),
		ErrorObj = {code-Code, message-MessageAtom, data-Data},
		Response = {jsonrpc-'2.0', id-Id, error-ErrorObj},
		write_locked(Output, Response).

	default_option(server_name('logtalk-mcp-server')).
	default_option(server_version('1.0.0')).
	default_option(server_title('logtalk-mcp-server')).
	default_option(instructions('')).
	default_option(cache_ttl(0)).
	default_option(cache_scope(private)).

	valid_option(server_name(Name)) :-
		atom(Name).
	valid_option(server_version(Version)) :-
		atom(Version).
	valid_option(server_title(Title)) :-
		atom(Title).
	valid_option(instructions(Instructions)) :-
		atom(Instructions).
	valid_option(cache_ttl(TTL)) :-
		number(TTL),
		TTL >= 0.
	valid_option(cache_scope(Scope)) :-
		once((Scope == (public); Scope == private)).
	% pass-through options
	valid_option(stdio_input(_)).
	valid_option(stdio_output(_)).
	valid_option(application(_)).
	valid_option(application_capabilities(_)).
	valid_option(progress_hook(_)).
	valid_option(spec(_)).
	valid_option(transport(_)).
	valid_option(http_port(_)).
	valid_option(http_bind(_)).
	valid_option(http_path(_)).
	valid_option(http_origin_check(_)).
	valid_option(http_sse_keepalive(_)).
	valid_option(http_server_options(_)).
	valid_option(oauth(_, _, _, _)).

:- end_object.
