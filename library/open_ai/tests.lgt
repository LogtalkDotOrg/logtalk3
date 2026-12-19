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
	extends(lgtunit),
	imports(http_json_term_helpers)).

	:- info([
		version is 1:3:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Unit tests for the "open_ai" library.'
	]).

	:- uses(http_core, [
		body/2, header/3, status/2
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	:- uses(list, [
		length/2, member/2, memberchk/2
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	cover(open_ai).
	cover(open_ai_api).
	cover(open_ai_catalog).
	cover(open_ai_client).
	cover(open_ai_server(_)).
	cover(open_ai_server(_, _)).

	cleanup :-
		catch(close(open_ai_owned_stream_test_input), _, true),
		^^clean_file('open_ai_upload.bin'),
		^^clean_file('open_ai_download.bin').

	test(open_ai_catalog_01, deterministic(Count == 103)) :-
		open_ai::operation_count(Count).

	test(open_ai_catalog_02, deterministic) :-
		open_ai_catalog::operation(createResponse, 'Responses', post, '/responses', _, [], request_body(_, _, _), _).

	test(open_ai_catalog_03, deterministic) :-
		open_ai_catalog::operation('CreateSkill', 'Skills', post, '/skills', _, [], request_body(_, _, _), _).

	test(open_ai_catalog_04, deterministic) :-
		open_ai_api::operations(Operations),
		length(Operations, Count),
		assertion(Count == 103),
		assertion(\+ open_ai_catalog::operation(listFineTuningCheckpointPermissions, _, _, _, _, _, _, _)).

	test(open_ai_catalog_retired_groups, deterministic) :-
		findall(
			Id,
			(open_ai_catalog::operation(Id, Tag, _, _, _, _, _, _), retired_catalog_tag(Tag)),
			RetiredOperations
		),
		findall(
			Id,
			(open_ai_catalog::operation_properties(Id, Properties), member(tags(Tags), Properties), member(Tag, Tags), retired_catalog_tag(Tag)),
			RetiredProperties
		),
		assertion(RetiredOperations == []),
		assertion(RetiredProperties == []).

	test(open_ai_document_01, deterministic) :-
		open_ai::document(Document),
		open_api::validate_document(Document),
		assert_current_document_paths(Document),
		assert_document_query_parameters(Document).

	test(open_ai_document_02, deterministic) :-
		open_api::document(open_ai_server(failing_open_ai_backend), Document),
		open_api::validate_document(Document),
		assert_current_document_paths(Document),
		assert_document_query_parameters(Document).

	test(open_ai_catalog_query_parameters, deterministic) :-
		findall(
			Id,
			(open_ai_catalog::operation(Id, _, _, _, _, Parameters, _, _), member(parameter(_, query, _, _, _), Parameters)),
			Occurrences
		),
		length(Occurrences, ParameterCount),
		sort(Occurrences, Operations),
		length(Operations, OperationCount),
		assertion(ParameterCount == 66),
		assertion(OperationCount == 19).

	test(open_ai_query_parameter_wire_values, deterministic) :-
		Wire = 'GET /responses/resp_123?stream=true&starting_after=12&include=reasoning.encrypted_content&include=message.output_text.logprobs HTTP/1.1\r\nHost: local.example\r\n\r\n',
		http_core::parse_request(atom(Wire), Request),
		open_api::validate_request(open_ai_api, getResponse, Request, Errors),
		assertion(Errors == []),
		open_ai_server(sample_open_ai_backend)::handle(Request, Response),
		status(Response, Status),
		body(Response, Content),
		assertion(Status == status(200, 'OK')),
		assertion(Content == content('application/json', json({operation-getResponse, object-test}))).

	test(open_ai_operation_url_01, deterministic(URL == 'https://api.openai.com/v1/responses/resp_123/input_items')) :-
		open_ai_client::operation_url(listInputItems, [response_id-'resp_123'], URL, []).

	test(open_ai_operation_url_02, deterministic(URL == 'http://127.0.0.1:8080/files/file_123/content')) :-
		open_ai_client::operation_url(downloadFile, [file_id-'file_123'], URL, [base_url('http://127.0.0.1:8080')]).

	test(open_ai_operation_url_03, error(domain_error(open_ai_path_parameter, file_id-123))) :-
		open_ai_client::operation_url(downloadFile, [file_id-123], _URL, []).

	test(open_ai_operation_url_04, deterministic) :-
		open_ai_client::operation_url(downloadFile, [file_id-'{file_id}/path?x#y%'], URL, [base_url('http://127.0.0.1:8080/v1/')]),
		assertion(URL == 'http://127.0.0.1:8080/v1/files/%7Bfile_id%7D%2Fpath%3Fx%23y%25/content').

	test(open_ai_operation_url_05, error(existence_error(open_ai_path_parameter, file_id))) :-
		open_ai_client::operation_url(downloadFile, [], _URL, []).

	test(open_ai_operation_url_06, error(domain_error(open_ai_base_url, 'https://example.com/v1?x=y'))) :-
		open_ai_client::operation_url(listModels, [], _URL, [base_url('https://example.com/v1?x=y')]).

	test(open_ai_operation_url_07, error(existence_error(open_ai_operation, missing))) :-
		open_ai_client::operation_url(missing, [], _URL, []).

	test(open_ai_operation_url_08, error(domain_error(open_ai_path_parameter, file_id-b))) :-
		open_ai_client::operation_url(downloadFile, [file_id-a, file_id-b], _URL, []).

	test(open_ai_operation_url_09, error(domain_error(open_ai_base_url, 'https://user@example.com/v1'))) :-
		open_ai_client::operation_url(listModels, [], _URL, [base_url('https://user@example.com/v1')]).

	test(open_ai_operation_url_retired_assistants, error(existence_error(open_ai_operation, listAssistants))) :-
		open_ai_client::operation_url(listAssistants, [], _URL, []).

	test(open_ai_operation_url_retired_evals, error(existence_error(open_ai_operation, listEvals))) :-
		open_ai_client::operation_url(listEvals, [], _URL, []).

	test(open_ai_operation_url_retired_videos, error(existence_error(open_ai_operation, 'ListVideos'))) :-
		open_ai_client::operation_url('ListVideos', [], _URL, []).

	test(open_ai_client_request_01, error(domain_error(open_ai_client_option, invalid_option))) :-
		open_ai_client::request(listModels, [], empty, _Response, [invalid_option]).

	test(open_ai_client_duplicate_authorization, error(domain_error(open_ai_duplicate_header, authorization))) :-
		open_ai_client::request(listModels, [], empty, _, [api_key('key'), headers([authorization-'Bearer other'])]).

	test(open_ai_client_duplicate_organization, error(domain_error(open_ai_duplicate_header, openai_organization))) :-
		open_ai_client::request(listModels, [], empty, _, [organization(org), headers([openai_organization-other])]).

	test(open_ai_client_duplicate_project, error(domain_error(open_ai_duplicate_header, openai_project))) :-
		open_ai_client::request(listModels, [], empty, _, [project(proj), headers([openai_project-other])]).

	test(open_ai_client_unsupported_stream, error(domain_error(open_ai_stream_operation, listModels))) :-
		open_ai_client::open_stream(listModels, [], empty, _, []).

	test(open_ai_server_01, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [], content('application/json', json({model-'gpt-4.1'})), []),
		open_ai_server(sample_open_ai_backend)::handle(Request, Response),
		status(Response, status(200, 'OK')),
		body(Response, content('application/json', json({operation-createResponse, object-'test'}))).

	test(open_ai_server_02, deterministic) :-
		Request = request(get, origin('/missing'), http(1, 1), [], empty, []),
		open_ai_server(sample_open_ai_backend)::handle(Request, Response),
		status(Response, status(404, 'Not Found')).

	test(open_ai_server_extended_routes, deterministic) :-
		Extra = request(get, origin('/extra'), http(1, 1), [], empty, []),
		extended_open_ai_test_server::handle(Extra, ExtraResponse),
		status(ExtraResponse, ExtraStatus),
		body(ExtraResponse, ExtraContent),
		assertion(ExtraStatus == status(200, 'OK')),
		assertion(ExtraContent == content('application/json', json({object-extra}))),
		Models = request(get, origin('/models'), http(1, 1), [], empty, []),
		extended_open_ai_test_server::handle(Models, ModelsResponse),
		status(ModelsResponse, ModelsStatus),
		body(ModelsResponse, ModelsContent),
		assertion(ModelsStatus == status(200, 'OK')),
		assertion(ModelsContent == content('application/json', json({operation-listModels, object-test}))).

	test(open_ai_server_retired_routes, deterministic) :-
		forall(
			member(Path, ['/assistants', '/threads/thread_123/runs', '/evals/eval_123/runs', '/videos/video_123/content']),
			(	Request = request(get, origin(Path), http(1, 1), [], empty, []),
				open_ai_server(failing_open_ai_backend)::handle(Request, Response),
				status(Response, Status),
				assertion(Status == status(404, 'Not Found'))
			)
		).

	test(open_ai_server_03, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [], content('application/json', json({model-'gpt-4.1'})), []),
		open_ai_server(failing_open_ai_backend)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'about:blank', title-'Internal Server Error', detail-'REST action failed.', status-500}))).

	test(open_ai_server_backend_error_01, deterministic) :-
		Request = request(get, origin('/files/file_123'), http(1, 1), [], empty, []),
		Result = problem(404, 'about:blank', 'Not Found', 'Unknown file.'),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(404, 'Not Found')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'about:blank', title-'Not Found', detail-'Unknown file.', status-404}))).

	test(open_ai_server_backend_error_02, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [], content('application/json', json({model-'gpt-4.1'})), []),
		Error = {error-{message-'Try again later.'}},
		Result = json(status(429, 'Too Many Requests'), [retry_after-'5'], Error),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(429, 'Too Many Requests')),
		once(header(Response, retry_after, RetryAfter)),
		assertion(RetryAfter == '5'),
		body(Response, Content),
		assertion(Content == content('application/json', json(Error))).

	test(open_ai_server_backend_error_03, deterministic) :-
		Request = request(delete, origin('/conversations/conv_123'), http(1, 1), [], empty, []),
		Result = problem(404, 'about:blank', 'Not Found', 'Unknown conversation.'),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(404, 'Not Found')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'about:blank', title-'Not Found', detail-'Unknown conversation.', status-404}))).

	test(open_ai_server_backend_error_04, deterministic) :-
		Request = request(get, origin('/models'), http(1, 1), [], empty, []),
		Result = response(http(1, 1), status(503, 'Service Unavailable'), [], empty, []),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		assertion(Response == Result).

	test(open_ai_server_invalid_success_01, deterministic) :-
		Request = request(get, origin('/models'), http(1, 1), [], empty, []),
		Result = json(201, {data- []}),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:invalid-response', title-'Invalid Response', detail-'Response does not conform to the OpenAPI contract.', status-500}))).

	test(open_ai_server_provider_01, deterministic) :-
		open_ai_server(sample_open_ai_backend)::api_info(info('OpenAI API', _, _, _)).

	test(open_ai_server_provider_02, deterministic) :-
		open_ai_server(sample_open_ai_backend)::servers([server('/', 'OpenAI-compatible local server')]).

	test(open_ai_server_provider_03, deterministic) :-
		open_ai_server(sample_open_ai_backend)::security(Security),
		assertion(Security == []).

	test(open_ai_server_provider_04, fail) :-
		open_ai_server(sample_open_ai_backend)::security_scheme(_, _).

	test(open_ai_server_provider_05, deterministic) :-
		open_ai_server(sample_open_ai_backend)::schema('OrderEnum', Schema),
		assertion(Schema == {type-string, enum-[asc, desc]}).

	test(open_ai_server_bearer_01, deterministic) :-
		Policy = bearer(open_ai_test_verifier, [protected_resource('https://local.example/v1')]),
		Server = open_ai_server(sample_open_ai_backend, Policy),
		Server::security(Security),
		assertion(Security == [['ApiKeyAuth'-[]]]),
		Server::security_scheme('ApiKeyAuth', Scheme),
		assertion(Scheme == http(bearer)),
		open_api::document(Server, Document),
		open_api::validate_document(Document).

	test(open_ai_server_bearer_02, deterministic) :-
		Request = request(get, origin('/models'), http(1, 1), [], empty, []),
		Policy = bearer(open_ai_test_verifier, [protected_resource('https://local.example/v1')]),
		open_ai_server(failing_open_ai_backend, Policy)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(401, 'Unauthorized')),
		once(header(Response, www_authenticate, Challenge)),
		assertion(Challenge == 'Bearer').

	test(open_ai_server_bearer_03, deterministic) :-
		Request = request(get, origin('/models'), http(1, 1), [authorization-'Bearer wrong-key'], empty, []),
		Policy = bearer(open_ai_test_verifier, [protected_resource('https://local.example/v1')]),
		open_ai_server(failing_open_ai_backend, Policy)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(401, 'Unauthorized')).

	test(open_ai_server_bearer_04, deterministic) :-
		Request = request(get, origin('/models'), http(1, 1), [authorization-'Bearer test-key'], empty, []),
		Policy = bearer(open_ai_test_verifier, [protected_resource('https://local.example/v1')]),
		open_ai_server(sample_open_ai_backend, Policy)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')).

	test(open_ai_server_required_body, deterministic) :-
		Request = request(post, origin('/chat/completions'), http(1, 1), [], empty, []),
		open_ai_server(failing_open_ai_backend)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')).

	test(open_ai_server_required_body_fields, deterministic) :-
		Request = request(post, origin('/chat/completions'), http(1, 1), [], content('application/json', json({})), []),
		open_ai_server(failing_open_ai_backend)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(422, 'Unprocessable Content')).

	test(open_ai_server_optional_body, deterministic) :-
		Request = request(post, origin('/conversations'), http(1, 1), [], empty, []),
		open_ai_server(sample_open_ai_backend)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')).

	test(open_ai_server_upload, deterministic) :-
		Parts = [part([content_disposition-'form-data; name="file"; filename="test.txt"'], content('text/plain', text(hello)), [])],
		Request = request(post, origin('/files'), http(1, 1), [], content('multipart/form-data', multipart(Parts)), []),
		open_ai_server(sample_open_ai_backend)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({operation-createFile, object-test}))).

	test(open_ai_server_download, deterministic) :-
		Request = request(get, origin('/files/file_123/content'), http(1, 1), [accept-'application/octet-stream'], empty, []),
		Content = content('application/octet-stream', file('NOTES.md', 0, 5)),
		Result = response(http(1, 1), status(200, 'OK'), [], Content, []),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		assertion(Response == Result).

	test(open_ai_server_audio, deterministic) :-
		Request = request(post, origin('/audio/speech'), http(1, 1), [accept-'audio/mpeg'], content('application/json', json({model-tts})), []),
		Result = response(http(1, 1), status(200, 'OK'), [], content('audio/mpeg', binary([1, 2, 3])), []),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		assertion(Response == Result).

	test(open_ai_server_audio_wire_round_trip, deterministic) :-
		forall(
			member(Type, ['audio/mpeg', 'audio/aac', 'audio/opus', 'audio/flac', 'audio/pcm', 'audio/wav']),
			(	Request = request(post, origin('/audio/speech'), http(1, 1), [accept-Type], content('application/json', json({model-tts})), []),
				Body = content(Type, binary([0, 128, 255])),
				Result = response(http(1, 1), status(200, 'OK'), [], Body, []),
				open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
				http_core::generate_response(bytes(Wire), Response),
				http_core::parse_response(bytes(Wire), Parsed),
				body(Parsed, ParsedBody),
				assertion(ParsedBody == Body)
			)
		).

	test(open_ai_server_sse, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [accept-'text/event-stream'], content('application/json', json({stream- @true})), []),
		open_ai_server(sample_open_ai_backend)::handle(Request, Response),
		status(Response, Status),
		body(Response, Content),
		assertion(Status == status(200, 'OK')),
		assertion(Content == content('text/event-stream', text('data: {}\n\n'))).

	test(open_ai_server_sse_defers_event_production, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [accept-'text/event-stream'], content('application/json', json({stream- @true})), []),
		^^file_path('tests.lgt', File),
		open_ai_server(open_ai_owned_stream_test_backend(File))::handle(Request, Response),
		status(Response, Status),
		body(Response, content(MediaType, stream(Producer, State))),
		assertion(Status == status(200, 'OK')),
		assertion(MediaType == 'text/event-stream'),
		assertion(http_core::property(Response, transfer_encoding([chunked]))),
		assertion(stream_property(_, alias(open_ai_owned_stream_test_input))),
		http_core::close_response_stream(Producer, State).

	test(open_ai_server_closes_deferred_body_when_construction_fails, deterministic, [cleanup(catch(close(open_ai_owned_stream_test_input), _, true))]) :-
		Request = request(post, origin('/responses'), http(2, 0), [accept-'text/event-stream'], content('application/json', json({stream- @true})), []),
		^^file_path('tests.lgt', File),
		http_server_core::dispatch(open_ai_server(open_ai_owned_stream_test_backend(File)), Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		assertion(\+ stream_property(_, alias(open_ai_owned_stream_test_input))).

	test(open_ai_server_closes_deferred_body_when_negotiation_throws, deterministic, [cleanup(catch(close(open_ai_owned_stream_test_input), _, true))]) :-
		Request = request(get, origin('/extended-stream'), http(1, 1), [accept-'text/event-stream;q=bogus'], empty, []),
		^^file_path('tests.lgt', File),
		http_server_core::dispatch(open_ai_deferred_negotiation_test_server(File), Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		assertion(\+ stream_property(_, alias(open_ai_owned_stream_test_input))).

	test(open_ai_server_sse_rejects_undeclared_response_media, deterministic) :-
		Request = request(get, origin('/models'), http(1, 1), [], empty, []),
		^^file_path('tests.lgt', File),
		open_ai_server(open_ai_owned_stream_test_backend(File))::handle(Request, Response),
		status(Response, Status),
		body(Response, Content),
		assertion(Status == status(500, 'Internal Server Error')),
		assertion(Content = content('application/problem+json', json({type-'urn:logtalk:open-api:invalid-response', _, _, _}))),
		assertion(\+ stream_property(_, alias(open_ai_owned_stream_test_input))).

	test(open_ai_server_sse_closes_body_replaced_by_middleware, deterministic, [cleanup(catch(close(open_ai_owned_stream_test_input), _, true))]) :-
		Request = request(post, origin('/responses'), http(1, 1), [accept-'text/event-stream'], content('application/json', json({stream- @true})), []),
		^^file_path('tests.lgt', File),
		open_ai_stream_middleware_test_server(File, unavailable)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(503, 'Service Unavailable')),
		assertion(\+ stream_property(_, alias(open_ai_owned_stream_test_input))).

	test(open_ai_server_sse_closes_invalid_middleware_replacement, deterministic, [cleanup((catch(close(open_ai_owned_stream_test_input), _, true), catch(close(open_ai_invalid_stream_test_input), _, true)))]) :-
		Request = request(post, origin('/responses'), http(1, 1), [accept-'text/event-stream'], content('application/json', json({stream- @true})), []),
		^^file_path('tests.lgt', File),
		catch(
			(open_ai_stream_middleware_test_server(File, invalid)::handle(Request, _), Outcome = ok),
			Error,
			Outcome = Error
		),
		assertion(Outcome = error(domain_error(http_router_response_middleware_response, _), _)),
		assertion(\+ stream_property(_, alias(open_ai_owned_stream_test_input))),
		assertion(\+ stream_property(_, alias(open_ai_invalid_stream_test_input))).

	test(open_ai_server_sse_closes_body_when_validation_hook_throws, deterministic, [cleanup(catch(close(open_ai_owned_stream_test_input), _, true))]) :-
		Request = request(get, origin('/models'), http(1, 1), [], empty, []),
		^^file_path('tests.lgt', File),
		catch(
			(open_ai_throwing_validation_test_server(File)::handle(Request, _), Outcome = ok),
			Error,
			Outcome = Error
		),
		assertion(Outcome == test_response_validation_error),
		assertion(\+ stream_property(_, alias(open_ai_owned_stream_test_input))).

	test(open_ai_server_sse_closes_invalid_validation_replacement, deterministic, [cleanup(catch(close(open_ai_owned_stream_test_input), _, true))]) :-
		Request = request(get, origin('/models'), http(1, 1), [], empty, []),
		^^file_path('tests.lgt', File),
		catch(
			(open_ai_invalid_validation_test_server(File)::handle(Request, _), Outcome = ok),
			Error,
			Outcome = Error
		),
		assertion(Outcome = error(domain_error(rest_result, _), _)),
		assertion(\+ stream_property(_, alias(open_ai_owned_stream_test_input))).

	test(open_ai_server_sse_media_type_mismatch, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [accept-'text/event-stream'], content('application/json', json({stream- @true})), []),
		open_ai_server(open_ai_response_test_backend(ok({object-response})))::handle(Request, Response),
		status(Response, Status),
		body(Response, Content),
		assertion(Status == status(500, 'Internal Server Error')),
		assertion(Content == content('application/problem+json', json({
			type-'urn:logtalk:open-ai:response-media-type-mismatch',
			title-'Invalid Response',
			detail-'Backend response does not use the negotiated Server-Sent Events media type.',
			status-500
		}))).

	test(open_ai_server_rejects_sse_for_json_only_client, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [accept-'application/json'], content('application/json', json({stream- @true})), []),
		^^file_path('tests.lgt', File),
		open_ai_server(open_ai_owned_stream_test_backend(File))::handle(Request, Response),
		status(Response, Status),
		body(Response, Content),
		assertion(Status == status(500, 'Internal Server Error')),
		assertion(Content == content('application/problem+json', json({
			type-'urn:logtalk:open-ai:response-media-type-mismatch',
			title-'Invalid Response',
			detail-'Backend response media type is not acceptable for the request.',
			status-500
		}))),
		assertion(\+ stream_property(_, alias(open_ai_owned_stream_test_input))).

	test(open_ai_server_allows_sse_under_wildcard_accept, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [accept-'*/*'], content('application/json', json({stream- @true})), []),
		Result = event_stream(open_ai_test_event_source, unused),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		status(Response, Status),
		body(Response, Content),
		assertion(Status == status(200, 'OK')),
		assertion(Content = content('text/event-stream', stream(_, _))).

	test(open_ai_server_sse_backend_error, deterministic) :-
		Request = request(post, origin('/responses'), http(1, 1), [accept-'text/event-stream'], content('application/json', json({stream- @true})), []),
		Result = response(http(1, 1), status(429, 'Too Many Requests'), [retry_after-'5'], content('application/json', json({error-{code-rate_limit_exceeded}})), []),
		open_ai_server(open_ai_response_test_backend(Result))::handle(Request, Response),
		assertion(Response == Result).

	test(open_ai_server_path_parameter_round_trip, deterministic) :-
		Model = 'local:model/+%2F',
		open_ai_client::operation_url(retrieveModel, [model-Model], URL, [base_url('http://127.0.0.1')]),
		url(atom)::parse(URL, [scheme(_), authority(_), path(Path), query(_), fragment(_)]),
		Request0 = request(get, origin(Path), http(1, 1), [host-host('127.0.0.1')], empty, []),
		http_core::generate_request(bytes(Bytes), Request0),
		http_core::parse_request(bytes(Bytes), Request),
		open_ai_server(open_ai_path_test_backend)::handle(Request, Response),
		status(Response, Status),
		body(Response, Content),
		assertion(Status == status(200, 'OK')),
		assertion(Content == content('application/json', json({model-Model}))).

	test(open_ai_server_path_parameter_literal_plus, deterministic) :-
		Request = request(get, origin('/models/local+model'), http(1, 1), [], empty, []),
		open_ai_server(open_ai_path_test_backend)::handle(Request, Response),
		body(Response, Content),
		assertion(Content == content('application/json', json({model-'local+model'}))).

	test(open_ai_server_path_parameter_utf8, deterministic, [condition(\+ current_logtalk_flag(unicode, unsupported))]) :-
		Request = request(get, origin('/models/caf%C3%A9'), http(1, 1), [], empty, []),
		open_ai_server(open_ai_path_test_backend)::handle(Request, Response),
		body(Response, Content),
		atom_codes(Model, [0'c, 0'a, 0'f, 0xE9]),
		assertion(Content == content('application/json', json({model-Model}))).

	test(open_ai_server_path_parameter_invalid_escape, deterministic) :-
		Request = request(get, origin('/models/local%2'), http(1, 1), [], empty, []),
		open_ai_server(open_ai_path_test_backend)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')).

	test(open_ai_event_stream_01, deterministic(Event == event(response_output_text_delta, '{\"delta\":\"hi\"}'))) :-
		open_ai_event_stream::event('event: response_output_text_delta\ndata: {\"delta\":\"hi\"}\n\n', Event).

	test(open_ai_event_stream_02, deterministic(Frame == 'event: response.completed\ndata: {}\n\n')) :-
		open_ai_event_stream::frame(event('response.completed', '{}'), Frame).

	test(open_ai_event_stream_03, deterministic) :-
		open_ai_event_stream::event(': heartbeat\r\n\r\nevent:\r\ndata:first\r\ndata:  second\r\n\r\n', Event),
		assertion(Event == event(message, 'first\n second')).

	test(open_ai_event_stream_04, deterministic) :-
		open_ai_event_stream::frame(event(update, 'first\r\nsecond\n'), Frame),
		assertion(Frame == 'event: update\ndata: first\ndata: second\ndata: \n\n'),
		open_ai_event_stream::event(Frame, Event),
		assertion(Event == event(update, 'first\nsecond\n')).

	test(open_ai_event_stream_literal_none, deterministic) :-
		open_ai_event_stream::frame(event(none, hello), Frame),
		open_ai_event_stream::event(Frame, Event),
		assertion(Event == event(none, hello)).

	test(open_ai_event_stream_05, fail) :-
		open_ai_event_stream::event(': heartbeat\n\n', _).

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.

		test(open_ai_client_request_02, deterministic) :-
			open_client_test_listener(Port, Listener),
			threaded_once(serve_client_test_once(Listener), Tag),
			local_base_url(Port, BaseURL),
			open_ai_client::request(
				listInputItems,
				[response_id-'resp_123'],
				empty,
				Response,
				[
					base_url(BaseURL),
					headers([x_test-yes]),
					api_key('key'),
					organization('org'),
					project('proj'),
					query([after-'item_1']),
					version(http(1, 1)),
					properties([]),
					connection_options([]),
					transport(default)
				]
			),
			threaded_exit(serve_client_test_once(Listener), Tag),
			http_process_transport::close_listener(Listener),
			status(Response, status(200, 'OK')),
			body(Response, content('application/json', json({method-get, path-'/responses/resp_123/input_items'}))).

		test(open_ai_client_request_03, deterministic) :-
			open_client_test_listener(Port, Listener),
			threaded_once(serve_client_test_once(Listener), Tag),
			local_base_url(Port, BaseURL),
			open_ai_client::request(
				createResponse,
				[],
				content('application/json', json({model-'gpt-4.1'})),
				Response,
				[base_url(BaseURL)]
			),
			threaded_exit(serve_client_test_once(Listener), Tag),
			http_process_transport::close_listener(Listener),
			status(Response, status(200, 'OK')),
			body(Response, content('application/json', json({method-post, path-'/responses'}))).

		test(open_ai_client_request_04, deterministic) :-
			open_client_test_listener(Port, Listener),
			threaded_once(serve_client_test_once(Listener), Tag),
			local_base_url(Port, BaseURL),
			open_ai_client::request(
				deleteFile,
				[file_id-'file_123'],
				empty,
				Response,
				[base_url(BaseURL)]
			),
			threaded_exit(serve_client_test_once(Listener), Tag),
			http_process_transport::close_listener(Listener),
			status(Response, status(200, 'OK')),
			body(Response, content('application/json', json({method-delete, path-'/files/file_123'}))).

		test(open_ai_client_reuses_connection, deterministic) :-
			setup_call_cleanup(
				socket::server_open('127.0.0.1', Port, Socket, []),
				(	threaded_once(serve_reused_connection(Socket), Tag),
					local_base_url(Port, BaseURL),
					setup_call_cleanup(
						http_socket_transport::open_connection('127.0.0.1', Port, Connection, []),
						(	open_ai_client::request(Connection, listModels, [], empty, First, [base_url(BaseURL)]),
							open_ai_client::request(Connection, retrieveModel, [model-test], empty, Second, [base_url(BaseURL)])
						),
						http_socket_transport::close_connection(Connection)
					),
					threaded_exit(serve_reused_connection(Socket), Tag)
				),
				socket::server_close(Socket)
			),
			body(First, FirstBody),
			body(Second, SecondBody),
			assertion(FirstBody == content('application/json', json({method-get, path-'/models'}))),
			assertion(SecondBody == content('application/json', json({method-get, path-'/models/test'}))).

		test(open_ai_client_multipart_upload, deterministic) :-
			Server = open_ai_server(sample_open_ai_backend),
			setup_call_cleanup(
				http_socket_transport::open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(http_socket_transport::serve_once(Listener, Server, _), Tag),
					local_base_url(Port, BaseURL),
					Form = form_data([field(purpose, assistants, []), file(file, 'test.txt', 'text/plain', text(hello), [])]),
					open_ai_client::request(createFile, [], Form, Response, [base_url(BaseURL)]),
					threaded_exit(http_socket_transport::serve_once(Listener, Server, _), Tag)
				),
				http_socket_transport::close_listener(Listener)
			),
			status(Response, Status),
			body(Response, Content),
			assertion(Status == status(200, 'OK')),
			assertion(Content == content('application/json', json({operation-createFile, object-test}))).

		test(open_ai_client_file_backed_multipart_upload, deterministic) :-
			^^file_path('open_ai_upload.bin', File),
			setup_call_cleanup(
				open(File, write, Output, [type(binary)]),
				(	put_byte(Output, 0),
					write_upload_fill(131072, Output),
					put_byte(Output, 255)
				),
				close(Output)
			),
			setup_call_cleanup(
				socket::server_open('127.0.0.1', Port, Socket, []),
				(	threaded_once(receive_file_upload(Socket, Fields, Files), Tag),
					local_base_url(Port, BaseURL),
					Form = form_data([field(purpose, user_data, []), file(file, 'upload.bin', 'application/octet-stream', file(File), [])]),
					open_ai_client::request(createFile, [], Form, Response, [base_url(BaseURL), transport(http_process_transport)]),
					threaded_exit(receive_file_upload(Socket, Fields, Files), Tag)
				),
				socket::server_close(Socket)
			),
			status(Response, Status),
			assertion(Status == status(200, 'OK')),
			assertion(Fields == [field(purpose, user_data, [])]),
			assertion(Files = [file(file, 'upload.bin', 'application/octet-stream', binary(_), [])]),
			Files = [file(_, _, _, binary(Bytes), _)],
			length(Bytes, Length),
			list::last(Bytes, Last),
			assertion(Length == 131074),
			assertion(Bytes = [0| _]),
			assertion(Last == 255).

		test(open_ai_client_file_download_reuses_pool_connection, deterministic) :-
			^^file_path('open_ai_download.bin', File),
			setup_call_cleanup(
				socket::server_open('127.0.0.1', Port, Socket, []),
				(	threaded_once(serve_file_and_json(Socket), Tag),
					local_base_url(Port, BaseURL),
					setup_call_cleanup(
						http_socket_transport::open_connection_pool('127.0.0.1', Port, Pool, [max_size(1)]),
						(	open_ai_client::request(Pool, downloadFile, [file_id-test], empty, Download, [base_url(BaseURL), response_file(File)]),
							open_ai_client::request(Pool, listModels, [], empty, Models, [base_url(BaseURL)])
						),
						http_socket_transport::close_connection_pool(Pool)
					),
					threaded_exit(serve_file_and_json(Socket), Tag)
				),
				socket::server_close(Socket)
			),
			body(Download, Content),
			body(Models, ModelsContent),
			reader::file_to_bytes(File, Bytes),
			assertion(Content == content('application/octet-stream', file(File, 0, 3))),
			assertion(Bytes == [97, 98, 99]),
			assertion(ModelsContent == content('application/json', json({method-get, path-'/models'}))).

		test(open_ai_client_file_download_chunked, deterministic) :-
			^^file_path('open_ai_download.bin', File),
			Wire = 'HTTP/1.1 200 OK\r\nContent-Type: application/octet-stream\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nab\r\n1\r\nc\r\n0\r\nx-test: done\r\n\r\n',
			download_from_wire(Wire, File, Outcome),
			assertion(Outcome = response(_)),
			Outcome = response(Response),
			body(Response, Content),
			once(http_core::property(Response, trailers(Trailers))),
			reader::file_to_bytes(File, Bytes),
			assertion(Content == content('application/octet-stream', file(File, 0, 3))),
			assertion(Bytes == [97, 98, 99]),
			assertion(Trailers == [x_test-done]).

		test(open_ai_client_file_download_close_delimited, deterministic) :-
			^^file_path('open_ai_download.bin', File),
			Wire = 'HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\n\r\nabc',
			download_from_wire(Wire, File, Outcome),
			assertion(Outcome = response(_)),
			Outcome = response(Response),
			body(Response, Content),
			once(http_core::property(Response, body_framing(Framing))),
			reader::file_to_bytes(File, Bytes),
			assertion(Content == content('text/plain', file(File, 0, 3))),
			assertion(Bytes == [97, 98, 99]),
			assertion(Framing == close_delimited).

		test(open_ai_client_file_download_http_error, deterministic) :-
			^^file_path('open_ai_download.bin', File),
			setup_call_cleanup(open(File, write, Output, [type(binary)]), put_byte(Output, 42), close(Output)),
			Wire = 'HTTP/1.1 404 Not Found\r\nContent-Type: application/json\r\nContent-Length: 21\r\n\r\n{"error":"not found"}',
			download_from_wire(Wire, File, Outcome),
			assertion(Outcome = response(_)),
			Outcome = response(Response),
			status(Response, Status),
			body(Response, Content),
			reader::file_to_bytes(File, Bytes),
			assertion(Status == status(404, 'Not Found')),
			assertion(Content == content('application/json', json({error-'not found'}))),
			assertion(Bytes == [42]).

		test(open_ai_client_file_download_truncated, deterministic) :-
			^^file_path('open_ai_download.bin', File),
			setup_call_cleanup(open(File, write, Output, [type(binary)]), put_byte(Output, 42), close(Output)),
			Wire = 'HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nabc',
			download_from_wire(Wire, File, Outcome),
			reader::file_to_bytes(File, Bytes),
			assertion(Outcome = error(domain_error(http_response_stream, unexpected_end_of_file), _)),
			assertion(Bytes == [42]).

		test(open_ai_client_stream_chunked, deterministic) :-
			setup_call_cleanup(
				socket::server_open('127.0.0.1', Port, Socket, []),
				(	threaded_once(serve_chunked_events(Socket, Port, Request), Tag),
					local_base_url(Port, BaseURL),
					Body = content('application/json', json({stream- @true})),
					setup_call_cleanup(
						open_ai_client::open_stream(createResponse, [], Body, SSE, [base_url(BaseURL), api_key('test-key')]),
						(	setup_call_cleanup(true, http_sse::receive(SSE, First), threaded_notify(next_open_ai_chunk(Port))),
							http_sse::receive(SSE, Second),
							http_sse::receive(SSE, End)
						),
						catch(http_sse::close(SSE), _, true)
					),
					threaded_exit(serve_chunked_events(Socket, Port, Request), Tag)
				),
				socket::server_close(Socket)
			),
			http_core::method(Request, Method),
			http_core::target(Request, Target),
			body(Request, RequestBody),
			once(header(Request, authorization, Authorization)),
			assertion(Method == post),
			assertion(Target == origin('/responses')),
			assertion(RequestBody == Body),
			assertion(Authorization == 'Bearer test-key'),
			assertion(First == event(message, first, none)),
			assertion(Second == event(message, second, none)),
			assertion(End == end_of_file).

		test(open_ai_server_sse_delivers_events_incrementally, deterministic) :-
			Result = event_stream(open_ai_test_event_source, first(Port)),
			Server = open_ai_server(open_ai_response_test_backend(Result)),
			setup_call_cleanup(
				http_socket_transport::open_listener('127.0.0.1', Port, Listener, []),
				(	threaded_once(http_socket_transport::serve_once(Listener, Server, _), Tag),
					local_base_url(Port, BaseURL),
					Body = content('application/json', json({stream- @true})),
					setup_call_cleanup(
						open_ai_client::open_stream(createResponse, [], Body, SSE, [base_url(BaseURL), api_key('test-key')]),
						(	setup_call_cleanup(true, http_sse::receive(SSE, First), open_ai_test_event_source::allow_next(Port)),
							http_sse::receive(SSE, Second),
							http_sse::receive(SSE, Completed),
							http_sse::receive(SSE, End)
						),
						catch(http_sse::close(SSE), _, true)
					),
					threaded_exit(http_socket_transport::serve_once(Listener, Server, _), Tag)
				),
				http_socket_transport::close_listener(Listener)
			),
			assertion(First == event('response.output_text.delta', first, none)),
			assertion(Second == event('response.output_text.delta', second, none)),
			assertion(Completed == event('response.completed', '{}', none)),
			assertion(End == end_of_file).

		test(open_ai_client_stream_fixed_length, deterministic) :-
			setup_call_cleanup(
				socket::server_open('127.0.0.1', Port, Socket, []),
				(	threaded_once(serve_fixed_events(Socket, Port), Tag),
					local_base_url(Port, BaseURL),
					setup_call_cleanup(
						open_ai_client::open_stream(getResponse, [response_id-test], empty, SSE, [base_url(BaseURL), query([stream-true])]),
						(	http_sse::receive(SSE, Event),
							http_sse::receive(SSE, End)
						),
						(	threaded_notify(close_open_ai_stream(Port)),
							catch(http_sse::close(SSE), _, true)
						)
					),
					threaded_exit(serve_fixed_events(Socket, Port), Tag)
				),
				socket::server_close(Socket)
			),
			assertion(Event == event(message, fixed, none)),
			assertion(End == end_of_file).

		test(open_ai_client_stream_fixed_error, deterministic) :-
			Error = '{"error":{"code":"insufficient_quota"}}',
			atom_length(Error, Length),
			atomic_list_concat([
				'HTTP/1.1 429 Too Many Requests\r\nContent-Type: application/json\r\nRetry-After: 5\r\nContent-Length: ',
				Length, '\r\n\r\n', Error
			], Wire),
			rejected_stream_response(Wire, Response),
			status(Response, Status),
			once(header(Response, retry_after, RetryAfter)),
			once(header(Response, content_length, ContentLength)),
			body(Response, Content),
			assertion(Status == status(429, 'Too Many Requests')),
			assertion(RetryAfter == '5'),
			assertion(ContentLength == Length),
			assertion(Content == content('application/json', json({error-{code-insufficient_quota}}))).

		test(open_ai_client_stream_chunked_error, deterministic) :-
			Wire = 'HTTP/1.1 503 Service Unavailable\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nretry\r\n6\r\n later\r\n0\r\nx-test: done\r\n\r\n',
			rejected_stream_response(Wire, Response),
			status(Response, Status),
			body(Response, Content),
			once(http_core::property(Response, trailers(Trailers))),
			assertion(Status == status(503, 'Service Unavailable')),
			assertion(Content == content('text/plain', text('retry later'))),
			assertion(Trailers == [x_test-done]).

		test(open_ai_client_stream_close_delimited_error, deterministic) :-
			Wire = 'HTTP/1.0 400 Bad Request\r\nContent-Type: text/plain\r\n\r\ninvalid request',
			rejected_stream_response(Wire, Response),
			status(Response, Status),
			body(Response, Content),
			once(http_core::property(Response, body_framing(Framing))),
			assertion(Status == status(400, 'Bad Request')),
			assertion(Content == content('text/plain', text('invalid request'))),
			assertion(Framing == close_delimited).

		rejected_stream_response(Wire, Response) :-
			setup_call_cleanup(
				socket::server_open('127.0.0.1', Port, Socket, []),
				(	threaded_once(serve_wire_response(Socket, Wire), Tag),
					local_base_url(Port, BaseURL),
					catch(
						(	open_ai_client::open_stream(createResponse, [], content('application/json', json({stream- @true})), SSE, [base_url(BaseURL)]),
							http_sse::close(SSE)
						),
						error(domain_error(http_client_sse_response, Response), _),
						true
					),
					threaded_exit(serve_wire_response(Socket, Wire), Tag)
				),
				socket::server_close(Socket)
			),
			assertion(nonvar(Response)).

		serve_wire_response(Socket, Wire) :-
			setup_call_cleanup(
				socket::server_accept(Socket, Input, Output, _),
				(	http_server_core::read_request(Input, _),
					write_test_response(Output, Wire)
				),
				socket::close(Input, Output)
			).

		serve_reused_connection(Socket) :-
			setup_call_cleanup(
				socket::server_accept(Socket, Input, Output, _),
				(	serve_test_exchange(Input, Output),
					serve_test_exchange(Input, Output)
				),
				socket::close(Input, Output)
			).

		serve_test_exchange(Input, Output) :-
			http_server_core::read_request(Input, Request),
			open_ai_client_test_handler::handle(Request, Response),
			http_server_core::write_response(Output, Response).

		write_upload_fill(0, _) :-
			!.
		write_upload_fill(Count, Output) :-
			put_byte(Output, 65),
			Next is Count - 1,
			write_upload_fill(Next, Output).

		receive_file_upload(Socket, Fields, Files) :-
			setup_call_cleanup(
				socket::server_accept(Socket, Input, Output, _),
				(	http_server_core::read_request(Input, Request),
					body(Request, Content),
					http_multipart::fields(Content, Fields),
					http_multipart::files(Content, Files),
					write_test_response(Output, 'HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n')
				),
				socket::close(Input, Output)
			).

		serve_file_and_json(Socket) :-
			setup_call_cleanup(
				socket::server_accept(Socket, Input, Output, _),
				(	http_server_core::read_request(Input, _),
					write_test_response(Output, 'HTTP/1.1 200 OK\r\nContent-Type: application/octet-stream\r\nContent-Length: 3\r\n\r\nabc'),
					serve_test_exchange(Input, Output)
				),
				socket::close(Input, Output)
			).

		download_from_wire(Wire, File, Outcome) :-
			setup_call_cleanup(
				socket::server_open('127.0.0.1', Port, Socket, []),
				(	threaded_once(serve_wire_response(Socket, Wire), Tag),
					local_base_url(Port, BaseURL),
					catch(
						(	open_ai_client::request(downloadFile, [file_id-test], empty, Response, [base_url(BaseURL), response_file(File)]),
							Outcome = response(Response)
						),
						Error,
						Outcome = Error
					),
					threaded_exit(serve_wire_response(Socket, Wire), Tag)
				),
				socket::server_close(Socket)
			).

		serve_chunked_events(Socket, Port, Request) :-
			setup_call_cleanup(
				socket::server_accept(Socket, Input, Output, _),
				(	http_server_core::read_request(Input, Request),
					write_test_response(Output, 'HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n5\r\ndata:\r\n16\r\n first\n\n'),
					threaded_wait(next_open_ai_chunk(Port)),
					write_test_response(Output, 'data: second\n\n\r\n0\r\n\r\n')
				),
				socket::close(Input, Output)
			).

		serve_fixed_events(Socket, Port) :-
			setup_call_cleanup(
				socket::server_accept(Socket, Input, Output, _),
				(	http_server_core::read_request(Input, _),
					write_test_response(Output, 'HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nContent-Length: 13\r\n\r\ndata: fixed\n\n'),
					threaded_wait(close_open_ai_stream(Port))
				),
				socket::close(Input, Output)
			).

		write_test_response(Output, Message) :-
			atom_codes(Message, Bytes),
			forall(list::member(Byte, Bytes), put_byte(Output, Byte)),
			flush_output(Output).

		open_client_test_listener(Port, Listener) :-
			http_process_transport::open_listener('127.0.0.1', Port, Listener, []).

		serve_client_test_once(Listener) :-
			catch(http_process_transport::serve_once(Listener, open_ai_client_test_handler, _ClientInfo), _, true).

		local_base_url(Port, URL) :-
			atomic_list_concat(['http://127.0.0.1:', Port], URL).

	:- endif.

	assert_current_document_paths(Document) :-
		^^json_object_pairs(Document, DocumentPairs),
		memberchk(paths-PathsObject, DocumentPairs),
		^^json_object_pairs(PathsObject, Paths),
		findall(Path, (member(Path-_, Paths), retired_catalog_path(Path)), RetiredPaths),
		assertion(RetiredPaths == []),
		assertion(memberchk('/responses'-_, Paths)),
		assertion(memberchk('/chatkit/threads'-_, Paths)).

	assert_document_query_parameters(Document) :-
		document_query_parameters(Document, '/responses/{response_id}', get, ResponseParameters),
		assertion(ResponseParameters == [
			include-{type-array, items-{'$ref'-'#/components/schemas/IncludeEnum'}},
			stream-{type-boolean},
			starting_after-{type-integer},
			include_obfuscation-{type-boolean}
		]),
		document_query_parameters(Document, '/files', get, FileParameters),
		assertion(FileParameters == [
			purpose-{type-string},
			limit-{type-integer, default-10000},
			order-{type-string, default-desc, enum-[asc, desc]},
			after-{type-string}
		]),
		document_query_parameters(Document, '/chat/completions', get, ChatParameters),
		assertion(memberchk(metadata-{'$ref'-'#/components/schemas/Metadata'}, ChatParameters)).

	document_query_parameters(Document, Path, Method, QueryParameters) :-
		^^json_object_pairs(Document, DocumentPairs),
		memberchk(paths-PathsObject, DocumentPairs),
		^^json_object_pairs(PathsObject, Paths),
		memberchk(Path-PathItem, Paths),
		^^json_object_pairs(PathItem, Methods),
		memberchk(Method-Operation, Methods),
		^^json_object_pairs(Operation, OperationPairs),
		memberchk(parameters-Parameters, OperationPairs),
		findall(
			Name-Schema,
			(	member(Parameter, Parameters),
				^^json_object_pairs(Parameter, Pairs),
				memberchk(in-query, Pairs),
				memberchk(name-Name, Pairs),
				memberchk(required- @false, Pairs),
				memberchk(schema-Schema, Pairs)
			),
			QueryParameters
		).

	retired_catalog_tag('Assistants').
	retired_catalog_tag('Evals').
	retired_catalog_tag('Videos').

	retired_catalog_path(Path) :-
		member(Root, ['/assistants', '/threads', '/evals', '/videos']),
		atom_concat(Root, Suffix, Path),
		(	Suffix == '' ->
			true
		;	sub_atom(Suffix, 0, 1, _, '/')
		).

:- end_object.
