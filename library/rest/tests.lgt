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
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Unit tests for the "rest" library.'
	]).

	:- uses(http_core, [
		body/2, header/3, status/2
	]).

	:- uses(lgtunit, [
		assertion/1
	]).

	cover(rest).

	test(rest_rejects_and_closes_invalid_deferred_results, deterministic, [cleanup(catch(close(rest_invalid_stream_source), _, true))]) :-
		reject_deferred_result(raw),
		reject_deferred_result(wrapped).

	test(rest_closes_invalid_deferred_result_thrown_by_action, deterministic, [cleanup(catch(close(rest_invalid_stream_source), _, true))]) :-
		^^file_path('tests.lgt', File),
		Request = request(get, origin('/invalid-stream'), http(1, 1), [], empty, []),
		rest_invalid_stream_result_application(File, thrown)::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		assertion(\+ stream_property(_, alias(rest_invalid_stream_source))).

	test(rest_handle_2_01, deterministic) :-
		Request = request(get, origin('/items/42'), http(1, 1), [], empty, []),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({id-'42', name-'Widget'}))).

	test(rest_handle_2_02, deterministic) :-
		Request = request(post, origin('/items'), http(1, 1), [], content('application/json', json({title-'Guide'})), []),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(201, 'Created')),
		once(header(Response, location, Location)),
		assertion(Location == '/items/100'),
		body(Response, Content),
		assertion(Content == content('application/json', json({id-'100', title-'Guide'}))).

	test(rest_handle_2_03, deterministic) :-
		Request = request(get, origin('/search', 'name=Ada'), http(1, 1), [], empty, [query_pairs([name-'Ada'])]),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({query-'Ada'}))).

	test(rest_handle_2_04, deterministic) :-
		Request = request(get, origin('/missing'), http(1, 1), [], empty, []),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(404, 'Not Found')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:not-found', title-'Not Found', detail-'Item not found', status-404}))).

	test(rest_handle_2_05, deterministic) :-
		Request = request(delete, origin('/items/42'), http(1, 1), [], empty, []),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(204, 'No Content')),
		body(Response, Content),
		assertion(Content == empty).

	test(rest_handle_2_06, deterministic) :-
		Request = request(post, origin('/items/conflict'), http(1, 1), [], empty, []),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(409, 'Conflict')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:conflict', title-'Conflict', detail-'Item already exists', status-409}))).

	test(rest_handle_2_07, deterministic) :-
		Request = request(get, origin('/broken'), http(1, 1), [], empty, []),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'about:blank', title-'Internal Server Error', detail-'REST action failed.', status-500}))).

	test(rest_helper_3_01, deterministic) :-
		Request = request(post, origin('/helpers'), http(1, 1), [accept-'text/plain'], content('application/json', json({name-'Ada'})), []),
		once(sample_rest_application::request_header(Request, accept, Accept)),
		assertion(Accept == 'text/plain'),
		sample_rest_application::request_body(Request, Body),
		assertion(Body == content('application/json', json({name-'Ada'}))).

	test(rest_helper_2_01, deterministic) :-
		Request = request(post, origin('/helpers/form'), http(1, 1), [], content('application/x-www-form-urlencoded', form([name-'Ada', city-'Porto'])), []),
		sample_rest_application::form_body(Request, Form),
		assertion(Form == [name-'Ada', city-'Porto']).

	test(rest_helper_2_02, deterministic) :-
		Request = request(post, origin('/helpers/text'), http(1, 1), [], content('text/plain', text('hello')), []),
		sample_rest_application::text_body(Request, Text),
		assertion(Text == 'hello').

	test(rest_helper_2_03, deterministic) :-
		Request = request(post, origin('/helpers/binary'), http(1, 1), [], content('application/octet-stream', binary([1, 2, 3])), []),
		sample_rest_application::binary_body(Request, Bytes),
		assertion(Bytes == [1, 2, 3]).

	test(rest_helper_2_04, deterministic) :-
		Request = request(get, origin('/search', 'name=Ada&name=Grace'), http(1, 1), [], empty, [query_pairs([name-'Ada', name-'Grace'])]),
		sample_rest_application::query_parameter(Request, name, Name),
		assertion(Name == 'Ada').

	test(rest_query_parameter_3_01, fail) :-
		Request = request(get, origin('/search', 'name=Ada&name=Grace'), http(1, 1), [], empty, [query_pairs([name-'Ada', name-'Grace'])]),
		sample_rest_application::query_parameter(Request, name, 'Grace').

	test(rest_path_parameter_3_01, deterministic) :-
		Request = request(get, origin('/pairs/first/second'), http(1, 1), [], empty, [path_params([id-first, id-second])]),
		sample_rest_application::path_parameter(Request, id, Value),
		assertion(Value == first),
		assertion(\+ sample_rest_application::path_parameter(Request, id, second)).

	test(rest_json_body_shape_2_01, deterministic) :-
		Request = request(post, origin('/helpers/object'), http(1, 1), [], content('application/json', json({name-'Ada'})), []),
		sample_rest_application::json_object_body(Request, JSONObject),
		assertion(JSONObject == {name-'Ada'}).

	test(rest_json_body_shape_2_02, deterministic) :-
		Request = request(post, origin('/helpers/array'), http(1, 1), [], content('application/json', json(['Ada', 'Grace'])), []),
		sample_rest_application::json_array_body(Request, JSONArray),
		assertion(JSONArray == ['Ada', 'Grace']).

	test(rest_json_body_shape_2_03, deterministic) :-
		Request = request(post, origin('/helpers/object'), http(1, 1), [], content('application/json', json(json([chars([n,a,m,e])='Ada', ':'(codes([120]), 1)]))), []),
		sample_rest_application::json_object_body(Request, JSONObject),
		assertion(JSONObject == json([chars([n,a,m,e])='Ada', ':'(codes([120]), 1)])).

	test(rest_json_body_shape_2_04, ball(problem(400, 'urn:logtalk:invalid-request-body', 'Bad Request', 'Expected JSON object request body.'))) :-
		Request = request(post, origin('/helpers/object'), http(1, 1), [], content('application/json', json(json([name-'Ada'| _Tail]))), []),
		sample_rest_application::json_object_body(Request, _JSONObject).

	test(rest_json_body_shape_2_05, ball(problem(400, 'urn:logtalk:invalid-request-body', 'Bad Request', 'Expected JSON object request body.'))) :-
		Request = request(post, origin('/helpers/object'), http(1, 1), [], content('application/json', json({123-'Ada'})), []),
		sample_rest_application::json_object_body(Request, _JSONObject).

	test(rest_json_body_shape_2_06, ball(problem(400, 'urn:logtalk:invalid-request-body', 'Bad Request', 'Expected JSON array request body.'))) :-
		Request = request(post, origin('/helpers/array'), http(1, 1), [], content('application/json', json([1| _Tail])), []),
		sample_rest_application::json_array_body(Request, [1]).

	test(rest_json_body_shape_2_07, deterministic) :-
		Request = request(post, origin('/helpers/object'), http(1, 1), [], content('application/json', json(JSON)), [open_api_probe(true)]),
		sample_rest_application::json_object_body(Request, {name-Name}),
		assertion(JSON == {name-Name}).

	test(rest_json_body_shape_handle_2_01, deterministic) :-
		Request = request(post, origin('/json/object'), http(1, 1), [], content('application/json', json({name-'Ada'})), []),
		json_body_shapes_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({name-'Ada'}))).

	test(rest_json_body_shape_handle_2_02, deterministic) :-
		Request = request(post, origin('/json/array'), http(1, 1), [], content('application/json', json([1, 2, 3])), []),
		json_body_shapes_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json([1, 2, 3]))).

	test(rest_json_body_shape_handle_2_03, deterministic) :-
		Request = request(post, origin('/json/object'), http(1, 1), [], content('application/json', json([name-'Ada'])), []),
		json_body_shapes_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:invalid-request-body', title-'Bad Request', detail-'Expected JSON object request body.', status-400}))).

	test(rest_json_body_shape_handle_2_04, deterministic) :-
		Request = request(post, origin('/json/array'), http(1, 1), [], content('application/json', json({name-'Ada'})), []),
		json_body_shapes_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:invalid-request-body', title-'Bad Request', detail-'Expected JSON array request body.', status-400}))).

	test(rest_json_body_shape_handle_2_05, deterministic) :-
		Request = request(post, origin('/json/object'), http(1, 1), [], content('application/json', json({garbage})), []),
		json_body_shapes_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:invalid-request-body', title-'Bad Request', detail-'Expected JSON object request body.', status-400}))).

	test(rest_json_body_shape_handle_2_06, deterministic) :-
		Request = request(post, origin('/json/array'), http(1, 1), [], content('application/json', json([1| Tail])), []),
		json_body_shapes_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:invalid-request-body', title-'Bad Request', detail-'Expected JSON array request body.', status-400}))),
		assertion(var(Tail)).

	test(rest_handle_2_08, deterministic) :-
		Request = request(get, origin('/variants/wrapped'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({wrapped- @true}))).

	test(rest_handle_2_09, deterministic) :-
		Request = request(get, origin('/variants/accepted'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(202, 'Accepted')),
		body(Response, Content),
		assertion(Content == content('application/json', json({accepted- @true}))).

	test(rest_handle_2_10, deterministic) :-
		Request = request(get, origin('/variants/unauthorized'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(401, 'Unauthorized')),
		once(header(Response, x_auth_required, AuthorizationRequired)),
		assertion(AuthorizationRequired == yes),
		body(Response, Content),
		assertion(Content == content('application/json', json({error-unauthorized}))).

	test(rest_handle_2_11, error(domain_error(rest_result, unexpected_result))) :-
		Request = request(get, origin('/variants/invalid'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, _Response).

	test(rest_unset_result_2_01, error(domain_error(rest_result, _))) :-
		Request = request(get, origin('/variants/unset'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, _Response).

	test(rest_handle_2_12, deterministic) :-
		Request = request(get, origin('/variants/unprocessable'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(422, 'Unprocessable Content')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:unprocessable', title-'Unprocessable Content', detail-'Payload rejected', status-422}))).

	test(rest_handle_2_13, deterministic) :-
		Request = request(get, origin('/variants/error'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'about:blank', title-'Internal Server Error', detail-'Unhandled REST action error.', status-500}))).

	test(rest_action_hook_2_01, deterministic) :-
		Request = request(get, origin('/hooks/failure'), http(1, 1), [], empty, []),
		action_error_hooks_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(409, 'Conflict')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:action-failed', title-'Conflict', detail-'Custom REST action failure.', status-409}))).

	test(rest_action_hook_2_02, deterministic) :-
		Request = request(get, origin('/hooks/error'), http(1, 1), [], empty, []),
		action_error_hooks_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(422, 'Unprocessable Content')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:action-error', title-'Unprocessable Content', detail-'Custom REST action error.', status-422}))).

	test(rest_handle_2_14, deterministic) :-
		Request = request(get, origin('/vendor/items/42'), http(1, 1), [accept-'application/vnd.example+json'], empty, []),
		vendor_media_type_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/vnd.example+json', json({id-'42', format-vendor}))).

	test(rest_handle_2_15, deterministic) :-
		Request = request(post, origin('/vendor/items'), http(1, 1), [accept-'application/vnd.example+json'], content('application/json', json({title-'Guide'})), []),
		vendor_media_type_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(201, 'Created')),
		once(header(Response, location, Location)),
		assertion(Location == '/vendor/items/100'),
		body(Response, Content),
		assertion(Content == content('application/vnd.example+json', json({id-'100', title-'Guide'}))).

	test(rest_handle_2_16, deterministic) :-
		Request = request(get, origin('/vendor/items/accepted'), http(1, 1), [accept-'application/vnd.example+json'], empty, []),
		vendor_media_type_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(202, 'Accepted')),
		body(Response, Content),
		assertion(Content == content('application/vnd.example+json', json({accepted- @true}))).

	test(rest_handle_2_17, deterministic) :-
		Request = request(get, origin('/vendor/items/missing'), http(1, 1), [accept-'application/vnd.example+json'], empty, []),
		vendor_media_type_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(404, 'Not Found')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:vendor-missing', title-'Not Found', detail-'Vendor item not found', status-404}))).

	test(rest_handle_2_18, error(domain_error(rest_endpoint_id, duplicate(duplicate_item)))) :-
		Request = request(get, origin('/duplicates/two'), http(1, 1), [], empty, []),
		duplicate_endpoint_id_rest_application::handle(Request, _Response).

	test(rest_handle_2_19, deterministic) :-
		Request = request(post, origin('/items'), http(1, 1), [], empty, []),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:invalid-request-body', title-'Bad Request', detail-'Expected JSON request body.', status-400}))).

	test(rest_handle_2_20, deterministic) :-
		Request = request(post, origin('/items'), http(1, 1), [], content('text/plain', text('Guide')), []),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:invalid-request-body', title-'Bad Request', detail-'Expected JSON request body.', status-400}))).

	test(rest_handle_2_21, deterministic) :-
		Request = request(get, origin('/implicit/items/42'), http(1, 1), [], empty, [response_media_type('application/vnd.stale+json')]),
		sample_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({id-'42', format-default}))).

	test(rest_handle_2_22, deterministic) :-
		Request = request(get, origin('/mixed/items/42'), http(1, 1), [accept-'text/plain'], empty, []),
		mixed_media_type_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({id-'42', format-mixed}))).

	test(rest_handle_2_23, deterministic) :-
		Request = request(get, origin('/variants/thrown/ok'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({thrown- @true}))).

	test(rest_handle_2_24, deterministic) :-
		Request = request(post, origin('/variants/thrown/created'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(201, 'Created')),
		once(header(Response, location, Location)),
		assertion(Location == '/variants/thrown/created/100'),
		body(Response, Content),
		assertion(Content == content('application/json', json({id-'100', created- @true}))).

	test(rest_handle_2_25, deterministic) :-
		Request = request(delete, origin('/variants/thrown/no-content'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(204, 'No Content')),
		body(Response, Content),
		assertion(Content == empty).

	test(rest_handle_2_26, deterministic) :-
		Request = request(get, origin('/variants/thrown/headers'), http(1, 1), [], empty, []),
		result_variants_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(202, 'Accepted')),
		once(header(Response, x_thrown, Thrown)),
		assertion(Thrown == yes),
		body(Response, Content),
		assertion(Content == content('application/json', json({accepted- @true}))).

	test(rest_route_metadata_2_01, deterministic(Metadata == [summary('Show item'), tags([items])])) :-
		sample_rest_application::route_metadata_descriptor(show_item, Metadata).

	test(rest_route_metadata_2_02, error(domain_error(rest_endpoint_id, duplicate(duplicate_item)))) :-
		duplicate_endpoint_id_rest_application::route_metadata_descriptor(duplicate_item, _Metadata).

	test(rest_route_produces_2_01, deterministic(MediaTypes == ['application/json'])) :-
		sample_rest_application::route_produces_descriptor(show_item, MediaTypes).

	test(rest_route_produces_2_02, error(domain_error(rest_endpoint_id, duplicate(duplicate_item)))) :-
		duplicate_endpoint_id_rest_application::route_produces_descriptor(duplicate_item, _MediaTypes).

	test(rest_route_4_01, error(domain_error(rest_endpoint_id, duplicate(duplicate_item)))) :-
		duplicate_endpoint_id_rest_application::route_descriptor(_Id, _Method, _Path, _Handler).

	test(rest_route_4_02, error(domain_error(rest_endpoint_id, duplicate(duplicate_item)))) :-
		duplicate_endpoint_id_rest_application::route_descriptor(duplicate_item, get, '/duplicates/one', _Handler).

	test(rest_endpoint_lookup_scans_01, deterministic) :-
		counted_endpoint_rest_application::take_catalog_scans(_),
		Request = request(get, origin('/catalog/first'), http(1, 1), [], empty, []),
		counted_endpoint_rest_application::handle(Request, Response),
		counted_endpoint_rest_application::take_catalog_scans(Scans),
		assertion(Scans == 1),
		status(Response, Status),
		assertion(Status == status(200, 'OK')).

	test(rest_endpoint_lookup_scans_02, deterministic) :-
		counted_endpoint_rest_application::take_catalog_scans(_),
		counted_endpoint_rest_application::operations(Operations),
		counted_endpoint_rest_application::take_catalog_scans(Scans),
		assertion(Scans == 1),
		assertion(subsumes_term([operation(first, _, _, _, _, _, _, _), operation(second, _, _, _, _, _, _, _)], Operations)).

	test(rest_indexed_endpoint_requests, deterministic) :-
		indexed_endpoint_rest_application::take_catalog_scans(_),
		forall(
			list::member(Method-Path, [get-'/catalog/first', get-'/catalog/second', head-'/catalog/first']),
			(	Request = request(Method, origin(Path), http(1, 1), [], empty, []),
				indexed_endpoint_rest_application::handle(Request, Response),
				status(Response, Status),
				assertion(Status == status(200, 'OK'))
			)
		),
		indexed_endpoint_rest_application::take_catalog_scans(Scans),
		assertion(Scans == 0).

	test(rest_indexed_endpoint_method_discovery, deterministic) :-
		indexed_endpoint_rest_application::take_catalog_scans(_),
		Options = request(options, origin('/catalog/second'), http(1, 1), [], empty, []),
		indexed_endpoint_rest_application::handle(Options, OptionsResponse),
		status(OptionsResponse, OptionsStatus),
		assertion(OptionsStatus == status(200, 'OK')),
		once(header(OptionsResponse, allow, Allowed)),
		assertion(Allowed == 'GET, HEAD, OPTIONS'),
		Post = request(post, origin('/catalog/second'), http(1, 1), [], empty, []),
		indexed_endpoint_rest_application::handle(Post, PostResponse),
		status(PostResponse, PostStatus),
		assertion(PostStatus == status(405, 'Method Not Allowed')),
		Missing = request(get, origin('/catalog/missing'), http(1, 1), [], empty, []),
		indexed_endpoint_rest_application::handle(Missing, MissingResponse),
		status(MissingResponse, MissingStatus),
		assertion(MissingStatus == status(404, 'Not Found')),
		indexed_endpoint_rest_application::take_catalog_scans(Scans),
		assertion(Scans == 0).

	test(rest_digest_auth_2_01, deterministic(Metadata == [digest_auth([])])) :-
		digest_auth_rest_application::route_metadata_descriptor(show_secret, Metadata).

	test(rest_digest_auth_2_02, deterministic) :-
		Request = request(get, origin('/secret'), http(1, 1), [], empty, []),
		digest_auth_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(401, 'Unauthorized')),
		http_digest::challenge(Response, Challenge),
		assertion((
			Challenge = digest_challenge(Fields),
			list::memberchk(realm(Realm), Fields),
			Realm == 'test-realm'
		)).

	test(rest_digest_auth_2_03, deterministic) :-
		authorized_digest_rest_request('/secret', Request),
		digest_auth_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({user-'Mufasa'}))),
		http_digest::authentication_info(Response, AuthenticationInfo),
		assertion((
			AuthenticationInfo = digest_authentication_info(Fields),
			list::memberchk(nextnonce(NextNonce), Fields),
			NextNonce == 'next-nonce'
		)).

	test(rest_open_api_duplicate_endpoint_id_2_01, error(domain_error(rest_endpoint_id, duplicate(duplicate_item)))) :-
		open_api::operation(duplicate_endpoint_id_rest_application, duplicate_item, _Operation).

	test(rest_json_response_4_01, deterministic) :-
		Request = request(get, origin('/helpers/statuses'), http(1, 1), [], empty, []),
		sample_rest_application::json_response(Request, 403, {error-forbidden}, Response403),
		status(Response403, Status403),
		assertion(Status403 == status(403, 'Forbidden')),
		sample_rest_application::json_response(Request, 405, {error-method_not_allowed}, Response405),
		status(Response405, Status405),
		assertion(Status405 == status(405, 'Method Not Allowed')),
		sample_rest_application::json_response(Request, 406, {error-not_acceptable}, Response406),
		status(Response406, Status406),
		assertion(Status406 == status(406, 'Not Acceptable')).

	test(rest_json_response_4_02, error(instantiation_error)) :-
		Request = request(get, origin('/helpers/statuses'), http(1, 1), [], empty, []),
		sample_rest_application::json_response(Request, _Status, {error-missing_status}, _Response).

	test(rest_json_response_4_03, error(instantiation_error)) :-
		Request = request(get, origin('/helpers/statuses'), http(1, 1), [], empty, []),
		sample_rest_application::json_response(Request, status(_Code, 'Accepted'), {error-partial_status}, _Response).

	test(rest_json_response_4_04, error(domain_error(http_status, status(99, 'Invalid')))) :-
		Request = request(get, origin('/helpers/statuses'), http(1, 1), [], empty, []),
		sample_rest_application::json_response(Request, status(99, 'Invalid'), {error-invalid_status_code}, _Response).

	test(rest_json_response_4_05, error(domain_error(http_status, status(200, invalid_reason(detail))))) :-
		Request = request(get, origin('/helpers/statuses'), http(1, 1), [], empty, []),
		sample_rest_application::json_response(Request, status(200, invalid_reason(detail)), {error-invalid_status_reason}, _Response).

	test(rest_json_response_4_06, deterministic) :-
		Request = request(get, origin('/helpers/statuses'), http(1, 1), [], empty, [response_media_type('text/json')]),
		sample_rest_application::json_response(Request, 200, {ok- @true}, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('text/json', json({ok- @true}))).

	test(rest_json_response_5_01, deterministic) :-
		Request = request(get, origin('/helpers/statuses'), http(1, 1), [], empty, [response_media_type('text/plain')]),
		sample_rest_application::json_response(Request, 202, [x_test-yes], {accepted- @true}, Response),
		status(Response, Status),
		assertion(Status == status(202, 'Accepted')),
		once(header(Response, x_test, TestHeader)),
		assertion(TestHeader == yes),
		body(Response, Content),
		assertion(Content == content('application/json', json({accepted- @true}))).

	test(rest_open_api_validation_2_01, deterministic) :-
		Request = request(post, origin('/contract/items'), http(1, 1), [], content('application/json', json({name-'Guide'})), []),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(422, 'Unprocessable Content')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:invalid-request-body', title-'Unprocessable Content', detail-'Request body does not conform to the OpenAPI contract.', status-422}))).

	test(rest_open_api_validation_2_02, deterministic) :-
		Request = request(post, origin('/contract/items'), http(1, 1), [], content('application/json', json({title-'Guide'})), []),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(201, 'Created')),
		once(header(Response, location, Location)),
		assertion(Location == '/contract/items/100'),
		body(Response, Content),
		assertion(Content == content('application/json', json({id-'100', title-'Guide'}))).

	test(rest_open_api_validation_2_03, deterministic) :-
		Request = request(get, origin('/contract/items/42'), http(1, 1), [], empty, []),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:invalid-response', title-'Invalid Response', detail-'Response does not conform to the OpenAPI contract.', status-500}))).

	test(rest_open_api_validation_2_04, deterministic) :-
		Request = request(post, origin('/validation-exception/request'), http(1, 1), [], content('application/json', json({name-'Guide'})), []),
		invalid_request_validation_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:request-validation-error', title-'OpenAPI Validation Error', detail-'OpenAPI request contract validation failed.', status-500}))).

	test(rest_open_api_validation_2_05, deterministic) :-
		Request = request(get, origin('/validation-exception/response/42'), http(1, 1), [], empty, []),
		invalid_response_validation_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(500, 'Internal Server Error')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:response-validation-error', title-'OpenAPI Validation Error', detail-'OpenAPI response contract validation failed.', status-500}))).

	test(rest_open_api_validation_2_06, deterministic) :-
		Request = request(post, origin('/contract/items'), http(1, 1), [], content('application/json', json({name-'Guide'})), [open_api_probe(true)]),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(422, 'Unprocessable Content')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:invalid-request-body', title-'Unprocessable Content', detail-'Request body does not conform to the OpenAPI contract.', status-422}))).

	test(rest_open_api_validation_2_07, deterministic) :-
		Request = request(post, origin('/contract/items'), http(1, 1), [], content('text/plain', text('Guide')), []),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(415, 'Unsupported Media Type')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:unsupported-request-media-type', title-'Unsupported Media Type', detail-'Request media type is not supported by the OpenAPI contract.', status-415}))).

	test(rest_open_api_validation_2_08, deterministic) :-
		Request = request(post, origin('/contract/items'), http(1, 1), [], empty, []),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:invalid-request', title-'Invalid Request', detail-'Request does not conform to the OpenAPI contract.', status-400}))).

	test(rest_open_api_validation_2_09, deterministic) :-
		Request = request(get, origin('/contract/items/42'), http(1, 1), [], content('application/json', json({title-'Guide'})), []),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')),
		body(Response, Content),
		assertion(Content == content('application/problem+json', json({type-'urn:logtalk:open-api:invalid-request', title-'Invalid Request', detail-'Request does not conform to the OpenAPI contract.', status-400}))).

	test(rest_open_api_validation_2_10, deterministic) :-
		Request = request(head, origin('/contract/method/42', 'name=Ada'), http(1, 1), [], empty, [query_pairs([name-'Ada'])]),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({method-head, route-get_contract_method}))).

	test(rest_open_api_validation_2_11, deterministic) :-
		Request = request(head, origin('/contract/method/42'), http(1, 1), [], empty, []),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(400, 'Bad Request')).

	test(rest_open_api_validation_2_12, deterministic) :-
		Request = request(head, origin('/contract/method/exact'), http(1, 1), [], empty, []),
		validated_rest_application::handle(Request, Response),
		status(Response, Status),
		assertion(Status == status(200, 'OK')),
		body(Response, Content),
		assertion(Content == content('application/json', json({method-head, route-head_contract_method}))).

	test(rest_open_api_validation_action_calls_01, deterministic) :-
		validation_action_log_rest_application::take_action_calls(_),
		Request = request(get, origin('/validation-log/show'), http(1, 1), [], empty, []),
		validation_action_log_rest_application::handle(Request, Response),
		validation_action_log_rest_application::take_action_calls(Calls),
		assertion(Calls == [show]),
		status(Response, Status),
		assertion(Status == status(200, 'OK')).

	test(rest_open_api_validation_action_calls_02, deterministic) :-
		validation_action_log_rest_application::take_action_calls(_),
		Request = request(get, origin('/validation-log/show'), http(1, 1), [], empty, []),
		catch(
			open_api::validate_request(validation_action_log_rest_application, missing, Request, _Errors),
			error(existence_error(open_api_operation, missing), _Context),
			Caught = true
		),
		validation_action_log_rest_application::take_action_calls(Calls),
		assertion(Calls == []),
		assertion(Caught == true).

	test(rest_open_api_validation_action_calls_03, deterministic) :-
		validation_action_log_rest_application::take_action_calls(_),
		Request = request(post, origin('/validation-log/update'), http(1, 1), [], content('application/json', json({})), []),
		open_api::validate_request(validation_action_log_rest_application, update, Request, Errors),
		validation_action_log_rest_application::take_action_calls(Calls),
		assertion(Calls == []),
		assertion(subsumes_term([invalid_request_body('application/json', [_| _])], Errors)).

	test(rest_open_api_validation_custom_operations_01, deterministic(Errors == [missing_parameter(query, name)])) :-
		Request = request(get, origin('/validation-log/show'), http(1, 1), [], empty, []),
		open_api::validate_request(custom_operations_rest_application, show, Request, Errors).

	test(rest_open_api_3_01, deterministic(Operation == Expected)) :-
		open_api::operation(open_api_rest_application, show_item, Operation),
		Expected = operation(
			show_item,
			get,
			'/items/{id}',
			'Show item',
			[parameter(id, path, 'Path parameter.', true, {type-string})],
			none,
			[
				response(200, 'Successful response', [
					media('application/json', {
						type-object,
						properties-{
							id-{type-string},
							name-{type-string}
						},
						required-[id, name],
						additionalProperties- @false
					})
				])
			],
			[description('Returns an item by id.'), tags([items])]
		).

	test(rest_open_api_3_02, deterministic(Operation == Expected)) :-
		open_api::operation(validated_rest_application, create_contract_item, Operation),
		Expected = operation(
			create_contract_item,
			post,
			'/contract/items',
			'Create contract item',
			[],
			request_body('Contract item payload', true, [
				media('application/json', {
					type-object,
					properties-{
						title-{type-string}
					},
					required-[title],
					additionalProperties- @false
				})
			]),
			[
				response(201, 'Created', [
					media('application/json', {
						type-object,
						properties-{
							id-{type-string},
							title-{type-string}
						},
						required-[id, title],
						additionalProperties- @false
					})
				])
			],
			[tags([contract])]
		).

	% auxiliary predicates

	reject_deferred_result(Form) :-
		^^file_path('tests.lgt', File),
		Request = request(get, origin('/invalid-stream'), http(1, 1), [], empty, []),
		catch(
			(rest_invalid_stream_result_application(File, Form)::handle(Request, _), Outcome = ok),
			Error,
			Outcome = Error
		),
		assertion(Outcome = error(domain_error(rest_result, _), _)),
		assertion(\+ stream_property(_, alias(rest_invalid_stream_source))).

	authorized_digest_rest_request(Path, AuthorizedRequest) :-
		Request = request(get, origin(Path), http(1, 1), [], empty, []),
		digest_auth_rest_application::handle(Request, ChallengeResponse),
		http_digest::challenge(ChallengeResponse, Challenge),
		http_digest::authorize_request(Request, Challenge, 'Mufasa', 'Circle Of Life', AuthorizedRequest, [cnonce('client-nonce'), nonce_count(1)]).

:- end_object.
