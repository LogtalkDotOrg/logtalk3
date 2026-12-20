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


:- object(s3_test_data).

	:- public(list_buckets_xml/1).
	:- mode(list_buckets_xml(-atom), one).

	:- public(list_objects_v2_xml/1).
	:- mode(list_objects_v2_xml(-atom), one).

	list_buckets_xml('<?xml version="1.0" encoding="UTF-8"?><ListAllMyBucketsResult xmlns="http://s3.amazonaws.com/doc/2006-03-01/"><Buckets><Bucket><Name>photos</Name><CreationDate>2024-01-01T00:00:00.000Z</CreationDate></Bucket></Buckets></ListAllMyBucketsResult>').

	list_objects_v2_xml('<?xml version="1.0" encoding="UTF-8"?><ListBucketResult xmlns="http://s3.amazonaws.com/doc/2006-03-01/"><Name>photos</Name><Prefix>2024/</Prefix><KeyCount>1</KeyCount><MaxKeys>1000</MaxKeys><IsTruncated>false</IsTruncated><Contents><Key>2024/report.txt</Key><LastModified>2024-06-01T12:00:00.000Z</LastModified><ETag>&quot;etag-1&quot;</ETag><Size>5</Size><StorageClass>STANDARD</StorageClass></Contents><CommonPrefixes><Prefix>2024/archive/</Prefix></CommonPrefixes></ListBucketResult>').

:- end_object.


:- object(s3_test_transport,
	extends(http_process_transport(atom))).

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.

		:- public([wait_for_exchange/0, release_exchange/0]).

		wait_for_exchange :-
			threaded_wait(exchange_started).

		release_exchange :-
			threaded_notify(exchange_released).

		hold_exchange(Request) :-
			(	http_core::target(Request, origin('/photos/held')) ->
				threaded_notify(exchange_started),
				threaded_wait(exchange_released)
			;	true
			).
	:- else.

		hold_exchange(_).

	:- endif.

	:- public([
		reset/0, events/1, closed_hosts/1, fail_pool_close/1
	]).

	:- private(event_/1).
	:- dynamic(event_/1).

	:- private(stale_seen_/0).
	:- dynamic(stale_seen_/0).

	:- private(closed_host_/1).
	:- dynamic(closed_host_/1).

	:- private(failed_pool_close_/1).
	:- dynamic(failed_pool_close_/1).

	reset :-
		retractall(event_(_)),
		retractall(closed_host_(_)),
		retractall(stale_seen_),
		retractall(failed_pool_close_(_)).

	events(Events) :-
		findall(Event, event_(Event), Events).

	closed_hosts(Hosts) :-
		findall(Host, closed_host_(Host), Hosts).

	fail_pool_close(Host) :-
		assertz(failed_pool_close_(Host)).

	open_connection_pool(Host, Port, http_connection_pool(Host, Port, test_pool), _) :-
		assertz(event_(open_pool)).

	close_connection_pool(http_connection_pool(Host, _, test_pool)) :-
		(	retract(failed_pool_close_(Host)) ->
			fail
		;	assertz(closed_host_(Host)),
			assertz(event_(close_pool))
		).

	exchange(http_connection_pool(_, _, test_pool), Request, Response) :-
		assertz(event_(pooled_exchange)),
		hold_exchange(Request),
		(	http_core::target(Request, origin('/photos/stale')),
			\+ stale_seen_ ->
			assertz(stale_seen_),
			throw(error(domain_error(http_response_stream, unexpected_end_of_file), s3_test_transport))
		;	fixture_response(200, empty, Response)
		).

	exchange(_, _, Request, Response, _) :-
		assertz(event_(one_shot)),
		(	http_core::method(Request, head) ->
			fixture_response(200, empty, Response)
		;	http_core::target(Request, origin('/', Query)),
			(Query == 'max-buckets=1000'; Query == 'max-buckets=250') ->
			fixture_response(200, content('application/xml', text('<ListAllMyBucketsResult><Buckets/></ListAllMyBucketsResult>')), Response)
		;	fixture_response(400, empty, Response)
		).

	fixture_response(Status, Body, Response) :-
		http_core::response(http(1, 1), status(Status, ''), [], Body, [], Response).

:- end_object.


:- object(s3_test_handler,
	implements(http_handler_protocol)).

	:- uses(http_core, [
		body/2, method/2, response/6, target/2
	]).

	handle(Request, Response) :-
		http_core::method(Request, Method),
		http_core::target(Request, Target),
		handle_request(Method, Target, Request, Response).

	handle_request(get, origin('/'), _Request, Response) :-
		s3_test_data::list_buckets_xml(XML),
		xml_response(XML, Response).
	handle_request(get, origin('/paginated'), _Request, Response) :-
		xml_response('<ListAllMyBucketsResult><Buckets><Bucket><Name>photos</Name><CreationDate>2024-01-01T00:00:00.000Z</CreationDate><BucketRegion>us-east-1</BucketRegion></Bucket></Buckets><ContinuationToken>p2+/=</ContinuationToken></ListAllMyBucketsResult>', Response).
	handle_request(get, origin('/paginated', 'continuation-token=p2%2B%2F%3D&max-buckets=1000'), _Request, Response) :-
		xml_response('<ListAllMyBucketsResult><Buckets><Bucket><Name>archive</Name><CreationDate>2024-01-01T00:00:00.000Z</CreationDate><BucketRegion>eu-west-1</BucketRegion></Bucket></Buckets></ListAllMyBucketsResult>', Response).
	handle_request(get, origin('/photos', Query), _Request, Response) :-
		sub_atom(Query, _, _, _, 'list-type=2'),
		!,
		s3_test_data::list_objects_v2_xml(XML),
		xml_response(XML, Response).
	handle_request(get, origin('/unicode', 'list-type=2'), _Request, Response) :-
		xml_response('<ListBucketResult><Contents><Key>café/中</Key><Size>5</Size><ETag>&quot;tag&quot;</ETag><LastModified>2024-06-01T12:00:00.000Z</LastModified></Contents></ListBucketResult>', Response).
	handle_request(head, origin('/photos'), _Request, Response) :-
		http_core::response(
			http(1, 1),
			status(200, 'OK'),
			[x_amz_bucket_region-'us-east-1', x_amz_request_id-'req-head-bucket'],
			empty,
			[],
			Response
		).
	handle_request(head, origin('/photos/report.txt'), _Request, Response) :-
		http_core::response(
			http(1, 1),
			status(200, 'OK'),
			[
				etag-'"etag-123"',
				x_amz_request_id-'req-head-object',
				x_amz_version_id-'3'
			],
			empty,
			[],
			Response
		).
	handle_request(head, origin('/photos/report.txt', _Query), Request, Response) :-
		handle_request(head, origin('/photos/report.txt'), Request, Response).
	handle_request(head, origin('/photos/missing'), _Request, Response) :-
		!,
		http_core::response(http(1, 1), status(404, 'Not Found'), [], empty, [], Response).
	handle_request(head, _Target, _Request, Response) :-
		http_core::response(
			http(1, 1),
			status(200, 'OK'),
			[
				etag-'"etag-123"',
				x_amz_request_id-'req-head-object',
				x_amz_version_id-'3'
			],
			empty,
			[],
			Response
		).
	handle_request(get, origin('/photos/report.txt'), _Request, Response) :-
		http_core::response(
			http(1, 1),
			status(200, 'OK'),
			[etag-'"etag-123"', x_amz_request_id-'req-get-object'],
			content('application/octet-stream', binary([104, 101, 108, 108, 111])),
			[],
			Response
		).
	handle_request(get, origin('/photos/raw-form'), _Request, Response) :-
		atom_codes('x=%2f+y', Bytes),
		http_core::response(http(1, 1), status(200, 'OK'), [], content('application/x-www-form-urlencoded', binary(Bytes)), [], Response).
	handle_request(get, origin('/photos/image'), _Request, Response) :-
		http_core::response(http(1, 1), status(200, 'OK'), [], content('image/png', binary([137,80,78,71])), [], Response).
	handle_request(put, origin('/photos/report.txt'), Request, Response) :-
		http_core::body(Request, content('application/octet-stream', binary([104, 101, 108, 108, 111]))),
		http_core::header(Request, content_length, 5),
		http_core::header(Request, x_amz_content_sha256, '2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824'),
		http_core::response(
			http(1, 1),
			status(200, 'OK'),
			[etag-'"etag-123"', x_amz_request_id-'req-put-object'],
			empty,
			[],
			Response
		).
	handle_request(put, origin('/photos/typed'), Request, Response) :-
		http_core::body(Request, content('text/plain', text(hello))),
		http_core::response(http(1, 1), status(200, 'OK'), [etag-'"etag-123"'], empty, [], Response).
	handle_request(delete, origin('/photos/report.txt'), _Request, Response) :-
		http_core::response(
			http(1, 1),
			status(204, 'No Content'),
			[x_amz_request_id-'req-delete-object'],
			empty,
			[],
			Response
		).
	handle_request(put, origin('/archive/report.txt'), _Request, Response) :-
		CopyXML = '<?xml version="1.0" encoding="UTF-8"?><CopyObjectResult><LastModified>2024-06-01T12:00:00.000Z</LastModified><ETag>&quot;etag-copy&quot;</ETag></CopyObjectResult>',
		xml_response(CopyXML, Response).
	handle_request(put, origin('/archive/embedded-error'), _Request, Response) :-
		xml_response('<Error><Code>SlowDown</Code><Message>Retry later</Message></Error>', Response).
	handle_request(_Method, _Target, _Request, Response) :-
		http_core::response(
			http(1, 1),
			status(404, 'Not Found'),
			[],
			content('text/plain', text('missing')),
			[],
			Response
		).

	xml_response(XML, Response) :-
		atom_codes(XML, Codes),
		utf_8::codes_to_bytes(Codes, Bytes),
		http_core::response(http(1, 1), status(200, 'OK'), [], content('application/xml', binary(Bytes)), [], Response).

:- end_object.
