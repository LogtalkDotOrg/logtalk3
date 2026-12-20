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
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-20,
		comment is 'Unit tests for the "s3" library.'
	]).

	:- uses(http_core, [
		generate_body/3, parse_body/4, response/6
	]).

	:- uses(list, [
		member/2
	]).

	:- uses(os, [
		temporary_directory/1
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	cover(s3_client(_)).
	cover(s3_client).
	cover(s3_endpoints).
	cover(s3_headers).
	cover(s3_session(_)).
	cover(s3_signing).
	cover(s3_xml).

	setup :-
		cleanup.

	cleanup :-
		^^clean_file('s3_get_object_report.bin'),
		^^clean_file('s3_get_object_form.bin'),
		^^clean_file('s3_get_object_image.bin'),
		^^clean_file('s3_put_object_report.unknown'),
		^^clean_file('s3_payload_hash_range.bin'),
		^^clean_file('s3_session_put_report.unknown'),
		^^clean_file('s3_session_get_report.bin').

	test(s3_endpoints_01, true((URL == 'https://photos.s3.eu-west-1.amazonaws.com/2024/report.txt', Endpoint == endpoint('photos.s3.eu-west-1.amazonaws.com', '/2024/report.txt')))) :-
		s3_endpoints::request(head_object, photos, '2024/report.txt', URL, Endpoint, [region('eu-west-1')]).

	test(s3_endpoints_default_region, true(URL == 'https://photos.s3.eu-west-2.amazonaws.com/report.txt')) :-
		s3_endpoints::request(head_object, photos, 'report.txt', URL, _, []).

	test(s3_endpoints_02, true(URI == '/a%20b/~')) :-
		s3_endpoints::canonical_uri(get_object, photos, 'a b/~', URI).

	test(s3_endpoints_03, true((URL == 'http://localhost:9000/base/photos/report.txt', Endpoint == endpoint('localhost:9000', '/base/photos/report.txt')))) :-
		s3_endpoints::request(get_object, photos, 'report.txt', URL, Endpoint, [
			endpoint('http://localhost:9000/base/'),
			addressing_style(path)
		]).

	test(s3_endpoints_unicode, true(URIs == ['/caf%C3%A9//%E4%B8%AD/']), [condition(current_logtalk_flag(unicode, full))]) :-
		atom_codes(Key, [99,97,102,233,47,47,20013,47]),
		findall(URI, s3_endpoints::canonical_uri(get_object, photos, Key, URI), URIs).

	test(s3_endpoints_none, true((URI == '/none/none', Root == ('/')))) :-
		s3_endpoints::canonical_uri(get_object, endpoint_context('', path), none, none, URI),
		s3_endpoints::canonical_uri(list_buckets, endpoint_context('', path), ignored, ignored, Root).

	test(s3_endpoints_dotted_aws_bucket, true((URL == 'https://s3.eu-west-1.amazonaws.com/my.photos/report.txt', Endpoint == endpoint('s3.eu-west-1.amazonaws.com', '/my.photos/report.txt')))) :-
		s3_endpoints::request(get_object, 'my.photos', 'report.txt', URL, Endpoint, [region('eu-west-1')]).

	test(s3_endpoints_regional_endpoint_conflict, error(consistency_error(s3_endpoint_options, endpoint('https://s3.us-east-1.amazonaws.com'), region('eu-west-2')))) :-
		s3_client::presigned_get_object(photos, 'report.txt', _, [
			endpoint('https://s3.us-east-1.amazonaws.com'),
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			amz_date('20240627T120000Z')
		]).

	test(s3_endpoints_matching_regional_endpoint, true(URL == 'https://photos.s3.us-east-1.amazonaws.com/report.txt')) :-
		s3_endpoints::request(get_object, photos, 'report.txt', URL, _, [
			endpoint('https://s3.us-east-1.amazonaws.com'),
			region('us-east-1')
		]).

	test(s3_endpoints_virtual_hosted_ipv4_conflict, error(consistency_error(s3_endpoint_options, endpoint('http://127.0.0.1:9000'), addressing_style(virtual_hosted)))) :-
		s3_endpoints::request(get_object, photos, 'report.txt', _, _, [endpoint('http://127.0.0.1:9000')]).

	test(s3_endpoints_virtual_hosted_ipv6_conflict, error(consistency_error(s3_endpoint_options, endpoint('http://[::1]:9000'), addressing_style(virtual_hosted)))) :-
		s3_endpoints::request(get_object, photos, 'report.txt', _, _, [
			endpoint('http://[::1]:9000'),
			addressing_style(virtual_hosted)
		]).

	test(s3_endpoints_list_buckets_ip, true(URL == 'http://127.0.0.1:9000/')) :-
		s3_endpoints::request(list_buckets, none, none, URL, _, [endpoint('http://127.0.0.1:9000')]).

	test(s3_endpoints_dotted_aws_virtual_hosted_conflict, error(consistency_error(s3_endpoint_options, bucket('my.photos'), addressing_style(virtual_hosted)))) :-
		s3_endpoints::request(get_object, 'my.photos', 'report.txt', _, _, [addressing_style(virtual_hosted)]).

	test(s3_endpoints_dotted_custom_virtual_hosted, true(URL == 'https://my.photos.example.test/report.txt')) :-
		s3_endpoints::request(get_object, 'my.photos', 'report.txt', URL, _, [endpoint('https://example.test')]).

	test(s3_signing_01, true(Query == 'list-type=2&max-keys=100&prefix=photos%2F2024')) :-
		s3_signing::canonical_query(['list-type'-2, prefix-'photos/2024', 'max-keys'-100], Query).

	test(s3_signing_02, true((sub_atom(Request, _, _, _, 'flag=true'), sub_atom(Request, _, _, _, 'x-list:alpha,beta'), sub_atom(Request, _, _, _, 'x-number:42'), sub_atom(Request, _, _, _, 'x-term:foo(bar)')))) :-
		s3_signing::canonical_request(get, '/', [flag-true], [x_number-42, x_list-[alpha,beta], x_term-foo(bar)], 'UNSIGNED-PAYLOAD', Request).

	test(s3_signing_03, true(sub_atom(URL, _, _, _, 'X-Amz-Date=20240607T080905Z'))) :-
		s3_client::presigned_get_object(photos, 'report.txt', URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			region('eu-west-1'),
			request_time(date_time(2024, 6, 7, 8, 9, 5)),
			utc_offset_seconds(0)
		]).

	test(s3_signing_default_time, true(sub_atom(URL, _, _, _, 'X-Amz-Date='))) :-
		s3_client::presigned_get_object(photos, 'report.txt', URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret'))
		]).

	test(s3_signing_defaults, true((
		sub_atom(URL, 0, _, _, 'https://photos.s3.eu-west-2.amazonaws.com/report.txt?'),
		sub_atom(URL, _, _, _, 'X-Amz-Credential=AKIDEXAMPLE%2F20241207%2Feu-west-2%2Fs3%2Faws4_request'),
		sub_atom(URL, _, _, _, 'X-Amz-Date=20241207T200905Z')
	))) :-
		s3_client::presigned_get_object(photos, 'report.txt', URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			request_time(date_time(2024, 12, 7, 20, 9, 5))
		]).

	test(s3_client_default_utc_offset, true(Offset == 0)) :-
		s3_client(http_process_transport)::default_option(utc_offset_seconds(Offset)).

	test(s3_session_default_utc_offset, true(Offset == 0)) :-
		s3_session(http_process_transport)::default_option(utc_offset_seconds(Offset)).

	test(s3_signing_local_time, true(sub_atom(URL, _, _, _, 'X-Amz-Date=20240606T233000Z'))) :-
		s3_client::presigned_get_object(photos, 'report.txt', URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			request_time(date_time(2024, 6, 7, 0, 30, 0)),
			utc_offset_seconds(3600)
		]).

	test(s3_signing_public_request_arities, true(Arities == [8])) :-
		findall(Arity, s3_signing::current_predicate(sign_request/Arity), Arities).

	test(s3_signing_unicode_query, true(Queries == ['prefix=caf%C3%A9%2F%E4%B8%AD']), [condition(current_logtalk_flag(unicode, full))]) :-
		atom_codes(Key, [99,97,102,233,47,20013]),
		findall(Query, s3_signing::canonical_query([prefix-Key], Query), Queries).

	test(s3_signing_typed_header, true(sub_atom(Request, _, _, _, 'content-type:text/plain; charset=utf-8\n'))) :-
		s3_signing::canonical_request(put, '/', [], [content_type-media_type('text/plain', [charset-'utf-8'])], 'UNSIGNED-PAYLOAD', Request).

	test(s3_signing_canonical_header_values, true(Canonical == 'GET\n/\n\nhost:example.com\nx-amz-meta-tag:two words,third\n\nhost;x-amz-meta-tag\nUNSIGNED-PAYLOAD')) :-
		Headers = [x_amz_meta_tag-'  two  words  ', host-'example.com', x_amz_meta_tag-third],
		s3_signing::canonical_request(get, '/', [], Headers, 'UNSIGNED-PAYLOAD', Canonical).

	test(s3_signing_payload_hash_explicit_file_length_rejected, error(domain_error(http_body, _))) :-
		Body = content('application/octet-stream', file('unused.bin', 3)),
		s3_signing::payload_hash(Body, _).

	test(s3_signing_request_rejects_presigning_hash, error(domain_error(option, payload_hash('2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824')))) :-
		s3_signing::sign_request(put, 'example.test', '/report.txt', [], empty, [], _, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			amz_date('20240627T120000Z'),
			payload_hash('2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824')
		]).

	test(s3_signing_file_range, true((Hash == Expected, member(x_amz_content_sha256-Expected, Headers)))) :-
		^^file_path('s3_payload_hash_range.bin', File),
		MediaType = 'application/octet-stream',
		http_core::generate_body(file(File), content(MediaType, binary([65, 195, 169, 0, 255, 66])), []),
		s3_signing::payload_hash(content(MediaType, binary([195, 169, 0, 255])), Expected),
		Body = content(MediaType, file(File, 1, 4)),
		s3_signing::payload_hash(Body, Hash),
		s3_signing::sign_request(put, 'example.com', '/', [], Body, [], Headers, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			amz_date('20240627T120000Z')
		]).

	test(s3_signing_file_range_past_eof, error(domain_error(http_body_file_range, _))) :-
		^^file_path('s3_payload_hash_range.bin', File),
		MediaType = 'application/octet-stream',
		http_core::generate_body(file(File), content(MediaType, binary([97])), []),
		s3_signing::payload_hash(content(MediaType, file(File, 2, 0)), _).

	test(s3_headers_01, true(Value == '"etag-123"')) :-
		http_core::response(http(1, 1), status(200, 'OK'), [etag-'"etag-123"'], empty, [], Response),
		s3_headers::header_value(Response, etag, Value).

	test(s3_xml_01, true((member(name(photos), Properties), Entries == [object('2024/report.txt', 5, '"etag-1"', '2024-06-01T12:00:00.000Z', [storage_class('STANDARD')])], Prefixes == [prefix('2024/archive/')])) ) :-
		s3_test_data::list_objects_v2_xml(XML),
		atom_codes(XML, Codes),
		s3_xml::list_objects_v2_response(content('application/octet-stream', binary(Codes)), objects(Properties, Entries, Prefixes)).

	test(s3_xml_02, true(Buckets == buckets([]))) :-
		XML = '<ListAllMyBucketsResult/>',
		s3_xml::list_buckets_response(content('application/xml', text(XML)), Buckets).

	test(s3_xml_03, true(Result == copy_result('"etag-copy"', [last_modified('2024-06-01T12:00:00.000Z')]))) :-
		XML = '<CopyObjectResult><LastModified>2024-06-01T12:00:00.000Z</LastModified><ETag>&quot;etag-copy&quot;</ETag></CopyObjectResult>',
		s3_xml::copy_object_response(content('application/xml', text(XML)), Result).

	test(s3_xml_04, true(Result == multipart_upload(photos, 'report.txt', 'upload-1', []))) :-
		XML = '<InitiateMultipartUploadResult><Bucket>photos</Bucket><Key>report.txt</Key><UploadId>upload-1</UploadId></InitiateMultipartUploadResult>',
		s3_xml::create_multipart_upload_response(content('application/xml', text(XML)), Result).

	test(s3_xml_05, true(Error == s3_error('NoSuchKey', 'Missing', [resource('/photos/missing.txt'), request_id('req-error'), host_id('host-id')]))) :-
		XML = '<Error><Code>NoSuchKey</Code><Message>Missing</Message><Resource>/photos/missing.txt</Resource><RequestId>req-error</RequestId><HostId>host-id</HostId></Error>',
		s3_xml::error_response(content('application/xml', text(XML)), Error).

	test(s3_presign_01, true(URL == 'https://photos.s3.eu-west-1.amazonaws.com/report.txt?X-Amz-Algorithm=AWS4-HMAC-SHA256&X-Amz-Credential=AKIDEXAMPLE%2F20240627%2Feu-west-1%2Fs3%2Faws4_request&X-Amz-Date=20240627T120000Z&X-Amz-Expires=900&X-Amz-Signature=2ae56ff3d2ac54cca5c62f7e390845e7703952e6182dc1a07763b5d3a2ca851f&X-Amz-SignedHeaders=host')) :-
		s3_client::presigned_get_object(photos, 'report.txt', URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			region('eu-west-1'),
			amz_date('20240627T120000Z')
		]).

	test(s3_presign_02, true(URL == 'http://127.0.0.1:9000/photos/report.txt?X-Amz-Algorithm=AWS4-HMAC-SHA256&X-Amz-Credential=AKIDEXAMPLE%2F20240627%2Fus-east-1%2Fs3%2Faws4_request&X-Amz-Date=20240627T120000Z&X-Amz-Expires=60&X-Amz-Security-Token=token-123&X-Amz-Signature=5eb7cd5ce855e8681e44ac5f8c810029235bdf548d771947cf714c5a297285dd&X-Amz-SignedHeaders=content-type%3Bhost')) :-
		s3_client::presigned_put_object(photos, 'report.txt', URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			region('us-east-1'),
			endpoint('http://127.0.0.1:9000'),
			addressing_style(path),
			amz_date('20240627T120000Z'),
			expires(60),
			session_token('token-123'),
			headers([content_type-'text/plain'])
		]).

	test(s3_presign_03, error(domain_error(s3_presign_expires, 604801))) :-
		s3_client::presigned_get_object(photos, 'report.txt', _URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			expires(604801)
		]).

	test(s3_presign_04, true((URL == 'https://photos.s3.eu-west-1.amazonaws.com/', member(key-'report.txt', Fields), member('x-amz-signature'-df9ddb8f8e2b159a149f33e476cacaa42b438a6fed9b6f63c9a918308e5b8afe, Fields)))) :-
		s3_client::presigned_post_object(photos, 'report.txt', post_form(URL, Fields), [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			region('eu-west-1'),
			amz_date('20240627T120000Z')
		]).

	test(s3_presign_05, true((URL == 'http://127.0.0.1:9000/photos', member('content-type'-'text/plain', Fields), member('x-amz-security-token'-'token-123', Fields), member('x-amz-signature'-'0c56db3f6d7dd11b5116bcc597ac2c4b4bc4901a8962602e3a0ed56a32981201', Fields)))) :-
		s3_client::presigned_post_object(photos, 'report.txt', post_form(URL, Fields), [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			region('us-east-1'),
			endpoint('http://127.0.0.1:9000'),
			addressing_style(path),
			amz_date('20240627T120000Z'),
			expires(60),
			session_token('token-123'),
			headers([content_type-media_type('text/plain', [])])
		]).

	test(s3_presign_06, true(URL == 'https://photos.s3.eu-west-1.amazonaws.com/report.txt?X-Amz-Algorithm=AWS4-HMAC-SHA256&X-Amz-Credential=AKIDEXAMPLE%2F20240627%2Feu-west-1%2Fs3%2Faws4_request&X-Amz-Date=20240627T120000Z&X-Amz-Expires=900&X-Amz-Signature=d41048d2b4a2e61af7715424247367783be721685568c4b02e1fd94b5d550c6c&X-Amz-SignedHeaders=host')) :-
		PayloadHash = '2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824',
		s3_client::presigned_put_object(photos, 'report.txt', URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			region('eu-west-1'),
			amz_date('20240627T120000Z'),
			payload_hash_mode(signed),
			payload_hash(PayloadHash)
		]).

	test(s3_presign_07, error(domain_error(s3_post_option, payload_hash_mode(signed)))) :-
		s3_client::presigned_post_object(photos, 'report.txt', _Form, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			payload_hash_mode(signed)
		]).

	test(s3_presign_08, error(domain_error(s3_presign_payload_hash, missing))) :-
		s3_client::presigned_put_object(photos, 'report.txt', _URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			payload_hash_mode(signed)
		]).

	test(s3_presign_09, error(domain_error(s3_payload_hash, not_a_hash))) :-
		s3_client::presigned_get_object(photos, 'report.txt', _URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			payload_hash_mode(signed),
			payload_hash(not_a_hash)
		]).

	test(s3_presign_10, error(consistency_error(s3_presign_options, payload_hash_mode(unsigned), payload_hash('2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824')))) :-
		s3_client::presigned_get_object(photos, 'report.txt', _URL, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			payload_hash('2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824')
		]).

	test(s3_session_presign_01, true(URL == 'https://photos.s3.eu-west-1.amazonaws.com/report.txt?X-Amz-Algorithm=AWS4-HMAC-SHA256&X-Amz-Credential=AKIDEXAMPLE%2F20240627%2Feu-west-1%2Fs3%2Faws4_request&X-Amz-Date=20240627T120000Z&X-Amz-Expires=60&X-Amz-Signature=734906595c0299469192dfa2b2360dc54232827c9762677accd1b1699c85cdc9&X-Amz-SignedHeaders=host')) :-
		s3_session(http_process_transport)::open(Session, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			region('eu-west-1'),
			amz_date('20240627T120000Z')
		]),
		s3_session(http_process_transport)::presigned_get_object(Session, photos, 'report.txt', URL, [expires(60)]),
		s3_session(http_process_transport)::close(Session).

	test(s3_session_presign_02, true((URL == 'https://photos.s3.eu-west-1.amazonaws.com/', member('x-amz-signature'-b0d8746dfcd2e09bff0159c2c9826d68c07678d24616eb0f27fc1603a8b54ffd, Fields)))) :-
		s3_session(http_process_transport)::open(Session, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
			region('eu-west-1'),
			amz_date('20240627T120000Z')
		]),
		s3_session(http_process_transport)::presigned_post_object(Session, photos, 'report.txt', post_form(URL, Fields), [expires(60)]),
		s3_session(http_process_transport)::close(Session).

	test(s3_xml_encoded_listing, true((Entries == [object(Key, 1, etag, now, [])], Prefixes == [prefix(Prefix)], member(prefix(Prefix), Properties), member(delimiter('/'), Properties), member(start_after(Start), Properties), member(next_continuation_token('token%2B+'), Properties)))) :-
		XML = '<ListBucketResult><EncodingType>url</EncodingType><Prefix>caf%C3%A9%2F</Prefix><Delimiter>%2F</Delimiter><StartAfter>caf%C3%A9%2F%2Bprevious</StartAfter><NextContinuationToken>token%2B+</NextContinuationToken><Contents><Key>caf%C3%A9%2F+report</Key><Size>1</Size><ETag>etag</ETag><LastModified>now</LastModified></Contents><CommonPrefixes><Prefix>caf%C3%A9%2F</Prefix></CommonPrefixes></ListBucketResult>',
		atom_codes(Prefix, [99,97,102,233,47]),
		atom_concat(Prefix, '+report', Key),
		atom_concat(Prefix, '+previous', Start),
		s3_xml::list_objects_v2_response(content('application/xml', text(XML)), objects(Properties, Entries, Prefixes)).

	test(s3_xml_whitespace_only_key, true(Entries == [object('  ', 1, etag, now, [])])) :-
		XML = '<ListBucketResult><Contents><Key>  </Key><Size>1</Size><ETag>etag</ETag><LastModified>now</LastModified></Contents></ListBucketResult>',
		s3_xml::list_objects_v2_response(content('application/xml', text(XML)), objects(_, Entries, _)).

	test(s3_client_list_buckets_explicit_aws_endpoint, true(Buckets == buckets([]))) :-
		s3_client(s3_test_transport)::list_buckets(Buckets, [
			endpoint('https://s3.us-east-1.amazonaws.com'),
			region('us-east-1'),
			credentials(access_key_id(test_key), secret_access_key(test_secret))
		]).

	test(s3_client_list_buckets_custom_page_size, true(Buckets == buckets([]))) :-
		s3_client(s3_test_transport)::list_buckets(Buckets, [
			endpoint('https://s3.example.test'),
			max_buckets(250),
			credentials(access_key_id(test_key), secret_access_key(test_secret))
		]).

	test(s3_session_reuses_endpoint_pool, true(Events == [open_pool, pooled_exchange, pooled_exchange, close_pool])) :-
		test_session(Session,
			(	s3_session(s3_test_transport)::head_object(Session, photos, one, _, []),
				s3_session(s3_test_transport)::head_object(Session, archive, two, _, [])
			)),
		s3_test_transport::events(Events).

	test(s3_session_evicts_least_recently_used_idle_pool, true(ClosedDuringSession == ['b.example.test', 'c.example.test'])) :-
		test_session(Session,
			(	visit_session_hosts([a,b,c,d,e,f,g,h,a,i,a,b], Session),
				s3_test_transport::closed_hosts(ClosedDuringSession)
			)).

	test(s3_session_close_retries_failed_pool_eviction, true((BeforeClose == [], member('a.example.test', AfterClose)))) :-
		test_session(Session,
			(	visit_session_hosts([a,b,c,d,e,f,g,h], Session),
				s3_test_transport::fail_pool_close('a.example.test'),
				visit_session_hosts([i], Session),
				s3_test_transport::closed_hosts(BeforeClose)
			)),
		s3_test_transport::closed_hosts(AfterClose).

	test(s3_session_request_retries_failed_pool_eviction, true((AfterFailure == [], AfterRetry == ['a.example.test']))) :-
		test_session(Session,
			(	visit_session_hosts([a,b,c,d,e,f,g,h], Session),
				s3_test_transport::fail_pool_close('a.example.test'),
				visit_session_hosts([i], Session),
				s3_test_transport::closed_hosts(AfterFailure),
				visit_session_hosts([i], Session),
				s3_test_transport::closed_hosts(AfterRetry)
			)).

	:- if(current_logtalk_flag(threads, supported)).

		:- uses(user, [
			setup_call_cleanup/3
		]).

		test(s3_session_keeps_active_pool_during_eviction, true((WhileActive == ['b.example.test'], AfterRelease == ['b.example.test', 'c.example.test']))) :-
			test_session(Session,
				(	Goal = s3_session(s3_test_transport)::head_object(Session, photos, held, _, [endpoint('https://a.example.test')]),
					threaded_once(Goal, Tag),
					s3_test_transport::wait_for_exchange,
					setup_call_cleanup(
						true,
						% Commit so cleanup joins the worker before reading AfterRelease.
						once((
							visit_session_hosts([b,c,d,e,f,g,h,i,j], Session),
							s3_test_transport::closed_hosts(WhileActive)
						)),
						(	s3_test_transport::release_exchange,
							threaded_exit(Goal, Tag)
						)
					),
					s3_test_transport::closed_hosts(AfterRelease)
				)).

	:- endif.

	test(s3_session_retries_stale_connection_for_head, true(Events == [open_pool, pooled_exchange, pooled_exchange, close_pool])) :-
		test_session(Session, s3_session(s3_test_transport)::head_object(Session, photos, stale, _, [])),
		s3_test_transport::events(Events).

	test(s3_session_does_not_retry_stale_connection_for_delete, true((Error == domain_error(http_response_stream, unexpected_end_of_file), Events == [open_pool, pooled_exchange, close_pool]))) :-
		test_session(Session, catch(s3_session(s3_test_transport)::delete_object(Session, photos, stale, _, []), error(Error, _), true)),
		s3_test_transport::events(Events).

	test(s3_arg_check_01, error(instantiation_error)) :-
		s3_client::head_bucket(_, _, []).

	test(s3_arg_check_02, error(type_error(atom, 123))) :-
		s3_client::head_bucket(123, _, []).

	test(s3_arg_check_03, error(domain_error(s3_bucket, ''))) :-
		s3_client::head_bucket('', _, []).

	test(s3_arg_check_04, error(instantiation_error)) :-
		s3_client::head_object(photos, _, _, []).

	test(s3_arg_check_05, error(type_error(atom, 123))) :-
		s3_client::head_object(photos, 123, _, []).

	test(s3_arg_check_06, error(instantiation_error)) :-
		s3_client::list_objects_v2(photos, _, _, []).

	test(s3_arg_check_07, error(instantiation_error)) :-
		s3_client::list_objects_v2(photos, list_objects_v2_request([_]), _, []).

	test(s3_arg_check_08, error(type_error(compound, bad))) :-
		s3_client::list_objects_v2(photos, list_objects_v2_request([bad]), _, []).

	test(s3_arg_check_09, error(domain_error(s3_list_objects_request_option, bad(value)))) :-
		s3_client::list_objects_v2(photos, list_objects_v2_request([bad(value)]), _, []).

	test(s3_arg_check_10, error(domain_error(s3_list_objects_request, malformed_request))) :-
		s3_client::list_objects_v2(photos, malformed_request, _, []).

	test(s3_arg_check_11, error(instantiation_error)) :-
		s3_client::copy_object(_, archive, 'report.txt', _, []).

	test(s3_arg_check_12, error(type_error(compound, 123))) :-
		s3_client::copy_object(123, archive, 'report.txt', _, []).

	test(s3_arg_check_13, error(domain_error(s3_copy_source, source(photos)))) :-
		s3_client::copy_object(source(photos), archive, 'report.txt', _, []).

	test(s3_arg_check_14, error(domain_error(s3_version_id, ''))) :-
		s3_client::copy_object(source(photos, 'report.txt', ''), archive, 'report.txt', _, []).

	test(s3_arg_check_15, error(instantiation_error)) :-
		s3_client::put_object(photos, 'report.txt', _, _, _, []).

	test(s3_arg_check_16, error(type_error(atom, 123))) :-
		s3_client::put_object(photos, 'report.txt', 123, _, _, []).

	test(s3_arg_check_17, error(existence_error(file, File))) :-
		^^file_path('non_existing_report.txt', File),
		s3_client::put_object(photos, 'non_existing_report.txt', File, _, _, []).

	test(s3_arg_check_18, error(instantiation_error)) :-
		s3_client::get_object(photos, 'report.txt', _, _, []).

	test(s3_arg_check_19, error(type_error(atom, 123))) :-
		s3_client::get_object(photos, 'report.txt', 123, _, []).

	test(s3_arg_check_20, error(existence_error(directory, Directory))) :-
		os::temporary_directory(TemporaryDirectory),
		atomic_list_concat([TemporaryDirectory, '/s3_missing_parent_argument_checks/'], Directory),
		atomic_list_concat([Directory, 'report.bin'], File),
		s3_client::get_object(photos, 'report.txt', File, _, []).

	test(s3_client_copy_source_conflict, error(consistency_error(s3_client_options, x_amz_copy_source-'/photos/report.txt', x_amz_copy_source-'/other/report.txt'))) :-
		s3_client::copy_object(source(photos, 'report.txt'), archive, 'report.txt', _, [
			headers([x_amz_copy_source-'/other/report.txt'])
		]).

	test(s3_client_listing_response_file_conflict, error(consistency_error(s3_client_options, list_objects_v2, response_file('listing.xml')))) :-
		s3_client::list_objects_v2(photos, [], _, [properties([response_file('listing.xml')])]).

	test(s3_client_copy_response_file_conflict, error(consistency_error(s3_client_options, copy_object, response_file('copy.xml')))) :-
		s3_client::copy_object(source(photos, 'report.txt'), archive, 'report.txt', _, [
			properties([response_file('copy.xml')])
		]).

	test(s3_client_download_destination_conflict, error(consistency_error(s3_client_options, response_file(File), response_file('other.bin')))) :-
		^^file_path('s3_get_object_report.bin', File),
		s3_client::get_object(photos, 'report.txt', File, _, [properties([response_file('other.bin')])]).

	test(s3_arg_check_22, error(domain_error(s3_bucket, '')), [cleanup((ground(Session) -> s3_session(http_process_transport)::close(Session); true))]) :-
		s3_session(http_process_transport)::open(Session, []),
		s3_session(http_process_transport)::head_bucket(Session, '', _, []).

	test(s3_arg_check_23, error(instantiation_error), [cleanup((ground(Session) -> s3_session(http_process_transport)::close(Session); true))]) :-
		s3_session(http_process_transport)::open(Session, [
			credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret'))
		]),
		s3_session(http_process_transport)::presigned_get_object(Session, photos, 'report.txt', _, _).

	test(s3_arg_check_24, error(instantiation_error)) :-
		s3_session(http_process_transport)::list_buckets(_, _, []).

	test(s3_arg_check_25, error(domain_error(s3_session, not_a_session))) :-
		s3_session(http_process_transport)::list_buckets(not_a_session, _, []).

	test(s3_arg_check_26, error(existence_error(s3_session, s3_session(999999)))) :-
		s3_session(http_process_transport)::list_buckets(s3_session(999999), _, []).

	:- if(current_logtalk_flag(threads, supported)).

		:- threaded.

		test(s3_client_01, true(Buckets == buckets([bucket(photos, '2024-01-01T00:00:00.000Z', [])]))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::list_buckets(Buckets, Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_03, true((Bytes == [104, 101, 108, 108, 111], member(header(etag, '"etag-123"'), Properties)))) :-
			^^file_path('s3_get_object_report.bin', File),
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::get_object(photos, 'report.txt', File, Properties, Options),
			http_core::parse_body(file(File), 'application/octet-stream', content('application/octet-stream', binary(Bytes)), []),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_05, true((ETag == '"etag-123"', member(header(etag, '"etag-123"'), Properties)))) :-
			^^file_path('s3_put_object_report.unknown', File),
			http_core::generate_body(file(File), content('application/octet-stream', binary([104, 101, 108, 108, 111])), []),
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::put_object(photos, 'report.txt', File, ETag, Properties, Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_06, true(member(header(x_amz_bucket_region, 'us-east-1'), Properties))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::head_bucket(photos, bucket_metadata(Properties), Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_07, true((member(name(photos), Properties), member(prefix('2024/archive/'), Prefixes)))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			Request = list_objects_v2_request([
				delimiter('/'),
				continuation_token('token'),
				encoding_type(url),
				fetch_owner(true),
				max_keys(100),
				prefix('2024/'),
				start_after('2023/')
			]),
			s3_client::list_objects_v2(photos, Request, objects(Properties, _Entries, Prefixes), Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_08, true((member(header(etag, '"etag-123"'), Properties), member(header(x_amz_version_id, '3'), Properties)))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::head_object(photos, 'report.txt', object_metadata(Properties), Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_09, true(member(status(204, 'No Content'), Properties))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::delete_object(photos, 'report.txt', delete_result(Properties), Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_10, true(Result == copy_result('"etag-copy"', [last_modified('2024-06-01T12:00:00.000Z')]))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::copy_object(source(photos, 'report.txt'), archive, 'report.txt', Result, Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_11, true(Result == copy_result('"etag-copy"', [last_modified('2024-06-01T12:00:00.000Z')]))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::copy_object(source(photos, 'report.txt', '3'), archive, 'report.txt', Result, Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_list_bucket_pages, true(Buckets == buckets([
			bucket(photos, '2024-01-01T00:00:00.000Z', [region('us-east-1')]),
			bucket(archive, '2024-01-01T00:00:00.000Z', [region('eu-west-1')])
		]))) :-
			open_listener(Port, Listener),
			threaded_once((serve_once(Listener), serve_once(Listener)), Tag),
			request_options(Port, [endpoint(BaseURL)| Options]),
			atom_concat(BaseURL, '/paginated', Endpoint),
			s3_client::list_buckets(Buckets, [endpoint(Endpoint)| Options]),
			threaded_exit((serve_once(Listener), serve_once(Listener)), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_list_unicode, true(Objects == [object('café/中', 5, '"tag"', '2024-06-01T12:00:00.000Z', [])])) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::list_objects_v2(unicode, [], objects(_, Objects, _), Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_download_form, true(Bytes == [120,61,37,50,102,43,121])) :-
			^^file_path('s3_get_object_form.bin', File),
			download_fixture('raw-form', File, Bytes).

		test(s3_client_download_unknown_media_type, true(Bytes == [137,80,78,71])) :-
			^^file_path('s3_get_object_image.bin', File),
			download_fixture(image, File, Bytes).

		test(s3_client_upload_content_type, true(ETag == '"etag-123"')) :-
			^^file_path('s3_put_object_report.unknown', File),
			http_core::generate_body(file(File), content('application/octet-stream', binary([104,101,108,108,111])), []),
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::put_object(photos, typed, File, ETag, _, [headers([content_type-media_type('text/plain', [])])| Options]),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_head_error, true(Error == domain_error(s3_http_status, error(404, unknown)))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			catch(s3_client::head_object(photos, missing, _, Options), error(Error, _), true),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_client_embedded_copy_error, true(Error == domain_error(s3_http_status, error(200, s3_error('SlowDown', 'Retry later', []))))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			catch(s3_client::copy_object(source(photos, 'report.txt'), archive, 'embedded-error', _, Options), error(Error, _), true),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_session_03, true(Buckets == buckets([bucket(photos, '2024-01-01T00:00:00.000Z', [])]))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_session(http_process_transport)::open(Session),
			s3_session(http_process_transport)::list_buckets(Session, Buckets, Options),
			s3_session(http_process_transport)::close(Session),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_session_04, true(member(header(x_amz_bucket_region, 'us-east-1'), Properties))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_session(http_process_transport)::open(Session, Options),
			s3_session(http_process_transport)::head_bucket(Session, photos, bucket_metadata(Properties), []),
			s3_session(http_process_transport)::close(Session),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_session_05, true(member(name(photos), Properties))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_session(http_process_transport)::open(Session, Options),
			s3_session(http_process_transport)::list_objects_v2(Session, photos, [prefix('2024/')], objects(Properties, _Entries, _Prefixes), []),
			s3_session(http_process_transport)::close(Session),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_session_06, true(member(header(etag, '"etag-123"'), Properties))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_session(http_process_transport)::open(Session, Options),
			s3_session(http_process_transport)::head_object(Session, photos, 'report.txt', object_metadata(Properties), []),
			s3_session(http_process_transport)::close(Session),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_session_07, true((Bytes == [104, 101, 108, 108, 111], member(header(etag, '"etag-123"'), Properties)))) :-
			^^file_path('s3_session_get_report.bin', File),
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_session(http_process_transport)::open(Session, Options),
			s3_session(http_process_transport)::get_object(Session, photos, 'report.txt', File, Properties, []),
			s3_session(http_process_transport)::close(Session),
			http_core::parse_body(file(File), 'application/octet-stream', content('application/octet-stream', binary(Bytes)), []),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_session_08, true(sub_atom(URL, _, _, _, 'X-Amz-Signature='))) :-
			request_options(9000, Options),
			s3_session(http_process_transport)::open(Session, Options),
			s3_session(http_process_transport)::presigned_put_object(Session, photos, 'report.txt', URL, [expires(60)]),
			s3_session(http_process_transport)::close(Session).

		test(s3_session_10, true(member(status(204, 'No Content'), Properties))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_session(http_process_transport)::open(Session, Options),
			s3_session(http_process_transport)::delete_object(Session, photos, 'report.txt', delete_result(Properties), []),
			s3_session(http_process_transport)::close(Session),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_session_11, true(Result == copy_result('"etag-copy"', [last_modified('2024-06-01T12:00:00.000Z')]))) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_session(http_process_transport)::open(Session, Options),
			s3_session(http_process_transport)::copy_object(Session, source(photos, 'report.txt'), archive, 'report.txt', Result, []),
			s3_session(http_process_transport)::close(Session),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		test(s3_session_02, true((ETag == '"etag-123"', member(header(etag, '"etag-123"'), Properties)))) :-
			^^file_path('s3_session_put_report.unknown', File),
			http_core::generate_body(file(File), content('application/octet-stream', binary([104, 101, 108, 108, 111])), []),
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_session(http_process_transport)::open(Session, Options),
			s3_session(http_process_transport)::put_object(Session, photos, 'report.txt', File, ETag, Properties, []),
			s3_session(http_process_transport)::close(Session),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener).

		open_listener(Port, Listener) :-
			http_process_transport::open_listener('127.0.0.1', Port, Listener, []).

		serve_once(Listener) :-
			catch(http_process_transport::serve_once(Listener, s3_test_handler, _ClientInfo), _, true).

		download_fixture(Key, File, Bytes) :-
			open_listener(Port, Listener),
			threaded_once(serve_once(Listener), Tag),
			request_options(Port, Options),
			s3_client::get_object(photos, Key, File, _, Options),
			threaded_exit(serve_once(Listener), Tag),
			http_process_transport::close_listener(Listener),
			http_core::parse_body(file(File), 'application/octet-stream', content(_, binary(Bytes)), []).

		request_options(Port, Options) :-
			atomic_list_concat(['http://127.0.0.1:', Port], Endpoint),
			Options = [
				endpoint(Endpoint),
				addressing_style(path),
				credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
				amz_date('20240627T120000Z')
			].

	:- endif.

	:- meta_predicate(test_session(*, 0)).

	visit_session_hosts([], _).
	visit_session_hosts([Host| Hosts], Session) :-
		atomic_list_concat(['https://', Host, '.example.test'], Endpoint),
		s3_session(s3_test_transport)::head_object(Session, photos, report, _, [endpoint(Endpoint)]),
		visit_session_hosts(Hosts, Session).

	test_session(Session, Goal) :-
		s3_test_transport::reset,
		s3_session(s3_test_transport)::open(Session, [
			credentials(access_key_id(test_key), secret_access_key(test_secret)),
			addressing_style(path)
		]),
		(	catch(call(Goal), Error, (s3_session(s3_test_transport)::close(Session), throw(Error))) ->
			s3_session(s3_test_transport)::close(Session)
		;	s3_session(s3_test_transport)::close(Session),
			fail
		).

:- end_object.
