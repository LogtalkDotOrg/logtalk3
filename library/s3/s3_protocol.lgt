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


:- protocol(s3_protocol).

	:- info([
		version is 2:0:3,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'S3-compatible client facade predicates.',
		remarks is [
			'Signing' - 'Requests propagate signing and header conversion errors from ``s3_signing::sign_request/8``. Presigned URLs and POST forms use ``s3_signing::presigned_query_pairs/7`` and ``s3_signing::presigned_post_fields/5``, respectively.',
			'Transport' - 'Operations that send requests propagate exceptions from ``http_client::request/4`` and the selected HTTP transport. File operations also propagate backend I/O errors.'
		]
	]).

	:- public(list_buckets/2).
	:- mode(list_buckets(-compound, +list(compound)), zero_or_one_or_error).
	:- info(list_buckets/2, [
		comment is 'Lists accessible buckets, following continuation tokens across pages. Fails if an entry in the ``headers/1`` option is not a name-value pair.',
		argnames is ['Buckets', 'Options'],
		remarks is [
			'Option ``credentials/1``' - 'Required access credentials as ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``.',
			'Option ``session_token/1``' - 'Optional session token for temporary credentials.',
			'Option ``region/1``' - 'AWS signing region and region for the default endpoint. It must match an explicit AWS regional endpoint. Defaults to ``eu-west-2``.',
			'Option ``endpoint/1``' - 'Optional custom S3-compatible endpoint URL.',
			'Option ``addressing_style/1``' - 'Endpoint addressing style, either ``virtual_hosted`` or ``path``. Defaults to ``virtual_hosted``.',
			'Option ``max_buckets/1``' - 'Requests pages of 1 to 10000 buckets. AWS endpoints default to pages of 1000 buckets. For other endpoints, supply this option to request pagination on the first request.',
			'Option ``headers/1``' - 'Optional extra normalized HTTP request headers.',
			'Option ``version/1``' - 'HTTP protocol version as ``http(Major, Minor)``. Defaults to ``http(1,1)``.',
			'Option ``properties/1``' - 'Optional extra normalized HTTP request properties.',
			'Option ``connection_options/1``' - 'Optional transport-specific HTTP client options.',
			'Option ``payload_hash_mode/1``' - 'Payload signing mode, either ``signed`` or ``unsigned``. Defaults to ``signed``.',
			'Option ``request_time/1``' - 'Optional explicit local request time as ``date_time(Year, Month, Day, Hours, Minutes, Seconds)``.',
			'Option ``utc_offset_seconds/1``' - 'Offset in seconds east of UTC for a local clock or explicit local request time. Defaults to ``0``.',
			'Option ``amz_date/1``' - 'Optional explicit AWS SigV4 timestamp overriding any derived request time.'
		],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The HTTP status is outside the 2xx range and the response contains an S3 error' - domain_error(s3_http_status, error('Code', s3_error('ErrorCode', 'Message', 'Properties'))),
			'The HTTP status is outside the 2xx range and no S3 error could be extracted' - domain_error(s3_http_status, error('Code', unknown)),
			'The continuation token ``Token`` has already been returned by an earlier ListBuckets page' - domain_error(s3_continuation_token, 'Token'),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'The ``ListAllMyBucketsResult`` root element is missing or a bucket lacks a ``Name`` or ``CreationDate`` value' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code),
			'The listing needs a buffered XML response' - consistency_error(s3_client_options, list_buckets, response_file('Path')),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(head_bucket/3).
	:- mode(head_bucket(+atom, -compound, +list(compound)), zero_or_one_or_error).
	:- info(head_bucket/3, [
		comment is 'Returns response metadata for a bucket. Fails if an entry in the ``headers/1`` option is not a name-value pair.',
		argnames is ['Bucket', 'Metadata', 'Options'],
		remarks is [
			'Options' - 'Supported options are the standard S3 request options: ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``, optional ``session_token(Token)``, ``region(Region)``, optional custom ``endpoint(URL)``, ``addressing_style(virtual_hosted|path)``, optional ``headers(Headers)``, ``version(http(Major, Minor))``, optional ``properties(Properties)``, optional ``connection_options(ConnectionOptions)``, ``payload_hash_mode(signed|unsigned)``, optional ``request_time(date_time(...))``, ``utc_offset_seconds(OffsetSeconds)``, and optional explicit ``amz_date(AmzDate)``.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The HTTP status is outside the 2xx range and the response contains an S3 error' - domain_error(s3_http_status, error('Code', s3_error('ErrorCode', 'Message', 'Properties'))),
			'The HTTP status is outside the 2xx range and no S3 error could be extracted' - domain_error(s3_http_status, error('Code', unknown)),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(list_objects_v2/4).
	:- mode(list_objects_v2(+atom, +nonvar, -compound, +list(compound)), zero_or_one_or_error).
	:- info(list_objects_v2/4, [
		comment is 'Lists bucket objects using the ListObjectsV2 API. Fails if an entry in the ``headers/1`` option is not a name-value pair.',
		argnames is ['Bucket', 'Request', 'Listing', 'Options'],
		remarks is [
			'Options' - '``Options`` accepts the standard S3 request options: ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``, optional ``session_token(Token)``, ``region(Region)``, optional custom ``endpoint(URL)``, ``addressing_style(virtual_hosted|path)``, optional ``headers(Headers)``, ``version(http(Major, Minor))``, optional ``properties(Properties)``, optional ``connection_options(ConnectionOptions)``, ``payload_hash_mode(signed|unsigned)``, optional ``request_time(date_time(...))``, ``utc_offset_seconds(OffsetSeconds)``, and optional explicit ``amz_date(AmzDate)``. The ``Request`` argument carries the ListObjectsV2-specific request options.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Request`` is a variable' - instantiation_error,
			'An element ``Option`` of the request option list is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'An element ``Option`` of the request option list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'``Request`` is not a valid ListObjectsV2 request term or option list' - domain_error(s3_list_objects_request, 'Request'),
			'An element ``Option`` of the request option list is a compound term but not a valid ListObjectsV2 request option' - domain_error(s3_list_objects_request_option, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The HTTP status is outside the 2xx range and the response contains an S3 error' - domain_error(s3_http_status, error('Code', s3_error('ErrorCode', 'Message', 'Properties'))),
			'The HTTP status is outside the 2xx range and no S3 error could be extracted' - domain_error(s3_http_status, error('Code', unknown)),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'A URL-encoded listing value ``Text`` is an atom but not a valid UTF-8 encoded path segment' - domain_error(s3_xml_url_encoding, 'Text'),
			'The ``IsTruncated`` value ``Text`` is an atom but neither ``true`` nor ``false``' - domain_error(s3_xml_boolean, 'Text'),
			'The required XML element ``Name`` is missing its value or does not exist in the ListObjectsV2 response' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code),
			'A ``KeyCount``, ``MaxKeys``, or ``Size`` value cannot be parsed as a number' - syntax_error('BackendDependentArgument'),
			'The listing needs a buffered XML response' - consistency_error(s3_client_options, list_objects_v2, response_file('Path')),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(head_object/4).
	:- mode(head_object(+atom, +atom, -compound, +list(compound)), zero_or_one_or_error).
	:- info(head_object/4, [
		comment is 'Returns response metadata for an object. Fails if an entry in the ``headers/1`` option is not a name-value pair.',
		argnames is ['Bucket', 'Key', 'Metadata', 'Options'],
		remarks is [
			'Options' - 'Supported options are the standard S3 request options: ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``, optional ``session_token(Token)``, ``region(Region)``, optional custom ``endpoint(URL)``, ``addressing_style(virtual_hosted|path)``, optional ``headers(Headers)``, ``version(http(Major, Minor))``, optional ``properties(Properties)``, optional ``connection_options(ConnectionOptions)``, ``payload_hash_mode(signed|unsigned)``, optional ``request_time(date_time(...))``, ``utc_offset_seconds(OffsetSeconds)``, and optional explicit ``amz_date(AmzDate)``.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Key`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Key`` is neither a variable nor an atom' - type_error(atom, 'Key'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'``Key`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'Key'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The HTTP status is outside the 2xx range and the response contains an S3 error' - domain_error(s3_http_status, error('Code', s3_error('ErrorCode', 'Message', 'Properties'))),
			'The HTTP status is outside the 2xx range and no S3 error could be extracted' - domain_error(s3_http_status, error('Code', unknown)),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(get_object/5).
	:- mode(get_object(+atom, +atom, +atom, -compound, +list(compound)), zero_or_one_or_error).
	:- info(get_object/5, [
		comment is 'Fetches an object into a local file path and returns its response metadata as a separate argument. Fails if an entry in the ``headers/1`` option is not a name-value pair.',
		argnames is ['Bucket', 'Key', 'File', 'Properties', 'Options'],
		remarks is [
			'Download destination' - 'The standard HTTP transports stage and publish the download in the parent directory of ``File``. That directory must exist and be writable, including when overwriting an existing writable file.',
			'Options' - 'Supported options are: ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))`` for access credentials; ``session_token(Token)`` for temporary credentials; ``region(Region)`` for the AWS signing region and default endpoint, defaulting to ``eu-west-2`` and required to match an explicit AWS regional endpoint; ``endpoint(URL)`` for a custom S3-compatible endpoint; ``addressing_style(virtual_hosted|path)`` for endpoint addressing, defaulting to ``virtual_hosted``; ``headers(Headers)`` for extra normalized request headers; ``version(http(Major, Minor))`` for the HTTP protocol version, defaulting to ``http(1,1)``; ``properties(Properties)`` for extra normalized HTTP request properties; ``connection_options(ConnectionOptions)`` for transport-specific HTTP client options; ``payload_hash_mode(signed|unsigned)`` for payload signing, defaulting to ``signed``; ``request_time(date_time(...))`` for an explicit local request time; ``utc_offset_seconds(OffsetSeconds)`` for a local clock or explicit local request time; and ``amz_date(AmzDate)`` for an explicit AWS SigV4 timestamp overriding time derivation.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Key`` is a variable' - instantiation_error,
			'``File`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Key`` is neither a variable nor an atom' - type_error(atom, 'Key'),
			'``File`` is neither a variable nor an atom' - type_error(atom, 'File'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'``File`` exists but is not a writable file' - domain_error(file([], [write]), 'File'),
			'The parent directory ``Directory`` of a new destination exists but is not writable' - domain_error(directory([write]), 'Directory'),
			'``Key`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'Key'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The HTTP status is outside the 2xx range and the response contains an S3 error' - domain_error(s3_http_status, error('Code', s3_error('ErrorCode', 'Message', 'Properties'))),
			'The HTTP status is outside the 2xx range and no S3 error could be extracted' - domain_error(s3_http_status, error('Code', unknown)),
			'The response body cannot be written in the requested representation' - domain_error(http_body, 'Body'),
			'The parent directory ``Directory`` of a new destination does not exist' - existence_error(directory, 'Directory'),
			'The response body cannot be serialized as wire bytes' - representation_error(byte),
			'The response file differs from the download destination' - consistency_error(s3_client_options, response_file('File'), response_file('Path')),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(put_object/6).
	:- mode(put_object(+atom, +atom, +atom, -atom, -compound, +list(compound)), zero_or_one_or_error).
	:- info(put_object/6, [
		comment is 'Uploads a local file path and returns the object ETag and response metadata as separate arguments. Fails if an entry in the ``headers/1`` option is not a name-value pair.',
		argnames is ['Bucket', 'Key', 'File', 'ETag', 'Properties', 'Options'],
		remarks is [
			'Options' - 'Supported options are the standard S3 request options: ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``, optional ``session_token(Token)``, ``region(Region)``, optional custom ``endpoint(URL)``, ``addressing_style(virtual_hosted|path)``, optional ``headers(Headers)``, ``version(http(Major, Minor))``, optional ``properties(Properties)``, optional ``connection_options(ConnectionOptions)``, ``payload_hash_mode(signed|unsigned)``, optional ``request_time(date_time(...))``, ``utc_offset_seconds(OffsetSeconds)``, and optional explicit ``amz_date(AmzDate)``.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Key`` is a variable' - instantiation_error,
			'``File`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Key`` is neither a variable nor an atom' - type_error(atom, 'Key'),
			'``File`` is neither a variable nor an atom' - type_error(atom, 'File'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'``File`` exists but is not a readable file' - domain_error(file([], [read]), 'File'),
			'``Key`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'Key'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The HTTP status is outside the 2xx range and the response contains an S3 error' - domain_error(s3_http_status, error('Code', s3_error('ErrorCode', 'Message', 'Properties'))),
			'The HTTP status is outside the 2xx range and no S3 error could be extracted' - domain_error(s3_http_status, error('Code', unknown)),
			'``Headers`` is a list but not a valid normalized HTTP header list' - domain_error(http_headers, 'Headers'),
			'``Body`` is not a supported request body' - domain_error(http_body, 'Body'),
			'The range ``file(Path, Offset, Length)`` extends past the end of the file' - domain_error(http_body_file_range, file('Path', 'Offset', 'Length')),
			'The file ``File`` does not exist' - existence_error(file, 'File'),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(delete_object/4).
	:- mode(delete_object(+atom, +atom, -compound, +list(compound)), zero_or_one_or_error).
	:- info(delete_object/4, [
		comment is 'Deletes an object, returning ``delete_result(Properties)``. Fails if an entry in the ``headers/1`` option is not a name-value pair.',
		argnames is ['Bucket', 'Key', 'Result', 'Options'],
		remarks is [
			'Options' - 'Supported options are the standard S3 request options: ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``, optional ``session_token(Token)``, ``region(Region)``, optional custom ``endpoint(URL)``, ``addressing_style(virtual_hosted|path)``, optional ``headers(Headers)``, ``version(http(Major, Minor))``, optional ``properties(Properties)``, optional ``connection_options(ConnectionOptions)``, ``payload_hash_mode(signed|unsigned)``, optional ``request_time(date_time(...))``, ``utc_offset_seconds(OffsetSeconds)``, and optional explicit ``amz_date(AmzDate)``.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Key`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Key`` is neither a variable nor an atom' - type_error(atom, 'Key'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'``Key`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'Key'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The HTTP status is outside the 2xx range and the response contains an S3 error' - domain_error(s3_http_status, error('Code', s3_error('ErrorCode', 'Message', 'Properties'))),
			'The HTTP status is outside the 2xx range and no S3 error could be extracted' - domain_error(s3_http_status, error('Code', unknown)),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(copy_object/5).
	:- mode(copy_object(+compound, +atom, +atom, -compound, +list(compound)), zero_or_one_or_error).
	:- info(copy_object/5, [
		comment is 'Copies an object from a source bucket/key into the destination bucket/key, returning ``copy_result(ETag, Properties)``. Fails if an entry in the ``headers/1`` option is not a name-value pair.',
		argnames is ['Source', 'Bucket', 'Key', 'Result', 'Options'],
		remarks is [
			'Options' - 'Supported options are the standard S3 request options: ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``, optional ``session_token(Token)``, ``region(Region)``, optional custom ``endpoint(URL)``, ``addressing_style(virtual_hosted|path)``, optional ``headers(Headers)``, ``version(http(Major, Minor))``, optional ``properties(Properties)``, optional ``connection_options(ConnectionOptions)``, ``payload_hash_mode(signed|unsigned)``, optional ``request_time(date_time(...))``, ``utc_offset_seconds(OffsetSeconds)``, and optional explicit ``amz_date(AmzDate)``.'
		],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Bucket`` is a variable' - instantiation_error,
			'``Key`` is a variable' - instantiation_error,
			'The version identifier in ``Source`` is a variable' - instantiation_error,
			'The bucket ``SourceBucket`` in ``Source`` is a variable' - instantiation_error,
			'The key ``SourceKey`` in ``Source`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Key`` is neither a variable nor an atom' - type_error(atom, 'Key'),
			'The version identifier in ``Source`` is neither a variable nor an atom' - type_error(atom, 'VersionId'),
			'The bucket ``SourceBucket`` in ``Source`` is neither a variable nor an atom' - type_error(atom, 'SourceBucket'),
			'The key ``SourceKey`` in ``Source`` is neither a variable nor an atom' - type_error(atom, 'SourceKey'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'``Source`` is a compound term but not a valid copy source term' - domain_error(s3_copy_source, 'Source'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'The version identifier in ``Source`` is an atom but not a valid version identifier' - domain_error(s3_version_id, 'VersionId'),
			'The bucket ``SourceBucket`` in ``Source`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'SourceBucket'),
			'The key ``SourceKey`` in ``Source`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'SourceKey'),
			'``Key`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'Key'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The response contains an S3 error, even if the HTTP status indicates success' - domain_error(s3_http_status, error('Code', s3_error('ErrorCode', 'Message', 'Properties'))),
			'The HTTP status is outside the 2xx range and no S3 error could be extracted' - domain_error(s3_http_status, error('Code', unknown)),
			'A successful HTTP response has neither a copy result body nor an ETag header' - domain_error(s3_http_status, error('Code', missing_copy_result)),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'The ``CopyObjectResult`` root or its ``ETag`` is missing, or an embedded error lacks ``Code`` or ``Message``' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code),
			'The request headers supply a header already set by ``Source``' - consistency_error(s3_client_options, x_amz_copy_source-'SourceValue', x_amz_copy_source-'HeaderValue'),
			'The copy operation needs a buffered XML response' - consistency_error(s3_client_options, copy_object, response_file('Path')),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'HTTP/1.0 requests cannot use chunked transfer encoding' - consistency_error(http_request_framing, version(http(1,0)), transfer_encoding([chunked])),
			'The process-backed connection requests ``verify_peer(true)`` with explicit or default TCP transport' - consistency_error(http_process_transport_connection_options, connection_transport(tcp), verify_peer(true))
		]
	]).

	:- public(presigned_get_object/4).
	:- mode(presigned_get_object(+atom, +atom, -atom, +list(compound)), zero_or_one_or_error).
	:- info(presigned_get_object/4, [
		comment is 'Generates a presigned URL for downloading an object with an external HTTP client. Fails if a header is not a name-value pair.',
		argnames is ['Bucket', 'Key', 'URL', 'Options'],
		remarks is [
			'Option ``credentials/1``' - 'Required access credentials as ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``.',
			'Option ``session_token/1``' - 'Optional session token for temporary credentials.',
			'Option ``region/1``' - 'AWS signing region and region for the default endpoint. It must match an explicit AWS regional endpoint. Defaults to ``eu-west-2``.',
			'Option ``endpoint/1``' - 'Optional custom S3-compatible endpoint URL.',
			'Option ``addressing_style/1``' - 'Endpoint addressing style, either ``virtual_hosted`` or ``path``. Defaults to ``virtual_hosted``.',
			'Option ``headers/1``' - 'Optional extra normalized request headers. When present they are signed into the URL and must be reproduced by the eventual caller.',
			'Option ``payload_hash_mode/1``' - 'Presigned URLs default to ``payload_hash_mode(unsigned)``. Use ``signed`` together with ``payload_hash/1`` to sign a precomputed payload hash.',
			'Option ``payload_hash/1``' - 'Precomputed hexadecimal SHA-256 payload hash required when ``payload_hash_mode(signed)`` is selected.',
			'Option ``request_time/1``' - 'Optional explicit local request time as ``date_time(Year, Month, Day, Hours, Minutes, Seconds)``.',
			'Option ``utc_offset_seconds/1``' - 'Offset in seconds east of UTC for a local clock or explicit local request time. Defaults to ``0``.',
			'Option ``amz_date/1``' - 'Optional explicit AWS SigV4 timestamp overriding any derived request time.',
			'Option ``expires/1``' - 'Presigned URL lifetime in seconds. Defaults to ``900`` and must not exceed ``604800``.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Key`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Key`` is neither a variable nor an atom' - type_error(atom, 'Key'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'``Key`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'Key'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'The expiration is not an integer between 1 and 604800 seconds' - domain_error(s3_presign_expires, 'Expires'),
			'The payload hash is not an atom of 64 hexadecimal digits' - domain_error(s3_payload_hash, 'Hash'),
			'Signed mode requires a payload hash' - domain_error(s3_presign_payload_hash, missing),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The ``content_type`` field specifies an invalid media type' - domain_error(http_media_type, 'MediaType'),
			'The ``content_type`` field specifies invalid media type parameters' - domain_error(http_parameters, 'Parameters'),
			'The ``content_length`` header cannot be parsed as a number' - syntax_error('BackendDependentArgument'),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'Unsigned mode was selected with a payload hash' - consistency_error(s3_presign_options, payload_hash_mode(unsigned), payload_hash('Hash'))
		]
	]).

	:- public(presigned_put_object/4).
	:- mode(presigned_put_object(+atom, +atom, -atom, +list(compound)), zero_or_one_or_error).
	:- info(presigned_put_object/4, [
		comment is 'Generates a presigned URL for uploading an object with an external HTTP client. Fails if a header is not a name-value pair.',
		argnames is ['Bucket', 'Key', 'URL', 'Options'],
		remarks is [
			'Option ``credentials/1``' - 'Required access credentials as ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``.',
			'Option ``session_token/1``' - 'Optional session token for temporary credentials.',
			'Option ``region/1``' - 'AWS signing region and region for the default endpoint. It must match an explicit AWS regional endpoint. Defaults to ``eu-west-2``.',
			'Option ``endpoint/1``' - 'Optional custom S3-compatible endpoint URL.',
			'Option ``addressing_style/1``' - 'Endpoint addressing style, either ``virtual_hosted`` or ``path``. Defaults to ``virtual_hosted``.',
			'Option ``headers/1``' - 'Optional extra normalized request headers. When present they are signed into the URL and must be reproduced by the eventual caller.',
			'Option ``payload_hash_mode/1``' - 'Presigned URLs default to ``payload_hash_mode(unsigned)``. Use ``signed`` together with ``payload_hash/1`` to sign a precomputed payload hash.',
			'Option ``payload_hash/1``' - 'Precomputed hexadecimal SHA-256 payload hash required when ``payload_hash_mode(signed)`` is selected.',
			'Option ``request_time/1``' - 'Optional explicit local request time as ``date_time(Year, Month, Day, Hours, Minutes, Seconds)``.',
			'Option ``utc_offset_seconds/1``' - 'Offset in seconds east of UTC for a local clock or explicit local request time. Defaults to ``0``.',
			'Option ``amz_date/1``' - 'Optional explicit AWS SigV4 timestamp overriding any derived request time.',
			'Option ``expires/1``' - 'Presigned URL lifetime in seconds. Defaults to ``900`` and must not exceed ``604800``.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Key`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Key`` is neither a variable nor an atom' - type_error(atom, 'Key'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'``Key`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'Key'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'The expiration is not an integer between 1 and 604800 seconds' - domain_error(s3_presign_expires, 'Expires'),
			'The payload hash is not an atom of 64 hexadecimal digits' - domain_error(s3_payload_hash, 'Hash'),
			'Signed mode requires a payload hash' - domain_error(s3_presign_payload_hash, missing),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in the ``headers/1`` option is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'The ``content_type`` field specifies an invalid media type' - domain_error(http_media_type, 'MediaType'),
			'The ``content_type`` field specifies invalid media type parameters' - domain_error(http_parameters, 'Parameters'),
			'The ``content_length`` header cannot be parsed as a number' - syntax_error('BackendDependentArgument'),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted)),
			'Unsigned mode was selected with a payload hash' - consistency_error(s3_presign_options, payload_hash_mode(unsigned), payload_hash('Hash'))
		]
	]).

	:- public(presigned_post_object/4).
	:- mode(presigned_post_object(+atom, +atom, -compound, +list(compound)), zero_or_one_or_error).
	:- info(presigned_post_object/4, [
		comment is 'Generates a ``post_form(URL, Fields)`` for an authenticated multipart/form-data POST to the bucket URL. Send every field in ``Fields`` followed by the file field. Fails if a header is not a name-value pair or the policy expiration cannot be formatted as an RFC 3339 timestamp.',
		argnames is ['Bucket', 'Key', 'Form', 'Options'],
		remarks is [
			'Option ``credentials/1``' - 'Required access credentials as ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``.',
			'Option ``session_token/1``' - 'Optional session token for temporary credentials.',
			'Option ``region/1``' - 'AWS signing region and region for the default endpoint. It must match an explicit AWS regional endpoint. Defaults to ``eu-west-2``.',
			'Option ``endpoint/1``' - 'Optional custom S3-compatible endpoint URL.',
			'Option ``addressing_style/1``' - 'Endpoint addressing style, either ``virtual_hosted`` or ``path``. Defaults to ``virtual_hosted``.',
			'Option ``headers/1``' - 'Optional normalized upload metadata (such as ``content_type`` or ``x_amz_meta_*``) to include as form fields and exact-match policy conditions.',
			'Option ``request_time/1``' - 'Optional explicit local request time as ``date_time(Year, Month, Day, Hours, Minutes, Seconds)``.',
			'Option ``utc_offset_seconds/1``' - 'Offset in seconds east of UTC for a local clock or explicit local request time. Defaults to ``0``.',
			'Option ``amz_date/1``' - 'Optional explicit AWS SigV4 timestamp overriding any derived request time.',
			'Option ``expires/1``' - 'Form policy lifetime in seconds. Defaults to ``900`` and must not exceed ``604800``.'
		],
		exceptions is [
			'``Bucket`` is a variable' - instantiation_error,
			'``Key`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Bucket`` is neither a variable nor an atom' - type_error(atom, 'Bucket'),
			'``Key`` is neither a variable nor an atom' - type_error(atom, 'Key'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Bucket`` is an atom but not a valid S3 bucket' - domain_error(s3_bucket, 'Bucket'),
			'``Key`` is an atom but not a valid S3 object key' - domain_error(s3_key, 'Key'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The endpoint ``Endpoint`` in ``Options`` is an atom but not a valid HTTP or HTTPS endpoint' - domain_error(s3_endpoint, 'Endpoint'),
			'The expiration is not an integer between 1 and 604800 seconds' - domain_error(s3_presign_expires, 'Expires'),
			'The payload hash is not an atom of 64 hexadecimal digits' - domain_error(s3_payload_hash, 'Hash'),
			'Signed payload mode was requested for a POST form' - domain_error(s3_post_option, payload_hash_mode(signed)),
			'A precomputed payload hash was supplied for a POST form' - domain_error(s3_post_option, payload_hash('Hash')),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name in the ``headers/1`` option is not an atom' - domain_error(s3_header_name, 'Name'),
			'A form field is unsupported, invalid, or duplicated' - domain_error(s3_post_field, 'Name'-'Value'),
			'The ``content_type`` field specifies an invalid media type' - domain_error(http_media_type, 'MediaType'),
			'The ``content_type`` field specifies invalid media type parameters' - domain_error(http_parameters, 'Parameters'),
			'The region differs from the AWS regional endpoint' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), region('Region')),
			'Virtual-hosted addressing requires a DNS name' - consistency_error(s3_endpoint_options, endpoint('Endpoint'), addressing_style(virtual_hosted)),
			'An AWS HTTPS endpoint requires path-style addressing for a dotted bucket name' - consistency_error(s3_endpoint_options, bucket('Bucket'), addressing_style(virtual_hosted))
		]
	]).

:- end_protocol.
