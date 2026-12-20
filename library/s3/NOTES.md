________________________________________________________________________

This file is part of Logtalk <https://logtalk.org/>
SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
SPDX-License-Identifier: Apache-2.0

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
________________________________________________________________________


`s3`
====

Portable S3-compatible client library layered on top of the normalized
`http_client` stack. The current implementation focuses on general-purpose
bucket operations and AWS Signature Version 4 request signing.

The library depends on the contributed `xml_parser` parser to decode S3 XML
responses and wraps it behind the `s3_xml` adapter so the public API exposes
stable S3-specific terms instead of generic XML parse trees.

This library can be used with backend Prolog systems that support the
`sockets` library.


API documentation
-----------------

Open the [../../apis/library_index.html#s3](../../apis/library_index.html#s3)
link in a web browser.


Loading
-------

To load the library, load the `loader.lgt` file:

    | ?- logtalk_load(s3(loader)).


Testing
-------

To test this library, load the `tester.lgt` file:

    | ?- logtalk_load(s3(tester)).


Current scope
-------------

- `list_buckets/2`
- `head_bucket/3`
- `list_objects_v2/4`
- `head_object/4`
- `get_object/5`
- `presigned_get_object/4`
- `put_object/6`
- `presigned_put_object/4`
- `presigned_post_object/4`
- `delete_object/4`
- `copy_object/5`
- explicit session wrapper via `s3_session(_HTTPSocket_)`
- AWS Signature Version 4 request signing for service `s3`
- virtual-hosted and path-style endpoint generation
- direct support for custom S3-compatible endpoints such as MinIO


Basic usage
-----------

The default AWS region is `eu-west-2` (Europe, London). Supply
`region('us-east-1')` to keep targeting the previous default region. When
using an explicit AWS regional endpoint, specify its region if it differs
from the default.

The default HTTPS transport validates the server certificate and endpoint
identity. To trust a custom CA, supply an OpenSSL CA file in
`connection_options([openssl_arguments(['-CAfile', Path])])`.
When the library constructs an AWS endpoint for a bucket with dots in its
name, it defaults to path-style addressing for certificate compatibility.
Use `addressing_style(path)` for dotted buckets on AWS HTTPS endpoints and
for bucket operations on endpoints specified by IP address.

Bucket listings use pages of 1000 buckets by default on AWS endpoints.
Supply `max_buckets(Count)` to change the page size or request pagination
on the first call to another S3-compatible endpoint.

For typical file transfers, prefer the file-based arities.

- `get_object/5` downloads an object to a local file path and returns response
  metadata separately. With the standard HTTP transports, it stages the
  download in the parent directory of `File` and replaces the destination
  after the transfer succeeds. The parent directory must exist and be
  writable even when the destination file already exists and is writable.
- `put_object/6` uploads a local file path and returns the object ETag and
  response metadata separately. Keep the source file unchanged until the upload
  finishes.

Bucket listings and object copies read the XML response in memory. An
explicit `response_file/1` request property is incompatible with these
operations. For object copies, the `Source` argument sets `x-amz-copy-source`.

The `presigned_get_object/4` and `presigned_put_object/4`
predicates generate portable SigV4 query-string URLs
for external HTTP clients. They default to `UNSIGNED-PAYLOAD`, accept
`expires(Seconds)` with a maximum of `604800` seconds, support signed payloads
using `payload_hash_mode(signed)` plus `payload_hash(Hash)`, and sign any extra
request headers supplied using `headers/1`.

`presigned_post_object/4` returns `post_form(URL, Fields)` with a signed
policy. Submit each `Name-Value` pair as a field in a multipart/form-data
POST to the bucket URL, followed by the `file` field. The POST policy
supports `expires/1` and can bind upload metadata supplied in `headers/1`.

Result terms for the predicates returning a `Result` argument are:

- `delete_object/4` -> `delete_result(Properties)`
- `copy_object/5` -> `copy_result(ETag, Properties)`

List buckets using the default TLS-capable transport:

    | ?- s3_client::list_buckets(
             Buckets,
             [
                 credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
                 amz_date('20240627T120000Z')
             ]
         ).

Download `report.txt` from a custom S3-compatible endpoint into a local file:

    | ?- s3_client::get_object(
            photos,
            'report.txt',
            'report.txt',
            Properties,
            [
                 endpoint('http://127.0.0.1:9000'),
                 addressing_style(path),
                 credentials(access_key_id('minioadmin'), secret_access_key('minioadmin')),
                 amz_date('20240627T120000Z')
             ]
         ).

Upload the same local `report.txt` file to the same custom endpoint:

    | ?- s3_client::put_object(
            photos,
            'report.txt',
            'report.txt',
            ETag,
            Properties,
            [
                endpoint('http://127.0.0.1:9000'),
                addressing_style(path),
                credentials(access_key_id('minioadmin'), secret_access_key('minioadmin')),
                amz_date('20240627T120000Z')
            ]
         ).

Use an explicit session handle to carry defaults and reuse connections.
Sessions keep separate connection pools for each endpoint and set of
connection options. Each session retains up to eight idle pools, closing
the least recently used idle pool as needed. Other sessions can continue
while that pool closes. Later exchanges retry failed closes one at a time.
Pools with requests in progress remain available until those requests finish.

`close/1` throws `permission_error(close, s3_session, Session)` while the
session has an active HTTP exchange or is closing an idle pool. The session
remains open, and callers can retry once the operation finishes.

Closing a session closes its pools:

    | ?- s3_session(http_process_transport)::open(
             Session,
             [
                 region('eu-west-1'),
                 credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
                 amz_date('20240627T120000Z')
             ]
         ),
         s3_session(http_process_transport)::list_buckets(Session, Buckets, []),
         s3_session(http_process_transport)::close(Session).

Generate a presigned download URL for `report.txt`:

    | ?- s3_client::presigned_get_object(
            photos,
            'report.txt',
            URL,
            [
                region('eu-west-1'),
                credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
                amz_date('20240627T120000Z'),
                expires(600)
            ]
         ).

Generate a presigned upload URL for the same `report.txt` object:

    | ?- s3_client::presigned_put_object(
            photos,
            'report.txt',
            URL,
            [
                endpoint('http://127.0.0.1:9000'),
                addressing_style(path),
                credentials(access_key_id('minioadmin'), secret_access_key('minioadmin')),
                headers([content_type-'text/plain']),
                amz_date('20240627T120000Z'),
                expires(300)
            ]
         ).

Generate a presigned POST form for the same `report.txt` object:

    | ?- s3_client::presigned_post_object(
            photos,
            'report.txt',
            post_form(URL, Fields),
            [
                endpoint('http://127.0.0.1:9000'),
                addressing_style(path),
                credentials(access_key_id('minioadmin'), secret_access_key('minioadmin')),
                amz_date('20240627T120000Z'),
                expires(300)
            ]
         ).

Generate a presigned URL that signs a precomputed SHA-256 payload hash:

    | ?- s3_client::presigned_put_object(
            photos,
            'report.txt',
            URL,
            [
                region('eu-west-1'),
                credentials(access_key_id('AKIDEXAMPLE'), secret_access_key('secret')),
                amz_date('20240627T120000Z'),
                payload_hash_mode(signed),
                payload_hash('2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824')
            ]
         ).

When using signed extra headers such as `content_type-'text/plain'`, the
eventual HTTP client must send the same headers when dereferencing the URL.


Migrating presigned POST uploads
--------------------------------

Presigned POST uploads now use a signed form policy. Update calls to
`s3_client::presigned_post_object/4` and `s3_session::presigned_post_object/5`
as follows.

1. Match the return value as `post_form(URL, Fields)`.
2. Remove `payload_hash_mode(signed)` and `payload_hash/1` from the POST
   options. Either option raises `domain_error(s3_post_option, Option)`.
   If a shared session defaults to `payload_hash_mode(signed)`, pass
   `payload_hash_mode(unsigned)` in the POST call to override that default.
3. Send a `multipart/form-data` POST to `URL`. Include each `Name-Value`
   pair from `Fields` as a form field, followed by the `file` field.


Current limitations
-------------------

- Signing assumes UTC by default (`utc_offset_seconds(0)`). If the system clock
  or an explicit `request_time/1` uses local time outside UTC, you **must**
  supply the offset in seconds east of UTC with `utc_offset_seconds/1`.
- Multipart uploads are not implemented yet.
- S3 Express / directory bucket APIs are outside the current scope.
- On backends without full Unicode support, object keys and listing filters
  are limited to characters the backend can represent. A single key with an
  unrepresentable character can make `list_objects_v2/4` fail with
  `representation_error(character_code)`, even with `encoding_type(url)`.
- The Prolog backend may expand local upload and download paths. Use filenames
  without wildcard patterns or environment-variable references for these transfers.
- Publishing a file-backed download can replace a destination symlink with
  a regular file at the link's path.
- The replacement carries the temporary file's ownership and permissions,
  including any inherited ACL. The process's umask and the destination
  directory's ACL can affect access during the transfer and after
  replacement.
