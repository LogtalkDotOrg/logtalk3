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


`open_ai`
=========

The `open_ai` library provides a portable OpenAI-compatible public non-admin
API surface. It uses the existing HTTP, REST, and OpenAPI libraries and
defaults to the `http_process_transport` transport for HTTPS and WSS support.

The library implements the OpenAI wire-format routing, client request
construction, OpenAPI document generation, and validation hooks. Server-side
model, file, tool, realtime, and media behavior is supplied by an
application backend object implementing `open_ai_backend_protocol`.

Requires a backend supporting sockets due to the library dependencies.


Loading
-------

To load the library, load the `loader.lgt` file:

	| ?- logtalk_load(open_ai(loader)).


Testing
-------

To test this library, load the `tester.lgt` file:

	| ?- logtalk_load(open_ai(tester)).


Current scope
-------------

- The catalog covers 103 operations from the pinned OpenAI OpenAPI `2.3.0`
  document. It excludes organization and project administration paths and
  the retired Assistants, Evals, Videos, and self-serve fine-tuning
  endpoints. [OpenAI deprecations](https://developers.openai.com/api/docs/deprecations#past-deprecations)
- Validation covers required request bodies, declared request and response
  media types, and the required `model` and `messages` fields for Chat
  Completions. Other payload schemas are permissive. Applications validate
  operation-specific data in their backend.
- Generated OpenAPI documents describe the query parameters declared in
  the pinned specification. Backends interpret and validate the query
  values in the `query_pairs/1` request property.


Basic client usage
------------------

	| ?- logtalk_load(open_ai(loader)).
	...

	| ?- open_ai_client::request(
			createResponse,
			[],
			content('application/json', json({model-'gpt-4.1', input-'Hello'})),
			Response,
			[api_key('sk-...')]
		 ).

See the `ollama_client` for a complete example of using this library.

With `request/6`, pass a caller-managed HTTP connection or pool as the first
argument to reuse it on subsequent calls. Configure connection options when
opening the connection or pool and use its transport for each request.
Use one source for each of the authorization, organization, and project
headers. A `base_url/1` override accepts an HTTP or HTTPS origin with an
optional path prefix. Use `query/1` to append query parameters.

File transfers
--------------

Pass a local file as `file(Path)` in a multipart file descriptor to upload
it directly from disk. For example, the body for a `createFile` request is
the following term.

	form_data([
		field(purpose, user_data, []),
		file(file, 'data.jsonl', 'application/octet-stream', file(Path), [])
	])

Use `file(Path, Offset, Length)` as the payload to upload a range of bytes.

For downloads, pass `response_file(Path)` with `request/5` or `request/6`.
A successful download is published at `Path` after the transfer completes.
Its response body is `content(MediaType, file(Path, 0, Length))`. HTTP
error responses are returned with their decoded bodies, and failed transfers
leave any existing destination file intact.


Server-Sent Events
------------------

For operations that return Server-Sent Events, use `open_stream/5`. A
Responses request uses a JSON body containing `stream- @true`.

	| ?- open_ai_client::open_stream(
			createResponse,
			[],
			content('application/json', json({model-Model, input-'Hello', stream- @true})),
			SSE,
			[api_key(Key)]
		 ).

Call `http_sse::receive(SSE, Event)` for each event. An `end_of_file` result
closes the handle. Call `http_sse::close(SSE)` to stop reading early.
If the server returns a `4xx` or `5xx` status while opening the stream, the
`domain_error(http_client_sse_response, Response)` exception carries the
status, headers, and body.


Basic server usage
------------------

Define a backend object implementing `open_ai_backend_protocol`:

	:- object(my_backend,
		implements(open_ai_backend_protocol)).

		handle_open_ai(OperationId, Request, Result) :-
			% inspect OperationId and Request, then return a REST result term
			Result = ok({operation-OperationId}).

	:- end_object.

The `handle_open_ai/3` predicate is expected to succeed once and return a REST
result term for both successful and application error outcomes. Plain failure is
treated as a backend contract violation by the server facade and is converted by
the REST dispatch layer into an unexpected server error response.

The server preserves the status, headers, and body of normalized `4xx` and
`5xx` responses from REST dispatch, including application errors returned as
`problem/4` or JSON results.

Then dispatch normalized HTTP requests through:

	open_ai_server(my_backend)::handle(Request, Response).

`open_ai_server/1` leaves authentication to the application or deployment.
To have the facade enforce Bearer authentication before calling the backend,
use `open_ai_server/2` with a verifier implementing
`http_oauth_verifier_protocol` and the options for
`http_oauth::protect_request/4`.

	Policy = bearer(my_verifier, [protected_resource('https://api.example.com/v1')]),
	open_ai_server(my_backend, Policy)::handle(Request, Response).

The local OpenAPI document advertises Bearer authentication when this policy
is configured. Generate the document with `open_api::document/2` using the
same server object that handles requests.

The server validates multipart uploads and negotiates the declared response
media types. A backend can read the negotiated `response_media_type/1`
request property when the operation declares concrete response media types.
It can return a normalized HTTP response with binary, file-backed, audio,
or event-stream content. When the negotiated type is `text/event-stream`,
successful responses must use that type. The server also checks successful
response media types against the client's `Accept` header. The backend
receives decoded values in the `path_params/1` request property.

To produce an SSE response incrementally, return
`event_stream(Handler, InitialState)` from `handle_open_ai/3`. The handler
implements `next/4` from `http_sse_service_handler_protocol`. Each call
returns the next state, a list of SSE records accepted by `http_sse::send/2`,
and either `continue` or `stop`. The server writes and flushes those records
before asking for another batch. For example, a backend can return
`event_stream(my_response_events, start)` for the following handler.

	:- object(my_response_events,
		implements(http_sse_service_handler_protocol)).

		next(start, complete, [event('response.output_text.delta', '{"delta":"Hello"}')], continue).
		next(complete, done, [event('response.completed', '{}')], stop).

	:- end_object.

The HTTP server calls `next/4` after sending the response headers. Return an
application error from `handle_open_ai/3` if it needs its own HTTP status.
Once streaming starts, a producer error ends the connection. HTTP/1.1 uses
chunked transfer encoding and HTTP/1.0 uses close delimiting.

A handler that holds resources between batches can implement
`close_stream(State)` and return those resources in the updated state.
The server calls it with the latest state on completion or after a producer
or write error, including when a client disconnects. HEAD requests and
responses discarded during validation call it with the initial state.
A handler can acquire resources in its first
`next/4` call so acquisition starts only when the server writes the body.
