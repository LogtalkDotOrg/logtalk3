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


:- object(s3_signing,
	imports(options)).

	:- info([
		version is 2:0:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'AWS Signature Version 4 helpers specialized for S3.'
	]).

	:- public(payload_hash/2).
	:- mode(payload_hash(+nonvar, -atom), one_or_error).
	:- info(payload_hash/2, [
		comment is 'Returns the hexadecimal SHA-256 payload hash for a request body, including ``empty``. File payloads are ``file(Path)`` for a whole file or ``file(Path, Offset, Length)`` for a byte range. Body encoding can also raise exceptions from the registered HTTP body codec.',
		argnames is ['Body', 'Hash'],
		exceptions is [
			'``Body`` is not a supported request body' - domain_error(http_body, 'Body'),
			'The range ``file(Path, Offset, Length)`` extends past the end of the file' - domain_error(http_body_file_range, file('Path', 'Offset', 'Length')),
			'The file ``Path`` cannot be opened for reading' - permission_error(open, source_sink, 'Path'),
			'No registered HTTP body codec exists for the body media type when codec-based encoding is required' - existence_error(http_body_codec, 'MediaType'),
			'The file ``Path`` specified by ``file(Path)`` does not exist' - existence_error(file, 'Path'),
			'The file ``Path`` does not exist when opened for hashing' - existence_error(source_sink, 'Path'),
			'The body cannot be serialized as wire bytes' - representation_error(byte)
		]
	]).

	:- public(canonical_query/2).
	:- mode(canonical_query(+list(pair), -atom), one_or_error).
	:- info(canonical_query/2, [
		comment is 'Returns the canonical AWS SigV4 query string for the given name-value pairs.',
		argnames is ['Pairs', 'Query'],
		exceptions is [
			'The suffix ``RemainingPairs`` of ``Pairs`` is not a valid list of canonical query pairs' - domain_error(s3_query_pairs, 'RemainingPairs'),
			'A component ``Value`` of a pair in ``Pairs`` is neither an atom nor a number' - domain_error(s3_query_component, 'Value')
		]
	]).

	:- public(canonical_request/6).
	:- mode(canonical_request(+atom, +atom, +list(pair), +list(compound), +atom, -atom), zero_or_one_or_error).
	:- info(canonical_request/6, [
		comment is 'Builds the canonical request string for the given method, URI, query pairs, signed headers, and payload hash. Fails if ``Method`` is not ``get``, ``head``, ``put``, ``post``, or ``delete``, or if a header is not a name-value pair.',
		argnames is ['Method', 'CanonicalURI', 'QueryPairs', 'Headers', 'PayloadHash', 'CanonicalRequest'],
		exceptions is [
			'The suffix ``RemainingPairs`` of ``QueryPairs`` is not a valid list of canonical query pairs' - domain_error(s3_query_pairs, 'RemainingPairs'),
			'A component ``Value`` of a pair in ``QueryPairs`` is neither an atom nor a number' - domain_error(s3_query_component, 'Value'),
			'A header name in ``Headers`` is not an atom' - domain_error(s3_header_name, 'Name'),
			'The ``content_type`` field specifies an invalid media type' - domain_error(http_media_type, 'MediaType'),
			'The ``content_type`` field specifies invalid media type parameters' - domain_error(http_parameters, 'Parameters'),
			'The ``content_length`` header cannot be parsed as a number' - syntax_error('BackendDependentArgument')
		]
	]).

	:- public(sign_request/8).
	:- mode(sign_request(+atom, +atom, +atom, +list(pair), +nonvar, +list(compound), -list(compound), +list(compound)), zero_or_one_or_error).
	:- info(sign_request/8, [
		comment is 'Signs an S3 request and returns the final normalized header list. File payloads are ``file(Path)`` for a whole file or ``file(Path, Offset, Length)`` for a byte range. Fails if ``Method`` is not ``get``, ``head``, ``put``, ``post``, or ``delete``, or if a header is not a name-value pair.',
		argnames is [
			'Method', 'HostHeader', 'CanonicalURI', 'QueryPairs', 'Body', 'Headers', 'SignedHeaders',
			'Options'
		],
		remarks is [
			'Option ``credentials/1``' - 'Required access credentials as ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``.',
			'Option ``session_token/1``' - 'Optional session token for temporary credentials.',
			'Option ``region/1``' - 'AWS region for the credential scope. Defaults to ``eu-west-2``.',
			'Option ``payload_hash_mode/1``' - 'Payload signing mode, either ``signed`` or ``unsigned``. Defaults to ``signed``.',
			'Option ``request_time/1``' - 'Optional explicit local request time as ``date_time(Year, Month, Day, Hours, Minutes, Seconds)``.',
			'Option ``utc_offset_seconds/1``' - 'Offset in seconds east of UTC for a local clock or explicit local request time. Defaults to ``0``.',
			'Option ``amz_date/1``' - 'Optional explicit AWS SigV4 timestamp overriding any derived request time.'
		],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Options`` is missing valid credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in ``Headers`` is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in ``Headers`` is not an atom' - domain_error(s3_header_name, 'Name'),
			'The ``content_type`` field specifies an invalid media type' - domain_error(http_media_type, 'MediaType'),
			'The ``content_type`` field specifies invalid media type parameters' - domain_error(http_parameters, 'Parameters'),
			'The suffix ``RemainingPairs`` of ``QueryPairs`` is not a valid list of canonical query pairs' - domain_error(s3_query_pairs, 'RemainingPairs'),
			'A component ``Value`` of a pair in ``QueryPairs`` is neither an atom nor a number' - domain_error(s3_query_component, 'Value'),
			'``Body`` is not a supported request body' - domain_error(http_body, 'Body'),
			'The range ``file(Path, Offset, Length)`` extends past the end of the file' - domain_error(http_body_file_range, file('Path', 'Offset', 'Length')),
			'The file ``Path`` cannot be opened for reading' - permission_error(open, source_sink, 'Path'),
			'No registered HTTP body codec exists for the body media type when codec-based encoding is required' - existence_error(http_body_codec, 'MediaType'),
			'The file ``Path`` specified by ``file(Path)`` does not exist' - existence_error(file, 'Path'),
			'The file ``Path`` does not exist when opened for hashing' - existence_error(source_sink, 'Path'),
			'The body cannot be serialized as wire bytes' - representation_error(byte),
			'The ``content_length`` header cannot be parsed as a number' - syntax_error('BackendDependentArgument')
		]
	]).

	:- public(presigned_query_pairs/7).
	:- mode(presigned_query_pairs(+atom, +atom, +atom, +list(pair), +list(compound), -list(pair), +list(compound)), zero_or_one_or_error).
	:- info(presigned_query_pairs/7, [
		comment is 'Signs an S3 request for query-string authentication and returns the final canonical query pairs, including the signature. Fails if ``Method`` is not ``get``, ``head``, ``put``, ``post``, or ``delete``, or if a header is not a name-value pair.',
		argnames is ['Method', 'HostHeader', 'CanonicalURI', 'QueryPairs', 'Headers', 'SignedQueryPairs', 'Options'],
		remarks is [
			'Option ``credentials/1``' - 'Required access credentials as ``credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))``.',
			'Option ``session_token/1``' - 'Optional session token for temporary credentials. It is emitted as the ``X-Amz-Security-Token`` query parameter.',
			'Option ``region/1``' - 'AWS region for the credential scope. Defaults to ``eu-west-2``.',
			'Option ``payload_hash_mode/1``' - 'Presigned URLs default to ``unsigned`` payload hashing and use ``UNSIGNED-PAYLOAD``. Use ``signed`` together with ``payload_hash/1`` to sign a precomputed payload hash.',
			'Option ``payload_hash/1``' - 'Precomputed hexadecimal SHA-256 payload hash required when ``payload_hash_mode(signed)`` is selected.',
			'Option ``request_time/1``' - 'Optional explicit local request time as ``date_time(Year, Month, Day, Hours, Minutes, Seconds)``.',
			'Option ``utc_offset_seconds/1``' - 'Offset in seconds east of UTC for a local clock or explicit local request time. Defaults to ``0``.',
			'Option ``amz_date/1``' - 'Optional explicit AWS SigV4 timestamp overriding any derived request time.',
			'Option ``expires/1``' - 'Presigned URL lifetime in seconds. Defaults to ``900`` and must not exceed ``604800``.'
		],
		exceptions is [
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid presigning option' - domain_error(s3_presign_option, 'Option'),
			'The expiration is not an integer between 1 and 604800 seconds' - domain_error(s3_presign_expires, 'Expires'),
			'The payload hash is not an atom of 64 hexadecimal digits' - domain_error(s3_payload_hash, 'Hash'),
			'Signed mode requires a payload hash' - domain_error(s3_presign_payload_hash, missing),
			'``Options`` is missing valid credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name ``Name`` in ``Headers`` is reserved for the signer' - domain_error(s3_managed_header, 'Name'),
			'A header name in ``Headers`` is not an atom' - domain_error(s3_header_name, 'Name'),
			'The ``content_type`` field specifies an invalid media type' - domain_error(http_media_type, 'MediaType'),
			'The ``content_type`` field specifies invalid media type parameters' - domain_error(http_parameters, 'Parameters'),
			'The suffix ``RemainingPairs`` of ``QueryPairs`` is not a valid list of canonical query pairs' - domain_error(s3_query_pairs, 'RemainingPairs'),
			'A component ``Value`` of a pair in ``QueryPairs`` is neither an atom nor a number' - domain_error(s3_query_component, 'Value'),
			'The ``content_length`` header cannot be parsed as a number' - syntax_error('BackendDependentArgument'),
			'Unsigned mode was selected with a payload hash' - consistency_error(s3_presign_options, payload_hash_mode(unsigned), payload_hash('Hash'))
		]
	]).

	:- public(presigned_post_fields/5).
	:- mode(presigned_post_fields(+atom, +atom, +list(pair), -list(pair), +list(compound)), zero_or_one_or_error).
	:- info(presigned_post_fields/5, [
		comment is 'Builds the form fields and signed policy for an authenticated S3 POST upload. Fails if a header is not a name-value pair or the policy expiration cannot be formatted as an RFC 3339 timestamp.',
		argnames is ['Bucket', 'Key', 'Headers', 'Fields', 'Options'],
		exceptions is [
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid presigning option' - domain_error(s3_presign_option, 'Option'),
			'The expiration is not an integer between 1 and 604800 seconds' - domain_error(s3_presign_expires, 'Expires'),
			'The payload hash is not an atom of 64 hexadecimal digits' - domain_error(s3_payload_hash, 'Hash'),
			'Signed payload mode was requested for a POST form' - domain_error(s3_post_option, payload_hash_mode(signed)),
			'A precomputed payload hash was supplied for a POST form' - domain_error(s3_post_option, payload_hash('Hash')),
			'``Options`` does not include credentials' - domain_error(s3_credentials, missing),
			'The signing timestamp is invalid' - domain_error(s3_amz_date, 'AmzDate'),
			'The request date and time cannot be converted to a signing timestamp' - domain_error(s3_request_time, 'DateTime'),
			'A header name in ``Headers`` is not an atom' - domain_error(s3_header_name, 'Name'),
			'A form field is unsupported, invalid, or duplicated' - domain_error(s3_post_field, 'Name'-'Value'),
			'The ``content_type`` field specifies an invalid media type' - domain_error(http_media_type, 'MediaType'),
			'The ``content_type`` field specifies invalid media type parameters' - domain_error(http_parameters, 'Parameters')
		]
	]).

	:- uses(date, [
		date_time_to_unix/2, format_date_time/4, unix_to_date_time/2, valid_date_time/1
	]).

	:- uses(hmac, [
		digest/4, hex_digest/4
	]).

	:- uses(http_core, [
		generate_body/3, header_wire_value/3
	]).

	:- uses(list, [
		append/2, append/3, length/2, member/2
	]).

	:- uses(os, [
		date_time/7, file_size/2
	]).

	:- uses(term_io, [
		write_term_to_atom/3
	]).

	:- uses(user, [
		atomic_list_concat/2, atomic_list_concat/3
	]).

	payload_hash(Body, Hash) :-
		prepare_signing_body(Body, HTTPBody),
		http_payload_hash(HTTPBody, Hash).

	prepare_signing_body(Body, HTTPBody) :-
		(	nonvar(Body),
			Body = content(MediaType, Payload),
			nonvar(Payload) ->
			(	Payload = file(Path) ->
				http_core::request(put, origin('/'), http(1, 1), [], content(MediaType, file(Path, 0, 0)), [], _),
				file_size(Path, Length),
				HTTPBody = content(MediaType, file(Path, 0, Length))
			;	Payload = file(_, _) ->
				domain_error(http_body, Body)
			;	HTTPBody = Body
			)
		;	HTTPBody = Body
		).

	http_payload_hash(Body, Hash) :-
		nonvar(Body),
		Body = content(_, File),
		nonvar(File),
		File = file(Path, Offset, Length),
		!,
		http_core::request(put, origin('/'), http(1, 1), [], Body, [], _),
		open(Path, read, Stream, [type(binary)]),
		(	catch(
				(	skip_file_prefix(Stream, Offset, File),
					new_payload_hash(State),
					hash_file_chunks(Stream, Length, File, State, Hash)
				),
				Error,
				(close(Stream), throw(Error))
			) ->
			close(Stream)
		;	close(Stream),
			fail
		).
	http_payload_hash(Body, Hash) :-
		http_core::generate_body(bytes(Bytes), Body, []),
		sha256::hash(Bytes, Hash).

	skip_file_prefix(_, 0, _) :-
		!.
	skip_file_prefix(Stream, Offset, File) :-
		ChunkLength is min(Offset, 8192),
		read_file_chunk(Stream, ChunkLength, File, _),
		Remaining is Offset - ChunkLength,
		skip_file_prefix(Stream, Remaining, File).

	hash_file_chunks(_, 0, _, State, Hash) :-
		!,
		final_payload_hash(State, Hash).
	hash_file_chunks(Stream, Length, File, State0, Hash) :-
		ChunkLength is min(Length, 8192),
		hash_file_chunk(Stream, ChunkLength, File, State0, State),
		Remaining is Length - ChunkLength,
		hash_file_chunks(Stream, Remaining, File, State, Hash).

	hash_file_chunk(Stream, Length, File, State0, State) :-
		read_file_chunk(Stream, Length, File, Data),
		update_payload_hash(State0, Data, State).

	read_file_chunk(_, 0, _, []) :-
		!.
	read_file_chunk(Stream, Length, File, [Byte| Bytes]) :-
		get_byte(Stream, Byte),
		(	Byte =:= -1 ->
			domain_error(http_body_file_range, File)
		;	Remaining is Length - 1,
			read_file_chunk(Stream, Remaining, File, Bytes)
		).

	new_payload_hash(State) :-
		sha256::new_hash_state(State).

	update_payload_hash(State0, Bytes, State) :-
		sha256::update_hash_state(State0, Bytes, State).

	final_payload_hash(State, Hash) :-
		sha256::final_hash_state(State, Hash).

	canonical_query(Pairs, Query) :-
		valid_query_pairs(Pairs),
		findall(
			EncodedName-EncodedValue,
			(
				member(Name-Value, Pairs),
				query_component_atom(Name, NameAtom),
				query_component_atom(Value, ValueAtom),
				percent_encode_atom(NameAtom, false, EncodedName),
				percent_encode_atom(ValueAtom, false, EncodedValue)
			),
			EncodedPairs
		),
		sort_pairs(EncodedPairs, SortedPairs),
		canonical_query_string(SortedPairs, Query).

	canonical_request(Method, CanonicalURI, QueryPairs, Headers, PayloadHash, CanonicalRequest) :-
		valid_method(Method),
		canonical_query(QueryPairs, CanonicalQuery),
		canonical_headers(Headers, CanonicalHeaders, SignedHeaders),
		method_atom(Method, MethodAtom),
		atomic_list_concat([
			MethodAtom,
			CanonicalURI,
			CanonicalQuery,
			CanonicalHeaders,
			SignedHeaders,
			PayloadHash
		], '\n', CanonicalRequest).

	sign_request(Method, HostHeader, CanonicalURI, QueryPairs, Body, Headers0, Headers, Options) :-
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		valid_method(Method),
		reject_managed_headers(Headers0),
		credentials(MergedOptions, AccessKeyId, SecretAccessKey),
		region(MergedOptions, Region),
		prepare_signing_body(Body, HTTPBody),
		resolve_payload_hash(HTTPBody, MergedOptions, PayloadHash),
		resolve_amz_date(MergedOptions, AmzDate, DateStamp),
		session_token_header(MergedOptions, TokenHeaders),
		append([
			[host-HostHeader, x_amz_date-AmzDate, x_amz_content_sha256-PayloadHash],
			TokenHeaders,
			Headers0
		], UnsignedHeaders),
		canonical_request(Method, CanonicalURI, QueryPairs, UnsignedHeaders, PayloadHash, CanonicalRequest),
		canonical_headers(UnsignedHeaders, _CanonicalHeaders, SignedHeadersAtom),
		credential_scope(DateStamp, Region, Scope),
		string_to_sign(AmzDate, Scope, CanonicalRequest, StringToSign),
		signature(SecretAccessKey, DateStamp, Region, StringToSign, Signature),
		authorization_header(AccessKeyId, Scope, SignedHeadersAtom, Signature, Authorization),
		Headers = [authorization-Authorization| UnsignedHeaders].

	presigned_query_pairs(Method, HostHeader, CanonicalURI, QueryPairs0, Headers0, QueryPairs, Options) :-
		check_presign_options(Options),
		valid_method(Method),
		reject_managed_headers(Headers0),
		credentials(Options, AccessKeyId, SecretAccessKey),
		region(Options, Region),
		resolve_presigned_payload_hash(Options, PayloadHash),
		resolve_amz_date(Options, AmzDate, DateStamp),
		resolve_presign_expires(Options, Expires),
		SignedRequestHeaders = [host-HostHeader| Headers0],
		canonical_headers(SignedRequestHeaders, _CanonicalHeaders, SignedHeadersAtom),
		credential_scope(DateStamp, Region, Scope),
		presign_parameters(AccessKeyId, Scope, AmzDate, Expires, SignedHeadersAtom, Options, SigningParameters),
		append(QueryPairs0, SigningParameters, UnsignedQueryPairs),
		canonical_request(Method, CanonicalURI, UnsignedQueryPairs, SignedRequestHeaders, PayloadHash, CanonicalRequest),
		string_to_sign(AmzDate, Scope, CanonicalRequest, StringToSign),
		signature(SecretAccessKey, DateStamp, Region, StringToSign, Signature),
		append(UnsignedQueryPairs, ['X-Amz-Signature'-Signature], QueryPairs).

	presigned_post_fields(Bucket, Key, Headers, Fields, Options) :-
		check_presign_options(Options),
		(	^^option(payload_hash_mode(signed), Options) ->
			domain_error(s3_post_option, payload_hash_mode(signed))
		;	^^option(payload_hash(Hash), Options) ->
			domain_error(s3_post_option, payload_hash(Hash))
		;	true
		),
		credentials(Options, AccessKey, SecretKey),
		region(Options, Region),
		resolve_amz_date(Options, AmzDate, DateStamp),
		resolve_presign_expires(Options, Expires),
		credential_scope(DateStamp, Region, Scope),
		atom_concat(AccessKey, '/', CredentialPrefix),
		atom_concat(CredentialPrefix, Scope, Credential),
		post_form_metadata(Headers, Metadata),
		(	^^option(session_token(Token), Options) ->
			TokenFields = ['x-amz-security-token'-Token]
		;	TokenFields = []
		),
		append([
			[key-Key, 'x-amz-algorithm'-'AWS4-HMAC-SHA256', 'x-amz-credential'-Credential, 'x-amz-date'-AmzDate],
			TokenFields,
			Metadata
		], PolicyFields),
		post_policy_conditions([bucket-Bucket| PolicyFields], Conditions),
		amz_date_time(AmzDate, DateTime),
		date_time_to_unix(DateTime, IssuedAt),
		ExpirationTime is IssuedAt + Expires,
		unix_to_date_time(ExpirationTime, ExpirationDate),
		format_date_time(ExpirationDate, 0, rfc3339, Expiration),
		json(atom)::generate(codes(PolicyCodes), {expiration-Expiration, conditions-Conditions}),
		utf_8::codes_to_bytes(PolicyCodes, PolicyBytes),
		base64::generate(atom(Policy), PolicyBytes),
		signature(SecretKey, DateStamp, Region, Policy, Signature),
		append(PolicyFields, [policy-Policy, 'x-amz-signature'-Signature], Fields).

	post_form_metadata([], []).
	post_form_metadata([Name-Value| Headers], [Field-WireValue| Fields]) :-
		validate_header_name(Name),
		post_form_field_name(Name, Field),
		(	post_metadata_field(Field), header_wire_value(Name, Value, WireValue) ->
			post_form_metadata(Headers, Fields),
			(	member(Field-_, Fields) ->
				domain_error(s3_post_field, Name-Value)
			;	true
			)
		;	domain_error(s3_post_field, Name-Value)
		).

	post_form_field_name(success_action_redirect, success_action_redirect) :-
		!.
	post_form_field_name(success_action_status, success_action_status) :-
		!.
	post_form_field_name(Name, Field) :-
		header_name_atom(Name, Field).

	post_metadata_field(Field) :-
		(	sub_atom(Field, 0, 11, _, 'x-amz-meta-') ->
			true
		;	member(Field, [
				'acl', 'cache-control', 'content-type', 'content-disposition', 'content-encoding',
				'expires', 'success_action_redirect', 'success_action_status',
				'x-amz-storage-class', 'x-amz-website-redirect-location'
			])
		).

	post_policy_conditions([], []).
	post_policy_conditions([Name-Value| Fields], [{Name-Value}| Conditions]) :-
		post_policy_conditions(Fields, Conditions).

	resolve_payload_hash(_Body, Options, 'UNSIGNED-PAYLOAD') :-
		^^option(payload_hash_mode(unsigned), Options),
		!.
	resolve_payload_hash(Body, _Options, PayloadHash) :-
		http_payload_hash(Body, PayloadHash).

	resolve_presigned_payload_hash(Options, PayloadHash) :-
		^^option(payload_hash_mode(signed), Options),
		!,
		(	^^option(payload_hash(PayloadHash), Options) ->
			true
		;	domain_error(s3_presign_payload_hash, missing)
		).
	resolve_presigned_payload_hash(Options, 'UNSIGNED-PAYLOAD') :-
		\+ ^^option(payload_hash(_), Options),
		!.
	resolve_presigned_payload_hash(Options, _PayloadHash) :-
		^^option(payload_hash(PayloadHash), Options),
		consistency_error(s3_presign_options, payload_hash_mode(unsigned), payload_hash(PayloadHash)).

	resolve_amz_date(Options, AmzDate, DateStamp) :-
		(	^^option(amz_date(AmzDate0), Options) ->
			validate_amz_date(AmzDate0),
			AmzDate = AmzDate0
		;	(	^^option(request_time(DateTime), Options) ->
				true
			;	date_time(Year, Month, Day, Hours, Minutes, Seconds, _),
				DateTime = date_time(Year, Month, Day, Hours, Minutes, Seconds)
			),
			local_request_time(DateTime, Options, UTCDateTime),
			format_amz_date(UTCDateTime, AmzDate)
		),
		amz_date_stamp(AmzDate, DateStamp).

	local_request_time(DateTime, Options, UTCDateTime) :-
		(	^^option(utc_offset_seconds(Offset), Options) ->
			true
		;	default_option(utc_offset_seconds(Offset))
		),
		(	Offset =:= 0 ->
			UTCDateTime = DateTime
		;	date_time_to_unix(DateTime, LocalTime) ->
			Time is LocalTime - Offset,
			unix_to_date_time(Time, UTCDateTime)
		;	domain_error(s3_request_time, DateTime)
		).

	session_token_header(Options, [x_amz_security_token-Token]) :-
		^^option(session_token(Token), Options),
		!.
	session_token_header(_Options, []).

	resolve_presign_expires(Options, Expires) :-
		(	^^option(expires(Expires0), Options) ->
			validate_presign_expires(Expires0),
			Expires = Expires0
		;	Expires = 900
		).

	presign_parameters(AccessKeyId, Scope, AmzDate, Expires, SignedHeaders, Options, Parameters) :-
		atomic_list_concat([AccessKeyId, '/', Scope], Credential),
		session_token_query_pair(Options, TokenParameters),
		Parameters = [
			'X-Amz-Algorithm'-'AWS4-HMAC-SHA256',
			'X-Amz-Credential'-Credential,
			'X-Amz-Date'-AmzDate,
			'X-Amz-Expires'-Expires,
			'X-Amz-SignedHeaders'-SignedHeaders
			| TokenParameters
		].

	session_token_query_pair(Options, ['X-Amz-Security-Token'-Token]) :-
		^^option(session_token(Token), Options),
		!.
	session_token_query_pair(_Options, []).

	canonical_headers(Headers, CanonicalHeaders, SignedHeadersAtom) :-
		header_name_values(Headers, NameValuePairs),
		sort_pairs(NameValuePairs, SortedPairs),
		merge_header_values(SortedPairs, MergedPairs),
		canonical_header_lines(MergedPairs, CanonicalHeaderLines),
		atomic_list_concat(CanonicalHeaderLines, '\n', CanonicalHeaderBlock0),
		atom_concat(CanonicalHeaderBlock0, '\n', CanonicalHeaders),
		signed_header_names(MergedPairs, SignedHeadersAtom).

	canonical_query_string([], '') :-
		!.
	canonical_query_string([Name-Value| Pairs], Query) :-
		findall(
			Pair,
			(
				member(PairName-PairValue, [Name-Value| Pairs]),
				atomic_list_concat([PairName, '=', PairValue], Pair)
			),
			QueryPairs
		),
		atomic_list_concat(QueryPairs, '&', Query).

	header_name_values([], []).
	header_name_values([Name-Value| Headers], [NormalizedName-NormalizedValue| Pairs]) :-
		validate_header_name(Name),
		header_name_atom(Name, NormalizedName),
		(	header_wire_value(Name, Value, WireValue) ->
			true
		;	header_value_atom(Value, WireValue)
		),
		atom_codes(WireValue, Codes),
		skip_header_spaces(Codes, Trimmed),
		canonical_header_value(Trimmed, NormalizedCodes),
		atom_codes(NormalizedValue, NormalizedCodes),
		header_name_values(Headers, Pairs).

	skip_header_spaces([Code| Codes], Rest) :-
		header_space(Code),
		!,
		skip_header_spaces(Codes, Rest).
	skip_header_spaces(Codes, Codes).

	canonical_header_value([], []).
	canonical_header_value([Code| Codes], Normalized) :-
		(	header_space(Code) ->
			skip_header_spaces(Codes, Rest),
			(	Rest == [] ->
				Normalized = []
			;	Normalized = [32| Tail],
				canonical_header_value(Rest, Tail)
			)
		;	Normalized = [Code| Tail],
			canonical_header_value(Codes, Tail)
		).

	header_space(32).
	header_space(9).

	merge_header_values([], []).
	merge_header_values([Name-Value| Pairs], [Name-Joined| Merged]) :-
		take_header_values(Pairs, Name, Values, Rest),
		atomic_list_concat([Value| Values], ',', Joined),
		merge_header_values(Rest, Merged).

	take_header_values([Name-Value| Pairs], Name, [Value| Values], Rest) :-
		!,
		take_header_values(Pairs, Name, Values, Rest).
	take_header_values(Pairs, _, [], Pairs).

	canonical_header_lines([], []).
	canonical_header_lines([Name-Value| Pairs], [Line| Lines]) :-
		atomic_list_concat([Name, ':', Value], Line),
		canonical_header_lines(Pairs, Lines).

	signed_header_names([], '').
	signed_header_names([Name-_| Pairs], SignedHeaders) :-
		findall(HeaderName, member(HeaderName-_, [Name-_| Pairs]), Names),
		atomic_list_concat(Names, ';', SignedHeaders).

	string_to_sign(AmzDate, Scope, CanonicalRequest, StringToSign) :-
		atom_codes(CanonicalRequest, CanonicalRequestCodes),
		utf_8::codes_to_bytes(CanonicalRequestCodes, CanonicalRequestBytes),
		sha256::hash(CanonicalRequestBytes, CanonicalRequestHash),
		atomic_list_concat([
			'AWS4-HMAC-SHA256',
			AmzDate,
			Scope,
			CanonicalRequestHash
		], '\n', StringToSign).

	signature(SecretAccessKey, DateStamp, Region, StringToSign, Signature) :-
		atom_concat('AWS4', SecretAccessKey, SecretPrefix),
		atom_codes(SecretPrefix, SecretPrefixCodes),
		atom_codes(DateStamp, DateStampCodes),
		atom_codes(Region, RegionCodes),
		atom_codes(s3, ServiceCodes),
		atom_codes('aws4_request', RequestCodes),
		atom_codes(StringToSign, StringToSignCodes),
		hmac::digest(sha256, SecretPrefixCodes, DateStampCodes, DateKey),
		hmac::digest(sha256, DateKey, RegionCodes, RegionKey),
		hmac::digest(sha256, RegionKey, ServiceCodes, ServiceKey),
		hmac::digest(sha256, ServiceKey, RequestCodes, SigningKey),
		hmac::hex_digest(sha256, SigningKey, StringToSignCodes, Signature).

	authorization_header(AccessKeyId, Scope, SignedHeaders, Signature, Authorization) :-
		atomic_list_concat([
			'AWS4-HMAC-SHA256 Credential=', AccessKeyId, '/', Scope,
			', SignedHeaders=', SignedHeaders,
			', Signature=', Signature
		], Authorization).

	credential_scope(DateStamp, Region, Scope) :-
		atomic_list_concat([DateStamp, Region, s3, aws4_request], '/', Scope).

	amz_date_stamp(AmzDate, DateStamp) :-
		sub_atom(AmzDate, 0, 8, _, DateStamp).

	format_amz_date(DateTime, AmzDate) :-
		DateTime = date_time(Year, Month, Day, Hours, Minutes, Seconds),
		valid_date_time(DateTime),
		four_digit_atom(Year, YearAtom),
		two_digit_atom(Month, MonthAtom),
		two_digit_atom(Day, DayAtom),
		two_digit_atom(Hours, HoursAtom),
		two_digit_atom(Minutes, MinutesAtom),
		two_digit_atom(Seconds, SecondsAtom),
		atomic_list_concat([
			YearAtom, MonthAtom, DayAtom,
			'T',
			HoursAtom, MinutesAtom, SecondsAtom,
			'Z'
		], AmzDate),
		!.
	format_amz_date(DateTime, _AmzDate) :-
		domain_error(s3_request_time, DateTime).

	validate_amz_date(AmzDate) :-
		atom(AmzDate),
		amz_date_time(AmzDate, DateTime),
		valid_date_time(DateTime),
		!.
	validate_amz_date(AmzDate) :-
		domain_error(s3_amz_date, AmzDate).

	amz_date_time(AmzDate, date_time(Year, Month, Day, Hours, Minutes, Seconds)) :-
		atom_codes(AmzDate, [Y1, Y2, Y3, Y4, M1, M2, D1, D2, 0'T, H1, H2, N1, N2, S1, S2, 0'Z]),
		decimal_number([Y1, Y2, Y3, Y4], Year),
		decimal_number([M1, M2], Month),
		decimal_number([D1, D2], Day),
		decimal_number([H1, H2], Hours),
		decimal_number([N1, N2], Minutes),
		decimal_number([S1, S2], Seconds).

	decimal_number(Codes, Number) :-
		decimal_codes(Codes),
		number_codes(Number, Codes).

	decimal_codes([]).
	decimal_codes([Code| Codes]) :-
		Code >= 0'0,
		Code =< 0'9,
		decimal_codes(Codes).

	validate_presign_expires(Expires) :-
		integer(Expires),
		Expires > 0,
		Expires =< 604800,
		!.
	validate_presign_expires(Expires) :-
		domain_error(s3_presign_expires, Expires).

	credentials(Options, AccessKeyId, SecretAccessKey) :-
		^^option(credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey)), Options),
		!.
	credentials(_Options, _AccessKeyId, _SecretAccessKey) :-
		domain_error(s3_credentials, missing).

	region(Options, Region) :-
		^^option(region(Region), Options),
		!.
	region(_Options, Region) :-
		default_option(region(Region)).

	check_presign_options([]).
	check_presign_options([Option| Options]) :-
		check_presign_option(Option),
		check_presign_options(Options).

	check_presign_option(Option) :-
		valid_option(Option),
		!.
	check_presign_option(expires(Expires)) :-
		validate_presign_expires(Expires),
		!.
	check_presign_option(payload_hash(Hash)) :-
		validate_payload_hash(Hash),
		!.
	check_presign_option(Option) :-
		domain_error(s3_presign_option, Option).

	valid_option(credentials(access_key_id(AccessKeyId), secret_access_key(SecretAccessKey))) :-
		valid_non_empty_atom(AccessKeyId),
		valid_non_empty_atom(SecretAccessKey).
	valid_option(session_token(Token)) :-
		valid_non_empty_atom(Token).
	valid_option(region(Region)) :-
		valid_non_empty_atom(Region).
	valid_option(payload_hash_mode(PayloadHashMode)) :-
		once((PayloadHashMode == signed; PayloadHashMode == unsigned)).
	valid_option(request_time(date_time(Year, Month, Day, Hours, Minutes, Seconds))) :-
		integer(Year),
		integer(Month),
		integer(Day),
		integer(Hours),
		integer(Minutes),
		integer(Seconds).
	valid_option(utc_offset_seconds(OffsetSeconds)) :-
		integer(OffsetSeconds).
	valid_option(amz_date(AmzDate)) :-
		atom(AmzDate).

	default_option(region('eu-west-2')).
	default_option(utc_offset_seconds(0)).
	default_option(payload_hash_mode(signed)).

	valid_non_empty_atom(Atom) :-
		atom(Atom),
		Atom \== ''.

	validate_payload_hash(Hash) :-
		atom(Hash),
		atom_length(Hash, 64),
		atom_codes(Hash, Codes),
		hex_codes(Codes),
		!.
	validate_payload_hash(Hash) :-
		domain_error(s3_payload_hash, Hash).

	hex_codes([]).
	hex_codes([Code| Codes]) :-
		hex_code(Code),
		hex_codes(Codes).

	hex_code(Code) :-
		Code >= 0'0,
		Code =< 0'9,
		!.
	hex_code(Code) :-
		Code >= 0'a,
		Code =< 0'f,
		!.
	hex_code(Code) :-
		Code >= 0'A,
		Code =< 0'F.

	valid_query_pairs([]) :-
		!.
	valid_query_pairs([Name-Value| Pairs]) :-
		query_component_atom(Name, _),
		query_component_atom(Value, _),
		!,
		valid_query_pairs(Pairs).
	valid_query_pairs(Pairs) :-
		domain_error(s3_query_pairs, Pairs).

	query_component_atom(Value, Atom) :-
		atom(Value),
		!,
		Atom = Value.
	query_component_atom(Value, Atom) :-
		number(Value),
		!,
		number_codes(Value, Codes),
		atom_codes(Atom, Codes).
	query_component_atom(Value, Atom) :-
		(	Value == true ->
			Atom = 'true'
		;	Value == false ->
			Atom = 'false'
		;	domain_error(s3_query_component, Value)
		).

	percent_encode_atom(Atom, PreserveSlash, Encoded) :-
		atom_codes(Atom, Codes),
		utf_8::codes_to_bytes(Codes, Bytes),
		percent_encode_codes(Bytes, PreserveSlash, EncodedCodes),
		atom_codes(Encoded, EncodedCodes).

	percent_encode_codes([], _PreserveSlash, []).
	percent_encode_codes([Code| Codes], PreserveSlash, EncodedCodes) :-
		(	unreserved_code(Code) ->
			EncodedCodes = [Code| Rest]
		;	PreserveSlash == true,
			Code =:= 0'/ ->
			EncodedCodes = [Code| Rest]
		;	percent_encoded_byte(Code, High, Low),
			EncodedCodes = [0'%, High, Low| Rest]
		),
		percent_encode_codes(Codes, PreserveSlash, Rest).

	unreserved_code(Code) :-
		Code >= 0'a,
		Code =< 0'z,
		!.
	unreserved_code(Code) :-
		Code >= 0'A,
		Code =< 0'Z,
		!.
	unreserved_code(Code) :-
		Code >= 0'0,
		Code =< 0'9,
		!.
	unreserved_code(0'-).
	unreserved_code(0'.).
	unreserved_code(0'_).
	unreserved_code(0'~).

	percent_encoded_byte(Code, High, Low) :-
		HighValue is Code // 16,
		LowValue is Code mod 16,
		hex_digit(HighValue, High),
		hex_digit(LowValue, Low).

	hex_digit(Value, Code) :-
		Value < 10,
		!,
		Code is 0'0 + Value.
	hex_digit(Value, Code) :-
		Code is 0'A + Value - 10.

	method_atom(Method, MethodAtom) :-
		atom_codes(Method, Codes),
		uppercase_ascii_codes(Codes, UppercaseCodes),
		atom_codes(MethodAtom, UppercaseCodes).

	uppercase_ascii_codes([], []).
	uppercase_ascii_codes([Code| Codes], [UppercaseCode| UppercaseCodes]) :-
		(	Code >= 0'a,
			Code =< 0'z ->
			UppercaseCode is Code - 32
		;	UppercaseCode = Code
		),
		uppercase_ascii_codes(Codes, UppercaseCodes).

	reject_managed_headers([]).
	reject_managed_headers([Name-_| Headers]) :-
		(	managed_header(Name) ->
			domain_error(s3_managed_header, Name)
		;	true
		),
		reject_managed_headers(Headers).

	managed_header(authorization).
	managed_header(host).
	managed_header(x_amz_content_sha256).
	managed_header(x_amz_date).
	managed_header(x_amz_security_token).

	validate_header_name(Name) :-
		(	atom(Name) ->
			true
		;	domain_error(s3_header_name, Name)
		).

	header_name_atom(Name, Atom) :-
		atom_codes(Name, Codes),
		lowercase_name_codes(Codes, LowercaseCodes),
		atom_codes(Atom, LowercaseCodes).

	lowercase_name_codes([], []).
	lowercase_name_codes([0'_| Codes], [0'-| LowercaseCodes]) :-
		!,
		lowercase_name_codes(Codes, LowercaseCodes).
	lowercase_name_codes([Code| Codes], [LowercaseCode| LowercaseCodes]) :-
		(	Code >= 0'A,
			Code =< 0'Z ->
			LowercaseCode is Code + 32
		;	LowercaseCode = Code
		),
		lowercase_name_codes(Codes, LowercaseCodes).

	header_value_atom(Value, Atom) :-
		atom(Value),
		!,
		Atom = Value.
	header_value_atom(Value, Atom) :-
		number(Value),
		!,
		number_codes(Value, Codes),
		atom_codes(Atom, Codes).
	header_value_atom([Value], Atom) :-
		!,
		header_value_atom(Value, Atom).
	header_value_atom(Values, Atom) :-
		list_of_atoms(Values),
		!,
		atomic_list_concat(Values, ',', Atom).
	header_value_atom(Value, Atom) :-
		write_term_to_atom(Value, Atom, []).

	list_of_atoms([]).
	list_of_atoms([Atom| Atoms]) :-
		atom(Atom),
		list_of_atoms(Atoms).

	sort_pairs(Pairs, SortedPairs) :-
		keysort(Pairs, SortedPairs).

	two_digit_atom(Value, Atom) :-
		Value >= 0,
		Value =< 99,
		!,
		(	Value < 10 ->
			number_codes(Value, [Code]),
			atom_codes(Atom, [0'0, Code])
		;	number_codes(Value, Codes),
			atom_codes(Atom, Codes)
		).

	four_digit_atom(Value, Atom) :-
		Value >= 0,
		Value =< 9999,
		!,
		number_codes(Value, Codes0),
		pad_left_codes(Codes0, 4, 0'0, Codes),
		atom_codes(Atom, Codes).

	pad_left_codes(Codes, Length, _PadCode, Codes) :-
		length(Codes, CurrentLength),
		CurrentLength >= Length,
		!.
	pad_left_codes(Codes0, Length, PadCode, Codes) :-
		length(Codes0, CurrentLength),
		Missing is Length - CurrentLength,
		pad_codes(Missing, PadCode, Padding),
		append(Padding, Codes0, Codes).

	pad_codes(0, _PadCode, []) :-
		!.
	pad_codes(Count, PadCode, [PadCode| Codes]) :-
		Count > 0,
		NextCount is Count - 1,
		pad_codes(NextCount, PadCode, Codes).

	valid_method(get).
	valid_method(head).
	valid_method(put).
	valid_method(post).
	valid_method(delete).

:- end_object.
