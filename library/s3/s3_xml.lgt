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


:- object(s3_xml).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-24,
		comment is 'Adapter layer mapping S3 XML responses to stable library terms.'
	]).

	:- public(list_buckets_response/3).
	:- mode(list_buckets_response(+compound, -compound, -list(atom)), one_or_error).
	:- info(list_buckets_response/3, [
		comment is 'Parses a ListBuckets XML response body and returns the continuation token as a singleton list when another page is available.',
		argnames is ['Body', 'Buckets', 'Continuation'],
		exceptions is [
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'The ``ListAllMyBucketsResult`` root element is missing or a bucket lacks a ``Name`` or ``CreationDate`` value' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(list_buckets_response/2).
	:- mode(list_buckets_response(+compound, -compound), one_or_error).
	:- info(list_buckets_response/2, [
		comment is 'Parses a ListBuckets XML response body.',
		argnames is ['Body', 'Buckets'],
		exceptions is [
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'The ``ListAllMyBucketsResult`` root element is missing or a bucket lacks a ``Name`` or ``CreationDate`` value' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(list_objects_v2_response/2).
	:- mode(list_objects_v2_response(+compound, -compound), one_or_error).
	:- info(list_objects_v2_response/2, [
		comment is 'Parses a ListObjectsV2 XML response body.',
		argnames is ['Body', 'Listing'],
		exceptions is [
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'A URL-encoded listing value ``Text`` is an atom but not a valid UTF-8 encoded path segment' - domain_error(s3_xml_url_encoding, 'Text'),
			'The ``IsTruncated`` value ``Text`` is an atom but neither ``true`` nor ``false``' - domain_error(s3_xml_boolean, 'Text'),
			'The required XML element ``Name`` is missing its value or does not exist in the ListObjectsV2 response' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code),
			'A ``KeyCount``, ``MaxKeys``, or ``Size`` value cannot be parsed as a number' - syntax_error('BackendDependentArgument')
		]
	]).

	:- public(copy_object_response/2).
	:- mode(copy_object_response(+compound, -compound), one_or_error).
	:- info(copy_object_response/2, [
		comment is 'Parses a CopyObject XML response body into a copy result or an embedded S3 error.',
		argnames is ['Body', 'Result'],
		exceptions is [
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'The ``CopyObjectResult`` root or its ``ETag`` is missing, or an embedded error lacks ``Code`` or ``Message``' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(create_multipart_upload_response/2).
	:- mode(create_multipart_upload_response(+compound, -compound), one_or_error).
	:- info(create_multipart_upload_response/2, [
		comment is 'Parses a CreateMultipartUpload XML response body.',
		argnames is ['Body', 'Result'],
		exceptions is [
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'The ``InitiateMultipartUploadResult`` root or its ``Bucket``, ``Key``, or ``UploadId`` value is missing' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- public(error_response/2).
	:- mode(error_response(+compound, -compound), zero_or_one_or_error).
	:- info(error_response/2, [
		comment is 'Parses an S3 XML error response body. Fails if the document has no ``Error`` element.',
		argnames is ['Body', 'Error'],
		exceptions is [
			'The text payload is neither an atom nor a list of character codes' - type_error(text, 'Text'),
			'``Body`` is not a supported XML response body term' - domain_error(s3_xml_body, 'Body'),
			'The binary payload cannot be decoded as UTF-8' - domain_error(s3_xml_document, 'Bytes'),
			'The XML parser fails to parse the response' - domain_error(s3_xml_document, 'Codes'),
			'The XML parser reports a malformed document' - domain_error(s3_xml_malformed, 'Codes'),
			'The ``Error`` element lacks a ``Code`` or ``Message`` value' - existence_error(s3_xml_element, 'Name'),
			'A character in the XML response cannot be represented by the backend' - representation_error(character_code)
		]
	]).

	:- uses(list, [
		append/2, append/3, valid/1 as is_list/1
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	list_buckets_response(Body, Buckets) :-
		list_buckets_response(Body, Buckets, _).

	list_buckets_response(Body, buckets(Buckets), Continuation) :-
		document_content(Body, Content),
		root_element(Content, 'ListAllMyBucketsResult', RootContent),
		(	child_element(RootContent, 'Buckets', BucketsContent) ->
			bucket_entries(BucketsContent, Buckets)
		;	Buckets = []
		),
		(	child_text(RootContent, 'ContinuationToken', Token) ->
			Continuation = [Token]
		;	Continuation = []
		).

	list_objects_v2_response(Body, objects(Properties, Entries, Prefixes)) :-
		document_content(Body, Content),
		root_element(Content, 'ListBucketResult', RootContent),
		(	child_text(RootContent, 'EncodingType', Encoding) ->
			EncodingProperties = [encoding_type(Encoding)]
		;	Encoding = none,
			EncodingProperties = []
		),
		list_bucket_properties(RootContent, Encoding, EncodingProperties, Properties),
		object_entries(RootContent, Encoding, Entries),
		common_prefixes(RootContent, Encoding, Prefixes).

	copy_object_response(Body, Result) :-
		document_content(Body, Content),
		(	child_element(Content, 'Error', ErrorContent) ->
			error_element(ErrorContent, Result)
		;	root_element(Content, 'CopyObjectResult', RootContent),
			required_child_text(RootContent, 'ETag', ETag),
			optional_child_property(RootContent, 'LastModified', last_modified, Properties),
			Result = copy_result(ETag, Properties)
		).

	create_multipart_upload_response(Body, multipart_upload(Bucket, Key, UploadId, [])) :-
		document_content(Body, Content),
		root_element(Content, 'InitiateMultipartUploadResult', RootContent),
		required_child_text(RootContent, 'Bucket', Bucket),
		required_child_text(RootContent, 'Key', Key),
		required_child_text(RootContent, 'UploadId', UploadId).

	error_response(Body, Error) :-
		document_content(Body, Content),
		once(child_element(Content, 'Error', ErrorContent)),
		error_element(ErrorContent, Error).

	error_element(ErrorContent, s3_error(Code, Message, Properties)) :-
		required_child_text(ErrorContent, 'Code', Code),
		required_child_text(ErrorContent, 'Message', Message),
		error_properties(ErrorContent, Properties).

	document_content(content(_MediaType, text(Text)), Content) :-
		!,
		text_codes(Text, Codes),
		parse_document(Codes, Content).
	document_content(content(_MediaType, binary(Bytes)), Content) :-
		!,
		(	utf_8::bytes_to_codes(Bytes, Codes) ->
			parse_document(Codes, Content)
		;	domain_error(s3_xml_document, Bytes)
		).
	document_content(Body, _Content) :-
		domain_error(s3_xml_body, Body).

	parse_document(Codes, Content) :-
		(	xml::parse([format(false)], Codes, Document) ->
			(	Document = xml(_, Content) ->
				true
			;	domain_error(s3_xml_malformed, Codes)
			)
		;	domain_error(s3_xml_document, Codes)
		).

	root_element(Content, Name, ElementContent) :-
		content_element(Content, Name, _Attributes, ElementContent),
		!.
	root_element(_Content, Name, _ElementContent) :-
		existence_error(s3_xml_element, Name).

	bucket_entries(Content, Buckets) :-
		findall(
			bucket(Name, CreationDate, Properties),
			(
				content_element(Content, 'Bucket', _BucketAttributes, BucketContent),
				required_child_text(BucketContent, 'Name', Name),
				required_child_text(BucketContent, 'CreationDate', CreationDate),
				bucket_properties(BucketContent, Properties)
			),
			Buckets
		).

	bucket_properties(Content, Properties) :-
		(	child_text(Content, 'BucketRegion', Region) ->
			RegionProperties = [region(Region)]
		;	optional_child_property(Content, 'Region', region, RegionProperties)
		),
		optional_child_property(Content, 'BucketArn', bucket_arn, ARNProperties),
		append(RegionProperties, ARNProperties, Properties).

	list_bucket_properties(Content, Encoding, EncodingTypeProperties, Properties) :-
		optional_child_property(Content, 'Name', name, NameProperties),
		optional_listing_property(Content, 'Prefix', prefix, Encoding, PrefixProperties),
		optional_listing_property(Content, 'Delimiter', delimiter, Encoding, DelimiterProperties),
		optional_child_property(Content, 'ContinuationToken', continuation_token, ContinuationTokenProperties),
		optional_child_property(Content, 'NextContinuationToken', next_continuation_token, NextContinuationTokenProperties),
		optional_listing_property(Content, 'StartAfter', start_after, Encoding, StartAfterProperties),
		optional_child_integer_property(Content, 'KeyCount', key_count, KeyCountProperties),
		optional_child_integer_property(Content, 'MaxKeys', max_keys, MaxKeysProperties),
		optional_child_boolean_property(Content, 'IsTruncated', is_truncated, IsTruncatedProperties),
		append([
			NameProperties,
			PrefixProperties,
			DelimiterProperties,
			EncodingTypeProperties,
			ContinuationTokenProperties,
			NextContinuationTokenProperties,
			StartAfterProperties,
			KeyCountProperties,
			MaxKeysProperties,
			IsTruncatedProperties
		], Properties).

	optional_listing_property(Content, Name, Functor, Encoding, Properties) :-
		(	child_text(Content, Name, Text) ->
			decode_listing_text(Encoding, Text, Decoded),
			Property =.. [Functor, Decoded],
			Properties = [Property]
		;	Properties = []
		).

	decode_listing_text(url, Text, Decoded) :-
		!,
		(	http_core::decode_path_segment(Text, Decoded) ->
			true
		;	domain_error(s3_xml_url_encoding, Text)
		).
	decode_listing_text(_, Text, Text).

	object_entries(Content, Encoding, Entries) :-
		findall(
			object(Key, Size, ETag, LastModified, Properties),
			(
				content_element(Content, 'Contents', _ObjectAttributes, ObjectContent),
				required_child_text(ObjectContent, 'Key', EncodedKey),
				decode_listing_text(Encoding, EncodedKey, Key),
				required_child_integer(ObjectContent, 'Size', Size),
				required_child_text(ObjectContent, 'ETag', ETag),
				required_child_text(ObjectContent, 'LastModified', LastModified),
				object_properties(ObjectContent, Properties)
			),
			Entries
		).

	object_properties(Content, Properties) :-
		optional_child_property(Content, 'StorageClass', storage_class, StorageClassProperties),
		optional_owner_property(Content, OwnerProperties),
		append(StorageClassProperties, OwnerProperties, Properties).

	optional_owner_property(Content, [owner(OwnerProperties)]) :-
		child_element(Content, 'Owner', OwnerContent),
		!,
		optional_child_property(OwnerContent, 'ID', id, IDProperties),
		optional_child_property(OwnerContent, 'DisplayName', display_name, NameProperties),
		append(IDProperties, NameProperties, OwnerProperties).
	optional_owner_property(_Content, []).

	common_prefixes(Content, Encoding, Prefixes) :-
		findall(
			prefix(Prefix),
			(
				content_element(Content, 'CommonPrefixes', _Attributes, PrefixContent),
				required_child_text(PrefixContent, 'Prefix', EncodedPrefix),
				decode_listing_text(Encoding, EncodedPrefix, Prefix)
			),
			Prefixes
		).

	error_properties(Content, Properties) :-
		optional_child_property(Content, 'Resource', resource, ResourceProperties),
		optional_child_property(Content, 'RequestId', request_id, RequestIdProperties),
		optional_child_property(Content, 'HostId', host_id, HostIdProperties),
		append([ResourceProperties, RequestIdProperties, HostIdProperties], Properties).

	child_element(Content, Name, ElementContent) :-
		content_element(Content, Name, _Attributes, ElementContent).

	content_element([Node| _], Name, Attributes, ElementContent) :-
		element_node(Node, Name, Attributes, ElementContent).
	content_element([_| Content], Name, Attributes, ElementContent) :-
		content_element(Content, Name, Attributes, ElementContent).

	element_node(element(Name, Attributes, ElementContent), Name, Attributes, ElementContent).
	element_node(namespace(_URI, _Prefix, Element), Name, Attributes, ElementContent) :-
		element_node(Element, Name, Attributes, ElementContent).

	required_child_text(Content, Name, Text) :-
		(	child_text(Content, Name, Text) ->
			true
		;	existence_error(s3_xml_element, Name)
		).

	required_child_integer(Content, Name, Integer) :-
		required_child_text(Content, Name, Text),
		atom_codes(Text, Codes),
		number_codes(Integer, Codes).

	child_text(Content, Name, Text) :-
		child_element(Content, Name, ElementContent),
		element_text(ElementContent, Text).

	element_text(Content, Text) :-
		findall(Fragment, text_fragment(Content, Fragment), Fragments),
		Fragments \== [],
		atomic_list_concat(Fragments, Text).

	text_fragment([pcdata(Codes)| _], Fragment) :-
		atom_codes(Fragment, Codes).
	text_fragment([cdata(Codes)| _], Fragment) :-
		atom_codes(Fragment, Codes).
	text_fragment([_| Content], Fragment) :-
		text_fragment(Content, Fragment).

	optional_child_property(Content, Name, Functor, [Property]) :-
		child_text(Content, Name, Text),
		!,
		Property =.. [Functor, Text].
	optional_child_property(_Content, _Name, _Functor, []).

	optional_child_integer_property(Content, Name, Functor, [Property]) :-
		child_text(Content, Name, Text),
		!,
		atom_codes(Text, Codes),
		number_codes(Integer, Codes),
		Property =.. [Functor, Integer].
	optional_child_integer_property(_Content, _Name, _Functor, []).

	optional_child_boolean_property(Content, Name, Functor, [Property]) :-
		child_text(Content, Name, Text),
		!,
		boolean_atom(Text, Boolean),
		Property =.. [Functor, Boolean].
	optional_child_boolean_property(_Content, _Name, _Functor, []).

	boolean_atom('true', true) :-
		!.
	boolean_atom('false', false) :-
		!.
	boolean_atom(Text, _Boolean) :-
		domain_error(s3_xml_boolean, Text).

	text_codes(Text, Codes) :-
		atom(Text),
		!,
		atom_codes(Text, Codes).
	text_codes(Codes, Codes) :-
		is_list(Codes),
		!.
	text_codes(Text, _Codes) :-
		type_error(text, Text).

:- end_object.
