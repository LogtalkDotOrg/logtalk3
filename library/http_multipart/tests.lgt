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
		date is 2026-12-15,
		comment is 'Unit tests for the "http_multipart" library.'
	]).

	:- uses(list, [
		memberchk/2
	]).

	cover(http_multipart).
	cover(http_multipart(_)).

	test(http_multipart_nested_text_representation, deterministic(ParsedText == Text)) :-
		Text = content('text/plain', text([0'A])),
		InnerPart = part([content_type-media_type('text/plain', [charset-'utf-8'])], Text, []),
		OuterPart = part([content_type-media_type('multipart/mixed', [boundary-inner])], content('multipart/mixed', multipart([InnerPart])), []),
		Body = content('multipart/mixed', multipart([OuterPart])),
		http_multipart::generate(bytes(Bytes), Body, [boundary(outer)]),
		http_multipart(codes)::parse(bytes(Bytes), 'multipart/mixed', Parsed, [boundary(outer)]),
		Parsed = content('multipart/mixed', multipart([part(_, content('multipart/mixed', multipart([part(_, ParsedText, _)])), _)])).

	test(http_multipart_field_text_representations, deterministic(Chars-Codes == ['A']-[0'A])) :-
		http_multipart::field_part(title, 'A', [], Part),
		http_multipart(chars)::field(Part, title, Chars, []),
		http_multipart(codes)::field(Part, title, Codes, []).

	test(http_multipart_empty_list_field, deterministic(Chars-Codes == []-[])) :-
		http_multipart(codes)::field_part(title, [], [], Part),
		http_multipart(chars)::field(Part, title, Chars, []),
		http_multipart(codes)::field(Part, title, Codes, []).

	test(http_multipart_empty_fields_wire_roundtrip, deterministic) :-
		Options = [boundary(empty_fields)],
		http_multipart(codes)::form_data_body([field(title, [], []), field(name, [0'A], [])], Body),
		http_multipart(codes)::generate(bytes(Bytes), Body, Options),
		http_multipart(codes)::parse(bytes(Bytes), 'multipart/form-data', Parsed, Options),
		http_multipart(codes)::fields(Parsed, CodeFields),
		CodeFields == [field(title, [], []), field(name, [0'A], [])],
		http_multipart(chars)::fields(Parsed, CharFields),
		CharFields == [field(title, [], []), field(name, ['A'], [])],
		http_multipart::parse(bytes(Bytes), 'multipart/form-data', AtomBody, Options),
		http_multipart::fields(AtomBody, AtomFields),
		AtomFields == [field(title, '', []), field(name, 'A', [])].

	test(http_multipart_empty_file_wire_roundtrip, deterministic(Files == [File])) :-
		Options = [boundary(empty_file)],
		File = file(upload, 'empty.pdf', 'application/pdf', binary([]), [creation_date-'2026-12-14']),
		http_multipart::form_data_body([File], Body),
		http_multipart::generate(bytes(Bytes), Body, Options),
		http_multipart(codes)::parse(bytes(Bytes), 'multipart/form-data', Parsed, Options),
		http_multipart(codes)::files(Parsed, Files).

	test(http_multipart_empty_file_without_content_type, deterministic(Files == [file(upload, 'empty.bin', 'application/octet-stream', binary([]), [])])) :-
		http_multipart::parse(
			atom('--abc\r\ncontent-disposition: form-data; name="upload"; filename="empty.bin"\r\n\r\n\r\n--abc--\r\n'),
			'multipart/form-data',
			Body,
			[boundary(abc)]
		),
		http_multipart::files(Body, Files).

	test(http_multipart_empty_file_with_text_content_type, deterministic(MediaType-Payload == 'text/plain'-binary([]))) :-
		Headers = [content_disposition-'form-data; name="upload"; filename="empty.txt"', content_type-'text/plain; charset=UTF-8'],
		http_multipart::file(part(Headers, empty, []), upload, 'empty.txt', MediaType, Payload, []).

	test(http_multipart_body_3_01, deterministic(Body == content('multipart/form-data', multipart([Part])))) :-
		http_multipart::part([], content('text/plain', text(hello)), [], Part),
		http_multipart::body('multipart/form-data', [Part], Body).

	test(http_multipart_body_3_02, error(domain_error(http_multipart_media_type, 'text/plain'))) :-
		http_multipart::body('text/plain', [], _Body).

	test(http_multipart_is_body_1_01, true) :-
		Body = content('multipart/form-data', multipart([])),
		http_multipart::is_body(Body).

	test(http_multipart_is_body_1_02, false) :-
		Body = content('text/plain', multipart([])),
		http_multipart::is_body(Body).

	test(http_multipart_part_4_01, deterministic(Part == part([content_disposition-'form-data; name="greeting"'], content('text/plain', text(hello)), []))) :-
		http_multipart::part([content_disposition-'form-data; name="greeting"'], content('text/plain', text(hello)), [], Part).

	test(http_multipart_part_4_02, error(domain_error(http_multipart_part, part(['Content-Type'-'text/plain'], content('text/plain', text(hello)), [])))) :-
		http_multipart::part(['Content-Type'-'text/plain'], content('text/plain', text(hello)), [], _Part).

	test(http_multipart_is_part_1_01, true) :-
		Part = part([content_type-'text/plain'], content('text/plain', text(hello)), []),
		http_multipart::is_part(Part).

	test(http_multipart_is_part_1_02, false) :-
		Part = part(['Content-Type'-'text/plain'], content('text/plain', text(hello)), []),
		http_multipart::is_part(Part).

	test(http_multipart_accessors_2_01, deterministic) :-
		Part = part([content_type-'text/plain'], content('text/plain', text(hello)), [decoded_body(true)]),
		Body = content('multipart/form-data', multipart([Part])),
		http_multipart::media_type(Body, 'multipart/form-data'),
		http_multipart::parts(Body, [Part]),
		http_multipart::part_headers(Part, [content_type-'text/plain']),
		http_multipart::part_body(Part, content('text/plain', text(hello))),
		http_multipart::part_properties(Part, [decoded_body(true)]).

	test(http_multipart_parse_4_01, deterministic) :-
		http_multipart::parse(
			atom('--abc\r\ncontent-type: text/plain\r\n\r\nhello\r\n--abc--\r\n'),
			'multipart/form-data',
			Body,
			[boundary(abc)]
		),
		Body = content('multipart/form-data', multipart([Part])),
		Part = part(Headers, content('text/plain', text(hello)), Properties),
		memberchk(content_type-media_type('text/plain', []), Headers),
		memberchk(content_type('text/plain', []), Properties),
		memberchk(decoded_body(true), Properties).

	test(http_multipart_generate_3_01, deterministic(BodyAtom == '--abc\r\ncontent-type: text/plain\r\n\r\nhello\r\n--abc--\r\n')) :-
		Body = content('multipart/form-data', multipart([
			part([], content('text/plain', text(hello)), [])
		])),
		http_multipart::generate(atom(BodyAtom), Body, [boundary(abc)]).

	test(http_multipart_field_part_4_01, deterministic(Part == part([content_disposition-'form-data; name="title"'], content('text/plain', text('Logtalk')), []))) :-
		http_multipart::field_part(title, 'Logtalk', [], Part).

	test(http_multipart_field_part_4_02, deterministic(Part == part([content_disposition-'form-data; name="title"; charset="utf8"'], content('text/plain', text('Logtalk')), []))) :-
		http_multipart::field_part(title, 'Logtalk', [charset-utf8], Part).

	test(http_multipart_field_part_4_03, error(domain_error(http_multipart_form_data_parameter, name-title))) :-
		http_multipart::field_part(title, 'Logtalk', [name-title], _Part).

	test(http_multipart_field_part_4_04, error(domain_error(http_multipart_form_data_parameter, charset-latin1))) :-
		http_multipart::field_part(title, 'Logtalk', [charset-utf8, charset-latin1], _Part).

	test(http_multipart_field_part_4_05, error(domain_error(http_multipart_form_data_parameter_name, 'bad name'))) :-
		http_multipart::field_part(title, 'Logtalk', ['bad name'-utf8], _Part).

	test(http_multipart_field_part_4_06, error(domain_error(http_multipart_form_data_parameter_value, [0'u,0't,0'f,0'8,0'\n]))) :-
		http_multipart::field_part(title, 'Logtalk', [charset-[0'u,0't,0'f,0'8,0'\n]], _Part).

	test(http_multipart_field_4_01, deterministic((Name == title, Value == 'Logtalk', Parameters == []))) :-
		Part = part([content_disposition-'form-data; name="title"'], content('text/plain', text('Logtalk')), []),
		http_multipart::field(Part, Name, Value, Parameters).

	test(http_multipart_field_4_02, deterministic((Name == title, Value == 'Logtalk', Parameters == [charset-utf8]))) :-
		Part = part([content_disposition-'form-data; name="title"; charset="utf8"'], content('text/plain', text('Logtalk')), []),
		http_multipart::field(Part, Name, Value, Parameters).

	test(http_multipart_field_4_03, false) :-
		Part = part([content_disposition-'form-data; name="upload"; filename="notes.txt"'], content('text/plain', text('Logtalk')), []),
		http_multipart::field(Part, _Name, _Value, _Parameters).

	test(http_multipart_fields_2_01, deterministic(Fields == [field(title, 'Logtalk', []), field(summary, 'Portable', [])])) :-
		Body = content('multipart/form-data', multipart([
			part([content_disposition-'form-data; name="title"'], content('text/plain', text('Logtalk')), []),
			part([content_disposition-'form-data; name="upload"; filename="notes.txt"'], content('text/plain', text('content')), []),
			part([content_disposition-'form-data; name="summary"'], content('text/plain', text('Portable')), [])
		])),
		http_multipart::fields(Body, Fields).

	test(http_multipart_file_part_6_01, deterministic(Part == part([content_disposition-'form-data; name="upload"; filename="notes.txt"'], content('text/plain', text('hello')), []))) :-
		http_multipart::file_part(upload, 'notes.txt', 'text/plain', text('hello'), [], Part).

	test(http_multipart_file_part_6_02, deterministic(Part == part([content_disposition-'form-data; name="upload"; filename="notes.txt"; creation_date="2026-06-08"'], content('text/plain', text('hello')), []))) :-
		http_multipart::file_part(upload, 'notes.txt', 'text/plain', text('hello'), [creation_date-'2026-06-08'], Part).

	test(http_multipart_file_part_6_03, error(domain_error(http_multipart_form_data_parameter, filename-'copy.txt'))) :-
		http_multipart::file_part(upload, 'notes.txt', 'text/plain', text('hello'), [filename-'copy.txt'], _Part).

	test(http_multipart_file_6_01, deterministic((Name == upload, Filename == 'notes.txt', MediaType == 'text/plain', Payload == text('hello'), Parameters == []))) :-
		Part = part([content_disposition-'form-data; name="upload"; filename="notes.txt"'], content('text/plain', text('hello')), []),
		http_multipart::file(Part, Name, Filename, MediaType, Payload, Parameters).

	test(http_multipart_file_6_02, deterministic((Name == upload, Filename == 'notes.txt', MediaType == 'text/plain', Payload == text('hello'), Parameters == [creation_date-'2026-06-08']))) :-
		Part = part([content_disposition-'form-data; name="upload"; filename="notes.txt"; creation_date="2026-06-08"'], content('text/plain', text('hello')), []),
		http_multipart::file(Part, Name, Filename, MediaType, Payload, Parameters).

	test(http_multipart_file_6_04, false) :-
		Part = part([content_disposition-'form-data; name="title"'], content('text/plain', text('Logtalk')), []),
		http_multipart::file(Part, _Name, _Filename, _MediaType, _Payload, _Parameters).

	test(http_multipart_files_2_01, deterministic(Files == [file(upload, 'notes.txt', 'text/plain', text('hello'), []), file(archive, 'bundle.bin', 'application/octet-stream', binary([1,2,3]), [])])) :-
		Body = content('multipart/form-data', multipart([
			part([content_disposition-'form-data; name="title"'], content('text/plain', text('Logtalk')), []),
			part([content_disposition-'form-data; name="upload"; filename="notes.txt"'], content('text/plain', text('hello')), []),
			part([content_disposition-'form-data; name="archive"; filename="bundle.bin"'], content('application/octet-stream', binary([1,2,3])), [])
		])),
		http_multipart::files(Body, Files).

	test(http_multipart_form_data_body_2_01, deterministic) :-
		http_multipart::form_data_body([
			field(title, 'Logtalk', []),
			file(upload, 'notes.txt', 'text/plain', text('hello'), [])
		], Body),
		Body = content('multipart/form-data', multipart([FieldPart, FilePart])),
		FieldPart = part([content_disposition-'form-data; name="title"'], content('text/plain', text('Logtalk')), []),
		FilePart = part([content_disposition-'form-data; name="upload"; filename="notes.txt"'], content('text/plain', text('hello')), []).

	test(http_multipart_parse_4_02, deterministic) :-
		http_multipart::parse(
			atom('--abc\r\ncontent-disposition: form-data; name="title"\r\n\r\nLogtalk\r\n--abc\r\ncontent-disposition: form-data; name="upload"; filename="notes.txt"\r\ncontent-type: text/plain\r\n\r\nhello\r\n--abc--\r\n'),
			'multipart/form-data',
			Body,
			[boundary(abc)]
		),
		http_multipart::fields(Body, [field(title, 'Logtalk', [])]),
		http_multipart::files(Body, [file(upload, 'notes.txt', 'text/plain', text(hello), [])]).

	test(http_multipart_round_trip_3_01, deterministic) :-
		http_multipart::form_data_body([
			field(title, 'Logtalk', [charset-utf8]),
			file(upload, 'notes.txt', 'text/plain', text(hello), [creation_date-'2026-06-08'])
		], Body),
		http_multipart::generate(atom(BodyAtom), Body, [boundary(abc)]),
		http_multipart::parse(atom(BodyAtom), 'multipart/form-data', ParsedBody, [boundary(abc)]),
		http_multipart::fields(ParsedBody, [field(title, 'Logtalk', [charset-utf8])]),
		http_multipart::files(ParsedBody, [file(upload, 'notes.txt', 'text/plain', text(hello), [creation_date-'2026-06-08'])]).

	test(http_multipart_fields_2_02, deterministic(Fields == [])) :-
		Body = content('multipart/form-data', multipart([
			part([content_disposition-'form-data; filename="notes.txt"'], content('text/plain', text('hello')), []),
			part([], content('text/plain', text('Logtalk')), [])
		])),
		http_multipart::fields(Body, Fields).

	test(http_multipart_files_2_02, deterministic(Files == [])) :-
		Body = content('multipart/form-data', multipart([
			part([content_disposition-'form-data; name="upload"'], content('text/plain', text('hello')), []),
			part([content_disposition-'attachment; filename="notes.txt"'], content('text/plain', text('hello')), [])
		])),
		http_multipart::files(Body, Files).

:- end_object.
