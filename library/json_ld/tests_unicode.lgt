:- encoding('UTF-8').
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


:- object(tests_unicode,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-16,
		comment is 'Tests for the "json_ld" library requiring full Unicode support.'
	]).

	cover(json_ld).
	cover(json_ld(_)).

	cleanup :-
		^^clean_file('test_files/output_unicode.jsonld').

	test(json_ld_codes_load_utf8_document, true(Expanded == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-codes([0'é, 0'😀, 0]), '@language'-en}]}])) :-
		unicode_fixture_path(Path),
		atom_concat('file://', Path, URL),
		json_ld(codes)::expand(url(URL), Expanded).

	test(json_ld_codes_parse_utf8_file, true(Expanded == [{'@id'-'http://e/s', 'http://e/p'-[{'@value'-codes([0'é, 0'😀, 0]), '@language'-en}]}])) :-
		unicode_fixture_path(Path),
		json_ld(codes)::parse(file(Path), Document),
		json_ld(codes)::expand(Document, Expanded).

	test(json_ld_codes_utf8_file_round_trip, true(Document == Parsed)) :-
		unicode_fixture_path(Input),
		^^file_path('test_files/output_unicode.jsonld', Output),
		json_ld(codes)::parse(file(Input), Document),
		generate_utf8_file(Output, Document),
		json_ld(codes)::parse(file(Output), Parsed).

	test(json_ld_expand_direction, deterministic(Node == {'http://schema.org/name'-[{'@value'-'مثال', '@language'-ar, '@direction'-rtl}]})) :-
		^^file_path('test_files/direction.jsonld', Path),
		reader::file_to_bytes(Path, Bytes),
		utf_8_character_set::bytes_to_codes(Bytes, Codes),
		json_ld::parse(codes(Codes), Document),
		json_ld::expand(Document, [Node]).

	:- if(current_logtalk_flag(prolog_dialect, sicstus)).

		% SICStus needs the signature to detect UTF-8 when opening the file.
		unicode_fixture_path(Path) :-
			^^file_path('test_files/unicode_null_bom.jsonld', Path).

		generate_utf8_file(Path, Document) :-
			setup_call_cleanup(
				open(Path, write, Stream, [encoding('UTF-8'), encoding_signature(true)]),
				json_ld(codes)::generate(stream(Stream), Document),
				close(Stream)
			).

	:- else.

		unicode_fixture_path(Path) :-
			^^file_path('test_files/unicode_null.jsonld', Path).

		generate_utf8_file(Path, Document) :-
			json_ld(codes)::generate(file(Path), Document).

	:- endif.

:- end_object.
