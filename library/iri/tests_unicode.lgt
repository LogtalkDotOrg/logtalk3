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


	% non-ASCII characters in IRIs; characters that are hard to read or edit
	% are written using the ISO Prolog \xHHHH\ escape sequence

	test(iri_unicode_valid_01, deterministic) :-
		iri::valid("http://www.example.org/D\xFC\rst").

	test(iri_unicode_valid_02, deterministic) :-
		iri::valid("http://r\xE9\sum\xE9\.example.org").

	test(iri_unicode_valid_03, deterministic) :-
		iri::valid("http://example.com/\x4F60\\x597D\?q=\xE9\#\xE9\").

	test(iri_unicode_valid_04, deterministic) :-
		iri::valid("http://example.com/\x10400\").

	test(iri_unicode_valid_05, deterministic) :-
		iri::valid("http://example.com/?\xE000\").

	test(iri_unicode_valid_06, deterministic) :-
		iri::valid("http://example.com/?\x10FFFD\").

	test(iri_unicode_valid_07, deterministic) :-
		iri::valid("http://example.com/\xA0\").

	test(iri_unicode_valid_08, deterministic) :-
		iri::valid("http://example.com/\xD7FF\\xF900\\xFDCF\\xFDF0\\xFFEF\").

	test(iri_unicode_valid_09, deterministic) :-
		iri::valid("http://example.com/\xE1000\\xEFFFD\").

	test(iri_unicode_valid_10, deterministic) :-
		iri::valid("http://u\xE9\@example.com/").

	test(iri_unicode_valid_11, false) :-
		iri::valid("http://example.com/\xE000\").

	test(iri_unicode_valid_12, false) :-
		iri::valid("http://example.com/#\xE000\").

	test(iri_unicode_valid_13, false) :-
		iri::valid("http://example.com/\x9F\").

	test(iri_unicode_valid_14, false) :-
		iri::valid("http://example.com/\xFDD0\").

	test(iri_unicode_valid_15, false) :-
		iri::valid("http://example.com/\xFFF0\").

	test(iri_unicode_valid_16, false) :-
		iri::valid("http://example.com/\x1FFFE\").

	test(iri_unicode_valid_17, false) :-
		iri::valid("http://example.com/\xE0000\").

	test(iri_unicode_valid_18, false) :-
		iri::valid("http://example.com/?\x10FFFE\").

	test(iri_unicode_valid_19, false) :-
		iri::valid("\xE9\http://example.com/").

	test(iri_unicode_valid_20, false) :-
		iri::valid("h\xE9\ttp://example.com/").

	test(iri_unicode_parse_01, deterministic(Components == [scheme("http"), authority("www.example.org"), path("/D\xFC\rst")])) :-
		iri::parse("http://www.example.org/D\xFC\rst", Components).

	test(iri_unicode_parse_02, deterministic(Components == [scheme("http"), authority("r\xE9\sum\xE9\.example.org"), path(""), query("\xE000\")])) :-
		iri::parse("http://r\xE9\sum\xE9\.example.org?\xE000\", Components).

	test(iri_unicode_resolve_01, deterministic(Resolved == "http://a/\xFC\/\xE9\")) :-
		iri::resolve("http://a/\xFC\/b", "\xE9\", Resolved).

	test(iri_unicode_resolve_02, deterministic(Resolved == "http://a/\x10400\/c")) :-
		iri::resolve("http://a/b", "\x10400\/c", Resolved).

	test(iri_unicode_generate_01, deterministic(Reference == "http://r\xE9\sum\xE9\.example.org/D\xFC\rst?\xE9\#\xE9\")) :-
		iri::generate([scheme("http"), authority("r\xE9\sum\xE9\.example.org"), path("/D\xFC\rst"), query("\xE9\"), fragment("\xE9\")], Reference).

	test(iri_unicode_relativize_01, deterministic(Relative == "\xE9\")) :-
		iri::relativize("http://a/\xFC\/b", "http://a/\xFC\/\xE9\", Relative).

	test(iri_unicode_normalize_01, deterministic(Normalized == "http://r\xE9\sum\xE9\.example/%C3%BC/\xFC\")) :-
		iri::normalize("http://R\xE9\sum\xE9\.EXAMPLE/%c3%bc/\xFC\", Normalized).

	test(iri_unicode_equivalent_01, deterministic) :-
		iri::equivalent("HTTP://example.org/%C3%bc", "http://EXAMPLE.org/%c3%BC").

	test(iri_unicode_equivalent_02, false) :-
		iri::equivalent("http://example.org/\xFC\", "http://example.org/%C3%BC").

	% IRI to URI conversion (RFC 3987 section 3.1)

	test(iri_unicode_to_uri_01, deterministic(URI == "http://www.example.org/D%C3%BCrst")) :-
		iri::to_uri("http://www.example.org/D\xFC\rst", URI).

	test(iri_unicode_to_uri_02, deterministic(URI == "http://r%C3%A9sum%C3%A9.example.org")) :-
		iri::to_uri("http://r\xE9\sum\xE9\.example.org", URI).

	test(iri_unicode_to_uri_03, deterministic(URI == "http://example.com/%E4%BD%A0%E5%A5%BD")) :-
		iri::to_uri("http://example.com/\x4F60\\x597D\", URI).

	test(iri_unicode_to_uri_04, deterministic(URI == "http://example.com/%F0%90%90%80")) :-
		iri::to_uri("http://example.com/\x10400\", URI).

	test(iri_unicode_to_uri_05, deterministic(URI == "http://example.com/?%EE%80%80#%C2%A0")) :-
		iri::to_uri("http://example.com/?\xE000\#\xA0\", URI).

	test(iri_unicode_to_uri_06, deterministic(URI == "http://example.com/a%20b%C3%BC")) :-
		iri::to_uri("http://example.com/a%20b\xFC\", URI).

	test(iri_unicode_to_uri_07, false) :-
		iri::to_uri("http://example.com/\x9F\", _).

	% URI to IRI conversion (RFC 3987 section 3.2)

	test(iri_unicode_from_uri_01, deterministic(IRI == "http://www.example.org/D\xFC\rst")) :-
		iri::from_uri("http://www.example.org/D%C3%BCrst", IRI).

	test(iri_unicode_from_uri_02, deterministic(IRI == "http://r\xE9\sum\xE9\.example.org")) :-
		iri::from_uri("http://r%C3%A9sum%C3%A9.example.org", IRI).

	test(iri_unicode_from_uri_03, deterministic(IRI == "http://example.com/\x4F60\\x597D\")) :-
		iri::from_uri("http://example.com/%E4%BD%A0%E5%A5%BD", IRI).

	test(iri_unicode_from_uri_04, deterministic(IRI == "http://example.com/\x10400\")) :-
		iri::from_uri("http://example.com/%f0%90%90%80", IRI).

	test(iri_unicode_from_uri_05, deterministic(IRI == "http://example.com/%EE%80%80?\xE000\")) :-
		iri::from_uri("http://example.com/%EE%80%80?%EE%80%80", IRI).

	test(iri_unicode_from_uri_06, deterministic(IRI == "http://example.com/%2F%41%20%C3")) :-
		iri::from_uri("http://example.com/%2F%41%20%C3", IRI).

	test(iri_unicode_from_uri_07, deterministic(IRI == "http://example.com/%C3%28%C0%80%E0%80%80%ED%A0%80%F5%80%80%80%80")) :-
		iri::from_uri("http://example.com/%C3%28%C0%80%E0%80%80%ED%A0%80%F5%80%80%80%80", IRI).

	test(iri_unicode_from_uri_08, deterministic(IRI == "http://example.com/%25C3%25BC\xFC\")) :-
		iri::from_uri("http://example.com/%25C3%25BC%C3%BC", IRI).

	test(iri_unicode_from_uri_09, deterministic(IRI == "http://example.com/#\xFC\")) :-
		iri::from_uri("http://example.com/#%C3%BC", IRI).

	test(iri_unicode_from_uri_10, deterministic(IRI == "http://example.com/%C3")) :-
		iri::from_uri("http://example.com/%C3", IRI).

	test(iri_unicode_from_uri_11, deterministic) :-
		forall(
			member(IRI, ["http://r\xE9\sum\xE9\.example.org/D\xFC\rst?q=\xE9\#\x10400\", "http://a/\x4F60\", "http://a/?\xE000\"]),
			(	iri::to_uri(IRI, URI),
				iri::from_uri(URI, Decoded),
				Decoded == IRI
			)
		).
