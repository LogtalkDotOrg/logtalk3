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


	cover(iri(_)).

	:- uses(list, [
		member/2
	]).

	% valid/1 tests

	test(valid_1_01, deterministic) :-
		iri::valid("http://example.com").

	test(valid_1_02, deterministic) :-
		iri::valid("https://example.com/path/to/file.html?param1=value1&param2=value2#section").

	test(valid_1_03, deterministic) :-
		iri::valid("http://user:password@example.com:8080/path").

	test(valid_1_04, deterministic) :-
		iri::valid("foo://example.com:8042/over/there?name=ferret#nose").

	test(valid_1_05, deterministic) :-
		iri::valid("ldap://[2001:db8::7]/c=GB?objectClass?one").

	test(valid_1_06, deterministic) :-
		iri::valid("mailto:John.Doe@example.com").

	test(valid_1_07, deterministic) :-
		iri::valid("news:comp.infosystems.www.servers.unix").

	test(valid_1_08, deterministic) :-
		iri::valid("tel:+1-816-555-1212").

	test(valid_1_09, deterministic) :-
		iri::valid("urn:oasis:names:specification:docbook:dtd:xml:4.1.2").

	test(valid_1_10, deterministic) :-
		iri::valid("file:///etc/hosts").

	test(valid_1_11, deterministic) :-
		iri::valid("http://example.com/a%20b/%7Euser").

	test(valid_1_12, deterministic) :-
		iri::valid("http://example.com?").

	test(valid_1_13, deterministic) :-
		iri::valid("http://example.com#").

	test(valid_1_14, deterministic) :-
		iri::valid("a:").

	test(valid_1_15, deterministic) :-
		iri::valid("http://example.com:/").

	test(valid_1_16, deterministic) :-
		iri::valid("http://192.168.0.1:80/").

	test(valid_1_17, deterministic) :-
		iri::valid("http://[v7.fe80::a+en1]/").

	test(valid_1_18, deterministic) :-
		iri::valid("http://[::]/").

	test(valid_1_19, deterministic) :-
		iri::valid("http://[::1]:8080/").

	test(valid_1_20, deterministic) :-
		iri::valid("http://[1:2:3:4:5:6:7:8]/").

	test(valid_1_21, deterministic) :-
		iri::valid("http://[1:2:3:4:5:6:1.2.3.4]/").

	test(valid_1_22, deterministic) :-
		iri::valid("http://[::ffff:192.0.2.128]/").

	test(valid_1_23, deterministic) :-
		iri::valid("http://[1::]/").

	test(valid_1_24, deterministic) :-
		iri::valid("http://[1:2:3:4:5:6:7::]/").

	test(valid_1_25, deterministic) :-
		iri::valid("http://a/b!$&'()*+,;=:@-._~/c").

	test(valid_1_26, deterministic) :-
		iri::valid("http://example.com/a?b/c?d").

	test(valid_1_27, deterministic) :-
		iri::valid("http://example.com/#a/b?c").

	test(valid_1_28, false) :-
		iri::valid("").

	test(valid_1_29, false) :-
		iri::valid("invalid iri").

	test(valid_1_30, false) :-
		iri::valid("http://exa mple.com").

	test(valid_1_31, false) :-
		iri::valid("//example.com").

	test(valid_1_32, false) :-
		iri::valid("/path/to/file").

	test(valid_1_33, false) :-
		iri::valid("http://example.com/%zz").

	test(valid_1_34, false) :-
		iri::valid("http://example.com/%2").

	test(valid_1_35, false) :-
		iri::valid("1http://example.com").

	test(valid_1_36, false) :-
		iri::valid(":foo").

	test(valid_1_37, false) :-
		iri::valid("http://[::1/").

	test(valid_1_38, false) :-
		iri::valid("http://[1:2:3:4:5:6:7:8:9]/").

	test(valid_1_39, false) :-
		iri::valid("http://[1::2::3]/").

	test(valid_1_40, false) :-
		iri::valid("http://[::1.2.3.256]/").

	test(valid_1_41, false) :-
		iri::valid("http://[1:2:3:4:5:6:7]/").

	test(valid_1_42, false) :-
		iri::valid("http://[12345::]/").

	test(valid_1_43, false) :-
		iri::valid("http://[::g]/").

	test(valid_1_44, false) :-
		iri::valid("http://[1.2.3.4::]/").

	test(valid_1_45, false) :-
		iri::valid("http://[1:2:3:4:5:6:7:8]x/").

	test(valid_1_46, false) :-
		iri::valid("http://[:::]/").

	test(valid_1_47, false) :-
		iri::valid("http://[v.a]/").

	test(valid_1_48, false) :-
		iri::valid("http://example.com:80a/").

	test(valid_1_49, false) :-
		iri::valid("http://a@b@c/").

	test(valid_1_50, false) :-
		iri::valid("http://a/b<c").

	test(valid_1_51, false) :-
		iri::valid("http://a/b|c").

	test(valid_1_52, false) :-
		iri::valid("http://a/b{c}").

	test(valid_1_53, false) :-
		iri::valid("http://a/b^c").

	test(valid_1_54, false) :-
		iri::valid("http://a/b`c").

	test(valid_1_55, false) :-
		iri::valid("http://a/b\\c").

	test(valid_1_56, false) :-
		iri::valid("http://a/b\"c").

	test(valid_1_57, false) :-
		iri::valid("http://a#b#c").

	test(valid_1_58, false) :-
		iri::valid("http://a/b c").

	test(valid_1_59, false) :-
		iri::valid("http://a:b@c:d/").

	test(valid_1_60, false) :-
		iri::valid("http://a/\x7F\").

	test(valid_1_61, deterministic) :-
		iri::valid("http://[::10.20.30.40]/").

	test(valid_1_62, false) :-
		iri::valid("http://[::01.2.3.4]/").

	test(valid_1_63, false) :-
		iri::valid("http://[::1.2.3.04]/").

	test(valid_1_64, false) :-
		iri::valid("http://[::1.2.3]/").

	% valid_reference/1 tests

	test(valid_reference_1_01, deterministic) :-
		iri::valid_reference("").

	test(valid_reference_1_02, deterministic) :-
		iri::valid_reference("#fragment").

	test(valid_reference_1_03, deterministic) :-
		iri::valid_reference("?query").

	test(valid_reference_1_04, deterministic) :-
		iri::valid_reference("../a/./b").

	test(valid_reference_1_05, deterministic) :-
		iri::valid_reference("//example.com/path").

	test(valid_reference_1_06, deterministic) :-
		iri::valid_reference("/path").

	test(valid_reference_1_07, deterministic) :-
		iri::valid_reference("a/b:c").

	test(valid_reference_1_08, deterministic) :-
		iri::valid_reference("./a:b").

	test(valid_reference_1_09, deterministic) :-
		iri::valid_reference("http://example.com/").

	test(valid_reference_1_10, false) :-
		iri::valid_reference("a b").

	test(valid_reference_1_11, false) :-
		iri::valid_reference("1a:b").

	test(valid_reference_1_12, false) :-
		iri::valid_reference(":a").

	test(valid_reference_1_13, false) :-
		iri::valid_reference("//a b/").

	test(valid_reference_1_14, false) :-
		iri::valid_reference("//a:b:c/").

	test(valid_reference_1_15, false) :-
		iri::valid_reference("a#b#c").

	% parse/2 tests

	test(parse_2_01, deterministic(Components == [scheme("http"), authority("example.com"), path(""), query("q=1"), fragment("f")])) :-
		iri::parse("http://example.com?q=1#f", Components).

	test(parse_2_02, deterministic(Components == [scheme("http"), authority("example.com"), path("")])) :-
		iri::parse("http://example.com", Components).

	test(parse_2_03, deterministic(Components == [scheme("http"), authority("example.com"), path(""), query("")])) :-
		iri::parse("http://example.com?", Components).

	test(parse_2_04, deterministic(Components == [scheme("http"), authority("example.com"), path("/"), query(""), fragment("")])) :-
		iri::parse("http://example.com/?#", Components).

	test(parse_2_05, deterministic(Components == [scheme("file"), authority(""), path("/etc/hosts")])) :-
		iri::parse("file:///etc/hosts", Components).

	test(parse_2_06, deterministic(Components == [scheme("mailto"), path("John.Doe@example.com")])) :-
		iri::parse("mailto:John.Doe@example.com", Components).

	test(parse_2_07, deterministic(Components == [scheme("urn"), path("a:b:c")])) :-
		iri::parse("urn:a:b:c", Components).

	test(parse_2_08, deterministic(Components == [scheme("http"), authority("u:p@[::1]:80"), path("/x"), query("a"), fragment("b")])) :-
		iri::parse("http://u:p@[::1]:80/x?a#b", Components).

	test(parse_2_09, deterministic(Components == [scheme("a"), path("")])) :-
		iri::parse("a:", Components).

	test(parse_2_10, deterministic(Components == [scheme("HTTP"), authority("Example.COM"), path("/A%2fb")])) :-
		iri::parse("HTTP://Example.COM/A%2fb", Components).

	test(parse_2_11, false) :-
		iri::parse("../a", _).

	test(parse_2_12, false) :-
		iri::parse("http://a b/", _).

	% parse/3 and reference_kind/2 tests

	test(parse_3_01, deterministic(Kind == iri)) :-
		iri::parse("http://example.com/", _, Kind).

	test(parse_3_02, deterministic((Components == [authority("example.com"), path("/p")], Kind == network_path))) :-
		iri::parse("//example.com/p", Components, Kind).

	test(parse_3_03, deterministic((Components == [path("/p"), query("q")], Kind == absolute_path))) :-
		iri::parse("/p?q", Components, Kind).

	test(parse_3_04, deterministic((Components == [path("../a"), fragment("f")], Kind == relative_path))) :-
		iri::parse("../a#f", Components, Kind).

	test(parse_3_05, deterministic((Components == [path(""), query("q"), fragment("f")], Kind == query))) :-
		iri::parse("?q#f", Components, Kind).

	test(parse_3_06, deterministic((Components == [path(""), fragment("f")], Kind == fragment))) :-
		iri::parse("#f", Components, Kind).

	test(parse_3_07, deterministic((Components == [path("")], Kind == empty))) :-
		iri::parse("", Components, Kind).

	test(parse_3_08, false) :-
		iri::parse("a b", _, _).

	test(reference_kind_2_01, deterministic(Kind == iri)) :-
		iri::reference_kind("a:b", Kind).

	test(reference_kind_2_02, deterministic(Kind == relative_path)) :-
		iri::reference_kind("a/b:c", Kind).

	test(reference_kind_2_03, deterministic(Kind == empty)) :-
		iri::reference_kind("", Kind).

	test(reference_kind_2_04, false) :-
		iri::reference_kind("a b", _).

	% generate/2 tests

	test(generate_2_01, deterministic(Reference == "http://example.com/p?q#f")) :-
		iri::generate([scheme("http"), authority("example.com"), path("/p"), query("q"), fragment("f")], Reference).

	test(generate_2_02, deterministic(Reference == "http://example.com")) :-
		iri::generate([scheme("http"), authority("example.com")], Reference).

	test(generate_2_03, deterministic(Reference == "//a/p?#")) :-
		iri::generate([authority("a"), path("/p"), query(""), fragment("")], Reference).

	test(generate_2_04, deterministic(Reference == "http:/p")) :-
		iri::generate([scheme("http"), path("/p")], Reference).

	test(generate_2_05, deterministic(Reference == "../a/./b?x")) :-
		iri::generate([path("../a/./b"), query("x")], Reference).

	test(generate_2_06, deterministic(Reference == "")) :-
		iri::generate([], Reference).

	test(generate_2_07, deterministic(Reference == "HTTP://Example.COM/A%2fb")) :-
		iri::generate([scheme("HTTP"), authority("Example.COM"), path("/A%2fb")], Reference).

	test(generate_2_08, deterministic(Reference == "http://example.com/p?q#f")) :-
		iri::generate([fragment("f"), query("q"), path("/p"), authority("example.com"), scheme("http")], Reference).

	test(generate_2_09, deterministic) :-
		forall(
			member(Reference, ["http://a/b?c#d", "//a/b", "../x/./y?", "#f", "?q", "a:b", "http://[::1]:80", ""]),
			(	iri::parse(Reference, Components, _),
				iri::generate(Components, Generated),
				Generated == Reference
			)
		).

	test(generate_2_10, false) :-
		iri::generate([scheme("http"), authority("example.com"), path("/a b")], _).

	test(generate_2_11, false) :-
		iri::generate([path("//x")], _).

	test(generate_2_12, false) :-
		iri::generate([path("a:b")], _).

	test(generate_2_13, false) :-
		iri::generate([scheme("http"), authority("a"), path("p")], _).

	test(generate_2_14, false) :-
		iri::generate([scheme("1http"), path("/p")], _).

	test(generate_2_15, false) :-
		iri::generate([authority("a"), query("x#y")], _).

	% resolve/3 tests

	test(resolve_3_01, deterministic(Resolved == "http://a/b/d/%2E%2E/e")) :-
		iri::resolve("http://a/b/c", "d/%2E%2E/e", Resolved).

	test(resolve_3_02, deterministic(Resolved == "http://A/b/%7e/c")) :-
		iri::resolve("http://A/b/%7e/d", "c", Resolved).

	test(resolve_3_03, deterministic(Resolved == "http://a/b")) :-
		iri::resolve("http://a", "b", Resolved).

	test(resolve_3_04, deterministic(Resolved == "http://a?q")) :-
		iri::resolve("http://a", "?q", Resolved).

	test(resolve_3_05, deterministic(Resolved == "a:c")) :-
		iri::resolve("a:b", "c", Resolved).

	test(resolve_3_06, deterministic(Resolved == "http://a/b")) :-
		iri::resolve("http://a/b#x", "", Resolved).

	test(resolve_3_07, deterministic(Resolved == "http://a/b?q#f")) :-
		iri::resolve("http://a/b?q#x", "#f", Resolved).

	test(resolve_3_08, deterministic(Resolved == "http://c/d")) :-
		iri::resolve("http://a/b", "//c/d", Resolved).

	test(resolve_3_09, deterministic(Resolved == "http://c/d")) :-
		iri::resolve("http://a/b", "http://c/x/../d", Resolved).

	test(resolve_3_10, deterministic(Resolved == "http://a/b/c/")) :-
		iri::resolve("http://a/b/c/d", ".", Resolved).

	test(resolve_3_11, deterministic(Resolved == "http://a/")) :-
		iri::resolve("http://a/b/c/d", "../../..", Resolved).

	test(resolve_3_12, deterministic(Resolved == "http://a/b/c")) :-
		iri::resolve("http://a/b/c", "http://a/b/c", Resolved).

	test(resolve_3_13, false) :-
		iri::resolve("b/c", "d", _).

	test(resolve_3_14, false) :-
		iri::resolve("http://a/b", "x y", _).

	test(resolve_3_15, false) :-
		iri::resolve("http://a b/", "x", _).

	% relativize/3 tests

	test(relativize_3_01, deterministic(Relative == "e")) :-
		iri::relativize("http://a/b/c/d", "http://a/b/c/e", Relative).

	test(relativize_3_02, deterministic(Relative == "../e")) :-
		iri::relativize("http://a/b/c/d", "http://a/b/e", Relative).

	test(relativize_3_03, deterministic(Relative == "../../x")) :-
		iri::relativize("http://a/b/c/d", "http://a/x", Relative).

	test(relativize_3_04, deterministic(Relative == "#f")) :-
		iri::relativize("http://a/b/c/d", "http://a/b/c/d#f", Relative).

	test(relativize_3_05, deterministic(Relative == "")) :-
		iri::relativize("http://a/b/c/d#x", "http://a/b/c/d", Relative).

	test(relativize_3_06, deterministic(Relative == "?y")) :-
		iri::relativize("http://a/b/c/d", "http://a/b/c/d?y", Relative).

	test(relativize_3_07, deterministic(Relative == "d")) :-
		iri::relativize("http://a/b/c/d?q", "http://a/b/c/d", Relative).

	test(relativize_3_08, deterministic(Relative == "./")) :-
		iri::relativize("http://a/b/c/d", "http://a/b/c/", Relative).

	test(relativize_3_09, deterministic(Relative == "g/h?q#f")) :-
		iri::relativize("http://a/b/c/d", "http://a/b/c/g/h?q#f", Relative).

	test(relativize_3_10, deterministic(Relative == "./x:y")) :-
		iri::relativize("http://a/b/c", "http://a/b/x:y", Relative).

	test(relativize_3_11, deterministic(Relative == "/x")) :-
		iri::relativize("http://a", "http://a/x", Relative).

	test(relativize_3_12, deterministic(Relative == "./")) :-
		iri::relativize("http://a/b", "http://a/", Relative).

	test(relativize_3_13, deterministic(Relative == "?q")) :-
		iri::relativize("http://a", "http://a?q", Relative).

	test(relativize_3_14, false) :-
		iri::relativize("http://a/b", "http://c/b", _).

	test(relativize_3_15, false) :-
		iri::relativize("http://a/b", "https://a/b", _).

	test(relativize_3_16, false) :-
		iri::relativize("http://a/b/c", "http://a/b/./d", _).

	test(relativize_3_17, false) :-
		iri::relativize("b/c", "http://a/b", _).

	test(relativize_3_18, deterministic) :-
		forall(
			(	member(Base, ["http://a/b/c/d;p?q", "http://a", "http://a/", "http://a/b/", "http://a/b?x#y", "a:b/c", "http://a/b/c/d/e/f"]),
				member(Target, ["http://a/b/c/d;p?q", "http://a/b/g", "http://a/", "http://a/b/c/", "http://a/b/c/d/e/", "http://a/x/y/z?q#f", "http://a", "http://a?z", "http://a/b/c/d;p#s", "http://a/g:h", "http://a/b/c/d;p?q#"])
			),
			(	\+ \+ iri::relativize(Base, Target, _) ->
				iri::relativize(Base, Target, Relative),
				iri::resolve(Base, Relative, Resolved),
				Resolved == Target
			;	true
			)
		).

	% normalize/2 and equivalent/2 tests

	test(normalize_2_01, deterministic(Normalized == "http://example.com/")) :-
		iri::normalize("HTTP://Example.COM/", Normalized).

	test(normalize_2_02, deterministic(Normalized == "http://example.com/~user")) :-
		iri::normalize("http://example.com/%7euser", Normalized).

	test(normalize_2_03, deterministic(Normalized == "http://example.com/a%2Fb")) :-
		iri::normalize("http://example.com/a%2fb", Normalized).

	test(normalize_2_04, deterministic(Normalized == "http://example.com/b/d")) :-
		iri::normalize("http://example.com/b/./c/../d", Normalized).

	test(normalize_2_05, deterministic(Normalized == "http://example.com/A")) :-
		iri::normalize("http://example.com/%41", Normalized).

	test(normalize_2_06, deterministic(Normalized == "http://User@example.com:80/")) :-
		iri::normalize("http://User@EXAMPLE.com:80/", Normalized).

	test(normalize_2_07, deterministic(Normalized == "a/./b/../c")) :-
		iri::normalize("a/./b/../c", Normalized).

	test(normalize_2_08, deterministic(Normalized == "../a/./b")) :-
		iri::normalize("../a/./b", Normalized).

	test(normalize_2_09, deterministic(Normalized == "/a/b")) :-
		iri::normalize("/a/./b", Normalized).

	test(normalize_2_10, deterministic(Normalized == "http://[::1]/")) :-
		iri::normalize("HTTP://[::1]/", Normalized).

	test(normalize_2_11, deterministic(Normalized == "http://a/b?~%2F#~%3A")) :-
		iri::normalize("http://a/b?%7e%2f#%7E%3a", Normalized).

	test(normalize_2_12, deterministic(Normalized == "http://a/")) :-
		iri::normalize("http://a/%2e", Normalized).

	test(normalize_2_13, deterministic(Normalized == "http://example.com")) :-
		iri::normalize("HTTP://EXAMPLE.COM", Normalized).

	test(normalize_2_14, deterministic(Normalized == "http://a/c")) :-
		iri::normalize("http://a/b/%2E%2E/c", Normalized).

	test(normalize_2_15, false) :-
		iri::normalize("http://a b/", _).

	test(normalize_2_16, false) :-
		iri::normalize("foo:/.//x", _).

	test(normalize_2_17, deterministic(Normalized == "http://a//x")) :-
		iri::normalize("http://a/.//x", Normalized).

	test(equivalent_2_01, deterministic) :-
		iri::equivalent("HTTP://Example.COM/a/./b/%7e", "http://example.com/a/b/~").

	test(equivalent_2_02, deterministic) :-
		iri::equivalent("http://a/%c3%bc", "http://a/%C3%BC").

	test(equivalent_2_03, false) :-
		iri::equivalent("http://a/b", "http://a/c").

	test(equivalent_2_04, false) :-
		iri::equivalent("http://a/%2F", "http://a/").

	test(equivalent_2_05, false) :-
		iri::equivalent("http://a b", "http://a%20b").

	% to_uri/2 and from_uri/2 tests for ASCII text

	test(to_uri_2_01, deterministic(URI == "http://a/b?c#d")) :-
		iri::to_uri("http://a/b?c#d", URI).

	test(to_uri_2_02, false) :-
		iri::to_uri("http://a b", _).

	test(from_uri_2_01, deterministic(IRI == "http://a/b%20c%2F?d#e")) :-
		iri::from_uri("http://a/b%20c%2F?d#e", IRI).

	test(from_uri_2_02, false) :-
		iri::from_uri("http://a b", _).
