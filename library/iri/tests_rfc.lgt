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


	% RFC 3986 section 5.4.1 normal examples; the base IRI is "http://a/b/c/d;p?q"

	test(iri_rfc3986_resolve_normal_01, deterministic(Resolved == "g:h")) :-
		iri::resolve("http://a/b/c/d;p?q", "g:h", Resolved).

	test(iri_rfc3986_resolve_normal_02, deterministic(Resolved == "http://a/b/c/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "g", Resolved).

	test(iri_rfc3986_resolve_normal_03, deterministic(Resolved == "http://a/b/c/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "./g", Resolved).

	test(iri_rfc3986_resolve_normal_04, deterministic(Resolved == "http://a/b/c/g/")) :-
		iri::resolve("http://a/b/c/d;p?q", "g/", Resolved).

	test(iri_rfc3986_resolve_normal_05, deterministic(Resolved == "http://a/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "/g", Resolved).

	test(iri_rfc3986_resolve_normal_06, deterministic(Resolved == "http://g")) :-
		iri::resolve("http://a/b/c/d;p?q", "//g", Resolved).

	test(iri_rfc3986_resolve_normal_07, deterministic(Resolved == "http://a/b/c/d;p?y")) :-
		iri::resolve("http://a/b/c/d;p?q", "?y", Resolved).

	test(iri_rfc3986_resolve_normal_08, deterministic(Resolved == "http://a/b/c/g?y")) :-
		iri::resolve("http://a/b/c/d;p?q", "g?y", Resolved).

	test(iri_rfc3986_resolve_normal_09, deterministic(Resolved == "http://a/b/c/d;p?q#s")) :-
		iri::resolve("http://a/b/c/d;p?q", "#s", Resolved).

	test(iri_rfc3986_resolve_normal_10, deterministic(Resolved == "http://a/b/c/g#s")) :-
		iri::resolve("http://a/b/c/d;p?q", "g#s", Resolved).

	test(iri_rfc3986_resolve_normal_11, deterministic(Resolved == "http://a/b/c/g?y#s")) :-
		iri::resolve("http://a/b/c/d;p?q", "g?y#s", Resolved).

	test(iri_rfc3986_resolve_normal_12, deterministic(Resolved == "http://a/b/c/;x")) :-
		iri::resolve("http://a/b/c/d;p?q", ";x", Resolved).

	test(iri_rfc3986_resolve_normal_13, deterministic(Resolved == "http://a/b/c/g;x")) :-
		iri::resolve("http://a/b/c/d;p?q", "g;x", Resolved).

	test(iri_rfc3986_resolve_normal_14, deterministic(Resolved == "http://a/b/c/g;x?y#s")) :-
		iri::resolve("http://a/b/c/d;p?q", "g;x?y#s", Resolved).

	test(iri_rfc3986_resolve_normal_15, deterministic(Resolved == "http://a/b/c/d;p?q")) :-
		iri::resolve("http://a/b/c/d;p?q", "", Resolved).

	test(iri_rfc3986_resolve_normal_16, deterministic(Resolved == "http://a/b/c/")) :-
		iri::resolve("http://a/b/c/d;p?q", ".", Resolved).

	test(iri_rfc3986_resolve_normal_17, deterministic(Resolved == "http://a/b/c/")) :-
		iri::resolve("http://a/b/c/d;p?q", "./", Resolved).

	test(iri_rfc3986_resolve_normal_18, deterministic(Resolved == "http://a/b/")) :-
		iri::resolve("http://a/b/c/d;p?q", "..", Resolved).

	test(iri_rfc3986_resolve_normal_19, deterministic(Resolved == "http://a/b/")) :-
		iri::resolve("http://a/b/c/d;p?q", "../", Resolved).

	test(iri_rfc3986_resolve_normal_20, deterministic(Resolved == "http://a/b/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "../g", Resolved).

	test(iri_rfc3986_resolve_normal_21, deterministic(Resolved == "http://a/")) :-
		iri::resolve("http://a/b/c/d;p?q", "../..", Resolved).

	test(iri_rfc3986_resolve_normal_22, deterministic(Resolved == "http://a/")) :-
		iri::resolve("http://a/b/c/d;p?q", "../../", Resolved).

	test(iri_rfc3986_resolve_normal_23, deterministic(Resolved == "http://a/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "../../g", Resolved).

	% RFC 3986 section 5.4.2 abnormal examples

	test(iri_rfc3986_resolve_abnormal_01, deterministic(Resolved == "http://a/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "../../../g", Resolved).

	test(iri_rfc3986_resolve_abnormal_02, deterministic(Resolved == "http://a/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "../../../../g", Resolved).

	test(iri_rfc3986_resolve_abnormal_03, deterministic(Resolved == "http://a/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "/./g", Resolved).

	test(iri_rfc3986_resolve_abnormal_04, deterministic(Resolved == "http://a/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "/../g", Resolved).

	test(iri_rfc3986_resolve_abnormal_05, deterministic(Resolved == "http://a/b/c/g.")) :-
		iri::resolve("http://a/b/c/d;p?q", "g.", Resolved).

	test(iri_rfc3986_resolve_abnormal_06, deterministic(Resolved == "http://a/b/c/.g")) :-
		iri::resolve("http://a/b/c/d;p?q", ".g", Resolved).

	test(iri_rfc3986_resolve_abnormal_07, deterministic(Resolved == "http://a/b/c/g..")) :-
		iri::resolve("http://a/b/c/d;p?q", "g..", Resolved).

	test(iri_rfc3986_resolve_abnormal_08, deterministic(Resolved == "http://a/b/c/..g")) :-
		iri::resolve("http://a/b/c/d;p?q", "..g", Resolved).

	test(iri_rfc3986_resolve_abnormal_09, deterministic(Resolved == "http://a/b/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "./../g", Resolved).

	test(iri_rfc3986_resolve_abnormal_10, deterministic(Resolved == "http://a/b/c/g/")) :-
		iri::resolve("http://a/b/c/d;p?q", "./g/.", Resolved).

	test(iri_rfc3986_resolve_abnormal_11, deterministic(Resolved == "http://a/b/c/g/h")) :-
		iri::resolve("http://a/b/c/d;p?q", "g/./h", Resolved).

	test(iri_rfc3986_resolve_abnormal_12, deterministic(Resolved == "http://a/b/c/h")) :-
		iri::resolve("http://a/b/c/d;p?q", "g/../h", Resolved).

	test(iri_rfc3986_resolve_abnormal_13, deterministic(Resolved == "http://a/b/c/g;x=1/y")) :-
		iri::resolve("http://a/b/c/d;p?q", "g;x=1/./y", Resolved).

	test(iri_rfc3986_resolve_abnormal_14, deterministic(Resolved == "http://a/b/c/y")) :-
		iri::resolve("http://a/b/c/d;p?q", "g;x=1/../y", Resolved).

	test(iri_rfc3986_resolve_abnormal_15, deterministic(Resolved == "http://a/b/c/g?y/./x")) :-
		iri::resolve("http://a/b/c/d;p?q", "g?y/./x", Resolved).

	test(iri_rfc3986_resolve_abnormal_16, deterministic(Resolved == "http://a/b/c/g?y/../x")) :-
		iri::resolve("http://a/b/c/d;p?q", "g?y/../x", Resolved).

	test(iri_rfc3986_resolve_abnormal_17, deterministic(Resolved == "http://a/b/c/g#s/./x")) :-
		iri::resolve("http://a/b/c/d;p?q", "g#s/./x", Resolved).

	test(iri_rfc3986_resolve_abnormal_18, deterministic(Resolved == "http://a/b/c/g#s/../x")) :-
		iri::resolve("http://a/b/c/d;p?q", "g#s/../x", Resolved).

	test(iri_rfc3986_resolve_abnormal_19, deterministic(Resolved == "http:g")) :-
		iri::resolve("http://a/b/c/d;p?q", "http:g", Resolved).

	% non-strict mode (RFC 3986 section 5.2.2)

	test(iri_rfc3986_resolve_non_strict_01, deterministic(Resolved == "http://a/b/c/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "http:g", Resolved, [strict(false)]).

	test(iri_rfc3986_resolve_non_strict_02, deterministic(Resolved == "http://a/b/c/g")) :-
		iri::resolve("http://a/b/c/d;p?q", "HTTP:g", Resolved, [strict(false)]).

	test(iri_rfc3986_resolve_non_strict_03, deterministic(Resolved == "g:h")) :-
		iri::resolve("http://a/b/c/d;p?q", "g:h", Resolved, [strict(false)]).

	test(iri_rfc3986_resolve_non_strict_04, deterministic(Resolved == "http://g")) :-
		iri::resolve("http://a/b/c/d;p?q", "http://g", Resolved, [strict(false)]).

	test(iri_rfc3986_resolve_non_strict_05, deterministic(Resolved == "http:g")) :-
		iri::resolve("http://a/b/c/d;p?q", "http:g", Resolved, [strict(true)]).

	test(iri_rfc3986_resolve_non_strict_06, deterministic(Resolved == "http://a/b/c/g?y")) :-
		iri::resolve("http://a/b/c/d;p?q", "http:g?y", Resolved, [strict(false)]).

	% RFC 3986 section 6.2 normalization examples

	test(iri_rfc3986_normalize_01, deterministic) :-
		iri::equivalent("example://a/b/c/%7Bfoo%7D", "eXAMPLE://a/./b/../b/%63/%7bfoo%7d").

	test(iri_rfc3986_normalize_02, deterministic(Normalized == "http://example.com/")) :-
		iri::normalize("http://example.com", Normalized, [scheme_based(true)]).

	test(iri_rfc3986_normalize_03, deterministic) :-
		iri::equivalent("http://example.com:/", "http://example.com/", [scheme_based(true)]).

	test(iri_rfc3986_normalize_04, deterministic) :-
		iri::equivalent("http://example.com:80/", "http://example.com/", [scheme_based(true)]).

	% RFC 3986 section 5.2.4 remove_dot_segments examples

	test(iri_rfc3986_resolve_dot_segments_01, deterministic(Resolved == "http://a/a/g")) :-
		iri::resolve("http://a/", "/a/b/c/./../../g", Resolved).

	test(iri_rfc3986_resolve_dot_segments_02, deterministic(Resolved == "http://a/mid/6")) :-
		iri::resolve("http://a/", "/mid/content=5/../6", Resolved).

	% RFC 3987 section 3.1 and 3.2 examples are in the Unicode tests

	% RFC 3986 section 1.1.2 examples

	test(iri_rfc3986_parse_01, deterministic(Components == [scheme("ftp"), authority("ftp.is.co.za"), path("/rfc/rfc1808.txt")])) :-
		iri::parse("ftp://ftp.is.co.za/rfc/rfc1808.txt", Components).

	test(iri_rfc3986_parse_02, deterministic(Components == [scheme("http"), authority("www.ietf.org"), path("/rfc/rfc2396.txt")])) :-
		iri::parse("http://www.ietf.org/rfc/rfc2396.txt", Components).

	test(iri_rfc3986_parse_03, deterministic(Components == [scheme("ldap"), authority("[2001:db8::7]"), path("/c=GB"), query("objectClass?one")])) :-
		iri::parse("ldap://[2001:db8::7]/c=GB?objectClass?one", Components).

	test(iri_rfc3986_parse_04, deterministic(Components == [scheme("telnet"), authority("192.0.2.16:80"), path("/")])) :-
		iri::parse("telnet://192.0.2.16:80/", Components).

	test(iri_rfc3986_parse_05, deterministic(Components == [scheme("foo"), authority("example.com:8042"), path("/over/there"), query("name=ferret"), fragment("nose")])) :-
		iri::parse("foo://example.com:8042/over/there?name=ferret#nose", Components).
