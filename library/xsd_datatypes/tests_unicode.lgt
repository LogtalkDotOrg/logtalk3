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


	% non-ASCII characters in lexical forms; characters that are hard to read
	% or edit are written using the ISO Prolog \xHHHH\ escape sequence

	test(xsd_datatypes_unicode_string_01, false) :-
		xsd::valid(string, "a\xFFFE\b").

	test(xsd_datatypes_unicode_string_02, false) :-
		xsd::valid(string, "a\xD7FF\\xE000\\xFFFD\\x10000\\x10FFFF\\xFFFF\").

	test(xsd_datatypes_unicode_string_03, deterministic) :-
		xsd::valid(string, "a\xD7FF\\xE000\\xFFFD\\x10000\\x10FFFF\").

	test(xsd_datatypes_unicode_string_04, deterministic(Value == "r\xE9\sum\xE9\ \x4F60\\x597D\")) :-
		xsd::value(token, "r\xE9\sum\xE9\ \x4F60\\x597D\", Value).

	test(xsd_datatypes_unicode_language_05, false) :-
		xsd::valid(language, "\xE9\n").

	test(xsd_datatypes_unicode_any_uri_06, deterministic) :-
		xsd::valid(anyURI, "http://example.com/D\xFC\rst").

	test(xsd_datatypes_unicode_any_uri_07, deterministic) :-
		xsd::valid(anyURI, "http://r\xE9\sum\xE9\.example.org/\x4F60\").

	test(xsd_datatypes_unicode_names_08, deterministic) :-
		xsd::valid('NCName', "r\xE9\sum\xE9\-\x4F60\\x597D\\x10000\").

	test(xsd_datatypes_unicode_names_09, deterministic) :-
		xsd::valid('NMTOKEN', "1\xB7\\x300\\x203F\").

	test(xsd_datatypes_unicode_names_10, false) :-
		xsd::valid('Name', "\xB7\abc").

	test(xsd_datatypes_unicode_names_11, false) :-
		xsd::valid('NCName', "a\xD7\b").
