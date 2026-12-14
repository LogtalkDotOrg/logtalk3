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


`xpath`
=======

This library implements the XPath 2.0 regular expression functions `matches`,
`replace`, and `tokenize`, as specified by XQuery 1.0 and XPath 2.0 Functions
and Operators (Second Edition). Currently intended as a supporting library
for SPARQL.


API documentation
-----------------

Open the [../../apis/library_index.html#xpath](../../apis/library_index.html#xpath)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(xpath(loader)).

The library also loads the `regular_expressions` library.


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(xpath(tester)).

The tests include adapted cases from the W3C QT3 test suite. Those adapted
tests are for development and are not the authoritative W3C suite. Their
license terms are included in the test files.


Usage
-----

Send messages to `xpath(Representation)`, where `Representation` is `atom`,
`chars`, or `codes`. Input, patterns, flags, replacements, and returned text
use the selected representation. The optional XPath empty-sequence input is
represented by the empty text of that representation.

- `matches(Input, Pattern)` and `matches(Input, Pattern, Flags)` succeed once
  if any substring matches, and fail if there is no match.
- `replace(Input, Pattern, Replacement, Result)` and
  `replace(Input, Pattern, Replacement, Flags, Result)` replace all
  non-overlapping matches.
- `tokenize(Input, Pattern, Tokens)` and
  `tokenize(Input, Pattern, Flags, Tokens)` return the parts between matches.
  Empty input returns the empty list; adjacent separators preserve empty parts.

Flags are text containing zero or more of `s`, `m`, `i`, and `x`. Repeated
flags are allowed. The XPath 3.0 `q` flag and PCRE-specific syntax are not
accepted. Replacement references are `$0`, `$1`, and so on; a literal dollar
sign is written `\$`, and a literal backslash is written `\\`.

For example, using atoms:

	| ?- xpath(atom)::matches(abracadabra, '^a.*a$').
	true.

	| ?- xpath(atom)::replace(abracadabra, 'a(.)', 'a$1$1', Result).
	Result = abbraccaddabbra.

	| ?- xpath(atom)::tokenize('1,15,,24,', ',', Tokens).
	Tokens = ['1', '15', '', '24', ''].

### Errors

Regex errors are raised as `error(xpath_error(Code), Context)`, where `Code`
is `forx0001` for invalid flags, `forx0002` for an invalid pattern,
`forx0003` when `replace` or `tokenize` is given a pattern that matches the
empty string, and `forx0004` for an invalid replacement. Backend resource
and argument errors are not converted into XPath errors. For the `codes`
representation, a non-variable input that is not a valid list of character
codes causes the predicate to fail. On backends without Unicode support, lists
of Unicode scalar values are also accepted, allowing code-point matching without
requiring those values to fit the backend's native character range.


Regular expression syntax
-------------------------

The implementation supports XML Schema character classes, subtraction,
Unicode general categories and blocks, XML name escapes, captures and
backreferences, and Unicode-aware XPath case comparison. Block names and XML
name characters use the tables in XML Schema 1.0 Second Edition and XML 1.0
Third Edition. Full, locale-independent case mappings use the Unicode data
provided by the `unicode_data` library (currently Unicode 17.0);
general categories use the backend Unicode implementation.


Notes
-----

- The matcher includes the shared Unicode character data file directly; it
  does not load the `unicode_data` library.
- The library validates XPath syntax and translates compatible constructs to
  the public `regular_expressions` API. XPath-specific matching uses a local
  engine derived from that library for Unicode case rules, unmatched
  backreferences, and large repetition counts.


Limitations
-----------

- The library does not implement the XPath expression language or XML
  navigation.
- Unicode block ranges, XML name escapes, and Unicode-aware case matching are
  available when the Logtalk `unicode` flag is `full`, including on SICStus
  Prolog. General-category escapes additionally require Unicode-category
  support in the matching engine, currently available on Shumway,
  SWI-Prolog, Trealla Prolog, and XVM. Unsupported features raise a resource
  error. Matching Unicode scalar values without those features remains
  available in the `codes` representation on other backends.
- Both matching engines use backtracking: expressions with nested or
  overlapping repetitions can take substantial time and memory. Patterns are
  parsed for each call, and no public compiled-pattern interface is provided.


Standards
---------

- XQuery 1.0 and XPath 2.0 Functions and Operators (Second Edition)
- XML Schema Part 2: Datatypes Second Edition
- Extensible Markup Language (XML) 1.0 (Third Edition)
