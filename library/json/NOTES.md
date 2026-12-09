________________________________________________________________________

This file is part of Logtalk <https://logtalk.org/>  
SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org> and
Jacinto Dávila <jdavila@optimusprime.ai>  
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


`json`
======

The `json` library provides predicates for parsing and generating data in
the JSON format based on the specification and standard found at:

- https://www.rfc-editor.org/rfc/rfc8259
- https://ecma-international.org/publications-and-standards/standards/ecma-404/

It also supports generating canonical JSON as specified in the JSON
Canonicalization Scheme (JCS):

- https://www.rfc-editor.org/rfc/rfc8785

It includes parametric objects whose parameters allow selecting the
representation for parsed JSON objects (`curly` or `list`), JSON text
strings (`atom`, `chars`, or `codes`) and JSON pairs (`dash`, `equal`,
or `colon`).


API documentation
-----------------

Open the [../../apis/library_index.html#json](../../apis/library_index.html#json)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(json(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(json(tester)).

The tests of the canonical generation of non-ASCII text are in the
`tests_unicode.lgt` file, which is only loaded when the backend supports
Unicode (supplementary plane characters are only tested when the backend
provides full Unicode support).

Some of the sample JSON test files are based on examples published at:

https://www.json.org/


Representation
--------------

The following choices of syntax have been made to represent JSON elements
as terms:

- By default, JSON objects are represented using curly-bracketed terms,
`{Pairs}`, where each pair uses the representation `Key-Value` (see below
for alternative representations).

- Arrays are represented using lists.

- Text strings can be represented as atoms, `chars(List)`, or `codes(List)`.
The default when decoding is to use atoms when using the `json` object. To
decode text strings into lists of chars or codes, use the `json/1` with the
parameter bound to `chars` or `codes`. For example:

		| ?- json::parse(codes([34,104,101,108,108,111,34]), Term).
		Term = hello
		yes

		| ?- json(atom)::parse(codes([34,104,101,108,108,111,34]), Term).
		Term = hello
		yes

		| ?- json(chars)::parse(codes([34,104,101,108,108,111,34]), Term).
		Term = chars([h,e,l,l,o])
		yes

		| ?- json(codes)::parse(codes([34,104,101,108,108,111,34]), Term).
		Term = codes([104,101,108,108,111])
		yes

- The JSON values `false`, `true` and `null` are represented by,
respectively, the `@false`, `@true` and `@null` compound terms.

The following table exemplifies the term equivalents of JSON elements using
default representations for objects, pairs, and strings:

|    JSON                       |    term                       |
| :---------------------------: | :---------------------------: |
|    [1,2]                      |    [1,2]                      |
|    true                       |    @true                      |
|    false                      |    @false                     |
|    null                       |    @null                      |
|    -1                         |    -1                         |
|    [1.2345]                   |    [1.2345]                   |
|    []                         |    []                         |
|    [2147483647]               |    [2147483647]               |
|    [0]                        |    [0]                        |
|    [1234567890123456789]      |    [1234567890123456789]      |
|    [false]                    |    [@false]                   |
|    [-2147483648]              |    [-2147483648]              |
|    {"a":null,"foo":"bar"}     |    {a-@null, foo-bar}         |
|    [2.225073858507201e-308]   |    [2.225073858507201e-308]   |
|    [0,1]                      |    [0,1]                      |
|    [2.2250738585072014e-308]  |    [2.2250738585072014e-308]  |
|    [1.7976931348623157e+308]  |    [1.7976931348623157e+308]  |
|    [0.0]                      |    [0.0]                      |
|    [4294967295]               |    [4294967295]               |
|    [-1234567890123456789]     |    [-1234567890123456789]     |
|    ["foo"]                    |    [foo]                      |
|    [1]                        |    [1]                        |
|    [null]                     |    [@null]                    |
|    [-1.2345]                  |    [-1.2345]                  |
|    [5.0e-324]                 |    [5.0e-324]                 |
|    [-1]                       |    [-1]                       |
|    [true]                     |    [@true]                    |
|    [9223372036854775807]      |    [9223372036854775807]      |

For JSON objects that are two possible term representations:

|    JSON object                |    term (curly)               |
| :---------------------------: | :---------------------------: |
|    {"a":1, "b":2, "c":3}      |    {a-1, b-2, c-3}            |
|    {}                         |    {}                         |

and:

|    JSON object                |    term (list)                |
| :---------------------------: | :---------------------------: |
|    {"a":1, "b":2, "c":3}      |    json([a-1, b-2, c-3])      |
|    {}                         |    json([])                   |

For JSON pairs that are three possible representations:

|    JSON object                |    term (dash)                |
| :---------------------------: | :---------------------------: |
|    {"a":1, "b":2, "c":3}      |    {a-1, b-2, c-3}            |

and:

|    JSON object                |    term (equal)               |
| :---------------------------: | :---------------------------: |
|    {"a":1, "b":2, "c":3}      |    {a=1, b=2, c=3}            |

and:

|    JSON object                |    term (colon)               |
| :---------------------------: | :---------------------------: |
|    {"a":1, "b":2, "c":3}      |    {a:1, b:2, c:3}            |

By default, the curly-term representation and the dash pair representation
are used. The `json/3` parametric object allows selecting the desired
representation choices. For example:

	| ?- json(curly,dash,atom)::parse(atom('{"a":1, "b":2, "c":3}'), JSON).
	JSON = {a-1, b-2, c-3}
	yes

	| ?- json(list,equal,atom)::parse(atom('{"a":1, "b":2, "c":3}'), JSON).
	JSON = json([a=1, b=2, c=3])
	yes

	| ?- json(curly,colon,atom)::parse(atom('{"a":1, "b":2, "c":3}'), JSON).
	JSON = {a:1, b:2, c:3}
	yes


Encoding
--------

Encoding is accomplished using the ``generate/2`` predicate. For example:

	| ?- json::generate(codes(Encoding), [a,{b-c}]).
	Encoding = [91,34,97,34,44,123,34,98,34,58,34,99,34,125,93]
	yes

Alternatively:

	| ?- json::generate(chars(Encoding), [a,{b-c}]).
	Encoding = ['[','"',a,'"',',','{','"',b,'"',:,'"',c,'"','}',']']
	Yes

	| ?- json::generate(atom(Encoding), [a,{b-c}]).
	Encoding = '["a",{"b":"c"}]'
	Yes

Notice that `generate/2` takes, as second argument, a Prolog term that
corresponds to the JSON syntax in Prolog and produces the corresponding
JSON output in the format specified in the first argument: (`codes(Variable)`,
`stream(Stream)`, `file(File)`, `chars(Variable)` or `atom(Variable)`).


Canonical encoding
------------------

The ``generate_canonical/2`` predicate generates JSON using the JSON
Canonicalization Scheme (JCS) specified in RFC 8785, which is useful for
hashing and signing JSON data. It supports the same sink arguments as
``generate/2`` (`codes(Variable)`, `stream(Stream)`, `file(File)`,
`chars(Variable)` and `atom(Variable)`) and the term representations of
the parametric objects. For example:

	| ?- json::generate_canonical(atom(Encoding), {numbers-[333333333.33333329, 1.0e30, 4.50, 2.0e-3, 1.0e-27], string-'a/b', literals-[@null, @true, @false]}).
	Encoding = '{"literals":[null,true,false],"numbers":[333333333.3333333,1e+30,4.5,0.002,1e-27],"string":"a/b"}'
	yes

The generated text has no insignificant white space, object members are
sorted by name using the UTF-16 code unit order (thus, characters above
U+FFFF sort by their surrogate pairs, which differs from sorting by code
point), strings are escaped minimally (only `\b`, `\t`, `\n`, `\f`, `\r`,
`\"`, and `\\`, plus lowercase `\u00xx` escapes for the other control
characters below U+0020; the `/` character and non-ASCII characters are
written as is), and numbers are serialized as the ECMAScript
`Number.prototype.toString()` method does (RFC 8785 section 3.2.2.3).
Integers are written as is. Floats are written using the shortest digit
sequence that round-trips; integral floats are written without a fraction
(e.g. `1.0` is written as `1` and `-0.0` as `0`), and the decimal form is
used for exponents from -7 to 20 (e.g. `0.000001` and `100000000000000000000`)
with the exponent form otherwise (e.g. `1e-7`, `1.5e-7`, and `1e+21`).
Literals `@true`, `@false`, and `@null` are written as `true`, `false`,
and `null`.

The shortest digit sequence is computed portably using integer arithmetic
on the exact decimal expansion of the float and by testing candidates using
the backend ``number_codes/2`` predicate to parse them back; it doesn't
depend on how the backend prints floats. This requires that the backend
reads floats correctly rounded, which is the case for the supported backends.
Notice that, as in the case of JavaScript, the specification does not
handle integers that cannot be exactly represented as IEEE 754 double
precision floats: integers are written as is, regardless of their
magnitude, and it is the responsibility of the application to avoid them
if the consumers of the canonical output are limited to double precision
numbers. Non-finite floats cannot be represented in JSON. Duplicate object
member names are not detected. Sorting members requires processing the
whole object before writing it. Object member names that are not atoms,
`chars(Chars)`, or `codes(Codes)` terms and terms that cannot be
represented in JSON result in a `domain_error(json_term, Term)` error.

Some backends normalize atoms containing certain characters (e.g. U+FB33
in XVM); if the normalization is a concern, use `chars(Chars)` or
`codes(Codes)` text representations and the `chars(Variable)` or
`codes(Variable)` sinks.


Decoding
--------

Decoding is accomplished using the ``parse/2`` predicate. For example, to
decode a given json file:

	| ?- json::parse(file('simple/roundtrip_array_obj_array.json'), Term).
	Term = [{a-[b]}]
	yes

The `parse/2` predicate first argument must indicate the input source
(`codes(Codes)`, `stream(Stream)`, `line(Stream)`, `file(Path)`,
`chars(Chars)` or `atom(Atom)`) containing a JSON payload to be
decoded into the Prolog term in the second argument.


Known issues
------------

Some tests, notably `parse_simple_valid_files` and `roundtrip_hexadecimals`,
fail on backends such as ECLiPSe and GNU Prolog that don't support Unicode.
