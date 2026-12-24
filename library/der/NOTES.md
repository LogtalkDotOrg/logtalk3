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

`der`
=====

The `der` library parses and generates byte lists for common ASN.1 types
using the Distinguished Encoding Rules in
[ITU-T X.690](https://www.itu.int/rec/T-REC-X.690-202102-I/en).
It can represent structures such as algorithm identifiers, public and
private key containers, and signatures. Applications supply the ASN.1
schema checks for each structure.


API documentation
-----------------

Open the [../../apis/library_index.html#der](../../apis/library_index.html#der)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(der(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(der(tester)).

The tests include the Ed25519 public key from
[RFC 8410, section 10.1](https://www.rfc-editor.org/rfc/rfc8410.html#section-10.1),
a composite public key structure, signed integer boundaries, and malformed
encodings.


Parsing and generating
----------------------

Use `parse(Bytes, Term)` to read exactly one value. For example, the
Ed25519 algorithm identifier contains just its object identifier.

	| ?- der::parse([48,5,6,3,43,101,112], Term).
	Term = sequence([oid([1,3,101,112])])
	yes

Use `parse(Bytes, Term, Rest)` when more bytes may follow. The whole
input must be a byte list. Only the first value is decoded.

	| ?- der::parse([2,1,7,5,0], First, Rest).
	First = integer(7)
	Rest = [5,0]
	yes

Use `generate(Term, Bytes)` to encode one ground term. The following
example encodes an RSA algorithm identifier with a NULL parameter.

	| ?- der::generate(sequence([oid([1,2,840,113549,1,1,1]),null]), Bytes).
	Bytes = [48,13,6,9,42,134,72,134,247,13,1,1,1,5,0]
	yes


Value representation
--------------------

`generate/2` accepts an atom or a list of character codes for `Text`
in character string and time terms. Both forms produce the same bytes.
`parse/2` and `parse/3` always return code lists for these fields, so
decoding arbitrary input does not create atoms from its text.

	| ?- der::generate(printable_string('ABC'), Bytes),
	     der::parse(Bytes, Term).
	Bytes = [19,3,65,66,67]
	Term = printable_string([65,66,67])
	yes

- `null`, `boolean(false)`, and `boolean(true)` represent NULL and BOOLEAN.
- `integer(N)` represents a signed integer. `enumerated(N)` takes a
  non-negative integer.
- `octet_string(Bytes)` holds a list of integers from 0 to 255.
  `bit_string(Unused, Bytes)` also records the number of unused low bits
  in the final byte. These bits must be zero. The count ranges from 0 to
  7 and must be 0 for an empty string.
- `oid(Arcs)` holds at least two non-negative integer arcs. The first is
  0, 1, or 2. For 0 and 1, the second is at most 39. `relative_oid(Arcs)`
  takes one or more non-negative arcs.
- `utf8_string(Text)` takes Unicode scalar values. `numeric_string(Text)`,
  `printable_string(Text)`, `ia5_string(Text)`, and `visible_string(Text)`
  use the corresponding ASN.1 character sets.
- `utc_time(Text)` uses `YYMMDDhhmmssZ` with years interpreted as
  1950 through 2049. `generalized_time(Text)` uses `YYYYMMDDhhmmssZ`
  and also accepts fractional seconds as in
  `generalized_time('20260301120000.125Z')`. Seconds range from 00 to 59.
- `sequence(Terms)` preserves element order. `set_of(Terms)` sorts by
  complete DER encodings on generation and preserves duplicates.
- `tagged(Class, Number, primitive(Bytes))` and
  `tagged(Class, Number, constructed(Terms))` represent non-universal
  tags. The class is `context`, `application`, or `private`. The tag
  number is a non-negative integer.

For example, an explicit context-specific tag numbered 0 wraps a single
encoded value.

	| ?- der::parse([160,3,2,1,2], Term).
	Term = tagged(context, 0, constructed([integer(2)]))
	yes

BIT STRING and OCTET STRING contents remain opaque. When a schema specifies
an embedded DER value, parse its contents separately.

	| ?- der::parse([4,4,4,2,10,20], octet_string(Inner)),
	     der::parse(Inner, Value).
	Inner = [4,2,10,20]
	Value = octet_string([10,20])
	yes


Large integers
--------------

The generator also accepts `unsigned_integer(Bytes)` for a non-empty,
big-endian magnitude. It removes redundant leading zeros and adds a
sign byte when necessary. This is useful for encoding the two positive
integers in an ECDSA signature.

	| ?- der::generate(sequence([unsigned_integer([128]),unsigned_integer([42])]), Bytes).
	Bytes = [48,7,2,2,0,128,2,1,42]
	yes

The parser returns `integer(N)` whenever the backend can represent the
value. Otherwise it returns `integer_bytes(Bytes)`, where the bytes are
the minimal signed two's-complement contents in big-endian order.
The generator accepts this form on all backends. Tag numbers, ENUMERATED
values, OID arcs, and the combined first two OID arcs must fit in a
backend integer.


Validation
----------

The parser rejects indefinite lengths, non-minimal lengths, tags,
integer encodings and OID components, invalid string encodings, nonzero
padding bits, and unsorted SET OF values. It checks each child against
its enclosing length. The `parse/2` predicate also rejects trailing bytes.

The library supports the types listed above. It interprets universal tag
17 as SET OF. A schema is needed to distinguish SET from SET OF, interpret
implicit tags, enforce field types and defaults, and validate key lengths
and algorithm parameters. Applications processing external data should
bound input sizes before parsing.
