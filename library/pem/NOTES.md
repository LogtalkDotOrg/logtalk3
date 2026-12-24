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


`pem`
=====

The `pem` library parses and generates PEM textual encodings using
the boundaries and Base64 format described in
[RFC 7468](https://www.rfc-editor.org/rfc/rfc7468.html).
It supports individual blocks and ordered bundles such as certificate
chains. Each block contains a label atom and a list of bytes.

The library treats the payload as opaque data. It requires neither
`crypto` nor `der`. Applications can pass the bytes to a decoder for
the expected format. A matching label alone does not establish that
a key or certificate is valid. **PEM encoding does not encrypt data.**


API documentation
-----------------

Open the [../../apis/library_index.html#pem](../../apis/library_index.html#pem)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(pem(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(pem(tester)).

Tests include the Ed25519 public key from [RFC 8410, section 10.1](https://www.rfc-editor.org/rfc/rfc8410.html#section-10.1),
line wrapping, multiple blocks, malformed encodings, and file and stream
handling.


Single blocks
-------------

Use `generate(Sink, Label, Bytes)` to encode one block. The following
example uses a custom label for three bytes.

	| ?- pem::generate(atom(Text), 'DATA', [1,2,3]).
	Text = '-----BEGIN DATA-----\nAQID\n-----END DATA-----\n'
	yes

Use `parse(Source, Label, Bytes)` to decode exactly one block. The
parser checks that the opening and closing labels match.

	| ?- pem::parse(atom('-----BEGIN DATA-----\nAQID\n-----END DATA-----\n'), Label, Bytes).
	Label = 'DATA'
	Bytes = [1,2,3]
	yes


Bundles
-------

Use `parse_all(Source, Blocks)` and `generate_all(Sink, Blocks)` for
a non-empty list of `pem(Label, Bytes)` terms. The predicates preserve
the order of the blocks and any duplicates.

	| ?- pem::generate_all(codes(Codes), [pem('A',[0]), pem('B',[255])]),
	     pem::parse_all(codes(Codes), Blocks).
	Blocks = [pem('A',[0]),pem('B',[255])]
	...

To read a certificate chain from a file, use a file source.

	| ?- pem::parse_all(file('chain.pem'), Certificates).


Sources and sinks
-----------------

All four predicates accept the following text representations.

- `atom(Atom)` for an atom.
- `chars(Chars)` for a list of characters.
- `codes(Codes)` for a list of character codes.
- `file(Path)` for a text file named by a path atom.
- `stream(Stream)` for an open text stream or its alias.

For an `atom/1`, `chars/1`, or `codes/1` sink, use a variable to collect
the generated text. Supplying the text instead checks for an exact match,
including line breaks and the final newline. A mismatch causes generation
to fail.

The library defines the `pem_sink` type. Use `type::valid(pem_sink, Sink)`
or `type::check(pem_sink, Sink, Context)` to validate a destination before
preparing the payload. Checking a file sink validates the path argument
without opening the file or checking write permissions.

A file sink replaces the file contents. The generator validates the
entire bundle before opening the file or writing to a stream. The parser
reads the entire source, including a stream up to the end of the stream.
The caller retains ownership of supplied streams. Both parsing and
generation hold the complete text in memory.


Encoding and validation
-----------------------

The library uses the following rules for interoperability with key and
certificate formats.

- Labels are non-empty, case-sensitive atoms consisting of printable
  ASCII characters. Letters must be uppercase. A space or hyphen can
  separate two label characters. Leading, trailing, and adjacent
  separators are invalid.
- Payloads are non-empty lists of integers from 0 to 255. The generator
  uses the standard Base64 alphabet and padding, wraps lines at 64
  characters, and ends each block with a newline.
- The parser accepts LF, CRLF, and CR line endings, an optional final
  newline, ASCII whitespace in the Base64 body, and different line
  lengths. It rejects invalid Base64 characters, misplaced padding,
  and nonzero unused padding bits.
- Each boundary occupies a separate line. Only whitespace may appear
  outside the blocks. Explanatory text and legacy PEM headers such as
  `Proc-Type` are unsupported. The single-block parser rejects bundles.
