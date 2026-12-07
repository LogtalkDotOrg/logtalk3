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


`iri`
=====

This library implements validation, parsing, generating, resolution,
relativization, and conversion of Internationalized Resource Identifiers
(IRIs) following the RFC 3987 grammar and the RFC 3986 nomenclature. It is
intended to be used as a foundation for libraries that must handle IRIs as
opaque sequences of Unicode code points, such as RDF syntaxes.

The predicates are defined in the `iri(_Representation_)` parametric object,
where `_Representation_` must be one of:

- `atom` - text is represented by atoms
- `chars` - text is represented by lists of characters
- `codes` - text is represented by lists of character codes

The API follows the one of the `url` library where applicable. The main
difference is that, in the `url` library, parsing, generating, and resolving
normalize their arguments (e.g. non-ASCII characters are percent-encoded),
which changes the identity of an IRI. In this library, only the `normalize/2-3`
and `equivalent/2-3` predicates perform normalization. All other predicates
preserve the case, percent-encoded octets, and non-ASCII characters in their
arguments. The `to_uri/2` and `from_uri/2` predicates can be used to convert
between IRIs and URIs when interoperability with the `url` library is
required.


API documentation
-----------------

Open the [../../apis/library_index.html#iri](../../apis/library_index.html#iri)
link in a web browser.


Loading
-------

To load this library, load its `loader.lgt` file:

	| ?- logtalk_load(iri(loader)).


Testing
-------

To test this library, load its `tester.lgt` file:

	| ?- logtalk_load(iri(tester)).


Usage
-----

### Validating

The `valid/1` predicate succeeds for IRIs (i.e. references with a scheme).
The `valid_reference/1` predicate succeeds for any IRI reference, including
relative references and the empty reference:

	| ?- iri(atom)::valid('http://example.com/Dürst?q#f').
	true.

	| ?- iri(atom)::valid('../a/b').
	false.

	| ?- iri(atom)::valid_reference('../a/b').
	true.

Both predicates implement the RFC 3987 grammar. In particular, they reject
spaces and characters such as `<`, `>`, `"`, `{`, `}`, `|`, `^`, and the
backtick, and accept non-ASCII characters in the `ucschar` ranges (and
`iprivate` characters in the query component only).
IPv6 and IPvFuture literals are fully validated. Percent-encoded octets must
be well-formed but are not required to represent valid UTF-8.

### Parsing

The `parse/2` predicate returns a list of components. The `path/1` component
is always present. The `authority/1`, `query/1`, and `fragment/1` components
are only present when defined, which allows distinguishing between an absent
and an empty component:

	| ?- iri(atom)::parse('http://example.com/a?#', Components).
	Components = [scheme(http), authority('example.com'), path('/a'), query(''), fragment('')].

	| ?- iri(atom)::parse('file:///etc/hosts', Components).
	Components = [scheme(file), authority(''), path('/etc/hosts')].

The `parse/3` and `reference_kind/2` predicates accept any IRI reference and
classify it as one of `iri`, `network_path`, `absolute_path`, `relative_path`,
`query`, `fragment`, or `empty`:

	| ?- iri(atom)::parse('../users/42#details', Components, Kind).
	Components = [path('../users/42'), fragment(details)],
	Kind = relative_path.

### Generating

The `generate/2` predicate recomposes a reference from its components (RFC
3986 section 5.3) without normalizing them. It fails if the generated text is
not a valid reference that parses back into the same components (e.g. a path
beginning with `//` and no authority):

	| ?- iri(atom)::generate([scheme(http), authority('Example.COM'), path('/a%2fb')], IRI).
	IRI = 'http://Example.COM/a%2fb'.

### Resolving and relativizing

The `resolve/3` predicate implements the RFC 3986 section 5.2 algorithm
(strict mode), including the removal of dot segments from the resolved path.
Everything else is preserved. For example, percent-encoded dot segments are
not dot segments:

	| ?- iri(atom)::resolve('http://example.com/a/b/c', '../d', Resolved).
	Resolved = 'http://example.com/a/d'.

	| ?- iri(atom)::resolve('http://example.com/a/b/c', 'd/%2E%2E/e', Resolved).
	Resolved = 'http://example.com/a/b/d/%2E%2E/e'.

	| ?- iri(atom)::resolve('http://example.com/a/b', '', Resolved).
	Resolved = 'http://example.com/a/b'.

The `resolve/4` predicate accepts the `strict(Boolean)` option (default `true`).
With `strict(false)`, a reference with the same scheme as the base IRI is
treated as a relative reference (RFC 3986 section 5.2.2):

	| ?- iri(atom)::resolve('http://example.com/a/b', 'http:c', Resolved).
	Resolved = 'http:c'.

	| ?- iri(atom)::resolve('http://example.com/a/b', 'http:c', Resolved, [strict(false)]).
	Resolved = 'http://example.com/a/c'.

The `relativize/3` predicate computes a relative reference (possibly empty)
that resolves back to the target:

	| ?- iri(atom)::relativize('http://example.com/a/b/c', 'http://example.com/v1', Relative).
	Relative = '../../v1'.

	| ?- iri(atom)::relativize('http://example.com/a/b/c#x', 'http://example.com/a/b/c', Relative).
	Relative = ''.

### Normalizing

The `normalize/2` predicate applies the RFC 3986 syntax-based normalization:
ASCII case normalization of the scheme and host, uppercase hexadecimal digits
in percent-encoded octets, decoding of percent-encoded unreserved ASCII
characters, and removal of dot segments. In relative path references, leading
`..` segments are preserved and a `./` prefix is added when needed to keep the
result a relative path reference; a path starting with `//` and without an
authority is prefixed with `/.` (e.g. `foo:/.//x`). It does not perform Unicode
normalization or IDNA processing. The `equivalent/2` predicate compares two
references after normalizing them:

	| ?- iri(atom)::normalize('HTTP://Example.COM/a/./b/%7euser?%7e', Normalized).
	Normalized = 'http://example.com/a/b/~user?~'.

	| ?- iri(atom)::normalize('../a/./b/../c', Normalized).
	Normalized = '../a/c'.

	| ?- iri(atom)::equivalent('http://a/%c3%bc', 'http://a/%C3%BC').
	true.

The `normalize/3` and `equivalent/3` predicates accept the
`scheme_based(Boolean)` option (default `false`), which enables the RFC 3986
section 6.2.3 scheme-based normalization for the `http`, `https`, `ws`, `wss`,
`ftp`, and `file` schemes: empty ports and default ports are removed, an empty
path with an authority becomes `/`, and the `localhost` authority of `file`
IRIs is removed:

	| ?- iri(atom)::normalize('HTTP://Example.COM:80', Normalized, [scheme_based(true)]).
	Normalized = 'http://example.com/'.

	| ?- iri(atom)::equivalent('file://localhost/a', 'file:///a', [scheme_based(true)]).
	true.

### Converting between IRIs and URIs

The `to_uri/2` predicate percent-encodes, using UTF-8, all non-ASCII
characters in an IRI reference (RFC 3987 section 3.1). Host names are
percent-encoded instead of being converted using IDNA. The `from_uri/2`
predicate performs the reverse conversion (RFC 3987 section 3.2), only
decoding the percent-encoded UTF-8 sequences that represent characters
allowed in IRIs. Other percent-encoded octets (including those representing
ASCII characters, invalid UTF-8 sequences, and private use characters outside
the query component) are preserved:

	| ?- iri(atom)::to_uri('http://example.org/Dürst', URI).
	URI = 'http://example.org/D%C3%BCrst'.

	| ?- iri(atom)::from_uri('http://example.org/D%C3%BCrst%2F', IRI).
	IRI = 'http://example.org/Dürst%2F'.


Character encoding
------------------

The predicates handle text as sequences of Unicode code points. Non-ASCII
characters in IRIs are only supported when the backend Prolog compiler
supports Unicode. The test suite skips the Unicode tests when the `unicode`
flag is set to `unsupported`.


Standards
---------

- RFC 3987: Internationalized Resource Identifiers (IRIs)
- RFC 3986: Uniform Resource Identifier (URI): Generic Syntax


Limitations
-----------

- Validation follows the RFC 3987 grammar only. There are no scheme-specific
  checks (e.g. `http` requiring a non-empty host, port ranges, or the
  syntax of `urn` namespace identifiers). Ports are only checked to be
  sequences of digits (as per `port = *DIGIT`), and empty hosts are accepted.
- Zone identifiers in IPv6 literals (RFC 6874) are not supported.
- Percent-encoded octets are checked for well-formedness but not required to
  form valid UTF-8 sequences. The `from_uri/2` predicate only decodes valid
  UTF-8 sequences.
- Host names are never converted using IDNA/Punycode, and no Unicode
  normalization (e.g. NFC) is performed. IRIs that differ only in Unicode
  normalization form or in the case of non-ASCII characters are different
  IRIs. The `to_uri/2` predicate percent-encodes non-ASCII host name
  characters instead of using Punycode.
- The `normalize/2-3` and `equivalent/2-3` predicates only implement RFC 3986
  syntax-based normalization and, when the `scheme_based(true)` option is
  used, the scheme-based normalization of the `http`, `https`, `ws`, `wss`,
  `ftp`, and `file` schemes (default and empty ports, empty paths, and the
  `localhost` authority of `file` IRIs). They do not implement other
  scheme-based or protocol-based normalizations and only lowercase ASCII
  letters in the scheme and host.
- The `resolve/3-4` predicates require an IRI (a reference with a scheme) as
  base.
- The `relativize/3` predicate requires the base and target to have the same
  scheme and authority, and fails when the target path contains dot segments
  or when no candidate reference resolves back to the target (e.g. when
  the base is not hierarchical).
- The `from_uri/2` and `to_uri/2` predicates are not exact inverses: private
  use characters outside the query component are percent-encoded by
  `to_uri/2` and are not decoded by `from_uri/2`, and `from_uri/2` does not
  decode percent-encoded ASCII characters.
- The parsing predicates fail instead of throwing exceptions for invalid
  input; they do not report where or why the input is invalid. Arguments
  must be bound to text in the representation selected by the object
  parameter.
- Text is handled as code points. On backends without Unicode support,
  non-ASCII characters are not supported.
- The library has no dependencies on the `url` library; use `to_uri/2` and
  `from_uri/2` to convert between IRIs and URIs when interoperating with it.
  Internally, the library depends on the `grammars` and `options` libraries.
