.. _library_iri:

``iri``
=======

This library implements validation, parsing, generating, resolution,
relativization, and conversion of Internationalized Resource Identifiers
(IRIs) following the RFC 3987 grammar and the RFC 3986 nomenclature. It
is intended to be used as a foundation for libraries that must handle
IRIs as opaque sequences of Unicode code points, such as RDF syntaxes.

The predicates are defined in the ``iri(_Representation_)`` parametric
object, where ``_Representation_`` must be one of:

- ``atom`` - text is represented by atoms
- ``chars`` - text is represented by lists of characters
- ``codes`` - text is represented by lists of character codes

The API follows the one of the ``url`` library where applicable. The
main difference is that, in the ``url`` library, parsing, generating,
and resolving normalize their arguments (e.g. non-ASCII characters are
percent-encoded), which changes the identity of an IRI. In this library,
only the ``normalize/2`` and ``equivalent/2`` predicates perform
normalization. All other predicates preserve the case, percent-encoded
octets, and non-ASCII characters in their arguments. The ``to_uri/2``
and ``from_uri/2`` predicates can be used to convert between IRIs and
URIs when interoperability with the ``url`` library is required.

API documentation
-----------------

Open the
`../../apis/library_index.html#iri <../../apis/library_index.html#iri>`__
link in a web browser.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(iri(loader)).

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(iri(tester)).

Usage
-----

Validating
~~~~~~~~~~

The ``valid/1`` predicate succeeds for IRIs (i.e. references with a
scheme). The ``valid_reference/1`` predicate succeeds for any IRI
reference, including relative references and the empty reference:

::

   | ?- iri(atom)::valid('http://example.com/Dürst?q#f').
   true.

   | ?- iri(atom)::valid('../a/b').
   false.

   | ?- iri(atom)::valid_reference('../a/b').
   true.

Both predicates implement the RFC 3987 grammar. In particular, they
reject spaces and characters such as ``<``, ``>``, ``"``, ``{``, ``}``,
``|``, ``^``, and the backtick, and accept non-ASCII characters in the
``ucschar`` ranges (and ``iprivate`` characters in the query component
only). IPv6 and IPvFuture literals are fully validated. Percent-encoded
octets must be well-formed but are not required to represent valid
UTF-8.

Parsing
~~~~~~~

The ``parse/2`` predicate returns a list of components. The ``path/1``
component is always present. The ``authority/1``, ``query/1``, and
``fragment/1`` components are only present when defined, which allows
distinguishing between an absent and an empty component:

::

   | ?- iri(atom)::parse('http://example.com/a?#', Components).
   Components = [scheme(http), authority('example.com'), path('/a'), query(''), fragment('')].

   | ?- iri(atom)::parse('file:///etc/hosts', Components).
   Components = [scheme(file), authority(''), path('/etc/hosts')].

The ``parse/3`` and ``reference_kind/2`` predicates accept any IRI
reference and classify it as one of ``iri``, ``network_path``,
``absolute_path``, ``relative_path``, ``query``, ``fragment``, or
``empty``:

::

   | ?- iri(atom)::parse('../users/42#details', Components, Kind).
   Components = [path('../users/42'), fragment(details)],
   Kind = relative_path.

Generating
~~~~~~~~~~

The ``generate/2`` predicate recomposes a reference from its components
(RFC 3986 section 5.3) without normalizing them. It fails if the
generated text is not a valid reference that parses back into the same
components (e.g. a path beginning with ``//`` and no authority):

::

   | ?- iri(atom)::generate([scheme(http), authority('Example.COM'), path('/a%2fb')], IRI).
   IRI = 'http://Example.COM/a%2fb'.

Resolving and relativizing
~~~~~~~~~~~~~~~~~~~~~~~~~~

The ``resolve/3`` predicate implements the RFC 3986 section 5.2
algorithm (strict mode), including the removal of dot segments from the
resolved path. Everything else is preserved. For example,
percent-encoded dot segments are not dot segments:

::

   | ?- iri(atom)::resolve('http://example.com/a/b/c', '../d', Resolved).
   Resolved = 'http://example.com/a/d'.

   | ?- iri(atom)::resolve('http://example.com/a/b/c', 'd/%2E%2E/e', Resolved).
   Resolved = 'http://example.com/a/b/d/%2E%2E/e'.

   | ?- iri(atom)::resolve('http://example.com/a/b', '', Resolved).
   Resolved = 'http://example.com/a/b'.

The ``relativize/3`` predicate computes a relative reference (possibly
empty) that resolves back to the target:

::

   | ?- iri(atom)::relativize('http://example.com/a/b/c', 'http://example.com/v1', Relative).
   Relative = '../../v1'.

   | ?- iri(atom)::relativize('http://example.com/a/b/c#x', 'http://example.com/a/b/c', Relative).
   Relative = ''.

Normalizing
~~~~~~~~~~~

The ``normalize/2`` predicate applies the RFC 3986 syntax-based
normalization: ASCII case normalization of the scheme and host,
uppercase hexadecimal digits in percent-encoded octets, decoding of
percent-encoded unreserved ASCII characters, and removal of dot segments
(for references with a scheme, an authority, or an absolute path). It
does not perform Unicode normalization, scheme-based normalization (e.g.
default ports or empty paths), or IDNA processing. The ``equivalent/2``
predicate compares two references after normalizing them:

::

   | ?- iri(atom)::normalize('HTTP://Example.COM/a/./b/%7euser?%7e', Normalized).
   Normalized = 'http://example.com/a/b/~user?~'.

   | ?- iri(atom)::equivalent('http://a/%c3%bc', 'http://a/%C3%BC').
   true.

Converting between IRIs and URIs
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The ``to_uri/2`` predicate percent-encodes, using UTF-8, all non-ASCII
characters in an IRI reference (RFC 3987 section 3.1). Host names are
percent-encoded instead of being converted using IDNA. The
``from_uri/2`` predicate performs the reverse conversion (RFC 3987
section 3.2), only decoding the percent-encoded UTF-8 sequences that
represent characters allowed in IRIs. Other percent-encoded octets
(including those representing ASCII characters, invalid UTF-8 sequences,
and private use characters outside the query component) are preserved:

::

   | ?- iri(atom)::to_uri('http://example.org/Dürst', URI).
   URI = 'http://example.org/D%C3%BCrst'.

   | ?- iri(atom)::from_uri('http://example.org/D%C3%BCrst%2F', IRI).
   IRI = 'http://example.org/Dürst%2F'.

Character encoding
------------------

The predicates handle text as sequences of Unicode code points.
Non-ASCII characters in IRIs are only supported when the backend Prolog
compiler supports Unicode. The test suite skips the Unicode tests when
the ``unicode`` flag is set to ``unsupported``.

Standards
---------

- RFC 3987: Internationalized Resource Identifiers (IRIs)
- RFC 3986: Uniform Resource Identifier (URI): Generic Syntax
