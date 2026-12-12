.. _library_xsd_datatypes:

``xsd_datatypes``
=================

This library implements lexical validation, lexical-to-value mapping,
and canonical mapping for the XML Schema Definition Language (XSD) 1.1
Part 2 datatypes most commonly used with RDF and other data exchange
formats:

https://www.w3.org/TR/xmlschema11-2/

The predicates are defined in the ``xsd_datatypes(_Representation_)``
parametric object, where ``_Representation_`` must be one of:

- ``atom`` - lexical forms are represented by atoms
- ``chars`` - lexical forms are represented by lists of characters
- ``codes`` - lexical forms are represented by lists of character codes

The representation only applies to lexical forms and to the values of
the string-based datatypes. Datatype names are always atoms and the
values of the other datatypes are the same for all representations.

API documentation
-----------------

Open the
`../../apis/library_index.html#xsd-datatypes <../../apis/library_index.html#xsd-datatypes>`__
link in a web browser.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(xsd_datatypes(loader)).

This library depends on the ``iri`` library, which is used to validate
the ``anyURI`` datatype.

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(xsd_datatypes(tester)).

Supported datatypes
-------------------

Datatypes are identified using either their local names or their IRIs
(e.g. ``integer`` or ``'http://www.w3.org/2001/XMLSchema#integer'``).
The ``datatype/1`` predicate enumerates the supported local names and
the ``datatype_iri/2`` predicate converts between local names and IRIs.
The ``base_type/2`` predicate returns the base type as per the XSD type
derivation hierarchy. The ``subtype/2`` predicate tests the reflexive,
transitive derivation relationship; its second argument also accepts
``anyAtomicType``. The ``numeric_promotion/3`` predicate returns the
common numeric type for a pair of supported datatypes.
``promote_numeric/4`` converts a normalized numeric value to a permitted
wider numeric type.

- Strings: ``string``, ``normalizedString``, ``token``, ``language``,
  and ``anyURI``
- XML names: ``Name``, ``NCName``, ``NMTOKEN``, ``ID``, ``IDREF``, and
  ``ENTITY``
- Booleans: ``boolean``
- Decimals and integers: ``decimal``, ``integer``,
  ``nonPositiveInteger``, ``negativeInteger``, ``long``, ``int``,
  ``short``, ``byte``, ``nonNegativeInteger``, ``unsignedLong``,
  ``unsignedInt``, ``unsignedShort``, ``unsignedByte``, and
  ``positiveInteger``
- Floating-point numbers: ``float`` and ``double``
- Durations: ``duration``, ``yearMonthDuration``, and
  ``dayTimeDuration``
- Dates and times: ``dateTime``, ``dateTimeStamp``, ``time``, ``date``,
  ``gYearMonth``, ``gYear``, ``gMonthDay``, ``gDay``, and ``gMonth``
- Binary data: ``hexBinary`` and ``base64Binary``

Usage
-----

Validating lexical forms
~~~~~~~~~~~~~~~~~~~~~~~~

The ``valid/2`` predicate succeeds when a lexical form is in the lexical
space of a datatype. Lexical forms are never whitespace-normalized (as
in RDF, ``' 1'`` is an ill-typed ``integer`` literal):

::

   | ?- xsd_datatypes(atom)::valid(integer, '+007').
   true.

   | ?- xsd_datatypes(atom)::valid('http://www.w3.org/2001/XMLSchema#byte', '128').
   false.

   | ?- xsd_datatypes(atom)::valid(dateTime, '2021-02-29T00:00:00').
   false.

Lexical-to-value mapping
~~~~~~~~~~~~~~~~~~~~~~~~

The ``value/3`` predicate maps a lexical form to a value. Different
lexical forms of the same value map to the same value:

::

   | ?- xsd_datatypes(atom)::value(integer, '+007', Value).
   Value = 7.

   | ?- xsd_datatypes(atom)::value(decimal, '1.50', Value).
   Value = decimal(15, 1).

   | ?- xsd_datatypes(atom)::value(double, 'INF', Value).
   Value = positive_infinity.

   | ?- xsd_datatypes(atom)::value(boolean, '1', Value).
   Value = true.

The values of the date and time datatypes are compound terms with the
components of the value. Timezones are ``none`` or an offset in minutes,
and the end-of-day time ``24:00:00`` is mapped to the start of the next
day:

::

   | ?- xsd_datatypes(atom)::value(dateTime, '2020-02-29T24:00:00', Value).
   Value = dateTime(2020, 3, 1, 0, 0, 0, none).

   | ?- xsd_datatypes(atom)::value(dateTime, '2020-01-01T10:20:30.500+05:30', Value).
   Value = dateTime(2020, 1, 1, 10, 20, decimal(305, 1), 330).

   | ?- xsd_datatypes(atom)::value(duration, 'P1Y2M3DT10H30M23.5S', Value).
   Value = duration(14, decimal(2970235, 1)).

   | ?- xsd_datatypes(atom)::value(hexBinary, '0fB8', Value).
   Value = [15, 184].

The following table summarizes the value representation:

+----------------------------------+----------------------------------------------------------------+
| Datatypes                        | Value                                                          |
+==================================+================================================================+
| ``string``,                      | text (same representation as the lexical form)                 |
| ``normalizedString``, ``token``, |                                                                |
| ``language``, ``Name``,          |                                                                |
| ``NCName``, ``NMTOKEN``, ``ID``, |                                                                |
| ``IDREF``, ``ENTITY``,           |                                                                |
| ``anyURI``                       |                                                                |
+----------------------------------+----------------------------------------------------------------+
| ``boolean``                      | ``true`` or ``false``                                          |
+----------------------------------+----------------------------------------------------------------+
| integer datatypes                | integer                                                        |
+----------------------------------+----------------------------------------------------------------+
| ``decimal``                      | ``decimal(Unscaled, Scale)`` with no trailing zeros in the     |
|                                  | unscaled value (e.g. ``1.5`` is ``decimal(15, 1)`` and ``100`` |
|                                  | is ``decimal(100, 0)``)                                        |
+----------------------------------+----------------------------------------------------------------+
| ``float``, ``double``            | float, or ``positive_infinity``, ``negative_infinity``,        |
|                                  | ``negative_zero``, or ``nan``                                  |
+----------------------------------+----------------------------------------------------------------+
| ``duration``,                    | ``duration(Months, Seconds)``                                  |
| ``yearMonthDuration``,           |                                                                |
| ``dayTimeDuration``              |                                                                |
+----------------------------------+----------------------------------------------------------------+
| ``dateTime``, ``dateTimeStamp``  | ``dateTime(Year, Month, Day, Hour, Minute, Second, Timezone)`` |
+----------------------------------+----------------------------------------------------------------+
| ``date``                         | ``date(Year, Month, Day, Timezone)``                           |
+----------------------------------+----------------------------------------------------------------+
| ``time``                         | ``time(Hour, Minute, Second, Timezone)``                       |
+----------------------------------+----------------------------------------------------------------+
| ``gYearMonth``                   | ``g_year_month(Year, Month, Timezone)``                        |
+----------------------------------+----------------------------------------------------------------+
| ``gYear``                        | ``g_year(Year, Timezone)``                                     |
+----------------------------------+----------------------------------------------------------------+
| ``gMonthDay``                    | ``g_month_day(Month, Day, Timezone)``                          |
+----------------------------------+----------------------------------------------------------------+
| ``gDay``                         | ``g_day(Day, Timezone)``                                       |
+----------------------------------+----------------------------------------------------------------+
| ``gMonth``                       | ``g_month(Month, Timezone)``                                   |
+----------------------------------+----------------------------------------------------------------+
| ``hexBinary``, ``base64Binary``  | list of octets                                                 |
+----------------------------------+----------------------------------------------------------------+

Seconds are integers or ``decimal(Unscaled, Scale)`` terms when there is
a fractional part. Durations use the XSD value space: months and
seconds, both non-positive or both non-negative.

Canonical mapping
~~~~~~~~~~~~~~~~~

The ``lexical/3`` predicate maps a value to its canonical lexical form
and the ``canonical/3`` predicate maps a lexical form to the canonical
lexical form of its value:

::

   | ?- xsd_datatypes(atom)::canonical(decimal, '-012.3450', Canonical).
   Canonical = '-12.345'.

   | ?- xsd_datatypes(atom)::canonical(double, '1000', Canonical).
   Canonical = '1.0E3'.

   | ?- xsd_datatypes(atom)::canonical(boolean, '1', Canonical).
   Canonical = true.

   | ?- xsd_datatypes(atom)::canonical(duration, 'PT25H61S', Canonical).
   Canonical = 'P1DT1H1M1S'.

   | ?- xsd_datatypes(atom)::lexical(integer, 42, Lexical).
   Lexical = '42'.

The ``lexical/3`` predicate only accepts normalized values (i.e. the
values returned by ``value/3``) and fails otherwise.

Decimal arithmetic
~~~~~~~~~~~~~~~~~~

The ``decimal_add/3``, ``decimal_subtract/3``, and
``decimal_multiply/3`` predicates operate on
``decimal(Unscaled, Scale)`` values and return normalized values.
``decimal_divide/4`` takes the number of fractional digits and rounds
half to even. It fails for a zero divisor or invalid arguments.
Arithmetic is subject to the backend integer range.

Numeric arithmetic
~~~~~~~~~~~~~~~~~~

``numeric_negate/4``, ``numeric_add/6``, ``numeric_subtract/6``,
``numeric_multiply/6``, and ``numeric_divide/7`` operate on normalized
typed numeric values. Binary operations promote their operands to a
common type; division of two integers returns a decimal. For decimal
division, the caller specifies the number of fractional digits and the
result is rounded half to even. Integer or decimal division by zero
fails.

Float and double operations use IEEE special values: ``nan``,
``positive_infinity``, ``negative_infinity``, and ``negative_zero``.
Finite results of float operations are rounded to single precision. For
example:

::

   | ?- xsd_datatypes(atom)::numeric_add(byte, 3, decimal, decimal(15, 1), Type, Result).
   Type = decimal,
   Result = decimal(45, 1).

   | ?- xsd_datatypes(atom)::numeric_divide(double, 1.0, double, negative_zero, 18, Type, Result).
   Type = double,
   Result = negative_infinity.

These operations return values and do not implement SPARQL's RDF term or
expression error handling. Integer and decimal computations remain
subject to the backend integer range.

Adjusting a dateTime timezone
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``adjust_datetime_timezone/3`` adjusts a normalized ``dateTime`` value
to an offset in minutes, including date rollovers. The offset ``none``
removes the timezone without changing the local fields. When the input
has no timezone, an offset is attached without changing those fields.

Comparing values
~~~~~~~~~~~~~~~~

The ``compare/5`` and ``equal/4`` predicates compare the values denoted
by two lexical forms in the value space (instead of comparing the
lexical forms or the identity of the values):

::

   | ?- xsd_datatypes(atom)::equal(integer, '01', decimal, '1.00').
   true.

   | ?- xsd_datatypes(atom)::compare(Order, dateTime, '2020-01-01T00:00:00Z', dateTime, '2019-12-31T19:00:00-05:00').
   Order = (=).

   | ?- xsd_datatypes(atom)::compare(Order, double, '-INF', decimal, '0.5').
   Order = (<).

The predicates fail for lexical forms that are not in the lexical space
of the datatype, for datatypes with different (incomparable) value
spaces, and for values that cannot be compared: the ``nan`` value, date
and time values with and without timezone whose order depends on the
unspecified timezone (using the XSD 1.1 14-hour rule), and ``duration``
values whose order differs across the four XSD reference dates:

::

   | ?- xsd_datatypes(atom)::compare(Order, dateTime, '2020-01-01T12:00:00', dateTime, '2020-01-01T12:00:00Z').
   false.

   | ?- xsd_datatypes(atom)::compare(Order, duration, 'P1M', duration, 'P30D').
   false.

The comparable value spaces are: the numeric datatypes (integers and
decimals are compared exactly, and promoted to floating-point numbers
when compared with ``float`` and ``double`` values), the string
datatypes and ``anyURI``, ``boolean``, ``hexBinary`` and
``base64Binary``, the duration datatypes, and each of the date and time
datatypes (``dateTime`` and ``dateTimeStamp`` share the same value
space). XSD does not define an order for strings, booleans, and binary
data: the predicates use the code point order, ``false < true``, and the
lexicographic order of the octets. The ``equal/4`` predicate also
considers the ``nan`` value equal to itself.

Errors
~~~~~~

Using an unsupported datatype is an error, which allows callers to
distinguish between ill-typed literals and unknown datatypes. Use
``datatype_iri/2`` to test if a datatype IRI is supported:

::

   | ?- xsd_datatypes(atom)::valid(foo, '1').
   ERROR: domain_error(xsd_datatype, foo)

   | ?- xsd_datatypes(atom)::datatype_iri(_, 'http://www.w3.org/2001/XMLSchema#date').
   true.

Notes
-----

- Lexical forms are never whitespace-normalized. The XSD whitespace
  facet (``collapse``) is not applied before validation, as expected by
  RDF.
- The ``float`` and ``double`` datatypes use the backend floating-point
  numbers (usually double precision). Canonical forms are the shortest
  digit sequences that read back as the same float. Positive zero is the
  float ``0.0`` while negative zero (a different value in the XSD value
  space) is represented by the atom ``negative_zero``, as not all
  backends support signed floating-point zeros. The ``nan`` value is a
  single value.
- The ``base64Binary`` datatype accepts a single space after each
  character (as per the XSD 1.1 lexical pattern) but other white space
  characters are not accepted. Canonical forms contain no white space.
- Date and time years follow the XSD 1.1 rules: year ``0000`` is allowed
  and denotes 1 BCE, leap seconds are not allowed, and the ``24:00:00``
  time is accepted. The proleptic Gregorian calendar is used.
- The ``ID``, ``IDREF``, and ``ENTITY`` datatypes only check the
  ``NCName`` lexical space: the uniqueness of identifiers and the
  existence of the referenced identifiers or entities are document-level
  constraints, not datatype constraints.
- Predicates fail for lexical forms that are not in the lexical space
  instead of throwing exceptions (an unsupported datatype is an error).

Limitations
-----------

- The library provides numeric arithmetic, numeric promotion, and
  dateTime timezone adjustment, but does not provide timezone adjustment
  for the other temporal datatypes. The comparison predicates compare
  the values of datatypes with comparable value spaces only (e.g.,
  ``date`` and ``dateTime`` values are incomparable), compare
  floating-point numbers with decimals by promoting the decimals to
  floating-point numbers, and use the XSD partial order for ``duration``
  values.
- Lexical forms that are not in the lexical space are reported by
  failing and not by exceptions that tell where or why the lexical form
  is invalid.
- Support for integers and decimals with a large number of digits
  requires a backend with unbounded integers. On backends with bounded
  integers, the ``long`` and ``unsignedLong`` datatypes, and any lexical
  form that does not fit the backend integer range, result in a
  backend-specific evaluation error.
- The ``anyURI`` datatype accepts any string that is a valid IRI
  reference after escaping the characters that are not allowed in IRIs
  (e.g. spaces). There are no scheme-specific checks.
- The ``string``, ``normalizedString``, and ``token`` datatypes only
  check for characters allowed in XML 1.0 documents. The ``language``
  datatype uses the XSD pattern and does not check tags against the IANA
  language subtag registry.
- Non-ASCII characters in lexical forms require a backend with Unicode
  support. The test suite skips the Unicode tests when the ``unicode``
  flag is set to ``unsupported``.
- Other XSD built-in datatypes (e.g. ``QName``, ``NOTATION``,
  ``NMTOKENS``, ``precisionDecimal``), list and union types,
  user-defined types, and facets (patterns, lengths, and ranges) are not
  supported. The RDF datatypes ``rdf:langString``,
  ``rdf:dirLangString``, ``rdf:XMLLiteral``, ``rdf:HTML``, and
  ``rdf:JSON`` are also not handled by this library.

Standards
---------

- XML Schema Definition Language (XSD) 1.1 Part 2: Datatypes
- RDF 1.1 Concepts and Abstract Syntax, section on literals and
  datatypes
