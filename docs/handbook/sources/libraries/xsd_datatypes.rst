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
derivation hierarchy.

- Strings: ``string``, ``normalizedString``, ``token``, ``language``,
  and ``anyURI``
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
| ``language``, ``anyURI``         |                                                                |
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

Limitations
-----------

- Only the lexical space, the lexical-to-value mapping, and the
  canonical mapping are implemented. There are no value space
  operations: no ordering, no equality that is not identity (e.g.
  ``dateTime`` values with different timezones for the same instant are
  different terms), no timezone normalization, no arithmetic, and no
  type promotion or subtype tests of values.
- Lexical forms are never whitespace-normalized. The XSD whitespace
  facet (``collapse``) is not applied before validation, as expected by
  RDF.
- The ``float`` and ``double`` datatypes use the backend floating-point
  numbers (usually double precision). Values of the ``float`` datatype
  are not rounded to single precision: only values out of the single
  precision range are mapped to infinity or zero. Canonical forms are
  the shortest digit sequences that read back as the same float.
  Positive zero is the float ``0.0`` while negative zero (a different
  value in the XSD value space) is represented by the atom
  ``negative_zero``, as not all backends support signed floating-point
  zeros. The ``nan`` value is a single value.
- Support for integers and decimals with a large number of digits
  requires a backend with unbounded integers. On backends with bounded
  integers, the ``long`` and ``unsignedLong`` datatypes, and any lexical
  form that does not fit the backend integer range, result in a
  backend-specific evaluation error.
- The ``base64Binary`` datatype does not accept whitespace between
  groups of characters.
- The ``anyURI`` datatype accepts any string that is a valid IRI
  reference after escaping the characters that are not allowed in IRIs
  (e.g. spaces). There are no scheme-specific checks.
- The ``string``, ``normalizedString``, and ``token`` datatypes only
  check for characters allowed in XML 1.0 documents. The ``language``
  datatype uses the XSD pattern and does not check tags against the IANA
  language subtag registry.
- Date and time years follow the XSD 1.1 rules: year ``0000`` is allowed
  and denotes 1 BCE, leap seconds are not allowed, and the ``24:00:00``
  time is accepted. The proleptic Gregorian calendar is used.
- Non-ASCII characters in lexical forms require a backend with Unicode
  support. The test suite skips the Unicode tests when the ``unicode``
  flag is set to ``unsupported``.
- Other XSD built-in datatypes (e.g. ``Name``, ``NCName``, ``NMTOKEN``,
  ``ID``, ``QName``, ``precisionDecimal``), list and union types,
  user-defined types, and facets (patterns, lengths, and ranges) are not
  supported. The RDF datatypes ``rdf:langString``,
  ``rdf:dirLangString``, ``rdf:XMLLiteral``, ``rdf:HTML``, and
  ``rdf:JSON`` are also not handled by this library.
- Predicates fail for lexical forms that are not in the lexical space
  instead of throwing exceptions that report where or why the lexical
  form is invalid.

Standards
---------

- XML Schema Definition Language (XSD) 1.1 Part 2: Datatypes
- RDF 1.1 Concepts and Abstract Syntax, section on literals and
  datatypes
