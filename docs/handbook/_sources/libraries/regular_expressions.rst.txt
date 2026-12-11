.. _library_regular_expressions:

``regular_expressions``
=======================

This library provides a portable regular expression interpreter. It aims
to support common PCRE2 features and follow their matching semantics
(version 10.49 used as reference and for targeted comparisons).

The initial implementation drew on public-domain code by Michael
Hendricks and contributors. The library has since been substantially
extended and revised.

API documentation
-----------------

Open the
`../../apis/library_index.html#regular-expressions <../../apis/library_index.html#regular-expressions>`__
link in a web browser.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(regular_expressions(loader)).

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(regular_expressions(tester)).

To run the separate performance tests with optimized compilation:

::

   | ?- logtalk_load(regular_expressions(tester_performance)).

Or, from the library directory, run:

::

   $ logtalk_tester -p swi -n tester_performance

The tester runs ``tests_performance(30000)``, using 30,000 characters
for each input text. The object can also be run with another
non-negative integer parameter ``N`` after loading the performance
tests. For example:

::

   | ?- tests_performance(100000)::run.

It exercises matching, named backreferences, searching, named captures,
splitting, and replacement using each supported representation.

Usage
-----

Send messages to ``regular_expression(Representation)``, where the bound
``Representation`` is ``atom``, ``chars``, or ``codes``. Both the
pattern and the subject must use that representation. Matched text and
captured text use it as well. The ``regular_expression_protocol``
protocol declares the public predicates:

- ``matches(Pattern, Text)`` succeeds once when the entire subject
  matches.
- ``search(Pattern, Text, Start, Length, Captures)`` returns the first
  match; it fails if there is no match.
- ``search_named(Pattern, Text, Start, Length, Captures, NamedCaptures)``
  also returns the named captures as ``Name-Capture`` pairs.
- ``find_all(Pattern, Text, Matches)`` returns a list of non-overlapping
  ``match(Start, Length, MatchedText, Captures)`` terms. It returns an
  empty list if there are no matches.
- ``find_all_named(Pattern, Text, Matches)`` returns corresponding
  ``match(Start, Length, MatchedText, Captures, NamedCaptures)`` terms.
- ``split(Pattern, Text, Parts)`` splits the subject at non-overlapping
  pattern matches and returns the intervening fields in the selected
  representation.
- ``replace(Pattern, Text, Replacement, Result)`` replaces every
  non-overlapping match, expanding numbered capture references in the
  replacement text.

Each predicate also has a variant with a final ``Options`` argument:
``matches/3``, ``search/6``, ``search_named/7``, ``find_all/4``,
``find_all_named/4``, ``split/4``, and ``replace/5``. The shorter forms
use default options. The supported options are:

- ``case_insensitive(Boolean)`` enables ASCII case-insensitive matching
  of literals and the special case-insensitive rules for Unicode
  categories.
- ``dotall(Boolean)`` makes dot match newline characters as well as
  other characters.
- ``multiline(Boolean)`` makes ``^`` and ``$`` recognize line
  boundaries.
- ``newline(Convention)`` selects the newline convention used by dot and
  anchors.
- ``bsr(Convention)`` selects the newline sequences matched by ``\R``:
  ``unicode`` (the default) or ``anycrlf``.

The Boolean options accept ``true`` or ``false`` and default to
``false``. The newline convention defaults to ``lf`` and accepts these
values:

+-------------+--------------------------------------------------------+
| Convention  | Newline sequences                                      |
+=============+========================================================+
| ``lf``      | Line feed (LF).                                        |
+-------------+--------------------------------------------------------+
| ``cr``      | Carriage return (CR).                                  |
+-------------+--------------------------------------------------------+
| ``crlf``    | CR followed by LF; isolated CR and LF are ordinary     |
|             | characters.                                            |
+-------------+--------------------------------------------------------+
| ``anycrlf`` | CR, LF, or CRLF.                                       |
+-------------+--------------------------------------------------------+
| ``any``     | CR, LF, CRLF, vertical tab, form feed, next line       |
|             | (U+0085), line separator (U+2028), or paragraph        |
|             | separator (U+2029).                                    |
+-------------+--------------------------------------------------------+
| ``nul``     | The NUL character (code 0).                            |
+-------------+--------------------------------------------------------+

As in PCRE2, a pattern can select a convention at its beginning with
``(*LF)``, ``(*CR)``, ``(*CRLF)``, ``(*ANYCRLF)``, ``(*ANY)``, or
``(*NUL)``. These settings override the ``newline`` option; if several
occur consecutively, the last one wins. For example, ``(*CRLF)(?m:^b$)``
finds ``b`` on a CRLF-delimited line. These settings are supported only
at the start of the pattern, not in groups. BSR settings can be
interleaved with newline settings at the start of a pattern; the last
setting of each kind takes precedence for that kind.

CRLF is treated as one newline by conventions that include it. During
unanchored searches the engine normally advances past the whole pair,
though patterns explicitly matching CR or LF can match within it. A
literal CR or LF, or a class item or range endpoint specifying either
character, counts as explicit. A single-character negated class, such as
``[^\r]``, does not. After a zero-length match, advancement likewise
treats CRLF as a unit when the convention includes it and no non-empty
match is available at that position. Newline conventions do not alter
shorthand or POSIX character classes, or the ``\R`` newline sequence
escape.

If an option appears more than once, its first occurrence takes
precedence. Scoped modifiers in the pattern override the Boolean options
within their scope; the enclosing settings are restored afterward.
Invalid options raise an error.

Offsets and lengths count characters, starting at zero, in the original
subject. ``Captures`` is a list in opening-parenthesis order. Each entry
is ``capture(Start, Length, CapturedText)`` or ``unmatched`` when the
group did not participate. An empty capture is represented by a
``capture/3`` term with a zero length, not by ``unmatched``. A repeated
group reports its last successful capture.

Named groups are also numbered and appear in ``Captures`` as usual. The
``NamedCaptures`` list contains ``Name-Capture`` pairs in
opening-parenthesis order, where ``Name`` is an atom and ``Capture`` has
the same value as the corresponding numbered capture, including
``unmatched`` for a group that did not participate. The name is always
an atom, independently of the selected text representation. Use, for
example, ``list::member(name-Capture, NamedCaptures)`` to retrieve a
capture by name. With no named groups, the list is empty.

For example, using atoms:

.. code:: logtalk

   | ?- regular_expression(atom)::search('(ab)+', zabab, Start, Length, Captures).

   Start = 1,
   Length = 4,
   Captures = [capture(3, 2, ab)].

   | ?- regular_expression(atom)::search_named('(?<word>[a-z]+)', 'hi!', Start, Length, Captures, Named).

   Start = 0,
   Length = 2,
   Captures = [capture(0, 2, hi)],
   Named = [word-capture(0, 2, hi)].

   | ?- regular_expression(atom)::find_all('a+', zaaba, Matches).

   Matches = [match(1, 2, aa, []), match(4, 1, a, [])].

   | ?- regular_expression(atom)::split(',+', 'a,,b,c', Parts).

   Parts = [a, b, c].

   | ?- regular_expression(atom)::replace('[0-9]+', 'a12b34', '-', Result).

   Result = 'a-b-'.

   | ?- regular_expression(atom)::replace('(a)(b)', 'ab ab', '$2$1', Result).

   Result = 'ba ba'.

   | ?- regular_expression(atom)::matches('a.b', 'A\nb', [case_insensitive(true), dotall(true)]).

   true.

   | ?- regular_expression(chars)::matches([a, '+'], [a, a]).

   true.

   | ?- regular_expression(codes)::matches([97, 43], [97, 97]).

   true.

Search starts at the earliest position where the pattern can match.
Alternatives are tried from left to right. Quantifiers are greedy by
default: they try more repetitions first; lazy quantifiers try fewer
first. Both can backtrack to match the remainder of the pattern.
Possessive quantifiers match greedily and do not backtrack into the
repetition. Thus, selection is leftmost-first, not necessarily
leftmost-longest. ``find_all/3`` resumes at the end of each non-empty
match. After a zero-length match it first tries a non-empty match at the
same position. If there is none, it advances the next search by one
character, or by a CRLF pair when the selected convention includes CRLF.
A zero-length match at the end of the subject is returned at most once.

``split/3`` uses the same matches and advancement rule. It preserves
empty fields at the beginning, between adjacent matches, and at the end.
Capturing groups in the separator do not add fields. If there is no
match, the result contains the whole subject as its only field. An empty
pattern splits ``ab`` into the fields ``['', a, b, '']``; splitting an
empty subject on an empty pattern yields ``['', '']``.

``replace/4`` replaces the same non-overlapping matches, including
zero-length matches. Replacement text supports numbered capture
interpolation:

- ``$1``, ``$2``, and so on insert numbered captures; ``${1}`` is an
  equivalent braced form useful when followed by a digit. For example,
  ``$12`` denotes group 12, whereas ``${1}2`` inserts group 1 followed
  by ``2``.
- ``$name``, ``${name}``, and ``$<name>`` insert a named capture. Use
  braces or angle brackets to distinguish the name from following
  letters or digits.
- ``$0``, ``${0}``, and ``$&`` insert the whole match.
- ``$$`` inserts a literal dollar sign. Backslashes are literal
  replacement characters; they do not escape dollar signs or reference
  captures.

An invalid dollar expression raises
``domain_error(replacement, Replacement)``; a reference to an unknown
group raises ``existence_error(capture_group, Group)``; and a group that
did not participate raises ``domain_error(matched_capture, Group)``.
``Group`` is the number or name used by the reference. An empty capture
is valid and inserts no characters. Replacement syntax and capture
references are processed only if a match is found. With no matches, the
result is the original subject; an empty replacement removes the
matches. An empty pattern inserts the replacement before, between, and
after the subject's characters. Pattern, subject, replacement, and
result use the selected text representation.

Regular expression syntax
-------------------------

The following describes the characters in a pattern, independently of
its representation. Patterns are case-sensitive by default. An empty
pattern matches an empty sequence. Alternatives and parenthesized groups
may also be empty.

Literal characters and escaping
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Ordinary characters match themselves. Outside a bracket class, the
special characters are ``\``, ``.``, ``^``, ``$``, ``|``, ``(``, ``)``,
``[``, ``]``, ``*``, ``+``, ``?``, ``{``, and ``}``. Prefix any of them
with a backslash to match it literally. For example, ``\.`` matches a
literal dot and ``\*`` matches a literal asterisk; ``\\`` matches a
literal backslash. A hyphen is ordinary outside a class. The shorthand
escapes and backreferences listed below are also supported. The escapes
``\a``, ``\e``, ``\f``, ``\n``, ``\r``, and ``\t`` match alert, escape,
form feed, line feed, carriage return, and horizontal tab, respectively.

Use ``\o{digits}`` for an octal character code or ``\x{digits}`` for a
hexadecimal character code. For example, ``\o{11}`` and ``\x{9}`` both
match a tab. Hexadecimal digits may be uppercase or lowercase. At least
one digit is required, and the code must be a character supported by the
backend and no greater than ``0x10ffff``. These forms are also valid
inside bracket classes, including as range endpoints. Other numeric
character-code escape forms are not supported.

The pattern notation above shows regex characters. A Logtalk quoted atom
or string may itself require escaping the backslash. For example, with
the usual backslash escapes enabled, the atom pattern ``'\\.'`` supplies
the regex ``\.``:

.. code:: logtalk

   | ?- regular_expression(atom)::matches('a\\.b', 'a.b').

   true.

Single characters and bracket classes
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

- ``.`` matches one character other than newline, unless it occurs
  within a scoped dot-all group.
- ``[abc]`` matches one of ``a``, ``b``, or ``c``.
- ``[^abc]`` matches one character other than ``a``, ``b``, or ``c``.
  The ``^`` negates a class only immediately after its opening ``[``.
  Elsewhere inside a class it is a literal character.
- ``[a-z]`` matches one character whose code is between the codes for
  ``a`` and ``z``, inclusive. Ranges and individual characters can be
  combined, as in ``[a-zA-Z0-9_]``. The first endpoint must not have a
  greater code than the second. Ranges compare character codes, not
  locale-dependent collation order.

Classes must contain at least one item. A ``]`` immediately after ``[``
or ``[^`` is a literal class member; a later ``]`` closes the class. For
example, ``[]a]`` matches ``]`` or ``a``, and ``[^]]`` matches any
character other than ``]``. A ``]`` can also be escaped, as in ``[\]]``.

A hyphen is literal when it is the first or last item, or when it
follows a completed range. Thus, ``[-a]``, ``[a-]``, and ``[a\-]`` all
match ``-`` or ``a``, and ``[b-d-z]`` matches ``b``, ``c``, ``d``,
``-``, or ``z``. A hyphen can also be a range endpoint: ``[--a]``
denotes the range from ``-`` to ``a``. A raw ``]`` ends a class rather
than serving as a range endpoint; escape it to use it as one. Descending
ranges, such as ``[a--]``, are invalid.

A backslash can quote any character other than an ASCII letter or digit.
ASCII letters introduce supported shorthand classes, Unicode categories,
or control escapes; unsupported escapes such as ``\q``, ``\B``, ``\A``,
``\z``, ``\Z``, and ``\R`` raise a regular expression domain error when
used in a bracket class. Inside a class ``\b`` matches backspace.
Numeric character codes use the braced ``\o{...}`` or ``\x{...}``
syntax, not a backslash followed by digits. A shorthand, POSIX, or
Unicode category class cannot be used as a range endpoint. A literal
hyphen at the end of such a class expression is allowed, as in
``[\d-]``; ``[\d-a]`` and ``[a-\d]`` are invalid.

Shorthand and POSIX character classes
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Shorthand classes match one character and can be used both outside and
inside bracket expressions. ``\d``, ``\w``, and ``\s`` use ASCII
definitions on every backend; the horizontal and vertical whitespace
classes use the fixed Unicode code-point sets shown below:

+--------+-------------------------------------------------------------+
| Escape | Characters matched                                          |
+========+=============================================================+
| ``\d`` | Decimal digits ``0`` through ``9``.                         |
+--------+-------------------------------------------------------------+
| ``\w`` | ASCII letters, digits, or underscore: ``[A-Za-z0-9_]``.     |
+--------+-------------------------------------------------------------+
| ``\s`` | Space, tab, line feed, vertical tab, form feed, or carriage |
|        | return.                                                     |
+--------+-------------------------------------------------------------+
| ``\D`` | Any character not matched by ``\d``.                        |
+--------+-------------------------------------------------------------+
| ``\W`` | Any character not matched by ``\w``.                        |
+--------+-------------------------------------------------------------+
| ``\S`` | Any character not matched by ``\s``.                        |
+--------+-------------------------------------------------------------+
| ``\h`` | Horizontal whitespace: HT, space, U+00A0, U+1680, U+180E,   |
|        | U+2000–U+200A, U+202F, U+205F, or U+3000.                   |
+--------+-------------------------------------------------------------+
| ``\H`` | Any character not matched by ``\h``.                        |
+--------+-------------------------------------------------------------+
| ``\v`` | Vertical whitespace: LF, VT, FF, CR, U+0085, U+2028, or     |
|        | U+2029.                                                     |
+--------+-------------------------------------------------------------+
| ``\V`` | Any character not matched by ``\v``.                        |
+--------+-------------------------------------------------------------+

For example, ``\d+`` matches a sequence of digits and ``[\w-]`` matches
a word character or a literal hyphen. Each upper-case escape complements
its lower-case set over the available subject characters, so ``\W`` also
matches non-ASCII characters when the backend supports them. Outer class
negation applies to the complete union: ``[^\D]`` matches an ASCII
digit.

Horizontal and vertical whitespace are independent of the selected
newline convention and include non-ASCII characters only when those
characters are available on the backend. ``\v`` matches one character,
so CRLF requires two matches. ``\h``, ``\H``, ``\v``, and ``\V`` can
also be used inside bracket classes.

Newline sequence escape
~~~~~~~~~~~~~~~~~~~~~~~

Outside a bracket class, ``\R`` matches one newline sequence. The
``bsr(Convention)`` option selects its behavior:

+-----------------------+----------------------------------------------+
| Convention            | Newline sequences matched by ``\R``          |
+=======================+==============================================+
| ``unicode`` (default) | CRLF, LF, vertical tab, form feed, CR, next  |
|                       | line (U+0085), line separator (U+2028), or   |
|                       | paragraph separator (U+2029).                |
+-----------------------+----------------------------------------------+
| ``anycrlf``           | CRLF, LF, or CR only.                        |
+-----------------------+----------------------------------------------+

Non-ASCII characters depend on the backend's Unicode support. In either
mode, ``\R`` treats CRLF as a single, atomic match: it cannot backtrack
to match only the CR when followed by LF. For example, ``\R\n`` does not
match CRLF alone.

As in PCRE2, a pattern can select the BSR convention with
``(*BSR_UNICODE)`` or ``(*BSR_ANYCRLF)`` at the beginning. These
prefixes override the ``bsr`` option; when several occur, the last BSR
prefix wins. For example, ``(*BSR_ANYCRLF)\R`` does not match a form
feed even if the call specifies ``bsr(unicode)``.

The BSR setting is independent of ``newline(Convention)``, dot-all, and
multiline settings. It does not change ``\v`` or other character
classes. ``\R`` is invalid inside a bracket class. Use ``\v`` there for
individual newline characters.

POSIX named classes are written inside a bracket expression, for example
``[[:digit:]]`` or ``[[:alpha:]0-9_]``. They can be combined with
literals, ranges, shorthand classes, and outer negation, as in
``[^[:space:]\d]``. Their names are lower-case, and their meanings are
fixed to ASCII rather than varying by locale:

+----------------+-----------------------------------------------------+
| Class          | Characters matched                                  |
+================+=====================================================+
| ``[:alnum:]``  | ASCII letters and digits.                           |
+----------------+-----------------------------------------------------+
| ``[:alpha:]``  | ASCII letters ``A-Z`` and ``a-z``.                  |
+----------------+-----------------------------------------------------+
| ``[:ascii:]``  | ASCII characters (codes 0–127).                     |
+----------------+-----------------------------------------------------+
| ``[:blank:]``  | Space and horizontal tab.                           |
+----------------+-----------------------------------------------------+
| ``[:cntrl:]``  | Codes 0–31 and 127 (DEL).                           |
+----------------+-----------------------------------------------------+
| ``[:digit:]``  | Digits ``0-9``.                                     |
+----------------+-----------------------------------------------------+
| ``[:graph:]``  | Printable, non-space ASCII characters (codes        |
|                | 33–126).                                            |
+----------------+-----------------------------------------------------+
| ``[:lower:]``  | Lowercase letters ``a-z``.                          |
+----------------+-----------------------------------------------------+
| ``[:print:]``  | Printable ASCII characters, including space (codes  |
|                | 32–126).                                            |
+----------------+-----------------------------------------------------+
| ``[:punct:]``  | Graphical ASCII characters other than letters and   |
|                | digits.                                             |
+----------------+-----------------------------------------------------+
| ``[:space:]``  | Space and codes 9–13 (tab through carriage return). |
+----------------+-----------------------------------------------------+
| ``[:upper:]``  | Uppercase letters ``A-Z``.                          |
+----------------+-----------------------------------------------------+
| ``[:word:]``   | ASCII letters, digits, and underscore.              |
+----------------+-----------------------------------------------------+
| ``[:xdigit:]`` | Hexadecimal digits ``0-9``, ``A-F``, and ``a-f``.   |
+----------------+-----------------------------------------------------+

Place ``^`` before a class name to complement that class:
``[[:^digit:]]`` matches a character other than an ASCII digit. A
negated class can be combined with other items: ``[[:^digit:]0]`` also
matches ``0``, while ``[^[:^digit:]]`` matches only ASCII digits.
Complements include non-ASCII characters when the backend supports them.
With case-insensitive matching, negated ``lower`` and ``upper`` exclude
both ASCII letter cases.

Unknown or malformed POSIX classes raise a regular expression domain
error. POSIX collating elements and equivalence classes are not
supported.

Unicode general categories
~~~~~~~~~~~~~~~~~~~~~~~~~~

``\p{Category}`` matches a character in a Unicode general category, and
``\P{Category}`` matches a character outside it. Both forms can be used
inside bracket classes, for example ``[\p{L}\p{Nd}_]``. Category
abbreviations are case-insensitive. The supported abbreviations are:

+---------------------+------------------------------------------------+
| Category            | Subcategories                                  |
+=====================+================================================+
| ``C`` (other)       | ``Cc`` control, ``Cf`` format, ``Cn``          |
|                     | unassigned, ``Co`` private use, ``Cs``         |
|                     | surrogate                                      |
+---------------------+------------------------------------------------+
| ``L`` (letter)      | ``Ll`` lowercase, ``Lm`` modifier, ``Lo``      |
|                     | other, ``Lt`` titlecase, ``Lu`` uppercase      |
+---------------------+------------------------------------------------+
| ``M`` (mark)        | ``Mc`` spacing, ``Me`` enclosing, ``Mn``       |
|                     | nonspacing                                     |
+---------------------+------------------------------------------------+
| ``N`` (number)      | ``Nd`` decimal digit, ``Nl`` letter number,    |
|                     | ``No`` other number                            |
+---------------------+------------------------------------------------+
| ``P`` (punctuation) | ``Pc`` connector, ``Pd`` dash, ``Pe`` close,   |
|                     | ``Pf`` final, ``Pi`` initial, ``Po`` other,    |
|                     | ``Ps`` open                                    |
+---------------------+------------------------------------------------+
| ``S`` (symbol)      | ``Sc`` currency, ``Sk`` modifier, ``Sm``       |
|                     | mathematical, ``So`` other                     |
+---------------------+------------------------------------------------+
| ``Z`` (separator)   | ``Zl`` line, ``Zp`` paragraph, ``Zs`` space    |
+---------------------+------------------------------------------------+

``Lc`` denotes cased letters: the union of ``Lu``, ``Ll``, and ``Lt``.
When case-insensitive matching is enabled, those three categories are
treated as ``Lc``, including inside complemented properties and bracket
classes. Other literal case folding remains ASCII-only. Invalid or
unsupported category names raise
``domain_error(regular_expression, Pattern)``; scripts and other Unicode
properties are not supported.

Unicode category matching is supported only by Shumway Prolog,
SWI-Prolog, Trealla Prolog, and XVM. On other backends, attempting to
evaluate a category raises ``resource_error(unicode_regex_categories)``.
Category data and the characters representable depend on the backend and
its Unicode version.

Anchors, grouping, and alternatives
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

- ``\b`` matches a word boundary without consuming a character. A
  boundary is a position where exactly one of the characters on either
  side belongs to ``\w``; a missing character at the start or end is
  treated as non-word. Thus, ``\bcat\b`` finds ``cat`` as a whole word
  but not inside ``cats``.
- ``\B`` matches a position that is not a word boundary. It succeeds on
  an empty subject; ``\b`` does not. Both assertions use the same ASCII
  word characters as ``\w``, independently of case-insensitive,
  multiline, and newline settings. Inside a bracket class, ``\b`` is
  backspace and ``\B`` is invalid.
- ``\A`` matches only the start of the entire subject, and ``\z``
  matches only its end. Both assertions are zero-width and are
  unaffected by multiline matching.
- ``\Z`` matches the end of the subject or the position immediately
  before its final newline sequence. It is independent of multiline
  matching and uses the selected ``newline`` convention. For example,
  searching ``a\n`` for ``a\Z`` finds ``a``, whereas ``a\z`` does not.
  The ``bsr`` option does not affect ``\Z``.
- By default, ``^`` matches the beginning of the whole subject without
  consuming a character, and ``$`` matches its end or the position
  immediately before a final newline sequence. Scoped multiline matching
  extends these anchors to line boundaries.
- ``(expression)`` groups an expression and captures the text it
  matches. Groups can be nested and are numbered by their opening
  parentheses.
- ``(?<name>expression)``, ``(?'name'expression)``, and
  ``(?P<name>expression)`` define a named capture. As in
  `PCRE2 <https://www.pcre.org/current/doc/html/pcre2pattern.html>`__,
  it also receives a group number. Names are case-sensitive, must be
  unique, and may contain up to 128 ASCII letters, digits, or
  underscores; the first character must be a letter or underscore.
  Duplicate or invalid names make the pattern invalid.
- ``(?:expression)`` groups an expression without capturing it.
  Capturing groups inside it still capture and are numbered normally;
  non-capturing groups do not occupy a position in the captures list.
  For example, ``(?:ab|cd)+`` repeats either alternative without
  producing captures.
- ``(?=expression)`` is a positive lookahead: it succeeds when
  ``expression`` matches at the current position, without consuming any
  subject characters. For example, ``a(?=b)`` matches the ``a`` in
  ``ab`` but not in ``ac``.
- ``(?!expression)`` is a negative lookahead: it succeeds without
  consuming characters when ``expression`` does not match at the current
  position. For example, ``a(?!b)`` matches the ``a`` in ``ac`` but not
  in ``ab``.
- ``(?<=expression)`` is a positive lookbehind: it succeeds when
  ``expression`` matches immediately before the current position,
  without consuming text. For example, ``(?<=ab)c`` finds ``c`` in
  ``abc``.
- ``(?<!expression)`` is a negative lookbehind: it succeeds when
  ``expression`` does not match immediately before the current position.
  For example, ``(?<!ab)c`` finds ``c`` in ``ac`` but not in ``abc``.
- ``expression1|expression2`` tries the left alternative first, then the
  right alternative if needed. Concatenation binds more tightly than
  ``|``: ``ab|cd`` matches either ``ab`` or ``cd``; ``a(b|c)`` matches
  ``ab`` or ``ac``.

Lookaheads do not occupy capture positions, but capturing groups inside
them are numbered normally. A successful positive lookahead retains
captures from its first successful match; those captures may extend
beyond the overall match. The engine does not reconsider choices inside
a successful positive lookahead when matching the rest of the pattern. A
successful negative lookahead does not set captures from its expression.

Lookbehind lengths and captures
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Each top-level lookbehind alternative must have a finite maximum length.
If every alternative has a fixed length, each may be up to 65,535
characters long, and the alternatives may have different lengths. If any
alternative has a variable length, every alternative is limited to 255
characters. For example, ``(?<=colour|color)`` and ``(?<=colou?r)`` are
valid, while ``(?<=a*)`` and ``(?<=a{0,256})`` raise
``domain_error(regular_expression, Pattern)``. Unlimited repetition of a
zero-width assertion is allowed. Lengths count characters, not bytes.
``\R`` is supported in lookbehind with a minimum length of one and a
maximum length of two, so for example ``(?<=\R{128})`` exceeds the
variable-length limit.

Bounded groups, alternatives, quantifiers, nested assertions, and
numeric or named backreferences may occur in lookbehind expressions. A
referenced group must have a determinable finite maximum length;
references to a capture group that encloses the lookbehind, or whose
length depends recursively on itself, are rejected. Scoped modifiers and
call options apply as elsewhere.

Capturing groups inside a lookbehind are numbered normally. Positive
lookbehind retains the captures of its first successful match, which may
start before the overall match; negative lookbehind does not retain
captures. Both assertions are atomic. Top-level alternatives are tried
in pattern order; within a variable-length alternative, possible
starting positions are tried from earliest to latest, including for lazy
quantifiers. Once an assertion succeeds, later failure cannot revisit
its internal choices.

A bounded repetition may continue after an empty iteration. Captures
reflect the last iteration that participates in the successful match.
For example, ``(?<=(a??){0,2})b`` finds ``b`` in ``ab`` and captures
``a`` in group 1.

Backreferences
~~~~~~~~~~~~~~

A backreference matches the text most recently captured by a group. The
library uses only the braced ``\g{...}`` syntax, avoiding ambiguity with
character-code escapes. For example, ``(ab)\g{1}`` and
``(?<word>ab)\g{word}`` both match ``abab``. The supported forms are:

- ``\g{1}``, ``\g{2}``, and so on reference numbered groups. Braces
  separate a reference from a following digit, as in ``\g{1}2``.
- ``\g{-1}`` references the most recently opened group; ``\g{-2}``
  references the one before it. ``\g{+1}`` references the next group.
  Relative references are resolved at their position in the pattern.
- ``\g{name}`` references a named group. Names are case-sensitive.

A reference to an unknown group makes the pattern invalid. A reference
to a group that has not participated in the current match fails; a group
that captured an empty string matches an empty string. Forward
references are allowed, although they fail until the referenced group
has captured text. Repeated groups use their most recent successful
capture. Case sensitivity is determined at the **reference**, not at the
group: ``(?i:(a))\g{1}`` does not match ``Aa``, while ``(a)(?i:\g{1})``
matches ``aA``. Case-insensitive comparison uses the same ASCII-only
folding as other case-insensitive matching.

Unbraced forms such as ``\1`` and ``\g1``, the ``\k`` forms, and
``(?P=name)`` are not supported. Backreferences are not recognized
inside bracket classes.

Scoped dot-all modifier
~~~~~~~~~~~~~~~~~~~~~~~

``(?s:expression)`` enables dot-all matching inside ``expression``, so
``.`` also matches newline. The group is non-capturing; capturing groups
nested inside it are numbered normally. Its scope includes nested
groups, alternatives, repetitions, and lookaround assertions, and ends
at the closing parenthesis. Dots outside the scope retain the enclosing
option. Escaped dots and dots in bracket classes remain literal. This
modifier does not change ``^`` or ``$``.

``(?-s:expression)`` disables dot-all within its non-capturing group.
Nested groups can enable or disable dot-all again; on leaving a group,
the enclosing setting is restored. For example, ``(?s:.(?-s:.).)``
matches a newline, a non-newline character, and another newline. Outside
an enabled scope, ``(?-s:...)`` retains the default behavior. Unscoped
inline modifiers are not currently supported; use the call options for
whole-pattern settings.

For example, ``(?s:a.b)`` matches ``a``, a newline, and ``b``, while
``a.b`` does not. In ``(?s:.) .`` (which includes a literal space), only
the first dot can match a newline.

Scoped case-insensitive modifier
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``(?i:expression)`` enables case-insensitive matching within its
non-capturing group. ``(?-i:expression)`` disables it within its group.
The enclosing setting is restored after either group, and the modifiers
can be nested. For example, ``(?i:a(?-i:b)c)`` matches ``AbC`` but not
``ABC``.

Case folding is limited to ASCII ``A-Z`` and ``a-z``, independent of the
backend and locale; non-ASCII characters must match exactly. Folding
applies to literals, ranges, and bracket classes, including POSIX
classes. For example, ``(?i:[a-c])`` matches ``B``, while
``(?i:[^a-c])`` does not. Captured text retains the subject's original
case. The case and dot-all modifiers have independent scopes; enable
both with ``(?is:expression)`` or nested groups.

Scoped multiline modifier
~~~~~~~~~~~~~~~~~~~~~~~~~

``(?m:expression)`` enables multiline anchors inside its non-capturing
group. Within that scope, ``^`` matches at the beginning of the subject
or immediately after a newline sequence that is not at the end of the
subject, and ``$`` matches at the end of the subject or immediately
before a newline sequence. These assertions consume no characters. For
example, with the default ``lf`` convention, ``(?m:^b$)`` finds ``b`` in
the subject ``a``, line feed, ``b``, line feed, ``c``. The beginning and
end of an empty subject are both line boundaries. A final newline does
not create another match for ``^`` after it.

``(?-m:expression)`` disables multiline anchors within its group. The
enclosing setting is restored when the group ends, and nested scopes may
enable it again. Its scope is independent of case-insensitive and
dot-all scopes. Multiline changes only the anchors: dot still excludes
newlines under the selected convention unless dot-all is also enabled.
For example, select ``newline(crlf)`` or ``newline(anycrlf)`` to
recognize CRLF line boundaries.

Combined scoped modifiers
~~~~~~~~~~~~~~~~~~~~~~~~~

Combine ``i``, ``m``, and ``s`` in one non-capturing group. Letters
before ``-`` enable their settings, and letters after ``-`` disable
theirs. For example, ``(?ims:expression)`` enables all three,
``(?-is:expression)`` disables case insensitivity and dot-all, and
``(?im-s:expression)`` enables case-insensitive and multiline matching
while disabling dot-all. Settings not mentioned in the group retain
their enclosing values. The enclosing settings are restored when the
group ends, including after nested modifier groups.

The letters may appear in any order and may be repeated. If a letter
occurs on both sides of ``-``, disabling it takes precedence. An empty
list after ``-`` is accepted, as in ``(?i-:expression)``;
``(?-:expression)`` leaves all settings unchanged. Only one ``-`` is
allowed. Unscoped inline modifier settings and modifiers other than
``i``, ``m``, and ``s`` are not supported.

Repetition
~~~~~~~~~~

A quantifier applies to the immediately preceding element, including a
parenthesized expression. Quantifiers are greedy by default and can
backtrack.

========== ========================================================
Pattern    Meaning
========== ========================================================
``x*``     Zero or more occurrences of ``x``.
``x+``     One or more occurrences of ``x``.
``x?``     Zero or one occurrence of ``x``.
``x{n}``   Exactly ``n`` occurrences of ``x``.
``x{n,}``  At least ``n`` occurrences of ``x``.
``x{n,m}`` Between ``n`` and ``m`` occurrences of ``x``, inclusive.
========== ========================================================

The bounds are non-negative decimal integers, with ``m`` at least ``n``.
For example, ``ab{2,3}`` matches ``abb`` or ``abbb``, whereas
``(ab){2}`` matches ``abab``. Add ``?`` after any quantifier to make it
lazy: ``*?``, ``+?``, ``??``, ``{n}?``, ``{n,}?``, and ``{n,m}?`` try
the fewest repetitions first, then try more if needed for the remainder
of the pattern. An exact count remains unchanged. For example, searching
``aaaa`` for ``a+?a`` selects ``aa``, while ``a+a`` selects ``aaaa``.

Add ``+`` after a quantifier to make it possessive: ``*+``, ``++``,
``?+``, ``{n}+``, ``{n,}+``, and ``{n,m}+`` match greedily and cannot
give back repetitions or reconsider choices made within them. For
example, ``a*a`` matches ``aaa`` but ``a*+a`` does not. This also
applies to an exact count: ``(?:a|ab){1}c`` matches ``abc`` by
reconsidering the alternative, whereas ``(?:a|ab){1}+c`` fails. Lazy and
possessive suffixes cannot be combined. Nested repetitions that match an
empty sequence are guarded against unbounded repetition without
progress.

Malformed patterns and unsupported escapes outside a bracket class raise
``domain_error(regular_expression, Pattern)``. See the protocol API
documentation for other possible exceptions.

Limitations
-----------

- Available non-ASCII characters, character codes, and ranges depend on
  the Prolog backend's Unicode support. No Unicode normalization,
  grapheme-cluster matching, Unicode properties other than general
  categories, or locale-sensitive character classes are provided.
  Character offsets count backend characters, not grapheme clusters. The
  non-ASCII newline characters in ``newline(any)`` depend on backend
  Unicode support.
- Scoped case-insensitive matching folds ASCII letters only; Unicode and
  locale-sensitive case folding are not supported.
- The ``\d``, ``\w``, and ``\s`` shorthand classes and POSIX classes are
  ASCII-based; locale-sensitive character classification is not
  supported. Unicode general categories are available only on Shumway
  Prolog, SWI-Prolog, Trealla Prolog, and XVM.
- Group names are limited to ASCII, and duplicate names are not
  supported. Lookbehind length limits are fixed at 255 for
  variable-length alternatives and 65,535 for fixed-length alternatives;
  extended replacement references are not supported.
- PCRE2's start-of-match optimizations can sometimes try a position
  inside a CRLF pair even when a pattern contains no explicit CR or LF
  match. This interpreter does not reproduce those
  optimization-dependent results. For example, under ``newline(crlf)``,
  ``[\x{9}-\x{b}]A`` does not match the LF in CRLF followed by ``A``;
  PCRE2 may find it with its optimizations enabled.
- The interpreter uses backtracking. Some patterns, especially nested or
  overlapping repetitions, can take substantial time and memory on long
  subjects. Patterns are parsed for each public predicate call; there is
  no public compiled-pattern interface.
- Supply proper, fully instantiated text in the selected representation.
  Invalid or partially instantiated inputs are not uniformly validated
  and may fail or raise backend-dependent errors.
