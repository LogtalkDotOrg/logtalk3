.. _library_secure_random:

``secure_random``
=================

The ``secure_random`` library provides cryptographically secure random
bytes for key generation, salts, and tokens. It uses the operating
system or a trusted backend provider.

API documentation
-----------------

Open the
`../../apis/library_index.html#secure_random <../../apis/library_index.html#secure_random>`__
link in a web browser.

Loading
-------

The library can be loaded independently of ``random`` and ``crypto``.

::

   | ?- logtalk_load(secure_random(loader)).

Testing
-------

Load the tester to run the library's unit tests.

::

   | ?- logtalk_load(secure_random(tester)).

Usage
-----

The ``secure_random::bytes(Count, Bytes)`` predicate returns a list of
exactly ``Count`` integers in the range 0 through 255. A zero count
returns the empty list without accessing a random source.

::

   | ?- secure_random::bytes(32, Bytes), list::length(Bytes, 32).
   Bytes = [...]

The object selects a provider according to the host and Prolog backend.

+----------------------+---------------------------+---------------------------+
| Host and backend     | Source                    | Implementation            |
+======================+===========================+===========================+
| Unix-like systems    | ``dev_urandom``           | Read ``/dev/urandom`` as  |
|                      |                           | a binary stream           |
+----------------------+---------------------------+---------------------------+
| Windows with         | ``crypto_n_random_bytes`` | SWI-Prolog's              |
| SWI-Prolog           |                           | ``library(crypto)``       |
+----------------------+---------------------------+---------------------------+
| Windows with Trealla | ``crypto_n_random_bytes`` | Trealla's built-in        |
| Prolog               |                           | predicate                 |
+----------------------+---------------------------+---------------------------+
| Windows with other   | ``powershell``            | PowerShell and the .NET   |
| backends supported   |                           | ``RandomNumberGenerator`` |
| by the ``process``   |                           | class                     |
| library              |                           |                           |
+----------------------+---------------------------+---------------------------+

On Windows, backends without built-in support for secure random bytes
require PowerShell 7.3.x or later with ``pwsh.exe`` on the system
``PATH``.

The PowerShell provider uses ``os::resolve_command_path/2`` to locate
``pwsh.exe`` by its exact file name. The resolver searches the current
directory before the directories in ``PATH``. Ensure that this search
selects a trusted copy of PowerShell.

The provider passes the absolute path of the bundled
```scripts/secure_random.ps1`` <scripts/secure_random.ps1>`__ script.
Keep the script with the library and ensure that the PowerShell
execution policy allows it to run.

The script takes the requested byte count and writes a list of bytes to
standard output. The provider checks the exit status, list length, and
byte values. Each request starts a new process, so request all the bytes
needed for an operation in a single call where possible.

Use ``secure_random::available/0`` to check availability or
``secure_random::source(Source)`` to identify the provider. Both
predicates try to obtain one byte and fail if the probe fails. A
successful probe cannot guarantee that a later request will succeed.

If the provider cannot supply the requested bytes, ``bytes/2`` raises an
exception. It never substitutes output from a seedable generator.
