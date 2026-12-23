.. _library_os:

``os``
======

This library provides a *portable* operating-system interface for the
supported backend Prolog compilers.

The ``os_types`` category defines some useful operating-system types for
type-checking when using with the ``type`` library object.

API documentation
-----------------

Open the
`../../apis/library_index.html#os <../../apis/library_index.html#os>`__
link in a web browser.

Loading
-------

To load this library, load its ``loader.lgt`` file:

::

   | ?- logtalk_load(os(loader)).

Testing
-------

To test this library, load its ``tester.lgt`` file:

::

   | ?- logtalk_load(os(tester)).

Command lookup
--------------

On Windows, ``os::resolve_command_path/2`` searches the current
directory and then the directories in the ``PATH`` environment variable.
For a command such as ``where``, it tries the extensions in the
``PATHEXT`` environment variable (when defined) in order. For
``'where.exe'``, it searches only for that file name, even if ``.exe``
is absent from ``PATHEXT``.

Known issues
------------

Some predicates may only be supported by a subset of backend Prolog
compilers on a subset of operating-systems. They should be used with
care and fully tested in your application domain, as some backend Prolog
compilers have buggy and inconsistent interfaces, notably across
operating-systems. See the remarks section in the ``os`` object
documentation for details.
