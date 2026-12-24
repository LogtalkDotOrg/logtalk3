.. _library_crypto:

``crypto``
==========

This library provides transport-neutral cryptographic predicates. Some
of its functionality requires a backend supporting unbound integer
arithmetic.

API documentation
-----------------

Open the
`../../apis/library_index.html#crypto <../../apis/library_index.html#crypto>`__
link in a web browser.

Loading
-------

To load the library, load the ``loader.lgt`` file:

::

   | ?- logtalk_load(crypto(loader)).

Testing
-------

To test this library, load the ``tester.lgt`` file:

::

   | ?- logtalk_load(crypto(tester)).

Some of the official test vectors for PBKDF2 use 4096 and 16777216
iterations. Those test vectors are not used as they that don't increase
code coverage: in PBKDF2, iteration count is a work factor, not an
algorithmic requirement. Instead, tests with much smaller number of
iterations are used to speedup testing on slower backends without
loosing code coverage.

The X-Wing tests use all three vectors from `Appendix C of the X-Wing
draft <https://datatracker.ietf.org/doc/html/draft-connolly-cfrg-xwing-kem-11#appendix-C>`__.
They check SHA3-256 digests of the public keys and ciphertexts and
compare the full shared secrets. The ML-KEM-768 tests check key
expansion, encapsulation, decapsulation, and implicit rejection
independently of X-Wing. The ML-KEM-768 fixture and the X-Wing implicit
rejection result were generated with libsodium 1.0.22. The authenticated
channel tests check all three protocol versions against independent
transcripts generated with libsodium and Python's ``hashlib`` and
``hmac`` modules. Versions 2 and 3 use the first Appendix C vector. The
version 3 reference transcript adds OpenSSL for deterministic ML-DSA-65
signing. It checks responder and initiator key confirmation and the
first encrypted record. Separate round-trip tests use fresh randomness
and hedged signing.

The ML-DSA-65 tests use NIST ACVP `key generation case
26 <https://github.com/usnistgov/ACVP-Server/blob/master/gen-val/json-files/ML-DSA-keyGen-FIPS204/internalProjection.json>`__
and `signature generation case
32 <https://github.com/usnistgov/ACVP-Server/blob/master/gen-val/json-files/ML-DSA-sigGen-FIPS204/internalProjection.json>`__.
They check the public key digest, verify the supplied signature with its
context, and compare SHA3-256 digests of deterministic signatures
against fixtures generated with OpenSSL 4.1.1 using the seed from case
26.

The ``mldsa65_ed25519`` tests use the raw keys and both signatures for
``id-MLDSA65-Ed25519-SHA512`` from `RFC 10073 Appendix
E <https://www.rfc-editor.org/rfc/rfc10073.html#appendix-E>`__. They
derive the public key, verify the signatures with empty and nonempty
contexts, and reject signatures with one component exchanged between the
examples. Separate deterministic signing tests use SHA3-256 digests of
the concatenated component signatures generated with OpenSSL 4.1.1. The
DER tests compare the encoded composite keys with the private key and
certificate public key from the same appendix. They also check
SubjectPublicKeyInfo digests against OpenSSL outputs for Ed25519,
X25519, ML-KEM-768, and ML-DSA-65. The X-Wing fixture uses Python's
``hashlib`` for seed expansion and OpenSSL for its two component keys.
The PEM tests check both key types for all six algorithms. They use the
Ed25519 public key from `RFC 8410 section
10.1 <https://www.rfc-editor.org/rfc/rfc8410.html#section-10.1>`__, the
composite private key from RFC 10073 Appendix E, and OpenSSL 4.1.1
fixtures for public keys and seed-only ML-KEM and ML-DSA private keys.
The encrypted PKCS #8 tests import Ed25519 and ML-KEM-768 fixtures from
OpenSSL 4.1.1 and round-trip all six algorithms through DER and PEM.
They use small iteration counts to keep the tests fast. The X.509 tests
verify the composite certificate from RFC 10073 Appendix E and OpenSSL
certificates with an ML-DSA-65 signature and an Ed25519 signature over
an ML-KEM-768 subject key. The tests also check that changing either
component of a composite signature invalidates it. The path validation
fixtures in ``test_files/path.pem`` and ``test_files/root.pem`` were
generated with OpenSSL 4.1.1 and verified using its strict server
certificate checks. The Ed25519 root signs an ML-DSA-65 intermediate
which signs an Ed25519 leaf. Separate tests exercise a composite issuer,
all six subject key algorithms, CA key rollover, path length limits, and
invalid paths. The version 3 certificate handshake tests issue composite
leaf certificates under a test intermediate. They reconstruct both
signed inputs, test certificate substitution with unchanged public keys,
and exercise key confirmation and encrypted records in both directions.
They also check both peers' revocation policies with revoked leaves and
intermediates, missing coverage, expired CRLs, and altered signatures.
The binary framing tests check exact header and payload bytes, malformed
frames, and concatenated messages. Live exchanges pass offers,
responses, and encrypted records through the codec for all three
versions. The PKCS #10 tests verify Ed25519 and ML-DSA-65 requests
generated with OpenSSL 4.1.1, reproduce the Ed25519 request byte for
byte, and check that changing either composite signature component fails
verification. The issuance tests build and validate chains with
ML-DSA-65 and composite intermediate CAs. They also check that a request
for CA privileges cannot add those privileges to an end-entity
certificate. The CRL tests reproduce an OpenSSL 4.1.1 Ed25519 CRL byte
for byte, verify ML-DSA-65 and composite CRLs, and check revocation of
leaves and intermediate CAs. Running the tests requires no external
cryptographic library.

Scope
-----

The ``crypto`` object provides with the following public predicates:

- ``random_below/2``
- ``random_bytes/2``
- ``hex_bytes/2``
- ``token_hex/2``
- ``token_urlsafe/2``
- ``secure_compare/2``
- ``hkdf/5``
- ``pbkdf2/6``
- ``apr1/3``
- ``bcrypt/4``
- ``password_hash/4``
- ``password_hash_atom/2``
- ``password_hash_needs_rehash/3``
- ``verify_password_hash/2``

Backends with unbounded integer arithmetic also support the following
encryption, signature, key establishment, and authenticated channel
predicates:

- ``xchacha20_poly1305_encrypt/5``

- ``xchacha20_poly1305_decrypt/5``

- ``public_key_der/3``

- ``private_key_der/3``

- ``read_public_key_pem/3``

- ``write_public_key_pem/3``

- ``read_private_key_pem/3``

- ``write_private_key_pem/3``

- ``encrypted_private_key_der/4`` and ``encrypted_private_key_der/5``

- ``read_encrypted_private_key_pem/4`` and
  ``read_encrypted_private_key_pem/5``

- ``write_encrypted_private_key_pem/4`` and
  ``write_encrypted_private_key_pem/5``

- ``x509_public_key/3``

- ``x509_verify_signature/2`` and ``x509_verify_signature/3``

- ``x509_verify_identity/2``

- ``x509_sign/4``

- ``x509_issue/8``

- ``x509_build_path/5`` and ``x509_build_path/6``

- ``x509_validate_path/3`` and ``x509_validate_path/4``

- ``x509_crl_issue/7`` and ``x509_crl_verify/3``

- ``x509_crl_sign/4``

- ``x509_crl_verify_signature/2`` and ``x509_crl_verify_signature/3``

- ``pkcs10_create/5``

- ``pkcs10_verify/1`` and ``pkcs10_verify/3``

- ``ed25519_keypair/2``

- ``ed25519_public_key/2``

- ``ed25519_sign/3``

- ``ed25519_verify/3``

- ``mldsa65_keypair/2``

- ``mldsa65_public_key/2``

- ``mldsa65_sign/3``

- ``mldsa65_sign/4``

- ``mldsa65_verify/3``

- ``mldsa65_verify/4``

- ``mldsa65_ed25519_keypair/2``

- ``mldsa65_ed25519_public_key/2``

- ``mldsa65_ed25519_sign/3``

- ``mldsa65_ed25519_sign/4``

- ``mldsa65_ed25519_verify/3``

- ``mldsa65_ed25519_verify/4``

- ``x25519_keypair/2``

- ``x25519_public_key/2``

- ``x25519_shared_secret/3``

- ``mlkem768_keypair/2``

- ``mlkem768_public_key/2``

- ``mlkem768_encapsulate/3``

- ``mlkem768_decapsulate/3``

- ``xwing_keypair/2``

- ``xwing_public_key/2``

- ``xwing_encapsulate/3``

- ``xwing_decapsulate/3``

- ``authenticated_channel_initiate/4``

- ``authenticated_channel_initiate/5``

- ``authenticated_channel_accept/5``

- ``authenticated_channel_accept/6``

- ``authenticated_channel_initiate_x509/6``

- ``authenticated_channel_accept_x509/6``

- ``authenticated_channel_finalize/3``

- ``authenticated_channel_encrypt/5``

- ``authenticated_channel_decrypt/5``

- ``authenticated_channel_encode/2``

- ``authenticated_channel_decode/2`` and
  ``authenticated_channel_decode/3``

- ``authenticated_channel_frame_size/2``

The ``random_below/2`` predicate returns a uniformly distributed random
integer greater than or equal to zero and less than the given exclusive
upper bound.

The ``random_bytes/2`` predicate requests bytes from the
```secure_random`` library <../secure_random/NOTES.md>`__. If the
provider cannot supply them, ``random_bytes/2`` calls
``crypto_random::sequence/4``. The ``crypto_random`` object extends
``random(xoshiro128pp)`` and keeps its own state. Initializing and using
it leaves the sequences generated by ``random(xoshiro128pp)`` and
``fast_random(xoshiro128pp)`` undisturbed.

At load time, ``crypto_random`` starts with the process ID if available,
or zero otherwise. It takes eight samples of CPU time and, when
available, wall time. Each round uses BLAKE2s to mix the clock readings
with the previous result, preserving the precision reported by the
backend. The object converts the final 16-byte digest to a positive
integer for ``randomize/1``, using fewer bytes on backends with bounded
integers to avoid overflow.

The same choice of random byte source applies to ``random_below/2``,
``token_hex/2``, ``token_urlsafe/2``, automatically generated password
salts, and identifier libraries that call ``random_bytes/2``.

**The fallback is not cryptographically secure.** The input samples
provide limited entropy. When unpredictability is required, call
``secure_random::bytes/2`` directly. It raises an exception if the
requested bytes are unavailable. A successful availability check alone
cannot guarantee that a later request will succeed.

Post-quantum key generation, encapsulation, hedged signing, and PBES2
private key encryption always require secure random bytes. They never
use the compatibility fallback.

The ``hex_bytes/2`` predicate relates hexadecimal atoms with lists of
bytes.

The ``token_hex/2`` and ``token_urlsafe/2`` predicates return either a
lowercase hexadecimal token or a unpadded Base64URL token generated from
the requested number of random bytes.

The ``secure_compare/2`` predicate provides constant-time comparison for
byte sequences represented either as byte lists or atoms.

The ``hkdf/5`` and ``pbkdf2/6`` predicates provide portable key
derivation conforming to RFC 5869 and RFC 8018, respectively,
implemented on top of the existing ``hashes`` and ``hmac`` libraries.

The ``apr1/3`` and ``bcrypt/4`` predicates compute portable Apache APR1
and bcrypt 2b checksums. Bcrypt accepts passwords of at most 72 bytes,
costs from 4 through 31, and exactly 16 raw salt bytes.

The ``password_hash/4`` predicate generates structured password hashes
using ``pbkdf2(Hash)``, ``bcrypt``, or ``apr1`` method descriptors; a
bare hash object is PBKDF2/PKCS#5 shorthand. Options are method-specific
and inapplicable options are rejected. The
``password_hash_needs_rehash/3`` predicate compares a valid stored term
with the selected target method and its parameters. The
``verify_password_hash/2`` predicate verifies PBKDF2/PKCS#5, digest,
APR1, and bcrypt terms. The bidirectional ``password_hash_atom/2``
predicate converts canonical ``$2b$`` bcrypt and ``$apr1$`` atoms to and
from their structured terms.

The ``xchacha20_poly1305_encrypt/5`` and
``xchacha20_poly1305_decrypt/5`` predicates provide authenticated
encryption with associated data (AEAD) using XChaCha20-Poly1305:
ChaCha20 with the 24-byte extended nonce defined by the XChaCha
construction (via HChaCha20 subkey derivation), combined with a Poly1305
authentication tag over the associated data and ciphertext, following
the IETF ChaCha20-Poly1305 construction (RFC 8439). Decryption verifies
the tag with constant-time comparison before decrypting anything, and
fails, without producing any plaintext, if the tag does not match. The
``xchacha20/4`` predicate exposes the underlying unauthenticated stream
cipher for clients such as PASETO that provide their own authentication.
It must only be used as part of an authenticated construction. These
predicates are only available on backend Prolog compilers supporting
unbounded integer arithmetic, since Poly1305 requires an exact 130-bit
accumulator.

The ``ed25519_keypair/2``, ``ed25519_public_key/2``, ``ed25519_sign/3``,
and ``ed25519_verify/3`` predicates implement EdDSA signatures over
Curve25519 (RFC 8032). The 32-byte seed passed to ``ed25519_sign/3``
(and returned by ``ed25519_keypair/2``) is what RFC 8032 calls the
private key; signing is fully deterministic, with no separate nonce to
generate or protect. ``ed25519_verify/3`` checks the cofactored group
equation ``[8][S]B = [8]R + [8][k]A``, as recommended by RFC 8032, and
additionally requires the public key and the R component of the
signature to be canonically encoded and of large order, rejecting the
seven points of order dividing 8 (matching the hardening most
widely-deployed Ed25519 implementations apply for "strongly binding
signature" security; see Chalkias, Garillot, and Nikolaenko, "Taming the
many EdDSAs", 2020). ``S`` is required to satisfy ``0 <= S < L``, which
RFC 8032 mandates unconditionally. Signing uses simple double-and-add
scalar multiplication and is not constant-time, so timing side channels
on the secret scalar are possible on the signing path; verification
never touches secret data and is unaffected by that limitation. These
four predicates are only available on backend Prolog compilers
supporting unbounded integer arithmetic, since Curve25519 arithmetic is
carried out modulo a 255-bit prime.

The ``x25519_keypair/2``, ``x25519_public_key/2``, and
``x25519_shared_secret/3`` predicates implement X25519 Diffie-Hellman
key agreement (RFC 7748). Private keys and public keys are represented
by 32-byte lists. Public-key derivation and shared-secret computation
apply the RFC 7748 scalar clamping rules and mask the most significant
bit of received u-coordinates. Shared-secret computation fails for an
all-zero result, preventing the use of low-order public keys. These
predicates require unbounded integer arithmetic. Although the Montgomery
ladder has fixed control flow and uses arithmetic conditional swaps, the
underlying Prolog big-integer operations are not guaranteed to be
constant-time.

DER key import and export
-------------------------

The ``crypto_key_der`` category complements ``crypto`` on backends with
unbounded integers. It uses the ``der`` library to convert between raw
key bytes and DER byte lists. Use
``public_key_der(Algorithm, Key, DER)`` for SubjectPublicKeyInfo and
``private_key_der(Algorithm, Key, DER)`` for unencrypted PKCS #8
PrivateKeyInfo.

To export a key, supply the algorithm and raw key and leave ``DER``
unbound. To import a key, supply the complete DER byte list. Specify the
expected algorithm to reject a mismatch, or leave it unbound to read the
algorithm from the key. For example, this query exports and imports a
verification key for a version 3 channel identity.

::

   | ?- mldsa65_ed25519::keypair(_Private, Public),
        crypto::public_key_der(mldsa65_ed25519, Public, DER),
        crypto::public_key_der(mldsa65_ed25519, Restored, DER),
        Restored == Public.

The following table lists the supported algorithms and the contents of
the private key OCTET STRING.

+----------------------+----------------------+---------------------------------------------------------------------------------------------+
| Algorithm            | Private key contents | Specification                                                                               |
+======================+======================+=============================================================================================+
| ``ed25519``,         | DER OCTET STRING     | `RFC 8410 <https://www.rfc-editor.org/rfc/rfc8410.html>`__                                  |
| ``x25519``           | containing 32 bytes  |                                                                                             |
+----------------------+----------------------+---------------------------------------------------------------------------------------------+
| ``mlkem768``         | Implicitly tagged    | `RFC 9935 <https://www.rfc-editor.org/rfc/rfc9935.html>`__                                  |
|                      | seed of 64 bytes     |                                                                                             |
+----------------------+----------------------+---------------------------------------------------------------------------------------------+
| ``mldsa65``          | Implicitly tagged    | `RFC 9881 <https://www.rfc-editor.org/rfc/rfc9881.html>`__                                  |
|                      | seed of 32 bytes     |                                                                                             |
+----------------------+----------------------+---------------------------------------------------------------------------------------------+
| ``mldsa65_ed25519``  | Raw 64-byte          | `RFC 10073 <https://www.rfc-editor.org/rfc/rfc10073.html>`__                                |
|                      | composite private    |                                                                                             |
|                      | key                  |                                                                                             |
+----------------------+----------------------+---------------------------------------------------------------------------------------------+
| ``xwing``            | Raw 32-byte seed     | `X-Wing draft 11, section                                                                   |
|                      |                      | 5.8 <https://datatracker.ietf.org/doc/html/draft-connolly-cfrg-xwing-kem-11#section-5.8>`__ |
+----------------------+----------------------+---------------------------------------------------------------------------------------------+

Supply one of the algorithm names in the table. An unknown name, an
incorrect raw key length, or an invalid raw public key raises an error.
On import, a well-formed DER value that does not encode a supported key
of the requested kind and algorithm causes the predicate to fail. The
DER and PEM readers raise an error before parsing a DER payload longer
than 2005 bytes for a public key or 86 bytes for an unencrypted private
key. Within these limits, malformed DER and trailing data also raise
errors.

Private key import requires version zero and no attributes or embedded
public key. For ML-KEM and ML-DSA, select the seed-only format when
exporting from another implementation. Expanded keys and combinations of
a seed and an expanded key are unsupported.

Public keys use a byte-aligned BIT STRING. Conversion checks ML-KEM
coefficients and Ed25519 point encodings, including those in composite
or hybrid keys. The X25519 all-zero shared secret check takes place
during key agreement. Applications must authenticate the public key
separately. These predicates do not parse certificates.

**Keep both the raw private key and its DER encoding secret.** The DER
encoding provides no encryption or access control.

PEM key import and export
-------------------------

The ``crypto_key_pem`` category complements ``crypto`` on backends with
unbounded integers. It uses the ``pem`` library for the text format and
the DER predicates above for key conversion and validation. The same six
algorithms and private key formats are supported.

+---------------------------------------------------------+-----------------+-------------------------+
| Predicate                                               | PEM label       | Contents                |
+=========================================================+=================+=========================+
| ``read_public_key_pem(Source, Algorithm, PublicKey)``   | ``PUBLIC KEY``  | SubjectPublicKeyInfo    |
+---------------------------------------------------------+-----------------+-------------------------+
| ``write_public_key_pem(Sink, Algorithm, PublicKey)``    | ``PUBLIC KEY``  | SubjectPublicKeyInfo    |
+---------------------------------------------------------+-----------------+-------------------------+
| ``read_private_key_pem(Source, Algorithm, PrivateKey)`` | ``PRIVATE KEY`` | Unencrypted PKCS #8     |
|                                                         |                 | PrivateKeyInfo          |
+---------------------------------------------------------+-----------------+-------------------------+
| ``write_private_key_pem(Sink, Algorithm, PrivateKey)``  | ``PRIVATE KEY`` | Unencrypted PKCS #8     |
|                                                         |                 | PrivateKeyInfo          |
+---------------------------------------------------------+-----------------+-------------------------+

Use ``atom(Atom)``, ``chars(Chars)``, ``codes(Codes)``, ``file(Path)``,
or ``stream(Stream)`` for the source or sink. The caller opens and
closes supplied text streams. Reading consumes the entire source.
Writing to a file replaces its contents after the key has been
validated. If an atom, character list, or code list sink already
contains text, the writer succeeds only if the generated PEM matches it
exactly.

For example, export a version 3 channel verification key and read it
back, requiring the expected signature algorithm.

::

   | ?- mldsa65_ed25519::keypair(_Private, Public),
        crypto::write_public_key_pem(atom(PEM), mldsa65_ed25519, Public),
        crypto::read_public_key_pem(atom(PEM), mldsa65_ed25519, Restored),
        Restored == Public.

Leave ``Algorithm`` unbound when reading to identify the algorithm from
the encoded key. For example, to inspect a public key file, use

::

   | ?- crypto::read_public_key_pem(file('identity.pem'), Algorithm, PublicKey).

Each reader expects exactly one PEM block. Malformed PEM, invalid
Base64, and bundles raise errors. A different label causes the reader to
fail. The same algorithm, key, and DER checks apply as for `DER key
import and export <#der-key-import-and-export>`__.

**The ``PRIVATE KEY`` block is unencrypted.** Protect it in the same way
as the raw private key. The writer does not set file permissions.

Encrypted PKCS #8 private keys
------------------------------

The ``crypto_key_pbes2`` category complements ``crypto`` on backends
with unbounded integers. It supports the same six private key formats
inside an
`EncryptedPrivateKeyInfo <https://www.rfc-editor.org/rfc/rfc5958.html#section-3>`__.
It uses
`PBES2 <https://www.rfc-editor.org/rfc/rfc8018.html#section-6.2>`__ with
PBKDF2-HMAC-SHA-256 and AES-256-CBC with PKCS #7 padding. Each export
obtains a fresh 16-byte salt and a fresh 16-byte initialization vector
from the operating system.

Use ``encrypted_private_key_der(Algorithm, PrivateKey, Password, DER)``
with ``DER`` unbound to encrypt a raw private key. Supply a DER byte
list to decrypt it. To use PEM, call
``write_encrypted_private_key_pem(Sink, Algorithm, PrivateKey, Password)``
or
``read_encrypted_private_key_pem(Source, Algorithm, PrivateKey, Password)``.
These predicates use a single ``ENCRYPTED PRIVATE KEY`` block and accept
the same sources and sinks as the other PEM predicates.

Pass the password as a list of bytes. The library uses the bytes as
supplied. Applications using text passwords must agree on their
encoding. On import, specify the expected algorithm or leave it unbound
to discover it. For example, the following clauses use a password
supplied by the caller to save and restore a version 3 channel identity.

::

   save_identity(Path, PrivateKey, Password) :-
       crypto::write_encrypted_private_key_pem(file(Path), mldsa65_ed25519, PrivateKey, Password).

   load_identity(Path, PrivateKey, Password) :-
       crypto::read_encrypted_private_key_pem(file(Path), mldsa65_ed25519, PrivateKey, Password).

Each predicate also accepts a fifth argument, a list of options. An
empty list selects the defaults.

- On export, ``[iterations(Count)]`` sets the positive PBKDF2 iteration
  count. The default is 600000. The portable implementation can take
  several minutes at this setting, depending on the backend and
  hardware.
- On import, ``[max_iterations(Count)]`` sets a positive upper bound on
  the work requested by the file. The default is 600000. The reader
  checks the limit before deriving a key. If you export a key with a
  higher count, increase the import limit accordingly.

The reader accepts salts of 8 to 64 bytes, a 16-byte IV and an explicit
HMAC-SHA-256 PRF. The optional PBKDF2 key length must be 32 bytes when
present. Other ciphers, PRFs and key derivation functions are
unsupported. For ML-KEM and ML-DSA, export the seed-only form from other
tools.

The same argument and syntax checks apply as for unencrypted keys. An
encrypted DER payload over 256 bytes raises an error. Unsupported
parameters, excessive iteration counts, invalid padding and invalid
decrypted keys all cause the operation to fail.

**AES-CBC does not authenticate the key.** Successful decryption does
not establish the integrity or origin of a key. Protect the file against
modification and avoid exposing decryption results or timing to
untrusted callers. Keep passwords and private keys out of logs,
including exception contexts and debugger output.

PKCS #10 certificate signing requests
-------------------------------------

On backends with unbounded integers, the ``crypto_pkcs10`` category adds
request signing and verification to ``crypto``. Use
``pkcs10_create(Algorithm, PrivateKey, Subject, Attributes, Request)``
with an ``ed25519``, ``mldsa65``, or ``mldsa65_ed25519`` private seed.
The predicate derives the subject public key and signs the DER request
information. A malformed subject or attribute raises an error. ML-DSA-65
and composite signing require secure random bytes. Key encapsulation
keys cannot sign these requests.

Textual fields in certificate requests, certificates, and CRLs accept
atoms or character code lists. For example,
``utf8_string('example.org')`` and ``dns_name('example.org')`` use the
same text in a distinguished name and a Subject Alternative Name.
Decoding returns character code lists.

Given the private seed of a composite signing key, request a certificate
for a server as follows. The subject is a DER distinguished name. Use
the ```x509``
library <../x509/NOTES.md#pkcs-10-certificate-signing-requests>`__ to
build the requested extensions and write the request.

::

   server_request(PrivateKey, PEM) :-
       DNS = 'example.org',
       Subject = sequence([set_of([sequence([oid([2,5,4,3]),utf8_string(DNS)])])]),
       x509::encode_extension(subject_alternative_names([dns_name(DNS)]), false, Names),
       x509::encode_extension(key_usage([digital_signature]), true, Usage),
       x509::encode_extension(extended_key_usage([server_auth]), false, Purpose),
       Attributes = [extension_request([Names,Usage,Purpose])],
       crypto::pkcs10_create(mldsa65_ed25519, PrivateKey, Subject, Attributes, Request),
       x509::write_request(atom(PEM), Request).

Use ``[]`` for a request without attributes. Request attributes are
visible to anyone with the request. Avoid logging sensitive values.

Use ``pkcs10_verify(Request)`` to check the signature against the
embedded key. Use ``pkcs10_verify(Request, Algorithm, PublicKey)`` to
also obtain the raw public key. Leave ``Algorithm`` unbound to discover
the scheme or supply the expected scheme. The key and signature
identifiers must match and have absent parameters. Both component
signatures must verify for a composite request.

::

   | ?- x509::read_request(file('server.csr'), Request),
        crypto::pkcs10_verify(Request, mldsa65_ed25519, PublicKey),
        x509::request_subject(Request, Subject),
        x509::request_extensions(Request, Extensions).

**A valid signature proves possession of the signing key at signing
time.** It does not establish the applicant's identity or authorize the
requested names or privileges. Before issuing a certificate, verify the
applicant's claims and select the subject and extensions according to
the issuer's policy.

.. _x509-certificates:

X.509 certificates
------------------

On backends with unbounded integers, the ``crypto_x509`` category
complements ``crypto`` with operations on the certificate terms of the
```x509`` library <../x509/NOTES.md>`__. Use ``x509::parse/2`` for DER
bytes or ``x509::read_certificate/2`` for a PEM certificate.

Use ``crypto::x509_public_key(Certificate, Algorithm, PublicKey)`` to
extract the raw subject key. Leave ``Algorithm`` unbound to discover it
or supply the expected algorithm. The same six algorithms and key
encoding checks as for ``public_key_der/3`` apply. Extraction alone does
not authenticate the key.

The issuer's signature algorithm is independent of the subject key. For
example, an Ed25519 issuer can sign an ML-KEM-768 certificate. This
query checks the signature using a previously authenticated issuer key
and extracts the subject's encapsulation key.

::

   | ?- crypto::read_public_key_pem(file('issuer-key.pem'), ed25519, IssuerKey),
        x509::read_certificate(file('recipient.pem'), Certificate),
        crypto::x509_verify_signature(Certificate, ed25519, IssuerKey),
        crypto::x509_public_key(Certificate, mlkem768, EncapsulationKey).

Use ``crypto::x509_verify_signature(Certificate, IssuerCertificate)`` to
obtain the verification key from a certificate. To check a
self-signature, pass the same certificate twice. The following example
uses the composite test certificate from the ``crypto`` library
directory.

::

   | ?- x509::read_certificate(file('test_files/rfc10073.pem'), Certificate),
        crypto::x509_verify_signature(Certificate, Certificate).

**A valid signature does not establish trust.** The two verification
predicates check only the signature over the DER TBSCertificate. They do
not authenticate the issuer, match names, check the current time,
enforce key usage or other extensions, check revocation, or validate a
certification path.

Signing and verification support the following signature identifiers.
All three require absent parameters and byte-aligned signatures.

+---------------------+------------------------------------------------+---------------------------------------------------------+
| Algorithm           | Signature AlgorithmIdentifier                  | Specification                                           |
+=====================+================================================+=========================================================+
| ``ed25519``         | ``sequence([oid([1,3,101,112])])``             | `RFC                                                    |
|                     |                                                | 8410 <https://www.rfc-editor.org/rfc/rfc8410.html>`__   |
+---------------------+------------------------------------------------+---------------------------------------------------------+
| ``mldsa65``         | ``sequence([oid([2,16,840,1,101,3,4,3,18])])`` | `RFC                                                    |
|                     |                                                | 9881 <https://www.rfc-editor.org/rfc/rfc9881.html>`__   |
+---------------------+------------------------------------------------+---------------------------------------------------------+
| ``mldsa65_ed25519`` | ``sequence([oid([1,3,6,1,5,5,7,6,48])])``      | `RFC                                                    |
|                     |                                                | 10073 <https://www.rfc-editor.org/rfc/rfc10073.html>`__ |
+---------------------+------------------------------------------------+---------------------------------------------------------+

Use ``crypto::x509_sign(TBS, Algorithm, IssuerPrivateKey, Certificate)``
with a complete, ground ``tbs/10`` term. Its signature identifier must
match ``Algorithm``. The caller supplies the raw issuer private key and
is responsible for approving the subject key, names, serial number,
validity interval, and extensions before signing.

::

   sign_certificate(TBS, IssuerPrivateKey, PEM) :-
       crypto::x509_sign(TBS, mldsa65, IssuerPrivateKey, Certificate),
       x509::write_certificate(atom(PEM), Certificate).

The signer uses ``x509::generate_tbs/2`` and the selected scheme's
``sign/3`` predicate. ML-DSA-65 and composite signing use fresh
randomness and an empty application context. Both components of a
composite signature must verify.

For certificates, CRLs, and PKCS #10 requests, specifying an unsupported
signature algorithm or supplying a raw key of the wrong length raises an
error. Signing a malformed ``tbs/10`` or ``tbs_crl/7`` term also raises
an error. A well-formed term with a different signature identifier
causes signing to fail. Verification fails if an embedded algorithm is
unsupported, the identifiers differ, or a signature does not verify with
the given key.

Issuing certificates from PKCS #10 requests
-------------------------------------------

Use the ``crypto_x509_issuance`` category on backends with unbounded
integers to issue a version 3 certificate from a signed request.

::

   crypto::x509_issue(Request, IssuerCertificate, IssuerPrivateKey,
                      Serial, Validity, Subject, Extensions, Certificate)

The predicate verifies the request signature and takes the public key
from the signed request. Supply an independently approved subject name.
Its DER encoding must match the requested name. A malformed serial
number, subject, or list of approved extensions raises an error. The
issuer checks all recognized extension values before applying policy, so
a malformed value raises an error even if an earlier extension is
unsupported. Issuance fails if the authorized name differs from the
requested name or the issuer key does not match the CA certificate.

**No requested extensions are copied automatically.** Review the
applicant's claims and construct the approved extensions under the
issuer's policy (`RFC 2986, section
3 <https://www.rfc-editor.org/rfc/rfc2986.html#section-3>`__).

For example, after authorizing the applicant for ``example.org``, issue
a server certificate with only that DNS name and the required key
usages. The caller supplies the CA credentials, allocated serial number,
and validity interval.

::

   issue_server(RequestPEM, CA, CAKey, Serial, Validity, CertificatePEM) :-
       x509::read_request(atom(RequestPEM), Request),
       DNS = 'example.org',
       Subject = sequence([set_of([sequence([oid([2,5,4,3]),utf8_string(DNS)])])]),
       x509::encode_extension(subject_alternative_names([dns_name(DNS)]), false, SAN),
       x509::encode_extension(key_usage([digital_signature]), true, KU),
       x509::encode_extension(extended_key_usage([server_auth]), false, EKU),
       crypto::x509_issue(Request, CA, CAKey, Serial, Validity, Subject, [SAN,KU,EKU], Leaf),
       x509::write_certificate(atom(CertificatePEM), Leaf).

- Supply a trusted issuer certificate and the matching raw private seed.
  The signing algorithm follows the issuer's public key and can differ
  from the request algorithm. Both support Ed25519, ML-DSA-65, and
  composite ML-DSA-65 with Ed25519.
- Assign a unique positive DER serial number such as ``integer(42)``.
  The encoding allows up to 20 content octets. The predicate rejects
  reuse of a self-issued CA's own serial. The caller must track all
  serials allocated by the issuer.
- Use ``validity(NotBefore, NotAfter)`` with DER time terms. A malformed
  endpoint raises an error. Issuance fails if the interval is reversed
  or extends beyond the issuer's validity interval.
- An empty subject requires a critical Subject Alternative Name
  extension.
- Supply a list of approved ``extension(Arcs, Critical, Bytes)`` terms.
  Use ``[]`` to include only the two automatic key identifiers. The
  Subject Key Identifier uses the first 20 bytes of SHA-256 over the raw
  subject public key (`RFC 7093, section
  2 <https://www.rfc-editor.org/rfc/rfc7093.html#section-2>`__). The
  Authority Key Identifier uses the issuer's Subject Key Identifier if
  available and the same hash method otherwise. Supplying either
  identifier in the list causes failure.

The issuer must have critical CA Basic Constraints and, if Key Usage is
present, ``key_cert_sign``. Issuance checks the immediate issuer's path
length limit. A restricted issuer Extended Key Usage requires explicit
purposes within that set. End-entity usages and purposes must be
compatible with the signing key. To issue an intermediate CA, explicitly
approve a non-empty subject, critical
``basic_constraints(true, Limit)``, and Key Usage including
``key_cert_sign``.

The caller is responsible for trust in the issuer, validation of its
chain at the relevant time, and any restrictions imposed by higher CAs.
Issuance does not consult the system clock or check revocation.

Certificate revocation lists
----------------------------

On backends with unbounded integers, ``crypto_x509_crl`` supports
complete version 2 CRLs signed directly by the issuing CA using Ed25519,
ML-DSA-65, or composite ML-DSA-65 with Ed25519. The ```x509``
library <../x509/NOTES.md#certificate-revocation-lists>`__ provides the
DER and PEM codecs.

For example, from the library directory, verify the supplied CRL at a
fixed instant and look up a revoked certificate.

::

   | ?- x509::read_certificate(file('test_files/crl_ca.pem'), CA),
        x509::read_crl(file('../x509/test_files/ed25519.crl'), CRL),
        crypto::x509_crl_verify(CRL, CA, generalized_time('20270101000000Z')),
        x509::crl_entry(CRL, integer(2), RevokedAt, Extensions).

Supply a trusted issuing CA. Verification checks the issuer name,
authority key identifier, signature, CA constraints, CRL number, and
update interval. The CA must be valid at both issuance and verification.
If Key Usage is present, the direct issuer needs both ``key_cert_sign``
and ``crl_sign``. The current time must be at or after ``thisUpdate``
and strictly before ``nextUpdate``. Delta, indirect, and partitioned
lists, Freshest CRL references, critical CRL or entry extensions, and
``remove_from_crl`` entries are unsupported.

Use ``x509_crl_issue/7`` with the CA certificate, matching private seed,
an increasing non-negative DER CRL number, two DER update times within
the CA validity period, and the complete list of revoked certificates. A
malformed CRL number, update time, or
``revoked(Serial, Date, Extensions)`` entry raises an error. The issuer
checks CRL reasons and invalidity dates across all entries before
applying policy. Issuance fails if two entries identify the same
certificate or an entry has a revocation date after the update time. The
predicate adds the issuer key identifier and CRL number. The following
example assumes that exactly one certificate is revoked.

::

   issue_crl(CA, Seed, Number, Start, End, Serial, Date, PEM) :-
       x509::encode_extension(crl_reason(key_compromise), false, Reason),
       Entries = [revoked(Serial, Date, [Reason])],
       crypto::x509_crl_issue(CA, Seed, Number, Start, End, Entries, CRL),
       x509::write_crl(atom(PEM), CRL).

The issuer must maintain the revocation records and sequence numbers.
Use ``[]`` only when there are no revoked certificates to list. For
lower-level operations,
``x509_crl_sign(TBS, Algorithm, PrivateKey, CRL)`` signs a complete
``tbs_crl/7`` term. ``x509_crl_verify_signature(CRL, CA)`` and
``x509_crl_verify_signature(CRL, Algorithm, PublicKey)`` check only the
signature.

.. _x509-peer-identity-verification:

X.509 peer identity verification
--------------------------------

Use ``crypto::x509_verify_identity(Certificate, Identity)`` to check
whether a certificate's Subject Alternative Name extension lists the
expected peer. Configure the expected identity independently of the
certificate. This check alone establishes no trust in the certificate.
To check the identity and the certification path together, pass
``identity(Identity)`` to ``x509_validate_path/4``.

The matcher uses a restricted set of the comparison rules in `RFC 9525,
section 6 <https://www.rfc-editor.org/rfc/rfc9525.html#section-6>`__.

- ``dns_name(Name)`` matches the entire DNS name, ignoring ASCII case.
  Supply an atom without a trailing dot. Use ASCII A-labels for
  internationalized names. Each label contains 1 to 63 letters, digits,
  or hyphens and starts and ends with a letter or digit. The full name
  must contain at least one letter and at most 253 characters.
- ``ip_address(Address)`` accepts an IPv4 or IPv6 atom such as
  ``ip_address('192.0.2.1')`` or ``ip_address('2001:db8::1')``. Supply
  the address alone, without brackets, port, prefix length, or zone
  identifier. Matching compares the address bytes, so compressed and
  expanded IPv6 spellings match. An IPv4-mapped IPv6 address remains
  distinct from an IPv4 address. A DNS entry containing a textual IP
  address cannot satisfy this check.

The matcher never expands wildcards or falls back to the subject common
name. It fails if the certificate or the extension is malformed, the
extension is missing, or no entry matches.

For example, check the leaf in the supplied test path from the library
directory.

::

   | ?- x509::read_certificates(file('test_files/path.pem'), [Leaf| _]),
        crypto::x509_verify_identity(Leaf, dns_name('Example.ORG')).

.. _x509-certificate-path-building:

X.509 certificate path building
-------------------------------

Use
``crypto::x509_build_path(Leaf, Candidates, TrustAnchors, Time, Path)``
when you know the end-entity certificate and have an unordered
collection of possible issuers. The six-argument form takes ``Options``
last and supports the same identity, usage, purpose, and revocation
checks as
```x509_validate_path/4`` <#x509-certificate-path-validation>`__.

Supply ``Leaf`` separately. ``Candidates`` may include unrelated
certificates, duplicates, and alternative issuers. Only the locally
configured ``TrustAnchors`` can establish trust. **A root certificate
supplied by the peer remains untrusted unless you independently trust
it.**

The builder returns one validated ``Path`` with the leaf first, followed
by the selected intermediates in issuer order. It omits the trust
anchor. If an anchor issued the leaf directly, the result is ``[Leaf]``
and ``Candidates`` can be empty. The call fails if no path meets all the
requirements. Without options, the builder skips peer identity and
revocation checks and requires no specific key usage or purpose.

For example, build a server path from the supplied test certificates at
a fixed instant. The test file lists the leaf first.

::

   | ?- x509::read_certificates(file('test_files/path.pem'), [Leaf| Candidates]),
        x509::read_certificate(file('test_files/root.pem'), Root),
        Options = [identity(dns_name('example.org')), key_usage(digital_signature),
                   extended_key_usage(server_auth)],
        crypto::x509_build_path(Leaf, Candidates, [Root], generalized_time('20270101000000Z'), Path, Options).

At each step the builder tries the trust anchors first, then explores
candidate issuers depth first in input order. If a branch fails, the
search continues with the next issuer. An issuer name and serial number
pair can occur only once on a branch. The first valid path wins, so
changing candidate order can change the result. The builder makes no
guarantee that the path is the shortest.

The search is offline. Limit the size of untrusted candidate lists, as
many alternative issuers can make the search expensive. When the
application requires a specific ordered path, use
``x509_validate_path/3`` or ``x509_validate_path/4`` to check that exact
sequence.

.. _x509-certificate-path-validation:

X.509 certificate path validation
---------------------------------

The ``crypto_x509_validation`` category checks a supplied path from an
end-entity certificate to a separately trusted CA. It implements a
restricted, offline profile of `RFC 5280, section
6 <https://www.rfc-editor.org/rfc/rfc5280.html#section-6>`__ on backends
with unbounded integers.

Use ``crypto::x509_validate_path(Path, TrustAnchors, Time)`` for the
path checks below. Use
``crypto::x509_validate_path(Path, TrustAnchors, Time, Options)`` to
also check the expected peer identity, key usage, application purpose,
or revocation status.

- ``Path`` is a non-empty list of certificates. Supply the leaf first,
  followed by its intermediates in issuer order. Omit the trust anchor.
- ``TrustAnchors`` is a list of locally trusted CA certificates. At
  least one must validate the final link. **Never derive this list from
  a peer-supplied bundle.**
- ``Time`` is an explicit UTC instant expressed as ``utc_time(Text)`` or
  ``generalized_time(Text)`` with whole seconds. Supply an atom or a
  list of character codes, for example ``utc_time('270101000000Z')``.
  Use a trusted clock for live connections. Both validity endpoints are
  inclusive.

For example, from the library directory, validate the supplied test path
at a fixed instant and extract the leaf public key.

::

   | ?- x509::read_certificates(file('test_files/path.pem'), Path),
        x509::read_certificate(file('test_files/root.pem'), Root),
        Options = [identity(dns_name('example.org')), key_usage(digital_signature),
                   extended_key_usage(server_auth)],
        crypto::x509_validate_path(Path, [Root], generalized_time('20270101000000Z'), Options),
        Path = [Leaf| _],
        crypto::x509_public_key(Leaf, ed25519, PublicKey).

Each option can occur once. The empty options list is equivalent to the
three-argument call.

- ``identity(Identity)`` requires a matching Subject Alternative Name in
  the leaf certificate using the `peer identity
  rules <#x509-peer-identity-verification>`__. Names in intermediates or
  trust anchors cannot satisfy this requirement. Omitting this option
  skips peer identity verification.
- ``key_usage(Usage)`` requires an explicit leaf Key Usage extension
  asserting the requested flag. Supported flags are
  ``digital_signature``, ``non_repudiation``, ``crl_sign``,
  ``key_encipherment``, ``key_agreement``, ``encipher_only``, and
  ``decipher_only``. Signature keys, key agreement keys, and
  encapsulation keys must have compatible flags. This profile uses
  ``key_encipherment`` for ML-KEM-768 and X-Wing.
- ``extended_key_usage(Purpose)`` requires an explicit leaf Extended Key
  Usage extension permitting ``server_auth``, ``client_auth``,
  ``code_signing``, ``email_protection``, ``time_stamping``, or
  ``ocsp_signing``. Each issuer with this extension must also permit
  that purpose. The wildcard ``any_extended_key_usage`` in a certificate
  permits any of the six. The purpose must be compatible with the target
  key and requested usage. A critical, restricted Extended Key Usage
  requires a purpose.
- ``crls(CRLs)`` enables offline revocation checking. Supply CRL terms
  for the leaf and all intermediates. Each certificate needs coverage
  from its direct issuer. The trust anchor itself is exempt. Missing
  coverage, including ``crls([])``, causes failure. When current
  verified lists overlap, the highest CRL number takes precedence. A
  revocation in any list with that number causes failure.

For a leaf issued by an intermediate CA, combine the two CRLs with the
usual usage checks.

::

   Options = [crls([IntermediateCRL,RootCRL]), key_usage(digital_signature),
              extended_key_usage(server_auth)],
   crypto::x509_validate_path([Leaf,Intermediate], [Root], Time, Options).

The caller supplies fresh lists and retains the latest accepted numbers
across calls to prevent rollback. Omitting ``crls/1`` leaves revocation
checking disabled.

The validator checks each signature using the issuer's public key and
compares distinguished names by exact DER encoding. It checks matching
authority and subject key identifiers when both are present. A supplied
authority issuer and serial number pair must identify the issuer
certificate. Repeated issuer name and serial number pairs are rejected.

The leaf must be an end entity. Every issuer must have critical Basic
Constraints with the CA flag set and, when Key Usage is present, the
``key_cert_sign`` flag. Path length limits count non-self-issued
intermediate CAs below each issuer. The validator also applies validity,
CA, usage, and path length checks to the selected trust anchor. Its
trust comes from local configuration and its own signature is not
checked.

Malformed supported extensions and unsupported critical extensions cause
failure. Name Constraints, Policy Mappings, Policy Constraints, and
Inhibit Any Policy are rejected even when noncritical. Path building and
validation both use these checks. Neither fetches certificates or CRLs
or processes certificate policies. Applications must check any required
policy information separately. A successful call without usage options
makes no assertion about the intended application purpose.

Digital signature protocol
--------------------------

The ``crypto`` library loads ``signature_protocol`` on all backends.
Objects implementing it use byte lists for keys, messages, and detached
signatures.

- ``keypair(PrivateKey, PublicKey)`` generates a fresh key pair.
- ``public_key(PrivateKey, PublicKey)`` derives the public verification
  key.
- ``sign(PrivateKey, Message, Signature)`` signs the message.
- ``verify(PublicKey, Message, Signature)`` succeeds for a valid
  signature and fails for invalid signatures or malformed inputs.

The predicates ``private_key_size/1``, ``public_key_size/1``, and
``signature_size/1`` return sizes in bytes. The private key size refers
to the representation returned by ``keypair/2``.

On backends with unbounded integers, the following objects implement
``signature_protocol`` using the corresponding ``crypto`` predicates.
For each scheme, the two interfaces accept the same keys and signatures.
The following sizes are in bytes.

=================== =========== ========== =========
Object              Private key Public key Signature
=================== =========== ========== =========
``ed25519``         32          32         64
``mldsa65``         32          1952       3309
``mldsa65_ed25519`` 64          1984       3373
=================== =========== ========== =========

This example works with any of the three objects.

::

   | ?- Scheme = ed25519,
        Scheme::keypair(Seed, PublicKey),
        Scheme::sign(Seed, [72,105], Signature),
        Scheme::verify(PublicKey, [72,105], Signature).
   yes

Ed25519 signing is not constant-time. The ``ed25519::keypair/2``
predicate delegates to ``crypto::ed25519_keypair/2``, which uses
``random_bytes/2`` with its compatibility fallback. To require secure
randomness, obtain a 32-byte seed with ``secure_random::bytes/2`` and
derive the public key with ``ed25519::public_key/2``.

ML-DSA-65 signatures
--------------------

The ``mldsa65`` object provides pure ML-DSA-65 as specified in `FIPS
204 <https://csrc.nist.gov/pubs/fips/204/final>`__. It signs the message
bytes directly. HashML-DSA is outside the scope of this interface. The
private key is the 32-byte key generation seed. Keep it secret. The
implementation expands it internally for public key derivation and
signing. The API does not accept a 4032-byte expanded private key. The
public key and signature use the raw FIPS 204 encodings.

``sign/3`` uses hedged signing with an empty context. Both ``keypair/2``
and hedged signing require 32 secure random bytes per call. Public key
derivation and verification require no random source.

``sign/4`` and ``verify/4`` take a final options list. The corresponding
predicates on ``crypto`` are ``mldsa65_sign/4`` and
``mldsa65_verify/4``.

- ``context(Bytes)`` supplies an application context of up to 255 bytes.
  The default is ``[]``. Verification requires the same context used for
  signing. The signature does not carry the context.
- ``deterministic(true)`` selects deterministic signing without fresh
  randomness. The default is ``deterministic(false)``. Only signing
  accepts this option. Both signing modes use the same verifier.

For example, sign and verify a message with the ASCII context ``demo``.

::

   | ?- mldsa65::keypair(Seed, PublicKey),
        Options = [context([100,101,109,111])],
        mldsa65::sign(Seed, [72,105], Signature, Options),
        mldsa65::verify(PublicKey, [72,105], Signature, Options).
   yes

Verification fails for an incorrect message, context, public key, or
signature, including malformed signature encodings. Invalid options,
repeated options, and contexts exceeding 255 bytes raise errors.

This portable implementation is not constant-time. Logtalk cannot
guarantee erasure of secret data.

Composite ML-DSA-65 and Ed25519 signatures
------------------------------------------

The ``mldsa65_ed25519`` object implements the `RFC
10073 <https://www.rfc-editor.org/rfc/rfc10073.html>`__ algorithm
``id-MLDSA65-Ed25519-SHA512`` (OID ``1.3.6.1.5.5.7.6.48``). Verification
succeeds only when **both** component signatures verify. The object uses
the raw byte encodings in section 4 of the RFC. Use
``crypto::public_key_der/3`` and ``crypto::private_key_der/3`` with
``mldsa65_ed25519`` to convert the keys to and from DER.

- The 64-byte private key contains a 32-byte ML-DSA seed followed by a
  32-byte Ed25519 seed.
- The 1984-byte public key contains the 1952-byte ML-DSA public key
  followed by the 32-byte Ed25519 public key.
- The 3373-byte signature contains the 3309-byte ML-DSA signature
  followed by the 64-byte Ed25519 signature.

Generate a fresh composite key pair using ``keypair/2``. Keep both seeds
secret. Reserve both component keys exclusively for this composite key.
`RFC 10073 section
9.3 <https://www.rfc-editor.org/rfc/rfc10073.html#section-9.3>`__
prohibits reusing them independently or in other composite keys. The
library cannot determine how an imported key was previously used.

Pass the original message bytes to ``sign/3`` and ``verify/3``. Both
algorithms sign the same message representative, which contains the RFC
prefix, the algorithm label, a one-byte context length, the application
context, and SHA-512 of the message. The underlying pure ML-DSA
operation always uses the algorithm label as its own context.

``sign/4`` and ``verify/4`` accept ``context(Bytes)`` with up to 255
bytes. The default is the empty context. Supply the same context to both
calls. The example signs the message ``Hi`` with the application context
``demo``.

::

   | ?- mldsa65_ed25519::keypair(PrivateKey, PublicKey),
        Options = [context([100,101,109,111])],
        mldsa65_ed25519::sign(PrivateKey, [72,105], Signature, Options),
        mldsa65_ed25519::verify(PublicKey, [72,105], Signature, Options).
   yes

Key generation requires 64 secure random bytes. Signing uses hedged
ML-DSA by default and requires 32 fresh bytes. Only ``sign/4`` accepts
``deterministic(true)``, which selects deterministic ML-DSA signing.
Ed25519 signing is always deterministic. The timing and key erasure
limitations of the component implementations still apply.

Versions 1 and 2 of the authenticated channel continue to use Ed25519
for identity authentication.

Authenticated channels
----------------------

Choose the version locally on both peers. The last argument of
``authenticated_channel_initiate/5`` and
``authenticated_channel_accept/6`` selects both the key establishment
and identity signature algorithms.

+---------+----------------------------------------------+-------------------+-------------------+
| Version | Options                                      | Key establishment | Identity          |
|         |                                              |                   | signatures        |
+=========+==============================================+===================+===================+
| 1       | ``[]``                                       | X25519            | Ed25519           |
+---------+----------------------------------------------+-------------------+-------------------+
| 2       | ``[kem(xwing)]``                             | X-Wing            | Ed25519           |
+---------+----------------------------------------------+-------------------+-------------------+
| 3       | ``[kem(xwing), signature(mldsa65_ed25519)]`` | X-Wing            | ML-DSA-65 and     |
|         |                                              |                   | Ed25519           |
+---------+----------------------------------------------+-------------------+-------------------+

The table describes authentication with pinned public keys. For mutual
certificate authentication, use the two dedicated version 3 predicates
described below. The original arities select version 1. There is no
negotiation or automatic fallback. The version 3 options may appear in
either order. The library rejects unsupported combinations and duplicate
options. All versions require ground offers and responses. All versions
use ``authenticated_channel_finalize/3``,
``authenticated_channel_encrypt/5`` and
``authenticated_channel_decrypt/5``. Use the `binary frame
format <#binary-channel-messages>`__ to transport offers, responses, and
encrypted records.

Version 1 of the authenticated channel uses Ed25519 identity signatures,
ephemeral X25519 key agreement, HKDF-SHA-256, and XChaCha20-Poly1305.
The initiator calls ``authenticated_channel_initiate/4`` with its
identity seed and the responder Ed25519 public key obtained through a
trusted out-of-band mechanism. The responder calls
``authenticated_channel_accept/5`` with its identity seed, the pinned
initiator identity public key, and the offer. The initiator completes
the handshake using ``authenticated_channel_finalize/3``. Both
signatures bind the protocol version, roles, both identity keys, and the
ephemeral keys; the responder signature also binds the initiator offer
signature.

The handshake derives independent initiator-to-responder and
responder-to-initiator chain keys and nonce prefixes. The
``authenticated_channel_encrypt/5`` and
``authenticated_channel_decrypt/5`` predicates are pure state
transitions: every successful call returns a replacement channel state.
Messages use strict 64-bit counters and must be received in order. Their
XChaCha20-Poly1305 associated data binds the protocol version,
direction, transcript hash, counter, and caller-provided associated
data. Replay, out-of-order delivery, modified associated data, and
modified ciphertext therefore fail without advancing the state.

Each message derives a one-use message key and replacement directional
chain key. This symmetric ratchet protects already processed messages if
only the current state is later compromised, provided applications
discard all prior immutable state terms. Logtalk cannot guarantee that
discarded key material is immediately overwritten in memory. This
construction is not a Double Ratchet: compromise of the current state is
not healed without a new authenticated ephemeral handshake, and
out-of-order message delivery is not supported.

The version 1 handshake retains the original behavior of the Ed25519 and
X25519 key-pair predicates. Both use ``random_bytes/2``, including its
non-cryptographic fallback. This also applies to the ephemeral X25519
keys generated during the handshake. Use version 2 or 3 when the
handshake must stop if secure randomness is unavailable.

Version 2 handshake
-------------------

To select version 2, pass ``[kem(xwing)]`` on both peers. Generating the
ephemeral key pair and encapsulating both require secure randomness.

Version 2 uses ephemeral X-Wing keys and retains Ed25519 authentication.
Each peer needs a securely generated identity seed and a trusted copy of
the other peer's identity public key. Identity authentication remains
classical. This is a Logtalk-specific protocol without an independent
security review.

1. The initiator generates a fresh X-Wing key pair. It sends its
   identity, the public encapsulation key and an Ed25519 signature. It
   keeps the private seed and signed offer in a single-use pending
   state.
2. The responder verifies the identity and signature before
   encapsulating. The signed response carries the responder identity,
   the KEM ciphertext and a responder confirmation tag. The responder
   can only receive until it verifies the initiator's first message.
3. ``authenticated_channel_finalize/3`` checks the pinned responder
   identity and signature, decapsulates, and verifies the responder tag
   before returning an initiator channel. A replacement secret from
   implicit rejection cannot complete the handshake with the original
   tag.
4. The first initiator message includes a separate initiator
   confirmation tag. The responder verifies both this tag and the
   authenticated ciphertext before returning plaintext and a state that
   permits sending. The initiator can send an empty plaintext if the
   responder has the first application payload. This consumes counter
   zero.

The responder must receive key confirmation before sending. In versions
2 and 3, the confirmation field of an encrypted record is either empty
or a list of 32 bytes. Other lengths raise an error. A well-formed field
that does not match the channel state causes decryption to fail. Invalid
signatures and identity mismatches also cause failure. Malformed terms
and version or suite mismatches raise errors.

Keep pending and channel states private. Use each pending state for one
handshake only. After each successful operation discard the previous
state. Reusing an old state can repeat keys and nonces.

Version 2 byte encoding
~~~~~~~~~~~~~~~~~~~~~~~

The following specifies the bytes covered by the signatures and MACs.
``||`` denotes concatenation, and each number in brackets denotes one
byte. ``L`` is the ASCII string
``logtalk-crypto-authenticated-channel-v2-xwing``. ``I`` and ``R`` are
the 32-byte initiator and responder identity public keys. ``P`` is the
1216-byte X-Wing public key and ``C`` the 1120-byte ciphertext.

- The initiator signs ``L || [0] || I || R || P`` to produce ``SI``.
- The responder signs ``L || [1] || I || R || P || C || SI`` to produce
  ``SR``.
- The transcript hash ``T`` is
  ``SHA-256(L || [2] || I || R || P || C || SI || SR)``.

Both HKDF-SHA-256 invocations use the KEM secret as input key material
and ``T`` as salt. With info ``L || [3]``, the 96 output bytes supply
two 32-byte chain keys followed by two 16-byte nonce prefixes, each pair
in initiator-to-responder then responder-to-initiator order. With info
``L || [6]``, the 64 output bytes supply separate 32-byte confirmation
keys ``KR`` then ``KI``. The responder tag is
``HMAC-SHA-256(KR, L || [7] || T)``. The initiator tag is
``HMAC-SHA-256(KI, L || [8] || T || ResponderTag)``. Only the initiator
tag is retained until the first message.

Each direction starts with counter zero. Let ``D`` be 0 for initiator to
responder and 1 for responder to initiator, and ``N`` the eight-byte
little-endian counter. For each message HKDF-SHA-256 takes the current
directional chain key, salt ``T`` and info ``L || [4, D] || N``. Its
first 32 bytes are the message key and its last 32 bytes replace the
chain key. XChaCha20-Poly1305 uses the directional nonce prefix followed
by ``N`` and associated data ``L || [5, D] || T || N || AAD``. The first
initiator message carries the confirmation tag separately from the
ciphertext and its authentication tag. All subsequent messages use an
empty confirmation field.

Version 3 handshake
-------------------

To use pinned keys with hybrid key establishment and composite
authentication, pass ``[kem(xwing), signature(mldsa65_ed25519)]`` on
both peers. Generate fresh identity keys with
``mldsa65_ed25519::keypair/2``. Provision each peer with the complete
1984-byte public key of the other peer through a trusted mechanism.
Never reuse an Ed25519 key from an earlier channel version as a
component of a composite identity.

Version 3 follows the version 2 message flow and key schedule with the
following changes.

- The ASCII label ``L`` is
  ``logtalk-crypto-authenticated-channel-v3-xwing-mldsa65_ed25519``. It
  binds the version and both algorithms to the signed bytes, transcript
  hash, key derivation, confirmation tags and record associated data.
- ``I`` and ``R`` are the full composite public keys. Each peer signs
  with its 64-byte composite private key. The 3373-byte signatures
  ``SI`` and ``SR`` use the RFC 10073 construction with an empty
  application context and hedged ML-DSA signing. The entire signatures
  enter the transcript.
- The offer, response and encrypted messages carry the version number
  ``3``, KEM identifier ``xwing`` and signature identifier
  ``mldsa65_ed25519``. Each receiver checks all three against the local
  selection before using any peer-supplied key or signature.

The responder checks the pinned identity and both offer signature
components before encapsulating. The initiator checks the pinned
responder and both response signature components before decapsulating.
The initiator also verifies the responder confirmation tag. The
responder must authenticate the first initiator message and its
confirmation tag before sending. This message may carry an empty
plaintext.

Key generation, encapsulation and signing require secure randomness.
Keep the pending state and channel states private and discard each
superseded state. Version 3 is a Logtalk-specific construction without
independent security review. The underlying portable implementations do
not guarantee constant-time execution or key erasure.

.. _version-3-with-mutual-x509-authentication:

Version 3 with mutual X.509 authentication
------------------------------------------

Use ``authenticated_channel_initiate_x509/6`` and
``authenticated_channel_accept_x509/6`` to authenticate both peers with
certificates. These predicates select X-Wing and composite ML-DSA-65
with Ed25519. The pinned-key predicates keep their original message
formats. The two authentication modes cannot be mixed in one handshake.

Each peer needs a 64-byte composite private key and its matching leaf
certificate. The peers must have distinct public keys. Both leaves must
explicitly allow ``digital_signature`` and include the appropriate
Extended Key Usage. The initiator needs ``client_auth`` and the
responder needs ``server_auth``. A wildcard purpose alone is
insufficient.

Each side supplies its own policy for authenticating the other peer. Use
``peer(Name, TrustAnchors, Time, crls(CRLs))`` to require offline
revocation checks. The original ``peer(Name, TrustAnchors, Time)`` form
skips revocation checks.

- ``Name`` is the expected peer identity, configured independently of
  the received certificate. Both peers check the identity during path
  validation. Use ``dns_name(NameAtom)`` or ``ip_address(AddressAtom)``
  as described under `X.509 peer identity
  verification <#x509-peer-identity-verification>`__.
- ``TrustAnchors`` is the local list of trusted CA certificates. Each
  peer validates the other peer's path using the restricted profile
  described above. Configure the anchors for this application. The
  security of the identity binding also depends on the issuer algorithms
  and issuance policy. A classical CA signature can authenticate a
  composite key.
- ``Time`` is a trusted UTC instant for this handshake, supplied as a
  ``utc_time(Text)`` or ``generalized_time(Text)`` term. The text can be
  an atom or a list of character codes. The same instant is used for
  certificate validity and CRL freshness.
- ``CRLs`` is a local list of parsed `certificate revocation
  lists <#certificate-revocation-lists>`__. Supply a current, complete,
  direct CRL for the peer's leaf and each intermediate, signed by the
  respective issuer. For a path with one intermediate, supply the
  intermediate's CRL for the leaf and the root's CRL for the
  intermediate. The trust anchor itself is exempt.

The initiator checks the server path before signing the offer. The
responder checks the client path before encapsulating. Both use the
```crls/1`` option of
``x509_validate_path/4`` <#x509-certificate-path-validation>`__
alongside the required key usage and purpose. A revoked certificate or
missing verified coverage fails the handshake. In particular,
``crls([])`` always fails. Overlapping lists follow the same
highest-number rule as path validation.

CRLs stay local and do not change the handshake messages or signed
inputs. Each application must refresh its lists, guard against rollback,
and decide when to reauthenticate established channels. Record
processing does not repeat the handshake checks.

The initiator needs the responder path before signing the offer because
the signature covers both identities. Obtain it from a directory, a
previous exchange, or a preliminary transport message. Both paths are
lists of parsed certificates, leaf first, with the trust anchor omitted.
The offer carries the initiator path. The responder supplies the same
leaf certificate that the initiator validated.

For example, the following clauses enable revocation checks on both
sides. Each application supplies its own private key, local trust
anchors, time, and CRLs for the other peer's path.

::

   start(ClientKey, ClientPath, ServerPath, Roots, Time, ServerCRLs, Offer, Pending) :-
       Server = peer(dns_name('api.example.org'), Roots, Time, crls(ServerCRLs)),
       crypto::authenticated_channel_initiate_x509(
           ClientKey, ClientPath, ServerPath, Server, Offer, Pending
       ).

   respond(ServerKey, ServerLeaf, Roots, Time, ClientCRLs, Offer, Response, Channel) :-
       Client = peer(ip_address('192.0.2.1'), Roots, Time, crls(ClientCRLs)),
       crypto::authenticated_channel_accept_x509(
           ServerKey, ServerLeaf, Client, Offer, Response, Channel
       ).

The initiator calls ``crypto::authenticated_channel_finalize/3`` once
with the pending state and response to obtain its channel. The existing
encryption and decryption predicates handle records. The responder must
receive and authenticate the first initiator record before sending. Keep
pending states and private keys local. Certificate paths are public.
Limit untrusted message sizes and certificate counts at the transport
boundary before decoding.

Certificate handshake encoding
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The offer and response have the following forms. ``Path`` is a list of
complete DER byte lists. The responder obtains ``I`` from the validated
leaf. The other fields use the version 3 representations.

::

   authenticated_channel_offer(3, xwing, mldsa65_ed25519, x509, Path, P, SI)
   authenticated_channel_response(3, xwing, mldsa65_ed25519, x509, R, C, SR, Tag)

For signatures, the transcript hash, key derivation, and confirmation
tags, replace the version 3 label ``L`` with
``L || ASCII("-x509") || SHA-256(DER(InitiatorLeaf)) || SHA-256(DER(ResponderLeaf))``.
The hashes cover the complete signed certificates in role order.
Substituting another certificate with the same public key changes the
signed bytes. The record format and record label remain unchanged. This
Logtalk-specific handshake has not undergone independent security
review.

Binary channel messages
-----------------------

The ``authenticated_channel_binary`` category adds a
transport-independent binary format for all three channel versions,
including version 3 with X.509 authentication. The codec handles only
public offers, responses, and encrypted records. Keep private keys,
pending states, channel states, trust anchors, and CRLs local. The
application supplies the same associated data separately at each end.

Use ``authenticated_channel_encode(Message, Bytes)`` before sending a
message and ``authenticated_channel_decode(Bytes, Message)`` after
receiving one complete frame. Both predicates fail for unsupported or
malformed messages. The two-argument decoder also rejects trailing
bytes.

::

   send_record(Channel0, AAD, Plaintext, Bytes, Channel) :-
       crypto::authenticated_channel_encrypt(Channel0, AAD, Plaintext, Message, Channel),
       crypto::authenticated_channel_encode(Message, Bytes).

   receive_record(Channel0, AAD, Bytes, Plaintext, Channel) :-
       crypto::authenticated_channel_decode(Bytes, Message),
       crypto::authenticated_channel_decrypt(Channel0, AAD, Message, Plaintext, Channel).

**Decoding checks structure only.** Pass the decoded term to the
appropriate accept, finalize, or decrypt predicate. Select the expected
version and authentication mode locally. The framing bytes are outside
the signed inputs and associated data described above.

For a byte stream, read exactly eight bytes and call
``authenticated_channel_frame_size(Header, Size)``. The result includes
the header. Check this untrusted size against an application limit
before reading the remaining ``Size - 8`` bytes. For a buffer containing
several frames, ``authenticated_channel_decode(Bytes, Message, Rest)``
consumes the first frame and returns the unconsumed bytes. It fails for
an incomplete or malformed first frame.

Wire format
~~~~~~~~~~~

The eight-byte header starts with ASCII ``LC`` (bytes 76 and 67),
followed by one byte each for the channel version and message kind, then
a four-byte unsigned **big-endian** payload length excluding the header.
The version fixes the algorithm suite. The table lists payload fields in
wire order. Numbers in parentheses are byte counts.

+---------+-----------------------------+-----------------------------+
| Version | Kind                        | Payload                     |
+=========+=============================+=============================+
| 1       | 1 offer, 2 response         | Ed25519 identity (32),      |
|         |                             | ephemeral X25519 public key |
|         |                             | (32), signature (64)        |
+---------+-----------------------------+-----------------------------+
| 2       | 1 offer                     | Ed25519 identity (32),      |
|         |                             | X-Wing public key (1216),   |
|         |                             | signature (64)              |
+---------+-----------------------------+-----------------------------+
| 2       | 2 response                  | Ed25519 identity (32),      |
|         |                             | X-Wing ciphertext (1120),   |
|         |                             | signature (64),             |
|         |                             | confirmation (32)           |
+---------+-----------------------------+-----------------------------+
| 3       | 1 pinned offer              | Composite identity (1984),  |
|         |                             | X-Wing public key (1216),   |
|         |                             | signature (3373)            |
+---------+-----------------------------+-----------------------------+
| 3       | 4 certificate offer         | Certificate path, X-Wing    |
|         |                             | public key (1216),          |
|         |                             | signature (3373)            |
+---------+-----------------------------+-----------------------------+
| 3       | 2 pinned response, 5        | Composite identity (1984),  |
|         | certificate response        | X-Wing ciphertext (1120),   |
|         |                             | signature (3373),           |
|         |                             | confirmation (32)           |
+---------+-----------------------------+-----------------------------+
| 1       | 3 record                    | Counter (8), ciphertext and |
|         |                             | authentication tag          |
+---------+-----------------------------+-----------------------------+
| 2, 3    | 3 record                    | Counter (8), confirmation   |
|         |                             | length (1), confirmation,   |
|         |                             | ciphertext and              |
|         |                             | authentication tag          |
+---------+-----------------------------+-----------------------------+

The certificate path starts with a one-byte count from 1 to 255. Each
certificate is a four-byte unsigned big-endian length followed by
exactly that many DER bytes. Certificates are in leaf-first order. The
decoder checks each certificate's syntax. Trust and peer identity checks
remain part of the handshake.

Record counters are unsigned **little-endian** integers, matching the
nonce encoding. The all-ones value is reserved for counter exhaustion.
The first initiator record in versions 2 and 3 has counter zero and a
32-byte confirmation. All other records in these versions have a zero
confirmation length. The remaining bytes contain the ciphertext followed
by the 16-byte Poly1305 tag. Empty plaintext is allowed.

Key encapsulation protocol
--------------------------

The ``kem_protocol`` protocol defines a common interface for key
encapsulation mechanisms (KEMs). The ``crypto`` library loads the
protocol on all backends. An object implementing the protocol supplies
four operations.

- ``keypair(PrivateKey, PublicKey)`` generates a fresh key pair.
- ``public_key(PrivateKey, PublicKey)`` derives the corresponding public
  key.
- ``encapsulate(PublicKey, Ciphertext, SharedSecret)`` creates a
  ciphertext for the recipient and a shared secret for the sender.
- ``decapsulate(PrivateKey, Ciphertext, SharedSecret)`` recovers the
  shared secret for the recipient.

All four values are byte lists. The predicates ``private_key_size/1``,
``public_key_size/1``, ``ciphertext_size/1``, and
``shared_secret_size/1`` report their lengths in bytes. For a mechanism
that returns a private seed, ``private_key_size/1`` reports the seed
length.

Each mechanism specifies how it rejects invalid inputs. A mechanism with
implicit rejection can return a replacement secret for an invalid
ciphertext. Applications must confirm key agreement separately.

On backends with unbounded integers, the objects ``mlkem768`` and
``xwing`` implement ``kem_protocol``. Each object delegates the four
operations to the corresponding predicates of ``crypto``. For example,
``mlkem768::keypair/2`` and ``crypto::mlkem768_keypair/2`` use the same
implementation.

============ ============ ========== ========== =============
Object       Private seed Public key Ciphertext Shared secret
============ ============ ========== ========== =============
``mlkem768`` 64           1184       1088       32
``xwing``    32           1216       1120       32
============ ============ ========== ========== =============

This example works with either object. In a real exchange, the recipient
keeps the private key secret and the sender obtains an authenticated
copy of the public key.

::

   | ?- KEM = mlkem768,
        KEM::keypair(PrivateKey, PublicKey),
        KEM::encapsulate(PublicKey, Ciphertext, SenderSecret),
        KEM::decapsulate(PrivateKey, Ciphertext, RecipientSecret),
        crypto::secure_compare(SenderSecret, RecipientSecret).
   yes

Both mechanisms require secure random bytes for key generation and
encapsulation. Public-key derivation and decapsulation require no random
source.

The portable Logtalk implementations cannot guarantee constant-time
execution or erasure of intermediate secrets. Applications requiring
these protections should use a suitable audited native implementation.

ML-KEM-768
----------

The ``mlkem768`` object implements `ML-KEM-768 (FIPS
203) <https://csrc.nist.gov/pubs/fips/203/final>`__. The private key is
a 64-byte seed consisting of the 32-byte value ``d`` followed by the
32-byte value ``z``. Keep both halves secret. The predicates
``mlkem768_public_key/2`` and ``mlkem768_decapsulate/3`` reconstruct the
key material from this seed. The 2400-byte expanded decapsulation key is
outside the public API.

Encapsulation rejects public keys containing a non-canonical
coefficient. Decapsulation checks the ciphertext length and byte values.
If a correctly encoded ciphertext fails the internal re-encryption
check, implicit rejection returns a replacement secret without signaling
the result of that check.

X-Wing hybrid key encapsulation
-------------------------------

X-Wing combines
`ML-KEM-768 <https://csrc.nist.gov/pubs/fips/203/final>`__ and X25519 to
establish a shared secret. This implementation follows
`draft-connolly-cfrg-xwing-kem-11 <https://datatracker.ietf.org/doc/html/draft-connolly-cfrg-xwing-kem-11>`__.
The specification is an Internet-Draft and may change. Versions 2 and 3
of the authenticated channel use X-Wing for ephemeral key establishment.

The ``crypto_mlkem768`` and ``crypto_xwing`` categories complement
``crypto``. They share private ML-KEM-768 operations for deterministic
key expansion, encapsulation, and decapsulation.

All inputs and outputs are byte lists. The recipient generates a key
pair with ``xwing_keypair(PrivateKey, PublicKey)`` and keeps the 32-byte
private seed secret. The recipient can reconstruct the 1216-byte public
key from the seed using ``xwing_public_key/2``. The sender obtains an
authenticated copy of that public key and calls ``xwing_encapsulate/3``.
Only the 1120-byte ciphertext needs to travel back to the recipient. The
recipient uses ``xwing_decapsulate/3`` to recover the same 32-byte
shared secret.

::

   | ?- crypto::xwing_keypair(PrivateKey, PublicKey),
        crypto::xwing_encapsulate(PublicKey, Ciphertext, SenderSecret),
        crypto::xwing_decapsulate(PrivateKey, Ciphertext, RecipientSecret),
        crypto::secure_compare(SenderSecret, RecipientSecret).
   yes

Encapsulation rejects non-canonical ML-KEM public keys. Both operations
fail if X25519 produces an all-zero result. ML-KEM uses implicit
rejection. If the ML-KEM part of a correctly sized ciphertext fails its
internal check, decapsulation returns a replacement secret without
signaling that failure. Successful decapsulation alone establishes
neither sender identity nor agreement on the secret. Use a protocol that
authenticates the exchange and confirms the derived keys.

Examples
--------

Generate sixteen random bytes:

::

   | ?- crypto::random_bytes(16, Bytes).
   Bytes = [42,17,203,91,16,88,121,4,238,75,63,142,7,210,119,55]
   yes

Convert bytes to a hexadecimal atom:

::

   | ?- crypto::hex_bytes(Hex, [80,26,206]).
   Hex = '501ace'
   yes

Derive 32 bytes using HKDF-SHA-256:

::

   | ?- crypto::hkdf(sha256, [1,2,3,4], 32, Bytes, [salt([5,6,7,8]),info([9,10])]).
   Bytes = [...]
   yes

Compute an Apache APR1 checksum:

::

   | ?- crypto::apr1([112,97,115,115,119,111,114,100], [112,111,114,116,97,98,108,101], Checksum).
   Checksum = [107,117,110,70,78,90,57,114,48,81,57,54,51,88,98,115,116,101,79,79,87,46]
   yes

Encrypt and authenticate a short message with XChaCha20-Poly1305, then
decrypt and verify it:

::

   | ?- Key = [0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31],
        Nonce = [0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23],
        crypto::xchacha20_poly1305_encrypt(Key, Nonce, [], [72,105], CiphertextAndTag),
        crypto::xchacha20_poly1305_decrypt(Key, Nonce, [], CiphertextAndTag, Plaintext).
   Plaintext = [72,105]
   yes

Generate an Ed25519 keypair, sign a message, and verify the signature:

::

   | ?- crypto::ed25519_keypair(Seed, PublicKey),
        crypto::ed25519_sign(Seed, [72,105], Signature),
        crypto::ed25519_verify(PublicKey, [72,105], Signature).
   yes

Create an authenticated ephemeral channel between Alice and Bob and send
a message from Alice to Bob. In an application, ``AlicePublicKey`` and
``BobPublicKey`` must be obtained through a trusted identity mechanism:

::

   | ?- crypto::ed25519_keypair(AliceSeed, AlicePublicKey),
        crypto::ed25519_keypair(BobSeed, BobPublicKey),
        crypto::authenticated_channel_initiate(AliceSeed, BobPublicKey, Offer, Pending),
        crypto::authenticated_channel_accept(BobSeed, AlicePublicKey, Offer, Response, BobChannel0),
        crypto::authenticated_channel_finalize(Pending, Response, AliceChannel0),
        crypto::authenticated_channel_encrypt(AliceChannel0, [], [72,105], Message, AliceChannel1),
        crypto::authenticated_channel_decrypt(BobChannel0, [], Message, Plaintext, BobChannel1).
   Plaintext = [72,105]
   yes

The application must retain ``AliceChannel1`` and ``BobChannel1`` for
subsequent messages and discard the corresponding input states.

To require X-Wing on both sides, use the following version 2 exchange.
Here Alice sends an empty message to confirm the key so Bob can send the
first application payload. The identity keys are generated locally for
this example only.

::

   | ?- crypto::ed25519_keypair(AliceSeed, AlicePublicKey),
        crypto::ed25519_keypair(BobSeed, BobPublicKey),
        crypto::authenticated_channel_initiate(AliceSeed, BobPublicKey, Offer, Pending, [kem(xwing)]),
        crypto::authenticated_channel_accept(BobSeed, AlicePublicKey, Offer, Response, BobChannel0, [kem(xwing)]),
        crypto::authenticated_channel_finalize(Pending, Response, AliceChannel0),
        crypto::authenticated_channel_encrypt(AliceChannel0, [], [], First, AliceChannel1),
        crypto::authenticated_channel_decrypt(BobChannel0, [], First, [], BobChannel1),
        crypto::authenticated_channel_encrypt(BobChannel1, [], [72,105], Reply, BobChannel2),
        crypto::authenticated_channel_decrypt(AliceChannel1, [], Reply, Plaintext, AliceChannel2).
   Plaintext = [72,105]
   yes

Only ``Offer``, ``Response``, ``First`` and ``Reply`` cross the channel.
The peers continue with ``AliceChannel2`` and ``BobChannel2``,
respectively.

For version 3, Alice and Bob use composite identities. Here the first
message carries both Alice's confirmation and the application payload.
The example generates both identities locally for demonstration.

::

   | ?- mldsa65_ed25519::keypair(AlicePrivate, AlicePublic),
        mldsa65_ed25519::keypair(BobPrivate, BobPublic),
        Options = [kem(xwing), signature(mldsa65_ed25519)],
        crypto::authenticated_channel_initiate(AlicePrivate, BobPublic, Offer, Pending, Options),
        crypto::authenticated_channel_accept(BobPrivate, AlicePublic, Offer, Response, Bob0, Options),
        crypto::authenticated_channel_finalize(Pending, Response, Alice0),
        crypto::authenticated_channel_encrypt(Alice0, [], [72,105], First, Alice1),
        crypto::authenticated_channel_decrypt(Bob0, [], First, Plaintext, Bob1).
   Plaintext = [72,105]
   yes

Bob can now send using ``Bob1``. Alice continues with ``Alice1``.
