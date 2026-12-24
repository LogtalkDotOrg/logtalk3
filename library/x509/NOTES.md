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


`x509`
======

The `x509` library reads, writes, and inspects X.509 certificates,
certificate revocation lists (CRLs), and PKCS #10 certificate signing
requests. It uses
the `der` library for the certificate structure described in
[RFC 5280, section 4.1](https://www.rfc-editor.org/rfc/rfc5280.html#section-4.1)
and the `pem` library for the `CERTIFICATE` text format described in
[RFC 7468, section 5](https://www.rfc-editor.org/rfc/rfc7468.html#section-5).
It can handle classical, post-quantum, and composite algorithm identifiers
without loading the `crypto` library.

**Parsing a certificate does not establish trust.** The library checks
the encoding and certificate structure. It does not sign certificates,
verify signatures, check the current time or a hostname, or validate a
certification path.


API documentation
-----------------

Open the [../../apis/library_index.html#x509](../../apis/library_index.html#x509)
link in a web browser.


Loading
-------

Load the library using its `loader.lgt` file. The `x509` object imports
the `x509_extensions`, `x509_crl`, and `x509_pkcs10` categories.

	| ?- logtalk_load(x509(loader)).


Testing
-------

Run the tests using the `tester.lgt` file.

	| ?- logtalk_load(x509(tester)).

The tests include Ed25519 and ML-DSA-65 certificates generated with
OpenSSL, byte comparisons for the signed data and public keys, version
and extension rules, malformed encodings, and PEM bundles. The
`extensions.pem` fixture exercises all six typed certificate extensions, including
an authority certificate serial number that exceeds some backends'
integer range. The OpenSSL 4.1.1 requests in `ed25519.csr` and
`mldsa65.csr` exercise the signed bytes, public key, and both populated
and empty attribute sets. The OpenSSL `ed25519.crl` fixture includes
a CRL number, an authority key identifier, and a key compromise entry.


Reading and writing certificates
--------------------------------

Use `parse(Bytes, Certificate)` to decode exactly one DER certificate
from a list of bytes. Use `generate(Certificate, Bytes)` to encode a
ground certificate term with its existing signature. Changing a signed
field requires a new signature. Use `generate_tbs(TBS, Bytes)` to
encode a complete `tbs/10` term before signing. For an existing
certificate, `tbs_certificate(Certificate, Bytes)` returns the same
encoding.

For example, from the library directory, convert the supplied ML-DSA-65
certificate to DER and check that it decodes to the same term.

	| ?- x509::read_certificate(file('test_files/mldsa65.pem'), Certificate),
	     x509::generate(Certificate, Bytes),
	     x509::parse(Bytes, Parsed),
	     Parsed == Certificate.

Use `read_certificate/2` and `write_certificate/2` for one PEM block.
Use `read_certificates/2` and `write_certificates/2` for a non-empty
bundle. All blocks must have the label `CERTIFICATE`. The library
preserves the input order and any duplicates.

	| ?- x509::read_certificates(file('chain.pem'), [Leaf| Rest]),
	     x509::write_certificate(atom(Text), Leaf),
	     x509::write_certificates(file('copy.pem'), [Leaf| Rest]).

PEM sources and sinks are `atom(Atom)`, `chars(Chars)`, `codes(Codes)`,
`file(Path)`, or `stream(Stream)`. The library reads the entire input
into memory and leaves caller-supplied streams open. A file sink
replaces the file contents after all certificates have been encoded.
For an atom, character list, or code list sink, supplying the text
checks that the generated PEM matches it exactly.


Checking individual fields
--------------------------

The `x509` object defines three types for checking ground fields before
assembling a certificate or CRL.

- `x509_serial` accepts a positive DER integer with at most 20 content
  octets, including any leading sign octet.
- `x509_name` accepts a DER distinguished name, including `sequence([])`.
  Whether an empty name is permitted depends on where it is used.
- `x509_extensions` accepts a list of `extension(OID, Critical, Bytes)`
  terms with distinct identifiers. It checks the structure and treats
  each non-empty byte list as opaque. Use `decode_extension/2` to check
  the value of a supported extension.

For example, check a serial number and a list of extensions using the
`type` library.

	| ?- type::valid(x509_serial, integer(42)),
	     x509::encode_extension(key_usage([digital_signature]), true, Usage),
	     type::valid(x509_extensions, [Usage]).


Inspecting a certificate
------------------------

Use `version/2`, `serial_number/2`, `issuer/2`, `subject/2`, and
`validity/3` to inspect the certificate. Distinguished names retain
the sequence of relative distinguished names, including multi-valued
sets of attributes. The validity bounds are inclusive DER time terms.
Use `check_time(Time)` to validate a UTC instant independently of a
certificate or CRL. Supply `utc_time('270101000000Z')` or
`generalized_time('20270101000000Z')` with whole seconds.
`valid_at(Certificate, Time)` raises an error for a malformed instant
and fails for an instant outside the interval. The `crypto` library provides
`x509_validate_path/3` and `x509_validate_path/4` for checking a path
against trusted CA certificates.

Textual names and times accept atoms or character code lists as input.
This applies to certificates, signing requests, and CRLs. Decoding DER
or PEM returns code lists for these fields.

	| ?- x509::read_certificate(file('test_files/mldsa65.pem'), Certificate),
	     x509::subject(Certificate, Subject),
	     x509::validity(Certificate, NotBefore, NotAfter),
	     x509::valid_at(Certificate, generalized_time('20270101000000Z')).

The public key and signed data are available as complete DER encodings.
The signature algorithm and signature are returned as DER terms.

	| ?- x509::read_certificate(file('test_files/mldsa65.pem'), Certificate),
	     x509::subject_public_key_info(Certificate, PublicKeyInfo),
	     x509::tbs_certificate(Certificate, SignedBytes),
	     x509::signature(Certificate, Algorithm, bit_string(0, SignatureBytes)).

Use `extension/2` to enumerate complete `extension(OID, Critical, Bytes)`
terms in certificate order. Pass these terms directly to `decode_extension/2`
for supported extensions.

Use `extension/3` with an object identifier arc list to look up an
extension, or leave the identifier unbound to enumerate extensions in
certificate order. The bytes are the contents of the extension's OCTET
STRING. The following query decodes the Basic Constraints extension
of the sample certificate.

	| ?- x509::read_certificate(file('test_files/mldsa65.pem'), Certificate),
	     x509::extension(Certificate, [2,5,29,19], extension(Critical, Bytes)),
	     der::parse(Bytes, Constraints).
	Critical = true
	Bytes = [48,0]
	Constraints = sequence([])
	...


Typed extensions
----------------

The `x509_extensions` category provides readers and encoders for six
certificate extensions from
[RFC 5280, section 4.2](https://www.rfc-editor.org/rfc/rfc5280.html#section-4.2).
Each reader fails when the requested extension is absent and reports an
error for a malformed or unsupported value. Other extension values stay
opaque.

| Reader | Value for encoding and decoding |
|--------|---------------------------------|
| `basic_constraints(Certificate, CA, PathLength)` | `basic_constraints(CA, PathLength)` |
| `key_usage(Certificate, Usages)` | `key_usage(Usages)` |
| `extended_key_usage(Certificate, Purposes)` | `extended_key_usage(Purposes)` |
| `subject_alternative_names(Certificate, Names)` | `subject_alternative_names(Names)` |
| `subject_key_identifier(Certificate, Bytes)` | `subject_key_identifier(Bytes)` |
| `authority_key_identifier(Certificate, Identifier)` | `Identifier = authority_key_identifier(KeyID, IssuerNames, Serial)` |

For example, read the supplied certificate from the library directory.

	| ?- x509::read_certificate(file('test_files/extensions.pem'), Certificate),
	     x509::basic_constraints(Certificate, CA, PathLength),
	     x509::key_usage(Certificate, Usages),
	     x509::extended_key_usage(Certificate, Purposes).
	CA = true
	PathLength = 2
	Usages = [digital_signature,key_cert_sign,crl_sign]
	Purposes = [server_auth,client_auth,oid([1,2,3,4])]
	...

Use `encode_extension(Value, Critical, Extension)` to build an entry
for the extensions list of a version 3 certificate before signing.
Use `decode_extension(Extension, Value)` to inspect an entry on its own.

	| ?- x509::encode_extension(key_usage([digital_signature]), true, Extension),
	     x509::decode_extension(Extension, Value).
	Extension = extension([2,5,29,15],true,[3,2,7,128])
	Value = key_usage([digital_signature])
	yes

The caller selects the critical flag. To retain the flag when decoding
Basic Constraints, use

	| ?- x509::read_certificate(file('test_files/extensions.pem'), Certificate),
	     Extension = extension([2,5,29,19], Critical, _),
	     x509::extension(Certificate, Extension),
	     x509::decode_extension(Extension, Value).


Extension values
----------------

- **Basic Constraints** uses `true` or `false` for the CA flag. An
  absent path length is `none`. Only a CA can have a path length,
  which must be a non-negative integer. Zero is distinct from `none`.
- **Key Usage** accepts a non-empty list of distinct flags in any order
  and returns them in bit order. The flags are `digital_signature`,
  `non_repudiation`, `key_encipherment`, `data_encipherment`,
  `key_agreement`, `key_cert_sign`, `crl_sign`, `encipher_only`, and
  `decipher_only`. The last two require `key_agreement`.
- **Extended Key Usage** preserves the order of a non-empty list.
  Use `any_extended_key_usage`, `server_auth`, `client_auth`,
  `code_signing`, `email_protection`, `time_stamping`, or `ocsp_signing`
  for recognized purposes and `oid(Arcs)` for other purposes.
- **Subject Alternative Name** holds a non-empty list of GeneralName
  terms in certificate order. The representations are described below.
- **Subject Key Identifier** holds a non-empty list of bytes.
- **Authority Key Identifier** holds a key identifier, an issuer and
  serial number pair, or both. Use `none` for each omitted field.
  `KeyID` is a non-empty byte list, `IssuerNames` is a non-empty list
  of GeneralName terms, and `Serial` is a DER certificate serial number.

Use `dns_name(Text)`, `rfc822_name(Text)`, and `uri(Text)` with
non-empty visible ASCII text. For `ip_address(Address)`, supply an IPv4
or IPv6 atom or a list of 4 or 16 bytes in network order. The
[`grammars` library](../grammars/NOTES.md#ip-addresses) handles compressed
IPv6 addresses and dotted decimal endings. Decoding always returns the
address bytes.

	| ?- Names = [dns_name('example.org'),ip_address('192.0.2.1'),ip_address('2001:db8::1')],
	     x509::encode_extension(subject_alternative_names(Names), false, Extension).

Other GeneralName forms are `registered_id(Arcs)`, `directory_name(Name)`,
`other_name(Arcs, Value)`, `edi_party_name(Assigner, Party)`, and
`x400_address(Fields)`. A directory name uses the certificate's DER
distinguished name representation. EDI names use DER UTF8String or
PrintableString terms with `none` for an omitted assigner. OtherName
values and X.400 address components retain their DER terms.

Decoding checks the supported encodings. It does not match identities,
validate application-specific name syntax, enforce certificate issuance
policy across extensions, or validate a certification path.


Certificate revocation lists
----------------------------

The `x509_crl` category reads and writes the CertificateList structure
from [RFC 5280, section 5](https://www.rfc-editor.org/rfc/rfc5280.html#section-5).
Use `parse_crl(Bytes, CRL)` and `generate_crl(CRL, Bytes)` for a single
DER list. The PEM predicates use the same sources and sinks as
certificates and require the label `X509 CRL`
([RFC 7468, section 6](https://www.rfc-editor.org/rfc/rfc7468.html#section-6)).

For example, from the library directory, look up serial number 2 and
decode its reason code.

	| ?- x509::read_crl(file('test_files/ed25519.crl'), CRL),
	     x509::crl_entry(CRL, integer(2), Date, [Extension]),
	     x509::decode_extension(Extension, crl_reason(Reason)),
	     x509::write_crl(atom(PEM), CRL).

The CRL term records the signature algorithm once. Both encoded
identifiers must agree.

	crl(tbs_crl(Version, Algorithm, Issuer, ThisUpdate, NextUpdate,
	            Entries, Extensions), Signature)

- `crl_version/2` returns `v1` or `v2`. Only version 2 permits list
  and entry extensions. `crl_issuer/2` returns the distinguished name.
- `crl_updates/3` returns the DER times, with `none` for an omitted
  next update. `crl_valid_at/2` requires both times and checks
  `ThisUpdate =< Time < NextUpdate`.
- `crl_entries/2` returns the ordered list of
  `revoked(Serial, Date, Extensions)` terms. Use `[]` for an empty
  list. Each serial must be unique, positive, and at most 20 content
  octets. The revocation date cannot follow `ThisUpdate`.
  `crl_entry/4` compares DER serial encodings and fails if absent.
- `crl_extension/2` and `crl_extension/3` enumerate CRL extensions in the
  same forms as `extension/2` and `extension/3`. The typed extension
  predicates also support `crl_number(Number)` with a non-negative DER
  integer of at most 20 content octets, `invalidity_date(generalized_time(Text))`,
  and `crl_reason(Reason)`. Reasons are `unspecified`, `key_compromise`,
  `ca_compromise`, `affiliation_changed`, `superseded`, `cessation_of_operation`,
  `certificate_hold`, `remove_from_crl`, `privilege_withdrawn`, and `aa_compromise`.
- `crl_signature/3` returns the algorithm and signature terms.
  `generate_tbs_crl/2` encodes a `tbs_crl/7` term for signing.
  `tbs_crl/2` returns the signed bytes of an existing CRL.

**Looking up a serial does not authenticate the list.** Use the
[`crypto` library](../crypto/NOTES.md#certificate-revocation-lists) to
verify the signature, issuer, scope, and freshness before relying on it.


PKCS #10 certificate signing requests
-------------------------------------

The `x509_pkcs10` category adds request support to `x509`. Use
`parse_request(Bytes, Request)` and `generate_request(Request, Bytes)`
for a single DER request. The PEM predicates use the same sources and
sinks as certificates. They read either `CERTIFICATE REQUEST` or the
legacy `NEW CERTIFICATE REQUEST` label and write `CERTIFICATE REQUEST`
([RFC 7468, section 7](https://www.rfc-editor.org/rfc/rfc7468.html#section-7)).

For example, from the library directory, inspect the names requested
in the first extension of the Ed25519 fixture.

	| ?- x509::read_request(file('test_files/ed25519.csr'), Request),
	     x509::request_subject(Request, Subject),
	     x509::request_extensions(Request, [First| _]),
	     x509::decode_extension(First, subject_alternative_names(Names)),
	     x509::write_request(atom(PEM), Request).

The request term follows
[RFC 2986, section 4](https://www.rfc-editor.org/rfc/rfc2986.html#section-4).

	request(request_info(Subject, SubjectPublicKeyInfo, Attributes),
	        Algorithm, Signature)

The version is always encoded as zero. The subject, public key,
signature algorithm, and signature use the DER terms described below
for certificates. `request_subject_public_key_info/2` returns the complete
DER public key encoding. `request_signature/3` returns the algorithm and
signature terms.

`request_attributes/2` returns a list with unique attribute identifiers.
Use `[]` for no attributes. The encoder always includes the implicit
attributes field and sorts both attributes and their values in DER order.

- `attribute(Arcs, Values)` holds an object identifier and a non-empty
  list of DER terms. The application interprets the values.
- `extension_request(Extensions)` represents the single value of
  the [PKCS #9 extensionRequest attribute](https://www.rfc-editor.org/rfc/rfc2985.html#section-5.4.2).
  Its identifier `1.2.840.113549.1.9.14` is reserved for this form.
  Supply a non-empty list of certificate extensions with distinct
  identifiers. `request_extensions/2` returns this list or `[]` when
  the attribute is absent.

`generate_request_info(Info, Bytes)` encodes a `request_info/3` term
for signing. `request_info(Request, Bytes)` returns the signed
`CertificationRequestInfo` bytes of an existing request. Writing a
request preserves the supplied signature. Use the
[`crypto` library](../crypto/NOTES.md#pkcs-10-certificate-signing-requests)
to create or verify a signature.


Certificate representation
--------------------------

The certificate term records the signature algorithm once. Both copies
of the algorithm identifier in the encoded certificate must agree,
including any parameters.

	certificate(
	    tbs(Version, Serial, Algorithm, Issuer, validity(NotBefore, NotAfter),
	        Subject, SubjectPublicKeyInfo, IssuerID, SubjectID, Extensions),
	    Signature
	)

- `Version` is `v1`, `v2`, or `v3`. The default `v1` is omitted in DER.
- `Serial` is a positive DER integer with at most 20 content octets.
  The decoder returns `integer(N)` or, for values outside the backend
  integer range, `integer_bytes(Bytes)`.
- `Algorithm` is `sequence([oid(Arcs)])` or `sequence([oid(Arcs), Parameters])`.
  `Signature` is a `bit_string(Unused, Bytes)` term.
- `Issuer` and `Subject` are DER sequences of sets of attribute sequences.
  The issuer must be non-empty. An empty subject requires a critical
  Subject Alternative Name extension.
- The validity interval uses `utc_time(Text)` or `generalized_time(Text)`
  with whole seconds and a trailing `Z`. The start must precede or equal
  the end.
- `SubjectPublicKeyInfo` is a DER sequence containing the key algorithm
  identifier and a BIT STRING.
- Unique identifiers are `none` or `bit_string(Unused, Bytes)`. Only
  versions 2 and 3 allow unique identifiers.
- `Extensions` is a list of `extension(Arcs, Critical, Bytes)` terms.
  Only version 3 allows extensions. Identifiers must be unique. The
  default critical flag `false` is omitted in DER.

The supported ASN.1 types are those of the [`der` library](../der/NOTES.md).
Certificate parsing preserves key and signature contents and raw extension
bytes. Applications must check algorithm-specific requirements and process
critical extensions before relying on a certificate.
