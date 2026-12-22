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


`jwt`
=====

The `jwt` library provides compact JWT parsing, JWS signing and verification,
JWK/JWKS key selection, and reusable registered-claim validation predicates.

The current implementation supports native `HS256` signing/verification and
OpenSSL-backed `RS256`/`ES256` verification. After validating the JWK key
material, `jwt_der` uses the `der` library to encode RSA and P-256 public
keys as SubjectPublicKeyInfo before wrapping them in PEM. It also converts
each 64-byte JOSE `ES256` signature from raw `R || S` form to a DER sequence
of two integers for OpenSSL.

This library requires a Prolog backend supporting unbound integer arithmetic.


Requirements
------------

The command-line verifier uses `openssl` from the current `PATH` by default.

On macOS, it can be installed using e.g. Homebrew:

	$ brew install openssl

Or using MacPorts:

	$ sudo port install openssl

On Ubuntu, it can be installed using:

	$ sudo apt install openssl

On RedHat distributions (8.x and later):

	$ sudo dnf install openssl

For older RedHat distributions:

    $ sudo yum install openssl

On Windows, it can be installed using e.g. Chocolatey:

	> choco install openssl


API documentation
-----------------

Open the [../../apis/library_index.html#jwt](../../apis/library_index.html#jwt)
link in a web browser.


Loading
-------

To load the library, load the `loader.lgt` file:

	| ?- logtalk_load(jwt(loader)).


Testing
-------

To test this library, load the `tester.lgt` file:

	| ?- logtalk_load(jwt(tester)).


Options
-------

The facade predicates that take an options list validate the following option
terms. Each option only affects predicates that perform the corresponding
operation.

Signature and algorithm options:

* `allow_algorithms(Algorithms)` - List of allowed JOSE `alg` atom values for
	verification and signing. The default is `['HS256', 'RS256', 'ES256']`.
* `algorithm(Algorithm)` - Requires one exact JOSE `alg` atom value. When used
	with `allow_algorithms/1`, both checks must pass.
* `allow_none(Boolean)` - Allows or rejects the unsecured `none` algorithm. The
	default is `false`.

Claim validation options:

* `allow_missing_exp(Boolean)` - Allows tokens without an `exp` claim when set
	to `true`. The default is `false`.
* `clock_skew(Seconds)` - Non-negative numeric leeway, in seconds, for time
	claim validation. The default is `60`, including for standalone calls to
	`validate_claim/3`.
* `now(Timestamp)` - Numeric timestamp to use instead of the current operating
	system time when validating time claims.
* `max_age(Seconds)` - Non-negative maximum age, in seconds, for policies that
	validate an `iat` claim as `time(issued_at)`.
* `required_claims(Names)` - List of claim-name atoms that must be present when
	validating claims. The default is `[]`.
* `claim_policy(Policy)` - List of `claim(Name, Rule)` terms. Each name is an
	atom. Verification checks the policy before decoding the token and applies
	it after signature verification. When calling `validate_claims/3` directly,
	pass the policy as the second argument.
	* `required` checks that the claim is present.
	* `expected(Value)` and `contains(Value)` require a fully instantiated value.
	* `one_of(Values)` requires a list of fully instantiated values.
	* `time(Kind)` accepts `expiration`, `not_before`, or `issued_at`.
	* `custom(Verifier)` requires a callable closure. Verification calls it
		with the claims, claim name, claim value, and merged options.

OpenSSL options:

* `openssl_executable(Executable)` - Atom naming the OpenSSL executable or its
	path. The default command name is `openssl`.
* `openssl_arguments(Arguments)` - List of atoms. The option checker validates
	the arguments, but the JWT verifier currently omits them from the OpenSSL command.


Validation policy
-----------------

The verification predicates apply a conservative JWT validation policy in
addition to signature verification:

* Compact token parsing checks the Base64URL length of all three segments.
	An impossible segment length or invalid UTF-8 in a decoded header or
	claims segment raises `domain_error(jwt_compact_serialization, Token)`.
	Both `decode/3` and `decode/5` check the signature encoding without
	verifying the signature. Padding and characters outside the Base64URL
	alphabet raise `representation_error(base64)` for segments of valid length.
* JWT headers and claims must decode to JSON objects. Objects with duplicate
	member names are rejected instead of using first-wins or last-wins semantics.
* The library supports no critical JWS extensions. It rejects any header
	containing `crit` without inspecting the listed extension names.
* The `exp` claim is required by default. This is stricter than the base JWT
	specification, where registered claims are optional. Use the option
	`allow_missing_exp(true)` when verifying tokens whose issuer legitimately
	omits this claim.
* Use `allow_algorithms/1` to configure the allowed algorithm set. Use
	`algorithm/1` when the caller expects one exact JOSE `alg` value. When both
	options are present, both constraints must be satisfied.
* A JWT header's optional `kid` must be a string. Verification checks the
	JSON type before matching the identifier, including the literal strings
	`"none"`, `"{}"`, and `"[]"`.
* Signing and verification require JSON strings for `iss`, `sub`, and
	`jti` when present. The optional `aud` claim can be a string or a
	nonempty array of strings. An empty array identifies no recipient.
	Verification checks every audience after verifying the signature and
	before converting claims to the caller's representation or applying
	claim policies.
* Standalone `validate_claims/3` checks the same four claim types even
	when the policy list is empty. `validate_claim/3` checks only the
	named claim. Both check every element of an audience array before
	testing membership.
* JWK Sets and their key objects must have unique member names in the
	selected text representation. Unbound names are invalid. The optional
	JWK members `kid`, `alg`, and `use` must be strings. Key selection checks
	the header `alg`, respects both `use` and `key_ops`, and skips unusable
	entries even when the header omits `kid`. When present, `key_ops` must
	be an array of distinct strings and include `"verify"` for a verification
	key. Matching keys are tried in set order.
* `jwt_jwks::select_keys/4` validates key material before returning keys.
	`jwt_jwks::candidate_keys/4` filters by header and key metadata only.
	Both check the supplied header and options. During verification, the
	key source uses `candidates_for_validated_header/3` after the verifier
	has checked the header and algorithm policy. The verifier validates
	key material as it tries each candidate. Invalid or duplicate member names raise
	`domain_error(jwt_json_object, Object)` with the offending set or key.
* `jwt_jwks::validate/3` returns the filtered set and prepares eligible
	public keys as `key(Algorithm, Identifier, PEM)` in set order. The
	identifier is `kid(Text)` when present and `none` otherwise.
* A trusted `verify_with_key_source/5` callback can return a list of keys.
	Verification tries compatible keys in order. A single incompatible key
	still raises a key error. For candidates selected by `candidate_keys/4`,
	`jwks(Representation, Keys)` preserves their text representation and
	skips malformed candidates. A trusted cache can instead return
	`public_keys(Algorithm, PEMs)` after matching the algorithm and optional
	`kid` against the keys prepared by `validate/3`. Only use this form with
	previously validated keys from a trusted source.
* `HS256` symmetric keys must contain at least 32 bytes of key material.
	JWK Set validation and key selection both enforce this minimum for
	`HS256` verification keys.
* RSA JWK `n` and `e` members must be minimally encoded positive
	Base64urlUInt values. `RS256` public moduli must be odd and at least 2048
	bits, and public exponents must be odd integers greater than one and smaller
	than the modulus.
* P-256 EC JWK coordinates must be 32-byte unsigned values in range and the
	point `(x,y)` must lie on the P-256 curve.
* Verification requires an RSA key for `RS256` and a P-256 EC key for
	`ES256`, including keys supplied directly or by a verification callback.
* Octet, RSA, and P-256 EC JWKs are validated before key material is used.
	A malformed key supplied individually raises a JWT key-domain error.


JSON text representation
------------------------

Use `jwt(Representation)` to select the representation of JSON member names
and string values in headers, claims, JWKs, and JWK Sets. The parameter must
be bound to `atom`, `chars`, or `codes`. The default object `jwt` extends
`jwt(atom)`. The other JSON-aware objects, including `jwt_jwks` and
`jwt_claims`, follow the same convention.

| Object | JSON string `"ab"` | JSON string `"[]"` | Empty array |
|---|---|---|---|
| `jwt(atom)` | `ab` | `'[]'` | `[]` |
| `jwt(chars)` | `chars([a,b])` | `chars(['[',']'])` | `[]` |
| `jwt(codes)` | `codes([97,98])` | `codes([91,93])` | `[]` |

Use the same representation for input JSON terms, claim policy values, and
the headers and keys passed through verification callbacks. Compact tokens,
signing inputs, algorithm identifiers, and the names passed to `claim/3` and
claim policies remain atoms. `peek_key_id/2` returns the JSON string in the
selected representation.

	| ?- json(codes)::parse(atom(JWKSetText), JWKSet),
	     jwt(codes)::verify(Token, JWKSet, Claims, Options),
	     jwt(codes)::claim(Claims, sub, Subject).

Verification checks the JSON types in the token before returning headers
and claims in the selected representation. Standalone validation only
has the supplied terms. When decoding and validating separately, use
`jwt(chars)` or `jwt(codes)` to distinguish the strings `"{}"` and `"[]"`
from empty objects and arrays on all backends.

When signing, use the selected representation for all header and top-level
claim names. This prevents distinct terms such as `sub` and `chars([s,u,b])`
from producing duplicate JSON names.

When signing with atoms, `kid`, `iss`, `sub`, `jti`, and individual audiences
are strings. For example, `{aud-[client, '{}']}` encodes the audience as
`["client","{}"]`. This also works for `json(Pairs)` objects. Where `'[]'`
and `[]` are the same atom, either denotes the string `"[]"` in these
fields, including a single audience.

Custom claims, nested values, and the payload of `sign_payload/5` follow
the usual JSON conventions. Use `chars` or `codes` to distinguish all
strings from empty objects and arrays in application data.


Basic usage
-----------

Decode a compact JWT without verifying its signature:

	| ?- jwt::decode(Token, Header, Claims).

Inspect only selected header or claims data:

	| ?- jwt::peek_algorithm(Token, Algorithm).

	| ?- jwt::claim(Claims, sub, Subject).

Sign and verify a token using native `HS256` support:

	| ?- Header = {alg-'HS256', typ-'JWT'},
	     Claims = {sub-'123', exp-4102444800},
	     jwt::sign(Header, Claims, '0123456789abcdef0123456789abcdef', Token, []),
	     jwt::verify(Token, '0123456789abcdef0123456789abcdef', VerifiedClaims, []).

Validate claims independently from signature verification:

	| ?- Policy = [
	         claim(iss, expected('https://issuer.example')),
	         claim(aud, contains('client-id')),
	         claim(exp, time(expiration))
	     ],
	     jwt::validate_claims(Claims, Policy, [now(1700000001)]).

Verify an asymmetric token using a JWK Set. The library selects matching keys
using the JWT header `alg` and optional `kid` values:

	| ?- JWKSet = {keys-[PublicJWK]},
	     jwt::verify(Token, JWKSet, Claims, [
	         allow_algorithms(['RS256', 'ES256']),
	         claim_policy([
	             claim(iss, expected('https://issuer.example')),
	             claim(aud, contains('client-id'))
	         ])
	     ]).

Use the `openssl_executable/1` option when the OpenSSL command is not named
`openssl` or is not found in the default command search path:

	| ?- jwt::verify(Token, JWKSet, Claims, [
	         openssl_executable('/opt/local/bin/openssl')
	     ]).
