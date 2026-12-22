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


`open_id`
=========

The `open_id` library provides a portable OpenID Connect client for the
Authorization Code + PKCE flow. It supports provider discovery, authorization
URL construction, authorization response parsing and state validation,
authorization-code and refresh-token exchanges, UserInfo requests, RP-initiated
logout URL construction, JWKS retrieval and caching, and ID-token verification
for `RS256` and `ES256`.

The `open_id_der` and `jwt_der` helpers share the `jwt_der_encoder` category.
It uses the `der` library to encode RSA and P-256 public keys and convert
raw `ES256` signatures for OpenSSL. The `open_id_der::public_key_pem/2`
predicate converts key material to PEM. Use the JWT verification predicates
to validate keys and verify signatures.

The library uses `http_client` for HTTP requests. HTTPS requests use
`http_process_transport` and verify the certificate chain and the endpoint
hostname or IP address. This requires the `openssl` command unless overridden
with `openssl_executable/1`. To trust a private CA, pass
`openssl_arguments(['-CAfile', CertificateFile])`.

This library can be used with backend Prolog systems that support unbound
integer arithmetic and the `sockets` library: ECLiPSe, SICStus Prolog, Shumway
Prolog, SWI-Prolog, Trealla Prolog, and XVM.


Loading
-------

To load the library, load the `loader.lgt` file:

	| ?- logtalk_load(open_id(loader)).


Testing
-------

To test this library, load the `tester.lgt` file:

	| ?- logtalk_load(open_id(tester)).

To run the optional live tests against Google's public OpenID Connect
discovery and JWKS endpoints, load the `tester_live.lgt` file:

	| ?- logtalk_load(open_id(tester_live)).

The Google discovery and JWKS live tests do not require credentials. The
optional Google ID-token verification live test requires a fresh Google-issued
ID token and its expected audience:

	$ export LOGTALK_OPEN_ID_GOOGLE_ID_TOKEN="..."
	$ export LOGTALK_OPEN_ID_GOOGLE_AUDIENCE="..."

If the ID token includes a nonce claim, also define the
`LOGTALK_OPEN_ID_GOOGLE_NONCE` environment variable.

The live tests also include an end-to-end Authorization Code + PKCE flow
against the community-run `https://oidctest.wsweet.org/` OpenID Connect test
provider, using its documented test account `dwho`/`dwho` and pre-registered
client `private`/`tardis`. This provider has no availability guarantees.


JSON text representation
------------------------

The `open_id(Representation)` object accepts `atom`, `chars`, or `codes`.
The default object `open_id` extends `open_id(atom)`. The parameter selects
the `json(Representation)` format for member names and string values in
verified claims, UserInfo responses, JWK Sets, and the `raw/1` JSON documents
in provider metadata and token responses.

OpenID parses HTTP responses with `json(list, dash, codes)` and stores
the resulting `json(Pairs)` objects in the shared JWKS cache. It also
checks ID-token claims as a list of members after `jwt(codes)` verifies
the token. Public results and headers passed to key sources retain the
curly-brace objects used by `json(Representation)`.

URLs, authorization codes, tokens, nonces, and algorithm identifiers remain
atoms. When supplying a JWK Set to `verify_id_token/5`, use the same
representation as the receiving object. Selection and verification use
the supplied keys directly in that representation. All three representations
share one JWKS cache and coordinate key rotation for the same request. Options
such as `expected_subject/1` use the caller's representation on both cache
hits and misses.

For `open_id_jwt(Representation)::verify_id_token_with_key_source/5`, a
trusted callback can return a list of keys in the caller's representation.
The tagged results `jwks(Representation, Keys)` and
`public_keys(Algorithm, PEMs)` pass unchanged to the JWT verifier.

Use the matching `jwt(Representation)` object to read a subject and pass it
unchanged to `expected_subject/1`.

	| ?- open_id(codes)::verify_id_token(IDToken, Provider, Claims, Options),
	     jwt(codes)::claim(Claims, sub, Subject),
	     open_id(codes)::userinfo(Provider, AccessToken, UserInfo,
	         [expected_subject(Subject)]).

The `chars` and `codes` representations preserve the distinction between
the strings `"{}"` and `"[]"` and the corresponding empty containers in
returned JSON terms. All representations check the original JSON types
when validating subjects and token fields. An optional `id_token` or
`refresh_token` must be a nonempty string when present.


Basic usage
-----------

	| ?- open_id::discover('https://issuer.example', Provider, []),
	     open_id::authorization_url(
	         Provider,
	         authorization_request([
	             client_id('client-id'),
	             redirect_uri('https://client.example/callback'),
	             scope([openid, profile])
	         ]),
	         URL,
	         Session,
	         []
	     ).

After redirecting the user to `URL` and receiving the callback URL:

	| ?- open_id::authorization_code(CallbackURL, Session, Code, []),
	     open_id::exchange_code(
	         Provider,
	         Code,
	         Session,
	         Tokens,
	         [client_authentication(client_secret_basic('client-secret'))]
	     ),
	     Tokens = tokens(Properties),
	     member(id_token(IDToken), Properties),
	     Session = session(SessionProperties),
	     member(nonce(Nonce), SessionProperties),
	     open_id::verify_id_token(IDToken, Provider, Claims,
	         [expected_audience('client-id'), expected_nonce(Nonce)]).

The session records the provider issuer. The callback's `iss` must match that
issuer when supplied, and is required when the provider advertises support for
the issuer parameter. Code exchange also checks that the provider matches the
session issuer.

To call the UserInfo endpoint, use the access token and the subject from the
verified ID token:

	| ?- Tokens = tokens(Properties),
	     member(access_token(AccessToken), Properties),
	     jwt::claim(Claims, sub, Subject),
	     open_id::userinfo(Provider, AccessToken, UserInfo,
	         [expected_subject(Subject)]).

ID tokens and UserInfo responses must contain a nonempty string `sub`.
Token endpoint and UserInfo responses must have unique top-level member names.

If the provider issues ID tokens with additional trusted audiences, pass their
identifiers in `trusted_audiences/1` when verifying the ID token.

To use a refresh token:

	| ?- open_id::refresh_token(
	         Provider,
	         RefreshToken,
	         RefreshedTokens,
	         [
	             client_id('client-id'),
	             client_authentication(client_secret_basic('client-secret'))
	         ]
	     ).

To build an RP-initiated logout URL:

	| ?- open_id::logout_url(
	         Provider,
	         logout_request([
	             id_token_hint(IDToken),
	             post_logout_redirect_uri('https://client.example/logout/callback'),
	             state('logout-state')
	         ]),
	         LogoutURL,
	         []
	     ).


Current scope
-------------

- OpenID Provider discovery rejects duplicate top-level metadata names,
  including repeated `issuer` and `jwks_uri` members.
- Authorization Code + PKCE (`S256`) URL construction.
- Authorization response parsing and state validation.
- Authorization-code token exchange for public clients,
  `client_secret_post/1`, and `client_secret_basic/1`.
- Refresh-token exchange and UserInfo retrieval.
- RP-initiated logout URL construction.
- JWKS retrieval, caching, and refresh-on-unknown-`kid` key rotation. Concurrent
  refreshes share a fetch when the URL and HTTP options match. The cache keeps
  up to 128 key sets and removes expired entries on cache access. Requests
  with caller-supplied headers or properties bypass the cache. For these
  requests, `cached_jwks/3` validates the set without preparing PEM keys.
  Key misses can trigger at most one refresh per cached request context
  every 30 seconds. Regular TTL-based refreshes are independent. `now/1` sets the
  ID-token validation time.
- Retrieved key sets reject duplicate members and private or symmetric key material.
  Verification skips unusable entries in both retrieved and caller-supplied sets.
  The cache prepares eligible public keys in PEM format during validation.
  Each cache hit selects from these keys by algorithm and optional `kid`.
  Replacing, clearing, or expiring a set also discards its prepared keys.
- ID-token JWT verification for `RS256` and `ES256` using OpenSSL.
  `allow_algorithms/1` can restrict verification to a subset of those algorithms.
  Verification decodes the token once and reuses it during a key-rotation retry.
- Claim validation for issuer, subject, audience, authorized party, nonce,
  expiration, not-before, and issued-at tolerance.


Current limitations
-------------------

- Device authorization, dynamic client registration, browser launching, and
  callback server ownership are outside the current scope.
- ID-token verification requires the `openssl` command.
