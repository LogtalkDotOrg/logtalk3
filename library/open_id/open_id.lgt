%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%  Licensed under the Apache License, Version 2.0 (the "License");
%  you may not use this file except in compliance with the License.
%  You may obtain a copy of the License at
%
%      http://www.apache.org/licenses/LICENSE-2.0
%
%  Unless required by applicable law or agreed to in writing, software
%  distributed under the License is distributed on an "AS IS" BASIS,
%  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%  See the License for the specific language governing permissions and
%  limitations under the License.
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(open_id(_Representation_)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Facade predicates for a portable OpenID Connect Authorization Code + PKCE client.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(discover/3).
	:- mode(discover(+atom, -compound, +list(compound)), one_or_error).
	:- info(discover/3, [
		comment is 'Discovers and validates OpenID Provider metadata for the given issuer.',
		argnames is ['Issuer', 'Provider', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Issuer`` is a variable' - instantiation_error,
			'``Issuer`` is not an absolute or allowed issuer URL' - domain_error(open_id_issuer, 'Issuer'),
			'The discovery endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The discovery endpoint response body is not JSON' - domain_error(open_id_json_response, 'Body'),
			'The discovered issuer does not match ``Issuer``' - domain_error(open_id_issuer, 'DiscoveredIssuer'),
			'A provider metadata member is repeated' - domain_error(open_id_provider, duplicate('Name')),
			'A required provider metadata member is missing' - domain_error(open_id_provider, missing('Name')),
			'A provider metadata member has an invalid value' - domain_error(open_id_provider, invalid('Name')),
			'A provider metadata URL is not secure' - domain_error(open_id_provider_metadata_url, 'URL')
		]
	]).

	:- public(authorization_url/5).
	:- mode(authorization_url(+compound, +compound, -atom, -compound, +list(compound)), one_or_error).
	:- info(authorization_url/5, [
		comment is 'Builds an authorization URL and returns the session data needed for the code exchange and ID-token validation.',
		argnames is ['Provider', 'Request', 'URL', 'Session', 'Options'],
		exceptions is [
			'``Request`` is neither a direct options list nor a request wrapper term containing an options list' - domain_error(open_id_options, 'Request'),
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Request`` is missing a required authorization request option' - domain_error(open_id_authorization_request, missing('Name')),
			'A request value that must be an atom is not an atom' - type_error(atom, 'Value'),
			'A scope value is neither an atom nor a list of atoms' - domain_error(open_id_space_separated_atom, 'Value'),
			'The PKCE code verifier is a variable' - instantiation_error,
			'The PKCE code verifier is not valid' - domain_error(open_id_code_verifier, 'Verifier')
		]
	]).

	:- public(authorization_response/3).
	:- mode(authorization_response(+atom, -compound, +list(compound)), one_or_error).
	:- info(authorization_response/3, [
		comment is 'Parses an authorization callback URL into either an authorization response or an authorization error term.',
		argnames is ['CallbackURL', 'Response', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``CallbackURL`` is not a valid callback URL or relative reference' - domain_error(open_id_authorization_response, 'CallbackURL')
		]
	]).

	:- public(authorization_code/4).
	:- mode(authorization_code(+atom, +compound, -atom, +list(compound)), one_or_error).
	:- info(authorization_code/4, [
		comment is 'Parses an authorization callback URL, validates the state and issuer against the session, and returns the authorization code.',
		argnames is ['CallbackURL', 'Session', 'Code', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Session`` is missing required state data' - domain_error(open_id_session, missing('Session', state)),
			'The callback response is an authorization error' - domain_error(open_id_authorization_response, authorization_error('Response')),
			'The callback response state does not match the session state' - domain_error(open_id_authorization_response, state_mismatch('Expected', 'Actual')),
			'The callback issuer does not match the session issuer' - domain_error(open_id_authorization_response, issuer_mismatch('Expected', 'Actual')),
			'The callback response is missing a required issuer' - domain_error(open_id_authorization_response, missing(iss))
		]
	]).

	:- public(exchange_code/5).
	:- mode(exchange_code(+compound, +atom, +compound, -compound, +list(compound)), one_or_error).
	:- info(exchange_code/5, [
		comment is 'Exchanges an authorization code for token response data.',
		argnames is ['Provider', 'Code', 'Session', 'Tokens', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Session`` is missing required authorization-code exchange data' - domain_error(open_id_session, missing('Session', 'Name')),
			'The token endpoint provider does not match the session issuer' - domain_error(open_id_session, issuer_mismatch('Expected', 'Actual')),
			'The token endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The token endpoint response body is not JSON' - domain_error(open_id_json_response, 'Body'),
			'The token endpoint JSON response is missing a required member' - domain_error(open_id_token_response, missing('Name')),
			'The token endpoint JSON response repeats a member name' - domain_error(open_id_token_response, duplicate('Name')),
			'A token or token type is not a non-empty string' - domain_error(open_id_token_response, invalid('Name'))
		]
	]).

	:- public(refresh_token/4).
	:- mode(refresh_token(+compound, +atom, -compound, +list(compound)), one_or_error).
	:- info(refresh_token/4, [
		comment is 'Exchanges a refresh token for token response data.',
		argnames is ['Provider', 'RefreshToken', 'Tokens', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``client_id`` option is missing' - domain_error(open_id_refresh_token, missing(client_id)),
			'The token endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The token endpoint response body is not JSON' - domain_error(open_id_json_response, 'Body'),
			'The token endpoint JSON response is missing a required member' - domain_error(open_id_token_response, missing('Name')),
			'The token endpoint JSON response repeats a member name' - domain_error(open_id_token_response, duplicate('Name')),
			'A token or token type is not a non-empty string' - domain_error(open_id_token_response, invalid('Name'))
		]
	]).

	:- public(userinfo/4).
	:- mode(userinfo(+compound, +atom, -term, +list(compound)), one_or_error).
	:- info(userinfo/4, [
		comment is 'Fetches UserInfo claims using the given access token and checks the subject against ``expected_subject/1`` when supplied.',
		argnames is ['Provider', 'AccessToken', 'Claims', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The provider metadata is missing a UserInfo endpoint' - domain_error(open_id_provider, missing(userinfo_endpoint)),
			'The UserInfo endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The UserInfo endpoint response body is not JSON' - domain_error(open_id_json_response, 'Body'),
			'The UserInfo response is missing its subject' - domain_error(open_id_userinfo, missing(sub)),
			'The UserInfo response repeats a claim name' - domain_error(open_id_userinfo, duplicate('Name')),
			'The UserInfo response subject is invalid or does not match the expected value' - domain_error(open_id_claim(sub), 'Value')
		]
	]).

	:- public(logout_url/4).
	:- mode(logout_url(+compound, +compound, -atom, +list(compound)), one_or_error).
	:- info(logout_url/4, [
		comment is 'Builds a logout URL for an RP-initiated logout request.',
		argnames is ['Provider', 'Request', 'URL', 'Options'],
		exceptions is [
			'``Request`` is neither a direct options list nor a request wrapper term containing an options list' - domain_error(open_id_options, 'Request'),
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The provider metadata is missing an end-session endpoint' - domain_error(open_id_provider, missing(end_session_endpoint)),
			'A request value that must be an atom is not an atom' - type_error(atom, 'Value'),
			'A ``ui_locales`` value is neither an atom nor a list of atoms' - domain_error(open_id_space_separated_atom, 'Value'),
			'The ``post_logout_redirect_uri`` is not secure' - domain_error(open_id_post_logout_redirect_uri, 'URL')
		]
	]).

	:- public(jwks/3).
	:- mode(jwks(+compound, -term, +list(compound)), one_or_error).
	:- info(jwks/3, [
		comment is 'Fetches the provider JSON Web Key Set and removes unusable keys before returning it.',
		argnames is ['Provider', 'JWKSet', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The JWKS endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The JWKS endpoint response body is not JSON' - domain_error(open_id_json_response, 'Body'),
			'The JWKS includes private or symmetric key material' - domain_error(open_id_jwks, non_public_key),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'The JWKS endpoint did not return a valid JWK Set' - domain_error(jwt_jwks, 'JWKSet')
		]
	]).

	:- public(cached_jwks/3).
	:- mode(cached_jwks(+compound, -term, +list(compound)), one_or_error).
	:- info(cached_jwks/3, [
		comment is 'Returns a cached JWKS for a provider, refreshing it when needed.',
		argnames is ['Provider', 'JWKSet', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The provider metadata is missing a JWKS endpoint' - domain_error(open_id_provider, missing(jwks_uri)),
			'The JWKS endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The JWKS endpoint response body is not JSON' - domain_error(open_id_json_response, 'Body'),
			'The JWKS includes private or symmetric key material' - domain_error(open_id_jwks, non_public_key),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'The JWKS endpoint did not return a valid JWK Set' - domain_error(jwt_jwks, 'JWKSet')
		]
	]).

	:- public(verify_id_token/4).
	:- mode(verify_id_token(+atom, +compound, -term, +list(compound)), zero_or_one_or_error).
	:- info(verify_id_token/4, [
		comment is 'Verifies an ID-token using cached JWKS data, refreshing the JWKS once when the token key identifier is unknown.',
		argnames is ['Token', 'Provider', 'Claims', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The provider metadata is missing a JWKS endpoint' - domain_error(open_id_provider, missing(jwks_uri)),
			'The JWKS endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The JWKS endpoint response body is not JSON' - domain_error(open_id_json_response, 'Body'),
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64),
			'The JWT header lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(open_id_jwt_algorithm, 'Algorithm'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'JWKSet'),
			'No compatible key exists for the JWT header' - existence_error(jwt_jwk, 'Header'),
			'The selected JWK is not a supported public key' - domain_error(jwt_jwk_public_key, 'Key'),
			'The RS256 signature is shorter than the minimum supported key size' - domain_error(open_id_id_token_signature, invalid_length('Length')),
			'The ES256 signature is not 64 bytes long' - domain_error(jwt_es256_signature, 'Signature'),
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable'),
			'The ``iss`` claim does not match the provider issuer' - domain_error(open_id_claim(iss), 'Value'),
			'A required OpenID ID-token claim is missing' - domain_error(open_id_claims, missing('Name')),
			'The expected audience option is missing' - domain_error(open_id_claims, missing(expected_audience)),
			'An OpenID ID-token claim has an invalid value' - domain_error(open_id_claim('Name'), 'Value'),
			'An OpenID ID-token time claim value is not a number' - type_error(time_number, 'Name'-'Time')
		]
	]).

	:- public(verify_id_token/5).
	:- mode(verify_id_token(+atom, +compound, +term, -term, +list(compound)), zero_or_one_or_error).
	:- info(verify_id_token/5, [
		comment is 'Verifies an ID-token signature and claims using the given provider metadata and JWKS.',
		argnames is ['Token', 'Provider', 'JWKSet', 'Claims', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'``Token`` is a variable' - instantiation_error,
			'``Token`` is neither a variable nor an atom' - type_error(atom, 'Token'),
			'``Token`` is an atom but not a valid compact JWT' - domain_error(jwt_compact_serialization, 'Token'),
			'``Token`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64),
			'The JWT header lacks a valid ``alg`` or contains a non-string ``kid``' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(open_id_jwt_algorithm, 'Algorithm'),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'``JWKSet`` is not a JSON Web Key Set with a ``keys`` list' - domain_error(jwt_jwks, 'JWKSet'),
			'No compatible key exists for the JWT header' - existence_error(jwt_jwk, 'Header'),
			'The selected JWK is not a supported public key' - domain_error(jwt_jwk_public_key, 'Key'),
			'The ES256 signature is not 64 bytes long' - domain_error(jwt_es256_signature, 'Signature'),
			'The OpenSSL executable does not exist' - existence_error(os_command, 'Executable'),
			'The ``iss`` claim does not match the provider issuer' - domain_error(open_id_claim(iss), 'Value'),
			'A required OpenID ID-token claim is missing' - domain_error(open_id_claims, missing('Name')),
			'The expected audience option is missing' - domain_error(open_id_claims, missing(expected_audience)),
			'An OpenID ID-token claim has an invalid value' - domain_error(open_id_claim('Name'), 'Value'),
			'An OpenID ID-token time claim value is not a number' - type_error(time_number, 'Name'-'Time')
		]
	]).

	discover(Issuer, Provider, Options) :-
		open_id_client(_Representation_)::discover(Issuer, Provider, Options).

	authorization_url(Provider, Request, URL, Session, Options) :-
		open_id_pkce::authorization_url(Provider, Request, URL, Session, Options).

	authorization_response(CallbackURL, Response, Options) :-
		open_id_response::authorization_response(CallbackURL, Response, Options).

	authorization_code(CallbackURL, Session, Code, Options) :-
		open_id_response::authorization_code(CallbackURL, Session, Code, Options).

	exchange_code(Provider, Code, Session, Tokens, Options) :-
		open_id_client(_Representation_)::exchange_code(Provider, Code, Session, Tokens, Options).

	refresh_token(Provider, RefreshToken, Tokens, Options) :-
		open_id_client(_Representation_)::refresh_token(Provider, RefreshToken, Tokens, Options).

	userinfo(Provider, AccessToken, Claims, Options) :-
		open_id_client(_Representation_)::userinfo(Provider, AccessToken, Claims, Options).

	logout_url(Provider, Request, URL, Options) :-
		open_id_logout::logout_url(Provider, Request, URL, Options).

	jwks(Provider, JWKSet, Options) :-
		open_id_client(_Representation_)::jwks(Provider, JWKSet, Options).

	cached_jwks(Provider, JWKSet, Options) :-
		open_id_jwks_cache(_Representation_)::cached_jwks(Provider, JWKSet, Options).

	verify_id_token(Token, Provider, Claims, Options) :-
		open_id_jwks_cache(_Representation_)::verify_id_token(Token, Provider, Claims, Options).

	verify_id_token(Token, Provider, JWKSet, Claims, Options) :-
		open_id_jwt(_Representation_)::verify_id_token(Token, Provider, JWKSet, Claims, Options).

:- end_object.


:- object(open_id,
	extends(open_id(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default open_id object using atoms for JSON text.'
	]).

:- end_object.
