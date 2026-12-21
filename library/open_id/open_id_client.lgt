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


:- object(open_id_client(_Representation_),
	imports(open_id_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'HTTP-facing OpenID Connect client predicates.',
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

	:- public(jwks_request/3).
	:- mode(jwks_request(+compound, -compound, +list(compound)), one_or_error).
	:- info(jwks_request/3, [
		comment is 'Resolves the JWKS endpoint and HTTP options used by a JWKS request.',
		argnames is ['Provider', 'Request', 'Options'],
		exceptions is [
			'The provider metadata is missing the JWKS endpoint' - domain_error(open_id_provider, missing(jwks_uri)),
			'The JWKS endpoint URL is a variable' - instantiation_error,
			'The JWKS endpoint URL is invalid, disallowed, or contains a fragment' - domain_error(open_id_provider_metadata_url, 'URL'),
			'``Options`` contains an unrecognized client option' - domain_error(open_id_client_option, 'Option')
		]
	]).

	:- protected(fetch_jwks/2).
	:- mode(fetch_jwks(+compound, -term), one_or_error).
	:- info(fetch_jwks/2, [
		comment is 'Fetches and validates the key set for a prepared JWKS request.',
		argnames is ['Request', 'JWKSet'],
		exceptions is [
			'The JWKS endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The JWKS endpoint response body is not valid JSON' - domain_error(open_id_json_response, 'Body'),
			'The JWK Set includes private or symmetric key material' - domain_error(open_id_jwks, non_public_key),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'The JWKS endpoint did not return a valid JWK Set' - domain_error(jwt_jwks, 'JWKSet')
		]
	]).

	:- protected(fetch_jwks/3).
	:- mode(fetch_jwks(+compound, -term, +nonvar), one_or_error).
	:- info(fetch_jwks/3, [
		comment is 'Fetches and validates a JWK Set. Use ``check`` to filter the set or ``prepare(PublicKeys)`` to also prepare its public verification keys for caching.',
		argnames is ['Request', 'JWKSet', 'Mode'],
		exceptions is [
			'The JWKS endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The JWKS endpoint response body is not valid JSON' - domain_error(open_id_json_response, 'Body'),
			'The JWK Set includes private or symmetric key material' - domain_error(open_id_jwks, non_public_key),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'The JWKS endpoint did not return a valid JWK Set' - domain_error(jwt_jwks, 'JWKSet')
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

	:- uses(base64, [
		generate/2
	]).

	:- uses(http_core, [
		body/2, encode_body/4, generate_body/3, status/2
	]).

	:- uses(list, [
		append/2, append/3, member/2, valid/1
	]).

	:- uses(user, [
		atomic_list_concat/2
	]).

	discover(Issuer, Provider, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		^^ensure_secure_url(open_id_issuer, Issuer, MergedOptions),
		open_id_discovery(_Representation_)::discovery_url(Issuer, URL),
		http_options(URL, MergedOptions, HTTPOptions),
		get_json(URL, Parsed, HTTPOptions),
		^^option(allow_insecure_http(AllowHTTP), MergedOptions),
		open_id_discovery(codes)::provider(Issuer, Parsed, provider(Properties), [allow_insecure_http(AllowHTTP)]),
		% Only raw/1 contains JSON. Endpoint URLs and algorithms are protocol atoms.
		^^public_json(Parsed, JSON),
		once(list::select(raw(Parsed), Properties, raw(JSON), Converted)),
		Provider = provider(Converted).

	jwks(Provider, JWKSet, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		jwks_request(Provider, Request, MergedOptions),
		fetch_jwks(Request, Parsed),
		^^public_json(Parsed, JWKSet).

	fetch_jwks(Request, JWKSet) :-
		fetch_jwks(Request, JWKSet, check).

	fetch_jwks(jwks_request(URL, HTTPOptions), JWKSet, Mode) :-
		get_json(URL, Parsed, HTTPOptions),
		catch(
			(	ensure_public_jwks(Parsed),
				(	Mode = prepare(PublicKeys) ->
					jwt_jwks(codes)::validate(Parsed, JWKSet, PublicKeys)
				;	jwt_jwks(codes)::validate(Parsed, JWKSet)
				)
			),
			Error,
			jwks_error(Error)
		).

	jwks_error(error(domain_error(Domain, Parsed), Context)) :-
		(	Domain == jwt_jwks; Domain == jwt_json_object),
		^^public_json(Parsed, JSON),
		throw(error(domain_error(Domain, JSON), Context)).
	jwks_error(Error) :-
		throw(Error).

	ensure_public_jwks(Parsed) :-
		% Check the wire types before key selection compares atom identifiers.
		(	^^parsed_member(keys, Parsed, Keys),
			valid(Keys) ->
			true
		;	domain_error(jwt_jwks, Parsed)
		),
		(	member(Key, Keys), non_public_jwk(Key) ->
			domain_error(open_id_jwks, non_public_key)
		;	member(Key, Keys), ^^parsed_member(kid, Key, Id), Id \= codes(_) ->
			domain_error(jwt_jwks, Parsed)
		;	true
		).

	non_public_jwk(Key) :-
		^^parsed_text(oct, Type),
		^^parsed_member(kty, Key, Type).
	non_public_jwk(Key) :-
		member(Name, [k, d, p, q, dp, dq, qi, oth]),
		^^parsed_member(Name, Key, _).

	jwks_request(Provider, jwks_request(URL, HTTPOptions), Options) :-
		provider_required_property(Provider, jwks_uri, URL),
		http_options(URL, Options, HTTPOptions).

	exchange_code(Provider, Code, Session, Tokens, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		validate_session_issuer(Session, Provider),
		^^provider_property(Provider, token_endpoint, URL),
		session_property(Session, client_id, ClientId),
		session_property(Session, redirect_uri, RedirectURI),
		session_property(Session, code_verifier, Verifier),
		authorization_code_parameters(Code, RedirectURI, Verifier, ClientId, MergedOptions, Parameters),
		post_form_json(URL, Parameters, ClientId, JSON, MergedOptions),
		tokens(authorization_code, JSON, Tokens).

	validate_session_issuer(Session, Provider) :-
		(	nonvar(Session),
			Session = session(Properties),
			nonvar(Properties),
			^^option(issuer(Expected), Properties) ->
			provider_required_property(Provider, issuer, Issuer),
			(	Issuer == Expected ->
				true
			;	domain_error(open_id_session, issuer_mismatch(Expected, Issuer))
			)
		;	true
		).

	refresh_token(Provider, RefreshToken, Tokens, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		^^provider_property(Provider, token_endpoint, URL),
		required_option(client_id, MergedOptions, ClientId, open_id_refresh_token),
		refresh_token_parameters(RefreshToken, ClientId, MergedOptions, Parameters),
		post_form_json(URL, Parameters, ClientId, JSON, MergedOptions),
		tokens(refresh_token, JSON, Tokens).

	userinfo(Provider, AccessToken, Claims, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		provider_required_property(Provider, userinfo_endpoint, URL),
		userinfo_http_options(URL, AccessToken, MergedOptions, HTTPOptions),
		get_json(URL, Parsed, HTTPOptions),
		validate_userinfo(Parsed, MergedOptions),
		^^public_json(Parsed, Claims).

	validate_userinfo(Parsed, Options) :-
		(	^^parsed_member(sub, Parsed, Text) ->
			true
		;	domain_error(open_id_userinfo, missing(sub))
		),
		^^check_unique_members(codes, Parsed, open_id_userinfo),
		^^public_json(Text, Subject),
		(	^^nonempty_string(Text),
			^^option(expected_subject(Expected), Options, expected_subject(Subject)),
			Subject == Expected ->
			true
		;	domain_error(open_id_claim(sub), Subject)
		).

	get_json(URL, JSON, Options) :-
		raw_response_options(Options, HTTPOptions),
		http_client::get(URL, Response, HTTPOptions),
		response_json(Response, JSON).

	post_form_json(URL, Parameters, ClientId, JSON, Options) :-
		token_http_options(URL, ClientId, Options, HTTPOptions0),
		raw_response_options(HTTPOptions0, HTTPOptions),
		Body = content('application/x-www-form-urlencoded', form(Parameters)),
		http_client::post(URL, Body, Response, HTTPOptions),
		response_json(Response, JSON).

	% Request the original bytes only at dispatch, keeping caller properties
	% and the JWKS cache key independent of the internal JSON representation.
	raw_response_options([], [properties([response_body(raw)])]).
	raw_response_options([properties(Properties)| Options], [properties([response_body(raw)| Properties])| Options]) :-
		!.
	raw_response_options([Option| Options], [Option| Rest]) :-
		raw_response_options(Options, Rest).

	response_json(Response, JSON) :-
		status(Response, status(Code, _)),
		(	Code >= 200,
			Code =< 299 ->
			true
		;	domain_error(open_id_http_status, Code)
		),
		body(Response, Body),
		(	Body = content(MediaType, binary(Bytes)),
			json_media_type(MediaType),
			response_codes(Response, MediaType, Bytes, Codes) ->
			catch(
				json(list, dash, codes)::parse(codes(Codes), JSON),
				error(domain_error(json, codes(_)), _),
				domain_error(open_id_json_response, Body)
			)
		;	domain_error(open_id_json_response, Body)
		).

	response_codes(Response, MediaType, Bytes, Codes) :-
		(	http_core::property(Response, content_type(MediaType, Parameters)),
			member(charset-Charset, Parameters) ->
			http_core(codes)::parse_body(bytes(Bytes), 'text/plain', content(_, text(Codes)), [charset(Charset)])
		;	utf_8::bytes_to_codes(Bytes, Codes)
		).

	json_media_type('application/json').
	json_media_type('text/json').
	json_media_type(MediaType) :-
		sub_atom(MediaType, _, _, 0, '+json').

	authorization_code_parameters(Code, RedirectURI, Verifier, ClientId, Options, Parameters) :-
		Base = [
			grant_type-'authorization_code',
			code-Code,
			redirect_uri-RedirectURI,
			code_verifier-Verifier
		],
		client_authentication_parameters(ClientId, Options, AuthenticationParameters),
		append(Base, AuthenticationParameters, Parameters).

	refresh_token_parameters(RefreshToken, ClientId, Options, Parameters) :-
		Base = [
			grant_type-'refresh_token',
			refresh_token-RefreshToken
		],
		client_authentication_parameters(ClientId, Options, AuthenticationParameters),
		optional_scope_parameter(Options, ScopeParameters),
		append([Base, AuthenticationParameters, ScopeParameters], Parameters).

	tokens(Grant, Parsed, tokens(Properties)) :-
		^^check_unique_members(codes, Parsed, open_id_token_response),
		required_token_atom(access_token, Parsed, AccessToken),
		required_token_atom(token_type, Parsed, TokenType),
		(	Grant == authorization_code ->
			required_token_atom(id_token, Parsed, IDToken),
			IdTokenPairs = [id_token(IDToken)]
		;	optional_token_atom(id_token, Parsed, IdTokenPairs)
		),
		optional_token_atom(refresh_token, Parsed, RefreshTokenPairs),
		^^public_json(Parsed, JSON),
		optional_json_property(expires_in, Parsed, ExpiresInPairs),
		optional_json_property(scope, Parsed, ScopePairs),
		append([
			[access_token(AccessToken), token_type(TokenType)],
			IdTokenPairs, ExpiresInPairs, RefreshTokenPairs, ScopePairs,
			[raw(JSON)]
		], Properties).

	required_token_atom(Name, Parsed, Value) :-
		(	^^parsed_member(Name, Parsed, Field) ->
			token_atom(Name, Field, Value)
		;	domain_error(open_id_token_response, missing(Name))
		).

	optional_token_atom(Name, Parsed, Properties) :-
		(	^^parsed_member(Name, Parsed, Field) ->
			token_atom(Name, Field, Value),
			Term =.. [Name, Value],
			Properties = [Term]
		;	Properties = []
		).

	token_atom(Name, Field, Value) :-
		(	^^nonempty_string(Field) ->
			^^parsed_text(Value, Field)
		;	domain_error(open_id_token_response, invalid(Name))
		).

	optional_json_property(Name, JSON, [Term]) :-
		^^parsed_member(Name, JSON, Field),
		!,
		(	^^parsed_text(Atom, Field) ->
			Value = Atom
		;	^^public_json(Field, Value)
		),
		Term =.. [Name, Value].
	optional_json_property(_, _, []).

	session_property(session(Properties), Name, Value) :-
		Term =.. [Name, Value],
		^^option(Term, Properties),
		!.
	session_property(Session, Name, _) :-
		domain_error(open_id_session, missing(Session, Name)).

	provider_required_property(Provider, Name, Value) :-
		(	^^provider_property(Provider, Name, Value) ->
			true
		;	domain_error(open_id_provider, missing(Name))
		).

	required_option(Name, Options, Value, Domain) :-
		Term =.. [Name, Value],
		(	^^option(Term, Options) ->
			true
		;	domain_error(Domain, missing(Name))
		).

	client_authentication_parameters(ClientId, Options, Parameters) :-
		^^option(client_authentication(Authentication), Options),
		!,
		client_authentication_parameters_(Authentication, ClientId, Parameters).

	client_authentication_parameters_(none, ClientId, [client_id-ClientId]).
	client_authentication_parameters_(client_secret_post(Secret), ClientId, [client_id-ClientId, client_secret-Secret]).
	client_authentication_parameters_(client_secret_basic(_Secret), _ClientId, []).

	optional_scope_parameter(Options, [scope-Scope]) :-
		^^option(scope(Scope0), Options),
		!,
		^^space_atom(Scope0, Scope).
	optional_scope_parameter(_Options, []).

	token_http_options(URL, ClientId, Options, HTTPOptions) :-
		http_options(URL, Options, HTTPOptions0),
		client_authentication_headers(ClientId, Options, Headers),
		merge_required_headers(Headers, HTTPOptions0, HTTPOptions).

	userinfo_http_options(URL, AccessToken, Options, HTTPOptions) :-
		http_options(URL, Options, HTTPOptions0),
		bearer_authorization_header(AccessToken, Authorization),
		merge_required_headers([authorization-Authorization, accept-'application/json'], HTTPOptions0, HTTPOptions).

	client_authentication_headers(ClientId, Options, [authorization-Authorization]) :-
		^^option(client_authentication(client_secret_basic(Secret)), Options),
		!,
		basic_authorization_header(ClientId, Secret, Authorization).
	client_authentication_headers(_ClientId, _Options, []).

	basic_authorization_header(ClientId, Secret, Authorization) :-
		form_urlencoded_value(ClientId, EncodedClientId),
		form_urlencoded_value(Secret, EncodedSecret),
		atomic_list_concat([EncodedClientId, ':', EncodedSecret], Credentials),
		atom_codes(Credentials, Codes),
		generate(atom(Base64), Codes),
		atomic_list_concat(['Basic ', Base64], Authorization).

	bearer_authorization_header(AccessToken, Authorization) :-
		atomic_list_concat(['Bearer ', AccessToken], Authorization).

	form_urlencoded_value(Value, EncodedValue) :-
		encode_body('application/x-www-form-urlencoded', [value-Value], Body, []),
		generate_body(atom(Query), Body, []),
		atom_concat('value=', EncodedValue, Query).

	merge_required_headers([], HTTPOptions, HTTPOptions) :-
		!.
	merge_required_headers(Headers, [], [headers(Headers)]) :-
		!.
	merge_required_headers(Headers, [headers(ExistingHeaders)| HTTPOptions], [headers(MergedHeaders)| HTTPOptions]) :-
		!,
		merge_header_lists(Headers, ExistingHeaders, MergedHeaders).
	merge_required_headers(Headers, [HTTPOption| HTTPOptions0], [HTTPOption| HTTPOptions]) :-
		merge_required_headers(Headers, HTTPOptions0, HTTPOptions).

	merge_header_lists([], ExistingHeaders, ExistingHeaders).
	merge_header_lists([Header| Headers], ExistingHeaders0, [Header| ExistingHeaders]) :-
		Header = Name-_,
		remove_header(ExistingHeaders0, Name, ExistingHeaders1),
		merge_header_lists(Headers, ExistingHeaders1, ExistingHeaders).

	remove_header([], _Name, []).
	remove_header([Name-_| Headers], Name, RemainingHeaders) :-
		!,
		remove_header(Headers, Name, RemainingHeaders).
	remove_header([Header| Headers], Name, [Header| RemainingHeaders]) :-
		remove_header(Headers, Name, RemainingHeaders).

	http_options(URL, Options, HTTPOptions) :-
		^^ensure_provider_endpoint(URL, Options),
		http_options_list(Options, HTTPOptions0),
		tls_connection_options(URL, Options, ConnectionOptions),
		(	ConnectionOptions == none ->
			HTTPOptions = HTTPOptions0
		;	HTTPOptions = [connection_options(ConnectionOptions)| HTTPOptions0]
		).

	http_options_list([], []).
	http_options_list([Option| Options], HTTPOptions) :-
		(	http_option(Option) ->
			HTTPOptions = [Option| HTTPOptionsTail],
			http_options_list(Options, HTTPOptionsTail)
		;	open_id_option(Option) ->
			http_options_list(Options, HTTPOptions)
		;	domain_error(open_id_client_option, Option)
		).

	http_option(headers(_)).
	http_option(query(_)).
	http_option(version(_)).
	http_option(properties(_)).

	open_id_option(allow_insecure_http(_)).
	open_id_option(client_authentication(_)).
	open_id_option(clock_skew(_)).
	open_id_option(now(_)).
	open_id_option(expected_audience(_)).
	open_id_option(expected_nonce(_)).
	open_id_option(expected_subject(_)).
	open_id_option(trusted_audiences(_)).
	open_id_option(client_id(_)).
	open_id_option(required_claims(_)).
	open_id_option(allow_algorithms(_)).
	open_id_option(code_verifier(_)).
	open_id_option(jwks_cache_ttl(_)).
	open_id_option(openssl_executable(_)).
	open_id_option(openssl_arguments(_)).
	open_id_option(refresh_on_unknown_kid(_)).
	open_id_option(scope(_)).
	open_id_option(server_name(_)).
	open_id_option(connection_options(_)).

	tls_connection_options(URL, Options, ConnectionOptions) :-
		(	^^https_url(URL) ->
			^^option(connection_options(Existing), Options, connection_options([])),
			tls_options(Options, TLSOptions),
			append(Existing, TLSOptions, ExtraOptions),
			ConnectionOptions = [connection_transport(tls), verify_peer(true)| ExtraOptions]
		;	^^option(connection_options(ConnectionOptions), Options) ->
			true
		;	ConnectionOptions = none
		).

	tls_options([], []).
	tls_options([Option| Options], TLSOptions) :-
		(	tls_option(Option),
			\+ connection_option_present(Option, Options) ->
			TLSOptions = [Option| TLSOptionsTail]
		;	TLSOptions = TLSOptionsTail
		),
		tls_options(Options, TLSOptionsTail).

	tls_option(openssl_executable(_)).
	tls_option(openssl_arguments(_)).
	tls_option(server_name(_)).

	connection_option_present(Option, Options) :-
		functor(Option, Name, _),
		member(connection_options(ConnectionOptions), Options),
		member(ConnectionOption, ConnectionOptions),
		functor(ConnectionOption, Name, _),
		!.

:- end_object.


:- object(open_id_client,
	extends(open_id_client(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default open_id_client object using atoms for JSON text.'
	]).

:- end_object.
