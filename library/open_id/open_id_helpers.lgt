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


:- category(open_id_helpers(_Representation_),
	extends([options, http_origin_site_helpers, jwt_json(_Representation_)])).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Internal shared helpers for the open_id library.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- protected(public_json/2).
	:- mode(public_json(+term, -term), one).
	:- info(public_json/2, [
		comment is 'Converts a parsed response to the caller JSON representation.',
		argnames is ['Parsed', 'JSON']
	]).

	:- protected(json_error/1).
	:- mode(json_error(+term), error).
	:- info(json_error/1, [
		comment is 'Rethrows errors after converting JSON culprits to the caller representation. Other errors are rethrown unchanged.',
		argnames is ['Error'],
		exceptions is [
			'A JWT header, JWK Set, key, JSON object, or claim has an invalid value' - domain_error('Domain', 'Value'),
			'No compatible key exists for the JWT header' - existence_error(jwt_jwk, 'Header'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time')
		]
	]).

	:- protected(check_representation/0).
	:- mode(check_representation, one_or_error).
	:- info(check_representation/0, [
		comment is 'Checks the JSON text representation parameter.',
		exceptions is [
			'``Representation`` is a variable' - instantiation_error,
			'``Representation`` is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(open_id_text_representation, 'Representation')
		]
	]).

	:- protected(check_unique_members/3).
	:- mode(check_unique_members(+atom, +term, +atom), one_or_error).
	:- info(check_unique_members/3, [
		comment is 'Rejects repeated top-level names in a JSON object.',
		argnames is ['Representation', 'Object', 'Domain'],
		exceptions is [
			'A member name occurs more than once' - domain_error('Domain', duplicate('Name'))
		]
	]).

	:- protected(nonempty_string/1).
	:- mode(nonempty_string(+term), zero_or_one).
	:- info(nonempty_string/1, [
		comment is 'Checks that a parsed JSON value is a non-empty string.',
		argnames is ['Value']
	]).

	:- protected(parsed_text/2).
	:- mode(parsed_text(+atom, -term), one).
	:- mode(parsed_text(-atom, +term), zero_or_one).
	:- info(parsed_text/2, [
		comment is 'Converts between a protocol atom and a JSON string during validation.',
		argnames is ['Atom', 'Text']
	]).

	:- protected(parsed_member/3).
	:- mode(parsed_member(+atom, +term, -term), zero_or_one).
	:- info(parsed_member/3, [
		comment is 'Looks up an atom name in a JSON object during validation.',
		argnames is ['Name', 'Object', 'Value']
	]).

	:- protected(provider_property/3).
	:- mode(provider_property(+compound, +atom, -term), zero_or_one).
	:- info(provider_property/3, [
		comment is 'Looks up a property in a provider metadata compound term.',
		argnames is ['Provider', 'Name', 'Value']
	]).

	:- protected(provider_property_default/4).
	:- mode(provider_property_default(+compound, +atom, +term, -term), one).
	:- info(provider_property_default/4, [
		comment is 'Returns a provider metadata property or a default when the property is absent.',
		argnames is ['Provider', 'Name', 'Default', 'Value']
	]).

	:- protected(normalize_options_term/2).
	:- mode(normalize_options_term(+term, -list(compound)), one).
	:- info(normalize_options_term/2, [
		comment is 'Normalizes either a direct options list or a named options wrapper term.',
		argnames is ['NameOptions', 'Options']
	]).

	:- protected(query_atom/2).
	:- mode(query_atom(+list(pair), -atom), one_or_error).
	:- info(query_atom/2, [
		comment is 'Encodes query parameters as a URL query atom.',
		argnames is ['Pairs', 'Query'],
		exceptions is [
			'The HTTP body sink is a variable' - instantiation_error,
			'The HTTP body sink is not a valid sink term' - domain_error(http_sink, 'Sink'),
			'``Pairs`` cannot be represented as an HTTP form body' - domain_error(http_body, 'Body')
		]
	]).

	:- protected(space_atom/2).
	:- mode(space_atom(+term, -atom), one_or_error).
	:- info(space_atom/2, [
		comment is 'Converts an atom or list of atoms into a space-separated atom.',
		argnames is ['Value', 'Atom'],
		exceptions is [
			'``Value`` is neither an atom nor a list of atoms' - domain_error(open_id_space_separated_atom, 'Value')
		]
	]).

	:- protected(url_scheme/2).
	:- mode(url_scheme(+atom, -atom), zero_or_one).
	:- info(url_scheme/2, [
		comment is 'Extracts the scheme from an absolute URL atom.',
		argnames is ['URL', 'Scheme']
	]).

	:- protected(https_url/1).
	:- mode(https_url(+atom), zero_or_one).
	:- info(https_url/1, [
		comment is 'Succeeds when the URL uses the https scheme.',
		argnames is ['URL']
	]).

	:- protected(localhost_http_url/1).
	:- mode(localhost_http_url(+atom), zero_or_one).
	:- info(localhost_http_url/1, [
		comment is 'Succeeds when the URL uses http for a localhost or loopback host.',
		argnames is ['URL']
	]).

	:- protected(ensure_absolute_url/2).
	:- mode(ensure_absolute_url(+atom, +atom), one_or_error).
	:- info(ensure_absolute_url/2, [
		comment is 'Validates that a value is an absolute URL for the given domain label.',
		argnames is ['Domain', 'URL'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is not an absolute URL atom' - domain_error('Domain', 'URL')
		]
	]).

	:- protected(ensure_secure_url/3).
	:- mode(ensure_secure_url(+atom, +atom, +list(compound)), one_or_error).
	:- info(ensure_secure_url/3, [
		comment is 'Validates that a URL uses https or an allowed localhost exception.',
		argnames is ['Domain', 'URL', 'Options'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is not an absolute URL atom' - domain_error('Domain', 'URL'),
			'``URL`` is not secure and is not an allowed localhost HTTP URL' - domain_error('Domain', 'URL')
		]
	]).

	:- protected(ensure_provider_endpoint/2).
	:- mode(ensure_provider_endpoint(+atom, +list(compound)), one_or_error).
	:- info(ensure_provider_endpoint/2, [
		comment is 'Checks that a provider endpoint URL has no fragment and uses HTTPS or explicitly allowed loopback HTTP.',
		argnames is ['URL', 'Options'],
		exceptions is [
			'``URL`` is a variable' - instantiation_error,
			'``URL`` is invalid, uses a disallowed scheme or host, or contains a fragment' - domain_error(open_id_provider_metadata_url, 'URL')
		]
	]).

	:- protected(atom_bytes/2).
	:- mode(atom_bytes(+atom, -list(byte)), one).
	:- mode(atom_bytes(-atom, +list(byte)), one).
	:- info(atom_bytes/2, [
		comment is 'Converts between an atom and its byte list representation.',
		argnames is ['Atom', 'Bytes']
	]).

	:- protected(bytes_atom/2).
	:- mode(bytes_atom(+list(byte), -atom), one).
	:- info(bytes_atom/2, [
		comment is 'Converts a byte list into an atom.',
		argnames is ['Bytes', 'Atom']
	]).

	:- protected(base64url_atom_bytes/2).
	:- mode(base64url_atom_bytes(+atom, -list(byte)), one_or_error).
	:- mode(base64url_atom_bytes(-atom, +list(byte)), one_or_error).
	:- info(base64url_atom_bytes/2, [
		comment is 'Converts between unpadded Base64URL atoms and byte lists.',
		argnames is ['Atom', 'Bytes'],
		exceptions is [
			'``Atom`` is a variable or the sink is a variable' - instantiation_error,
			'``Atom`` is neither a variable nor a valid Base64URL source term' - domain_error(base64url_source, codes('Codes')),
			'``Bytes`` cannot be encoded in the requested Base64URL sink representation' - domain_error(base64url_sink, codes('Codes')),
			'``Atom`` contains Base64URL data with characters outside the Base64URL alphabet' - representation_error(base64)
		]
	]).

	:- protected(append_query/3).
	:- mode(append_query(+atom, +atom, -atom), one).
	:- info(append_query/3, [
		comment is 'Appends a query atom to an endpoint URL, preserving any existing query.',
		argnames is ['Endpoint', 'Query', 'URL']
	]).

	:- uses(list, [
		member/2, memberchk/2, occurrences/2, valid/1
	]).

	:- uses(user, [
		atomic_list_concat/3
	]).

	:- uses(type, [
		valid/2
	]).

	public_json(Parsed, JSON) :-
		(	Parsed == json([]) ->
			JSON = {}
		;	Parsed = json(Pairs) ->
			public_members(Pairs, Members),
			JSON = {Members}
		;	Parsed = [Head| Tail] ->
			public_json(Head, Value),
			public_json(Tail, Values),
			JSON = [Value| Values]
		;	^^convert_json(codes, _Representation_, Parsed, JSON)
		).

	public_members([Key-Value| Pairs], Members) :-
		^^convert_json(codes, _Representation_, Key, Name),
		public_json(Value, Converted),
		(	Pairs == [] ->
			Members = Name-Converted
		;	Members = (Name-Converted, Rest),
			public_members(Pairs, Rest)
		).

	json_error(error(domain_error(Domain, Parsed), Context)) :-
		(	Domain == jwt_header; Domain == jwt_json_object; Domain == jwt_jwk_public_key;
			Domain == jwt_jwks;
			Domain = open_id_claim(_); Domain = jwt_claim(_)
		),
		^^convert_json(codes, _Representation_, Parsed, Value),
		throw(error(domain_error(Domain, Value), Context)).
	json_error(error(existence_error(jwt_jwk, Parsed), Context)) :-
		^^convert_json(codes, _Representation_, Parsed, Value),
		throw(error(existence_error(jwt_jwk, Value), Context)).
	json_error(error(type_error(time_number, Name-Parsed), Context)) :-
		^^convert_json(codes, _Representation_, Parsed, Value),
		throw(error(type_error(time_number, Name-Value), Context)).
	json_error(Error) :-
		throw(Error).

	check_unique_members(Representation, Object, Domain) :-
		(	^^json_object_pairs(Object, Pairs),
			valid(Pairs),
			findall(Name, (member(Pair, Pairs), ^^pair_key_value(Pair, Name, _)), Names),
			occurrences(Names, Counts),
			member(Key-Count, Counts), Count > 1 ->
			^^convert_json(Representation, atom, Key, Duplicate),
			domain_error(Domain, duplicate(Duplicate))
		;	true
		).

	check_representation :-
		(	var(_Representation_) ->
			instantiation_error
		;	_Representation_ == atom ->
			true
		;	_Representation_ == codes ->
			true
		;	_Representation_ == chars ->
			true
		;	domain_error(open_id_text_representation, _Representation_)
		).

	valid_option(allow_insecure_http(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(client_authentication(Authentication)) :-
		ground(Authentication),
		valid_client_authentication(Authentication).
	valid_option(clock_skew(ClockSkew)) :-
		number(ClockSkew),
		ClockSkew >= 0.
	valid_option(now(Now)) :-
		number(Now).
	valid_option(expected_audience(Audience)) :-
		atom(Audience).
	valid_option(expected_nonce(Nonce)) :-
		atom(Nonce).
	valid_option(expected_subject(Subject)) :-
		^^json_string(Subject),
		\+ ^^json_text('', Subject).
	valid_option(trusted_audiences(Audiences)) :-
		valid(list(atom), Audiences).
	valid_option(client_id(ClientId)) :-
		atom(ClientId).
	valid_option(required_claims(RequiredClaims)) :-
		valid(list(atom), RequiredClaims).
	valid_option(allow_algorithms(Algorithms)) :-
		valid(Algorithms),
		valid_id_token_algorithms(Algorithms).
	valid_option(code_verifier(Verifier)) :-
		atom(Verifier).
	valid_option(jwks_cache_ttl(TTL)) :-
		number(TTL),
		TTL >= 0.
	valid_option(openssl_executable(Executable)) :-
		atom(Executable).
	valid_option(openssl_arguments(Arguments)) :-
		valid(Arguments).
	valid_option(refresh_on_unknown_kid(Boolean)) :-
		once((Boolean == true; Boolean == false)).
	valid_option(server_name(ServerName)) :-
		atom(ServerName).
	valid_option(connection_options(ConnectionOptions)) :-
		valid(ConnectionOptions).
	valid_option(headers(Headers)) :-
		valid(Headers).
	valid_option(query(Query)) :-
		valid(Query).
	valid_option(scope(Scope)) :-
		(	atom(Scope) ->
			true
		;	valid(list(atom), Scope)
		).
	valid_option(version(http(Major, Minor))) :-
		integer(Major),
		Major >= 0,
		integer(Minor),
		Minor >= 0.
	valid_option(properties(Properties)) :-
		valid(Properties).
	valid_option(state(State)) :-
		atom(State).
	valid_option(nonce(Nonce)) :-
		atom(Nonce).
	valid_option(provider(Properties)) :-
		valid(Properties).
	valid_option(session(Properties)) :-
		valid(Properties).
	valid_option(allow_fragment_response(Boolean)) :-
		once((Boolean == true; Boolean == false)).

	default_option(allow_insecure_http(false)).
	default_option(client_authentication(none)).
	default_option(clock_skew(60)).
	default_option(jwks_cache_ttl(3600)).
	default_option(refresh_on_unknown_kid(true)).
	default_option(required_claims([])).
	default_option(trusted_audiences([])).
	default_option(allow_algorithms(['RS256', 'ES256'])).

	:- protected(id_token_algorithm/1).
	:- mode(id_token_algorithm(+atom), zero_or_one).
	:- info(id_token_algorithm/1, [
		comment is 'Checks whether an algorithm is supported for OpenID ID-token verification.',
		argnames is ['Algorithm']
	]).

	id_token_algorithm('RS256').
	id_token_algorithm('ES256').

	valid_id_token_algorithms([]).
	valid_id_token_algorithms([Algorithm| Algorithms]) :-
		atom(Algorithm),
		id_token_algorithm(Algorithm),
		valid_id_token_algorithms(Algorithms).

	nonempty_string(codes([_| _])).

	parsed_text(Atom, codes(Codes)) :-
		atom_codes(Atom, Codes).

	parsed_member(Name, json(Pairs), Value) :-
		atom_codes(Name, Codes),
		memberchk(codes(Codes)-Value, Pairs).

	provider_property(provider(Properties), Name, Value) :-
		Term =.. [Name, Value],
		^^option(Term, Properties).

	provider_property_default(Provider, Name, Default, Value) :-
		(	provider_property(Provider, Name, Value0) ->
			Value = Value0
		;	Value = Default
		).

	normalize_options_term(NameOptions, Options) :-
		nonvar(NameOptions),
		NameOptions =.. [_Name, Options],
		!,
		(	valid(Options) ->
			true
		;	domain_error(open_id_options, Options)
		).
	normalize_options_term(Options, Options) :-
		valid(Options),
		!.
	normalize_options_term(Options, _) :-
		(	var(Options) ->
			instantiation_error
		;	domain_error(open_id_options, Options)
		).

	query_atom(Pairs, Query) :-
		http_core::encode_body('application/x-www-form-urlencoded', Pairs, Body, []),
		http_core::generate_body(atom(Query), Body, []).

	space_atom(Atom, Atom) :-
		atom(Atom),
		!.
	space_atom(List, Atom) :-
		valid(List),
		!,
		atomic_list_concat(List, ' ', Atom).
	space_atom(Term, _) :-
		domain_error(open_id_space_separated_atom, Term).

	url_scheme(URL, Scheme) :-
		url(atom)::parse(URL, Components),
		memberchk(scheme(Scheme), Components).

	https_url(URL) :-
		url_scheme(URL, https).

	localhost_http_url(URL) :-
		url_endpoint(URL, http, Host),
		loopback_host(Host).

	url_endpoint(URL, Scheme, Host) :-
		url(atom)::parse(URL, [scheme(Scheme), authority(Authority)| _]),
		atomic_list_concat([Scheme, Authority], '://', Origin),
		^^origin_endpoint(Origin, http_endpoint(Scheme, Host, _)).

	loopback_host(localhost).
	loopback_host('127.0.0.1').
	loopback_host('::1').

	ensure_absolute_url(Domain, URL) :-
		(	var(URL) ->
			instantiation_error
		;	atom(URL),
			url_scheme(URL, _) ->
			true
		;	domain_error(Domain, URL)
		).

	ensure_secure_url(Domain, URL, Options) :-
		(	var(URL) ->
			instantiation_error
		;	atom(URL),
			url_endpoint(URL, Scheme, Host),
			(	Scheme == https
			;	Scheme == http,
				loopback_host(Host),
				^^option(allow_insecure_http(true), Options)
			) ->
			true
		;	domain_error(Domain, URL)
		).

	ensure_provider_endpoint(URL, Options) :-
		ensure_secure_url(open_id_provider_metadata_url, URL, Options),
		(	\+ sub_atom(URL, _, _, _, '#') ->
			true
		;	domain_error(open_id_provider_metadata_url, URL)
		).

	atom_bytes(Atom, Bytes) :-
		atom_codes(Atom, Bytes).

	bytes_atom(Bytes, Atom) :-
		atom_codes(Atom, Bytes).

	base64url_atom_bytes(Atom, Bytes) :-
		atom(Atom),
		!,
		atom_codes(Atom, Codes),
		base64url_no_padding::parse(codes(Codes), Bytes).
	base64url_atom_bytes(Atom, Bytes) :-
		base64url_no_padding::generate(codes(Codes), Bytes),
		atom_codes(Atom, Codes).

	append_query(Endpoint, Query, URL) :-
		(	sub_atom(Endpoint, _, _, _, '?') ->
			atom_concat(Endpoint, '&', Prefix)
		;	atom_concat(Endpoint, '?', Prefix)
		),
		atom_concat(Prefix, Query, URL).

	valid_client_authentication(none).
	valid_client_authentication(client_secret_basic(Secret)) :-
		atom(Secret).
	valid_client_authentication(client_secret_post(Secret)) :-
		atom(Secret).

:- end_category.


:- category(open_id_helpers,
	extends(open_id_helpers(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default open_id_helpers category using atoms for JSON text.'
	]).

:- end_category.
