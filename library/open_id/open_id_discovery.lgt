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


:- object(open_id_discovery(_Representation_),
	imports(open_id_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'OpenID Provider discovery metadata helpers.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(discovery_url/2).
	:- mode(discovery_url(+atom, -atom), one_or_error).
	:- info(discovery_url/2, [
		comment is 'Builds the discovery metadata URL for an issuer.',
		argnames is ['Issuer', 'URL'],
		exceptions is [
			'``Issuer`` is a variable' - instantiation_error,
			'``Issuer`` is not an absolute HTTP(S) issuer URL without user information, a query, or a fragment' - domain_error(open_id_issuer, 'Issuer')
		]
	]).

	:- public(provider/3).
	:- mode(provider(+atom, +term, -compound), one_or_error).
	:- info(provider/3, [
		comment is 'Builds validated provider metadata from discovery JSON using default options.',
		argnames is ['ExpectedIssuer', 'JSON', 'Provider'],
		exceptions is [
			'The discovered issuer does not match ``ExpectedIssuer``' - domain_error(open_id_issuer, 'Issuer'),
			'A provider metadata member is repeated' - domain_error(open_id_provider, duplicate('Name')),
			'A required provider metadata member is missing' - domain_error(open_id_provider, missing('Name')),
			'A provider metadata member has an invalid value' - domain_error(open_id_provider, invalid('Name')),
			'A provider metadata URL is not secure' - domain_error(open_id_provider_metadata_url, 'URL')
		]
	]).

	:- public(provider/4).
	:- mode(provider(+atom, +term, -compound, +list(compound)), one_or_error).
	:- info(provider/4, [
		comment is 'Builds validated provider metadata from discovery JSON using the given options.',
		argnames is ['ExpectedIssuer', 'JSON', 'Provider', 'Options'],
		exceptions is [
			'``Options`` is a variable or a partial list' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The discovered issuer does not match ``ExpectedIssuer``' - domain_error(open_id_issuer, 'Issuer'),
			'A provider metadata member is repeated' - domain_error(open_id_provider, duplicate('Name')),
			'A required provider metadata member is missing' - domain_error(open_id_provider, missing('Name')),
			'A provider metadata member has an invalid value' - domain_error(open_id_provider, invalid('Name')),
			'A provider metadata URL is not secure' - domain_error(open_id_provider_metadata_url, 'URL')
		]
	]).

	:- public(property/3).
	:- mode(property(+compound, +atom, -term), zero_or_one).
	:- info(property/3, [
		comment is 'Looks up a property in validated provider metadata.',
		argnames is ['Provider', 'Name', 'Value']
	]).

	:- uses(list, [
		append/2, member/2
	]).

	:- uses(type, [
		valid/2
	]).

	discovery_url(Issuer, URL) :-
		validate_issuer(Issuer),
		strip_trailing_slash(Issuer, NormalizedIssuer),
		atom_concat(NormalizedIssuer, '/.well-known/openid-configuration', URL).

	provider(ExpectedIssuer, JSON, Provider) :-
		provider(ExpectedIssuer, JSON, Provider, []).

	provider(ExpectedIssuer, JSON, Provider, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		^^check_unique_members(_Representation_, JSON, open_id_provider),
		required_member(issuer, JSON, IssuerText),
		protocol_atom(issuer, IssuerText, Issuer),
		(	Issuer == ExpectedIssuer ->
			true
		;	domain_error(open_id_issuer, Issuer)
		),
		validate_issuer(Issuer),
		^^ensure_secure_url(open_id_issuer, Issuer, MergedOptions),
		required_url(authorization_endpoint, JSON, AuthorizationEndpoint, MergedOptions),
		required_url(token_endpoint, JSON, TokenEndpoint, MergedOptions),
		required_url(jwks_uri, JSON, JWKsURI, MergedOptions),
		optional_url_property(userinfo_endpoint, JSON, MergedOptions, UserInfoProperties),
		optional_url_property(end_session_endpoint, JSON, MergedOptions, EndSessionProperties),
		required_member(id_token_signing_alg_values_supported, JSON, Values),
		validate_signing_algorithms(Values, Algorithms),
		authorization_response_issuer_support(JSON, IssuerProperties),
		append(
			[
				[
					issuer(Issuer),
					authorization_endpoint(AuthorizationEndpoint),
					token_endpoint(TokenEndpoint),
					jwks_uri(JWKsURI)
				],
				UserInfoProperties,
				EndSessionProperties,
				IssuerProperties,
				[
					id_token_signing_alg_values_supported(Algorithms),
					raw(JSON)
				]
			],
			Properties
		),
		Provider = provider(Properties).

	property(Provider, Name, Value) :-
		^^provider_property(Provider, Name, Value).

	validate_issuer(Issuer) :-
		(	var(Issuer) ->
			instantiation_error
		;	atom(Issuer),
			url(atom)::parse(Issuer, [scheme(Scheme), authority(Authority)| _]),
			(Scheme == https; Scheme == http),
			\+ sub_atom(Authority, _, _, _, '@'),
			\+ sub_atom(Issuer, _, _, _, '?'),
			\+ sub_atom(Issuer, _, _, _, '#') ->
			true
		;	domain_error(open_id_issuer, Issuer)
		).

	required_member(Name, JSON, Value) :-
		(	^^json_member(Name, JSON, Value) ->
			true
		;	domain_error(open_id_provider, missing(Name))
		).

	required_url(Name, JSON, URL, Options) :-
		required_member(Name, JSON, Text),
		protocol_atom(Name, Text, URL),
		^^ensure_provider_endpoint(URL, Options).

	optional_url_property(Name, JSON, Options, [Property]) :-
		^^json_member(Name, JSON, Text),
		!,
		protocol_atom(Name, Text, URL),
		^^ensure_provider_endpoint(URL, Options),
		Property =.. [Name, URL].
	optional_url_property(_, _, _, []).

	protocol_atom(Name, Text, Atom) :-
		(	^^json_text(Atom, Text) ->
			true
		;	domain_error(open_id_provider, invalid(Name))
		).

	signing_algorithms([], []).
	signing_algorithms([Text| Texts], [Algorithm| Algorithms]) :-
		Text \== {}, Text \== [],
		^^json_text(Algorithm, Text),
		signing_algorithms(Texts, Algorithms).

	validate_signing_algorithms(Values, Algorithms) :-
		(	valid(list, Values),
			signing_algorithms(Values, Algorithms),
			member('RS256', Algorithms) ->
			true
		;	domain_error(open_id_provider, invalid(id_token_signing_alg_values_supported))
		).

	authorization_response_issuer_support(JSON, Properties) :-
		(	^^json_member(authorization_response_iss_parameter_supported, JSON, Value) ->
			(	Value == @true ->
				Properties = [authorization_response_iss_parameter_supported(true)]
			;	Value == @false ->
				Properties = [authorization_response_iss_parameter_supported(false)]
			;	domain_error(open_id_provider, invalid(authorization_response_iss_parameter_supported))
			)
		;	Properties = []
		).

	strip_trailing_slash(Issuer, NormalizedIssuer) :-
		atom_concat(NormalizedIssuer, '/', Issuer),
		!,
		strip_trailing_slash(NormalizedIssuer, NormalizedIssuer0),
		NormalizedIssuer = NormalizedIssuer0.
	strip_trailing_slash(Issuer, Issuer).

:- end_object.


:- object(open_id_discovery,
	extends(open_id_discovery(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default open_id_discovery object using atoms for JSON text.'
	]).

:- end_object.
