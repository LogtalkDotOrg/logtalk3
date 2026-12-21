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


:- object(open_id_jwks_store,
	extends(protected::open_id_client(codes))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Shared JWKS entries with prepared public keys, refresh coordination, and key selection using json(list, dash, codes).'
	]).

	:- public(cached_jwks/3).
	:- mode(cached_jwks(+compound, +number, -term), one_or_error).
	:- info(cached_jwks/3, [
		comment is 'Returns the validated JWK Set for a prepared request. Reuses a live entry younger than ``TTL`` seconds when the request allows caching.',
		argnames is ['Request', 'TTL', 'JWKSet'],
		exceptions is [
			'The JWKS endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The JWKS endpoint response body is not valid JSON' - domain_error(open_id_json_response, 'Body'),
			'The JWK Set includes private or symmetric key material' - domain_error(open_id_jwks, non_public_key),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'The JWKS endpoint did not return a valid JWK Set' - domain_error(jwt_jwks, 'JWKSet')
		]
	]).

	:- public(select_keys/5).
	:- mode(select_keys(+compound, +compound, +term, +list(compound), -compound), one_or_error).
	:- info(select_keys/5, [
		comment is 'Selects prepared public keys by algorithm and optional key identifier in JWK Set order. The ``policy(TTL, Refresh)`` argument controls cache freshness and whether a key miss can trigger a refresh. Returns ``public_keys(Algorithm, PEMs)``.',
		argnames is ['Request', 'Policy', 'Header', 'JWTOptions', 'Keys'],
		exceptions is [
			'The JWT header lacks a valid ``alg`` member' - domain_error(jwt_header, 'Header'),
			'The JWT algorithm is unsupported or disallowed' - domain_error(jwt_algorithm, 'Algorithm'),
			'The JWKS endpoint returned a non-success status' - domain_error(open_id_http_status, 'Code'),
			'The JWKS endpoint response body is not valid JSON' - domain_error(open_id_json_response, 'Body'),
			'The JWK Set includes private or symmetric key material' - domain_error(open_id_jwks, non_public_key),
			'The JWK Set or one of its keys contains invalid or duplicate member names' - domain_error(jwt_json_object, 'Object'),
			'The JWKS endpoint did not return a valid JWK Set' - domain_error(jwt_jwks, 'JWKSet'),
			'No compatible key exists for the JWT header' - existence_error(jwt_jwk, 'Header')
		]
	]).

	:- public(clear/0).
	:- mode(clear, one).
	:- info(clear/0, [
		comment is 'Clears all cached JWK Sets, invalidates pending refreshes, and resets key miss cooldowns.'
	]).

	:- public(clear/1).
	:- mode(clear(+compound), one_or_error).
	:- info(clear/1, [
		comment is 'Clears cached JWK Sets, pending refresh registrations, and key miss cooldowns for all requests using the provider JWKS URI.',
		argnames is ['Provider'],
		exceptions is [
			'The provider metadata is missing the JWKS endpoint' - domain_error(open_id_provider, missing(jwks_uri))
		]
	]).

	:- private(cached_jwks_/4).
	:- dynamic(cached_jwks_/4).
	:- mode(cached_jwks_(?compound, ?integer, ?compound, ?compound), zero_or_more).
	:- info(cached_jwks_/4, [
		comment is 'Stores the refresh generation, ``lifetime(FetchedAt, ExpiresAt)``, and ``entry(JWKSet, PreparedKeys)`` for a cached request.',
		argnames is ['Request', 'Generation', 'Lifetime', 'Entry']
	]).

	:- private(active_refresh_/2).
	:- dynamic(active_refresh_/2).
	:- mode(active_refresh_(?compound, ?integer), zero_or_more).
	:- info(active_refresh_/2, [
		comment is 'Associates a request with the generation of its refresh in progress.',
		argnames is ['Request', 'Generation']
	]).

	:- private(waiting_/2).
	:- dynamic(waiting_/2).
	:- mode(waiting_(?integer, ?term), zero_or_more).
	:- info(waiting_/2, [
		comment is 'Records a message queue waiting for the outcome of a refresh generation.',
		argnames is ['Generation', 'Queue']
	]).

	:- private(generation_/1).
	:- dynamic(generation_/1).
	:- mode(generation_(-integer), one).
	:- info(generation_/1, [
		comment is 'Stores the last generation number allocated to a refresh.',
		argnames is ['Generation']
	]).

	:- private(last_key_miss_refresh_/2).
	:- dynamic(last_key_miss_refresh_/2).
	:- mode(last_key_miss_refresh_(?compound, ?number), zero_or_more).
	:- info(last_key_miss_refresh_/2, [
		comment is 'Records when a key miss last triggered a refresh for a request.',
		argnames is ['Request', 'TimeStamp']
	]).

	:- private(next_sweep_/1).
	:- dynamic(next_sweep_/1).
	:- mode(next_sweep_(-number), one).
	:- info(next_sweep_/1, [
		comment is 'Stores the next scheduled time to remove expired cache entries and key miss cooldowns.',
		argnames is ['TimeStamp']
	]).

	:- synchronized([
		select_jwks/3, finish_refresh/4, release_waiter/2, clear/0, clear/1
	]).

	generation_(0).
	next_sweep_(0).

	:- uses(os, [
		time_stamp/1
	]).
	:- uses(user, [
		setup_call_cleanup/3
	]).

	cached_jwks(Request, TTL, JWKSet) :-
		(	cacheable_request(Request) ->
			get_jwks(Request, fresh(TTL), _Generation, entry(JWKSet, _))
		;	^^fetch_jwks(Request, JWKSet)
		).

	select_keys(Request, policy(TTL, Refresh), Header, JWTOptions, Keys) :-
		jwt_jwa(codes)::header_algorithm(Header, Algorithm),
		jwt_jwa(codes)::allowed_algorithm(Algorithm, JWTOptions),
		% An absent kid leaves the identifier unrestricted.
		(	jwt_jwa(codes)::header_key_id(Header, Id) ->
			Identifier = kid(Id)
		;	true
		),
		(	cacheable_request(Request) ->
			get_jwks(Request, fresh(TTL), Generation, entry(_, Prepared))
		;	fetch_entry(Request, entry(_, Prepared)),
			Generation = uncached
		),
		(	matching_keys(Prepared, Algorithm, Identifier, Keys) ->
			true
		;	Refresh == true, Generation \== uncached,
			get_jwks(Request, newer(Generation, TTL), _, entry(_, NewPrepared)),
			matching_keys(NewPrepared, Algorithm, Identifier, Keys) ->
			true
		;	existence_error(jwt_jwk, Header)
		).

	% Eligibility was checked at fetch time. Preserve set order and repeated IDs.
	matching_keys(Prepared, Algorithm, Identifier, public_keys(Algorithm, PEMs)) :-
		findall(PEM, list::member(key(Algorithm, Identifier, PEM), Prepared), PEMs),
		PEMs = [_| _].

	fetch_entry(Request, entry(JWKSet, Prepared)) :-
		^^fetch_jwks(Request, JWKSet, prepare(Prepared)).

	clear :-
		retractall(cached_jwks_(_, _, _, _)),
		retractall(active_refresh_(_, _)),
		retractall(last_key_miss_refresh_(_, _)).

	clear(Provider) :-
		provider_required_property(Provider, jwks_uri, URI),
		retractall(cached_jwks_(jwks_request(URI, _), _, _, _)),
		retractall(active_refresh_(jwks_request(URI, _), _)),
		retractall(last_key_miss_refresh_(jwks_request(URI, _), _)).

	provider_required_property(Provider, Name, Value) :-
		(	^^provider_property(Provider, Name, Value) ->
			true
		;	domain_error(open_id_provider, missing(Name))
		).

	get_jwks(Request, Policy, Generation, JWKSet) :-
		setup_call_cleanup(
			select_jwks(Request, Policy, Decision),
			once(resolve_jwks(Decision, Request, Outcome)),
			finish_jwks(Decision, Request, Outcome)
		),
		jwks_outcome(Outcome, Generation, JWKSet).

	cacheable_request(jwks_request(URI, Options)) :-
		ground(jwks_request(URI, Options)),
		\+ list::member(headers([_| _]), Options),
		\+ list::member(properties([_| _]), Options).

	select_jwks(Request, Policy, Decision) :-
		time_stamp(Now),
		sweep_cache(Now),
		(	cached_jwks_(Request, Generation, Lifetime, JWKSet),
			cache_entry_live(Lifetime, Now),
			usable_entry(Policy, Generation, Lifetime, Now) ->
			Decision = ready(Generation, JWKSet)
		;	active_refresh_(Request, Generation) ->
			register_waiter(Generation, Queue),
			Decision = wait(Generation, Queue)
		;	allow_refresh(Policy, Request, Now, TTL) ->
			once(retract(generation_(Previous))),
			Generation is Previous + 1,
			assertz(generation_(Generation)),
			assertz(active_refresh_(Request, Generation)),
			Decision = refresh(Generation, TTL)
		;	Decision = deferred
		).

	usable_entry(fresh(TTL), _Generation, lifetime(FetchedAt, _ExpiresAt), Now) :-
		Now - FetchedAt < TTL.
	usable_entry(newer(Previous, _TTL), Generation, _Lifetime, _Now) :-
		Generation > Previous.

	cache_entry_live(lifetime(FetchedAt, ExpiresAt), Now) :-
		Now >= FetchedAt,
		Now < ExpiresAt.

	allow_refresh(fresh(TTL), _Request, _Now, TTL).
	allow_refresh(newer(_Previous, TTL), Request, Now, TTL) :-
		% Limit lookups triggered by key misses. TTL-based refreshes remain independent.
		expire_cooldowns(Now),
		\+ last_key_miss_refresh_(Request, _),
		findall(ActiveRequest, last_key_miss_refresh_(ActiveRequest, _), Cooldowns),
		list::length(Cooldowns, Count),
		cache_capacity(Capacity),
		Count < Capacity,
		assertz(last_key_miss_refresh_(Request, Now)).

	cooldown_live(Last, Now) :-
		Now >= Last,
		Now - Last < 30.

	cache_capacity(128).

	expire_cooldowns(Now) :-
		forall(
			(last_key_miss_refresh_(Request, Last), \+ cooldown_live(Last, Now)),
			retractall(last_key_miss_refresh_(Request, _))
		).

	sweep_cache(Now) :-
		(	next_sweep_(Next), Now >= Next - 1, Now < Next ->
			true
		;	forall(
				(cached_jwks_(Request, _, Lifetime, _), \+ cache_entry_live(Lifetime, Now)),
				retractall(cached_jwks_(Request, _, _, _))
			),
			expire_cooldowns(Now),
			NextSweep is Now + 1,
			retractall(next_sweep_(_)),
			assertz(next_sweep_(NextSweep))
		).

	resolve_jwks(ready(Generation, JWKSet), _Request, success(Generation, JWKSet)).
	resolve_jwks(wait(_Generation, Queue), _Request, Outcome) :-
		wait_for_refresh(Queue, Outcome).
	resolve_jwks(refresh(Generation, _TTL), Request, Outcome) :-
		catch(
			(	fetch_entry(Request, JWKSet) ->
				Outcome = success(Generation, JWKSet)
			;	Outcome = failure
			),
			Error,
			Outcome = exception(Error)
		).
	resolve_jwks(deferred, _Request, failure).

	finish_jwks(refresh(Generation, TTL), Request, Outcome) :-
		(	var(Outcome) -> Result = failure; Result = Outcome),
		finish_refresh(Request, Generation, TTL, Result).
	finish_jwks(wait(Generation, Queue), _Request, _Outcome) :-
		release_waiter(Generation, Queue).
	finish_jwks(ready(_Generation, _JWKSet), _Request, _Outcome).
	finish_jwks(deferred, _Request, _Outcome).

	finish_refresh(Request, Generation, TTL, Outcome) :-
		(	retract(active_refresh_(Request, Generation)),
			Outcome = success(Generation, JWKSet) ->
			retractall(cached_jwks_(Request, _, _, _)),
			store_jwks(TTL, Request, Generation, JWKSet)
		;	true
		),
		notify_waiters(Generation, Outcome).

	store_jwks(TTL, Request, Generation, JWKSet) :-
		(	TTL > 0 ->
			time_stamp(FetchedAt),
			sweep_cache(FetchedAt),
			findall(Cached, cached_jwks_(Cached, _, _, _), Entries),
			list::length(Entries, Count),
			cache_capacity(Capacity),
			(	Count >= Capacity ->
				once(retract(cached_jwks_(_, _, _, _)))
			;	true
			),
			ExpiresAt is FetchedAt + TTL,
			assertz(cached_jwks_(Request, Generation, lifetime(FetchedAt, ExpiresAt), JWKSet))
		;	true
		).

	:- if(current_logtalk_flag(threads, supported)).

		register_waiter(Generation, Queue) :-
			{message_queue_create(Queue)},
			assertz(waiting_(Generation, Queue)).

		wait_for_refresh(Queue, Outcome) :-
			{thread_get_message(Queue, Outcome)}.

		release_waiter(Generation, Queue) :-
			retractall(waiting_(Generation, Queue)),
			{message_queue_destroy(Queue)}.

		notify_waiters(Generation, Outcome) :-
			(	retract(waiting_(Generation, Queue)) ->
				{thread_send_message(Queue, Outcome)},
				notify_waiters(Generation, Outcome)
			;	true
			).

	:- else.

		register_waiter(_Generation, _Queue) :-
			fail.

		wait_for_refresh(_Queue, _Outcome) :-
			fail.

		release_waiter(_Generation, _Queue).

		notify_waiters(_Generation, _Outcome).

	:- endif.

	jwks_outcome(success(Generation, JWKSet), Generation, JWKSet).
	jwks_outcome(exception(Error), _Generation, _JWKSet) :-
		throw(Error).

:- end_object.


:- object(open_id_jwks_cache(_Representation_),
	imports(open_id_helpers(_Representation_))).

	:- info([
		version is 1:1:5,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'JWKS caching and key-rotation helpers.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(cached_jwks/3).
	:- mode(cached_jwks(+compound, -term, +list(compound)), one_or_error).
	:- info(cached_jwks/3, [
		comment is 'Returns a cached JWKS for a provider, refreshing it when the cache is stale or missing.',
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
		comment is 'Verifies an ID-token using cached JWKS data, refreshing the cache once when the token key identifier is unknown.',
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

	:- public(clear/0).
	:- mode(clear, one).
	:- info(clear/0, [
		comment is 'Clears all cached JWKS entries.'
	]).

	:- public(clear/1).
	:- mode(clear(+compound), one_or_error).
	:- info(clear/1, [
		comment is 'Clears the cached JWKS entry for a provider.',
		argnames is ['Provider'],
		exceptions is [
			'The provider metadata is missing a JWKS endpoint' - domain_error(open_id_provider, missing(jwks_uri))
		]
	]).

	cached_jwks(Provider, JWKSet, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		^^option(jwks_cache_ttl(TTL), MergedOptions),
		open_id_client(_Representation_)::jwks_request(Provider, Request, MergedOptions),
		catch(
			open_id_jwks_store::cached_jwks(Request, TTL, Parsed),
			Error,
			^^json_error(Error)
		),
		^^public_json(Parsed, JWKSet).

	verify_id_token(Token, Provider, Claims, Options) :-
		^^check_representation,
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		% Key selection uses the same representation as the shared cache.
		catch(
			open_id_jwt(codes)::verify_id_token_with_key_source(Token, Provider, Parsed, verification_keys(Provider, MergedOptions), MergedOptions),
			Error,
			^^json_error(Error)
		),
		^^convert_json(codes, _Representation_, Parsed, Claims).

	verification_keys(Provider, Options, Header, Signature, JWTOptions, Keys) :-
		open_id_jwt(codes)::check_id_token_signature(Header, Signature),
		^^option(jwks_cache_ttl(TTL), Options),
		^^option(refresh_on_unknown_kid(Refresh), Options),
		open_id_client(_Representation_)::jwks_request(Provider, Request, Options),
		open_id_jwks_store::select_keys(Request, policy(TTL, Refresh), Header, JWTOptions, Keys).

	clear :-
		open_id_jwks_store::clear.

	clear(Provider) :-
		open_id_jwks_store::clear(Provider).

:- end_object.


:- object(open_id_jwks_cache,
	extends(open_id_jwks_cache(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default open_id_jwks_cache object using atoms for JSON text.'
	]).

:- end_object.
