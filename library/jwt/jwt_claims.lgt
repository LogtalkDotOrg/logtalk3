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


:- object(jwt_claims(_Representation_),
	imports(jwt_helpers(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Reusable JWT registered-claim validation helpers.',
		parameters is [
			'Representation' - 'JSON text representation. Valid values are ``atom``, ``chars``, and ``codes``.'
		]
	]).

	:- public(validate_claims/3).
	:- mode(validate_claims(+term, +list(compound), +list(compound)), one_or_error).
	:- info(validate_claims/3, [
		comment is 'Validates JWT claims using registered-claim defaults, a policy list, and options.',
		argnames is ['Claims', 'Policy', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'A required claim is missing' - domain_error(jwt_claims, missing('Name')),
			'A claim has an invalid value' - domain_error(jwt_claim('Name'), 'Value'),
			'``Policy`` contains an invalid claim policy' - domain_error(jwt_claim_policy, 'Policy'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time'),
			'``Policy`` contains an invalid time-claim kind' - domain_error(jwt_time_claim_kind, 'Kind')
		]
	]).

	:- public(validate_claim/3).
	:- mode(validate_claim(+term, +compound, +list(compound)), one_or_error).
	:- info(validate_claim/3, [
		comment is 'Validates a single JWT claim policy against a claims JSON term.',
		argnames is ['Claims', 'ClaimPolicy', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'A required claim is missing' - domain_error(jwt_claims, missing('Name')),
			'A claim has an invalid value' - domain_error(jwt_claim('Name'), 'Value'),
			'``ClaimPolicy`` is not a valid claim policy' - domain_error(jwt_claim_policy, 'ClaimPolicy'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time'),
			'``ClaimPolicy`` contains an invalid time-claim kind' - domain_error(jwt_time_claim_kind, 'Kind')
		]
	]).

	:- public(claim/3).
	:- mode(claim(+term, +atom, -term), zero_or_one).
	:- info(claim/3, [
		comment is 'Looks up a claim value by name in a claims JSON term.',
		argnames is ['Claims', 'Name', 'Value']
	]).

	:- public(validate_verified_claims/3).
	:- mode(validate_verified_claims(+term, -term, +list(compound)), one_or_error).
	:- info(validate_verified_claims/3, [
		comment is 'Checks claims parsed using ``json(codes)`` after signature verification, converts them to the selected representation, and applies the already merged verification options.',
		argnames is ['ParsedClaims', 'Claims', 'Options'],
		exceptions is [
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option'),
			'A required claim is missing' - domain_error(jwt_claims, missing('Name')),
			'A claim has an invalid value' - domain_error(jwt_claim('Name'), 'Value'),
			'The ``claim_policy/1`` option contains an invalid claim policy' - domain_error(jwt_claim_policy, 'Policy'),
			'A time claim value is not a number' - type_error(time_number, 'Name'-'Time'),
			'A claim policy specifies an invalid time-claim kind' - domain_error(jwt_time_claim_kind, 'Kind')
		]
	]).

	:- uses(list, [
		member/2, valid/1 as is_list/1
	]).

	:- uses(os, [
		time_stamp/1
	]).

	validate_claims(Claims, Policy, Options) :-
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		validate_string_claims(Claims, supplied),
		validate_policies(Claims, Policy, MergedOptions).

	validate_verified_claims(ParsedClaims, Claims, Options) :-
		validate_string_claims(ParsedClaims, parsed),
		^^convert_json(codes, _Representation_, ParsedClaims, Claims),
		^^option(claim_policy(Policy), Options),
		validate_policies(Claims, Policy, Options).

	validate_policies(Claims, Policy, Options) :-
		validate_required_exp(Claims, Options),
		validate_required_claims(Claims, Options),
		validate_claim_policy(Policy, Claims, Options).

	validate_claim(Claims, ClaimPolicy, Options) :-
		^^check_options(Options),
		^^merge_options(Options, MergedOptions),
		(	ClaimPolicy = claim(Name, _),
			nonvar(Name),
			string_claim(Name) ->
			validate_string_claim(Claims, Name, supplied)
		;	true
		),
		validate_claim_(Claims, ClaimPolicy, MergedOptions).

	string_claim(iss).
	string_claim(sub).
	string_claim(jti).
	string_claim(aud).

	validate_string_claims(Claims, Source) :-
		forall(string_claim(Name), validate_string_claim(Claims, Name, Source)).

	validate_string_claim(Claims, Name, Source) :-
		(	Source == parsed ->
			Representation = codes
		;	Representation = _Representation_
		),
		(	jwt_claims(Representation)::claim(Claims, Name, Value),
			\+ valid_string_claim(Name, Value, Source) ->
			^^convert_json(Representation, _Representation_, Value, Culprit),
			domain_error(jwt_claim(Name), Culprit)
		;	true
		).

	valid_string_claim(_, Value, Source) :-
		claim_string(Source, Value).
	valid_string_claim(aud, Values, Source) :-
		Values = [_| _],
		is_list(Values),
		forall(member(Value, Values), claim_string(Source, Value)).

	% The JSON parser already validated the character codes in a token.
	claim_string(parsed, codes(_)).
	claim_string(supplied, Value) :-
		^^json_string(Value).

	:- meta_predicate(validate_claim_(*, *, *)).
	validate_claim_(Claims, claim(Name, required), _Options) :-
		!,
		required_claim(Name, Claims, _).
	validate_claim_(Claims, claim(Name, expected(Expected)), _Options) :-
		!,
		required_claim(Name, Claims, Value),
		(	Value == Expected ->
			true
		;	domain_error(jwt_claim(Name), Value)
		).
	validate_claim_(Claims, claim(Name, one_of(ExpectedValues)), _Options) :-
		!,
		required_claim(Name, Claims, Value),
		(	member(Value, ExpectedValues) ->
			true
		;	domain_error(jwt_claim(Name), Value)
		).
	validate_claim_(Claims, claim(Name, contains(Expected)), _Options) :-
		!,
		required_claim(Name, Claims, Value),
		validate_contains(Name, Value, Expected).
	validate_claim_(Claims, claim(Name, time(Kind)), Options) :-
		!,
		current_time(Options, Now),
		^^option(clock_skew(ClockSkew), Options),
		validate_time_claim(Name, Claims, Now, ClockSkew, Kind, Options).
	validate_claim_(Claims, claim(Name, custom(Verifier)), Options) :-
		!,
		required_claim(Name, Claims, Value),
		call(Verifier, Claims, Name, Value, Options).
	validate_claim_(_Claims, Policy, _Options) :-
		domain_error(jwt_claim_policy, Policy).

	claim(Claims, Name, Value) :-
		^^json_member(Name, Claims, Value).

	validate_required_exp(Claims, Options) :-
		(	^^option(allow_missing_exp(true), Options) ->
			(	^^json_member(exp, Claims, _) ->
				validate_claim_(Claims, claim(exp, time(expiration)), Options)
			;	true
			)
		;	validate_claim_(Claims, claim(exp, time(expiration)), Options)
		),
		!.

	validate_required_claims(Claims, Options) :-
		^^option(required_claims(RequiredClaims), Options),
		validate_required_claims_(RequiredClaims, Claims).

	validate_required_claims_([], _Claims).
	validate_required_claims_([Claim| Claims], JSON) :-
		(	^^json_member(Claim, JSON, _) ->
			validate_required_claims_(Claims, JSON)
		;	domain_error(jwt_claims, missing(Claim))
		).

	validate_claim_policy([], _Claims, _Options).
	validate_claim_policy([Policy| Policies], Claims, Options) :-
		validate_claim_(Claims, Policy, Options),
		validate_claim_policy(Policies, Claims, Options).

	required_claim(Name, Claims, Value) :-
		(	^^json_member(Name, Claims, Value) ->
			true
		;	domain_error(jwt_claims, missing(Name))
		).

	validate_contains(Name, Value, Expected) :-
		^^json_string(Value),
		!,
		(	Value == Expected ->
			true
		;	domain_error(jwt_claim(Name), Value)
		).
	validate_contains(_Name, Values, Expected) :-
		is_list(Values),
		member(Expected, Values),
		!.
	validate_contains(Name, Value, _) :-
		domain_error(jwt_claim(Name), Value).

	current_time(Options, Now) :-
		(	^^option(now(Now), Options) ->
			true
		;	time_stamp(Now)
		).

	validate_time_claim(Name, Claims, Now, ClockSkew, expiration, _Options) :-
		!,
		required_claim(Name, Claims, Time),
		validate_time_number(Name, Time),
		(	Now < Time + ClockSkew ->
			true
		;	domain_error(jwt_claim(Name), Time)
		).
	validate_time_claim(Name, Claims, Now, ClockSkew, not_before, _Options) :-
		!,
		required_claim(Name, Claims, Time),
		validate_time_number(Name, Time),
		(	Now + ClockSkew >= Time ->
			true
		;	domain_error(jwt_claim(Name), Time)
		).
	validate_time_claim(Name, Claims, Now, ClockSkew, issued_at, Options) :-
		!,
		required_claim(Name, Claims, Time),
		validate_time_number(Name, Time),
		(	Time =< Now + ClockSkew ->
			validate_max_age(Name, Time, Now, Options)
		;	domain_error(jwt_claim(Name), Time)
		).
	validate_time_claim(_Name, _Claims, _Now, _ClockSkew, Kind, _Options) :-
		domain_error(jwt_time_claim_kind, Kind).

	validate_max_age(Name, Time, Now, Options) :-
		(	^^option(max_age(MaxAge), Options) ->
			(	Now =< Time + MaxAge ->
				true
			;	domain_error(jwt_claim(Name), Time)
			)
		;	true
		).

	validate_time_number(Name, Time) :-
		(	number(Time) ->
			true
		;	type_error(time_number, Name-Time)
		).

:- end_object.


:- object(jwt_claims,
	extends(jwt_claims(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Default jwt_claims object using atoms for JSON text.'
	]).

:- end_object.
