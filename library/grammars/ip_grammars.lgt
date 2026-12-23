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


:- object(ip_grammars(_Format_)).

	:- info([
		version is 0:3:0,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'IP address grammars.',
		parnames is ['Format']
	]).

	:- public(ipv4//1).
	:- mode_non_terminal(ipv4(?list(integer)), zero_or_one).
	:- info(ipv4//1, [
		comment is 'Parses an IPv4 network address in the format XXX.XXX.XXX.XXX where each XXX is an octet (i.e., an integer between 0 and 255).',
		argnames is ['Octets']
	]).

	:- public(ipv6//1).
	:- mode_non_terminal(ipv6(?list(integer)), zero_or_one).
	:- info(ipv6//1, [
		comment is 'Parses an IPv6 address into eight 16-bit integers. Accepts one to four hexadecimal digits per group, a single double colon replacing one or more zero groups, and a final dotted decimal IPv4 address.',
		argnames is ['Groups']
	]).

	:- public(ip_address//1).
	:- mode_non_terminal(ip_address(?list(byte)), zero_or_one).
	:- info(ip_address//1, [
		comment is 'Parses an IPv4 or IPv6 address into four or sixteen bytes in network order. Dotted decimal octets cannot have leading zeros.',
		argnames is ['Bytes']
	]).

	:- uses(number_grammars(_Format_), [
		natural//1, digit//1, dot//1, hex_digit//1
	]).

	ip_address(Bytes) -->
		ipv4(strict, Octets),
		!,
		{Bytes = Octets}.
	ip_address(Bytes) -->
		ipv6(Groups),
		{group_bytes(Groups, Bytes)}.

	group_bytes([], []).
	group_bytes([Group| Groups], [High,Low| Bytes]) :-
		High is Group >> 8,
		Low is Group mod 256,
		group_bytes(Groups, Bytes).

	ipv4(Octets) -->
		ipv4(natural, Octets).

	ipv4(Mode, [A,B,C,D]) -->
		octet(Mode, A), dot(_), octet(Mode, B), dot(_), octet(Mode, C), dot(_), octet(Mode, D).

	octet(natural, Octet) -->
		natural(Octet), {0 =< Octet, Octet =< 255}.
	% bound the decimal input before conversion and reject ambiguous octets
	octet(strict, Octet) -->
		digit(First),
		(	digit(Second) ->
			{First \== '0', First \== 0'0},
			(	digit(Third) ->
				{Digits = [First,Second,Third]}
			;	{Digits = [First,Second]}
			)
		;	{Digits = [First]}
		),
		{number(Digits, Octet), Octet =< 255}.

	ipv6(Groups) -->
		colon, !, colon,
		compressed(8, Groups).
	ipv6(Groups) -->
		groups(8, Groups, full, 0).

	% a dotted decimal tail occupies the last two groups
	groups(Slots, Groups, _, Left) -->
		{Slots >= 2},
		ipv4(strict, [A,B,C,D]), !,
		{High is A * 256 + B, Low is C * 256 + D, Groups = [High,Low], Left is Slots - 2}.
	groups(Slots, [Group| Groups], Mode, Left) -->
		{Slots > 0},
		group(Group),
		{Next is Slots - 1},
		(	colon ->
			(	colon ->
				{Mode == full, Left = 0},
				compressed(Next, Groups)
			;	groups(Next, Groups, Mode, Left)
			)
		;	{Groups = [], Left = Next}
		).

	% reserve at least one group for the double colon:
	% the suffix cannot contain another double colon
	compressed(Slots, Groups) -->
		{Slots > 0, Available is Slots - 1},
		(	groups(Available, Suffix, suffix, Left) ->
			{Zeros is Left + 1, fill_zeros(Zeros, Suffix, Groups)}
		;	{fill_zeros(Slots, [], Groups)}
		).

	fill_zeros(0, Suffix, Suffix) :-
		!.
	fill_zeros(Count, Suffix, [0| Groups]) :-
		Next is Count - 1,
		fill_zeros(Next, Suffix, Groups).

	group(Value) -->
		hex_digit(First), more_hex_digits(3, Rest),
		{	_Format_ == chars ->
			number_chars(Value, ['0','x',First| Rest])
		;	number_codes(Value, [0'0,0'x,First| Rest])
		}.

	more_hex_digits(Count, [Digit| Digits]) -->
		{Count > 0}, hex_digit(Digit), !,
		{Next is Count - 1},
		more_hex_digits(Next, Digits).
	more_hex_digits(_, []) -->
		[].

	number(Digits, Value) :-
		(	_Format_ == chars ->
			number_chars(Value, Digits)
		;	number_codes(Value, Digits)
		).

	colon -->
		colon(_Format_).

	colon(chars) -->
		[':'].
	colon(codes) -->
		[0':].

:- end_object.
