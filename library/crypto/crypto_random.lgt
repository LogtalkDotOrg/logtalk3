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


:- object(crypto_random,
	extends(random(xoshiro128pp))).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Independent pseudo-random generator for the ``crypto::random_bytes/2`` fallback. Its seed is derived from timing samples and the process ID when available. It is not cryptographically secure.',
		see_also is [crypto, secure_random]
	]).

	:- initialization(initialize_fallback).

	:- uses(list, [
		append/2
	]).

	:- uses(os, [
		cpu_time/1, pid/1, wall_time/1
	]).

	initialize_fallback :-
		catch(pid(PID), not_available(pid/1), PID = 0),
		number_codes(PID, Initial),
		fallback_samples(8, Initial, Bytes),
		(	current_prolog_flag(bounded, false) ->
			byte_order::bytes_to_integer(little, Bytes, Integer)
		;	% Leave room for multiplication by 17 in randomize/1.
			current_prolog_flag(max_integer, Maximum),
			Limit is Maximum // 17,
			seed_size(Limit, 0, Size),
			byte_order::bytes_to_integer(little, Size, Bytes, Integer, _)
		),
		Seed is max(1, Integer),
		::randomize(Seed).

	% Interleave sampling and hashing so later samples include timing
	% variations during earlier rounds, even on relatively coarse clocks.
	fallback_samples(0, Seed, Seed) :-
		!.
	fallback_samples(Count, Previous, Seed) :-
		cpu_time(CPU),
		catch(wall_time(Wall), not_available(wall_time/1), Wall = 0),
		mix_fallback_sample(Previous, CPU, Wall, Next),
		Remaining is Count - 1,
		fallback_samples(Remaining, Next, Seed).

	% Keep the backend's numeric precision. Zero separates the fields.
	mix_fallback_sample(Previous, CPU, Wall, Next) :-
		number_codes(CPU, CPUCodes),
		number_codes(Wall, WallCodes),
		append([Previous, [0], CPUCodes, [0], WallCodes], Input),
		blake2s([], 16)::digest(Input, Next).

	% Count the whole digest bytes that fit in the seed.
	seed_size(Limit, Count, Size) :-
		(	Limit >= 255, Count < 16 ->
			% Allow for the largest possible value of the low byte.
			NextLimit is (Limit - 255) >> 8,
			NextCount is Count + 1,
			seed_size(NextLimit, NextCount, Size)
		;	Size = Count
		).

:- end_object.
