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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:3:0,
		author is 'Paulo Moura',
		date is 2026-12-27,
		comment is 'Unit tests for the abolish_object/1 built-in predicate.'
	]).

	:- set_logtalk_flag(events, allow).

	throws(abolish_object_1_1, error(instantiation_error, logtalk(abolish_object(_), _))) :-
		% delay the error to runtime
		{abolish_object(_)}.

	throws(abolish_object_1_2, error(type_error(object_identifier, 1), logtalk(abolish_object(1), _))) :-
		% delay the error to runtime
		{abolish_object(1)}.

	throws(abolish_object_1_3, error(existence_error(object, non_exisiting_object), logtalk(abolish_object(non_exisiting_object), _))) :-
		% delay the error to runtime
		{abolish_object(non_exisiting_object)}.

	throws(abolish_object_1_4, error(permission_error(modify, static_object, logtalk), logtalk(abolish_object(logtalk), _))) :-
		% delay the error to runtime
		{abolish_object(logtalk)}.

	succeeds(abolish_object_1_5) :-
		create_object(Object, [], [], []),
		current_object(Object),
		abolish_object(Object),
		\+ current_object(Object).

	succeeds(abolish_object_1_6) :-
		create_object(a_object, [], [], []),
		current_object(a_object),
		abolish_object(a_object),
		\+ current_object(a_object).

	succeeds(abolish_object_1_7) :-
		create_object(Receiver, [], [public(ping/0)], [ping]),
		create_object(Monitor, [implements(monitoring)], [], [before(_,_,_), (after(_,_,_) :- fail)]),
		define_events(_, Receiver, ping, _, Monitor),
		current_event(before, Receiver, ping, _, Monitor),
		current_event(after, Receiver, ping, _, Monitor),
		\+ Receiver::ping,
		abolish_object(Monitor),
		\+ current_event(_, _, _, _, Monitor),
		Receiver::ping,
		abolish_object(Receiver).

	succeeds(abolish_object_1_8) :-
		create_object(monitor(_), [implements(monitoring)], [], [before(_,_,_), after(_,_,_)]),
		create_object(Other, [implements(monitoring)], [], [before(_,_,_), after(_,_,_)]),
		define_events(_, foo, bar, baz, monitor(one)),
		define_events(_, foo, bar, baz, monitor(two)),
		define_events(_, foo, bar, baz, Other),
		abolish_object(monitor(one)),
		\+ current_event(_, _, _, _, monitor(_)),
		current_event(before, foo, bar, baz, Other),
		current_event(after, foo, bar, baz, Other),
		abolish_object(Other).

	:- if(current_logtalk_flag(engines, supported)).

		:- threaded.

		succeeds(abolish_object_1_9) :-
			create_object(worker(_), [], [threaded], []),
			worker(two)<<threaded_engine_create(none, repeat, tag),
			worker(two)<<threaded_engine_next(tag, none),
			abolish_object(worker(one)),
			check_engines_destroyed(worker(_)).

		succeeds(abolish_object_1_10) :-
			create_object(owner(_), [], [threaded], []),
			owner(one)<<threaded_engine_create(one, repeat, tag),
			owner(two)<<threaded_engine_create(two, repeat, tag),
			abolish_object(owner(one)),
			check_engines_destroyed(owner(_)).

		succeeds(abolish_object_1_11) :-
			create_object(Object, [], [threaded], []),
			threaded_engine_create(caller, true, tag),
			Object<<threaded_engine_create(none, repeat, tag),
			abolish_object(Object),
			threaded_engine_next(tag, caller),
			threaded_engine_destroy(tag),
			check_engines_destroyed(Object).

		% recreate the object to check for stale registrations and pending messages
		check_engines_destroyed(Object) :-
			create_object(Object, [], [threaded], []),
			\+ (Object<<threaded_engine(_)),
			logtalk::entity_prefix(Object, Prefix),
			\+ thread_peek_message(Prefix, _),
			abolish_object(Object).

	:- endif.

:- end_object.
