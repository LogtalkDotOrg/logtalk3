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


:- object(http_websocket_service_registry(_Representation_),
	extends(private::http_websocket_messages(_Representation_))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Session registry predicates for active WebSocket sessions and queued broadcast delivery.',
		parnames is ['Representation']
	]).

	:- public(open/1).
	:- mode(open(-compound), one).
	:- info(open/1, [
		comment is 'Opens a new empty WebSocket session registry.',
		argnames is ['Registry']
	]).

	:- public(close/1).
	:- mode(close(+compound), one_or_error).
	:- info(close/1, [
		comment is 'Closes a session registry and removes all registered sessions and queued messages.',
		argnames is ['Registry'],
		exceptions is [
			'``Registry`` is a variable' - instantiation_error,
			'``Registry`` is neither a variable nor an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Registry`` refers to a closed WebSocket service registry handle' - existence_error(http_websocket_service_registry, session_registry('RegistryId'))
		]
	]).

	:- public(register/2).
	:- mode(register(+compound, -compound), one_or_error).
	:- info(register/2, [
		comment is 'Registers a new active session in the given registry and returns its session identifier.',
		argnames is ['Registry', 'Session'],
		exceptions is [
			'``Registry`` is a variable' - instantiation_error,
			'``Registry`` is neither a variable nor an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Registry`` refers to a closed WebSocket service registry handle' - existence_error(http_websocket_service_registry, session_registry('RegistryId'))
		]
	]).

	:- public(unregister/2).
	:- mode(unregister(+compound, +compound), one_or_error).
	:- info(unregister/2, [
		comment is 'Removes a session from the given registry together with any queued outbound messages.',
		argnames is ['Registry', 'Session'],
		exceptions is [
			'``Registry`` is a variable' - instantiation_error,
			'``Registry`` is neither a variable nor an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Registry`` refers to a closed WebSocket service registry handle' - existence_error(http_websocket_service_registry, session_registry('RegistryId')),
			'``Session`` is a variable or is not a session for ``Registry``' - instantiation_error,
			'``Session`` is not a valid WebSocket service registry session handle' - domain_error(http_websocket_service_registry_session, 'Session'),
			'``Session`` is not registered in ``Registry``' - existence_error(http_websocket_service_registry_session, websocket_session('RegistryId', 'SessionId'))
		]
	]).

	:- public(session/2).
	:- mode(session(+compound, ?compound), zero_or_more).
	:- info(session/2, [
		comment is 'Enumerates active session identifiers registered in the given registry.',
		argnames is ['Registry', 'Session']
	]).

	:- public(sessions/2).
	:- mode(sessions(+compound, -list(compound)), one_or_error).
	:- info(sessions/2, [
		comment is 'Returns the list of active session identifiers registered in the given registry.',
		argnames is ['Registry', 'Sessions'],
		exceptions is [
			'``Registry`` is a variable' - instantiation_error,
			'``Registry`` is neither a variable nor an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Registry`` refers to a closed WebSocket service registry handle' - existence_error(http_websocket_service_registry, session_registry('RegistryId'))
		]
	]).

	:- public(session_count/2).
	:- mode(session_count(+compound, -integer), one_or_error).
	:- info(session_count/2, [
		comment is 'Returns the number of active sessions currently registered in the given registry.',
		argnames is ['Registry', 'Count'],
		exceptions is [
			'``Registry`` is a variable' - instantiation_error,
			'``Registry`` is neither a variable nor an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Registry`` refers to a closed WebSocket service registry handle' - existence_error(http_websocket_service_registry, session_registry('RegistryId'))
		]
	]).

	:- public(send/3).
	:- mode(send(+compound, +compound, +compound), one_or_error).
	:- info(send/3, [
		comment is 'Queues a normalized outbound message for the specified registered session.',
		argnames is ['Registry', 'Session', 'Message'],
		exceptions is [
			'``Registry`` is not an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Session`` is not a valid WebSocket service registry session handle' - domain_error(http_websocket_service_registry_session, 'Session'),
			'``Session`` is not registered in ``Registry``' - existence_error(http_websocket_service_registry_session, websocket_session('RegistryId', 'SessionId')),
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_service_registry_message, 'Message')
		]
	]).

	:- public(broadcast/2).
	:- mode(broadcast(+compound, +compound), one_or_error).
	:- info(broadcast/2, [
		comment is 'Queues a normalized outbound message for all currently registered sessions.',
		argnames is ['Registry', 'Message'],
		exceptions is [
			'``Registry`` is not an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_service_registry_message, 'Message')
		]
	]).

	:- public(broadcast_except/3).
	:- mode(broadcast_except(+compound, +compound, +compound), one_or_error).
	:- info(broadcast_except/3, [
		comment is 'Queues a normalized outbound message for all currently registered sessions except the specified session.',
		argnames is ['Registry', 'Session', 'Message'],
		exceptions is [
			'``Registry`` is not an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Session`` is not a valid WebSocket service registry session handle' - domain_error(http_websocket_service_registry_session, 'Session'),
			'``Session`` is not registered in ``Registry``' - existence_error(http_websocket_service_registry_session, websocket_session('RegistryId', 'SessionId')),
			'``Message`` is not a valid normalized WebSocket message term' - domain_error(http_websocket_service_registry_message, 'Message')
		]
	]).

	:- public(take_pending/3).
	:- mode(take_pending(+compound, +compound, -list(compound)), one_or_error).
	:- info(take_pending/3, [
		comment is 'Removes and returns the queued outbound messages for the specified registered session.',
		argnames is ['Registry', 'Session', 'Messages'],
		exceptions is [
			'``Registry`` is not an open WebSocket service registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Session`` is not a valid WebSocket service registry session handle' - domain_error(http_websocket_service_registry_session, 'Session'),
			'``Session`` is not registered in ``Registry``' - existence_error(http_websocket_service_registry_session, websocket_session('RegistryId', 'SessionId'))
		]
	]).

	:- private(registry_seed_/1).
	:- dynamic(registry_seed_/1).
	:- mode(registry_seed_(?positive_integer), zero_or_one).
	:- info(registry_seed_/1, [
		comment is 'Last allocated registry identifier.',
		argnames is ['RegistryId']
	]).

	:- private(registry_state_/3).
	:- dynamic(registry_state_/3).
	:- mode(registry_state_(?positive_integer, ?atom, ?non_negative_integer), zero_or_more).
	:- info(registry_state_/3, [
		comment is 'Per-registry next session identifier state.',
		argnames is ['RegistryId', 'Representation', 'NextSessionId']
	]).

	:- protected(broadcast_prepared/3).
	:- mode(broadcast_prepared(+compound, +term, +compound), one_or_error).
	:- info(broadcast_prepared/3, [
		comment is 'Queues one already prepared outbound message for all recipients in the group.',
		argnames is ['Registry', 'Recipients', 'Prepared'],
		exceptions is [
			'``Registry`` is a variable' - instantiation_error,
			'``Registry`` is neither a variable nor a registry handle' - domain_error(http_websocket_service_registry, 'Registry'),
			'``Registry`` does not identify an open registry for this representation' - existence_error(http_websocket_service_registry, 'Registry')
		]
	]).

	:- protected(take_prepared/3).
	:- mode(take_prepared(+compound, +compound, -list(compound)), one_or_error).
	:- info(take_prepared/3, [
		comment is 'Removes and returns the prepared messages queued for a session in FIFO order.',
		argnames is ['Registry', 'Session', 'Messages'],
		exceptions is [
			'``Registry`` or ``Session`` is a variable' - instantiation_error,
			'``Registry`` or ``Session`` has an unexpected handle shape, or their registry IDs differ' - domain_error(http_websocket_service_registry_session, 'Session'),
			'``Session`` is not registered in ``Registry``' - existence_error(http_websocket_service_registry_session, 'Session')
		]
	]).

	:- private(registry_session_/3).
	:- dynamic(registry_session_/3).
	:- mode(registry_session_(?positive_integer, ?atom, ?positive_integer), zero_or_more).
	:- info(registry_session_/3, [
		comment is 'Registered sessions indexed by registry identifier.',
		argnames is ['RegistryId', 'Representation', 'SessionId']
	]).

	:- private(registry_message_/4).
	:- dynamic(registry_message_/4).
	:- mode(registry_message_(?positive_integer, ?atom, ?positive_integer, ?compound), zero_or_more).
	:- info(registry_message_/4, [
		comment is 'Queued entries in FIFO order, retaining the original message and its prepared wire payload.',
		argnames is ['RegistryId', 'Representation', 'SessionId', 'Entry']
	]).

	:- if(current_logtalk_flag(threads, supported)).
		:- synchronized([
			allocate_registry_id/1,
			open_registry/1,
			close_registry/1,
			register_session/2,
			unregister_session/2,
			queue_session_message/3,
			broadcast_prepared/3,
			take_pending_messages/4,
			current_sessions/2
		]).
	:- endif.

	:- uses(list, [
		length/2, member/2
	]).

	open(Registry) :-
		Representation = _Representation_,
		(	(Representation == atom; Representation == chars; Representation == codes) ->
			open_registry(Registry)
		;	domain_error(http_websocket_text_representation, Representation)
		).

	close(Registry) :-
		close_registry(Registry).

	register(Registry, Session) :-
		register_session(Registry, Session).

	unregister(Registry, Session) :-
		unregister_session(Registry, Session).

	session(Registry, Session) :-
		current_sessions(Registry, Sessions),
		member(Session, Sessions).

	sessions(Registry, Sessions) :-
		current_sessions(Registry, Sessions).

	session_count(Registry, Count) :-
		current_sessions(Registry, Sessions),
		length(Sessions, Count).

	send(Registry, Session, Message) :-
		prepare_registry_message(Message, Entry),
		queue_session_message(Registry, Session, Entry).

	broadcast(Registry, Message) :-
		prepare_registry_message(Message, Entry),
		broadcast_prepared(Registry, all, Entry).

	broadcast_except(Registry, Session, Message) :-
		prepare_registry_message(Message, Entry),
		broadcast_prepared(Registry, except(Session), Entry).

	take_pending(Registry, Session, Messages) :-
		take_pending_messages(Registry, Session, original, Messages).

	take_prepared(Registry, Session, Messages) :-
		take_pending_messages(Registry, Session, prepared, Messages).

	prepare_registry_message(Message, queued(Message, Prepared)) :-
		(	catch(^^prepare_message(Message, Prepared), _, fail) ->
			true
		;	domain_error(http_websocket_service_registry_message, Message)
		).

	broadcast_prepared(Registry, Recipients, Entry) :-
		find_sessions(Registry, Sessions),
		Registry = session_registry(RegistryId),
		broadcast_message(Sessions, RegistryId, Recipients, Entry).

	broadcast_message([], _RegistryId, _Recipients, _Message).
	broadcast_message([Session| Sessions], RegistryId, Recipients, Message) :-
		(	Recipients == except(Session) ->
			true
		;	Session = websocket_session(RegistryId, SessionId),
			enqueue_message(RegistryId, SessionId, Message)
		),
		broadcast_message(Sessions, RegistryId, Recipients, Message).

	allocate_registry_id(RegistryId) :-
		(	retract(registry_seed_(CurrentRegistryId)) ->
			RegistryId is CurrentRegistryId + 1
		;	RegistryId = 1
		),
		assertz(registry_seed_(RegistryId)).

	open_registry(session_registry(RegistryId)) :-
		allocate_registry_id(RegistryId),
		assertz(registry_state_(RegistryId, _Representation_, 0)).

	close_registry(Registry) :-
		nonvar(Registry),
		Registry = session_registry(RegistryId),
		!,
		(	retract(registry_state_(RegistryId, _Representation_, _NextSessionId)) ->
			retractall(registry_session_(RegistryId, _Representation_, _SessionId)),
			retractall(registry_message_(RegistryId, _Representation_, _SessionId, _Entry))
		;	existence_error(http_websocket_service_registry, session_registry(RegistryId))
		).
	close_registry(Registry) :-
		(	var(Registry) ->
			instantiation_error
		;	domain_error(http_websocket_service_registry, Registry)
		).

	register_session(Registry, websocket_session(RegistryId, SessionId)) :-
		nonvar(Registry),
		Registry = session_registry(RegistryId),
		!,
		(	retract(registry_state_(RegistryId, _Representation_, CurrentSessionId)) ->
			SessionId is CurrentSessionId + 1,
			assertz(registry_state_(RegistryId, _Representation_, SessionId)),
			assertz(registry_session_(RegistryId, _Representation_, SessionId))
		;	existence_error(http_websocket_service_registry, session_registry(RegistryId))
		).
	register_session(Registry, _Session) :-
		(	var(Registry) ->
			instantiation_error
		;	domain_error(http_websocket_service_registry, Registry)
		).

	unregister_session(Registry, Session) :-
		nonvar(Registry),
		nonvar(Session),
		Registry = session_registry(RegistryId),
		Session = websocket_session(RegistryId, SessionId),
		!,
		(	retract(registry_session_(RegistryId, _Representation_, SessionId)) ->
			retractall(registry_message_(RegistryId, _Representation_, SessionId, _Entry))
		;	existence_error(http_websocket_service_registry_session, websocket_session(RegistryId, SessionId))
		).
	unregister_session(Registry, Session) :-
		(	var(Registry) ->
			instantiation_error
		;	var(Session) ->
			instantiation_error
		;	domain_error(http_websocket_service_registry_session, Session)
		).

	queue_session_message(Registry, Session, Message) :-
		nonvar(Registry),
		nonvar(Session),
		Registry = session_registry(RegistryId),
		Session = websocket_session(RegistryId, SessionId),
		!,
		(	registry_session_(RegistryId, _Representation_, SessionId) ->
			enqueue_message(RegistryId, SessionId, Message)
		;	existence_error(http_websocket_service_registry_session, websocket_session(RegistryId, SessionId))
		).
	queue_session_message(Registry, Session, _Message) :-
		(	var(Registry) ->
			instantiation_error
		;	var(Session) ->
			instantiation_error
		;	domain_error(http_websocket_service_registry_session, Session)
		).

	enqueue_message(RegistryId, SessionId, Entry) :-
		assertz(registry_message_(RegistryId, _Representation_, SessionId, Entry)).

	take_pending_messages(Registry, Session, View, Messages) :-
		nonvar(Registry),
		nonvar(Session),
		Registry = session_registry(RegistryId),
		Session = websocket_session(RegistryId, SessionId),
		!,
		(	registry_session_(RegistryId, _Representation_, SessionId) ->
			(	registry_message_(RegistryId, _Representation_, SessionId, _) ->
				findall(Message, queued_message(RegistryId, SessionId, View, Message), Messages),
				retractall(registry_message_(RegistryId, _Representation_, SessionId, _))
			;	Messages = []
			)
		;	existence_error(http_websocket_service_registry_session, websocket_session(RegistryId, SessionId))
		).
	take_pending_messages(Registry, Session, _View, _Messages) :-
		(	var(Registry) ->
			instantiation_error
		;	var(Session) ->
			instantiation_error
		;	domain_error(http_websocket_service_registry_session, Session)
		).

	queued_message(RegistryId, SessionId, original, Message) :-
		registry_message_(RegistryId, _Representation_, SessionId, queued(Message, _)).
	queued_message(RegistryId, SessionId, prepared, Prepared) :-
		registry_message_(RegistryId, _Representation_, SessionId, queued(_, Prepared)).

	current_sessions(Registry, Sessions) :-
		find_sessions(Registry, Sessions).

	find_sessions(Registry, Sessions) :-
		nonvar(Registry),
		Registry = session_registry(RegistryId),
		!,
		(	registry_state_(RegistryId, _Representation_, _NextSessionId) ->
			findall(websocket_session(RegistryId, SessionId), registry_session_(RegistryId, _Representation_, SessionId), Sessions)
		;	existence_error(http_websocket_service_registry, session_registry(RegistryId))
		).
	find_sessions(Registry, _Sessions) :-
		(	var(Registry) ->
			instantiation_error
		;	domain_error(http_websocket_service_registry, Registry)
		).

:- end_object.


:- object(http_websocket_service_registry,
	extends(http_websocket_service_registry(atom))).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'WebSocket session registry using atom text.'
	]).

:- end_object.
