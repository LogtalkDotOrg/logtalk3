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


:- object(collider).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Space objects collision predicates.'
	]).

	:- public(collide/2).

	collide(SpaceObject1, SpaceObject2) :-
		SpaceObject1::size(Size1),
		SpaceObject2::size(Size2),
		(	Size1 > 100,
			Size2 > 100 ->
			write('Big boom!\n')
		;	conforms_to_protocol(SpaceObject1, Type1),
			conforms_to_protocol(SpaceObject2, Type2),
			collide_with(Type1, Type2) ->
			true
		;	fail
		).

	:- public(collide_with/2).

	collide_with(asteroid, asteroid) :-
		write('a/a\n').
	collide_with(asteroid, spaceship) :-
		write('a/s\n').
	collide_with(spaceship, spaceship) :-
		write('s/s\n').
	collide_with(spaceship, asteroid) :-
		write('s/a\n').

:- end_object.


:- protocol(space_object).

	:- public(size/1).

:- end_protocol.


:- protocol(asteroid,
	extends(space_object)).

:- end_protocol.


:- protocol(spaceship,
	extends(space_object)).

:- end_protocol.


:- object(light_asteroid,
	implements(asteroid)).

	size(10).

:- end_object.


:- object(heavy_asteroid,
	implements(asteroid)).

	size(101).

:- end_object.


:- object(light_spaceship,
	implements(spaceship)).

	size(10).

:- end_object.


:- object(heavy_spaceship,
	implements(spaceship)).

	size(300).

:- end_object.
