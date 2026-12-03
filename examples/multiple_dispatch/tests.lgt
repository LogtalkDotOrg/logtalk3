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
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-03,
		comment is 'Unit tests for the "multiple_dispatch" example.'
	]).

	cover(collider).

	test(multiple_dispatch_size_1, all(number(Size))) :-
		conforms_to_protocol(SpaceObject, space_object),
		SpaceObject::size(Size).

	test(multiple_dispatch_collide_2, all(true)) :-
		^^suppress_text_output,
		conforms_to_protocol(SpaceObject1, space_object),
		conforms_to_protocol(SpaceObject2, space_object),
		SpaceObject1 \== SpaceObject2,
		collider::collide(SpaceObject1, SpaceObject2).

:- end_object.
