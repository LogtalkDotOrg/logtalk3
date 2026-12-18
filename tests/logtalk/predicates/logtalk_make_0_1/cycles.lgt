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


:- object(cycle_a).

	:- public([p/0, again/0, send/1]).
	p :- cycle_b(test)::p.
	p :- cycle_c::p.
	again :- cycle_b(test)::p.
	send(Receiver) :- Receiver::p.

:- end_object.


:- object(cycle_b(_)).

	:- public(p/0).
	p :- cycle_c::p.
	p :- cycle_a::p.

:- end_object.


:- object(cycle_c).

	:- public(p/0).
	p :- cycle_a::p.
	p :- cycle_b(test)::p.
	p :- cycle_c::p.

:- end_object.
