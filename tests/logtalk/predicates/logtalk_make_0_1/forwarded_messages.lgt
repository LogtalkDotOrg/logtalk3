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


:- object(check_source).

	:- public(value/1).
	value(42).

:- end_object.


:- object(check_metaclass,
	instantiates(check_metaclass)).

:- end_object.


:- object(check_proxy,
	implements(forwarding),
	instantiates(check_metaclass)).

	forward(Message) :-
		[check_source::Message].

:- end_object.


:- object(check_reader,
	instantiates(check_metaclass),
	specializes(check_proxy)).

	:- public(get_value/1).
	get_value(Value) :-
		::value(Value).

:- end_object.


:- object(check_sensor,
	instantiates(check_reader)).

:- end_object.


:- object(check_client).

	:- public([read_value/1, missing/0]).
	read_value(Value) :-
		check_sensor::value(Value).

	missing :-
		check_source::missing.

:- end_object.
