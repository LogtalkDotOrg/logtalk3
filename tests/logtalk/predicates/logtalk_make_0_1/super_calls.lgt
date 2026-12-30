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


:- object(check_parent).

	:- public(init/0).
	init.

:- end_object.


:- object(check_proto,
	implements(forwarding),
	extends(check_parent)).

	:- set_logtalk_flag(complements, allow).

	forward(reset).

:- end_object.


:- category(check_patch,
	complements(check_proto)).

	init :-
		^^init.

	:- public(restart/0).
	restart :-
		^^reset.

:- end_category.


:- object(check_child,
	extends(check_parent)).

	:- public(clear/0).
	clear :-
		^^clear.

:- end_object.


:- object(check_class,
	instantiates(check_class)).
:- end_object.


:- object(check_subclass,
	specializes(check_class)).

	:- public(clear/0).
	clear :-
		^^clear.

:- end_object.


:- category(check_base_category).
:- end_category.


:- category(check_subcategory,
	extends(check_base_category)).

	:- public(clear/0).
	clear :-
		^^clear.

:- end_category.
