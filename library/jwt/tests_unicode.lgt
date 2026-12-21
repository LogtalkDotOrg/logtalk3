:- encoding('UTF-8').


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


:- object(tests_unicode(_Representation_),
	extends(lgtunit)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Tests for the "jwt" library requiring full Unicode support.',
		parameters is [
			'Representation' - 'JSON text representation under test.'
		]
	]).

	cover(jwt(_)).

	test(jwt_sign_hs256_unicode_01, deterministic) :-
		Key = '0123456789abcdef0123456789abcdef',
		json(_Representation_)::parse(atom('{"alg":"HS256","typ":"JWT"}'), Header),
		json(_Representation_)::parse(atom('{"name":"😀","exp":4102444800}'), Expected),
		jwt(_Representation_)::sign(Header, Expected, Key, Token, []),
		jwt(_Representation_)::verify(Token, Key, Claims, [now(1700000001)]),
		^^assertion(Claims == Expected),
		jwt::verify(Token, Key, Default, [now(1700000001)]),
		^^assertion(Default == {name-'😀', exp-4102444800}).

:- end_object.
