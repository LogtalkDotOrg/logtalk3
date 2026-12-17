:- encoding('UTF-8').


%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(tests_unicode,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-17,
		comment is 'Tests for the "jwt" library requiring full Unicode support.'
	]).

	cover(jwt).

	test(jwt_sign_hs256_unicode_01, deterministic(Claims == {name-'😀', exp-4102444800})) :-
		Key = '0123456789abcdef0123456789abcdef',
		jwt::sign({alg-'HS256', typ-'JWT'}, {name-'😀', exp-4102444800}, Key, Token, []),
		jwt::verify(Token, Key, Claims, [now(1700000001)]).

:- end_object.
