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


:- category(http_websocket_close_codes).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Internal validation shared by WebSocket frames and messages for close status codes.'
	]).

	:- protected(valid_close_code/1).
	:- mode(valid_close_code(@term), zero_or_one).
	:- info(valid_close_code/1, [
		comment is 'Succeeds when the argument is a close status code allowed on the wire.',
		argnames is ['Code']
	]).

	valid_close_code(Code) :-
		integer(Code),
		Code >= 1000,
		(	Code =< 1014 ->
			Code =\= 1004,
			Code =\= 1005,
			Code =\= 1006
		;	Code >= 3000,
			Code =< 4999
		).

:- end_category.
