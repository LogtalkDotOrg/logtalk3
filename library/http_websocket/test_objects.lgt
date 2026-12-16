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


:- object(websocket_echo_session_handler,
	implements(http_websocket_service_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-07-09,
		comment is 'Helper session handler used by http_websocket wrapper tests.'
	]).

	handle(message(text, Text), [message(text, Text)]) :-
		!.
	handle(message(close, _Payload), []) :-
		!.
	handle(_Message, []).

:- end_object.


:- object(websocket_close_after_echo_handler(_Reason_, _Transport_, _Representation_),
	implements(http_websocket_service_handler_protocol)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-15,
		comment is 'Helper client session handler that closes after receiving one text reply.',
		parnames is ['Reason', 'Transport', 'Representation']
	]).

	handle(message(text, _Text), [message(close, status(1000, _Reason_))]) :-
		!,
		sender(Sender),
		(	Sender == http_websocket_service(_Transport_, client, _Representation_) ->
			true
		;	throw(unexpected_callback_sender(Sender))
		).
	handle(message(close, _Payload), []) :-
		!.
	handle(_Message, []).

:- end_object.
