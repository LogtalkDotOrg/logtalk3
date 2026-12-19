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


:- object(http_text_body_codec,
	implements(http_body_codec_protocol)).

	:- info([
		version is 2:1:0,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'Concrete HTTP body codec for text payloads.'
	]).

	:- uses(type, [
		valid/2
	]).

	media_types(['text/plain', 'application/sdp', 'application/n-triples', 'application/n-quads', 'application/trig', 'application/rdf+xml']).

	encode_body(MediaType, text(Text), content(MediaType, text(Text)), _Options) :-
		valid(text, Text).
	encode_body(MediaType, Text, content(MediaType, text(Text)), _Options) :-
		valid(text, Text).

	decode_body(MediaType, content(MediaType, text(Text)), Text, _Options) :-
		valid(text, Text).

:- end_object.
