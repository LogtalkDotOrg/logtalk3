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


:- object(json_ld_test_remote_loader).

	:- public(load/3).

	load('http://example.org/docs/doc.json', {'@context'-{name-'http://schema.org/name'}, '@id'-alice, name-'Alice'}, [document_url('http://example.org/docs/doc.json'), content_type('application/json')]).
	load('http://example.org/redirect', {'@id'-x, 'http://schema.org/name'-'R'}, [document_url('http://example.org/final/doc.json')]).
	load('http://example.org/docs/linked.json', {name-'Bob'}, [context_url('http://example.org/docs/ctx.json')]).
	load('http://example.org/docs/ctx.json', {'@context'-{name-'http://schema.org/name'}}, []).
	load('http://example.org/docs/frame.json', {'@context'-{name-'http://schema.org/name'}, '@id'-'http://example.org/docs/alice'}, []).

:- end_object.

:- object(json_ld_test_context_loader).

	:- public([load/3, reset/0, calls/1]).
	:- private(loaded_/1).
	:- dynamic(loaded_/1).

	reset :-
		retractall(loaded_(_)).

	calls(URLs) :-
		findall(URL, loaded_(URL), URLs).

	load(URL, Document, Metadata) :-
		document(URL, Document, Metadata),
		assertz(loaded_(URL)).

	document('http://example.org/frames/context.jsonld', {'@context'-{name-'http://schema.org/name', g-'@graph'}}, []).
	document('http://example.org/frame-redirect', {'@context'-'context.jsonld', '@id'-'http://example.org/data/alice'}, [
		document_url('http://example.org/frames/frame.jsonld')
	]).

:- end_object.


:- object(json_ld_test_loader).

	:- public(load/2).

	load('http://example.org/context', {'@context'-{name-'http://example.org/name'}}).
	load('http://example.org/invalid', {name-'http://example.org/name'}).
	load('http://example.org/cycle', {'@context'-['http://example.org/cycle', {name-'http://example.org/name'}]}).

:- end_object.
