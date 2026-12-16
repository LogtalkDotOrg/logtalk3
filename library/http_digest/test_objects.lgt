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


:- object(http_digest_test_verifier,
	implements(http_digest_verifier_protocol)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2026-12-16,
		comment is 'Local Digest verifier used by the http_digest library tests.'
	]).

	:- uses(user, [
		atomic_list_concat/3
	]).

	ha1(md5, Realm, Username, HA1) :-
		credential_password(Realm, Username, Password),
		credential_material_codes(Username, Realm, Password, Codes),
		md5::hash(Codes, HA1).

	ha1(sha256, Realm, Username, HA1) :-
		credential_password(Realm, Username, Password),
		credential_material_codes(Username, Realm, Password, Codes),
		sha256::hash(Codes, HA1).

	:- if(current_prolog_flag(bounded, false)).

	ha1(sha512_256, Realm, Username, HA1) :-
		credential_password(Realm, Username, Password),
		credential_material_codes(Username, Realm, Password, Codes),
		sha512_256::hash(Codes, HA1).

	:- endif.

	credential_password('test-realm', 'Mufasa', 'Circle Of Life').

	credential_material_codes(Username, Realm, Password, Codes) :-
		atomic_list_concat([Username, Realm, Password], ':', Material),
		atom_codes(Material, Codes).

:- end_object.


:- object(http_digest_probe_socket).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-07-07,
		comment is 'Probe socket object used by the http_digest tests to verify scheme-derived Digest client session transport defaults.'
	]).

	:- public(supported_request_scheme/1).
	:- public(exchange/5).

	supported_request_scheme(http).
	supported_request_scheme(https).

	exchange(Host, Port, _Request, Response, Options) :-
		http_core::response(http(1, 1), status(200, 'OK'), [], empty, [probe(Host, Port, Options)], Response).

:- end_object.


:- object(http_digest_test_handler,
	implements(http_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-06-02,
		comment is 'Local HTTP handler used by the http_digest library tests.'
	]).

	handle(Request, Response) :-
		http_core::version(Request, Version),
		http_core::property(Request, digest_username(Username)),
		http_core::response(Version, status(200, 'OK'), [], content('text/plain', text(Username)), [], Response).

:- end_object.


:- object(http_digest_test_router,
	implements(http_handler_protocol),
	imports([
		http_router,
		http_router_digest_auth(
			http_digest_test_verifier,
			[realm('test-realm'), algorithm(sha256), accepted_algorithms([sha256]), qops([auth]), nonce_secret('secret'), current_time(1700000000)],
			[nextnonce('next-nonce')]
		)
	])).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-06-03,
		comment is 'Router object used by the http_digest library tests to exercise Digest-auth route protection and Authentication-Info response decoration.'
	]).

	:- protected(show_public/2).
	:- info(show_public/2, [
		comment is 'Protected route handler used by the digest test router object for the ``/public`` path.',
		argnames is ['Request', 'Response']
	]).

	:- protected(show_secret/2).
	:- info(show_secret/2, [
		comment is 'Protected route handler used by the digest test router object for the ``/secret`` path.',
		argnames is ['Request', 'Response']
	]).

	:- protected(add_router_stage/3).
	:- info(add_router_stage/3, [
		comment is 'Response middleware handler that marks routed responses produced by the digest test router object.',
		argnames is ['Request', 'Response0', 'Response']
	]).

	:- protected(authorize_routed_request/2).
	:- info(authorize_routed_request/2, [
		comment is 'Route-authorization hook that delegates Digest-auth checks to the imported router helper category.',
		argnames is ['Request', 'Action']
	]).

	route(show_public, get, '/public', show_public).
	route(show_secret, get, '/secret', show_secret).
	route(show_secret_sha512, get, '/secret-sha512', show_secret).

	route_metadata(show_secret, [digest_auth([])]).
	route_metadata(show_secret_sha512, [digest_auth([algorithm(sha512_256), accepted_algorithms([sha512_256])])]).

	response_middleware(digest_authentication_info, add_digest_authentication_info).
	response_middleware(add_router_stage, add_router_stage).

	authorize_routed_request(Request, Action) :-
		^^authorize_digest_auth_request(Request, Action).

	add_router_stage(_Request, response(Version, Status, Headers0, Body, Properties), Response) :-
		http_core::response(Version, Status, [x_router_stage-routed| Headers0], Body, Properties, Response).

	show_public(Request, Response) :-
		http_core::version(Request, Version),
		http_core::response(Version, status(200, 'OK'), [], content('text/plain', text(public)), [], Response).

	show_secret(Request, Response) :-
		http_core::property(Request, digest_username(Username)),
		http_core::version(Request, Version),
		http_core::response(Version, status(200, 'OK'), [], content('text/plain', text(Username)), [], Response).

:- end_object.


:- object(http_digest_request_echo_handler,
	implements(http_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-06-02,
		comment is 'Local HTTP handler used by the http_digest library tests to exercise digest client session request wrappers and request option merging.'
	]).

	:- uses(list, [
		memberchk/2
	]).

	handle(Request, Response) :-
		http_core::version(Request, Version),
		http_core::target(Request, Target),
		(	request_info_target_(Target) ->
			request_info_response_(Request, Version, Response)
		;	echo_response_(Request, Version, Response)
		).

	request_info_target_(origin('/request-info')).
	request_info_target_(origin('/request-info', _Query)).

	request_info_response_(Request, Version, Response) :-
		http_core::property(Request, query_pairs(QueryPairs)),
		memberchk(lang-Lang, QueryPairs),
		memberchk(page-Page, QueryPairs),
		memberchk(item-Item, QueryPairs),
		http_core::version(Request, http(Major, Minor)),
		http_core::property(Request, cookies(CookiePairs)),
		memberchk(session-Session, CookiePairs),
		Body = {lang-Lang, page-Page, item-Item, session-Session, major-Major, minor-Minor},
		http_core::response(Version, status(200, 'OK'), [], content('application/json', json(Body)), [], Response).

	echo_response_(Request, Version, Response) :-
		http_core::body(Request, Body),
		(	Body == empty ->
			http_core::method(Request, Method),
			ResponseBody = content('text/plain', text(Method))
		;	ResponseBody = Body
		),
		http_core::response(Version, status(200, 'OK'), [], ResponseBody, [], Response).

:- end_object.


:- object(http_digest_multipart_summary_handler,
	implements(http_handler_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-06-08,
		comment is 'Local HTTP handler used by the http_digest library tests to summarize multipart form-data requests.'
	]).

	:- uses(list, [
		memberchk/2
	]).

	handle(Request, Response) :-
		http_core::version(Request, Version),
		http_core::body(Request, Body),
		http_multipart::fields(Body, [field(title, Title, _Parameters)]),
		http_core::property(Request, content_type('multipart/form-data', Parameters)),
		memberchk(boundary-Boundary, Parameters),
		atom_concat('title=', Title, Prefix),
		atom_concat(Prefix, '; boundary=', Prefix0),
		atom_concat(Prefix0, Boundary, Summary),
		http_core::response(Version, status(200, 'OK'), [], content('text/plain', text(Summary)), [], Response).

:- end_object.
