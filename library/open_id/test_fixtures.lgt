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


	rsa_public_jwk({
		kty-'RSA',
		kid-'1',
		alg-'RS256',
		use-sig,
		n-'zuxofQx-whGosAeo0SD9BUVEKoglhV9gZGZwI7VlguUL-RPGgBWrsJchWjubbOlVvXmRc4kC02yOgff0i0nubqyOEnk0YIxL6mw-Egb4TkwowBatzdfE38BgPmc9GKpm4Gws_70LLcn79Bfyx509jU50AJ7UOEuSBSeeW-a5xX1DMZ46wXKa1jbNk3JvilRyIGMUPrFo-EEVDxJ_OoAEUY9bkKqhiBHjvzz-XMJbNttJ6K4vV6mf0a6kxeH9fqjBY1UnDzfYyYR-47rheDjv60VleiYzvkeQl04vDbfgHTwg6VAlG8RMeEkPnbiFqhNVAH2rtbuNnsJkd71HyAY8dw',
		e-'AQAB'
	}).

	rsa_jwk_set({keys-[Key]}) :-
		rsa_public_jwk(Key).

	rsa_public_pem(PEM) :-
		atomic_list_concat([
			'-----BEGIN PUBLIC KEY-----\n',
			'MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEAzuxofQx+whGosAeo0SD9\n',
			'BUVEKoglhV9gZGZwI7VlguUL+RPGgBWrsJchWjubbOlVvXmRc4kC02yOgff0i0nu\n',
			'bqyOEnk0YIxL6mw+Egb4TkwowBatzdfE38BgPmc9GKpm4Gws/70LLcn79Bfyx509\n',
			'jU50AJ7UOEuSBSeeW+a5xX1DMZ46wXKa1jbNk3JvilRyIGMUPrFo+EEVDxJ/OoAE\n',
			'UY9bkKqhiBHjvzz+XMJbNttJ6K4vV6mf0a6kxeH9fqjBY1UnDzfYyYR+47rheDjv\n',
			'60VleiYzvkeQl04vDbfgHTwg6VAlG8RMeEkPnbiFqhNVAH2rtbuNnsJkd71HyAY8\n',
			'dwIDAQAB\n',
			'-----END PUBLIC KEY-----\n'
		], PEM).

	rs256_token('eyJhbGciOiJSUzI1NiIsImtpZCI6IjEifQ.eyJpc3MiOiJodHRwczovL2lzc3Vlci5leGFtcGxlIiwiYXVkIjoiY2xpZW50IiwiYXpwIjoiY2xpZW50Iiwibm9uY2UiOiJub25jZSIsImV4cCI6NDEwMjQ0NDgwMCwibmJmIjoxNzAwMDAwMDAwLCJpYXQiOjE3MDAwMDAwMDAsImN1c3RvbSI6Im9rIiwic3ViIjoic3ViamVjdCJ9.pcCYUqt6wdrfGyAJqPOMK9ztPQHLeY8ibSzCAzBPUIR--83payXy0n6EWtvcdROf_Ajnp20hZ8o5K8DdJIrIqczJcB5gYEwsLviXXq1TwAlPQlHNloiJwjgJ-g3E7xSJr81W03FZUQkHdnzDmX6KQa7EoCUGM9rd335QC0uMmct73MNiVU0q6Mq976OaGZMmqt3KfKDkUecJQ5et8RAyJN3yr9FqmqM7cydEY8x67EMdQpq-VRMRbtS9fnr_JvoUfEG39qkCiZy-8TjGIuRFBueaBY6InfGD3cU-U7e9VB8-hVpDlZ5v2OCT5tTgkN0WwBqG7aFrPYf785fCKrY4wQ').

	:- if(current_logtalk_flag(threads, supported)).

		with_running_server(Goal) :-
			http_process_transport::open_listener('127.0.0.1', Port, Listener, []),
			Control = open_id_test_server(Port),
			threaded_once(serve_until_shutdown(Listener, Control), Tag),
			threaded_wait(ready(Control)),
			setup_call_cleanup(
				true,
				once(call(Goal, Port)),
				(	http_process_transport::request_shutdown(Control),
					threaded_exit(serve_until_shutdown(Listener, Control), Tag),
					open_id_test_handler::reset_jwks_sequence,
					open_id_jwks_cache::clear
				)
			).

		serve_until_shutdown(Listener, Control) :-
			http_process_transport::serve_until_shutdown(Listener, open_id_test_handler, Control, [], threaded_notify(ready(Control))).

		local_issuer(Port, Issuer) :-
			atomic_list_concat(['http://127.0.0.1:', Port], Issuer).

	:- endif.
