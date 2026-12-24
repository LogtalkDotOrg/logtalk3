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


:- object(mlkem768,
	implements(kem_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'ML-KEM-768 key encapsulation with 64-byte private seeds. Delegates to the crypto object.',
		see_also is [crypto, xwing]
	]).

	keypair(PrivateKey, PublicKey) :-
		context(Context),
		catch(crypto::mlkem768_keypair(PrivateKey, PublicKey),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	public_key(PrivateKey, PublicKey) :-
		context(Context),
		catch(crypto::mlkem768_public_key(PrivateKey, PublicKey),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	encapsulate(PublicKey, Ciphertext, SharedSecret) :-
		context(Context),
		catch(crypto::mlkem768_encapsulate(PublicKey, Ciphertext, SharedSecret),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	decapsulate(PrivateKey, Ciphertext, SharedSecret) :-
		context(Context),
		catch(crypto::mlkem768_decapsulate(PrivateKey, Ciphertext, SharedSecret),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	private_key_size(64).

	public_key_size(1184).

	ciphertext_size(1088).

	shared_secret_size(32).

:- end_object.
