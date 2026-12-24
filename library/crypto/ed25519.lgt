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


:- object(ed25519,
	implements(signature_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Ed25519 signatures with 32-byte private seeds. Delegates to the crypto object, including its random_bytes/2 fallback for key generation. Signing is not constant-time.',
		see_also is [crypto]
	]).

	keypair(Seed, PublicKey) :-
		crypto::ed25519_keypair(Seed, PublicKey).

	public_key(Seed, PublicKey) :-
		context(Context),
		catch(crypto::ed25519_public_key(Seed, PublicKey),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	sign(Seed, Message, Signature) :-
		context(Context),
		catch(crypto::ed25519_sign(Seed, Message, Signature),
			error(Error, logtalk(_, _)), throw(error(Error, Context))).

	verify(PublicKey, Message, Signature) :-
		crypto::ed25519_verify(PublicKey, Message, Signature).

	private_key_size(32).

	public_key_size(32).

	signature_size(64).

:- end_object.
