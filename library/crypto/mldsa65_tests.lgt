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


:- object(mldsa65_tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'ML-DSA-65 key generation, signing, verification, and signature protocol tests.'
	]).

	:- uses(list, [
		append/3, length/2, take/4
	]).

	:- private(fixture_/2).
	:- dynamic(fixture_/2).
	:- mode(fixture_(?list(byte), ?list(byte)), zero_or_one).
	:- info(fixture_/2, [
		comment is 'Caches the public key and deterministic signature for the message Logtalk.',
		argnames is ['PublicKey', 'Signature']
	]).

	cover(crypto_mldsa65).
	cover(mldsa65).

	setup :-
		retractall(fixture_(_, _)),
		seed(Seed),
		mldsa65::public_key(Seed, PublicKey),
		message(Message),
		mldsa65::sign(Seed, Message, Signature, [deterministic(true)]),
		assertz(fixture_(PublicKey, Signature)).

	cleanup :-
		retractall(fixture_(_, _)).

	test(crypto_mldsa65_category, true) :-
		complements_object(crypto_mldsa65, crypto).

	test(crypto_mldsa65_protocol, deterministic(Sizes == sizes(32, 1952, 3309))) :-
		conforms_to_protocol(mldsa65, signature_protocol),
		mldsa65::private_key_size(Private),
		mldsa65::public_key_size(Public),
		mldsa65::signature_size(Signature),
		Sizes = sizes(Private, Public, Signature).

	% NIST ACVP ML-DSA-keyGen-FIPS204, tgId 2, tcId 26.
	test(crypto_mldsa65_keygen_vector, deterministic) :-
		fixture(PublicKey, _),
		length(PublicKey, 1952),
		sha3_256::hash(PublicKey, Hex),
		Hex == 'd353e49a2d72452586aa17f6fb6d1679ba77baf1d8dd7664f619725674f97bb2'.

	% OpenSSL deterministic signing of the seven ASCII bytes of Logtalk
	% using the ACVP seed, pure ML-DSA, and the empty context.
	test(crypto_mldsa65_sign_vector, deterministic) :-
		fixture(PublicKey, Signature),
		length(Signature, 3309),
		sha3_256::hash(Signature, Hex),
		Hex == '753d00beeaeed948949529d7c94b13f412556e23cf0ff5eeaec37aa4408aab58',
		message(Message),
		crypto::mldsa65_verify(PublicKey, Message, Signature).

	% Independent OpenSSL fixture for an empty message and maximum context.
	test(crypto_mldsa65_context_vector, deterministic) :-
		seed(Seed),
		fixture(PublicKey, _),
		integer::sequence(0, 254, Context),
		crypto::mldsa65_sign(Seed, [], Signature, [context(Context), deterministic(true)]),
		sha3_256::hash(Signature, Hex),
		Hex == '374bbb2872b3044c0c9e2edc00e0b51209982b19f0ef32f34611118bcd8d50b8',
		mldsa65::verify(PublicKey, [], Signature, [context(Context)]),
		\+ mldsa65::verify(PublicKey, [], Signature).

	% NIST ACVP ML-DSA-sigGen-FIPS204, external pure, tgId 3, tcId 32.
	test(crypto_mldsa65_verify_vector, deterministic) :-
		acvp_vector(PublicKey, Context, Signature),
		mldsa65::verify(PublicKey, [0x2c], Signature, [context(Context)]).

	test(crypto_mldsa65_round_trip, deterministic, [condition(secure_random::available)]) :-
		mldsa65::keypair(Seed, PublicKey),
		length(Seed, 32),
		crypto::mldsa65_public_key(Seed, Derived),
		Derived == PublicKey,
		mldsa65::sign(Seed, [0,128,255], Signature),
		crypto::mldsa65_verify(PublicKey, [0,128,255], Signature, []).

	test(crypto_mldsa65_reverse_round_trip, deterministic, [condition(secure_random::available)]) :-
		crypto::mldsa65_keypair(Seed, PublicKey),
		crypto::mldsa65_sign(Seed, [1], Signature, [deterministic(false), context([0,255])]),
		mldsa65::verify(PublicKey, [1], Signature, [context([0,255])]).

	test(crypto_mldsa65_tampering, deterministic) :-
		fixture([P| Ps], [S| Ss]),
		message(Message),
		P1 is xor(P, 1),
		S1 is xor(S, 1),
		\+ mldsa65::verify([P1| Ps], Message, [S| Ss]),
		\+ mldsa65::verify([P| Ps], [1| Message], [S| Ss]),
		\+ mldsa65::verify([P| Ps], Message, [S1| Ss]).

	test(crypto_mldsa65_response_bound, fail) :-
		fixture(PublicKey, Signature),
		message(Message),
		take(48, Signature, Hash, [_,_,B| Rest]),
		% Force the first z coefficient to gamma1 - beta.
		High is B /\ 240,
		append(Hash, [196,0,High| Rest], Invalid),
		mldsa65::verify(PublicKey, Message, Invalid).

	test(crypto_mldsa65_hint_encoding, deterministic) :-
		fixture(PublicKey, Signature),
		message(Message),
		take(3248, Signature, Body, Hints),
		take(55, Hints, Indices, [13,15,19,27,36,42]),
		Indices = [First,_| Tail],
		% Duplicate indices, decreasing counts, too many hints and nonzero padding.
		append(Body, [First,First| Tail], Duplicate),
		append(Duplicate, [13,15,19,27,36,42], Bad1),
		\+ mldsa65::verify(PublicKey, Message, Bad1),
		append(Body, Indices, Prefix),
		append(Prefix, [13,12,19,27,36,42], Bad2),
		\+ mldsa65::verify(PublicKey, Message, Bad2),
		append(Prefix, [13,15,19,27,36,56], Bad3),
		\+ mldsa65::verify(PublicKey, Message, Bad3),
		take(3302, Signature, Padded, [0| Ends]),
		append(Padded, [1| Ends], Bad4),
		\+ mldsa65::verify(PublicKey, Message, Bad4).

	test(crypto_mldsa65_malformed_inputs, deterministic) :-
		fixture(PublicKey, Signature),
		\+ mldsa65::verify([], [], Signature),
		\+ mldsa65::verify(PublicKey, [], []),
		\+ mldsa65::verify(PublicKey, [256], Signature),
		Signature = [_| Tail],
		\+ mldsa65::verify(PublicKey, [], [foo| Tail]),
		\+ mldsa65::verify(PublicKey, [], [_| Tail]).

	test(crypto_mldsa65_sign_context, true(Caught == true)) :-
		catch(crypto::mldsa65_sign([], [], _),
			error(type_error(list(byte, 32), []), logtalk(mldsa65_sign([], [], _), _)), Caught = true).

	test(crypto_mldsa65_protocol_sign_context, true(Caught == true)) :-
		catch(mldsa65::sign([], [], _),
			error(type_error(list(byte, 32), []), logtalk(sign([], [], _), _)), Caught = true).

	test(crypto_mldsa65_protocol_verify_context, true(Caught == true)) :-
		catch(mldsa65::verify([], [], [], [bad(1)]),
			error(domain_error(mldsa65_options, [bad(1)]), logtalk(verify([], [], [], [bad(1)]), _)), Caught = true).

	test(crypto_mldsa65_bad_seed, error(type_error(list(byte, 32), []))) :-
		mldsa65::public_key([], _).

	test(crypto_mldsa65_partial_seed, error(instantiation_error)) :-
		mldsa65::sign(_, [], _).

	test(crypto_mldsa65_bad_message, error(domain_error(byte, 256))) :-
		seed(Seed),
		crypto::mldsa65_sign(Seed, [256], _).

	test(crypto_mldsa65_bad_context, error(domain_error(byte, -1))) :-
		mldsa65::verify([], [], [], [context([-1])]).

	test(crypto_mldsa65_context_too_long, error(domain_error(mldsa65_context, _))) :-
		seed(Seed),
		integer::sequence(0, 255, Context),
		mldsa65::sign(Seed, [], _, [context(Context)]).

	test(crypto_mldsa65_unknown_option, error(domain_error(mldsa65_options, _))) :-
		seed(Seed),
		mldsa65::sign(Seed, [], _, [unknown(true)]).

	test(crypto_mldsa65_duplicate_option, error(domain_error(mldsa65_options, _))) :-
		mldsa65::verify([], [], [], [context([]), context([])]).

	test(crypto_mldsa65_unbound_option, error(instantiation_error)) :-
		seed(Seed),
		mldsa65::sign(Seed, [], _, [deterministic(_)]).

	test(crypto_mldsa65_bad_mode, error(domain_error(mldsa65_options, _))) :-
		seed(Seed),
		mldsa65::sign(Seed, [], _, [deterministic(yes)]).

	test(crypto_mldsa65_verify_mode, error(domain_error(mldsa65_options, _))) :-
		mldsa65::verify([], [], [], [deterministic(true)]).

	fixture(PublicKey, Signature) :-
		fixture_(PublicKey, Signature),
		!.

	seed(Seed) :-
		crypto::hex_bytes('89fa68c4fb91ef4b99881feec9c101b9b58387d20ac49067fcd0948ee63abdf7', Seed).

	message([76,111,103,116,97,108,107]).

	% Keep the hexadecimal atoms short for backends with atom length limits.
	decode_chunks([], []).
	decode_chunks([Hex| Chunks], Bytes) :-
		crypto::hex_bytes(Hex, Chunk),
		append(Chunk, Tail, Bytes),
		decode_chunks(Chunks, Tail).

	acvp_vector(PublicKey, Context, Signature) :-
		decode_chunks([
			'612463bb374f5c07a417c7edc141e34cb6bdc695547f8c8374d21be66a984f0d0a61cdc4395c0fbcd7e96c415d40a5112b32bf85e0e4c75340ce3fbaa6948119',
			'e59b4a7bcaef1bb271e33e5734a76edfde3a818f1daeeb61db866a9e5f8d87ad1661dde5967f0c95e86230986ae4195126f959a485c7ca0f5713eefa205c6924',
			'59b3af97e1586ae307c50a7c55d5a0f91eb3eabe4d4dce72f98168ad52b411ba63b71193f0dfe8c429c289fe7147dcf10f87a968119baa4c563dcf655366ef06',
			'fc62a0cda4b2ebc9ec43a14cf0a41931c5475486863d920b189b8e93ea94542d1148603bdb146c3b5a96c229c55932eada33747bb2984f5d81082403fb676e66',
			'b463e2524ef7354f9b731e00896f92b0d48eb410afb2ed9bb29a7bcdb4959f04feee6cfed505f9fdc6e79b0b9235a7876280d8204f861659a9a0327c96c88094',
			'5f3ddac804663deba5f26e5d2f3c5fcdfce7fb9943b67444bac8eead8ffebf1e7b656f0fcf83c037f2fdc4b72ea9f75f868e48821fc6d71f91a76cb2c0abf9cd',
			'1ea2e4a734a5c0f202c48b8b4b9705875ea7e153044ee4307f7204dd12732df125e8d96800499bc415f6569b99b11ee3c200be120962d9a89b5e12afed563de4',
			'df9d609bfcd515496d36fb54d0eebb3314a94b1aed58486f74be8cd6d1ae54eae2c34c4a4cd8564a091b180ab764387d0cdd06717e74fa246d9e6003d7aa7bb4',
			'fc01e9cf6f6e8b50d594ccca76ad18a21796084293a6ee55cd3d0e81bc5f4bc9b733929d831e9a0d56d80ed50beefe5a31bd2f947d51c38b305c0b50dbc18190',
			'bb619bec61bd27cf095dc944281853ae346faac8a4a39d3f4b54b50bf238d93209f35048d61adda4e1049c24f6dc7718a71c6f315dbeda6ec5a0fbd847302550',
			'250a317fd2db40e18228b2bf2caf1b000cf70b77cd28fd062f41bca14f38e9e99d6cf141ff74b7d131f58f905cc6fc7f3b89a9080848d5f413cde6ce1a514602',
			'7abeae9a71eb43762a025139a8c96a45b9dc864d5f9dc904f1b39686daf5848a1791a2280dfb8ea76073751ab22fc97901ed7715097ea0e8a6defabbb04d34ae',
			'c7659f0af9071481e46bf81c49ecc9866c645125d215ac5337f09d3be22caacc6b88cfe9a1c242829df52e5036c2d246e8a57a73e5c7a3d3f7c1d988d1a0ba0d',
			'18a00e53417d7a12e45b4a03188df28ca97d24421d41c21465c2c8c37f379aa552f9deaac534479033a8a40d13497e4971227738a257d37fdbd0079f147f8d62',
			'315700cce50404c22c442eecc170464d6f2838316b2b90cab494976c5ed535a683bced76d1ab80acfc301c77e79dc33fc483f8a5b977eabadb3731687f0b813e',
			'3b364361b4fe6c9f939cd35ee4368e4a463feb5d81335eaf7d087b668a228aefcc329b41c5119c734fe72ef65a58e440da345723f8e0a95485f0e0df7106c4d0',
			'fb9ac2a51c5d90fef09b68314341c9f023d9973c2c0f01f34025f4ec14c701d8fc5f85ac4058ce3315b442a13373b4dde5d4faf69692fdbf5f74a85043ca9336',
			'6e7cdb0eb34ffec1ba4adba78d13e7ae73d76f9595b1f8a3dc3c1152d6eeb44ca2c4576616f98b26c7602675c1905a22c27c77d2bba1fa6ddcc735f7429b5244',
			'f7ed29fa57bf3d671512a4aef7aae2fd12e2acda847f85238d845c3666e5d7120684c99e1fc3a07ee1240ed32dc00243a6594bd6e8ea474b0740942b28160dc9',
			'1e2bad34f9935a512ab24b74dbacf64b615c252990bbc302dc09f685b83edbe55f1227875861dbb89b4fc322ebcafdf64c0006e21f8e6ff589e60da05a78a16b',
			'93a3852550277f9a7e6f37cf0a09366a72d6ccdbabd360933bb5346056065118a769a828170ae2f8e9328f07402fe67f0eac596fe6d5fd24fd02b48ea7d389d5',
			'798223f4f03b4d6e88e6da2f3194a89c79dc947466696aeb90ca3e9c4b3e7eb6c27e11cabb5738a756ef6d3c71178d5fcf2b20af1a6fc0aae295af83de9ce0de',
			'ae62752496ef3cae978d75a87586fe4b7c14b317d15c4f260e381e70fe3c4a7c95f063fd515ab6c6397ce12f551728901ae8c1dfe430180dd3eea6707c8a3438',
			'8ff581a843cabbd8f1311168e908cf39f792f0e25b16487092ce6688007d38c8f8e3952ed7f51e78dc4c5f599f9a78c1ad833386f783ea200816a03cd5925e2e',
			'7a9729c9ebee27344b26affe19d2047bf8e510c391c99e4563a85031d332d99dc451cb0a21c5e17159525f3c4c54de8638a24fbb29d3d2093b3944da1086268c',
			'3b1a900e49885363f8edbbe01983acb4604c0793d00ebcf87d46421a36f92127136000cef6866ab1795218cb4f16eaf6e74a1ab79f3750a3c25403de58a55faa',
			'c249c12187bab1dab40a5c95e6a1e6d537cd9c6248492adca127fbdf630cbdadc62d07da7d6d6661b968142ac38fa4ba0341c248eead607530de8b51f11e9dba',
			'7e12fdb3e93543cd8a76d9f44fb400c379aaa508549ce097a07e2c3152b8f88b6117b77b3d80b90c0a4d94a8d12071c0d04e1a88531a4252187ee7a7c20d0748',
			'cc5eb2655f5a0e9a1c014090732bcadcc0d89f1c8731841835924a778994d13a20cd4346c3802ec9e0f1ae3e26c50a884b11ccd7b12423412845ad08b100b59d',
			'a50d92155ddab9eed8b4748a9779105a7f3566c802cfa8c0d26973caf26feb77395c09a039dac3c88feae58b0cf4e0fcd4ca85918be15bfbc9de50128bcf9ce1',
			'5e02c66e8665634037b5651aaed89cfc72d0d5701f10a2c78e47c3e8c02937f5'
		], PublicKey),
		decode_chunks([
			'308b863e1fcd3506f6d789d993d3f7019dca49bee9b745aefcf9af808499670a854d2fc8f06200ddfacdf997fe467dba5d10ab6febafc4605476a020aa2fd3f0',
			'6e871f118d5412493a346dae1799249d195aaf5889d692a55fbc1d02ab'
		], Context),
		decode_chunks([
			'f07f9763d76d07e7a4c4c8c38b7f9f3ad4e3ed63e055be033a9b72d1a043830bb189ea919b964d27731e1ce31f5636261d12e6227011a3e6d930bd1026743836',
			'7f5505e5294af59a2a1a3abf1ac9721be41772b8368dd0fb836403de40446b97046f2b969e6ad1b9030dd2335fa427ee40d614a98d27ca465dd06f59128a4c24',
			'ac410febdd6c875afc973795743fa8293fad4508e36156a9503c0f6682215b3464ddc98cd7ba20d66d4af7e10cd67388550c1fd090ef3480fd7c539b57882bb8',
			'ab23fc33cb53ccc7f0a75e611aef860388f742359ce5cbdf298f3f3b2ca87b9fc99fe3fc9e7d060ec183774f8b6966c057f603a31da9332f7e7ed9659f378eab',
			'8fb8c3c8c04105d56e0a449e70dfda9ad99943906f1dc5f72ba5f641135f66d08f961b58787f6f228557cfeeb2b8f3cbf87d6be16b96c5a421003a4ffafa563f',
			'6d6e286ac098baced87c7c5bbe829b0b42ad415893b38883341eb54508c027b474a9fde6cbe77db4ba7aa2d960a91f6cb25a87bb9b181aa1c7c2d7576ed47aa7',
			'03b836df40d12e7f7da3ac318b746a53c3896df3034179ee92fe8a84d97901dd711b1d016f75c68e6819c9960630e28298c64f026caf636bd25a5dcf86eac195',
			'8fe615b224c7d4d4c43ef7821daa6dd7b5e82af0b7de33d8ae67db78a0bbf21f4b3722af50ab6db7087d73f43fb9279801406ee0135e96db8a5f7a309703b504',
			'c39f8811bf41f2477893d2a866e954c2df8adc27d30ee6cefdbb92446c25dbc06a2d08bde06c2c919dc3cd718a4af624a793e0eafba116b9718d3f6855346954',
			'21cab70b5cf49d2eb17947c7c3b962ab4644de9b87bf6203ba174588c1c1f9be6239f27e15e130b8145cd577951f588fec16fb6bcb3af68c42b57c91c05845cc',
			'123572d2cdb568330a135ea1497a2ce627a52c1c44d605d4b4c96c619875c5d69997890b6db1631c274563dcce6e64698c8865c01350c79b5cbd8973841c8a94',
			'b69adb192ec0bd1be3212b822e78f1070c2ca1c6c31b06e69f25495b50bb99eab41e8efe94a2a3c6bfb90facac9c9312adc6191d90c5f60b5d6ff03ad3b40ba3',
			'61fc7e561f585def904c8e67fadf6babc1f507286ffefa5b4c13a30fe365ed1b44d44c8740de2f58040eb51c0d4d7fa88bb8636bf827ab28edcf3c2370885ca8',
			'669733afe1f1afb62638af63e2e4b77e61b2eea3f4e6878c9fd09804626652b174c5a0e27f2c79612414f9d9f5dc172fa764daf71bb2a9f5b46a5b14db97d02e',
			'f0d3ba5fa0c6d0aea948a66d8ab5f63eec86e63562a27f419ee247bf6e3726e6493d91ab48fea3cfbc21276fbe73fc912a0b4ee5bfe24180b0434a9ebfef6e2b',
			'c8a8fe9a83df753b9c0cf94aa791ddc0fc560105eac35f305dd2f4c344057c0f69235133aaebd3472ffd2a76a20df2edf2f55102cdfc46596ff4a894bc4f7d76',
			'5886f36ddd202fa3b0e30d875e71286761f1440e07645ff216e5f94f93f1e72b8b0d2055f5d9c3ad8992c8ae1c6d14f661ec9393a739bfbd7e072e44800518a0',
			'f5cc8fe944eba325ab8fd6ed33fa35b31eb621cb92d4bcecbdeebb0a1ba1bf70c611fafa29457e97684aad1f902971be3866026fc14832d8ec1f0da69eeb6809',
			'dfe5b1b099b1a28bc773031fb53f8f63c7790b75edba525a43ecd536e77db11d2aca50f94e8c72adba23508117d69b73ac203545bc9a905464874e663d14baed',
			'788b4443abc6c9db374b53e4cdacd58ba2741ac38716591061522417ed17cceb48e40b97c1a2f0e390664b87d7f946c962b4380acb46a33960890a478becd19b',
			'07557c3a35492ea14b5133385e7a9e9b64856b3ea4d8d7fedc4e35f1f50b82cf0c3cb74f8cc0c94360fd67c3f55c8ecbd0351343c77b8edea2d7cd468c6fdfa9',
			'275d13713a15ed85c85f5b8ebf3a87d22535799a08969ecf3bbce1acc9c14340088e0ab6c495a237c99ac5b53591a20bd1dde7d8f39818f8135642a1b7919d92',
			'828a1e2177e485842239f36575c0514f082fecdf21f8b20f6bd23246d25def4884350f466585b9e53bc106ad7eec3e24b9e8dfd012388a1c0694baafbaaa92c6',
			'18dc534c7e3047c1bb8c92bf2acfa4ad7b9c4d22d6f550405d337e18b777fde954d8a82ea85fda2b30fc61bb10dc189ef80fd36b1946e4044def9059943fb7ec',
			'1e84efa4839bddcb6ff37492655302347a1efdd72f171303d1ac43a1a7c647d20cf86d574c502dd43ca4b0f2b8b621fbf33a2eec828a307206675a0569b4ddd7',
			'db0afe00702603df573f8bc6bad95e07d3247d2c774d0db2669ae85ba7a840cebc1b91d6eb3415b023c1f40c37fb386005ec80484e6e7b89ac843ae85df0bd3e',
			'93884dab5463dbd22a20dff71b8c3e4c647dbbf54d635385f09151e32bebffb8454fcaecf71795757dc6bfb3f1cbb6dac4f1243333d5c379575e728d78c2fe84',
			'fb128083501dde0ef49fe93b3a5d5f8c4f7b5ad5634366860d48dbe51f8addc5f3d85bc15f678b62e60410ad97e9df9395ea026cf258fb80c468c82da8edd798',
			'49f9cba34f813d532421570e2a34850beadaa783e6b5dd8552a328c5ad555d05362060a62c6f3211bb713ba59f2437f8fbbfc2abf44c0f1509599609af0fc927',
			'2fe5eb9ec05308705e7952966b19accd6632571daf64224175eb14a9a3267b2a4f1c5d83bd779fd4e23010b22052a2f1d57f99550fb92a09f4852875eda0b5e5',
			'a73914ab7b1ef3e682198db6e54748c19c943718ed724127cacec3e9b2a9fdd123cf9ffff11fcb1cac95a59a0451db2bb57fef499b94da71db4887cd76ce1b49',
			'6c611fddddb40814e181b696fde1c206bf5786b5d895450136667dd96bd13174f9d7f6d12f958c6de2d8bcbe881436285ca3bea6411e92008f10ab6a3a2045df',
			'c2a9331100fa7a2cc1d79dfa9a44aaaff104f893300447a6dd30451a1aefc3c02a5e4acf7091976c865acb18b4b10460e9bba7b307af9d39db40e71973994293',
			'f97fa82632fb04fdfccf45c79155a6a003f83d6f5a014e1e1f0dae10fe6584b36fbfb3cbb7b7960257c35a6ac974cd23e643875a070c9f44bf29823f6593f022',
			'67186b4a8a6e87b2b54ff76f3e40c9d1a6d37351c978631e2329217fac45c632cf882e73b9ae351344532a68748ec473dcf29adbb80b27399dcae323b4e21e9c',
			'cc860906970906d128e07c2e9e9e3e88b8213e8a97043b50f75f625f98286cb76ea4a0dd864f09c4b5c1bd91d922a29d60a63d9525a0be53aeb028a86913077b',
			'c6e4acb7c8c9cd3a6fc6fccb66d2298c6fb0fb40e6ff5fee52c9ef5c1e4865561aabf54e1fec813378f128ab50720c4da134c95a3b691f338b185b6cce001dbc',
			'636072557f48f8ace6049953af26416963380ff7d256a861c4742ba4be07e387ae49bbcabd6b0b73fb82afce934f70e58b9482d0def729565fa947cf14c3381b',
			'914b3e09f7d808fde99f0019d5d03b4e0abe93030b267c203e274b16e1596c0f9712992e49507650695ce050fb52da6004b23d46a3f47e096ff47b16b7c34280',
			'7dff7ac01bc5b0d81d73c706542ee5437b40a369c6480393167827c06cd49edd5fc08d4f1fe6709415abedadd9230aab955712b723f3855171b5e44ddfffcea1',
			'e41acb07c56d87c3fdf132c349951fb7b9d576f2acc58f6975d5160d502350b960b7e38517ee475958a03629c9537cbd1191f68a6ff7afaad03197d2fe1196c6',
			'15416323f3e6df8cdfc98d5de4ee4396855a54eb8a675217cfe2e5a593dab665a0fb38760b8ac26b57e201d617463204793f1425f9b92571a8179754eda6d7f0',
			'ca6a4f819a6f9a09847c417ac1b23d9cc6fde0202a7b728d8361772992db023d81e8cbabd7769467f7701bb3add5e05d58b8fb24e038de0965a7952aa80f558e',
			'3d2041feeac16a4108336250a9832272b713c7e1e9f4b2f21988ad72a546a641f84d145421c87f62bef3a32abc720138f6c108df6cbb43e3de1db7878c95c598',
			'7f06b15896bfcc071d1fbb838d215ecfa3773575265c19e8e9457d23079116853f9d7d4c206956a31c53c7df3a1e174aa20b0fe9e7ec917dd4568bd2b450654d',
			'b8adc9953bbd43a931aae63458d3cf124f895637db1687183363b26b87c666493fd82d2c9e414c5a0fde10fcb5de9a7573d13fb6f42e9980be5b9abe8fed476b',
			'8e7887938ea2a8c1dd5f47a2edde7a8ba2c903fccf2bc382db2a1abcf329344a8ca538f6f2c2b399cbb21605668d7ec7627305701395d8384e496347bdfcb9a1',
			'4261a0935fecf335f3a6f2eea43dd7456dbc158200ea9c593ecf4db52a4f8218b3e95ca946cbdaf8eeee170311e6b0235841de9b5ca1282d6788858b721b91a8',
			'4792cd361915c983604da73959c75449b93583a0981e585ec5aaf9d81c65502ec8a95a30d1d92aa953d72a5e3e6aaac0a372488f944589c0b28cf500f181faad',
			'3908717749b2fe5e5471a6fb8f61fc7a786b32a94006c8f11454ec5b973798b922abe066f323afea8db53922587f7441c11cbb0b035df39c01b74a4e5c1621a3',
			'd29506395c5325de22aaecb9cf7c0eed29be2e9a4fd283231799ff109e3c344a3076a212c64ba4c4786681b8330d2cec050b5a923ed1e3fb1f2d6b99bbc8d2d9',
			'4a4eb5c8c9d29eade4f50a90a6e1e2000000000000000000000000000000000000000000000000040810161a1f'
		], Signature).

:- end_object.
