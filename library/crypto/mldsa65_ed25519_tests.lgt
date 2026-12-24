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


:- object(mldsa65_ed25519_tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-21,
		comment is 'Composite ML-DSA-65 and Ed25519 signatures with SHA-512, including RFC 10073 Appendix E test vectors.'
	]).

	:- uses(list, [
		append/3, length/2, take/4
	]).

	:- private(vector_/3).
	:- dynamic(vector_/3).
	:- mode(vector_(?list(byte), ?list(byte), ?list(byte)), zero_or_one).
	:- info(vector_/3, [
		comment is 'Caches the decoded public key and both RFC signatures.',
		argnames is ['PublicKey', 'Signature', 'SignatureWithContext']
	]).

	cover(crypto_mldsa65_ed25519).
	cover(mldsa65_ed25519).

	setup :-
		retractall(vector_(_, _, _)),
		rfc_vector(PublicKey, Signature, SignatureWithContext),
		assertz(vector_(PublicKey, Signature, SignatureWithContext)).

	cleanup :-
		retractall(vector_(_, _, _)).

	test(crypto_mldsa65_ed25519_category, true) :-
		complements_object(crypto_mldsa65_ed25519, crypto).

	test(crypto_mldsa65_ed25519_protocol, deterministic(Sizes == sizes(64, 1984, 3373))) :-
		conforms_to_protocol(mldsa65_ed25519, signature_protocol),
		mldsa65_ed25519::private_key_size(Private),
		mldsa65_ed25519::public_key_size(Public),
		mldsa65_ed25519::signature_size(Signature),
		Sizes = sizes(Private, Public, Signature).

	test(crypto_mldsa65_ed25519_rfc_public_key, deterministic(PublicKey == Expected)) :-
		vector(Expected, _, _),
		private_key(PrivateKey),
		mldsa65_ed25519::public_key(PrivateKey, PublicKey).

	test(crypto_mldsa65_ed25519_rfc_signature, deterministic) :-
		vector(PublicKey, Signature, _),
		message(Message),
		mldsa65_ed25519::verify(PublicKey, Message, Signature).

	test(crypto_mldsa65_ed25519_rfc_context, deterministic) :-
		vector(PublicKey, _, Signature),
		message(Message),
		application_context(Context),
		mldsa65_ed25519::verify(PublicKey, Message, Signature, [context(Context)]),
		\+ mldsa65_ed25519::verify(PublicKey, Message, Signature).

	% Appendix E supplies verification examples. For reproducible signing,
	% compare with the concatenated deterministic OpenSSL component outputs.
	test(crypto_mldsa65_ed25519_deterministic, deterministic) :-
		private_key(PrivateKey),
		vector(PublicKey, _, Example),
		message(Message),
		application_context(Context),
		mldsa65_ed25519::sign(PrivateKey, Message, Signature, [deterministic(true), context(Context)]),
		sha3_256::hash(Signature, Digest),
		Digest == '7db60244438af430021c1e5b42a1893beceb1342059841650a63de5a319e72e9',
		take(3309, Example, _, ExpectedEd),
		take(3309, Signature, _, Ed),
		Ed == ExpectedEd,
		crypto::mldsa65_ed25519_verify(PublicKey, Message, Signature, [context(Context)]).

	test(crypto_mldsa65_ed25519_max_context, deterministic) :-
		private_key(PrivateKey),
		message(Message),
		integer::sequence(0, 254, Context),
		crypto::mldsa65_ed25519_sign(PrivateKey, Message, Signature, [context(Context), deterministic(true)]),
		sha3_256::hash(Signature, Digest),
		Digest == '58e232aa986570d406ce306165fd7d1384ff228ff4b8dc169e39ce48fe66b522'.

	test(crypto_mldsa65_ed25519_round_trip, deterministic, [condition(secure_random::available)]) :-
		mldsa65_ed25519::keypair(PrivateKey, PublicKey),
		length(PrivateKey, 64),
		length(PublicKey, 1984),
		crypto::mldsa65_ed25519_public_key(PrivateKey, Derived),
		Derived == PublicKey,
		mldsa65_ed25519::sign(PrivateKey, [0,128,255], Signature),
		length(Signature, 3373),
		crypto::mldsa65_ed25519_verify(PublicKey, [0,128,255], Signature).

	test(crypto_mldsa65_ed25519_reverse_round_trip, deterministic, [condition(secure_random::available)]) :-
		crypto::mldsa65_ed25519_keypair(PrivateKey, PublicKey),
		crypto::mldsa65_ed25519_sign(PrivateKey, [], Signature, [context([0,255]), deterministic(false)]),
		mldsa65_ed25519::verify(PublicKey, [], Signature, [context([0,255])]).

	% Exchange one component at a time between the two RFC signatures.
	% The other component still verifies under the empty context.
	test(crypto_mldsa65_ed25519_requires_both, deterministic) :-
		vector(PublicKey, Signature, Other),
		message(Message),
		take(3309, Signature, ML, Ed),
		take(3309, Other, OtherML, OtherEd),
		append(ML, OtherEd, BadEd),
		append(OtherML, Ed, BadML),
		\+ mldsa65_ed25519::verify(PublicKey, Message, BadEd),
		\+ mldsa65_ed25519::verify(PublicKey, Message, BadML),
		\+ mldsa65_ed25519::verify(PublicKey, Message, ML),
		\+ mldsa65_ed25519::verify(PublicKey, Message, Ed).

	test(crypto_mldsa65_ed25519_wrong_message, fail) :-
		vector(PublicKey, Signature, _),
		message(Message),
		mldsa65_ed25519::verify(PublicKey, [0| Message], Signature).

	test(crypto_mldsa65_ed25519_malformed_inputs, deterministic) :-
		vector(PublicKey, Signature, _),
		message(Message),
		PublicKey = [_| Tail],
		Signature = [_| Rest],
		\+ mldsa65_ed25519::verify(Tail, Message, Signature),
		\+ mldsa65_ed25519::verify([256| Tail], Message, Signature),
		\+ mldsa65_ed25519::verify(PublicKey, [foo], Signature),
		\+ mldsa65_ed25519::verify(PublicKey, Message, [0| Signature]),
		\+ mldsa65_ed25519::verify(PublicKey, Message, [_| Rest]).

	test(crypto_mldsa65_ed25519_sign_context, true(Caught == true)) :-
		catch(crypto::mldsa65_ed25519_sign([], [], _),
			error(type_error(list(byte, 64), []), logtalk(mldsa65_ed25519_sign([], [], _), _)), Caught = true).

	test(crypto_mldsa65_ed25519_protocol_sign_context, true(Caught == true)) :-
		catch(mldsa65_ed25519::sign([], [], _),
			error(type_error(list(byte, 64), []), logtalk(sign([], [], _), _)), Caught = true).

	test(crypto_mldsa65_ed25519_protocol_verify_context, true(Caught == true)) :-
		catch(mldsa65_ed25519::verify([], [], [], [bad(1)]),
			error(domain_error(mldsa65_options, [bad(1)]), logtalk(verify([], [], [], [bad(1)]), _)), Caught = true).

	test(crypto_mldsa65_ed25519_short_key, error(type_error(list(byte, 64), []))) :-
		mldsa65_ed25519::public_key([], _).

	test(crypto_mldsa65_ed25519_unbound_key, error(instantiation_error)) :-
		mldsa65_ed25519::sign(_, [], _).

	test(crypto_mldsa65_ed25519_bad_message, error(domain_error(byte, 256))) :-
		private_key(PrivateKey),
		mldsa65_ed25519::sign(PrivateKey, [256], _).

	test(crypto_mldsa65_ed25519_context_too_long, error(domain_error(mldsa65_context, _))) :-
		private_key(PrivateKey),
		integer::sequence(0, 255, Context),
		mldsa65_ed25519::sign(PrivateKey, [], _, [context(Context)]).

	test(crypto_mldsa65_ed25519_verify_mode, error(domain_error(mldsa65_options, _))) :-
		mldsa65_ed25519::verify([], [], [], [deterministic(true)]).

	test(crypto_mldsa65_ed25519_duplicate_option, error(domain_error(mldsa65_options, _))) :-
		private_key(PrivateKey),
		mldsa65_ed25519::sign(PrivateKey, [], _, [context([]), context([])]).

	vector(PublicKey, Signature, SignatureWithContext) :-
		vector_(PublicKey, Signature, SignatureWithContext),
		!.

	% RFC 10073 Appendix E, id-MLDSA65-Ed25519-SHA512.
	% Base64 values m, ctx, sk, pk, s and sWithContext in raw form.
	message(Message) :-
		base64::parse(atom('VGhlIHF1aWNrIGJyb3duIGZveCBqdW1wcyBvdmVyIHRoZSBsYXp5IGRvZy4='), Message).

	application_context(Context) :-
		base64::parse(atom('VGhlIGxldGhhcmdpYywgY29sb3JsZXNzIGRvZyBzYXQgYmVuZWF0aCB0aGUgZW5lcmdldGljLCBzdGF0aW9uYXJ5IGZveC4='), Context).

	private_key(PrivateKey) :-
		base64::parse(atom('I6V4IFKJVV5l3fVnYBy0cV+1k6d5ao9x1mjDvKh22Tdg6XQfX7imizxJC5Pkqg5dgiBu87jiJC4bz0cp8uFGqg=='), PrivateKey).

	% Keep each chunk on a four-character boundary for independent decoding.
	decode_chunks([], []).
	decode_chunks([Base64| Chunks], Bytes) :-
		base64::parse(atom(Base64), Chunk),
		append(Chunk, Tail, Bytes),
		decode_chunks(Chunks, Tail).

	rfc_vector(PublicKey, Signature, SignatureWithContext) :-
		decode_chunks([
			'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'
		], PublicKey),
		decode_chunks([
			'Fxh/AyW+vDUEOBaRjZgvhcgBJWxZG7F3srk+MQFAn86a2iNyE4ao4VordDdneekbIWRWOZlL7oRTdG+LzOjaEajDIYyBpbnoOWRfJueizqcfa9J0hs9E+Yy83JPRDlyL',
			'hm512PgF+N9ng8b13ThGqd24xRaMVg4J7M2sZePHfLsURo76MQwyzMI3SuBzan1wQyfxHjxcdPGo87gXQBmkWYpbx4lbSufgf2jSfl92YItblKAyN6Dk5aU/VOwb3cp7',
			'5eM+TS7JpKX8HIg0bkUj2Oqwymbr1a8JMbk7W7xMU+OcAFRcAj+e7Ju1+TgPGm7IfDKrjLD6DVs9MwZ4fnr5RnoyIVWBQ+vbNGL6EWRjGJc1a7WHBVAbHDrNv1o6Rb6c',
			'wnGMv+wBUBh2Gn4a0/jgIBZx7beVWF+1EwOReswwuYRHi6vmtIkXkmi7Pa9TcTcDyjTA1FgJxhpke0CMWY4kHcs4+2oFMcsnhpx2H0ck/8XTTg0maM77QQHhmkd5RVdA',
			'MGnbjaTSQPNOo1otHSNL+kp8TILiOoCeoRKzypTRfJ8wM9rniqAzzaYW9YfdjKOBt5acMkCvSx0bUuF53V9nIgLgAOZFx2BV2MBJQOiC95SnJpJ8SMSFuQJk6OSLy0cr',
			'n8mW42D41KSGzoxTShQMu3S0v+LY3it4ixggFQUhQd1urVpKD0Iu4u7AZpg2G/G9J9cjDp2met8F6BjEKKZbVZg1YuhnPiLIRc9XhTHAtpEajjwmOiShljrcDu5zYk+T',
			'B/3nbCCz6m/gy0BEw4LCuiotKqBrSR4EnrgjTSfBRDXEuSFy+krJ6tHxnHKkwbxqLAeXkPOP7KX8OnzotuyethttX4JUg06UfS9TVGS9jy7dTLJBy0VvZZSDnyfK1lyf',
			'g4pFcPGGHlyH4ie8vlryIpXbOjsM2CdaJDYhG0IPOSJgSQJUUWIsL6wFv7vcLpAdPlOKo8PsBqp6dOr2JEH3xHkADCU3aQtibuT25KZNmYLaanb8/vwCjgFcLa2lheCa',
			'KeHwPRwqKLU9bJbX9mPJZ/3/MVk0ocyZb/Il1pEQL0oKkpcpX//xGggJas1CtvQFRJPtJNDe/ssnhGQ7yfHzA1F9Tc9jCfhHM3xFwXwypoeV1RbpPxXdwQUfLzYNVfVl',
			'HblftQTYjfBAmtQvnnAVExwPUcPhP6JCrIczDU4lWP55xJf9bpNd43/+/6ubp9tv2YTQev31xM937nVZqBDOPozJFSZaGnuq9p+WIFiYMtjfhK2J0aTWQWpDIpIq8r1u',
			'GznkSjI/NhUmupVNzG5elBxSrTfJIhzel2XNKZt1yDklX8GaDDlrK9yRru6dSmbHNnmPO1qgfNjey63vf+edoWmrCzUVDt74rBAzkhVEvMwved/c1n0BVKK6TLlgzFI1',
			'U0DwI29wYiBqulMIeATORHAC6oFRNE4CQk/fgWxJco+rAKPFm/16S5eT+iNSUhEwQ7DRcrFuEY+Ao8negVJxq5PMXhiKI1MU02gFoYMEmQi+DriHMLAQerKlUJ2P7ecR',
			'yOCy+TETlAsyaJHwlDrlQbAEVnIHidzILHMjRHW6qjEPZ2yAYins0l2n/shsQwZwD8sT+H8ya4JieOto0KpI1nHntvM9u4RgJaQBnIeuPWbQMYCXY/6ah0/L4+gnIrm6',
			'yM4G6l3vovupqUnrWO9t3MIXATDoaYu+iSFd1iYNEy7PPLVlXott5zs9TMTdlMJZhnnwEr2jiuwvXoPV6Gr4/CLUXzw0N2So4nHwBbDeSWeq9DCVJ3Knrf/mMhunONK8',
			'1NZj03nBSKuEtwPZKhtRVugTKNSh88FMXnymc+bxNNydhGW66fBw+dAFUOPDh9HYAIBSpLuPHBOxsHd+5eALled3gjnSHh990tTlfc4eBG0ncckOQjKn9MWejU4RLydc',
			'0nWhsKzJ/zFicix5mH/cjUoas6ejhUPP/e56sy7FTnqK6V/nZ/l9bfCdpmjkn6ii1iXpLVzDlPjUjBGwZqG4NO4+hEzqO9CmPk6mErjLv/DwxLAOIK2gDr9w7EeAt42k',
			'M8pooLK/FwGiT5s86d5QNwS3gXsIGjzkkYG3uPNaOyD/mUH2XnLo0WI+ZW6YwIUwZ90XIE/cvoJT+I+b+vRlCz5uubESAUDv2N9LSrxZkRK+kPJJGXJoLM/vJ6eZfNUH',
			'00E2/t8/wThXlh4T+WeMO5QTo4Sb01CXWzpUpXRmwxxLm72duZLVo2ewDlUula1IBMU4UOPIzghJQ1Y41lPX0nbdm4xC/pZVAYMt5WvrHWL9sA/A6EJ7REpQ8e8WNRZz',
			'804UDr9odecF2O65LSKZTT0362UqibVwsDkAa2paxn62luSAuC2jicLCdXBga5Kz2HGjccZoUwi0sAM0wtYe/5cEulzOQAu1YrvNoJpI7AlIIYukEesyRvykbGG9iL5R',
			'q0lctWk00J8I/u7wOnxJbQwjPnRyNg988C2fEELR8uAXd2KU0+J3zK7tqxNQs1AN9iqGJuObEWj9H0FRc5pQ3sloY+HBvKEcy3sz/2CgMwpqt/m5NonLvQIuibbKut2x',
			'R+moa4YoJO54qKnBVjPXHZy2glgVSLMJbcMfDfyN+pJKWl64b9x5F19D/wUCL0FuwQ01uLCrs3dg7jcfMXOzx68GVzA3vBBxoatpsCZnHVNHna+HPhmonNaZD16unsJZ',
			'qQ5KF5dKeqJys4eC+wsEMP0+w0v7H2Ta0XbLK6gn56FNeBXNCBAoHVmQk0Q5nLmP5Zv7xmIyIMS7Lqvp2yb6GHK2n2Qv2+tKYbIEfq+l4FIMp8/2x7tcaCoBDZ6NAMae',
			'lrk00TpkDVUXIauNVQE1omyzt/4wE16n86YnjuChvC+sLkEntsaAEnKHANqIzPD/WeM/9LASJzcedlufqbGA2igK38twHJ1vBwHtaKCYx6CzoQvOh6SydXxRD4hMHprS',
			'lBUtv76mxtBxEeBkg8iBLNVhmEVTqj70BrsyvoKBp7DMivgWn/8vG5FiZ0lLAJwR/49MpMFKGDyfgms7xWbBmumhYHlwIDKTH+wQ0DU+RVcyJ24ETMbrPL8BDjE6/7Zj',
			'/xa3mRuWBOYkkpd569fuE/lUWohiZQ+3UAg14JlMsFvNLTAd1DZPhR/G6lqNy/fe6NYnfUHM+qbJc4aZCrvsZzi9/751ytzmxKCEqaujeIVCDjmKg6BZfs8RAWQ0AVYh',
			'b42MAAnTt2iqgrtSUxljuuaFZHnjtMubokO5EJvQzGTg2SD2hYEWG6XRVnMFWKMzDHDVQLbDvn91znvMNABXZMp0WWw4UaxwBa0u3AeIHnlg6sxoFNiz9WcaGAu2trHD',
			'gjdO1wsCmxulunxzmOkBIO3Varc7ctvTtI10yWCfgMJHTXH4aCTbutUIgBw9jF2+SZMurzvrygOWjhCaew8PopVJ320XUzOrKYgiF9Qx/FhZR0972atOq52HdODl/WXy',
			'2tk2rzP1LNHWhy0K59FwiUNubWa3q7ZTZ0saGA9c0e2QbYGAc9MgMKXB9mthuLda7V35EhM/MAHEZ+8Qk75GYPu3Ef8/nJzEYdJGKliNtaFY+iUZutWLNuMEQcIcuRmB',
			'RhFHnI/75akCSqI2v6Jxe1n4h/TzNqpsC8shZ7ewsJVNDQ8xucysUPjqVhQ6pNMhyddUSo+ajJm9ZOXHXTmgGOS4dtFajI75QAHxyzEMPCg7AMTQ1JOV2SOtgqBO1MhE',
			'KJIC2G46ZCW0MTklRdQ+VgcDe5Zd4zvy3qYHv/J5cKy8OiLZ/90BNR8/eh1zycRG9BLED5nNJzpXZZmKgbTrfIPdHtjo4Unv3nXvn57/x+FKegcblMPlUZemQmxSF0OY',
			'6v99+HXQ7I+sYY0tK9j8L1vzUkUonwUBCa0+hQx6elg7OMJ2hLTBFP8kSdI+y7qN0TnY0SL6eQm1ayMBkK/geJpMyKAHpUMM8WHR0wJgWz2kuBFNbT6GDtF3f9vqU7+a',
			'9NmuzcUixiDIzEnFAyKeN0SFIDkejIkapjAcrFuWRN8lCs2Sjzwh6LQ5Tdv3AhdO5bgNh9aRULWYjXqk05kVLZxv6ONuWhNYWRhVG2wxBme9kF2u6PKxbF8yjmfkTdn/',
			'pVyyQKgRzlCmVPX0Qu0bFAjXmhgc1lzQYBkCMWrvIlN54+a2FxN71sMELqf6z9cJVPKSQt5JzgTIOHygYlCtQqZ1wynsC/BswnYkT15lJZsPaz6MQxiJwmOR4XuXhDrI',
			'1pD6BWkk1FAfzBnIS0sPVgE0yqqhxoL2WlVQqf01aa43kNoZHwHE0fSJnynk4gRcBsinWHmw/Agi02lytNddP6PUKsNROGeRZaq++AXJLrwaO22NrdkEBy0xMjU9T565',
			'FCxKdhYbWOABAhMfcrm+y8/R2f0OOWV5jrTR2e4AAAAAAAAAAAAABhAUGCQtS+Qwp2u3GEqTvmduwfKip6qsRtx1CHyQ9MrV7V3OiI3kb7N99IqGEHLedwNnzpChbu/E',
			'jLW1gNehm0bSGvlKBQ=='
		], Signature),
		decode_chunks([
			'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',
			'v33xnH83QYFqsx1iAw=='
		], SignatureWithContext).

:- end_object.
