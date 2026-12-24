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


:- category(crypto_key_pbes2,
	complements(crypto)).

	:- info([
		version is 1:1:1,
		author is 'Paulo Moura',
		date is 2026-12-23,
		comment is 'Encrypted PKCS #8 private keys using PBES2 with PBKDF2-HMAC-SHA-256 and AES-256-CBC. Passwords are byte lists. CBC does not authenticate the key.',
		see_also is [crypto_key_der, crypto_key_pem, der, pem, cbc]
	]).

	:- public(encrypted_private_key_der/4).
	:- mode(encrypted_private_key_der(@atom, @list(byte), @list(byte), -list(byte)), one_or_error).
	:- mode(encrypted_private_key_der(?atom, -list(byte), @list(byte), @list(byte)), zero_or_one_or_error).
	:- info(encrypted_private_key_der/4, [
		comment is 'Encrypts a private key as DER EncryptedPrivateKeyInfo when ``DER`` is a variable. Otherwise decrypts it, checking or inferring ``Algorithm``. Decryption fails for unsupported formats or parameters, a mismatched algorithm, excessive iteration counts or an incorrect password.',
		argnames is ['Algorithm', 'PrivateKey', 'Password', 'DER'],
		remarks is [
			'Encryption' - 'Uses 600000 PBKDF2 iterations.',
			'Decryption' - 'Rejects PBKDF2 iteration counts above 600000.'
		],
		see_also is [encrypted_private_key_der/5],
		exceptions is [
			'``DER`` and ``Algorithm`` are variables' - instantiation_error,
			'``DER`` is a variable and ``PrivateKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``DER`` is a non-variable partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Password`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``DER`` is a variable and ``PrivateKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'PrivateKey'),
			'``DER`` is neither a partial list nor a list' - type_error(list(byte), 'DER'),
			'``Password`` is neither a partial list nor a list' - type_error(list(byte), 'Password'),
			'An element ``Byte`` of ``Password``, the input ``PrivateKey`` or the input ``DER`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'An element ``Byte`` of ``Password``, the input ``PrivateKey`` or the input ``DER`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Secure random bytes for the salt or IV are unavailable' - resource_error(secure_random),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm'),
			'The length ``Length`` of the input ``DER`` byte list exceeds 256 bytes' - domain_error(maximum_der_key_length(256), 'Length'),
			'The input ``DER`` byte list within the size limit is malformed or contains trailing data' - representation_error(der)
		]
	]).

	:- public(encrypted_private_key_der/5).
	:- mode(encrypted_private_key_der(@atom, @list(byte), @list(byte), -list(byte), @list(compound)), one_or_error).
	:- mode(encrypted_private_key_der(?atom, -list(byte), @list(byte), @list(byte), @list(compound)), zero_or_one_or_error).
	:- info(encrypted_private_key_der/5, [
		comment is 'Encrypts a private key as DER EncryptedPrivateKeyInfo when ``DER`` is a variable. Otherwise decrypts it, checking or inferring ``Algorithm``. Decryption fails for unsupported formats or parameters, a mismatched algorithm, excessive iteration counts or an incorrect password.',
		argnames is ['Algorithm', 'PrivateKey', 'Password', 'DER', 'Options'],
		remarks is [
			'Encryption' - 'Use ``iterations(Count)`` to set the PBKDF2 iteration count. The default is 600000.',
			'Decryption' - 'Use ``max_iterations(Count)`` to limit the PBKDF2 iteration count. The default limit is 600000.'
		],
		see_also is [encrypted_private_key_der/4],
		exceptions is [
			'``DER`` and ``Algorithm`` are variables' - instantiation_error,
			'``DER`` is a variable and ``PrivateKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``DER`` is a non-variable partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Password`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Options`` is not ground' - instantiation_error,
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``DER`` is a variable and ``PrivateKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'PrivateKey'),
			'``DER`` is neither a partial list nor a list' - type_error(list(byte), 'DER'),
			'``Password`` is neither a partial list nor a list' - type_error(list(byte), 'Password'),
			'An element ``Byte`` of ``Password``, the input ``PrivateKey`` or the input ``DER`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'``Count`` in the selected option is not an integer' - type_error(integer, 'Count'),
			'An element ``Byte`` of ``Password``, the input ``PrivateKey`` or the input ``DER`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Count`` is an integer less than one' - domain_error(positive_integer, 'Count'),
			'``Options`` contains more than one option or an option unsupported for this operation' - domain_error(pbes2_options, 'Options'),
			'Secure random bytes for the salt or IV are unavailable' - resource_error(secure_random),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm'),
			'The length ``Length`` of the input ``DER`` byte list exceeds 256 bytes' - domain_error(maximum_der_key_length(256), 'Length'),
			'The input ``DER`` byte list within the size limit is malformed or contains trailing data' - representation_error(der)
		]
	]).

	:- public(read_encrypted_private_key_pem/4).
	:- mode(read_encrypted_private_key_pem(@compound, ?atom, -list(byte), @list(byte)), zero_or_one_or_error).
	:- info(read_encrypted_private_key_pem/4, [
		comment is 'Reads one ``ENCRYPTED PRIVATE KEY`` block, checking or inferring ``Algorithm``. Fails for a different label, unsupported formats or parameters, a mismatched algorithm, excessive iteration counts or failed decryption.',
		argnames is ['Source', 'Algorithm', 'PrivateKey', 'Password'],
		remarks is [
			'Decryption' - 'Rejects PBKDF2 iteration counts above 600000.'
		],
		see_also is [read_encrypted_private_key_pem/5],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Source`` is ``atom(Atom)`` and ``Atom`` is a variable' - instantiation_error,
			'``Source`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Source`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Source`` is ``chars(Chars)`` and ``Chars`` is a partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Source`` is ``codes(Codes)`` and ``Codes`` is a partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Password`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Source`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Source`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support input' - type_error(stream_or_alias(input), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Password`` is neither a partial list nor a list' - type_error(list(byte), 'Password'),
			'An element ``Byte`` of the ``Password`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Source`` is a compound term with an unsupported functor or arity' - domain_error(pem_source, 'Source'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'An element ``Byte`` of the ``Password`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm'),
			'The text does not contain exactly one well-formed PEM block' - representation_error(pem),
			'The payload is not canonical Base64 after whitespace removal' - representation_error(base64),
			'The length ``Length`` of the DER payload exceeds 256 bytes' - domain_error(maximum_der_key_length(256), 'Length'),
			'The DER payload within the size limit is malformed or contains trailing data' - representation_error(der)
		]
	]).

	:- public(read_encrypted_private_key_pem/5).
	:- mode(read_encrypted_private_key_pem(@compound, ?atom, -list(byte), @list(byte), @list(compound)), zero_or_one_or_error).
	:- info(read_encrypted_private_key_pem/5, [
		comment is 'Reads one ``ENCRYPTED PRIVATE KEY`` block, checking or inferring ``Algorithm``. Fails for a different label, unsupported formats or parameters, a mismatched algorithm, excessive iteration counts or failed decryption.',
		argnames is ['Source', 'Algorithm', 'PrivateKey', 'Password', 'Options'],
		remarks is [
			'Decryption' - 'Use ``max_iterations(Count)`` to limit the PBKDF2 iteration count. The default limit is 600000.'
		],
		see_also is [read_encrypted_private_key_pem/4],
		exceptions is [
			'``Source`` is a variable' - instantiation_error,
			'``Source`` is ``atom(Atom)`` and ``Atom`` is a variable' - instantiation_error,
			'``Source`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Source`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Source`` is ``chars(Chars)`` and ``Chars`` is a partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Source`` is ``codes(Codes)`` and ``Codes`` is a partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Password`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Options`` is not ground' - instantiation_error,
			'``Source`` is neither a variable nor a compound term' - type_error(compound, 'Source'),
			'``Source`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Source`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support input' - type_error(stream_or_alias(input), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``Password`` is neither a partial list nor a list' - type_error(list(byte), 'Password'),
			'An element ``Byte`` of the ``Password`` list is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'``Count`` in the selected option is not an integer' - type_error(integer, 'Count'),
			'``Source`` is a compound term with an unsupported functor or arity' - domain_error(pem_source, 'Source'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'An element ``Byte`` of the ``Password`` list is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Count`` is an integer less than one' - domain_error(positive_integer, 'Count'),
			'``Options`` contains more than one option or an option unsupported for this operation' - domain_error(pbes2_options, 'Options'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'The file ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm'),
			'The text does not contain exactly one well-formed PEM block' - representation_error(pem),
			'The payload is not canonical Base64 after whitespace removal' - representation_error(base64),
			'The length ``Length`` of the DER payload exceeds 256 bytes' - domain_error(maximum_der_key_length(256), 'Length'),
			'The DER payload within the size limit is malformed or contains trailing data' - representation_error(der)
		]
	]).

	:- public(write_encrypted_private_key_pem/4).
	:- mode(write_encrypted_private_key_pem(+compound, @atom, @list(byte), @list(byte)), zero_or_one_or_error).
	:- info(write_encrypted_private_key_pem/4, [
		comment is 'Writes one ``ENCRYPTED PRIVATE KEY`` block with a fresh salt and IV. Checks the algorithm and key before writing to the sink. Fails if the generated PEM differs from the text supplied in the sink.',
		argnames is ['Sink', 'Algorithm', 'PrivateKey', 'Password'],
		remarks is [
			'Encryption' - 'Uses 600000 PBKDF2 iterations.'
		],
		see_also is [write_encrypted_private_key_pem/5],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Sink`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Sink`` is ``chars(Chars)`` and ``Chars`` is a non-variable partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Sink`` is ``codes(Codes)`` and ``Codes`` is a non-variable partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Algorithm`` is a variable' - instantiation_error,
			'``PrivateKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``Password`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Sink`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Sink`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support output' - type_error(stream_or_alias(output), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``PrivateKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'PrivateKey'),
			'``Password`` is neither a partial list nor a list' - type_error(list(byte), 'Password'),
			'An element ``Byte`` of ``Password`` or ``PrivateKey`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Sink`` is a compound term with an unsupported functor or arity' - domain_error(pem_sink, 'Sink'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'An element ``Byte`` of ``Password`` or ``PrivateKey`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'A directory in ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'Secure random bytes for the salt or IV are unavailable' - resource_error(secure_random),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm')
		]
	]).

	:- public(write_encrypted_private_key_pem/5).
	:- mode(write_encrypted_private_key_pem(+compound, @atom, @list(byte), @list(byte), @list(compound)), zero_or_one_or_error).
	:- info(write_encrypted_private_key_pem/5, [
		comment is 'Writes one ``ENCRYPTED PRIVATE KEY`` block with a fresh salt and IV. Checks the algorithm and key before writing to the sink. Fails if the generated PEM differs from the text supplied in the sink.',
		argnames is ['Sink', 'Algorithm', 'PrivateKey', 'Password', 'Options'],
		remarks is [
			'Encryption' - 'Use ``iterations(Count)`` to set the PBKDF2 iteration count. The default is 600000.'
		],
		see_also is [write_encrypted_private_key_pem/4],
		exceptions is [
			'``Sink`` is a variable' - instantiation_error,
			'``Sink`` is ``file(Path)`` and ``Path`` is a variable' - instantiation_error,
			'``Sink`` is ``stream(Stream)`` and ``Stream`` is a variable' - instantiation_error,
			'``Sink`` is ``chars(Chars)`` and ``Chars`` is a non-variable partial list or a list with an element ``Char`` which is a variable' - instantiation_error,
			'``Sink`` is ``codes(Codes)`` and ``Codes`` is a non-variable partial list or a list with an element ``Code`` which is a variable' - instantiation_error,
			'``Algorithm`` is a variable' - instantiation_error,
			'``PrivateKey`` is a partial list or a list of the required length with a variable element' - instantiation_error,
			'``Password`` is a partial list or a list with an element ``Byte`` which is a variable' - instantiation_error,
			'``Options`` is not ground' - instantiation_error,
			'``Sink`` is neither a variable nor a compound term' - type_error(compound, 'Sink'),
			'``Sink`` is ``atom(Atom)`` and ``Atom`` is neither a variable nor an atom' - type_error(atom, 'Atom'),
			'``Sink`` is ``file(Path)`` and ``Path`` is neither a variable nor an atom' - type_error(atom, 'Path'),
			'An element ``Char`` of the ``Chars`` list is neither a variable nor an atom' - type_error(atom, 'Char'),
			'``Chars`` is neither a partial list nor a list' - type_error(chars, 'Chars'),
			'``Codes`` is neither a partial list nor a list' - type_error(codes, 'Codes'),
			'An element ``Code`` of the ``Codes`` list is neither a variable nor an integer' - type_error(integer, 'Code'),
			'``Stream`` does not support output' - type_error(stream_or_alias(output), 'Stream'),
			'``Stream`` is an open binary stream' - type_error(stream_or_alias(type(text)), 'Stream'),
			'``Algorithm`` is neither a variable nor an atom' - type_error(atom, 'Algorithm'),
			'``PrivateKey`` is neither a partial list nor a list of the length ``Size`` required by ``Algorithm``' - type_error(list(byte, 'Size'), 'PrivateKey'),
			'``Password`` is neither a partial list nor a list' - type_error(list(byte), 'Password'),
			'An element ``Byte`` of ``Password`` or ``PrivateKey`` is neither a variable nor an integer' - type_error(integer, 'Byte'),
			'``Options`` is ground but not a list' - type_error(list(compound), 'Options'),
			'An element ``Option`` of the ``Options`` list is not a compound term' - type_error(compound, 'Option'),
			'``Count`` in the selected option is not an integer' - type_error(integer, 'Count'),
			'``Sink`` is a compound term with an unsupported functor or arity' - domain_error(pem_sink, 'Sink'),
			'An atom ``Char`` in ``Chars`` is not a single character' - domain_error(character, 'Char'),
			'An integer ``Code`` in ``Codes`` is not a valid character code' - domain_error(character_code, 'Code'),
			'``Stream`` is neither a variable, a stream term nor an alias' - domain_error(stream, 'Stream'),
			'An element ``Byte`` of ``Password`` or ``PrivateKey`` is an integer but not a valid byte' - domain_error(byte, 'Byte'),
			'``Count`` is an integer less than one' - domain_error(positive_integer, 'Count'),
			'``Options`` contains more than one option or an option unsupported for this operation' - domain_error(pbes2_options, 'Options'),
			'Opening ``Path`` is not permitted' - permission_error(open, source_sink, 'Path'),
			'A directory in ``Path`` does not exist' - existence_error(source_sink, 'Path'),
			'``Stream`` is not an open stream' - existence_error(stream, 'Stream'),
			'Secure random bytes for the salt or IV are unavailable' - resource_error(secure_random),
			'``Algorithm`` is an atom but not a supported key algorithm' - domain_error(key_algorithm, 'Algorithm')
		]
	]).

	:- uses(type, [
		check/3
	]).

	encrypted_private_key_der(Algorithm, PrivateKey, Password, DER) :-
		context(Context),
		key_der(Algorithm, PrivateKey, Password, DER, [], Context).

	encrypted_private_key_der(Algorithm, PrivateKey, Password, DER, Options) :-
		context(Context),
		key_der(Algorithm, PrivateKey, Password, DER, Options, Context).

	key_der(Algorithm, PrivateKey, Password, DER, Options, Context) :-
		(	var(DER) ->
			encrypt_key(Algorithm, PrivateKey, Password, Options, DER, Context)
		;	check_import(Algorithm, Password, Options, Limit, Context),
			check(list(byte), DER, Context),
			decrypt_key(DER, Password, Limit, Algorithm, PrivateKey, Context)
		).

	read_encrypted_private_key_pem(Source, Algorithm, PrivateKey, Password) :-
		context(Context),
		read_key(Source, Algorithm, PrivateKey, Password, [], Context).

	read_encrypted_private_key_pem(Source, Algorithm, PrivateKey, Password, Options) :-
		context(Context),
		read_key(Source, Algorithm, PrivateKey, Password, Options, Context).

	read_key(Source, Algorithm, PrivateKey, Password, Options, Context) :-
		check(compound, Source, Context),
		check_import(Algorithm, Password, Options, Limit, Context),
		::read_key_block(Source, 'ENCRYPTED PRIVATE KEY', DER, Context),
		decrypt_key(DER, Password, Limit, Algorithm, PrivateKey, Context).

	write_encrypted_private_key_pem(Sink, Algorithm, PrivateKey, Password) :-
		context(Context),
		write_key(Sink, Algorithm, PrivateKey, Password, [], Context).

	write_encrypted_private_key_pem(Sink, Algorithm, PrivateKey, Password, Options) :-
		context(Context),
		write_key(Sink, Algorithm, PrivateKey, Password, Options, Context).

	write_key(Sink, Algorithm, PrivateKey, Password, Options, Context) :-
		check(pem_sink, Sink, Context),
		encrypt_key(Algorithm, PrivateKey, Password, Options, DER, Context),
		::write_key_block(Sink, 'ENCRYPTED PRIVATE KEY', DER, Context).

	check_import(Algorithm, Password, Options, Limit, Context) :-
		::check_key_filter(Algorithm, Context),
		check(list(byte), Password, Context),
		iteration_option(Options, import, Limit, Context).

	iteration_option(Options, Operation, Count, Context) :-
		check(ground(list(compound)), Options, Context),
		(	Options == [] ->
			Count = 600000
		;	Operation == export, Options = [iterations(Count)] ->
			check(positive_integer, Count, Context)
		;	Operation == import, Options = [max_iterations(Count)] ->
			check(positive_integer, Count, Context)
		;	throw(error(domain_error(pbes2_options, Options), Context))
		).

	encrypt_key(Algorithm, PrivateKey, Password, Options, DER, Context) :-
		check(list(byte), Password, Context),
		iteration_option(Options, export, Iterations, Context),
		::encode_key(private_key, Algorithm, PrivateKey, Plaintext, Context),
		catch(
			(secure_random::bytes(16, Salt), secure_random::bytes(16, IV)),
			error(Error, logtalk(_, _)),
			throw(error(Error, Context))
		),
		::pbkdf2(sha256, Password, Salt, Iterations, 32, Key),
		cbc::encrypt_padded(aes256, Key, IV, Plaintext, Ciphertext),
		hmac_sha256(PRF),
		envelope(Salt, Iterations, [sequence([PRF, null])], IV, Ciphertext, Term),
		der::generate(Term, DER).

	decrypt_key(DER, Password, Limit, Algorithm, PrivateKey, Context) :-
		% Bound the DER parser and validate all parameters before the KDF.
		::parse_key(DER, encrypted_private_key, Term, Context),
		envelope(Salt, Iterations, Parameters, IV, Ciphertext, Term),
		valid_parameters(Parameters),
		Iterations > 0, Iterations =< Limit,
		list::length(Salt, SaltLength),
		SaltLength >= 8, SaltLength =< 64,
		list::length(IV, 16),
		% The supported PrivateKeyInfo encodings occupy four or six padded blocks.
		list::length(Ciphertext, Length),
		(	Length =:= 64 -> true ; Length =:= 96 ),
		::pbkdf2(sha256, Password, Salt, Iterations, 32, Key),
		catch(cbc::decrypt_padded(aes256, Key, IV, Ciphertext, Plaintext), error(domain_error(pkcs7_padding, _), _), fail),
		% An invalid plaintext is a failed decryption, just like invalid padding.
		catch(der::parse(Plaintext, Inner), error(domain_error(der_byte_sequence, _), _), fail),
		::decode_key(private_key, Algorithm, PrivateKey, Inner).

	% RFC 8018 Appendix A. PBES2, PBKDF2 and AES-256-CBC, respectively.
	envelope(Salt, Iterations, Parameters, IV, Ciphertext, sequence([
		sequence([oid([1,2,840,113549,1,5,13]), sequence([
			sequence([oid([1,2,840,113549,1,5,12]), sequence([octet_string(Salt), integer(Iterations)| Parameters])]),
			sequence([oid([2,16,840,1,101,3,4,1,42]), octet_string(IV)])
		])]),
		octet_string(Ciphertext)
	])).

	% keyLength is optional. An omitted PRF denotes HMAC-SHA-1.
	valid_parameters(Parameters) :-
		(	Parameters = [integer(32), PRF] -> true
		;	Parameters = [PRF]
		),
		hmac_sha256(OID),
		(	PRF == sequence([OID, null]) -> true
		;	PRF == sequence([OID])
		).

	hmac_sha256(oid([1,2,840,113549,2,9])).

:- end_category.
