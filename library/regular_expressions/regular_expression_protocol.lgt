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


:- protocol(regular_expression_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-11,
		comment is 'Portable regular expression matching protocol.'
	]).

	:- public(matches/2).
	:- mode(matches(+text, +text), zero_or_one_or_error).
	:- info(matches/2, [
		comment is 'True when the entire text matches the pattern using default options.',
		argnames is ['Pattern', 'Text'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(matches/3).
	:- mode(matches(+text, +text, +list(compound)), zero_or_one_or_error).
	:- info(matches/3, [
		comment is 'True when the entire text matches the pattern using the given options.',
		remarks is [
			'Options' - 'Boolean options ``case_insensitive``, ``dotall``, and ``multiline`` default to ``false``. The ``newline`` option accepts ``lf`` (the default), ``cr``, ``crlf``, ``anycrlf``, ``any``, or ``nul``. The ``bsr`` option accepts ``unicode`` (the default) or ``anycrlf`` and controls ``\\R``. The first occurrence takes precedence. Newline and BSR settings at the start of the pattern override their respective options. Scoped modifiers override Boolean settings within their scope.'
		],
		argnames is ['Pattern', 'Text', 'Options'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(search/5).
	:- mode(search(+text, +text, -integer, -integer, -list(compound)), zero_or_one_or_error).
	:- info(search/5, [
		comment is 'Returns the first leftmost match, its zero-based character offset and length, and its captures in opening-parenthesis order using default options. Each capture is ``capture(Start, Length, Text)`` or ``unmatched``.',
		argnames is ['Pattern', 'Text', 'Start', 'Length', 'Captures'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(search/6).
	:- mode(search(+text, +text, -integer, -integer, -list(compound), +list(compound)), zero_or_one_or_error).
	:- info(search/6, [
		comment is 'Returns the first leftmost match, its zero-based character offset and length, and its captures in opening-parenthesis order using the given options. Each capture is ``capture(Start, Length, Text)`` or ``unmatched``.',
		remarks is [
			'Options' - 'Boolean options ``case_insensitive``, ``dotall``, and ``multiline`` default to ``false``. The ``newline`` option accepts ``lf`` (the default), ``cr``, ``crlf``, ``anycrlf``, ``any``, or ``nul``. The ``bsr`` option accepts ``unicode`` (the default) or ``anycrlf`` and controls ``\\R``. The first occurrence takes precedence. Newline and BSR settings at the start of the pattern override their respective options. Scoped modifiers override Boolean settings within their scope.'
		],
		argnames is ['Pattern', 'Text', 'Start', 'Length', 'Captures', 'Options'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(find_all/3).
	:- mode(find_all(+text, +text, -list(compound)), one_or_error).
	:- info(find_all/3, [
		comment is 'Returns non-overlapping matches as ``match(Start, Length, Text, Captures)`` terms using default options.',
		argnames is ['Pattern', 'Text', 'Matches'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(find_all/4).
	:- mode(find_all(+text, +text, -list(compound), +list(compound)), one_or_error).
	:- info(find_all/4, [
		comment is 'Returns non-overlapping matches as match(Start, Length, Text, Captures) terms using the given options.',
		remarks is [
			'Options' - 'Boolean options ``case_insensitive``, ``dotall``, and ``multiline`` default to ``false``. The ``newline`` option accepts ``lf`` (the default), ``cr``, ``crlf``, ``anycrlf``, ``any``, or ``nul``. The ``bsr`` option accepts ``unicode`` (the default) or ``anycrlf`` and controls ``\\R``. The first occurrence takes precedence. Newline and BSR settings at the start of the pattern override their respective options. Scoped modifiers override Boolean settings within their scope.'
		],
		argnames is ['Pattern', 'Text', 'Matches', 'Options'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(split/3).
	:- mode(split(+text, +text, -list(text)), one_or_error).
	:- info(split/3, [
		comment is 'Splits text at non-overlapping pattern matches, preserving empty fields, and using default options. Captured groups are not included. Zero-length matches follow the same advancement rule as ``find_all/3``.',
		argnames is ['Pattern', 'Text', 'Parts'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(split/4).
	:- mode(split(+text, +text, -list(text), +list(compound)), one_or_error).
	:- info(split/4, [
		comment is 'Splits text at non-overlapping pattern matches, preserving empty fields, and using the given options. Captured groups are not included. Zero-length matches follow the same advancement rule as ``find_all/3``.',
		remarks is [
			'Options' - 'Boolean options ``case_insensitive``, ``dotall``, and ``multiline`` default to ``false``. The ``newline`` option accepts ``lf`` (the default), ``cr``, ``crlf``, ``anycrlf``, ``any``, or ``nul``. The ``bsr`` option accepts ``unicode`` (the default) or ``anycrlf`` and controls ``\\R``. The first occurrence takes precedence. Newline and BSR settings at the start of the pattern override their respective options. Scoped modifiers override Boolean settings within their scope.'
		],
		argnames is ['Pattern', 'Text', 'Parts', 'Options'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(replace/4).
	:- mode(replace(+text, +text, +text, -text), one_or_error).
	:- info(replace/4, [
		comment is 'Replaces every non-overlapping match using default options. Zero-length matches follow the same advancement rule as ``find_all/3``.',
		remarks is [
			'Replacement' - '``$name``, ``${name}``, and ``$<name>`` insert named captures; ``$n`` and ``${n}`` insert numbered captures; ``$0``, ``${0}``, and ``$&`` insert the whole match; ``$$`` inserts a dollar sign. A replacement is processed only if a match is found.'
		],
		argnames is ['Pattern', 'Text', 'Replacement', 'Result'],
		exceptions is [
			'``Pattern``, ``Text``, or ``Replacement`` is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern``, ``Text``, or ``Replacement`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern``, ``Text``, or ``Replacement`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories),
			'``Replacement`` has invalid substitution syntax' - domain_error(replacement, 'Replacement'),
			'The referenced capture group ``Group`` did not participate in a match' - domain_error(matched_capture, 'Group'),
			'The referenced capture group ``Group`` does not exist' - existence_error(capture_group, 'Group')
		]
	]).

	:- public(replace/5).
	:- mode(replace(+text, +text, +text, -text, +list(compound)), one_or_error).
	:- info(replace/5, [
		comment is 'Replaces every non-overlapping match using the given options. Zero-length matches follow the same advancement rule as ``find_all/3``.',
		remarks is [
			'Options' - 'Boolean options ``case_insensitive``, ``dotall``, and ``multiline`` default to ``false``. The ``newline`` option accepts ``lf`` (the default), ``cr``, ``crlf``, ``anycrlf``, ``any``, or ``nul``. The ``bsr`` option accepts ``unicode`` (the default) or ``anycrlf`` and controls ``\\R``. The first occurrence takes precedence. Newline and BSR settings at the start of the pattern override their respective options. Scoped modifiers override Boolean settings within their scope.',
			'Replacement' - '``$name``, ``${name}``, and ``$<name>`` insert named captures; ``$n`` and ``${n}`` insert numbered captures; ``$0``, ``${0}``, and ``$&`` insert the whole match; ``$$`` inserts a dollar sign. A replacement is processed only if a match is found.'
		],
		argnames is ['Pattern', 'Text', 'Replacement', 'Result', 'Options'],
		exceptions is [
			'``Pattern``, ``Text``, or ``Replacement`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern``, ``Text``, or ``Replacement`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern``, ``Text``, or ``Replacement`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories),
			'``Replacement`` has invalid substitution syntax' - domain_error(replacement, 'Replacement'),
			'The referenced capture group ``Group`` did not participate in a match' - domain_error(matched_capture, 'Group'),
			'The referenced capture group ``Group`` does not exist' - existence_error(capture_group, 'Group')
		]
	]).

	:- public(search_named/6).
	:- mode(search_named(+text, +text, -integer, -integer, -list(compound), -list(compound)), zero_or_one_or_error).
	:- info(search_named/6, [
		comment is 'Returns the first leftmost match with numbered captures and named captures as ``Name-Capture`` pairs in opening-parenthesis order. Each capture is ``capture(Start, Length, Text)`` or ``unmatched``.',
		argnames is ['Pattern', 'Text', 'Start', 'Length', 'Captures', 'NamedCaptures'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(search_named/7).
	:- mode(search_named(+text, +text, -integer, -integer, -list(compound), -list(compound), +list(compound)), zero_or_one_or_error).
	:- info(search_named/7, [
		comment is 'Returns the first leftmost match with numbered captures and named captures as ``Name-Capture`` pairs in opening-parenthesis order. Each capture is ``capture(Start, Length, Text)`` or ``unmatched``.',
		remarks is [
			'Options' - 'Boolean options ``case_insensitive``, ``dotall``, and ``multiline`` default to ``false``. The ``newline`` option accepts ``lf`` (the default), ``cr``, ``crlf``, ``anycrlf``, ``any``, or ``nul``. The ``bsr`` option accepts ``unicode`` (the default) or ``anycrlf`` and controls ``\\R``. The first occurrence takes precedence. Newline and BSR settings at the start of the pattern override their respective options. Scoped modifiers override Boolean settings within their scope.'
		],
		argnames is ['Pattern', 'Text', 'Start', 'Length', 'Captures', 'NamedCaptures', 'Options'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(find_all_named/3).
	:- mode(find_all_named(+text, +text, -list(compound)), one_or_error).
	:- info(find_all_named/3, [
		comment is 'Returns non-overlapping ``match(Start, Length, Text, Captures, NamedCaptures)`` terms; named captures are ``Name-Capture`` pairs in opening-parenthesis order.',
		argnames is ['Pattern', 'Text', 'NamedMatches'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

	:- public(find_all_named/4).
	:- mode(find_all_named(+text, +text, -list(compound), +list(compound)), one_or_error).
	:- info(find_all_named/4, [
		comment is 'Returns non-overlapping ``match(Start, Length, Text, Captures, NamedCaptures)`` terms; named captures are ``Name-Capture`` pairs in opening-parenthesis order.',
		remarks is [
			'Options' - 'Boolean options ``case_insensitive``, ``dotall``, and ``multiline`` default to ``false``. The ``newline`` option accepts ``lf`` (the default), ``cr``, ``crlf``, ``anycrlf``, ``any``, or ``nul``. The ``bsr`` option accepts ``unicode`` (the default) or ``anycrlf`` and controls ``\\R``. The first occurrence takes precedence. Newline and BSR settings at the start of the pattern override their respective options. Scoped modifiers override Boolean settings within their scope.'
		],
		argnames is ['Pattern', 'Text', 'NamedMatches', 'Options'],
		exceptions is [
			'``Pattern`` or ``Text`` is a variable' - instantiation_error,
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'The ``Representation`` parameter is a variable' - instantiation_error,
			'An element of ``Pattern`` or ``Text`` is a variable when converted or evaluated' - instantiation_error,
			'An element ``Character`` of ``Pattern`` or ``Text`` is neither a variable nor a character when using the ``chars`` representation' - type_error(character, 'Character'),
			'A code in ``Pattern`` or ``Text`` is evaluated as an arithmetic expression ``Expression`` that is not evaluable' - type_error(evaluable, 'Expression'),
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the ``Options`` list is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the ``Options`` list is a compound term but not a valid option' - domain_error(option, 'Option'),
			'The ``Representation`` parameter is neither a variable nor ``atom``, ``chars``, or ``codes``' - domain_error(text_representation, 'Representation'),
			'``Pattern`` is not a valid regular expression' - domain_error(regular_expression, 'Pattern'),
			'Unicode category matching is needed but not supported by the backend' - resource_error(unicode_regex_categories)
		]
	]).

:- end_protocol.
