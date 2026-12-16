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


:- protocol(multioptions_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-16,
		comment is 'Protocol for managing named sets of options.',
		see_also is [multioptions, options_protocol]
	]).

	:- public(check_option/2).
	:- mode(check_option(@term, @term), one_or_error).
	:- info(check_option/2, [
		comment is 'Succeeds if the option is valid for the named set. Throws an error otherwise.',
		argnames is ['Set', 'Option'],
		exceptions is [
			'``Set`` is a variable' - instantiation_error,
			'``Set`` is neither a variable nor an atom' - type_error(atom, 'Set'),
			'``Option`` is a variable' - instantiation_error,
			'``Option`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'``Option`` is a compound term but is not a valid option for ``Set``' - domain_error(option, 'Option')
		]
	]).

	:- public(check_options/2).
	:- mode(check_options(@term, @term), one_or_error).
	:- info(check_options/2, [
		comment is 'Succeeds if all options in the list are valid for the named set. Throws an error otherwise.',
		argnames is ['Set', 'Options'],
		exceptions is [
			'``Set`` is a variable' - instantiation_error,
			'``Set`` is neither a variable nor an atom' - type_error(atom, 'Set'),
			'``Options`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``Options`` is neither a partial list nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

	:- public(valid_option/2).
	:- mode(valid_option(+atom, @term), zero_or_one).
	:- info(valid_option/2, [
		comment is 'Hook predicate that succeeds if the option is valid for the named set. Given that most Prolog backends only index on the first argument, definition for this predicate should avoid leaving spurious choice-points.',
		argnames is ['Set', 'Option']
	]).

	:- public(valid_options/2).
	:- mode(valid_options(+atom, @term), zero_or_one).
	:- info(valid_options/2, [
		comment is 'Succeeds if all options in the list are valid for the named set.',
		argnames is ['Set', 'Options']
	]).

	:- public(default_option/2).
	:- mode(default_option(+atom, ?compound), zero_or_more).
	:- info(default_option/2, [
		comment is 'Hook predicate that enumerates, by backtracking, the default options for the named set.',
		argnames is ['Set', 'Option']
	]).

	:- public(default_options/2).
	:- mode(default_options(+atom, -list(compound)), one).
	:- info(default_options/2, [
		comment is 'Returns the default options for the named set in enumeration order.',
		argnames is ['Set', 'Options']
	]).

	:- public(option/3).
	:- mode(option(+atom, +compound, +list(compound)), zero_or_one).
	:- info(option/3, [
		comment is 'Unifies ``Option`` with the first entry of the same functor and arity in the supplied ``Options`` list for ``Set``.',
		argnames is ['Set', 'Option', 'Options']
	]).

	:- public(option/4).
	:- mode(option(+atom, +compound, +list(compound), +compound), zero_or_one).
	:- info(option/4, [
		comment is 'Unifies ``Option`` with the first entry of the same functor and arity in the supplied ``Options`` list for ``Set``. If there is no such entry, unifies ``Option`` with ``Default``.',
		argnames is ['Set', 'Option', 'Options', 'Default']
	]).

	:- protected(merge_options/3).
	:- mode(merge_options(+atom, +list(compound), -list(compound)), one).
	:- info(merge_options/3, [
		comment is 'Appends defaults for ``Set`` whose functor and arity are absent from ``UserOptions``, then calls ``fix_options/3``. Callers must ensure, if required, that the user options are valid.',
		argnames is ['Set', 'UserOptions', 'Options']
	]).

	:- protected(fix_options/3).
	:- mode(fix_options(+atom, +list(compound), -list(compound)), one).
	:- info(fix_options/3, [
		comment is 'Applies ``fix_option/3`` for the named set to each option, keeping the original option when the hook fails.',
		argnames is ['Set', 'Options', 'FixedOptions']
	]).

	:- protected(fix_option/3).
	:- mode(fix_option(+atom, +compound, -compound), zero_or_one).
	:- info(fix_option/3, [
		comment is 'Optional hook predicate that fixes an option for the named set. Given that most Prolog backends only index on the first argument, definition for this predicate should avoid leaving spurious choice-points.',
		argnames is ['Set', 'Option', 'FixedOption']
	]).

:- end_protocol.
