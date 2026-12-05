%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(valuation_combination_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for combining, extending, and projecting multi-variable valuations.',
		see_also is [valuation_protocol, join_tree_protocol]
	]).

	:- public(combine/3).
	:- mode(combine(+valuation, +valuation, -valuation), one_or_error).
	:- info(combine/3, [
		comment is 'Combines compatible valuations using default options.',
		argnames is ['Valuation1', 'Valuation2', 'Valuation'],
		exceptions is [
			'An operand is insufficiently instantiated' - instantiation_error,
			'An operand is not a valid valuation' - domain_error(valuation, 'Valuation'),
			'Overlapping variables have inconsistent domains' - consistency_error(variable_domain, 'Domain1', 'Domain2')
		]
	]).

	:- public(combine/4).
	:- mode(combine(+valuation, +valuation, -valuation, +list(compound)), one_or_error).
	:- info(combine/4, [
		comment is 'Combines valuations using the requested rule and numeric options.',
		argnames is ['Valuation1', 'Valuation2', 'Valuation', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'A valuation is invalid' - domain_error(valuation, 'Valuation'),
			'The final rule or another option is invalid' - domain_error(option, 'Option')
		]
	]).

	:- public(extend/3).
	:- mode(extend(+valuation, +list(atom), -valuation), one_or_error).
	:- info(extend/3, [
		comment is 'Vacuously extends a valuation to a superset scope.',
		argnames is ['Valuation', 'Scope', 'Extended'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'The target scope is malformed' - type_error(list, 'Scope'),
			'The target is not a scope superset or its domains are unknown' - domain_error(frame_superset, 'Scope')
		]
	]).

	:- public(extend/4).
	:- mode(extend(+valuation, +list(atom), -valuation, +list(compound)), one_or_error).
	:- info(extend/4, [
		comment is 'Extends a valuation using the given domains and options.',
		argnames is ['Valuation', 'Scope', 'Extended', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Scope`` or ``Options`` is not a list' - type_error(list, 'List'),
			'An option is not compound' - type_error(compound, 'Option'),
			'The target scope is invalid or is not a superset' - domain_error(frame_superset, 'Scope'),
			'A supplied domain is invalid' - domain_error(variable_domain, 'Domain')
		]
	]).

	:- public(marginalize/3).
	:- mode(marginalize(+valuation, +list(atom), -valuation), one_or_error).
	:- info(marginalize/3, [
		comment is 'Projects a valuation onto a scope subset and accumulates duplicate constraints.',
		argnames is ['Valuation', 'Scope', 'Marginalized'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Scope`` is not a list' - type_error(list, 'Scope'),
			'The target scope is not a subset of the valuation scope' - domain_error(valuation_scope, 'Scope')
		]
	]).

	:- public(marginalize/4).
	:- mode(marginalize(+valuation, +list(atom), -valuation, +list(compound)), one_or_error).
	:- info(marginalize/4, [
		comment is 'Projects a valuation using the given options.',
		argnames is ['Valuation', 'Scope', 'Marginalized', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Scope`` or ``Options`` is not a list' - type_error(list, 'List'),
			'An option is not compound' - type_error(compound, 'Option'),
			'The target scope is not a valid valuation scope' - domain_error(valuation_scope, 'Scope'),
			'An option is unsupported' - domain_error(option, 'Option')
		]
	]).

	:- public(normalize/2).
	:- mode(normalize(+valuation, -valuation), one_or_error).
	:- info(normalize/2, [
		comment is 'Normalizes an open-world valuation for the selected finalization rule.',
		argnames is ['Valuation', 'Normalized'],
		exceptions is [
			'``Valuation`` is insufficiently instantiated' - instantiation_error,
			'``Valuation`` is malformed' - domain_error(valuation, 'Valuation'),
			'The non-conflicting mass is zero within tolerance' - domain_error(total_valuation_conflict, 'Mass')
		]
	]).

	:- public(normalize/3).
	:- mode(normalize(+valuation, -valuation, +list(compound)), one_or_error).
	:- info(normalize/3, [
		comment is 'Normalizes a valuation using the given rule and tolerance options.',
		argnames is ['Valuation', 'Normalized', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'The valuation is invalid' - domain_error(valuation, 'Valuation'),
			'The rule or another option is invalid' - domain_error(option, 'Option'),
			'The total non-conflicting mass is zero within tolerance' - domain_error(total_valuation_conflict, 'Mass')
		]
	]).

:- end_protocol.
