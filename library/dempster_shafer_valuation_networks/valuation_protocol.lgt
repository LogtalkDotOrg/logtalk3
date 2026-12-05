%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(valuation_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for opaque multi-variable Dempster-Shafer valuations.',
		see_also is [valuation_combination_protocol, join_tree_protocol, mass_function_protocol]
	]).

	:- public(valuation_new/4).
	:- mode(valuation_new(+list(atom), +list(pair), +list(pair), -valuation), one_or_error).
	:- info(valuation_new/4, [
		comment is 'Constructs a valuation from a scope, variable domains, and ``Constraint-Mass`` focal pairs using default options.',
		argnames is ['Scope', 'Domains', 'FocalConstraints', 'Valuation'],
		exceptions is [
			'An input or contained term is insufficiently instantiated' - instantiation_error,
			'``Scope``, ``Domains``, or ``FocalConstraints`` is not a list' - type_error(list, 'List'),
			'A scope variable, domain, constraint, or mass is outside its documented domain' - domain_error(valuation, 'Term'),
			'Declared and observed scope/domain sizes are inconsistent' - consistency_error(valuation_domains, 'Expected', 'Actual')
		]
	]).

	:- public(valuation_new/5).
	:- mode(valuation_new(+list(atom), +list(pair), +list(pair), -valuation, +list(compound)), one_or_error).
	:- info(valuation_new/5, [
		comment is 'Constructs a valuation using the given options.',
		argnames is ['Scope', 'Domains', 'FocalConstraints', 'Valuation', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Scope``, ``Domains``, ``FocalConstraints``, or ``Options`` is not a list' - type_error(list, 'List'),
			'A scope variable is not an atom' - type_error(atom, 'Variable'),
			'An option is not compound' - type_error(compound, 'Option'),
			'A scope, domain, constraint, or mass is invalid' - domain_error(valuation, 'Term'),
			'The focal masses do not sum to one within tolerance' - domain_error(mass_sum, 'Total'),
			'An option is unsupported' - domain_error(option, 'Option')
		]
	]).

	:- public(check_valuation/1).
	:- mode(check_valuation(@valuation), one_or_error).
	:- info(check_valuation/1, [
		comment is 'Checks a valuation and throws an exception when it is malformed.',
		argnames is ['Valuation'],
		exceptions is [
			'``Valuation`` is a variable' - instantiation_error,
			'``Valuation`` is not a valid opaque valuation term' - domain_error(valuation, 'Valuation')
		]
	]).

	:- public(check_valuation/2).
	:- mode(check_valuation(@valuation, +list(compound)), one_or_error).
	:- info(check_valuation/2, [
		comment is 'Checks a valuation using the given options.',
		argnames is ['Valuation', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'The valuation is malformed' - domain_error(valuation, 'Valuation'),
			'An option is unsupported' - domain_error(option, 'Option')
		]
	]).

	:- public(valid_valuation/1).
	:- mode(valid_valuation(@valuation), zero_or_one).
	:- info(valid_valuation/1, [
		comment is 'True when a term is a valid valuation.',
		argnames is ['Valuation']
	]).

	:- public(valid_valuation/2).
	:- mode(valid_valuation(@valuation, +list(compound)), zero_or_one).
	:- info(valid_valuation/2, [
		comment is 'True when a term is valid under the given options.',
		argnames is ['Valuation', 'Options']
	]).

	:- public(scope/2).
	:- mode(scope(+valuation, -list(atom)), one_or_error).
	:- info(scope/2, [
		comment is 'Returns the canonical valuation scope.',
		argnames is ['Valuation', 'Scope'],
		exceptions is [
			'``Valuation`` is insufficiently instantiated' - instantiation_error,
			'``Valuation`` is malformed' - domain_error(valuation, 'Valuation')
		]
	]).

	:- public(domains/2).
	:- mode(domains(+valuation, -list(pair)), one_or_error).
	:- info(domains/2, [
		comment is 'Returns the canonical variable-domain pairs.',
		argnames is ['Valuation', 'Domains'],
		exceptions is [
			'``Valuation`` is insufficiently instantiated' - instantiation_error,
			'``Valuation`` is malformed' - domain_error(valuation, 'Valuation')
		]
	]).

	:- public(focal_constraints/2).
	:- mode(focal_constraints(+valuation, -list(pair)), one_or_error).
	:- info(focal_constraints/2, [
		comment is 'Returns the canonical ``Constraint-Mass`` pairs without expanding their Cartesian assignments.',
		argnames is ['Valuation', 'FocalConstraints'],
		exceptions is [
			'``Valuation`` is insufficiently instantiated' - instantiation_error,
			'``Valuation`` is malformed' - domain_error(valuation, 'Valuation')
		]
	]).

	:- public(mass/3).
	:- mode(mass(+valuation, +list(pair), -number), one_or_error).
	:- info(mass/3, [
		comment is 'Returns the mass of a canonical product constraint, or zero when it is not focal.',
		argnames is ['Valuation', 'Constraint', 'Mass'],
		exceptions is [
			'``Valuation`` or ``Constraint`` is insufficiently instantiated' - instantiation_error,
			'``Constraint`` is not valid for the valuation scope/domain' - domain_error(valuation_constraint, 'Constraint'),
			'``Valuation`` is malformed' - domain_error(valuation, 'Valuation')
		]
	]).

	:- public(valuation_to_mass_function/2).
	:- mode(valuation_to_mass_function(+valuation, -mass_function), one_or_error).
	:- info(valuation_to_mass_function/2, [
		comment is 'Expands a bounded local valuation into an ordinary mass function using ground assignment hypotheses.',
		argnames is ['Valuation', 'MassFunction'],
		exceptions is [
			'``Valuation`` is insufficiently instantiated' - instantiation_error,
			'``Valuation`` is malformed' - domain_error(valuation, 'Valuation'),
			'The local assignment expansion exceeds its configured bound' - domain_error(maximum_local_assignments, 'Count')
		]
	]).

	:- public(valuation_to_mass_function/3).
	:- mode(valuation_to_mass_function(+valuation, -mass_function, +list(compound)), one_or_error).
	:- info(valuation_to_mass_function/3, [
		comment is 'Expands a bounded valuation using the given options.',
		argnames is ['Valuation', 'MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is malformed or unsupported' - domain_error(option, 'Option'),
			'The valuation is invalid' - domain_error(valuation, 'Valuation'),
			'The local expansion exceeds its configured bound' - domain_error(maximum_local_assignments, 'Count')
		]
	]).

	:- public(mass_function_to_valuation/4).
	:- mode(mass_function_to_valuation(+mass_function, +list(atom), +list(pair), -valuation), one_or_error).
	:- info(mass_function_to_valuation/4, [
		comment is 'Imports an ordinary assignment-frame mass function into a valuation with the supplied scope and domains.',
		argnames is ['MassFunction', 'Scope', 'Domains', 'Valuation'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``Scope`` or ``Domains`` is not a list' - type_error(list, 'List'),
			'A scope variable is not an atom' - type_error(atom, 'Variable'),
			'The mass function is malformed' - domain_error(mass_function, 'MassFunction'),
			'The mass frame is inconsistent with the scope/domains or a focal set is not a Cartesian product' - domain_error(non_product_focal_set, 'FocalSet')
		]
	]).

	:- public(mass_function_to_valuation/5).
	:- mode(mass_function_to_valuation(+mass_function, +list(atom), +list(pair), -valuation, +list(compound)), one_or_error).
	:- info(mass_function_to_valuation/5, [
		comment is 'Imports an ordinary mass function using the given options.',
		argnames is ['MassFunction', 'Scope', 'Domains', 'Valuation', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Scope``, ``Domains``, or ``Options`` is not a list' - type_error(list, 'List'),
			'An option is not compound' - type_error(compound, 'Option'),
			'The mass function or assignment frame is invalid' - domain_error(mass_function, 'MassFunction'),
			'A focal set is not an exact Cartesian product' - domain_error(non_product_focal_set, 'FocalSet'),
			'The local expansion exceeds its configured bound' - domain_error(maximum_local_assignments, 'Count')
		]
	]).

:- end_protocol.
