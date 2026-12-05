%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(mass_function_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for constructing and accessing opaque Dempster-Shafer mass functions.',
		see_also is [combination_rule_protocol, decision_rule_protocol, dempster_shafer]
	]).

	:- public(new/3).
	:- mode(new(+list(ground), +list(pair), -mass_function), one_or_error).
	:- info(new/3, [
		comment is 'Constructs a closed-world mass function from a frame and a list of ``FocalSet-Mass`` pairs using default options.',
		argnames is ['Frame', 'FocalElements', 'MassFunction'],
		exceptions is [
			'``Frame``, ``FocalElements``, or a contained term is insufficiently instantiated' - instantiation_error,
			'``Frame`` or ``FocalElements`` is not a list' - type_error(list, 'List'),
			'The frame is empty or contains duplicate or non-ground hypotheses' - domain_error(frame, 'Frame'),
			'A focal element is malformed, outside the frame, or duplicated' - domain_error(focal_element, 'FocalElement'),
			'A mass is outside ``]0,1]`` or the focal masses do not sum to one within tolerance' - domain_error(mass, 'Mass')
		]
	]).

	:- public(new/4).
	:- mode(new(+list(ground), +list(pair), -mass_function, +list(compound)), one_or_error).
	:- info(new/4, [
		comment is 'Constructs a mass function from a frame and a list of ``FocalSet-Mass`` pairs using the given options.',
		argnames is ['Frame', 'FocalElements', 'MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Frame``, ``FocalElements``, or ``Options`` is not a list' - type_error(list, 'List'),
			'An option is malformed or unsupported' - domain_error(option, 'Option'),
			'The frame or focal-element representation is invalid' - domain_error(mass_function, 'Term'),
			'A mass is outside ``]0,1]`` or the sum check fails' - domain_error(mass, 'Mass')
		]
	]).

	:- public(vacuous/2).
	:- mode(vacuous(+list(ground), -mass_function), one_or_error).
	:- info(vacuous/2, [
		comment is 'Constructs a vacuous mass function that assigns all mass to the frame.',
		argnames is ['Frame', 'MassFunction'],
		exceptions is [
			'``Frame`` is insufficiently instantiated' - instantiation_error,
			'``Frame`` is not a list' - type_error(list, 'Frame'),
			'``Frame`` is empty or contains duplicate or non-ground hypotheses' - domain_error(frame, 'Frame')
		]
	]).

	:- public(vacuous/3).
	:- mode(vacuous(+list(ground), -mass_function, +list(compound)), one_or_error).
	:- info(vacuous/3, [
		comment is 'Constructs a vacuous mass function using the given options.',
		argnames is ['Frame', 'MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Frame`` or ``Options`` is not a list' - type_error(list, 'List'),
			'``Frame`` is empty or invalid' - domain_error(frame, 'Frame'),
			'An option is malformed or unsupported' - domain_error(option, 'Option')
		]
	]).

	:- public(simple_support/4).
	:- mode(simple_support(+list(ground), +number, +list(ground), -mass_function), one_or_error).
	:- info(simple_support/4, [
		comment is 'Constructs a simple-support mass function assigning ``Support`` to the given focal set and the remainder to the frame.',
		argnames is ['FocalSet', 'Support', 'Frame', 'MassFunction'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``FocalSet`` or ``Frame`` is not a list' - type_error(list, 'List'),
			'``Support`` is not numeric' - type_error(number, 'Support'),
			'``FocalSet`` is invalid or outside ``Frame``' - domain_error(invalid_focal_set, 'Element'),
			'``Support`` is outside ``[0,1]``' - domain_error(mass, 'Support')
		]
	]).

	:- public(simple_support/5).
	:- mode(simple_support(+list(ground), +number, +list(ground), -mass_function, +list(compound)), one_or_error).
	:- info(simple_support/5, [
		comment is 'Constructs a simple-support mass function using the given options.',
		argnames is ['FocalSet', 'Support', 'Frame', 'MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``FocalSet`` or ``Frame`` is not a list' - type_error(list, 'List'),
			'``Support`` is not numeric' - type_error(number, 'Support'),
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An element of ``Options`` is not compound' - type_error(compound, 'Option'),
			'``FocalSet`` is invalid or outside ``Frame``' - domain_error(invalid_focal_set, 'Element'),
			'``Support`` is outside ``[0,1]``' - domain_error(mass, 'Support'),
			'An option is unsupported' - domain_error(option, 'Option')
		]
	]).

	:- public(bayesian/2).
	:- mode(bayesian(+list(pair), -mass_function), one_or_error).
	:- info(bayesian/2, [
		comment is 'Constructs a Bayesian mass function from ``Hypothesis-Mass`` pairs using default options.',
		argnames is ['Probabilities', 'MassFunction'],
		exceptions is [
			'``Probabilities`` or a contained value is insufficiently instantiated' - instantiation_error,
			'``Probabilities`` is not a list' - type_error(list, 'Probabilities'),
			'An entry is not a ``Hypothesis-Mass`` pair' - type_error(pair, 'Pair'),
			'A mass is not numeric' - type_error(number, 'Mass'),
			'A probability is invalid, a hypothesis is duplicated, or the masses do not sum to one' - domain_error(probability, 'Term')
		]
	]).

	:- public(bayesian/3).
	:- mode(bayesian(+list(pair), -mass_function, +list(compound)), one_or_error).
	:- info(bayesian/3, [
		comment is 'Constructs a Bayesian mass function from ``Hypothesis-Mass`` pairs using the given options.',
		argnames is ['Probabilities', 'MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Probabilities`` or ``Options`` is not a list' - type_error(list, 'List'),
			'An entry is not a pair or option is not compound' - type_error(compound, 'Term'),
			'A probability is outside ``]0,1]`` or a mass sum is invalid' - domain_error(mass, 'Mass'),
			'A hypothesis is duplicated' - domain_error(duplicate_frame_element, 'Hypothesis'),
			'An option is unsupported' - domain_error(option, 'Option')
		]
	]).

	:- public(categorical/3).
	:- mode(categorical(+ground, +list(ground), -mass_function), one_or_error).
	:- info(categorical/3, [
		comment is 'Constructs a mass function assigning all mass to a singleton hypothesis.',
		argnames is ['Hypothesis', 'Frame', 'MassFunction'],
		exceptions is [
			'``Hypothesis`` or ``Frame`` is insufficiently instantiated' - instantiation_error,
			'``Frame`` is not a list' - type_error(list, 'Frame'),
			'The frame is invalid or ``Hypothesis`` is not in it' - domain_error(frame_element, 'Hypothesis')
		]
	]).

	:- public(categorical/4).
	:- mode(categorical(+ground, +list(ground), -mass_function, +list(compound)), one_or_error).
	:- info(categorical/4, [
		comment is 'Constructs a categorical mass function using the given options.',
		argnames is ['Hypothesis', 'Frame', 'MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Frame`` or ``Options`` is not a list' - type_error(list, 'List'),
			'The frame is empty or malformed' - domain_error(frame, 'Frame'),
			'``Hypothesis`` is not in the frame' - domain_error(frame_element, 'Hypothesis'),
			'An option is unsupported' - domain_error(option, 'Option')
		]
	]).

	:- public(check_mass_function/1).
	:- mode(check_mass_function(@mass_function), one_or_error).
	:- info(check_mass_function/1, [
		comment is 'Checks that a term is a valid mass function and throws an exception otherwise.',
		argnames is ['MassFunction'],
		exceptions is [
			'``MassFunction`` is a variable' - instantiation_error,
			'``MassFunction`` is not a valid opaque mass-function term' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(check_mass_function/2).
	:- mode(check_mass_function(@mass_function, +list(compound)), one_or_error).
	:- info(check_mass_function/2, [
		comment is 'Checks that a term is a valid mass function using the given options.',
		argnames is ['MassFunction', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'``MassFunction`` is malformed' - domain_error(mass_function, 'MassFunction'),
			'An option is unsupported' - domain_error(option, 'Option')
		]
	]).

	:- public(valid_mass_function/1).
	:- mode(valid_mass_function(@mass_function), zero_or_one).
	:- info(valid_mass_function/1, [
		comment is 'True when the term is a valid mass function.',
		argnames is ['MassFunction']
	]).

	:- public(valid_mass_function/2).
	:- mode(valid_mass_function(@mass_function, +list(compound)), zero_or_one).
	:- info(valid_mass_function/2, [
		comment is 'True when the term is a valid mass function under the given options.',
		argnames is ['MassFunction', 'Options']
	]).

	:- public(frame/2).
	:- mode(frame(+mass_function, -list(ground)), one_or_error).
	:- info(frame/2, [
		comment is 'Returns the canonical frame of discernment.',
		argnames is ['MassFunction', 'Frame'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(focal_elements/2).
	:- mode(focal_elements(+mass_function, -list(pair)), one_or_error).
	:- info(focal_elements/2, [
		comment is 'Returns the canonical sorted list of ``FocalSet-Mass`` pairs.',
		argnames is ['MassFunction', 'FocalElements'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(mass/3).
	:- mode(mass(+mass_function, +list(ground), -number), one_or_error).
	:- info(mass/3, [
		comment is 'Returns the mass of a subset, or zero when the subset is not a focal element.',
		argnames is ['MassFunction', 'Subset', 'Mass'],
		exceptions is [
			'``MassFunction`` or ``Subset`` is insufficiently instantiated' - instantiation_error,
			'``Subset`` is not a list or ``MassFunction`` is malformed' - type_error(list, 'Subset'),
			'``Subset`` contains an element outside the frame' - domain_error(invalid_subset, 'Element')
		]
	]).

	:- public(world/2).
	:- mode(world(+mass_function, -atomic), one_or_error).
	:- info(world/2, [
		comment is 'Returns ``closed`` or ``open``, identifying whether the mass is closed-world or permits non-zero mass on the empty set.',
		argnames is ['MassFunction', 'World'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(options/2).
	:- mode(options(+mass_function, -list(compound)), one_or_error).
	:- info(options/2, [
		comment is 'Returns the effective options recorded when the mass function was constructed.',
		argnames is ['MassFunction', 'Options'],
		exceptions is [
			'``MassFunction`` is insufficiently instantiated' - instantiation_error,
			'``MassFunction`` is malformed' - domain_error(mass_function, 'MassFunction')
		]
	]).

	:- public(equivalent/3).
	:- mode(equivalent(+mass_function, +mass_function, +list(compound)), zero_or_one).
	:- info(equivalent/3, [
		comment is 'True when two mass functions have the same frame, world, and masses within the given tolerance option.',
		argnames is ['MassFunction1', 'MassFunction2', 'Options']
	]).

:- end_protocol.
