%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- protocol(evidential_classifier_protocol,
	extends(probabilistic_classifier_protocol)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Protocol for classifiers that expose their uncertainty as a Dempster-Shafer mass function.',
		see_also is [classifier_protocol, probabilistic_classifier_protocol, evidential_knn_classifier]
	]).

	:- public(predict_mass_function/3).
	:- mode(predict_mass_function(+compound, +list, -mass_function), one_or_error).
	:- info(predict_mass_function/3, [
		comment is 'Predicts a mass function for a new instance using default options.',
		argnames is ['Classifier', 'Instance', 'MassFunction'],
		exceptions is [
			'``Classifier`` or ``Instance`` is insufficiently instantiated' - instantiation_error,
			'``Instance`` is not a valid attribute-value list' - type_error(list, 'Instance'),
			'The classifier or an instance value is invalid' - domain_error(classifier, 'Term')
		]
	]).

	:- public(predict_mass_function/4).
	:- mode(predict_mass_function(+compound, +list, -mass_function, +list(compound)), one_or_error).
	:- info(predict_mass_function/4, [
		comment is 'Predicts a mass function for a new instance using the given options.',
		argnames is ['Classifier', 'Instance', 'MassFunction', 'Options'],
		exceptions is [
			'``Classifier`` or ``Instance`` is insufficiently instantiated' - instantiation_error,
			'``Options`` is a variable' - instantiation_error,
			'``Options`` is neither a variable nor a list' - type_error(list, 'Options'),
			'An element ``Option`` of the list ``Options`` is a variable' - instantiation_error,
			'An element ``Option`` of the list ``Options`` is neither a variable nor a compound term' - type_error(compound, 'Option'),
			'An element ``Option`` of the list ``Options`` is a compound term but not a valid option' - domain_error(option, 'Option')
		]
	]).

:- end_protocol.
