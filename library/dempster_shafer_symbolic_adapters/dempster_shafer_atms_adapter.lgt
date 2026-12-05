%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(dempster_shafer_atms_adapter,
	imports(options)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Dempster-Shafer adapter for ATMS labels and independent assumption probabilities.'
	]).

	:- public(atms_probability/4).
	:- mode(atms_probability(+atms_node, +list(pair), +atms_state, -number), one_or_error).
	:- info(atms_probability/4, [
		comment is 'Computes the probability that an ATMS node is provable using bounded exact assignment enumeration.',
		argnames is ['Node', 'AssumptionProbabilities', 'State', 'Probability'],
		exceptions is [
			'An input is insufficiently instantiated' - instantiation_error,
			'``AssumptionProbabilities`` is malformed or an assumption probability is missing/invalid' - domain_error(assumption_probability, 'Assumption'),
			'The assignment bound is exceeded' - domain_error(maximum_assignments, 'Count'),
			'The ATMS node, state, or label is invalid' - domain_error(atms, 'Term')
		]
	]).

	:- public(atms_probability/5).
	:- mode(atms_probability(+atms_node, +list(pair), +atms_state, -number, +list(compound)), one_or_error).
	:- info(atms_probability/5, [
		comment is 'Computes ATMS provability probability using a maximum assignment-count option.',
		argnames is ['Node', 'AssumptionProbabilities', 'State', 'Probability', 'Options'],
		exceptions is [
			'An input or option is insufficiently instantiated' - instantiation_error,
			'``Options`` is not a list' - type_error(list, 'Options'),
			'An option is not compound' - type_error(compound, 'Option'),
			'An assumption probability is not numeric' - type_error(number, 'Probability'),
			'An option is unsupported' - domain_error(option, 'Option'),
			'An assignment bound or assumption probability is invalid' - domain_error(maximum_assignments, 'Count')
		]
	]).

	:- uses(list, [
		member/2, memberchk/2
	]).

	:- uses(set, [
		subset/2
	]).

	atms_probability(Node, AssumptionProbabilities, State, Probability) :-
		atms_probability(Node, AssumptionProbabilities, State, Probability, []).

	atms_probability(Node, AssumptionProbabilities, State, Probability, UserOptions) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		^^option(maximum_assignments(Maximum), Options),
		atms::assumptions(State, Assumptions),
		check_assignment_bound(Assumptions, 1, Maximum),
		check_assumption_probabilities(Assumptions, AssumptionProbabilities),
		atms::label(Node, State, Environments),
		assignment_probability(
			Assumptions, AssumptionProbabilities, [], Environments, 1.0, 0.0, Probability
		).

	check_assignment_bound([], Count, Maximum) :-
		(	Count =< Maximum ->
			true
		;	domain_error(maximum_assignments, Count)
		).
	check_assignment_bound([_| Assumptions], Count0, Maximum) :-
		Count is Count0 * 2,
		check_assignment_bound(Assumptions, Count, Maximum).

	check_assumption_probabilities([], _Probabilities).
	check_assumption_probabilities([Assumption| Assumptions], Probabilities) :-
		(	member(Assumption-Probability, Probabilities) ->
			number(Probability),
			Probability >= 0.0,
			Probability =< 1.0
		;	domain_error(assumption_probability, Assumption)
		),
		check_assumption_probabilities(Assumptions, Probabilities).

	assignment_probability([], _Probabilities, Assignment, Environments, Weight, Total0, Total) :-
		(	environment_supported(Assignment, Environments) ->
			Total is Total0 + Weight
		;	Total = Total0
		).
	assignment_probability([Assumption| Assumptions], Probabilities, Assignment, Environments, Weight0, Total0, Total) :-
		memberchk(Assumption-Probability, Probabilities),
		PresentWeight is Weight0 * Probability,
		AbsentWeight is Weight0 * (1.0 - Probability),
		assignment_probability(
			Assumptions, Probabilities, [Assumption| Assignment], Environments,
			PresentWeight, Total0, Total1
		),
		assignment_probability(
			Assumptions, Probabilities, Assignment, Environments,
			AbsentWeight, Total1, Total
		).

	environment_supported(Assignment, [Environment| _Environments]) :-
		subset(Environment, Assignment),
		!.
	environment_supported(Assignment, [_Environment| Environments]) :-
		environment_supported(Assignment, Environments).

	valid_option(maximum_assignments(Maximum)) :-
		integer(Maximum),
		Maximum > 0.

	default_option(maximum_assignments(65536)).

:- end_object.
