%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-12-05,
		comment is 'Unit tests for the "dempster_shafer_symbolic_adapters" library.'
	]).

	:- uses(lgtunit, [
		op(700, xfx, =~=), (=~=)/2, assertion/1
	]).

	cover(dempster_shafer_atms_adapter).
	cover(dempster_shafer_sat_adapter).
	cover(dempster_shafer_wmc_adapter).
	cover(dempster_shafer_problog_adapter).

	test(dempster_shafer_symbolic_adapters_atms_probability_reference, deterministic(Probability =~= 0.7)) :-
		atms::new(State0),
		atms::create_assumption(first, State0, A, State1),
		atms::create_assumption(second, State1, B, State2),
		atms::create_node(consequent, State2, Node, State3),
		atms::justify(Node, [A], support1, State3, State4),
		atms::justify(Node, [B], support2, State4, State),
		dempster_shafer_atms_adapter::atms_probability(Node, [A-0.4, B-0.5], State, Probability).

	test(dempster_shafer_symbolic_adapters_atms_probability_bound, error(domain_error(maximum_assignments, 4))) :-
		atms::new(State0),
		atms::create_assumption(first, State0, A, State1),
		atms::create_assumption(second, State1, _B, State2),
		atms::create_node(consequent, State2, Node, State),
		dempster_shafer_atms_adapter::atms_probability(Node, [A-0.5], State, _Probability, [maximum_assignments(1)]).

	test(dempster_shafer_symbolic_adapters_sat_result_mass_reference, deterministic(TrueMass =~= 1.0)) :-
		Result = sat_result(satisfiable, assignment([+p, -q]), []),
		dempster_shafer_sat_adapter::sat_result_mass(Result, MassFunction),
		dempster_shafer::frame(MassFunction, [p,q]),
		dempster_shafer::mass(MassFunction, [p], TrueMass).

	test(dempster_shafer_symbolic_adapters_sat_result_mass_without_witness, error(domain_error(sat_witness, Result))) :-
		Result = sat_result(unsatisfiable, none, []),
		dempster_shafer_sat_adapter::sat_result_mass(Result, _MassFunction).

	test(dempster_shafer_symbolic_adapters_wmc_result_support_reference, deterministic) :-
		Result = wmc_result(counted, 0.6, []),
		dempster_shafer_wmc_adapter::wmc_result_support([alarm], [alarm, healthy], Result, MassFunction),
		dempster_shafer::mass(MassFunction, [alarm], AlarmMass),
		dempster_shafer::mass(MassFunction, [alarm,healthy], IgnoranceMass),
		assertion(AlarmMass =~= 0.6),
		assertion(IgnoranceMass =~= 0.4).

	test(dempster_shafer_symbolic_adapters_wmc_result_support_invalid_probability, error(domain_error(unit_interval_probability, 2))) :-
		Result = wmc_result(counted, 2, []),
		dempster_shafer_wmc_adapter::wmc_result_support([alarm], [alarm, healthy], Result, _MassFunction).

	test(dempster_shafer_symbolic_adapters_problog_result_mass_reference, deterministic) :-
		Result = problog_result(
			[probability(a, 0.4), probability(b, 0.6)],
			[raw_status(exit(0)), process_status(exit(0)), diagnostics([])]
		),
		dempster_shafer_problog_adapter::problog_result_mass(Result, MassFunction),
		dempster_shafer::mass(MassFunction, [a], A),
		dempster_shafer::mass(MassFunction, [b], B),
		assertion(A =~= 0.4),
		assertion(B =~= 0.6).

	test(dempster_shafer_symbolic_adapters_problog_result_mass_empty, error(domain_error(problog_distribution, Result))) :-
		Result = problog_result([], [raw_status(exit(0)), process_status(exit(0)), diagnostics([])]),
		dempster_shafer_problog_adapter::problog_result_mass(Result, _MassFunction).

:- end_object.
