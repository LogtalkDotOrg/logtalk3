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


:- object(tests,
	extends(lgtunit)).

	:- info([
		version is 1:6:0,
		author is 'Paulo Moura',
		date is 2026-12-27,
		comment is 'Unit tests for the op/3 built-in directive.'
	]).

	:- private(op(501, xfx, foo)).
	:- private(op(601, xfy, [bar, baz])).

	test(op_3_01, true(Priority-Specifier == 501-xfx)) :-
		current_op(Priority, Specifier, foo).

	test(op_3_02, true(Priority-Specifier == 601-xfy)) :-
		current_op(Priority, Specifier, bar).

	test(op_3_03, true(Priority-Specifier == 601-xfy)) :-
		current_op(Priority, Specifier, baz).

	test(op_3_04, true(Assertion)) :-
		^^set_text_output(''),
		obj::wt(<=>(1,2)),
		^^text_output_assertion('1<=>2', Assertion).

	test(op_3_05, true(Assertion)) :-
		^^set_text_output(''),
		obj::wq(<=>(1,2)),
		^^text_output_assertion('1<=>2', Assertion).

	test(op_3_06, true(Assertion)) :-
		^^set_text_output(''),
		obj::w(<=>(1,2)),
		^^text_output_assertion('1<=>2', Assertion).

	test(op_3_07, true(Term == <=>(1,2))) :-
		^^set_text_input('1<=>2. '),
		obj::rt(Term).

	test(op_3_08, true(Term == <=>(1,2))) :-
		^^set_text_input('1<=>2. '),
		obj::r(Term).

	test(op_3_09, true(Assertion)) :-
		^^set_text_output(''),
		obj::wt(<=>(1,2), []),
		^^text_output_assertion('1<=>2', Assertion).

	test(op_3_10, true(Assertion)) :-
		^^set_text_output(out, ''),
		obj::wt_options(out, <=>(1,2), [quoted(false), numbervars(false), ignore_ops(false)]),
		^^text_output_assertion(out, '1<=>2', Assertion).

	test(op_3_11, true(Assertion)) :-
		^^set_text_output(out, ''),
		obj::wt_tail(out, <=>(1,2), []),
		^^text_output_assertion(out, '1<=>2', Assertion).

	test(op_3_12, true(Assertion)) :-
		^^set_text_output(''),
		obj::wt(<=>(1,2), [ignore_ops(true)]),
		^^text_output_assertion('<=>(1,2)', Assertion).

	test(op_3_13, true(Term == op_3_local(a,b)), [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		^^set_text_input('a op_3_local b. '),
		op_3_io::read_input(Term),
		check_global_operators.

	test(op_3_14, true, [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		^^set_text_input('a op_3_local b. '),
		\+ op_3_io::read_input(other),
		check_global_operators.

	test(op_3_15, true, [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		catch((op_3_io::write_output(_, term), fail), error(instantiation_error, _), true),
		check_global_operators.

	test(op_3_16, true(Operators == [500-xfx])) :-
		create_object(Object, [], [
			set_logtalk_flag(duplicated_directives, warning),
			public(op(500, xfx, op_3_public)),
			public(op(500, xfx, op_3_public))
		], []),
		findall(P-S, Object::current_op(P, S, op_3_public), Operators),
		abolish_object(Object).

	test(op_3_17, error(permission_error(modify, operator_scope, op(500, xfx, op_3_private)))) :-
		create_object(_, [], [
			set_logtalk_flag(duplicated_directives, silent),
			public(op(500, xfx, op_3_public)),
			private(op(500, xfx, op_3_private)),
			public(op(500, xfx, [op_3_public, op_3_private]))
		], []).

	test(op_3_18, true, [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		create_object(Object, [], [public(op(600, xfx, [op_3_shadowed, op_3_local]))], []),
		Object::current_op(600, xfx, op_3_shadowed),
		abolish_object(Object),
		check_global_operators.

	test(op_3_19, true, [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		create_category(Category, [], [op(600, xfx, [op_3_shadowed, op_3_local])], []),
		abolish_category(Category),
		check_global_operators.

	test(op_3_20, true, [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		create_protocol(Protocol, [], [public(op(600, xfx, [op_3_shadowed, op_3_local]))]),
		abolish_protocol(Protocol),
		check_global_operators.

	test(op_3_21, true, [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		Directives = [op(600, xfx, [op_3_shadowed, op_3_local]), invalid_directive],
		catch(
			(create_object(_, [], Directives, []), fail),
			error(domain_error(directive, invalid_directive/0), logtalk(create_object(_, [], Directives, []), _)),
			true
		),
		check_global_operators.

	test(op_3_22, true, [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		\+ create_object(op_3_failed, [], [op(600, xfx, [op_3_shadowed, op_3_local]), initialization(fail)], []),
		abolish_object(op_3_failed),
		check_global_operators,
		% the failed initialization must not be repeated when creating another object
		create_object(Object, [], [], []),
		abolish_object(Object).

	test(op_3_23, true, [setup(set_global_operator), cleanup(clear_global_operators)]) :-
		Directives = [op(600, xfx, [op_3_shadowed, op_3_local]), initialization(start)],
		Clauses = [(start :- this(This), throw(init_error(This)))],
		catch(
			(create_object(_, [], Directives, Clauses), fail),
			error(init_error(Object), logtalk(create_object(Identifier, [], _, _), _)),
			true
		),
		abolish_object(Object),
		var(Identifier),
		check_global_operators.

	% auxiliary predicates

	set_global_operator :-
		op(500, xfy, op_3_shadowed).

	check_global_operators :-
		findall(P-S, {current_op(P, S, op_3_shadowed)}, [500-xfy]),
		\+ {current_op(_, _, op_3_local)}.

	clear_global_operators :-
		op(0, xfx, [op_3_shadowed, op_3_local]).

	cleanup :-
		^^clean_text_input,
		^^clean_text_output.

:- end_object.
