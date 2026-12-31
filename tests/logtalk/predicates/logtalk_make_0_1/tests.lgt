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
		version is 0:27:0,
		author is 'Paulo Moura',
		date is 2026-12-31,
		comment is 'Unit tests for the logtalk_make/0-1 built-in predicates.'
	]).

	:- uses(user, [
		logtalk_library_path/2
	]).

	:- private(target_action_/1).
	:- dynamic(target_action_/1).

	:- private(missing_predicates_/1).
	:- dynamic(missing_predicates_/1).

	:- private(duplicated_library_aliases_/1).
	:- dynamic(duplicated_library_aliases_/1).

	:- private(circular_references_/1).
	:- dynamic(circular_references_/1).

	:- public(record_load/1).
	:- private(loaded_/1).
	:- dynamic(loaded_/1).

	record_load(File) :-
		assertz(loaded_(File)).

	setup :-
		create_main_file(_),
		create_included_file(_).

	cleanup :-
		main_file(Main),
		^^clean_file(Main),
		included_file(Included),
		^^clean_file(Included),
		retractall(target_action_(_)),
		retractall(missing_predicates_(_)),
		retractall(duplicated_library_aliases_(_)),
		retractall(circular_references_(_)).

	% logtalk_make/0 tests

	test(logtalk_make_0_01) :-
		logtalk_make.

	test(logtalk_make_0_02) :-
		logtalk_make,
		target_action_(Action),
		Action == all.

	% logtalk_make/1 tests

	test(logtalk_make_1_all_01) :-
		logtalk_make(all).

	test(logtalk_make_1_all_02) :-
		logtalk_make(all),
		target_action_(Action),
		Action == all.

	test(logtalk_make_1_all_03, true({foo(4)})) :-
		main_file(Main),
		object_property(tests, file(_, Directory)),
		Flags = [optimize(on), reload(changed), relative_to(Directory)],
		logtalk_load(Main, Flags),
		% pause for two seconds to try to ensure that the updated
		% main file will have a different modification time
		os::sleep(2),
		update_main_file(_),
		logtalk_make(all),
		logtalk::loaded_file_property(Main, mode(optimal)),
		logtalk::loaded_file_property(Main, flags(Flags)).

	test(logtalk_make_1_all_04, true({bar(4)})) :-
		% pause for two seconds to try to ensure that the updated
		% included file will have a different modification time
		os::sleep(2),
		update_included_file(_),
		logtalk_make(all).

	% correcting the child must also load the file following it in the intermediate loader
	test(logtalk_make_1_all_05, true((current_object(retry_child), current_object(retry_next))), [
		cleanup((
			^^clean_file('retry_outer.lgt'), ^^clean_file('retry_middle.lgt'),
			^^clean_file('retry_child.lgt'), ^^clean_file('retry_next.lgt')
		))
	]) :-
		^^create_text_file('retry_outer.lgt', ':- initialization(logtalk_load(retry_middle)).\n'),
		^^create_text_file('retry_middle.lgt', ':- initialization((logtalk_load([retry_child, retry_next]); true)).\n'),
		incomplete_object(retry_child, Child),
		^^create_text_file('retry_next.lgt', ':- object(retry_next).\n:- end_object.\n'),
		logtalk_load(retry_outer),
		^^assertion(\+ current_object(retry_next)),
		complete_object(Child),
		logtalk_make(all).

	test(logtalk_make_1_all_06, true(Flags == Options), [cleanup(clean_retry_file('retry_direct.lgt'))]) :-
		incomplete_object(retry_direct, File),
		Options = [reload(always), clean(on)],
		\+ logtalk_load(File, Options),
		logtalk_load(object, [reload(always)]),
		complete_object(File),
		logtalk_make(all),
		^^assertion(current_object(retry_direct)),
		logtalk::loaded_file_property(File, flags(Flags)).

	test(logtalk_make_1_all_07, true(Retry == [error]), [cleanup(clean_retry_file('retry_modified.lgt'))]) :-
		incomplete_object(retry_modified, File),
		complete_object(File),
		logtalk_load(File),
		% Ensure the modified file has a later timestamp than the loaded file.
		os::sleep(2),
		incomplete_object(retry_modified, File),
		logtalk_make(all),
		retry_log(First),
		^^assertion(First == [error]),
		logtalk_make(all),
		retry_log(Retry),
		complete_object(File),
		logtalk_make(all).

	test(logtalk_make_1_all_08, true(Flags == Options), [cleanup(^^clean_file('retry_existing.lgt'))]) :-
		^^create_text_file('retry_existing.lgt', ''),
		logtalk_load(retry_existing, [reload(always)]),
		incomplete_object(retry_existing, File),
		Options = [reload(always), optimize(on)],
		\+ logtalk_load(File, Options),
		logtalk_load(object, [reload(always)]),
		complete_object(File),
		logtalk_make(all),
		^^assertion(current_object(retry_existing)),
		logtalk::loaded_file_property(File, flags(Flags)).

	test(logtalk_make_1_all_09, true(Loads == [parent, child]), [
		cleanup((
			^^clean_file('make_parent.lgt'), ^^clean_file('make_child.lgt'), ^^clean_file('make_skipped.lgt'),
			^^clean_file('shared.pl'), clean_retry_file('extra.pl')
		))
	]) :-
		^^create_text_file('shared.pl', 'shared(1).\n'),
		^^create_text_file('extra.pl', 'extra(1).\n'),
		^^create_text_file('make_parent.lgt', [
			':- object(make_parent).\n:- include(shared).\n:- include(extra).\n:- end_object.\n',
			':- initialization(tests::record_load(parent)).\n'
		]),
		^^create_text_file('make_child.lgt', [
			':- object(make_child, extends(make_parent)).\n:- include(shared).\n:- end_object.\n',
			':- initialization(tests::record_load(child)).\n'
		]),
		^^create_text_file('make_skipped.lgt', [
			':- object(make_skipped).\n:- include(shared).\n:- end_object.\n',
			':- initialization(tests::record_load(skipped)).\n'
		]),
		logtalk_load([make_parent, make_child], [reload(changed)]),
		logtalk_load(make_skipped, [reload(skip)]),
		retry_log(Initial),
		^^assertion(Initial == [parent, child, skipped]),
		os::sleep(2),
		^^create_text_file('shared.pl', 'shared(2).\n'),
		^^create_text_file('extra.pl', 'extra(2).\n'),
		logtalk_make(all),
		retry_log(Loads).

	test(logtalk_make_1_all_10, true(Retry == [error]), [
		cleanup((^^clean_file('retry_include.lgt'), clean_retry_file('retry_data.pl')))
	]) :-
		^^create_text_file('retry_include.lgt', ':- include(retry_data).\n'),
		^^create_text_file('retry_data.pl', 'item(1).\n'),
		logtalk_load(retry_include),
		os::sleep(2),
		^^create_text_file('retry_data.pl', 'item(1.\n'),
		logtalk_make(all),
		retry_log(First),
		^^assertion(First == [error]),
		logtalk_make(all),
		retry_log(Retry),
		^^create_text_file('retry_data.pl', 'item(2).\n'),
		logtalk_make(all).

	% the revised loader no longer requests the file that failed to load
	test(logtalk_make_1_all_11, true(Loads == [error, loader]), [
		cleanup((^^clean_file('retry_loader.lgt'), clean_retry_file('retry_removed.lgt')))
	]) :-
		incomplete_object(retry_removed, _),
		^^create_text_file('retry_loader.lgt', ':- initialization((logtalk_load(retry_removed); true)).\n'),
		logtalk_load(retry_loader),
		^^create_text_file('retry_loader.lgt', ':- initialization(tests::record_load(loader)).\n'),
		logtalk_make(all),
		logtalk_make(all),
		retry_log(Loads).

	% the revised loader changes the options for two files and no longer loads the third
	test(logtalk_make_1_all_12, true(Loads == [data, model]), [
		cleanup((
			^^clean_file('make_loader.lgt'), ^^clean_file('make_data.lgt'),
			^^clean_file('make_model.lgt'), clean_retry_file('make_view.lgt')
		))
	]) :-
		^^create_text_file('make_loader.lgt', ':- initialization(logtalk_load([make_data, make_model, make_view])).\n'),
		^^create_text_file('make_data.lgt', ''),
		^^create_text_file('make_model.lgt', ''),
		^^create_text_file('make_view.lgt', ''),
		logtalk_load(make_loader),
		os::sleep(2),
		^^create_text_file('make_loader.lgt', ':- initialization(logtalk_load([make_data, make_model], [optimize(on)])).\n'),
		^^create_text_file('make_data.lgt', ':- initialization(tests::record_load(data)).\n'),
		^^create_text_file('make_model.lgt', ':- initialization(tests::record_load(model)).\n'),
		^^create_text_file('make_view.lgt', ':- object(make_view).\n:- end_object.\n'),
		logtalk_make(all),
		retry_log(Loads),
		^^assertion(current_object(make_view)),
		^^file_path('make_data.lgt', Data),
		^^file_path('make_model.lgt', Model),
		^^assertion(logtalk::loaded_file_property(Data, flags([optimize(on)]))),
		^^assertion(logtalk::loaded_file_property(Model, flags([optimize(on)]))).

	% a compilation error must stop the loader before it reaches the next modified file
	test(logtalk_make_1_all_13, true(Loads == [target]), [
		cleanup((^^clean_file('make_project.lgt'), ^^clean_file('make_source.lgt'), clean_retry_file('make_target.lgt')))
	]) :-
		^^create_text_file('make_project.lgt', ':- initialization(logtalk_load([make_source, make_target])).\n'),
		^^create_text_file('make_source.lgt', ''),
		^^create_text_file('make_target.lgt', ''),
		logtalk_load(make_project),
		os::sleep(2),
		^^create_text_file('make_project.lgt', ':- initialization((logtalk_load([make_source, make_target], [optimize(on)]); true)).\n'),
		incomplete_object(make_source, File),
		^^create_text_file('make_target.lgt', ':- initialization(tests::record_load(target)).\n'),
		logtalk_make(all),
		retry_log(Errors),
		^^assertion(Errors == [error]),
		logtalk_make(all),
		retry_log(Retry),
		^^assertion(Retry == [error]),
		complete_object(File),
		logtalk_make(all),
		retry_log(Loads).

	% reloading one file must preserve its position relative to its siblings
	test(logtalk_make_1_all_14, true((Loads == [settings, app], Again == [])), [
		cleanup((
			^^clean_file('order_outer.lgt'), ^^clean_file('order_inner.lgt'),
			^^clean_file('order_settings.lgt'), ^^clean_file('order_common.lgt'), clean_retry_file('order_app.lgt')
		))
	]) :-
		^^create_text_file('order_outer.lgt', ':- initialization((tests::record_load(outer), logtalk_load(order_inner))).\n'),
		^^create_text_file('order_inner.lgt', ':- initialization((tests::record_load(inner), logtalk_load([order_settings, order_common, order_app]))).\n'),
		^^create_text_file('order_settings.lgt', ''),
		^^create_text_file('order_common.lgt', ':- initialization(tests::record_load(common)).\n'),
		^^create_text_file('order_app.lgt', ''),
		logtalk_load(order_outer),
		retry_log(_),
		os::sleep(2),
		^^create_text_file('order_settings.lgt', ':- initialization(tests::record_load(settings)).\n'),
		logtalk_make,
		retry_log(First),
		^^assertion(First == [settings]),
		os::sleep(2),
		^^create_text_file('order_app.lgt', ':- initialization(tests::record_load(app)).\n'),
		^^create_text_file('order_settings.lgt', ':- initialization(tests::record_load(settings)).\n'),
		logtalk_make,
		retry_log(Loads),
		logtalk_make,
		retry_log(Again).

	% reload the modified intermediate loader before its child even when the outer loader is skipped
	test(logtalk_make_1_all_15, true(Loads == [inner, child]), [
		cleanup((^^clean_file('skip_outer.lgt'), ^^clean_file('skip_inner.lgt'), clean_retry_file('skip_child.lgt')))
	]) :-
		^^create_text_file('skip_outer.lgt', ':- initialization((tests::record_load(outer), logtalk_load(skip_inner))).\n'),
		^^create_text_file('skip_inner.lgt', ':- initialization((tests::record_load(inner), logtalk_load(skip_child))).\n'),
		^^create_text_file('skip_child.lgt', ''),
		logtalk_load(skip_outer, [reload(skip)]),
		retry_log(_),
		os::sleep(2),
		^^create_text_file('skip_inner.lgt', ':- initialization((tests::record_load(inner), logtalk_load(skip_child, [reload(always)]))).\n'),
		^^create_text_file('skip_child.lgt', ':- initialization(tests::record_load(child)).\n'),
		logtalk_make(all),
		retry_log(Loads).

	% reload shared files once in the order requested by the first loader
	test(logtalk_make_1_all_16, true(Loads == [one, two]), [
		cleanup((
			^^clean_file('first_loader.lgt'), ^^clean_file('second_loader.lgt'),
			^^clean_file('shared_one.lgt'), clean_retry_file('shared_two.lgt')
		))
	]) :-
		^^create_text_file('first_loader.lgt', ':- initialization((tests::record_load(first), logtalk_load([shared_one, shared_two]))).\n'),
		^^create_text_file('second_loader.lgt', ':- initialization((tests::record_load(second), logtalk_load(shared_one))).\n'),
		^^create_text_file('shared_one.lgt', ''),
		^^create_text_file('shared_two.lgt', ''),
		logtalk_load([first_loader, second_loader]),
		retry_log(_),
		os::sleep(2),
		^^create_text_file('shared_one.lgt', ':- initialization(tests::record_load(one)).\n'),
		^^create_text_file('shared_two.lgt', ':- initialization(tests::record_load(two)).\n'),
		logtalk_make(all),
		retry_log(Loads).

	% lifting the session reload restriction should only reload the changed child
	test(logtalk_make_1_all_17, true(Loads == [child]), [
		setup(current_logtalk_flag(reload, Previous)),
		cleanup((
			set_logtalk_flag(reload, Previous),
			^^clean_file('session_loader.lgt'), clean_retry_file('session_child.lgt')
		))
	]) :-
		^^create_text_file('session_loader.lgt', ':- initialization((tests::record_load(loader), logtalk_load(session_child))).\n'),
		^^create_text_file('session_child.lgt', ''),
		logtalk_load(session_loader, [reload(changed)]),
		retry_log(_),
		set_logtalk_flag(reload, skip),
		os::sleep(2),
		^^create_text_file('session_child.lgt', ':- initialization(tests::record_load(child)).\n'),
		logtalk_make(all),
		logtalk_make(all),
		retry_log(Skipped),
		^^assertion(Skipped == []),
		set_logtalk_flag(reload, changed),
		logtalk_make(all),
		retry_log(Loads).

	% explicit reload options override the session flag only for the files they apply to
	test(logtalk_make_1_all_18, true(Loads == [child]), [
		setup(current_logtalk_flag(reload, Previous)),
		cleanup((
			set_logtalk_flag(reload, Previous),
			^^clean_file('session_outer.lgt'), ^^clean_file('session_inner.lgt'), clean_retry_file('session_model.lgt')
		))
	]) :-
		^^create_text_file('session_outer.lgt', ':- initialization((tests::record_load(outer), logtalk_load(session_inner, [reload(changed)]))).\n'),
		^^create_text_file('session_inner.lgt', ':- initialization((tests::record_load(inner), logtalk_load(session_model, [reload(always)]))).\n'),
		^^create_text_file('session_model.lgt', ''),
		logtalk_load(session_outer),
		retry_log(_),
		set_logtalk_flag(reload, skip),
		os::sleep(2),
		^^create_text_file('session_model.lgt', ':- initialization(tests::record_load(child)).\n'),
		logtalk_make,
		retry_log(Loads).

	% check the reload option of each main file that includes the modified file
	test(logtalk_make_1_all_19, true(Loads == [explicit]), [
		setup(current_logtalk_flag(reload, Previous)),
		cleanup((
			set_logtalk_flag(reload, Previous),
			^^clean_file('session_default.lgt'), ^^clean_file('session_explicit.lgt'), clean_retry_file('session_data.pl')
		))
	]) :-
		^^create_text_file('session_data.pl', 'data(1).\n'),
		^^create_text_file('session_default.lgt', [
			':- object(session_default).\n:- include(session_data).\n:- end_object.\n',
			':- initialization(tests::record_load(default)).\n'
		]),
		^^create_text_file('session_explicit.lgt', [
			':- object(session_explicit).\n:- include(session_data).\n:- end_object.\n',
			':- initialization(tests::record_load(explicit)).\n'
		]),
		logtalk_load(session_default),
		logtalk_load(session_explicit, [reload(changed)]),
		retry_log(_),
		set_logtalk_flag(reload, skip),
		os::sleep(2),
		^^create_text_file('session_data.pl', 'data(2).\n'),
		logtalk_make(all),
		retry_log(Loads).

	% only a failed reload of the child should cause its unchanged loader to run
	test(logtalk_make_1_all_20, true(Loads == [loader, child]), [
		cleanup((^^clean_file('repair_loader.lgt'), clean_retry_file('repair_child.lgt')))
	]) :-
		^^create_text_file('repair_loader.lgt', ':- initialization((tests::record_load(loader), logtalk_load(repair_child))).\n'),
		^^create_text_file('repair_child.lgt', ''),
		logtalk_load(repair_loader),
		retry_log(_),
		os::sleep(2),
		incomplete_object(repair_child, _),
		logtalk_make(all),
		retry_log(First),
		^^assertion(First == [error]),
		^^create_text_file('repair_child.lgt', ':- initialization(tests::record_load(child)).\n'),
		logtalk_make(all),
		retry_log(Loads).

	% the revised loader drops a file it never reached during the failed reload
	test(logtalk_make_1_all_21, true(Loads == [error, retried]), [cleanup(clean_retry_project)]) :-
		^^create_text_file('retry_project.lgt', ':- initialization((logtalk_load([retry_source, retry_extra], [reload(always)]); true)).\n'),
		retry_without_extra(Loads).

	% the revised loader drops a file it already loaded before the compilation error
	test(logtalk_make_1_all_22, true(Loads == [extra, error, retried]), [cleanup(clean_retry_project)]) :-
		^^create_text_file('retry_project.lgt', ':- initialization((logtalk_load([retry_extra, retry_source], [reload(always)]); true)).\n'),
		retry_without_extra(Loads).

	% the modified view must see the new data included by the model
	test(logtalk_make_1_all_23, true(Loads == [model, view(updated)]), [
		cleanup((
			^^clean_file('include_loader.lgt'), ^^clean_file('include_model.lgt'),
			^^clean_file('include_view.lgt'), clean_retry_file('values.pl')
		))
	]) :-
		^^create_text_file('include_loader.lgt', ':- initialization(logtalk_load([include_model, include_view])).\n'),
		^^create_text_file('values.pl', 'version(original).\n'),
		^^create_text_file('include_model.lgt', [
			':- object(include_model).\n:- public(version/1).\n:- include(values).\n:- end_object.\n',
			':- initialization(tests::record_load(model)).\n'
		]),
		^^create_text_file('include_view.lgt', ''),
		logtalk_load(include_loader),
		retry_log(_),
		os::sleep(2),
		^^create_text_file('values.pl', 'version(updated).\n'),
		^^create_text_file('include_view.lgt', ':- initialization((include_model::version(V), tests::record_load(view(V)))).\n'),
		logtalk_make(all),
		retry_log(Loads).

	% removing the last include/1 directive must also remove the dependency on the included file
	test(logtalk_make_1_all_24, true, [
		cleanup((^^clean_file('include_main.lgt'), clean_retry_file('include_data.pl')))
	]) :-
		^^file_path('include_main.lgt', Main),
		^^create_text_file('include_data.pl', 'value(1).\n'),
		^^create_text_file('include_main.lgt', ':- object(include_main).\n:- include(include_data).\n:- end_object.\n'),
		logtalk_load(Main),
		^^assertion(logtalk::loaded_file_property(Main, includes(_))),
		os::sleep(2),
		^^create_text_file('include_main.lgt', [
			':- object(include_main).\nvalue(1).\n:- end_object.\n',
			':- initialization(tests::record_load(main)).\n'
		]),
		logtalk_make(all),
		^^create_text_file('include_data.pl', 'value(2).\n'),
		logtalk_make(all),
		retry_log(Loads),
		^^assertion(Loads == [main]),
		^^assertion(\+ logtalk::loaded_file_property(Main, includes(_))).

	test(logtalk_make_1_clean_01) :-
		logtalk_make(clean).

	test(logtalk_make_1_clean_02) :-
		logtalk_load(doclet(doclet), [clean(off), reload(always)]),
		object_property(doclet, file(File)),
		logtalk::loaded_file_property(File, target(Target)),
		os::file_exists(Target),
		logtalk_make(clean),
		\+ os::file_exists(Target).

	test(logtalk_make_1_check_01) :-
		logtalk_make(check).

	test(logtalk_make_1_check_02) :-
		logtalk_make(check),
		target_action_(Action),
		Action == check.

	test(logtalk_make_1_check_03, true(Reported == [check_category-q/1, check_object-q/2])) :-
		^^file_path('local_calls.lgt', Path),
		logtalk_load(Path, [source_data(on), unknown_predicates(silent)]),
		logtalk_make(check),
		missing_predicates_(Predicates),
		findall(
			Entity-Predicate,
			list::member(Predicate-reference(_, Entity, Path, _), Predicates),
			Reported
		).

	test(logtalk_make_1_check_04, true(Reported == [make_check_a, make_check_b]), [
		setup((
			assertz(logtalk_library_path(make_check_b, './')),
			assertz(logtalk_library_path(make_check_a, './')),
			assertz(logtalk_library_path(make_check_c, './')),
			assertz(logtalk_library_path(make_check_b, '../')),
			assertz(logtalk_library_path(make_check_a, './')),
			assertz(logtalk_library_path(make_check_b, './'))
		)),
		cleanup((
			retractall(logtalk_library_path(make_check_a, _)),
			retractall(logtalk_library_path(make_check_b, _)),
			retractall(logtalk_library_path(make_check_c, _))
		))
	]) :-
		logtalk_make(check),
		duplicated_library_aliases_(Aliases),
		findall(Alias, (list::member(Alias, Aliases), atom_concat(make_check_, _, Alias)), Reported).

	test(logtalk_make_1_check_05, true(Reported == [(::inspect_component/1)-Line])) :-
		^^file_path('self_messages.lgt', Path),
		logtalk_load(Path, [source_data(on)]),
		category_property(check_inspection, calls(::inspect_component/1, Properties)),
		list::member(lines(Line, _), Properties),
		logtalk_make(check),
		findall(
			Predicate-Start,
			(	missing_predicates_(Predicates),
				list::member(Predicate-reference(category, check_inspection, Path, Start), Predicates)
			),
			Reported
		).

	test(logtalk_make_1_check_06, true(Reported == [check_source::missing/0])) :-
		^^file_path('forwarded_messages.lgt', Path),
		logtalk_load(Path, [source_data(on), unknown_predicates(silent)]),
		{check_client::read_value(42)},
		{check_sensor::get_value(42)},
		logtalk_make(check),
		missing_predicates_(Predicates),
		findall(
			Predicate,
			list::member(Predicate-reference(object, _, Path, _), Predicates),
			Reported
		).

	test(logtalk_make_1_check_07, true(Callers == [init/0])) :-
		logtalk_load(super_calls, [source_data(on)]),
		{check_proto::init},
		findall(
			Caller,
			(	category_property(check_patch, calls(^^init/0, Properties)),
				list::member(caller(Caller), Properties)
			),
			Callers
		).

	test(logtalk_make_1_check_08, true(Reported == [(^^reset/0)-Line])) :-
		^^file_path('super_calls.lgt', Path),
		logtalk_load(Path, [source_data(on)]),
		% the object can forward the reset message but not the super call
		{check_proto::reset},
		category_property(check_patch, defines(restart/0, Properties)),
		list::member(line_count(Line), Properties),
		logtalk_make(check),
		findall(
			Predicate-Start,
			(	missing_predicates_(Predicates),
				list::member(Predicate-reference(category, check_patch, Path, Start), Predicates)
			),
			Reported
		).

	% a local declaration cannot satisfy a super call
	test(logtalk_make_1_check_09, true(Reported == [check_subcategory, check_child, check_subclass])) :-
		^^file_path('super_calls.lgt', Path),
		logtalk_load(Path, [source_data(on)]),
		logtalk_make(check),
		missing_predicates_(Predicates),
		findall(
			Entity,
			list::member((^^clear/0)-reference(_, Entity, Path, _), Predicates),
			Reported
		).

	test(logtalk_make_1_circular_01) :-
		logtalk_make(circular).

	test(logtalk_make_1_circular_02) :-
		logtalk_make(circular),
		target_action_(Action),
		Action == circular.

	test(logtalk_make_1_circular_03, true(^^variant(Reported, Expected))) :-
		^^file_path('cycles.lgt', Path),
		logtalk_load(Path, [source_data(on), unknown_entities(silent)]),
		logtalk_make(circular),
		circular_references_(References),
		findall(
			Cycle-references([Path-Line| Sites]),
			list::member(Cycle-references([Path-Line| Sites]), References),
			Reported
		),
		call_site(cycle_a, cycle_b(_), AB),
		call_site(cycle_a, cycle_c, AC),
		call_site(cycle_b(_), cycle_a, BA),
		call_site(cycle_b(_), cycle_c, BC),
		call_site(cycle_c, cycle_a, CA),
		call_site(cycle_c, cycle_b(_), CB),
		sort([
			(cycle_a-cycle_b(_))-references([AB, BA]),
			(cycle_a-cycle_c)-references([AC, CA]),
			(cycle_b(_)-cycle_c)-references([BC, CB]),
			(cycle_a-cycle_b(_)-cycle_c)-references([AB, BC, CA]),
			(cycle_a-cycle_c-cycle_b(_))-references([AC, CB, BA])
		], Expected).

	test(logtalk_make_1_circular_04, true(Reported == Expected)) :-
		four_object_cycles(References),
		findall(Cycle, list::member(Cycle-_, References), Reported),
		% the two diagonals allow the middle cycle in only one direction
		Expected = [ring_a-ring_b-ring_c-ring_d, ring_a-ring_c-ring_b-ring_d, ring_a-ring_d-ring_c-ring_b].

	test(logtalk_make_1_circular_05) :-
		four_object_cycles(References),
		References \== [],
		forall(
			list::member((A-B-C-D)-Sites, References),
			(	call_site(A, B, AB),
				call_site(B, C, BC),
				call_site(C, D, CD),
				call_site(D, A, DA),
				Sites == [AB, BC, CD, DA]
			)
		).

	test(logtalk_make_1_circular_06) :-
		ring_cycles(References),
		^^file_path('ring_cb.pl', Path),
		call_site(ring_c, ring_b, Path-Lines),
		list::member((ring_b-ring_c)-references([_, Path-Lines]), References),
		list::member((ring_b-ring_d-ring_c)-references([_, _, Path-Lines]), References),
		list::member((ring_a-ring_c-ring_b-ring_d)-references([_, Path-Lines, _, _]), References).

	test(logtalk_make_1_documentation_01) :-
		logtalk_make(documentation).

	test(logtalk_make_1_documentation_02) :-
		logtalk_make(documentation),
		target_action_(Action),
		Action == documentation.

	test(logtalk_make_1_force_01, true(Reload == always), [
		setup((current_logtalk_flag(reload, Previous), current_logtalk_flag(scratch_directory, Directory))),
		cleanup((set_logtalk_flag(scratch_directory, Directory), set_logtalk_flag(reload, Previous)))
	]) :-
		set_logtalk_flag(reload, always),
		set_logtalk_flag(scratch_directory, missing_scratch_library(tmp)),
		catch(
			(logtalk_make(force), fail),
			error(existence_error(library, missing_scratch_library), _),
			current_logtalk_flag(reload, Reload)
		).

	test(logtalk_make_1_force_02, true(Reload == always), [
		setup(current_logtalk_flag(reload, Previous)),
		cleanup((set_logtalk_flag(reload, Previous), logtalk_load(object, [clean(on)])))
	]) :-
		set_logtalk_flag(reload, always),
		create_object(Hook, [implements(expanding)], [], [
			term_expansion((:- end_object), [(:- public(value/1)), value(expanded), (:- end_object)])
		]),
		logtalk_load(object, [hook(Hook), reload(always), clean(on)]),
		abolish_object(Hook),
		{foo::value(expanded)},
		catch(
			(logtalk_make(force), fail),
			error(existence_error(object, Hook), _),
			current_logtalk_flag(reload, Reload)
		).

	% process the revised loader first even if the child was loaded before it
	test(logtalk_make_1_force_03, true(Loads == [loader, modified]), [
		cleanup((^^clean_file('force_loader.lgt'), clean_retry_file('force_child.lgt')))
	]) :-
		^^create_text_file('force_loader.lgt', ':- initialization(logtalk_load(force_child)).\n'),
		^^create_text_file('force_child.lgt', ''),
		logtalk_load([force_child, force_loader]),
		os::sleep(2),
		^^create_text_file('force_loader.lgt', ':- initialization(tests::record_load(loader)).\n'),
		^^create_text_file('force_child.lgt', ':- initialization(tests::record_load(modified)).\n'),
		logtalk_make(force),
		retry_log(Loads).

	% an unchanged file must still be reloaded after its loader drops it
	test(logtalk_make_1_force_04, true, [
		cleanup((^^clean_file('force_parent.lgt'), clean_retry_file('force_unchanged.lgt')))
	]) :-
		^^file_path('force_unchanged.lgt', Child),
		^^create_text_file('force_parent.lgt', ':- initialization(logtalk_load(force_unchanged)).\n'),
		^^create_text_file('force_unchanged.lgt', ':- initialization(tests::record_load(child)).\n'),
		logtalk_load(force_parent),
		retry_log(_),
		os::sleep(2),
		^^create_text_file('force_parent.lgt', ''),
		logtalk_load(force_parent),
		logtalk_make(force),
		retry_log(Loads),
		^^assertion(Loads == [child]),
		^^assertion(\+ logtalk::loaded_file_property(Child, parent(_))).

	% the time stamp of an explicitly skipped file must also be correct during reloading
	test(logtalk_make_1_force_05, true((Loads == [modified(Before)], Before == After)), [
		cleanup((^^clean_file('force_observer.lgt'), clean_retry_file('force_once.lgt')))
	]) :-
		^^file_path('force_once.lgt', File),
		^^create_text_file('force_once.lgt', ':- initialization(tests::record_load(once)).\n'),
		^^create_text_file('force_observer.lgt', [
			':- initialization((\n',
			'    logtalk::loaded_file_property(File, basename(''force_once.lgt'')),\n',
			'    logtalk::loaded_file_property(File, modified(TimeStamp)),\n',
			'    tests::record_load(modified(TimeStamp))\n',
			')).\n'
		]),
		logtalk_load(File, [reload(skip)]),
		logtalk_load(force_observer),
		retry_log(_),
		logtalk::loaded_file_property(File, modified(Before)),
		logtalk_make(force),
		logtalk::loaded_file_property(File, modified(After)),
		retry_log(Loads).

	% the next make goal must not reload an unchanged file just because its loader was skipped
	test(logtalk_make_1_force_06, true((Before == After, Loads == [])), [
		cleanup((^^clean_file('force_skipped.lgt'), clean_retry_file('force_dependency.lgt')))
	]) :-
		^^file_path('force_dependency.lgt', Child),
		^^create_text_file('force_skipped.lgt', ':- initialization(logtalk_load(force_dependency)).\n'),
		^^create_text_file('force_dependency.lgt', ':- initialization(tests::record_load(child)).\n'),
		logtalk_load(force_skipped, [reload(skip)]),
		retry_log(_),
		logtalk::loaded_file_property(Child, modified(Before)),
		logtalk_make(force),
		logtalk::loaded_file_property(Child, modified(After)),
		logtalk_make(all),
		retry_log(Loads).

	test(logtalk_make_1_debug_01, true) :-
		logtalk_make(debug).

	test(logtalk_make_1_normal_01, true) :-
		logtalk_make(normal).

	% a skipped loader cannot reload its child when the compilation mode changes
	test(logtalk_make_1_normal_02, true((LoaderMode == optimal, ChildMode == normal)), [
		setup((
			current_logtalk_flag(reload, Reload),
			current_logtalk_flag(optimize, Optimize),
			current_logtalk_flag(debug, Debug)
		)),
		cleanup((
			set_logtalk_flag(reload, Reload),
			set_logtalk_flag(optimize, Optimize),
			set_logtalk_flag(debug, Debug),
			^^clean_file('mode_loader.lgt'), ^^clean_file('mode_child.lgt')
		))
	]) :-
		^^create_text_file('mode_loader.lgt', ':- initialization(logtalk_load(mode_child, [reload(changed)])).\n'),
		^^create_text_file('mode_child.lgt', ''),
		set_logtalk_flag(optimize, on),
		logtalk_load(mode_loader),
		set_logtalk_flag(reload, skip),
		logtalk_make(normal),
		^^file_path('mode_loader.lgt', Loader),
		^^file_path('mode_child.lgt', Child),
		logtalk::loaded_file_property(Loader, mode(LoaderMode)),
		logtalk::loaded_file_property(Child, mode(ChildMode)).

	% changing the compilation mode must not retry a file that already failed in the same make call
	test(logtalk_make_1_normal_03, true((First == [error], Retry == [error], Mode == normal)), [
		setup((current_logtalk_flag(optimize, Optimize), current_logtalk_flag(debug, Debug))),
		cleanup((
			set_logtalk_flag(optimize, Optimize),
			set_logtalk_flag(debug, Debug),
			clean_retry_file('retry_mode.lgt')
		))
	]) :-
		^^create_text_file('retry_mode.lgt', ''),
		set_logtalk_flag(optimize, on),
		logtalk_load(retry_mode),
		os::sleep(2),
		incomplete_object(retry_mode, File),
		logtalk_make(normal),
		retry_log(First),
		logtalk_make(all),
		retry_log(Retry),
		complete_object(File),
		logtalk_make(all),
		logtalk::loaded_file_property(File, mode(Mode)).

	% a modified file must keep its position when the compilation mode also changes
	test(logtalk_make_1_normal_04, true(Loads == [model, view]), [
		setup((current_logtalk_flag(optimize, Optimize), current_logtalk_flag(debug, Debug))),
		cleanup((
			set_logtalk_flag(optimize, Optimize),
			set_logtalk_flag(debug, Debug),
			^^clean_file('mode_project.lgt'), ^^clean_file('mode_model.lgt'), clean_retry_file('mode_view.lgt')
		))
	]) :-
		^^create_text_file('mode_project.lgt', ':- initialization(logtalk_load([mode_model, mode_view])).\n'),
		^^create_text_file('mode_model.lgt', ':- initialization(tests::record_load(model)).\n'),
		^^create_text_file('mode_view.lgt', ''),
		set_logtalk_flag(optimize, on),
		logtalk_load(mode_project),
		retry_log(_),
		os::sleep(2),
		^^create_text_file('mode_view.lgt', ':- initialization(tests::record_load(view)).\n'),
		logtalk_make(normal),
		retry_log(Loads).

	% changing the mode after a partial reload must preserve the order specified by a skipped loader
	test(logtalk_make_1_normal_05, true(Loads == [first, middle, last]), [
		setup((current_logtalk_flag(optimize, Optimize), current_logtalk_flag(debug, Debug))),
		cleanup((
			set_logtalk_flag(optimize, Optimize),
			set_logtalk_flag(debug, Debug),
			^^clean_file('mode_order.lgt'), ^^clean_file('mode_first.lgt'),
			^^clean_file('mode_middle.lgt'), clean_retry_file('mode_last.lgt')
		))
	]) :-
		^^create_text_file('mode_order.lgt', ':- initialization(logtalk_load([mode_first, mode_middle, mode_last])).\n'),
		^^create_text_file('mode_first.lgt', ':- initialization(tests::record_load(first)).\n'),
		^^create_text_file('mode_middle.lgt', ':- initialization(tests::record_load(middle)).\n'),
		^^create_text_file('mode_last.lgt', ':- initialization(tests::record_load(last)).\n'),
		set_logtalk_flag(optimize, on),
		logtalk_load(mode_order, [reload(skip)]),
		retry_log(_),
		logtalk_load(mode_middle, [reload(always)]),
		retry_log(Partial),
		^^assertion(Partial == [middle]),
		logtalk_make(normal),
		retry_log(Loads).

	test(logtalk_make_1_optimal_01, true) :-
		logtalk_make(optimal).

	% auxiliary predicates

	retry_log(Loads) :-
		findall(Load, retract(loaded_(Load)), Loads).

	incomplete_object(Object, File) :-
		atom_concat(Object, '.lgt', Basename),
		^^file_path(Basename, File),
		open(File, write, Stream),
		writeq(Stream, (:- object(Object))),
		write(Stream, '.\n'),
		close(Stream).

	complete_object(File) :-
		open(File, append, Stream),
		write(Stream, ':- end_object.\n'),
		close(Stream).

	clean_retry_file(File) :-
		^^clean_file(File),
		retractall(loaded_(_)).

	retry_without_extra(Loads) :-
		^^file_path('retry_project.lgt', Project),
		^^file_path('retry_extra.lgt', Extra),
		^^create_text_file('retry_source.lgt', ''),
		^^create_text_file('retry_extra.lgt', ':- initialization(tests::record_load(extra)).\n'),
		logtalk_load(retry_project, [reload(always)]),
		retry_log(_),
		incomplete_object(retry_source, Source),
		logtalk_load(retry_project),
		^^assertion(logtalk::loaded_file_property(Extra, parent(Project))),
		complete_object(Source),
		^^create_text_file('retry_project.lgt', ':- initialization((logtalk_load(retry_source), tests::record_load(retried))).\n'),
		logtalk_make(all),
		retry_log(Loads),
		^^assertion(logtalk::loaded_file_property(Source, parent(Project))),
		^^assertion(\+ logtalk::loaded_file_property(Extra, parent(Project))).

	clean_retry_project :-
		^^clean_file('retry_project.lgt'),
		^^clean_file('retry_source.lgt'),
		clean_retry_file('retry_extra.lgt').

	ring_cycles(References) :-
		^^file_path('ring_ac.lgt', FileAC),
		^^file_path('ring_bd.lgt', FileBD),
		logtalk_load([FileAC, FileBD], [source_data(on), unknown_entities(silent)]),
		retractall(circular_references_(_)),
		logtalk_make(circular),
		circular_references_(References).

	four_object_cycles(References) :-
		ring_cycles(AllReferences),
		findall(
			(A-B-C-D)-Sites,
			(	list::member((A-B-C-D)-references(Sites), AllReferences),
				list::member(A, [ring_a, ring_b, ring_c, ring_d])
			),
			References
		).

	call_site(Caller, Callee, Path-(Start-End)) :-
		object_property(Caller, calls(Callee::p/0, Properties)),
		list::member(caller(p/0), Properties),
		(	list::member(include(Path), Properties) ->
			true
		;	object_property(Caller, file(Path))
		),
		list::member(lines(Start, End), Properties).

	main_file(Main) :-
		^^file_path('main_file.lgt', Main).

	included_file(Included) :-
		^^file_path('included_file.lgt', Included).

	create_main_file(Main) :-
		main_file(Main),
		open(Main, write, Stream),
		included_file(Included),
		writeq(Stream, (:- include(Included))),
		write(Stream, '.\n\nfoo(1).\nfoo(2).\nfoo(3).\n'),
		close(Stream).

	update_main_file(Main) :-
		main_file(Main),
		open(Main, append, Stream),
		write(Stream, 'foo(4).\n'),
		close(Stream).

	create_included_file(Included) :-
		included_file(Included),
		open(Included, write, Stream),
		write(Stream, 'bar(1).\nbar(2).\nbar(3).\n'),
		close(Stream).

	update_included_file(Included) :-
		included_file(Included),
		open(Included, append, Stream),
		write(Stream, 'bar(4).\n'),
		close(Stream).

	% define target actions for the tests

	:- multifile(user::logtalk_make_target_action/1).
	:- dynamic(user::logtalk_make_target_action/1).

	user::logtalk_make_target_action(all) :-
		retractall(target_action_(_)),
		assertz(target_action_(all)).

	user::logtalk_make_target_action(circular) :-
		retractall(target_action_(_)),
		assertz(target_action_(circular)).

	user::logtalk_make_target_action(check) :-
		retractall(target_action_(_)),
		assertz(target_action_(check)).

	user::logtalk_make_target_action(documentation) :-
		retractall(target_action_(_)),
		assertz(target_action_(documentation)).

	% suppress all logtalk_make/0-1 messages to not pollute the unit tests output

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	% running the tests from the tester initialization goal would make the
	% tester a parent of the failing files and thus a target for reloading
	logtalk::message_hook(loaded_file(File, _), comment(loading), core, _) :-
		^^file_path('tester.lgt', Tester),
		File == Tester,
		::run.

	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('retry_child.lgt', Child),
		File == Child.
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('retry_direct.lgt', Direct),
		File == Direct.
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('retry_modified.lgt', Modified),
		File == Modified,
		record_load(error).
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('retry_data.pl', Included),
		File == Included,
		record_load(error).
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('retry_existing.lgt', Existing),
		File == Existing.
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('retry_removed.lgt', Removed),
		File == Removed,
		record_load(error).
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('make_source.lgt', Source),
		File == Source,
		record_load(error).
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('repair_child.lgt', Child),
		File == Child,
		record_load(error).
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('retry_source.lgt', Source),
		File == Source,
		record_load(error).
	logtalk::message_hook(compiler_error(File, _, _), error, core, _) :-
		^^file_path('retry_mode.lgt', Mode),
		File == Mode,
		record_load(error).

	logtalk::message_hook(_Message, comment(make), core, _Tokens).
	logtalk::message_hook(missing_predicates(Predicates), warning(make), core, _Tokens) :-
		retractall(missing_predicates_(_)),
		assertz(missing_predicates_(Predicates)).
	logtalk::message_hook(duplicated_library_aliases(Aliases), warning(make), core, _Tokens) :-
		retractall(duplicated_library_aliases_(_)),
		assertz(duplicated_library_aliases_(Aliases)).
	logtalk::message_hook(circular_references(References), warning(make), core, _Tokens) :-
		retractall(circular_references_(_)),
		assertz(circular_references_(References)).
	logtalk::message_hook(_Message, warning(make), core, _Tokens).

:- end_object.
