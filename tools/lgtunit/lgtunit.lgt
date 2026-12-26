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


:- object(lgtunit,
	implements(expanding),
	imports((tool_diagnostics_common, lgtunit_messages, tutor_explanations, options))).

	% avoid a catch-22 due to the local definition
	% of the logtalk::trace_event/2 predicate
	:- set_logtalk_flag(debug, off).

	:- info([
		version is 22:12:2,
		author is 'Paulo Moura',
		date is 2026-12-26,
		comment is 'A unit test framework supporting predicate clause coverage, determinism testing, input/output testing, property-based testing, and multiple test dialects.',
		remarks is [
			'Usage' - 'Define test objects as extensions of the ``lgtunit`` object and compile their source files using the compiler option ``hook(lgtunit)``.',
			'Portability' - 'Deterministic unit tests are currently not available when using Quintus Prolog as the backend compiler.',
			'Known issues' - 'Parameter variables cannot currently be used in the definition of test options.'
		]
	]).

	:- public(cover/1).
	:- mode(cover(?entity_identifier), zero_or_more).
	:- info(cover/1, [
		comment is 'Declares entities being tested for which code coverage information should be collected.',
		argnames is ['Entity']
	]).

	:- public(run/0).
	:- mode(run, one).
	:- info(run/0, [
		comment is 'Runs the unit tests, writing the results to the current output stream.'
	]).

	:- public(run/1).
	:- mode(run(++callable), zero_or_one).
	:- mode(run(++list(callable)), zero_or_one).
	:- info(run/1, [
		comment is 'Runs a unit test or a list of unit tests, writing the results to the current output stream. Runs the global setup and cleanup steps when defined. Fails when given a partial list of tests or when one of the test identifiers is not valid.',
		argnames is ['Tests']
	]).

	:- public(run/2).
	:- mode(run(+atom, +atom), one).
	:- info(run/2, [
		comment is 'Runs the unit tests, writing the results to the specified file. Mode can be either ``write`` (to create a new file) or ``append`` (to add results to an existing file).',
		argnames is ['File', 'Mode']
	]).

	:- public(run_test_sets/1).
	:- mode(run_test_sets(+list(object)), one).
	:- info(run_test_sets/1, [
		comment is 'Runs two or more test sets as a unified set generating a single code coverage report if one is requested. When there is a single test set, it is equivalent to sending the message ``run/0`` to the test set. Trivially succeeds when the argument is an empty list.',
		argnames is ['TestObjects'],
		exceptions is [
			'``TestObjects`` is a partial list or a list with an element which is a variable' - instantiation_error,
			'``TestObjects`` is neither a partial list nor a list' - type_error(list(object), 'TestObjects'),
			'An element ``TestObject`` of the ``TestObjects`` list is not an existing object' - existence_error(object, 'TestObject')
		]
	]).

	:- public(test/1).
	:- mode(test(?callable), zero_or_more).
	:- info(test/1, [
		comment is 'Enumerates, by backtracking, the identifiers of all defined unit tests.',
		argnames is ['Identifier']
	]).

	:- public(number_of_tests/1).
	:- mode(number_of_tests(?integer), zero_or_one).
	:- info(number_of_tests/1, [
		comment is 'Number of defined unit tests.',
		argnames is ['NumerOfTests']
	]).

	:- public(deterministic/1).
	:- meta_predicate(deterministic(0)).
	:- mode(deterministic(+callable), zero_or_one).
	:- info(deterministic/1, [
		comment is 'True if the goal succeeds once without leaving choice-points.',
		argnames is ['Goal']
	]).

	:- public(deterministic/2).
	:- meta_predicate(deterministic(0, *)).
	:- mode(deterministic(+callable, --atom), zero_or_one).
	:- info(deterministic/2, [
		comment is 'Reified version of the ``deterministic/1`` predicate. True if the goal succeeds. Returns a boolean value (``true`` or ``false``) indicating if the goal succeeded without leaving choice-points.',
		argnames is ['Goal', 'Deterministic']
	]).

	:- public(assertion/1).
	:- meta_predicate(assertion('::')).
	:- mode(assertion(@callable), one).
	:- info(assertion/1, [
		comment is 'True if the assertion goal succeeds. Throws an error using the assertion goal as argument if the assertion goal throws an error or fails.',
		argnames is ['Assertion'],
		exceptions is [
			'Assertion goal fails' - assertion_failure('Assertion'),
			'Assertion goal throws Error' - assertion_error('Assertion', 'Error')
		]
	]).

	:- public(assertion/2).
	:- meta_predicate(assertion(*, 0)).
	:- mode(assertion(+nonvar, @callable), one).
	:- info(assertion/2, [
		comment is 'True if the assertion goal succeeds. Throws an error using the description as argument if the assertion goal throws an error or fails. The description argument helps to distinguish between different assertions in the same test body.',
		argnames is ['Description', 'Assertion'],
		exceptions is [
			'Assertion goal fails' - assertion_failure('Description'),
			'Assertion goal throws Error' - assertion_error('Description', 'Error')
		]
	]).

	:- public(quick_check/3).
	:- mode(quick_check(@callable, -callable, ++list(compound)), one).
	:- meta_predicate(quick_check(::, *, ::)).
	:- info(quick_check/3, [
		comment is 'Reified version of the ``quick_check/2`` predicate. Reports ``passed(SequenceSeed,Discarded,Labels)``, ``failed(Goal,SequenceSeed,TestSeed)``, ``error(Error,Goal,SequenceSeed,TestSeed)``, or ``broken(Why,Culprit)``. ``Goal`` is the failed test.',
		argnames is ['Template', 'Result', 'Options'],
		remarks is [
			'``SequenceSeed`` argument' - 'Can be used to re-run the same exact sequence of pseudo-random tests by using the ``rs/1`` option after changes to the code being tested.',
			'``TestSeed`` argument' - 'Can be used to re-run the test that failed by using the ``rs/1`` option after changes to the code being tested.',
			'``Discarded`` argument' - 'Number of generated tests that were discarded for failing to comply a pre-condition specified using the ``pc/1`` option.',
			'``Labels`` argument' - 'List of pairs ``Label-N`` where ``N`` is the number of generated tests that are classified as ``Label`` by a closure specified using the ``l/1`` option.',
			'``broken(Why,Culprit)`` result' - 'This result signals a broken setup. For example, an invalid template, a broken pre-condition or label goal, or broken test generation.'
		]
	]).

	:- public(quick_check/2).
	:- mode(quick_check(@callable, ++list(compound)), zero_or_one).
	:- meta_predicate(quick_check(::, ::)).
	:- info(quick_check/2, [
		comment is 'Generates and runs random tests for a predicate given its mode template and a set of options. Fails when a generated test fails printing the test. Also fails on an invalid option, printing the option.',
		argnames is ['Template', 'Options'],
		remarks is [
			'Number of tests' - 'Use the ``n(NumberOfTests)`` option to specify the number of random tests. Default is 100.',
			'Maximum number of shrink operations' - 'Use the ``s(MaxShrinks)`` option to specify the number of shrink operations when a counter example is found. Default is 64.',
			'Type edge cases' - 'Use the ``ec(Boolean)`` option to specify if type edge cases are tested (before generating random tests). Default is ``true``.',
			'Starting seed' - 'Use the ``rs(Seed)`` option to specify the random generator starting seed to be used when generating tests. No default. Seeds should be regarded as opaque terms.',
			'Test generation filtering' - 'Use the ``pc/1`` option to specify a pre-condition closure for filtering generated tests (extended with the test arguments; no default).',
			'Generated tests classification' - 'Use the ``l/1`` option to specify a label closure for classifying the generated tests (extended with the test arguments plus the labels argument; no default). The labelling predicate can return a single test label or a list of test labels.',
			'Verbose test generation' - 'Use the ``v(Boolean)`` option to specify verbose reporting of generated random tests. Default is ``false``.',
			'Progress bar' - 'Use the ``pb(Boolean,Tick)`` option to print a progress bar for the executed tests, advancing at every ``Tick`` tests. Default is ``false``. Only applies when the verbose option is false.'
		]
	]).

	:- public(quick_check/1).
	:- mode(quick_check(@callable), zero_or_one).
	:- info(quick_check/1, [
		comment is 'Generates and runs random tests using default options for a predicate given its mode template. Fails when a generated test fails printing the test.',
		argnames is ['Template']
	]).

	:- public(benchmark/2).
	:- meta_predicate(benchmark(0, *)).
	:- mode(benchmark(+callable, -float), one).
	:- info(benchmark/2, [
		comment is 'Benchmarks a goal and returns the total execution time in seconds. Uses CPU clock. Goals that may throw an exception should be wrapped by the ``catch/3`` control construct.',
		argnames is ['Goal', 'Time']
	]).

	:- public(benchmark_reified/3).
	:- meta_predicate(benchmark_reified(0, *, *)).
	:- mode(benchmark_reified(+callable, -float, -callable), one).
	:- info(benchmark_reified/3, [
		comment is 'Benchmarks a goal and returns the total execution time in seconds plus its result (``success``, ``failure``, or ``error(Error))``. Uses CPU clock.',
		argnames is ['Goal', 'Time', 'Result']
	]).

	:- public(benchmark/3).
	:- meta_predicate(benchmark(0, *, *)).
	:- mode(benchmark(@callable, +positive_integer, -float), one).
	:- info(benchmark/3, [
		comment is 'Benchmarks a goal by repeating it the specified number of times and returning the total execution time in seconds. Uses CPU clock. Goals that may throw an exception should be wrapped by the ``catch/3`` control construct.',
		argnames is ['Goal', 'Repetitions', 'Time']
	]).

	:- public(benchmark/4).
	:- meta_predicate(benchmark(0, *, *, *)).
	:- mode(benchmark(@callable, +positive_integer, +atom, -float), one).
	:- info(benchmark/4, [
		comment is 'Benchmarks a goal by repeating it the specified number of times and returning the total execution time in seconds using the given clock (``cpu`` or ``wall``). Goals that may throw an exception should be wrapped by the ``catch/3`` control construct.',
		argnames is ['Goal', 'Repetitions', 'Clock', 'Time']
	]).

	:- public(variant/2).
	:- mode(variant(@term, @term), zero_or_one).
	:- info(variant/2, [
		comment is 'True when the two arguments are a variant of each other. I.e. if is possible to rename the term variables to make them identical. Useful for checking expected test results that contain variables.',
		argnames is ['Term1', 'Term2']
	]).

	:- public(approximately_equal/2).
	:- mode(approximately_equal(+number, +number), zero_or_one).
	:- info(approximately_equal/2, [
		comment is 'Compares two numbers for approximate equality given the ``epsilon`` arithmetic constant value using the de facto standard formula ``abs(Number1 - Number2) =< max(abs(Number1), abs(Number2)) * epsilon``. Type-checked.',
		argnames is ['Number1', 'Number2']
	]).

	:- public(approximately_equal/3).
	:- mode(approximately_equal(+number, +number, +number), zero_or_one).
	:- info(approximately_equal/3, [
		comment is 'Compares two numbers for approximate equality given a user-defined epsilon value using the de facto standard formula ``abs(Number1 - Number2) =< max(abs(Number1), abs(Number2)) * Epsilon``. Type-checked.',
		argnames is ['Number1', 'Number2', 'Epsilon'],
		remarks is [
			'Epsilon range' - 'Epsilon should be the ``epsilon`` arithmetic constant value or a small multiple of it. Only use a larger value if a greater error is expected.',
			'Comparison with essential equality' - 'For the same epsilon value, approximate equality is weaker requirement than essential equality.'
		]
	]).

	:- public(essentially_equal/3).
	:- mode(essentially_equal(+number, +number, +number), zero_or_one).
	:- info(essentially_equal/3, [
		comment is 'Compares two numbers for essential equality given an epsilon value using the de facto standard formula ``abs(Number1 - Number2) =< min(abs(Number1), abs(Number2)) * Epsilon``. Type-checked.',
		argnames is ['Number1', 'Number2', 'Epsilon'],
		remarks is [
			'Comparison with approximate equality' - 'For the same epsilon value, essential equality is a stronger requirement than approximate equality.'
		]
	]).

	:- public(tolerance_equal/4).
	:- mode(tolerance_equal(+number, +number, +number, +number), zero_or_one).
	:- info(tolerance_equal/4, [
		comment is 'Compares two numbers for close equality given relative and absolute tolerances using the de facto standard formula ``abs(Number1 - Number2) =< max(RelativeTolerance * max(abs(Number1), abs(Number2)), AbsoluteTolerance)``. Type-checked.',
		argnames is ['Number1', 'Number2', 'RelativeTolerance', 'AbsoluteTolerance']
	]).

	:- public(op(700, xfx, =~=)).
	:- public((=~=)/2).
	:- mode('=~='(+number, +number), zero_or_one).
	:- mode('=~='(+list(number), +list(number)), zero_or_one).
	:- info((=~=)/2, [
		comment is 'Compares two numbers (or lists of numbers) for approximate equality using ``100*epsilon`` for the absolute error and, if that fails, ``99.999%`` accuracy for the relative error. But these precision values may not be adequate for all cases. Type-checked.',
		argnames is ['Number1', 'Number2']
	]).

	:- public(epsilon/1).
	:- mode(epsilon(-float), one).
	:- info(epsilon/1, [
		comment is 'Returns the value of epsilon used in the definition of the ``(=~=)/2`` predicate.',
		argnames is ['Epsilon']
	]).

	:- protected(run_tests/0).
	:- mode(run_tests, one).
	:- info(run_tests/0, [
		comment is 'Runs all defined unit tests.'
	]).

	:- protected(run_tests/1).
	:- mode(run_tests(+atom), one).
	:- info(run_tests/1, [
		comment is 'Runs all the tests defined in the given file.',
		argnames is ['File']
	]).

	:- protected(run_test_set/0).
	:- mode(run_test_set, one).
	:- info(run_test_set/0, [
		comment is 'Runs a test set as part of running two or more test sets as a unified set.'
	]).

	:- protected(run_quick_check_tests/5).
	:- mode(run_quick_check_tests(@callable, +list, --nonvar, --number, --list(pair)), one_or_error).
	:- info(run_quick_check_tests/5, [
		comment is 'Runs a QuickCheck test using the given options. Returns the starting seed used to generate the random tests, the number of discarded tests, and the test label statistics.',
		argnames is ['Template', 'Options', 'Seed', 'Discarded', 'Labels'],
		exceptions is [
			'``Template`` is a variable' - quick_check_broken(template_error('Template'), instantiation_error),
			'``Template`` is not a callable term' - quick_check_broken(template_error('Template'), type_error(callable, 'Template')),
			'An error is raised while checking a generated test pre-condition' - quick_check_broken(pre_condition_error('Condition'), 'Error'),
			'All generated tests fail the pre-condition' - quick_check_broken(pre_condition_always_fails('Condition')),
			'An error is raised while evaluating a label goal' - quick_check_broken(label_goal_error('Label'), 'Error'),
			'A label goal fails' - quick_check_broken(label_goal_failure('Label')),
			'An error is raised while generating test arguments' - quick_check_broken(generate_test_error('Template'), 'Error'),
			'Test argument generation fails' - quick_check_broken(generate_test_failure('Template'), 'Type')
		]
	]).

	:- protected(condition/0).
	:- mode(condition, zero_or_one).
	:- info(condition/0, [
		comment is 'Verifies conditions for running the tests. Defaults to the goal ``true``.'
	]).

	:- protected(setup/0).
	:- mode(setup, zero_or_one).
	:- info(setup/0, [
		comment is 'Setup environment before running the test set. Defaults to the goal ``true``.'
	]).

	:- protected(cleanup/0).
	:- mode(cleanup, zero_or_one).
	:- info(cleanup/0, [
		comment is 'Cleanup environment after running the test set. Defaults to the goal ``true``.'
	]).

	:- protected(make/1).
	:- mode(make(?atom), zero_or_one).
	:- info(make/1, [
		comment is 'Make target for automatically running the test set when calling the ``logtalk_make/1`` built-in predicate. No default. Possible values are ``all`` and ``check``.',
		argnames is ['Target']
	]).

	:- protected(note/1).
	:- mode(note(?atom), zero_or_one).
	:- info(note/1, [
		comment is 'Note to be printed after the test results. Defaults to the empty atom.',
		argnames is ['Note']
	]).

	:- protected(file_path/2).
	:- mode(file_path(+atom, -atom), one).
	:- info(file_path/2, [
		comment is 'Returns the absolute path for a file path that is relative to the tests object path. When the file path is already an absolute path, it is expanded to resolve any remaining relative file path parts.',
		argnames is ['File', 'Path'],
		see_also is [clean_file/1, clean_directory/1]
	]).

	:- protected(file_url/2).
	:- mode(file_url(+atom, -atom), one).
	:- info(file_url/2, [
		comment is 'Returns the URL for a file path that can be either absolute or relative to the tests object path. When the file path is an absolute path, it is expanded to resolve any remaining relative file path parts.',
		argnames is ['File', 'URL']
	]).

	:- protected(suppress_text_output/0).
	:- mode(suppress_text_output, one).
	:- info(suppress_text_output/0, [
		comment is 'Suppresses text output. Useful to avoid irrelevant text output from predicates being tested to clutter the test logs.'
	]).

	:- protected(suppress_binary_output/0).
	:- mode(suppress_binary_output, one).
	:- info(suppress_binary_output/0, [
		comment is 'Suppresses binary output. Useful to avoid irrelevant binary output from predicates being tested to clutter the test logs.'
	]).

	:- protected(set_text_input/3).
	:- mode(set_text_input(+atom, +atom, +list(stream_option)), one).
	:- mode(set_text_input(+atom, +list(atom), +list(stream_option)), one).
	:- info(set_text_input/3, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given text contents, and opens it for reading referenced by the given alias and using the additional options. If no ``eof_action/1`` option is specified, its value will be the default used by the backend compiler.',
		argnames is ['Alias', 'Contents', 'Options'],
		see_also is [text_input_assertion/3, check_text_input/2, clean_text_input/0]
	]).

	:- protected(set_text_input/2).
	:- mode(set_text_input(+atom, +atom), one).
	:- mode(set_text_input(+atom, +list(atom)), one).
	:- info(set_text_input/2, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given text contents, and opens it for reading referenced by the given alias and using the default end-of-file action for the used backend compiler.',
		argnames is ['Alias', 'Contents'],
		see_also is [text_input_assertion/3, check_text_input/2, clean_text_input/0]
	]).

	:- protected(set_text_input/1).
	:- mode(set_text_input(+atom), one).
	:- mode(set_text_input(+list(atom)), one).
	:- info(set_text_input/1, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given text contents, opens it for reading using the default end-of-file action for the used backend compiler, and sets the current input stream to the file.',
		argnames is ['Contents'],
		see_also is [text_input_assertion/2, check_text_input/1, clean_text_input/0]
	]).

	:- protected(check_text_input/2).
	:- mode(check_text_input(+atom, +atom), zero_or_one).
	:- info(check_text_input/2, [
		comment is 'Checks that the temporary file (referenced by the given alias) being read have the expected text contents.',
		argnames is ['Alias', 'Contents'],
		see_also is [set_text_input/2, set_text_input/2, text_input_assertion/3, clean_text_input/0]
	]).

	:- protected(check_text_input/1).
	:- mode(check_text_input(+atom), zero_or_one).
	:- info(check_text_input/1, [
		comment is 'Checks that the temporary file being read have the expected text contents.',
		argnames is ['Contents'],
		see_also is [set_text_input/1, text_input_assertion/2, clean_text_input/0]
	]).

	:- protected(text_input_assertion/3).
	:- mode(text_input_assertion(+atom, +atom, --callable), one).
	:- info(text_input_assertion/3, [
		comment is 'Returns an assertion for checking that the temporary file (referenced by the given alias) being read have the expected text contents.',
		argnames is ['Alias', 'Contents', 'Assertion'],
		see_also is [set_text_input/3, check_text_input/2, clean_text_input/0]
	]).

	:- protected(text_input_assertion/2).
	:- mode(text_input_assertion(+atom, --callable), one).
	:- info(text_input_assertion/2, [
		comment is 'Returns an assertion for checking that the temporary file being read have the expected text contents.',
		argnames is ['Contents', 'Assertion'],
		see_also is [set_text_input/1, check_text_input/1, clean_text_input/0]
	]).

	:- protected(clean_text_input/0).
	:- mode(clean_text_input, one).
	:- info(clean_text_input/0, [
		comment is 'Cleans the temporary file used when testing text input.',
		see_also is [set_text_input/3, set_text_input/2, set_text_input/1]
	]).

	:- protected(set_binary_input/3).
	:- mode(set_binary_input(+atom, +list(byte), +list(stream_option)), one).
	:- info(set_binary_input/3, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given binary contents, and opens it for reading referenced by the given alias and using the additional options. If no ``eof_action/1`` option is specified, its value will be the default used by the backend compiler.',
		argnames is ['Alias', 'Bytes', 'Options'],
		see_also is [binary_input_assertion/3, check_binary_input/2, clean_binary_input/0]
	]).

	:- protected(set_binary_input/2).
	:- mode(set_binary_input(+atom, +list(byte)), one).
	:- info(set_binary_input/2, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given binary contents, and opens it for reading referenced by the given alias and using the default end-of-file action for the used backend compiler.',
		argnames is ['Alias', 'Bytes'],
		see_also is [binary_input_assertion/3, check_binary_input/2, clean_binary_input/0]
	]).

	:- protected(set_binary_input/1).
	:- mode(set_binary_input(+list(byte)), one).
	:- info(set_binary_input/1, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given binary contents, and opens it for reading using the default end-of-file action for the used backend compiler, and sets the current input stream to the file.',
		argnames is ['Bytes'],
		see_also is [binary_input_assertion/2, check_binary_input/1, clean_binary_input/0]
	]).

	:- protected(check_binary_input/2).
	:- mode(check_binary_input(+atom, +list(byte)), zero_or_one).
	:- info(check_binary_input/2, [
		comment is 'Checks that the temporary file (referenced by the given alias) being read have the expected binary contents.',
		argnames is ['Alias', 'Bytes'],
		see_also is [set_binary_input/3, set_binary_input/2, binary_input_assertion/3, clean_binary_input/0]
	]).

	:- protected(check_binary_input/1).
	:- mode(check_binary_input(+list(byte)), zero_or_one).
	:- info(check_binary_input/1, [
		comment is 'Checks that the temporary file being read have the expected binary contents.',
		argnames is ['Bytes'],
		see_also is [binary_input_assertion/2, set_binary_input/1, clean_binary_input/0]
	]).

	:- protected(binary_input_assertion/3).
	:- mode(binary_input_assertion(+atom, +list(byte), --callable), one).
	:- info(binary_input_assertion/3, [
		comment is 'Returns an assertion for checking that the temporary file (referenced by the given alias) being read have the expected binary contents.',
		argnames is ['Alias', 'Bytes', 'Assertion'],
		see_also is [check_binary_input/2, set_binary_input/3, set_binary_input/2, clean_binary_input/0]
	]).

	:- protected(binary_input_assertion/2).
	:- mode(binary_input_assertion(+list(byte), --callable), one).
	:- info(binary_input_assertion/2, [
		comment is 'Returns an assertion for checking that the temporary file being read have the expected binary contents.',
		argnames is ['Bytes', 'Assertion'],
		see_also is [check_binary_input/1, set_binary_input/1, clean_binary_input/0]
	]).

	:- protected(clean_binary_input/0).
	:- mode(clean_binary_input, one).
	:- info(clean_binary_input/0, [
		comment is 'Cleans the temporary file used when testing binary input.',
		see_also is [set_binary_input/3, set_binary_input/2, set_binary_input/1]
	]).

	:- protected(set_text_output/3).
	:- mode(set_text_output(+atom, +atom, +list(stream_option)), one).
	:- mode(set_text_output(+atom, +list(atom), +list(stream_option)), one).
	:- info(set_text_output/3, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given text contents, and opens it for writing referenced by the given alias and using the additional options.',
		argnames is ['Alias', 'Contents', 'Options'],
		see_also is [text_output_assertion/4, check_text_output/3, clean_text_output/0]
	]).

	:- protected(set_text_output/2).
	:- mode(set_text_output(+atom, +atom), one).
	:- mode(set_text_output(+atom, +list(atom)), one).
	:- info(set_text_output/2, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given text contents, and referenced by the given alias.',
		argnames is ['Alias', 'Contents'],
		see_also is [text_output_assertion/3, check_text_output/2, clean_text_output/0]
	]).

	:- protected(set_text_output/1).
	:- mode(set_text_output(+atom), one).
	:- mode(set_text_output(+list(atom)), one).
	:- info(set_text_output/1, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given text contents, and sets the current output stream to the file.',
		argnames is ['Contents'],
		see_also is [text_output_assertion/2, check_text_output/1, clean_text_output/0]
	]).

	:- protected(check_text_output/3).
	:- mode(check_text_output(+atom, +atom, +list(stream_option)), zero_or_one).
	:- info(check_text_output/3, [
		comment is 'Checks that the temporary file (open with the given options and alias in the same directory as the tests object) being written have the expected text contents.',
		argnames is ['Alias', 'Contents', 'Options'],
		see_also is [set_text_output/3, text_output_assertion/4, clean_text_output/0]
	]).

	:- protected(check_text_output/2).
	:- mode(check_text_output(+atom, +atom), zero_or_one).
	:- info(check_text_output/2, [
		comment is 'Checks that the temporary file (open with default options and alias in the same directory as the tests object) being written have the expected text contents.',
		argnames is ['Alias', 'Contents'],
		see_also is [set_text_output/2, text_output_assertion/3, clean_text_output/0]
	]).

	:- protected(check_text_output/1).
	:- mode(check_text_output(+atom), zero_or_one).
	:- info(check_text_output/1, [
		comment is 'Checks that the temporary file being written have the expected text contents.',
		argnames is ['Contents'],
		see_also is [set_text_output/1, text_output_assertion/2, clean_text_output/0]
	]).

	:- protected(text_output_assertion/4).
	:- mode(text_output_assertion(+atom, +atom, +list(stream_option), --callable), one).
	:- info(text_output_assertion/4, [
		comment is 'Returns an assertion for checking that the temporary file (open with the given options and alias in the same directory as the tests object) being written have the expected text contents.',
		argnames is ['Alias', 'Contents', 'Options', 'Assertion'],
		see_also is [set_text_output/3, check_text_output/3, clean_text_output/0]
	]).

	:- protected(text_output_assertion/3).
	:- mode(text_output_assertion(+atom, +atom, --callable), one).
	:- info(text_output_assertion/3, [
		comment is 'Returns an assertion for checking that the temporary file (open with default options and alias in the same directory as the tests object) being written have the expected text contents.',
		argnames is ['Alias', 'Contents', 'Assertion'],
		see_also is [set_text_output/2, check_text_output/2, clean_text_output/0]
	]).

	:- protected(text_output_assertion/2).
	:- mode(text_output_assertion(+atom, --callable), one).
	:- info(text_output_assertion/2, [
		comment is 'Returns an assertion for checking that the temporary file (open with default options in the same directory as the tests object) being written have the expected text contents.',
		argnames is ['Contents', 'Assertion'],
		see_also is [set_text_output/1, check_text_output/1, clean_text_output/0]
	]).

	:- protected(text_output_contents/3).
	:- mode(text_output_contents(+atom, -list(character), +list(stream_option)), one).
	:- info(text_output_contents/3, [
		comment is 'Returns the contents of the temporary file (open with the given options and alias in the same directory as the tests object) being written.',
		argnames is ['Alias', 'Contents', 'Options']
	]).

	:- protected(text_output_contents/2).
	:- mode(text_output_contents(+atom, -list(character)), one).
	:- info(text_output_contents/2, [
		comment is 'Returns the contents of the temporary file (open with default options and alias in the same directory as the tests object) being written.',
		argnames is ['Alias', 'Contents']
	]).

	:- protected(text_output_contents/1).
	:- mode(text_output_contents(-list(character)), one).
	:- info(text_output_contents/1, [
		comment is 'Returns the contents of the temporary file (open with default options in the same directory as the tests object) being written.',
		argnames is ['Contents']
	]).

	:- protected(clean_text_output/0).
	:- mode(clean_text_output, one).
	:- info(clean_text_output/0, [
		comment is 'Cleans the temporary file used when testing text output.',
		see_also is [set_text_output/3, set_text_output/2, set_text_output/1]
	]).

	:- protected(set_binary_output/3).
	:- mode(set_binary_output(+atom, +list(byte), +list(stream_option)), one).
	:- info(set_binary_output/3, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given binary contents, and opens it for writing referenced by the given alias and using the additional options.',
		argnames is ['Alias', 'Contents', 'Options'],
		see_also is [binary_output_assertion/3, check_binary_output/2, clean_binary_output/0]
	]).

	:- protected(set_binary_output/2).
	:- mode(set_binary_output(+atom, +list(byte)), one).
	:- info(set_binary_output/2, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given binary contents, and opens it for writing referenced with the given alias.',
		argnames is ['Alias', 'Bytes'],
		see_also is [binary_output_assertion/3, check_binary_output/2, clean_binary_output/0]
	]).

	:- protected(set_binary_output/1).
	:- mode(set_binary_output(+list(byte)), one).
	:- info(set_binary_output/1, [
		comment is 'Creates a temporary file, in the same directory as the tests object, with the given binary contents, and sets the current output stream to the file.',
		argnames is ['Bytes'],
		see_also is [binary_output_assertion/2, check_binary_output/1, clean_binary_output/0]
	]).

	:- protected(check_binary_output/2).
	:- mode(check_binary_output(+atom, +list(byte)), zero_or_one).
	:- info(check_binary_output/2, [
		comment is 'Checks that the temporary file (referenced by the given alias) have the expected binary contents.',
		argnames is ['Alias', 'Bytes'],
		see_also is [set_binary_output/3, set_binary_output/2, binary_output_assertion/3, clean_binary_output/0]
	]).

	:- protected(check_binary_output/1).
	:- mode(check_binary_output(+list(byte)), zero_or_one).
	:- info(check_binary_output/1, [
		comment is 'Checks that the temporary file (open in the same directory as the tests object) have the expected binary contents.',
		argnames is ['Bytes'],
		see_also is [set_binary_output/1, binary_output_assertion/2, clean_binary_output/0]
	]).

	:- protected(binary_output_assertion/3).
	:- mode(binary_output_assertion(+atom, +list(byte), --callable), one).
	:- info(binary_output_assertion/3, [
		comment is 'Returns an assertion for checking that the temporary file (referenced by the given alias) have the expected binary contents.',
		argnames is ['Alias', 'Bytes', 'Assertion'],
		see_also is [set_binary_output/2, check_binary_output/2, clean_binary_output/0]
	]).

	:- protected(binary_output_assertion/2).
	:- mode(binary_output_assertion(+list(byte), --callable), one).
	:- info(binary_output_assertion/2, [
		comment is 'Returns an assertion for checking that the temporary file (open in the same directory as the tests object) have the expected binary contents.',
		argnames is ['Bytes', 'Assertion'],
		see_also is [set_binary_output/1, check_binary_output/1, clean_binary_output/0]
	]).

	:- protected(binary_output_contents/2).
	:- mode(binary_output_contents(+atom, -list(byte)), one).
	:- info(binary_output_contents/2, [
		comment is 'Returns the binary contents of the temporary file (referenced by the given alias) being written.',
		argnames is ['Alias', 'Bytes']
	]).

	:- protected(binary_output_contents/1).
	:- mode(binary_output_contents(-list(byte)), one).
	:- info(binary_output_contents/1, [
		comment is 'Returns the binary contents of the temporary file being written.',
		argnames is ['Bytes']
	]).

	:- protected(clean_binary_output/0).
	:- mode(clean_binary_output, one).
	:- info(clean_binary_output/0, [
		comment is 'Cleans the temporary file used when testing binary output.',
		see_also is [set_binary_output/3, set_binary_output/2, set_binary_output/1]
	]).

	:- protected(create_text_file/3).
	:- mode(create_text_file(+atom, +atom, +list(stream_option)), one).
	:- mode(create_text_file(+atom, +list(atom), +list(stream_option)), one).
	:- info(create_text_file/3, [
		comment is 'Creates a text file with the given contents. The file is open for writing using the given options. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Contents', 'Options']
	]).

	:- protected(create_text_file/2).
	:- mode(create_text_file(+atom, +atom), one).
	:- mode(create_text_file(+atom, +list(atom)), one).
	:- info(create_text_file/2, [
		comment is 'Creates a text file with the given contents. The file is open for writing using default options. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Contents']
	]).

	:- protected(create_binary_file/2).
	:- mode(create_binary_file(+atom, +list(byte)), one).
	:- info(create_binary_file/2, [
		comment is 'Creates a binary file with the given contents. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Bytes']
	]).

	:- protected(check_text_file/3).
	:- mode(check_text_file(+atom, +atom, +list(stream_option)), zero_or_one).
	:- info(check_text_file/3, [
		comment is 'Checks that the contents of a text file match the expected contents. The file is open for reading using the given options. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Contents', 'Options'],
		see_also is [text_file_assertion/4]
	]).

	:- protected(check_text_file/2).
	:- mode(check_text_file(+atom, +atom), zero_or_one).
	:- info(check_text_file/2, [
		comment is 'Checks that the contents of a text file (open for reading using default options) match the expected contents. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Contents'],
		see_also is [text_file_assertion/3]
	]).

	:- protected(text_file_assertion/4).
	:- mode(text_file_assertion(+atom, +atom, +list(stream_option), --callable), one).
	:- info(text_file_assertion/4, [
		comment is 'Returns an assertion for checking that the given file have the expected text contents. The file is open for reading using the given options. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Contents', 'Options', 'Assertion'],
		see_also is [check_text_file/3]
	]).

	:- protected(text_file_assertion/3).
	:- mode(text_file_assertion(+atom, +atom, --callable), one).
	:- info(text_file_assertion/3, [
		comment is 'Returns an assertion for checking that the given file have the expected text contents. The file is open for reading using default options. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Contents', 'Assertion'],
		see_also is [check_text_file/2]
	]).

	:- protected(check_binary_file/2).
	:- mode(check_binary_file(+atom, +list(byte)), zero_or_one).
	:- info(check_binary_file/2, [
		comment is 'Checks the contents of a binary file match the expected contents. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Bytes'],
		see_also is [binary_file_assertion/3]
	]).

	:- protected(binary_file_assertion/3).
	:- mode(binary_file_assertion(+atom, +list(byte), --callable), one).
	:- info(binary_file_assertion/3, [
		comment is 'Returns an assertion for checking that the given file have the expected binary contents. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File', 'Bytes', 'Assertion'],
		see_also is [check_binary_file/2]
	]).

	:- protected(clean_file/1).
	:- mode(clean_file(+atom), one).
	:- info(clean_file/1, [
		comment is 'Closes any existing stream associated with the file and deletes the file if it exists. Relative file paths are interpreted as relative to the tests object path.',
		argnames is ['File'],
		see_also is [clean_directory/1, file_path/2]
	]).

	:- protected(clean_directory/1).
	:- mode(clean_directory(+atom), one).
	:- info(clean_directory/1, [
		comment is 'Deletes a directory if it exists. Relative directory paths are interpreted as relative to the tests object path.',
		argnames is ['Directory'],
		see_also is [clean_file/1, file_path/2]
	]).

	:- protected(closed_input_stream/2).
	:- mode(closed_input_stream(-stream, +list(stream_option)), one).
	:- info(closed_input_stream/2, [
		comment is 'Opens a temporary file in the same directory as the tests object with the given options for reading, closes it, and returns its stream handle.',
		argnames is ['Stream', 'Options']
	]).

	:- protected(closed_output_stream/2).
	:- mode(closed_output_stream(-stream, +list(stream_option)), zero_or_one).
	:- info(closed_output_stream/2, [
		comment is 'Opens a temporary file in the same directory as the tests object with the given options for writing, closes it, and returns its stream handle.',
		argnames is ['Stream', 'Options']
	]).

	:- protected(stream_position/1).
	:- mode(stream_position(-stream_position), one).
	:- info(stream_position/1, [
		comment is 'Returns a syntactically valid stream position by opening a temporary file in the same directory as the tests object.',
		argnames is ['Position']
	]).

	:- protected(test/2).
	:- mode(test(?callable, ?compound), zero_or_more).
	:- info(test/2, [
		comment is 'Table of defined tests.',
		argnames is ['Identifier', 'Test']
	]).

	:- private(running_test_sets_/0).
	:- dynamic(running_test_sets_/0).
	:- mode(running_test_sets_, zero_or_one).
	:- info(running_test_sets_/0, [
		comment is 'Internal flag used when running two or more test sets as a unified set.'
	]).

	:- private(test/3).
	:- mode(test(?callable, ?list(variable), ?nonvar), zero_or_more).
	:- info(test/3, [
		comment is 'Compiled unit tests. The list of variables is used to ensure variable sharing between a test with its test options.',
		argnames is ['Identifier', 'Variables', 'Outcome']
	]).

	:- private(test_time_/3).
	:- dynamic(test_time_/3).
	:- mode(test_time_(?callable, ?object, ?float), zero_or_more).
	:- info(test_time_/3, [
		comment is 'Test identifiers, objects, and wall times for the current test run.',
		argnames is ['Test', 'Object', 'WallTime']
	]).

	:- private(auxiliary_predicate_counter_/1).
	:- dynamic(auxiliary_predicate_counter_/1).
	:- mode(auxiliary_predicate_counter_(?integer), one_or_more).
	:- info(auxiliary_predicate_counter_/1, [
		comment is 'Counter for generating unique auxiliary predicate names.',
		argnames is ['Counter']
	]).

	:- private(test_/2).
	:- dynamic(test_/2).
	:- mode(test_(?callable, ?compound), zero_or_more).
	:- info(test_/2, [
		comment is 'Table of compiled tests.',
		argnames is ['Identifier', 'Test']
	]).

	:- private(selected_test_/1).
	:- dynamic(selected_test_/1).
	:- mode(selected_test_(?callable), zero_or_more).
	:- info(selected_test_/1, [
		comment is 'Table of selected tests for execution.',
		argnames is ['Identifier']
	]).

	:- private(linter_warning_sequence_/1).
	:- dynamic(linter_warning_sequence_/1).
	:- mode(linter_warning_sequence_(?integer), zero_or_one).
	:- info(linter_warning_sequence_/1, [
		comment is 'Counter for cached test-compilation linter warnings.',
		argnames is ['Sequence']
	]).

	:- private(recorded_linter_warning_/7).
	:- dynamic(recorded_linter_warning_/7).
	:- mode(recorded_linter_warning_(?integer, ?atom, ?atom, ?compound, ?atom, ?compound, ?list(compound)), zero_or_more).
	:- info(recorded_linter_warning_/7, [
		comment is 'Cache of test-compilation linter warnings.',
		argnames is ['Sequence', 'RuleId', 'Message', 'Context', 'File', 'Lines', 'Properties']
	]).

	:- private(skipped_/1).
	:- dynamic(skipped_/1).
	:- mode(skipped_(?integer), zero_or_one).
	:- info(skipped_/1, [
		comment is 'Counter for skipped tests.',
		argnames is ['Counter']
	]).

	:- private(passed_/3).
	:- dynamic(passed_/3).
	:- mode(passed_(?integer, -float, -float), zero_or_one).
	:- info(passed_/3, [
		comment is 'Counter and total time for passed tests.',
		argnames is ['Counter', 'CPUTime', 'WallTime']
	]).

	:- private(failed_/3).
	:- dynamic(failed_/3).
	:- mode(failed_(?integer, -float, -float), zero_or_one).
	:- info(failed_/3, [
		comment is 'Counter and total time for failed tests.',
		argnames is ['Counter', 'CPUTime', 'WallTime']
	]).

	:- private(flaky_/1).
	:- dynamic(flaky_/1).
	:- mode(flaky_(?integer), zero_or_one).
	:- info(flaky_/1, [
		comment is 'Counter for failed tests that are marked as flaky.',
		argnames is ['Counter']
	]).

	:- private(fired_/3).
	:- dynamic(fired_/3).
	:- mode(fired_(?entity_identifier, ?predicate_indicator, ?integer), zero_or_more).
	:- info(fired_/3, [
		comment is 'Fired clauses when running the unit tests.',
		argnames is ['Entity', 'Predicate', 'Clause']
	]).

	:- private(covered_/4).
	:- dynamic(covered_/4).
	:- mode(covered_(?entity_identifier, ?callable, ?integer, ?integer), zero_or_more).
	:- info(covered_/4, [
		comment is 'Auxiliary predicate for collecting statistics on clause coverage.',
		argnames is ['Entity', 'Predicate', 'Covered', 'Total']
	]).

	% we use the structured printing mechanism in order to allow unit tests
	% results to be intercepted for alternative reporting by e.g. GUI IDEs
	:- uses(logtalk, [
		expand_library_path/2, file_type_extension/2, print_message/3, print_message_tokens/3
	]).

	% library support for quick check
	:- uses(type, [
		check/2, check/3, valid/2, arbitrary/2, shrink/3, edge_case/2, get_seed/1, set_seed/1
	]).

	% library support for reporting test execution time and suppressing test output
	:- uses(os, [
		absolute_file_name/2, change_directory/1, working_directory/1, cpu_time/1, wall_time/1,
		null_device_path/1, decompose_file_name/3, decompose_file_name/4, internal_os_path/2
	]).

	% library list predicates
	:- uses(list, [
		append/3, last/2, length/2, member/2, memberchk/2, nth1/3, select/3
	]).

	:- uses(numberlist, [
		average/2, median/2, sum/2
	]).

	% for QuickCheck support
	:- uses(fast_random, [
		maybe/0
	]).

	% for converting test identifiers into auxiliary predicate names
	:- uses(user, [
		atomic_list_concat/2, atomic_list_concat/3
	]).

	:- uses(term_io, [
		with_output_to/2
	]).

	:- if(current_logtalk_flag(prolog_dialect, gnu)).
		% workaround gplc limitation when dealing with multifile predicates
		% that are called from a file but not defined in that file
		:- multifile(type::type/1).
		:- multifile(type::check/2).
	:- endif.

	:- multifile(logtalk::message_hook/4).
	:- dynamic(logtalk::message_hook/4).

	logtalk::message_hook(Message, warning, lgtunit, Tokens) :-
		compilation_linter_warning(Message, RuleId, File, Lines, Context, Properties),
		catch(handle_linter_warning(RuleId, Message, Tokens, File, Lines, Context, Properties), _, true),
		fail.

	% by default, run the unit tests
	condition.

	% by default, no test setup is needed
	setup.

	% by default, no test cleanup is needed
	cleanup.

	% by default, no note to be printed after test results
	note('').

	diagnostics_tool(lgtunit, lgtunit, Version, 'https://logtalk.org/', [
		guid('c9e4184c-1b68-47c1-8a84-c6a1de16896f'),
		automation_id(target),
		include_invocations(true),
		include_git_metadata(true),
		include_version_control_provenance(true),
		count_key(totalWarnings),
		fingerprint_algorithm(canonical_warning_v1)
	]) :-
		this(This),
		object_property(This, info(Info)),
		memberchk(version(Major:Minor:Patch), Info),
		atomic_list_concat([Major, Minor, Patch], '.', Version).

	diagnostic_target(all).
	diagnostic_target(entity(_)).
	diagnostic_target(file(_)).
	diagnostic_target(directory(_)).
	diagnostic_target(rdirectory(_)).
	diagnostic_target(library(_)).
	diagnostic_target(rlibrary(_)).
	diagnostic_target(tests(_)).

	diagnostic_rule(no_code_coverage_for_protocols, 'Code coverage requested for protocol.', 'A cover/1 declaration requests code coverage for a protocol, which lgtunit does not support.', warning, []).
	diagnostic_rule(unknown_entity_declared_covered, 'Unknown entity declared covered.', 'A cover/1 declaration references an unknown entity.', warning, []).
	diagnostic_rule(assertion_uses_unification, 'Assertion uses unification.', 'A test assertion uses unification and may be weaker than intended.', warning, []).
	diagnostic_rule(assertion_is_always_true, 'Assertion always true.', 'A compile-time evaluable test assertion will always succeed.', warning, []).
	diagnostic_rule(assertion_is_always_false, 'Assertion always false.', 'A compile-time evaluable test assertion will always fail.', warning, []).
	diagnostic_rule(assertion_is_always_error, 'Assertion always error.', 'A compile-time evaluable test assertion will always throw an error.', warning, []).
	diagnostic_rule(non_instantiated_test_option, 'Non-instantiated test option.', 'A test declaration contains a variable option.', warning, []).
	diagnostic_rule(invalid_test_option, 'Invalid test option.', 'A test declaration contains an unsupported option.', warning, []).

	default_option(explanations(false)).

	valid_option(explanations(Boolean)) :-
		valid(boolean, Boolean).

	validate_diagnostics_options(UserOptions, Options) :-
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options).

	diagnostic(Target, Diagnostic, UserOptions) :-
		validate_diagnostics_options(UserOptions, Options),
		target_diagnostic(Target, Diagnostic0),
		diagnostics_options_properties(Diagnostic0, Diagnostic, Options).

	diagnostic(Target, Diagnostic) :-
		diagnostic(Target, Diagnostic, []).

	diagnostics(Target, Diagnostics, UserOptions) :-
		validate_diagnostics_options(UserOptions, Options),
		findall(Diagnostic, (target_diagnostic(Target, Diagnostic0), diagnostics_options_properties(Diagnostic0, Diagnostic, Options)), Diagnostics).

	diagnostics(Target, Diagnostics) :-
		diagnostics(Target, Diagnostics, []).

	diagnostics_summary(Target, diagnostics_summary(Target, TotalContexts, TotalDiagnostics, Breakdown, ContextSummaries), UserOptions) :-
		diagnostics(Target, Diagnostics, UserOptions),
		length(Diagnostics, TotalDiagnostics),
		^^diagnostics_breakdown(Diagnostics, Breakdown),
		^^context_summaries(Diagnostics, ContextSummaries),
		length(ContextSummaries, TotalContexts).

	diagnostics_summary(Target, Summary) :-
		diagnostics_summary(Target, Summary, []).

	diagnostics_preflight(_Target, [], UserOptions) :-
		validate_diagnostics_options(UserOptions, _Options).

	diagnostics_preflight(Target, Issues) :-
		diagnostics_preflight(Target, Issues, []).

	target_diagnostic(Target, diagnostic(RuleId, warning, not_applicable, Message, Context, File, Lines, Properties)) :-
		target_warning(Target, RuleId, Message, Context, File, Lines, Properties).

	diagnostics_options_properties(diagnostic(RuleId, Severity, Confidence, Message, Context, File, Lines, Properties0), diagnostic(RuleId, Severity, Confidence, Message, Context, File, Lines, Properties), Options) :-
		diagnostic_properties(Properties0, Properties, Options).

	diagnostic_properties(Properties0, Properties, Options) :-
		( 	^^option(explanations(true), Options),
			\+ member(explanation(_), Properties0),
			memberchk(raw_term(RawTerm), Properties0),
			explanation_text(RawTerm, ExplanationText) ->
			Properties = [explanation(ExplanationText)| Properties0]
		; 	Properties = Properties0
		).

	target_warning(Target, RuleId, Message, Context, File, Lines, Properties) :-
		recorded_linter_warning_(_Sequence, RuleId, Message, Context, File, Lines, Properties),
		target_matches(Target, Context, File).

	target_matches(all, _Context, _File).
	target_matches(entity(Entity), context(Kind, Entity), _File) :-
		Kind \== file.
	target_matches(file(TargetFile), _Context, File) :-
		locate_target_file(TargetFile, FilePath),
		diagnostic_file_path(File, FilePath).
	target_matches(directory(Directory0), _Context, File) :-
		normalize_directory_path(Directory0, Directory),
		diagnostic_file_directory(File, Directory).
	target_matches(rdirectory(Directory0), _Context, File) :-
		normalize_directory_path(Directory0, Directory),
		diagnostic_file_directory(File, FileDirectory),
		sub_atom(FileDirectory, 0, _, _, Directory).
	target_matches(library(Library), _Context, File) :-
		expand_library_path(Library, Directory),
		diagnostic_file_directory(File, Directory).
	target_matches(rlibrary(Library), _Context, File) :-
		expand_library_path(Library, TopPath),
		diagnostic_file_directory(File, Directory),
		once((	Directory == TopPath
		;	sub_library(TopPath, _SubLibrary, Directory)
		)).
	target_matches(tests(Object), context(object, Object), _File).

	locate_target_file(LibraryNotation, Path) :-
		compound(LibraryNotation),
		!,
		LibraryNotation =.. [Library, Name],
		expand_library_path(Library, LibraryPath),
		atom_concat(LibraryPath, Name, Source),
		locate_target_file(Source, Path).
	locate_target_file(Source, Path) :-
		add_extension(Source, Basename),
		captured_file(Path, Basename),
		\+ (
			captured_file(OtherPath, Basename),
			Path \== OtherPath
		),
		!.
	locate_target_file(Source, Path) :-
		add_extension(Source, SourceWithExtension),
		captured_file(Path, Basename),
		diagnostic_file_directory(Path, Directory),
		atom_concat(Directory, Basename, SourceWithExtension),
		!.

	captured_file(Path, Basename) :-
		recorded_linter_warning_(_Sequence, _RuleId, _Message, _Context, File, _Lines, _Properties),
		diagnostic_file_path(File, Path),
		decompose_file_name(Path, _Directory, Basename).

	diagnostic_file_path(File0, File) :-
		File0 \== '',
		internal_os_path(File1, File0),
		absolute_file_name(File1, File).

	diagnostic_file_directory(File0, Directory) :-
		diagnostic_file_path(File0, File),
		decompose_file_name(File, Directory, _).

	add_extension(Source, SourceWithExtension) :-
		atom(Source),
		decompose_file_name(Source, _, _, SourceExtension),
		(	file_type_extension(source, SourceExtension) ->
			SourceWithExtension = Source
		;	file_type_extension(source, Extension),
			atom_concat(Source, Extension, SourceWithExtension)
		).

	sub_library(TopPath, Library, LibraryPath) :-
		logtalk_library_path(Library, _),
		expand_library_path(Library, LibraryPath),
		atom_concat(TopPath, _RelativePath, LibraryPath).

	normalize_directory_path(Directory0, Directory) :-
		internal_os_path(Directory1, Directory0),
		absolute_file_name(Directory1, Directory2),
		(	sub_atom(Directory2, _, _, 0, '/') ->
			Directory = Directory2
		;	atom_concat(Directory2, '/', Directory)
		).

	compilation_linter_warning(no_code_coverage_for_protocols(This, File, Lines, Type, Entity), no_code_coverage_for_protocols, File, Lines, context(Type, Entity), [covered_entity(This)]).
	compilation_linter_warning(unknown_entity_declared_covered(This, File, Lines, Type, Entity, VariableNames), unknown_entity_declared_covered, File, Lines, context(Type, Entity), [covered_entity(This), variable_names(VariableNames)]).
	compilation_linter_warning(assertion_uses_unification(Test, Assertion, File, Lines, Type, Entity, VariableNames), assertion_uses_unification, File, Lines, context(Type, Entity), [test(Test), assertion(Assertion), variable_names(VariableNames)]).
	compilation_linter_warning(assertion_is_always_true(Test, Assertion, File, Lines, Type, Entity, VariableNames), assertion_is_always_true, File, Lines, context(Type, Entity), [test(Test), assertion(Assertion), variable_names(VariableNames)]).
	compilation_linter_warning(assertion_is_always_false(Test, Assertion, File, Lines, Type, Entity, VariableNames), assertion_is_always_false, File, Lines, context(Type, Entity), [test(Test), assertion(Assertion), variable_names(VariableNames)]).
	compilation_linter_warning(assertion_is_always_error(Test, Assertion, File, Lines, Type, Entity, VariableNames), assertion_is_always_error, File, Lines, context(Type, Entity), [test(Test), assertion(Assertion), variable_names(VariableNames)]).
	compilation_linter_warning(non_instantiated_test_option(Test, File, Lines, Type, Entity), non_instantiated_test_option, File, Lines, context(Type, Entity), [test(Test)]).
	compilation_linter_warning(invalid_test_option(Test, Option, File, Lines, Type, Entity), invalid_test_option, File, Lines, context(Type, Entity), [test(Test), option(Option)]).

	handle_linter_warning(RuleId, Message, Tokens, File, Lines, Context, Properties) :-
		next_linter_warning_sequence(Sequence),
		warning_text(Tokens, WarningText),
		ground_term_copy(Context, GroundContext),
		ground_term_copy([raw_term(Message)| Properties], GroundProperties),
		assertz(recorded_linter_warning_(Sequence, RuleId, WarningText, GroundContext, File, Lines, GroundProperties)).

	next_linter_warning_sequence(Sequence) :-
		(	retract(linter_warning_sequence_(Current)) ->
			true
		;	Current = 0
		),
		Sequence is Current + 1,
		assertz(linter_warning_sequence_(Sequence)).

	clear_linter_warnings(File) :-
		retractall(recorded_linter_warning_(_, _, _, _, File, _, _)).

	warning_text(Tokens, Text) :-
		with_output_to(atom(Text), print_tokens(Tokens)).

	explanation_text(Message, ExplanationText) :-
		phrase(^^explain(Message), Explanation),
		warning_text(Explanation, ExplanationText).

	print_tokens(Tokens) :-
		current_output(Stream),
		logtalk::print_message_tokens(Stream, '', Tokens).

	ground_term_copy(Term, GroundTerm) :-
		copy_term(Term, GroundTerm),
		numbervars(GroundTerm, 0, _).

	run(File, Mode) :-
		open(File, Mode, Stream, [alias(lgtunit_redirected_output)]),
		logtalk::assertz((
			message_hook(_, Kind, lgtunit, Tokens) :-
				message_prefix_stream(Kind, lgtunit, Prefix, _),
				print_message_tokens(lgtunit_redirected_output, Prefix, Tokens)
		)),
		run,
		logtalk::retractall(message_hook(_, _, lgtunit, _)),
		close(Stream).

	run :-
		% save the current output stream and working directory
		current_output(Output),
		working_directory(Directory),
		retractall(running_test_sets_),
		reset_test_stats,
		reset_test_counters,
		reset_coverage_results,
		write_tests_header,
		write_tests_object,
		(	run_condition ->
			(	run_setup ->
				::run_tests,
				run_cleanup,
				write_tests_results,
				write_coverage_results
			;	tests_skipped
			)
		;	tests_skipped
		),
		write_tests_footer,
		% restore the current output stream and working directory
		change_directory(Directory),
		set_output(Output).

	run_test_sets(TestSets) :-
		context(Context),
		check(list(object), TestSets, Context),
		run_test_sets_checked(TestSets).

	run_test_sets_checked([TestSet1, TestSet2| TestSets]) :-
		!,
		retractall(running_test_sets_),
		assertz(running_test_sets_),
		reset_test_stats,
		reset_coverage_results,
		write_tests_header,
		run_test_sets_([TestSet1, TestSet2| TestSets]),
		write_coverage_results([TestSet1, TestSet2| TestSets]),
		write_tests_footer,
		retractall(running_test_sets_).
	run_test_sets_checked([TestSet]) :-
		[TestSet::run].
	run_test_sets_checked([]).

	run_test_sets_([]).
	run_test_sets_([TestSet| TestSets]) :-
		context(Context),
		check(object, TestSet, Context),
		TestSet::run_test_set,
		run_test_sets_(TestSets).

	run_test_set :-
		% save the current output stream and working directory
		current_output(Output),
		working_directory(Directory),
		reset_test_counters,
		write_tests_object,
		(	run_condition ->
			(	run_setup ->
				::run_tests,
				run_cleanup,
				write_tests_results
			;	tests_skipped
			)
		;	tests_skipped
		),
		% restore the current output stream and working directory
		change_directory(Directory),
		set_output(Output).

	run(Test) :-
		Test \= [_| _],
		!,
		run([Test]).
	run(Tests) :-
		\+ valid(list, Tests),
		print_message(error, lgtunit, partial_list_of_tests(Tests)),
		!,
		fail.
	run(Tests) :-
		% fail if any test identifier is not valid
		forall(
			member(Test, Tests),
			valid_test_identifier(Test)
		),
		% save the current output stream and working directory
		current_output(Output),
		working_directory(Directory),
		reset_test_stats,
		reset_test_counters,
		reset_coverage_results,
		(	run_setup ->
			self(Object),
			object_property(Object, file(File)),
			forall(
				member(Test, Tests),
				(::test(Test, Spec), run_test(Spec, File))
			),
			run_cleanup,
			write_tests_results,
			write_coverage_results
		;	tests_skipped
		),
		write_test_stats,
		% restore the current output stream and working directory
		change_directory(Directory),
		set_output(Output).

	valid_test_identifier(Test) :-
		(	var(Test) ->
			print_message(error, lgtunit, non_instantiated_test_identifier),
			fail
		;	\+ callable(Test) ->
			print_message(error, lgtunit, non_callable_test_identifier(Test)),
			fail
		;	\+ ground(Test) ->
			print_message(error, lgtunit, non_ground_test_identifier(Test)),
			fail
		;	\+ ::test(Test, _) ->
			print_message(error, lgtunit, unknown_test(Test)),
			fail
		;	true
		).

	run_test(Spec, File) :-
		% save the current input and output streams
		current_input(Input), current_output(Output),
		run_test(Spec, File, Output),
		% restore the current input and output streams
		set_input(Input), set_output(Output).

	run_condition :-
		% expected either success or failure; error means user error
		catch(::condition, Error, (broken_step(condition,Error), fail)),
		!.

	run_setup :-
		% expected success; failure or error means user error
		(	catch(::setup, Error, broken_step(setup,Error)) ->
			(	var(Error) ->
				true
			;	fail
			)
		;	failed_step(setup),
			fail
		).

	run_cleanup :-
		% expected success; failure or error means user error
		(	catch(::cleanup, Error, broken_step(cleanup,Error)) ->
			true
		;	failed_step(cleanup)
		).

	run_tests(File) :-
		forall(::test(_, Spec), run_test(Spec, File)),
		% sanity check: a number of tests run different from the total number
		% of defined tests usually implies bugs in the implementation of basic
		% Prolog control constructs by the used backend system
		::number_of_tests(Total),
		::passed_(Passed, _, _),
		::failed_(Failed, _, _),
		::skipped_(Skipped),
		Run is Passed + Failed + Skipped,
		(	Run =\= Total ->
			print_message(warning, lgtunit, tests_run_differ_from_tests_total(Run, Total))
		;	true
		).

	% test/3 dialect
	run_test(succeeds(Test, Variables, File, Position, Condition, Setup, Cleanup, Flaky, Note), _MainFile, Output) :-
		(	run_test_condition(Condition) ->
			(	run_test_setup(Test, Setup, File, Position, Flaky, Note, Output) ->
				wall_time(WallStart),
				cpu_time(CPUStart),
				(	catch(::test(Test, Variables, true), Error, failed_test(Test, File, Position, error_instead_of_success(Error), Flaky, Note, CPUStart, WallStart, Output)) ->
					(	var(Error) ->
						passed_test(Test, File, Position, Flaky, Note, CPUStart, WallStart, Output)
					;	true
					)
				;	failed_test(Test, File, Position, failure_instead_of_success, Flaky, Note, CPUStart, WallStart, Output)
				),
				run_test_cleanup(Test, Cleanup, File, Position, Output)
			;	true
			)
		;	skipped_test(Test, File, Position, Flaky, Note, Output)
		).
	run_test(deterministic(Test, Variables, File, Position, Condition, Setup, Cleanup, Flaky, Note), _MainFile, Output) :-
		(	run_test_condition(Condition) ->
			(	run_test_setup(Test, Setup, File, Position, Flaky, Note, Output) ->
				wall_time(WallStart),
				cpu_time(CPUStart),
				(	catch(deterministic(::test(Test, Variables, deterministic), Deterministic), Error, failed_test(Test, File, Position, error_instead_of_success(Error), Flaky, Note, CPUStart, WallStart, Output)) ->
					(	var(Error) ->
						(	Deterministic == true ->
							passed_test(Test, File, Position, Flaky, Note, CPUStart, WallStart, Output)
						;	failed_test(Test, File, Position, non_deterministic_success, Flaky, Note, CPUStart, WallStart, Output)
						)
					;	true
					)
				;	failed_test(Test, File, Position, failure_instead_of_success, Flaky, Note, CPUStart, WallStart, Output)
				),
				run_test_cleanup(Test, Cleanup, File, Position, Output)
			;	true
			)
		;	skipped_test(Test, File, Position, Flaky, Note, Output)
		).
	run_test(fails(Test, Variables, File, Position, Condition, Setup, Cleanup, Flaky, Note), _MainFile, Output) :-
		(	run_test_condition(Condition) ->
			(	run_test_setup(Test, Setup, File, Position, Flaky, Note, Output) ->
				wall_time(WallStart),
				cpu_time(CPUStart),
				(	catch(::test(Test, Variables, fail), Error, failed_test(Test, File, Position, error_instead_of_failure(Error), Flaky, Note, CPUStart, WallStart, Output)) ->
					(	var(Error) ->
						failed_test(Test, File, Position, success_instead_of_failure, Flaky, Note, CPUStart, WallStart, Output)
					;	true
					)
				;	passed_test(Test, File, Position, Flaky, Note, CPUStart, WallStart, Output)
				),
				run_test_cleanup(Test, Cleanup, File, Position, Output)
			;	true
			)
		;	skipped_test(Test, File, Position, Flaky, Note, Output)
		).
	run_test(throws(Test, Variables, PossibleErrors, File, Position, Condition, Setup, Cleanup, Flaky, Note), _MainFile, Output) :-
		(	run_test_condition(Condition) ->
			(	run_test_setup(Test, Setup, File, Position, Flaky, Note, Output) ->
				wall_time(WallStart),
				cpu_time(CPUStart),
				(	catch(::test(Test, Variables, PossibleErrors), Error, check_error(Test, PossibleErrors, Error, File, Position, Flaky, Note, CPUStart, WallStart, Output)) ->
					(	var(Error) ->
						PossibleErrors = [PossibleError| _],
						failed_test(Test, File, Position, success_instead_of_error(PossibleError), Flaky, Note, CPUStart, WallStart, Output)
					;	true
					)
				;	PossibleErrors = [PossibleError| _],
					failed_test(Test, File, Position, failure_instead_of_error(PossibleError), Flaky, Note, CPUStart, WallStart, Output)
				),
				run_test_cleanup(Test, Cleanup, File, Position, Output)
			;	true
			)
		;	skipped_test(Test, File, Position, Flaky, Note, Output)
		).
	% quick_check/3 dialect
	run_test(quick_check(Test, Variables, File, Position, Condition, Setup, Cleanup, Flaky, Note), _MainFile, Output) :-
		(	run_test_condition(Condition) ->
			(	run_test_setup(Test, Setup, File, Position, Flaky, Note, Output) ->
				wall_time(WallStart),
				cpu_time(CPUStart),
				(	catch(::test(Test, Variables, quick_check), Error, failed_test(Test, File, Position, Error, Flaky, Note, CPUStart, WallStart, Output)) ->
					(	var(Error) ->
						passed_test(Test, File, Position, Flaky, Note, CPUStart, WallStart, Output)
					;	true
					)
				;	failed_test(Test, File, Position, failure_instead_of_success, Flaky, Note, CPUStart, WallStart, Output)
				),
				run_test_cleanup(Test, Cleanup, File, Position, Output)
			;	true
			)
		;	skipped_test(Test, File, Position, Flaky, Note, Output)
		).
	% quick_check/2 dialect
	run_test(quick_check(Test, Variables, File, Position), _MainFile, Output) :-
		wall_time(WallStart),
		cpu_time(CPUStart),
		(	catch(::test(Test, Variables, quick_check), Error, failed_test(Test, File, Position, Error, CPUStart, WallStart, Output)) ->
			(	var(Error) ->
				passed_test(Test, File, Position, CPUStart, WallStart, Output)
			;	true
			)
		;	failed_test(Test, File, Position, failure_instead_of_success, CPUStart, WallStart, Output)
		).
	% other dialects
	run_test(succeeds(Test, Variables, File, Position), _MainFile, Output) :-
		wall_time(WallStart),
		cpu_time(CPUStart),
		(	catch(::test(Test, Variables, true), Error, failed_test(Test, File, Position, error_instead_of_success(Error), CPUStart, WallStart, Output)) ->
			(	var(Error) ->
				passed_test(Test, File, Position, CPUStart, WallStart, Output)
			;	true
			)
		;	failed_test(Test, File, Position, failure_instead_of_success, CPUStart, WallStart, Output)
		).
	run_test(deterministic(Test, Variables, File, Position), _MainFile, Output) :-
		wall_time(WallStart),
		cpu_time(CPUStart),
		(	catch(deterministic(::test(Test, Variables, deterministic), Deterministic), Error, failed_test(Test, File, Position, error_instead_of_success(Error), CPUStart, WallStart, Output)) ->
			(	var(Error) ->
				(	Deterministic == true ->
					passed_test(Test, File, Position, CPUStart, WallStart, Output)
				;	failed_test(Test, File, Position, non_deterministic_success, CPUStart, WallStart, Output)
				)
			;	true
			)
		;	failed_test(Test, File, Position, failure_instead_of_success, CPUStart, WallStart, Output)
		).
	run_test(fails(Test, Variables, File, Position), _MainFile, Output) :-
		wall_time(WallStart),
		cpu_time(CPUStart),
		(	catch(::test(Test, Variables, fail), Error, failed_test(Test, File, Position, error_instead_of_failure(Error), CPUStart, WallStart, Output)) ->
			(	var(Error) ->
				failed_test(Test, File, Position, success_instead_of_failure, CPUStart, WallStart, Output)
			;	true
			)
		;	passed_test(Test, File, Position, CPUStart, WallStart, Output)
		).
	run_test(throws(Test, Variables, PossibleErrors, File, Position), _MainFile, Output) :-
		wall_time(WallStart),
		cpu_time(CPUStart),
		(	catch(::test(Test, Variables, PossibleErrors), Error, check_error(Test, PossibleErrors, Error, File, Position, CPUStart, WallStart, Output)) ->
			(	var(Error) ->
				PossibleErrors = [PossibleError| _],
				failed_test(Test, File, Position, success_instead_of_error(PossibleError), CPUStart, WallStart, Output)
			;	true
			)
		;	PossibleErrors = [PossibleError| _],
			failed_test(Test, File, Position, failure_instead_of_error(PossibleError), CPUStart, WallStart, Output)
		).

	run_test(skipped(Test, File, Position, Flaky, Note), _MainFile, Output) :-
		skipped_test(Test, File, Position, Flaky, Note, Output).

	run_test(skipped(Test, File, Position), _MainFile, Output) :-
		skipped_test(Test, File, Position, Output).

	check_error(Test, PossibleErrors, Error, File, Position, CPUStart, WallStart, Output) :-
		check_error(Test, PossibleErrors, Error, File, Position, false, '', CPUStart, WallStart, Output).

	check_error(Test, [PossibleError| PossibleErrors], Error, File, Position, Flaky, Note, CPUStart, WallStart, Output) :-
		(	member(ExpectedError, [PossibleError| PossibleErrors]),
			subsumes_term(ExpectedError, Error) ->
			passed_test(Test, File, Position, Flaky, Note, CPUStart, WallStart, Output)
		;	failed_test(Test, File, Position, wrong_error(PossibleError, Error), Flaky, Note, CPUStart, WallStart, Output)
		).

	write_tests_header :-
		print_message(silent, lgtunit, tests_started),
		os::date_time(Year, Month, Day, Hours, Minutes, Seconds, _),
		print_message(information, lgtunit, tests_start_date_time(Year, Month, Day, Hours, Minutes, Seconds)).

	write_tests_object :-
		self(Object),
		object_property(Object, file(File, Directory)),
		atom_concat(Directory, File, Path),
		print_message(information, lgtunit, running_tests_from_object_file(Object, Path)),
		::number_of_tests(Total),
		print_message(silent, lgtunit, number_of_tests(Total)).

	write_tests_results :-
		self(Object),
		::skipped_(Skipped),
		::passed_(Passed, PassedCPUTime, PassedWallTime),
		::failed_(Failed, FailedCPUTime, FailedWallTime),
		::flaky_(Flaky),
		Total is Skipped + Passed + Failed,
		CPUTime is float(PassedCPUTime + FailedCPUTime),
		WallTime is float(PassedWallTime + FailedWallTime),
		::note(Note),
		print_message(information, lgtunit, tests_results_summary(Object, Total, Skipped, Passed, Failed, Flaky, Note)),
		print_message(information, lgtunit, tests_runtime(Object, CPUTime, WallTime)),
		print_message(information, lgtunit, completed_tests_from_object(Object)).

	write_tests_footer :-
		os::date_time(Year, Month, Day, Hours, Minutes, Seconds, _),
		print_message(information, lgtunit, tests_end_date_time(Year, Month, Day, Hours, Minutes, Seconds)),
		write_tests_runtime,
		write_test_stats,
		print_message(silent, lgtunit, tests_ended).

	passed_test(Test, File, Position, Flaky, Note, CPUStart, WallStart, Output) :-
		self(Object),
		cpu_time(CPUEnd),
		CPUTime is CPUEnd - CPUStart,
		wall_time(WallEnd),
		WallTime is WallEnd - WallStart,
		increment_passed_tests_counter(CPUTime, WallTime),
		assertz(test_time_(Test, Object, WallTime)),
		% ensure that any redirection of the current output stream by
		% the test itself doesn't affect printing the test results
		current_output(Current), set_output(Output),
		print_message(information, lgtunit, passed_test(Object, Test, File, Position, Flaky, Note, CPUTime, WallTime)),
		set_output(Current).

	passed_test(Test, File, Position, CPUStart, WallStart, Output) :-
		passed_test(Test, File, Position, false, '', CPUStart, WallStart, Output).

	failed_test(Test, File, Position, Reason, Flaky, Note, CPUStart, WallStart, Output) :-
		self(Object),
		cpu_time(CPUEnd),
		CPUTime is CPUEnd - CPUStart,
		wall_time(WallEnd),
		WallTime is WallEnd - WallStart,
		increment_failed_tests_counter(CPUTime, WallTime),
		assertz(test_time_(Test, Object, WallTime)),
		(	Flaky == true ->
			increment_flaky_tests_counter
		;	atom(Note), sub_atom(Note, _, _, _, flaky) ->
			increment_flaky_tests_counter
		;	true
		),
		% ensure that any redirection of the current output stream by
		% the test itself doesn't affect printing the test results
		current_output(Current), set_output(Output),
		print_message(error, lgtunit, failed_test(Object, Test, File, Position, Reason, Flaky, Note, CPUTime, WallTime)),
		set_output(Current).

	failed_test(Test, File, Position, Reason, CPUStart, WallStart, Output) :-
		failed_test(Test, File, Position, Reason, false, '', CPUStart, WallStart, Output).

	skipped_test(Test, File, Position, Flaky, Note, Output) :-
		self(Object),
		increment_skipped_tests_counter,
		% ensure that any redirection of the current output stream by
		% the test itself doesn't affect printing the test results
		current_output(Current), set_output(Output),
		print_message(information, lgtunit, skipped_test(Object, Test, File, Position, Flaky, Note)),
		set_output(Current).

	skipped_test(Test, File, Position, Output) :-
		skipped_test(Test, File, Position, false, '', Output).

	tests_skipped :-
		self(Object),
		object_property(Object, file(File)),
		::note(Note),
		print_message(information, lgtunit, tests_skipped(Object, File, Note)).

	run_test_condition(Condition) :-
		option_goal(Condition, Goal),
		% expected either success or failure; error means user error
		(	Goal == true ->
			true
		;	catch(Goal, _, fail)
		).

	run_test_setup(Test, Setup, File, Position, Flaky, Note, Output) :-
		option_goal(Setup, Goal),
		% expected success; failure or error means user error
		(	Goal == true ->
			true
		;	catch(Goal, Error, failed_test(Test,File,Position,step_error(setup,Error),Flaky,Note,0.0,0.0,Output)) ->
			(	var(Error) ->
				true
			;	fail
			)
		;	failed_test(Test, File, Position, step_failure(setup), Flaky, Note, 0.0, 0.0, Output),
			fail
		).

	run_test_cleanup(Test, Cleanup, File, Position, Output) :-
		option_goal(Cleanup, Goal),
		% expected success; failure or error means user error
		(	Goal == true ->
			true
		;	catch(Goal, Error, failed_cleanup(Test,File,Position,error(Error),Output)) ->
			true
		;	failed_cleanup(Test, File, Position, failure, Output)
		).

	option_goal(Option, Goal) :-
		(	control_construct(Option) ->
			Goal = Option
		;	self(Self),
			Goal = Self<<Option
		).

	control_construct(_::_).
	control_construct(::_).
	control_construct(^^_).
	control_construct(_<<_).
	control_construct(':'(_,_)).

	broken_step(Step, Error) :-
		self(Object),
		print_message(error, lgtunit, broken_step(Step, Object, Error)).

	failed_step(Step) :-
		self(Object),
		print_message(error, lgtunit, failed_step(Step, Object)).

	failed_cleanup(Test, File, Position, Reason, Output) :-
		self(Object),
		% ensure that any redirection of the current output stream by
		% the test itself doesn't affect printing the test results
		current_output(Current), set_output(Output),
		print_message(error, lgtunit, failed_cleanup(Object, Test, File, Position, Reason)),
		set_output(Current).

	reset_compilation_counters :-
		retractall(auxiliary_predicate_counter_(_)),
		assertz(auxiliary_predicate_counter_(0)),
		retractall(test_(_, _)),
		retractall(selected_test_(_)).

	reset_test_stats :-
		retractall(test_time_(_, _, _)).

	write_tests_runtime :-
		findall(WallTime, test_time_(_, _, WallTime), WallTimes),
		sum(WallTimes, Runtime),
		print_message(information, lgtunit, tests_runtime(Runtime)).

	write_test_stats :-
		(	test_stats(Stats) ->
			print_message(information, lgtunit, Stats)
		;	true
		),
		reset_test_stats.

	test_stats(Stats) :-
		findall(WallTime-test(Test, Object), test_time_(Test, Object, WallTime), Tests),
		test_stats(Tests, Stats).

	test_stats(Tests, test_stats(FastestTest, FastestObject, FastestWallTime, SlowestTest, SlowestObject, SlowestWallTime, MeanWallTime, MedianWallTime)) :-
		keysort(Tests, SortedTests),
		SortedTests = [FastestWallTime-test(FastestTest, FastestObject)| _],
		last(SortedTests, SlowestWallTime-test(SlowestTest, SlowestObject)),
		findall(WallTime, member(WallTime-_, Tests), WallTimes),
		average(WallTimes, MeanWallTime),
		median(WallTimes, MedianWallTime).

	increment_skipped_tests_counter :-
		::retract(skipped_(Old)),
		New is Old + 1,
		::asserta(skipped_(New)).

	reset_test_counters :-
		::retractall(passed_(_, _, _)),
		::asserta(passed_(0, 0.0, 0.0)),
		::retractall(failed_(_, _, _)),
		::asserta(failed_(0, 0.0, 0.0)),
		::retractall(flaky_(_)),
		::asserta(flaky_(0)),
		::retractall(skipped_(_)),
		::asserta(skipped_(0)).

	increment_passed_tests_counter(CPUTime, WallTime) :-
		::retract(passed_(OldCount, OldCPUTime, OldWallTime)),
		NewCount is OldCount + 1,
		NewCPUTime is OldCPUTime + CPUTime,
		NewWallTime is OldWallTime + WallTime,
		::asserta(passed_(NewCount, NewCPUTime, NewWallTime)).

	increment_failed_tests_counter(CPUTime, WallTime) :-
		::retract(failed_(OldCount, OldCPUTime, OldWallTime)),
		NewCount is OldCount + 1,
		NewCPUTime is OldCPUTime + CPUTime,
		NewWallTime is OldWallTime + WallTime,
		::asserta(failed_(NewCount, NewCPUTime, NewWallTime)).

	increment_flaky_tests_counter :-
		::retract(flaky_(Old)),
		New is Old + 1,
		::asserta(flaky_(New)).

	% warn the user about ^^assertion/1-2 goals with arguments that are
	% not built-in predicate, message-sending, or mudule-qualified goals

	goal_expansion(^^Goal, _) :-
		callable(Goal),
		(	Goal = assertion(Assertion) ->
			true
		;	Goal = assertion(_, Assertion)
		),
		callable(Assertion),
		Assertion \= _::_,
		Assertion \= ':'(_, _),
		Assertion \= (_, _),
		Assertion \= (_; _),
		\+ predicate_property(Assertion, built_in),
		load_context(File, Position, Type, Entity),
		logtalk_load_context(variable_names(Assertion), VariableNames),
		print_message(warning, lgtunit, assertion_called_in_the_wrong_context(File, Position, Type, Entity, Assertion, VariableNames)),
		fail.

	% expand lgtunit::assertion/1-2 goals in test bodies to avoid false dead code
	% warnings as the meta-calls are only expanded when the tests are compiled in
	% optimal mode, which is not common practice

	goal_expansion(Object::Message, Expansion) :-
		Object == lgtunit,
		callable(Message),
		(	Message = assertion(Assertion) ->
			Expansion = (
				\+ \+ catch(Assertion, Error, throw(assertion_error(Assertion, Error))) ->
				true
			;	throw(assertion_failure(Assertion))
			)
		;	Message = assertion(Description, Assertion),
			Expansion = (
				\+ \+ catch(Assertion, Error, throw(assertion_error(Description, Error))) ->
				true
			;	throw(assertion_failure(Description))
			)
		).

	% different unit test idioms are supported using the term-expansion mechanism;
	% the unit test objects must be loaded using this object as an hook object

	term_expansion(Term, Expansion) :-
		% some linter warnings must be printed using the original variable
		% names to enable IDEs such as VSCode to provide quick fixes
		(	logtalk_load_context(variable_names(Term), VariableNames) ->
			true
		;	% likely a call from an expansion pipeline where Term is not the original term
			VariableNames = []
		),
		term_expansion(Term, Expansion, VariableNames).

	% ensure the source_data flag is turned on for the test object
	term_expansion(begin_of_file, [begin_of_file, (:- set_logtalk_flag(source_data,on))], _) :-
		(	logtalk_load_context(file, File) ->
			clear_linter_warnings(File)
		;	true
		).
	term_expansion((:- Directive), Terms, _) :-
		% delegate to another predicate to take advantage of first-argument indexing
		directive_expansion(Directive, Terms).

	% skipped tests
	term_expansion((- Head), Expansion, VariableNames) :-
		term_expansion((- Head :- true), Expansion, VariableNames).
	term_expansion((- Head :- _), [], _) :-
		load_context(File, Position, Type, Entity),
		test_idiom_head(Head, Test),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		(	Head = test(Test, _, Options) ->
			parse_test_options(Options, Test, _, _, _, Flaky, Note, File, Position, Type, Entity),
			assertz(test_(Test, skipped(Test, File, Position, Flaky, Note)))
		;	assertz(test_(Test, skipped(Test, File, Position)))
		).

	% selected tests
	term_expansion((+ Head), Expansion, VariableNames) :-
		nonvar(Head),
		test_idiom_head(Head, Test),
		term_expansion(Head, Expansion, VariableNames),
		assertz(selected_test_(Test)).
	term_expansion((+ Head :- Body), Expansion, VariableNames) :-
		nonvar(Head),
		test_idiom_head(Head, Test),
		term_expansion((Head :- Body), Expansion, VariableNames),
		assertz(selected_test_(Test)).

	% unit test idiom test/3
	term_expansion(test(Test, Outcome, Options), Expansion, VariableNames) :-
		term_expansion((test(Test, Outcome, Options) :- true), Expansion, VariableNames).
	term_expansion((test(Test, Outcome0, Options) :- Goal0), [(test(Test, Variables, Outcome) :- Goal)], VariableNames) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		check_for_valid_test_outcome(Test, Outcome0, File, Position, Type, Entity, VariableNames),
		convert_test_outcome(Outcome0, Test, Goal0, Outcome, Goal, File, Position, Type, Entity, VariableNames),
		term_variables(Outcome0+Options, Variables),
		parse_test_options(Options, Test, Condition, Setup, Cleanup, Flaky, Note, File, Position, Type, Entity),
		(	Outcome == true ->
			assertz(test_(Test, succeeds(Test, Variables, File, Position, Condition, Setup, Cleanup, Flaky, Note)))
		;	Outcome == deterministic ->
			assertz(test_(Test, deterministic(Test, Variables, File, Position, Condition, Setup, Cleanup, Flaky, Note)))
		;	Outcome == fail ->
			assertz(test_(Test, fails(Test, Variables, File, Position, Condition, Setup, Cleanup, Flaky, Note)))
		;	% errors
			assertz(test_(Test, throws(Test, Variables, Outcome, File, Position, Condition, Setup, Cleanup, Flaky, Note)))
		).

	% unit test idiom test/2
	term_expansion(test(Test, Outcome), Expansion, VariableNames) :-
		term_expansion((test(Test, Outcome) :- true), Expansion, VariableNames).
	term_expansion((test(Test, Outcome0) :- Goal0), [(test(Test, Variables, Outcome) :- Goal)], VariableNames) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		check_for_valid_test_outcome(Test, Outcome0, File, Position, Type, Entity, VariableNames),
		convert_test_outcome(Outcome0, Test, Goal0, Outcome, Goal, File, Position, Type, Entity, VariableNames),
		term_variables(Outcome0, Variables),
		(	Outcome == true ->
			assertz(test_(Test, succeeds(Test, Variables, File, Position)))
		;	Outcome == deterministic ->
			assertz(test_(Test, deterministic(Test, Variables, File, Position)))
		;	Outcome == fail ->
			assertz(test_(Test, fails(Test, Variables, File, Position)))
		;	% errors
			assertz(test_(Test, throws(Test, Variables, Outcome, File, Position)))
		).

	% unit test idiom test/1
	term_expansion(test(Test), [test(Test, [], true)], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		assertz(test_(Test, succeeds(Test, [], File, Position))).
	term_expansion((test(Test) :- Goal), [(test(Test, [], true) :- Goal)], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		assertz(test_(Test, succeeds(Test, [], File, Position))).

	% unit test idiom succeeds/1 + deterministic/1 + fails/1 + throws/2
	term_expansion(succeeds(Test), [test(Test, [], true)], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		assertz(test_(Test, succeeds(Test, [], File, Position))).
	term_expansion((succeeds(Test) :- Goal), [(test(Test, [], true) :- Goal)], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		assertz(test_(Test, succeeds(Test, [], File, Position))).
	term_expansion((deterministic(Test) :- Goal), [(test(Test, [], deterministic) :- Goal)], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		assertz(test_(Test, deterministic(Test, [], File, Position))).
	term_expansion((fails(Test) :- Goal), [(test(Test, [], fail) :- Goal)], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		assertz(test_(Test, fails(Test, [], File, Position))).
	term_expansion((throws(Test, Balls) :- Goal), [(test(Test, Variables, Errors) :- Goal)], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		(	Balls = [_| _] ->
			Errors = Balls
		;	Errors = [Balls]
		),
		term_variables(Balls, Variables),
		assertz(test_(Test, throws(Test, Variables, Errors, File, Position))).

	% unit test idiom quick_check/3
	term_expansion(quick_check(Test, Template, Options),  [(test(Test, Variables, quick_check) :- ::run_quick_check_tests(Template, QuickCheckOptions, _, _, _))], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		term_variables(Options, Variables),
		parse_quick_check_idiom_options(Options, Test, Condition, Setup, Cleanup, Flaky, Note, QuickCheckOptions, File, Position, Type, Entity),
		assertz(test_(Test, quick_check(Test, Variables, File, Position, Condition, Setup, Cleanup, Flaky, Note))).

	% unit test idiom quick_check/2
	term_expansion(quick_check(Test, Template),  [(test(Test, [], quick_check) :- ::run_quick_check_tests(Template, QuickCheckOptions, _, _, _))], _) :-
		load_context(File, Position, Type, Entity),
		check_for_valid_test_identifier(Test, File, Position, Type, Entity),
		findall(Option, default_quick_check_option(Option), QuickCheckOptions),
		assertz(test_(Test, quick_check(Test, [], File, Position))).

	% make target for automatically running the tests
	term_expansion(make(Target), [make(Target), (:- initialization({assertz((logtalk_make_target_action(Target) :- Tests::run))}))], _) :-
		logtalk_load_context(entity_identifier, Tests),
		(	Target == all ->
			true
		;	Target == check
		).

	% support the deprecated unit/1 predicate which may still be in use in old code
	term_expansion(unit(Entity), [cover(Entity)], _).
	% verify entity coverage declarations
	term_expansion(cover(This), cover(This), VariableNames) :-
		load_context(File, Position, Type, Entity),
		(	atom(This),
			current_protocol(This) ->
			print_message(warning, lgtunit, no_code_coverage_for_protocols(This, File, Position, Type, Entity))
		;	callable(This),
			\+ current_object(This),
			\+ current_category(This) ->
			print_message(warning, lgtunit, unknown_entity_declared_covered(This, File, Position, Type, Entity, VariableNames))
		;	true
		).

	% we make sure that context-switching calls are enabled to help the user in
	% debugging failed unit tests
	directive_expansion(
			object(Test, Relation),
			[(:- object(Test, Relation)), (:- set_logtalk_flag(context_switching_calls,allow)), (:- set_logtalk_flag(missing_directives,silent))]) :-
		reset_compilation_counters.
	directive_expansion(
			object(Test, Relation1, Relation2),
			[(:- object(Test, Relation1, Relation2)), (:- set_logtalk_flag(context_switching_calls,allow)), (:- set_logtalk_flag(missing_directives,silent))]) :-
		reset_compilation_counters.
	directive_expansion(
			object(Test, Relation1, Relation2, Relation3),
			[(:- object(Test, Relation1, Relation2, Relation3)), (:- set_logtalk_flag(context_switching_calls,allow)), (:- set_logtalk_flag(missing_directives,silent))]) :-
		reset_compilation_counters.
	directive_expansion(
			object(Test, Relation1, Relation2, Relation3, Relation4),
			[(:- object(Test, Relation1, Relation2, Relation3, Relation4)), (:- set_logtalk_flag(context_switching_calls,allow)), (:- set_logtalk_flag(missing_directives,silent))]) :-
		reset_compilation_counters.
	directive_expansion(
			object(Test, Relation1, Relation2, Relation3, Relation4, Relation5),
			[(:- object(Test, Relation1, Relation2, Relation3, Relation4, Relation5)), (:- set_logtalk_flag(context_switching_calls,allow)), (:- set_logtalk_flag(missing_directives,silent))]) :-
		reset_compilation_counters.

	% the discontiguous/1 directives usually required when using some of the
	% unit tests idioms are no longer necessary after term-expanding them
	directive_expansion(discontiguous(PI), Expansion) :-
		logtalk_load_context(entity_identifier, _),
		ground(PI),
		filter_discontiguous_directive(PI, Filtered),
		(	Filtered == [] ->
			Expansion = []
		;	Expansion = (:- discontiguous(Filtered))
		).

	% collect all unit test identifiers when reaching the end_object/0 directive
	directive_expansion(end_object, Terms) :-
		logtalk_load_context(source, File),
		(	selected_test_(_) ->
			% run just the selected tests
			findall(1, selected_test_(_), Ones),
			length(Ones, Total),
			findall(test(Test, Spec), (selected_test_(Test), test_(Test, Spec)), Terms, [number_of_tests(Total), (run_tests :- ::run_tests(File)), (:- end_object)])
		;	% run all tests
			findall(1, test_(_, _), Ones),
			length(Ones, Total),
			findall(test(Test, Spec), test_(Test, Spec), Terms, [number_of_tests(Total), (run_tests :- ::run_tests(File)), (:- end_object)])
		).

	filter_discontiguous_directive(PIs, Filtered) :-
		flatten_to_list(PIs, List),
		filter_discontiguous_predicates(List, Filtered).

	flatten_to_list([A| B], [A| B]) :-
		!.
	flatten_to_list([], []) :-
		!.
	flatten_to_list((A, B), [A| BB]) :-
		!,
		flatten_to_list(B, BB).
	flatten_to_list(A, [A]).

	filter_discontiguous_predicates([], []).
	filter_discontiguous_predicates([PI| PIs], Filtered) :-
		filter_discontiguous_predicate(PI, Filtered0),
		append(Filtered0, Filtered1, Filtered),
		filter_discontiguous_predicates(PIs, Filtered1).

	filter_discontiguous_predicate(Functor/Arity, Filtered) :-
		(	ignorable_discontiguous_predicate(Functor/Arity) ->
			Filtered = []
		;	Filtered = [Functor/Arity]
		).

	ignorable_discontiguous_predicate((-)/1).
	ignorable_discontiguous_predicate(test/3).
	ignorable_discontiguous_predicate(test/2).
	ignorable_discontiguous_predicate(test/1).
	ignorable_discontiguous_predicate(succeeds/1).
	ignorable_discontiguous_predicate(deterministic/1).
	ignorable_discontiguous_predicate(fails/1).
	ignorable_discontiguous_predicate(throws/2).
	ignorable_discontiguous_predicate(quick_check/2).
	ignorable_discontiguous_predicate(quick_check/3).

	check_for_valid_test_outcome(Test, Outcome, File, Position, Type, Entity, VariableNames) :-
		(	var(Outcome) ->
			print_message(error, lgtunit, non_instantiated_test_outcome(Test, File, Position, Type, Entity, VariableNames))
		;	valid_test_outcome(Outcome) ->
			true
		;	print_message(error, lgtunit, invalid_test_outcome(Test, Outcome, File, Position, Type, Entity, VariableNames))
		).

	valid_test_outcome(true).
	valid_test_outcome(true(_)).
	valid_test_outcome(deterministic).
	valid_test_outcome(deterministic(_)).
	valid_test_outcome(subsumes(_, _)).
	valid_test_outcome(variant(_, _)).
	valid_test_outcome(exists(_)).
	valid_test_outcome(all(_)).
	valid_test_outcome(fail).
	valid_test_outcome(false).
	valid_test_outcome(error(_)).
	valid_test_outcome(errors(_)).
	valid_test_outcome(ball(_)).
	valid_test_outcome(balls(_)).

	% for test outcomes that have assertion arguments, use the expansion of the
	% lgtunit::assertion/1 predicate to avoid false dead code warnings as the
	% meta-call argument is only expanded when the tests are compiled in optimal
	% mode, which is not common practice

	convert_test_outcome(true, _, Goal, true, Goal, _, _, _, _, _).
	convert_test_outcome(true(Assertion), Test, Goal, true, (Goal, (\+ \+ catch(Assertion,Error,throw(assertion_error(Assertion, Error))) -> true; throw(assertion_failure(Assertion)))), File, Position, Type, Entity, VariableNames) :-
		lint_check_assertion(Test, Assertion, File, Position, Type, Entity, VariableNames).
	convert_test_outcome(deterministic, _, Goal, deterministic, Goal, _, _, _, _, _).
	convert_test_outcome(deterministic(Assertion), Test, Goal, deterministic, (Goal, (\+ \+ catch(Assertion,Error,throw(assertion_error(Assertion, Error))) -> true; throw(assertion_failure(Assertion)))), File, Position, Type, Entity, VariableNames) :-
		lint_check_assertion(Test, Assertion, File, Position, Type, Entity, VariableNames).
	convert_test_outcome(subsumes(Expected, Result), _, Goal, true, (Goal, Assertion = subsumes_term(Expected,Result), (\+ \+ catch(Assertion,Error,throw(assertion_error(Assertion, Error))) -> true; throw(assertion_failure(Assertion)))), _, _, _, _, _).
	convert_test_outcome(variant(Term1, Term2), _, Goal, true, (Goal, (\+ \+ catch(lgtunit::variant(Term1,Term2),Error,throw(assertion_error(variant(Term1,Term2), Error))) -> true; throw(assertion_failure(variant(Term1,Term2))))), _, _, _, _, _).
	convert_test_outcome(exists(Assertion), Test, Goal, true, (Goal, Assertion), File, Position, Type, Entity, VariableNames) :-
		lint_check_assertion(Test, Assertion, File, Position, Type, Entity, VariableNames).
	convert_test_outcome(all(Assertion), Test, Goal, true, \+ (Goal, \+ (catch(Assertion,Error,throw(assertion_error(Assertion, Error))) -> true; throw(assertion_failure(Assertion)))), File, Position, Type, Entity, VariableNames) :-
		lint_check_assertion(Test, Assertion, File, Position, Type, Entity, VariableNames).
	convert_test_outcome(fail, _, Goal, fail, Goal, _, _, _, _, _).
	convert_test_outcome(false, _, Goal, fail, Goal, _, _, _, _, _).
	convert_test_outcome(error(Ball), _, Goal, [error(Ball,_)], Goal, _, _, _, _, _).
	convert_test_outcome(errors(Balls), _, Goal, Errors, Goal, _, _, _, _, _) :-
		map_errors(Balls, Errors).
	convert_test_outcome(ball(Ball), _, Goal, [Ball], Goal, _, _, _, _, _).
	convert_test_outcome(balls(Balls), _, Goal, Balls, Goal, _, _, _, _, _).

	:- meta_predicate(lint_check_assertion(*, *, *, *, *, *, *)).

	lint_check_assertion(_, Assertion, _, _, _, _, _) :-
		var(Assertion),
		!.
	lint_check_assertion(Test, Goal, File, Position, Type, Entity, VariableNames) :-
		candidate_tautology_or_falsehood_goal(Goal),
		ground(Goal),
		!,
		(	catch({Goal}, Error, true) ->
			(	var(Error) ->
				print_message(warning, lgtunit, assertion_is_always_true(Test, Goal, File, Position, Type, Entity, VariableNames))
			;	print_message(warning, lgtunit, assertion_is_always_error(Test, Goal, File, Position, Type, Entity, VariableNames))
			)
		;	print_message(warning, lgtunit, assertion_is_always_false(Test, Goal, File, Position, Type, Entity, VariableNames))
		).
	lint_check_assertion(Test, unify_with_occurs_check(Term1, Term2), File, Position, Type, Entity, VariableNames) :-
		\+ unify_with_occurs_check(Term1, Term2),
		% unification fails; further instantiation of Term1 or Term2 will not make it succeed
		!,
		print_message(warning, lgtunit, assertion_is_always_false(Test, unify_with_occurs_check(Term1, Term2), File, Position, Type, Entity, VariableNames)).
	lint_check_assertion(Test, Term1 = Term2, File, Position, Type, Entity, VariableNames) :-
		(	Term1 \= Term2 ->
			% unification fails; further instantiation of Term1 or Term2 will not make it succeed
			print_message(warning, lgtunit, assertion_is_always_false(Test, Term1 = Term2, File, Position, Type, Entity, VariableNames))
		;	once((var(Term1); var(Term2))),
			print_message(warning, lgtunit, assertion_uses_unification(Test, Term1 = Term2, File, Position, Type, Entity, VariableNames))
		),
		!.
	lint_check_assertion(Test, Term1 \= Term2, File, Position, Type, Entity, VariableNames) :-
		Term1 \= Term2,
		!,
		print_message(warning, lgtunit, assertion_is_always_true(Test, Term1 \= Term2, File, Position, Type, Entity, VariableNames)).
	lint_check_assertion(_, _, _, _, _, _, _).

	% candidate_tautology_or_falsehood_goal(@callable)
	%
	% valid candidates are standard built-in predicates with
	% no side-effects when called with ground arguments

	% unification
	candidate_tautology_or_falsehood_goal(_ = _).
	candidate_tautology_or_falsehood_goal(unify_with_occurs_check(_, _)).
	candidate_tautology_or_falsehood_goal(_ \= _).
	% term comparison
	candidate_tautology_or_falsehood_goal(_ == _).
	candidate_tautology_or_falsehood_goal(_ \== _).
	candidate_tautology_or_falsehood_goal(_ @< _).
	candidate_tautology_or_falsehood_goal(_ @=< _).
	candidate_tautology_or_falsehood_goal(_ @> _).
	candidate_tautology_or_falsehood_goal(_ @>= _).
	% arithmetic comparison
	candidate_tautology_or_falsehood_goal(_ < _).
	candidate_tautology_or_falsehood_goal(_ =< _).
	candidate_tautology_or_falsehood_goal(_ > _).
	candidate_tautology_or_falsehood_goal(_ >= _).
	candidate_tautology_or_falsehood_goal(_ =:= _).
	candidate_tautology_or_falsehood_goal(_ =\= _).
	candidate_tautology_or_falsehood_goal(compare(_, _, _)).
	% type testing
	candidate_tautology_or_falsehood_goal(acyclic_term(_)).
	candidate_tautology_or_falsehood_goal(atom(_)).
	candidate_tautology_or_falsehood_goal(atomic(_)).
	candidate_tautology_or_falsehood_goal(callable(_)).
	candidate_tautology_or_falsehood_goal(compound(_)).
	candidate_tautology_or_falsehood_goal(float(_)).
	candidate_tautology_or_falsehood_goal(ground(_)).
	candidate_tautology_or_falsehood_goal(integer(_)).
	candidate_tautology_or_falsehood_goal(nonvar(_)).
	candidate_tautology_or_falsehood_goal(number(_)).
	candidate_tautology_or_falsehood_goal(var(_)).
	% term creation and decomposition
	candidate_tautology_or_falsehood_goal(_ =.. _).
	candidate_tautology_or_falsehood_goal(arg(_, _, _)).
	candidate_tautology_or_falsehood_goal(copy_term(_, _)).
	candidate_tautology_or_falsehood_goal(functor(_, _, _)).
	candidate_tautology_or_falsehood_goal(subsumes_term(_, _)).
	% atomic term processing
	candidate_tautology_or_falsehood_goal(atom_length(_, _)).
	candidate_tautology_or_falsehood_goal(atom_concat(_, _, _)).
	candidate_tautology_or_falsehood_goal(sub_atom(_, _, _, _, _)).
	candidate_tautology_or_falsehood_goal(atom_chars(_, _)).
	candidate_tautology_or_falsehood_goal(atom_codes(_, _)).
	candidate_tautology_or_falsehood_goal(char_code(_, _)).
	candidate_tautology_or_falsehood_goal(number_chars(_, _)).
	candidate_tautology_or_falsehood_goal(number_codes(_, _)).

	map_errors([], []).
	map_errors([Ball| Balls], [error(Ball,_)| Errors]) :-
		map_errors(Balls, Errors).

	test_idiom_head(test(Test, _, _), Test).
	test_idiom_head(test(Test, _), Test).
	test_idiom_head(test(Test), Test).
	test_idiom_head(succeeds(Test), Test).
	test_idiom_head(deterministic(Test), Test).
	test_idiom_head(fails(Test), Test).
	test_idiom_head(throws(Test, _), Test).
	test_idiom_head(quick_check(Test, _, _), Test).
	test_idiom_head(quick_check(Test, _), Test).

	load_context(File, Position, Type, Entity) :-
		logtalk_load_context(file, File),
		logtalk_load_context(term_position, Position),
		logtalk_load_context(entity_type, Type),
		logtalk_load_context(entity_identifier, Entity).

	check_for_valid_test_identifier(Test, File, Position, Type, Entity) :-
		self(Object),
		(	var(Test) ->
			print_message(error, lgtunit, non_instantiated_test_identifier(Object, File, Position, Type, Entity))
		;	\+ callable(Test) ->
			print_message(error, lgtunit, non_callable_test_identifier(Object, Test, File, Position, Type, Entity))
		;	\+ ground(Test) ->
			print_message(error, lgtunit, non_ground_test_identifier(Object, Test, File, Position, Type, Entity))
		;	test_(Test, _) ->
			print_message(error, lgtunit, repeated_test_identifier(Object, Test, File, Position, Type, Entity))
		;	true
		).

	parse_test_options(Options, Test, Condition, Setup, Cleanup, Flaky, Note, File, Position, Type, Entity) :-
		% notes can be variables (e.g., a parameter variable or a variable shared with the
		% test clause body);  use a boolean flag to track the presence of a note/1 option
		parse_test_options(Options, Test, Condition, Setup, Cleanup, Flaky, Note, _NoteFlag, File, Position, Type, Entity).

	parse_test_options([], _, Condition, Setup, Cleanup, Flaky, Note, NoteFlag, _, _, _, _) :-
		(	var(Condition) ->
			% no condition/1 option found
			Condition = true
		;	true
		),
		(	var(Setup) ->
			% no setup/1 option found
			Setup = true
		;	true
		),
		(	var(Cleanup) ->
			% no cleanup/1 option found
			Cleanup = true
		;	true
		),
		(	var(Flaky) ->
			% no flaky/0 option found
			Flaky = false
		;	true
		),
		(	NoteFlag == true ->
			true
		;	% no note/1 option found
			Note = ''
		).
	parse_test_options([Option| Options], Test, Condition, Setup, Cleanup, Flaky, Note, NoteFlag, File, Position, Type, Entity) :-
		(	var(Option) ->
			print_message(warning, lgtunit, non_instantiated_test_option(Test, File, Position, Type, Entity))
		;	Option = condition(Goal) ->
			compile_test_step_aux_predicate(Test, '__condition', Goal, Condition)
		;	Option = setup(Goal) ->
			compile_test_step_aux_predicate(Test, '__setup', Goal, Setup)
		;	Option = cleanup(Goal) ->
			compile_test_step_aux_predicate(Test, '__cleanup', Goal, Cleanup)
		;	Option == flaky ->
			Flaky = true
		;	Option = note(Note) ->
			NoteFlag = true,
			(	atom(Note), sub_atom(Note, _, _, _, flaky) ->
				Flaky = true
			;	true
			)
		;	quick_check_option(Option) ->
			% handled separately
			true
		;	% ignore but warn non-recognized options
			print_message(warning, lgtunit, invalid_test_option(Test, Option, File, Position, Type, Entity))
		),
		parse_test_options(Options, Test, Condition, Setup, Cleanup, Flaky, Note, NoteFlag, File, Position, Type, Entity).

	compile_test_step_aux_predicate(Test, Step, Goal, Head) :-
		test_name_to_aux_predicate_name(Test, Step, Name),
		term_variables(Goal, Variables),
		Head =.. [Name| Variables],
		logtalk::compile_aux_clauses([(Head :- Goal)]).

	test_name_to_aux_predicate_name(Test, Step, AuxName) :-
		functor(Test, TestName, TestArity),
		retract(auxiliary_predicate_counter_(OldCounter)), !,
		NewCounter is OldCounter + 1,
		assertz(auxiliary_predicate_counter_(NewCounter)),
		atomic_list_concat([TestName, '_', TestArity, '_', NewCounter, Step], AuxName).

	parse_quick_check_idiom_options(Options, Test, Condition, Setup, Cleanup, Flaky, Note, QuickCheckOptions, File, Position, Type, Entity) :-
		parse_test_options(Options, Test, Condition, Setup, Cleanup, Flaky, Note, File, Position, Type, Entity),
		parse_quick_check_options(Options, QuickCheckOptions).

	parse_quick_check_options(Options, [n(NumberOfTests), s(MaxShrinks), ec(EdgeCases), pc(Condition), l(Label), v(Verbose), pb(ProgressBar, Tick)| Other]) :-
		(	member(n(NumberOfTests), Options) ->
			check(non_negative_integer, NumberOfTests, option_error(n(NumberOfTests)))
		;	default_quick_check_option(n(NumberOfTests))
		),
		(	member(s(MaxShrinks), Options) ->
			check(non_negative_integer, MaxShrinks, option_error(s(MaxShrinks)))
		;	default_quick_check_option(s(MaxShrinks))
		),
		(	member(ec(EdgeCases), Options) ->
			check(boolean, EdgeCases, option_error(ec(EdgeCases)))
		;	default_quick_check_option(ec(EdgeCases))
		),
		(	member(pc(Condition), Options) ->
			check(callable, Condition, option_error(pc(Condition)))
		;	default_quick_check_option(pc(Condition))
		),
		(	member(l(Label), Options) ->
			check(callable, Label, option_error(l(Label)))
		;	default_quick_check_option(l(Label))
		),
		(	member(v(Verbose), Options) ->
			check(boolean, Verbose, option_error(v(Verbose)))
		;	default_quick_check_option(v(Verbose))
		),
		(	member(pb(ProgressBar, Tick), Options) ->
			check(boolean, ProgressBar, option_error(pb(ProgressBar, Tick))),
			check(positive_integer, Tick, option_error(pb(ProgressBar, Tick)))
		;	default_quick_check_option(pb(ProgressBar, Tick))
		),
		(	member(rs(Seed), Options) ->
			check(ground, Seed),
			Other = [rs(Seed)]
		;	Other = []
		).

	quick_check_option(n(_)).
	quick_check_option(s(_)).
	quick_check_option(ec(_)).
	quick_check_option(pc(_)).
	quick_check_option(l(_)).
	quick_check_option(v(_)).
	quick_check_option(pb(_, _)).

	% generate and run 100 tests by default
	default_quick_check_option(n(100)).
	% perform a maximum of 64 shrink operations on a counter-example
	default_quick_check_option(s(64)).
	% use edge cases by default
	default_quick_check_option(ec(true)).
	% don't filter generated tests by default (represented internally by the atom "true")
	default_quick_check_option(pc(true)).
	% don't label generated tests by default (represented internally by the atom "true")
	default_quick_check_option(l(true)).
	% don't do a verbose reporting of generated random tests
	default_quick_check_option(v(false)).
	% don't do a progress bar on executed random tests
	default_quick_check_option(pb(false, 100)).

	% default number of tests
	number_of_tests(0).

	test(Identifier) :-
		::test(Identifier, _).

	:- if((
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == b; Dialect == swi; Dialect == tau; Dialect == trealla; Dialect == yap)
	)).

		% avoid portability warnings
		:- uses(user, [setup_call_cleanup/3]).
		:- meta_predicate(user::setup_call_cleanup(0,0,0)).

		deterministic(Goal) :-
			setup_call_cleanup(true, Goal, Deterministic = true),
			(	var(Deterministic) ->
				!,
				fail
			;	true
			).

		deterministic(Goal, Deterministic) :-
			setup_call_cleanup(true, Goal, Deterministic = true),
			(	var(Deterministic) ->
				Deterministic = false
			;	true
			),
			!.

	:- elif((
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == ji; Dialect == sicstus; Dialect == xsb)
	)).

		% avoid portability warnings
		:- uses(user, [call_cleanup/2]).
		:- meta_predicate(user::call_cleanup(0,0)).

		deterministic(Goal) :-
			call_cleanup(Goal, Deterministic = true),
			(	var(Deterministic) ->
				!,
				fail
			;	true
			).

		deterministic(Goal, Deterministic) :-
			call_cleanup(Goal, Deterministic0 = true),
			(	var(Deterministic0) ->
				Deterministic = false
			;	Deterministic = true
			),
			!.

	:- elif(current_logtalk_flag(prolog_dialect, ciao)).

		% avoid portability warnings
		:- uses(user, [call_det/2]).

		deterministic(Goal) :-
			call_det(Goal, Deterministic),
			!,
			Deterministic == true.

		deterministic(Goal, Deterministic) :-
			call_det(Goal, Deterministic),
			!.

	:- elif(current_logtalk_flag(prolog_dialect, cx)).

		deterministic(Goal) :-
			call(Goal),
			{deterministic(Deterministic)},
			!,
			Deterministic == true.

		deterministic(Goal, Deterministic) :-
			call(Goal),
			{deterministic(Deterministic)},
			!.

	:- elif((
		current_logtalk_flag(prolog_dialect, Dialect),
		(Dialect == gnu; Dialect == shumway)
	)).

		% avoid portability warnings
		:- uses(user, [call_det/2]).
		:- meta_predicate(user::call_det(0,*)).

		deterministic(Goal) :-
			call_det(Goal, Deterministic),
			!,
			Deterministic == true.

		deterministic(Goal, Deterministic) :-
			call_det(Goal, Deterministic),
			!.

	:- elif(current_logtalk_flag(prolog_dialect, eclipse)).

		deterministic(Goal) :-
			{sepia_kernel:get_cut(Before)},
			call(Goal),
			{sepia_kernel:get_cut(After)},
			!,
			Before == After.

		deterministic(Goal, Deterministic) :-
			{sepia_kernel:get_cut(Before)},
			call(Goal),
			{sepia_kernel:get_cut(After)},
			!,
			(	Before == After ->
				Deterministic = true
			;	Deterministic = false
			).

	:- elif(current_logtalk_flag(prolog_dialect, xvm)).

		% avoid portability warnings
		:- uses(user, [call_det/2]).
		:- meta_predicate(user::call_det(0,*)).

		deterministic(Goal) :-
			call_det(Goal, Deterministic),
			!,
			Deterministic == true.

		deterministic(Goal, Deterministic) :-
			call_det(Goal, Deterministic),
			!.

	:- else.

		deterministic(_) :-
			resource_error(deterministic/1).

		deterministic(_, _) :-
			resource_error(deterministic/2).

	:- endif.

	assertion(Goal) :-
		assertion(Goal, Goal).

	assertion(Assertion, Goal) :-
		(	\+ \+ catch(Goal, Error, throw(assertion_error(Assertion, Error))) ->
			true
		;	throw(assertion_failure(Assertion))
		).

	approximately_equal(Number1, Number2) :-
		context(Context),
		check(number, Number1, Context),
		check(number, Number2, Context),
		epsilon(Epsilon),
		abs(Number1 - Number2) =< max(abs(Number1), abs(Number2)) * Epsilon.

	approximately_equal(Number1, Number2, Epsilon) :-
		context(Context),
		check(number, Number1, Context),
		check(number, Number2, Context),
		check(number, Epsilon, Context),
		abs(Number1 - Number2) =< max(abs(Number1), abs(Number2)) * Epsilon.

	essentially_equal(Number1, Number2, Epsilon) :-
		context(Context),
		check(number, Number1, Context),
		check(number, Number2, Context),
		check(number, Epsilon, Context),
		abs(Number1 - Number2) =< min(abs(Number1), abs(Number2)) * Epsilon.

	tolerance_equal(Number1, Number2, RelativeTolerance, AbsoluteTolerance) :-
		context(Context),
		check(number, Number1, Context),
		check(number, Number2, Context),
		check(number, RelativeTolerance, Context),
		check(number, AbsoluteTolerance, Context),
		abs(Number1 - Number2) =< max(RelativeTolerance * max(abs(Number1), abs(Number2)), AbsoluteTolerance).

	'=~='(Float1, _) :-
		var(Float1),
		instantiation_error.
	'=~='(_, Float2) :-
		var(Float2),
		instantiation_error.
	'=~='([], []) :-
		!.
	'=~='([Float1| Floats1], [Float2| Floats2]) :-
		!,
		'=~='(Float1, Float2),
		'=~='(Floats1, Floats2).
	'=~='(Float1, Float2) :-
		context(Context),
		% some backend Prolog systems have non-compliant implementations of
		% float operators such as (/)/2 that can produce integer results
		check(number, Float1, Context),
		check(number, Float2, Context),
		(	% first test the absolute error, for meaningful results with numbers very close to zero:
			epsilon(Epsilon), abs(Float1 - Float2) < 100*Epsilon ->
			true
		;	% if that fails, test the relative error (99.999% accuracy):
			abs(Float1 - Float2) < 0.00001 * max(abs(Float1), abs(Float2))
		).

	quick_check(Template, Result, Options) :-
		catch(parse_quick_check_options(Options, QuickCheckOptions), OptionError, true),
		(	var(OptionError) ->
			catch(run_quick_check_tests(Template, QuickCheckOptions, Seed, Discarded, Labels), Error, true),
			(	var(Error) ->
				Result = passed(Seed, Discarded, Labels)
			;	quick_check_error_reified(Error, Result) ->
				true
			;	% should not happen but some Prolog backends have
				% non-standard exception-handling mechanisms
				Result = error(Error, _)
			)
		;	quick_check_error_reified(OptionError, Result)
		).

	quick_check_error_reified(quick_check_failed(Goal, _, _, Seed, TestSeed),             failed(Goal, Seed, TestSeed)).
	quick_check_error_reified(quick_check_error(error(Error,_), Goal, _, Seed, TestSeed), error(Error, Goal, Seed, TestSeed)).
	quick_check_error_reified(quick_check_error(Error, Goal, _, Seed, TestSeed),          error(Error, Goal, Seed, TestSeed)).
	quick_check_error_reified(quick_check_broken(generate_test_error(_), Error),          broken(generate_test_error, Error)).
	quick_check_error_reified(quick_check_broken(generate_test_failure(_), Culprit),      broken(generate_test_failure, Culprit)).
	quick_check_error_reified(quick_check_broken(label_goal_error(_), Error),             broken(label_goal_error, Error)).
	quick_check_error_reified(quick_check_broken(label_goal_failure(Culprit)),            broken(label_goal_failure, Culprit)).
	quick_check_error_reified(quick_check_broken(pre_condition_error(_), Error),          broken(pre_condition_error, Error)).
	quick_check_error_reified(quick_check_broken(pre_condition_always_fails(Culprit)),    broken(pre_condition_always_fails, Culprit)).
	quick_check_error_reified(quick_check_broken(template_error(_), Error),               broken(template_error, Error)).
	quick_check_error_reified(error(Error, option_error(_)),                              broken(option_error, Error)).

	quick_check(Template, Options) :-
		catch(parse_quick_check_options(Options, QuickCheckOptions), error(OptionError, option_error(Option)), true),
		(	var(OptionError) ->
			true
		;	print_message(error, lgtunit, quick_check_broken(option_error(Option), OptionError)),
			fail
		),
		memberchk(n(NumberOfTests), QuickCheckOptions),
		catch(run_quick_check_tests(Template, QuickCheckOptions, Seed, Discarded, Labels), Error, true),
		(	var(Error) ->
			print_message(information, lgtunit, quick_check_passed(NumberOfTests, Seed, Discarded, Labels))
		;	print_message(warning, lgtunit, Error),
			fail
		).

	quick_check(Template) :-
		quick_check(Template, []).

	:- meta_predicate(run_quick_check_tests(::, ::, *, *, *)).

	run_quick_check_tests(Template, Options, Seed, Discarded, Labels) :-
		catch(check(callable, Template), Error, throw(quick_check_broken(template_error(Template), Error))),
		memberchk(n(N), Options),
		memberchk(s(MaxShrinks), Options),
		memberchk(ec(EdgeCases), Options),
		memberchk(pc(ConditionClosure), Options),
		memberchk(l(LabelClosure), Options),
		memberchk(v(Verbose), Options),
		memberchk(pb(ProgressBar, Tick), Options),
		(	member(rs(Seed), Options) ->
			set_seed(Seed)
		;	get_seed(Seed)
		),
		decompose_quick_check_template(Template, Entity, Operator, Predicate),
		Predicate =.. [Name| Types],
		extend_quick_check_closure(ConditionClosure, Condition),
		extend_quick_check_closure(LabelClosure, Label),
		% we pass both the extend closures and the original closures for improved error reporting
		(	Verbose == false, ProgressBar == true ->
			print_message(information, lgtunit, quick_check_progress_bar_start)
		;	true
		),
		run_quick_check_tests(1, N, Template, Entity, Operator, Name, Types, MaxShrinks, EdgeCases, Condition, Label, Verbose, ProgressBar-Tick, Seed, 0, Discarded, [], Labels).

	run_quick_check_tests(Test, N, _Template, _Entity, _Operator, _Name, _Types, _MaxShrinks, _EdgeCases, _Condition, _Label, Verbose, ProgressBar-_Tick, _Seed, _Discarded, _Discarded, _Labels, _Labels) :-
		Test > N,
		!,
		(	Verbose == false, ProgressBar == true ->
			print_message(information, lgtunit, quick_check_progress_bar_end)
		;	true
		).
	run_quick_check_tests(Test, N, Template, Entity, Operator, Name, Types, MaxShrinks, EdgeCases, Condition, Label, Verbose, ProgressBar-Tick, Seed, Discarded0, Discarded, Labels0, Labels) :-
		(	Verbose == false, ProgressBar == true,
			Test mod Tick =:= 0 ->
			print_message(information, lgtunit, quick_check_progress_bar_tick(Test))
		;	true
		),
		fast_random::get_seed(TestSeed),
		generate_test(Condition, N, Template, Entity, Operator, Name, Types, Arguments, ArgumentsCopy, Test, EdgeCases, Verbose, Discarded0, Discarded1, Goal),
		(	catch(Goal, Error, quick_check_error(Goal, Template, Test, Seed, TestSeed, Error, Template, Verbose)) ->
				(	check_output_arguments(Types, Arguments, ArgumentsCopy) ->
					Next is Test + 1,
					label_test(Label, Arguments, Labels0, Labels1),
					verbose_report_quick_check_test(Verbose, Goal, Template, passed, information),
					run_quick_check_tests(Next, N, Template, Entity, Operator, Name, Types, MaxShrinks, EdgeCases, Condition, Label, Verbose, ProgressBar-Tick, Seed, Discarded1, Discarded, Labels1, Labels)
				;	verbose_report_quick_check_test(Verbose, Goal, Template, failure, warning),
					shrink_failed_test(Condition, Types, Goal, Template, Test, 0, MaxShrinks, Verbose, Seed, TestSeed)
				)
			;	verbose_report_quick_check_test(Verbose, Goal, Template, failure, warning),
				shrink_failed_test(Condition, Types, Goal, Template, Test, 0, MaxShrinks, Verbose, Seed, TestSeed)
		).

	label_test(true, _, Labels, Labels).
	% no label closure was specified (as represented internally by the atom "true")
	label_test(Closure-Original, Arguments, Labels0, Labels) :-
		append(Arguments, [TestLabels], FullArguments),
		Goal =.. [call, Closure| FullArguments],
		(	catch(Goal, Error, throw(quick_check_broken(label_goal_error(Original), Error))) ->
			count_labels(TestLabels, Labels0, Labels)
		;	throw(quick_check_broken(label_goal_failure(Original)))
		).

	% support label closures returning a single test label or a list of test labels
	count_labels([], Labels, Labels) :-
		!.
	count_labels([Label| Others], Labels0, Labels) :-
		!,
		count_label(Label, Labels0, Labels1),
		count_labels(Others, Labels1, Labels).
	count_labels(Label, Labels0, Labels) :-
		count_label(Label, Labels0, Labels).

	count_label(Label, Labels0, Labels) :-
		% we use a simple list of pairs for saving the label counts
		% as the typical number of labels is small
		(	select(Label-N, Labels0, Others) ->
			M is N + 1,
			Labels = [Label-M| Others]
		;	Labels = [Label-1| Labels0]
		).

	verbose_report_quick_check_test(false, _Goal, _Template, _Status, _Kind).
	verbose_report_quick_check_test(true, Goal, Template, Status, Kind) :-
		verbose_report_quick_check_test(Goal, Template, Status, Kind).

	verbose_report_quick_check_test(Object<<Goal, _<<_, Status, Kind) :-
		!,
		print_message(Kind, lgtunit, verbose_quick_check_test(Status, Object<<Goal)).
	verbose_report_quick_check_test(_<<Goal, _, Status, Kind) :-
		!,
		print_message(Kind, lgtunit, verbose_quick_check_test(Status, Goal)).
	verbose_report_quick_check_test(Goal, _, Status, Kind) :-
		print_message(Kind, lgtunit, verbose_quick_check_test(Status, Goal)).

	% we need to extract the predicate template from the full template argument
	% to correctly extract the type and mode of the predicate arguments that will
	% be randomly generated
	decompose_quick_check_template(Template, Entity, Operator, Predicate) :-
		(	control_construct(Template, Entity, Operator, Predicate) ->
			true
		;	sender(Sender),
			Entity = Sender, Operator = (<<), Predicate = Template
		).

	control_construct(Object::Template, Object, (::), Template).
	control_construct(Object<<Template, Object, (<<), Template).
	control_construct({Template}, user, (<<), Template).
	control_construct(':'(Module,Template), Module, (:), Template).

	% extend the pre-condition and label closures to ensure that they are called
	% in the correct context: note that we cannot simply use a meta-predicate
	% directive as the number of additional arguments for the closure depend on
	% the template, which is only known at runtime; also note that we use the
	% atom "true" internally to represent that no closure was specified
	extend_quick_check_closure(true, true) :-
		!.
	extend_quick_check_closure(Object::Closure, (Object::Closure)-(Object::Closure)) :-
		!.
	extend_quick_check_closure(Object<<Closure, (Object<<Closure)-(Object<<Closure)) :-
		!.
	extend_quick_check_closure({Closure}, {Closure}-{Closure}) :-
		!.
	extend_quick_check_closure(':'(Module,Closure), (':'(Module,Closure))-(':'(Module,Closure))) :-
		!.
	extend_quick_check_closure(Closure, (Sender<<call(Closure))-Closure) :-
		% the call/1 wrapper is required when the Closure is a lambda expression
		% as otherwise we would try to extend the (<</2) control construct
		sender(Sender).

	generate_test(true, _, Template, Entity, Operator, Name, Types, Arguments, ArgumentsCopy, Test, EdgeCases, _Verbose, Discarded, Discarded, Goal) :-
		% no pre-condition closure was specified (as represented internally by the atom "true")
		generate_arbitrary_arguments(Types, Arguments, ArgumentsCopy, Test, EdgeCases, Template),
		Predicate =.. [Name| Arguments],
		Goal =.. [Operator, Entity, Predicate].
	generate_test(Closure-Original, N, Template, Entity, Operator, Name, Types, Arguments, ArgumentsCopy, Test, EdgeCases, Verbose, Discarded0, Discarded, Goal) :-
		% use a repeat loop to ensure that we stop trying to generate tests that
		% comply with the given pre-condition if the discarded tests exceed the
		% number of tests that we want to run
		repeat(N, 0, R),
			Test1 is Test + R,
			generate_arbitrary_arguments(Types, Arguments, ArgumentsCopy, Test1, EdgeCases, Template),
			Predicate =.. [Name| Arguments],
			Goal =.. [Operator, Entity, Predicate],
			Condition =.. [call, Closure| Arguments],
		(	catch(Condition, Error, throw(quick_check_broken(pre_condition_error(Original), Error))) ->
			!
		;	verbose_report_quick_check_test(Verbose, Goal, Template, discarded, information),
			fail
		),
		Discarded is Discarded0 + R.
	generate_test(_-Original, _N, _Template, _Entity, _Operator, _Name, _Types, _Arguments, _ArgumentsCopy, _Test, _EdgeCases, _Verbose, _Discarded0, _Discarded, _Goal) :-
		throw(quick_check_broken(pre_condition_always_fails(Original))).

	% return, along the generated arguments, a copy of those arguments so that
	% we can check that the property being tested don't further instantiates
	% '@'(Type) arguments; but as copies for other argument instantiation modes
	% are not required, only '@'(Type) arguments are actually copied
	generate_arbitrary_arguments([], [], [], _, _, _).
	generate_arbitrary_arguments([Type| Types], [Argument| Arguments], [ArgumentCopy| ArgumentsCopy], Test, EdgeCases, Template) :-
		(	catch(
				generate_arbitrary_argument(Type, Argument, ArgumentCopy, Test, EdgeCases),
				Error,
				throw(quick_check_broken(generate_test_error(Template), Error))
			) ->
			true
		;	throw(quick_check_broken(generate_test_failure(Template), Type))
		),
		generate_arbitrary_arguments(Types, Arguments, ArgumentsCopy, Test, EdgeCases, Template).

	generate_arbitrary_argument('--'(_), _, _, _, _).
	generate_arbitrary_argument('-'(_), _, _, _, _).
	generate_arbitrary_argument('++'(Type), Arbitrary, _, Test, EdgeCases) :-
		(	type_test_edge_case(ground(Type), Test, Arbitrary, EdgeCases) ->
			true
		;	arbitrary(ground(Type), Arbitrary)
		).
	generate_arbitrary_argument('+'(Type), Arbitrary, _, Test, EdgeCases) :-
		(	type_test_edge_case(Type, Test, Arbitrary, EdgeCases) ->
			true
		;	arbitrary(Type, Arbitrary)
		).
	generate_arbitrary_argument('?'(Type), Arbitrary, _, Test, EdgeCases) :-
		(	type_test_edge_case(Type, Test, Arbitrary, EdgeCases) ->
			true
		;	maybe ->
			arbitrary(var, Arbitrary)
		;	arbitrary(Type, Arbitrary)
		).
	generate_arbitrary_argument('@'(Type), Arbitrary, ArbitraryCopy, Test, EdgeCases) :-
		(	type_test_edge_case(Type, Test, Arbitrary, EdgeCases) ->
			true
		;	arbitrary(Type, Arbitrary)
		),
		copy_term(Arbitrary, ArbitraryCopy).
	generate_arbitrary_argument('{}'(Argument), Argument, _, _, _).

	type_test_edge_case(Type, Test, EdgeCase, true) :-
		findall(Term, edge_case(Type, Term), EdgeCases),
		nth1(Test, EdgeCases, EdgeCase).

	check_output_arguments([], [], []).
	check_output_arguments([Type| Types], [Argument| Arguments], [ArgumentCopy| ArgumentsCopy]) :-
		check_output_argument(Type, Argument, ArgumentCopy),
		check_output_arguments(Types, Arguments, ArgumentsCopy).

	check_output_argument('--'(Type), Argument, _) :-
		valid(Type, Argument).
	check_output_argument('-'(Type), Argument, _) :-
		valid(Type, Argument).
	check_output_argument('++'(_), _, _).
	check_output_argument('+'(Type), Argument, _) :-
		valid(Type, Argument).
	check_output_argument('?'(Type), Argument, _) :-
		valid(Type, Argument).
	check_output_argument('@'(_), Argument, ArgumentCopy) :-
		variant(Argument, ArgumentCopy).
	check_output_argument('{}'(_), _, _).

	shrink_failed_test(true, Types, Goal, Template, Test, Count, MaxShrinks, Verbose, Seed, TestSeed) :-
		(	Count < MaxShrinks ->
			(	shrink_goal(Types, Goal, _, Small),
				catch(\+ Small, _, fail) ->
				verbose_report_quick_check_test(Verbose, Small, Template, shrinked, warning),
				Next is Count + 1,
				shrink_failed_test(true, Types, Small, Template, Test, Next, MaxShrinks, Verbose, Seed, TestSeed)
			;	quick_check_failed(Goal, Template, Test, Count, Seed, TestSeed)
			)
		;	quick_check_failed(Goal, Template, Test, Count, Seed, TestSeed)
		).
	shrink_failed_test(Closure-Original, Types, Goal, Template, Test, Count, MaxShrinks, Verbose, Seed, TestSeed) :-
		(	Count < MaxShrinks ->
			(	shrink_goal(Types, Goal, SmallArguments, Small),
				Condition =.. [call, Closure| SmallArguments],
				catch(Condition, Error, throw(quick_check_error(pre_condition_error(Original), Error))),
				catch(\+ Small, _, fail) ->
				verbose_report_quick_check_test(Verbose, Small, Template, shrinked, warning),
				Next is Count + 1,
				shrink_failed_test(Closure-Original, Types, Small, Template, Test, Next, MaxShrinks, Verbose, Seed, TestSeed)
			;	quick_check_failed(Goal, Template, Test, Count, Seed, TestSeed)
			)
		;	quick_check_failed(Goal, Template, Test, Count, Seed, TestSeed)
		).

	shrink_goal(Types, Large, SmallArguments, Small) :-
		copy_term(Large, LargeCopy),
		decompose_quick_check_template(LargeCopy, Entity, Operator, Goal),
		Goal =.. [Functor| LargeArguments],
		shrink_goal_arguments(Types, LargeArguments, SmallArguments),
		SmallGoal =.. [Functor| SmallArguments],
		Goal \== SmallGoal,
		Small =.. [Operator, Entity, SmallGoal].

	shrink_goal_arguments([], [], []).
	shrink_goal_arguments([Type| Types], [LargeArgument| LargeArguments], [SmallArgument| SmallArguments]) :-
		(	extract_input_type(Type, InputType),
			shrink(InputType, LargeArgument, SmallArgument)
		;	SmallArgument = LargeArgument
		),
		shrink_goal_arguments(Types, LargeArguments, SmallArguments).

	extract_input_type('++'(Type), Type).
	extract_input_type('+'(Type), Type).
	extract_input_type('?'(Type), Type).
	extract_input_type('@'(Type), Type).

	% undo the <</2 control construct if added by the tool itself

	quick_check_error(Object<<Goal, _<<_, Test, Seed, TestSeed, Error, Template, Verbose) :-
		verbose_report_quick_check_test(Verbose, Object<<Goal, Template, error, warning),
		throw(quick_check_error(Error, Object<<Goal, Test, Seed, TestSeed)).
	quick_check_error(_<<Goal, _, Test, Seed, TestSeed, Error, Template, Verbose) :-
		verbose_report_quick_check_test(Verbose, Goal, Template, error, warning),
		throw(quick_check_error(Error, Goal, Test, Seed, TestSeed)).
	quick_check_error(Goal, _, Test, Seed, TestSeed, Error, Template, Verbose) :-
		verbose_report_quick_check_test(Verbose, Goal, Template, error, warning),
		throw(quick_check_error(Error, Goal, Test, Seed, TestSeed)).

	quick_check_failed(Object<<Goal, _<<_, Test, Depth, Seed, TestSeed) :-
		throw(quick_check_failed(Object<<Goal, Test, Depth, Seed, TestSeed)).
	quick_check_failed(_<<Goal, _, Test, Depth, Seed, TestSeed) :-
		throw(quick_check_failed(Goal, Test, Depth, Seed, TestSeed)).
	quick_check_failed(Goal, _, Test, Depth, Seed, TestSeed) :-
		throw(quick_check_failed(Goal, Test, Depth, Seed, TestSeed)).

	variant(Term1, Term2) :-
		% copy the terms separately as they may share variables
		copy_term(Term1, Term1Copy),
		copy_term(Term2, Term2Copy),
		% pair variables in order of first occurrence, leaving literal '$VAR'/1 terms intact
		term_variables(Term1Copy, Variables),
		term_variables(Term2Copy, Variables),
		Term1Copy == Term2Copy.

	benchmark(Goal, Time) :-
		os::cpu_time(Time0),
		ignore(Goal),
		os::cpu_time(Time1),
		Time is Time1 - Time0.

	benchmark_reified(Goal, Time, Result) :-
		os::cpu_time(Time0),
		(	catch(Goal, Error, true) ->
			(	var(Error) ->
				Result = success
			;	Result = error(Error)
			)
		;	Result = failure
		),
		os::cpu_time(Time1),
		Time is Time1 - Time0.

	benchmark(Goal, Repetitions, Time) :-
		benchmark_(cpu, Goal, Repetitions, Time).

	benchmark(Goal, Repetitions, Clock, Time) :-
		benchmark_(Clock, Goal, Repetitions, Time).

	:- meta_predicate(benchmark_(*, 0, *, *)).

	benchmark_(cpu, Goal, Repetitions, Time) :-
		os::cpu_time(Time0),
		empty_loop(Repetitions),
		os::cpu_time(Time1),
		goal_loop(Goal, Repetitions),
		os::cpu_time(Time2),
		Time is Time2 - 2*Time1 + Time0.
	benchmark_(wall, Goal, Repetitions, Time) :-
		os::wall_time(Time0),
		empty_loop(Repetitions),
		os::wall_time(Time1),
		goal_loop(Goal, Repetitions),
		os::wall_time(Time2),
		Time is Time2 - 2*Time1 + Time0.

	empty_loop(Repetitions) :-
		repeat(Repetitions),
		once(true),
		fail.
	empty_loop(_).

	:- meta_predicate(goal_loop(0, *)).

	goal_loop(Goal, Repetitions) :-
		repeat(Repetitions),
		once(Goal),
		fail.
	goal_loop(_, _).

	repeat(_).
	repeat(N) :-
		N > 1,
		M is N - 1,
		repeat(M).

	repeat(_, R, R).
	repeat(N, R0, R) :-
		N > 1,
		M is N - 1,
		R1 is R0 + 1,
		repeat(M, R1, R).

	% predicate clause coverage support;
	% it requires entities compiled in debug mode

	:- multifile(logtalk::trace_event/2).
	:- dynamic(logtalk::trace_event/2).

	% the Logtalk runtime calls all defined logtalk::trace_event/2 hooks using
	% a failure-driven loop; thus we don't have to worry about handling all
	% events or failing after handling an event to give other hooks a chance
	logtalk::trace_event(fact(Entity, Fact, N, _, _), _) :-
		fired(Entity, Fact, N).
	logtalk::trace_event(rule(Entity, Head, N, _, _), _) :-
		fired(Entity, Head, N).

	fired(Entity, Other::Head, N) :-
		!,
		functor(Head, Functor, Arity),
		(	fired_(Entity, Other::Functor/Arity, N) ->
			true
		;	atom(Entity) ->
			assertz(fired_(Entity, Other::Functor/Arity, N))
		;	functor(Entity, EntityFunctor, EntityArity),
			functor(Template, EntityFunctor, EntityArity),
			assertz(fired_(Template, Other::Functor/Arity, N))
		).
	fired(_, ':'(_,_), _) :-
		% clauses of Prolog module multifile predicates currently have
		% an index of zero with no associated source data information
		!.
	fired(Entity, Head, N) :-
		functor(Head, Functor, Arity),
		(	fired_(Entity, Functor/Arity, N) ->
			true
		;	atom(Entity) ->
			assertz(fired_(Entity, Functor/Arity, N))
		;	functor(Entity, EntityFunctor, EntityArity),
			functor(Template, EntityFunctor, EntityArity),
			assertz(fired_(Template, Functor/Arity, N))
		).

	reset_coverage_results :-
		retractall(fired_(_, _, _)),
		retractall(covered_(_, _, _, _)).

	write_coverage_results :-
		declared_entities(DeclaredEntities),
		(	DeclaredEntities == [] ->
			print_message(information, lgtunit, no_code_coverage_information_collected)
		;	print_message(information, lgtunit, code_coverage_header),
			write_entity_coverage_results(DeclaredEntities),
			fired_entities(TestedEntities),
			write_coverage_results_summary(DeclaredEntities, TestedEntities)
		).

	write_coverage_results(TestSets) :-
		declared_entities(TestSets, DeclaredEntities),
		(	DeclaredEntities == [] ->
			print_message(information, lgtunit, no_code_coverage_information_collected)
		;	print_message(information, lgtunit, code_coverage_header),
			write_entity_coverage_results(DeclaredEntities),
			fired_entities(TestSets, TestedEntities),
			write_coverage_results_summary(DeclaredEntities, TestedEntities)
		).

	% the same entity can be declared as covered by multiple test sets; the
	% following predicates use the entity indicators to avoid any duplicated
	% code coverage results for parametric entities

	declared_entities(Entities) :-
		findall(
			Name/Arity,
			(::cover(Entity), functor(Entity, Name, Arity)),
			Indicators
		),
		entity_indicators_to_templates(Indicators, Entities).

	declared_entities(TestSets, Entities) :-
		findall(
			Name/Arity,
			(member(TestSet, TestSets), TestSet::cover(Entity), functor(Entity, Name, Arity)),
			Indicators
		),
		entity_indicators_to_templates(Indicators, Entities).

	fired_entities(TestSets, Entities) :-
		findall(
			Name/Arity,
			(member(TestSet, TestSets), TestSet::cover(Entity), fired_entity(Entity), functor(Entity, Name, Arity)),
			Indicators
		),
		entity_indicators_to_templates(Indicators, Entities).

	fired_entities(Entities) :-
		findall(
			Name/Arity,
			(::cover(Entity), fired_entity(Entity), functor(Entity, Name, Arity)),
			Indicators
		),
		entity_indicators_to_templates(Indicators, Entities).

	% we consider objects and categories with no clauses also
	% as "fired" in order to reported them as covered
	fired_entity(Entity) :-
		(	fired_(Entity, _, _) ->
			true
		;	current_object(Entity) ->
			object_property(Entity, number_of_user_clauses(0))
		;	current_category(Entity) ->
			category_property(Entity, number_of_user_clauses(0))
		;	fail
		).

	entity_indicators_to_templates(Indicators, Entities) :-
		sort(Indicators, Sorted),
		findall(
			Entity,
			(	member(Name/Arity, Sorted),
				functor(Entity, Name, Arity)
			),
			Entities
		).

	write_entity_coverage_results([]).
	write_entity_coverage_results([Entity| Entities]) :-
		print_message(silent, lgtunit, entity_coverage_starts(Entity)),
		write_entity_coverage_information(Entity),
		print_message(silent, lgtunit, entity_coverage_ends(Entity)),
		write_entity_coverage_results(Entities).

	% ignore coverage declarations for protocols
	write_entity_coverage_information(Entity) :-
		atom(Entity),
		current_protocol(Entity),
		!.
	% list entity provided multifile predicates that were called
	write_entity_coverage_information(Entity) :-
		setof(N, fired_(Entity, Other::Functor/Arity, N), Ns),
		entity_indicator_number_of_clauses(Entity, Other::Functor/Arity, PredicateIndicator, Total),
		length(Ns, Covered),
		(	Covered =< Total ->
			assertz(covered_(Entity, Other::Functor/Arity, Covered, Total))
		;	% likely a dynamic predicate with clauses asserted at runtime
			assertz(covered_(Entity, Other::Functor/Arity, Covered, Covered))
		),
		(	Total =:= 0 ->
			% predicate with no clauses
			Percentage is 100.0
		;	Percentage is float(Covered * 100 / Total)
		),
		print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, Covered, Total, Percentage, Ns)),
		fail.
	% list object provided multifile predicates that were never called
	write_entity_coverage_information(Entity) :-
		current_object(Entity),
		object_property(Entity, provides(Functor/Arity, Other, _)),
		\+ fired_(Entity, Other::Functor/Arity, _),
		entity_indicator_number_of_clauses(Entity, Other::Functor/Arity, PredicateIndicator, Total),
		assertz(covered_(Entity, Other::Functor/Arity, 0, Total)),
		(	Total =:= 0 ->
			print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, 0, Total, 100.0, []))
		;	print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, 0, Total, 0, []))
		),
		fail.
	% list category provided multifile predicates that were never called
	write_entity_coverage_information(Entity) :-
		current_category(Entity),
		category_property(Entity, provides(Functor/Arity, Other, _)),
		\+ fired_(Entity, Other::Functor/Arity, _),
		entity_indicator_number_of_clauses(Entity, Other::Functor/Arity, PredicateIndicator, Total),
		assertz(covered_(Entity, Other::Functor/Arity, 0, Total)),
		(	Total =:= 0 ->
			print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, 0, Total, 100.0, []))
		;	print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, 0, Total, 0, []))
		),
		fail.
	% list entity own predicates that were called
	write_entity_coverage_information(Entity) :-
		% do not consider dynamic clauses asserted at runtime (which have an index, N, of zero)
		setof(N, (fired_(Entity, Functor/Arity, N), N > 0), Ns),
		entity_indicator_number_of_clauses(Entity, Functor/Arity, PredicateIndicator, Total),
		length(Ns, Covered),
		(	Covered =< Total ->
			assertz(covered_(Entity, Functor/Arity, Covered, Total))
		;	% likely a dynamic predicate with clauses asserted at runtime
			assertz(covered_(Entity, Functor/Arity, Covered, Covered))
		),
		(	Total =:= 0 ->
			% predicate with no clauses
			Percentage is 100.0
		;	Percentage is float(Covered * 100 / Total)
		),
		print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, Covered, Total, Percentage, Ns)),
		fail.
	% list object own predicates that were never called
	write_entity_coverage_information(Entity) :-
		current_object(Entity),
		object_property(Entity, defines(Functor/Arity, Properties)),
		% do not consider dynamic clauses asserted at runtime (which have an index, N, of zero)
		\+ (fired_(Entity, Functor/Arity, N), N > 0),
		properties_indicator_number_of_clauses(Properties, Functor/Arity, PredicateIndicator, Total),
		assertz(covered_(Entity, Functor/Arity, 0, Total)),
		(	Total =:= 0 ->
			print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, 0, Total, 100.0, []))
		;	print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, 0, Total, 0, []))
		),
		fail.
	% list category own predicates that were never called
	write_entity_coverage_information(Entity) :-
		current_category(Entity),
		category_property(Entity, defines(Functor/Arity, Properties)),
		\+ fired_(Entity, Functor/Arity, _),
		properties_indicator_number_of_clauses(Properties, Functor/Arity, PredicateIndicator, Total),
		assertz(covered_(Entity, Functor/Arity, 0, Total)),
		(	Total =:= 0 ->
			print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, 0, Total, 100.0, []))
		;	print_message(information, lgtunit, entity_predicate_coverage(Entity, PredicateIndicator, 0, Total, 0, []))
		),
		fail.
	% print entity summary coverage statistics
	write_entity_coverage_information(Entity) :-
		covered_entity(Entity, Covered, Total),
		!,
		(	Covered =:= 0, Total =:= 0 ->
			% entity with no clauses
			Percentage is 100.0
		;	Total =:= 0 ->
			% entity not covered
			Percentage is 0.0
		;	% at least partially covered entity
			Percentage is float(Covered * 100 / Total)
		),
		print_message(information, lgtunit, entity_coverage(Entity, Covered, Total, Percentage)).
	% unknown entity
	write_entity_coverage_information(_).

	entity_indicator_number_of_clauses(Entity, Other::Functor/Arity, PredicateIndicator, NumberOfClauses) :-
		!,
		(	current_object(Entity) ->
			object_property(Entity, provides(Functor/Arity, Other, DefinitionProperties))
		;	current_category(Entity),
			category_property(Entity, provides(Functor/Arity, Other, DefinitionProperties))
		),
		(	member(number_of_clauses(NumberOfClauses), DefinitionProperties) ->
			true
		;	NumberOfClauses = 0
		),
		(	current_object(Other) ->
			object_property(Other, declares(Functor/Arity, DeclarationProperties))
		;	current_category(Other),
			category_property(Other, declares(Functor/Arity, DeclarationProperties))
		),
		(	member(non_terminal(NonTerminal), DeclarationProperties) ->
			PredicateIndicator = (Other::NonTerminal)
		;	PredicateIndicator = (Other::Functor/Arity)
		).
	entity_indicator_number_of_clauses(Entity, Functor/Arity, PredicateIndicator, NumberOfClauses) :-
		(	current_object(Entity) ->
			object_property(Entity, defines(Functor/Arity, Properties))
		;	current_category(Entity),
			category_property(Entity, defines(Functor/Arity, Properties))
		),
		properties_indicator_number_of_clauses(Properties, Functor/Arity, PredicateIndicator, NumberOfClauses).

	properties_indicator_number_of_clauses(Properties, PredicateIndicator0, PredicateIndicator, NumberOfClauses) :-
		\+ member(auxiliary, Properties),
		(	member(number_of_clauses(NumberOfClauses), Properties) ->
			true
		;	NumberOfClauses = 0
		),
		(	member(non_terminal(PredicateIndicator), Properties) ->
			true
		;	PredicateIndicator = PredicateIndicator0
		).

	write_coverage_results_summary(DeclaredEntities, TestedEntities) :-
		length(DeclaredEntities, TotalEntities),
		length(TestedEntities, CoveredEntities),
		(	TotalEntities =:= 0 ->
			PercentageEntities is 0.0
		;	PercentageEntities is float(CoveredEntities * 100 / TotalEntities)
		),
		covered_entities(DeclaredEntities, CoveredClauses, TotalClauses),
		(	TotalClauses =:= 0 ->
			PercentageClauses is 0.0
		;	PercentageClauses is float(CoveredClauses * 100 / TotalClauses)
		),
		print_message(information, lgtunit, declared_entities_and_clause_numbers(TotalEntities, TotalClauses)),
		print_message(information, lgtunit, covered_entities_numbers(CoveredEntities, TotalEntities, PercentageEntities)),
		print_message(information, lgtunit, covered_clause_numbers(CoveredClauses, TotalClauses, PercentageClauses)).

	covered_entity(Entity, Coverage, Clauses) :-
		\+ \+ covered_(Entity, _, _, _),
		!,
		findall(Covered-Total, covered_(Entity, _, Covered, Total), List),
		sum_coverage(List, Coverage, Clauses).
	covered_entity(Entity, 0, Clauses) :-
		(	current_object(Entity) ->
			object_property(Entity, number_of_user_clauses(Clauses))
		;	current_category(Entity) ->
			category_property(Entity, number_of_user_clauses(Clauses))
		;	fail
		).

	covered_entities(Entities, Coverage, Clauses) :-
		findall(
			Covered-Total,
			(	member(Entity, Entities),
				covered_entity(Entity, Covered, Total)
			),
			List
		),
		sum_coverage(List, Coverage, Clauses).

	sum_coverage(List, Coverage, Clauses) :-
		sum_coverage(List, 0, Coverage, 0, Clauses).

	sum_coverage([], Coverage, Coverage, Clauses, Clauses).
	sum_coverage([Covered-Total| List], Coverage0, Coverage, Clauses0, Clauses) :-
		Coverage1 is Coverage0 + Covered,
		Clauses1 is Clauses0 + Total,
		sum_coverage(List, Coverage1, Coverage, Clauses1, Clauses).

	% support for computing full paths for test data files

	file_path(File, Path) :-
		(	os::is_absolute_file_name(File) ->
			% the file may still require expanding
			os::absolute_file_name(File, Path)
		;	self(Self),
			object_property(Self, file(_, Directory)),
			atom_concat(Directory, File, Path0),
			os::absolute_file_name(Path0, Path)
		).

	% support for computing URLs for test data files

	file_url(File, URL) :-
		file_path(File, Path),
		(	sub_atom(Path, 0, _, _, '//C/') ->
			% assume ECLiPSe running on Windows
			atom_concat('//C/', Path1, Path),
			atom_concat('file://C:/', Path1, URL0)
		;	% most common case
			atom_concat('file://', Path, URL0)
		),
		encode_spaces(URL0, URL).

	encode_spaces(URL0, URL) :-
		atom_chars(URL0, Chars0),
		encode_spaces_in_list(Chars0, Chars),
		atom_chars(URL, Chars).

	encode_spaces_in_list([], []).
	encode_spaces_in_list([' '| Chars0], ['%','2','0'| Chars]) :-
		!,
		encode_spaces_in_list(Chars0, Chars).
	encode_spaces_in_list([Char| Chars0], [Char| Chars]) :-
		encode_spaces_in_list(Chars0, Chars).

	% support for suppressing output

	suppress_text_output :-
		null_device_path(Path),
		open(Path, write, Stream, [type(text)]),
		set_output(Stream).

	suppress_binary_output :-
		null_device_path(Path),
		open(Path, write, Stream, [type(binary)]),
		set_output(Stream).

	% support for testing input predicates

	set_text_input(Alias, Contents, Options) :-
		clean_file(Alias, 'test_input.text', Path),
		open(Path, write, WriteStream, [type(text)| Options]),
		write_text_contents(WriteStream, Contents),
		close(WriteStream),
		open(Path, read, _, [type(text),alias(Alias)| Options]).

	set_text_input(Alias, Contents) :-
		set_text_input(Alias, Contents, []).

	set_text_input(Contents) :-
		clean_file('test_input.text', Path),
		open(Path, write, WriteStream, [type(text)]),
		write_text_contents(WriteStream, Contents),
		close(WriteStream),
		open(Path, read, ReadStream, [type(text)]),
		set_input(ReadStream).

	check_text_input(Alias, Expected) :-
		get_text_contents(Alias, Expected, Contents),
		clean_text_input,
		Expected == Contents.

	check_text_input(Expected) :-
		current_input(Stream),
		get_text_contents(Stream, Expected, Contents),
		clean_text_input,
		Expected == Contents.

	text_input_assertion(Alias, Expected, Expected == Contents) :-
		get_text_contents(Alias, Expected, Contents),
		clean_text_input.

	text_input_assertion(Expected, Expected == Contents) :-
		current_input(Stream),
		get_text_contents(Stream, Expected, Contents),
		clean_text_input.

	clean_text_input :-
		clean_file('test_input.text', _).

	set_binary_input(Alias, Bytes, Options) :-
		clean_file(Alias, 'test_input.binary', Path),
		open(Path, write, WriteStream, [type(binary)| Options]),
		write_binary_contents(Bytes, WriteStream),
		close(WriteStream),
		open(Path, read, _, [type(binary),alias(Alias)| Options]).

	set_binary_input(Alias, Bytes) :-
		set_binary_input(Alias, Bytes, []).

	set_binary_input(Bytes) :-
		clean_file('test_input.binary', Path),
		open(Path, write, WriteStream, [type(binary)]),
		write_binary_contents(Bytes, WriteStream),
		close(WriteStream),
		open(Path, read, ReadStream, [type(binary)]),
		set_input(ReadStream).

	check_binary_input(Alias, Expected) :-
		get_binary_contents(Alias, Expected, Contents),
		clean_binary_input,
		Expected == Contents.

	check_binary_input(Expected) :-
		current_input(Stream),
		get_binary_contents(Stream, Expected, Contents),
		clean_binary_input,
		Expected == Contents.

	binary_input_assertion(Alias, Expected, Expected == Contents) :-
		get_binary_contents(Alias, Expected, Contents),
		clean_binary_input.

	binary_input_assertion(Expected, Expected == Contents) :-
		current_input(Stream),
		get_binary_contents(Stream, Expected, Contents),
		clean_binary_input.

	clean_binary_input :-
		clean_file('test_input.binary', _).

	% support for testing output predicates

	set_text_output(Alias, Contents, Options) :-
		clean_file(Alias, 'test_output.text', Path),
		open(Path, write, Stream, [type(text),alias(Alias)| Options]),
		write_text_contents(Stream, Contents).

	set_text_output(Alias, Contents) :-
		set_text_output(Alias, Contents, []).

	set_text_output(Contents) :-
		clean_file('test_output.text', Path),
		open(Path, write, Stream, [type(text)]),
		write_text_contents(Stream, Contents),
		set_output(Stream).

	check_text_output(Alias, Expected, Options) :-
		close(Alias),
		file_path('test_output.text', Path),
		open(Path, read, InputStream, Options),
		get_text_contents(InputStream, Expected, Contents),
		clean_text_output,
		Expected == Contents.

	check_text_output(Alias, Expected) :-
		check_text_output(Alias, Expected, []).

	check_text_output(Expected) :-
		current_output(OutputStream),
		close(OutputStream),
		file_path('test_output.text', Path),
		open(Path, read, InputStream),
		get_text_contents(InputStream, Expected, Contents),
		clean_text_output,
		Expected == Contents.

	text_output_assertion(Alias, Expected, Options, Expected == Contents) :-
		close(Alias),
		file_path('test_output.text', Path),
		open(Path, read, InputStream, Options),
		get_text_contents(InputStream, Expected, Contents),
		clean_text_output.

	text_output_assertion(Alias, Expected, Expected == Contents) :-
		text_output_assertion(Alias, Expected, [], Expected == Contents).

	text_output_assertion(Expected, Expected == Contents) :-
		current_output(OutputStream),
		close(OutputStream),
		file_path('test_output.text', Path),
		open(Path, read, InputStream),
		get_text_contents(InputStream, Expected, Contents),
		clean_text_output.

	text_output_contents(Alias, Contents, Options) :-
		close(Alias),
		file_path('test_output.text', Path),
		open(Path, read, InputStream, Options),
		get_text_contents(InputStream, Contents),
		clean_text_output.

	text_output_contents(Alias, Contents) :-
		close(Alias),
		file_path('test_output.text', Path),
		open(Path, read, InputStream),
		get_text_contents(InputStream, Contents),
		clean_text_output.

	text_output_contents(Contents) :-
		current_output(OutputStream),
		close(OutputStream),
		file_path('test_output.text', Path),
		open(Path, read, InputStream),
		get_text_contents(InputStream, Contents),
		clean_text_output.

	clean_text_output :-
		clean_file('test_output.text', _).

	set_binary_output(Alias, Bytes, Options) :-
		clean_file(Alias, 'test_output.binary', Path),
		open(Path, write, Stream, [type(binary), alias(Alias)| Options]),
		write_binary_contents(Bytes, Stream).

	set_binary_output(Alias, Bytes) :-
		set_binary_output(Alias, Bytes, []).

	set_binary_output(Bytes) :-
		clean_file('test_output.binary', Path),
		open(Path, write, Stream, [type(binary)]),
		write_binary_contents(Bytes, Stream),
		set_output(Stream).

	check_binary_output(Alias, Expected) :-
		close(Alias),
		file_path('test_output.binary', Path),
		open(Path, read, InputStream, [type(binary)]),
		get_binary_contents(InputStream, Expected, Contents),
		clean_binary_output,
		Expected == Contents.

	check_binary_output(Expected) :-
		current_output(OutputStream),
		close(OutputStream),
		file_path('test_output.binary', Path),
		open(Path, read, InputStream, [type(binary)]),
		get_binary_contents(InputStream, Expected, Contents),
		clean_binary_output,
		Expected == Contents.

	binary_output_assertion(Alias, Expected, Expected == Contents) :-
		close(Alias),
		file_path('test_output.binary', Path),
		open(Path, read, InputStream, [type(binary)]),
		get_binary_contents(InputStream, Expected, Contents),
		clean_binary_output.

	binary_output_assertion(Expected, Expected == Contents) :-
		current_output(OutputStream),
		close(OutputStream),
		file_path('test_output.binary', Path),
		open(Path, read, InputStream, [type(binary)]),
		get_binary_contents(InputStream, Expected, Contents),
		clean_binary_output.

	binary_output_contents(Alias, Contents) :-
		close(Alias),
		file_path('test_output.binary', Path),
		open(Path, read, InputStream, [type(binary)]),
		get_binary_contents(InputStream, Contents),
		clean_binary_output.

	binary_output_contents(Contents) :-
		current_output(OutputStream),
		close(OutputStream),
		file_path('test_output.binary', Path),
		open(Path, read, InputStream, [type(binary)]),
		get_binary_contents(InputStream, Contents),
		clean_binary_output.

	clean_binary_output :-
		clean_file('test_output.binary', _).

	% other predicates for testing input/output predicates

	create_text_file(File, Contents, Options) :-
		file_path(File, Path),
		open(Path, write, Stream, Options),
		write_text_contents(Stream, Contents),
		close(Stream).

	create_text_file(File, Contents) :-
		create_text_file(File, Contents, []).

	create_binary_file(File, Bytes) :-
		file_path(File, Path),
		open(Path, write, Stream, [type(binary)]),
		write_binary_contents(Bytes, Stream),
		close(Stream).

	check_text_file(File, Expected, Options) :-
		file_path(File, Path),
		open(Path, read, Stream, Options),
		get_text_contents(Stream, Expected, Contents),
		Expected == Contents.

	check_text_file(File, Expected) :-
		check_text_file(File, Expected, []).

	text_file_assertion(File, Expected, Options, Expected == Contents) :-
		file_path(File, Path),
		open(Path, read, Stream, Options),
		get_text_contents(Stream, Expected, Contents).

	text_file_assertion(File, Expected, Assertion) :-
		text_file_assertion(File, Expected, [], Assertion).

	check_binary_file(File, Expected) :-
		file_path(File, Path),
		open(Path, read, Stream, [type(binary)]),
		get_binary_contents(Stream, Expected, Contents),
		Expected == Contents.

	binary_file_assertion(File, Expected, Expected == Contents) :-
		file_path(File, Path),
		open(Path, read, Stream, [type(binary)]),
		get_binary_contents(Stream, Expected, Contents).

	% auxiliary predicates for testing input/output predicates

	clean_file(File) :-
		clean_file(File, _).

	clean_file(File, Path) :-
		(	os::is_absolute_file_name(File) ->
			% the file may still require expanding
			os::absolute_file_name(File, Path)
		;	self(Self),
			object_property(Self, file(_, Directory)),
			atom_concat(Directory, File, Path0),
			os::absolute_file_name(Path0, Path)
		),
		% the file can be associated with more than one stream
		forall(
			stream_property(Stream, file_name(Path)),
			close(Stream)
		),
		% the file may exist only if some unit test failed
		(	os::file_exists(Path) ->
			os::delete_file(Path)
		;	true
		).

	clean_file(Alias, File, Path) :-
		% the alias may be associated with a stream opened for a different file
		(	stream_property(Stream, alias(Alias)) ->
			close(Stream)
		;	true
		),
		clean_file(File, Path).

	clean_directory(Directory) :-
		(	os::is_absolute_file_name(Directory) ->
			% the directory may still require expanding
			os::absolute_file_name(Directory, Path)
		;	% relative path to the tests file
			self(Self),
			object_property(Self, file(_, SelfDirectory)),
			atom_concat(SelfDirectory, Directory, Path0),
			os::absolute_file_name(Path0, Path)
		),
		% the directory may exist only if some unit test failed
		(	os::directory_exists(Path) ->
			os::delete_directory_and_contents(Path)
		;	true
		).

	write_text_contents(Stream, Contents) :-
		(	atom(Contents) ->
			write(Stream, Contents)
		;	write_text_contents_list(Contents, Stream)
		).

	write_text_contents_list([], _).
	write_text_contents_list([Atom| Atoms], Stream) :-
		write(Stream, Atom),
		write_text_contents_list(Atoms, Stream).

	get_text_contents(Stream, Expected, Contents) :-
		atom_length(Expected, Length),
		Limit is Length + 1,
		get_chars(Stream, Chars, Limit),
		atom_chars(Contents, Chars).

	get_chars(Stream, Chars, Countdown) :-
		get_char(Stream, Char),
		(	Char == end_of_file ->
			Chars = [],
			close(Stream)
		;	Countdown =< 0 ->
			Chars = []
		;	Chars = [Char| Rest],
			NextCountdown is Countdown - 1,
			get_chars(Stream, Rest, NextCountdown)
		).

	get_text_contents(Stream, Chars) :-
		get_char(Stream, Char),
		(	Char == end_of_file ->
			Chars = [],
			close(Stream)
		;	Chars = [Char| Rest],
			get_text_contents(Stream, Rest)
		).

	write_binary_contents([], _).
	write_binary_contents([Byte| Bytes], Stream) :-
		put_byte(Stream, Byte),
		write_binary_contents(Bytes, Stream).

	get_binary_contents(Stream, Expected, Bytes) :-
		length(Expected, Length),
		Limit is Length + 1,
		get_bytes(Stream, Bytes, Limit).

	get_bytes(Stream, Bytes, Countdown) :-
		get_byte(Stream, Byte),
		(	Byte == -1 ->
			close(Stream),
			Bytes = []
		;	Countdown =< 0 ->
			Bytes = []
		;	Bytes = [Byte| Rest],
			NextCountdown is Countdown - 1,
			get_bytes(Stream, Rest, NextCountdown)
		).

	get_binary_contents(Stream, Bytes) :-
		get_byte(Stream, Byte),
		(	Byte == -1 ->
			close(Stream),
			Bytes = []
		;	Bytes = [Byte| Rest],
			get_binary_contents(Stream, Rest)
		).

	closed_input_stream(ReadStream, Options) :-
		file_path(temporary_file, Path),
		open(Path, write, WriteStream),
		close(WriteStream),
		open(Path, read, ReadStream, Options),
		close(ReadStream),
		os::delete_file(Path).

	closed_output_stream(WriteStream, Options) :-
		file_path(temporary_file, Path),
		open(Path, write, WriteStream, Options),
		close(WriteStream),
		os::delete_file(Path).

	:- set_logtalk_flag(portability, silent).

	:- if(current_logtalk_flag(prolog_dialect, sicstus)).

		stream_position(Position) :-
			file_path(temporary_file, Path),
			open(Path, write, Stream),
			stream_position(Stream, Position),
			close(Stream),
			os::delete_file(Path).

	:- else.

		stream_position(Position) :-
			file_path(temporary_file, Path),
			open(Path, write, Stream),
			stream_property(Stream, position(Position)),
			close(Stream),
			os::delete_file(Path).

	:- endif.

	:- if((
		current_logtalk_flag(prolog_dialect, Dialect),
		(	Dialect == swi; Dialect == yap; Dialect == gnu; Dialect == b;
			Dialect == cx; Dialect == tau; Dialect == xvm; Dialect == trealla;
			Dialect == ciao
		)
	)).
		epsilon(Epsilon) :-
			Epsilon is epsilon.
	:- elif(current_logtalk_flag(prolog_dialect, eclipse)).
		epsilon(Epsilon) :-
			Epsilon is nexttoward(1.0, 2.0) - 1.0.
	:- else.
		epsilon(0.000000000001).
	:- endif.

:- end_object.
