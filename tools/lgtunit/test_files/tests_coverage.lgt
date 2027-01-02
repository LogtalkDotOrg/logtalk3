%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2027 Paulo Moura <pmoura@logtalk.org>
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


:- object(tests_coverage,
	extends(lgtunit)).

	:- info([
		version is 1:1:0,
		author is 'Paulo Moura',
		date is 2027-01-02,
		comment is 'Unit tests for the "lgtunit" tool code coverage reports.'
	]).

	test(coverage_xml_path, deterministic(Assertion)) :-
		^^set_text_output(xml_path, ''),
		coverage_report<<write_xml_text(xml_path, 'cov&scope/<a>"b"''c''&amp;.lgt'),
		^^text_output_assertion(xml_path, 'cov&amp;scope/&lt;a&gt;&quot;b&quot;&apos;c&apos;&amp;amp;.lgt', Assertion).

	test(cobertura_xml_path, deterministic(Assertion)) :-
		^^set_text_output(xml_path, ''),
		cobertura_report<<write_xml_text(xml_path, 'cov&scope/"a\tb\nc\rd".lgt'),
		^^text_output_assertion(xml_path, 'cov&amp;scope/&quot;a&#9;b&#10;c&#13;d&quot;.lgt', Assertion).

	test(coverage_xml_assignvars_operator, true(sub_atom(Output, _, _, _, '&lt;='))) :-
		^^set_text_output(coverage_report, ''),
		coverage_report<<message_hook(entity_predicate_coverage(assignvars, ('<=')/2, 2, 2, 100.0, [1, 2])),
		^^text_output_contents(coverage_report, Chars),
		atom_chars(Output, Chars).

	test(cobertura_xml_assignvars_operator, true(sub_atom(Output, _, _, _, '&lt;=')), [
		cleanup(cobertura_report<<message_hook(tests_started))
	]) :-
		cobertura_report<<message_hook(entity_predicate_coverage(assignvars, ('<=')/2, 2, 2, 100.0, [1, 2])),
		cobertura_report<<class_(assignvars, File),
		^^set_text_output(cobertura_report, ''),
		cobertura_report<<write_class(assignvars, File),
		^^text_output_contents(cobertura_report, Chars),
		atom_chars(Output, Chars).

	test(cobertura_shared_lines, deterministic(Lines == [line(a, 3)-1, line(a, 4)-2, line(b, 3)-0])) :-
		Pairs = [line(a, 3)-1, line(b, 3)-0, line(a, 4)-1, line(a, 3)-0, line(a, 4)-1, line(b, -1)-0],
		cobertura_report<<line_coverage(Pairs, Lines, 2, 3).

	test(lcov_shared_lines, deterministic(Lines == [3-1, 4-0, 5-2])) :-
		Pairs = [3-1, 4-0, 5-1, 3-0, 5-1, (-1)-0],
		lcov_report<<coverage_counts(Pairs, 3, 6),
		lcov_report<<line_coverage(Pairs, Lines, 2, 3).

:- end_object.
