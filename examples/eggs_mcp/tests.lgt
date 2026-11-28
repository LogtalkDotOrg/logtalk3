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
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-11-28,
		comment is 'Unit tests for the eggs_mcp Skills example.'
	]).

	:- uses(list, [
		memberchk/2
	]).

	cover(eggs_mcp).

	test(eggs_mcp_capabilities_01, deterministic(Capabilities == [skills, skills_directory_read])) :-
		eggs_mcp::capabilities(Capabilities).

	test(eggs_mcp_skills_list_01, deterministic(ground(Skills))) :-
		eggs_mcp::skills(Skills),
		Skills = [_, _],
		memberchk(skill('skill://sunny-side-up/SKILL.md', _, _), Skills),
		memberchk(skill('skill://scrambled/SKILL.md', _, _), Skills).

	test(eggs_mcp_skill_get_01, true(ground(Skill))) :-
		eggs_mcp::skill('skill://sunny-side-up/SKILL.md', Skill),
		Skill = skill('skill://sunny-side-up/SKILL.md', Frontmatter, Resources),
		Frontmatter = {name-'sunny-side-up', description-_},
		Resources = [_, _].

	test(eggs_mcp_skill_get_02, true(ground(Frontmatter))) :-
		eggs_mcp::skill('skill://scrambled/SKILL.md', skill(_, Frontmatter, _)),
		Frontmatter = {name-'scrambled', description-_}.

	test(eggs_mcp_resource_read_01, deterministic(sub_atom(Text, 0, _, _, '---'))) :-
		eggs_mcp::resource_read('skill://sunny-side-up/SKILL.md', [], Result),
		Result = contents([text_content(_, 'text/markdown', Text)]).

	test(eggs_mcp_resource_read_02, deterministic(ground(Result))) :-
		eggs_mcp::resource_read('skill://scrambled/references/texture.md', [], Result),
		Result = contents([text_content(_, 'text/markdown', Text)]),
		once(sub_atom(Text, _, _, _, 'curds')).

	test(eggs_mcp_directory_01, deterministic(ground(Resources))) :-
		eggs_mcp::resource_directory('skill://sunny-side-up', Resources),
		memberchk(resource('skill://sunny-side-up/SKILL.md', _, _, _), Resources),
		memberchk(resource('skill://sunny-side-up/references', _, _, 'inode/directory'), Resources).

	test(eggs_mcp_directory_02, deterministic(ground(Resources))) :-
		eggs_mcp::resource_directory('skill://scrambled/references', Resources),
		memberchk(resource('skill://scrambled/references/texture.md', 'texture.md', _, 'text/markdown'), Resources).

:- end_object.
