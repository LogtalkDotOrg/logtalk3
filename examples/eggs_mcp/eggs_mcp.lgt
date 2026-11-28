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


:- object(eggs_mcp,
	implements([mcp_tool_protocol, mcp_resource_protocol, mcp_skill_protocol, mcp_cache_protocol])).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-11-28,
		comment is 'MCP Skills example: sunny-side-up and scrambled egg cooking workflows.'
	]).

	:- uses(list, [
		member/2
	]).

	% Skills extension requires the resources capability (advertised
	% automatically when skills is present) plus the skills extension itself.
	capabilities([skills, skills_directory_read]).

	tools([]).

	resources([]).

	resource_templates([]).

	% ---- Skills catalog --------------------------------------------------

	skills([
		skill(
			'skill://sunny-side-up/SKILL.md',
			{
				name-'sunny-side-up',
				description-'Cook sunny-side-up eggs with a tender white and runny yolk.'
			},
			[
				skill_resource(
					'skill://sunny-side-up/SKILL.md',
					'sha256:eaabe6502c2fbc986648db07e80be232f5d11b673b64e801fc6f13c089ab7170',
					620
				),
				skill_resource(
					'skill://sunny-side-up/references/timing.md',
					'sha256:ae8f23bebfaf3ca2f6e36e96270f91e2bb4972b06d250f3ca64b82e4ff4f1f04',
					219
				)
			]
		),
		skill(
			'skill://scrambled/SKILL.md',
			{
				name-'scrambled',
				description-'Cook soft, creamy scrambled eggs without browning.'
			},
			[
				skill_resource(
					'skill://scrambled/SKILL.md',
					'sha256:b0398c96186980eb0bf7005b33aa28b8b3ec862a10aa946bf2bf86dac32bbfa5',
					604
				),
				skill_resource(
					'skill://scrambled/references/texture.md',
					'sha256:cd9ad09be831fed7bbc75451c69f25f278af8fe6cedc0d28baa66659ea4f69a8',
					231
				)
			]
		)
	]).

	% Direct lookup (required independently of skills/1).
	skill(URI, Skill) :-
		skills(Skills),
		member(Skill, Skills),
		Skill = skill(URI, _, _).

	% ---- Directory listing (skills_directory_read) -----------------------

	resource_directory('skill://sunny-side-up', [
		resource('skill://sunny-side-up/SKILL.md', 'SKILL.md', 'Sunny-side-up instructions', 'text/markdown'),
		resource('skill://sunny-side-up/references', references, 'References', 'inode/directory')
	]).
	resource_directory('skill://sunny-side-up/references', [
		resource(
			'skill://sunny-side-up/references/timing.md',
			'timing.md',
			'Doneness timing cues',
			'text/markdown'
		)
	]).
	resource_directory('skill://scrambled', [
		resource('skill://scrambled/SKILL.md', 'SKILL.md', 'Scrambled-egg instructions', 'text/markdown'),
		resource('skill://scrambled/references', references, 'References', 'inode/directory')
	]).
	resource_directory('skill://scrambled/references', [
		resource(
			'skill://scrambled/references/texture.md',
			'texture.md',
			'Curd texture guidance',
			'text/markdown'
		)
	]).

	% ---- Resource reads --------------------------------------------------

	resource_read('skill://sunny-side-up/SKILL.md', _Arguments, Result) :-
		Result = contents([
			text_content(
				'skill://sunny-side-up/SKILL.md',
				'text/markdown',
				'---\nname: sunny-side-up\ndescription: Cook sunny-side-up eggs with a tender white and runny yolk.\n---\n\n# Sunny-side-up eggs\n\nFollow these steps for a classic sunny-side-up plate.\n\n1. Crack one or two fresh eggs into a small bowl.\n2. Heat a thin film of butter or oil in a non-stick skillet over medium-low heat.\n3. Slide the eggs in gently. Do not break the yolks.\n4. Cook until the whites are set but the yolks remain runny (about 2-3 minutes).\n5. Optionally cover briefly to set the top of the whites without flipping.\n6. Season with salt and pepper. Serve immediately.\n\nSee `references/timing.md` for doneness cues.\n'
			)
		]).
	resource_read('skill://sunny-side-up/references/timing.md', _Arguments, Result) :-
		Result = contents([
			text_content(
				'skill://sunny-side-up/references/timing.md',
				'text/markdown',
				'# Timing cues\n\n- Whites opaque at the edges, still slightly translucent near the yolk: almost done.\n- Whites fully opaque, yolk still glossy and soft: ready to plate.\n- If the underside browns too fast, lower the heat.\n'
			)
		]).
	resource_read('skill://scrambled/SKILL.md', _Arguments, Result) :-
		Result = contents([
			text_content(
				'skill://scrambled/SKILL.md',
				'text/markdown',
				'---\nname: scrambled\ndescription: Cook soft, creamy scrambled eggs without browning.\n---\n\n# Scrambled eggs\n\nAim for soft curds, not a dry scramble.\n\n1. Beat eggs with a pinch of salt until just combined (no froth needed).\n2. Melt butter in a non-stick pan over low heat.\n3. Pour in the eggs. Let them sit a few seconds, then stir slowly with a spatula.\n4. Keep the heat low. Remove from the burner while still slightly wet; residual heat finishes them.\n5. Optional: fold in a spoon of cream or butter off the heat for extra richness.\n6. Serve at once.\n\nSee `references/texture.md` for curd size guidance.\n'
			)
		]).
	resource_read('skill://scrambled/references/texture.md', _Arguments, Result) :-
		Result = contents([
			text_content(
				'skill://scrambled/references/texture.md',
				'text/markdown',
				'# Texture guidance\n\n- Large soft curds: stir less often, slightly higher low heat.\n- Fine creamy curds: continuous gentle folding on very low heat.\n- Stop cooking when eggs still look a little underdone; they firm up on the plate.\n'
			)
		]).

	% ---- Cache policy (optional) -----------------------------------------

	cache_policy(skills_list, _, 300000, public).
	cache_policy(skills_get, _, 300000, public).
	cache_policy(resources_directory_read, _, 300000, public).

:- end_object.
