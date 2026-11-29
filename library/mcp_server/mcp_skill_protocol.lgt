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


:- protocol(mcp_skill_protocol).

	:- info([
		version is 1:0:0,
		author is 'Paulo Moura',
		date is 2026-11-29,
		comment is 'Protocol for Logtalk objects that expose Agent Skills through the MCP Skills extension (``io.modelcontextprotocol/skills``) on protocol revision 2026-07-28 or later. Skill files are read using the ``mcp_resource_protocol`` API.',
		remarks is [
			'Capabilities' - 'Objects implementing this protocol declare ``skills`` in ``capabilities/1`` (from ``mcp_tool_protocol``) and implement ``mcp_resource_protocol``. Declare ``skills_directory_read`` as well to advertise and implement optional directory reads.',
			'Skill descriptors' - 'Skills are represented by ``skill(URI, Frontmatter, Resources)`` or ``skill(URI, Frontmatter, Resources, Meta)``. Frontmatter and Meta are JSON curly terms. Resources is either ``dynamic`` or a complete list of ``skill_resource(URI, Digest, Size)`` terms; Digest is a ``sha256:<hex>`` atom and ``Size`` is the raw byte length.',
			'Direct lookup' - 'Implement ``skill/2`` independently of ``skills/1`` so ``skills/get`` can retrieve skills that are not included in the listing.',
			'Resource reads' - 'Implement ``resource_read/3`` from ``mcp_resource_protocol`` for skill files. Skill files do not need to be returned by ``resources/1`` unless they should also appear in the ordinary resource catalog.'
		]
	]).

	:- public(skills/1).
	:- mode(skills(-list(compound)), zero_or_one).
	:- info(skills/1, [
		comment is 'Returns the skill entries to publish through ``skills/list``. Each descriptor is ``skill(URI, Frontmatter, Resources)`` or ``skill(URI, Frontmatter, Resources, Meta)``. An empty or partial list is allowed.',
		argnames is ['Skills']
	]).

	:- public(skill/2).
	:- mode(skill(+atom, -compound), zero_or_one).
	:- info(skill/2, [
		comment is 'Retrieves a skill descriptor by the URI of its ``SKILL.md``. This lookup must work independently of ``skills/1`` and may return an unlisted skill.',
		argnames is ['URI', 'Skill']
	]).

	:- public(resource_directory/2).
	:- mode(resource_directory(+atom, -list(compound)), zero_or_one).
	:- info(resource_directory/2, [
		comment is 'Optional. Returns the direct children of a directory URI using ``resource(URI, Name, Description, MimeType)`` or ``resource(URI, Name, Title, Description, MimeType)`` descriptors. Directories use MIME type ``inode/directory``. Required for every served skill directory when ``skills_directory_read`` is advertised.',
		argnames is ['URI', 'Resources']
	]).

:- end_protocol.
