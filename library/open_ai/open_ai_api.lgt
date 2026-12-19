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


:- object(open_ai_api,
	implements(open_api_provider_protocol)).

	:- info([
		version is 1:0:1,
		author is 'Paulo Moura',
		date is 2026-12-19,
		comment is 'OpenAPI provider for the public non-admin OpenAI-compatible API surface.'
	]).

	api_info(info('OpenAI API', Version, 'Public non-admin OpenAI-compatible API surface.', [
		description('Based on the pinned OpenAI OpenAPI document. The catalog excludes organization and project administration and retired Assistants, Evals, Videos, and self-serve fine-tuning operations.')
	])) :-
		open_ai_catalog::spec_version(Version).

	servers([
		server('https://api.openai.com/v1', 'OpenAI API')
	]).

	security([['ApiKeyAuth'-[]]]).

	security_scheme('ApiKeyAuth', http(bearer)).

	operations(Operations) :-
		findall(Operation, operation_descriptor(_, Operation), Operations).

	validation_operations(Id, Operations) :-
		findall(Operation, operation_descriptor(Id, Operation), Descriptors),
		open_ai_catalog::validation_descriptors(Descriptors, Operations).

	operation_descriptor(Id, operation(Id, Method, Path, Summary, Parameters, RequestBody, Responses, Properties)) :-
		open_ai_catalog::operation(Id, _Tag, Method, Path, Summary, Parameters, RequestBody, Responses),
		open_ai_catalog::operation_properties(Id, Properties).

	schema('IncludeEnum', {type-string, enum-[
		'file_search_call.results',
		'web_search_call.results',
		'web_search_call.action.sources',
		'message.input_image.image_url',
		'computer_call_output.output.image_url',
		'code_interpreter_call.outputs',
		'reasoning.encrypted_content',
		'message.output_text.logprobs'
	]}).
	schema('Metadata', {anyOf-[{type-object, additionalProperties-{type-string}}, {type-null}]}).
	schema('OrderEnum', {type-string, enum-[asc, desc]}).

:- end_object.

