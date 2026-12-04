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


thf(map_type, type, map: $tType > $tType > $tType).
thf(poly_type, type, lookup: !>[A: $tType]: (map @ A @ A) > A).
thf(application, axiom, ![F: $i > $i,X: $i]: ((F @ X) = (F @ X))).
thf(lambda_axiom, axiom, r = (^ [X: $int]: (p @ X))).
thf(tuple_axiom, axiom, p @ [a,b] @ (q @ a @ b)).
thf(conditional_axiom, axiom, ![X: $int,Y: $int]: $ite($greater @ X @ Y,p @ X,p @ Y)).
thf(let_axiom, axiom, $let(c: $int,c:= 27,p @ c)).
thf(atom_typing, axiom, p: $o).
thf(subtype_axiom, axiom, a << b).
thf(definition_axiom, axiom, f == g).
thf(sequent_axiom, axiom, [p] --> [q]).
thf(choice_axiom, axiom, @+ [X: $i]: (p @ X)).
thf(description_axiom, axiom, @- [X: $i]: (p @ X)).
thf(connective_axiom, axiom, (!! @ p)).
