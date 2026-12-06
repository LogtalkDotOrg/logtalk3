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


% A satisfiable problem that only has infinite models (provers do not terminate)
fof(start, axiom, p(a)).
fof(successor, axiom, ![X]: (p(X) => ?[Y]: (r(X,Y) & p(Y)))).
fof(transitive, axiom, ![X,Y,Z]: ((r(X,Y) & r(Y,Z)) => r(X,Z))).
fof(irreflexive, axiom, ![X]: ~r(X,X)).
fof(asymmetric, axiom, ![X,Y]: (r(X,Y) => ~r(Y,X))).
fof(goal, conjecture, s(a)).
