---
jupyter:
  jupytext:
    text_representation:
      extension: .md
      format_name: markdown
      format_version: '1.3'
      jupytext_version: 1.16.7
  kernelspec:
    display_name: Logtalk
    language: logtalk
    name: logtalk_kernel
---

<!--
________________________________________________________________________

This file is part of Logtalk <https://logtalk.org/>  
SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>  
SPDX-License-Identifier: Apache-2.0

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
________________________________________________________________________
-->

# multiple_dispatch

As most OOP languages, Logtalk implements single-dispatch: when sending a
message, the method (predicate definition) that will be used to answer it
depends only on the receiving object. Some OOP languages (e.g., CLOS, Julia,
C#) implement multiple-dispatch where the method used to answer a message
depends on multiple arguments.

For a discussion on multiple-dispatch and the original example used here, see:

https://en.wikipedia.org/wiki/Multiple_dispatch

This example shows a solution to implement multiple dispatch in Logtalk based
on its reflection API.

Print Logtalk, Prolog backend, and kernel versions (if running as a notebook):

```logtalk
%versions
```

Start by loading the example:

```logtalk
logtalk_load(multiple_dispatch(loader)).
```

The example uses collisions of space objects, asteroids and spaceships, to
illustrate multiple dispatch where the result of a collision depends on the
size and nature of both objects colliding. To distinguish between asteroids
and spaceships, we define two protocols extending the abstract `space_object`
protocol:

```logtalk
%%table
extends_protocol(Protocol, space_object).
```

The root protocol, `space_object`, declares a `size/1` public predicate.
Four objects of different sizes implement the `asteroid` and `spaceship`:

```logtalk
%%table
extends_protocol(Protocol, space_object), implements_protocol(Object, Protocol), Object::size(Size).
```

The `multiple_dispatch` object defines a `collide_with/2` predicate for
performing multiple dispatch. The predicate uses as arguments the protocols
implemented by the asteroid and spaceship objects, allowing us to define
the collision results for different combinations of space object "types".
For example:

```logtalk
collider::collide_with(SpaceObject1, SpaceObject2).
```

The `collide/2` main predicate calls the Logtalk `conforms_to_protocol/2`
built-in predicate to find the "type" of its arguments before calling the
`collide_with/2` dispatch predicate. For example:
 
```logtalk
%%table
conforms_to_protocol(light_asteroid, Protocol).
```

Try some collisions. Two heavy objects colliding cause an explosion:

```logtalk
collider::collide(light_asteroid, heavy_asteroid),
collider::collide(heavy_asteroid, heavy_spaceship),
collider::collide(light_asteroid, heavy_asteroid),
collider::collide(light_asteroid, heavy_spaceship),
collider::collide(light_spaceship, heavy_spaceship),
collider::collide(heavy_asteroid, heavy_asteroid).
```
