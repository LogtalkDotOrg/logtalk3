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

# solid

It's opening week at a theatre. Ana, a stagehand, worked four eight-hour
shifts and stayed for ten hours on opening night. Her time card shows 42
hours. The theatre pays her 20 per hour, with double pay for each hour
over 40. Rui, a guest musician, earns a flat 300 for the show.

How much should the theatre budget for the two of them? Work through the
five SOLID principles to calculate the week's gross pay. The example uses
whole hours and whole monetary units.

Print the Logtalk, Prolog backend, and kernel versions when running as a
notebook.

```logtalk
%versions
```

Load the example.

```logtalk
logtalk_load(solid(loader)).
```

## Single Responsibility Principle

Give each component one reason to change. The stage manager records time
and the payroll office sets pay rules. If we entered 12 hours for opening
night to account for double pay, the stage manager's records would show
two hours that Ana never worked.

Keep the actual shifts in a `time_card` term. Start with straight pay to
see how much the hours alone are worth.

```logtalk
Card = time_card([8, 8, 8, 8, 10]),
Card::hours(Hours),
hourly(20, Card)::gross_pay(BasePay).
```

<!--
Card = time_card([8, 8, 8, 8, 10]), Hours = 42, BasePay = 840.
-->

## Open/Closed Principle

A type should be open for extension and closed for modification.
How can we add Ana's overtime rule while keeping the existing hourly
calculation available for contracts that pay a flat rate?

The `hourly` object computes base pay and sends itself the message
`::premium(Hours, Premium)`. Its default premium is zero. The `double_time`
objects extends `hourly` and redefines just `premium/2`. The inherited
`gross_pay/1` predicate uses that definition when sent to `double_time`.

```logtalk
Ana = double_time(20, time_card([8, 8, 8, 8, 10])),
Ana::hours(Hours),
Ana::gross_pay(Pay).
```

<!--
Ana = double_time(20, time_card([8, 8, 8, 8, 10])), Hours = 42, Pay = 880.
-->

Base pay already covers all 42 hours once. The extension adds another
20 for each of the two extra hours, bringing Ana's pay to 880.

## Liskov Substitution Principle

A subtype must keep the promises its parent makes to callers. For every
valid time record, an hourly contract must return exactly one gross amount,
including any premium. Can payroll use `double_time` in a week when Ana
works exactly 40 hours?

```logtalk
Card = time_card([8, 8, 8, 8, 8]),
payroll::total([hourly(20, Card)], Regular),
payroll::total([double_time(20, Card)], Overtime).
```

<!--
Card = time_card([8, 8, 8, 8, 8]), Regular = 800, Overtime = 800.
-->

If the `premium/2` predicate required `Hours > 40` to succeed, the second
payroll calculation would fail. Returning a zero premium also covers a week
with no shifts. Collect all answers to check that there is exactly one.

```logtalk
findall(Pay, double_time(20, time_card([]))::gross_pay(Pay), Amounts).
```

<!--
Amounts = [0].
-->

## Interface Segregation Principle

Clients should depend only on the operations they use. The stage manager
uses the `hours/1` predicate from the `time_record` protocol. Payroll uses
the `gross_pay/1` predicate from `payable`. Ana's contract supports both.
Rui's `fixed_fee` contract implements just `payable`, so he can join the
pay run without a time card.

```logtalk
Ana = double_time(20, time_card([8, 8, 8, 8, 10])),
payroll::total([Ana, fixed_fee(300)], Budget).
```

<!--
Ana = double_time(20, time_card([8, 8, 8, 8, 10])), Budget = 1180.
-->

## Dependency Inversion Principle

High-level policy and low-level details should both depend on an abstraction.
The theatre is replacing handwritten cards with a time clock. The pay rule
needs the week's hours. It asks for them through the `time_record` protocol.
Each time source implements the `hours/1` predicate in its own way, and the
caller supplies the source when constructing the contract.

Check the first week of clock readings against Ana's card. Each
`shift(Start, End)` term gives the start and end hours on the same day.

```logtalk
Card = time_card([8, 8, 8, 8, 10]),
Clock = time_clock([shift(9, 17), shift(9, 17), shift(9, 17), shift(9, 17), shift(12, 22)]),
double_time(20, Card)::gross_pay(Manual),
double_time(20, Clock)::gross_pay(Automatic).
```

<!--
Card = time_card([8, 8, 8, 8, 10]),
Clock = time_clock([shift(9, 17), shift(9, 17), shift(9, 17), shift(9, 17), shift(12, 22)]),
Manual = 880, Automatic = 880.
-->
